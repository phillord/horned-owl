//! Reasoning over the corpus, and comparing what the reasoners say.
//!
//! Each reasoner is reached through a [`Backend`], which runs it in a process
//! of its own: the OWL API reasoners in a pinned ROBOT release (see
//! [`crate::robot`]), and the built-in reasoners (see [`crate::builtin`]).
//! Each ROBOT run costs a JVM startup, a large fixed overhead, so timings are
//! only fair compared between reasoners of one kind.

use crate::builtin::BuiltIn;
use crate::compare::{Answer, compare, compare_types, short_hex};
use crate::model::{
    Completeness, CompletenessResult, Format, Measure, ReasonOutcome, ReasonResult, Reasoner,
    Record, RewriteResult, Unrealised,
};
use crate::ontology::{ReadOk, write_target};
use crate::robot::{
    Classifier, classification_before_realising, parse_classification, unrealised_message,
};
use horned_owl::model::{RcAnnotatedComponent, RcStr};
use horned_owl::ontology::component_mapped::ComponentMappedOntology;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::Arc;
use std::time::{Duration, Instant};

impl Reasoner {
    /// The name ROBOT knows its reasoner by; for a built-in one, the name
    /// it is asked for by.
    pub fn robot_name(self) -> &'static str {
        match self {
            Reasoner::Elk => "ELK",
            Reasoner::HermiT => "HermiT",
            Reasoner::JFact => "JFact",
            Reasoner::PelletRs => "pellet-rs",
            Reasoner::Rustdl => "rustdl",
            Reasoner::WhelkRs => "whelk-rs",
            Reasoner::Structural => "structural",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.to_ascii_lowercase().as_str() {
            "elk" => Some(Reasoner::Elk),
            "hermit" => Some(Reasoner::HermiT),
            "jfact" => Some(Reasoner::JFact),
            "pellet-rs" => Some(Reasoner::PelletRs),
            "rustdl" => Some(Reasoner::Rustdl),
            "whelk-rs" => Some(Reasoner::WhelkRs),
            "structural" => Some(Reasoner::Structural),
            _ => None,
        }
    }

    /// The reasoners of ROBOT's.
    pub const ALL: [Reasoner; 3] = [Reasoner::Elk, Reasoner::HermiT, Reasoner::JFact];

    /// The reasoners an answer can be compared against, best first.
    pub const REFERENCES: [Reasoner; 3] = [Reasoner::HermiT, Reasoner::JFact, Reasoner::Elk];
}

/// One ontology, as the corpus holds it.
pub struct Input<'a> {
    pub bytes: &'a [u8],
    /// A file extension matching the source format.
    pub ext: &'a str,
}

/// How one backend got on with one ontology.
pub struct Run {
    pub outcome: ReasonOutcome,
    pub elapsed_ms: u64,
    pub error: Option<String>,
    pub answer: Option<Answer>,
    /// What a built-in reasoner says of its answer.
    pub completeness: Option<Completion>,
    /// Why an answer lacks the types it should have.
    pub unrealised: Option<String>,
}

/// A built-in reasoner's account of an answer.
pub struct Completion {
    pub version: String,
    pub completeness: Completeness,
    pub reasons: Vec<String>,
    pub cpu_ms: Option<u64>,
    pub peak_mb: Option<u64>,
}

/// A way of running one reasoner.
pub trait Backend: Sync {
    fn reasoner(&self) -> Reasoner;

    /// Reason over `input`, giving up after `timeout`.
    fn run(&self, input: &Input, timeout: Duration) -> anyhow::Result<Run>;
}

/// The backend for each of `reasoners`. A built-in one may use `memory` bytes.
pub fn backends(reasoners: &[Reasoner], memory: u64) -> anyhow::Result<Vec<Box<dyn Backend>>> {
    // Only ROBOT's reasoners need a JDK.
    let mut classifier = None;
    reasoners
        .iter()
        .map(|&reasoner| {
            Ok(match reasoner {
                Reasoner::Elk | Reasoner::HermiT | Reasoner::JFact => {
                    if classifier.is_none() {
                        classifier = Some(Arc::new(Classifier::compile()?));
                    }
                    Box::new(Robot {
                        reasoner,
                        classifier: classifier.clone().expect("compiled above"),
                    }) as Box<dyn Backend>
                }
                Reasoner::PelletRs
                | Reasoner::Rustdl
                | Reasoner::WhelkRs
                | Reasoner::Structural => Box::new(BuiltIn::new(reasoner, memory)?),
            })
        })
        .collect()
}

/// A unique scratch directory for one reasoning call.
///
/// An atomic counter rather than a timestamp, for the same reason
/// `profile::temp_dir` uses one: the sweep runs across rayon workers that
/// share a PID, and timestamp-based names collided in practice, with two
/// concurrent calls corrupting each other's files.
pub(crate) fn temp_dir() -> anyhow::Result<std::path::PathBuf> {
    static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let n = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let dir = std::env::temp_dir().join(format!("horned-corpus-reason-{}-{n}", std::process::id()));
    std::fs::create_dir_all(&dir)?;
    Ok(dir)
}

/// A reasoner may fail on an inconsistent or incoherent ontology rather than
/// answer, so a non-zero exit alone doesn't distinguish that -- a real result
/// -- from the reasoner falling over. Classify on the message.
fn classify(stderr: &str) -> ReasonOutcome {
    let s = stderr.to_ascii_lowercase();
    if s.contains("outofmemoryerror") {
        ReasonOutcome::OutOfMemory
    } else if s.contains("inconsistent") || s.contains("unsatisfiable") {
        ReasonOutcome::Inconsistent
    } else {
        ReasonOutcome::Failed
    }
}

/// What a process that ended by signal says about the run: SIGKILL, when it
/// was not ours, is the kernel's out-of-memory killer.
pub(crate) fn signalled(status: std::process::ExitStatus) -> Option<ReasonOutcome> {
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        status.signal().map(|signal| match signal {
            libc::SIGKILL => ReasonOutcome::OutOfMemory,
            _ => ReasonOutcome::Crashed,
        })
    }
    #[cfg(not(unix))]
    {
        let _ = status;
        None
    }
}

/// The outcome of an answer.
pub(crate) fn outcome_of(answer: &Answer) -> ReasonOutcome {
    if answer.consistent && answer.unsatisfiable.is_empty() {
        ReasonOutcome::Ok
    } else {
        ReasonOutcome::Inconsistent
    }
}

/// First non-empty line of the diagnostics, truncated -- enough to
/// group failures by cause without carrying a JVM stack trace per ontology
/// into the results file.
pub(crate) fn first_error_line(stderr: &str) -> Option<String> {
    stderr
        .lines()
        .map(str::trim)
        .find(|l| !l.is_empty())
        .map(|l| l.chars().take(300).collect())
}

/// A reasoner from ROBOT's jar, in a JVM of its own.
struct Robot {
    reasoner: Reasoner,
    classifier: Arc<Classifier>,
}

impl Backend for Robot {
    fn reasoner(&self) -> Reasoner {
        self.reasoner
    }

    /// The whole call is bounded by `timeout`: the DL reasoners will not
    /// finish on the larger corpus ontologies, and without a bound a single
    /// one of them stalls the sweep indefinitely.
    fn run(&self, input: &Input, timeout: Duration) -> anyhow::Result<Run> {
        let dir = temp_dir()?;
        let source = dir.join(format!("input.{}", input.ext));
        let output = dir.join("classification.tsv");
        std::fs::write(&source, input.bytes)?;

        // To a file rather than a pipe: this waits on the child in a poll
        // loop, and a child blocked on a full pipe would never finish.
        let log = dir.join("java.log");
        let log_file = std::fs::File::create(&log)?;
        let t0 = Instant::now();
        let mut child = self
            .classifier
            .command()?
            .arg(self.reasoner.robot_name())
            .arg(&source)
            .arg(&output)
            .stdout(log_file.try_clone()?)
            .stderr(log_file)
            .spawn()?;

        let timed_out = wait_or_kill(&mut child, timeout)?;
        let elapsed_ms = t0.elapsed().as_millis() as u64;
        let status = child.wait()?;

        let read = |p: &std::path::Path| {
            String::from_utf8_lossy(&std::fs::read(p).unwrap_or_default()).into_owned()
        };
        let text = read(&output);
        let finished = !timed_out && status.success();
        // A run that dies realising keeps its classification.
        let salvaged = classification_before_realising(&text)
            .filter(|_| !finished)
            .and_then(parse_classification)
            .and_then(Result::ok);
        let mut unrealised = unrealised_message(&text);
        let (outcome, error, answer) = if let Some(a) = salvaged {
            unrealised = Some(if timed_out {
                "timed out".into()
            } else {
                first_error_line(&read(&log)).unwrap_or_else(|| status.to_string())
            });
            (outcome_of(&a), None, Some(a))
        } else if timed_out {
            (ReasonOutcome::Timeout, None, None)
        } else {
            match parse_classification(&text) {
                Some(Ok(a)) if status.success() => (outcome_of(&a), None, Some(a)),
                Some(Err(e)) => (classify(&e), Some(e), None),
                _ => {
                    let log = read(&log);
                    let outcome = signalled(status).unwrap_or_else(|| classify(&log));
                    (outcome, first_error_line(&log), None)
                }
            }
        };

        let _ = std::fs::remove_dir_all(&dir);
        Ok(Run {
            outcome,
            elapsed_ms,
            error,
            answer,
            completeness: None,
            unrealised,
        })
    }
}

/// Wait for `child`, killing it, and its process group if it leads one, if
/// it outruns `timeout`. Returns whether it was killed.
///
/// A poll loop rather than a crate: `wait_timeout` would be one more
/// dependency for twenty lines. The poll interval bounds how long a finished
/// process goes unnoticed, so how finely a run is timed.
pub(crate) fn wait_or_kill(
    child: &mut std::process::Child,
    timeout: Duration,
) -> anyhow::Result<bool> {
    let start = Instant::now();
    loop {
        if child.try_wait()?.is_some() {
            return Ok(false);
        }
        if start.elapsed() >= timeout {
            #[cfg(unix)]
            // SAFETY: kill only sends a signal; with no such group it fails.
            unsafe {
                libc::kill(-(child.id() as libc::pid_t), libc::SIGKILL);
            }
            let _ = child.kill();
            let _ = child.wait();
            return Ok(true);
        }
        std::thread::sleep(Duration::from_millis(5));
    }
}

/// Ask `backend` again about `source` written in `format`, and say whether it
/// answers as it did. `None` if it cannot be written, which `roundtrip`
/// reports.
fn rewritten(
    ontology: &str,
    source: &ReadOk,
    format: Format,
    answer: &Answer,
    backend: &dyn Backend,
    timeout: Duration,
) -> Option<RewriteResult> {
    let model: ComponentMappedOntology<RcStr, RcAnnotatedComponent> = source.model.clone().into();
    let bytes = catch_unwind(AssertUnwindSafe(|| {
        write_target(format, &model, &source.prefixes)
    }))
    .ok()?
    .ok()?;
    let input = Input {
        bytes: &bytes,
        ext: crate::roundtrip::robot_ext(format),
    };
    let run = backend.run(&input, timeout).ok()?;
    let detail = match &run.answer {
        Some(after) => difference(answer, after),
        None => Some(format!(
            "no answer after: {:?} {}",
            run.outcome,
            run.error.unwrap_or_default()
        )),
    };
    Some(RewriteResult {
        ontology: ontology.into(),
        reasoner: backend.reasoner(),
        format,
        same: (run.outcome != ReasonOutcome::Timeout).then(|| detail.is_none()),
        detail,
    })
}

/// How `after` differs from `before`, if it does. Types are compared where
/// both have them.
fn difference(before: &Answer, after: &Answer) -> Option<String> {
    if before.consistent != after.consistent {
        return Some(format!(
            "consistent {} before, {} after",
            before.consistent, after.consistent
        ));
    }
    let unsatisfiable = before
        .unsatisfiable
        .symmetric_difference(&after.unsatisfiable)
        .count();
    let subsumptions = before
        .subsumptions
        .symmetric_difference(&after.subsumptions)
        .count();
    let types = match (&before.types, &after.types) {
        (Some(before), Some(after)) => before.of.symmetric_difference(&after.of).count(),
        _ => 0,
    };
    (unsatisfiable + subsumptions + types > 0).then(|| {
        let classes = format!(
            "{unsatisfiable} unsatisfiable classes and {subsumptions} subsumptions in one only"
        );
        match types {
            0 => classes,
            _ => format!("{classes}, and {types} types"),
        }
    })
}

/// Read one ontology, run every backend over it and compare their answers.
///
/// Returns the usual `Record::Source`, one `Record::Reason` per backend (with
/// a `Record::Completeness` for an answer of a built-in one, and a
/// `Record::Unrealised` for one that lacks its types), then the
/// `Record::Comparison`s and `Record::TypeComparison`s. Each built-in reasoner that answers is also asked
/// about the ontology written in each of `rewrites`, for a `Record::Rewrite`.
/// The source read is horned-owl's, purely to report
/// what this crate makes of the file and to skip ontologies it cannot read at
/// all; the backends are given the original bytes.
pub fn reason_bytes(
    ontology: &str,
    bytes: &[u8],
    backends: &[Box<dyn Backend>],
    rewrites: &[Format],
    timeout: Duration,
) -> Vec<Record> {
    let mut recs = Vec::new();
    let sfmt = crate::detect::detect(bytes);
    let Ok(src) = crate::roundtrip::read_for_sweep(ontology, bytes, sfmt, &mut recs) else {
        return recs;
    };

    let input = Input {
        bytes,
        ext: crate::roundtrip::robot_ext(sfmt),
    };
    let hash = {
        use sha2::{Digest, Sha256};
        short_hex(&Sha256::digest(bytes))
    };
    let mut answers = Vec::new();
    for backend in backends {
        let reasoner = backend.reasoner();
        match backend.run(&input, timeout) {
            Ok(run) => {
                recs.push(Record::Reason(ReasonResult {
                    ontology: ontology.into(),
                    reasoner,
                    outcome: run.outcome,
                    elapsed_ms: run.elapsed_ms,
                    error: run.error,
                }));
                let completion = run.completeness.as_ref();
                recs.push(Record::Measure(Measure {
                    ontology: ontology.into(),
                    reasoner,
                    version: completion.map(|c| c.version.clone()).unwrap_or_default(),
                    input: hash.clone(),
                    checksum: run.answer.as_ref().map(Answer::checksum),
                    cpu_ms: completion.and_then(|c| c.cpu_ms),
                    peak_mb: completion.and_then(|c| c.peak_mb),
                }));
                let built_in = completion.is_some();
                if let (true, Some(answer)) = (built_in, &run.answer) {
                    recs.extend(rewrites.iter().filter_map(|&format| {
                        rewritten(ontology, &src, format, answer, backend.as_ref(), timeout)
                            .map(Record::Rewrite)
                    }));
                }
                if let Some(c) = run.completeness {
                    recs.push(Record::Completeness(CompletenessResult {
                        ontology: ontology.into(),
                        reasoner,
                        version: c.version,
                        completeness: c.completeness,
                        reasons: c.reasons,
                    }));
                }
                if let Some(reason) = run.unrealised {
                    recs.push(Record::Unrealised(Unrealised {
                        ontology: ontology.into(),
                        reasoner,
                        reason,
                    }));
                }
                answers.extend(run.answer.map(|a| (reasoner, a)));
            }
            Err(e) => eprintln!(
                "warning: {} failed to run for {ontology}: {e}",
                reasoner.robot_name()
            ),
        }
    }
    recs.extend(
        compare(ontology, &answers)
            .into_iter()
            .map(Record::Comparison),
    );
    recs.extend(
        compare_types(ontology, &answers)
            .into_iter()
            .map(Record::TypeComparison),
    );
    recs
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rewritten_answers_must_be_the_same() {
        let mut before = Answer::new(true, true);
        before.subsumption("A", "B");
        let mut after = before.clone();
        assert_eq!(difference(&before, &after), None);
        // Completeness is not part of the answer.
        after.complete = false;
        assert_eq!(difference(&before, &after), None);
        after.subsumption("A", "C");
        after.unsatisfiable("U");
        assert_eq!(
            difference(&before, &after).unwrap(),
            "1 unsatisfiable classes and 1 subsumptions in one only"
        );
        assert!(difference(&before, &Answer::new(false, true)).is_some());
    }

    #[test]
    fn robot_names_match_what_robot_accepts() {
        // `robot reason --help` lists exactly these three.
        assert_eq!(Reasoner::Elk.robot_name(), "ELK");
        assert_eq!(Reasoner::HermiT.robot_name(), "HermiT");
        assert_eq!(Reasoner::JFact.robot_name(), "JFact");
    }

    #[test]
    fn parse_is_case_insensitive_and_rejects_unknown() {
        assert_eq!(Reasoner::parse("elk"), Some(Reasoner::Elk));
        assert_eq!(Reasoner::parse("HermiT"), Some(Reasoner::HermiT));
        assert_eq!(Reasoner::parse("JFACT"), Some(Reasoner::JFact));
        assert_eq!(Reasoner::parse("whelk"), None);
    }

    #[test]
    fn serialises_under_the_names_people_type() {
        // Not the derived snake_case, which would be `hermi_t`/`j_fact`.
        let names: Vec<String> = Reasoner::ALL
            .iter()
            .map(|r| serde_json::to_string(r).unwrap())
            .collect();
        assert_eq!(names, [r#""elk""#, r#""hermit""#, r#""jfact""#]);
    }

    #[test]
    fn inconsistency_is_distinguished_from_failure() {
        // Both exit non-zero; only the message tells them apart, so a
        // genuinely unsatisfiable ontology is not filed as a tool failure.
        assert_eq!(
            classify("ERROR ontology is inconsistent"),
            ReasonOutcome::Inconsistent
        );
        assert_eq!(
            classify("ERROR unsatisfiable classes found"),
            ReasonOutcome::Inconsistent
        );
        assert_eq!(
            classify("ERROR could not resolve import"),
            ReasonOutcome::Failed
        );
    }

    #[test]
    fn error_line_skips_blanks_and_truncates() {
        assert_eq!(
            first_error_line("\n\n  real message  \nsecond"),
            Some("real message".to_string())
        );
        let long = "x".repeat(500);
        assert_eq!(first_error_line(&long).unwrap().len(), 300);
        assert_eq!(first_error_line("   \n  "), None);
    }

    #[test]
    fn a_process_that_outruns_its_budget_is_killed() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .unwrap();
        let t0 = Instant::now();
        let killed = wait_or_kill(&mut child, Duration::from_millis(300)).unwrap();
        assert!(killed);
        assert!(
            t0.elapsed() < Duration::from_secs(5),
            "should not have waited for the sleep"
        );
    }

    #[test]
    fn a_process_that_finishes_in_time_is_not_killed() {
        let mut child = std::process::Command::new("true").spawn().unwrap();
        assert!(!wait_or_kill(&mut child, Duration::from_secs(10)).unwrap());
    }
}
