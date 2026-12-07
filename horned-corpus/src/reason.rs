//! Reasoning over the corpus, and comparing what the reasoners say.
//!
//! Each reasoner is reached through a [`Backend`]. The only backends here are
//! the OWL API reasoners in a pinned ROBOT release (see [`crate::robot`]), so
//! each ontology costs a JVM startup per reasoner. That is a large fixed
//! overhead, and it means the timings are only fair *against each other*.

use crate::compare::{Answer, compare};
use crate::model::{ReasonOutcome, ReasonResult, Reasoner, Record};
use crate::robot::{Classifier, parse_classification};
use std::sync::Arc;
use std::time::{Duration, Instant};

impl Reasoner {
    /// The name ROBOT knows this reasoner by.
    pub fn robot_name(self) -> &'static str {
        match self {
            Reasoner::Elk => "ELK",
            Reasoner::HermiT => "HermiT",
            Reasoner::JFact => "JFact",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.to_ascii_lowercase().as_str() {
            "elk" => Some(Reasoner::Elk),
            "hermit" => Some(Reasoner::HermiT),
            "jfact" => Some(Reasoner::JFact),
            _ => None,
        }
    }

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
}

/// A way of running one reasoner.
pub trait Backend: Sync {
    fn reasoner(&self) -> Reasoner;

    /// Reason over `input`, giving up after `timeout`.
    fn run(&self, input: &Input, timeout: Duration) -> anyhow::Result<Run>;
}

/// The backend for each of `reasoners`.
pub fn backends(reasoners: &[Reasoner]) -> anyhow::Result<Vec<Box<dyn Backend>>> {
    let classifier = Arc::new(Classifier::compile()?);
    Ok(reasoners
        .iter()
        .map(|&reasoner| match reasoner {
            Reasoner::Elk | Reasoner::HermiT | Reasoner::JFact => Box::new(Robot {
                reasoner,
                classifier: classifier.clone(),
            })
                as Box<dyn Backend>,
        })
        .collect())
}

/// A unique scratch directory for one reasoning call.
///
/// An atomic counter rather than a timestamp, for the same reason
/// `profile::temp_dir` uses one: the sweep runs across rayon workers that
/// share a PID, and timestamp-based names collided in practice, with two
/// concurrent calls corrupting each other's files.
fn temp_dir() -> anyhow::Result<std::path::PathBuf> {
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
    if s.contains("inconsistent") || s.contains("unsatisfiable") {
        ReasonOutcome::Inconsistent
    } else {
        ReasonOutcome::Failed
    }
}

/// First non-empty line of the diagnostics, truncated -- enough to
/// group failures by cause without carrying a JVM stack trace per ontology
/// into the results file.
fn first_error_line(stderr: &str) -> Option<String> {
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
        let (outcome, error, answer) = if timed_out {
            (ReasonOutcome::Timeout, None, None)
        } else {
            match parse_classification(&read(&output)) {
                Some(Ok(a)) if status.success() => {
                    let outcome = if a.consistent && a.unsatisfiable.is_empty() {
                        ReasonOutcome::Ok
                    } else {
                        ReasonOutcome::Inconsistent
                    };
                    (outcome, None, Some(a))
                }
                Some(Err(e)) => (classify(&e), Some(e), None),
                _ => {
                    let log = read(&log);
                    (classify(&log), first_error_line(&log), None)
                }
            }
        };

        let _ = std::fs::remove_dir_all(&dir);
        Ok(Run {
            outcome,
            elapsed_ms,
            error,
            answer,
        })
    }
}

/// Wait for `child`, killing it if it outruns `timeout`. Returns whether it
/// was killed.
///
/// A poll loop rather than a crate: `wait_timeout` would be one more
/// dependency for twenty lines, and the poll interval only bounds how long
/// a finished process goes unnoticed, which against multi-second JVM starts
/// is immaterial.
fn wait_or_kill(child: &mut std::process::Child, timeout: Duration) -> anyhow::Result<bool> {
    let start = Instant::now();
    loop {
        if child.try_wait()?.is_some() {
            return Ok(false);
        }
        if start.elapsed() >= timeout {
            let _ = child.kill();
            let _ = child.wait();
            return Ok(true);
        }
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// Read one ontology, run every backend over it and compare their answers.
///
/// Returns the usual `Record::Source`, one `Record::Reason` per backend, then
/// the `Record::Comparison`s. The source read is horned-owl's, purely to
/// report what this crate makes of the file and to skip ontologies it cannot
/// read at all; the backends are given the original bytes.
pub fn reason_bytes(
    ontology: &str,
    bytes: &[u8],
    backends: &[Box<dyn Backend>],
    timeout: Duration,
) -> Vec<Record> {
    let mut recs = Vec::new();
    let sfmt = crate::detect::detect(bytes);
    let Ok(_src) = crate::roundtrip::read_for_sweep(ontology, bytes, sfmt, &mut recs) else {
        return recs;
    };

    let input = Input {
        bytes,
        ext: crate::roundtrip::robot_ext(sfmt),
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
                    inferred_axioms: None,
                    error: run.error,
                }));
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
    recs
}

#[cfg(test)]
mod tests {
    use super::*;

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
