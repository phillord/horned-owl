//! The reasoners built in through `horned-reasoner`, each run in a worker
//! process: they can panic, abort or exhaust memory, and none bounds its own
//! time or memory reliably.
//!
//! The worker is this program's `reason-worker` command. It reads the same
//! imports closure ROBOT does and writes a [`Response`].

use crate::compare::{Answer, Types};
use crate::model::{Completeness, ReasonOutcome, Reasoner};
use crate::reason::{
    Backend, Completion, Input, Run, first_error_line, outcome_of, signalled, temp_dir,
    wait_or_kill,
};
use horned_owl::io::{InputFormat, ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::{Build, IRI, RcStr};
use horned_owl::resolve::path_to_file_iri;
use horned_reasoner::{
    Entailed, Failure, Hierarchy, Load, Options, Reason, Signature, Task, read_closure,
};
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitStatus, Stdio};
use std::time::{Duration, Instant};

/// How many reasons for incompleteness are kept for one answer.
const REASONS: usize = 20;

/// What a worker says.
#[derive(Serialize, Deserialize, Debug, PartialEq)]
pub enum Response {
    Answered {
        version: String,
        completeness: Completeness,
        reasons: Vec<String>,
        consistent: bool,
        unsatisfiable: Vec<String>,
        subsumptions: Vec<(String, String)>,
        types: Realisation,
        cpu_ms: Option<u64>,
        peak_mb: Option<u64>,
    },
    Failed {
        outcome: ReasonOutcome,
        error: String,
    },
}

/// How far a worker got with the types of individuals.
#[derive(Serialize, Deserialize, Debug, PartialEq)]
pub enum Realisation {
    /// Not asked: there are no individuals, the ontology is inconsistent, or
    /// the reasoner does not realise.
    NotAsked,
    /// Asked and not yet answered. What a worker that dies realising leaves.
    Pending,
    Done {
        complete: bool,
        types: Vec<(String, String)>,
    },
    Failed(String),
}

/// The name `horned-reasoner` knows a built-in reasoner by.
fn adapter_name(reasoner: Reasoner) -> Option<&'static str> {
    match reasoner {
        Reasoner::PelletRs => Some("pellet"),
        Reasoner::Rustdl => Some("rustdl"),
        Reasoner::WhelkRs => Some("whelk"),
        Reasoner::Structural => Some("structural"),
        Reasoner::Elk | Reasoner::HermiT | Reasoner::JFact => None,
    }
}

pub(crate) fn adapter(
    reasoner: Reasoner,
) -> anyhow::Result<Box<dyn horned_reasoner::Reasoner<RcStr>>> {
    let name = adapter_name(reasoner);
    horned_reasoner::reasoners::<RcStr>()
        .into_iter()
        .find(|r| Some(r.info().name) == name)
        .ok_or_else(|| match reasoner {
            Reasoner::PelletRs => {
                anyhow::anyhow!("pellet-rs needs horned-corpus built with --features pellet")
            }
            _ => anyhow::anyhow!("{} is not built in", reasoner.robot_name()),
        })
}

/// A built-in reasoner, in a worker process of its own.
pub struct BuiltIn {
    reasoner: Reasoner,
    worker: PathBuf,
    /// Bytes the worker may allocate.
    memory: u64,
}

impl BuiltIn {
    /// A backend whose workers are this program.
    pub fn new(reasoner: Reasoner, memory: u64) -> anyhow::Result<Self> {
        adapter(reasoner)?;
        Ok(BuiltIn {
            reasoner,
            worker: std::env::current_exe()?,
            memory,
        })
    }
}

/// Start `command` in a process group of its own, able to allocate `memory`
/// bytes. As a terminal's signals do not reach that group, it is also killed
/// if this process goes.
fn confine(command: &mut Command, memory: u64) {
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        command.process_group(0);
        // SAFETY: setrlimit and prctl are async-signal-safe.
        unsafe {
            command.pre_exec(move || {
                // Not RLIMIT_AS, which also counts what is only reserved.
                let limit = libc::rlimit {
                    rlim_cur: memory as libc::rlim_t,
                    rlim_max: memory as libc::rlim_t,
                };
                if libc::setrlimit(libc::RLIMIT_DATA, &limit) != 0 {
                    return Err(std::io::Error::last_os_error());
                }
                #[cfg(target_os = "linux")]
                libc::prctl(libc::PR_SET_PDEATHSIG, libc::SIGKILL);
                Ok(())
            });
        }
    }
    #[cfg(not(unix))]
    let _ = (command, memory);
}

/// Why a worker that gave no response died, from what it wrote.
fn death(log: &str) -> (Option<ReasonOutcome>, Option<String>) {
    if let Some(line) = log.lines().find(|l| l.contains("memory allocation of")) {
        return (Some(ReasonOutcome::OutOfMemory), Some(line.to_string()));
    }
    // A panic message is on the line after the one saying where it was.
    let mut lines = log.lines().skip_while(|l| !l.contains("panicked at"));
    let message = match lines.next() {
        Some(at) => {
            // The thread's number differs from run to run.
            let at = at.split_once("panicked at").map_or(at, |(_, at)| at);
            let what = lines.next().unwrap_or_default();
            Some(
                format!("panicked at{at} {what}")
                    .chars()
                    .take(300)
                    .collect(),
            )
        }
        None => log
            .lines()
            .find(|l| l.contains("overflowed its stack"))
            .map(str::to_string)
            .or_else(|| first_error_line(log)),
    };
    (None, message)
}

/// How a worker process ended.
pub(crate) struct Exit {
    pub(crate) timed_out: bool,
    pub(crate) elapsed_ms: u64,
    status: ExitStatus,
    log: PathBuf,
}

impl Exit {
    pub(crate) fn success(&self) -> bool {
        self.status.success()
    }

    /// Why a worker that gave no response died.
    pub(crate) fn death(&self) -> (ReasonOutcome, Option<String>) {
        let log =
            String::from_utf8_lossy(&std::fs::read(&self.log).unwrap_or_default()).into_owned();
        let (outcome, error) = death(&log);
        let outcome = outcome
            .or_else(|| signalled(self.status))
            .unwrap_or(ReasonOutcome::Crashed);
        (outcome, error.or_else(|| Some(self.status.to_string())))
    }
}

/// Run a worker command of this program, writing its diagnostics in `dir`,
/// for at most `timeout` and with `memory` bytes.
pub(crate) fn run_worker(
    mut command: Command,
    dir: &Path,
    timeout: Duration,
    memory: u64,
) -> anyhow::Result<Exit> {
    // To a file, not a pipe, as the child is only polled.
    let log = dir.join("worker.log");
    command
        .env_remove("RUST_BACKTRACE")
        .stdout(Stdio::null())
        .stderr(std::fs::File::create(&log)?);
    confine(&mut command, memory);

    let t0 = Instant::now();
    let mut child = command.spawn()?;
    let timed_out = wait_or_kill(&mut child, timeout)?;
    let elapsed_ms = t0.elapsed().as_millis() as u64;
    Ok(Exit {
        timed_out,
        elapsed_ms,
        status: child.wait()?,
        log,
    })
}

impl Backend for BuiltIn {
    fn reasoner(&self) -> Reasoner {
        self.reasoner
    }

    fn run(&self, input: &Input, timeout: Duration) -> anyhow::Result<Run> {
        let dir = temp_dir()?;
        let source = dir.join(format!("input.{}", input.ext));
        let output = dir.join("response.json");
        std::fs::write(&source, input.bytes)?;

        let mut command = Command::new(&self.worker);
        command
            .arg("reason-worker")
            .arg(self.reasoner.robot_name())
            .arg(&source)
            .arg(&output);
        let exit = run_worker(command, &dir, timeout, self.memory)?;

        let response = std::fs::read(&output)
            .ok()
            .and_then(|bytes| serde_json::from_slice::<Response>(&bytes).ok());
        let finished = !exit.timed_out && exit.success();
        let mut run = Run {
            outcome: ReasonOutcome::Timeout,
            elapsed_ms: exit.elapsed_ms,
            error: None,
            answer: None,
            completeness: None,
            unrealised: None,
        };
        match response {
            Some(Response::Answered {
                version,
                completeness,
                reasons,
                consistent,
                unsatisfiable,
                subsumptions,
                types,
                cpu_ms,
                peak_mb,
            }) if finished || types == Realisation::Pending => {
                let mut answer = Answer::new(consistent, completeness == Completeness::Complete);
                for class in &unsatisfiable {
                    answer.unsatisfiable(class);
                }
                for (sub, sup) in &subsumptions {
                    answer.subsumption(sub, sup);
                }
                match types {
                    Realisation::NotAsked => (),
                    Realisation::Pending => {
                        run.unrealised = Some(if exit.timed_out {
                            "timed out".into()
                        } else {
                            let (outcome, error) = exit.death();
                            error.unwrap_or_else(|| format!("{outcome:?}"))
                        });
                    }
                    Realisation::Done { complete, types } => {
                        let mut of = Types::new(complete);
                        for (individual, class) in &types {
                            of.instance(individual, class);
                        }
                        answer.types = Some(of);
                    }
                    Realisation::Failed(error) => run.unrealised = Some(error),
                }
                run.outcome = outcome_of(&answer);
                run.answer = Some(answer);
                run.completeness = Some(Completion {
                    version,
                    completeness,
                    reasons,
                    cpu_ms,
                    peak_mb,
                });
            }
            _ if exit.timed_out => (),
            Some(Response::Failed { outcome, error }) => {
                run.outcome = outcome;
                run.error = Some(error);
            }
            _ => (run.outcome, run.error) = exit.death(),
        }

        let _ = std::fs::remove_dir_all(&dir);
        Ok(run)
    }
}

/// The imports closure of the file `input`, whose extension names its syntax.
fn read(input: &Path) -> Result<horned_owl::ontology::set::SetOntology<RcStr>, String> {
    let build = Build::new_rc();
    let mut config = ParserConfiguration::new(&build);
    let mut rdf = None;
    match input.extension().and_then(|e| e.to_str()) {
        Some("ofn") => config.input_format = Some(InputFormat::OFN),
        Some("owx") => config.input_format = Some(InputFormat::OWX),
        Some("omn") => config.input_format = Some(InputFormat::OMN),
        Some("obo") => config.input_format = Some(InputFormat::OBO),
        Some("ttl") => rdf = Some(oxrdfio::RdfFormat::Turtle),
        _ => rdf = Some(oxrdfio::RdfFormat::RdfXml),
    }
    let mut config: RDFParserConfiguration<RcStr, _> = config.into();
    config.format = rdf;
    read_closure(&path_to_file_iri(&build, input), config).map_err(|e| e.to_string())
}

/// Every direct and equivalent pair, over every member of each node.
fn pairs(hierarchy: &Hierarchy<RcStr>) -> Vec<(String, String)> {
    let equivalent = hierarchy.nodes().map(|n| (n, n));
    let mut pairs = Vec::new();
    for (sub, sup) in equivalent.chain(hierarchy.direct()) {
        for s in sub {
            for p in sup.iter().filter(|&p| p != s) {
                pairs.push((s.to_string(), p.to_string()));
            }
        }
    }
    pairs
}

fn failed(failure: Failure) -> Response {
    let outcome = match failure {
        Failure::NotSupported | Failure::Declined(_) => ReasonOutcome::Declined,
        Failure::GaveUp(_) => ReasonOutcome::GaveUp,
        Failure::Timeout => ReasonOutcome::Timeout,
        Failure::OutOfMemory => ReasonOutcome::OutOfMemory,
        Failure::Crashed(_) => ReasonOutcome::Crashed,
        Failure::Input(_) => ReasonOutcome::Failed,
    };
    Response::Failed {
        outcome,
        error: failure.to_string().chars().take(300).collect(),
    }
}

/// Write `response` to `output`, whole or not at all.
fn write(response: &Response, output: &Path) -> anyhow::Result<()> {
    let partial = output.with_extension("part");
    std::fs::write(&partial, serde_json::to_vec(response)?)?;
    std::fs::rename(partial, output)?;
    Ok(())
}

/// The response for `input`. Before it asks for types, what it has so far is
/// written to `output`.
fn respond(reasoner: Reasoner, input: &Path, output: &Path) -> anyhow::Result<Response> {
    let adapter = adapter(reasoner)?;
    let ontology = match read(input) {
        Ok(ontology) => ontology,
        Err(e) => {
            return Ok(Response::Failed {
                outcome: ReasonOutcome::Failed,
                error: e.chars().take(300).collect(),
            });
        }
    };
    let realise = adapter.info().tasks.contains(&Task::Realise)
        && !Signature::of(&ontology).individuals.is_empty();
    let mut session = match adapter.load(ontology, &Options::default()) {
        Ok(session) => session,
        Err(failure) => return Ok(failed(failure)),
    };
    let reply = match session.classify() {
        Ok(reply) => reply,
        Err(failure) => return Ok(failed(failure)),
    };

    let (completeness, reasons) = match reply.completeness {
        horned_reasoner::Completeness::Complete => (Completeness::Complete, vec![]),
        horned_reasoner::Completeness::Unknown => (Completeness::Unknown, vec![]),
        horned_reasoner::Completeness::Incomplete(reasons) => {
            let reasons = reasons
                .iter()
                .take(REASONS)
                .map(|r| match r {
                    Reason::Dropped(what) => format!("left out: {what}"),
                    Reason::Abandoned(what) => format!("abandoned: {what}"),
                })
                .map(|r| r.chars().take(200).collect())
                .collect();
            (Completeness::Incomplete, reasons)
        }
    };
    let (consistent, unsatisfiable, subsumptions) = match &reply.value {
        Entailed::Everything => (false, vec![], vec![]),
        Entailed::Only(h) => (
            true,
            h.unsatisfiable().iter().map(IRI::to_string).collect(),
            pairs(h),
        ),
    };
    let response = |types| Response::Answered {
        version: adapter.info().version.to_string(),
        completeness,
        reasons: reasons.clone(),
        consistent,
        unsatisfiable: unsatisfiable.clone(),
        subsumptions: subsumptions.clone(),
        types,
        cpu_ms: cpu_ms(),
        peak_mb: peak_mb(),
    };
    if !(realise && consistent) {
        return Ok(response(Realisation::NotAsked));
    }
    write(&response(Realisation::Pending), output)?;
    let types = match session.realise() {
        Ok(reply) => match reply.value {
            // Found inconsistent only here, so there is nothing to compare.
            Entailed::Everything => Realisation::NotAsked,
            Entailed::Only(types) => Realisation::Done {
                complete: reply.completeness == horned_reasoner::Completeness::Complete,
                types: types
                    .iter()
                    .flat_map(|(i, of)| of.iter().map(|c| (i.to_string(), c.to_string())))
                    .collect(),
            },
        },
        Err(failure) => Realisation::Failed(failure.to_string().chars().take(300).collect()),
    };
    Ok(response(types))
}

/// CPU time this process has used.
fn cpu_ms() -> Option<u64> {
    #[cfg(unix)]
    {
        // SAFETY: getrusage only writes the structure it is given.
        let mut usage: libc::rusage = unsafe { std::mem::zeroed() };
        if unsafe { libc::getrusage(libc::RUSAGE_SELF, &mut usage) } != 0 {
            return None;
        }
        let ms = |t: libc::timeval| t.tv_sec as u64 * 1000 + t.tv_usec as u64 / 1000;
        Some(ms(usage.ru_utime) + ms(usage.ru_stime))
    }
    #[cfg(not(unix))]
    None
}

/// The peak resident memory of this process. Not `ru_maxrss`, which Linux
/// carries over from the parent.
fn peak_mb() -> Option<u64> {
    let status = std::fs::read_to_string("/proc/self/status").ok()?;
    let kib = status.lines().find_map(|l| l.strip_prefix("VmHWM:"))?;
    let kib: u64 = kib.trim().strip_suffix(" kB")?.parse().ok()?;
    Some(kib / 1024)
}

/// Classify `input` with a built-in reasoner, and realise any individuals,
/// writing a [`Response`] to `output`.
pub fn work(reasoner: Reasoner, input: &Path, output: &Path) -> anyhow::Result<()> {
    write(&respond(reasoner, input, output)?, output)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pairs_cover_every_member_of_a_node() {
        let build = Build::new_rc();
        let iri = |s: &str| build.iri(s);
        let hierarchy = Hierarchy::new(
            iri("top"),
            iri("bottom"),
            [],
            [("a", "b"), ("b", "a"), ("c", "a")].map(|(s, p)| (iri(s), iri(p))),
            [],
        );
        let found = pairs(&hierarchy);
        for (sub, sup) in [("a", "b"), ("b", "a"), ("c", "a"), ("c", "b")] {
            assert!(found.contains(&(sub.into(), sup.into())), "{sub} {sup}");
        }
        assert!(!found.contains(&("c".into(), "top".into())));
    }

    #[test]
    fn deaths_are_told_apart() {
        assert_eq!(
            death("memory allocation of 64 bytes failed\n").0,
            Some(ReasonOutcome::OutOfMemory)
        );
        assert_eq!(
            death("thread 'main' (7) panicked at src/a.rs:1:2:\nboom\nnote: x\n"),
            (None, Some("panicked at src/a.rs:1:2: boom".into()))
        );
        assert_eq!(
            death("\nthread 'main' has overflowed its stack\n").1,
            Some("thread 'main' has overflowed its stack".into())
        );
    }
}
