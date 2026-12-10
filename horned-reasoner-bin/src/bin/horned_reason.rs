use std::collections::BTreeSet;
use std::io::{self, Write};
use std::process::{Command, ExitStatus, exit};
use std::sync::OnceLock;
use std::time::Duration;

use clap::App;
use clap::Arg;
use clap::ArgMatches;
use clap::ValueSource;

use horned_bin::{
    config::{parser_app_global, parser_config, with_catalog},
    input,
};

use horned_owl::error::HornedError;
use horned_owl::model::{Build, IRI, RcStr};
use horned_reasoner::{
    Answer, Entailed, Hierarchy, Info, Load, Options, Reasoner, Session, reasoners,
};
use horned_reasoner_bin::{self as reason, Form, NO_ANSWER};

/// Set in the process that does the reasoning.
const WORKER: &str = "HORNED_REASON_WORKER";

/// How long a reasoner has to stop itself before the process is stopped.
const GRACE: Duration = Duration::from_secs(5);

fn main() {
    // The options of `horned` may be given before or after the subcommand.
    let matches = parser_app_global(app())
        .try_get_matches()
        .unwrap_or_else(|e| usage_error(e));
    matcher(&matches)
}

/// Report bad arguments: unlike clap's own exit code, [`NO_ANSWER`] cannot be
/// taken for a finding about an ontology. Help and version are not errors.
fn usage_error(error: clap::Error) -> ! {
    if !error.use_stderr() {
        error.exit();
    }
    // Nothing is left to do if stderr cannot be written.
    let _ = error.print();
    exit(NO_ANSWER)
}

fn built_in() -> Vec<Info> {
    reasoners::<RcStr>().iter().map(|r| r.info()).collect()
}

fn default_reasoner() -> &'static str {
    reason::default_reasoner(&built_in())
}

/// The version, the reasoners built in and so the licence of this binary.
fn version() -> &'static str {
    static VERSION: OnceLock<String> = OnceLock::new();
    VERSION.get_or_init(|| {
        let reasoners = built_in();
        let names: Vec<String> = reasoners
            .iter()
            .map(|r| format!("{} {}", r.name, r.version))
            .collect();
        // Asked of the reasoners linked, as Cargo may enable a reasoner for
        // this build without enabling a feature of this crate.
        let licence = match reasoners.iter().find(|r| r.licence.starts_with("AGPL")) {
            Some(r) => format!("AGPL-3.0, as this binary includes {}", r.name),
            None => "LGPL-3.0".to_string(),
        };
        format!(
            "{} (horned-owl {})\nReasoners: {}\nLicence: {licence}",
            env!("CARGO_PKG_VERSION"),
            horned_owl::VERSION,
            names.join(", ")
        )
    })
}

fn input_arg() -> Arg<'static> {
    Arg::with_name("INPUT")
        .help("Sets the input file or IRI to use; its imports are always read")
        .required(true)
        .index(1)
}

fn reasoner_args(app: App<'static>) -> App<'static> {
    app.arg(
        Arg::with_name("reasoner")
            .long("reasoner")
            .takes_value(true)
            .possible_values(built_in().iter().map(|r| r.name))
            .default_value(default_reasoner())
            .help("The reasoner to use"),
    )
    .arg(
        Arg::with_name("timeout")
            .long("timeout")
            .takes_value(true)
            .value_name("SECONDS")
            .value_parser(clap::value_parser!(u64))
            .help("The time allowed for each question put to the reasoner"),
    )
}

fn app() -> App<'static> {
    App::new("horned-reason")
        .version(version())
        .about("Reason over an ontology")
        .author("Phillip Lord")
        .subcommand_required(true)
        .arg_required_else_help(true)
        .subcommand(App::new("list").about("List the reasoners built in"))
        .subcommand(reasoner_args(
            App::new("check")
                .about("Check for consistency and unsatisfiable classes")
                .after_help(
                    "Exit codes: 0 nothing wrong found, 1 incoherent, 2 inconsistent, \
                     3 no answer",
                )
                .arg(input_arg()),
        ))
        .subcommand(reasoner_args(
            App::new("classify")
                .about("Print the class hierarchy")
                .after_help("Exit codes: 0 success, 2 inconsistent, 3 no answer")
                .arg(input_arg())
                .arg(
                    Arg::with_name("format")
                        .long("format")
                        .takes_value(true)
                        .possible_values(["tree", "tsv"])
                        .default_value("tree")
                        .help("An indented tree, or tab separated subsumptions"),
                ),
        ))
}

fn matcher(matches: &ArgMatches) -> ! {
    let code = match matches.subcommand() {
        Some(("list", _)) => {
            let mut out = vec![];
            reason::list(&built_in(), default_reasoner(), &mut out)
                .and_then(|()| print(&out))
                .map(|()| reason::OK)
                .map_err(HornedError::from)
        }
        // A reasoner can abort or panic, so it is run in another process.
        _ if std::env::var_os(WORKER).is_none() => supervise().map_err(HornedError::from),
        Some((command, matches)) => work(command, matches),
        None => unreachable!("clap requires a subcommand"),
    };
    exit(code.unwrap_or_else(|e| {
        eprintln!("Error: {e}");
        NO_ANSWER
    }))
}

/// Write to stdout, ignoring a reader that has gone, so that the exit code is
/// still that of the answer.
fn print(out: &[u8]) -> io::Result<()> {
    match io::stdout().write_all(out) {
        Err(e) if e.kind() != io::ErrorKind::BrokenPipe => Err(e),
        _ => Ok(()),
    }
}

/// Run this command again as the worker, and give its exit code.
fn supervise() -> io::Result<i32> {
    let status = Command::new(std::env::current_exe()?)
        .args(std::env::args_os().skip(1))
        .env(WORKER, "1")
        .status()?;
    Ok(exit_code(status))
}

/// The exit code of a worker, which is [`NO_ANSWER`] if it did not finish.
fn exit_code(status: ExitStatus) -> i32 {
    match status.code() {
        Some(code @ reason::OK..=NO_ANSWER) => code,
        _ => {
            eprintln!("No answer: the reasoner stopped the process ({status})");
            NO_ANSWER
        }
    }
}

fn work(command: &str, matches: &ArgMatches) -> Result<i32, HornedError> {
    let name = matches
        .value_of("reasoner")
        .expect("reasoner has a default");
    let reasoner: Box<dyn Reasoner<RcStr>> = reasoners()
        .into_iter()
        .find(|r| r.info().name == name)
        .ok_or_else(|| HornedError::CommandError(format!("No reasoner named {name}")))?;
    if matches.value_source("reasoner") == Some(ValueSource::DefaultValue)
        && let Some(warning) = reason::fallback_warning(&reasoner.info())
    {
        eprintln!("{warning}");
    }
    let options = Options {
        time_limit: matches
            .get_one::<u64>("timeout")
            .map(|&s| Duration::from_secs(s)),
    };

    let input = matches
        .value_of("INPUT")
        .ok_or_else(horned_bin::error::error_missing_input)?;
    let b = Build::new();
    let opened = input::open(input, &parser_config(matches, &b))?;
    let ontology = reason::closure(
        &opened,
        with_catalog(matches, &opened, parser_config(matches, &b))?,
    )?;

    let session = match bounded(&options, || reasoner.load(ontology, &options)) {
        Ok(session) => session,
        Err(failure) => {
            eprintln!("No answer: {name}: {failure}");
            return Ok(NO_ANSWER);
        }
    };
    let mut session = Bounded(session, options);

    let (mut out, mut err) = (vec![], vec![]);
    let code = match command {
        "check" => reason::check(name, &mut session, &mut out, &mut err)?,
        "classify" => {
            let form = match matches.value_of("format") {
                Some("tsv") => Form::Tsv,
                _ => Form::Tree,
            };
            reason::classify(name, &mut session, form, &mut out, &mut err)?
        }
        _ => unreachable!("clap guarantees a registered subcommand"),
    };
    io::stderr().write_all(&err)?;
    print(&out)?;
    Ok(code)
}

/// Run `f`, ending the process if it overruns the time limit: not every
/// reasoner stops itself.
fn bounded<T>(options: &Options, f: impl FnOnce() -> T) -> T {
    let expired = || {
        eprintln!("No answer: timed out");
        exit(NO_ANSWER)
    };
    reason::watched(
        options.time_limit.map(|t| t.saturating_add(GRACE)),
        expired,
        f,
    )
}

/// A session each of whose questions is [`bounded`].
struct Bounded(Box<dyn Session<RcStr>>, Options);

impl Session<RcStr> for Bounded {
    fn consistency(&mut self) -> Answer<bool> {
        bounded(&self.1, || self.0.consistency())
    }

    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<IRI<RcStr>>>> {
        bounded(&self.1, || self.0.unsatisfiable())
    }

    fn classify(&mut self) -> Answer<Entailed<Hierarchy<RcStr>>> {
        bounded(&self.1, || self.0.classify())
    }
}

#[cfg(all(test, unix))]
mod tests {
    use std::os::unix::process::ExitStatusExt;

    use super::*;

    #[test]
    fn a_worker_that_did_not_finish_is_no_answer() {
        // As from wait(2): the exit code in the high byte, or the signal.
        for code in 0..=3 {
            assert_eq!(exit_code(ExitStatus::from_raw(code << 8)), code);
        }
        for raw in [101 << 8, 6, 9, 11] {
            assert_eq!(exit_code(ExitStatus::from_raw(raw)), NO_ANSWER);
        }
    }
}
