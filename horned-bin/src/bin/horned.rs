use std::env::consts::EXE_SUFFIX;
use std::ffi::OsString;
use std::io::ErrorKind;
use std::process::{Command, exit};

use clap::App;
use clap::ArgMatches;

use horned_owl::error::HornedError;

mod horned_big;
mod horned_compare;
mod horned_convert;
mod horned_dump;
mod horned_materialize;
mod horned_parse;
mod horned_profile;
mod horned_round;
mod horned_summary;
mod horned_triples;
mod horned_unparsed;
mod horned_validate;

/// The subcommand that is a program of its own, `horned-reason`.
const REASON: &str = "reason";

/// The exit code of `horned-reason` when it has no answer.
const NO_ANSWER: i32 = 3;

fn main() -> Result<(), HornedError> {
    let mut args: Vec<OsString> = std::env::args_os().skip(1).collect();
    if let Some(at) = subcommand_at(&app(), &args)
        && args[at] == REASON
    {
        args.remove(at);
        exit(run_program("horned-reason", &args));
    }
    matcher(app().get_matches())
}

/// Where the subcommand is in `args`: the first which is neither an option nor
/// the value of one.
fn subcommand_at(app: &App, args: &[OsString]) -> Option<usize> {
    let takes_value = |arg: &str| {
        app.get_arguments()
            .any(|a| a.is_takes_value_set() && a.get_long() == arg.strip_prefix("--"))
    };
    let mut value = false;
    args.iter().position(|arg| {
        let arg = arg.to_string_lossy();
        let found = !value && !arg.starts_with('-');
        value = !value && takes_value(&arg);
        found
    })
}

/// Run `name`, from beside this program or else from the path, and give its
/// exit code.
fn run_program(name: &str, args: &[OsString]) -> i32 {
    let beside = std::env::current_exe()
        .ok()
        .map(|exe| exe.with_file_name(format!("{name}{EXE_SUFFIX}")))
        .filter(|path| path.is_file());
    let program = beside.unwrap_or_else(|| name.into());
    match Command::new(program).args(args).status() {
        Ok(status) => status.code().unwrap_or(NO_ANSWER),
        Err(e) if e.kind() == ErrorKind::NotFound => {
            eprintln!(
                "Error: this command needs {name}, which is not installed: \
                 it comes with the horned-reasoner-bin crate"
            );
            NO_ANSWER
        }
        Err(e) => {
            eprintln!("Error: cannot run {name}: {e}");
            NO_ANSWER
        }
    }
}

fn app() -> App<'static> {
    horned_bin::config::parser_app_global(
        App::new("horned")
            .version(horned_bin::version_string())
            .about("Command Line tools for OWL Ontologies")
            .author("Filippo De Bortoli <filippo.de_bortoli@tu-dresden.de>,\nPhillip Lord <phillip.lord@newcastle.ac.uk ")
            .subcommand_required(true)
            .arg_required_else_help(true),
    )
    .subcommand(horned_big::app("big"))
    .subcommand(horned_compare::app("compare"))
    .subcommand(horned_convert::app("convert"))
    .subcommand(horned_dump::app("dump"))
    .subcommand(horned_materialize::app("materialize"))
    .subcommand(horned_parse::app("parse"))
    .subcommand(horned_profile::app("profile"))
    // Listed for the help: `main` runs it before the arguments are parsed.
    .subcommand(App::new(REASON).about("Reason over an ontology, with horned-reason"))
    .subcommand(horned_round::app("round"))
    .subcommand(horned_summary::app("summary"))
    .subcommand(horned_triples::app("triples"))
    .subcommand(horned_unparsed::app("unparsed"))
    .subcommand(horned_validate::app("validate"))
}

fn matcher(matches: ArgMatches) -> Result<(), HornedError> {
    if let Some((name, submatches)) = matches.subcommand() {
        match name {
            "big" => horned_big::matcher(submatches),
            "compare" => horned_compare::matcher(submatches),
            "convert" => horned_convert::matcher(submatches),
            "dump" => horned_dump::matcher(submatches),
            "materialize" => horned_materialize::matcher(submatches),
            "parse" => horned_parse::matcher(submatches),
            "profile" => horned_profile::matcher(submatches),
            "round" => horned_round::matcher(submatches),
            "summary" => horned_summary::matcher(submatches),
            "triples" => horned_triples::matcher(submatches),
            "unparsed" => horned_unparsed::matcher(submatches),
            "validate" => horned_validate::matcher(submatches),
            _ => unreachable!("clap guarantees name is one of the registered subcommands"),
        }
    } else {
        Ok(())
    }
}
