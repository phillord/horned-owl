use clap::App;
use clap::Arg;
use clap::ArgMatches;

use horned_bin::{config::parser_config, materialize};

use horned_owl::error::HornedError;
use horned_owl::model::Build;

#[allow(dead_code)]
fn main() -> Result<(), HornedError> {
    let matches = app("horned-materialize").get_matches();
    matcher(&matches)
}

pub(crate) fn app(name: &str) -> App<'static> {
    App::new(name)
        .version(horned_bin::version_string())
        .about("Parse an OWL file and download all the imports.")
        .author("Phillip Lord")
        .arg(
            Arg::with_name("INPUT")
                .help("Sets the input file or IRI to use")
                .required(true)
                .index(1),
        )
}

pub(crate) fn matcher(matches: &ArgMatches) -> Result<(), HornedError> {
    let input = matches
        .value_of("INPUT")
        .ok_or_else(|| HornedError::CommandError("Command requires a file argument".to_string()))?;

    let b = Build::new();
    let v = materialize(input, parser_config(matches, &b))?;

    println!("Materialized");
    for i in v {
        println!("\t{i:?}");
    }

    Ok(())
}
