use clap::App;
use clap::Arg;
use clap::ArgMatches;

use horned_bin::{
    config::{imports, parser_config, with_catalog},
    input,
};

use horned_owl::error::HornedError;
use horned_owl::model::Build;

#[allow(dead_code)]
fn main() -> Result<(), HornedError> {
    let matches = app("horned-validate").get_matches();
    matcher(&matches)
}

pub(crate) fn app(name: &str) -> App<'static> {
    App::new(name)
        .version(horned_bin::version_string())
        .about("Validates an ontology against the OWL2 specification")
        .author("Filippo De Bortoli")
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
        .ok_or_else(horned_bin::error::error_missing_input)?;

    let b = Build::new();
    let opened = input::open(input, &parser_config(matches, &b))?;
    let incomplete = opened
        .parse(
            with_catalog(matches, &opened, parser_config(matches, &b))?,
            imports(matches),
        )?
        .decompose()
        .2;

    if let Some(incomplete) = incomplete {
        horned_bin::validation::write_incomplete(incomplete);
        Err(HornedError::CommandError("Validation failed".to_string()))
    } else {
        println!("Validation was successful.");
        Ok(())
    }
}
