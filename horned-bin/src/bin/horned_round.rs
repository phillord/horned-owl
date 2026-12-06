use clap::App;
use clap::Arg;
use clap::ArgMatches;

use horned_bin::{
    config::{imports, parser_config, with_catalog},
    input,
};

use horned_owl::error::HornedError;
use horned_owl::model::Build;
use horned_owl::ontology::component_mapped::RcComponentMappedOntology;

use std::io::stdout;

#[allow(dead_code)]
fn main() -> Result<(), HornedError> {
    let matches = app("horned-round").get_matches();
    matcher(&matches)
}

pub(crate) fn app(name: &str) -> App<'static> {
    App::new(name)
        .version(horned_bin::version_string())
        .about("Parse and Render an OWL Ontology")
        .author("Phillip Lord")
        .arg(
            Arg::with_name("INPUT")
                .help("Sets the input file or IRI to use")
                .required(true)
                .index(1),
        )
}

pub(crate) fn matcher(matches: &ArgMatches) -> Result<(), HornedError> {
    let input = matches.value_of("INPUT").unwrap();

    let b = Build::new();
    let opened = input::open(input, &parser_config(matches, &b))?;
    let res = opened.parse(
        with_catalog(matches, &opened, parser_config(matches, &b))?,
        imports(matches),
    )?;

    match res {
        horned_owl::io::ParserOutput::OFNParser(so, pm) => {
            let amo: RcComponentMappedOntology = so.into();
            horned_owl::io::ofn::writer::write(stdout(), &amo, Some(&pm))
        }
        horned_owl::io::ParserOutput::OWXParser(so, pm) => {
            let amo: RcComponentMappedOntology = so.into();
            horned_owl::io::owx::writer::write(stdout(), &amo, Some(&pm))
        }
        horned_owl::io::ParserOutput::OMNParser(so, pm) => {
            let amo: RcComponentMappedOntology = so.into();
            horned_owl::io::omn::writer::write(stdout(), &amo, Some(&pm))
        }
        horned_owl::io::ParserOutput::OBOParser(so, pm) => {
            let amo: RcComponentMappedOntology = so.into();
            horned_owl::io::obo::writer::write(stdout(), &amo, Some(&pm))
        }
        horned_owl::io::ParserOutput::OMLParser(..) => Err(HornedError::CommandError(
            "OML cannot be written yet".to_string(),
        )),
        horned_owl::io::ParserOutput::RDFParser(rdfo, _ip) => {
            let amo: RcComponentMappedOntology = rdfo.into();
            horned_owl::io::rdf::writer::write(stdout(), &amo, None)
        }
    }?;
    // Finish off nicely
    println!();

    Ok(())
}
