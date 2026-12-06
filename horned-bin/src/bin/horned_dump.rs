use clap::App;
use clap::Arg;
use clap::ArgMatches;

use horned_bin::{
    config::{imports, parser_config, with_catalog},
    input,
};

use horned_owl::{error::HornedError, model::Build, ontology::set::SetOntology};

use std::collections::HashMap;

#[allow(dead_code)]
fn main() -> Result<(), HornedError> {
    let matches = app("horned-dump").get_matches();
    matcher(&matches)
}

pub(crate) fn app(name: &str) -> App<'static> {
    App::new(name)
        .version(horned_bin::version_string())
        .about("Parse an OWL File and dump the data structures")
        .author("Phillip Lord")
        .arg(
            Arg::with_name("INPUT")
                .help("Sets the input file or IRI to use")
                .required(true)
                .index(1),
        )
        .arg(Arg::with_name("incomplete").long("incomplete").short('l'))
}

pub(crate) fn matcher(matches: &ArgMatches) -> Result<(), HornedError> {
    let input = matches
        .value_of("INPUT")
        .ok_or_else(|| HornedError::CommandError("A file name must be specified".to_string()))?;

    let b = Build::new();
    let opened = input::open(input, &parser_config(matches, &b))?;
    let r = opened.parse(
        with_catalog(matches, &opened, parser_config(matches, &b))?,
        imports(matches),
    )?;

    match r {
        horned_owl::io::ParserOutput::OFNParser(ont, map) => {
            let hash_map: HashMap<&String, &String> = map.mappings().collect();
            println!("Ontology:\n{ont:#?}\n\nMapping:\n{hash_map:#?}");
            Ok(())
        }
        horned_owl::io::ParserOutput::OWXParser(ont, map) => {
            let hash_map: HashMap<&String, &String> = map.mappings().collect();
            println!("Ontology:\n{ont:#?}\n\nMapping:\n{hash_map:#?}");
            Ok(())
        }
        horned_owl::io::ParserOutput::OMNParser(ont, map) => {
            let hash_map: HashMap<&String, &String> = map.mappings().collect();
            println!("Ontology:\n{ont:#?}\n\nMapping:\n{hash_map:#?}");
            Ok(())
        }
        horned_owl::io::ParserOutput::OBOParser(ont, map) => {
            let hash_map: HashMap<&String, &String> = map.mappings().collect();
            println!("Ontology:\n{ont:#?}\n\nMapping:\n{hash_map:#?}");
            Ok(())
        }
        horned_owl::io::ParserOutput::OMLParser(ont, map) => {
            let hash_map: HashMap<&String, &String> = map.mappings().collect();
            println!("Ontology:\n{ont:#?}\n\nMapping:\n{hash_map:#?}");
            Ok(())
        }
        horned_owl::io::ParserOutput::RDFParser(ont, inc) => {
            if !matches.is_present("incomplete") {
                let so: SetOntology<_> = ont.into();
                println!("Ontology:\n{so:#?}");
            }

            println!("Incomplete Parse:\n{inc:#?}");
            Ok(())
        }
    }
}
