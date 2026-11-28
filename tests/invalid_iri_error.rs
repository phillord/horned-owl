//! An invalid IRI (e.g. a trailing space) is rejected with an error that
//! names the IRI, and the imported document when read through a closure.

use std::io::Cursor;
use std::path::Path;

use horned_owl::error::HornedError;
use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::ConcreteRcRDFOntology;
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::ontology::set::SetOntology;
use horned_owl::resolve::path_to_file_iri;

const BAD: &str = "http://example.org/CHEBI_26195 ";
const QUOTED: &str = "\"http://example.org/CHEBI_26195 \"";
// oxrdfxml already quotes the IRI itself, with single quotes.
const RDF_QUOTED: &str = "'http://example.org/CHEBI_26195 '";

fn bad_ofn() -> String {
    format!("Ontology(<http://example.org/b>\nDeclaration(Class(<{BAD}>))\n)\n")
}

fn bad_rdfxml() -> String {
    format!(
        "<?xml version=\"1.0\"?>\n\
         <rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" \
         xmlns:owl=\"http://www.w3.org/2002/07/owl#\">\n\
         <owl:Ontology rdf:about=\"http://example.org/b\"/>\n\
         <owl:Class rdf:about=\"{BAD}\"/>\n\
         </rdf:RDF>\n"
    )
}

#[test]
fn strict_ofn_read_names_iri() {
    let b = Build::new_rc();
    let r: Result<(SetOntology<RcStr>, _), _> = horned_owl::io::ofn::reader::read(
        &mut Cursor::new(bad_ofn()),
        ParserConfiguration::new(&b),
    );
    let text = r.expect_err("invalid IRI is rejected").to_string();
    assert!(text.contains(QUOTED), "{text}");
}

#[test]
fn strict_rdfxml_read_names_iri() {
    let b = Build::new_rc();
    let r = horned_owl::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(
        &mut Cursor::new(bad_rdfxml()),
        ParserConfiguration::new(&b).into(),
    );
    let text = r.err().expect("invalid IRI is rejected").to_string();
    assert!(text.contains(RDF_QUOTED), "{text}");
}

fn closure_error(a_name: &str, a: fn(&str) -> String, b_name: &str, b: String) -> (String, String) {
    let dir = tempfile::tempdir().unwrap();
    let bld = Build::new_rc();
    let b_path = dir.path().join(b_name);
    std::fs::write(&b_path, b).unwrap();
    let b_iri = path_to_file_iri(&bld, &b_path).to_string();
    let a_path: std::path::PathBuf = Path::new(dir.path()).join(a_name);
    std::fs::write(&a_path, a(&b_iri)).unwrap();
    let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
        ParserConfiguration::new(&bld).into();
    config.common.local_only = true;
    let r: Result<Vec<(ConcreteRcRDFOntology, _)>, HornedError> =
        read_to_closure(&path_to_file_iri(&bld, &a_path), config);
    (r.err().expect("closure fails").to_string(), b_iri)
}

#[test]
fn closure_ofn_import_names_document_and_iri() {
    let (text, b_iri) = closure_error(
        "a.ofn",
        |b| format!("Ontology(<http://example.org/a>\nImport(<{b}>)\n)\n"),
        "b.ofn",
        bad_ofn(),
    );
    assert!(text.contains(&b_iri), "{text}");
    assert!(text.contains(QUOTED), "{text}");
}

#[test]
fn closure_rdfxml_import_names_document_and_iri() {
    let (text, b_iri) = closure_error(
        "a.owl",
        |b| {
            format!(
                "<?xml version=\"1.0\"?>\n\
                 <rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" \
                 xmlns:owl=\"http://www.w3.org/2002/07/owl#\">\n\
                 <owl:Ontology rdf:about=\"http://example.org/a\">\
                 <owl:imports rdf:resource=\"{b}\"/></owl:Ontology>\n</rdf:RDF>\n"
            )
        },
        "b.owl",
        bad_rdfxml(),
    );
    assert!(text.contains(&b_iri), "{text}");
    assert!(text.contains(RDF_QUOTED), "{text}");
}
