//! Imports with no local equivalent are errors that name the import.

use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::ConcreteRcRDFOntology;
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::resolve::path_to_file_iri;

const IMPORTS: [&str; 4] = ["http://example.org", "http://example.org/", "urn:x:y", "foo"];

fn check(name: &str, document: fn(&str) -> String) {
    for import in IMPORTS {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().join(name);
        std::fs::write(&root, document(import)).unwrap();

        let b = Build::new_rc();
        let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
            ParserConfiguration::new(&b).into();
        config.common.local_only = true;
        let result: Result<Vec<(ConcreteRcRDFOntology, _)>, _> =
            read_to_closure(&path_to_file_iri(&b, &root), config);

        let text = result.expect_err(import).to_string();
        assert!(text.contains(import), "{import}: {text}");
        // Only OWL/XML passes a relative import on to the resolver; the
        // other parsers reject it.
        if import != "foo" || name == "a.owx" {
            assert!(text.contains("local-only"), "{import}: {text}");
        }
    }
}

#[test]
fn ofn() {
    check("a.ofn", |i| {
        format!("Ontology(<http://example.org/doc>\nImport(<{i}>)\n)\n")
    });
}

#[test]
fn omn() {
    check("a.omn", |i| {
        format!("Ontology: <http://example.org/doc>\nImport: <{i}>\n")
    });
}

#[test]
fn owx() {
    check("a.owx", |i| {
        format!(
            "<?xml version=\"1.0\"?>\n\
             <Ontology xmlns=\"http://www.w3.org/2002/07/owl#\" \
             ontologyIRI=\"http://example.org/doc\">\n\
             <Import>{i}</Import>\n\
             </Ontology>\n"
        )
    });
}

#[test]
fn rdfxml() {
    check("a.owl", |i| {
        format!(
            "<?xml version=\"1.0\"?>\n\
             <rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" \
             xmlns:owl=\"http://www.w3.org/2002/07/owl#\">\n\
             <owl:Ontology rdf:about=\"http://example.org/doc\">\
             <owl:imports rdf:resource=\"{i}\"/></owl:Ontology>\n\
             </rdf:RDF>\n"
        )
    });
}
