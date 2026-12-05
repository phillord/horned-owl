//! Declarations reach a document from anywhere in its imports closure.

use std::path::Path;

use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::ConcreteRcRDFOntology;
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::ontology::set::SetOntology;
use horned_owl::resolve::path_to_file_iri;

/// The document at `path`, checking that its whole closure parsed.
fn read_top(b: &Build<RcStr>, path: &Path) -> SetOntology<RcStr> {
    let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
        ParserConfiguration::new(b).into();
    config.common.local_only = true;

    let v: Vec<(ConcreteRcRDFOntology, _)> =
        read_to_closure(&path_to_file_iri(b, path), config).unwrap();
    for (_, incomplete) in &v {
        assert!(incomplete.is_complete(), "{incomplete:?}");
    }
    v.into_iter().next().unwrap().0.into()
}

fn object_property_assertions(o: &SetOntology<RcStr>) -> usize {
    o.iter()
        .filter(|c| matches!(c.component, Component::ObjectPropertyAssertion(_)))
        .count()
}

#[test]
fn property_declared_by_an_indirect_import() {
    let b = Build::new_rc();
    let o = read_top(
        &b,
        Path::new("src/ont/owl-rdf/withimport/import-property-indirect.owl"),
    );
    assert_eq!(object_property_assertions(&o), 1);
}

/// A document in RDF/XML whose ontology IRI is its own file IRI.
fn write(dir: &Path, name: &str, imports: &[&str], body: &str) {
    let b = Build::new_rc();
    let iri = |n: &str| path_to_file_iri(&b, &dir.join(format!("{n}.owl"))).to_string();
    let imports: String = imports
        .iter()
        .map(|i| format!("<owl:imports rdf:resource=\"{}\"/>", iri(i)))
        .collect();
    let text = format!(
        "<?xml version=\"1.0\"?>\n\
         <rdf:RDF xmlns=\"http://example.org/\" \
         xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\" \
         xmlns:owl=\"http://www.w3.org/2002/07/owl#\">\n\
         <owl:Ontology rdf:about=\"{}\">{imports}</owl:Ontology>\n\
         {body}\n\
         </rdf:RDF>\n",
        iri(name)
    );
    std::fs::write(dir.join(format!("{name}.owl")), text).unwrap();
}

/// An assertion over `property`, which the document does not declare.
fn assertion(property: &str) -> String {
    format!(
        "<owl:NamedIndividual rdf:about=\"http://example.org/i\">\
         <{property} rdf:resource=\"http://example.org/j\"/></owl:NamedIndividual>\
         <owl:NamedIndividual rdf:about=\"http://example.org/j\"/>"
    )
}

fn declaration(property: &str) -> String {
    format!("<owl:ObjectProperty rdf:about=\"http://example.org/{property}\"/>")
}

#[test]
fn imports_closure_with_cycles() {
    let dir = tempfile::tempdir().unwrap();
    let d = dir.path();
    // a imports itself, and c imports a, which imports c through b.
    write(d, "a", &["a", "b"], &(assertion("p") + &declaration("q")));
    write(d, "b", &["c", "b"], "");
    write(d, "c", &["a"], &(declaration("p") + &assertion("q")));

    let b = Build::new_rc();
    // From both ends: each uses a property that only the other declares.
    for name in ["a", "c"] {
        let o = read_top(&b, &d.join(format!("{name}.owl")));
        assert_eq!(object_property_assertions(&o), 1, "{name}");
    }
}
