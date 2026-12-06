//! A document imported by an IRI that is neither its ontology IRI nor its
//! version IRI is accepted, and that IRI is an alias of the document.

use std::path::Path;
use std::rc::Rc;

use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::ConcreteRcRDFOntology;
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::resolve::path_to_file_iri;

struct Docs {
    dir: tempfile::TempDir,
    build: Build<RcStr>,
}

impl Docs {
    fn new() -> Self {
        Docs {
            dir: tempfile::tempdir().unwrap(),
            build: Build::new_rc(),
        }
    }

    /// Write `name.ofn`, declaring ontology `http://example.org/name`, the
    /// classes `name`, and importing each of `imports`.
    fn add(&self, name: &str, imports: &[&str]) {
        let imps: String = imports.iter().map(|i| format!("Import(<{i}>)\n")).collect();
        let text = format!(
            "Ontology(<http://example.org/{name}>\n{imps}\
             Declaration(Class(<http://example.org/{name}#C>))\n)\n"
        );
        std::fs::write(self.dir.path().join(format!("{name}.ofn")), text).unwrap();
    }

    /// Map each alias IRI to the file `name.ofn`.
    fn catalog(&self, maps: &[(&str, &str)]) -> Rc<horned_catalog::Catalog> {
        let entries: String = maps
            .iter()
            .map(|(iri, name)| format!("<uri name=\"{iri}\" uri=\"{name}.ofn\"/>"))
            .collect();
        let xml = format!(
            "<?xml version=\"1.0\"?>\n\
             <catalog xmlns=\"urn:oasis:names:tc:entity:xmlns:xml:catalog\">{entries}</catalog>"
        );
        Rc::new(horned_catalog::Catalog::from_str(&xml, self.dir.path()).unwrap())
    }

    /// The ontology IRIs of the closure of `root`, each with its class count.
    fn closure(
        &self,
        root: &str,
        catalog: Rc<horned_catalog::Catalog>,
        lax: bool,
    ) -> Result<Vec<(String, usize)>, horned_owl::error::HornedError> {
        let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
            ParserConfiguration::new(&self.build).into();
        config.common.local_only = true;
        config.common.lax = lax;
        config.common.catalog = Some(catalog);
        let root = path_to_file_iri(&self.build, &Path::new(self.dir.path()).join(root));
        let v: Vec<(ConcreteRcRDFOntology, _)> = read_to_closure(&root, config)?;
        Ok(v.into_iter()
            .map(|(o, _)| {
                let name = o
                    .i()
                    .the_ontology_id_or_default()
                    .iri
                    .map(|i| i.to_string())
                    .unwrap_or_default();
                let n = o
                    .i()
                    .iter()
                    .filter(|c| {
                        let c: &AnnotatedComponent<RcStr> = std::borrow::Borrow::borrow(*c);
                        matches!(c.component, Component::DeclareClass(_))
                    })
                    .count();
                (name, n)
            })
            .collect())
    }
}

fn names(v: &[(String, usize)]) -> Vec<&str> {
    v.iter().map(|(n, _)| n.as_str()).collect()
}

#[test]
fn alias_import_is_accepted() {
    for lax in [false, true] {
        let d = Docs::new();
        d.add("root", &["http://alias.example/b"]);
        d.add("b", &[]);
        let c = d.catalog(&[("http://alias.example/b", "b")]);
        let v = d.closure("root.ofn", c, lax).unwrap();
        assert_eq!(
            names(&v),
            ["http://example.org/root", "http://example.org/b"]
        );
    }
}

#[test]
fn alias_and_own_iri_load_the_document_once() {
    let d = Docs::new();
    d.add("root", &["http://alias.example/b", "http://example.org/b"]);
    d.add("b", &[]);
    let c = d.catalog(&[("http://alias.example/b", "b"), ("http://example.org/b", "b")]);
    let v = d.closure("root.ofn", c, false).unwrap();
    assert_eq!(v.len(), 2);
}

#[test]
fn two_aliases_load_the_document_once() {
    let d = Docs::new();
    d.add(
        "root",
        &["http://alias.example/b", "http://other.example/b"],
    );
    d.add("b", &[]);
    let c = d.catalog(&[("http://alias.example/b", "b"), ("http://other.example/b", "b")]);
    let v = d.closure("root.ofn", c, false).unwrap();
    assert_eq!(v.len(), 2);
}

#[test]
fn alias_import_keeps_its_own_imports() {
    let d = Docs::new();
    d.add("root", &["http://alias.example/b"]);
    d.add("b", &["http://example.org/c"]);
    d.add("c", &[]);
    let c = d.catalog(&[("http://alias.example/b", "b"), ("http://example.org/c", "c")]);
    let v = d.closure("root.ofn", c, false).unwrap();
    assert_eq!(
        names(&v),
        ["http://example.org/root", "http://example.org/b", "http://example.org/c"]
    );
}

#[test]
fn alias_import_in_a_cycle() {
    let d = Docs::new();
    d.add("root", &["http://alias.example/b"]);
    d.add("b", &["http://alias.example/root"]);
    let c = d.catalog(&[("http://alias.example/b", "b"), ("http://alias.example/root", "root")]);
    let v = d.closure("root.ofn", c, false).unwrap();
    assert_eq!(v.len(), 2);
}
