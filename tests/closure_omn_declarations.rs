//! Manchester Syntax reads the declarations of its imports closure.

use std::path::Path;

use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::ConcreteRcRDFOntology;
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::ontology::set::SetOntology;
use horned_owl::resolve::path_to_file_iri;

/// Write `name.omn` for each `(name, imports, body)`.
fn write(dir: &Path, docs: &[(&str, &[&str], &str)]) {
    let b = Build::new_rc();
    let iri = |n: &str| path_to_file_iri(&b, &dir.join(format!("{n}.omn"))).to_string();
    for (name, imports, body) in docs {
        let imports: String = imports
            .iter()
            .map(|i| format!("    Import: <{}>\n", iri(i)))
            .collect();
        let text = format!(
            "Prefix: : <http://example.org/>\n\
             Prefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n\
             Ontology: <{}>\n{imports}\n{body}\n",
            iri(name)
        );
        std::fs::write(dir.join(format!("{name}.omn")), text).unwrap();
    }
}

fn read_top(dir: &Path) -> SetOntology<RcStr> {
    let b = Build::new_rc();
    let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
        ParserConfiguration::new(&b).into();
    config.common.local_only = true;
    let v: Vec<(ConcreteRcRDFOntology, _)> =
        read_to_closure(&path_to_file_iri(&b, &dir.join("top.omn")), config).unwrap();
    v.into_iter().next().unwrap().0.into()
}

fn count(o: &SetOntology<RcStr>, f: impl Fn(&Component<RcStr>) -> bool) -> usize {
    o.iter().filter(|c| f(&c.component)).count()
}

const DECLARE: &str = "DataProperty: :p\nDatatype: :D\n";
const USE: &str = "Class: :C\n    SubClassOf: :p some :D\n";

fn check(o: &SetOntology<RcStr>) {
    let data = count(o, |c| match c {
        Component::SubClassOf(SubClassOf { sup, .. }) => {
            matches!(sup, ClassExpression::DataSomeValuesFrom { .. })
        }
        _ => false,
    });
    assert_eq!(data, 1);
}

#[test]
fn data_property_declared_by_a_direct_import() {
    let dir = tempfile::tempdir().unwrap();
    write(
        dir.path(),
        &[("top", &["base"], USE), ("base", &[], DECLARE)],
    );
    check(&read_top(dir.path()));
}

#[test]
fn data_property_declared_by_an_indirect_import() {
    let dir = tempfile::tempdir().unwrap();
    write(
        dir.path(),
        &[("top", &["mid"], USE), ("mid", &["base"], ""), ("base", &[], DECLARE)],
    );
    check(&read_top(dir.path()));
}

#[test]
fn undeclared_property_is_still_an_object_property() {
    let dir = tempfile::tempdir().unwrap();
    write(dir.path(), &[("top", &["base"], USE), ("base", &[], "")]);
    let o = read_top(dir.path());
    let objects = count(&o, |c| match c {
        Component::SubClassOf(SubClassOf { sup, .. }) => {
            matches!(sup, ClassExpression::ObjectSomeValuesFrom { .. })
        }
        _ => false,
    });
    assert_eq!(objects, 1);
}
