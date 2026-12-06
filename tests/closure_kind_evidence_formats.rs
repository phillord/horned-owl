//! Lax reading infers the kind of an undeclared property from imports
//! in any format, not only RDF.

use std::path::Path;

use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::{ConcreteRcRDFOntology, IncompleteParse};
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::resolve::path_to_file_iri;

const EX: &str = "http://example.org/";

type Parsed = (ConcreteRcRDFOntology, IncompleteParse<RcStr>);

fn file_iri(dir: &Path, file: &str) -> String {
    path_to_file_iri(&Build::new_rc(), &dir.join(file)).to_string()
}

/// A document that imports nothing but states `axioms`, in `format`.
///
/// Returns the IRI to import and the IRI that the document gives `p`.
fn imported(dir: &Path, format: &str, axioms: &Axioms) -> (String, String) {
    // An OBO document is named for the IRI that its id gives it, and
    // is found where the importer is.
    let name = if format == "obo" {
        "b.owl".to_string()
    } else {
        format!("b.{format}")
    };
    let iri = if format == "obo" {
        "http://purl.obolibrary.org/obo/b.owl".to_string()
    } else {
        file_iri(dir, &name)
    };
    let prop = if format == "obo" && axioms.obo.contains("[Typedef]") {
        "http://purl.obolibrary.org/obo/b#p".to_string()
    } else {
        format!("{EX}p")
    };
    let text = match format {
        "ofn" => format!(
            "Prefix(:=<{EX}>)\nPrefix(xsd:=<http://www.w3.org/2001/XMLSchema#>)\n\
             Ontology(<{iri}>\n{}\n)\n",
            axioms.ofn
        ),
        "owx" => format!(
            "<?xml version=\"1.0\"?>\n\
             <Ontology xmlns=\"http://www.w3.org/2002/07/owl#\" xml:base=\"{EX}\" \
             ontologyIRI=\"{iri}\">\n\
             <Prefix name=\"xsd\" IRI=\"http://www.w3.org/2001/XMLSchema#\"/>\n{}\n</Ontology>\n",
            axioms.owx
        ),
        "omn" => format!(
            "Prefix: : <{EX}>\nPrefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n\
             Ontology: <{iri}>\n\n{}\n",
            axioms.omn
        ),
        "obo" => format!("format-version: 1.2\nontology: b\n{}\n", axioms.obo),
        _ => unreachable!(),
    };
    std::fs::write(dir.join(&name), text).unwrap();
    (iri, prop)
}

/// The same evidence in each format.
struct Axioms {
    ofn: &'static str,
    owx: &'static str,
    omn: &'static str,
    obo: &'static str,
}

fn p(kind: &str) -> String {
    format!("<{kind} IRI=\"{EX}p\"/>")
}

/// `p` has a datatype as range.
fn data_range() -> Axioms {
    Axioms {
        ofn: "DataPropertyRange(:p xsd:string)",
        owx: Box::leak(
            format!(
                "<DataPropertyRange>{}<Datatype abbreviatedIRI=\"xsd:string\"/></DataPropertyRange>",
                p("DataProperty")
            )
            .into_boxed_str(),
        ),
        omn: "DataProperty: :p\n    Range: xsd:string\n",
        obo: "owl-axioms: Ontology(DataPropertyRange(<http://example.org/p> \
              <http://www.w3.org/2001/XMLSchema#string>))\n",
    }
}

/// `p` has a class as range.
fn object_range() -> Axioms {
    Axioms {
        ofn: "Declaration(Class(:C))\nObjectPropertyRange(:p :C)",
        owx: Box::leak(
            format!(
                "<Declaration><Class IRI=\"{EX}C\"/></Declaration>\
                 <ObjectPropertyRange>{}<Class IRI=\"{EX}C\"/></ObjectPropertyRange>",
                p("ObjectProperty")
            )
            .into_boxed_str(),
        ),
        omn: "Class: :C\nObjectProperty: :p\n    Range: :C\n",
        obo: "\n[Term]\nid: C\n\n[Typedef]\nid: p\nrange: C\n",
    }
}

/// The first of `format`'s documents imports the second.
fn read(dir: &Path, top: &str, lax: bool) -> Vec<Component<RcStr>> {
    let b = Build::new_rc();
    let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
        ParserConfiguration::new(&b).into();
    config.common.local_only = true;
    config.common.lax = lax;
    let v: Vec<Parsed> = read_to_closure(&path_to_file_iri(&b, &dir.join(top)), config).unwrap();
    v.into_iter()
        .next()
        .unwrap()
        .0
        .into_iter()
        .map(|c| c.component)
        .collect()
}

fn turtle_importer(dir: &Path, import: &str, body: &str) {
    let text = format!(
        "@prefix : <{EX}> .\n\
         @prefix owl: <http://www.w3.org/2002/07/owl#> .\n\
         <{}> a owl:Ontology ; owl:imports <{import}> .\n{body}\n",
        file_iri(dir, "a.owl")
    );
    std::fs::write(dir.join("a.owl"), text).unwrap();
}

const LITERAL: &str = ":i a owl:NamedIndividual ; <{p}> \"x\" .";
const OBJECT: &str = ":i a owl:NamedIndividual ; <{p}> :j . :j a owl:NamedIndividual .";

fn has(components: &[Component<RcStr>], kind: ComponentKind) -> bool {
    components.iter().any(|c| c.kind() == kind)
}

/// The same test for each format of the import.
macro_rules! per_format {
    ($name:ident, $body:expr) => {
        mod $name {
            use super::*;
            #[test]
            fn ofn() {
                $body("ofn")
            }
            #[test]
            fn owx() {
                $body("owx")
            }
            #[test]
            fn omn() {
                $body("omn")
            }
            #[test]
            fn obo() {
                $body("obo")
            }
        }
    };
}

/// `declared` is whether the import's syntax declares the property, so
/// that strict reading knows its kind too.
fn check(format: &str, axioms: Axioms, body: &str, kind: ComponentKind, declared: bool) {
    for lax in [true, false] {
        let dir = tempfile::tempdir().unwrap();
        let (import, prop) = imported(dir.path(), format, &axioms);
        turtle_importer(dir.path(), &import, &body.replace("{p}", &prop));
        let c = read(dir.path(), "a.owl", lax);
        assert_eq!(has(&c, kind), lax || declared, "{format} lax={lax}");
    }
}

// Manchester Syntax declares the property it has a frame for, and an
// OBO typedef is always an object property.
per_format!(rdf_importer_data_range, |f| check(
    f,
    data_range(),
    LITERAL,
    ComponentKind::DataPropertyAssertion,
    f == "omn"
));
per_format!(rdf_importer_object_range, |f| check(
    f,
    object_range(),
    OBJECT,
    ComponentKind::ObjectPropertyAssertion,
    f == "omn" || f == "obo"
));

#[test]
fn evidence_from_an_indirect_import_in_another_format() {
    let dir = tempfile::tempdir().unwrap();
    let (import, prop) = imported(dir.path(), "ofn", &data_range());
    let mid = format!(
        "@prefix owl: <http://www.w3.org/2002/07/owl#> .\n\
         <{}> a owl:Ontology ; owl:imports <{import}> .\n",
        file_iri(dir.path(), "mid.owl")
    );
    std::fs::write(dir.path().join("mid.owl"), mid).unwrap();
    let text = format!(
        "@prefix : <{EX}> .\n@prefix owl: <http://www.w3.org/2002/07/owl#> .\n\
         <{}> a owl:Ontology ; owl:imports <{}> .\n{}\n",
        file_iri(dir.path(), "a.owl"),
        file_iri(dir.path(), "mid.owl"),
        LITERAL.replace("{p}", &prop)
    );
    std::fs::write(dir.path().join("a.owl"), text).unwrap();
    let c = read(dir.path(), "a.owl", true);
    assert!(has(&c, ComponentKind::DataPropertyAssertion));
}

#[test]
fn sub_property_evidence_in_an_import() {
    let dir = tempfile::tempdir().unwrap();
    let axioms = Axioms {
        ofn: "SubDataPropertyOf(:q :p)\nDeclaration(DataProperty(:q))",
        owx: "",
        omn: "",
        obo: "",
    };
    let (import, prop) = imported(dir.path(), "ofn", &axioms);
    turtle_importer(dir.path(), &import, &LITERAL.replace("{p}", &prop));
    let c = read(dir.path(), "a.owl", true);
    assert!(has(&c, ComponentKind::DataPropertyAssertion));
}
