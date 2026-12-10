//! Annotated keys and disjoint unions whose `owl:annotatedTarget` is a copy of the list, as
//! the OWL API writes them.
//!
//! A bubo fixture for the annotated disjoint union would also be read by `horned-pest`, whose
//! Manchester and OBO readers drop the annotation.

use std::rc::Rc;

use horned_owl::io::rdf::reader::{ConcreteRDFOntology, read};
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::ontology::set::SetOntology;
use rstest::rstest;

const OWL: &str = "http://www.w3.org/2002/07/owl#";
const RDF: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#";
const RDFS: &str = "http://www.w3.org/2000/01/rdf-schema#";
const E: &str = "http://example.com/t#";

#[rstest]
fn target_is_a_copy_of_the_list(
    #[values(
        ("hasKey", "ObjectProperty", ComponentKind::HasKey),
        ("disjointUnionOf", "Class", ComponentKind::DisjointUnion)
    )]
    case: (&str, &str, ComponentKind),
) {
    let (predicate, member, kind) = case;
    let mut nt = vec![
        format!("<{E}o> <{RDF}type> <{OWL}Ontology> ."),
        format!("<{E}A> <{RDF}type> <{OWL}Class> ."),
        format!("<{E}B> <{RDF}type> <{OWL}{member}> ."),
        format!("<{E}C> <{RDF}type> <{OWL}{member}> ."),
        format!("<{E}A> <{OWL}{predicate}> _:list0 ."),
        format!("_:ax <{RDF}type> <{OWL}Axiom> ."),
        format!("_:ax <{OWL}annotatedSource> <{E}A> ."),
        format!("_:ax <{OWL}annotatedProperty> <{OWL}{predicate}> ."),
        format!("_:ax <{OWL}annotatedTarget> _:copy0 ."),
        format!("_:ax <{RDFS}comment> \"Why\" ."),
    ];
    for list in ["list", "copy"] {
        nt.extend([
            format!("_:{list}0 <{RDF}first> <{E}B> ."),
            format!("_:{list}0 <{RDF}rest> _:{list}1 ."),
            format!("_:{list}1 <{RDF}first> <{E}C> ."),
            format!("_:{list}1 <{RDF}rest> <{RDF}nil> ."),
        ]);
    }

    let config = RDFParserConfiguration {
        common: ParserConfiguration::default(),
        format: Some(oxrdfio::RdfFormat::NTriples),
    };
    let (ont, incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
        read(&mut nt.join("\n").as_bytes(), config).unwrap();
    assert!(incomplete.is_complete(), "{incomplete:#?}");
    let ont: SetOntology<RcStr> = ont.into();

    let annotations: Vec<_> = ont
        .iter()
        .filter(|ac| ac.component.kind() == kind)
        .map(|ac| ac.ann.len())
        .collect();
    assert_eq!(annotations, [1]);
}
