//! Lax reading infers the kind of an undeclared property from anywhere
//! in the imports closure.
//!
//! The documents are written here, as the OWL API declares every
//! property it saves.

use std::path::Path;

use horned_owl::io::closure_reader::{ClosureOntologyParser, read_to_closure};
use horned_owl::io::rdf::reader::{ConcreteRcRDFOntology, IncompleteParse};
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::resolve::path_to_file_iri;

const EX: &str = "http://example.org/";
const XSD: &str = "http://www.w3.org/2001/XMLSchema#";

type Parsed = (ConcreteRcRDFOntology, IncompleteParse<RcStr>);

/// Write `name.owl` for each `(name, imports, body)` in Turtle, then
/// return the path of the first.
fn write(dir: &Path, docs: &[(&str, &[&str], &str)]) -> std::path::PathBuf {
    let b = Build::new_rc();
    let iri = |n: &str| path_to_file_iri(&b, &dir.join(format!("{n}.owl"))).to_string();
    for (name, imports, body) in docs {
        let imports: String = imports
            .iter()
            .map(|i| format!(" ; owl:imports <{}>", iri(i)))
            .collect();
        let text = format!(
            "@prefix : <{EX}> .\n\
             @prefix xsd: <{XSD}> .\n\
             @prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .\n\
             @prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .\n\
             @prefix owl: <http://www.w3.org/2002/07/owl#> .\n\
             <{}> a owl:Ontology{imports} .\n\
             {body}\n",
            iri(name)
        );
        std::fs::write(dir.join(format!("{name}.owl")), text).unwrap();
    }
    dir.join(format!("{}.owl", docs[0].0))
}

fn config(b: &Build<RcStr>, lax: bool) -> RDFParserConfiguration<RcStr, &Build<RcStr>> {
    let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
        ParserConfiguration::new(b).into();
    config.common.local_only = true;
    config.common.lax = lax;
    config
}

fn components(parsed: Parsed) -> (Vec<Component<RcStr>>, bool) {
    let (o, incomplete) = parsed;
    let complete = incomplete.is_complete();
    (o.into_iter().map(|c| c.component).collect(), complete)
}

/// The components of the first of `docs`, read with its closure, and
/// whether it was read completely.
fn read_first(docs: &[(&str, &[&str], &str)], lax: bool) -> (Vec<Component<RcStr>>, bool) {
    let dir = tempfile::tempdir().unwrap();
    let path = write(dir.path(), docs);
    let b = Build::new_rc();
    let v: Vec<Parsed> = read_to_closure(&path_to_file_iri(&b, &path), config(&b, lax)).unwrap();
    components(v.into_iter().next().unwrap())
}

/// The kinds of the property axioms and assertions in `components`.
fn property_axioms(components: &[Component<RcStr>]) -> Vec<ComponentKind> {
    use ComponentKind::*;
    let mut kinds: Vec<_> = components
        .iter()
        .map(Kinded::kind)
        .filter(|k| {
            !matches!(
                k,
                DocIRI
                    | OntologyID
                    | Import
                    | DeclareClass
                    | DeclareNamedIndividual
                    | DeclareDatatype
                    | DeclareObjectProperty
                    | DeclareDataProperty
                    | DeclareAnnotationProperty
            )
        })
        .collect();
    kinds.sort();
    kinds
}

/// Lax reading of `body` in a document whose import says `evidence`.
fn with_imported(evidence: &str, body: &str) -> Vec<ComponentKind> {
    let (components, complete) = read_first(&[("a", &["b"], body), ("b", &[], evidence)], true);
    assert!(complete, "{evidence}");
    property_axioms(&components)
}

const LITERAL: &str = ":i a owl:NamedIndividual ; :p \"x\" .";
const OBJECT: &str = ":i a owl:NamedIndividual ; :p :j . :j a owl:NamedIndividual .";

#[test]
fn data_property_evidence_in_an_import() {
    for evidence in [
        ":p rdfs:range xsd:string .",
        ":p rdfs:range rdfs:Literal .",
        ":T a rdfs:Datatype . :p rdfs:range :T .",
        // Anonymous data ranges
        ":p rdfs:range [ a rdfs:Datatype ; owl:oneOf ( \"x\" ) ] .",
        ":p rdfs:range [ a rdfs:Datatype ; owl:unionOf ( xsd:string xsd:integer ) ] .",
        ":C a owl:Class ; rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
           owl:someValuesFrom [ a rdfs:Datatype ; owl:onDatatype xsd:integer ;
             owl:withRestrictions ( [ xsd:minInclusive 1 ] ) ] ] .",
        ":C a owl:Class ; rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
           owl:allValuesFrom xsd:string ] .",
        ":C a owl:Class ; rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
           owl:hasValue \"y\" ] .",
    ] {
        assert_eq!(
            with_imported(evidence, LITERAL),
            [ComponentKind::DataPropertyAssertion],
            "{evidence}"
        );
    }
}

#[test]
fn object_property_evidence_in_an_import() {
    for evidence in [
        ":C a owl:Class . :p rdfs:range :C .",
        ":p rdfs:range owl:Thing .",
        ":p owl:inverseOf :q .",
        ":q owl:inverseOf :p .",
        ":p a owl:AsymmetricProperty .",
        ":p owl:propertyChainAxiom ( :q :r ) .",
    ] {
        assert_eq!(
            with_imported(evidence, OBJECT),
            [ComponentKind::ObjectPropertyAssertion],
            "{evidence}"
        );
    }
}

#[test]
fn imported_evidence_decides_other_axioms() {
    use ComponentKind::*;
    let string = ":p rdfs:range xsd:string .";
    assert_eq!(
        with_imported(string, ":C a owl:Class . :p rdfs:domain :C ."),
        [DataPropertyDomain]
    );
    assert_eq!(
        with_imported(string, ":p a owl:FunctionalProperty ."),
        [FunctionalDataProperty]
    );
    assert_eq!(
        with_imported(
            string,
            ":C a owl:Class ; rdfs:subClassOf
               [ a owl:Restriction ; owl:onProperty :p ; owl:maxCardinality 1 ] ."
        ),
        [SubClassOf]
    );
    // Shows only that the property is an object property where it is
    // used, which is enough to read it as functional.
    assert_eq!(
        with_imported(
            ":C a owl:Class ; rdfs:subClassOf
               [ a owl:Restriction ; owl:onProperty :p ; owl:someValuesFrom :C ] .",
            ":p a owl:FunctionalProperty ."
        ),
        [FunctionalObjectProperty]
    );
}

#[test]
fn undeclared_range_in_an_import_reads_functional_property() {
    assert_eq!(
        with_imported(":p rdfs:range :U .", ":p a owl:FunctionalProperty ."),
        [ComponentKind::FunctionalObjectProperty]
    );
}

#[test]
fn evidence_passes_between_documents_through_sub_properties() {
    use ComponentKind::*;
    let used = ":i a owl:NamedIndividual ; :q \"x\" .";
    assert_eq!(
        with_imported(
            ":p rdfs:range xsd:string .",
            &format!(":q rdfs:subPropertyOf :p . {used}")
        ),
        [SubDataPropertyOf, DataPropertyAssertion]
    );
    // The sub property is stated in the import, the range is not.
    let (components, complete) = read_first(
        &[
            ("a", &["b"], &format!(":p rdfs:range xsd:string . {used}")),
            ("b", &[], ":q rdfs:subPropertyOf :p ."),
        ],
        true,
    );
    assert!(complete);
    assert_eq!(
        property_axioms(&components),
        [DataPropertyRange, DataPropertyAssertion]
    );
}

#[test]
fn evidence_from_an_indirect_import_through_a_cycle() {
    let docs: [(&str, &[&str], &str); 3] = [
        ("a", &["b"], ":i a owl:NamedIndividual ; :p \"x\" ."),
        ("b", &["c"], ""),
        (
            "c",
            &["a"],
            ":p rdfs:range xsd:string . :q rdfs:range xsd:string .",
        ),
    ];
    let (components, complete) = read_first(&docs, true);
    assert!(complete);
    assert_eq!(
        property_axioms(&components),
        [ComponentKind::DataPropertyAssertion]
    );
}

#[test]
fn evidence_does_not_pass_to_an_imported_document() {
    let dir = tempfile::tempdir().unwrap();
    let path = write(
        dir.path(),
        &[("a", &["b"], ":p rdfs:range xsd:string ."), ("b", &[], LITERAL)],
    );
    let b = Build::new_rc();
    let v: Vec<Parsed> = read_to_closure(&path_to_file_iri(&b, &path), config(&b, true)).unwrap();
    let (components, _) = components(v.into_iter().nth(1).unwrap());
    assert_eq!(
        property_axioms(&components),
        [ComponentKind::AnnotationAssertion]
    );
}

#[test]
fn declaration_beats_imported_evidence() {
    assert_eq!(
        with_imported(
            ":p rdfs:range xsd:string .",
            &format!(":p a owl:AnnotationProperty . {LITERAL}")
        ),
        [ComponentKind::AnnotationAssertion]
    );
}

#[test]
fn one_document_finished_alone_has_the_evidence_of_its_closure() {
    let dir = tempfile::tempdir().unwrap();
    let path = write(
        dir.path(),
        &[("a", &["b"], LITERAL), ("b", &[], ":p rdfs:range xsd:string .")],
    );
    let b = Build::new_rc();
    let iri = path_to_file_iri(&b, &path);
    let mut c: ClosureOntologyParser<_, _, ConcreteRcRDFOntology, _> =
        ClosureOntologyParser::new(config(&b, true));
    c.parse_iri(&iri, None).unwrap();
    assert!(c.finish_parse(&iri).unwrap());

    let (components, complete) = components(
        c.as_ontology_vec_and_incomplete()
            .into_iter()
            .next()
            .unwrap(),
    );
    assert!(complete);
    assert_eq!(
        property_axioms(&components),
        [ComponentKind::DataPropertyAssertion]
    );
}

#[test]
fn strict_does_not_infer_from_imports() {
    let (components, complete) = read_first(
        &[("a", &["b"], LITERAL), ("b", &[], ":p rdfs:range xsd:string .")],
        false,
    );
    assert!(!complete);
    assert!(property_axioms(&components).is_empty());
}

#[test]
fn evidence_reaches_through_properties_the_document_does_not_mention() {
    let docs: [(&str, &[&str], &str); 4] = [
        ("a", &["b"], ":i a owl:NamedIndividual ; :q \"x\" ."),
        ("b", &["c"], ":q rdfs:subPropertyOf :r ."),
        ("c", &["d"], ":r rdfs:subPropertyOf :p ."),
        ("d", &[], ":p rdfs:range xsd:string ."),
    ];
    let (components, complete) = read_first(&docs, true);
    assert!(complete);
    assert_eq!(
        property_axioms(&components),
        [ComponentKind::DataPropertyAssertion]
    );
}

#[test]
fn imported_equivalence_shares_an_object_use() {
    assert_eq!(
        with_imported(
            ":C a owl:Class ; rdfs:subClassOf
               [ a owl:Restriction ; owl:onProperty :q ; owl:someValuesFrom :C ] .
             :p owl:equivalentProperty :q .",
            ":p a owl:FunctionalProperty ."
        ),
        [ComponentKind::FunctionalObjectProperty]
    );
}
