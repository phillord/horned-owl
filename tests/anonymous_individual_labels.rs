//! Anonymous individual labels are bare names in every reader, and the
//! writers add the blank node syntax.

use std::collections::BTreeSet;
use std::path::PathBuf;

use horned_owl::io::{ParserConfiguration, RDFParserConfiguration, ofn, omn, owx, rdf};
use horned_owl::model::*;
use horned_owl::ontology::component_mapped::ComponentMappedOntology;
use horned_owl::ontology::set::SetOntology;
use rstest::rstest;

type Components = BTreeSet<AnnotatedComponent<RcStr>>;

/// The class, property and annotation assertions of `ont`.
fn assertions(ont: SetOntology<RcStr>) -> Components {
    ont.into_iter()
        .filter(|ac| {
            matches!(
                ac.component,
                Component::ClassAssertion(_)
                    | Component::ObjectPropertyAssertion(_)
                    | Component::AnnotationAssertion(_)
            )
        })
        .collect()
}

fn read_ofn(text: &[u8]) -> SetOntology<RcStr> {
    let config: ParserConfiguration<RcStr> = Default::default();
    ofn::reader::read(&mut &text[..], config).unwrap().0
}

fn read_omn(text: &[u8]) -> SetOntology<RcStr> {
    let config: ParserConfiguration<RcStr> = Default::default();
    omn::read(text, config).unwrap().0
}

fn read_owx(text: &[u8]) -> SetOntology<RcStr> {
    let config: ParserConfiguration<RcStr> = Default::default();
    owx::reader::read(&mut &text[..], config).unwrap().0
}

fn read_rdf(text: &[u8], format: oxrdfio::RdfFormat, build: &Build<RcStr>) -> SetOntology<RcStr> {
    let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> =
        ParserConfiguration::new(build).into();
    config.format = Some(format);
    let (ont, incomplete) =
        rdf::reader::read::<_, RcAnnotatedComponent, _, _>(&mut &text[..], config).unwrap();
    assert!(incomplete.is_complete(), "{incomplete:?}");
    ont.into()
}

fn labels(ont: &SetOntology<RcStr>) -> BTreeSet<String> {
    ont.iter()
        .filter_map(|ac| match &ac.component {
            Component::ClassAssertion(ClassAssertion {
                i: Individual::Anonymous(a),
                ..
            }) => Some(a.0.to_string()),
            _ => None,
        })
        .collect()
}

#[rstest]
fn ofn_and_owx_readers_agree_on_labels(
    #[files("src/ont/owl-functional/ambiguous/*anonymous*.ofn")] resource: PathBuf,
) {
    let stem = resource.file_stem().unwrap().to_str().unwrap();
    let owx = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join(format!("src/ont/owl-xml/ambiguous/{stem}.owx"));

    let ofn = read_ofn(&std::fs::read(&resource).unwrap());
    let owx = read_owx(&std::fs::read(owx).unwrap());

    assert_eq!(assertions(ofn), assertions(owx));
}

/// `label` is what the model holds before writing; `_:x` is only reachable
/// through the API.
#[rstest]
fn labels_survive_writing(#[values("x", "_:x")] label: &str) {
    let b = Build::new_rc();
    let ax = |label: &str| -> AnnotatedComponent<RcStr> {
        Component::ClassAssertion(ClassAssertion {
            ce: b.class("http://example.org/A").into(),
            i: b.anon(label).into(),
        })
        .into()
    };
    let ont: ComponentMappedOntology<RcStr, RcAnnotatedComponent> =
        [ax(label)].into_iter().collect();
    let expected: Components = [ax("x")].into_iter().collect();

    let out = ofn::writer::write(Vec::new(), &ont, None).unwrap();
    assert_eq!(assertions(read_ofn(&out)), expected);

    let out = omn::writer::write(Vec::new(), &ont, None).unwrap();
    assert_eq!(assertions(read_omn(&out)), expected);

    let out = owx::writer::write(Vec::new(), &ont, None).unwrap();
    let text = String::from_utf8(out.clone()).unwrap();
    assert!(text.contains(r#"nodeID="x""#), "{text}");
    assert_eq!(assertions(read_owx(&out)), expected);
}

const HEAD: &str = r#"@prefix : <http://example.org/anon#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
<http://example.org/anon> a owl:Ontology .
:A a owl:Class .
:p a owl:ObjectProperty .
"#;

fn turtle(body: &str, build: &Build<RcStr>) -> SetOntology<RcStr> {
    read_rdf(
        format!("{HEAD}{body}").as_bytes(),
        oxrdfio::RdfFormat::Turtle,
        build,
    )
}

#[test]
fn unlabelled_nodes_get_the_same_labels_on_every_read() {
    // The restriction takes a number too, so the individuals' numbers
    // need not be consecutive.
    let body = r#"[] a :A .
[] a :A .
[] a [ a owl:Restriction ; owl:onProperty :p ; owl:someValuesFrom :A ] .
:b :p [ a :A ] .
"#;
    let first = turtle(body, &Build::new_rc());
    let expected: BTreeSet<_> = labels(&first);
    assert_eq!(expected.len(), 4);
    assert!(
        expected.iter().all(|l| l.starts_with("anon")),
        "{expected:?}"
    );
    for _ in 0..5 {
        let again = turtle(body, &Build::new_rc());
        assert_eq!(assertions(again), assertions(first.clone()));
    }
}

#[test]
fn documents_sharing_a_build_keep_unlabelled_nodes_apart() {
    let b = Build::new_rc();
    let first = labels(&turtle("[] a :A .\n", &b));
    let second = labels(&turtle("[] a :A .\n", &b));
    assert!(first.is_disjoint(&second), "{first:?} {second:?}");
}

#[test]
fn numbered_labels_avoid_the_documents_own() {
    let ont = turtle(
        "[] a :A .\n_:anon000001 a :A .\n_:x a :A .\n",
        &Build::new_rc(),
    );
    assert_eq!(
        labels(&ont),
        ["anon000001", "anon000002", "x"].map(String::from).into()
    );
}
