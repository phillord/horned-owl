use std::collections::HashSet;
use std::path::PathBuf;

use rstest::rstest;

use crate::model::RcStr;
use crate::ontology::set::SetOntology;

fn nom_read(
    doc: &str,
) -> Result<(SetOntology<RcStr>, curie::PrefixMapping), crate::error::HornedError> {
    super::read(&mut doc.as_bytes(), Default::default())
}

/// Errors must say what is wrong and where.
/// Inputs that pest rejects must also be rejected, and the error must point
/// at the right place.
#[rstest]
#[case("Ontology(SubClassOf(<http://e.com/a>))", "line 1, column 37")]
#[case(
    "Ontology(\n  Foo(<http://e.com/a>))",
    "unknown or unsupported axiom `Foo`"
)]
#[case("Ontology(SubClassOf(x:a x:b))", "undefined prefix")]
#[case("Ontology(EquivalentClasses(<http://e.com/a>))", "at least two")]
#[case("Ontology(Declaration(Class(<http://e.com/a>))", "expected")]
#[case("Ontology() trailing", "end of input")]
#[case(
    "Ontology(DataSomeValuesFrom(<http://e.com/a> <http://e.com/b> <http://e.com/c>))",
    "unknown or unsupported axiom"
)]
#[case(
    "Ontology(SubClassOf(DataSomeValuesFrom(<http://e.com/a> <http://e.com/b> <http://e.com/c>) <http://e.com/d>))",
    "data property chaining"
)]
fn rejects_with_message(#[case] doc: &str, #[case] message: &str) {
    let nom = nom_read(doc).map(|_| ()).expect_err("nom should fail");
    let text = format!("{nom}");
    let debug = format!("{nom:?}");
    assert!(
        text.contains(message) || debug.contains(message),
        "error `{text}` / `{debug}` does not mention `{message}`"
    );
}

#[test]
fn error_message_is_readable() {
    let e = nom_read("Ontology(\n  SubClassOf(<http://e.com/a> ,)\n)").unwrap_err();
    let s = match e {
        crate::error::HornedError::ParserError(e, _) => e.to_string(),
        e => panic!("{e:?}"),
    };
    assert!(s.contains("line 2, column 31"), "{s}");
    assert!(s.contains("in SubClassOf"), "{s}");
    assert!(s.contains("^"), "{s}");
}

#[test]
fn unknown_keyword_is_located() {
    let e = nom_read("Ontology(\n  Declaration(Class(<http://e.com/a>))\n  Foo(<http://e.com/a>))")
        .unwrap_err();
    let s = e.to_string();
    assert!(s.contains("unknown or unsupported axiom `Foo`"), "{s}");
    assert!(s.contains("line 3, column 3"), "{s}");
}

/// Reading in tiny chunks, so that every construct straddles a refill, must
/// give the same ontology as reading in one go.
#[rstest]
fn chunked_same_as_whole(#[files("src/ont/owl-functional/*.ofn")] resource: PathBuf) {
    let doc = slurp::read_all_to_string(&resource).unwrap();
    let (whole, whole_pm) = nom_read(&doc).unwrap();
    for chunk in [1, 3, 7, 64] {
        let build = crate::model::Build::new_rc();
        let mut reader =
            super::Reader::new(doc.as_bytes(), crate::io::ParserConfiguration::new(&build))
                .with_chunk_size(chunk);
        let mut ont = SetOntology::<RcStr>::default();
        for item in reader.by_ref() {
            if let crate::io::StreamComponent::Component(ac) =
                item.unwrap_or_else(|e| panic!("chunk {chunk}: {e}"))
            {
                crate::model::MutableOntology::insert(&mut ont, ac);
            }
        }
        assert_eq!(
            reader.prefixes().mappings().collect::<HashSet<_>>(),
            whole_pm.mappings().collect::<HashSet<_>>()
        );
        pretty_assertions::assert_eq!(ont, whole, "chunk size {chunk}");
    }
}

#[test]
fn stream_yields_document_order() {
    use crate::io::StreamComponent as S;
    let build = crate::model::Build::new_rc();
    let doc = "Prefix(:=<http://e.com/>)\nPrefix(a:=<http://a.com/>)\n\
               Ontology(<http://e.com/o>\n Import(<http://e.com/i>)\n \
               Annotation(a:p \"x\")\n Declaration(Class(:C)))";
    let items: Vec<_> =
        super::read_to_stream(doc.as_bytes(), crate::io::ParserConfiguration::new(&build))
            .collect::<Result<_, _>>()
            .unwrap();
    let kinds: Vec<_> = items
        .iter()
        .map(|i| match i {
            S::Prefix(..) => "prefix",
            S::Component(ac) => match ac.component {
                crate::model::Component::OntologyID(_) => "id",
                crate::model::Component::Import(_) => "import",
                crate::model::Component::OntologyAnnotation(_) => "annotation",
                _ => "axiom",
            },
        })
        .collect();
    assert_eq!(
        kinds,
        ["prefix", "prefix", "id", "import", "annotation", "axiom"]
    );
}

#[rstest]
#[case("Ontology(Declaration(Class(<http://e.com/a>))\n", "expected")]
#[case("Ontology(Declaration(Class(<http://e.com/a>)))\n# ok\n  \n", "")]
#[case("Ontology(Declaration(Class(<http://e.com/a>))) x", "end of input")]
fn stream_endings(#[case] doc: &str, #[case] err: &str) {
    for chunk in [1, 5, 1000] {
        let build = crate::model::Build::new_rc();
        let r: Result<Vec<_>, _> =
            super::Reader::new(doc.as_bytes(), crate::io::ParserConfiguration::new(&build))
                .with_chunk_size(chunk)
                .collect();
        match (r, err) {
            (Ok(_), "") => {}
            (Err(e), m) if !m.is_empty() => assert!(e.to_string().contains(m), "{e}"),
            (r, _) => panic!("chunk {chunk}: unexpected {r:?}"),
        }
    }
}

#[test]
fn stream_error_position_survives_refills() {
    let doc =
        "Ontology(\n  Declaration(Class(<http://e.com/a>))\n  SubClassOf(<http://e.com/a> ,)\n)";
    let build = crate::model::Build::new_rc();
    let e = super::Reader::new(doc.as_bytes(), crate::io::ParserConfiguration::new(&build))
        .with_chunk_size(4)
        .find_map(Result::err)
        .expect("should fail");
    let s = e.to_string();
    assert!(s.contains("line 3, column 31"), "{s}");
    assert!(s.contains("SubClassOf(<http://e.com/a> ,)"), "{s}");
}

/// Stream straight into the OFN writer, with no ontology in between.
#[rstest]
fn streamed_roundtrip(#[files("src/ont/owl-functional/*.ofn")] resource: PathBuf) {
    let doc = slurp::read_all_to_string(&resource).unwrap();
    let (expected, _) = nom_read(&doc).unwrap();

    let build = crate::model::Build::new_rc();
    let mut out = Vec::new();
    crate::io::ofn::writer::write_stream(
        &mut out,
        super::read_to_stream(doc.as_bytes(), crate::io::ParserConfiguration::new(&build)),
    )
    .unwrap();

    let (actual, _) = nom_read(std::str::from_utf8(&out).unwrap()).unwrap();
    pretty_assertions::assert_eq!(actual, expected);
}

/// `owl:`, `rdf:`, `rdfs:` and `xsd:` are predefined; the returned mapping
/// still holds only the declared prefixes.
#[test]
fn predefined_prefixes() {
    let body = "SubClassOf(:A owl:Thing) DataPropertyRange(:p xsd:string) \
                AnnotationAssertion(rdfs:label :A \"A\") AnnotationAssertion(rdfs:seeAlso :A rdf:nil))";
    let explicit = format!(
        "Prefix(:=<http://example.com/>) \
         Prefix(owl:=<http://www.w3.org/2002/07/owl#>) \
         Prefix(rdf:=<http://www.w3.org/1999/02/22-rdf-syntax-ns#>) \
         Prefix(rdfs:=<http://www.w3.org/2000/01/rdf-schema#>) \
         Prefix(xsd:=<http://www.w3.org/2001/XMLSchema#>) Ontology({body}"
    );
    let implicit = format!("Prefix(:=<http://example.com/>) Ontology({body}");
    let (expected, _) = nom_read(&explicit).unwrap();

    let in_memory: (SetOntology<RcStr>, curie::PrefixMapping) =
        super::read_in_memory(&mut implicit.as_bytes(), Default::default()).unwrap();
    let streamed = nom_read(&implicit).unwrap();
    for (ont, mapping) in [in_memory, streamed] {
        pretty_assertions::assert_eq!(ont, expected);
        assert_eq!(
            mapping
                .mappings()
                .map(|(p, _)| p.as_str())
                .collect::<Vec<_>>(),
            vec![""]
        );
    }
}

/// A document may bind a predefined prefix to another namespace.
#[test]
fn predefined_prefix_can_be_redeclared() {
    let (ont, _) =
        nom_read("Prefix(owl:=<http://example.com/>) Ontology(Declaration(Class(owl:Thing)))")
            .unwrap();
    let iris: Vec<String> = ont.iter().map(|c| format!("{:?}", c.component)).collect();
    assert!(
        iris.iter().any(|c| c.contains("http://example.com/Thing")),
        "{iris:?}"
    );
}

/// Reads `doc` on a thread with the usual 2 MiB stack.
fn nom_read_on_small_stack(doc: String) -> Result<usize, String> {
    std::thread::Builder::new()
        .stack_size(2 << 20)
        .spawn(move || {
            nom_read(&doc)
                .map(|(o, _)| o.iter().count())
                .map_err(|e| e.to_string())
        })
        .unwrap()
        .join()
        .unwrap()
}

/// An axiom with a class expression, data range or annotation nested
/// `depth` levels deep.
fn nested_axiom(kind: &str, depth: usize) -> String {
    let axiom = match kind {
        "complement" => format!(
            "SubClassOf(:A {}:B{})",
            "ObjectComplementOf(".repeat(depth),
            ")".repeat(depth)
        ),
        "some" => format!(
            "SubClassOf(:A {}:B{})",
            "ObjectSomeValuesFrom(:p ".repeat(depth),
            ")".repeat(depth)
        ),
        "data" => format!(
            "DataPropertyRange(:d {}xsd:string{})",
            "DataComplementOf(".repeat(depth),
            ")".repeat(depth)
        ),
        "annotation" => format!(
            "AnnotationAssertion({}rdfs:comment \"y\"){} rdfs:label :A \"x\")",
            "Annotation(".repeat(depth),
            " rdfs:comment \"y\")".repeat(depth - 1)
        ),
        _ => unreachable!(),
    };
    format!(
        "Prefix(:=<http://e.com/>) Prefix(xsd:=<http://www.w3.org/2001/XMLSchema#>)          Prefix(rdfs:=<http://www.w3.org/2000/01/rdf-schema#>) Ontology({axiom})"
    )
}

/// Nesting deeper than the limit is an error, not a stack overflow; nesting
/// up to the limit reads.
#[rstest]
fn nesting_is_limited(#[values("complement", "some", "data", "annotation")] kind: &str) {
    let limit = super::error::MAX_NESTING;
    assert_eq!(
        nom_read_on_small_stack(nested_axiom(kind, limit)).map(|n| n > 0),
        Ok(true)
    );
    let e = nom_read_on_small_stack(nested_axiom(kind, 100_000)).unwrap_err();
    assert!(e.contains("nested more than"), "{e}");
}

#[test]
fn xsd_string_is_a_simple_literal() {
    let (ont, _) = nom_read(
        r#"Prefix(:=<http://e.com/>)
Prefix(xsd:=<http://www.w3.org/2001/XMLSchema#>)
Ontology(
DataPropertyAssertion(:p :i "a")
DataPropertyAssertion(:p :i "a"^^xsd:string)
DataPropertyAssertion(:p :i "a"^^<http://www.w3.org/2001/XMLSchema#string>)
)"#,
    )
    .unwrap();
    let literals: Vec<_> = ont
        .into_iter()
        .filter_map(|c| match c.component {
            crate::model::Component::DataPropertyAssertion(a) => Some(a.to),
            _ => None,
        })
        .collect();
    assert_eq!(
        literals,
        vec![crate::model::Literal::Simple {
            literal: "a".to_string()
        }]
    );
}

#[test]
fn plain_literal_is_expanded() {
    let (ont, _) = nom_read(
        r#"Prefix(:=<http://e.com/>)
Prefix(rdf:=<http://www.w3.org/1999/02/22-rdf-syntax-ns#>)
Ontology(
DataPropertyAssertion(:p :i "d@en"^^rdf:PlainLiteral)
DataPropertyAssertion(:p :i "c@"^^rdf:PlainLiteral)
DataPropertyAssertion(:p :i "x"^^rdf:PlainLiteral)
)"#,
    )
    .unwrap();
    let mut literals: Vec<_> = ont
        .into_iter()
        .filter_map(|c| match c.component {
            crate::model::Component::DataPropertyAssertion(a) => Some(a.to),
            _ => None,
        })
        .collect();
    literals.sort();
    assert_eq!(literals, crate::model::plain_literal_fixture());
}

fn lax_read(
    doc: &str,
) -> Result<(SetOntology<RcStr>, curie::PrefixMapping), crate::error::HornedError> {
    let build = crate::model::Build::new_rc();
    let mut config = crate::io::ParserConfiguration::new(&build);
    config.lax = true;
    super::read(&mut doc.as_bytes(), config)
}

/// `doc` is an error in strict mode, and in lax mode declares the classes
/// `iris`.
#[rstest]
// ROBOT writes slashes, colons and percent signs in local names
#[case("Ontology(Declaration(Class(:a/b)))", &["http://e.com/o#a/b"])]
#[case("Ontology(Declaration(Class(:c:d%20)))", &["http://e.com/o#c:d%20"])]
#[case("Ontology(Declaration(Class(<rel>)) Declaration(Class(<>)))",
       &["http://e.com/o#rel", "http://e.com/o#"])]
#[case("Ontology(Declaration(Class(<http://e.com/{x}>)))", &["http://e.com/{x}"])]
fn lax_iris(#[case] body: &str, #[case] iris: &[&str]) {
    let doc = format!("Prefix(:=<http://e.com/o#>)\n{body}");
    assert!(nom_read(&doc).is_err(), "strict accepts {doc}");

    let (ont, _) = lax_read(&doc).unwrap();
    let mut found: Vec<String> = ont
        .into_iter()
        .filter_map(|c| match c.component {
            crate::model::Component::DeclareClass(d) => Some(d.0.0.to_string()),
            _ => None,
        })
        .collect();
    found.sort();
    let mut iris: Vec<_> = iris.to_vec();
    iris.sort();
    assert_eq!(found, iris);
}

#[test]
fn lax_relative_prefix_follows_the_default_prefix() {
    let doc = "Prefix(:=<http://e.com/o#>) Prefix(ex:=<rel/>) Ontology()";
    assert!(nom_read(doc).is_err());
    let (_, prefixes) = lax_read(doc).unwrap();
    assert_eq!(
        prefixes.expand_curie_string("ex:A").unwrap(),
        "http://e.com/o#rel/A"
    );
}

/// OWL API writes an anonymous individual as a bare node id.
#[test]
fn lax_bare_node_id() {
    let doc = "Prefix(:=<http://e.com/o#>) Ontology(
        ClassAssertion(:C anon000001)
        AnnotationAssertion(:p anon000001 anon000002)
        ClassAssertion(ObjectComplementOf (:C) :i))";
    assert!(nom_read(doc).is_err());
    let (ont, _) = lax_read(doc).unwrap();
    let canonical = "Prefix(:=<http://e.com/o#>) Ontology(
        ClassAssertion(:C _:anon000001)
        AnnotationAssertion(:p _:anon000001 _:anon000002)
        ClassAssertion(ObjectComplementOf(:C) :i))";
    assert_eq!(ont, nom_read(canonical).unwrap().0);
}

/// Lax reading changes nothing about a document that strict mode reads.
#[rstest]
fn lax_same_as_strict(#[files("src/ont/owl-functional/*.ofn")] resource: PathBuf) {
    let doc = slurp::read_all_to_string(&resource).unwrap();
    if let Ok((strict, _)) = nom_read(&doc) {
        assert_eq!(lax_read(&doc).unwrap().0, strict);
    }
}
