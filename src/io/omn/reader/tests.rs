use std::path::PathBuf;

use rstest::rstest;

use crate::io::StreamComponent;
use crate::model::{AnnotatedComponent, RcStr};
use crate::ontology::set::SetOntology;

type Read = Result<(SetOntology<RcStr>, curie::PrefixMapping), crate::error::HornedError>;

fn nom_read(doc: &str) -> Read {
    super::read(doc.as_bytes(), Default::default())
}

fn stream_all(doc: &str, chunk: usize) -> Vec<StreamComponent<AnnotatedComponent<RcStr>>> {
    let reader = super::Reader::new(doc.as_bytes(), Default::default()).with_chunk_size(chunk);
    reader.map(|i| i.unwrap()).collect()
}

/// The units found must not depend on how the input is cut into reads.
#[rstest]
fn chunked_same_as_whole(#[files("src/ont/owl-manchester/*.omn")] resource: PathBuf) {
    let doc = slurp::read_all_to_string(&resource).unwrap();
    if super::read::<_, _, SetOntology<RcStr>, _>(doc.as_bytes(), Default::default()).is_err() {
        return;
    }
    let whole = stream_all(&doc, 1 << 20);
    for chunk in [1, 7, 64] {
        assert_eq!(whole, stream_all(&doc, chunk), "chunk size {chunk}");
    }
}

mod writing {
    use super::*;
    use crate::io::{component_stream, prefix_stream};
    use crate::model::MutableOntology;
    use crate::ontology::component_mapped::ComponentMappedOntology;

    fn load(
        path: &PathBuf,
    ) -> Option<(ComponentMappedOntology<RcStr, RcStr_>, curie::PrefixMapping)> {
        let doc = slurp::read_all_to_string(path).unwrap();
        let (ont, pm): (SetOntology<RcStr>, _) = nom_read(&doc).ok()?;
        Some((ont.into(), pm))
    }

    type RcStr_ = std::rc::Rc<crate::model::AnnotatedComponent<RcStr>>;

    fn streamed(
        ont: &ComponentMappedOntology<RcStr, RcStr_>,
        pm: &curie::PrefixMapping,
        chunk: usize,
    ) -> String {
        let items = prefix_stream(pm).chain(component_stream(ont));
        let out = crate::io::omn::write_stream_chunked(Vec::new(), items, chunk).unwrap();
        String::from_utf8(out).unwrap()
    }

    /// With room for everything the streamed document is the batch one.
    #[rstest]
    fn one_chunk_same_as_write(#[files("src/ont/owl-manchester/*.omn")] resource: PathBuf) {
        let Some((ont, pm)) = load(&resource) else {
            return;
        };
        let batch = crate::io::omn::write(Vec::new(), &ont, Some(&pm)).unwrap();
        assert_eq!(
            String::from_utf8(batch).unwrap(),
            streamed(&ont, &pm, usize::MAX)
        );
    }

    /// Small chunks repeat frames, which must not change what is read.
    #[rstest]
    fn small_chunks_read_back_the_same(#[files("src/ont/owl-manchester/*.omn")] resource: PathBuf) {
        let Some((ont, pm)) = load(&resource) else {
            return;
        };
        let batch =
            String::from_utf8(crate::io::omn::write(Vec::new(), &ont, Some(&pm)).unwrap()).unwrap();
        let (expected, _) = nom_read(&batch).unwrap();
        for chunk in [1, 2, 5] {
            let text = streamed(&ont, &pm, chunk);
            let (got, _) = nom_read(&text).unwrap_or_else(|e| panic!("chunk {chunk}: {e}\n{text}"));
            pretty_assertions::assert_eq!(expected, got, "chunk {chunk}:\n{text}");
        }
    }

    /// A document written in memory can be read one item at a time, with no
    /// prescan: data properties and datatypes come before their uses.
    #[test]
    fn written_document_streams_back_the_same() {
        let ofn = "Prefix(:=<http://ex/>)\nPrefix(xsd:=<http://www.w3.org/2001/XMLSchema#>)\nOntology(<http://ex/o>\n\
            Declaration(Class(:A))\nDeclaration(DataProperty(:p))\nDeclaration(Datatype(:dt))\n\
            DatatypeDefinition(:dt xsd:integer)\n\
            SubClassOf(:A DataSomeValuesFrom(:p :dt))\n\
            SubClassOf(:A DataAllValuesFrom(:p xsd:string))\n\
            HasKey(:A () (:p))\n)";
        let (ont, pm): (SetOntology<RcStr>, _) =
            crate::io::ofn::reader::read(&mut ofn.as_bytes(), Default::default()).unwrap();
        let cmo: ComponentMappedOntology<RcStr, RcStr_> = ont.clone().into();
        let text =
            String::from_utf8(crate::io::omn::write(Vec::new(), &cmo, Some(&pm)).unwrap()).unwrap();
        let mut got = SetOntology::new_rc();
        for item in super::super::Reader::new(text.as_bytes(), Default::default()) {
            if let StreamComponent::Component(ac) = item.unwrap() {
                got.insert(ac);
            }
        }
        pretty_assertions::assert_eq!(ont, got, "{text}");
    }

    /// Stream write then stream read gives what batch write then read gives.
    fn assert_stream_matches_batch(ont: SetOntology<RcStr>) {
        let pm = curie::PrefixMapping::default();
        let cmo: ComponentMappedOntology<RcStr, RcStr_> = ont.into();
        let batch =
            String::from_utf8(crate::io::omn::write(Vec::new(), &cmo, Some(&pm)).unwrap()).unwrap();
        let (expected, _): (SetOntology<RcStr>, _) = nom_read(&batch).unwrap();
        for chunk in [1, usize::MAX] {
            let text = streamed(&cmo, &pm, chunk);
            let mut got = SetOntology::new_rc();
            for item in super::super::Reader::new(text.as_bytes(), Default::default()) {
                if let StreamComponent::Component(ac) = item.unwrap() {
                    got.insert(ac);
                }
            }
            pretty_assertions::assert_eq!(expected, got, "chunk {chunk}:\n{text}");
        }
    }

    fn orphan_assertion(
        b: &crate::model::Build<RcStr>,
        p: &str,
    ) -> crate::model::AnnotationAssertion<RcStr> {
        crate::model::AnnotationAssertion {
            subject: b.iri("http://ex/orphan").into(),
            ann: crate::model::Annotation {
                ap: b.annotation_property(p),
                av: crate::model::Literal::Simple {
                    literal: "v".to_string(),
                }
                .into(),
                ann: Default::default(),
            },
        }
    }

    /// A one-member DifferentIndividuals has no readable form; written after
    /// an orphan annotation assertion it must not take the general block with
    /// it.
    #[test]
    fn singleton_different_individuals_keeps_general_block() {
        use crate::model::*;
        let b = Build::new_rc();
        let assertion = orphan_assertion(&b, "http://ex/p");
        let one = |c: Component<RcStr>| {
            Ok(StreamComponent::Component(std::rc::Rc::new(
                AnnotatedComponent::from(c),
            )))
        };
        let items = vec![
            one(assertion.clone().into()),
            one(
                DifferentIndividuals(vec![Individual::Named(b.named_individual("http://ex/i"))])
                    .into(),
            ),
            one(SameIndividual(vec![Individual::Named(b.named_individual("http://ex/j"))]).into()),
        ];
        let out = crate::io::omn::write_stream_chunked(Vec::new(), items.into_iter(), 1).unwrap();
        let text = String::from_utf8(out).unwrap();
        let (got, _): (SetOntology<RcStr>, _) = nom_read(&text).unwrap();
        let comps: Vec<_> = got.iter().map(|ac| ac.component.clone()).collect();
        assert!(comps.contains(&assertion.into()), "{text}");
    }

    /// An annotated declaration is written to the general block, so
    /// assertions on the entity must not become a frame that declares it again.
    #[test]
    fn annotated_declaration_gets_no_extra_declaration() {
        use crate::model::*;
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        let ap = b.annotation_property("http://ex/p");
        o.insert(AnnotatedComponent {
            component: DeclareAnnotationProperty(ap.clone()).into(),
            ann: [Annotation {
                ap: b.annotation_property("http://ex/q"),
                av: Literal::Simple {
                    literal: "d".to_string(),
                }
                .into(),
                ann: Default::default(),
            }]
            .into_iter()
            .collect(),
        });
        o.insert(AnnotationAssertion {
            subject: b.iri("http://ex/p").into(),
            ann: Annotation {
                ap: b.annotation_property("http://ex/q"),
                av: Literal::Simple {
                    literal: "v".to_string(),
                }
                .into(),
                ann: Default::default(),
            },
        });
        assert_stream_matches_batch(o);
    }

    /// Components of an annotated class that reach the writer in later chunks
    /// must not declare it again without the annotations.
    #[rstest]
    fn annotated_class_split_across_chunks(#[values(true, false)] adjacent: bool) {
        use crate::model::*;
        let b = Build::new_rc();
        let ann = |v: &str| Annotation {
            ap: b.annotation_property("http://ex/q"),
            av: Literal::Simple {
                literal: v.to_string(),
            }
            .into(),
            ann: Default::default(),
        };
        let a = b.class("http://ex/A");
        let sub = |sup: &str| -> AnnotatedComponent<RcStr> {
            SubClassOf {
                sub: a.clone().into(),
                sup: b.class(sup).into(),
            }
            .into()
        };
        let other: AnnotatedComponent<RcStr> = DeclareClass(b.class("http://ex/Z")).into();
        let declaration = AnnotatedComponent {
            component: DeclareClass(a.clone()).into(),
            ann: [ann("d")].into_iter().collect(),
        };
        let label: AnnotatedComponent<RcStr> = AnnotationAssertion {
            subject: a.0.clone().into(),
            ann: ann("v"),
        }
        .into();
        let comps = if adjacent {
            vec![other, declaration, label, sub("http://ex/B"), sub("http://ex/C")]
        } else {
            vec![
                declaration,
                other,
                label,
                DeclareClass(b.class("http://ex/Y")).into(),
                sub("http://ex/B"),
            ]
        };
        let expected: SetOntology<RcStr> = comps.iter().cloned().collect();
        for chunk in [1, 2] {
            let items = comps
                .iter()
                .map(|c| Ok(StreamComponent::Component(std::rc::Rc::new(c.clone()))));
            let out = crate::io::omn::write_stream_chunked(Vec::new(), items, chunk).unwrap();
            let text = String::from_utf8(out).unwrap();
            let (got, _): (SetOntology<RcStr>, _) = nom_read(&text).unwrap();
            pretty_assertions::assert_eq!(expected, got, "chunk {chunk}:\n{text}");
        }
    }
}

mod predefined_prefixes {
    use super::*;

    const BODY: &str = "Class: :A\n    SubClassOf: owl:Thing\n    Annotations: rdfs:label \"A\"^^xsd:string, rdfs:seeAlso rdf:nil\n\
                        DataProperty: :p\n    Range: xsd:string\n";

    fn doc(prefixes: &str) -> String {
        format!(
            "Prefix: : <http://example.com/>\n{prefixes}Ontology: <http://example.com/o>\n{BODY}"
        )
    }

    fn declared() -> String {
        doc("Prefix: owl: <http://www.w3.org/2002/07/owl#>\n\
             Prefix: rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>\n\
             Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>\n\
             Prefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n")
    }

    fn names(pm: &curie::PrefixMapping) -> Vec<String> {
        pm.mappings().map(|(p, _)| p.to_string()).collect()
    }

    /// Predefined prefixes expand undeclared; the mapping holds only declared ones.
    #[test]
    fn expand_without_declaration() {
        let (expected, _) = nom_read(&declared()).unwrap();
        let implicit = doc("");
        let batch = nom_read(&implicit).unwrap();
        let streamed: Vec<_> = stream_all(&implicit, 7);
        let mut ont = SetOntology::<RcStr>::default();
        for i in streamed {
            if let StreamComponent::Component(c) = i {
                crate::model::MutableOntology::insert(&mut ont, c);
            }
        }
        assert_eq!(batch.0, expected);
        assert_eq!(ont, expected);
        assert_eq!(names(&batch.1), vec![""]);
    }

    /// A declared prefix wins over the predefined one.
    #[test]
    fn redeclared_prefix_wins() {
        let d = "Prefix: owl: <http://example.com/>\nOntology: <http://example.com/o>\nClass: owl:Thing\n";
        let (ont, pm) = nom_read(d).unwrap();
        let text = format!("{:?}", ont.iter().collect::<Vec<_>>());
        assert!(text.contains("http://example.com/Thing"), "{text}");
        assert!(!text.contains("owl#Thing"), "{text}");
        assert_eq!(names(&pm), vec!["owl"]);
    }

    /// Other undeclared prefixes are still an error.
    #[test]
    fn unknown_prefix_errors() {
        let d = "Ontology: <http://example.com/o>\nClass: foo:A\n";
        let e = nom_read(d).unwrap_err().to_string();
        assert!(e.contains("undefined prefix"), "{e}");
        let streamed: Vec<_> =
            super::super::Reader::<RcStr, _, _>::new(d.as_bytes(), Default::default()).collect();
        assert!(streamed.iter().any(|i| i.is_err()));
    }
}

/// A parenthesised filler is data when a known datatype or a literal
/// enumeration follows IRIs joined by `or`/`and`: neither can stand in a
/// class expression.
#[rstest]
#[case(
    r#":load only (:Percentage or {"0.0"^^xsd:decimal})"#,
    "DataAllValuesFrom"
)]
#[case(":load some (:Percentage and xsd:decimal)", "DataSomeValuesFrom")]
#[case(":load some (xsd:decimal and :Percentage)", "DataSomeValuesFrom")]
#[case(":load only (:Percentage or not xsd:decimal)", "DataAllValuesFrom")]
#[case(":hasPart only (:Axle or :Wheel)", "ObjectAllValuesFrom")]
fn data_range_after_custom_datatype(#[case] filler: &str, #[case] kind: &str) {
    let doc = format!(
        "Prefix: : <http://t/>\nPrefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n\
         Ontology: <http://t/o>\nClass: :A\n    SubClassOf: {filler}\n"
    );
    let (ont, _) = nom_read(&doc).unwrap_or_else(|e| panic!("{filler}: {e}"));
    let sub = ont
        .iter()
        .find_map(|c| match &c.component {
            crate::model::Component::SubClassOf(s) => Some(format!("{:?}", s.sup)),
            _ => None,
        })
        .expect("a SubClassOf axiom");
    assert!(sub.starts_with(kind), "{filler}: {sub}");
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

/// A frame with a class expression, data range or annotation nested `depth`
/// levels deep.
fn nested_frame(kind: &str, depth: usize) -> String {
    let frame = match kind {
        "not" => format!(
            "Class: :A\n    SubClassOf: {}:B{}",
            "not (".repeat(depth),
            ")".repeat(depth)
        ),
        "some" => format!("Class: :A\n    SubClassOf: {}:B", ":p some ".repeat(depth)),
        "data" => format!(
            "DataProperty: :d\n    Range: {}xsd:string{}",
            "not (".repeat(depth),
            ")".repeat(depth)
        ),
        "annotation" => format!(
            "Class: :A\n    {}rdfs:comment \"y\"{}",
            "Annotations: ".repeat(depth),
            " rdfs:comment \"y\"".repeat(depth - 1)
        ),
        _ => unreachable!(),
    };
    format!(
        "Prefix: : <http://e.com/>\nPrefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n\
         Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>\nOntology: <http://e.com/o>\n{frame}\n"
    )
}

/// Nesting deeper than the limit is an error, not a stack overflow; nesting
/// up to the limit reads. Every primary counts as a level, the innermost
/// class or datatype too.
#[rstest]
fn nesting_is_limited(#[values("not", "some", "data", "annotation")] kind: &str) {
    let limit = crate::io::ofn::reader::error::MAX_NESTING;
    let levels = if kind == "annotation" {
        limit
    } else {
        limit - 1
    };
    assert_eq!(
        nom_read_on_small_stack(nested_frame(kind, levels)).map(|n| n > 0),
        Ok(true)
    );
    let e = nom_read_on_small_stack(nested_frame(kind, 100_000)).unwrap_err();
    assert!(e.contains("nested more than"), "{e}");
}

fn rule_lengths(doc: &str, chunk: usize) -> Vec<(usize, usize)> {
    stream_all(doc, chunk)
        .into_iter()
        .filter_map(|i| match i {
            StreamComponent::Component(AnnotatedComponent {
                component: crate::model::Component::Rule(r),
                ..
            }) => Some((r.body.len(), r.head.len())),
            _ => None,
        })
        .collect()
}

/// Either atom list of a rule may be empty. The last case has a head atom
/// whose prefix looks like a frame keyword.
#[rstest]
fn rule_atom_lists(
    #[values(
        ("class:C(?<http://e.com/x>) ->", (1, 0)),
        ("-> class:C(?<http://e.com/x>)", (0, 1)),
        ("->", (0, 0)),
        ("-> # nothing", (0, 0)),
        ("-> class:C(?<http://e.com/x>)\nRule: ->\nClass: <http://e.com/D>", (0, 1)),
        ("class:C(?<http://e.com/x>) -> class:C(?<http://e.com/x>)", (1, 1))
    )]
    case: (&str, (usize, usize)),
    #[values(1, 1 << 20)] chunk: usize,
) {
    let (rule, lengths) = case;
    let doc = format!("Prefix: class: <http://e.com/>\nOntology: <http://e.com/o>\nRule: {rule}\n");
    assert_eq!(rule_lengths(&doc, chunk).first(), Some(&lengths));
}

#[test]
fn xsd_string_is_a_simple_literal() {
    let (ont, _) = nom_read(
        "Prefix: : <http://e.com/>\n\
         Ontology: <http://e.com/o>\n\
         DataProperty: :p\n\
         Individual: :i\n    Facts: :p \"a\", :p \"a\"^^xsd:string, \
         :p \"a\"^^<http://www.w3.org/2001/XMLSchema#string>\n",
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
        "Prefix: : <http://e.com/>\n\
         Prefix: rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>\n\
         Ontology: <http://e.com/o>\n\
         DataProperty: :p\n\
         Individual: :i\n    Facts: :p \"d@en\"^^rdf:PlainLiteral, \
         :p \"c@\"^^rdf:PlainLiteral, :p \"x\"^^rdf:PlainLiteral\n",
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

fn lax_read(doc: &str) -> Read {
    let build = crate::model::Build::new_rc();
    let mut config = crate::io::ParserConfiguration::new(&build);
    config.lax = true;
    super::read(doc.as_bytes(), config)
}

/// `odd` is an error in strict mode, and in lax mode reads as `plain` does
/// in strict mode.
#[rstest]
#[case::any_full_iri("Class: <http://e.com/a|b>", "Class: <http://e.com/a%7Cb>")]
#[case::prefix_name_alone("Class: A SubClassOf: ex:", "Class: A SubClassOf: <http://e.com/ex#>")]
#[case::exponent(
    "Individual: i Facts: p 1e3",
    "Individual: i Facts: p \"1e3\"^^xsd:decimal"
)]
#[case::undeclared_dc(
    "AnnotationProperty: dc:title",
    "AnnotationProperty: <http://purl.org/dc/elements/1.1/title>"
)]
fn lax_forms(#[case] odd: &str, #[case] plain: &str) {
    const HEAD: &str = "Prefix: : <http://e.com/o#>\nPrefix: ex: <http://e.com/ex#>\n\
                        Prefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n\
                        Ontology: <http://e.com/o>\nDataProperty: p\n";
    let odd = format!("{HEAD}{odd}\n");
    assert!(nom_read(&odd).is_err(), "strict accepts {odd}");
    let (found, _) = lax_read(&odd).unwrap();

    // `|` is no IRI character, so strict mode cannot state that case.
    if plain.contains("%7C") {
        assert!(
            format!("{found:?}").contains("http://e.com/a|b"),
            "{found:?}"
        );
    } else {
        assert_eq!(found, nom_read(&format!("{HEAD}{plain}\n")).unwrap().0);
    }
}

#[rstest]
#[case("ObjectProperty")]
#[case("DataProperty")]
fn lax_annotated_characteristics(#[case] frame: &str) {
    let doc = format!(
        "Prefix: : <http://e.com/o#>\nOntology: <http://e.com/o>\nAnnotationProperty: n\n\
         {frame}: p\n  Characteristics: Functional, Annotations: n \"t\" Functional\n"
    );
    assert!(nom_read(&doc).is_err());
    let (ont, _) = lax_read(&doc).unwrap();
    let mut annotations: Vec<usize> = ont
        .into_iter()
        .filter(|c| {
            matches!(
                c.component,
                crate::model::Component::FunctionalObjectProperty(_)
                    | crate::model::Component::FunctionalDataProperty(_)
            )
        })
        .map(|c| c.ann.len())
        .collect();
    annotations.sort();
    assert_eq!(annotations, [0, 1]);
}

/// Lax reading changes nothing about a document that strict mode reads.
#[rstest]
fn lax_same_as_strict(#[files("src/ont/owl-manchester/*.omn")] resource: PathBuf) {
    let doc = slurp::read_all_to_string(&resource).unwrap();
    if let Ok((strict, _)) = nom_read(&doc) {
        assert_eq!(lax_read(&doc).unwrap().0, strict);
    }
}
