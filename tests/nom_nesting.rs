//! Deep nesting must be an error, not a stack overflow, on every nom reader path.

use std::io::Cursor;

use horned_owl::io::ParserConfiguration;
use horned_owl::io::ofn::reader as ofn;
use horned_owl::io::omn;
use horned_owl::model::*;
use horned_owl::ontology::set::SetOntology;
use rstest::rstest;

const OFN_HEAD: &str = "Prefix(:=<http://e.com/>) Prefix(xsd:=<http://www.w3.org/2001/XMLSchema#>) \
Prefix(rdfs:=<http://www.w3.org/2000/01/rdf-schema#>) Ontology(";

const OMN_HEAD: &str = "Prefix: : <http://e.com/>\nPrefix: xsd: <http://www.w3.org/2001/XMLSchema#>\n\
Prefix: rdfs: <http://www.w3.org/2000/01/rdf-schema#>\nOntology: <http://e.com/o>\n";

/// Runs `f` on a thread with the usual 2 MiB stack.
fn small_stack<T: Send + 'static>(f: impl FnOnce() -> T + Send + 'static) -> T {
    std::thread::Builder::new()
        .stack_size(2 << 20)
        .spawn(f)
        .unwrap()
        .join()
        .unwrap()
}

fn read_ofn(doc: String, how: &str) -> Result<usize, String> {
    let how = how.to_string();
    small_stack(move || {
        let b = Build::new_rc();
        let cfg = ParserConfiguration::<RcStr, _>::default();
        let _ = &b;
        let mut r = Cursor::new(doc.into_bytes());
        let res: Result<(SetOntology<RcStr>, _), _> = if how == "stream" {
            ofn::read(&mut r, cfg)
        } else {
            ofn::read_in_memory(&mut r, cfg)
        };
        res.map(|(o, _)| o.iter().count())
            .map_err(|e| e.to_string())
    })
}

fn read_omn(doc: String) -> Result<usize, String> {
    small_stack(move || {
        let cfg = ParserConfiguration::<RcStr, _>::default();
        let res: Result<(SetOntology<RcStr>, _), _> = omn::read(Cursor::new(doc.into_bytes()), cfg);
        res.map(|(o, _)| o.iter().count())
            .map_err(|e| e.to_string())
    })
}

fn rep(open: &str, close: &str, inner: &str, n: usize) -> String {
    format!("{}{inner}{}", open.repeat(n), close.repeat(n))
}

fn ofn_doc(kind: &str, n: usize) -> String {
    let body = match kind {
        "complement" => format!(
            "SubClassOf(:A {})",
            rep("ObjectComplementOf(", ")", ":B", n)
        ),
        "intersection_first" => format!(
            "SubClassOf(:A {})",
            rep("ObjectIntersectionOf(", " :C)", ":B", n)
        ),
        "intersection_last" => format!(
            "SubClassOf(:A {})",
            rep("ObjectIntersectionOf(:C ", ")", ":B", n)
        ),
        "union" => format!("SubClassOf(:A {})", rep("ObjectUnionOf(:C ", ")", ":B", n)),
        "all" => format!(
            "SubClassOf(:A {})",
            rep("ObjectAllValuesFrom(:p ", ")", ":B", n)
        ),
        "min" => format!(
            "SubClassOf(:A {})",
            rep("ObjectMinCardinality(1 :p ", ")", ":B", n)
        ),
        "inverse" => format!(
            "SubClassOf(:A {})",
            rep("ObjectSomeValuesFrom(ObjectInverseOf(:p) ", ")", ":B", n)
        ),
        "data_some" => format!(
            "SubClassOf(:A DataSomeValuesFrom(:d {}))",
            rep("DataComplementOf(", ")", "xsd:string", n)
        ),
        "data_intersection" => format!(
            "DataPropertyRange(:d {})",
            rep("DataIntersectionOf(xsd:string ", ")", "xsd:string", n)
        ),
        "data_union" => format!(
            "DataPropertyRange(:d {})",
            rep("DataUnionOf(", " xsd:string)", "xsd:string", n)
        ),
        "annotation_value" => format!(
            "AnnotationAssertion({} rdfs:label :A \"x\")",
            rep(
                "Annotation(",
                " rdfs:comment \"y\")",
                "Annotation(rdfs:comment \"z\")",
                n - 1
            )
        ),
        "axiom_annotation" => format!(
            "SubClassOf({} :A :B)",
            rep(
                "Annotation(",
                " rdfs:comment \"y\")",
                "Annotation(rdfs:comment \"z\")",
                n - 1
            )
        ),
        "swrl" => format!(
            "DLSafeRule(Body(ClassAtom({} Variable(:x))) Head(ClassAtom(:A Variable(:x))))",
            rep("ObjectComplementOf(", ")", ":B", n)
        ),
        "has_key" => format!("HasKey({} () ())", rep("ObjectComplementOf(", ")", ":B", n)),
        "equivalent" => format!(
            "EquivalentClasses(:A {})",
            rep("ObjectComplementOf(", ")", ":B", n)
        ),
        "class_assertion" => format!(
            "ClassAssertion({} :i)",
            rep("ObjectComplementOf(", ")", ":B", n)
        ),
        _ => unreachable!(),
    };
    format!("{OFN_HEAD}{body})")
}

fn omn_doc(kind: &str, n: usize) -> String {
    let frame = match kind {
        "not" => format!("Class: :A\n SubClassOf: {}", rep("not (", ")", ":B", n)),
        "paren" => format!("Class: :A\n SubClassOf: {}", rep("(", ")", ":B", n)),
        "and_paren" => format!("Class: :A\n SubClassOf: {}", rep(":C and (", ")", ":B", n)),
        "or_paren" => format!("Class: :A\n SubClassOf: {}", rep(":C or (", ")", ":B", n)),
        "and_chain" => format!("Class: :A\n SubClassOf: {}:B", ":C and ".repeat(n)),
        "or_chain" => format!("Class: :A\n SubClassOf: {}:B", ":C or ".repeat(n)),
        "some" => format!("Class: :A\n SubClassOf: {}:B", ":p some ".repeat(n)),
        "only" => format!("Class: :A\n SubClassOf: {}:B", ":p only ".repeat(n)),
        "min" => format!("Class: :A\n SubClassOf: {}:B", ":p min 1 ".repeat(n)),
        "inverse" => format!("Class: :A\n SubClassOf: {}:B", "inverse :p some ".repeat(n)),
        "not_some" => format!("Class: :A\n SubClassOf: {}:B", "not :p some ".repeat(n)),
        "equivalent" => format!("Class: :A\n EquivalentTo: {}", rep("not (", ")", ":B", n)),
        "data_not" => format!(
            "DataProperty: :d\n Range: {}",
            rep("not (", ")", "xsd:string", n)
        ),
        "data_paren" => format!(
            "DataProperty: :d\n Range: {}",
            rep("(", ")", "xsd:string", n)
        ),
        "data_and" => format!(
            "DataProperty: :d\n Range: {}",
            rep("xsd:string and (", ")", "xsd:string", n)
        ),
        "data_some" => format!(
            "Class: :A\n SubClassOf: :d some {}",
            rep("not (", ")", "xsd:string", n)
        ),
        "annotation" => format!(
            "Class: :A\n {}rdfs:comment \"y\"{}",
            "Annotations: ".repeat(n),
            " rdfs:comment \"y\"".repeat(n.saturating_sub(1))
        ),
        "individual_facts" => format!("Individual: :i\n Types: {}", rep("not (", ")", ":B", n)),
        "rule" => format!("Rule: {}", rep("not (", ")", ":B(?x)", n)),
        _ => unreachable!(),
    };
    format!("{OMN_HEAD}{frame}\n")
}

const DEEP: usize = 50_000;

#[rstest]
fn ofn_deep_is_an_error(
    #[values(
        "complement",
        "intersection_first",
        "intersection_last",
        "union",
        "all",
        "min",
        "inverse",
        "data_some",
        "data_intersection",
        "data_union",
        "annotation_value",
        "axiom_annotation",
        "swrl",
        "has_key",
        "equivalent",
        "class_assertion"
    )]
    kind: &str,
    #[values("stream", "memory")] how: &str,
) {
    let e = read_ofn(ofn_doc(kind, DEEP), how).unwrap_err();
    assert!(e.contains("nested more than"), "{kind} {how}: {e}");
}

#[rstest]
fn omn_deep_is_an_error(
    #[values(
        "not",
        "paren",
        "and_paren",
        "or_paren",
        "some",
        "only",
        "min",
        "inverse",
        "not_some",
        "equivalent",
        "data_not",
        "data_paren",
        "data_and",
        "data_some",
        "annotation",
        "individual_facts",
        "rule"
    )]
    kind: &str,
) {
    let e = read_omn(omn_doc(kind, DEEP)).unwrap_err();
    assert!(e.contains("nested more than"), "{kind}: {e}");
}

/// Long flat chains are read iteratively, so they are not nesting.
#[rstest]
fn omn_flat_chains_are_not_nesting(#[values("and_chain", "or_chain")] kind: &str) {
    assert!(read_omn(omn_doc(kind, DEEP)).is_ok());
}

/// The limit is exact: `MAX_NESTING` levels read, one more is an error.
#[rstest]
fn ofn_limit_is_exact(
    #[values("complement", "intersection_last", "data_some", "annotation_value")] kind: &str,
    #[values("stream", "memory")] how: &str,
) {
    // The enclosing DataSomeValuesFrom is a level of its own.
    let limit = if kind == "data_some" { 127 } else { 128 };
    let r = read_ofn(ofn_doc(kind, limit), how);
    assert!(r.is_ok(), "{kind} {how}: {r:?}");
    let e = read_ofn(ofn_doc(kind, limit + 1), how).unwrap_err();
    assert!(
        e.contains("nested more than 128 levels deep"),
        "{kind} {how}: {e}"
    );
}

/// In Manchester Syntax the innermost class or datatype counts as a level too.
#[rstest]
fn omn_limit_is_exact(#[values("not", "paren", "data_not", "equivalent")] kind: &str) {
    let limit = 128;
    assert!(read_omn(omn_doc(kind, limit - 1)).is_ok(), "{kind}");
    let e = read_omn(omn_doc(kind, limit)).unwrap_err();
    assert!(
        e.contains("nested more than 128 levels deep"),
        "{kind}: {e}"
    );
}

/// The standalone class expression parser is limited too.
#[rstest]
fn omn_parse_class_expression_is_limited(#[values("not", "paren", "some")] kind: &str) {
    let parse = |n: usize| {
        let s = match kind {
            "not" => rep("not (", ")", ":B", n),
            "paren" => rep("(", ")", ":B", n),
            _ => format!("{}:B", ":p some ".repeat(n)),
        };
        small_stack(move || {
            let mut pm = curie::PrefixMapping::default();
            pm.add_prefix("", "http://e.com/").unwrap();
            let b = Build::<RcStr>::new();
            horned_owl::io::omn::parse_class_expression(&s, &pm, &b)
                .map(|_| ())
                .map_err(|e| e.to_string())
        })
    };
    assert!(parse(127).is_ok(), "{kind}");
    let e = parse(DEEP).unwrap_err();
    assert!(
        e.contains("nested more than 128 levels deep"),
        "{kind}: {e}"
    );
}

/// Mixed constructs nesting alternately still hit the limit.
#[test]
fn ofn_mixed_nesting_is_an_error() {
    let n = 20_000;
    let inner = ":B";
    let s = format!(
        "SubClassOf(:A {})",
        rep(
            "ObjectSomeValuesFrom(:p ObjectUnionOf(:C ObjectComplementOf(",
            ")))",
            inner,
            n
        )
    );
    for how in ["stream", "memory"] {
        let e = read_ofn(format!("{OFN_HEAD}{s})"), how).unwrap_err();
        assert!(e.contains("nested more than"), "{how}: {e}");
    }
}
