//! A hierarchy of great depth: no query may recurse on the stack, and the
//! direct hierarchy must not cost the square of the depth.

use horned_owl::model::{Build, MutableOntology, RcStr, SubClassOf};
use horned_owl::ontology::set::SetOntology;
use horned_structural::Structural;

const DEPTH: usize = 100_000;

/// A chain, `C0` below `C1` and so on to `C(DEPTH - 1)`; closed into a cycle
/// if `cycle`.
fn chain(build: &Build<RcStr>, cycle: bool) -> Structural<RcStr> {
    let class = |i| build.class(format!("http://example.com/C{i}"));
    let mut ontology = SetOntology::new();
    let links = if cycle { DEPTH } else { DEPTH - 1 };
    for i in 0..links {
        ontology.insert(SubClassOf {
            sub: class(i).into(),
            sup: class((i + 1) % DEPTH).into(),
        });
    }
    Structural::from_ontology(&ontology)
}

#[test]
fn a_deep_chain() {
    let build = Build::new_rc();
    let reasoner = chain(&build, false);
    let classes = reasoner.classes();
    let first = build.iri("http://example.com/C0");
    let last = build.iri(format!("http://example.com/C{}", DEPTH - 1));

    // Every other class, and `owl:Thing`.
    assert_eq!(classes.supers(&first).unwrap().len(), DEPTH);
    assert_eq!(classes.subs(&last).unwrap().len(), DEPTH - 1);
    assert_eq!(classes.direct_supers(&first).unwrap().len(), 1);
    assert_eq!(classes.direct_subs(&last).unwrap().len(), 1);
    assert!(classes.is_below(&first, &last));
    assert_eq!(classes.roots().len(), 1);
    // One for each link, and the last below `owl:Thing`.
    assert_eq!(classes.direct_pairs().count(), DEPTH);
}

#[test]
fn a_long_cycle() {
    let build = Build::new_rc();
    let reasoner = chain(&build, true);
    let classes = reasoner.classes();
    let first = build.iri("http://example.com/C0");

    assert_eq!(classes.equivalents(&first).unwrap().len(), DEPTH);
    assert_eq!(classes.roots().len(), DEPTH);
}
