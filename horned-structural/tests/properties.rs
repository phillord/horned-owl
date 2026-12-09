//! The class hierarchy of random told graphs, against a naive closure.

use std::collections::BTreeSet;

mod common;

use common::{declaration, iris, sub_class_of};
use horned_owl::model::{AnnotatedComponent, ArcStr, IRI};
use horned_structural::Structural;
use proptest::prelude::*;

/// `owl:Thing`, `owl:Nothing` and a few named classes.
const NAMES: usize = 9;
const THING: usize = 0;
const NOTHING: usize = 1;

/// The entailed order, by Warshall's algorithm.
fn closure(edges: &[(usize, usize)]) -> [[bool; NAMES]; NAMES] {
    let mut below = [[false; NAMES]; NAMES];
    for (a, row) in below.iter_mut().enumerate() {
        row[a] = true;
        row[THING] = true;
    }
    below[NOTHING] = [true; NAMES];
    for &(sub, sup) in edges {
        below[sub][sup] = true;
    }
    for via in 0..NAMES {
        for a in 0..NAMES {
            for b in 0..NAMES {
                below[a][b] |= below[a][via] && below[via][b];
            }
        }
    }
    below
}

fn names(iris: &[IRI<ArcStr>], keep: impl Fn(usize) -> bool) -> Option<BTreeSet<IRI<ArcStr>>> {
    Some(
        (0..NAMES)
            .filter(|&a| keep(a))
            .map(|a| iris[a].clone())
            .collect(),
    )
}

proptest! {
    #[test]
    fn agrees_with_a_naive_closure(
        edges in prop::collection::vec((0..NAMES, 0..NAMES), 0..14)
    ) {
        let iris = iris(NAMES);
        let declarations = iris.iter().map(declaration);
        let axioms = edges
            .iter()
            .map(|&(sub, sup)| sub_class_of(&iris[sub], &iris[sup]));
        let components: Vec<AnnotatedComponent<ArcStr>> =
            declarations.chain(axioms).map(Into::into).collect();
        let reasoner = Structural::new(&components);
        let t = reasoner.classes();

        let below = closure(&edges);
        let strictly = |a: usize, b: usize| below[a][b] && !below[b][a];
        let unsat = |a: usize| below[a][NOTHING];
        let direct = |a: usize, b: usize| {
            strictly(a, b) && !(0..NAMES).any(|c| strictly(a, c) && strictly(c, b))
        };

        for a in 0..NAMES {
            let iri = &iris[a];
            prop_assert_eq!(
                t.equivalents(iri),
                names(&iris, |x| below[a][x] && below[x][a])
            );
            prop_assert_eq!(t.supers(iri), names(&iris, |x| strictly(a, x)));
            prop_assert_eq!(t.subs(iri), names(&iris, |x| strictly(x, a) && !unsat(x)));
            prop_assert_eq!(t.direct_supers(iri), names(&iris, |x| direct(a, x)));
            prop_assert_eq!(
                t.direct_subs(iri),
                names(&iris, |x| direct(x, a) && !unsat(x))
            );
            prop_assert_eq!(
                t.told_supers(iri),
                names(&iris, |x| x != a && edges.contains(&(a, x)))
            );
            for x in 0..NAMES {
                prop_assert_eq!(t.is_below(iri, &iris[x]), below[a][x]);
            }
        }
        prop_assert_eq!(
            Some(t.unsatisfiable()),
            names(&iris, |x| x != NOTHING && unsat(x))
        );
        prop_assert_eq!(
            Some(t.roots()),
            names(&iris, |x| direct(x, THING) && !unsat(x))
        );
        prop_assert_eq!(reasoner.told_inconsistent(), below[THING][NOTHING]);

        let pairs: Vec<_> = t.direct_pairs().collect();
        let expected: BTreeSet<_> = (0..NAMES)
            .flat_map(|a| (0..NAMES).map(move |x| (a, x)))
            .filter(|&(a, x)| direct(a, x) && !unsat(a))
            .map(|(a, x)| (&iris[a], &iris[x]))
            .collect();
        prop_assert_eq!(pairs.len(), expected.len());
        prop_assert_eq!(BTreeSet::from_iter(pairs), expected);
    }
}

/// With `ArcStr`, a reasoner can be shared between threads.
#[test]
fn is_send_and_sync() {
    fn check<T: Send + Sync>() {}
    check::<Structural<ArcStr>>();
}
