//! With no switch, the py-horned-owl compatibility answers as the reasoner
//! does, so that each difference between them is the work of a switch.
#![cfg(feature = "py-compat")]

mod common;

use common::{class, declaration, iris, sub_class_of};
use horned_owl::model::{AnnotatedComponent, ArcStr, Component, EquivalentClasses};
use horned_structural::Structural;
use horned_structural::compat::{Compat, PyClasses};
use proptest::prelude::*;

/// `owl:Thing`, `owl:Nothing` and a few named classes.
const NAMES: usize = 8;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(2000))]

    #[test]
    fn no_switch_is_the_reasoner(
        declared in prop::collection::vec(0..NAMES, 0..NAMES),
        subs in prop::collection::vec((0..NAMES, 0..NAMES), 0..12),
        equivalences in prop::collection::vec((0..NAMES, 0..NAMES), 0..3),
    ) {
        let iris = iris(NAMES);
        let components: Vec<AnnotatedComponent<ArcStr>> = declared
            .iter()
            .map(|&a| declaration(&iris[a]))
            .chain(subs.iter().map(|&(sub, sup)| sub_class_of(&iris[sub], &iris[sup])))
            .chain(equivalences.iter().map(|&(a, x)| {
                let members = vec![class(&iris[a]), class(&iris[x])];
                Component::EquivalentClasses(EquivalentClasses(members))
            }))
            .map(Into::into)
            .collect();

        let reasoner = Structural::new(&components);
        let t = reasoner.classes();
        let py = PyClasses::new(&components, Compat::default());
        // Names which the ontology does not use are known to neither, apart
        // from owl:Thing and owl:Nothing.
        for iri in iris.iter().filter(|iri| t.contains(iri)) {
            prop_assert_eq!(Some(py.supers(iri)), t.supers(iri), "supers of {}", iri);
            prop_assert_eq!(Some(py.subs(iri)), t.subs(iri), "subs of {}", iri);
        }
        prop_assert_eq!(py.roots(), t.roots());
    }
}
