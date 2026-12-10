//! The signature of an ontology: the IRIs of the classes, properties and named
//! individuals that it uses.
//!
//! An answer should cover all of them, so that a class hierarchy has every class
//! and realisation every named individual. A reasoner's own output may leave
//! some out, such as a class that is only declared. So each adapter takes the
//! list from here and not from its reasoner, and all of them answer about the
//! same things.

use std::collections::BTreeSet;

use horned_owl::model::{Class, DataProperty, ForIRI, IRI, NamedIndividual, ObjectProperty};
use horned_owl::ontology::set::SetOntology;
use horned_owl::visitor::immutable::{Visit, Walk};

/// The IRIs of the classes, object properties, data properties and named
/// individuals in the logical axioms and declarations of an ontology.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Signature<A> {
    pub classes: BTreeSet<IRI<A>>,
    pub object_properties: BTreeSet<IRI<A>>,
    pub data_properties: BTreeSet<IRI<A>>,
    pub individuals: BTreeSet<IRI<A>>,
}

impl<A: ForIRI> Signature<A> {
    pub fn of(ontology: &SetOntology<A>) -> Self {
        let mut walk = Walk::new(Signature {
            classes: BTreeSet::new(),
            object_properties: BTreeSet::new(),
            data_properties: BTreeSet::new(),
            individuals: BTreeSet::new(),
        });
        walk.set_ontology(ontology);
        walk.into_visit()
    }
}

impl<A: ForIRI> Visit<A> for Signature<A> {
    fn visit_class(&mut self, c: &Class<A>) {
        self.classes.insert(c.0.clone());
    }

    fn visit_object_property(&mut self, p: &ObjectProperty<A>) {
        self.object_properties.insert(p.0.clone());
    }

    fn visit_data_property(&mut self, p: &DataProperty<A>) {
        self.data_properties.insert(p.0.clone());
    }

    fn visit_named_individual(&mut self, i: &NamedIndividual<A>) {
        self.individuals.insert(i.0.clone());
    }
}
