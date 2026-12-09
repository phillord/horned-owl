#![doc = include_str!("../README.md")]
#![forbid(unsafe_code)]
#![warn(missing_docs)]

mod collect;
#[cfg(feature = "py-compat")]
pub mod compat;
mod scc;
mod taxonomy;

use horned_owl::model::{AnnotatedComponent, ForIRI};
use horned_owl::ontology::set::SetOntology;
use horned_owl::visitor::immutable::Walk;

use collect::Collector;
pub use collect::Report;
pub use taxonomy::Taxonomy;

/// The structural reasoner for one ontology.
#[derive(Clone, Debug)]
pub struct Structural<A> {
    classes: Taxonomy<A>,
    object_properties: Taxonomy<A>,
    data_properties: Taxonomy<A>,
    report: Report,
}

impl<A: ForIRI> Structural<A> {
    /// Reason over a set of components.
    pub fn new<'a>(components: impl IntoIterator<Item = &'a AnnotatedComponent<A>>) -> Self
    where
        A: 'a,
    {
        let mut walk = Walk::new(Collector::new());
        for component in components {
            walk.component(&component.component);
        }
        let collector = walk.into_visit();
        Structural {
            classes: collector.classes.build(),
            object_properties: collector.object_properties.build(),
            data_properties: collector.data_properties.build(),
            report: collector.report,
        }
    }

    /// Reason over an ontology.
    pub fn from_ontology(ontology: &SetOntology<A>) -> Self {
        Self::new(ontology)
    }

    /// The class hierarchy.
    pub fn classes(&self) -> &Taxonomy<A> {
        &self.classes
    }

    /// The object property hierarchy, from `owl:topObjectProperty` to
    /// `owl:bottomObjectProperty`. It is over named properties only.
    pub fn object_properties(&self) -> &Taxonomy<A> {
        &self.object_properties
    }

    /// The data property hierarchy, from `owl:topDataProperty` to
    /// `owl:bottomDataProperty`.
    pub fn data_properties(&self) -> &Taxonomy<A> {
        &self.data_properties
    }

    /// What was not used.
    pub fn report(&self) -> &Report {
        &self.report
    }

    /// Do the stated axioms put a top below its bottom: `owl:Thing` below
    /// `owl:Nothing`, `owl:topObjectProperty` below
    /// `owl:bottomObjectProperty`, or `owl:topDataProperty` below
    /// `owl:bottomDataProperty`? If so the ontology is inconsistent; `false`
    /// does not show that it is consistent.
    pub fn told_inconsistent(&self) -> bool {
        [&self.classes, &self.object_properties, &self.data_properties]
            .into_iter()
            .any(Taxonomy::is_collapsed)
    }
}
