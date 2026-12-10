//! The adapter for horned-structural.
//!
//! horned-structural closes the class and property hierarchies that an ontology
//! states, and reads nothing else. A reply is [`Completeness::Complete`] only
//! if the ontology says nothing but that; otherwise it is
//! [`Completeness::Incomplete`], listing the axioms left out by kind.
//!
//! It does not check consistency or realise. It does find an ontology that
//! states a top below its bottom, such as `owl:Thing` below `owl:Nothing`, to
//! be inconsistent. It takes time linear in the ontology to load, and the time
//! limit is ignored.

use std::collections::BTreeSet;

use horned_owl::model::{Build, ComponentKind, ForIRI, IRI};
use horned_owl::ontology::set::SetOntology;
use horned_owl::vocab::OWL;
use horned_structural::Taxonomy;

use crate::{
    Answer, Completeness, Entailed, Failure, Hierarchy, Info, Options, PropertyHierarchies, Reason,
    Reasoner, Reply, Session, Signature, Task,
};

/// horned-structural, which reads only the stated hierarchies.
#[derive(Clone, Copy, Debug, Default)]
pub struct Structural;

impl<A: ForIRI + 'static> Reasoner<A> for Structural {
    fn info(&self) -> Info {
        Info {
            name: "structural",
            version: "0.1.0",
            licence: "LGPL-3.0",
            tasks: &[Task::Unsatisfiable, Task::Classify, Task::Properties],
            profile: None,
            data: true,
        }
    }

    fn load_set(
        &self,
        ontology: SetOntology<A>,
        _options: &Options,
    ) -> Result<Box<dyn Session<A>>, Failure> {
        Ok(Box::new(StructuralSession {
            signature: Signature::of(&ontology),
            reasoner: horned_structural::Structural::from_ontology(&ontology),
        }))
    }
}

struct StructuralSession<A: ForIRI> {
    signature: Signature<A>,
    reasoner: horned_structural::Structural<A>,
}

impl<A: ForIRI> StructuralSession<A> {
    /// A reply of what `value` reads from the stated hierarchies, or of
    /// everything where they show the ontology to be inconsistent.
    fn entailed<T>(&self, value: impl FnOnce() -> T) -> Answer<Entailed<T>> {
        Ok(if self.reasoner.told_inconsistent() {
            Reply {
                value: Entailed::Everything,
                completeness: Completeness::Complete,
            }
        } else {
            Reply {
                value: Entailed::Only(value()),
                completeness: self.completeness(),
            }
        })
    }

    fn completeness(&self) -> Completeness {
        let reasons: Vec<Reason> = self
            .reasoner
            .report()
            .ignored()
            .iter()
            // The ontology is the whole imports closure already.
            .filter(|&(&kind, _)| kind != ComponentKind::Import)
            .map(|(kind, n)| {
                let kind = format!("{kind:?}");
                let kind = kind.trim_start_matches("ComponentKind::");
                Reason::Dropped(format!("{kind} x{n}"))
            })
            .collect();
        if reasons.is_empty() {
            Completeness::Complete
        } else {
            Completeness::Incomplete(reasons)
        }
    }
}

/// `taxonomy` over `members`, from `top` to `bottom`.
fn hierarchy<A: ForIRI>(
    taxonomy: &Taxonomy<A>,
    members: &BTreeSet<IRI<A>>,
    top: OWL,
    bottom: OWL,
) -> Hierarchy<A> {
    let build = Build::<A>::new();
    Hierarchy::new(
        build.iri(top.as_ref()),
        build.iri(bottom.as_ref()),
        members.iter().cloned(),
        taxonomy
            .told_pairs()
            .map(|(sub, sup)| (sub.clone(), sup.clone())),
        [],
    )
}

impl<A: ForIRI> Session<A> for StructuralSession<A> {
    fn consistency(&mut self) -> Answer<bool> {
        Err(Failure::NotSupported)
    }

    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<IRI<A>>>> {
        self.entailed(|| self.reasoner.classes().unsatisfiable())
    }

    fn classify(&mut self) -> Answer<Entailed<Hierarchy<A>>> {
        self.entailed(|| {
            hierarchy(
                self.reasoner.classes(),
                &self.signature.classes,
                OWL::Thing,
                OWL::Nothing,
            )
        })
    }

    fn properties(&mut self) -> Answer<Entailed<PropertyHierarchies<A>>> {
        self.entailed(|| PropertyHierarchies {
            object: hierarchy(
                self.reasoner.object_properties(),
                &self.signature.object_properties,
                OWL::TopObjectProperty,
                OWL::BottomObjectProperty,
            ),
            data: hierarchy(
                self.reasoner.data_properties(),
                &self.signature.data_properties,
                OWL::TopDataProperty,
                OWL::BottomDataProperty,
            ),
        })
    }
}
