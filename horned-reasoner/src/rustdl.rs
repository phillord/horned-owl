//! The adapter for rustdl.
//!
//! rustdl never refuses an axiom: it leaves out what it cannot represent, and
//! its replies are then [`Completeness::Incomplete`]. It claims completeness only
//! for a classification of an ontology in its EL fragment, which admits no
//! assertions, and for object property values of a narrow fragment. Everything
//! else it answers from searches that it does not claim to be complete, which is
//! [`Completeness::Unknown`]. An inconsistency is always a witnessed clash.
//!
//! Data property values are not offered: rustdl reads them from the assertions
//! alone, missing those that class axioms entail, even in EL.
//!
//! The time limit bounds consistency, classification and each test of an object
//! property value; rustdl cannot bound the rest. It has no memory limit and can
//! abort the process, so a caller that does not trust its input runs it in
//! another process.

use std::collections::BTreeSet;
use std::time::Instant;

use ::rustdl::{Classification, ClassificationStats, ConversionFlags, ReasonError};
use horned_owl::model::{Build, ForIRI, IRI};
use horned_owl::ontology::set::SetOntology;
use horned_owl::vocab::OWL;
use horned_profile::Profile;

use crate::{
    Answer, Completeness, Entailed, Failure, Hierarchy, Info, ObjectAssertions, Options,
    PropertyHierarchies, Reason, Reasoner, Reply, Session, Signature, Task, Types,
};

const TOP_OBJECT_PROPERTY: &str = "http://www.w3.org/2002/07/owl#topObjectProperty";
const BOTTOM_OBJECT_PROPERTY: &str = "http://www.w3.org/2002/07/owl#bottomObjectProperty";
const TOP_DATA_PROPERTY: &str = "http://www.w3.org/2002/07/owl#topDataProperty";
const BOTTOM_DATA_PROPERTY: &str = "http://www.w3.org/2002/07/owl#bottomDataProperty";

/// rustdl, an OWL 2 DL reasoner that is complete for EL.
#[derive(Clone, Copy, Debug, Default)]
pub struct Rustdl;

impl<A: ForIRI + 'static> Reasoner<A> for Rustdl {
    fn info(&self) -> Info {
        Info {
            name: "rustdl",
            // rustdl does not export its version.
            version: "0.4.44",
            licence: "Apache-2.0 OR MIT",
            tasks: &[
                Task::Consistency,
                Task::Unsatisfiable,
                Task::Classify,
                Task::Properties,
                Task::Realise,
                Task::ObjectPropertyValues,
            ],
            profile: Some(Profile::EL),
            data: true,
        }
    }

    fn load_set(
        &self,
        ontology: SetOntology<A>,
        options: &Options,
    ) -> Result<Box<dyn Session<A>>, Failure> {
        let flags = ::rustdl::conversion_flags(&ontology).map_err(failure)?;
        Ok(Box::new(RustdlSession {
            signature: Signature::of(&ontology),
            ontology,
            options: options.clone(),
            flags,
            consistency: None,
            classification: None,
        }))
    }
}

struct RustdlSession<A: ForIRI> {
    ontology: SetOntology<A>,
    options: Options,
    signature: Signature<A>,
    flags: ConversionFlags,
    consistency: Option<Reply<bool>>,
    classification: Option<Reply<Entailed<Hierarchy<A>>>>,
}

fn failure(error: ReasonError) -> Failure {
    match error {
        ReasonError::NoVerdict => Failure::GaveUp(error.to_string()),
        ReasonError::Conversion(_) | ReasonError::RoleChainUnsupported => {
            Failure::Declined(error.to_string())
        }
        _ => Failure::Crashed(error.to_string()),
    }
}

/// What conversion left out of the ontology, and what rustdl does not reason
/// about. `roles` for the answers about properties.
fn conversion_gaps(flags: &ConversionFlags, roles: bool) -> Vec<Reason> {
    let mut reasons: Vec<Reason> = flags
        .dropped
        .by_kind()
        .iter()
        .map(|(kind, n)| Reason::Dropped(format!("{kind} x{n}")))
        .collect();
    if flags.universal_role_ordinary || (roles && flags.universal_role_ordinary_for_roles) {
        reasons.push(Reason::Dropped(
            "the meaning of owl:topObjectProperty".into(),
        ));
    }
    if flags.data_case_split_risk {
        reasons.push(Reason::Dropped("reasoning by cases over data".into()));
    }
    reasons
}

fn unless_gaps(reasons: Vec<Reason>, otherwise: Completeness) -> Completeness {
    if reasons.is_empty() {
        otherwise
    } else {
        Completeness::Incomplete(reasons)
    }
}

fn classification_completeness(
    flags: &ConversionFlags,
    stats: &ClassificationStats,
) -> Completeness {
    if stats.completeness_guaranteed() {
        return unless_gaps(conversion_gaps(flags, false), Completeness::Complete);
    }
    let mut reasons = conversion_gaps(flags, false);
    let abandoned = [
        (stats.timed_out_pairs > 0, "subsumption tests cut short"),
        (stats.consistency_undetermined, "the consistency check"),
        (
            stats.complex_disjoint_unverified > 0,
            "a disjointness check",
        ),
        (
            stats.derived_same_undecided > 0,
            "tests of equal individuals",
        ),
    ];
    reasons.extend(
        abandoned
            .iter()
            .filter(|(is, _)| *is)
            .map(|(_, what)| Reason::Abandoned(what.to_string())),
    );
    let dropped = [
        (
            stats.wedge_hierarchy_blind,
            "the property hierarchy, in some tests",
        ),
        (stats.wedge_abox_blind, "assertions, in some tests"),
        (
            stats.tbox_individuals_unseeded,
            "individuals in class axioms",
        ),
        (stats.wedge_clauses_refused > 0, "axioms, in some tests"),
    ];
    reasons.extend(
        dropped
            .iter()
            .filter(|(is, _)| *is)
            .map(|(_, what)| Reason::Dropped(what.to_string())),
    );
    unless_gaps(reasons, Completeness::Unknown)
}

fn everything<T>() -> Reply<Entailed<T>> {
    Reply {
        value: Entailed::Everything,
        completeness: Completeness::Complete,
    }
}

fn only<T>(value: T, completeness: Completeness) -> Reply<Entailed<T>> {
    Reply {
        value: Entailed::Only(value),
        completeness,
    }
}

impl<A: ForIRI> RustdlSession<A> {
    fn consistent(&mut self) -> Answer<bool> {
        if let Some(reply) = &self.consistency {
            return Ok(reply.clone());
        }
        let mut reasons = conversion_gaps(&self.flags, false);
        let value = match self.options.time_limit {
            None => {
                let (value, stats) =
                    ::rustdl::is_consistent_with_stats(&self.ontology).map_err(failure)?;
                if stats.incomplete || stats.complex_disjoint_unverified > 0 {
                    reasons.push(Reason::Abandoned("the search for a clash".into()));
                }
                if stats.wedge_clauses_refused > 0 || stats.wedge_clauses_deferred > 0 {
                    reasons.push(Reason::Dropped("axioms, in the consistency check".into()));
                }
                value
            }
            Some(limit) => ::rustdl::is_consistent_with_timeout(&self.ontology, limit)
                .map_err(failure)?
                .ok_or(Failure::Timeout)?,
        };
        let completeness = if value {
            unless_gaps(reasons, Completeness::Unknown)
        } else {
            Completeness::Complete
        };
        let reply = Reply {
            value,
            completeness,
        };
        self.consistency = Some(reply.clone());
        Ok(reply)
    }

    fn classification(&mut self) -> Result<Reply<Entailed<Hierarchy<A>>>, Failure> {
        if let Some(reply) = &self.classification {
            return Ok(reply.clone());
        }
        let start = Instant::now();
        // The inconsistency check inside classify is bounded, so can miss one.
        let reply = if !self.consistent()?.value {
            everything()
        } else {
            let classified = match self.options.time_limit {
                None => ::rustdl::classify(&self.ontology),
                Some(limit) => ::rustdl::classify_with_global_deadline(
                    &self.ontology,
                    limit.saturating_sub(start.elapsed()),
                ),
            };
            match classified {
                Err(ReasonError::Inconsistent) => everything(),
                Err(error) => return Err(failure(error)),
                Ok(c) if c.stats().inconsistent => everything(),
                Ok(c) => self.hierarchy(&c)?,
            }
        };
        self.classification = Some(reply.clone());
        Ok(reply)
    }

    fn hierarchy(&self, classified: &Classification) -> Answer<Entailed<Hierarchy<A>>> {
        let build = Build::<A>::new();
        let thing = build.iri(OWL::Thing.as_ref());
        let nothing = build.iri(OWL::Nothing.as_ref());
        let mut completeness = classification_completeness(&self.flags, &classified.stats());
        let unsatisfiable: BTreeSet<&str> =
            classified.unsatisfiable_classes().into_iter().collect();
        let satisfiable: Vec<&str> = classified
            .classes()
            .iter()
            .map(String::as_str)
            .filter(|c| !unsatisfiable.contains(c))
            .filter(|&c| c != thing.as_ref() && c != nothing.as_ref())
            .collect();
        let mut pairs = Vec::new();
        for &c in &satisfiable {
            let sub = build.iri(c);
            for s in classified.direct_subsumers(c) {
                pairs.push((sub.clone(), build.iri(s)));
            }
            for e in classified.equivalent_classes(c) {
                pairs.push((sub.clone(), build.iri(e)));
                pairs.push((build.iri(e), sub.clone()));
            }
        }
        // classify leaves out what is above owl:Thing, which only a class above
        // every other can be.
        let highest = satisfiable.iter().find(|&&c| {
            satisfiable
                .iter()
                .all(|&other| classified.is_subclass(other, c))
        });
        if let Some(&c) = highest {
            let (is_top, stats) =
                ::rustdl::is_subclass_of_with_stats(&self.ontology, thing.as_ref(), c)
                    .map_err(failure)?;
            if is_top {
                pairs.push((thing.clone(), build.iri(c)));
            } else if !stats.completeness_guaranteed() && completeness == Completeness::Complete {
                completeness = Completeness::Unknown;
            }
        }
        let mut members = self.signature.classes.clone();
        members.remove(&thing);
        members.remove(&nothing);
        let hierarchy = Hierarchy::new(
            thing,
            nothing,
            members,
            pairs,
            unsatisfiable.iter().map(|&c| build.iri(c)),
        );
        Ok(only(hierarchy, completeness))
    }
}

impl<A: ForIRI> Session<A> for RustdlSession<A> {
    fn consistency(&mut self) -> Answer<bool> {
        self.consistent()
    }

    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<IRI<A>>>> {
        let Reply {
            value,
            completeness,
        } = self.classification()?;
        Ok(Reply {
            value: match value {
                Entailed::Everything => Entailed::Everything,
                Entailed::Only(h) => Entailed::Only(h.unsatisfiable().clone()),
            },
            completeness,
        })
    }

    fn classify(&mut self) -> Answer<Entailed<Hierarchy<A>>> {
        self.classification()
    }

    /// rustdl reads the property hierarchies from the property axioms, so they
    /// are never [`Completeness::Complete`].
    fn properties(&mut self) -> Answer<Entailed<PropertyHierarchies<A>>> {
        if !self.consistent()?.value {
            return Ok(everything());
        }
        let found = match ::rustdl::classify_property_hierarchies(&self.ontology) {
            Err(ReasonError::Inconsistent) => return Ok(everything()),
            other => other.map_err(failure)?,
        };
        let mut reasons = conversion_gaps(&self.flags, true);
        reasons.extend(found.gaps.hierarchy().into_iter().map(Reason::Dropped));
        let value = PropertyHierarchies {
            object: property_hierarchy(
                &found.object,
                &self.signature.object_properties,
                (TOP_OBJECT_PROPERTY, BOTTOM_OBJECT_PROPERTY),
            ),
            data: property_hierarchy(
                &found.data,
                &self.signature.data_properties,
                (TOP_DATA_PROPERTY, BOTTOM_DATA_PROPERTY),
            ),
        };
        Ok(only(value, unless_gaps(reasons, Completeness::Unknown)))
    }

    /// rustdl does not certify that it found every type, so these are never
    /// [`Completeness::Complete`].
    fn realise(&mut self) -> Answer<Entailed<Types<A>>> {
        let classes = self.classification()?;
        let Entailed::Only(hierarchy) = classes.value else {
            return Ok(everything());
        };
        let realised = match ::rustdl::realize(&self.ontology) {
            Err(ReasonError::Inconsistent) => return Ok(everything()),
            other => other.map_err(failure)?,
        };
        let mut reasons = conversion_gaps(&self.flags, false);
        if realised.incomplete() || realised.complex_disjoint_unverified() > 0 {
            reasons.push(Reason::Abandoned("instance tests cut short".into()));
        }
        let build = Build::<A>::new();
        let thing = build.iri(OWL::Thing.as_ref());
        let top = hierarchy.equivalents(&thing).cloned().unwrap_or_default();
        let types = self
            .signature
            .individuals
            .iter()
            .map(|i| {
                let mut of: BTreeSet<IRI<A>> = realised
                    .entailed_types(i.as_ref())
                    .iter()
                    .map(|c| build.iri(c.as_str()))
                    .collect();
                of.extend(top.iter().cloned());
                of.insert(thing.clone());
                (i.clone(), of)
            })
            .collect();
        Ok(only(types, unless_gaps(reasons, Completeness::Unknown)))
    }

    fn object_property_values(&mut self) -> Answer<Entailed<ObjectAssertions<A>>> {
        if !self.consistent()?.value {
            return Ok(everything());
        }
        let found = match ::rustdl::inferred_object_property_values(
            &self.ontology,
            self.options.time_limit,
        ) {
            Err(ReasonError::Inconsistent) => return Ok(everything()),
            other => other.map_err(failure)?,
        };
        let mut reasons = conversion_gaps(&self.flags, true);
        if found.consistency_undetermined() {
            reasons.push(Reason::Abandoned("the consistency check".into()));
        }
        if found.no_verdict() {
            reasons.push(Reason::Abandoned("tests of property values".into()));
        }
        let otherwise = if found.incomplete() {
            Completeness::Unknown
        } else {
            Completeness::Complete
        };
        let build = Build::<A>::new();
        let values = found
            .triples()
            .iter()
            .map(|(s, p, o)| {
                (
                    build.iri(s.as_str()),
                    build.iri(p.as_str()),
                    build.iri(o.as_str()),
                )
            })
            .collect();
        Ok(only(values, unless_gaps(reasons, otherwise)))
    }
}

fn property_hierarchy<A: ForIRI>(
    found: &::rustdl::PropertyClassification,
    signature: &BTreeSet<IRI<A>>,
    (top, bottom): (&str, &str),
) -> Hierarchy<A> {
    let build = Build::<A>::new();
    let bottom = build.iri(bottom);
    let mut members = signature.clone();
    members.remove(&bottom);
    let mut pairs: Vec<(IRI<A>, IRI<A>)> = found
        .direct_subsumptions()
        .iter()
        .map(|(sub, sup)| (build.iri(sub.as_str()), build.iri(sup.as_str())))
        .collect();
    for group in found.equivalent_groups() {
        for w in group.windows(2) {
            let (a, b) = (build.iri(w[0].as_str()), build.iri(w[1].as_str()));
            pairs.push((a.clone(), b.clone()));
            pairs.push((b, a));
        }
    }
    Hierarchy::new(build.iri(top), bottom, members, pairs, [])
}
