//! The adapter for pellet-rs.
//!
//! pellet-rs is AGPL-3.0, so **any binary built with the `pellet` feature, which
//! this module needs, is AGPL-3.0**.
//!
//! pellet-rs declines an ontology with an axiom it cannot handle, rather than
//! leaving it out. It does leave out some SWRL rules and large data keys, and,
//! outside OWL 2 DL, the transitivity and property chains of a property that
//! must be simple; replies are then [`Completeness::Incomplete`]. It has no
//! memory limit, can panic, and stops at its time limit only when it next
//! checks, so a caller that does not trust its input runs it in another process.

use std::collections::BTreeSet;
use std::num::NonZeroUsize;
use std::time::Instant;

use ::pellet::{ClassHierarchy, Error, Interruption, PelletReasoner, PropertyTaxonomy};
use horned_owl::model::{
    Build, Class, ClassExpression, DataProperty, ForIRI, IRI, Individual, NamedIndividual,
    ObjectProperty, ObjectPropertyExpression,
};
use horned_owl::ontology::set::SetOntology;
use horned_owl::vocab::OWL;
use horned_profile::{Profile, Violation};

use crate::{
    Answer, Completeness, DataAssertions, Entailed, Entailment, Failure, Hierarchy, Info,
    Justification, ObjectAssertions, Options, PropertyHierarchies, Reason, Reasoner, Reply,
    Session, Signature, Task, Types,
};

const TOP_OBJECT_PROPERTY: &str = "http://www.w3.org/2002/07/owl#topObjectProperty";
const BOTTOM_OBJECT_PROPERTY: &str = "http://www.w3.org/2002/07/owl#bottomObjectProperty";
const TOP_DATA_PROPERTY: &str = "http://www.w3.org/2002/07/owl#topDataProperty";
const BOTTOM_DATA_PROPERTY: &str = "http://www.w3.org/2002/07/owl#bottomDataProperty";

/// pellet-rs, an OWL 2 DL reasoner.
#[derive(Clone, Copy, Debug, Default)]
pub struct Pellet;

impl<A: ForIRI + 'static> Reasoner<A> for Pellet {
    fn info(&self) -> Info {
        Info {
            name: "pellet",
            version: ::pellet::VERSION,
            licence: "AGPL-3.0-only",
            tasks: &[
                Task::Consistency,
                Task::Unsatisfiable,
                Task::Classify,
                Task::Properties,
                Task::Realise,
                Task::ObjectPropertyValues,
                Task::DataPropertyValues,
                Task::Explain,
            ],
            profile: Some(Profile::OWL2DL),
            data: true,
        }
    }

    fn load_set(
        &self,
        ontology: SetOntology<A>,
        options: &Options,
    ) -> Result<Box<dyn Session<A>>, Failure> {
        let signature = Signature::of(&ontology);
        let not_simple = drops_for_simplicity(&ontology);
        Ok(Box::new(PelletSession {
            reasoner: PelletReasoner::with_options(ontology, pellet_options(options)),
            options: options.clone(),
            signature,
            not_simple,
        }))
    }
}

struct PelletSession<A: ForIRI> {
    reasoner: PelletReasoner<A>,
    options: Options,
    signature: Signature<A>,
    /// Whether pellet-rs silently drops axioms of this ontology.
    not_simple: bool,
}

fn pellet_options(options: &Options) -> ::pellet::Options {
    ::pellet::Options {
        timeout: options.time_limit,
        ..Default::default()
    }
}

fn failure(error: Error) -> Failure {
    match error {
        Error::Interrupted(Interruption::TimedOut) => Failure::Timeout,
        Error::Interrupted(_) => Failure::GaveUp("cancelled".into()),
        Error::Unsupported(message) => Failure::Declined(message),
        // The queries that can fail this way are asked only of a consistent
        // ontology, except `explain` of something other than the inconsistency.
        Error::Inconsistent => Failure::Declined("the ontology is inconsistent".into()),
        // Error is non-exhaustive.
        other => Failure::Declined(format!("{other:?}")),
    }
}

/// Does `ontology` use a property that must be simple and is not? pellet-rs then
/// drops what makes it so, without a warning.
fn drops_for_simplicity<A: ForIRI>(ontology: &SetOntology<A>) -> bool {
    horned_profile::check(ontology, Profile::OWL2DL)
        .violations()
        .iter()
        .any(|v| {
            matches!(
                v,
                Violation::UseOfNonSimplePropertyInObjectHasSelf { .. }
                    | Violation::UseOfNonSimplePropertyInCardinalityRestriction { .. }
                    | Violation::UseOfNonSimplePropertyInDisjointPropertiesAxiom { .. }
                    | Violation::UseOfNonSimplePropertyInIrreflexivePropertyAxiom { .. }
                    | Violation::UseOfNonSimplePropertyInAsymmetricPropertyAxiom { .. }
                    | Violation::UseOfNonSimplePropertyInFunctionalPropertyAxiom { .. }
                    | Violation::UseOfNonSimplePropertyInInverseFunctionalPropertyAxiom { .. }
            )
        })
}

/// The completeness of an answer given with `warnings`, which are what pellet-rs
/// says it left out.
fn completeness<'a>(not_simple: bool, warnings: impl IntoIterator<Item = &'a str>) -> Completeness {
    let mut reasons: Vec<Reason> = warnings
        .into_iter()
        .map(|w| Reason::Dropped(w.to_string()))
        .collect();
    if not_simple {
        reasons.push(Reason::Dropped(
            "transitivity or property chains of a property that must be simple".into(),
        ));
    }
    if reasons.is_empty() {
        Completeness::Complete
    } else {
        Completeness::Incomplete(reasons)
    }
}

/// A reply of `value`, or of everything for an inconsistent ontology
/// (`completeness` is `None`). Leaving axioms out cannot make an ontology
/// inconsistent, so that is complete.
fn entailed<T>(
    completeness: Option<Completeness>,
    value: impl FnOnce() -> T,
) -> Reply<Entailed<T>> {
    match completeness {
        Some(completeness) => Reply {
            value: Entailed::Only(value()),
            completeness,
        },
        None => Reply {
            value: Entailed::Everything,
            completeness: Completeness::Complete,
        },
    }
}

impl<A: ForIRI> PelletSession<A> {
    /// The classification and how complete it is, or `None` for an inconsistent
    /// ontology, which pellet-rs does not classify.
    fn classification(&mut self) -> Result<Option<(&ClassHierarchy<A>, Completeness)>, Failure> {
        let not_simple = self.not_simple;
        match self.reasoner.hierarchy() {
            Ok(hierarchy) => {
                let warnings = hierarchy.warnings().iter().map(|w| w.message.as_str());
                Ok(Some((hierarchy, completeness(not_simple, warnings))))
            }
            Err(Error::Inconsistent) => Ok(None),
            Err(error) => Err(failure(error)),
        }
    }

    fn overran(&self, since: Instant) -> Result<(), Failure> {
        match self.options.time_limit {
            Some(limit) if since.elapsed() > limit => Err(Failure::Timeout),
            _ => Ok(()),
        }
    }
}

impl<A: ForIRI> Session<A> for PelletSession<A> {
    fn consistency(&mut self) -> Answer<bool> {
        Ok(match self.classification()? {
            Some((_, completeness)) => Reply {
                value: true,
                completeness,
            },
            None => Reply {
                value: false,
                completeness: Completeness::Complete,
            },
        })
    }

    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<IRI<A>>>> {
        Ok(match self.classification()? {
            Some((hierarchy, completeness)) => {
                entailed(Some(completeness), || hierarchy.unsatisfiable())
            }
            None => entailed(None, BTreeSet::new),
        })
    }

    fn classify(&mut self) -> Answer<Entailed<Hierarchy<A>>> {
        let mut members = self.signature.classes.clone();
        let Some((hierarchy, completeness)) = self.classification()? else {
            return Ok(entailed(None, || unreachable!()));
        };
        Ok(entailed(Some(completeness), || {
            let build = Build::<A>::new();
            let nothing = build.iri(OWL::Nothing.as_ref());
            let unsatisfiable = hierarchy.unsatisfiable();
            let mut pairs = Vec::new();
            for c in hierarchy.classes() {
                if unsatisfiable.contains(c) || *c == nothing {
                    continue;
                }
                members.insert(c.clone());
                for s in hierarchy.subsumers(c, true).unwrap_or_default() {
                    pairs.push((c.clone(), s));
                }
                for e in hierarchy.equivalents(c).unwrap_or_default() {
                    pairs.push((c.clone(), e.clone()));
                    pairs.push((e, c.clone()));
                }
            }
            Hierarchy::new(
                build.iri(OWL::Thing.as_ref()),
                nothing,
                members,
                pairs,
                unsatisfiable,
            )
        }))
    }

    /// pellet-rs derives the property hierarchies from the property axioms, and
    /// does not say that this finds what class axioms entail between properties.
    fn properties(&mut self) -> Answer<Entailed<PropertyHierarchies<A>>> {
        let (classes, properties) = ::pellet::classify_properties_with(
            self.reasoner.ontology(),
            pellet_options(&self.options),
        )
        .map_err(failure)?;
        let completeness = classes.as_ref().map(|classes| {
            match completeness(
                self.not_simple,
                classes.warnings().iter().map(|w| w.message.as_str()),
            ) {
                Completeness::Complete => Completeness::Unknown,
                incomplete => incomplete,
            }
        });
        Ok(entailed(completeness, || PropertyHierarchies {
            object: property_hierarchy(
                properties.object_properties(),
                &self.signature.object_properties,
                (TOP_OBJECT_PROPERTY, BOTTOM_OBJECT_PROPERTY),
            ),
            data: property_hierarchy(
                properties.data_properties(),
                &self.signature.data_properties,
                (TOP_DATA_PROPERTY, BOTTOM_DATA_PROPERTY),
            ),
        }))
    }

    fn realise(&mut self) -> Answer<Entailed<Types<A>>> {
        let mut individuals = self.signature.individuals.clone();
        let Some((hierarchy, completeness)) = self.classification()? else {
            return Ok(entailed(None, || unreachable!()));
        };
        Ok(entailed(Some(completeness), || {
            let thing = Build::<A>::new().iri(OWL::Thing.as_ref());
            individuals.extend(hierarchy.individuals().cloned());
            individuals
                .into_iter()
                .map(|i| {
                    let types = hierarchy
                        .types(&i, false)
                        .unwrap_or_else(|| BTreeSet::from([thing.clone()]));
                    (i, types)
                })
                .collect()
        }))
    }

    fn object_property_values(&mut self) -> Answer<Entailed<ObjectAssertions<A>>> {
        let start = Instant::now();
        let Some((hierarchy, completeness)) = self.classification()? else {
            return Ok(entailed(None, BTreeSet::new));
        };
        let individuals: BTreeSet<IRI<A>> = hierarchy.individuals().cloned().collect();
        let mut found = BTreeSet::new();
        for i in &individuals {
            for p in self.signature.object_properties.iter() {
                if [TOP_OBJECT_PROPERTY, BOTTOM_OBJECT_PROPERTY].contains(&p.as_ref()) {
                    continue;
                }
                self.overran(start)?;
                let ope = ObjectPropertyExpression::ObjectProperty(ObjectProperty(p.clone()));
                let values = self.reasoner.property_values(i, &ope).map_err(failure)?;
                for v in values.unwrap_or_default() {
                    found.insert((i.clone(), p.clone(), v));
                }
            }
        }
        Ok(entailed(Some(completeness), || found))
    }

    fn data_property_values(&mut self) -> Answer<Entailed<DataAssertions<A>>> {
        let start = Instant::now();
        let Some((hierarchy, completeness)) = self.classification()? else {
            return Ok(entailed(None, BTreeSet::new));
        };
        let individuals: BTreeSet<IRI<A>> = hierarchy.individuals().cloned().collect();
        let build = Build::<A>::new();
        let mut found = BTreeSet::new();
        for i in &individuals {
            for p in self.signature.data_properties.iter() {
                if [TOP_DATA_PROPERTY, BOTTOM_DATA_PROPERTY].contains(&p.as_ref()) {
                    continue;
                }
                self.overran(start)?;
                let property: DataProperty<A> = build.data_property(p.as_ref());
                let values = self
                    .reasoner
                    .data_property_values(i, &property)
                    .map_err(failure)?;
                for v in values.unwrap_or_default() {
                    found.insert((i.clone(), p.clone(), v));
                }
            }
        }
        Ok(entailed(Some(completeness), || found))
    }

    fn explain(
        &mut self,
        entailment: &Entailment<A>,
        max: NonZeroUsize,
    ) -> Answer<Vec<Justification<A>>> {
        let class = |c: &IRI<A>| ClassExpression::Class(Class(c.clone()));
        let target = match entailment {
            Entailment::Inconsistent => ::pellet::Entailment::Inconsistent,
            Entailment::Unsatisfiable(c) => ::pellet::Entailment::Unsatisfiable(class(c)),
            Entailment::SubClassOf { sub, sup } => ::pellet::Entailment::SubClassOf {
                sub: class(sub),
                sup: class(sup),
            },
            Entailment::ClassAssertion {
                individual,
                class: c,
            } => ::pellet::Entailment::ClassAssertion {
                individual: Individual::Named(NamedIndividual(individual.clone())),
                class: class(c),
            },
        };
        let found = self
            .reasoner
            .explain_all(&target, Some(max.get()), pellet_options(&self.options))
            .map_err(failure)?;
        let report = ::pellet::axiom_report(self.reasoner.ontology());
        let mut completeness = completeness(
            self.not_simple,
            report.warnings.iter().map(|w| w.message.as_str()),
        );
        if let Some(why) = found.stopped {
            let reason = Reason::Abandoned(format!("search for justifications {why}"));
            match &mut completeness {
                Completeness::Incomplete(reasons) => reasons.push(reason),
                other => *other = Completeness::Incomplete(vec![reason]),
            }
        }
        Ok(Reply {
            value: found.justifications,
            completeness,
        })
    }
}

fn property_hierarchy<A: ForIRI>(
    taxonomy: &PropertyTaxonomy<A>,
    signature: &BTreeSet<IRI<A>>,
    (top, bottom): (&str, &str),
) -> Hierarchy<A> {
    let build = Build::<A>::new();
    let top = build.iri(top);
    let bottom = build.iri(bottom);
    let unsatisfiable = taxonomy.equivalents(&bottom).unwrap_or_default();
    let mut members = signature.clone();
    members.extend(taxonomy.properties().cloned());
    members.remove(&bottom);
    let mut pairs = Vec::new();
    for p in &members {
        // All of them: the direct ones skip a node with only inverses.
        for s in taxonomy.super_properties(p, false).unwrap_or_default() {
            pairs.push((p.clone(), s));
        }
        for e in taxonomy.equivalents(p).unwrap_or_default() {
            pairs.push((p.clone(), e.clone()));
            pairs.push((e, p.clone()));
        }
    }
    Hierarchy::new(top, bottom, members, pairs, unsatisfiable)
}
