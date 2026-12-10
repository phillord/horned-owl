//! The adapter for whelk-rs.
//!
//! whelk is an EL reasoner without data, which leaves out, without a warning,
//! what it cannot translate. The adapter finds that for itself: a reply is
//! [`Completeness::Complete`] only if the ontology is in OWL 2 EL and all of it
//! was translated, and [`Completeness::Unknown`] if it also uses nominals or
//! reflexivity, for which whelk's rules are not complete.
//!
//! whelk has no consistency check, so the ontology is taken to be inconsistent
//! when `owl:Thing` or a named individual is unsatisfiable. It cannot be
//! stopped, so the time limit is ignored, and it has no memory limit.

use std::collections::{BTreeMap, BTreeSet};

use ::whelk::whelk::model::{ConceptData, ConceptId, ConceptInclusion, Interner};
use ::whelk::whelk::owl::{convert_expression, translate_ontology};
use ::whelk::whelk::reasoner::{ReasonerState, assert};
use horned_owl::model::{
    Build, ClassExpression, Component, ForIRI, IRI, Individual, ObjectPropertyExpression,
    SubObjectPropertyExpression,
};
use horned_owl::ontology::set::SetOntology;
use horned_owl::visitor::immutable::{Visit, Walk};
use horned_owl::vocab::OWL;
use horned_profile::Profile;

use crate::{
    Answer, Completeness, Entailed, Failure, Hierarchy, Info, Options, Reason, Reasoner, Reply,
    Session, Signature, Task, Types,
};

/// Stands for `owl:Thing`.
const ANYTHING: &str = "urn:horned-reasoner:anything";

/// whelk-rs, an OWL 2 EL reasoner.
#[derive(Clone, Copy, Debug, Default)]
pub struct Whelk;

impl<A: ForIRI + 'static> Reasoner<A> for Whelk {
    fn info(&self) -> Info {
        Info {
            name: "whelk",
            version: "0.1.0",
            licence: "MIT",
            tasks: &[Task::Consistency, Task::Unsatisfiable, Task::Classify, Task::Realise],
            profile: Some(Profile::EL),
            data: false,
        }
    }

    fn load_set(
        &self,
        ontology: SetOntology<A>,
        _options: &Options,
    ) -> Result<Box<dyn Session<A>>, Failure> {
        Ok(Box::new(WhelkSession {
            signature: Signature::of(&ontology),
            completeness: completeness(&ontology),
            ontology,
            saturation: None,
        }))
    }
}

struct WhelkSession<A: ForIRI> {
    ontology: SetOntology<A>,
    signature: Signature<A>,
    completeness: Completeness,
    saturation: Option<Saturation>,
}

struct Saturation {
    state: ReasonerState,
    consistent: bool,
}

impl Saturation {
    fn atomic(&self, name: &str) -> Option<ConceptId> {
        self.state
            .interner
            .find_concept(&ConceptData::AtomicConcept(name.to_string()))
    }

    /// The names of the classes above `concept`, and whether it is unsatisfiable.
    fn above(&self, concept: Option<ConceptId>) -> (BTreeSet<&str>, bool) {
        let supers = concept.and_then(|c| self.state.closure_subs_by_subclass.get(&c));
        let mut names = BTreeSet::new();
        let mut unsatisfiable = false;
        for &s in supers.into_iter().flatten() {
            if s == self.state.interner.bottom() {
                unsatisfiable = true;
            } else if let ConceptData::AtomicConcept(name) = self.state.interner.concept_data(s)
                && name != ANYTHING
            {
                names.insert(name.as_str());
            }
        }
        (names, unsatisfiable)
    }
}

fn saturate<A: ForIRI>(ontology: &SetOntology<A>, signature: &Signature<A>) -> Saturation {
    let mut translated = translate_ontology(ontology);
    let top = translated.interner.top();
    // whelk only reasons about what it has translated, so add every name.
    let mut concepts: Vec<ConceptData> = signature
        .classes
        .iter()
        .map(|c| c.to_string())
        .chain([ANYTHING.to_string()])
        .map(ConceptData::AtomicConcept)
        .collect();
    for i in &signature.individuals {
        let individual = translated.interner.intern_individual(i.as_ref());
        concepts.push(ConceptData::Nominal(individual));
    }
    let concepts: Vec<ConceptId> = concepts
        .into_iter()
        .map(|data| translated.interner.intern_concept(data))
        .collect();
    for &subclass in &concepts {
        translated.concept_inclusions.insert(ConceptInclusion {
            subclass,
            superclass: top,
        });
    }
    let state = assert(&translated);
    let bottom = state.interner.bottom();
    // Something exists, and so does each individual.
    let consistent = !concepts.iter().any(|&c| {
        let exists = match state.interner.concept_data(c) {
            ConceptData::Nominal(_) => true,
            ConceptData::AtomicConcept(name) => name == ANYTHING,
            _ => false,
        };
        exists && state.is_subclass_of(c, bottom)
    });
    Saturation { state, consistent }
}

/// Does whelk's translation keep all of `component`?
fn translates<A: ForIRI>(component: &Component<A>) -> bool {
    use Component as C;
    use ObjectPropertyExpression as OPE;

    let class = |ce: &ClassExpression<A>| convert_expression(ce, &mut Interner::new()).is_some();
    let atomic = |ope: &OPE<A>| matches!(ope, OPE::ObjectProperty(_));
    let named = |i: &Individual<A>| matches!(i, Individual::Named(_));
    match component {
        C::OntologyID(_)
        | C::DocIRI(_)
        | C::Import(_)
        | C::OntologyAnnotation(_)
        | C::DeclareClass(_)
        | C::DeclareObjectProperty(_)
        | C::DeclareAnnotationProperty(_)
        | C::DeclareDataProperty(_)
        | C::DeclareNamedIndividual(_)
        | C::DeclareDatatype(_)
        | C::AnnotationAssertion(_)
        | C::SubAnnotationPropertyOf(_)
        | C::AnnotationPropertyDomain(_)
        | C::AnnotationPropertyRange(_) => true,
        C::SubClassOf(a) => class(&a.sub) && class(&a.sup),
        C::EquivalentClasses(a) => a.0.iter().all(class),
        C::DisjointClasses(a) => a.0.iter().all(class),
        C::DisjointUnion(a) => a.1.iter().all(class),
        C::SubObjectPropertyOf(a) => {
            atomic(&a.sup)
                && match &a.sub {
                    SubObjectPropertyExpression::ObjectPropertyExpression(p) => atomic(p),
                    SubObjectPropertyExpression::ObjectPropertyChain(chain) => {
                        !chain.is_empty() && chain.iter().all(atomic)
                    }
                }
        }
        C::EquivalentObjectProperties(a) => a.0.iter().all(atomic),
        C::TransitiveObjectProperty(a) => atomic(&a.0),
        C::ReflexiveObjectProperty(a) => atomic(&a.0),
        C::ObjectPropertyDomain(a) => atomic(&a.ope) && class(&a.ce),
        C::ObjectPropertyRange(a) => atomic(&a.ope) && class(&a.ce),
        C::ClassAssertion(a) => named(&a.i) && class(&a.ce),
        C::ObjectPropertyAssertion(a) => named(&a.from) && named(&a.to),
        _ => false,
    }
}

/// What of an ontology needs rules that whelk does not have in full.
#[derive(Default)]
struct Hard {
    /// The built-in object properties, which whelk reads as any other.
    built_in_property: bool,
    nominals_or_reflexivity: bool,
    data_property: bool,
}

impl<A: ForIRI> Visit<A> for Hard {
    fn visit_data_property(&mut self, _: &horned_owl::model::DataProperty<A>) {
        self.data_property = true;
    }

    fn visit_object_property(&mut self, p: &horned_owl::model::ObjectProperty<A>) {
        self.built_in_property |= p.0.as_ref() == OWL::TopObjectProperty.as_ref()
            || p.0.as_ref() == OWL::BottomObjectProperty.as_ref();
    }

    fn visit_class_expression(&mut self, ce: &ClassExpression<A>) {
        self.nominals_or_reflexivity |= matches!(
            ce,
            ClassExpression::ObjectOneOf(_) | ClassExpression::ObjectHasSelf(_)
        );
    }

    fn visit_reflexive_object_property(
        &mut self,
        _: &horned_owl::model::ReflexiveObjectProperty<A>,
    ) {
        self.nominals_or_reflexivity = true;
    }
}

/// Is `component` an ordering of data properties, none of them built in? Where
/// nothing else uses data, it changes no answer whelk gives: let every data
/// property be empty.
fn orders_data_properties<A: ForIRI>(component: &Component<A>) -> bool {
    let own = |p: &horned_owl::model::DataProperty<A>| {
        p.0.as_ref() != OWL::TopDataProperty.as_ref()
            && p.0.as_ref() != OWL::BottomDataProperty.as_ref()
    };
    match component {
        Component::SubDataPropertyOf(a) => own(&a.sub) && own(&a.sup),
        Component::EquivalentDataProperties(a) => a.0.iter().all(own),
        _ => false,
    }
}

/// How complete whelk's answers about `ontology` are, if it is consistent.
fn completeness<A: ForIRI>(ontology: &SetOntology<A>) -> Completeness {
    let mut walk = Walk::new(Hard::default());
    for ac in ontology.iter() {
        if !orders_data_properties(&ac.component)
            && !matches!(ac.component, Component::DeclareDataProperty(_))
        {
            walk.annotated_component(ac);
        }
    }
    let hard = walk.into_visit();
    let left_out: BTreeMap<String, usize> = ontology
        .iter()
        .filter(|ac| !translates(&ac.component))
        .filter(|ac| hard.data_property || !orders_data_properties(&ac.component))
        .fold(BTreeMap::new(), |mut kinds, ac| {
            let debug = format!("{:?}", ac.component);
            let kind = debug.split(['(', ' ']).next().unwrap_or_default();
            *kinds.entry(kind.to_string()).or_default() += 1;
            kinds
        });
    let mut reasons: Vec<Reason> = left_out
        .into_iter()
        .map(|(kind, n)| Reason::Dropped(format!("{kind} x{n}")))
        .collect();

    if hard.built_in_property {
        reasons.push(Reason::Dropped(
            "the meaning of the built-in object properties".into(),
        ));
    }
    let outside_el = horned_profile::check(ontology, Profile::EL)
        .violations()
        .iter()
        .any(|v| !format!("{v:?}").starts_with("UseOfUndeclared"));
    if reasons.is_empty() && outside_el {
        reasons.push(Reason::Dropped("meaning outside OWL 2 EL".into()));
    }
    if !reasons.is_empty() {
        Completeness::Incomplete(reasons)
    } else if hard.nominals_or_reflexivity {
        Completeness::Unknown
    } else {
        Completeness::Complete
    }
}

impl<A: ForIRI> WhelkSession<A> {
    /// A reply of what `value` reads from the saturation, or of everything for an
    /// inconsistent ontology, which leaving axioms out cannot cause.
    fn entailed<T>(
        &mut self,
        value: impl FnOnce(&Saturation, &Signature<A>) -> T,
    ) -> Answer<Entailed<T>> {
        let saturation = self
            .saturation
            .get_or_insert_with(|| saturate(&self.ontology, &self.signature));
        Ok(if saturation.consistent {
            Reply {
                value: Entailed::Only(value(saturation, &self.signature)),
                completeness: self.completeness.clone(),
            }
        } else {
            Reply {
                value: Entailed::Everything,
                completeness: Completeness::Complete,
            }
        })
    }
}

impl<A: ForIRI> Session<A> for WhelkSession<A> {
    fn consistency(&mut self) -> Answer<bool> {
        let Reply {
            value,
            completeness,
        } = self.entailed(|_, _| ())?;
        Ok(Reply {
            value: matches!(value, Entailed::Only(())),
            completeness,
        })
    }

    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<IRI<A>>>> {
        let thing = OWL::Thing.as_ref();
        let nothing = OWL::Nothing.as_ref();
        self.entailed(|saturation, signature| {
            signature
                .classes
                .iter()
                .filter(|c| c.as_ref() != thing && c.as_ref() != nothing)
                .filter(|c| saturation.above(saturation.atomic(c.as_ref())).1)
                .cloned()
                .collect()
        })
    }

    fn classify(&mut self) -> Answer<Entailed<Hierarchy<A>>> {
        self.entailed(|saturation, signature| {
            let build = Build::<A>::new();
            let thing = build.iri(OWL::Thing.as_ref());
            let nothing = build.iri(OWL::Nothing.as_ref());
            let mut members = signature.classes.clone();
            members.remove(&thing);
            members.remove(&nothing);
            let mut pairs = Vec::new();
            let mut unsatisfiable = Vec::new();
            for c in &members {
                let (supers, empty) = saturation.above(saturation.atomic(c.as_ref()));
                if empty {
                    unsatisfiable.push(c.clone());
                } else {
                    pairs.extend(supers.into_iter().map(|s| (c.clone(), build.iri(s))));
                }
            }
            // What is above owl:Thing.
            let (top, _) = saturation.above(saturation.atomic(ANYTHING));
            pairs.extend(
                top.into_iter()
                    .filter(|&c| c != thing.as_ref())
                    .map(|c| (thing.clone(), build.iri(c))),
            );
            Hierarchy::new(thing, nothing, members, pairs, unsatisfiable)
        })
    }

    fn realise(&mut self) -> Answer<Entailed<Types<A>>> {
        self.entailed(|saturation, signature| {
            let build = Build::<A>::new();
            let thing = build.iri(OWL::Thing.as_ref());
            let interner = &saturation.state.interner;
            let nominals: BTreeMap<&str, ConceptId> = saturation
                .state
                .closure_subs_by_subclass
                .keys()
                .filter_map(|&c| match interner.concept_data(c) {
                    ConceptData::Nominal(i) => Some((interner.individual_name(*i), c)),
                    _ => None,
                })
                .collect();
            signature
                .individuals
                .iter()
                .map(|i| {
                    let (types, _) = saturation.above(nominals.get(i.as_ref()).copied());
                    let mut types: BTreeSet<IRI<A>> =
                        types.into_iter().map(|c| build.iri(c)).collect();
                    types.insert(thing.clone());
                    (i.clone(), types)
                })
                .collect()
        })
    }
}
