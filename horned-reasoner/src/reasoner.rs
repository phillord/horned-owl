//! The interface every reasoner is used through.
//!
//! A [`Reasoner`] is stateless: it says what it is, with [`Info`], and loads an
//! ontology into a [`Session`]. The [`Session`] answers questions about that one
//! ontology. Each [`Answer`] is a [`Reply`], a value with its [`Completeness`],
//! or a [`Failure`], which says why there is no value.
//!
//! To add a reasoner, implement [`Reasoner`] and [`Session`]. Callers load
//! through [`Load`], which every [`Reasoner`] has.

use std::collections::{BTreeMap, BTreeSet};
use std::num::NonZeroUsize;
use std::time::Duration;

use horned_owl::model::{AnnotatedComponent, ForIRI, IRI, Literal};
use horned_owl::ontology::set::SetOntology;
use horned_profile::Profile;
use thiserror::Error;

use crate::Hierarchy;

/// A reasoner, from which a [`Session`] is made for each ontology.
pub trait Reasoner<A: ForIRI> {
    /// What this reasoner is and what it can do.
    fn info(&self) -> Info;

    /// Take `ontology` to answer questions about. Callers can use [`Load::load`]
    /// instead, which takes other kinds of ontology.
    ///
    /// `ontology` is the whole imports closure, merged: `Import` components are
    /// not followed. Answers, and their [`Completeness`], are about the
    /// components given, so a caller that parses a file must itself reject a
    /// parse that left something out.
    ///
    /// The session keeps the ontology. It is a [`SetOntology`] because that is
    /// what the reasoners take.
    fn load_set(
        &self,
        ontology: SetOntology<A>,
        options: &Options,
    ) -> Result<Box<dyn Session<A>>, Failure>;
}

/// Loading anything that converts into a [`SetOntology`].
///
/// This is apart from [`Reasoner`] because a trait with a generic method cannot
/// be used as `dyn Reasoner`.
pub trait Load<A: ForIRI>: Reasoner<A> {
    /// As [`Reasoner::load_set`]. A [`SetOntology`] is passed on as it is; other
    /// ontologies are copied into one.
    fn load<O: Into<SetOntology<A>>>(
        &self,
        ontology: O,
        options: &Options,
    ) -> Result<Box<dyn Session<A>>, Failure> {
        self.load_set(ontology.into(), options)
    }
}

impl<A: ForIRI, R: Reasoner<A> + ?Sized> Load<A> for R {}

/// Questions about one ontology.
///
/// A task that is not in [`Info::tasks`] fails with [`Failure::NotSupported`].
/// The tasks that a reasoner may well lack have that as their default, so that
/// an implementation writes only those it does, and lists them in
/// [`Info::tasks`].
/// Only named entities are reported.
pub trait Session<A: ForIRI> {
    /// Does the ontology have a model?
    fn consistency(&mut self) -> Answer<bool>;

    /// The unsatisfiable named classes, not counting `owl:Nothing`.
    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<IRI<A>>>>;

    /// The class hierarchy.
    fn classify(&mut self) -> Answer<Entailed<Hierarchy<A>>>;

    /// The object and data property hierarchies.
    fn properties(&mut self) -> Answer<Entailed<PropertyHierarchies<A>>> {
        Err(Failure::NotSupported)
    }

    /// The named classes of each named individual.
    fn realise(&mut self) -> Answer<Entailed<Types<A>>> {
        Err(Failure::NotSupported)
    }

    /// The object property assertions between named individuals.
    fn object_property_values(&mut self) -> Answer<Entailed<ObjectAssertions<A>>> {
        Err(Failure::NotSupported)
    }

    /// The data property assertions of named individuals.
    fn data_property_values(&mut self) -> Answer<Entailed<DataAssertions<A>>> {
        Err(Failure::NotSupported)
    }

    /// Up to `max` justifications of `entailment`; none if it is not entailed.
    ///
    /// A [`Completeness::Complete`] reply has every justification, or `max` of
    /// them.
    fn explain(
        &mut self,
        _entailment: &Entailment<A>,
        _max: NonZeroUsize,
    ) -> Answer<Vec<Justification<A>>> {
        Err(Failure::NotSupported)
    }
}

/// What a reasoner is.
#[derive(Clone, Copy, Debug)]
pub struct Info {
    /// The name the reasoner is chosen by, such as `whelk`.
    pub name: &'static str,
    /// The version of the reasoner, not of this crate.
    pub version: &'static str,
    /// The SPDX identifier of the reasoner's licence, which a binary that
    /// includes it is bound by.
    pub licence: &'static str,
    /// The questions of a [`Session`] that it answers.
    pub tasks: &'static [Task],
    /// The reasoner aims to answer completely for ontologies in this profile,
    /// or, if `None`, for no profile.
    pub profile: Option<Profile>,
    /// Whether it reasons about data. One that does not aims to answer
    /// completely only for ontologies of `profile` that need none.
    pub data: bool,
}

/// The questions of a [`Session`].
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Task {
    Consistency,
    Unsatisfiable,
    Classify,
    Properties,
    Realise,
    ObjectPropertyValues,
    DataPropertyValues,
    Explain,
}

/// Limits on a [`Session`].
#[derive(Clone, Debug, Default)]
pub struct Options {
    /// The time allowed for each question. A reasoner running in this process
    /// stops cooperatively, so can overrun it, and nothing bounds its memory.
    pub time_limit: Option<Duration>,
}

/// What a [`Session`] question returns.
pub type Answer<T> = Result<Reply<T>, Failure>;

/// An answer, and how far it can be relied on.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Reply<T> {
    pub value: T,
    pub completeness: Completeness,
}

/// Whether an answer may be missing entailments.
///
/// Whatever the completeness, what a reply says is entailed is entailed. A reply
/// that is not complete is a lower bound: it may miss subsumptions, types,
/// values or unsatisfiable classes, and `true` from
/// [`Session::consistency`] does not show that the ontology is consistent. The
/// bound is on what is entailed, not on what is direct: compare hierarchies with
/// [`Hierarchy::is_below`], not edge by edge.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Completeness {
    Complete,
    /// Something is known to be missing from the reasoning.
    Incomplete(Vec<Reason>),
    /// The reasoner does not say whether it found everything.
    Unknown,
}

/// Why an answer is [`Completeness::Incomplete`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Reason {
    /// Answered with an axiom, or part of one, left out as unsupported.
    Dropped(String),
    /// Part of the reasoning was abandoned.
    Abandoned(String),
}

/// Why there is no answer.
#[derive(Clone, Debug, PartialEq, Eq, Error)]
pub enum Failure {
    #[error("the reasoner does not do this task")]
    NotSupported,
    /// The reasoner will not take this ontology or question.
    #[error("declined: {0}")]
    Declined(String),
    /// The reasoner tried, and reached no definite answer.
    #[error("gave up: {0}")]
    GaveUp(String),
    /// [`Options::time_limit`] ran out.
    #[error("timed out")]
    Timeout,
    /// Only a caller that runs a reasoner in a process of its own can tell.
    #[error("out of memory")]
    OutOfMemory,
    /// The reasoner failed internally.
    #[error("crashed: {0}")]
    Crashed(String),
    /// The ontology or question is wrong in itself.
    #[error("bad input: {0}")]
    Input(String),
}

/// What is entailed: an inconsistent ontology entails everything.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Entailed<T> {
    /// The ontology is inconsistent.
    Everything,
    /// The ontology is consistent (as far as the reply is complete).
    Only(T),
}

/// The property hierarchies, with the built-in top and bottom properties.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PropertyHierarchies<A> {
    pub object: Hierarchy<A>,
    pub data: Hierarchy<A>,
}

/// For each named individual, every named class it is an instance of,
/// `owl:Thing` included.
pub type Types<A> = BTreeMap<IRI<A>, BTreeSet<IRI<A>>>;

/// Entailed object property assertions, as (individual, property, individual),
/// not counting the built-in properties.
pub type ObjectAssertions<A> = BTreeSet<(IRI<A>, IRI<A>, IRI<A>)>;

/// Entailed data property assertions, as (individual, property, value), not
/// counting the built-in properties. Only literals the ontology mentions are
/// reported.
pub type DataAssertions<A> = BTreeSet<(IRI<A>, IRI<A>, Literal<A>)>;

/// What [`Session::explain`] can explain.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Entailment<A> {
    /// The ontology has no model.
    Inconsistent,
    /// The named class has no instances.
    Unsatisfiable(IRI<A>),
    SubClassOf {
        sub: IRI<A>,
        sup: IRI<A>,
    },
    ClassAssertion {
        individual: IRI<A>,
        class: IRI<A>,
    },
}

/// A minimal set of axioms with an entailment.
pub type Justification<A> = BTreeSet<AnnotatedComponent<A>>;
