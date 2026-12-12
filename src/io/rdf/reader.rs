use Term::*;
use oxrdf::{BlankNode, NamedNode, NamedOrBlankNode, Triple};

use crate::{
    error::HornedError,
    io::{ParserConfiguration, RDFParserConfiguration},
    vocab::Facet,
};
use crate::{model::Literal, ontology::component_mapped::ComponentMappedOntology};
use crate::{model::*, vocab::Vocab};

use crate::ontology::indexed::ForIndex;
use crate::visitor::immutable::{Visit, Walk};
use crate::vocab::OWL as VOWL;
use crate::vocab::OWL2Datatype;
use crate::vocab::RDF as VRDF;
use crate::vocab::SWRL as VSWRL;
use crate::vocab::is_annotation_builtin;
use crate::{
    ontology::{
        declaration_mapped::DeclarationMappedIndex,
        indexed::TwoIndexedOntology,
        set::{SetIndex, SetIndexIter, SetOntology},
    },
    vocab::RDFS as VRDFS,
};

use std::collections::HashMap;
use std::collections::HashSet;
use std::collections::hash_map::Entry;
use std::fmt::Debug;
use std::{io::BufRead, marker::PhantomData};

type OxTerm<'a> = ::oxrdf::Term;

/// Evaluate $body which should return a value while allowing the use
/// of the ? operator within body.
///
/// This is useful for unpacking multiple Option return values. The
/// first that unpacks to return makes the whole body return None.
macro_rules! ok_some {
    ($body:expr) => {
        (if let Some(retn) = (|| Some($body))() {
            Ok(Some(retn))
        } else {
            Ok(None)
        })
    };
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Ord, PartialOrd)]
pub struct BNode<A: ForIRI>(A);

// The order of the variants in the enum is crucial for round-tripping.
#[derive(Clone, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum Term<A: ForIRI> {
    OWL(VOWL),
    RDF(VRDF),
    RDFS(VRDFS),
    SWRL(VSWRL),
    FacetTerm(Facet),
    Iri(IRI<A>),
    BNode(BNode<A>),
    Literal(Literal<A>),
}

impl<A: ForIRI> From<&VOWL> for Term<A> {
    fn from(value: &VOWL) -> Self {
        Self::OWL(value.clone())
    }
}

impl<A: ForIRI> From<&VRDF> for Term<A> {
    fn from(value: &VRDF) -> Self {
        Self::RDF(value.clone())
    }
}

impl<A: ForIRI> From<&VRDFS> for Term<A> {
    fn from(value: &VRDFS) -> Self {
        Self::RDFS(value.clone())
    }
}

impl<A: ForIRI> From<&VSWRL> for Term<A> {
    fn from(value: &VSWRL) -> Self {
        Self::SWRL(value.clone())
    }
}

impl<A: ForIRI> From<&Facet> for Term<A> {
    fn from(value: &Facet) -> Self {
        Self::FacetTerm(value.clone())
    }
}

impl<A: ForIRI> From<IRI<A>> for Term<A> {
    fn from(value: IRI<A>) -> Self {
        Self::Iri(value)
    }
}

impl<A: ForIRI> From<BNode<A>> for Term<A> {
    fn from(value: BNode<A>) -> Self {
        Self::BNode(value)
    }
}

impl<A: ForIRI> From<Literal<A>> for Term<A> {
    fn from(value: Literal<A>) -> Self {
        Self::Literal(value)
    }
}

impl<A: ForIRI> TryFrom<&crate::vocab::Vocab> for Term<A> {
    type Error = HornedError;

    fn try_from(value: &crate::vocab::Vocab) -> Result<Self, Self::Error> {
        match value {
            crate::vocab::Vocab::Facet(facet) => Ok(facet.into()),
            crate::vocab::Vocab::RDF(rdf) => Ok(rdf.into()),
            crate::vocab::Vocab::RDFS(rdfs) => Ok(rdfs.into()),
            crate::vocab::Vocab::OWL(owl) => Ok(owl.into()),
            crate::vocab::Vocab::SWRL(swrl) => Ok(swrl.into()),
            _ => Err(HornedError::invalid(value.to_string())),
        }
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
#[allow(dead_code)]
enum OrTerm<A: ForIRI> {
    Term(Term<A>),
    ClassExpression(ClassExpression<A>),
}

impl<A: ForIRI> From<ClassExpression<A>> for OrTerm<A> {
    fn from(c: ClassExpression<A>) -> OrTerm<A> {
        OrTerm::ClassExpression(c)
    }
}

impl<A: ForIRI> From<Term<A>> for OrTerm<A> {
    fn from(t: Term<A>) -> OrTerm<A> {
        OrTerm::Term(t)
    }
}

impl<A: ForIRI> Term<A> {
    fn substitute(self) -> Term<A> {
        if let Term::Iri(ref iri) = self
            && let Some(vocab) = Vocab::lookup(iri)
        {
            return match vocab {
                crate::vocab::Vocab::Facet(facet) => facet.into(),
                crate::vocab::Vocab::RDF(rdf) => rdf.into(),
                crate::vocab::Vocab::RDFS(rdfs) => rdfs.into(),
                crate::vocab::Vocab::OWL(owl) => owl.into(),
                crate::vocab::Vocab::SWRL(swrl) => swrl.into(),
                _ => self,
            };
        }
        self
    }
}

impl<A: ForIRI> TryFrom<&NamedNode> for Term<A> {
    type Error = HornedError;

    fn try_from(value: &NamedNode) -> Result<Self, Self::Error> {
        if let Some(res) = Vocab::lookup(value.as_str()) {
            Term::try_from(res)
        } else {
            Err(HornedError::invalid(value.as_str()))
        }
    }
}

impl TryFrom<&NamedNode> for crate::vocab::XSD {
    type Error = HornedError;

    fn try_from(value: &NamedNode) -> Result<Self, Self::Error> {
        value.as_str().parse::<Self>()
    }
}

impl<A: ForIRI> Build<A> {
    fn to_term_bn(nn: &BlankNode) -> Term<A> {
        Term::BNode(BNode(nn.clone().into_string().into()))
    }

    fn convert_to_pos_triple(
        &self,
        rio_triple: Triple,
        pos: u64,
    ) -> Result<PosTriple<A>, HornedError> {
        Ok(PosTriple(
            [
                self.to_term_bnn(&rio_triple.subject),
                self.to_term_nn(&rio_triple.predicate),
                self.to_term(&rio_triple.object)?,
            ],
            pos,
        ))
    }

    fn substitute_term(&self, term: [Term<A>; 3]) -> [Term<A>; 3] {
        let [subject, predicate, object] = term;
        let predicate = predicate.substitute();
        let object = if matches!(predicate, Term::RDF(VRDF::Type)) {
            object.substitute()
        } else {
            object
        };
        [subject, predicate, object]
    }

    fn substitute_triple(&self, triple: PosTriple<A>) -> PosTriple<A> {
        let PosTriple(term, pos) = triple;

        let term = self.substitute_term(term);

        PosTriple(term, pos)
    }

    fn convert_substitute_triple(
        &self,
        rio_triple: Triple,
        pos: u64,
    ) -> Result<PosTriple<A>, HornedError> {
        Ok(self.substitute_triple(self.convert_to_pos_triple(rio_triple, pos)?))
    }

    fn to_term(&self, t: &OxTerm) -> Result<Term<A>, HornedError> {
        Ok(match t {
            oxrdf::Term::NamedNode(iri) => self.to_term_nn(iri),
            oxrdf::Term::BlankNode(id) => Self::to_term_bn(id),
            oxrdf::Term::Literal(l) => self.to_term_lt(l),
            // Only reachable when oxrdf's `rdf-12` feature is enabled by
            // something else in the dependency graph.
            #[allow(unreachable_patterns)]
            _ => {
                return Err(HornedError::ParserError(
                    "RDF 1.2 triple terms are not supported".into(),
                    crate::error::Location::Unknown,
                ));
            }
        })
    }

    fn to_term_bnn(&self, subj: &NamedOrBlankNode) -> Term<A> {
        match subj {
            NamedOrBlankNode::NamedNode(nn) => self.to_term_nn(nn),
            NamedOrBlankNode::BlankNode(bn) => Self::to_term_bn(bn),
        }
    }

    fn to_term_nn(&self, nn: &NamedNode) -> Term<A> {
        Term::Iri(self.iri(nn.as_str()))
    }

    fn to_term_lt(&self, lt: &oxrdf::Literal) -> Term<A> {
        if let Some(lang) = lt.language() {
            return Term::Literal(Literal::Language {
                literal: lt.value().to_string(),
                lang: lang.to_string(),
            });
        }

        Term::Literal(Literal::from_datatype(
            lt.value().to_string(),
            self.iri(lt.datatype().as_str()),
        ))
    }
}

macro_rules! d {
    () => {
        Default::default()
    };
}

/// The RDFOntology supports IRI->type mapping, the speed up that we
/// need for RDF parsing.
pub trait RDFOntology<A: ForIRI, AA: ForIndex<A>>:
    AsRef<DeclarationMappedIndex<A, AA>> + AsRef<SetIndex<A, AA>> + Default + Debug + MutableOntology<A>
{
}

impl<A: ForIRI, AA: ForIndex<A>, T> RDFOntology<A, AA> for T where
    T: AsRef<DeclarationMappedIndex<A, AA>>
        + AsRef<SetIndex<A, AA>>
        + Default
        + Debug
        + MutableOntology<A>
{
}

#[derive(Debug)]
#[allow(clippy::type_complexity)]
pub struct ConcreteRDFOntology<A: ForIRI, AA: ForIndex<A>>(
    TwoIndexedOntology<A, AA, SetIndex<A, AA>, DeclarationMappedIndex<A, AA>>,
);

impl<A: ForIRI, AA: ForIndex<A>> Default for ConcreteRDFOntology<A, AA> {
    fn default() -> Self {
        Self(Default::default())
    }
}

pub type ConcreteRcRDFOntology = ConcreteRDFOntology<RcStr, RcAnnotatedComponent>;

impl<A: ForIRI, AA: ForIndex<A>> ConcreteRDFOntology<A, AA> {
    pub fn i(&self) -> &SetIndex<A, AA> {
        self.0.i()
    }

    pub fn j(&self) -> &DeclarationMappedIndex<A, AA> {
        self.0.j()
    }

    pub fn index(self) -> (SetIndex<A, AA>, DeclarationMappedIndex<A, AA>) {
        self.0.index()
    }
}

impl<A: ForIRI, AA: ForIndex<A>> Ontology<A> for ConcreteRDFOntology<A, AA> {
    type ComponentIter<'c>
        = SetIndexIter<'c, A, AA>
    where
        Self: 'c,
        A: 'c;

    fn iter(&self) -> Self::ComponentIter<'_> {
        self.i().into_iter()
    }
}

impl<A: ForIRI, AA: ForIndex<A>> IntoIterator for ConcreteRDFOntology<A, AA> {
    type Item = AnnotatedComponent<A>;
    type IntoIter = <SetIndex<A, AA> as IntoIterator>::IntoIter;

    fn into_iter(self) -> Self::IntoIter {
        let (i, _) = self.index();
        i.into_iter()
    }
}

impl<A: ForIRI, AA: ForIndex<A>> MutableOntology<A> for ConcreteRDFOntology<A, AA> {
    fn insert<IAA>(&mut self, cmp: IAA) -> bool
    where
        IAA: Into<AnnotatedComponent<A>>,
    {
        self.0.insert(cmp)
    }

    fn take(&mut self, cmp: &AnnotatedComponent<A>) -> Option<AnnotatedComponent<A>> {
        self.0.take(cmp)
    }
}

impl<A: ForIRI, AA: ForIndex<A>> From<ConcreteRDFOntology<A, AA>> for SetOntology<A> {
    fn from(rdfo: ConcreteRDFOntology<A, AA>) -> SetOntology<A> {
        rdfo.index().0.into()
    }
}

impl<A: ForIRI, AA: ForIndex<A>> From<ConcreteRDFOntology<A, AA>>
    for ComponentMappedOntology<A, AA>
{
    fn from(rdfo: ConcreteRDFOntology<A, AA>) -> ComponentMappedOntology<A, AA> {
        let so: SetOntology<_> = rdfo.into();
        so.into()
    }
}

impl<A: ForIRI, AA: ForIndex<A>> AsRef<DeclarationMappedIndex<A, AA>>
    for ConcreteRDFOntology<A, AA>
{
    fn as_ref(&self) -> &DeclarationMappedIndex<A, AA> {
        self.j()
    }
}

impl<A: ForIRI, AA: ForIndex<A>> AsRef<SetIndex<A, AA>> for ConcreteRDFOntology<A, AA> {
    fn as_ref(&self) -> &SetIndex<A, AA> {
        self.i()
    }
}

#[derive(Debug)]
enum OntologyParserState {
    New,
    Imports,
    Declarations,
    Parse,
}

/// Represents all the parts of a set of RDF triples that were not
/// able to be completed parsed to OWL2 structures.
#[derive(Debug)]
pub struct IncompleteParse<A: ForIRI> {
    /// Simple Triples are those were subject, object and predicate
    /// are all IRIs
    pub simple: Vec<PosTriple<A>>,
    /// BNode triples are those that start with a BNode, except where
    /// they are part of an RDF sequence.
    pub bnode: Vec<VPosTriple<A>>,
    /// BNode seq are those triples that are part of a sequence.
    pub bnode_seq: Vec<Vec<Term<A>>>,

    /// ClassExpression's that are otherwise unconnected to other parts of
    /// the Ontology, and are mentioned by a triple that is left over. One
    /// that nothing mentions adds no axiom, so is not reported.
    pub class_expression: Vec<ClassExpression<A>>,

    /// ObjectPropertyExpression' that are otherwise unconnected to
    /// other parts of the Ontology.
    pub object_property_expression: Vec<ObjectPropertyExpression<A>>,
    /// DataRange's that are otherwise unconnected to other parts of the
    /// Ontology.
    pub data_range: Vec<DataRange<A>>,
    /// Atom's that are otherwise unconnected to other parts of the
    /// Ontology.
    pub atom: HashMap<Term<A>, Atom<A>>,

    /// Annotations that are otherwise unconnected to other parts of
    /// the Ontology
    pub ann_map: HashMap<[Term<A>; 3], AnnotationSet<A>>,
}

// Not derived, as that would require `A: Default`
impl<A: ForIRI> Default for IncompleteParse<A> {
    fn default() -> Self {
        IncompleteParse {
            simple: Default::default(),
            bnode: Default::default(),
            bnode_seq: Default::default(),
            class_expression: Default::default(),
            object_property_expression: Default::default(),
            data_range: Default::default(),
            atom: Default::default(),
            ann_map: Default::default(),
        }
    }
}

impl<A: ForIRI> IncompleteParse<A> {
    pub fn is_complete(&self) -> bool {
        self.simple.is_empty()
            && self.bnode.is_empty()
            && self.bnode_seq.is_empty()
            && self.class_expression.is_empty()
            && self.object_property_expression.is_empty()
            && self.data_range.is_empty()
            && self.ann_map.is_empty()
            && self.atom.is_empty()
    }
}

/// A triple of terms with a position from the file from which the
/// triple was read.
#[derive(Clone, Debug)]
pub struct PosTriple<A: ForIRI>([Term<A>; 3], u64);

impl<A: ForIRI> From<[Term<A>; 3]> for PosTriple<A> {
    fn from(t: [Term<A>; 3]) -> PosTriple<A> {
        PosTriple(t, 0)
    }
}

impl<A: ForIRI> PosTriple<A> {
    pub fn triple(&self) -> &[Term<A>; 3] {
        &self.0
    }

    pub fn as_triple(self) -> [Term<A>; 3] {
        self.0
    }

    pub fn triple_mut(&mut self) -> &mut [Term<A>; 3] {
        &mut self.0
    }

    pub fn position(&self) -> u64 {
        self.1
    }
}

/// A set of triples with a position in the file from which the
/// triples were loaded.
#[derive(Debug)]
pub struct VPosTriple<A: ForIRI>(Vec<[Term<A>; 3]>, u64);

impl<A: ForIRI> IntoIterator for VPosTriple<A> {
    type Item = [Term<A>; 3];

    type IntoIter = std::vec::IntoIter<[Term<A>; 3]>;

    fn into_iter(self) -> Self::IntoIter {
        self.0.into_iter()
    }
}

impl<A: ForIRI> std::ops::Deref for VPosTriple<A> {
    type Target = Vec<[Term<A>; 3]>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl<A: ForIRI> std::ops::DerefMut for VPosTriple<A> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.0
    }
}

impl<A: ForIRI> VPosTriple<A> {
    pub fn vec_triple(&self) -> &Vec<[Term<A>; 3]> {
        &self.0
    }

    pub fn as_triple(self) -> Vec<[Term<A>; 3]> {
        self.0
    }

    pub fn triple_mut(&mut self) -> &mut Vec<[Term<A>; 3]> {
        &mut self.0
    }

    pub fn position(&self) -> u64 {
        self.1
    }
}

/// A value that is nearly always single, without allocating for that case.
#[derive(Debug)]
enum OneOrMany<T> {
    One(T),
    Many(Vec<T>),
}

impl<T> OneOrMany<T> {
    fn into_vec(self) -> Vec<T> {
        match self {
            OneOrMany::One(t) => vec![t],
            OneOrMany::Many(v) => v,
        }
    }

    /// Add `t`, returning its position.
    fn push(&mut self, t: T) -> usize {
        match self {
            OneOrMany::Many(v) => {
                v.push(t);
                v.len() - 1
            }
            OneOrMany::One(_) => {
                let OneOrMany::One(first) = std::mem::replace(self, OneOrMany::Many(vec![])) else {
                    unreachable!()
                };
                *self = OneOrMany::Many(vec![first, t]);
                1
            }
        }
    }

    fn get_mut(&mut self, idx: usize) -> Option<&mut T> {
        match self {
            OneOrMany::One(t) => (idx == 0).then_some(t),
            OneOrMany::Many(v) => v.get_mut(idx),
        }
    }
}

/// What the triples of one document show about the kinds of its
/// properties, for lax reading. Empty unless lax.
#[derive(Debug)]
pub(crate) struct KindEvidence<A: ForIRI> {
    // Properties shown to be object or data properties.
    object: HashSet<IRI<A>>,
    data: HashSet<IRI<A>>,
    // Sub and super properties, which share a kind.
    sub_of: Vec<(IRI<A>, IRI<A>)>,
    // Uses that only show a property to be an object property where
    // they are.
    object_use: HashSet<IRI<A>>,
    // Equivalent and disjoint properties.
    related: Vec<(IRI<A>, IRI<A>)>,
}

impl<A: ForIRI> Default for KindEvidence<A> {
    fn default() -> Self {
        KindEvidence {
            object: d!(),
            data: d!(),
            sub_of: d!(),
            object_use: d!(),
            related: d!(),
        }
    }
}

impl<A: ForIRI> KindEvidence<A> {
    /// The evidence of a document read from a syntax that names the
    /// kind of every property it uses: the undeclared properties that
    /// `components` use as object or data properties.
    pub(crate) fn from_components<'a>(components: impl Iterator<Item = &'a Component<A>>) -> Self
    where
        A: 'a,
    {
        struct Uses<A: ForIRI> {
            object: HashSet<IRI<A>>,
            data: HashSet<IRI<A>>,
            declared: HashSet<IRI<A>>,
        }
        impl<A: ForIRI> Visit<A> for Uses<A> {
            fn visit_object_property(&mut self, p: &ObjectProperty<A>) {
                self.object.insert(p.0.clone());
            }
            fn visit_data_property(&mut self, p: &DataProperty<A>) {
                self.data.insert(p.0.clone());
            }
            fn visit_declare_object_property(&mut self, d: &DeclareObjectProperty<A>) {
                self.declared.insert(d.0.0.clone());
            }
            fn visit_declare_data_property(&mut self, d: &DeclareDataProperty<A>) {
                self.declared.insert(d.0.0.clone());
            }
        }

        let mut walk = Walk::new(Uses {
            object: d!(),
            data: d!(),
            declared: d!(),
        });
        for c in components {
            walk.component(c);
        }
        let Uses {
            mut object,
            mut data,
            declared,
        } = walk.into_visit();
        object.retain(|p| !declared.contains(p));
        data.retain(|p| !declared.contains(p));
        KindEvidence {
            object,
            data,
            ..d!()
        }
    }
}

/// One thing a document's `KindEvidence` says about a property.
#[derive(Debug)]
enum KindFact<A: ForIRI> {
    Object,
    Data,
    ObjectUse,
    // A pair, held under both of its properties.
    SubOf(IRI<A>, IRI<A>),
    Related(IRI<A>, IRI<A>),
}

/// The `KindEvidence` of several documents, by property, so that a
/// document importing them need only look at the properties it mentions.
#[derive(Debug)]
pub(crate) struct KindEvidenceIndex<A: ForIRI>(HashMap<IRI<A>, Vec<(usize, KindFact<A>)>>);

impl<A: ForIRI> Default for KindEvidenceIndex<A> {
    fn default() -> Self {
        KindEvidenceIndex(d!())
    }
}

impl<A: ForIRI> KindEvidenceIndex<A> {
    /// Add the evidence of the document numbered `doc`.
    pub(crate) fn insert(&mut self, doc: usize, evidence: KindEvidence<A>) {
        let mut add = |p: IRI<A>, fact| self.0.entry(p).or_default().push((doc, fact));
        for p in evidence.object {
            add(p, KindFact::Object);
        }
        for p in evidence.data {
            add(p, KindFact::Data);
        }
        for p in evidence.object_use {
            add(p, KindFact::ObjectUse);
        }
        for (p, q) in evidence.sub_of {
            add(p.clone(), KindFact::SubOf(p.clone(), q.clone()));
            add(q.clone(), KindFact::SubOf(p, q));
        }
        for (p, q) in evidence.related {
            add(p.clone(), KindFact::Related(p.clone(), q.clone()));
            add(q.clone(), KindFact::Related(p, q));
        }
    }

    /// The evidence of the documents `docs` about the properties
    /// `mentioned`, and about those that they are paired with.
    fn about<'a>(
        &'a self,
        mentioned: impl Iterator<Item = &'a IRI<A>>,
        docs: &HashSet<usize>,
    ) -> KindEvidence<A> {
        let mut evidence = KindEvidence::default();
        let mut seen = HashSet::new();
        let mut queue: Vec<&IRI<A>> = mentioned.filter(|p| seen.insert(*p)).collect();
        while let Some(p) = queue.pop() {
            for (doc, fact) in self.0.get(p).into_iter().flatten() {
                if !docs.contains(doc) {
                    continue;
                }
                match fact {
                    KindFact::Object => {
                        evidence.object.insert(p.clone());
                    }
                    KindFact::Data => {
                        evidence.data.insert(p.clone());
                    }
                    KindFact::ObjectUse => {
                        evidence.object_use.insert(p.clone());
                    }
                    KindFact::SubOf(a, b) | KindFact::Related(a, b) => {
                        // Once, from its first property.
                        if a == p {
                            let pairs = match fact {
                                KindFact::SubOf(..) => &mut evidence.sub_of,
                                _ => &mut evidence.related,
                            };
                            pairs.push((a.clone(), b.clone()));
                        }
                        for q in [a, b] {
                            if seen.insert(q) {
                                queue.push(q);
                            }
                        }
                    }
                }
            }
        }
        evidence
    }
}

/// The OWL 1 name for the class of data ranges.
const OWL1_DATA_RANGE: &str = "http://www.w3.org/2002/07/owl#DataRange";

/// An ontology parser which takes a set of RDF triples and turns them
/// into an RDFOntology.
#[derive(Debug)]
pub struct OntologyParser<
    A: ForIRI,
    AA: ForIndex<A>,
    O: RDFOntology<A, AA>,
    B: AsRef<Build<A>> = Build<A>,
> {
    /// The ontology being populated
    o: O,
    config: ParserConfiguration<A, B>,

    // A vector of the triples from which we are parsing
    triple: Vec<PosTriple<A>>,
    // Triples with an IRI for subject, predicate and object
    simple: Vec<PosTriple<A>>,
    // Triples that start with a BNode
    bnode: HashMap<BNode<A>, VPosTriple<A>>,
    // The object of triples that are part of a sequence, keyed on the
    // bnode subject of the first known triple that is part of that sequence
    bnode_seq: HashMap<BNode<A>, Vec<Term<A>>>,

    // Parsed OWL Objects keyed on their bnode
    class_expression: HashMap<BNode<A>, ClassExpression<A>>,
    object_property_expression: HashMap<BNode<A>, ObjectPropertyExpression<A>>,
    data_range: HashMap<BNode<A>, DataRange<A>>,
    // Bnodes from the three maps above that have been retrieved at least
    // once. Entries there are looked up, not removed, because the same
    // bnode can legitimately be referenced from more than one place (e.g.
    // a restriction shared by two rdf:List members) -- see #254.
    used_bnode: HashSet<BNode<A>>,
    // Annotations mapped to Triples
    // Almost always one set per triple, but axioms that differ only in
    // their annotations share a triple and each has its own owl:Axiom.
    ann_map: HashMap<[Term<A>; 3], OneOrMany<AnnotationSet<A>>>,
    // Triples whose annotations have already been taken from `ann_map`,
    // so that a repeat of the triple adds nothing.
    ann_taken: HashSet<[Term<A>; 3]>,
    atom: HashMap<Term<A>, Atom<A>>,
    variable: HashMap<IRI<A>, Variable<A>>,

    // How far through the parse have we got?
    state: OntologyParserState,
    // The blank node standing for an anonymous ontology, if the input has one.
    ontology_bnode: Option<BNode<A>>,
    // Undeclared properties that usage shows to be object or data
    // properties. Empty unless lax.
    object_evidence: HashSet<IRI<A>>,
    data_evidence: HashSet<IRI<A>>,
    // Properties that anything at all shows to be object properties,
    // whether or not it decides how other uses are read. Empty unless
    // lax.
    object_use: HashSet<IRI<A>>,
    // AA is otherwise unreferenced
    p: PhantomData<AA>,
}

impl<A: ForIRI, AA: ForIndex<A>, O: RDFOntology<A, AA>, B: AsRef<Build<A>>>
    OntologyParser<A, AA, O, B>
{
    /// Return a new empty OntologyParser.
    pub fn new(triple: Vec<PosTriple<A>>, config: ParserConfiguration<A, B>) -> Self {
        OntologyParser {
            o: d!(),
            config,

            triple,
            simple: d!(),
            bnode: d!(),
            bnode_seq: d!(),
            class_expression: d!(),
            object_property_expression: d!(),
            data_range: d!(),
            used_bnode: d!(),
            ann_map: d!(),
            ann_taken: d!(),
            atom: d!(),
            variable: d!(),
            state: OntologyParserState::New,
            ontology_bnode: None,
            object_evidence: d!(),
            data_evidence: d!(),
            object_use: d!(),
            p: d!(),
        }
    }

    /// Return a new OntologyParser taking all triples from an BufRead
    /// in RDF-XML.
    pub fn from_bufread<R: BufRead>(
        bufread: &mut R,
        config: RDFParserConfiguration<A, B>,
    ) -> Result<Self, HornedError> {
        let format = config.format.unwrap_or(oxrdfio::RdfFormat::RdfXml);
        Self::from_bufread_with_format(bufread, config.common, format)
    }

    pub fn from_bufread_with_format<R: BufRead>(
        bufread: &mut R,
        config: ParserConfiguration<A, B>,
        format: oxrdfio::RdfFormat,
    ) -> Result<Self, HornedError> {
        let mut parser = oxrdfio::RdfParser::from_format(format);
        if config.lax {
            // Accept IRIs that fail RFC 3987 validation, such as the raw
            // output of the lax RDF writer
            parser = parser.lenient();
        }
        crate::io::skip_bom(bufread)?;
        let mut triples = vec![];
        let last_pos = std::cell::Cell::new(0);

        for ox_quad in parser.for_reader(bufread) {
            let ox_triple = ox_quad
                .map_err(|e| {
                    HornedError::ParserError(Box::new(e), crate::error::Location::Unknown)
                })?
                .into();
            triples.push(
                config
                    .build
                    .as_ref()
                    .convert_substitute_triple(ox_triple, last_pos.get())?,
            );
            //last_pos.set(parser.buffer_position().try_into().unwrap());
        }

        Self::number_blank_nodes(&mut triples, config.build.as_ref());

        Ok(OntologyParser::new(triples, config))
    }

    /// Is `id` the label the RDF parser gives an unlabelled blank node, a
    /// random 128 bit number in hex starting with a letter?
    fn is_parser_label(id: &str) -> bool {
        (20..=32).contains(&id.len())
            && id.starts_with(|c| matches!(c, 'a'..='f'))
            && id.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
    }

    /// Replace the random labels of unlabelled blank nodes with labels
    /// numbered by `build` in order of first appearance, skipping any
    /// that the document uses itself.
    fn number_blank_nodes(triples: &mut [PosTriple<A>], build: &Build<A>) {
        let used: HashSet<A> = triples
            .iter()
            .flat_map(|t| &t.0)
            .filter_map(|t| match t {
                Term::BNode(BNode(id)) if id.as_ref().starts_with("anon") => Some(id.clone()),
                _ => None,
            })
            .collect();
        let mut labels: HashMap<A, A> = HashMap::new();
        for term in triples.iter_mut().flat_map(|t| &mut t.0) {
            if let Term::BNode(BNode(id)) = term
                && Self::is_parser_label(id.as_ref())
            {
                *id = labels
                    .entry(id.clone())
                    .or_insert_with(|| {
                        loop {
                            let label = build.next_anon_label();
                            if !used.contains(label.as_str()) {
                                break A::from_str(&label);
                            }
                        }
                    })
                    .clone();
            }
        }
    }

    /// Return an new OntologyParser taking all triples in RDF-XML from the given IRI.
    pub fn from_doc_iri(
        iri: &IRI<A>,
        config: RDFParserConfiguration<A, B>,
    ) -> Result<Self, HornedError> {
        let mut cursor = crate::io::resolve_doc_iri(iri, &config.common)?;
        OntologyParser::from_bufread(&mut cursor, config)
    }

    /// Groups `triples` into those that start with a BNode, which go to
    /// `bnode`, and the simple rest, which is returned.
    ///
    /// The simple triples stay where they are in `triples`, so the
    /// returned Vec reuses its allocation instead of copying into a
    /// second one while the first is still alive.
    fn group_triples(
        mut triples: Vec<PosTriple<A>>,
        bnode: &mut HashMap<BNode<A>, VPosTriple<A>>,
    ) -> Vec<PosTriple<A>> {
        // Next group together triples on a BNode, so we have
        // HashMap<BNodeID, Vec<[SpTerm; 3]> All of which should be
        // triples should begin with the BNodeId. We should be able to
        // gather these in a single pass.
        let on_bnode = |t: &mut PosTriple<A>| match t.triple() {
            // These triples define axioms and are pattern matched
            // along with the simple triples. This makes much of
            // my documentation slightly wrong.
            [_, Term::OWL(VOWL::DisjointWith), _]
            | [_, Term::OWL(VOWL::EquivalentClass), _]
            | [_, Term::OWL(VOWL::InverseOf), _]
            | [_, Term::RDFS(VRDFS::SubClassOf), _] => false,
            [Term::BNode(_), _, _] => true,
            _ => false,
        };

        for t in triples.extract_if(.., on_bnode) {
            if let [Term::BNode(id), _, _] = t.triple() {
                // Are there any triples on this bnode already
                let v = bnode
                    .entry(id.clone())
                    // if there are not store the location of this as it is the first
                    .or_insert_with(|| VPosTriple(vec![], t.1));
                v.push(t.as_triple())
            }
        }

        // Hand back the part of the buffer the bnode triples left empty
        triples.shrink_to_fit();
        triples
    }

    /// Find and group all triples on a sequence.
    fn stitch_seqs_1(&mut self) {
        let mut extended = false;

        for (k, v) in std::mem::take(&mut self.bnode) {
            match v.as_slice() {
                [
                    [_, Term::RDF(VRDF::First), val],
                    [_, Term::RDF(VRDF::Rest), Term::BNode(bnode_id)],
                    // Some sequences have a Type List, some do not,
                    // so do not use this as part of the lookup
                    ..,
                ] => {
                    // Only put sequence triples on bnode_seq if they
                    // are next in line for a sequence already on
                    // there, so we grow from the end backward.
                    let some_seq = self.bnode_seq.remove(bnode_id);
                    if let Some(mut seq) = some_seq {
                        seq.push(val.clone());
                        self.bnode_seq.insert(k.clone(), seq);
                        extended = true;
                    } else {
                        self.bnode.insert(k, v);
                    }
                }
                _ => {
                    self.bnode.insert(k, v);
                }
            };
        }

        if extended && !self.bnode.is_empty() {
            self.stitch_seqs_1()
        }
    }

    /// Find and group all triples on a sequence.
    fn stitch_seqs(&mut self) {
        for (k, v) in std::mem::take(&mut self.bnode) {
            match v.as_slice() {
                // Find the end of the list
                [
                    [_, Term::RDF(VRDF::First), val],
                    [_, Term::RDF(VRDF::Rest), Term::Iri(iri)],
                    // Lists may or may not have a "list" RDF type
                    ..,
                ] if **iri == **VRDF::Nil => {
                    self.bnode_seq.insert(k.clone(), vec![val.clone()]);
                }
                _ => {
                    self.bnode.insert(k, v);
                }
            };
        }

        self.stitch_seqs_1();

        for v in self.bnode_seq.values_mut() {
            v.reverse();
        }
    }

    /// Keep the triples in `simple` for which `keep` returns true.
    ///
    /// Like `Vec::retain`, this works in place, so the triples that stay
    /// do not need a second Vec while the first is still alive. Unlike
    /// it, `keep` also gets `self`, which `self.simple.retain` cannot
    /// pass because `self.simple` is borrowed.
    fn retain_simple(&mut self, mut keep: impl FnMut(&mut Self, &PosTriple<A>) -> bool) {
        let mut simple = std::mem::take(&mut self.simple);
        simple.retain(|t| keep(self, t));
        simple.shrink_to_fit();
        self.simple = simple;
    }

    /// `retain_simple` for a `keep` that can fail. On the first error the
    /// triples not looked at yet stay in `simple` and the error is
    /// returned.
    fn try_retain_simple(
        &mut self,
        mut keep: impl FnMut(&mut Self, &PosTriple<A>) -> Result<bool, HornedError>,
    ) -> Result<(), HornedError> {
        let mut result = Ok(());
        self.retain_simple(|s, t| {
            if result.is_err() {
                return true;
            }
            keep(s, t).unwrap_or_else(|e| {
                result = Err(e);
                true
            })
        });
        result
    }

    /// Process all import statements
    fn resolve_imports(&mut self) -> Vec<IRI<A>> {
        let ontologies: HashSet<Term<A>> = self
            .simple
            .iter()
            .filter_map(|t| match t.triple() {
                [
                    s @ (Term::Iri(_) | Term::BNode(_)),
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::Ontology),
                ] => Some(s.clone()),
                _ => None,
            })
            .chain(self.ontology_bnode.iter().map(|b| Term::BNode(b.clone())))
            .collect();
        let mut v = vec![];
        self.retain_simple(|s, t| match t.triple() {
            [s_ @ (Term::Iri(_) | Term::BNode(_)), Term::OWL(VOWL::Imports), Term::Iri(imp)]
                if ontologies.contains(s_) =>
            {
                v.push(imp.clone());
                s.merge(AnnotatedComponent {
                    component: Import(imp.clone()).into(),
                    ann: AnnotationSet::new(),
                });
                false
            }
            _ => true,
        });

        v
        // Section 3.1.2/table 4 of RDF Graphs
    }

    /// Move the triples of a blank node `owl:Ontology` into `simple`,
    /// so that its imports and annotations are found like those of a
    /// named ontology. Does nothing if the input names an ontology. Blank ontology nodes with
    /// identical triples are merged.
    fn extract_anonymous_ontology(&mut self) {
        let named = self.simple.iter().any(|t| {
            matches!(
                t.triple(),
                [Term::Iri(_), Term::RDF(VRDF::Type), Term::OWL(VOWL::Ontology)]
            )
        });
        if named {
            return;
        }

        let is_ontology_type =
            |t: &[Term<A>; 3]| matches!(t, [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Ontology)]);
        let mut keys: Vec<(u64, BNode<A>)> = self
            .bnode
            .iter()
            .filter(|(_, v)| v.iter().any(is_ontology_type))
            .map(|(k, v)| (v.1, k.clone()))
            .collect();
        keys.sort();
        let key = keys.first().map(|(_, k)| k.clone());

        // Some writers give an annotated ontology annotation a second
        // blank ontology node, with the same triples, as its
        // `owl:annotatedSource`. Both stand for the one ontology.
        if let Some(key) = &key {
            let body = |v: &VPosTriple<A>| -> Vec<[Term<A>; 2]> {
                v.iter().map(|[_, p, o]| [p.clone(), o.clone()]).collect()
            };
            let canonical = body(&self.bnode[key]);
            let duplicates: Vec<BNode<A>> = keys
                .iter()
                .skip(1)
                .filter(|(_, k)| body(&self.bnode[k]) == canonical)
                .map(|(_, k)| k.clone())
                .collect();
            if !duplicates.is_empty() {
                let canonical_term = Term::BNode(key.clone());
                let dup_terms: Vec<Term<A>> =
                    duplicates.iter().map(|k| Term::BNode(k.clone())).collect();
                for k in &duplicates {
                    self.bnode.remove(k);
                }
                let rewrite = |t: &mut [Term<A>; 3]| {
                    for term in t.iter_mut() {
                        if dup_terms.contains(term) {
                            *term = canonical_term.clone();
                        }
                    }
                };
                for t in self.simple.iter_mut() {
                    rewrite(t.triple_mut());
                }
                for v in self.bnode.values_mut() {
                    v.0.iter_mut().for_each(rewrite);
                }
            }
        }

        if let Some(key) = key {
            let triples = self.bnode.remove(&key).unwrap();
            let pos = triples.1;
            for t in triples.0 {
                if !matches!(t, [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Ontology)]) {
                    self.simple.push(PosTriple(t, pos));
                }
            }
            self.ontology_bnode = Some(key);
        }
    }

    /// Process the header statement
    fn headers(&mut self) {
        //Section 3.1.2/table 4
        //   *:x rdf:type owl:Ontology .
        //[ *:x owl:versionIRI *:y .]
        let mut iri: Option<IRI<_>> = None;
        let mut viri: Option<IRI<_>> = None;

        self.simple.retain(|t| match t.triple() {
            // The first header stated names the ontology.
            [Term::Iri(s), Term::RDF(VRDF::Type), Term::OWL(VOWL::Ontology)] => {
                iri.get_or_insert_with(|| s.clone());
                false
            }
            [Term::Iri(s), Term::OWL(VOWL::VersionIRI), Term::Iri(ob)]
                if iri.as_ref() == Some(s) =>
            {
                viri = Some(ob.clone());
                false
            }
            _ => true,
        });

        // An anonymous ontology with no version IRI has no identity to record.
        if iri.is_some() || viri.is_some() {
            self.o.insert(OntologyID { iri, viri });
        }
    }

    /// Remove or rewrite the type triples of a blank node which add nothing
    /// to the structure it stands for, so that the structure is matched.
    fn bnode_types(&mut self) {
        let a = Term::RDF(VRDF::Type);
        let datatype = Term::RDFS(VRDFS::Datatype);
        let literal: Term<A> = Term::Iri(self.config.build.as_ref().iri(OWL2Datatype::Literal));
        let lax = self.config.lax;
        self.bnode.retain(|_, v| {
            let typed =
                |v: &VPosTriple<A>, ty: &Term<A>| v.iter().any(|t| t[1] == a && t[2] == *ty);
            let restriction = typed(v, &Term::OWL(VOWL::Restriction));
            let class = restriction || typed(v, &Term::OWL(VOWL::Class));

            // Table 5, and the declaration of a blank node, which is
            // an anonymous individual and so has none
            v.0.retain(|[_, p, o]| {
                let redundant = match o {
                    Term::RDFS(VRDFS::Class) => class,
                    Term::OWL(VOWL::Class) => restriction,
                    Term::OWL(VOWL::NamedIndividual) => true,
                    _ => false,
                };
                !(*p == a && redundant)
            });

            // Table 6 and Table 14: OWL 1 writes data ranges as owl:DataRange
            let data_range = |t: &[Term<A>; 3]| {
                t[1] == a && matches!(&t[2], Term::Iri(i) if i.as_ref() == OWL1_DATA_RANGE)
            };
            if let Some(i) = v.iter().position(data_range) {
                v.0[i][2] = datatype.clone();
                // An empty enumeration is the empty data range
                for t in v.0.iter_mut() {
                    if t[1] == Term::OWL(VOWL::OneOf) && Self::is_nil(&t[2]) {
                        t[1] = Term::OWL(VOWL::DatatypeComplementOf);
                        t[2] = literal.clone();
                    }
                }
                v.0.sort();
                v.0.dedup();
            }

            // Lax reading takes an unqualified cardinality with a class
            // to be qualified
            if lax && v.iter().any(|t| t[1] == Term::OWL(VOWL::OnClass)) {
                for t in v.0.iter_mut() {
                    t[1] = match t[1] {
                        Term::OWL(VOWL::Cardinality) => Term::OWL(VOWL::QualifiedCardinality),
                        Term::OWL(VOWL::MinCardinality) => Term::OWL(VOWL::MinQualifiedCardinality),
                        Term::OWL(VOWL::MaxCardinality) => Term::OWL(VOWL::MaxQualifiedCardinality),
                        _ => continue,
                    };
                }
                v.0.sort();
            }

            !v.is_empty()
        });
    }

    fn is_nil(t: &Term<A>) -> bool {
        matches!(t, Term::Iri(i) if **i == **VRDF::Nil)
    }

    /// Table 5 and Table 6 (OWL 2 Mapping to RDF Graphs S3.1.2),
    /// backward compatibility with OWL 1 DL, applied in the order the
    /// spec prescribes -- Table 5 first, then Table 6.
    fn backward_compat(&mut self) {
        // Table 5: a redundant `x rdf:type rdf:Property` triple is
        // removed when `x` also has one of the seven listed OWL
        // property-type triples -- otherwise it survives into
        // declaration processing and produces a spurious ClassAssertion.
        let has_owl_property_type: HashSet<_> = self
            .simple
            .iter()
            .filter_map(|t| match t.triple() {
                [
                    Term::Iri(s),
                    Term::RDF(VRDF::Type),
                    Term::OWL(
                        VOWL::ObjectProperty
                        | VOWL::DatatypeProperty
                        | VOWL::AnnotationProperty
                        | VOWL::OntologyProperty
                        | VOWL::FunctionalProperty
                        | VOWL::InverseFunctionalProperty
                        | VOWL::TransitiveProperty,
                    ),
                ] => Some(s.clone()),
                _ => None,
            })
            .collect();

        self.simple.retain(|t| {
            !matches!(
                t.triple(),
                [Term::Iri(s), Term::RDF(VRDF::Type), Term::RDF(VRDF::Property)]
                    if has_owl_property_type.contains(s)
            )
        });

        // Table 5 also: a redundant `x rdf:type rdfs:Class` triple.
        let has_owl_class_type: HashSet<_> = self
            .simple
            .iter()
            .filter_map(|t| match t.triple() {
                [
                    Term::Iri(s),
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::Class | VOWL::Restriction) | Term::RDFS(VRDFS::Datatype),
                ] => Some(s.clone()),
                _ => None,
            })
            .collect();

        self.simple.retain(|t| {
            !matches!(
                t.triple(),
                [Term::Iri(s), Term::RDF(VRDF::Type), Term::RDFS(VRDFS::Class)]
                    if has_owl_class_type.contains(s)
            )
        });

        // Table 6: owl:OntologyProperty is reinterpreted as
        // owl:AnnotationProperty; owl:InverseFunctionalProperty,
        // owl:TransitiveProperty and owl:SymmetricProperty each
        // additionally imply owl:ObjectProperty.
        let mut new_triples = vec![];
        self.simple.retain(|t| match t.triple() {
            [s, Term::RDF(VRDF::Type), Term::OWL(VOWL::OntologyProperty)] => {
                new_triples.push(
                    [s.clone(), Term::RDF(VRDF::Type), Term::OWL(VOWL::AnnotationProperty)].into(),
                );
                false
            }
            [
                s,
                Term::RDF(VRDF::Type),
                Term::OWL(
                    VOWL::InverseFunctionalProperty
                    | VOWL::TransitiveProperty
                    | VOWL::SymmetricProperty,
                ),
            ] => {
                new_triples.push(
                    [s.clone(), Term::RDF(VRDF::Type), Term::OWL(VOWL::ObjectProperty)].into(),
                );
                true
            }
            _ => true,
        });
        self.simple.extend(new_triples);
    }

    fn parse_annotations(&self, triples: &[[Term<A>; 3]]) -> Result<AnnotationSet<A>, HornedError> {
        let mut ann = AnnotationSet::new();
        for a in triples {
            ann.insert(self.annotation(a)?);
        }
        Ok(ann)
    }

    // Process annotations
    fn annotation(&self, t: &[Term<A>; 3]) -> Result<Annotation<A>, HornedError> {
        match t {
            // We assume that anything passed to here is an
            // annotation built in type
            [s, RDFS(rdfs), b] => {
                let iri = self.config.build.as_ref().iri(rdfs.as_ref());
                self.annotation(&[s.clone(), Term::Iri(iri), b.clone()])
            }
            [s, OWL(owl), b] => {
                let iri = self.config.build.as_ref().iri(owl.as_ref());
                self.annotation(&[s.clone(), Term::Iri(iri), b.clone()])
            }
            [_, Iri(p), ob @ Term::Literal(_)] => Ok(Annotation {
                ap: AnnotationProperty(p.clone()),
                av: self.convert_to_literal(ob).unwrap().into(),
                ann: Default::default(),
            }),
            [_, Iri(p), Iri(ob)] => {
                // IRI annotation value
                Ok(Annotation {
                    ap: AnnotationProperty(p.clone()),
                    av: ob.clone().into(),
                    ann: Default::default(),
                })
            }
            [_, Iri(p), Term::BNode(id)] => Ok(Annotation {
                ap: AnnotationProperty(p.clone()),
                av: self.anonymous_individual(id).into(),
                ann: Default::default(),
            }),
            all => Err(HornedError::invalid(format!(
                "Invalid annotation found {:?}",
                all
            ))),
        }
    }

    /// The annotations of an axiom whose main node is a blank node, given
    /// the triples of that node other than the structural ones.
    fn node_annotations(
        &mut self,
        ann_triples: &[[Term<A>; 3]],
    ) -> Result<AnnotationSet<A>, HornedError> {
        let mut ann = AnnotationSet::new();
        for t in ann_triples {
            let mut annotation = self.annotation(t)?;
            annotation.ann = self
                .take_annotations(t)
                .into_vec()
                .into_iter()
                .flatten()
                .collect();
            ann.insert(annotation);
        }

        Ok(ann)
    }

    fn merge<IAA: Into<AnnotatedComponent<A>>>(&mut self, cmp: IAA) {
        // Axioms that differ only in their annotations are distinct, so
        // this is a plain insert; an identical axiom is already a set member.
        self.o.insert(cmp.into());
    }

    /// Remove and return every annotation set recorded for `key`.
    ///
    /// If there were no annotations, this is a single empty set. If the
    /// annotations were taken already, because the same triple arrived
    /// again, there are no sets, so the repeat adds no axiom.
    fn take_annotations(&mut self, key: &[Term<A>; 3]) -> OneOrMany<AnnotationSet<A>> {
        match self.ann_map.remove(key) {
            Some(sets) => {
                self.ann_taken.insert(key.clone());
                sets
            }
            None if self.ann_taken.contains(key) => OneOrMany::Many(vec![]),
            None => OneOrMany::One(Default::default()),
        }
    }

    /// Add `component` once for each annotation set.
    ///
    /// Axioms that differ only in their annotations are distinct, so
    /// when there is more than one set they are inserted separately
    /// rather than merged into a single logically equal axiom.
    fn merge_annotated(
        &mut self,
        component: Component<A>,
        mut base: AnnotationSet<A>,
        sets: OneOrMany<AnnotationSet<A>>,
    ) {
        match sets {
            OneOrMany::One(set) => {
                base.extend(set);
                self.merge(AnnotatedComponent {
                    component,
                    ann: base,
                });
            }
            OneOrMany::Many(sets) => {
                for set in sets {
                    let mut ann = base.clone();
                    ann.extend(set);
                    self.o.insert(AnnotatedComponent {
                        component: component.clone(),
                        ann,
                    });
                }
            }
        }
    }

    /// Point an `owl:annotatedTarget` that is a structural copy of a
    /// list (of a property chain, key or disjoint union) at the list in
    /// the axiom itself.
    ///
    /// The OWL API writes the annotated target as a fresh list rather than
    /// sharing the list node, so the key would otherwise never match the
    /// axiom's triple. The copy is dropped as nothing else refers to it.
    fn original_list(&mut self, key: [Term<A>; 3]) -> [Term<A>; 3] {
        let [
            subject,
            predicate @ Term::OWL(VOWL::PropertyChainAxiom | VOWL::HasKey | VOWL::DisjointUnionOf),
            Term::BNode(copy),
        ] = &key
        else {
            return key;
        };
        let Some(items) = self.bnode_seq.get(copy) else {
            return key;
        };
        let original = self.simple.iter().find_map(|t| match t.triple() {
            [s, p, Term::BNode(list)]
                if s == subject
                    && p == predicate
                    && list != copy
                    && self.bnode_seq.get(list) == Some(items) =>
            {
                Some(list.clone())
            }
            _ => None,
        });
        let Some(list) = original else {
            return key;
        };
        let copy = copy.clone();
        let rewritten = [subject.clone(), key[1].clone(), Term::BNode(list)];
        self.bnode_seq.remove(&copy);
        rewritten
    }

    /// Process axiom annotations.
    fn axiom_annotations(&mut self) -> Result<(), HornedError> {
        // The key, and the position of the annotation set within the
        // sets for that key
        let mut bnode_to_key: HashMap<BNode<A>, ([Term<A>; 3], usize)> = HashMap::new();

        for (k, mut v) in std::mem::take(&mut self.bnode) {
            // Other types on an owl:Axiom node are not annotations; they
            // stay behind as ordinary triples, e.g. class assertions.
            let is_axiom = v
                .iter()
                .any(|t| matches!(t, [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Axiom)]));
            if is_axiom {
                let position = v.position();
                let (types, rest): (Vec<_>, Vec<_>) = std::mem::take(v.triple_mut())
                    .into_iter()
                    .partition(|t| {
                        matches!(t, [_, Term::RDF(VRDF::Type), o] if *o != Term::OWL(VOWL::Axiom))
                    });
                *v.triple_mut() = rest;
                self.simple
                    .extend(types.into_iter().map(|t| PosTriple(t, position)));
            }
            match v.as_slice() {
                [
                    [_, Term::OWL(VOWL::AnnotatedProperty), p], //:
                    [_, Term::OWL(VOWL::AnnotatedSource), sb],  //:
                    [_, Term::OWL(VOWL::AnnotatedTarget), ob],  //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Axiom)],
                    ann @ ..,
                ] => {
                    // The original axiom that this annotation
                    // sits on will have it's IRIs convert to
                    // OWL/RDF vocab, so we must do this here or
                    // they will not match the key of the
                    // annotation.
                    let key = self.config.build.as_ref().substitute_term([
                        sb.clone(),
                        p.clone(),
                        ob.clone(),
                    ]);
                    let key = self.original_list(key);
                    let annotations = self.parse_annotations(ann)?;
                    let idx = match self.ann_map.entry(key.clone()) {
                        Entry::Occupied(mut e) => e.get_mut().push(annotations),
                        Entry::Vacant(e) => {
                            e.insert(OneOrMany::One(annotations));
                            0
                        }
                    };
                    bnode_to_key.insert(k, (key, idx));
                }

                // An annotation on an ontology annotation: the source is
                // the ontology IRI, so it is keyed like an axiom annotation
                // and taken when the ontology annotation is read.
                [
                    [_, Term::OWL(VOWL::AnnotatedProperty), p],
                    [_, Term::OWL(VOWL::AnnotatedSource), sb @ Term::Iri(_)],
                    [_, Term::OWL(VOWL::AnnotatedTarget), ob],
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Annotation)],
                    ann @ ..,
                ] => {
                    let key = self.config.build.as_ref().substitute_term([
                        sb.clone(),
                        p.clone(),
                        ob.clone(),
                    ]);
                    let annotations = self.parse_annotations(ann)?;
                    match self.ann_map.entry(key) {
                        Entry::Occupied(mut e) => {
                            e.get_mut().push(annotations);
                        }
                        Entry::Vacant(e) => {
                            e.insert(OneOrMany::One(annotations));
                        }
                    }
                }

                _ => {
                    self.bnode.insert(k, v);
                }
            }
        }

        // Second pass: owl:Annotation bnodes attach nested annotations
        // to the annotation identified by (annotatedSource bnode,
        // annotatedProperty, annotatedTarget). A source which is not an
        // owl:Axiom is the main node of an axiom or of an anonymous
        // ontology; those are keyed and taken when that node is read.
        for (k, v) in std::mem::take(&mut self.bnode) {
            match v.as_slice() {
                [
                    [_, Term::OWL(VOWL::AnnotatedProperty), p],
                    [_, Term::OWL(VOWL::AnnotatedSource), Term::BNode(sb_bnode)],
                    [_, Term::OWL(VOWL::AnnotatedTarget), ob],
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Annotation)],
                    nested_ann @ ..,
                ] => {
                    if let Some((ann_key, idx)) = bnode_to_key.get(sb_bnode).cloned() {
                        let ref_ann =
                            self.annotation(&[Term::BNode(k.clone()), p.clone(), ob.clone()])?;
                        let nested = self.parse_annotations(nested_ann)?;
                        if let Some(ann_set) = self
                            .ann_map
                            .get_mut(&ann_key)
                            .and_then(|sets| sets.get_mut(idx))
                            && let Some(mut target) = ann_set.take(&ref_ann)
                        {
                            target.ann = nested;
                            ann_set.insert(target);
                        }
                    } else {
                        let key = self.config.build.as_ref().substitute_term([
                            Term::BNode(sb_bnode.clone()),
                            p.clone(),
                            ob.clone(),
                        ]);
                        let annotations = self.parse_annotations(nested_ann)?;
                        match self.ann_map.entry(key) {
                            Entry::Occupied(mut e) => {
                                e.get_mut().push(annotations);
                            }
                            Entry::Vacant(e) => {
                                e.insert(OneOrMany::One(annotations));
                            }
                        }
                    }
                }
                _ => {
                    self.bnode.insert(k, v);
                }
            }
        }

        if self.config.lax {
            self.assert_reified(bnode_to_key.into_values().map(|(key, _)| key));
        }

        Ok(())
    }

    /// Add those of `reified` that the input does not itself state, so that
    /// a reification without its base triple still gives its axiom.
    fn assert_reified(&mut self, reified: impl Iterator<Item = [Term<A>; 3]>) {
        let mut missing: HashSet<_> = reified.collect();
        for t in self.simple.iter().map(|t| t.triple()) {
            missing.remove(t);
        }
        for t in self.bnode.values().flat_map(|v| v.iter()) {
            missing.remove(t);
        }

        if missing.is_empty() {
            return;
        }

        // In a fixed order, as it decides the order of later reading
        let mut missing: Vec<_> = missing.into_iter().collect();
        missing.sort();
        for t in missing {
            let mut simple = vec![PosTriple(t, 0)];
            simple = Self::group_triples(simple, &mut self.bnode);
            self.simple.append(&mut simple);
        }
        for v in self.bnode.values_mut() {
            v.sort();
        }
    }

    /// Process named entity declaration axioms
    fn declarations(&mut self) {
        // Table 7
        self.retain_simple(|s, t| {
            let entity = match t.triple() {
                [Term::Iri(s), Term::RDF(VRDF::Type), entity] => match entity {
                    Term::OWL(VOWL::Class) => Some(Class(s.clone()).into()),
                    Term::OWL(VOWL::ObjectProperty) => Some(ObjectProperty(s.clone()).into()),
                    Term::OWL(VOWL::AnnotationProperty) => {
                        Some(AnnotationProperty(s.clone()).into())
                    }
                    Term::OWL(VOWL::DatatypeProperty) => Some(DataProperty(s.clone()).into()),
                    Term::OWL(VOWL::NamedIndividual) => Some(NamedIndividual(s.clone()).into()),
                    Term::RDFS(VRDFS::Datatype) => Some(Datatype(s.clone()).into()),
                    _ => None,
                },
                _ => None,
            };

            if let Some(entity) = entity {
                let sets = s.take_annotations(t.triple());
                let ne: NamedOWLEntity<_> = entity;
                s.merge_annotated(ne.into(), Default::default(), sets);
                false
            } else {
                true
            }
        });
    }

    /// Process data ranges
    fn data_ranges(&mut self) -> Result<(), HornedError> {
        let data_range_len = self.data_range.len();
        let mut facet_map: HashMap<Term<A>, PosTriple<A>> = HashMap::new();

        for (k, v) in std::mem::take(&mut self.bnode) {
            match v.as_slice() {
                [triple @ [_, Term::FacetTerm(_), _]] => {
                    facet_map.insert(Term::BNode(k), PosTriple(triple.clone(), v.1));
                }
                _ => {
                    self.bnode.insert(k, v);
                }
            }
        }

        for (this_bnode, v) in std::mem::take(&mut self.bnode) {
            let dr: Result<_, HornedError> = match v.as_slice() {
                [
                    [_, Term::OWL(VOWL::IntersectionOf), Term::BNode(bnodeid)], //: rustfmt hard line!
                    [_, Term::RDF(VRDF::Type), Term::RDFS(VRDFS::Datatype)],
                ] => {
                    ok_some! {
                        DataRange::DataIntersectionOf(
                            self.retrieve_to_dr_seq(bnodeid)?
                        )
                    }
                }
                [
                    [_, Term::OWL(VOWL::UnionOf), Term::BNode(bnodeid)], //: rustfmt hard line!
                    [_, Term::RDF(VRDF::Type), Term::RDFS(VRDFS::Datatype)],
                ] => {
                    ok_some! {
                        DataRange::DataUnionOf(
                            self.retrieve_to_dr_seq(bnodeid)?
                        )
                    }
                }
                [
                    [_, Term::OWL(VOWL::DatatypeComplementOf), term], //:
                    [_, Term::RDF(VRDF::Type), Term::RDFS(VRDFS::Datatype)],
                ] => {
                    ok_some! {
                      DataRange::DataComplementOf(
                            Box::new(self.retrieve_to_dr(term)?)
                        )
                    }
                }
                [
                    [_, Term::OWL(VOWL::OneOf), Term::BNode(bnode)], //:
                    [_, Term::RDF(VRDF::Type), Term::RDFS(VRDFS::Datatype)],
                ] => {
                    ok_some! {
                        DataRange::DataOneOf(
                            self.retrieve_to_literal_seq(bnode)?
                        )
                    }
                }
                [
                    [_, Term::OWL(VOWL::OnDatatype), Term::Iri(iri)], //:
                    [_, Term::OWL(VOWL::WithRestrictions), Term::BNode(id)], //:
                    [_, Term::RDF(VRDF::Type), Term::RDFS(VRDFS::Datatype)],
                ] => {
                    ok_some! {
                        {
                            let facet_seq = self.bnode_seq
                                .remove(id)?;
                            let some_facets =
                                facet_seq.into_iter().map(|id|
                                                          match facet_map.remove(&id)?.0 {
                                                              [_, Term::FacetTerm(facet), literal] => Some(
                                                                  FacetRestriction {
                                                                      f: facet,
                                                                      l: self.convert_to_literal(&literal)?,
                                                                  }
                                                              ),
                                                              _ => None
                                                          }
                                );

                            let facets:Option<Vec<FacetRestriction<_>>> = some_facets.collect();
                            DataRange::DatatypeRestriction(
                                iri.into(),
                                facets?
                            )
                        }
                    }
                }
                _ => Ok(None),
            };

            match dr? {
                Some(dr) => {
                    self.data_range.insert(this_bnode, dr);
                }
                _ => {
                    self.bnode.insert(this_bnode, v);
                }
            }
        }

        if self.data_range.len() > data_range_len {
            self.data_ranges()?;
        }

        // Shove any remaining facets back onto bnode so that they get
        // reported at the end
        self.bnode
            .extend(facet_map.into_iter().filter_map(|(k, v)| match k {
                Term::BNode(id) => Some((id, VPosTriple(vec![v.0], v.1))),
                _ => None,
            }));

        Ok(())
    }

    /// Process ObjectPropertyExpression
    fn object_property_expressions(&mut self) {
        self.simple.retain(|t| match t.triple() {
            [Term::BNode(bn), Term::OWL(VOWL::InverseOf), Term::Iri(iri)] => {
                self.object_property_expression.insert(
                    bn.clone(),
                    ObjectPropertyExpression::InverseObjectProperty(iri.into()),
                );
                false
            }
            _ => true,
        });
    }

    /// Look up a bnode in one of the resolved-object maps
    /// (`class_expression`, `object_property_expression`, `data_range`)
    /// without removing it, recording it in `used_bnode` on success so
    /// that a genuinely unreferenced entry can still be told apart from
    /// one that has been (possibly repeatedly) retrieved.
    fn get_used<V: Clone>(
        map: &HashMap<BNode<A>, V>,
        used_bnode: &mut HashSet<BNode<A>>,
        id: &BNode<A>,
    ) -> Option<V> {
        let v = map.get(id).cloned();
        if v.is_some() {
            used_bnode.insert(id.clone());
        }
        v
    }

    // The following are a set of methods which move between RDF types
    // and OWL types. We use a standard naming scheme, with "convert"
    // where the change is stateless (except for `Build` caching),
    // "retrieve" where it involves changing other data structures by
    // side effect.

    /// Given a Term return an IRI if it can be converted to it
    fn convert_to_iri(&self, t: &Term<A>) -> Option<IRI<A>> {
        match t {
            Term::OWL(vowl) => Some(self.config.build.as_ref().iri(vowl.as_ref())),
            Term::Iri(iri) => Some(iri.clone()),
            _ => None,
        }
    }

    /// The anonymous individual of a blank node. It is named after the
    /// node, so all triples on one node are about the same individual.
    fn anonymous_individual(&self, id: &BNode<A>) -> AnonymousIndividual<A> {
        self.config.build.as_ref().anon(id.0.as_ref())
    }

    /// Can `t` be the class of a class assertion? Reserved vocabulary other
    /// than `owl:Thing` and `owl:Nothing` types structures (`owl:Restriction`,
    /// `owl:Axiom`, `swrl:ClassAtom`), not individuals.
    fn is_class_term(t: &Term<A>) -> bool {
        matches!(
            t,
            Term::Iri(_) | Term::BNode(_) | Term::OWL(VOWL::Thing | VOWL::Nothing)
        )
    }

    /// Can the triples on a blank node describe an individual?
    fn is_individual_node(triples: &[[Term<A>; 3]]) -> bool {
        triples.iter().all(|t| match t {
            [_, Term::RDF(VRDF::Type), cls] => Self::is_class_term(cls),
            _ => true,
        })
    }

    /// Is `id` a blank node for a structure (a class expression, property
    /// expression, data range, list or typed construct) rather than an
    /// anonymous individual?
    fn is_structure(&self, id: &BNode<A>) -> bool {
        self.class_expression.contains_key(id)
            || self.object_property_expression.contains_key(id)
            || self.data_range.contains_key(id)
            || self.bnode_seq.contains_key(id)
            || self
                .bnode
                .get(id)
                .is_some_and(|v| !Self::is_individual_node(v))
    }

    /// Convert to an Individual or None: an IRI names one, a blank node
    /// that is no structure is an anonymous one.
    fn retrieve_to_individual(&self, t: &Term<A>) -> Option<Individual<A>> {
        match t {
            Term::Iri(iri) => Some(NamedIndividual(iri.clone()).into()),
            Term::BNode(id) if !self.is_structure(id) => Some(self.anonymous_individual(id).into()),
            _ => None,
        }
    }

    /// Retrieve or convert to an SubObjectPropertyExpression or None.
    fn retrieve_to_sope(&mut self, t: &Term<A>) -> Option<SubObjectPropertyExpression<A>> {
        self.retrieve_to_ope(t).map(Into::into)
    }

    /// Retrieve or convert to an ObjectPropertyExpression or None.
    ///
    /// If we have a BNode, then need to retrieve this from an early
    /// part of the parse. If we have a term that can be converted
    /// into an IRI, then form an ObjectProperty from that.
    fn retrieve_to_ope(&mut self, t: &Term<A>) -> Option<ObjectPropertyExpression<A>> {
        if let Term::BNode(id) = t {
            // If it is a BNode then extract
            Self::get_used(&self.object_property_expression, &mut self.used_bnode, id)
        } else {
            // Else convert it to an ObjectProperty
            self.convert_to_iri(t).map(Into::into)
        }
    }

    /// Convert Term to AnnotationProperty or None
    fn convert_to_ap(&mut self, t: &Term<A>) -> Option<AnnotationProperty<A>> {
        self.convert_to_iri(t).map(Into::into)
    }

    /// Convert Term to DataProperty or None
    fn convert_to_dp(&mut self, t: &Term<A>) -> Option<DataProperty<A>> {
        self.convert_to_iri(t).map(Into::into)
    }

    /// Convert a Term to a ClassExpression or retrieve it if it is a BNode
    fn retrieve_to_ce(&mut self, tce: &Term<A>) -> Option<ClassExpression<A>> {
        match tce {
            Term::BNode(id) => Self::get_used(&self.class_expression, &mut self.used_bnode, id),
            _ => self.convert_to_iri(tce).map(Into::into),
        }
    }

    /// Retrieve an RDF sequence to OWL entities or None. See also
    /// [`retrieve_to_ce_seq`] and related methods.
    fn retrieve_to_seq<E>(
        &mut self,
        bnodeid: &BNode<A>,
        f: fn(s: &mut Self, &Term<A>) -> Option<E>,
    ) -> Option<Vec<E>> {
        self.bnode_seq
            // Returns Option<Vec<Term<A>>>
            .remove(bnodeid)
            // Returns Option<&Vec<Term<A>>>
            .as_ref()?
            .iter()
            // Returns iter Option<E>.
            // We pass in self here rather than the rather clearer use
            // of self in closures in calling functions because of the
            // capture semantics of the closure.
            .map(|e| f(self, e))
            // Collections to Option<Vec<E>>
            .collect()
    }

    /// Retrieve a `Vec` of `ClassExpression`, or None.
    fn retrieve_to_ce_seq(&mut self, bnodeid: &BNode<A>) -> Option<Vec<ClassExpression<A>>> {
        // For retrieve_to_ce_seq we need to check first that the all
        // the elements of the seq are going to return class
        // expression.
        //
        // The reason for this is the `class_expressions` method
        // builds up the `class_expression` hash by a recursive
        // call. The first time we need a CE seq, all of the elements
        // might not resolve. So we need not to remove the seq from
        // the bnode_seq Vec, or it will be gone the next time around
        // when we might need it
        if !self.bnode_seq.get(bnodeid)?.iter().all(|tce| match tce {
            Term::BNode(id) => self.class_expression.contains_key(id),
            _ => true,
        }) {
            return None;
        }

        self.retrieve_to_seq(bnodeid, |slf, t| slf.retrieve_to_ce(t))
    }

    /// Retrieve a Vec of ObjectPropertyExpression, or None, leaving the
    /// sequence in place to be reported as unparsed.
    fn retrieve_to_ope_seq(
        &mut self,
        bnodeid: &BNode<A>,
    ) -> Option<Vec<ObjectPropertyExpression<A>>> {
        if !self.bnode_seq.get(bnodeid)?.iter().all(|t| match t {
            Term::BNode(id) => self.object_property_expression.contains_key(id),
            _ => self.convert_to_iri(t).is_some(),
        }) {
            return None;
        }

        self.retrieve_to_seq(bnodeid, |slf, t| slf.retrieve_to_ope(t))
    }

    /// Retrieve a Vec of Individual or None.
    fn retrieve_to_ni_seq(&mut self, bnodeid: &BNode<A>) -> Option<Vec<Individual<A>>> {
        self.retrieve_to_seq(bnodeid, |slf, t| slf.retrieve_to_individual(t))
    }

    /// Retrieve a Vec of DataRange or None.
    fn retrieve_to_dr_seq(&mut self, bnodeid: &BNode<A>) -> Option<Vec<DataRange<A>>> {
        // As for `retrieve_to_ce_seq`: `data_ranges` retries until it
        // reaches a fixpoint, so the seq must survive until every
        // nested data range has been parsed.
        if !self.bnode_seq.get(bnodeid)?.iter().all(|t| match t {
            Term::BNode(id) => self.data_range.contains_key(id),
            _ => true,
        }) {
            return None;
        }

        self.retrieve_to_seq(bnodeid, |slf, t| slf.retrieve_to_dr(t))
    }

    /// Retrieve a Vec of Literal or None.
    fn retrieve_to_literal_seq(&mut self, bnodeid: &BNode<A>) -> Option<Vec<Literal<A>>> {
        self.retrieve_to_seq(bnodeid, |slf, t| slf.convert_to_literal(t))
    }

    /// Retrieve a Vec of Atom or None.
    fn retrieve_to_atom_seq(&mut self, t: &Term<A>) -> Option<Vec<Atom<A>>> {
        match t {
            Term::BNode(id) => self.retrieve_to_seq(id, |slf, t| slf.atom.remove(t)),
            Term::Iri(iri) if **iri == **VRDF::Nil => Some(vec![]),
            _ => None,
        }
    }

    /// Retrieve a Vec of Dargument or None.
    fn retrieve_to_dargument_seq(&mut self, bnodeid: &BNode<A>) -> Option<Vec<DArgument<A>>> {
        self.retrieve_to_seq(bnodeid, |slf, t| slf.retrieve_to_dargument(t))
    }

    /// Retrieve a DataRange or None.
    fn retrieve_to_dr(&mut self, t: &Term<A>) -> Option<DataRange<A>> {
        match t {
            Term::Iri(iri) => {
                let dt: Datatype<_> = iri.into();
                Some(dt.into())
            }
            Term::BNode(id) => Self::get_used(&self.data_range, &mut self.used_bnode, id),
            _ => None,
        }
    }

    /// Convert to u32 or None.
    fn convert_to_u32(&self, t: &Term<A>) -> Option<u32> {
        match t {
            Term::Literal(val) => val.literal().parse::<u32>().ok(),
            _ => None,
        }
    }

    /// Convert to Literal or None.
    fn convert_to_literal(&self, t: &Term<A>) -> Option<Literal<A>> {
        match t {
            Term::Literal(ob) => Some(ob.clone()),
            _ => None,
        }
    }

    /// Convert to an IArgument or None
    fn retrieve_to_iargument(&mut self, t: &Term<A>) -> Option<IArgument<A>> {
        match t {
            Term::BNode(id) => Some(IArgument::Individual(self.anonymous_individual(id).into())),
            Term::Iri(iri) => self
                // if it is a variable return it
                .variable
                .get(iri)
                .map(|var| var.clone().into())
                // or else it's an individual
                .or_else(|| Some(NamedIndividual(iri.clone()).into())),
            _ => None,
        }
    }

    /// Retrieve or Convert to a DArgument or None.
    fn retrieve_to_dargument(&self, t: &Term<A>) -> Option<DArgument<A>> {
        match t {
            Term::Literal(l) => Some(DArgument::Literal(l.clone())),
            Term::Iri(i) => self.variable.get(i).map(|v| DArgument::Variable(v.clone())),
            _ => None,
        }
    }

    /// Is `iri` declared as `kind`, in this Ontology or any Ontology in
    /// the import closure?
    ///
    /// An IRI declared as several kinds (a pun) is of each of them, whatever
    /// order the declarations came in.
    fn iri_is_kind(
        &self,
        iri: &IRI<A>,
        kind: NamedOWLEntityKind,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> bool {
        std::iter::once(<O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(&self.o))
            .chain(ic.iter().copied())
            .any(|d| d.is_declaration_kind(iri, kind))
    }

    /// Is `term` declared as `kind`, in this Ontology or any Ontology in
    /// the import closure?
    ///
    /// An IRI declared as several kinds (a pun) is of each of them, whatever
    /// order the declarations came in. An XSD datatype is a datatype and a
    /// blank node is taken to be a class.
    fn term_is_kind(
        &self,
        term: &Term<A>,
        kind: NamedOWLEntityKind,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> bool {
        match term {
            Term::Iri(iri) if crate::vocab::is_xsd_datatype(iri) => {
                kind == NamedOWLEntityKind::Datatype
            }
            Term::Iri(iri) => self.iri_is_kind(iri, kind, ic),
            // TODO: this might be too general. At the moment, I am
            // only using this function to distinguish between a
            // datatype and an class
            _ => kind == NamedOWLEntityKind::Class,
        }
    }

    /// What the subject of an `owl:equivalentClass` triple is, if it
    /// is declared as something that can have one: a class, or a
    /// datatype for a datatype definition.
    ///
    /// An undeclared subject is an error, but in lax mode it takes its
    /// kind from the axiom: a datatype if the other side is a declared
    /// datatype, and otherwise a class.
    fn equivalent_class_kind(
        &self,
        a: &Term<A>,
        b: &Term<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Option<NamedOWLEntityKind> {
        let declared = [NamedOWLEntityKind::Class, NamedOWLEntityKind::Datatype]
            .into_iter()
            .find(|k| self.term_is_kind(a, *k, ic));

        declared.or_else(|| {
            self.config.lax.then(|| {
                if self.term_is_kind(b, NamedOWLEntityKind::Datatype, ic) {
                    NamedOWLEntityKind::Datatype
                } else {
                    NamedOWLEntityKind::Class
                }
            })
        })
    }

    /// Given an IRI work out its declaration kind, as defined in
    /// either this Ontology or any Ontology in the import closure.
    ///
    /// If there are multiple contradictory declarations, declarations
    /// in this Ontology will considered first, but otherwise the
    /// result is not defined.
    fn distinguish_declaration_kind(
        &mut self,
        iri: &IRI<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Option<NamedOWLEntityKind> {
        // For this ontology
        std::iter::once(<O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(&self.o))
            // and the import closure
            .chain(ic.iter().copied())
            // find the first declaration
            .find_map(|d| d.declaration_kind(iri))
    }

    /// Given an IRI that is used as a property, work out its declaration
    /// kind.
    ///
    /// A property kind beats any other kind the IRI is declared as, so a
    /// class that is also an object property is an object property here
    /// whatever order its declarations came in. An IRI declared only as
    /// something that is not a property keeps that kind.
    fn distinguish_property_declaration_kind(
        &mut self,
        iri: &IRI<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Option<NamedOWLEntityKind> {
        std::iter::once(<O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(&self.o))
            .chain(ic.iter().copied())
            .find_map(|d| d.property_kind(iri))
            .or_else(|| self.distinguish_declaration_kind(iri, ic))
    }

    /// Distinguish or retrieve the property kind using either a
    /// declaration or, for BNode the presence of an
    /// ObjectPropertyExpression.
    ///
    /// In lax mode, if no declaration is known, return a DataProperty
    /// if only data usage is known and an ObjectProperty otherwise.
    fn distinguish_retrieve_property_kind(
        &mut self,
        term: &Term<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Option<PropertyExpression<A>> {
        match term {
            Term::OWL(vowl) => {
                let iri = self.config.build.as_ref().iri(vowl.as_ref());
                self.distinguish_retrieve_property_kind(&Term::Iri(iri), ic)
            }
            Term::Iri(iri) => match self.distinguish_property_declaration_kind(iri, ic) {
                Some(NamedOWLEntityKind::AnnotationProperty) => {
                    Some(PropertyExpression::AnnotationProperty(iri.into()))
                }
                Some(NamedOWLEntityKind::DataProperty) => {
                    Some(PropertyExpression::DataProperty(iri.into()))
                }
                Some(NamedOWLEntityKind::ObjectProperty) => {
                    Some(PropertyExpression::ObjectPropertyExpression(iri.into()))
                }
                _ if self.data_evidence.contains(iri) && !self.object_evidence.contains(iri) => {
                    Some(PropertyExpression::DataProperty(iri.into()))
                }
                _ if self.config.lax => {
                    Some(PropertyExpression::ObjectPropertyExpression(iri.into()))
                }
                _ => None,
            },
            Term::BNode(id) => Some(
                Self::get_used(&self.object_property_expression, &mut self.used_bnode, id)?.into(),
            ),
            _ => None,
        }
    }

    /// Return the property kind of the pair of terms.
    ///
    /// If either or both of the pair is a known type return that.  If
    /// the pair are two different types, return an Error if parsing
    /// is strict or favour the first, if possible. If neither is
    /// known return None.
    #[allow(clippy::type_complexity)]
    fn distinguish_retrieve_property_term_pair_kind(
        &mut self,
        a: &Term<A>,
        b: &Term<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<Option<(PropertyExpression<A>, PropertyExpression<A>)>, HornedError> {
        let mut mix_match = |a, b| match (
            Self::get_used(&self.object_property_expression, &mut self.used_bnode, a),
            self.distinguish_property_declaration_kind(b, ic),
        ) {
            (Some(ope), Some(NamedOWLEntityKind::ObjectProperty)) | (Some(ope), None) => {
                Ok(Some((ope.into(), ObjectProperty(b.clone()).into())))
            }
            (Some(ope), _any) if self.config.lax => {
                Ok(Some((ope.into(), ObjectProperty(b.clone()).into())))
            }
            _ => Err(HornedError::invalid(format!(
                "Types of two properties do not match: {:?} and {:?}",
                a, b
            ))),
        };

        match (a, b) {
            (Term::BNode(a), Term::BNode(b)) => {
                Ok(
                    Self::get_used(&self.object_property_expression, &mut self.used_bnode, a)
                        .zip(Self::get_used(
                            &self.object_property_expression,
                            &mut self.used_bnode,
                            b,
                        ))
                        .map(|(a, b)| {
                            (
                                PropertyExpression::ObjectPropertyExpression(a),
                                PropertyExpression::ObjectPropertyExpression(b),
                            )
                        }),
                )
            }
            (Term::BNode(a), Term::Iri(b)) => mix_match(a, b),
            (Term::Iri(a), Term::BNode(b)) => {
                let t = mix_match(b, a);
                t.map(|o| o.map(|t| (t.1, t.0)))
            }
            (Term::Iri(a), Term::Iri(b)) => self.distinguish_property_iri_pair_kind(a, b, ic),
            _ => Ok(None),
        }
    }

    /// Distinguish the type of a property pair. If one property has a
    /// known type, both are assumed to be the same; if there are
    /// contradictory types return an error or, in lax mode, favour
    /// the first. If neither is declared, lax mode gives them the kind
    /// that the evidence shows for both of them.
    #[allow(clippy::type_complexity)]
    fn distinguish_property_iri_pair_kind(
        &mut self,
        a: &IRI<A>,
        b: &IRI<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<Option<(PropertyExpression<A>, PropertyExpression<A>)>, HornedError> {
        use crate::model::NamedOWLEntityKind as NEK;
        let mut kinds = (
            self.distinguish_property_declaration_kind(a, ic),
            self.distinguish_property_declaration_kind(b, ic),
        );
        if kinds == (None, None) {
            // Both sets are empty when strict.
            let object = |p| self.object_evidence.contains(p);
            let data = |p| self.data_evidence.contains(p);
            let kind = match (object(a) && object(b), data(a) && data(b)) {
                (true, false) if !data(a) && !data(b) => Some(NEK::ObjectProperty),
                (false, true) if !object(a) && !object(b) => Some(NEK::DataProperty),
                _ => None,
            };
            kinds = (kind, kind);
        }
        match kinds {
            (Some(NEK::ObjectProperty), Some(NEK::ObjectProperty))
            | (Some(NEK::ObjectProperty), None)
            | (None, Some(NEK::ObjectProperty)) => Ok(Some((
                ObjectProperty(a.clone()).into(),
                ObjectProperty(b.clone()).into(),
            ))),
            (Some(NEK::DataProperty), Some(NEK::DataProperty))
            | (Some(NEK::DataProperty), None)
            | (None, Some(NEK::DataProperty)) => Ok(Some((
                DataProperty(a.clone()).into(),
                DataProperty(b.clone()).into(),
            ))),
            (Some(NEK::AnnotationProperty), Some(NEK::AnnotationProperty))
            | (Some(NEK::AnnotationProperty), None)
            | (None, Some(NEK::AnnotationProperty)) => Ok(Some((
                AnnotationProperty(a.clone()).into(),
                AnnotationProperty(b.clone()).into(),
            ))),
            (Some(NEK::ObjectProperty), _) if self.config.lax => Ok(Some((
                ObjectProperty(a.clone()).into(),
                ObjectProperty(b.clone()).into(),
            ))),
            (Some(NEK::DataProperty), _) if self.config.lax => Ok(Some((
                DataProperty(a.clone()).into(),
                DataProperty(b.clone()).into(),
            ))),
            (Some(NEK::AnnotationProperty), _) if self.config.lax => Ok(Some((
                AnnotationProperty(a.clone()).into(),
                AnnotationProperty(b.clone()).into(),
            ))),
            _ => Err(HornedError::invalid(format!(
                "Types of two properties do not match: {:?} and {:?}",
                a, b
            ))),
        }
    }

    /// A triple whose kinds clash is an error. In lax mode it is instead
    /// left unparsed, and so reported in `IncompleteParse`.
    fn kind_clash<X>(&self, error: HornedError) -> Result<Option<X>, HornedError> {
        if self.config.lax {
            Ok(None)
        } else {
            Err(error)
        }
    }

    /// Is the filler of a some or all values restriction a data range
    /// (`true`) or a class expression (`false`)? None if it could be
    /// either, or is not yet known.
    fn filler_is_data(&self, t: &Term<A>, ic: &[&DeclarationMappedIndex<A, AA>]) -> Option<bool> {
        match t {
            Term::BNode(id) if self.class_expression.contains_key(id) => Some(false),
            Term::BNode(id) if self.data_range.contains_key(id) => Some(true),
            Term::OWL(VOWL::Thing | VOWL::Nothing) => Some(false),
            Term::Iri(iri) => {
                let data = matches!(
                    iri.as_ref(),
                    "http://www.w3.org/2000/01/rdf-schema#Literal"
                        | "http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral"
                        | "http://www.w3.org/1999/02/22-rdf-syntax-ns#XMLLiteral"
                        | "http://www.w3.org/2002/07/owl#real"
                        | "http://www.w3.org/2002/07/owl#rational"
                ) || self.term_is_kind(t, NamedOWLEntityKind::Datatype, ic);
                let class = self.iri_is_kind(iri, NamedOWLEntityKind::Class, ic);
                (!(data && class)).then_some(data)
            }
            _ => None,
        }
    }

    /// `distinguish_retrieve_property_kind` for the property of a
    /// restriction. In lax mode an annotation or undeclared property is
    /// read as a data or object property if `is_data` says which the
    /// restriction needs.
    fn restriction_property_kind(
        &mut self,
        term: &Term<A>,
        is_data: Option<bool>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Option<PropertyExpression<A>> {
        let pe = self.distinguish_retrieve_property_kind(term, ic)?;
        let iri = match (&pe, term) {
            _ if !self.config.lax => return Some(pe),
            (PropertyExpression::AnnotationProperty(ap), _) => ap.0.clone(),
            (_, Term::Iri(iri)) if !self.is_declared_property(iri, ic) => iri.clone(),
            _ => return Some(pe),
        };
        Some(match is_data {
            Some(true) => PropertyExpression::DataProperty(DataProperty(iri)),
            Some(false) => PropertyExpression::ObjectPropertyExpression(ObjectProperty(iri).into()),
            None => pe,
        })
    }

    /// Is `iri` declared as any kind of property, in this ontology or its
    /// import closure?
    fn is_declared_property(&self, iri: &IRI<A>, ic: &[&DeclarationMappedIndex<A, AA>]) -> bool {
        [
            NamedOWLEntityKind::AnnotationProperty,
            NamedOWLEntityKind::ObjectProperty,
            NamedOWLEntityKind::DataProperty,
        ]
        .into_iter()
        .any(|k| self.iri_is_kind(iri, k, ic))
    }

    /// The properties that a restriction uses with a data range or a
    /// literal value if `data`, or with a class expression or an
    /// individual otherwise.
    fn restriction_properties<'a>(
        &'a self,
        data: bool,
        ic: &'a [&DeclarationMappedIndex<A, AA>],
    ) -> impl Iterator<Item = IRI<A>> + 'a {
        self.bnode.values().filter_map(move |v| {
            let triples = v.as_slice();
            let property = triples.iter().find_map(|t| match t {
                [_, Term::OWL(VOWL::OnProperty), Term::Iri(p)] => Some(p),
                _ => None,
            })?;
            triples
                .iter()
                .any(|t| match t {
                    [_, Term::OWL(VOWL::SomeValuesFrom | VOWL::AllValuesFrom), filler] => {
                        match filler {
                            // An anonymous class expression, not yet built.
                            Term::BNode(id) if self.bnode.contains_key(id) => !data,
                            _ => self.filler_is_data(filler, ic) == Some(data),
                        }
                    }
                    [_, Term::OWL(VOWL::HasValue), Term::Literal(_)]
                    | [_, Term::OWL(VOWL::OnDataRange), _] => data,
                    [_, Term::OWL(VOWL::HasValue), Term::Iri(_)]
                    | [_, Term::OWL(VOWL::HasSelf | VOWL::OnClass), _] => !data,
                    _ => false,
                })
                .then(|| property.clone())
        })
    }

    /// For an AnnotationProperty, which a restriction cannot use, return
    /// the result of `kind_clash`, or None if there is no property.
    ///
    /// panics if spe is any other kind of property
    fn error_or_none_on_annotation<X>(
        &self,
        spe: Option<PropertyExpression<A>>,
        pos: u64,
    ) -> Result<Option<X>, HornedError> {
        match spe {
            Some(PropertyExpression::AnnotationProperty(_)) => self.kind_clash(
                HornedError::invalid_at("Unexpected property kind in restriction", pos),
            ),
            None => Ok(None),
            // We should already have checked to see whether spe is an
            // Object or Data property meaning that the whole match is
            // exhaustive but we cannot express that in the type system.
            _ => panic!("error_or_none_on_annotation called with wrong type"),
        }
    }

    /// Process class expressions.
    fn class_expressions(
        &mut self,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<(), HornedError> {
        let mut parsed_new_ce = false;

        for (this_bnode, v) in std::mem::take(&mut self.bnode) {
            let ce: Result<_, HornedError> = match v.as_slice() {
                [
                    [_, Term::OWL(VOWL::OnProperty), pr],           //:
                    [_, Term::OWL(VOWL::SomeValuesFrom), ce_or_dr], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    match self.restriction_property_kind(pr, self.filler_is_data(ce_or_dr, ic), ic)
                    {
                        Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                            ok_some!(ClassExpression::ObjectSomeValuesFrom {
                                ope,
                                bce: self.retrieve_to_ce(ce_or_dr)?.into()
                            })
                        }
                        Some(PropertyExpression::DataProperty(dp)) => {
                            ok_some!(ClassExpression::DataSomeValuesFrom {
                                dp,
                                dr: self.retrieve_to_dr(ce_or_dr)?
                            })
                        }
                        any => self.error_or_none_on_annotation(any, v.position()),
                    }
                }
                [
                    [_, Term::OWL(VOWL::HasValue), val],  //:
                    [_, Term::OWL(VOWL::OnProperty), pr], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => match self.restriction_property_kind(
                    pr,
                    match val {
                        Term::Literal(_) => Some(true),
                        Term::Iri(_) => Some(false),
                        _ => None,
                    },
                    ic,
                ) {
                    Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                        ok_some!(ClassExpression::ObjectHasValue {
                            ope,
                            i: self.retrieve_to_individual(val)?
                        })
                    }
                    Some(PropertyExpression::DataProperty(dp)) => {
                        ok_some!(ClassExpression::DataHasValue {
                            dp,
                            l: self.convert_to_literal(val)?
                        })
                    }
                    any => self.error_or_none_on_annotation(any, v.position()),
                },
                [
                    [_, Term::OWL(VOWL::AllValuesFrom), ce_or_dr], //:
                    [_, Term::OWL(VOWL::OnProperty), pr],          //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    match self.restriction_property_kind(pr, self.filler_is_data(ce_or_dr, ic), ic)
                    {
                        Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                            ok_some!(ClassExpression::ObjectAllValuesFrom {
                                ope,
                                bce: self.retrieve_to_ce(ce_or_dr)?.into()
                            })
                        }
                        Some(PropertyExpression::DataProperty(dp)) => {
                            ok_some!(ClassExpression::DataAllValuesFrom {
                                dp,
                                dr: self.retrieve_to_dr(ce_or_dr)?
                            })
                        }
                        any => self.error_or_none_on_annotation(any, v.position()),
                    }
                }
                [
                    [_, Term::OWL(VOWL::OneOf), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Class)],
                ] => Ok(self
                    .retrieve_to_ni_seq(bnodeid)
                    .map(ClassExpression::ObjectOneOf)),
                // Untyped, as OWL API reads it. A list of literals would
                // be a data range, so is left.
                [[_, Term::OWL(VOWL::OneOf), Term::BNode(bnodeid)]]
                    if self
                        .bnode_seq
                        .get(bnodeid)
                        .is_some_and(|s| !s.iter().any(|t| matches!(t, Term::Literal(_)))) =>
                {
                    Ok(self
                        .retrieve_to_ni_seq(bnodeid)
                        .map(ClassExpression::ObjectOneOf))
                }
                // OWL 1 allows these to be empty
                [
                    [_, Term::OWL(op @ (VOWL::IntersectionOf | VOWL::UnionOf | VOWL::OneOf)), list],
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Class)],
                ] if Self::is_nil(list) => Ok(match op {
                    VOWL::IntersectionOf => Some(ClassExpression::ObjectIntersectionOf(vec![])),
                    VOWL::UnionOf => Some(ClassExpression::ObjectUnionOf(vec![])),
                    _ => Some(ClassExpression::ObjectOneOf(vec![])),
                }),
                [
                    [_, Term::OWL(VOWL::HasSelf), _], //:
                    [_, Term::OWL(VOWL::OnProperty), pr],
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => Ok(self.retrieve_to_ope(pr).map(ClassExpression::ObjectHasSelf)),
                [
                    [_, Term::OWL(VOWL::IntersectionOf), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Class)],
                ] => Ok(self
                    .retrieve_to_ce_seq(bnodeid)
                    .map(ClassExpression::ObjectIntersectionOf)),
                [
                    [_, Term::OWL(VOWL::UnionOf), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Class)],
                ] => Ok(self
                    .retrieve_to_ce_seq(bnodeid)
                    .map(ClassExpression::ObjectUnionOf)),
                [
                    [_, Term::OWL(VOWL::ComplementOf), tce], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Class)],
                ] => Ok(self
                    .retrieve_to_ce(tce)
                    .map(|ce| ClassExpression::ObjectComplementOf(ce.into()))),
                [
                    [_, Term::OWL(VOWL::OnDataRange), dr],               //:
                    [_, Term::OWL(VOWL::OnProperty), Term::Iri(pr)],     //:
                    [_, Term::OWL(VOWL::QualifiedCardinality), literal], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    ok_some! {
                        ClassExpression::DataExactCardinality
                        {
                            n:self.convert_to_u32(literal)?,
                            dp: pr.into(),
                            dr: self.retrieve_to_dr(dr)?
                        }
                    }
                }
                [
                    [_, Term::OWL(VOWL::MaxQualifiedCardinality), literal], //:
                    [_, Term::OWL(VOWL::OnDataRange), dr],                  //:
                    [_, Term::OWL(VOWL::OnProperty), Term::Iri(pr)],        //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    ok_some! {
                        ClassExpression::DataMaxCardinality
                        {
                            n:self.convert_to_u32(literal)?,
                            dp: pr.into(),
                            dr: self.retrieve_to_dr(dr)?
                        }
                    }
                }
                [
                    [_, Term::OWL(VOWL::MinQualifiedCardinality), literal], //:
                    [_, Term::OWL(VOWL::OnDataRange), dr],                  //:
                    [_, Term::OWL(VOWL::OnProperty), Term::Iri(pr)],        //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    ok_some! {
                        ClassExpression::DataMinCardinality
                        {
                            n:self.convert_to_u32(literal)?,
                            dp: pr.into(),
                            dr: self.retrieve_to_dr(dr)?
                        }
                    }
                }
                //_:x rdf:type owl:Restriction .
                //_:x owl:cardinality NN_INT(n) .
                //_:x owl:onProperty y .
                //{ OPE(y) ≠ ε }
                [
                    [_, Term::OWL(VOWL::Cardinality), literal], //:
                    [_, Term::OWL(VOWL::OnProperty), pr],       //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => match self.distinguish_retrieve_property_kind(pr, ic) {
                    Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                        ok_some!(ClassExpression::ObjectExactCardinality {
                            n: self.convert_to_u32(literal)?,
                            ope,
                            bce: self.config.build.as_ref().class(VOWL::Thing).into()
                        })
                    }
                    Some(PropertyExpression::DataProperty(dp)) => {
                        ok_some!(ClassExpression::DataExactCardinality {
                            n: self.convert_to_u32(literal)?,
                            dp,
                            dr: self
                                .config
                                .build
                                .as_ref()
                                .datatype(OWL2Datatype::Literal)
                                .into(),
                        })
                    }
                    any => self.error_or_none_on_annotation(any, v.position()),
                },
                [
                    [_, Term::OWL(VOWL::OnClass), tce],                  //:
                    [_, Term::OWL(VOWL::OnProperty), Term::Iri(pr)],     //:
                    [_, Term::OWL(VOWL::QualifiedCardinality), literal], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    ok_some! {
                        ClassExpression::ObjectExactCardinality
                        {
                            n:self.convert_to_u32(literal)?,
                            ope: pr.into(),
                            bce: self.retrieve_to_ce(tce)?.into()
                        }
                    }
                }
                [
                    [_, Term::OWL(VOWL::MinCardinality), literal], //:
                    [_, Term::OWL(VOWL::OnProperty), pr],          //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => match self.distinguish_retrieve_property_kind(pr, ic) {
                    Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                        ok_some!(ClassExpression::ObjectMinCardinality {
                            n: self.convert_to_u32(literal)?,
                            ope,
                            bce: self.config.build.as_ref().class(VOWL::Thing).into()
                        })
                    }
                    Some(PropertyExpression::DataProperty(dp)) => {
                        ok_some!(ClassExpression::DataMinCardinality {
                            n: self.convert_to_u32(literal)?,
                            dp,
                            dr: self
                                .config
                                .build
                                .as_ref()
                                .datatype(OWL2Datatype::Literal)
                                .into(),
                        })
                    }
                    any => self.error_or_none_on_annotation(any, v.position()),
                },
                [
                    [_, Term::OWL(VOWL::MinQualifiedCardinality), literal], //:
                    [_, Term::OWL(VOWL::OnClass), tce],                     //:
                    [_, Term::OWL(VOWL::OnProperty), Term::Iri(pr)],        //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    ok_some! {
                        ClassExpression::ObjectMinCardinality
                        {
                            n:self.convert_to_u32(literal)?,
                            ope: pr.into(),
                            bce: self.retrieve_to_ce(tce)?.into()
                        }
                    }
                }
                [
                    [_, Term::OWL(VOWL::MaxCardinality), literal], //:
                    [_, Term::OWL(VOWL::OnProperty), pr],          //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => match self.distinguish_retrieve_property_kind(pr, ic) {
                    Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                        ok_some!(ClassExpression::ObjectMaxCardinality {
                            n: self.convert_to_u32(literal)?,
                            ope,
                            bce: self.config.build.as_ref().class(VOWL::Thing).into()
                        })
                    }
                    Some(PropertyExpression::DataProperty(dp)) => {
                        ok_some!(ClassExpression::DataMaxCardinality {
                            n: self.convert_to_u32(literal)?,
                            dp,
                            dr: self
                                .config
                                .build
                                .as_ref()
                                .datatype(OWL2Datatype::Literal)
                                .into(),
                        })
                    }
                    any => self.error_or_none_on_annotation(any, v.position()),
                },
                [
                    [_, Term::OWL(VOWL::MaxQualifiedCardinality), literal], //:
                    [_, Term::OWL(VOWL::OnClass), tce],                     //:
                    [_, Term::OWL(VOWL::OnProperty), Term::Iri(pr)],        //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::Restriction)],
                ] => {
                    ok_some! {
                        ClassExpression::ObjectMaxCardinality
                        {
                            n:self.convert_to_u32(literal)?,
                            ope: pr.into(),
                            bce: self.retrieve_to_ce(tce)?.into()
                        }
                    }
                }
                _a => Ok(None),
            };

            match ce? {
                Some(ce) => {
                    self.class_expression.insert(this_bnode, ce);
                    parsed_new_ce = true;
                }
                _ => {
                    self.bnode.insert(this_bnode, v);
                }
            }
        }

        if parsed_new_ce {
            self.class_expressions(ic)?
        }

        Ok(())
    }

    /// What this document's triples show about the kinds of properties.
    ///
    /// Object properties are those with an inverse, a property chain, an
    /// object-only characteristic or a class as range; data properties are
    /// those with a datatype as range or a data restriction.
    ///
    /// Must follow `data_ranges` and precede `class_expressions`.
    fn kind_evidence(&self, ic: &[&DeclarationMappedIndex<A, AA>]) -> KindEvidence<A> {
        let mut evidence = KindEvidence::default();
        if !self.config.lax {
            return evidence;
        }
        let KindEvidence {
            object,
            data,
            sub_of,
            object_use,
            related,
        } = &mut evidence;
        data.extend(self.restriction_properties(true, ic));
        object_use.extend(self.restriction_properties(false, ic));
        // Anonymous inverses.
        object_use.extend(
            self.object_property_expression
                .values()
                .filter_map(|ope| match ope {
                    ObjectPropertyExpression::InverseObjectProperty(op) => Some(op.0.clone()),
                    _ => None,
                }),
        );
        // Negative property assertions.
        object_use.extend(self.bnode.values().filter_map(|v| {
            let triples = v.as_slice();
            triples
                .iter()
                .any(|t| matches!(t[1], Term::OWL(VOWL::TargetIndividual)))
                .then(|| {
                    triples.iter().find_map(|t| match t {
                        [_, Term::OWL(VOWL::AssertionProperty), Term::Iri(p)] => Some(p.clone()),
                        _ => None,
                    })
                })?
        }));
        for t in &self.simple {
            match t.triple() {
                [Term::Iri(p), Term::OWL(VOWL::InverseOf), Term::Iri(q)] => {
                    object.insert(p.clone());
                    object.insert(q.clone());
                }
                [Term::Iri(p), Term::OWL(VOWL::InverseOf), _]
                | [_, Term::OWL(VOWL::InverseOf), Term::Iri(p)] => {
                    object.insert(p.clone());
                }
                [sup, Term::OWL(VOWL::PropertyChainAxiom), chain] => {
                    if let Term::Iri(p) = sup {
                        object.insert(p.clone());
                    }
                    if let Term::BNode(id) = chain {
                        for member in self.bnode_seq.get(id).into_iter().flatten() {
                            if let Term::Iri(p) = member {
                                object_use.insert(p.clone());
                            }
                        }
                    }
                }
                [
                    Term::Iri(p),
                    Term::RDF(VRDF::Type),
                    Term::OWL(
                        VOWL::SymmetricProperty
                        | VOWL::AsymmetricProperty
                        | VOWL::TransitiveProperty
                        | VOWL::ReflexiveProperty
                        | VOWL::IrreflexiveProperty
                        | VOWL::InverseFunctionalProperty,
                    ),
                ] => {
                    object.insert(p.clone());
                }
                [Term::Iri(p), Term::RDFS(VRDFS::Range), range] => {
                    let is_datatype = match range {
                        Term::BNode(id) => self.data_range.contains_key(id),
                        Term::Iri(r) => {
                            r.as_ref() == "http://www.w3.org/2000/01/rdf-schema#Literal"
                                || self.term_is_kind(range, NamedOWLEntityKind::Datatype, ic)
                        }
                        _ => false,
                    };
                    if is_datatype {
                        data.insert(p.clone());
                    } else if self.term_is_kind(range, NamedOWLEntityKind::Class, ic) {
                        object.insert(p.clone());
                    }
                    // A range that is an anonymous class expression, or an
                    // undeclared IRI other than a built-in datatype, which
                    // the range axiom takes to be a class.
                    let is_class = match range {
                        Term::OWL(VOWL::Thing | VOWL::Nothing) => true,
                        Term::BNode(id) => self.bnode.contains_key(id),
                        Term::Iri(r) => {
                            self.filler_is_data(range, ic) == Some(false)
                                && !matches!(
                                    r.as_ref(),
                                    "http://www.w3.org/1999/02/22-rdf-syntax-ns#HTML"
                                        | "http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON"
                                        | "http://www.w3.org/1999/02/22-rdf-syntax-ns#langString"
                                )
                                && std::iter::once(AsRef::<DeclarationMappedIndex<A, AA>>::as_ref(
                                    &self.o,
                                ))
                                .chain(ic.iter().copied())
                                .all(|d| d.declaration_kind(r).is_none())
                        }
                        _ => false,
                    };
                    if is_class {
                        object_use.insert(p.clone());
                    }
                }
                [Term::Iri(p), Term::RDFS(VRDFS::SubPropertyOf), Term::Iri(q)] => {
                    sub_of.push((p.clone(), q.clone()));
                }
                [
                    Term::Iri(p),
                    Term::OWL(VOWL::EquivalentProperty | VOWL::PropertyDisjointWith),
                    Term::Iri(q),
                ] => related.push((p.clone(), q.clone())),
                _ => {}
            }
        }
        evidence
    }

    /// The part of `evidence` to pass to documents importing this one.
    /// What it says of properties that this document declares to be
    /// object or data properties, their declarations say already.
    pub(crate) fn evidence_for_importers(&self, evidence: &KindEvidence<A>) -> KindEvidence<A> {
        let declared = |iri: &IRI<A>| {
            self.iri_is_kind(iri, NamedOWLEntityKind::ObjectProperty, &[])
                || self.iri_is_kind(iri, NamedOWLEntityKind::DataProperty, &[])
        };
        let undeclared = |set: &HashSet<IRI<A>>| -> HashSet<IRI<A>> {
            set.iter().filter(|i| !declared(i)).cloned().collect()
        };
        let unsettled = |pairs: &[(IRI<A>, IRI<A>)]| -> Vec<(IRI<A>, IRI<A>)> {
            pairs
                .iter()
                .filter(|(p, q)| !(declared(p) && declared(q)))
                .cloned()
                .collect()
        };
        KindEvidence {
            object: undeclared(&evidence.object),
            data: undeclared(&evidence.data),
            sub_of: unsettled(&evidence.sub_of),
            object_use: undeclared(&evidence.object_use),
            related: unsettled(&evidence.related),
        }
    }

    /// Every IRI that the triples yet to be read refer to.
    fn mentioned_iris(&self) -> impl Iterator<Item = &IRI<A>> {
        let inverses = self
            .object_property_expression
            .values()
            .filter_map(|ope| match ope {
                ObjectPropertyExpression::InverseObjectProperty(op) => Some(&op.0),
                _ => None,
            });
        self.simple
            .iter()
            .map(|t| t.triple())
            .chain(self.bnode.values().flat_map(|v| v.iter()))
            .flatten()
            .chain(self.bnode_seq.values().flatten())
            .filter_map(|t| match t {
                Term::Iri(iri) => Some(iri),
                _ => None,
            })
            .chain(inverses)
    }

    /// Set `object_evidence`, `data_evidence` and `object_use` from the
    /// evidence of this document and of those it imports.
    fn resolve_kind_evidence(
        &mut self,
        own: KindEvidence<A>,
        imported: KindEvidence<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) {
        if !self.config.lax {
            return;
        }
        let KindEvidence {
            mut object,
            mut data,
            mut sub_of,
            mut object_use,
            mut related,
        } = own;
        object.extend(imported.object);
        data.extend(imported.data);
        sub_of.extend(imported.sub_of);
        object_use.extend(imported.object_use);
        related.extend(imported.related);

        // A sub or super property of a property of a kind has that kind
        // too.
        let known = |iri: &IRI<A>, kind, set: &HashSet<IRI<A>>| {
            set.contains(iri) || self.iri_is_kind(iri, kind, ic)
        };
        loop {
            let mut changed = false;
            for (p, q) in &sub_of {
                for (a, b) in [(p, q), (q, p)] {
                    if known(a, NamedOWLEntityKind::ObjectProperty, &object) {
                        changed |= object.insert(b.clone());
                    } else if known(a, NamedOWLEntityKind::DataProperty, &data) {
                        changed |= data.insert(b.clone());
                    }
                }
            }
            if !changed {
                break;
            }
        }
        // An explicit declaration is never overridden.
        object.retain(|i| !self.is_declared_property(i, ic));
        data.retain(|i| !self.is_declared_property(i, ic));

        object_use.extend(object.iter().cloned());
        // Related properties share a kind.
        related.append(&mut sub_of);
        loop {
            let mut changed = false;
            for (p, q) in &related {
                for (a, b) in [(p, q), (q, p)] {
                    if object_use.contains(a)
                        || self.iri_is_kind(a, NamedOWLEntityKind::ObjectProperty, ic)
                    {
                        changed |= object_use.insert(b.clone());
                    }
                }
            }
            if !changed {
                break;
            }
        }

        self.object_evidence = object;
        self.data_evidence = data;
        self.object_use = object_use;
    }

    /// OWL 2 requires at least two members in `DifferentIndividuals` and
    /// the property disjointness axioms. Strict mode leaves a shorter
    /// list unparsed.
    fn has_nary_arity(&self, bnodeid: &BNode<A>) -> bool {
        self.config.lax || self.bnode_seq.get(bnodeid).is_none_or(|s| s.len() >= 2)
    }

    fn axioms(&mut self, ic: &[&DeclarationMappedIndex<A, AA>]) -> Result<(), HornedError> {
        let mut single_bnodes = vec![];

        for (this_bnode, v) in std::mem::take(&mut self.bnode) {
            // The main node of these axioms is a blank node, so their
            // annotations hang directly off it instead of on an owl:Axiom.
            // Split them from the structural triples the arms below match.
            let is_nary = v.iter().any(|t| {
                matches!(
                    t,
                    [
                        _,
                        Term::RDF(VRDF::Type),
                        Term::OWL(
                            VOWL::AllDifferent
                                | VOWL::AllDisjointClasses
                                | VOWL::AllDisjointProperties
                                | VOWL::NegativePropertyAssertion
                        )
                    ]
                )
            });
            let (core, ann_triples): (Vec<_>, Vec<_>) = if is_nary {
                v.iter().cloned().partition(|t| {
                    matches!(
                        t[1],
                        Term::RDF(VRDF::Type)
                            | Term::OWL(
                                VOWL::Members
                                    | VOWL::DistinctMembers
                                    | VOWL::AssertionProperty
                                    | VOWL::SourceIndividual
                                    | VOWL::TargetIndividual
                                    | VOWL::TargetValue
                            )
                    )
                })
            } else {
                (v.to_vec(), vec![])
            };
            let axiom: Result<_, HornedError> = match core.as_slice() {
                [
                    [_, Term::OWL(VOWL::AssertionProperty), pr], //:
                    [_, Term::OWL(VOWL::SourceIndividual), i],   //:
                    [_, target_type, target],                    //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::NegativePropertyAssertion)], //:
                ] => match target_type {
                    Term::OWL(VOWL::TargetIndividual) => ok_some!(
                        NegativeObjectPropertyAssertion {
                            ope: self.retrieve_to_ope(pr)?,
                            from: self.retrieve_to_individual(i)?,
                            to: self.retrieve_to_individual(target)?,
                        }
                        .into()
                    ),
                    Term::OWL(VOWL::TargetValue) => ok_some!(
                        NegativeDataPropertyAssertion {
                            dp: self.convert_to_dp(pr)?,
                            from: self.retrieve_to_individual(i)?,
                            to: self.convert_to_literal(target)?,
                        }
                        .into()
                    ),
                    _ => Err(HornedError::invalid_at(
                        "Unable to interpret negative property assertion",
                        v.position(),
                    )),
                },
                [
                    [_, Term::OWL(VOWL::Members), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::AllDifferent)],
                ] if self.has_nary_arity(bnodeid) => {
                    ok_some! {
                        DifferentIndividuals (
                            self.retrieve_to_ni_seq(bnodeid)?
                        ).into()
                    }
                }
                [
                    [_, Term::OWL(VOWL::Members), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::AllDisjointClasses)],
                ] => {
                    ok_some! {
                        DisjointClasses (
                            self.retrieve_to_ce_seq(bnodeid)?
                        ).into()
                    }
                }
                [
                    [_, Term::OWL(VOWL::DistinctMembers), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::AllDifferent)],
                ] if self.has_nary_arity(bnodeid) => {
                    ok_some! {
                        DifferentIndividuals (
                            self.retrieve_to_ni_seq(bnodeid)?
                        ).into()
                    }
                }
                // The writer already emits this form for more than two
                // operands (see `members` in io/rdf/writer.rs), so without
                // this arm horned-owl cannot read back what it writes.
                //
                // `retrieve_to_seq` takes a fn pointer and so cannot
                // carry `ic`, which `distinguish_retrieve_property_kind`
                // needs. The sequence is therefore resolved by hand, and
                // deliberately only removed from `bnode_seq` once every
                // member has resolved: declarations may arrive in a
                // later pass, exactly as `retrieve_to_ce_seq` guards
                // against.
                [
                    [_, Term::OWL(VOWL::Members), Term::BNode(bnodeid)], //:
                    [_, Term::RDF(VRDF::Type), Term::OWL(VOWL::AllDisjointProperties)],
                ] if self.has_nary_arity(bnodeid) => {
                    ok_some! {
                        {
                            let terms = self.bnode_seq.get(bnodeid)?.clone();
                            let pes: Vec<_> = terms
                                .iter()
                                .map(|t| self.distinguish_retrieve_property_kind(t, ic))
                                .collect::<Option<Vec<_>>>()?;

                            let mut ops = vec![];
                            let mut dps = vec![];
                            for pe in pes {
                                match pe {
                                    PropertyExpression::ObjectPropertyExpression(ope) =>
                                        ops.push(ope),
                                    PropertyExpression::DataProperty(dp) => dps.push(dp),
                                    // An annotation property cannot be
                                    // disjoint with anything in OWL 2 DL.
                                    PropertyExpression::AnnotationProperty(_) => return None,
                                }
                            }

                            let axiom: Component<A> = if dps.is_empty() && !ops.is_empty() {
                                DisjointObjectProperties(ops).into()
                            } else if ops.is_empty() && !dps.is_empty() {
                                DisjointDataProperties(dps).into()
                            } else {
                                // Mixed, or empty. Leave the triples in
                                // IncompleteParse rather than guess.
                                return None;
                            };

                            self.bnode_seq.remove(bnodeid);
                            axiom
                        }
                    }
                }
                _ => Ok(None),
            };

            match axiom? {
                Some(axiom) => {
                    let ann = self.node_annotations(&ann_triples)?;
                    self.merge(AnnotatedComponent {
                        component: axiom,
                        ann,
                    })
                }
                _ => {
                    if v.len() == 1 {
                        single_bnodes.push(v[0].clone());
                    } else {
                        self.bnode.insert(this_bnode, v);
                    }
                }
            }
        }

        for t in std::mem::take(&mut self.simple)
            .into_iter()
            .chain(single_bnodes.into_iter().map(|t| t.into()))
        {
            let axiom: Result<_, HornedError> = match t.triple() {
                [sub_tce, Term::RDFS(VRDFS::SubClassOf), sup_tce] => ok_some! {
                    SubClassOf {
                        sub: self.retrieve_to_ce(sub_tce)?,
                        sup: self.retrieve_to_ce(sup_tce)?,
                    }
                    .into()
                },
                // TODO: We need to check whether these
                // EquivalentClasses have any other EquivalentClasses
                // and add to that axiom
                [a, Term::OWL(VOWL::EquivalentClass), b] => match self.equivalent_class_kind(a, b, ic)
                {
                    Some(NamedOWLEntityKind::Class) => ok_some! {
                        EquivalentClasses(
                            vec![
                                self.retrieve_to_ce(a)?,
                                self.retrieve_to_ce(b)?,
                            ]).into()
                    },
                    Some(NamedOWLEntityKind::Datatype) => {
                        if let Term::Iri(iri) = a {
                            ok_some! {
                                DatatypeDefinition{
                                    kind: iri.clone().into(),
                                    range: self.retrieve_to_dr(b)?,
                                }.into()
                            }
                        } else {
                            Err(HornedError::invalid_at(
                                "Unexpected entity in equivalent datatype",
                                t.position(),
                            ))
                        }
                    }
                    _ => Err(HornedError::invalid_at(
                        format!(
                            "Unknown entity in equivalent class statement: {:?}",
                            t.triple()
                        ),
                        t.position(),
                    )),
                },
                [class, Term::OWL(VOWL::HasKey), nil] if self.config.lax && Self::is_nil(nil) => {
                    ok_some!(
                        HasKey {
                            ce: self.retrieve_to_ce(class)?,
                            vpe: vec![],
                        }
                        .into()
                    )
                }
                [class, Term::OWL(VOWL::HasKey), Term::BNode(bnodeid)] => {
                    ok_some! {
                        {
                            let vpe: Option<Vec<PropertyExpression<_>>> = self.bnode_seq
                                .get(bnodeid)?
                                .clone()
                                .iter()
                                .map(|pr| self.distinguish_retrieve_property_kind(pr, ic))
                                .collect();
                            let vpe = vpe?;
                            let ce = self.retrieve_to_ce(class)?;
                            self.bnode_seq.remove(bnodeid);

                            HasKey { ce, vpe }.into()
                        }
                    }
                }
                [
                    Term::Iri(iri),
                    Term::OWL(VOWL::DisjointUnionOf),
                    Term::BNode(bnodeid),
                ] => {
                    ok_some! {
                        DisjointUnion(
                            Class(iri.clone()),
                            self.retrieve_to_ce_seq(bnodeid)?
                        ).into()
                    }
                }
                [Term::Iri(p), Term::OWL(VOWL::InverseOf), Term::Iri(r)] => Ok(Some(
                    InverseObjectProperties(ObjectProperty(p.clone()), ObjectProperty(r.clone()))
                        .into(),
                )),
                [
                    pr,
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::TransitiveProperty),
                ] => {
                    ok_some! {
                        TransitiveObjectProperty(self.retrieve_to_ope(pr)?).into()
                    }
                }
                // Left unparsed rather than guessed to be an object property.
                [Term::Iri(p), Term::RDF(VRDF::Type), Term::OWL(VOWL::FunctionalProperty)]
                    if self.config.lax
                        && !self.is_declared_property(p, ic)
                        && !self.object_use.contains(p)
                        && !self.data_evidence.contains(p) =>
                {
                    Ok(None)
                }
                [pr, Term::RDF(VRDF::Type), Term::OWL(VOWL::FunctionalProperty)] //:
                   =>
                       match self.distinguish_retrieve_property_kind(pr, ic) {
                           Some(PropertyExpression::ObjectPropertyExpression(ope)) => {
                               Ok(Some(FunctionalObjectProperty(ope).into()))
                           },
                           Some(PropertyExpression::DataProperty(dp)) => {
                               Ok(Some(FunctionalDataProperty(dp).into()))
                           },
                           any => self.error_or_none_on_annotation(any, t.position())
                       }
                [
                    pr,
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::AsymmetricProperty | VOWL::AntisymmetricProperty),
                ] => Ok(self
                    .retrieve_to_ope(pr)
                    .map(AsymmetricObjectProperty)
                    .map(Into::into)),
                [
                    pr,
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::SymmetricProperty),
                ] => Ok(self
                    .retrieve_to_ope(pr)
                    .map(SymmetricObjectProperty)
                    .map(Into::into)),
                [
                    pr,
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::ReflexiveProperty),
                ] => Ok(self
                    .retrieve_to_ope(pr)
                    .map(ReflexiveObjectProperty)
                    .map(Into::into)),
                [
                    pr,
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::IrreflexiveProperty),
                ] => Ok(self
                    .retrieve_to_ope(pr)
                    .map(IrreflexiveObjectProperty)
                    .map(Into::into)),
                [
                    pr,
                    Term::RDF(VRDF::Type),
                    Term::OWL(VOWL::InverseFunctionalProperty),
                ] => Ok(self
                    .retrieve_to_ope(pr)
                    .map(InverseFunctionalObjectProperty)
                    .map(Into::into)),
                [a, Term::OWL(VOWL::DisjointWith), b] => ok_some! {
                        DisjointClasses(vec![
                            self.retrieve_to_ce(a)?,
                            self.retrieve_to_ce(b)?,
                        ]).into()
                },
                [pr, Term::RDFS(VRDFS::SubPropertyOf), spr] => {
                    // If spr's kind can't be determined on its own (e.g. an
                    // undeclared external property), fall back to pr's --
                    // rdfs:subPropertyOf necessarily relates two properties
                    // of the same kind, so a known sub-property is evidence
                    // for its otherwise-unknown super-property's kind, not
                    // just an unfounded guess.
                    ok_some! {
                        match self
                            .distinguish_retrieve_property_kind(spr, ic)
                            .or_else(|| self.distinguish_retrieve_property_kind(pr, ic))?
                        {
                            PropertyExpression::ObjectPropertyExpression(_) =>
                                SubObjectPropertyOf {
                                    sup: self.retrieve_to_ope(spr)?,
                                    sub: self.retrieve_to_sope(pr)?,
                                }.into(),
                            PropertyExpression::DataProperty(_) =>
                                SubDataPropertyOf {
                                    sup: self.convert_to_dp(spr)?,
                                    sub: self.convert_to_dp(pr)?
                                }.into(),
                            PropertyExpression::AnnotationProperty(_) =>
                                SubAnnotationPropertyOf {
                                    sup: self.convert_to_ap(spr)?,
                                    sub: self.convert_to_ap(pr)?
                                }.into(),
                        }
                    }
                }
                [
                    Term::Iri(pr),
                    Term::OWL(VOWL::PropertyChainAxiom),
                    Term::BNode(id),
                ] => {
                    ok_some! {
                        SubObjectPropertyOf {
                            sub: SubObjectPropertyExpression::ObjectPropertyChain(
                                self.retrieve_to_ope_seq(id)?
                            ),
                            sup: ObjectProperty(pr.clone()).into(),
                        }.into()
                    }
                }
                [pr, Term::RDFS(VRDFS::Domain), t] => {
                    ok_some! {
                        match self.distinguish_retrieve_property_kind(pr, ic)? {
                            PropertyExpression::ObjectPropertyExpression(ope) => ObjectPropertyDomain {
                                ope,
                                ce: self.retrieve_to_ce(t)?,
                            }
                            .into(),
                            PropertyExpression::DataProperty(dp) => DataPropertyDomain {
                                dp,
                                ce: self.retrieve_to_ce(t)?,
                            }
                            .into(),
                            PropertyExpression::AnnotationProperty(ap) => AnnotationPropertyDomain {
                                ap,
                                iri: self.convert_to_iri(t)?,
                            }
                            .into(),
                        }
                    }
                }
                [pr, Term::RDFS(VRDFS::Range), t] => ok_some! {
                    match self.distinguish_retrieve_property_kind(pr, ic)? {
                        PropertyExpression::ObjectPropertyExpression(ope) => ObjectPropertyRange {
                            ope,
                            ce: self.retrieve_to_ce(t)?,
                        }
                        .into(),
                        PropertyExpression::DataProperty(dp) => DataPropertyRange {
                            dp,
                            dr: self.retrieve_to_dr(t)?,
                        }
                        .into(),
                        PropertyExpression::AnnotationProperty(ap) => AnnotationPropertyRange {
                            ap,
                            iri: self.convert_to_iri(t)?,
                        }
                        .into(),
                    }
                },
                [r, Term::OWL(VOWL::PropertyDisjointWith), s] => {
                    match self.distinguish_retrieve_property_term_pair_kind(r, s, ic) {
                        Ok(Some((
                            PropertyExpression::ObjectPropertyExpression(r),
                            PropertyExpression::ObjectPropertyExpression(s),
                        ))) => Ok(Some(DisjointObjectProperties(vec![r, s]).into())),
                        Ok(Some((
                            PropertyExpression::DataProperty(r),
                            PropertyExpression::DataProperty(s),
                        ))) => Ok(Some(DisjointDataProperties(vec![r, s]).into())),
                        Ok(Some((
                            PropertyExpression::AnnotationProperty(r),
                            PropertyExpression::AnnotationProperty(s),
                        ))) => self.kind_clash(HornedError::invalid(format!(
                            "Annotation properties cannot be disjoint: {:?}, {:?}",
                            r, s
                        ))),
                        Ok(None) => self.kind_clash(HornedError::invalid(
                            "Cannot distinguish the types of {r} and {s}",
                        )),
                        Err(err) => self.kind_clash(err),
                        _ => unreachable!("Unexpected error in disjoint property matching"),
                    }
                }
                [r, Term::OWL(VOWL::EquivalentProperty), s] => {
                    match self.distinguish_retrieve_property_term_pair_kind(r, s, ic) {
                        Ok(Some((
                            PropertyExpression::ObjectPropertyExpression(r),
                            PropertyExpression::ObjectPropertyExpression(s),
                        ))) => Ok(Some(EquivalentObjectProperties(vec![r, s]).into())),
                        Ok(Some((
                            PropertyExpression::DataProperty(r),
                            PropertyExpression::DataProperty(s),
                        ))) => Ok(Some(EquivalentDataProperties(vec![r, s]).into())),
                        Ok(Some((
                            PropertyExpression::AnnotationProperty(r),
                            PropertyExpression::AnnotationProperty(s),
                        ))) => self.kind_clash(HornedError::invalid(format!(
                            "Annotation properties cannot be equivalent: {:?}, {:?}",
                            r, s
                        ))),
                        Ok(None) => self.kind_clash(HornedError::invalid(
                            "Cannot distinguish the types of {r} and {s}",
                        )),
                        Err(err) => self.kind_clash(err),
                        _ => unreachable!("Unexpected error in equivalent property matching"),
                    }
                }
                [
                    Term::Iri(x),
                    Term::OWL(
                        op @ (VOWL::UnionOf
                        | VOWL::IntersectionOf
                        | VOWL::ComplementOf
                        | VOWL::OneOf),
                    ),
                    obj,
                ] if self.iri_is_kind(x, NamedOWLEntityKind::Class, ic) =>
                {
                    ok_some! {
                        EquivalentClasses(vec![
                            Class(x.clone()).into(),
                            match (op, obj) {
                                (VOWL::UnionOf, Term::BNode(id)) => {
                                    ClassExpression::ObjectUnionOf(self.retrieve_to_ce_seq(id)?)
                                }
                                (VOWL::IntersectionOf, Term::BNode(id)) => {
                                    ClassExpression::ObjectIntersectionOf(
                                        self.retrieve_to_ce_seq(id)?,
                                    )
                                }
                                (VOWL::OneOf, Term::BNode(id)) => {
                                    ClassExpression::ObjectOneOf(self.retrieve_to_ni_seq(id)?)
                                }
                                (VOWL::UnionOf, nil) if Self::is_nil(nil) => {
                                    ClassExpression::ObjectUnionOf(vec![])
                                }
                                (VOWL::IntersectionOf, nil) if Self::is_nil(nil) => {
                                    ClassExpression::ObjectIntersectionOf(vec![])
                                }
                                (VOWL::OneOf, nil) if Self::is_nil(nil) => {
                                    ClassExpression::ObjectOneOf(vec![])
                                }
                                (VOWL::ComplementOf, c) => ClassExpression::ObjectComplementOf(
                                    Box::new(self.retrieve_to_ce(c)?),
                                ),
                                _ => return None,
                            },
                        ])
                        .into()
                    }
                }
                triple => Ok(self.individual_assertion(triple, ic)),
            };

            match axiom? {
                Some(axiom) => {
                    let sets = self.take_annotations(t.triple());
                    self.merge_annotated(axiom, Default::default(), sets)
                }
                _ => self.simple.push(t),
            }
        }

        Ok(())
    }

    /// A class, property, sameness or difference assertion about named or
    /// anonymous individuals, or None.
    fn individual_assertion(
        &mut self,
        triple: &[Term<A>; 3],
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Option<Component<A>> {
        match triple {
            [sub, Term::RDF(VRDF::Type), cls] if Self::is_class_term(cls) => Some(
                ClassAssertion {
                    ce: self.retrieve_to_ce(cls)?,
                    i: self.retrieve_to_individual(sub)?,
                }
                .into(),
            ),
            [sub, Term::OWL(VOWL::SameAs), obj] => Some(
                SameIndividual(vec![
                    self.retrieve_to_individual(sub)?,
                    self.retrieve_to_individual(obj)?,
                ])
                .into(),
            ),
            [sub, Term::OWL(VOWL::DifferentFrom), obj] => Some(
                DifferentIndividuals(vec![
                    self.retrieve_to_individual(sub)?,
                    self.retrieve_to_individual(obj)?,
                ])
                .into(),
            ),
            [sub, Term::Iri(pred), t @ Term::Literal(_)]
                if self.iri_is_kind(pred, NamedOWLEntityKind::DataProperty, ic)
                    || self.data_evidence.contains(pred) =>
            {
                Some(
                    DataPropertyAssertion {
                        dp: pred.clone().into(),
                        from: self.retrieve_to_individual(sub)?,
                        to: self.convert_to_literal(t)?,
                    }
                    .into(),
                )
            }
            [sub, Term::Iri(pred), obj]
                if !matches!(obj, Term::Literal(_))
                    && (self.iri_is_kind(pred, NamedOWLEntityKind::ObjectProperty, ic)
                        || self.object_evidence.contains(pred)) =>
            {
                Some(
                    ObjectPropertyAssertion {
                        ope: ObjectProperty(pred.clone()).into(),
                        from: self.retrieve_to_individual(sub)?,
                        to: self.retrieve_to_individual(obj)?,
                    }
                    .into(),
                )
            }
            _ => None,
        }
    }

    /// Assertions and annotations about anonymous individuals: the triples
    /// left on blank nodes once every structure has been read.
    fn anonymous_individuals(
        &mut self,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<(), HornedError> {
        for (k, v) in std::mem::take(&mut self.bnode) {
            if !Self::is_individual_node(&v) {
                self.bnode.insert(k, v);
                continue;
            }
            let position = v.position();
            let mut rest = vec![];
            for t in v {
                let component = if self.is_annotation(&t, false, ic) {
                    Some(
                        AnnotationAssertion {
                            subject: self.anonymous_individual(&k).into(),
                            ann: self.annotation(&t)?,
                        }
                        .into(),
                    )
                } else {
                    self.individual_assertion(&t, ic)
                };
                match component {
                    Some(component) => {
                        let sets = self.take_annotations(&t);
                        self.merge_annotated(component, Default::default(), sets);
                    }
                    None => rest.push(t),
                }
            }
            if !rest.is_empty() {
                self.bnode.insert(k, VPosTriple(rest, position));
            }
        }
        Ok(())
    }

    fn swrl(&mut self) -> Result<(), HornedError> {
        // identify variables first
        self.simple.retain(|t| match t.triple() {
            [Term::Iri(s), Term::RDF(VRDF::Type), Term::SWRL(VSWRL::Variable)] => {
                self.variable.insert(s.clone(), Variable(s.clone()));
                false
            }
            _ => true,
        });

        // Next identify the atoms with a big pattern matcher over bnodes
        for (bnode, triple) in std::mem::take(&mut self.bnode) {
            let atom: Result<_, HornedError> = match triple.as_slice() {
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::ClassAtom)],
                    [_, Term::SWRL(VSWRL::Argument1), arg],
                    [_, Term::SWRL(VSWRL::ClassPredicate), pred],
                ] => {
                    ok_some! {
                        {
                            Atom::ClassAtom{
                                pred: self.retrieve_to_ce(pred)?,
                                arg: self.retrieve_to_iargument(arg)?
                            }
                        }
                    }
                }
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::DataRangeAtom)],
                    [_, Term::SWRL(VSWRL::Argument1), arg],
                    [_, Term::SWRL(VSWRL::DataRange), pred],
                ] => {
                    ok_some! {
                        {
                            Atom::DataRangeAtom{
                                pred: self.retrieve_to_dr(pred)?,
                                arg: self.retrieve_to_dargument(arg)?
                            }
                        }
                    }
                }
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::IndividualPropertyAtom)],
                    [_, Term::SWRL(VSWRL::Argument1), arg1],
                    [_, Term::SWRL(VSWRL::Argument2), arg2],
                    [_, Term::SWRL(VSWRL::PropertyPredicate), pred],
                ] => {
                    ok_some! {
                        Atom::ObjectPropertyAtom{
                            pred: self.retrieve_to_ope(pred)?,
                            args: (
                                self.retrieve_to_iargument(arg1)?,
                                self.retrieve_to_iargument(arg2)?,
                            )
                        }
                    }
                }
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::DatavaluedPropertyAtom)],
                    [_, Term::SWRL(VSWRL::Argument1), arg1],
                    [_, Term::SWRL(VSWRL::Argument2), arg2],
                    [_, Term::SWRL(VSWRL::PropertyPredicate), pred],
                ] => {
                    ok_some! {
                        Atom::DataPropertyAtom {
                            pred: self.convert_to_dp(pred)?,
                            args: (
                                self.retrieve_to_dargument(arg1)?,
                                self.retrieve_to_dargument(arg2)?,
                            )
                        }
                    }
                }
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::DifferentIndividualsAtom)],
                    [_, Term::SWRL(VSWRL::Argument1), arg1],
                    [_, Term::SWRL(VSWRL::Argument2), arg2],
                ] => {
                    ok_some! {
                        Atom::DifferentIndividualsAtom(
                            self.retrieve_to_iargument(arg1)?,
                            self.retrieve_to_iargument(arg2)?,
                        )
                    }
                }
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::SameIndividualAtom)],
                    [_, Term::SWRL(VSWRL::Argument1), arg1],
                    [_, Term::SWRL(VSWRL::Argument2), arg2],
                ] => {
                    ok_some! {
                        Atom::SameIndividualAtom(
                            self.retrieve_to_iargument(arg1)?,
                            self.retrieve_to_iargument(arg2)?,
                        )
                    }
                }
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::BuiltinAtom)],
                    [_, Term::SWRL(VSWRL::Arguments), Term::BNode(args)],
                    [_, Term::SWRL(VSWRL::Builtin), Term::Iri(iri)],
                ] => {
                    ok_some! {
                        Atom::BuiltInAtom{
                            pred: iri.clone(),
                            args: self.retrieve_to_dargument_seq(args)?
                        }
                    }
                }
                _ => Ok(None),
            };

            match atom? {
                Some(atom) => {
                    self.atom.insert(Term::BNode(bnode), atom);
                }
                _ => {
                    self.bnode.insert(bnode, triple);
                }
            }
        }

        // now identfy the rules using "imp" over the bnodes, we
        // should have everything else in place by then to build the
        // entire rule
        for (bnode, triple) in std::mem::take(&mut self.bnode) {
            // A SWRL rule's bnode carries `rdf:type swrl:Imp`,
            // `swrl:body` and `swrl:head`. It may *also* carry
            // annotation triples directly on the Imp node -- this is
            // how the OWL API (and so Protege) serialises an annotated
            // rule; it does not reify them via owl:Axiom. Partition the
            // structural triples from any such annotations so the
            // direct annotations do not defeat the structural match,
            // which would otherwise drop the whole rule.
            let (structural, ann_triples): (Vec<_>, Vec<_>) =
                triple.iter().cloned().partition(|t| {
                    matches!(
                        t,
                        [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::Imp)]
                            | [_, Term::SWRL(VSWRL::Body), _]
                            | [_, Term::SWRL(VSWRL::Head), _]
                    )
                });

            let rule: Result<_, HornedError> = match structural.as_slice() {
                [
                    [_, Term::RDF(VRDF::Type), Term::SWRL(VSWRL::Imp)],
                    [_, Term::SWRL(VSWRL::Body), body],
                    [_, Term::SWRL(VSWRL::Head), head],
                ] => {
                    ok_some! {
                        Rule {
                            head: self.retrieve_to_atom_seq(head)?,
                            body: self.retrieve_to_atom_seq(body)?,
                        }
                    }
                }
                _ => Ok(None),
            };

            match rule? {
                Some(rule) => {
                    // Annotations attached directly to the Imp node,
                    // plus any reified (owl:Axiom) annotations collected
                    // earlier by `axiom_annotations` (this is the form
                    // produced by Horned-OWL's own RDF writer).
                    let ann = self.parse_annotations(&ann_triples)?;
                    let key = self.config.build.as_ref().substitute_term([
                        Term::BNode(bnode),
                        Term::RDF(VRDF::Type),
                        Term::SWRL(VSWRL::Imp),
                    ]);
                    let sets = self.take_annotations(&key);
                    self.merge_annotated(rule.into(), ann, sets);
                }
                _ => {
                    self.bnode.insert(bnode, triple);
                }
            }
        }

        Ok(())
    }

    /// Is `ap` declared as an annotation property in this ontology or its
    /// import closure?
    fn is_annotation_property(&self, ap: &IRI<A>, ic: &[&DeclarationMappedIndex<A, AA>]) -> bool {
        std::iter::once(<O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(&self.o))
            .chain(ic.iter().copied())
            .any(|d| d.is_annotation_property(ap))
    }

    /// Is `ap` declared as an annotation property, whatever else it is
    /// also declared as, in this ontology or its import closure?
    fn is_declared_annotation_property(
        &self,
        ap: &IRI<A>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> bool {
        std::iter::once(<O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(&self.o))
            .chain(ic.iter().copied())
            .any(|d| d.is_declaration_kind(ap, NamedOWLEntityKind::AnnotationProperty))
    }

    fn simple_annotations(
        &mut self,
        parse_all: bool,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<(), HornedError> {
        let ont_id = <O as AsRef<SetIndex<A, AA>>>::as_ref(&self.o).the_ontology_id_or_default();
        let ont_bnode = self.ontology_bnode.clone();
        let is_ontology = |t: &Term<A>| match t {
            Term::Iri(iri) => ont_id.iri.as_ref() == Some(iri),
            Term::BNode(b) => ont_bnode.as_ref() == Some(b),
            _ => false,
        };
        self.try_retain_simple(|s, t| {
            let firi =
                |s: &mut OntologyParser<A, AA, O, B>, t, iri: &IRI<_>| -> Result<(), HornedError> {
                    let sets = s.take_annotations(t);
                    let component = AnnotationAssertion {
                        subject: iri.into(),
                        ann: s.annotation(t)?,
                    }
                    .into();
                    s.merge_annotated(component, Default::default(), sets);
                    Ok(())
                };

            match t.triple() {
                // Catch anything about the ontology and assume it is
                // an annotation. Some versions of the OWL API do not
                // declare annotation properties for ontology annotations.
                // An rdf:type is not one: it types the ontology IRI, so is
                // read like that of any other subject.
                [subject @ (Term::Iri(_) | Term::BNode(_)), predicate, _]
                    if is_ontology(subject) && *predicate != Term::RDF(VRDF::Type) =>
                {
                    let sets = s.take_annotations(t.triple());
                    let annotation = s.annotation(t.triple())?;
                    let sets = match sets {
                        OneOrMany::One(set) => vec![set],
                        OneOrMany::Many(sets) => sets,
                    };
                    for ann in sets {
                        s.o.insert(OntologyAnnotation(Annotation {
                            ann,
                            ..annotation.clone()
                        }));
                    }
                }
                triple @ [Term::Iri(iri), _, _] if s.is_annotation(triple, parse_all, ic) => {
                    firi(s, t.triple(), iri)?
                }
                // An object property cannot take a literal, so for an
                // illegal pun the annotation reading is the only one.
                [Term::Iri(iri), Term::Iri(ap), Term::Literal(_)]
                    if s.is_declared_annotation_property(ap, ic) =>
                {
                    firi(s, t.triple(), iri)?
                }
                _ => return Ok(true),
            }
            Ok(false)
        })?;
        for (k, v) in std::mem::take(&mut self.bnode) {
            match v.as_slice() {
                [triple @ [Term::BNode(ind), _, _]]
                    if self.is_annotation(triple, parse_all, ic) =>
                {
                    let sets = self.take_annotations(triple);
                    let component = AnnotationAssertion {
                        subject: self.anonymous_individual(ind).into(),
                        ann: self.annotation(triple)?,
                    }
                    .into();
                    self.merge_annotated(component, Default::default(), sets);
                }
                _ => {
                    self.bnode.insert(k, v);
                }
            }
        }

        Ok(())
    }

    /// Is `triple` an annotation assertion? With `parse_all`, every triple
    /// with an IRI for predicate is.
    fn is_annotation(
        &self,
        triple: &[Term<A>; 3],
        parse_all: bool,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> bool {
        match triple {
            [_, Term::RDFS(rdfs), _] => rdfs.is_builtin(),
            [_, Term::Iri(ap), _] => {
                parse_all || self.is_annotation_property(ap, ic) || is_annotation_builtin(ap)
            }
            _ => false,
        }
    }

    /// Parse all imports and add to the Ontology.
    /// Return an error is we are in the wrong state
    pub fn parse_imports(&mut self) -> Result<Vec<IRI<A>>, HornedError> {
        match self.state {
            OntologyParserState::New => {
                let triple = std::mem::take(&mut self.triple);
                self.simple = Self::group_triples(triple, &mut self.bnode);

                // sort the triples, so that I can get a dependable order
                for vec in self.bnode.values_mut() {
                    vec.sort();
                }

                self.stitch_seqs();
                self.extract_anonymous_ontology();

                // Table 10
                self.axiom_annotations()?;
                let v = self.resolve_imports();
                self.state = OntologyParserState::Imports;

                Ok(v)
            }
            _ => panic!(
                "parse_imports called out of order: expected OntologyParserState::New, got {:?}",
                self.state
            ),
        }
    }

    /// Parse all declarations and add to the ontology.
    /// HornedError if we are not in the right state
    pub fn parse_declarations(&mut self) -> Result<(), HornedError> {
        match self.state {
            OntologyParserState::New => {
                self.parse_imports().and_then(|_| self.parse_declarations())
            }
            OntologyParserState::Imports => {
                self.backward_compat();
                self.bnode_types();

                // for t in bnode.values() {
                //     match t.as_slice()[0] {
                //         [BNode(s), RDF(VRDF::First), ob] => {
                //             //let v = vec![];
                //             // So, we have captured first (value of which is ob)
                //             // Rest of the sequence could be either in
                //             // bnode_seq or in bnode -- confusing
                //             //bnode_seq.insert(s.clone(), self.seq())
                //         }
                //     }
                // }

                // Then handle SEQ this should give HashMap<BNodeID,
                // Vec<[SpTerm]> where the BNodeID is the first node of the
                // seq, and the SpTerms are the next in order. This will
                // require multiple passes through the triples (This is Table
                // 3 in the structural Specification)

                // At this point we should have everything we need to be able
                // to make all the entities that we need, already grouped into
                // a place we can access it.

                // Now we work through the tables in the RDF serialization

                // Table 4: headers. To do this fully requires imports also,
                // but we need to fudge this a little. We need to be to able
                // to read an ontology just for declarations. At the moment, I
                // don't know how to get to another set of triples for these
                // -- we will need some kind of factory.
                self.headers();

                // Can we pull out annotations at this point and handle them
                // as we do in reader2? Transform them into a triple which we
                // handle normally, then bung the annotation on later?

                // Table 7: Declarations (this should be simple, if we have a
                // generic solution for handling annotations, there is no
                // handling of bnodes).
                self.declarations();
                self.state = OntologyParserState::Declarations;
                Ok(())
            }
            _ => panic!(
                "parse_declarations called out of order: expected OntologyParserState::Imports, got {:?}",
                self.state
            ),
        }
    }

    /// Complete the parse of the ontology.
    ///
    /// ic is a Vec of references to the import closure. These RDF
    /// ontologies do not need to be completely parsed, but will be
    /// relied on to resolve declarations.
    pub fn finish_parse(
        &mut self,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<(), HornedError> {
        let evidence = self.prepare_parse(ic)?;
        self.complete_parse(evidence, &d!(), &d!(), ic)
    }

    /// The first part of `finish_parse`, which needs only declarations,
    /// returning this document's own kind evidence.
    pub(crate) fn prepare_parse(
        &mut self,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<KindEvidence<A>, HornedError> {
        // Table 10
        self.simple_annotations(false, ic)?;

        self.data_ranges()?;

        // Table 8:
        self.object_property_expressions();

        Ok(self.kind_evidence(ic))
    }

    /// The rest of `finish_parse`, following `prepare_parse`. `closure`
    /// is the numbers in `imported` of the documents imported.
    pub(crate) fn complete_parse(
        &mut self,
        own: KindEvidence<A>,
        imported: &KindEvidenceIndex<A>,
        closure: &HashSet<usize>,
        ic: &[&DeclarationMappedIndex<A, AA>],
    ) -> Result<(), HornedError> {
        let imported = if imported.0.is_empty() {
            d!()
        } else {
            imported.about(self.mentioned_iris(), closure)
        };
        self.resolve_kind_evidence(own, imported, ic);

        // Table 13: Parsing of Class Expressions
        self.class_expressions(ic)?;

        // Table 16: Axioms without annotations
        self.axioms(ic)?;

        // SWRL rules
        self.swrl()?;

        self.anonymous_individuals(ic)?;

        if self.config.lax {
            self.simple_annotations(true, ic)?;
        }
        self.state = OntologyParserState::Parse;
        Ok(())
    }

    /// Parse an Ontology or return an Error if this fails.
    pub fn parse(mut self) -> Result<(O, IncompleteParse<A>), HornedError> {
        match self.state {
            OntologyParserState::New => {
                // Ditch the vec that this might return as we don't
                // need it!
                self.parse_imports().and(Ok(()))?;
                self.parse()
            }
            OntologyParserState::Imports => {
                self.parse_declarations()?;
                self.parse()
            }
            OntologyParserState::Declarations => {
                self.finish_parse(vec![].as_slice())?;
                self.parse()
            }
            OntologyParserState::Parse => Ok(self.as_ontology_and_incomplete()),
        }
    }

    /// Return a reference to the Ontology
    ///
    /// The ontology will be incomplete or even empty if the parse has not been completed.
    /// See `parse` to ensure that this has happened.
    pub fn ontology_ref(&self) -> &O {
        &self.o
    }

    /// Return a mutable reference to the Ontology
    ///
    /// The ontology will be incomplete or even empty if the parse has not been completed.
    /// See `parse` to ensure that this has happened.
    pub fn mut_ontology_ref(&mut self) -> &mut O {
        &mut self.o
    }

    /// Consume the parser and return an Ontology.
    ///
    /// The ontology will be incomplete or even empty if the parse has not been completed.
    /// See `parse` to ensure that this has happened.
    pub fn as_ontology(self) -> O {
        self.o
    }

    /// Consume the parser and return an Ontology and any data
    /// structures that have not been fully parsed
    ///
    /// The ontology will be incomplete or even empty if the parse has not been completed.
    /// See `parse` to ensure that this has happened.
    pub fn as_ontology_and_incomplete(mut self) -> (O, IncompleteParse<A>) {
        // Regroup so that they print out nicer
        let simple = Self::group_triples(std::mem::take(&mut self.simple), &mut self.bnode);

        // An expression retrieved for an axiom that was then not built is
        // still referred to by the leftover triples, so is not used.
        let leftover = simple
            .iter()
            .map(|t| t.triple())
            .chain(self.bnode.values().flat_map(|v| v.iter()))
            .flat_map(|t| [&t[0], &t[2]])
            .chain(self.bnode_seq.values().flatten());
        let mut mentioned = HashSet::new();
        for term in leftover {
            if let Term::BNode(id) = term {
                self.used_bnode.remove(id);
                mentioned.insert(id.clone());
            }
        }

        // Entries in `used_bnode` were retrieved (possibly more than
        // once, e.g. a restriction shared by two rdf:List members -- see
        // #254) rather than removed, so they must be filtered out here
        // to still be excluded from the incomplete-parse report.
        // A class expression that no leftover triple mentions adds no axiom,
        // as in the OWL API and the OWL 2 mapping, so it is not reported.
        let class_expression: Vec<_> = self
            .class_expression
            .into_iter()
            .filter(|(k, _)| !self.used_bnode.contains(k) && mentioned.contains(k))
            .map(|(_, v)| v)
            .collect();
        let object_property_expression: Vec<_> = self
            .object_property_expression
            .into_iter()
            .filter(|(k, _)| !self.used_bnode.contains(k))
            .map(|(_, v)| v)
            .collect();
        let data_range: Vec<_> = self
            .data_range
            .into_iter()
            .filter(|(k, _)| !self.used_bnode.contains(k))
            .map(|(_, v)| v)
            .collect();

        let bnode: Vec<_> = self.bnode.into_values().collect();
        let bnode_seq: Vec<_> = self.bnode_seq.into_values().collect();

        (
            self.o,
            IncompleteParse {
                simple,
                bnode,
                bnode_seq,
                class_expression,
                object_property_expression,
                data_range,
                // `IncompleteParse::ann_map` holds one set per triple, so
                // sets that the parser kept apart are unioned here. Only
                // leftover annotations reach this point, and they are only
                // printed (horned-unparsed, horned-validate); fixing it
                // means changing the public type.
                ann_map: self
                    .ann_map
                    .into_iter()
                    .map(|(k, sets)| {
                        let sets = match sets {
                            OneOrMany::One(set) => vec![set],
                            OneOrMany::Many(sets) => sets,
                        };
                        (k, sets.into_iter().flatten().collect())
                    })
                    .collect(),
                atom: self.atom,
            },
        )
    }
}

pub fn parser_with_build<
    A: ForIRI,
    AA: ForIndex<A>,
    O: RDFOntology<A, AA>,
    B: AsRef<Build<A>>,
    R: BufRead,
>(
    bufread: &mut R,
    config: RDFParserConfiguration<A, B>,
) -> Result<OntologyParser<A, AA, O, B>, HornedError> {
    OntologyParser::from_bufread(bufread, config)
}

/// Read the whole of `bufread` into a `ConcreteRDFOntology`, along with
/// whatever the parse couldn't map to OWL2 structures. A caller wanting a
/// different `Ontology` implementation converts from the result --
/// `ConcreteRDFOntology` has direct `Into` impls for `SetOntology` and
/// `ComponentMappedOntology`, and `.into_iter().collect()` reaches any
/// other `MutableOntology` implementor.
pub fn read<A: ForIRI, AA: ForIndex<A>, B: AsRef<Build<A>>, R: BufRead>(
    bufread: &mut R,
    config: RDFParserConfiguration<A, B>,
) -> Result<(ConcreteRDFOntology<A, AA>, IncompleteParse<A>), HornedError> {
    parser_with_build(bufread, config)?.parse()
}

#[cfg(test)]
mod test {
    use super::*;

    use std::path::PathBuf;
    use std::rc::Rc;

    use crate::normalize::normalize;
    use crate::ontology::component_mapped::RcComponentMappedOntology;
    use pretty_assertions::assert_eq;
    use rstest::rstest;

    /// The n-ary property disjointness form.
    ///
    /// The existing fixtures only exercise the two-operand
    /// `owl:propertyDisjointWith` shape, so `owl:AllDisjointProperties`
    /// went unread even though the writer emits it. `read_ok` asserts the
    /// parse is complete, so each of these fails on a reader that leaves
    /// the triples in `IncompleteParse`.
    fn nary(body: &str) -> ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> {
        let doc = format!(
            r##"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
         xmlns:owl="http://www.w3.org/2002/07/owl#"
         xml:base="http://www.example.com/iri">
  <owl:Ontology rdf:about="http://www.example.com/iri"/>
{body}
</rdf:RDF>"##
        );
        read_ok(&mut doc.as_bytes())
    }

    #[test]
    fn all_disjoint_object_properties() {
        let ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = nary(
            r##"  <owl:ObjectProperty rdf:about="#p"/>
  <owl:ObjectProperty rdf:about="#q"/>
  <owl:ObjectProperty rdf:about="#r"/>
  <owl:AllDisjointProperties>
    <owl:members rdf:parseType="Collection">
      <owl:ObjectProperty rdf:about="#p"/>
      <owl:ObjectProperty rdf:about="#q"/>
      <owl:ObjectProperty rdf:about="#r"/>
    </owl:members>
  </owl:AllDisjointProperties>"##,
        )
        .into();

        assert_eq!(ont.i().disjoint_object_properties().count(), 1);
        assert_eq!(
            ont.i().disjoint_object_properties().next().unwrap().0.len(),
            3
        );
    }

    #[test]
    fn all_disjoint_data_properties() {
        let ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = nary(
            r##"  <owl:DatatypeProperty rdf:about="#p"/>
  <owl:DatatypeProperty rdf:about="#q"/>
  <owl:DatatypeProperty rdf:about="#r"/>
  <owl:AllDisjointProperties>
    <owl:members rdf:parseType="Collection">
      <owl:DatatypeProperty rdf:about="#p"/>
      <owl:DatatypeProperty rdf:about="#q"/>
      <owl:DatatypeProperty rdf:about="#r"/>
    </owl:members>
  </owl:AllDisjointProperties>"##,
        )
        .into();

        assert_eq!(ont.i().disjoint_data_properties().count(), 1);
        assert_eq!(
            ont.i().disjoint_data_properties().next().unwrap().0.len(),
            3
        );
    }

    /// Annotations that sit directly on the blank main node of an n-ary
    /// axiom, which the OWL 2 RDF mapping uses instead of an owl:Axiom.
    ///
    /// bubo cannot express these: tawny splits an annotated n-ary
    /// disjointness into pairwise axioms.
    fn annotations_on(
        ont: &ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>,
        kind: ComponentKind,
    ) -> Vec<AnnotationSet<RcStr>> {
        ont.i()
            .iter()
            .filter(|ac| ac.component.kind() == kind)
            .map(|ac| ac.ann.clone())
            .collect()
    }

    fn comment_count(anns: &[AnnotationSet<RcStr>]) -> Vec<usize> {
        anns.iter().map(|a| a.len()).collect()
    }

    #[test]
    fn annotated_all_disjoint_classes() {
        let ont = nary(
            r##"  <owl:Class rdf:about="#a"/>
  <owl:Class rdf:about="#b"/>
  <owl:Class rdf:about="#c"/>
  <owl:AllDisjointClasses>
    <owl:members rdf:parseType="Collection">
      <owl:Class rdf:about="#a"/>
      <owl:Class rdf:about="#b"/>
      <owl:Class rdf:about="#c"/>
    </owl:members>
    <rdfs:comment>annotated</rdfs:comment>
  </owl:AllDisjointClasses>"##,
        );
        assert_eq!(
            comment_count(&annotations_on(&ont, ComponentKind::DisjointClasses)),
            vec![1]
        );
    }

    #[test]
    fn annotated_all_different() {
        let ont = nary(
            r##"  <owl:NamedIndividual rdf:about="#a"/>
  <owl:NamedIndividual rdf:about="#b"/>
  <owl:NamedIndividual rdf:about="#c"/>
  <owl:AllDifferent>
    <owl:members rdf:parseType="Collection">
      <rdf:Description rdf:about="#a"/>
      <rdf:Description rdf:about="#b"/>
      <rdf:Description rdf:about="#c"/>
    </owl:members>
    <rdfs:comment>annotated</rdfs:comment>
  </owl:AllDifferent>"##,
        );
        assert_eq!(
            comment_count(&annotations_on(&ont, ComponentKind::DifferentIndividuals)),
            vec![1]
        );
    }

    #[test]
    fn annotated_all_disjoint_properties() {
        let ont = nary(
            r##"  <owl:ObjectProperty rdf:about="#p"/>
  <owl:ObjectProperty rdf:about="#q"/>
  <owl:ObjectProperty rdf:about="#r"/>
  <owl:AllDisjointProperties>
    <owl:members rdf:parseType="Collection">
      <owl:ObjectProperty rdf:about="#p"/>
      <owl:ObjectProperty rdf:about="#q"/>
      <owl:ObjectProperty rdf:about="#r"/>
    </owl:members>
    <rdfs:comment>annotated</rdfs:comment>
  </owl:AllDisjointProperties>"##,
        );
        assert_eq!(
            comment_count(&annotations_on(
                &ont,
                ComponentKind::DisjointObjectProperties
            )),
            vec![1]
        );
    }

    #[test]
    fn annotated_negative_property_assertions() {
        let ont = nary(
            r##"  <owl:ObjectProperty rdf:about="#p"/>
  <owl:DatatypeProperty rdf:about="#d"/>
  <owl:NegativePropertyAssertion>
    <owl:sourceIndividual rdf:resource="#s"/>
    <owl:assertionProperty rdf:resource="#p"/>
    <owl:targetIndividual rdf:resource="#o"/>
    <rdfs:comment>annotated</rdfs:comment>
  </owl:NegativePropertyAssertion>
  <owl:NegativePropertyAssertion>
    <owl:sourceIndividual rdf:resource="#s"/>
    <owl:assertionProperty rdf:resource="#d"/>
    <owl:targetValue>v</owl:targetValue>
    <rdfs:comment>annotated</rdfs:comment>
  </owl:NegativePropertyAssertion>"##,
        );
        assert_eq!(
            comment_count(&annotations_on(
                &ont,
                ComponentKind::NegativeObjectPropertyAssertion
            )),
            vec![1]
        );
        assert_eq!(
            comment_count(&annotations_on(
                &ont,
                ComponentKind::NegativeDataPropertyAssertion
            )),
            vec![1]
        );
    }

    fn read_ok<R: BufRead>(
        bufread: &mut R,
    ) -> ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> {
        let r = read(bufread, Default::default());

        if let Err(e) = r {
            panic!("Expected ontology, get failure: {e:?}",);
        }

        let (ont, incomp) = r.unwrap();
        dbg!(&ont, &incomp);
        assert!(incomp.is_complete());
        ont
    }

    fn compare_two(testrdf: &str, testowl: &str) {
        let dir_path_buf = PathBuf::from(file!());
        let dir = dir_path_buf.parent().unwrap().to_string_lossy();

        compare_str(
            &slurp::read_all_to_string(format!("{dir}/../../ont/owl-rdf/{testrdf}.owl")).unwrap(),
            &slurp::read_all_to_string(format!("{dir}/../../ont/owl-xml/{testowl}.owx")).unwrap(),
        );
    }

    fn slurp_rdfont(testrdf: &str) -> std::string::String {
        let dir_path_buf = PathBuf::from(file!());
        let dir = dir_path_buf.parent().unwrap().to_string_lossy();

        slurp::read_all_to_string(format!("{dir}/../../ont/owl-rdf/{testrdf}.owl")).unwrap()
    }

    fn compare_str(rdfread: &str, xmlread: &str) {
        let rdfont: SetOntology<_> = read_ok(&mut rdfread.as_bytes()).into();
        let xmlont: SetOntology<_> = crate::io::owx::reader::test::read_ok(&mut xmlread.as_bytes())
            .0
            .into();

        let rdfont = normalize(rdfont.into_iter().collect());
        let xmlont = normalize(xmlont.into_iter().collect());
        dbg!(&xmlont);
        dbg!(&rdfont);
        assert_eq!(rdfont, xmlont);
    }

    #[test]
    fn test_iterable_ontology_iter() {
        let mut o: ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = Default::default();
        let build = Build::new_rc();
        o.insert(DeclareClass(build.class("http://www.example.com#a")));
        o.insert(DeclareClass(build.class("http://www.example.com#b")));

        assert_eq!(Ontology::iter(&o).count(), 2);
    }

    #[test]
    fn test_iterable_ontology_into_iter() {
        let mut o: ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = Default::default();
        let build = Build::new_rc();
        o.insert(DeclareClass(build.class("http://www.example.com#a")));
        o.insert(DeclareClass(build.class("http://www.example.com#b")));

        assert_eq!(o.into_iter().count(), 2);
    }

    // #[test]
    // fn read_iri() {
    //     let dir_path_buf = PathBuf::from(file!());
    //     let dir = dir_path_buf.parent().unwrap()
    //         .parent().unwrap()
    //         .parent().unwrap();
    //     let cdir = dir.canonicalize().unwrap();
    //     let b = Build::new();
    //     let i:IRI = b.iri(
    //         format!("file://{}/ont/owl-rdf/and.owl", cdir.to_string_lossy())
    //     );

    //     let op = OntologyParser::from_doc_iri(&b, &i);
    //     let _o = op.parse().unwrap();
    //     assert!(true);
    // }

    #[rstest]
    fn compare_to_xml(#[files("src/ont/owl-rdf/*.owl")] resource: PathBuf) {
        let stem = resource.file_stem().unwrap().to_str().unwrap();
        compare_two(stem, stem);
    }

    /// The OWL/XML reader is the oracle. Anonymous individuals compare up
    /// to renaming.
    #[rstest]
    fn compare_ambiguous_anonymous_to_xml(
        #[files("src/ont/owl-rdf/ambiguous/anonymous-individual-*.owl")] resource: PathBuf,
    ) {
        let stem = resource.file_stem().unwrap().to_str().unwrap();
        compare_two(&format!("ambiguous/{stem}"), &format!("ambiguous/{stem}"));
    }

    /// OWL API writes two blank ontology nodes for an anonymous ontology
    /// with an annotated ontology annotation; the result must not depend
    /// on hash order.
    #[test]
    fn anonymous_annotated_ontology_annotation_is_deterministic() {
        let name = "ambiguous/anonymous-ontology-annotation-with-annotation";
        for _ in 0..20 {
            compare_two(name, name);
        }
    }

    #[rstest]
    fn test_read_ok(#[files("src/ont/owl-rdf/ambiguous/*.owl")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();
        let mut config: RDFParserConfiguration<RcStr> = Default::default();
        config.common.lax = true;
        let (_, incomplete) =
            read::<RcStr, RcAnnotatedComponent, _, _>(&mut resource.as_bytes(), config).unwrap();
        assert!(incomplete.is_complete(), "{incomplete:#?}");
    }

    #[test]
    fn one_some_reversed() {
        compare_two("manual/one-some-reversed-triples", "some");
    }

    #[test]
    fn one_some_property_filler_reversed() {
        compare_two("manual/one-some-property-filler-reversed", "some");
    }

    #[test]
    fn broken_ontology_annotation() {
        // Some verisons of the OWL API do not include an
        // AnnotationProperty declaration. We should make this work.
        let ont: SetOntology<_> =
            read_ok(&mut slurp_rdfont("manual/broken-ontology-annotation").as_bytes()).into();
        let ont: ComponentMappedOntology<_, RcAnnotatedComponent> = ont.into();
        assert_eq!(ont.i().ontology_annotation().count(), 1);
        assert_eq!(ont.i().declare_annotation_property().count(), 0);
    }

    #[test]
    fn non_deterministic_rdf_parse() {
        //    https://github.com/phillord/horned-owl/issues/123
        let mut vont: Vec<SetOntology<_>> = vec![];
        for _ in 0..10 {
            vont.push(read_ok(&mut slurp_rdfont("manual/oeo-snippet").as_bytes()).into());
        }

        let first = &vont[0];
        assert!(vont.iter().all(|ont| ont == first));
    }

    #[test]
    fn punning_in_ec() {
        //    https://github.com/phillord/horned-owl/issues/124
        //    https://github.com/phillord/horned-owl/issues/129

        let _ont: SetOntology<_> =
            read_ok(&mut slurp_rdfont("manual/ec_short_124_129").as_bytes()).into();
    }

    #[test]
    fn import_with_partial_parse() {
        let mut p: OntologyParser<_, Rc<AnnotatedComponent<RcStr>>, ConcreteRDFOntology<_, _>, _> =
            parser_with_build(&mut slurp_rdfont("import").as_bytes(), Default::default()).unwrap();
        p.parse_imports().unwrap();

        let rdfont = p.as_ontology();
        let so: SetOntology<_> = rdfont.into();
        let amont: RcComponentMappedOntology = so.into();
        assert_eq!(amont.i().import().count(), 1);
    }

    #[test]
    fn declaration_with_partial_parse() {
        let mut p: OntologyParser<_, Rc<AnnotatedComponent<RcStr>>, ConcreteRDFOntology<_, _>, _> =
            parser_with_build(&mut slurp_rdfont("class").as_bytes(), Default::default()).unwrap();
        let _ = p.parse_declarations();

        let rdfont = p.as_ontology();
        let so: SetOntology<_> = rdfont.into();
        let amont: RcComponentMappedOntology = so.into();
        assert_eq!(amont.i().declare_class().count(), 1);
    }

    #[test]
    fn import_property_in_bits() -> Result<(), HornedError> {
        let b = Build::new_rc();
        let p: OntologyParser<_, Rc<AnnotatedComponent<RcStr>>, ConcreteRDFOntology<_, _>, _> =
            parser_with_build(
                &mut slurp_rdfont("withimport/other-property").as_bytes(),
                ParserConfiguration::new(&b).into(),
            )?;
        let (family_other, incomplete) = p.parse()?;

        let mut p: OntologyParser<_, Rc<AnnotatedComponent<RcStr>>, ConcreteRDFOntology<_, _>, _> =
            parser_with_build(
                &mut slurp_rdfont("withimport/import-property").as_bytes(),
                ParserConfiguration::new(&b).into(),
            )?;
        p.parse_imports()?;
        p.parse_declarations()?;
        p.finish_parse(
            vec![<_ as AsRef<DeclarationMappedIndex<_, _>>>::as_ref(&family_other)].as_slice(),
        )?;

        let (_rdfont, incomplete) = p.as_ontology_and_incomplete();
        Ok(())
    }

    #[test]
    fn owl1_named_class_expressions() {
        let text = r#"@prefix : <http://example.org/owl1#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
<http://example.org/owl1> a owl:Ontology .
:A a owl:Class .
:B a owl:Class .
:i a owl:NamedIndividual .
:j a owl:NamedIndividual .
:Union a owl:Class ; owl:unionOf ( :A :B ) .
:Intersection a owl:Class ; owl:intersectionOf ( :A :B ) .
:Complement a owl:Class ; owl:complementOf :A .
:Enumeration a owl:Class ; owl:oneOf ( :i :j ) .
"#;
        let (ont, incomp): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            OntologyParser::from_bufread_with_format(
                &mut text.as_bytes(),
                Default::default(),
                oxrdfio::RdfFormat::Turtle,
            )
            .unwrap()
            .parse()
            .unwrap_or_else(|e| panic!("{e}"));
        assert!(incomp.is_complete(), "{incomp:?}");
        let ont: ComponentMappedOntology<_, _> = ont.into();
        let kinds: Vec<String> = ont
            .i()
            .equivalent_class()
            .map(|e| match &e.0[1] {
                ClassExpression::ObjectUnionOf(_) => "union",
                ClassExpression::ObjectIntersectionOf(_) => "intersection",
                ClassExpression::ObjectComplementOf(_) => "complement",
                ClassExpression::ObjectOneOf(_) => "one of",
                _ => "other",
            })
            .map(str::to_owned)
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .collect();
        assert_eq!(kinds, ["complement", "intersection", "one of", "union"]);
    }

    #[test]
    fn annotation_with_anonymous() {
        let s = slurp_rdfont("ambiguous/annotation-with-anonymous");
        let ont: ComponentMappedOntology<_, _> = read_ok(&mut s.as_bytes()).into();

        // We cannot do the usual "compare" because the anonymous
        // individuals break a direct comparision
        assert_eq!(ont.i().annotation_assertion().count(), 1);

        let _aa = ont.i().annotation_assertion().next();
    }

    #[test]
    fn anonymous_ontology_has_no_ontology_id() {
        let rdf = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:owl="http://www.w3.org/2002/07/owl#">
  <owl:Ontology/>
  <owl:Class rdf:about="http://example.com/A"/>
</rdf:RDF>"#;
        let ont: ComponentMappedOntology<_, _> = read_ok(&mut rdf.as_bytes()).into();
        assert_eq!(ont.i().ontology_id().count(), 0);
    }

    #[test]
    fn shared_restriction_bnode() {
        // https://github.com/phillord/horned-owl/issues/254
        // A class-expression blank node referenced from two separate
        // rdf:List members must be resolved for both references, not just
        // the first one to consume it. See galen_snippet.owl for
        // provenance -- extracted from the real GALEN corpus file.
        let (ont, incomplete) = read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut slurp_rdfont("manual/galen_snippet").as_bytes(),
            Default::default(),
        )
        .unwrap();

        let ont: ComponentMappedOntology<_, RcAnnotatedComponent> = ont.into();
        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().equivalent_class().count(), 1);
    }

    #[test]
    fn legacy_rdf_property_declaration() {
        // https://github.com/phillord/horned-owl/issues/255
        // Table 5 (OWL 2 Mapping to RDF Graphs S3.1.2): an OWL 1-style
        // `x rdf:type rdf:Property` triple, paired with an explicit
        // `x rdf:type owl:AnnotationProperty`, must not survive to be
        // read back as a spurious ClassAssertion(Class(rdf:Property), x).
        // See ontokbcf_snippet.owl for provenance -- extracted from the
        // real ONTOKBCF corpus file.
        let (ont, incomplete) = read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut slurp_rdfont("manual/ontokbcf_snippet").as_bytes(),
            Default::default(),
        )
        .unwrap();

        let ont: ComponentMappedOntology<_, RcAnnotatedComponent> = ont.into();
        assert_eq!(ont.i().declare_annotation_property().count(), 2);
        assert_eq!(ont.i().class_assertion().count(), 0);
    }

    #[test]
    fn table_6_rewrites() {
        // https://github.com/phillord/horned-owl/issues/255
        // Table 6 (OWL 2 Mapping to RDF Graphs S3.1.2): owl:OntologyProperty
        // is rewritten to owl:AnnotationProperty; owl:SymmetricProperty
        // (like owl:TransitiveProperty/owl:InverseFunctionalProperty)
        // additionally implies owl:ObjectProperty.
        let xml = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:owl="http://www.w3.org/2002/07/owl#"
         xmlns="http://example.org/mini#"
         xml:base="http://example.org/mini">
  <owl:Ontology rdf:about="http://example.org/mini"/>

  <rdf:Description rdf:about="http://example.org/mini#p1">
    <rdf:type rdf:resource="http://www.w3.org/2002/07/owl#OntologyProperty"/>
  </rdf:Description>

  <!-- SymmetricProperty is not itself a Table 5 trigger, and Table 5 runs
       before Table 6 per spec, so this bare rdf:Property triple is *not*
       cleaned up even though Table 6 goes on to add owl:ObjectProperty for
       the same subject -- deliberately asserted below, not a bug. -->
  <rdf:Property rdf:ID="p2">
    <rdf:type rdf:resource="http://www.w3.org/2002/07/owl#SymmetricProperty"/>
  </rdf:Property>
</rdf:RDF>"#;

        let (ont, incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            read(&mut xml.as_bytes(), Default::default()).unwrap();
        assert!(!incomplete.is_complete());
        assert_eq!(incomplete.simple.len(), 1);

        let ont: ComponentMappedOntology<_, RcAnnotatedComponent> = ont.into();
        assert_eq!(ont.i().declare_annotation_property().count(), 1);
        assert_eq!(ont.i().declare_object_property().count(), 1);
        assert_eq!(ont.i().symmetric_object_property().count(), 1);
        assert_eq!(ont.i().class_assertion().count(), 0);
    }

    #[test]
    fn legacy_antisymmetric_property_declaration() {
        // https://github.com/phillord/horned-owl/issues/256
        // owl:AntisymmetricProperty is the OWL 1.1 working-draft name for
        // what became owl:AsymmetricProperty in the OWL 2 REC. It must be
        // read as AsymmetricObjectProperty, not fall through to a spurious
        // ClassAssertion. See spo_snippet.owl for provenance -- extracted
        // from the real SPO (Multiscale Skin Physiology Ontology) corpus
        // file, where ro:has_grain is typed both AntisymmetricProperty and
        // IrreflexiveProperty.
        let (ont, incomplete) = read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut slurp_rdfont("manual/spo_snippet").as_bytes(),
            Default::default(),
        )
        .unwrap();

        let ont: ComponentMappedOntology<_, RcAnnotatedComponent> = ont.into();
        assert_eq!(ont.i().asymmetric_object_property().count(), 1);
        assert_eq!(ont.i().irreflexive_object_property().count(), 1);
        assert_eq!(ont.i().class_assertion().count(), 0);
    }

    #[test]
    fn sub_property_of_infers_kind_from_known_sibling() {
        // https://github.com/phillord/horned-owl/issues/257
        // rdfs:subPropertyOf necessarily relates two properties of the same
        // kind, so if the super-property's kind can't be determined on its
        // own (here, dc:terms:alternative is external and never declared),
        // fall back to the sub-property's known kind instead of dropping
        // the triple. See edam_bioimaging_snippet.owl for provenance --
        // extracted from the real EDAM-BIOIMAGING corpus file.
        let (ont, incomplete) = read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut slurp_rdfont("manual/edam_bioimaging_snippet").as_bytes(),
            Default::default(),
        )
        .unwrap();

        let ont: ComponentMappedOntology<_, RcAnnotatedComponent> = ont.into();
        assert_eq!(ont.i().sub_annotation_property_of().count(), 1);
    }

    #[test]
    fn orphan_entries_reported_as_incomplete() {
        // #254's fix changed object_property_expression/data_range lookups
        // from consuming (.remove()) to non-destructive, tracked via
        // `used_bnode` -- an entry in either map that is fully parseable but
        // never referenced by anything else must still be reported as
        // incomplete, not silently treated as "used" just because it was
        // resolved. One orphan per map, so a regression in either map's
        // filtering shows up on its own. An orphan class expression adds no
        // axiom, so is not reported (W3C WebOnt-I5.26-001).
        let xml = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
         xmlns:owl="http://www.w3.org/2002/07/owl#">
    <owl:Ontology rdf:about="http://www.example.com/iri"/>
    <owl:ObjectProperty rdf:about="http://www.example.com/iri#p"/>
    <owl:ObjectProperty rdf:about="http://www.example.com/iri#q"/>
    <owl:Class rdf:about="http://www.example.com/iri#B"/>

    <!-- orphan ClassExpression -->
    <rdf:Description rdf:nodeID="OrphanCE">
        <rdf:type rdf:resource="http://www.w3.org/2002/07/owl#Restriction"/>
        <owl:onProperty rdf:resource="http://www.example.com/iri#p"/>
        <owl:someValuesFrom rdf:resource="http://www.example.com/iri#B"/>
    </rdf:Description>

    <!-- orphan ObjectPropertyExpression -->
    <rdf:Description rdf:nodeID="OrphanOPE">
        <owl:inverseOf rdf:resource="http://www.example.com/iri#q"/>
    </rdf:Description>

    <!-- orphan DataRange -->
    <rdf:Description rdf:nodeID="OrphanDRList">
        <rdf:first rdf:resource="http://www.w3.org/2001/XMLSchema#integer"/>
        <rdf:rest rdf:resource="http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"/>
    </rdf:Description>
    <rdf:Description rdf:nodeID="OrphanDR">
        <rdf:type rdf:resource="http://www.w3.org/2000/01/rdf-schema#Datatype"/>
        <owl:unionOf rdf:nodeID="OrphanDRList"/>
    </rdf:Description>
</rdf:RDF>"#;

        let (_ont, incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            read(&mut xml.as_bytes(), Default::default()).unwrap();

        assert!(!incomplete.is_complete());
        assert!(incomplete.class_expression.is_empty());
        assert_eq!(incomplete.object_property_expression.len(), 1);
        assert_eq!(incomplete.data_range.len(), 1);
    }

    // W3C WebOnt-I5.5-005 (conclusion): a class expression nothing refers to
    // adds no axiom, and is not an incomplete parse.
    #[test]
    fn unreferenced_class_expression_is_complete() {
        let xml = r#"<rdf:RDF
    xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
    xmlns:owl="http://www.w3.org/2002/07/owl#"
    xml:base="http://example.com/c" >
   <owl:Class>
     <owl:unionOf>
       <rdf:List>
         <rdf:first><owl:Class rdf:about="http://example.com/p#a"/></rdf:first>
         <rdf:rest rdf:resource="http://www.w3.org/1999/02/22-rdf-syntax-ns#nil"/>
       </rdf:List>
     </owl:unionOf>
   </owl:Class>
</rdf:RDF>"#;
        let (_ont, incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            read(&mut xml.as_bytes(), Default::default()).unwrap();
        assert!(incomplete.is_complete());
    }

    #[test]
    fn error_on_some_broken() {
        // Check error handling on (some a c) where a is an annotation property
        let err = read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut slurp_rdfont("manual/some-broken").as_bytes(),
            Default::default(),
        )
        .unwrap_err();

        assert!(matches! {err, HornedError::ValidityError(_,_)})
    }

    /// A property chain member that is not a property leaves the chain
    /// unparsed rather than panicking.
    #[test]
    fn property_chain_with_non_property_is_incomplete() {
        for member in ["\"x\"", "[]", "[ a owl:Class ]"] {
            let ttl = format!(
                r#"@prefix : <http://example.org/c#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
<http://example.org/c> a owl:Ontology .
:p a owl:ObjectProperty .
:q a owl:ObjectProperty .
:p owl:propertyChainAxiom ( :q {member} ) .
"#
            );
            for lax in [false, true] {
                let (ont, incomplete) = read_ttl_incomplete(&ttl, lax).unwrap();
                let ont: SetOntology<RcStr> = ont.into();

                assert!(
                    !ont.iter()
                        .any(|c| matches!(c.component, Component::SubObjectPropertyOf(_))),
                    "{member} lax={lax}"
                );
                assert_eq!(incomplete.bnode_seq.len(), 1, "{member} lax={lax}");
                assert!(
                    incomplete
                        .simple
                        .iter()
                        .any(|t| t.triple()[1] == Term::OWL(VOWL::PropertyChainAxiom)),
                    "{member} lax={lax}"
                );
            }
        }
    }

    #[test]
    fn error_not_panic_on_malformed_rdf_xml() {
        // Issue #205: malformed RDF/XML (here, an invalid duplicate XML
        // attribute -- oxrdfio's underlying `quick-xml` parser rejects
        // this) used to panic via an unchecked `unwrap()` on the
        // underlying oxrdfio parser's error. It should be a recoverable
        // `HornedError` instead, regardless of what produced the
        // malformed input.
        let xml = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
     xmlns:owl="http://www.w3.org/2002/07/owl#">
    <owl:Ontology rdf:about="http://www.example.com/iri"
                  owl:versionInfo="first" owl:versionInfo="second"/>
</rdf:RDF>"#;

        let err =
            read::<RcStr, RcAnnotatedComponent, _, _>(&mut xml.as_bytes(), Default::default())
                .unwrap_err();

        assert!(matches! {err, HornedError::ParserError(_,_)})
    }

    #[test]
    fn test_lax_accepts_invalid_iri() {
        let xml = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">
    <owl:Ontology rdf:about="http://www.example.com/iri"/>
    <owl:Class rdf:about="http://www.example.com/iri#A "/>
</rdf:RDF>
"#;
        let strict: Result<ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _> =
            read::<RcStr, RcAnnotatedComponent, _, _>(&mut xml.as_bytes(), Default::default())
                .map(|(o, _)| o);
        assert!(strict.is_err());

        let mut config: RDFParserConfiguration<RcStr> = Default::default();
        config.common.lax = true;
        let (o, _) =
            read::<RcStr, RcAnnotatedComponent, _, _>(&mut xml.as_bytes(), config).unwrap();
        let n = o
            .i()
            .iter()
            .filter(|c| matches!(c.component, crate::model::Component::DeclareClass(_)))
            .count();
        assert_eq!(n, 1);
    }

    fn read_ttl_incomplete(
        ont: &str,
        lax: bool,
    ) -> Result<
        (
            ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>,
            IncompleteParse<RcStr>,
        ),
        HornedError,
    > {
        let b = Build::new_rc();
        let mut common = crate::io::ParserConfiguration::new(&b);
        common.lax = lax;
        let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> = common.into();
        config.format = Some(oxrdfio::RdfFormat::Turtle);
        read(&mut ont.as_bytes(), config)
    }

    fn read_ttl(
        ont: &str,
        lax: bool,
    ) -> Result<ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, HornedError> {
        read_ttl_incomplete(ont, lax).map(|(ont, _)| ont)
    }

    /// bubo cannot express these: OWL 2 requires at least two members.
    #[rstest]
    #[case(
        "owl:AllDifferent",
        "owl:members",
        ":a",
        ComponentKind::DifferentIndividuals
    )]
    #[case(
        "owl:AllDifferent",
        "owl:distinctMembers",
        ":a",
        ComponentKind::DifferentIndividuals
    )]
    #[case(
        "owl:AllDisjointProperties",
        "owl:members",
        ":p",
        ComponentKind::DisjointObjectProperties
    )]
    #[case(
        "owl:AllDisjointProperties",
        "owl:members",
        ":d",
        ComponentKind::DisjointDataProperties
    )]
    fn single_member_nary_is_read_only_when_lax(
        #[case] ty: &str,
        #[case] members: &str,
        #[case] member: &str,
        #[case] kind: ComponentKind,
    ) {
        let doc = format!(
            "@prefix : <http://www.example.com/iri#> .
             @prefix owl: <http://www.w3.org/2002/07/owl#> .
             @prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
             <http://www.example.com/iri> a owl:Ontology .
             :a a owl:NamedIndividual .
             :p a owl:ObjectProperty .
             :d a owl:DatatypeProperty .
             [] a {ty} ; {members} ( {member} ) ; rdfs:comment \"annotated\" ."
        );

        let (ont, incomplete) = read_ttl_incomplete(&doc, false).unwrap();
        assert!(annotations_on(&ont, kind).is_empty());
        assert_eq!(incomplete.bnode.len(), 1);
        assert_eq!(incomplete.bnode_seq.len(), 1);

        let (ont, incomplete) = read_ttl_incomplete(&doc, true).unwrap();
        assert_eq!(comment_count(&annotations_on(&ont, kind)), vec![1]);
        assert!(incomplete.is_complete());
    }

    const PUN_HEAD: &str = r#"@prefix : <http://example.org/pun#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .

<http://example.org/pun> a owl:Ontology .
:A a owl:Class .
:B a owl:Class .
"#;

    const PUN_PROPERTY: &str = ":p a owl:ObjectProperty .\n";

    const PUN_CLASS: &str = ":p a owl:Class ;\n    owl:equivalentClass [ a owl:Class ; owl:intersectionOf ( :A :B ) ] .\n";

    /// https://github.com/phillord/horned-owl/issues/341
    ///
    /// A class that is also an object property is legal punning, and an
    /// RDF graph is a set, so the result cannot depend on triple order.
    #[test]
    fn equivalent_class_of_punned_class_and_property_is_order_independent() {
        for lax in [false, true] {
            for body in [format!("{PUN_PROPERTY}{PUN_CLASS}"), format!("{PUN_CLASS}{PUN_PROPERTY}")]
            {
                let ont: RcComponentMappedOntology =
                    read_ttl(&format!("{PUN_HEAD}{body}"), lax).unwrap().into();
                assert_eq!(ont.i().equivalent_class().count(), 1, "{body}");
                assert_eq!(ont.i().declare_object_property().count(), 1, "{body}");
            }
        }
    }

    const ASSERT_HEAD: &str = r#"@prefix : <http://example.org/pun#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .

<http://example.org/pun> a owl:Ontology .
:a a owl:NamedIndividual .
:b a owl:NamedIndividual .
"#;

    /// An assertion on a property that is also a class is read whatever
    /// order the declarations of the property come in.
    #[test]
    fn assertion_on_punned_class_and_property_is_order_independent() {
        for (property, assertion) in
            [("owl:DatatypeProperty", ":a :p \"x\" ."), ("owl:ObjectProperty", ":a :p :b .")]
        {
            for body in [
                format!(":p a {property} .\n:p a owl:Class .\n{assertion}\n"),
                format!(":p a owl:Class .\n:p a {property} .\n{assertion}\n"),
            ] {
                let (ont, incomplete) =
                    read_ttl_incomplete(&format!("{ASSERT_HEAD}{body}"), false).unwrap();
                assert!(incomplete.is_complete(), "{body}");
                let ont: RcComponentMappedOntology = ont.into();
                assert_eq!(
                    ont.i().data_property_assertion().count()
                        + ont.i().object_property_assertion().count(),
                    1,
                    "{body}"
                );
            }
        }
    }

    const PROP_HEAD: &str = r#"@prefix : <http://example.org/pun#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .

<http://example.org/pun> a owl:Ontology .
:A a owl:Class .
:C a owl:Class .
:q a owl:ObjectProperty .
"#;

    /// A property that is also a class is read as a property wherever a
    /// property is expected, whatever order its declarations come in.
    #[test]
    fn property_use_of_punned_class_and_property_is_order_independent() {
        for use_of_p in [
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; owl:someValuesFrom :A ] .",
            ":p rdfs:subPropertyOf :q .",
            ":q rdfs:subPropertyOf :p .",
        ] {
            for declarations in [
                ":p a owl:ObjectProperty .\n:p a owl:Class .\n",
                ":p a owl:Class .\n:p a owl:ObjectProperty .\n",
            ] {
                let text = format!("{PROP_HEAD}{declarations}{use_of_p}\n");
                let (ont, incomplete) = read_ttl_incomplete(&text, false).unwrap();
                assert!(incomplete.is_complete(), "{text}");
                let ont: RcComponentMappedOntology = ont.into();
                assert_eq!(
                    ont.i().sub_class_of().count() + ont.i().sub_object_property_of().count(),
                    1,
                    "{text}"
                );
            }
        }
    }

    /// An annotation property that is also a class still annotates,
    /// whatever order its declarations come in.
    #[test]
    fn annotation_with_punned_class_and_annotation_property() {
        for declarations in [
            ":p a owl:AnnotationProperty .\n:p a owl:Class .\n",
            ":p a owl:Class .\n:p a owl:AnnotationProperty .\n",
        ] {
            let text = format!("{ASSERT_HEAD}{declarations}:a :p \"x\" .\n");
            let (ont, incomplete) = read_ttl_incomplete(&text, false).unwrap();
            assert!(incomplete.is_complete(), "{text}");
            let ont: RcComponentMappedOntology = ont.into();
            assert_eq!(ont.i().annotation_assertion().count(), 1, "{text}");
        }
    }

    /// https://github.com/phillord/horned-owl/issues/339
    /// https://github.com/phillord/horned-owl/issues/324
    ///
    /// An undeclared subject of owl:equivalentClass is an error, but
    /// lax mode takes it to be a class as it does for rdfs:subClassOf.
    #[test]
    fn equivalent_class_of_undeclared_subject() {
        for equivalent in [
            ":X owl:equivalentClass [ a owl:Class ; owl:intersectionOf ( :A :B ) ] .",
            ":X owl:equivalentClass :A .",
            ":X owl:equivalentClass :Y .",
        ] {
            let text = format!("{PUN_HEAD}{equivalent}\n");

            assert!(read_ttl(&text, false).is_err(), "{text}");

            let ont: RcComponentMappedOntology = read_ttl(&text, true).unwrap().into();
            assert_eq!(ont.i().equivalent_class().count(), 1, "{text}");
        }
    }

    #[test]
    fn equivalent_class_of_undeclared_subject_and_declared_datatype() {
        let text = format!(
            "{PUN_HEAD}:D a <http://www.w3.org/2000/01/rdf-schema#Datatype> .\n\
             :X owl:equivalentClass :D .\n"
        );

        let ont: RcComponentMappedOntology = read_ttl(&text, true).unwrap().into();
        assert_eq!(ont.i().datatype_definition().count(), 1, "{text}");
        assert_eq!(ont.i().equivalent_class().count(), 0, "{text}");
    }

    /// A literal-valued assertion on an annotation property that is
    /// also an object property is an annotation assertion.
    #[test]
    fn annotation_with_punned_object_and_annotation_property() {
        for declarations in [
            ":p a owl:AnnotationProperty .\n:p a owl:ObjectProperty .\n",
            ":p a owl:ObjectProperty .\n:p a owl:AnnotationProperty .\n",
        ] {
            let text = format!("{ASSERT_HEAD}{declarations}:a :p \"x\" .\n");
            let (ont, _) = read_ttl_incomplete(&text, false).unwrap();
            let ont: RcComponentMappedOntology = ont.into();
            assert_eq!(ont.i().annotation_assertion().count(), 1, "{text}");
        }
    }

    fn read_from_format<R: BufRead>(bufread: &mut R, format: oxrdfio::RdfFormat) {
        let (ont, incomp): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            OntologyParser::from_bufread_with_format(bufread, Default::default(), format)
                .unwrap()
                .parse()
                .unwrap();

        dbg!(ont, incomp);
    }

    #[test]
    fn imports_only_of_the_ontology() {
        let ont = r#"@prefix : <http://www.example.com/iri#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .

<http://www.example.com/iri> a owl:Ontology ;
    owl:imports <http://www.example.com/other> .

:p a owl:DatatypeProperty ;
    owl:imports xsd:string .
"#;
        let (ont, _): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            OntologyParser::from_bufread_with_format(
                &mut ont.as_bytes(),
                Default::default(),
                oxrdfio::RdfFormat::Turtle,
            )
            .unwrap()
            .parse()
            .unwrap();
        let imports: Vec<String> = ont
            .i()
            .iter()
            .filter_map(|c| match &c.component {
                Component::Import(Import(iri)) => Some(iri.to_string()),
                _ => None,
            })
            .collect();
        assert_eq!(imports, vec!["http://www.example.com/other".to_string()]);
    }

    #[test]
    fn test_ttl() {
        let ont = r#"@prefix : <http://www.example.com/iri#> .
@prefix o: <http://www.example.com/iri#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix xml: <http://www.w3.org/XML/1998/namespace> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
@base <http://www.example.com/iri> .

<http://www.example.com/iri> rdf:type owl:Ontology ;
                              owl:versionIRI <http://www.example.com/viri> .

#################################################################
#    Classes
#################################################################

###  http://www.example.com/iri#C
o:C rdf:type owl:Class .
"#;

        read_from_format(&mut ont.as_bytes(), oxrdfio::RdfFormat::Turtle);
    }

    #[test]
    fn test_jsonld() {
        let ont = r#"[
  {
    "@id": "http://www.example.com/iri",
    "@type": [
      "http://www.w3.org/2002/07/owl#Ontology"
    ],
    "http://www.w3.org/2002/07/owl#versionIRI": [
      {
        "@id": "http://www.example.com/viri"
      }
    ]
  },
  {
    "@id": "http://www.example.com/iri#C",
    "@type": [
      "http://www.w3.org/2002/07/owl#Class"
    ]
  },
  {
    "@id": "http://www.example.com/viri"
  },
  {
    "@id": "http://www.w3.org/2002/07/owl#Class"
  },
  {
    "@id": "http://www.w3.org/2002/07/owl#Ontology"
  }
]"#;
        read_from_format(
            &mut ont.as_bytes(),
            oxrdfio::RdfFormat::JsonLd {
                profile: oxrdfio::JsonLdProfileSet::empty(),
            },
        );
    }

    // #[test]
    // fn import_property() {
    //     compare("import-property")
    // }

    // #[test]
    // fn family_import() -> Result<(),HornedError>{
    //     let b = Build::new();
    //     let p = parser_with_build(&mut slurp_rdfont("family-other").as_bytes(), &b);
    //     let (family_other, incomplete) = p.parse()?;

    //     let mut p = parser_with_build(&mut slurp_rdfont("family").as_bytes(), &b);
    //     p.parse_imports()?;
    //     p.parse_declarations()?;
    //     p.finish_parse(vec![&family_other])?;

    //     let (_rdfont, incomplete) = p.as_ontology_and_incomplete()?;

    //     Ok(())
    // }

    // #[test]
    // fn family() {
    //     compare("family");
    // }

    #[test]
    fn rdfs_class_does_not_produce_class_assertion() {
        // rdfs:Class is the RDFS metaclass, not a valid OWL class expression.
        // A triple <X> rdf:type rdfs:Class should NOT become a ClassAssertion
        // (ClassAssertion(Class(rdfs:Class), X) is meaningless in OWL DL).
        // The triple should be left in the incomplete parse instead.
        let xml = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
         xmlns:owl="http://www.w3.org/2002/07/owl#">
    <owl:Ontology rdf:about="http://www.example.com/iri"/>
    <rdfs:Class rdf:about="http://www.example.com/iri#C"/>
</rdf:RDF>"#;

        let (ont, incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
            read(&mut xml.as_bytes(), Default::default()).unwrap();

        let ont: SetOntology<_> = ont.into();
        let class_assertions: Vec<_> = ont
            .iter()
            .filter(|ac| matches!(ac.component, Component::ClassAssertion(_)))
            .collect();
        assert!(
            class_assertions.is_empty(),
            "rdfs:Class should not produce ClassAssertion axioms, got: {class_assertions:?}"
        );
        assert!(
            !incomplete.is_complete(),
            "rdfs:Class triple should remain in the incomplete parse"
        );
    }

    #[test]
    fn anonymous_individual_typed_builtin_class() {
        for (cls, kind) in [("Nothing", "Nothing"), ("Thing", "Thing")] {
            let xml = format!(
                r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:owl="http://www.w3.org/2002/07/owl#">
    <owl:Ontology/>
    <owl:{cls}/>
</rdf:RDF>"#
            );
            let (ont, _incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
                read(&mut xml.as_bytes(), Default::default()).unwrap();
            let ont: SetOntology<_> = ont.into();
            let found = ont.iter().any(|ac| match &ac.component {
                Component::ClassAssertion(ClassAssertion {
                    ce: ClassExpression::Class(c),
                    i: Individual::Anonymous(_),
                }) => c.0.as_ref().ends_with(&format!("owl#{kind}")),
                _ => false,
            });
            assert!(found, "no anonymous ClassAssertion for owl:{cls}");
        }
    }

    fn read_ttl_set(ttl: &str, lax: bool) -> (SetOntology<RcStr>, bool) {
        let (ont, incomplete) = read_ttl_incomplete(ttl, lax).unwrap();
        (ont.into(), incomplete.is_complete())
    }

    const UNDECLARED_PROPERTIES: &str = r#"@prefix : <http://example.org/p#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
<http://example.org/p> a owl:Ontology .
:A a owl:Class .
:B a owl:Class .
:a a owl:NamedIndividual .
:b a owl:NamedIndividual .
:a :note "A note." ;
   :seeAlso :b ;
   :rel :b ;
   :size "3"^^xsd:integer ;
   :declared :b .
:rel owl:inverseOf :relBy .
:size rdfs:range xsd:integer .
:declared a owl:AnnotationProperty .
"#;

    #[test]
    fn lax_reads_undeclared_properties_by_usage() {
        let (ont, _) = read_ttl_set(UNDECLARED_PROPERTIES, true);
        let annotated: Vec<_> = ont
            .iter()
            .filter_map(|ac| match &ac.component {
                Component::AnnotationAssertion(a) => Some(a.ann.ap.0.to_string()),
                _ => None,
            })
            .collect();
        for p in ["note", "seeAlso", "declared"] {
            let p = format!("http://example.org/p#{p}");
            assert!(annotated.contains(&p), "{p} should be an annotation");
        }
        assert!(ont.iter().any(|ac| matches!(
            &ac.component,
            Component::ObjectPropertyAssertion(a) if matches!(
                &a.ope, ObjectPropertyExpression::ObjectProperty(p) if p.0.as_ref() == "http://example.org/p#rel")
        )));
        assert!(ont.iter().any(|ac| matches!(
            &ac.component,
            Component::DataPropertyAssertion(a) if a.dp.0.as_ref() == "http://example.org/p#size"
        )));
        assert!(!annotated.contains(&"http://example.org/p#rel".to_string()));
    }

    // Hand-written from here: the OWL API declares a property when it
    // writes it.
    fn read_undeclared(body: &str, lax: bool) -> (Vec<Component<RcStr>>, bool) {
        let ttl = format!(
            r#"@prefix : <http://example.org/u#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
<http://example.org/u> a owl:Ontology .
:C a owl:Class .
:D a owl:Class .
:T a rdfs:Datatype .
{body}"#
        );
        let (ont, complete) = read_ttl_set(&ttl, lax);
        (
            ont.iter().map(|ac| ac.component.clone()).collect(),
            complete,
        )
    }

    fn property_axiom_kinds(components: &[Component<RcStr>]) -> Vec<ComponentKind> {
        let mut kinds: Vec<_> = components
            .iter()
            .map(|c| c.kind())
            .filter(|k| {
                !matches!(
                    k,
                    ComponentKind::OntologyID
                        | ComponentKind::DocIRI
                        | ComponentKind::DeclareClass
                        | ComponentKind::DeclareDatatype
                        | ComponentKind::SubClassOf
                )
            })
            .collect();
        kinds.sort();
        kinds
    }

    #[rstest]
    fn lax_reads_data_restriction_on_undeclared_property(
        #[values(
            "owl:someValuesFrom xsd:string",
            "owl:someValuesFrom rdfs:Literal",
            "owl:someValuesFrom :T",
            "owl:someValuesFrom [ a rdfs:Datatype ; owl:oneOf (\"x\") ]",
            "owl:allValuesFrom xsd:string",
            "owl:hasValue \"x\"",
            "owl:onDataRange xsd:string ;
             owl:minQualifiedCardinality \"1\"^^xsd:nonNegativeInteger"
        )]
        filler: &str,
    ) {
        let (components, complete) = read_undeclared(
            &format!(
                ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; {filler} ] .
                 :D rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
                   owl:maxCardinality \"1\"^^xsd:nonNegativeInteger ] .
                 :p a owl:FunctionalProperty ; rdfs:domain :C .
                 :q rdfs:subPropertyOf :p .
                 :a :p \"x\" ."
            ),
            true,
        );
        assert!(complete, "{components:?}");
        let mut expected = [
            ComponentKind::SubDataPropertyOf,
            ComponentKind::FunctionalDataProperty,
            ComponentKind::DataPropertyDomain,
            ComponentKind::DataPropertyAssertion,
        ];
        expected.sort();
        assert_eq!(
            property_axiom_kinds(&components),
            expected,
            "{components:?}"
        );
        let data_restrictions = components
            .iter()
            .filter(|c| {
                matches!(
                    c,
                    Component::SubClassOf(SubClassOf {
                        sup: ClassExpression::DataSomeValuesFrom { .. }
                            | ClassExpression::DataAllValuesFrom { .. }
                            | ClassExpression::DataHasValue { .. }
                            | ClassExpression::DataMinCardinality { .. }
                            | ClassExpression::DataMaxCardinality { .. },
                        ..
                    })
                )
            })
            .count();
        assert_eq!(data_restrictions, 2, "{components:?}");
    }

    // As the OWL API reads these.
    #[rstest]
    fn lax_reads_functional_property_by_range(
        #[values(
            ("xsd:string", ComponentKind::FunctionalDataProperty),
            ("[ a rdfs:Datatype ; owl:oneOf (\"x\") ]", ComponentKind::FunctionalDataProperty),
            (":C", ComponentKind::FunctionalObjectProperty)
        )]
        case: (&str, ComponentKind),
    ) {
        let (range, kind) = case;
        let (components, complete) = read_undeclared(
            &format!(":p a owl:FunctionalProperty ; rdfs:range {range} ."),
            true,
        );
        assert!(complete, "{components:?}");
        assert!(
            components.iter().any(|c| c.kind() == kind),
            "{components:?}"
        );
    }

    // An undeclared range is taken to be a class, as the OWL API does.
    #[rstest]
    fn lax_reads_functional_property_by_undeclared_range(
        #[values(":p rdfs:range :U .", ":p rdfs:subPropertyOf :q . :q rdfs:range :U .")]
        usage: &str,
    ) {
        let ttl = format!(":p a owl:FunctionalProperty . {usage}");
        let (components, complete) = read_undeclared(&ttl, true);
        assert!(complete, "{components:?}");
        assert!(
            components
                .iter()
                .any(|c| c.kind() == ComponentKind::FunctionalObjectProperty),
            "{components:?}"
        );
    }

    #[rstest]
    fn functional_property_by_range_that_is_not_evidence_is_unparsed(
        #[values(
            ("<http://www.w3.org/1999/02/22-rdf-syntax-ns#HTML>", true),
            ("<http://www.w3.org/1999/02/22-rdf-syntax-ns#JSON>", true),
            ("<http://www.w3.org/1999/02/22-rdf-syntax-ns#langString>", true),
            ("<http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral>", true),
            ("owl:real", true),
            (":i . :i a owl:NamedIndividual", true),
            (":U", false)
        )]
        case: (&str, bool),
    ) {
        let (range, lax) = case;
        let ttl = format!(":p a owl:FunctionalProperty ; rdfs:range {range} .");
        let (components, complete) = read_undeclared(&ttl, lax);
        assert!(!complete);
        assert!(
            !components.iter().any(|c| matches!(
                c,
                Component::FunctionalObjectProperty(_) | Component::FunctionalDataProperty(_)
            )),
            "{components:?}"
        );
    }

    #[rstest]
    fn functional_property_without_kind_evidence_is_unparsed(
        #[values(
            "",
            ":p a <http://www.w3.org/1999/02/22-rdf-syntax-ns#Property> .",
            ":p rdfs:domain :C .",
            ":a :p \"x\" .",
            ":a :p :b .",
            ":p rdfs:subPropertyOf :q .",
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:maxCardinality \"1\"^^xsd:nonNegativeInteger ] .",
            "[ a owl:NegativePropertyAssertion ; owl:sourceIndividual :a ;
               owl:assertionProperty :p ; owl:targetValue \"x\" ] .",
            ":q a owl:DatatypeProperty . :p owl:equivalentProperty :q ."
        )]
        usage: &str,
        #[values(false, true)] lax: bool,
    ) {
        let ttl = format!(":p a owl:FunctionalProperty . {usage}");
        let (components, complete) = read_undeclared(&ttl, lax);
        assert!(!complete);
        assert!(
            !components.iter().any(|c| matches!(
                c,
                Component::FunctionalObjectProperty(_) | Component::FunctionalDataProperty(_)
            )),
            "{components:?}"
        );
    }

    #[rstest]
    fn lax_reads_functional_property_by_other_evidence(
        #[values(
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:someValuesFrom :D ] .",
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:allValuesFrom [ a owl:Class ; owl:unionOf (:C :D) ] ] .",
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; owl:hasValue :a ] .",
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:hasSelf true ] .",
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; owl:onClass :D ;
               owl:maxQualifiedCardinality \"1\"^^xsd:nonNegativeInteger ] .",
            ":C rdfs:subClassOf [ a owl:Restriction ;
               owl:onProperty [ owl:inverseOf :p ] ; owl:someValuesFrom :D ] .",
            ":p rdfs:range [ a owl:Class ; owl:unionOf (:C :D) ] .",
            ":p rdfs:range owl:Thing .",
            ":p owl:inverseOf :q .",
            ":q owl:propertyChainAxiom (:p :r) .",
            "[ a owl:NegativePropertyAssertion ; owl:sourceIndividual :a ;
               owl:assertionProperty :p ; owl:targetIndividual :b ] .",
            ":q a owl:ObjectProperty . :p rdfs:subPropertyOf :q .",
            ":q a owl:ObjectProperty . :p owl:equivalentProperty :q .",
            ":q a owl:ObjectProperty . :q owl:propertyDisjointWith :p ."
        )]
        usage: &str,
    ) {
        let ttl = format!(":p a owl:FunctionalProperty . {usage}");
        let (components, _) = read_undeclared(&ttl, true);
        assert!(
            components
                .iter()
                .any(|c| c.kind() == ComponentKind::FunctionalObjectProperty),
            "{components:?}"
        );
    }

    #[rstest]
    fn lax_reads_undeclared_property_pair_by_evidence(
        #[values(
            (":p owl:inverseOf :r . :q owl:inverseOf :s .", false),
            (":p rdfs:range :C . :q rdfs:range :C .", false),
            (":p rdfs:range xsd:integer . :q rdfs:range xsd:string .", true),
            (":p rdfs:range :T . :q rdfs:range rdfs:Literal .", true)
        )]
        evidence: (&str, bool),
        #[values("owl:equivalentProperty", "owl:propertyDisjointWith")] predicate: &str,
    ) {
        let (evidence, data) = evidence;
        let (components, _) = read_undeclared(&format!(":p {predicate} :q . {evidence}"), true);
        let expected = match (predicate, data) {
            ("owl:equivalentProperty", false) => ComponentKind::EquivalentObjectProperties,
            ("owl:equivalentProperty", true) => ComponentKind::EquivalentDataProperties,
            (_, false) => ComponentKind::DisjointObjectProperties,
            (_, true) => ComponentKind::DisjointDataProperties,
        };
        assert!(
            components.iter().any(|c| c.kind() == expected),
            "{components:?}"
        );
    }

    #[rstest]
    fn undeclared_property_pair_without_one_kind_is_unparsed(
        #[values(
            "",
            ":p rdfs:domain :C .",
            ":p owl:inverseOf :r .",
            ":q rdfs:range xsd:string .",
            ":p owl:inverseOf :r . :q rdfs:range xsd:string ."
        )]
        evidence: &str,
        #[values("owl:equivalentProperty", "owl:propertyDisjointWith")] predicate: &str,
    ) {
        let (components, complete) =
            read_undeclared(&format!(":p {predicate} :q . {evidence}"), true);
        assert!(!complete);
        assert!(
            !components.iter().any(|c| matches!(
                c,
                Component::EquivalentObjectProperties(_)
                    | Component::EquivalentDataProperties(_)
                    | Component::DisjointObjectProperties(_)
                    | Component::DisjointDataProperties(_)
            )),
            "{components:?}"
        );
    }

    // Each restriction follows its own filler, as in the OWL API.
    #[test]
    fn lax_reads_restrictions_of_both_kinds_by_filler() {
        let (components, complete) = read_undeclared(
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:someValuesFrom xsd:string ] .
             :D rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:someValuesFrom [ a owl:Class ; owl:unionOf (:C :D) ] ] .",
            true,
        );
        assert!(complete, "{components:?}");
        for data in [true, false] {
            assert!(
                components.iter().any(|c| matches!(
                    c,
                    Component::SubClassOf(SubClassOf { sup, .. }) if match sup {
                        ClassExpression::DataSomeValuesFrom { .. } => data,
                        ClassExpression::ObjectSomeValuesFrom { .. } => !data,
                        _ => false,
                    }
                )),
                "{components:?}"
            );
        }
    }

    #[test]
    fn strict_ignores_data_restriction_on_undeclared_property() {
        let (components, complete) = read_undeclared(
            ":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ;
               owl:someValuesFrom xsd:string ] .",
            false,
        );
        assert!(!complete);
        assert!(
            property_axiom_kinds(&components).is_empty(),
            "{components:?}"
        );
    }

    #[test]
    fn strict_leaves_undeclared_properties_unread() {
        let (ont, complete) = read_ttl_set(UNDECLARED_PROPERTIES, false);
        assert!(!complete);
        assert!(!ont.iter().any(|ac| matches!(
            &ac.component,
            Component::ObjectPropertyAssertion(_) | Component::DataPropertyAssertion(_)
        )));
    }

    #[test]
    fn extra_type_on_axiom_node() {
        let ttl = r#"@prefix : <http://example.org/axiom#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
<http://example.org/axiom> a owl:Ontology .
:A a owl:Class .
:B a owl:Class .
:Reviewed a owl:Class .
:A rdfs:subClassOf :B .
[ a owl:Axiom , :Reviewed ;
  owl:annotatedSource :A ;
  owl:annotatedProperty rdfs:subClassOf ;
  owl:annotatedTarget :B ;
  rdfs:comment "checked" ] .
"#;
        for lax in [false, true] {
            let b = Build::new_rc();
            let mut common = crate::io::ParserConfiguration::new(&b);
            common.lax = lax;
            let mut config: RDFParserConfiguration<RcStr, &Build<RcStr>> = common.into();
            config.format = Some(oxrdfio::RdfFormat::Turtle);
            let (ont, incomplete): (ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>, _) =
                read(&mut ttl.as_bytes(), config).unwrap();
            assert!(incomplete.is_complete());
            let ont: SetOntology<_> = ont.into();
            assert!(ont.iter().any(|ac| {
                matches!(ac.component, Component::SubClassOf(_)) && ac.ann.len() == 1
            }));
            // The extra type is a class assertion on the anonymous node.
            assert!(ont.iter().any(|ac| match &ac.component {
                Component::ClassAssertion(ClassAssertion {
                    ce: ClassExpression::Class(c),
                    i: Individual::Anonymous(_),
                }) => c.0.as_ref().ends_with("#Reviewed"),
                _ => false,
            }));
        }
    }

    // The OWL API cannot write an extra rdf:type on an owl:Axiom node, so
    // the Turtle is hand-written and the OWL/XML is the OWL API's lax
    // reading of it (see src/ont/bubo/manual/axiom-extra-type.clj). Its
    // strict mode does not annotate the SubClassOf, so is no oracle.
    #[rstest]
    fn axiom_extra_type_matches_xml(#[values(false, true)] lax: bool) {
        let dir_path_buf = PathBuf::from(file!());
        let dir = dir_path_buf.parent().unwrap().to_string_lossy();
        let ttl = slurp::read_all_to_string(format!(
            "{dir}/../../ont/owl-ttl/manual/axiom-extra-type.ttl"
        ))
        .unwrap();
        let xml = slurp::read_all_to_string(format!(
            "{dir}/../../ont/owl-xml/manual/axiom-extra-type.owx"
        ))
        .unwrap();

        let (ont, incomplete) = read_ttl_incomplete(&ttl, lax).unwrap();
        assert!(incomplete.is_complete());
        let rdfont: SetOntology<_> = ont.into();
        let xmlont: SetOntology<_> = crate::io::owx::reader::test::read_ok(&mut xml.as_bytes())
            .0
            .into();

        assert_eq!(
            normalize(rdfont.into_iter().collect()),
            normalize(xmlont.into_iter().collect())
        );
    }

    // owl:bottomObjectProperty and owl:bottomDataProperty are built in, so
    // need no declaration.
    #[rstest]
    fn bottom_property_restriction_is_complete(
        #[values(false, true)] lax: bool,
        #[values(
            ("owl:bottomObjectProperty", "owl:Thing"),
            ("owl:bottomDataProperty", "rdfs:Literal")
        )]
        case: (&str, &str),
    ) {
        let (prop, filler) = case;
        let ttl = format!(
            r#"@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
<http://example.org/o> a owl:Ontology .
<http://example.org/A> a owl:Class ;
  owl:equivalentClass [ a owl:Restriction ;
    owl:onProperty {prop} ; owl:someValuesFrom {filler} ] .
"#
        );
        let (ont, incomplete) = read_ttl_incomplete(&ttl, lax).unwrap();
        assert!(incomplete.is_complete(), "{prop}: {incomplete:?}");
        let ont: SetOntology<_> = ont.into();
        assert!(
            ont.iter()
                .any(|ac| matches!(ac.component, Component::EquivalentClasses(_)))
        );
    }

    // Hand-written: the OWL API declares the class when it writes this.
    #[rstest]
    fn type_on_ontology_iri(#[values(false, true)] lax: bool) {
        let ttl = r#"@prefix : <http://example.org/v#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
<http://example.org/o> a owl:Ontology , :Vocabulary , owl:Thing ;
  rdfs:comment "about the ontology" .
[ a owl:Axiom ;
  owl:annotatedSource <http://example.org/o> ;
  owl:annotatedProperty rdf:type ;
  owl:annotatedTarget :Vocabulary ;
  rdfs:comment "about the type" ] .
"#;
        let (ont, incomplete) = read_ttl_incomplete(ttl, lax).unwrap();
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let ont: SetOntology<_> = ont.into();

        let mut types: Vec<_> = ont
            .iter()
            .filter_map(|ac| match &ac.component {
                Component::ClassAssertion(ClassAssertion {
                    ce: ClassExpression::Class(c),
                    i: Individual::Named(i),
                }) if i.0.as_ref() == "http://example.org/o" => {
                    Some((c.0.to_string(), ac.ann.len()))
                }
                _ => None,
            })
            .collect();
        types.sort();
        assert_eq!(
            types,
            [
                ("http://example.org/v#Vocabulary".to_string(), 1),
                ("http://www.w3.org/2002/07/owl#Thing".to_string(), 0)
            ]
        );
        assert_eq!(
            ont.iter()
                .filter(|ac| matches!(ac.component, Component::OntologyAnnotation(_)))
                .count(),
            1
        );
    }

    // rdfs:Class is not an OWL class expression, on the ontology IRI as
    // elsewhere.
    #[rstest]
    fn rdfs_class_on_ontology_iri_is_unparsed(#[values(false, true)] lax: bool) {
        let ttl = r#"@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
<http://example.org/o> a owl:Ontology , rdfs:Class .
"#;
        let (_, incomplete) = read_ttl_incomplete(ttl, lax).unwrap();
        assert!(!incomplete.is_complete());
    }

    // Hand-written from here: the OWL API cannot write these kind clashes.
    const KIND_CLASH_HEAD: &str = r#"@prefix : <http://example.org/k#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .
<http://example.org/k> a owl:Ontology .
:C a owl:Class .
:D a owl:Class .
:p a owl:AnnotationProperty .
:q a owl:AnnotationProperty .
:op a owl:ObjectProperty .
"#;

    fn read_clash(
        body: &str,
        lax: bool,
    ) -> Result<(SetOntology<RcStr>, IncompleteParse<RcStr>), ()> {
        let mut common: crate::io::ParserConfiguration<RcStr, Build<RcStr>> =
            crate::io::ParserConfiguration::new(Build::new_rc());
        common.lax = lax;
        let config = RDFParserConfiguration {
            common,
            format: Some(oxrdfio::RdfFormat::Turtle),
        };
        let ttl = format!("{KIND_CLASH_HEAD}{body}");
        read::<RcStr, RcAnnotatedComponent, _, _>(&mut ttl.as_bytes(), config)
            .map(|(ont, incomplete)| (ont.into(), incomplete))
            .map_err(|_| ())
    }

    fn logical(ont: &SetOntology<RcStr>) -> Vec<&Component<RcStr>> {
        ont.iter()
            .map(|ac| &ac.component)
            .filter(|c| {
                !matches!(
                    c.kind(),
                    ComponentKind::OntologyID
                        | ComponentKind::DocIRI
                        | ComponentKind::DeclareClass
                        | ComponentKind::DeclareAnnotationProperty
                        | ComponentKind::DeclareObjectProperty
                )
            })
            .collect()
    }

    #[rstest]
    fn kind_clash_triple_is_unparsed_when_lax(
        #[values(
            ":p a owl:FunctionalProperty .",
            ":p owl:equivalentProperty :q .",
            ":p owl:equivalentProperty :op .",
            ":p owl:equivalentProperty :undeclared .",
            ":u owl:equivalentProperty :v .",
            ":u owl:equivalentProperty rdfs:label .",
            ":C owl:equivalentProperty :op .",
            ":p owl:propertyDisjointWith :q .",
            ":u owl:propertyDisjointWith :v ."
        )]
        body: &str,
    ) {
        assert!(read_clash(body, false).is_err());
        let (ont, incomplete) = read_clash(body, true).unwrap();
        assert!(logical(&ont).is_empty(), "{ont:?}");
        assert_eq!(incomplete.simple.len(), 1, "{incomplete:?}");
    }

    // As the OWL API reads these.
    #[rstest]
    fn restriction_on_annotation_property_is_read_by_filler_when_lax(
        #[values(
            ("owl:someValuesFrom :D", false),
            ("owl:someValuesFrom :undeclared", false),
            ("owl:someValuesFrom owl:Thing", false),
            ("owl:allValuesFrom [ a owl:Class ; owl:unionOf (:C :D) ]", false),
            ("owl:hasValue :i", false),
            ("owl:someValuesFrom xsd:string", true),
            ("owl:allValuesFrom rdfs:Literal", true),
            ("owl:someValuesFrom owl:real", true),
            ("owl:hasValue \"x\"", true)
        )]
        case: (&str, bool),
    ) {
        let (filler, is_data) = case;
        let body =
            format!(":C rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; {filler} ] .");
        assert!(read_clash(&body, false).is_err());
        let (ont, incomplete) = read_clash(&body, true).unwrap();
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let found = logical(&ont);
        let [Component::SubClassOf(SubClassOf { sup, .. })] = found.as_slice() else {
            panic!("{ont:?}")
        };
        let data = matches!(
            sup,
            ClassExpression::DataSomeValuesFrom { .. }
                | ClassExpression::DataAllValuesFrom { .. }
                | ClassExpression::DataHasValue { .. }
        );
        assert_eq!(data, is_data, "{sup:?}");
    }

    #[rstest]
    fn ambiguous_restriction_on_annotation_property_is_unparsed_when_lax(
        #[values(
            "owl:cardinality \"1\"^^xsd:nonNegativeInteger",
            "owl:minCardinality \"1\"^^xsd:nonNegativeInteger",
            "owl:maxCardinality \"1\"^^xsd:nonNegativeInteger"
        )]
        filler: &str,
    ) {
        // The left hand side is built, but the axiom is not, so it must
        // still be reported.
        let body = format!(
            "[ a owl:Class ; owl:unionOf (:C :D) ] rdfs:subClassOf
               [ a owl:Restriction ; owl:onProperty :p ; {filler} ] ."
        );
        let (ont, incomplete) = read_clash(&body, true).unwrap();
        assert!(logical(&ont).is_empty(), "{ont:?}");
        assert_eq!(incomplete.class_expression.len(), 1, "{incomplete:?}");
        // The restriction, and the axiom on the union.
        assert_eq!(incomplete.bnode.len(), 1, "{incomplete:?}");
        assert_eq!(incomplete.simple.len(), 1, "{incomplete:?}");
    }

    #[test]
    fn has_key_on_unparsed_restriction_keeps_its_list() {
        let body = "[ a owl:Restriction ; owl:onProperty :p ;
                      owl:cardinality \"1\"^^xsd:nonNegativeInteger ]
                    owl:hasKey ( :op ) .";
        let (ont, incomplete) = read_clash(body, true).unwrap();
        assert!(logical(&ont).is_empty(), "{ont:?}");
        assert_eq!(incomplete.bnode_seq.len(), 1, "{incomplete:?}");
    }

    #[test]
    fn inline_blank_node_is_one_anonymous_individual() {
        let ont = read_ttl(
            r#"@prefix : <http://example.org/anon#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .

<http://example.org/anon> a owl:Ontology .
:A a owl:Class .
:p a owl:ObjectProperty .
:d a owl:DatatypeProperty .
:b a owl:NamedIndividual ;
    :p [ a :A ; :d "1" ; rdfs:label "x" ] .
"#,
            false,
        )
        .unwrap();
        let ont: ComponentMappedOntology<RcStr, RcAnnotatedComponent> = ont.into();

        let Some(ObjectPropertyAssertion {
            to: Individual::Anonymous(to),
            ..
        }) = ont.i().object_property_assertion().next()
        else {
            panic!("no object property assertion to an anonymous individual");
        };
        let class: Vec<_> = ont.i().class_assertion().map(|ca| &ca.i).collect();
        let data: Vec<_> = ont.i().data_property_assertion().map(|a| &a.from).collect();
        let label: Vec<_> = ont.i().annotation_assertion().map(|a| &a.subject).collect();
        assert_eq!(class, [&Individual::Anonymous(to.clone())]);
        assert_eq!(data, [&Individual::Anonymous(to.clone())]);
        assert_eq!(label, [&AnnotationSubject::AnonymousIndividual(to.clone())]);
    }

    #[test]
    fn plain_literal_is_expanded() {
        let (ont, _) = read_ttl_set(
            r#"@prefix : <http://example.org/p#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
<http://example.org/p> a owl:Ontology .
:a a owl:NamedIndividual .
:p a owl:AnnotationProperty .
:a :p "d@en"^^rdf:PlainLiteral, "c@"^^rdf:PlainLiteral, "x"^^rdf:PlainLiteral .
"#,
            false,
        );
        let mut literals: Vec<_> = ont
            .into_iter()
            .filter_map(|c| match c.component {
                Component::AnnotationAssertion(a) => match a.ann.av {
                    AnnotationValue::Literal(l) => Some(l),
                    _ => None,
                },
                _ => None,
            })
            .collect();
        literals.sort();
        assert_eq!(literals, crate::model::plain_literal_fixture());
    }

    /// Read the Turtle `body` strictly; its logical components, sorted, and
    /// whether the parse was complete. OWL 2 and OWL 1 forms which OWL API
    /// reads but bubo does not write.
    fn read_lenient_form(body: &str) -> (Vec<Component<RcStr>>, IncompleteParse<RcStr>) {
        let ttl = format!(
            r#"@prefix : <http://example.org/l#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
<http://example.org/l> a owl:Ontology .
{body}"#
        );
        let (ont, incomplete) = read_ttl_incomplete(&ttl, false).unwrap();
        let ont: SetOntology<_> = ont.into();
        let mut components: Vec<_> = ont
            .into_iter()
            .map(|ac| ac.component)
            .filter(|c| {
                !matches!(c, Component::OntologyID(_)) && !format!("{c:?}").starts_with("Declare")
            })
            .collect();
        components.sort();
        (components, incomplete)
    }

    fn lenient_iri(build: &Build<RcStr>, name: &str) -> IRI<RcStr> {
        build.iri(format!("http://example.org/l#{name}"))
    }

    /// owl2-rl-anonymous-individual
    #[test]
    fn blank_node_named_individual_is_anonymous() {
        let (components, incomplete) = read_lenient_form(
            r#":p a owl:ObjectProperty . :i a owl:NamedIndividual .
_:x a owl:NamedIndividual ; :p :i .
[] a owl:NamedIndividual ."#,
        );
        assert!(incomplete.is_complete(), "{incomplete:?}");
        assert!(
            matches!(
                components.as_slice(),
                [Component::ObjectPropertyAssertion(a)]
                    if matches!(a.from, Individual::Anonymous(_))
            ),
            "{components:?}"
        );
    }

    /// owl2-rl-valid-oneof
    #[test]
    fn untyped_enumeration_of_individuals() {
        let (components, incomplete) = read_lenient_form(
            r#":C a owl:Class . :x a owl:NamedIndividual .
[] rdfs:subClassOf :C ; owl:oneOf ( :x ) ."#,
        );
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let b = Build::new_rc();
        let expected: Component<RcStr> = SubClassOf {
            sub: ClassExpression::ObjectOneOf(vec![NamedIndividual(lenient_iri(&b, "x")).into()]),
            sup: b.class(lenient_iri(&b, "C")).into(),
        }
        .into();
        assert_eq!(components, [expected]);
    }

    /// A list of literals would be a data range, and an empty list does not
    /// say which it is.
    #[rstest]
    fn untyped_enumeration_otherwise_is_unparsed(#[values("( 1 )", "rdf:nil")] list: &str) {
        let (_, incomplete) = read_lenient_form(&format!(
            ":C a owl:Class . [] rdfs:subClassOf :C ; owl:oneOf {list} ."
        ));
        assert!(!incomplete.is_complete());
    }

    /// WebOnt Restriction-005, TransitiveProperty-002, Class-005 and OWL 2
    /// Mapping to RDF Graphs, Table 5
    #[rstest]
    fn redundant_class_types(
        #[values(
            ":D rdfs:subClassOf [ a owl:Restriction, rdfs:Class ; owl:onProperty :p ; owl:someValuesFrom :C ] .",
            ":D rdfs:subClassOf [ a owl:Restriction, owl:Class ; owl:onProperty :p ; owl:someValuesFrom :C ] .",
            ":D rdfs:subClassOf [ a owl:Class, rdfs:Class ; owl:unionOf ( :C ) ] .",
            ":D a rdfs:Class ; rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; owl:someValuesFrom :C ] ."
        )]
        body: &str,
    ) {
        let (components, incomplete) = read_lenient_form(&format!(
            ":C a owl:Class . :D a owl:Class . :p a owl:ObjectProperty . {body}"
        ));
        assert!(incomplete.is_complete(), "{incomplete:?}");
        assert!(
            matches!(components.as_slice(), [Component::SubClassOf(_)]),
            "{components:?}"
        );
    }

    /// WebOnt oneOf-004
    #[test]
    fn owl1_data_range() {
        let (components, incomplete) = read_lenient_form(
            r#":d a owl:DatatypeProperty ; rdfs:range [ a owl:DataRange ; owl:oneOf ( 1 ) ] .
:e a owl:DatatypeProperty ; rdfs:range [ a owl:DataRange ; owl:oneOf rdf:nil ] ."#,
        );
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let ranges: Vec<_> = components
            .iter()
            .filter_map(|c| match c {
                Component::DataPropertyRange(r) => Some(&r.dr),
                _ => None,
            })
            .collect();
        assert!(
            matches!(
                ranges.as_slice(),
                [DataRange::DataOneOf(l), DataRange::DataComplementOf(_)] if l.len() == 1
            ),
            "{components:?}"
        );
    }

    #[test]
    fn owl1_empty_connectives() {
        let (components, incomplete) = read_lenient_form(
            r#":A a owl:Class ; owl:intersectionOf rdf:nil .
:B a owl:Class ; owl:unionOf rdf:nil .
:C a owl:Class ; owl:oneOf rdf:nil .
:D a owl:Class ; rdfs:subClassOf [ a owl:Class ; owl:intersectionOf rdf:nil ] ."#,
        );
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let b = Build::new_rc();
        let class = |n| ClassExpression::from(b.class(lenient_iri(&b, n)));
        let mut expected: Vec<Component<RcStr>> = vec![
            EquivalentClasses(vec![
                class("A"),
                ClassExpression::ObjectIntersectionOf(vec![]),
            ])
            .into(),
            EquivalentClasses(vec![class("B"), ClassExpression::ObjectUnionOf(vec![])]).into(),
            EquivalentClasses(vec![class("C"), ClassExpression::ObjectOneOf(vec![])]).into(),
            SubClassOf {
                sub: class("D"),
                sup: ClassExpression::ObjectIntersectionOf(vec![]),
            }
            .into(),
        ];
        expected.sort();
        assert_eq!(components, expected);
    }

    /// The first ontology header stated names the ontology.
    #[test]
    fn first_ontology_header_names_the_ontology() {
        let (ont, incomplete) = read_ttl_incomplete(
            r#"@prefix owl: <http://www.w3.org/2002/07/owl#> .
<http://example.org/first> a owl:Ontology ; owl:versionIRI <http://example.org/first/1> .
<http://example.org/second> a owl:Ontology ."#,
            false,
        )
        .unwrap();
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let ont: SetOntology<_> = ont.into();
        let id = ont.i().the_ontology_id_or_default();
        let b = Build::new_rc();
        assert_eq!(id.iri, Some(b.iri("http://example.org/first")));
        assert_eq!(id.viri, Some(b.iri("http://example.org/first/1")));
    }

    /// Forms which only lax reading takes.
    #[rstest]
    #[case::empty_key(":C owl:hasKey rdf:nil .")]
    #[case::cardinality_with_class(
        ":D rdfs:subClassOf [ a owl:Restriction ; owl:onProperty :p ; owl:onClass :C ;
             owl:maxCardinality 1 ] ."
    )]
    #[case::reification_alone(
        "[] a owl:Axiom ; owl:annotatedSource :C ; owl:annotatedProperty rdfs:subClassOf ;
             owl:annotatedTarget :D ; rdfs:comment \"c\" ."
    )]
    #[case::reification_of_a_blank_node_alone(
        "_:r a owl:Restriction ; owl:onProperty :p ; owl:someValuesFrom :C .
         [] a owl:Axiom ; owl:annotatedSource :D ; owl:annotatedProperty rdfs:subClassOf ;
             owl:annotatedTarget _:r ; rdfs:comment \"c\" ."
    )]
    fn lax_only_forms(#[case] body: &str) {
        let ttl = format!(
            r#"@prefix : <http://example.org/l#> .
@prefix owl: <http://www.w3.org/2002/07/owl#> .
@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .
@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .
<http://example.org/l> a owl:Ontology .
:C a owl:Class . :D a owl:Class . :p a owl:ObjectProperty .
{body}"#
        );
        let (_, incomplete) = read_ttl_incomplete(&ttl, false).unwrap();
        assert!(!incomplete.is_complete(), "strict reads {body}");

        let (ont, incomplete) = read_ttl_incomplete(&ttl, true).unwrap();
        assert!(incomplete.is_complete(), "{incomplete:?}");
        let ont: SetOntology<_> = ont.into();
        let axioms: Vec<_> = ont
            .into_iter()
            .filter(|ac| {
                matches!(
                    ac.component,
                    Component::HasKey(_) | Component::SubClassOf(_)
                )
            })
            .collect();
        assert_eq!(axioms.len(), 1, "{axioms:?}");
        assert_eq!(axioms[0].ann.len(), usize::from(body.contains("owl:Axiom")));
    }
}
