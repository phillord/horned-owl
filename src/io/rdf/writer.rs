use crate::{
    error::HornedError,
    error::invalid,
    io::{StreamComponent, StreamOntology},
    model::*,
    ontology::component_mapped::ComponentMappedOntology,
    vocab::{OWL, RDF, RDFS, SWRL, Vocab, XSD, is_annotation_builtin},
};

use crate::ontology::indexed::ForIndex;

use curie::PrefixMapping;
use indexmap::indexmap;

use horned_pretty_rdf::{
    ChunkedRdfXmlFormatterConfig, PBlankNode, PLiteral, PNamedNode, PNamedOrBlankNode, PTerm,
    PTriple, PrettyRdfXmlFormatter, RdfFormatter, ox::WriterQuadSerializerAdaptor,
};
use oxrdfio::RdfSerializer;
use std::{
    collections::{BTreeSet, HashSet},
    fmt::Debug,
    io::Write,
};

/// Configuration for the RDF writer.
#[derive(Clone, Debug)]
pub struct RDFWriterConfiguration {
    /// In lax mode (the default, matching this writer's historical
    /// behaviour):
    /// - axioms that are technically invalid per the OWL 2 spec's
    ///   minimum-arity constraints -- e.g. a single-member
    ///   `DifferentIndividuals` (or `DisjointObjectProperties`/
    ///   `DisjointDataProperties`), which OWL-API itself has been observed
    ///   to write into real-world ontologies, or a `HasKey` without
    ///   properties -- are still faithfully serialised.
    /// - IRIs are written out as-is, without the RFC 3987 escaping scan
    ///   added for #232; this is the pre-#232 (fast) behaviour.
    /// - undeclared classes in `EquivalentClasses` are typed `owl:Class`,
    ///   and undeclared properties are declared according to their use, as
    ///   neither can otherwise be read back. [`write_stream`] writes these
    ///   after the last component.
    ///
    /// In strict mode: the axioms above are silently dropped instead,
    /// nothing is declared, and
    /// every IRI is scanned and percent-encoded where necessary to
    /// guarantee a re-readable, spec-valid output (#232), at the cost of
    /// that scan (#280).
    pub lax: bool,
}

impl Default for RDFWriterConfiguration {
    fn default() -> Self {
        RDFWriterConfiguration { lax: true }
    }
}

/// Write a `ComponentMappedOntology` to `write`, in RDF/XML, using the given
/// `PrefixMapping` in addition to the fixed rdf/owl/swrl prefixes this
/// writer always emits. A caller holding some other `Ontology`
/// implementation should collect it into a `ComponentMappedOntology` first
/// (`ont.iter().cloned().collect()`, or `ont.into_iter().collect()` if
/// `ont` doesn't need to be kept).
pub fn write<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    ont: &ComponentMappedOntology<A, AA>,
    mapping: Option<&PrefixMapping>,
) -> Result<W, HornedError> {
    write_with_config(write, ont, mapping, RDFWriterConfiguration::default())
}

/// As [`write`], but with an explicit [`RDFWriterConfiguration`].
pub fn write_with_config<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    ont: &ComponentMappedOntology<A, AA>,
    mapping: Option<&PrefixMapping>,
    config: RDFWriterConfiguration,
) -> Result<W, HornedError> {
    let mut p = indexmap![
                    "http://www.w3.org/1999/02/22-rdf-syntax-ns#".to_string() => "rdf".to_string(),
                    "http://www.w3.org/2002/07/owl#".to_string() => "owl".to_string(),
                    "http://www.w3.org/2003/11/swrl#".to_string() => "swrl".to_string()
    ];
    if let Some(mapping) = mapping {
        for (prefix, iri) in mapping.mappings() {
            p.insert(iri.clone(), prefix.clone());
        }
    }

    let f = PrettyRdfXmlFormatter::new(write, ChunkedRdfXmlFormatterConfig::all().prefix(p))?;
    write_to_rdf_formatter_with_config(ont, f, config)
}

/// Write a component mapped ontology as RDF in the format named by
/// `format`, which is either `"owl"` (horned-owl's own alias for
/// RDF/XML) or any extension recognised by
/// [`oxrdfio::RdfFormat::from_extension`] (`ttl`, `nt`, `nq`, `trig`,
/// `json`/`jsonld`, `n3`, `rdf`, `xml`).
pub fn write_to_rdf_format<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    ont: &ComponentMappedOntology<A, AA>,
    format: &str,
) -> Result<W, HornedError> {
    write_to_rdf_format_with_config(write, ont, format, RDFWriterConfiguration::default())
}

/// As [`write_to_rdf_format`], but with an explicit [`RDFWriterConfiguration`].
pub fn write_to_rdf_format_with_config<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    ont: &ComponentMappedOntology<A, AA>,
    format: &str,
    config: RDFWriterConfiguration,
) -> Result<W, HornedError> {
    let serial = |write, format| {
        WriterQuadSerializerAdaptor::new(RdfSerializer::from_format(format).for_writer(write))
    };

    // "owl" is horned-owl's own long-standing extension for RDF/XML;
    // oxrdfio::RdfFormat::from_extension doesn't recognise it (it
    // only knows "rdf"/"xml" for RdfXml), so special-case it here.
    let rdf_format = if format == "owl" {
        oxrdfio::RdfFormat::RdfXml
    } else {
        oxrdfio::RdfFormat::from_extension(format)
            .ok_or_else(|| HornedError::CommandError(format!("Format is unknown: {format}")))?
    };

    match rdf_format {
        oxrdfio::RdfFormat::RdfXml => write_with_config(write, ont, None, config),
        other => write_to_rdf_formatter_with_config(ont, serial(write, other), config),
    }
}

/// Write a component mapped ontology into RDF
pub fn write_to_rdf_formatter<A: ForIRI, AA: ForIndex<A>, F: RdfFormatter<A, W>, W: Write>(
    ont: &ComponentMappedOntology<A, AA>,
    formatter: F,
) -> Result<W, HornedError> {
    write_to_rdf_formatter_with_config(ont, formatter, RDFWriterConfiguration::default())
}

/// As [`write_to_rdf_formatter`], but with an explicit [`RDFWriterConfiguration`].
pub fn write_to_rdf_formatter_with_config<
    A: ForIRI,
    AA: ForIndex<A>,
    F: RdfFormatter<A, W>,
    W: Write,
>(
    ont: &ComponentMappedOntology<A, AA>,
    mut formatter: F,
    config: RDFWriterConfiguration,
) -> Result<W, HornedError> {
    // Entirely unsatisfying to set this randomly here, but we can't
    // access ns our parser yet
    let mut bng = NodeGenerator {
        lax: config.lax,
        ..NodeGenerator::default()
    };

    ont.render(&mut formatter, &mut bng)?;
    // for i in f.triples() {
    //     eprintln!("{}", i.printable());
    // }
    Ok(formatter.finish()?)
}

/// The prefix of the blank node labels the writer generates for structures.
const STRUCTURE_PREFIX: &str = "hobn";

/// Is `label` a generated structure label, possibly preceded by underscores?
/// An individual with such a label is written with one more underscore, so
/// that it never shares a node with a structure.
fn is_reserved_label(label: &str) -> bool {
    label
        .trim_start_matches('_')
        .strip_prefix(STRUCTURE_PREFIX)
        .is_some_and(|n| !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()))
}

/// Generates Nodes for RDF output
struct NodeGenerator<A: ForIRI> {
    i: u64,
    b: HashSet<A>,
    this_bn: Option<PNamedOrBlankNode<A>>,
    lax: bool,
}

impl<A: ForIRI> Default for NodeGenerator<A> {
    fn default() -> Self {
        NodeGenerator {
            i: 0,
            b: HashSet::new(),
            this_bn: None,
            lax: true,
        }
    }
}

impl<A: ForIRI> NodeGenerator<A> {
    /// Generate a NamedNode from a given Vocab element.
    pub fn nn<V: Into<Vocab>>(&mut self, v: V) -> PNamedNode<A> {
        PNamedNode::new(self.cache_rc(v))
    }

    /// Return an cached version of PNamedNode value.
    fn cache_rc<V: Into<Vocab>>(&mut self, v: V) -> A {
        let voc: &str = &v.into();
        if let Some(rc) = self.b.get(voc) {
            return rc.clone();
        }

        let rc: A = (*voc).to_string().into();
        self.b.insert(rc.clone());
        rc
    }

    pub fn bn(&mut self) -> PNamedOrBlankNode<A> {
        self.i += 1;
        PNamedOrBlankNode::BlankNode(PBlankNode {
            id: format!("{STRUCTURE_PREFIX}{}", self.i).into(),
        })
    }

    pub fn keep_this_bn(&mut self, bn: PNamedOrBlankNode<A>) {
        self.this_bn = Some(bn);
    }

    pub fn this_bn(&mut self) -> Option<PNamedOrBlankNode<A>> {
        self.this_bn.take()
    }

    /// Build a named node from a horned-owl IRI. In lax mode (the
    /// default), this skips the RFC 3987 escaping scan entirely, matching
    /// this writer's pre-#232 (fast) behaviour -- see #280. Strict mode
    /// keeps the full escaping guarantee from #232 at the cost of the scan.
    pub fn escaped(&self, iri: &IRI<A>) -> PNamedNode<A> {
        if self.lax {
            PNamedNode::new(iri.underlying())
        } else {
            escaped_named_node(iri)
        }
    }
}

/// Percent-encode characters RFC 3987 never permits unescaped in an IRI.
///
/// OWL/XML treats an `IRI="..."` attribute as an opaque string -- no IRI
/// validation -- but RDF requires the value to actually be a legal IRI. A
/// raw string like `...#KB-CH[R]-8-5Cell` (issue #232) survives OWL/XML
/// unchanged but breaks RDF/XML's own reader on reread ("Invalid IRI code
/// point '['"). Escape here, the last point horned-owl controls the bytes
/// before a stricter reader sees them.
fn escape_invalid_iri_chars(s: &str) -> std::borrow::Cow<'_, str> {
    fn needs_escaping(c: char) -> bool {
        matches!(
            c,
            '\u{0}'
                ..='\u{1F}'
                    | '\u{7F}'
                    | ' '
                    | '"'
                    | '<'
                    | '>'
                    | '\\'
                    | '^'
                    | '`'
                    | '{'
                    | '|'
                    | '}'
                    | '['
                    | ']'
        )
    }

    if !s.contains(needs_escaping) {
        return std::borrow::Cow::Borrowed(s);
    }

    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        if needs_escaping(c) {
            let mut buf = [0u8; 4];
            for byte in c.encode_utf8(&mut buf).as_bytes() {
                out.push('%');
                out.push_str(&format!("{byte:02X}"));
            }
        } else {
            out.push(c);
        }
    }
    std::borrow::Cow::Owned(out)
}

/// Build a [`PNamedNode`] from a horned-owl [`IRI`], percent-encoding any
/// characters that would otherwise make the serialized IRI invalid (see
/// [`escape_invalid_iri_chars`]).
fn escaped_named_node<A: ForIRI>(iri: &IRI<A>) -> PNamedNode<A> {
    let raw = iri.underlying();
    match escape_invalid_iri_chars(&raw) {
        std::borrow::Cow::Borrowed(_) => PNamedNode::new(raw),
        std::borrow::Cow::Owned(escaped) => PNamedNode::new(A::from_str(&escaped)),
    }
}

/// Convertors from Pretty RDF components and equivalent Horned-OWL model
impl<A: ForIRI> From<&IRI<A>> for PTerm<A> {
    fn from(iri: &IRI<A>) -> Self {
        escaped_named_node(iri).into()
    }
}

impl<A: ForIRI> From<&IRI<A>> for PNamedNode<A> {
    fn from(iri: &IRI<A>) -> Self {
        escaped_named_node(iri)
    }
}

impl<A: ForIRI> From<&IRI<A>> for PNamedOrBlankNode<A> {
    fn from(iri: &IRI<A>) -> Self {
        let nn = escaped_named_node(iri);
        nn.into()
    }
}

impl<A: ForIRI> From<&NamedIndividual<A>> for PTerm<A> {
    fn from(ni: &NamedIndividual<A>) -> Self {
        (&ni.0).into()
    }
}

impl<A: ForIRI> From<&NamedIndividual<A>> for PNamedNode<A> {
    fn from(ni: &NamedIndividual<A>) -> Self {
        (&ni.0).into()
    }
}

impl<A: ForIRI> From<&NamedIndividual<A>> for PNamedOrBlankNode<A> {
    fn from(ni: &NamedIndividual<A>) -> Self {
        let nn: PNamedNode<A> = ni.into();
        nn.into()
    }
}

impl<A: ForIRI> From<&AnonymousIndividual<A>> for PTerm<A> {
    fn from(ai: &AnonymousIndividual<A>) -> Self {
        let bn: PBlankNode<A> = ai.into();
        bn.into()
    }
}

impl<A: ForIRI> From<&AnonymousIndividual<A>> for PBlankNode<A> {
    fn from(ai: &AnonymousIndividual<A>) -> Self {
        // A label made through the API may carry "_:". Strip it here, once,
        // so every serializer downstream sees a bare label instead of some
        // formats stripping it and others (the oxrdfio-backed ones)
        // prepending their own "_:" on top of it.
        let (label, stripped) = match ai.0.as_ref().strip_prefix("_:") {
            Some(label) => (label, true),
            None => (ai.0.as_ref(), false),
        };
        if is_reserved_label(label) {
            PBlankNode::new(A::from_str(&format!("_{label}")))
        } else if stripped {
            PBlankNode::new(A::from_str(label))
        } else {
            PBlankNode::new(ai.0.clone())
        }
    }
}

impl<A: ForIRI> From<&AnonymousIndividual<A>> for PNamedOrBlankNode<A> {
    fn from(ai: &AnonymousIndividual<A>) -> Self {
        let bn: PBlankNode<A> = ai.into();
        bn.into()
    }
}

impl<A: ForIRI> From<&Individual<A>> for PTerm<A> {
    fn from(ind: &Individual<A>) -> Self {
        match ind {
            Individual::Named(ni) => ni.into(),
            Individual::Anonymous(ai) => ai.into(),
        }
    }
}

impl<A: ForIRI> From<&Individual<A>> for PNamedOrBlankNode<A> {
    fn from(ind: &Individual<A>) -> Self {
        match ind {
            Individual::Named(ni) => ni.into(),
            Individual::Anonymous(ai) => ai.into(),
        }
    }
}

/// Trait enabling things to render themselves as RDF.
/// The return type is some node that the entity was rendered onto.
trait Render<A: ForIRI, F: RdfFormatter<A, W>, R, W: Write> {
    fn render(&self, f: &mut F, ng: &mut NodeGenerator<A>) -> Result<R, HornedError>;
}

enum Annotatable<A: ForIRI> {
    /// A single triple, annotated by reifying it
    Main(PTriple<A>),
    /// Several triples, each annotated by reifying it
    Multiple(Vec<PTriple<A>>),
    /// The main node of an axiom which is itself a blank node, so that
    /// annotations are its own triples
    Node(PNamedOrBlankNode<A>),
}

impl<A: ForIRI> From<PTriple<A>> for Annotatable<A> {
    fn from(t: PTriple<A>) -> Self {
        Self::Main(t)
    }
}

impl<A: ForIRI> From<Vec<PTriple<A>>> for Annotatable<A> {
    fn from(t: Vec<PTriple<A>>) -> Self {
        Self::Multiple(t)
    }
}

/// Implement the `Render` trait over a type, as the types are too long to type!
macro_rules! render {
    ($type:ident, $self:ident, $f:ident, $ng:ident, $return:ident,
     $body:tt) => {
         impl<A: ForIRI, F: RdfFormatter<A, W>, W:Write> Render<A, F, $return<A>, W> for $type<A> {
             fn render(& $self,
                 $f:&mut F,
                 $ng: &mut NodeGenerator<A>)
             -> Result<$return<A>, HornedError>
                $body
        }
    }
}

/// Render entity to a single `PNamedOrBlankNode` node.
macro_rules! render_to_node {
    ($type:ident, $self:ident, $f:ident, $ng:ident,
     $body:tt) => {
        render! {$type, $self, $f, $ng, PNamedOrBlankNode, $body}
    };
}

/// Render entity to a vector of `PTriple` nodes.
macro_rules! render_to_vec {
    ($type:ident, $self:ident, $f:ident, $ng:ident,
     $body:tt) => {
         impl<A: ForIRI, F:RdfFormatter<A, W>, W:Write> Render<A, F, Vec<PTriple<A>>, W> for $type<A> {
            fn render(& $self, $f:&mut F,
                               $ng: &mut NodeGenerator<A>)
                               -> Result<Vec<PTriple<A>>, HornedError>
                $body
        }
    };
}

/// Render to a single triple
macro_rules! render_triple {
    ($type:ident, $self:ident, $ng:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021) => {
        render! {
            $type, $self, f, $ng, PTriple,
            {
                Ok(triple!(f, $sub, $pred, $ob))
            }
        }
    };
}

/// Generate and write a triple
macro_rules! triple {
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021) => {{
        let t = to_triple($sub, $pred, $ob);
        $f.format(t.clone())?;
        t
    }};
}

/// Generate many triples
macro_rules! triples {
    ($f:ident) => {};
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021) => {
        $f.format(to_triple(
                 $sub, $pred, $ob
        ))?;
     };
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021, $($rest:expr_2021),+) => {
        triples!($f, $sub, $pred, $ob);
        triples!($f, $($rest),*);
    }
}

/// Generate and write many triples and return the first
macro_rules! triples_to_node {
    ($f:ident) => {};
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021) => {
        {
            let s = $sub;

            $f.format(to_triple(
                s.clone(), $pred, $ob
            ))?;

            s
        }
    };
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021, $($rest:expr_2021),+) => {
        {
            let s = triples_to_node!($f, $sub, $pred, $ob);
            triples!($f, $($rest),*);

            s
        }
    }
}

/// Generate and write many triples and return all as a vec
macro_rules! triples_to_vec {
    ($f:ident) => {};
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021) => {
        {
            let t = to_triple($sub, $pred, $ob);
            $f.format(t.clone())?;

            vec![t]
        }
     };
    ($f:ident, $sub:expr, $pred:expr_2021, $ob:expr_2021, $($rest:expr_2021),+) => {
        {
            let mut v = triples_to_vec!($f, $sub, $pred, $ob);
            v.extend(triples_to_vec!($f, $($rest),*));
            v
        }
    }
}

fn to_triple<A: ForIRI, NB, NN, T>(subject: NB, predicate: NN, object: T) -> PTriple<A>
where
    NB: Into<PNamedOrBlankNode<A>>,
    NN: Into<PNamedNode<A>>,
    T: Into<PTerm<A>>,
{
    PTriple {
        subject: subject.into(),
        predicate: predicate.into(),
        object: object.into(),
    }
}

// impl<A:ForIRI, R> Render<A, PTerm<A>> for R
// where
//     R: Render<A, PNamedOrBlankNode<A>>,
// {
//     fn render<W: Write>(
//         &self,
//         f: &mut PrettyRdfFormatter<A, W>,
//         ng: &mut NodeGenerator,
//     ) -> Result<PTerm<A>, HornedError> {
//         Ok(self.render(f, ng)?.into())
//     }
// }

/// Render a vector slice
fn render_vec_subject<
    A: ForIRI,
    F: RdfFormatter<A, W>,
    T: Render<A, F, PNamedOrBlankNode<A>, W>,
    W: Write,
>(
    v: &[T],
    f: &mut F,
    ng: &mut NodeGenerator<A>,
) -> Result<PNamedOrBlankNode<A>, HornedError> {
    let mut rest: Option<PNamedOrBlankNode<A>> = None;
    for i in v.iter().rev() {
        let bn = &ng.bn();
        let item = i.render(f, ng)?;

        triples!(f, bn.clone(), ng.nn(RDF::First), item);

        match rest.take() {
            Some(r) => {
                triples!(f, bn.clone(), ng.nn(RDF::Rest), r);
            }
            _ => {
                triples!(f, bn.clone(), ng.nn(RDF::Rest), ng.nn(RDF::Nil));
            }
        }
        rest = Some(bn.clone())
    }
    Ok(rest.unwrap_or_else(|| ng.nn(RDF::Nil).into()))
}

// TODO This code is an almost exact duplicate of render_vec_slice. Why do I need both?
impl<A: ForIRI, F: RdfFormatter<A, W>, T, W: Write> Render<A, F, PTerm<A>, W> for &Vec<T>
where
    T: Debug + Render<A, F, PTerm<A>, W>,
{
    fn render(&self, f: &mut F, ng: &mut NodeGenerator<A>) -> Result<PTerm<A>, HornedError> {
        let mut rest: Option<PTerm<A>> = None;
        for i in self.iter().rev() {
            let bn = &ng.bn();
            let item = i.render(f, ng)?;

            triples!(f, bn.clone(), ng.nn(RDF::First), item);

            match rest.take() {
                Some(r) => {
                    triples!(f, bn.clone(), ng.nn(RDF::Rest), r);
                }
                _ => {
                    triples!(f, bn.clone(), ng.nn(RDF::Rest), ng.nn(RDF::Nil));
                }
            }
            rest = Some(bn.clone().into())
        }
        Ok(rest.unwrap_or_else(|| ng.nn(RDF::Nil).into()))
    }
}

// Written long hand rather than using `render` because the rules don't quite fit
impl<A: ForIRI, F: RdfFormatter<A, W>, W: Write> Render<A, F, (), W> for AnnotationSet<A> {
    fn render(&self, f: &mut F, ng: &mut NodeGenerator<A>) -> Result<(), HornedError> {
        for r in self.iter() {
            r.render(f, ng)?;
        }
        Ok(())
    }
}

impl<A: ForIRI, AA: ForIndex<A>, F: RdfFormatter<A, W>, W: Write> Render<A, F, (), W>
    for &ComponentMappedOntology<A, AA>
{
    fn render(&self, f: &mut F, ng: &mut NodeGenerator<A>) -> Result<(), HornedError> {
        let ont_id = self.i().the_ontology_id_or_default();
        let imp: Vec<_> = self.i().import().collect();
        let oa: Vec<_> = self.i().ontology_annotation().collect();

        // An anonymous ontology is a blank node, so that its imports and
        // annotations still have a subject. With none, nothing is written.
        let node: Option<PNamedOrBlankNode<A>> = match &ont_id.iri {
            Some(iri) => Some(ng.escaped(iri).into()),
            None if !imp.is_empty() || !oa.is_empty() => Some(ng.bn()),
            None => None,
        };

        if let Some(node) = node {
            triples!(f, node.clone(), ng.nn(RDF::Type), ng.nn(OWL::Ontology));

            if let (Some(_), Some(viri)) = (&ont_id.iri, &ont_id.viri) {
                triples!(f, node.clone(), ng.nn(OWL::VersionIRI), ng.escaped(viri));
            }

            for i in imp {
                triples!(f, node.clone(), ng.nn(OWL::Imports), ng.escaped(&i.0));
            }

            ng.keep_this_bn(node);
            for a in oa {
                a.0.render(f, ng)?;
            }
        }

        if ng.lax {
            for cmp in undeclared_entities(self) {
                AnnotatedComponent::from(cmp).render(f, ng)?;
            }
        }

        for cmp in self.i().iter() {
            let cmp: &AnnotatedComponent<A> = cmp.borrow();
            cmp.render(f, ng)?;
        }

        Ok(())
    }
}

/// The classes which are members of an `EquivalentClasses`, and those which
/// need no declaration there.
///
/// `owl:equivalentClass` also relates datatypes, so the triples alone do
/// not say what an undeclared member is.
struct EquivalentClassUsage<A: ForIRI> {
    declared: HashSet<IRI<A>>,
    used: BTreeSet<IRI<A>>,
}

impl<A: ForIRI> Default for EquivalentClassUsage<A> {
    fn default() -> Self {
        EquivalentClassUsage {
            declared: HashSet::new(),
            used: BTreeSet::new(),
        }
    }
}

impl<A: ForIRI> EquivalentClassUsage<A> {
    fn add(&mut self, cmp: &Component<A>) {
        match cmp {
            Component::DeclareClass(d) => {
                self.declared.insert(d.0.0.clone());
            }
            Component::DeclareDatatype(d) => {
                self.declared.insert(d.0.0.clone());
            }
            Component::EquivalentClasses(ec) => {
                self.used.extend(ec.0.iter().filter_map(|ce| match ce {
                    ClassExpression::Class(c) => Some(c.0.clone()),
                    _ => None,
                }));
            }
            _ => {}
        }
    }

    fn undeclared(&self) -> impl Iterator<Item = Component<A>> + '_ {
        self.used
            .iter()
            .filter(|i| !self.declared.contains(*i) && Vocab::lookup(i.as_ref()).is_none())
            .map(|i| DeclareClass(Class(i.clone())).into())
    }
}

/// Collects which property IRIs are declared and which are used, by kind.
struct PropertyUsage<A: ForIRI> {
    declared: HashSet<IRI<A>>,
    object: BTreeSet<IRI<A>>,
    data: BTreeSet<IRI<A>>,
    annotation: BTreeSet<IRI<A>>,
}

impl<A: ForIRI> crate::visitor::immutable::Visit<A> for PropertyUsage<A> {
    fn visit_declare_object_property(&mut self, d: &DeclareObjectProperty<A>) {
        self.declared.insert(d.0.0.clone());
    }
    fn visit_declare_data_property(&mut self, d: &DeclareDataProperty<A>) {
        self.declared.insert(d.0.0.clone());
    }
    fn visit_declare_annotation_property(&mut self, d: &DeclareAnnotationProperty<A>) {
        self.declared.insert(d.0.0.clone());
    }
    fn visit_object_property(&mut self, p: &ObjectProperty<A>) {
        self.object.insert(p.0.clone());
    }
    fn visit_data_property(&mut self, p: &DataProperty<A>) {
        self.data.insert(p.0.clone());
    }
    fn visit_annotation_property(&mut self, p: &AnnotationProperty<A>) {
        self.annotation.insert(p.0.clone());
    }
}

/// Collects the entities that are used but never declared, where the
/// output cannot be read back without declarations: all properties, and
/// the classes in `EquivalentClasses`.
///
/// The kind of a property is inferred from usage with the RDF reader's
/// precedence: an object property beats a data property, which beats an
/// annotation property. Properties declared as any kind are left alone.
struct UndeclaredUsage<A: ForIRI> {
    properties: crate::visitor::immutable::Walk<A, PropertyUsage<A>>,
    classes: EquivalentClassUsage<A>,
}

impl<A: ForIRI> UndeclaredUsage<A> {
    fn new() -> Self {
        UndeclaredUsage {
            properties: crate::visitor::immutable::Walk::new(PropertyUsage {
                declared: HashSet::new(),
                object: BTreeSet::new(),
                data: BTreeSet::new(),
                annotation: BTreeSet::new(),
            }),
            classes: EquivalentClassUsage::default(),
        }
    }

    fn add(&mut self, cmp: &AnnotatedComponent<A>) {
        self.properties.annotated_component(cmp);
        self.classes.add(&cmp.component);
    }

    fn into_declarations(self) -> Vec<Component<A>> {
        let u = self.properties.into_visit();

        // Built-in vocabulary such as rdfs:label needs no declaration.
        let open = |i: &IRI<A>| {
            !u.declared.contains(i)
                && Vocab::lookup(i.as_ref()).is_none()
                && !is_annotation_builtin(i.as_ref())
        };

        let mut out: Vec<Component<A>> = self.classes.undeclared().collect();
        for iri in u.object.iter().filter(|i| open(i)) {
            out.push(DeclareObjectProperty(ObjectProperty(iri.clone())).into());
        }
        for iri in u.data.iter().filter(|i| open(i) && !u.object.contains(*i)) {
            out.push(DeclareDataProperty(DataProperty(iri.clone())).into());
        }
        for iri in u
            .annotation
            .iter()
            .filter(|i| open(i) && !u.object.contains(*i) && !u.data.contains(*i))
        {
            out.push(DeclareAnnotationProperty(AnnotationProperty(iri.clone())).into());
        }
        out
    }
}

fn undeclared_entities<A: ForIRI, AA: ForIndex<A>>(
    ont: &ComponentMappedOntology<A, AA>,
) -> Vec<Component<A>> {
    let mut usage = UndeclaredUsage::new();
    for cmp in ont.i().iter() {
        usage.add(cmp.borrow());
    }
    usage.into_declarations()
}

impl<A: ForIRI, F: RdfFormatter<A, W>, W: Write> Render<A, F, (), W> for AnnotatedComponent<A> {
    fn render(&self, f: &mut F, ng: &mut NodeGenerator<A>) -> Result<(), HornedError> {
        if self.component.is_meta() {
            return Ok(());
        }

        let cmp: Annotatable<A> = self.component.render(f, ng)?;

        let mut r = |t: PTriple<A>| -> Result<(), HornedError> {
            let bn = ng.bn();
            triples!(
                f,
                bn.clone(),
                ng.nn(RDF::Type),
                ng.nn(OWL::Axiom),
                bn.clone(),
                ng.nn(OWL::AnnotatedSource),
                t.subject,
                bn.clone(),
                ng.nn(OWL::AnnotatedProperty),
                t.predicate,
                bn.clone(),
                ng.nn(OWL::AnnotatedTarget),
                t.object // And the rest!
            );

            ng.keep_this_bn(bn);

            let _ = self.ann.render(f, ng);
            Ok(())
        };

        if !self.ann.is_empty() {
            match cmp {
                Annotatable::Main(t) => {
                    r(t)?;
                }
                Annotatable::Multiple(v) => {
                    for t in v {
                        r(t)?;
                    }
                }
                Annotatable::Node(node) => {
                    ng.keep_this_bn(node);
                    self.ann.render(f, ng)?;
                }
            }
        }
        Ok(())
    }
}

render! {
    Literal, self, _f, ng, PTerm,
    {
        Ok(
            match self {
                Literal::Simple{literal} =>
                    PTerm::Literal(PLiteral::Simple{value:literal.clone().into()}),
                Literal::Language{literal, lang} =>
                    PTerm::Literal(PLiteral::LanguageTaggedString{value:literal.clone().into(),
                                                                          language: lang.clone().into()}),
                Literal::Datatype{literal, datatype_iri} =>
                    PTerm::Literal(PLiteral::Typed{value:literal.clone().into(),
                                                           datatype:ng.escaped(datatype_iri)})
            }
        )
    }
}

render! {
    Annotation, self, f, ng, PTriple,
    {
        let bn = ng.this_bn().ok_or_else(|| invalid!("{}", "No bnode available"))?;
        ng.keep_this_bn(bn.clone());

        let obj: PTerm<A> = match &self.av {
            AnnotationValue::Literal(l) => l.render(f, ng)?,
            AnnotationValue::IRI(iri) => ng.escaped(iri).into(),
            AnnotationValue::AnonymousIndividual(an) => an.into(),
        };

        let node_ap = ng.escaped(&self.ap.0);

        if !self.ann.is_empty() {
            let ann_bn = ng.bn();
            triples!(
                f,
                ann_bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Annotation),
                ann_bn.clone(), ng.nn(OWL::AnnotatedSource), bn.clone(),
                ann_bn.clone(), ng.nn(OWL::AnnotatedProperty), node_ap.clone(),
                ann_bn.clone(), ng.nn(OWL::AnnotatedTarget), obj.clone()
            );
            ng.keep_this_bn(ann_bn);
            self.ann.render(f, ng)?;
            // The annotations that follow this one are on `bn` again.
            ng.keep_this_bn(bn.clone());
        }

        Ok(triple!(f, bn, node_ap, obj))
    }
}

render! {
    AnnotationAssertion, self, f, ng, PTriple,
    {
        let nbn:PNamedOrBlankNode<A> = self.subject.render(f, ng)?;
        ng.keep_this_bn(nbn);

        self.ann.render(f, ng)
    }
}

render! {
    AnnotationPropertyDomain, self, f, ng, PTriple,
    {
        Ok(
            triple!(f, ng.escaped(&self.ap.0), ng.nn(RDFS::Domain), ng.escaped(&self.iri))
        )
    }
}

render! {
    AnnotationPropertyRange, self, f, ng, PTriple,
    {
        Ok(
            triple!(f, ng.escaped(&self.ap.0), ng.nn(RDFS::Range), ng.escaped(&self.iri))
        )
    }
}

impl<A: ForIRI, F: RdfFormatter<A, W>, W: Write> Render<A, F, Annotatable<A>, W> for Component<A> {
    fn render(&self, f: &mut F, ng: &mut NodeGenerator<A>) -> Result<Annotatable<A>, HornedError> {
        Ok(match self {
            // We render imports and ontology annotations earlier
            Component::OntologyID(_) => panic!("OntologyID found where only axioms were expected"),
            Component::DocIRI(_) => panic!("DocIRI found where only axioms were expected"),
            Component::Import(_cmp) => vec![].into(),
            Component::OntologyAnnotation(_cmp) => vec![].into(),
            Component::DeclareClass(cmp) => cmp.render(f, ng)?.into(),
            Component::DeclareObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::DeclareAnnotationProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::DeclareDataProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::DeclareNamedIndividual(cmp) => cmp.render(f, ng)?.into(),
            Component::DeclareDatatype(cmp) => cmp.render(f, ng)?.into(),
            Component::SubClassOf(cmp) => cmp.render(f, ng)?.into(),
            Component::EquivalentClasses(cmp) => cmp.render(f, ng)?.into(),
            Component::DisjointClasses(cmp) => cmp.render(f, ng)?.into(),
            Component::DisjointUnion(cmp) => cmp.render(f, ng)?.into(),
            Component::SubObjectPropertyOf(cmp) => cmp.render(f, ng)?.into(),
            Component::EquivalentObjectProperties(cmp) => cmp.render(f, ng)?.into(),
            Component::DisjointObjectProperties(cmp) => cmp.render(f, ng)?.into(),
            Component::InverseObjectProperties(cmp) => cmp.render(f, ng)?.into(),
            Component::ObjectPropertyDomain(cmp) => cmp.render(f, ng)?.into(),
            Component::ObjectPropertyRange(cmp) => cmp.render(f, ng)?.into(),
            Component::FunctionalObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::InverseFunctionalObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::ReflexiveObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::IrreflexiveObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::SymmetricObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::AsymmetricObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::TransitiveObjectProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::SubDataPropertyOf(cmp) => cmp.render(f, ng)?.into(),
            Component::EquivalentDataProperties(cmp) => cmp.render(f, ng)?.into(),
            Component::DisjointDataProperties(cmp) => cmp.render(f, ng)?.into(),
            Component::DataPropertyDomain(cmp) => cmp.render(f, ng)?.into(),
            Component::DataPropertyRange(cmp) => cmp.render(f, ng)?.into(),
            Component::FunctionalDataProperty(cmp) => cmp.render(f, ng)?.into(),
            Component::DatatypeDefinition(cmp) => cmp.render(f, ng)?.into(),
            Component::HasKey(cmp) => cmp.render(f, ng)?.into(),
            Component::SameIndividual(cmp) => cmp.render(f, ng)?.into(),
            Component::DifferentIndividuals(cmp) => cmp.render(f, ng)?.into(),
            Component::ObjectPropertyAssertion(cmp) => cmp.render(f, ng)?.into(),
            Component::NegativeObjectPropertyAssertion(cmp) => cmp.render(f, ng)?.into(),
            Component::DataPropertyAssertion(cmp) => cmp.render(f, ng)?.into(),
            Component::NegativeDataPropertyAssertion(cmp) => cmp.render(f, ng)?.into(),
            Component::AnnotationAssertion(cmp) => cmp.render(f, ng)?.into(),
            Component::SubAnnotationPropertyOf(cmp) => cmp.render(f, ng)?.into(),
            Component::AnnotationPropertyDomain(cmp) => cmp.render(f, ng)?.into(),
            Component::AnnotationPropertyRange(cmp) => cmp.render(f, ng)?.into(),
            Component::ClassAssertion(cmp) => cmp.render(f, ng)?.into(),
            Component::Rule(cmp) => cmp.render(f, ng)?.into(),
        })
    }
}

render! {
    ObjectPropertyRange, self, f, ng, PTriple,
    {
        let node_ope:PNamedOrBlankNode<_> = self.ope.render(f, ng)?;
        let node_ce:PTerm<_> = self.ce.render(f, ng)?.into();

        Ok(
            triple!(f,
                    node_ope, ng.nn(RDFS::Range), node_ce
            )
        )
    }
}

render! {
    ObjectPropertyDomain, self, f, ng, PTriple,
    {
        let node_ope:PNamedOrBlankNode<_> = self.ope.render(f, ng)?;
        let node_ce:PTerm<_> = self.ce.render(f, ng)?.into();

        Ok(
            triple!(f,
                    node_ope, ng.nn(RDFS::Domain), node_ce
            )
        )
    }
}

render! {
    IrreflexiveObjectProperty, self, f, ng, PTriple,
    {
        obj_prop_char(&self.0, f, ng, OWL::IrreflexiveProperty)
    }
}

render! {
    InverseFunctionalObjectProperty, self, f, ng, PTriple,
    {
        obj_prop_char(&self.0, f, ng, OWL::InverseFunctionalProperty)
    }
}

render! {
    FunctionalObjectProperty, self, f, ng, PTriple,
    {
        obj_prop_char(&self.0, f, ng, OWL::FunctionalProperty)
    }
}

render! {
    ReflexiveObjectProperty, self, f, ng, PTriple,
    {
        obj_prop_char(&self.0, f, ng, OWL::ReflexiveProperty)
    }
}

render! {
    SymmetricObjectProperty, self, f, ng, PTriple,
    {
        obj_prop_char(&self.0, f, ng, OWL::SymmetricProperty)
    }
}

render! {
    AsymmetricObjectProperty, self, f, ng, PTriple,
    {
       obj_prop_char(&self.0, f, ng, OWL::AsymmetricProperty)
    }
}

render! {
    SubDataPropertyOf, self, f, ng, PTriple,
    {
        // T(DPE1) rdfs:subPropertyOf T(DPE2) .
        let node_sub:PNamedOrBlankNode<_> = self.sub.render(f, ng)?;
        let node_sup:PTerm<_> = self.sup.render(f, ng)?.into();

        Ok(
            triple!(f,
                    node_sub, ng.nn(RDFS::SubPropertyOf), node_sup
            )
        )
    }
}

render! {
    DataPropertyRange, self, f, ng, PTriple,
    {
        let node_dp:PNamedOrBlankNode<_> = self.dp.render(f, ng)?;
        let node_dr:PTerm<_> = self.dr.render(f, ng)?.into();

        Ok(
            triple!(f,
                    node_dp, ng.nn(RDFS::Range), node_dr
            )
        )
    }
}

render! {
    FunctionalDataProperty, self, f, ng, PTriple,
    {
        let node_pr:PNamedOrBlankNode<_> = self.0.render(f, ng)?;
        Ok(
            triple!(f,
                    node_pr, ng.nn(RDF::Type), ng.nn(OWL::FunctionalProperty)
            )
        )
    }
}

render_to_vec! {
    EquivalentDataProperties, self, f, ng,
    {
        let pred = ng.nn(OWL::EquivalentProperty);
        nary(f, ng, &self.0, pred)
    }
}

render_to_vec! {
    EquivalentObjectProperties, self, f, ng,
    {
        let pred = ng.nn(OWL::EquivalentProperty);
        nary(f, ng, &self.0, pred)
    }
}

render! {
    DataPropertyDomain, self, f, ng, PTriple,
    {
        let node_dp:PNamedOrBlankNode<A> = self.dp.render(f, ng)?;
        let node_ce:PTerm<A> = self.ce.render(f, ng)?.into();

        Ok(
            triple!(
                f, node_dp, ng.nn(RDFS::Domain), node_ce
            )
        )
    }
}

render! {
    DisjointObjectProperties, self, f, ng, Annotatable,
    {
        //& self.0 Vec<ObjectPropertyExpression>
        members(f, ng,
                OWL::PropertyDisjointWith,
                OWL::AllDisjointProperties,
                &self.0
        )
    }
}

render! {
    DisjointDataProperties, self, f, ng, Annotatable,
    {
        //&self.0 Vec<DataProperty>
        members(f, ng,
                OWL::PropertyDisjointWith,
                OWL::AllDisjointProperties,
                &self.0
        )
    }
}

render! {
    ObjectPropertyAssertion, self, f, ng, PTriple,
    {
        match &self.ope {
            ObjectPropertyExpression::ObjectProperty(op) => {
                //ObjectPropertyAssertion( OP a1 a2 ) T(a1) T(OP) T(a2) .
                let node_from:PNamedOrBlankNode<_> = self.from.render(f, ng)?;
                let node_op:PNamedNode<_> = ng.escaped(&op.0);
                let node_to:PTerm<_> = self.to.render(f,ng)?.into();
                Ok(
                    triple! (
                        f,
                        node_from, node_op, node_to
                    )
                )
            },
            ObjectPropertyExpression::InverseObjectProperty(op) => {
                //ObjectPropertyAssertion( OP a1 a2 ) T(a1) T(OP) T(a2) .
                let node_to:PNamedOrBlankNode<_> = self.to.render(f, ng)?;
                let node_op:PNamedNode<_> = ng.escaped(&op.0);
                let node_from:PTerm<_> = self.from.render(f, ng)?.into();
                Ok(
                    triple! (
                        f,
                        node_to, node_op, node_from
                    )
                )
            },
        }
    }
}

render! {
    NegativeObjectPropertyAssertion, self, f, ng, Annotatable,
    {
        // NegativeObjectPropertyAssertion( OPE a1 a2 )
        //_:x rdf:type owl:NegativePropertyAssertion .
        //_:x owl:sourceIndividual T(a1) .
        //_:x owl:assertionProperty T(OPE) .
        //_:x owl:targetIndividual T(a2) .
        let bn = ng.bn();
        let node_lt:PTerm<_> = self.to.render(f, ng)?.into();
        let node_ope:PTerm<_> = self.ope.render(f, ng)?.into();
        let node_a:PTerm<_> = self.from.render(f, ng)?.into();

        triples!(
            f,
            bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::NegativePropertyAssertion),
            bn.clone(), ng.nn(OWL::SourceIndividual), node_a,
            bn.clone(), ng.nn(OWL::AssertionProperty), node_ope,
            bn.clone(), ng.nn(OWL::TargetIndividual), node_lt
        );
        Ok(Annotatable::Node(bn))
    }
}
render! {
    NegativeDataPropertyAssertion, self, f, ng, Annotatable,
    {
        // NegativeDataPropertyAssertion( DPE a1 a2 )
        //_:x rdf:type owl:NegativePropertyAssertion .
        //_:x owl:sourceIndividual T(a) .
        //_:x owl:assertionProperty T(DPE) .
        //_:x owl:targetValue T(lt) .
        let bn = ng.bn();
        let node_lt:PTerm<_> = self.to.render(f, ng)?;
        let node_dp:PTerm<_> = ng.escaped(&self.dp.0).into();
        let node_a:PTerm<_> = self.from.render(f, ng)?.into();

        triples!(
            f,
            bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::NegativePropertyAssertion),
            bn.clone(), ng.nn(OWL::SourceIndividual), node_a,
            bn.clone(), ng.nn(OWL::AssertionProperty), node_dp,
            bn.clone(), ng.nn(OWL::TargetValue), node_lt
        );
        Ok(Annotatable::Node(bn))
    }
}

fn members<
    A: ForIRI,
    F: RdfFormatter<A, W>,
    R: Debug + Render<A, F, PNamedOrBlankNode<A>, W>,
    W: Write,
>(
    f: &mut F,
    ng: &mut NodeGenerator<A>,
    ty_two: OWL,
    ty_n: OWL,
    members: &[R],
) -> Result<Annotatable<A>, HornedError> {
    // DifferentIndividuals( a1 a2 ) T(a1) owl:differentFrom T(a2) .
    // DifferentIndividuals( a1 ... an ), n > 2 _:x rdf:type owl:AllDifferent .
    // _:x owl:members T(SEQ a1 ... an) .
    match members.len() {
        0 => Ok(vec![].into()),
        // A single-member DifferentIndividuals/DisjointObjectProperties/
        // DisjointDataProperties is invalid per the OWL 2 spec's minimum
        // arity of 2, but OWL-API itself has been observed writing exactly
        // this into real-world ontologies (#214). Strict mode drops it;
        // lax mode (the default) preserves it faithfully, as before.
        1 if !ng.lax => Ok(vec![].into()),
        2 => {
            let a: PNamedOrBlankNode<_> = members[0].render(f, ng)?;
            let b: PTerm<_> = members[1].render(f, ng)?.into();
            Ok(triples_to_vec!(f, a, ng.nn(ty_two), b).into())
        }
        _ => {
            let bn = ng.bn();
            let node_v = render_vec_subject(members, f, ng)?;

            triples!(
                f,
                bn.clone(),
                ng.nn(RDF::Type),
                ng.nn(ty_n),
                bn.clone(),
                ng.nn(OWL::Members),
                node_v
            );
            Ok(Annotatable::Node(bn))
        }
    }
}

render! {
    DifferentIndividuals, self, f, ng, Annotatable,
    {
        // Need to support also DisjointData/ObjectProperties which
        // have the same pattern
        //self.0: Vec<Individual>
        members(f, ng,
                OWL::DifferentFrom,
                OWL::AllDifferent,
                &self.0)
    }
}

render_to_vec! {
    SameIndividual, self, f, ng,
    {
        //T(a1) owl:sameAs T(a2) .
        //...
        //T(an-1) owl:sameAs T(an) .
        let pred = ng.nn(OWL::SameAs);
        nary(f, ng, &self.0, pred)
    }
}

render! {
    DataPropertyAssertion, self, f, ng, PTriple,
    {
        //T(a) T(DPE) T(lt) .
        let node_dp:PNamedNode<_> = ng.escaped(&self.dp.0);
        let node_i:PNamedOrBlankNode<_> = self.from.render(f, ng)?;
        let node_lit:PTerm<_> = self.to.render(f, ng)?;
        Ok(
            triple!(f, node_i, node_dp, node_lit)
        )
    }
}

render! {
    ClassAssertion, self, f, ng, PTriple,
    {   // T(a) rdf:type T(CE) .
        let node_ce:PTerm<_> = self.ce.render(f, ng)?.into();
        let node_i:PNamedOrBlankNode<_> = self.i.render(f, ng)?;

        Ok(
            triple!(f, node_i, ng.nn(RDF::Type), node_ce)
        )
    }
}

render_to_node! {
    DataRange, self, f, ng,
    {
        Ok(
            match self {
                Self::Datatype(dt) => ng.escaped(&dt.0).into(),
                Self::DataIntersectionOf(v) => {
                    let vbn = render_vec_subject(v, f, ng)?;
                    let bn = ng.bn();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(RDFS::Datatype),
                        bn, ng.nn(OWL::IntersectionOf), vbn
                    )
                }
                Self::DataUnionOf(v) => {
                    let vbn = render_vec_subject(v, f, ng)?;
                    let bn = ng.bn();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(RDFS::Datatype),
                        bn, ng.nn(OWL::UnionOf), vbn
                    )
                }
                Self::DataComplementOf(bdr) => {
                    //_:x rdf:type rdfs:Datatype .
                    //_:x owl:datatypeComplementOf T(DR) .
                    let node_dr:PTerm<A> = bdr.render(f, ng)?.into();
                    let bn = ng.bn();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(RDFS::Datatype),
                        bn, ng.nn(OWL::DatatypeComplementOf), node_dr
                    )
                }
                Self::DataOneOf(v) => {
                    let vbn = v.render(f, ng)?;
                    let bn = ng.bn();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(RDFS::Datatype),
                        bn, ng.nn(OWL::OneOf), vbn
                    )
                }
                Self::DatatypeRestriction(dt, vfr) => {
                    // _:x rdf:type rdfs:Datatype .
                    // _:x owl:onDatatype T(DT) .
                    // _:x owl:withRestrictions T(SEQ _:y1 ... _:yn) .
                    // _:y1 F1 lt1 .
                    //  ...
                    // _:yn Fn ltn .
                    let bn = ng.bn();
                    let node_dt:PTerm<_> = ng.escaped(&dt.0).into();
                    let node_vft = render_vec_subject(vfr, f, ng)?;

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(RDFS::Datatype),
                        bn.clone(), ng.nn(OWL::OnDatatype), node_dt,
                        bn, ng.nn(OWL::WithRestrictions), node_vft
                    )
                }
            }
        )
    }
}

render_to_node! {
    FacetRestriction, self, f, ng,
    {
        let bn = ng.bn();
        let l:PTerm<_> = self.l.render(f, ng)?;

        Ok(
            triples_to_node!(f, bn, ng.nn(&self.f), l)
        )
    }
}

render! {
    DatatypeDefinition, self, f, ng, PTriple,
    {
        let node_dr:PTerm<_> = self.range.render(f, ng)?.into();
        Ok(
            triple!(f, ng.escaped(&self.kind.0), ng.nn(OWL::EquivalentClass), node_dr)
        )
    }
}

render! {
    SubAnnotationPropertyOf, self, f, ng, PTriple,
    {
        Ok(
            triple!(f, ng.escaped(&self.sub.0), ng.nn(RDFS::SubPropertyOf), ng.escaped(&self.sup.0))
        )
    }
}

render_to_node! {
    Individual, self, f, ng,
    {
        match self {
            Self::Named(ni) => ni.render(f, ng),
            Self::Anonymous(ai) => ai.render(f, ng),
        }
    }
}

render_to_node! {
    AnonymousIndividual, self, _f, _ng,
    {
        Ok(self.into())
    }
}

render_to_node! {
    NamedIndividual, self, _f, ng,
    {
        Ok(
            ng.escaped(&self.0).into()
        )
    }
}

render_to_node! {
    AnnotationSubject, self, f, ng,
    {
        Ok(
            match self {
                Self::AnonymousIndividual(ai) => ai.render(f, ng)?,
                Self::IRI(iri) => ng.escaped(iri).into(),
            }
        )
    }
}

render_to_node! {
    DataProperty, self, _f, ng,
    {
        Ok(
            ng.escaped(&self.0).into()
        )
    }
}

fn obj_cardinality<A: ForIRI, F: RdfFormatter<A, W>, W: Write>(
    n: &u32,
    ope: &ObjectPropertyExpression<A>,
    ce: &ClassExpression<A>,
    unqual: PNamedNode<A>,
    qual: PNamedNode<A>,
    f: &mut F,
    ng: &mut NodeGenerator<A>,
) -> Result<PNamedOrBlankNode<A>, HornedError> {
    //_:x rdf:type owl:Restriction .
    //_:x owl:onProperty T(OPE) .
    //_:x owl:maxCardinality "n"^^xsd:nonNegativeInteger ._:x
    let bn = ng.bn();
    let node_ope: PTerm<_> = ope.render(f, ng)?.into();
    let node_n = PTerm::Literal(PLiteral::Typed {
        value: format!("{n}").into(),
        datatype: ng.nn(XSD::NonNegativeInteger),
    });

    // Unqualified Only
    triples!(
        f,
        bn.clone(),
        ng.nn(RDF::Type),
        ng.nn(OWL::Restriction),
        bn.clone(),
        ng.nn(OWL::OnProperty),
        node_ope
    );

    if let ClassExpression::Class(ref cl) = *ce
        && cl.is_thing()
    {
        triples!(f, bn.clone(), unqual, node_n);
        return Ok(bn);
    }
    let node_ce: PTerm<_> = ce.render(f, ng)?.into();

    Ok(triples_to_node!(
        f,
        bn.clone(),
        qual,
        node_n,
        bn,
        ng.nn(OWL::OnClass),
        node_ce
    ))
}

fn data_cardinality<A: ForIRI, F: RdfFormatter<A, W>, W: Write>(
    n: &u32,
    dp: &DataProperty<A>,
    dr: &DataRange<A>,
    unqual: PNamedNode<A>,
    qual: PNamedNode<A>,
    f: &mut F,
    ng: &mut NodeGenerator<A>,
) -> Result<PNamedOrBlankNode<A>, HornedError> {
    // _:x rdf:type owl:Restriction .
    // _:x owl:onProperty T(DPE) .
    // _:x owl:maxQualifiedCardinality "n"^^xsd:nonNegativeInteger .
    // _:x owl:onDataRange T(DR) .
    let bn = ng.bn();
    let node_dp: PTerm<_> = ng.escaped(&dp.0).into();
    let node_n = PTerm::Literal(PLiteral::Typed {
        value: format!("{n}").into(),
        datatype: ng.nn(XSD::NonNegativeInteger),
    });

    // A range of rdfs:Literal is the unqualified form, as owl:Thing is for objects.
    if let DataRange::Datatype(dt) = dr
        && dt.is(&crate::vocab::OWL2Datatype::Literal)
    {
        return Ok(triples_to_node!(
            f,
            bn.clone(),
            ng.nn(RDF::Type),
            ng.nn(OWL::Restriction),
            bn.clone(),
            ng.nn(OWL::OnProperty),
            node_dp,
            bn,
            unqual,
            node_n
        ));
    }
    let node_dr: PTerm<_> = dr.render(f, ng)?.into();

    Ok(triples_to_node!(
        f,
        bn.clone(),
        ng.nn(RDF::Type),
        ng.nn(OWL::Restriction),
        bn.clone(),
        ng.nn(OWL::OnProperty),
        node_dp,
        bn.clone(),
        qual,
        node_n,
        bn,
        ng.nn(OWL::OnDataRange),
        node_dr
    ))
}

render_to_node! {
    ClassExpression, self, f, ng,
    {
        Ok(
            match self {
                Self::Class(cl) => ng.escaped(&cl.0).into(),
                Self::ObjectIntersectionOf(v)=>{
                    let bn = ng.bn();
                    let node_seq = render_vec_subject(v, f, ng)?;

                    triples_to_node!(
                         f,
                         bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Class),
                         bn, ng.nn(OWL::IntersectionOf), node_seq
                    )
                }
                Self::ObjectUnionOf(v) => {
                    let bn = ng.bn();
                    let node_seq = render_vec_subject(v, f, ng)?;

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Class),
                        bn, ng.nn(OWL::UnionOf), node_seq
                    )
                }
                Self::ObjectComplementOf(bce) => {
                    let bn = ng.bn();

                    let node_ce:PTerm<_> = (*bce).render(f, ng)?.into();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Class),
                        bn, ng.nn(OWL::ComplementOf), node_ce
                    )
                },
                Self::ObjectOneOf(v) => {
                    let bn = ng.bn();
                    let node_seq = render_vec_subject(v, f, ng)?;

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Class),
                        bn, ng.nn(OWL::OneOf), node_seq
                    )
                }
                Self::ObjectSomeValuesFrom{bce, ope} => {
                    let bn = ng.bn();
                    let node_ce:PTerm<_> = bce.render(f, ng)?.into();
                    let node_ope:PTerm<_> = ope.render(f, ng)?.into();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_ope,
                        bn, ng.nn(OWL::SomeValuesFrom), node_ce
                    )
                }
                Self::ObjectAllValuesFrom{ope, bce} => {
                    let bn = ng.bn();
                    let node_ce:PTerm<_> = bce.render(f, ng)?.into();
                    let node_ope:PTerm<_> = ope.render(f, ng)?.into();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_ope,
                        bn, ng.nn(OWL::AllValuesFrom), node_ce
                    )
                }
                Self::ObjectHasValue{ope, i} => {
                    //_:x rdf:type owl:Restriction .
                    //_:x owl:onProperty T(OPE) .
                    // :x owl:hasValue T(a) .
                    let bn = ng.bn();

                    let node_ope:PTerm<_> = ope.render(f, ng)?.into();
                    let ind:PTerm<_>= i.render(f, ng)?.into();

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_ope,
                        bn, ng.nn(OWL::HasValue), ind
                    )
                }
                Self::ObjectHasSelf(ope) => {
                    //_:x rdf:type owl:Restriction .
                    //_:x owl:onProperty T(OPE) .
                    //_:x owl:hasSelf "true"^^xsd:boolean .
                    let bn = ng.bn();
                    let node_ope:PTerm<_> = ope.render(f, ng)?.into();
                    let node_true = PTerm::Literal(PLiteral::Typed {
                        value: "true".to_string().into(),
                        datatype: ng.nn(XSD::Boolean),
                    });

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_ope,
                        bn, ng.nn(OWL::HasSelf), node_true
                    )
                },
                Self::ObjectMinCardinality{n, ope, bce} => {
                    obj_cardinality(n, ope, bce,
                                    ng.nn(OWL::MinCardinality),
                                    ng.nn(OWL::MinQualifiedCardinality),
                                    f, ng)?
                },
                Self::ObjectMaxCardinality{n, ope, bce} => {
                    obj_cardinality(n, ope, bce,
                                    ng.nn(OWL::MaxCardinality),
                                    ng.nn(OWL::MaxQualifiedCardinality),
                                    f, ng)?
                }
                Self::ObjectExactCardinality{n, ope, bce} => {
                    obj_cardinality(n, ope, bce,
                                    ng.nn(OWL::Cardinality),
                                    ng.nn(OWL::QualifiedCardinality),
                                    f, ng)?
                },
                Self::DataSomeValuesFrom{dp, dr} => {
                    //_:x rdf:type owl:Restriction .
                    //_:x owl:onProperty T(DPE) .
                    //_:x owl:someValuesFrom T(DR) .
                    let bn = ng.bn();
                    let node_dpe:PTerm<_> = ng.escaped(&dp.0).into();
                    let node_dr:PTerm<_> = dr.render(f, ng)?.into();
                    triples_to_node!{
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_dpe,
                        bn, ng.nn(OWL::SomeValuesFrom), node_dr
                    }
                }
                Self::DataAllValuesFrom{dp, dr} => {
                    let bn = ng.bn();
                    let node_dpe:PTerm<_> = ng.escaped(&dp.0).into();
                    let node_dr:PTerm<_> = dr.render(f, ng)?.into();
                    triples_to_node!{
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_dpe,
                        bn, ng.nn(OWL::AllValuesFrom), node_dr
                    }
                }
                Self::DataHasValue{dp, l} => {
                    //  :x rdf:type owl:Restriction .
                    // _:x owl:onProperty T(DPE) .
                    // _:x owl:hasValue T(lt) .
                    let bn = ng.bn();
                    let node_dp:PTerm<_> = ng.escaped(&dp.0).into();
                    let node_l:PTerm<_> = l.render(f, ng)?;

                    triples_to_node!(
                        f,
                        bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Restriction),
                        bn.clone(), ng.nn(OWL::OnProperty), node_dp,
                        bn, ng.nn(OWL::HasValue), node_l
                    )
                }
                Self::DataMinCardinality{n, dp, dr} => {
                    data_cardinality(n, dp, dr, ng.nn(OWL::MinCardinality), ng.nn(OWL::MinQualifiedCardinality), f, ng)?
                }
                Self::DataMaxCardinality{n, dp, dr} => {
                    data_cardinality(n, dp, dr, ng.nn(OWL::MaxCardinality), ng.nn(OWL::MaxQualifiedCardinality), f, ng)?
                }
                Self::DataExactCardinality{n, dp, dr} => {
                    data_cardinality(n, dp, dr, ng.nn(OWL::Cardinality), ng.nn(OWL::QualifiedCardinality), f, ng)?
                },
            }
        )
    }
}

fn nary<A: ForIRI, F: RdfFormatter<A, W>, R: Render<A, F, PNamedOrBlankNode<A>, W>, W: Write>(
    f: &mut F,
    ng: &mut NodeGenerator<A>,
    entities: &[R],
    pred: PNamedNode<A>,
) -> Result<Vec<PTriple<A>>, HornedError> {
    let mut i = entities.iter();
    let first = i
        .next()
        .ok_or_else(|| invalid!("{}", "N-ary Class axiom with no classes"))?;
    let first: PNamedOrBlankNode<_> = first.render(f, ng)?;
    let mut v = vec![];
    for c in i {
        let eq: PNamedOrBlankNode<_> = c.render(f, ng)?;
        v.extend(triples_to_vec!(f, first.clone(), pred.clone(), eq));
    }
    Ok(v)
}

render_to_vec! {
    HasKey, self, f, ng,
    {
        // A key without properties is invalid per the OWL 2 spec.
        if self.vpe.is_empty() && !ng.lax {
            Ok(vec![])
        } else {
            //T(CE) owl:hasKey T(SEQ OPE1 ... OPEm DPE1 ... DPEn ) .
            let node_ce:PNamedOrBlankNode<_> = self.ce.render(f, ng)?;
            let node_vpe = render_vec_subject(&self.vpe, f, ng)?;

            Ok(
                triples_to_vec!(
                    f, node_ce, ng.nn(OWL::HasKey), node_vpe
                )
            )
        }
    }
}

render_to_node! {
    PropertyExpression, self, f, ng,
    {
        Ok(
            match self {
                Self::ObjectPropertyExpression(ope) => ope.render(f, ng)?,
                Self::DataProperty(dp) => ng.escaped(&dp.0).into(),
                Self::AnnotationProperty(ap) => ng.escaped(&ap.0).into()
            }
        )
    }
}

render! {
    DisjointClasses, self, f, ng, Annotatable,
    {
        // Disjointness is not transitive, so more than two members need
        // owl:AllDisjointClasses; a star of owl:disjointWith triples from
        // the first member loses the pairs between the others.
        members(f, ng, OWL::DisjointWith, OWL::AllDisjointClasses, &self.0)
    }
}

render_to_vec! {
    DisjointUnion, self, f, ng,
    {
        let c:PNamedOrBlankNode<A> = ng.escaped(&self.0.0).into();
        let v = render_vec_subject(&self.1, f, ng)?;

        Ok(
            triples_to_vec!(
                f, c, ng.nn(OWL::DisjointUnionOf), v
            )
        )
    }
}

render_to_vec! {
    EquivalentClasses, self, f, ng,
    {
        let pred = ng.nn(OWL::EquivalentClass);
        nary(f, ng, &self.0, pred)
    }
}

render! {
    InverseObjectProperties, self, f, ng, PTriple,
    {
        Ok(
            triple!(
                f, ng.escaped(&self.0.0), ng.nn(OWL::InverseOf), ng.escaped(&self.1.0)
            )
        )
    }
}

render_to_node! {
    ObjectPropertyExpression, self, f, ng,
    {
        Ok(
            match self {
                Self::ObjectProperty(op)
                    => ng.escaped(&op.0).into(),
                Self::InverseObjectProperty(op)
                    => {
                        let o:PTerm<_> = ng.escaped(&op.0).into();

                        triples_to_node!{
                            f, ng.bn(), ng.nn(OWL::InverseOf), o
                        }
                    }
            }
        )
    }
}

render! {
    SubObjectPropertyOf, self, f, ng, PTriple,
    {
        match &self.sub {
            SubObjectPropertyExpression::ObjectPropertyChain(v) => {
                // The subject and object are the other way around for
                // an object property chain from an object property
                // expression.
                //
                // It makes little sense to me.
                let s:PNamedOrBlankNode<_> = self.sup.render(f, ng)?;
                let o = render_vec_subject(v, f, ng)?;
                Ok(
                    triple!{
                        f, s, ng.nn(OWL::PropertyChainAxiom), o
                    }
                )
            }
            SubObjectPropertyExpression::ObjectPropertyExpression(e) =>{
                let s:PNamedOrBlankNode<_> = e.render(f, ng)?;
                let o:PTerm<_> = self.sup.render(f, ng)?.into();
                Ok(
                    triple!{
                        f, s, ng.nn(RDFS::SubPropertyOf), o
                    }
                )
            }
        }
    }
}

fn obj_prop_char<A: ForIRI, F: RdfFormatter<A, W>, W: Write>(
    ob: &ObjectPropertyExpression<A>,
    f: &mut F,
    ng: &mut NodeGenerator<A>,
    chr: OWL,
) -> Result<PTriple<A>, HornedError> {
    let s: PNamedOrBlankNode<_> = ob.render(f, ng)?;

    Ok(triple! {
        f, s, ng.nn(RDF::Type), ng.nn(chr)
    })
}

render! {
    TransitiveObjectProperty, self, f, ng, PTriple,
    {
       obj_prop_char(&self.0, f, ng, OWL::TransitiveProperty)
    }
}

render_to_node! {
    Variable, self, f, ng,
    {
        // We need to declare the variable here because there is no
        // DeclareVariable axiom which OWL Named types have.
        triple!{f, ng.escaped(&self.0), ng.nn(RDF::Type), ng.nn(SWRL::Variable)};
        Ok(
            ng.escaped(&self.0).into()
        )
    }
}

render! {
    DArgument, self, f, ng, PTerm,
    {
        match self{
            Self::Literal(l) => l.render(f, ng),
            Self::Variable(v) => v.render(f, ng).map(|v| v.into()),
        }
    }
}

render_to_node! {
    IArgument, self, f, ng,
    {
        match self{
            Self::Individual(i) => i.render(f, ng),
            Self::Variable(v) => v.render(f, ng),
        }
    }
}

render_to_node! {
    Atom, self, f, ng,
    {
        match self {
            Self::BuiltInAtom{pred, args} => {
                let bn = ng.bn();
                let args_node = args.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::BuiltinAtom),
                    bn.clone(), ng.nn(SWRL::Builtin), pred,
                    bn.clone(), ng.nn(SWRL::Arguments), args_node
                );

                Ok(bn)
            }
            Self::ClassAtom{pred, arg} => {
                let bn = ng.bn();
                let class_node = pred.render(f, ng)?;
                let arg_node = arg.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::ClassAtom),
                    bn.clone(), ng.nn(SWRL::ClassPredicate), class_node,
                    bn.clone(), ng.nn(SWRL::Argument1), arg_node
                );

                Ok(bn)

            }
            Self::DataRangeAtom{pred, arg} => {
                let bn = ng.bn();

                let pred = pred.render(f, ng)?;
                let arg = arg.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::DataRangeAtom),
                    bn.clone(), ng.nn(SWRL::DataRange), pred,
                    bn.clone(), ng.nn(SWRL::Argument1), arg
                );

                Ok(bn)

            }
            Self::DataPropertyAtom{pred, args} => {
                let bn = ng.bn();

                let dp_node = pred.render(f, ng)?;
                let arg0_node = args.0.render(f, ng)?;
                let arg1_node = args.1.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::DatavaluedPropertyAtom),
                    bn.clone(), ng.nn(SWRL::PropertyPredicate), dp_node,
                    bn.clone(), ng.nn(SWRL::Argument1), arg0_node,
                    bn.clone(), ng.nn(SWRL::Argument2), arg1_node
                );

                Ok(bn)
            }
            Self::DifferentIndividualsAtom(arg1, arg2) => {
                let bn = ng.bn();
                let arg1_node = arg1.render(f, ng)?;
                let arg2_node = arg2.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::DifferentIndividualsAtom),
                    bn.clone(), ng.nn(SWRL::Argument1), arg1_node,
                    bn.clone(), ng.nn(SWRL::Argument2), arg2_node
                );

                Ok(bn)
            }
            Self::ObjectPropertyAtom{pred, args} => {
                let bn = ng.bn();

                let class_node = pred.render(f, ng)?;
                let arg0_node = args.0.render(f, ng)?;
                let arg1_node = args.1.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::IndividualPropertyAtom),
                    bn.clone(), ng.nn(SWRL::PropertyPredicate), class_node,
                    bn.clone(), ng.nn(SWRL::Argument1), arg0_node,
                    bn.clone(), ng.nn(SWRL::Argument2), arg1_node
                );

                Ok(bn)
            }
            Self::SameIndividualAtom(arg1, arg2) => {
                let bn = ng.bn();
                let arg1_node = arg1.render(f, ng)?;
                let arg2_node = arg2.render(f, ng)?;

                triples!(
                    f,
                    bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::SameIndividualAtom),
                    bn.clone(), ng.nn(SWRL::Argument1), arg1_node,
                    bn.clone(), ng.nn(SWRL::Argument2), arg2_node
                );

                Ok(bn)
            }
        }

    }
}

render! {
    Rule, self, f, ng, PTriple,
    {
        let bn = ng.bn();
        // An empty atom list is rdf:nil, which takes no type triple.
        let body_bn = if self.body.is_empty() {
            None
        } else {
            Some(render_vec_subject(&self.body, f, ng)?)
        };
        let head_bn = if self.head.is_empty() {
            None
        } else {
            Some(render_vec_subject(&self.head, f, ng)?)
        };

        let r = triple!(f, bn.clone(), ng.nn(RDF::Type), ng.nn(SWRL::Imp));

        for (pred, list) in [(SWRL::Body, body_bn), (SWRL::Head, head_bn)] {
            match list {
                Some(list) => {
                    triples!(
                        f,
                        bn.clone(), ng.nn(pred), list.clone(),
                        list, ng.nn(RDF::Type), ng.nn(SWRL::AtomList)
                    );
                }
                None => {
                    triples!(f, bn.clone(), ng.nn(pred), ng.nn(RDF::Nil));
                }
            }
        }

        Ok(r)
    }
}

render_triple! {
    DeclareClass, self, ng,
    ng.escaped(&self.0.0), ng.nn(RDF::Type), ng.nn(OWL::Class)
}

render_triple! {
    DeclareDatatype, self, ng,
    ng.escaped(&self.0.0), ng.nn(RDF::Type), ng.nn(RDFS::Datatype)
}

render_triple! {
    DeclareObjectProperty, self, ng,
    ng.escaped(&self.0.0), ng.nn(RDF::Type), ng.nn(OWL::ObjectProperty)
}

render_triple! {
    DeclareDataProperty, self, ng,
    ng.escaped(&self.0.0), ng.nn(RDF::Type), ng.nn(OWL::DatatypeProperty)
}

render_triple! {
    DeclareAnnotationProperty, self, ng,
    ng.escaped(&self.0.0), ng.nn(RDF::Type), ng.nn(OWL::AnnotationProperty)
}

render_triple! {
    DeclareNamedIndividual, self, ng,
    ng.escaped(&self.0.0), ng.nn(RDF::Type), ng.nn(OWL::NamedIndividual)
}

render! {
    SubClassOf, self, f, ng, PTriple,
    {
        let sub:PNamedOrBlankNode<_> = self.sub.render(f, ng)?;
        let obj:PTerm<_> = self.sup.render(f, ng)?.into();

        Ok(
            triple!(f,
                    sub,
                    ng.nn(RDFS::SubClassOf),
                    obj
            )
        )
    }
}

/// Render `components` into `formatter` one component at a time -- no
/// `ComponentMappedOntology` is materialized. `StreamComponent::Prefix`
/// items are ignored: unlike owx, `formatter`'s namespace table (if it
/// has one) is already fixed by the time it's passed in here, so there's
/// nothing left for a prefix to configure.
///
/// `Import`/`OntologyAnnotation` need the ontology node as the subject of
/// their triples, which isn't part of the component itself, so
/// `components` must yield any `OntologyID` with an IRI before them (the
/// same ordering `write` already guarantees). Without one, they are written
/// on a blank node.
///
/// In lax mode, declarations for any undeclared properties, and the types
/// of any undeclared classes in `EquivalentClasses`, are written after the
/// last component; memory grows with the number of distinct properties.
pub fn write_stream<A: ForIRI, AA: ForIndex<A>, F: RdfFormatter<A, W>, W: Write>(
    formatter: F,
    components: impl StreamOntology<A, AA>,
) -> Result<W, HornedError> {
    write_stream_with_config(formatter, components, RDFWriterConfiguration::default())
}

/// As [`write_stream`], but with an explicit [`RDFWriterConfiguration`].
pub fn write_stream_with_config<A: ForIRI, AA: ForIndex<A>, F: RdfFormatter<A, W>, W: Write>(
    mut formatter: F,
    components: impl StreamOntology<A, AA>,
    config: RDFWriterConfiguration,
) -> Result<W, HornedError> {
    let mut ng = NodeGenerator {
        lax: config.lax,
        ..NodeGenerator::default()
    };
    let mut ontology_node: Option<PNamedOrBlankNode<A>> = None;
    let mut usage = UndeclaredUsage::new();

    for item in components {
        let ac = match item? {
            StreamComponent::Component(ac) => ac,
            StreamComponent::Prefix(..) => continue,
        };
        let ac: &AnnotatedComponent<A> = ac.borrow();
        if ng.lax {
            usage.add(ac);
        }

        match &ac.component {
            Component::OntologyID(id) => {
                if let Some(iri) = &id.iri {
                    let node_iri = ng.escaped(iri);
                    triples!(
                        formatter,
                        node_iri.clone(),
                        ng.nn(RDF::Type),
                        ng.nn(OWL::Ontology)
                    );
                    if let Some(viri) = &id.viri {
                        triples!(
                            formatter,
                            node_iri,
                            ng.nn(OWL::VersionIRI),
                            ng.escaped(viri)
                        );
                    }
                    ontology_node = Some(ng.escaped(iri).into());
                }
            }
            Component::Import(imp) => {
                let node = stream_ontology_node(&mut formatter, &mut ng, &mut ontology_node)?;
                triples!(formatter, node, ng.nn(OWL::Imports), ng.escaped(&imp.0));
            }
            Component::OntologyAnnotation(oa) => {
                let node = stream_ontology_node(&mut formatter, &mut ng, &mut ontology_node)?;
                ng.keep_this_bn(node);
                oa.0.render(&mut formatter, &mut ng)?;
            }
            _ => ac.render(&mut formatter, &mut ng)?,
        }
    }

    if ng.lax {
        for cmp in usage.into_declarations() {
            AnnotatedComponent::from(cmp).render(&mut formatter, &mut ng)?;
        }
    }

    Ok(formatter.finish()?)
}

/// The node of the ontology header, writing a blank node header if there
/// is none yet.
fn stream_ontology_node<A: ForIRI, F: RdfFormatter<A, W>, W: Write>(
    f: &mut F,
    ng: &mut NodeGenerator<A>,
    node: &mut Option<PNamedOrBlankNode<A>>,
) -> Result<PNamedOrBlankNode<A>, HornedError> {
    if let Some(node) = node {
        return Ok(node.clone());
    }
    let bn = ng.bn();
    triples!(f, bn.clone(), ng.nn(RDF::Type), ng.nn(OWL::Ontology));
    *node = Some(bn.clone());
    Ok(bn)
}

#[cfg(test)]
mod test {

    use super::*;
    use crate::{model::Build, ontology::set::SetOntology};

    use horned_pretty_rdf::ox::WriterQuadSerializerAdaptor;
    use oxrdfio::RdfSerializer;
    use rstest::rstest;
    use std::path::PathBuf;
    // use std::collections::HashMap;

    // use std::fs::File;
    use std::{
        fs::File,
        io::{BufRead, BufReader, BufWriter},
        rc::Rc,
    };
    // use std::io::BufReader;
    // use std::io::BufWriter;

    fn read_ntriples_ok<R: BufRead>(bufread: &mut R) -> SetOntology<RcStr> {
        let build = Build::new_rc();
        let config = crate::io::RDFParserConfiguration {
            format: Some(oxrdfio::RdfFormat::NTriples),
            ..crate::io::ParserConfiguration::new(&build).into()
        };
        let r = crate::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(bufread, config);
        assert!(r.is_ok(), "Expected ontology, got failure:{:?}", r.err());
        let (o, incomplete) = r.ok().unwrap();
        let o: SetOntology<RcStr> = o.into();

        assert!(
            incomplete.is_complete(),
            "Read Not Complete: {incomplete:#?}"
        );
        o
    }

    fn read_ok<R: BufRead>(bufread: &mut R) -> SetOntology<RcStr> {
        read_ok_with(bufread, false)
    }

    fn read_ok_with<R: BufRead>(bufread: &mut R, lax: bool) -> SetOntology<RcStr> {
        let mut config: crate::io::RDFParserConfiguration<RcStr> = Default::default();
        config.common.lax = lax;
        let r = crate::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(bufread, config);
        assert!(r.is_ok(), "Expected ontology, got failure:{:?}", r.err());
        let (o, incomplete) = r.ok().unwrap();
        let o: SetOntology<RcStr> = o.into();

        assert!(
            incomplete.is_complete(),
            "Read Not Complete: {incomplete:#?}"
        );
        o
    }

    #[test]
    fn test_ont_rt() {
        let mut ont = ComponentMappedOntology::new_rc();
        let build = Build::new();

        let iri = build.iri("http://www.example.com/a".to_string());
        ont.insert(OntologyID {
            iri: Some(iri),
            viri: None,
        });

        let temp_file = tempfile::NamedTempFile::new().unwrap();
        let file = File::create(temp_file.path()).ok().unwrap();
        write(&mut BufWriter::new(file), &ont, None).ok().unwrap();

        let file = File::open(temp_file.path()).ok().unwrap();
        let ont2 = read_ok(&mut BufReader::new(file));

        assert_eq!(ont.i().the_ontology_id(), ont2.i().the_ontology_id());
    }

    #[test]
    fn disjoint_classes_with_three_members_round_trip() {
        // Disjointness is not transitive: a star of owl:disjointWith from
        // the first member would lose the pair between the other two.
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        let cs: Vec<ClassExpression<_>> = ["A", "B", "C"]
            .iter()
            .map(|n| ClassExpression::Class(b.class(format!("http://example.com/{n}"))))
            .collect();
        for c in &cs {
            if let ClassExpression::Class(c) = c {
                ont.insert(DeclareClass(c.clone()));
            }
        }
        ont.insert(DisjointClasses(cs));

        let mut buf = Vec::new();
        write(&mut buf, &ont, None).unwrap();
        let ont2 = read_ok(&mut BufReader::new(&buf[..]));

        let disjoint = |o: &SetOntology<RcStr>| -> Vec<Component<RcStr>> {
            o.iter()
                .filter(|c| matches!(c.component, Component::DisjointClasses(_)))
                .map(|c| c.component.clone())
                .collect()
        };
        let want: Vec<Component<RcStr>> = vec![
            DisjointClasses(vec![
                ClassExpression::Class(Build::new_rc().class("http://example.com/A")),
                ClassExpression::Class(Build::new_rc().class("http://example.com/B")),
                ClassExpression::Class(Build::new_rc().class("http://example.com/C")),
            ])
            .into(),
        ];
        assert_eq!(disjoint(&ont2), want);
    }

    #[test]
    fn write_merges_supplied_prefixes_with_the_fixed_set() {
        let ont = ComponentMappedOntology::new_rc();
        let mut mapping = PrefixMapping::default();
        mapping.add_prefix("eg", "http://example.com/eg#").unwrap();

        let mut buf = Vec::new();
        write(&mut buf, &ont, Some(&mapping)).unwrap();
        let s = String::from_utf8(buf).unwrap();

        assert!(s.contains("xmlns:eg=\"http://example.com/eg#\""));
        assert!(s.contains("xmlns:owl=\"http://www.w3.org/2002/07/owl#\""));
    }

    #[test]
    fn write_with_default_prefix_produces_rereadable_xml() {
        // A `PrefixMapping` with an empty/default prefix (e.g. from an OWX
        // source whose root `xmlns="..."` is the ontology's own namespace)
        // used to be written verbatim as an `xmlns:="..."` attribute --
        // invalid XML -- and any entity actually falling under that default
        // namespace got a malformed `<:LocalName>` element tag. Both broke
        // reread with "Unknown prefix :".
        let b = Build::new_rc();
        let mut mapping = PrefixMapping::default();
        mapping.add_prefix("", "http://example.com/eg#").unwrap();

        let mut ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
            ComponentMappedOntology::new_rc();
        ont.insert(DeclareClass(b.class("http://example.com/eg#A")));
        ont.insert(DeclareClass(b.class("http://example.com/eg#B")));
        ont.insert(SubClassOf {
            sub: ClassExpression::Class(b.class("http://example.com/eg#A")),
            sup: ClassExpression::Class(b.class("http://example.com/eg#B")),
        });

        let mut buf = Vec::new();
        write(&mut buf, &ont, Some(&mapping)).unwrap();
        let s = String::from_utf8(buf.clone()).unwrap();

        assert!(
            !s.contains("xmlns:=\""),
            "must not emit an invalid xmlns:= declaration, got:\n{s}"
        );
        assert!(
            !s.contains("<:"),
            "must not emit a malformed <:LocalName> element, got:\n{s}"
        );

        let ont2 = read_ok(&mut buf.as_slice());
        assert_eq!(
            ont2.iter().count(),
            3,
            "expected all inserted components to survive reread, got:\n{s}"
        );
    }

    fn roundtrip(ont: &str) -> (SetOntology<RcStr>, SetOntology<RcStr>) {
        roundtrip_with(ont, false)
    }

    fn roundtrip_with(ont: &str, lax: bool) -> (SetOntology<RcStr>, SetOntology<RcStr>) {
        let ont_orig = read_ok_with(&mut ont.as_bytes(), lax);
        let temp_file = tempfile::NamedTempFile::new().unwrap();

        let file = File::create(temp_file.path()).ok().unwrap();
        let mut buf_writer = BufWriter::new(&file);

        let amo: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
            ont_orig.clone().into();
        write(&mut buf_writer, &amo, None).ok().unwrap();
        buf_writer.flush().ok();

        let file = File::open(temp_file.path()).ok().unwrap();
        let ont_round = read_ok_with(&mut BufReader::new(&file), lax);

        (ont_orig, ont_round)
    }

    fn assert_round(ont: &str) -> (SetOntology<RcStr>, SetOntology<RcStr>) {
        let (ont_orig, ont_round) = roundtrip(ont);

        println!("ont_orig\n{ont_orig:#?}");
        println!("ont_round\n{ont_round:#?}");
        assert_eq!(ont_orig, ont_round);

        (ont_orig, ont_round)
    }

    #[rstest]
    fn roundtrip_rdf(#[files("src/ont/owl-rdf/*.owl")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();
        assert_round(resource);
    }

    /// The writer does not keep every label, so anonymous individuals
    /// compare up to renaming.
    #[rstest]
    fn roundtrip_rdf_ambiguous(#[files("src/ont/owl-rdf/ambiguous/*.owl")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();
        let (ont_orig, ont_round) = roundtrip_with(resource, true);
        crate::normalize::normalize_and_assert_eq(
            ont_orig.into_iter().collect(),
            ont_round.into_iter().collect(),
        );
    }

    /// Pipes owx's `read_to_stream` straight into rdf's `write_stream` --
    /// no `ComponentMappedOntology` materialized on either side -- and
    /// checks the result reads back the same as a plain owx `read`.
    #[rstest]
    fn owx_streamed_into_rdf_streamed(#[files("src/ont/owl-xml/*.owx")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();
        let b = Build::new_rc();

        let (ont_direct, _): (SetOntology<RcStr>, _) = crate::io::owx::reader::read(
            &mut resource.as_bytes(),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap();

        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(Vec::new()),
        );
        let streamed = crate::io::owx::reader::read_to_stream(
            resource.as_bytes(),
            crate::io::ParserConfiguration::new(&b),
        );
        let out = write_stream(formatter, streamed).unwrap();

        let ont_via_rdf = read_ntriples_ok(&mut &out[..]);

        // Anonymous individuals aren't required to keep their nodeID label
        // across an RDF round trip -- a blank node written without a label
        // is numbered when read. Compare up to renaming rather than
        // requiring exact label equality.
        crate::normalize::normalize_and_assert_eq(
            ont_direct.into_iter().collect(),
            ont_via_rdf.into_iter().collect(),
        );
    }

    /// `Prefix` items in the stream are ignored (the formatter's namespace
    /// table, if any, is already fixed) -- confirm a stream that includes
    /// one still writes and rereads correctly rather than erroring.
    #[test]
    fn write_stream_ignores_prefix_items() {
        let b = Build::new_rc();
        let iri = b.iri("http://www.example.com/a");
        let ac = AnnotatedComponent {
            component: DeclareClass(Class(iri)).into(),
            ann: Default::default(),
        };

        let items: Vec<crate::io::Result<StreamComponent<AnnotatedComponent<RcStr>>>> = vec![
            Ok(StreamComponent::Prefix(
                "eg".to_string(),
                "http://example.com/eg#".to_string(),
            )),
            Ok(StreamComponent::Component(ac)),
        ];

        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(Vec::new()),
        );
        let out = write_stream(formatter, items.into_iter()).unwrap();

        let ont = read_ntriples_ok(&mut &out[..]);
        assert!(
            ont.iter()
                .any(|ac| matches!(&ac.component, Component::DeclareClass(_))),
            "expected the declared class to survive the round trip, got: {ont:#?}"
        );
    }

    // The OWL API writes this ontology as two blank nodes, so there is no
    // bubo fixture for it.
    fn anonymous_annotated_ontology() -> Vec<AnnotatedComponent<RcStr>> {
        let b = Build::new_rc();
        let comment = |text: &str, ann: AnnotationSet<RcStr>| Annotation {
            ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment"),
            av: Literal::Simple {
                literal: text.to_string(),
            }
            .into(),
            ann,
        };
        let nested = AnnotationSet::from([comment("nested", AnnotationSet::new())]);
        vec![
            OntologyAnnotation(comment("annotated", nested)).into(),
            OntologyAnnotation(comment("plain", AnnotationSet::new())).into(),
            Import(b.iri("http://www.example.com/import")).into(),
            DeclareClass(b.class("http://www.example.com/A")).into(),
        ]
    }

    #[rstest]
    fn anonymous_ontology_annotations_round_trip(
        #[values(
            oxrdfio::RdfFormat::RdfXml,
            oxrdfio::RdfFormat::Turtle,
            oxrdfio::RdfFormat::NTriples
        )]
        format: oxrdfio::RdfFormat,
        #[values(false, true)] streaming: bool,
    ) {
        let want: SetOntology<RcStr> = anonymous_annotated_ontology().into_iter().collect();

        let out = if streaming {
            let formatter = WriterQuadSerializerAdaptor::new(
                RdfSerializer::from_format(format).for_writer(Vec::new()),
            );
            let items = anonymous_annotated_ontology()
                .into_iter()
                .map(|c| Ok(StreamComponent::Component(c)));
            write_stream::<RcStr, AnnotatedComponent<RcStr>, _, _>(formatter, items).unwrap()
        } else {
            let amo: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
                want.clone().into();
            let mut buf = Vec::new();
            write_to_rdf_format(&mut buf, &amo, format.file_extension()).unwrap();
            buf
        };

        let build = Build::new_rc();
        let config = crate::io::RDFParserConfiguration {
            format: Some(format),
            ..crate::io::ParserConfiguration::new(&build).into()
        };
        let (got, incomplete) = crate::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut &out[..],
            config,
        )
        .unwrap();

        assert!(incomplete.is_complete(), "{incomplete:#?}");
        assert_eq!(SetOntology::from(got), want);
    }

    #[cfg(test)]
    mod bubo_test {
        use crate::io::rdf::writer::test::*;
        use crate::io::rdf::writer::write;

        use std::path::Path;

        fn parse_then_output(in_file: &Path, out: &mut dyn std::io::Write) {
            let ont = &slurp::read_all_to_string(in_file).unwrap();
            let ont_orig = read_ok(&mut ont.as_bytes());

            let amo: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
                ont_orig.into();

            write(out, &amo, None).ok().unwrap();
        }

        #[test]
        fn reparse_rdf() -> Result<(), Box<dyn std::error::Error>> {
            crate::io::tests::run_bubo_reparse("owl-rdf", parse_then_output)
        }
    }

    #[test]
    fn test_turtle() {
        let rdfont = r#"
<?xml version="1.0"?>
<rdf:RDF xmlns="http://www.example.com/iri#"
     xml:base="http://www.example.com/iri"
     xmlns:o="http://www.example.com/iri#"
     xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
     xmlns:xml="http://www.w3.org/XML/1998/namespace"
     xmlns:xsd="http://www.w3.org/2001/XMLSchema#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#">
    <owl:Ontology rdf:about="http://www.example.com/iri">
        <owl:versionIRI rdf:resource="http://www.example.com/viri"/>
    </owl:Ontology>
    <owl:Class rdf:about="http://www.example.com/iri#C"/>
</rdf:RDF>
"#;
        let ont = read_ok(&mut rdfont.as_bytes());
        let sink = vec![];

        let cmo: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = ont.into();

        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(sink),
        );

        let w = write_to_rdf_formatter(&cmo, formatter).unwrap();

        let out = String::from_utf8(w).unwrap();
        assert_eq!(
            out,
            r#"<http://www.example.com/iri> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/2002/07/owl#Ontology> .
<http://www.example.com/iri> <http://www.w3.org/2002/07/owl#versionIRI> <http://www.example.com/viri> .
<http://www.example.com/iri#C> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/2002/07/owl#Class> .
"#
        );
    }

    #[test]
    fn iri_with_rfc3987_invalid_chars_round_trips_in_strict_mode() {
        // Real-world ontologies (e.g. corpus file `MCCL`, see issue #232) can
        // contain IRIs with characters, like `[` and `]`, that are never
        // legal unescaped in an IRI per RFC 3987. horned-owl's OWL/XML
        // reader is lenient and accepts such text verbatim, so the writer
        // must percent-encode it to produce valid, rereadable RDF/XML.
        //
        // The escaping scan this needs is a measurable write-performance
        // cost (#280), so it's gated behind strict mode rather than always
        // on; lax mode (the default) skips it, matching pre-#232 (fast)
        // behaviour, and so does not give this guarantee -- see
        // `iri_with_rfc3987_invalid_chars_is_not_escaped_in_lax_mode` below.
        //
        // Note the recovered IRI is percent-encoded (`%5B`/`%5D`) rather
        // than byte-identical to the original raw `[`/`]` text -- that's
        // expected and correct: `[`/`]` are gen-delims, so a compliant IRI
        // reader must not silently decode their percent-encoded form back
        // to the literal bracket, as that would change the IRI's syntactic
        // structure. What matters is that the reread no longer fails.
        let b = Build::new_rc();
        let mut ont_orig = SetOntology::new_rc();
        ont_orig.insert(DeclareClass(Class(
            b.iri("http://example.com/o#KB-CH[R]-8-5Cell"),
        )));

        let amo: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = ont_orig.into();
        let mut buf = Vec::new();
        write_with_config(&mut buf, &amo, None, RDFWriterConfiguration { lax: false })
            .expect("write should not fail on an invalid-IRI-char class");

        let ont_round = read_ok(&mut &buf[..]);
        let expected_class = Class(b.iri("http://example.com/o#KB-CH%5BR%5D-8-5Cell"));
        assert!(
            ont_round.iter().any(|ac| matches!(
                &ac.component,
                Component::DeclareClass(DeclareClass(c)) if *c == expected_class
            )),
            "rereading the written RDF/XML should recover the class declaration \
             (percent-encoded), got: {ont_round:#?}"
        );
    }

    fn undeclared_property_ontology()
    -> ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> {
        let b = Build::new_rc();
        let mut ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
            ComponentMappedOntology::new_rc();
        let a = b.class("http://example.com/o#A");
        ont.insert(DeclareClass(a.clone()));
        ont.insert(SubClassOf {
            sub: ClassExpression::Class(a.clone()),
            sup: ClassExpression::ObjectSomeValuesFrom {
                ope: b.object_property("http://example.com/o#op").into(),
                bce: Box::new(ClassExpression::Class(a.clone())),
            },
        });
        ont.insert(SubClassOf {
            sub: ClassExpression::Class(a.clone()),
            sup: ClassExpression::DataHasValue {
                dp: b.data_property("http://example.com/o#dp"),
                l: Literal::Simple {
                    literal: "x".to_string(),
                },
            },
        });
        for ap in ["note", "op"] {
            ont.insert(AnnotationAssertion {
                subject: AnnotationSubject::IRI(a.0.clone()),
                ann: Annotation {
                    ap: b.annotation_property(format!("http://example.com/o#{ap}")),
                    av: AnnotationValue::Literal(Literal::Simple {
                        literal: "v".to_string(),
                    }),
                    ann: Default::default(),
                },
            });
        }
        ont
    }

    #[test]
    fn lax_write_declares_undeclared_properties_by_usage() {
        let ont = undeclared_property_ontology();
        let mut buf = Vec::new();
        write_with_config(&mut buf, &ont, None, RDFWriterConfiguration { lax: true }).unwrap();
        // The pun leaves the literal assertion on `op` unread, so read it back
        // in lax mode and ignore what is incomplete.
        let build = Build::new_rc();
        let mut common = crate::io::ParserConfiguration::new(&build);
        common.lax = true;
        let (round, _): (
            crate::io::ConcreteRDFOntology<RcStr, Rc<AnnotatedComponent<RcStr>>>,
            _,
        ) = crate::io::rdf::reader::read(&mut &buf[..], common.into()).unwrap();
        let round: SetOntology<RcStr> = round.into();
        let declared = |iri: &str| {
            round.iter().any(|ac| match &ac.component {
                Component::DeclareObjectProperty(d) => d.0.0.as_ref() == iri,
                _ => false,
            })
        };
        assert!(declared("http://example.com/o#op"));
        assert!(round.iter().any(|ac| matches!(
            &ac.component,
            Component::DeclareDataProperty(d) if d.0.0.as_ref() == "http://example.com/o#dp"
        )));
        assert!(round.iter().any(|ac| matches!(
            &ac.component,
            Component::DeclareAnnotationProperty(d) if d.0.0.as_ref() == "http://example.com/o#note"
        )));
        // Used as both object and annotation property, the object property wins.
        assert!(!round.iter().any(|ac| matches!(
            &ac.component,
            Component::DeclareAnnotationProperty(d) if d.0.0.as_ref() == "http://example.com/o#op"
        )));
    }

    fn stream_undeclared_property_subclassof(lax: bool) -> Vec<u8> {
        let b = Build::new_rc();
        let a = b.class("http://example.com/o#A");
        let items: Vec<crate::io::Result<StreamComponent<AnnotatedComponent<RcStr>>>> = vec![
            Ok(StreamComponent::Component(DeclareClass(a.clone()).into())),
            Ok(StreamComponent::Component(
                SubClassOf {
                    sub: ClassExpression::Class(a.clone()),
                    sup: ClassExpression::ObjectSomeValuesFrom {
                        ope: b.object_property("http://example.com/o#op").into(),
                        bce: Box::new(ClassExpression::Class(a)),
                    },
                }
                .into(),
            )),
        ];
        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::RdfXml).for_writer(Vec::new()),
        );
        write_stream_with_config(formatter, items.into_iter(), RDFWriterConfiguration { lax })
            .unwrap()
    }

    #[rstest]
    fn lax_stream_declares_undeclared_properties(#[values(false, true)] strict_reader: bool) {
        let out = stream_undeclared_property_subclassof(true);
        let round = read_ok_with(&mut &out[..], !strict_reader);
        assert!(round.iter().any(|ac| matches!(
            &ac.component,
            Component::DeclareObjectProperty(d) if d.0.0.as_ref() == "http://example.com/o#op"
        )));
        assert!(
            round
                .iter()
                .any(|ac| ac.component.kind() == ComponentKind::SubClassOf)
        );
    }

    #[test]
    fn strict_stream_does_not_declare_undeclared_properties() {
        let out = String::from_utf8(stream_undeclared_property_subclassof(false)).unwrap();
        assert!(!out.contains("ObjectProperty"), "{out}");
    }

    #[test]
    fn strict_write_does_not_declare_undeclared_properties() {
        let ont = undeclared_property_ontology();
        let mut buf = Vec::new();
        write_with_config(&mut buf, &ont, None, RDFWriterConfiguration { lax: false }).unwrap();
        let s = String::from_utf8(buf).unwrap();
        assert!(!s.contains("ObjectProperty"), "{s}");
        assert!(!s.contains("DatatypeProperty"), "{s}");
        assert!(!s.contains("AnnotationProperty"), "{s}");
    }

    // The OWL API declares every class it uses, so there is no bubo fixture
    // for these.
    #[rstest]
    fn lax_write_types_undeclared_equivalent_classes(#[values(false, true)] streaming: bool) {
        let b = Build::new_rc();
        let class = |n: &str| b.class(format!("http://example.com/{n}"));
        let axiom: AnnotatedComponent<RcStr> = EquivalentClasses(vec![
            class("A").into(),
            class("B").into(),
            b.class("http://www.w3.org/2002/07/owl#Thing").into(),
        ])
        .into();

        let out = if streaming {
            let formatter = WriterQuadSerializerAdaptor::new(
                RdfSerializer::from_format(oxrdfio::RdfFormat::RdfXml).for_writer(Vec::new()),
            );
            let items = std::iter::once(Ok(StreamComponent::Component(axiom)));
            write_stream::<RcStr, AnnotatedComponent<RcStr>, _, _>(formatter, items).unwrap()
        } else {
            let mut ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
                ComponentMappedOntology::new_rc();
            ont.insert(axiom);
            let mut buf = Vec::new();
            write(&mut buf, &ont, None).unwrap();
            buf
        };

        // The three members come back as pairs.
        let round = read_ok(&mut &out[..]);
        let count = |kind: ComponentKind| {
            round
                .iter()
                .filter(|ac| ac.component.kind() == kind)
                .count()
        };
        assert_eq!(count(ComponentKind::EquivalentClasses), 2);
        assert_eq!(count(ComponentKind::DeclareClass), 2);
    }

    #[test]
    fn strict_write_does_not_type_undeclared_equivalent_classes() {
        let b = Build::new_rc();
        let mut ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
            ComponentMappedOntology::new_rc();
        ont.insert(EquivalentClasses(vec![
            b.class("http://example.com/A").into(),
            b.class("http://example.com/B").into(),
        ]));
        let mut buf = Vec::new();
        write_with_config(&mut buf, &ont, None, RDFWriterConfiguration { lax: false }).unwrap();
        let s = String::from_utf8(buf).unwrap();
        assert!(!s.contains("owl:Class"), "{s}");
    }

    #[test]
    fn iri_with_rfc3987_invalid_chars_is_not_escaped_in_lax_mode() {
        // The flip side of `iri_with_rfc3987_invalid_chars_round_trips_in_strict_mode`:
        // lax mode (the default, see #280) writes the IRI out as-is, so the
        // bytes survive unescaped rather than being percent-encoded.
        let b = Build::new_rc();
        let mut ont_orig = SetOntology::new_rc();
        ont_orig.insert(DeclareClass(Class(
            b.iri("http://example.com/o#KB-CH[R]-8-5Cell"),
        )));

        let amo: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> = ont_orig.into();
        let mut buf = Vec::new();
        write(&mut buf, &amo, None).expect("write should not fail on an invalid-IRI-char class");

        let written = String::from_utf8(buf).unwrap();
        assert!(
            written.contains("http://example.com/o#KB-CH[R]-8-5Cell"),
            "lax mode should write the IRI unescaped, got: {written}"
        );
    }

    // Regression test for https://github.com/phillord/horned-owl/issues/251:
    // a `_:`-prefixed anonymous individual (see `nodeid_attr_value` in
    // horned-pretty-rdf) referenced more than once, forcing an explicit
    // `rdf:nodeID` attribute.
    #[test]
    fn shared_anonymous_individual_with_underscore_prefix_round_trips() {
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        let anon = b.anon("_:genid1");
        ont.insert(ObjectPropertyAssertion {
            ope: b.object_property("http://example.com/p1").into(),
            from: b.named_individual("http://example.com/s1").into(),
            to: anon.clone().into(),
        });
        ont.insert(ObjectPropertyAssertion {
            ope: b.object_property("http://example.com/p2").into(),
            from: b.named_individual("http://example.com/s2").into(),
            to: anon.into(),
        });

        let mut buf = Vec::new();
        write(&mut buf, &ont, None).expect("write should not fail");
        let s = String::from_utf8(buf.clone()).unwrap();
        assert!(
            !s.contains("nodeID=\"_:"),
            "rdf:nodeID must never contain a colon, got:\n{s}"
        );

        // The written output must be re-readable -- this is the actual
        // horned-roundtrip failure mode this test guards against. (Not
        // using `read_ok` here: it also asserts the parse is *complete* in
        // the OWL-axiom-mapping sense, which is a separate concern from
        // this test -- a bare shared blank node with no type declaration
        // isn't guaranteed to map back to a recognised axiom shape. What
        // matters here is that the RDF/XML syntax itself is valid.)
        let b = crate::model::Build::new_rc();
        let result = crate::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut &buf[..],
            crate::io::ParserConfiguration::new(&b).into(),
        );
        assert!(
            result.is_ok(),
            "written RDF/XML must be syntactically valid to reread, got: {:?}",
            result.err()
        );
    }

    // The labels are the point, and the OWL API replaces them, so there is
    // no bubo fixture.
    #[rstest]
    fn anonymous_individual_label_does_not_meet_structure_node(
        #[values("bn1", "_:bn1", "hobn1", "_:hobn1")] label: &str,
        #[values(
            oxrdfio::RdfFormat::RdfXml,
            oxrdfio::RdfFormat::Turtle,
            oxrdfio::RdfFormat::NTriples
        )]
        format: oxrdfio::RdfFormat,
        #[values(false, true)] streaming: bool,
    ) {
        let b = Build::new_rc();
        let class = |n: &str| b.class(format!("http://example.com/{n}"));
        let property = b.object_property("http://example.com/p");
        let axioms: Vec<AnnotatedComponent<RcStr>> = vec![
            DeclareClass(class("A")).into(),
            DeclareClass(class("B")).into(),
            DeclareClass(class("C")).into(),
            DeclareObjectProperty(property.clone()).into(),
            SubClassOf {
                sub: class("A").into(),
                sup: ClassExpression::ObjectSomeValuesFrom {
                    ope: property.into(),
                    bce: Box::new(class("B").into()),
                },
            }
            .into(),
            ClassAssertion {
                ce: class("C").into(),
                i: b.anon(label).into(),
            }
            .into(),
        ];

        let out = if streaming {
            let formatter = WriterQuadSerializerAdaptor::new(
                RdfSerializer::from_format(format).for_writer(Vec::new()),
            );
            let items = axioms
                .clone()
                .into_iter()
                .map(|c| Ok(StreamComponent::Component(c)));
            write_stream::<RcStr, AnnotatedComponent<RcStr>, _, _>(formatter, items).unwrap()
        } else {
            let ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
                axioms.iter().cloned().collect();
            let mut buf = Vec::new();
            write_to_rdf_format(&mut buf, &ont, format.file_extension()).unwrap();
            buf
        };

        let build = Build::new_rc();
        let config = crate::io::RDFParserConfiguration {
            format: Some(format),
            ..crate::io::ParserConfiguration::new(&build).into()
        };
        let (got, incomplete) = crate::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut &out[..],
            config,
        )
        .unwrap();

        assert!(incomplete.is_complete(), "{incomplete:#?}");
        crate::normalize::normalize_and_assert_eq(
            SetOntology::from(got).into_iter().collect(),
            axioms
                .into_iter()
                .collect::<SetOntology<_>>()
                .into_iter()
                .collect(),
        );
    }

    // An ontology with no IRI still has ontology annotations and imports;
    // they hang off a blank node owl:Ontology.
    #[test]
    fn anonymous_ontology_annotations_and_imports_round_trip() {
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        ont.insert(Import(b.iri("http://example.com/imported")));
        ont.insert(OntologyAnnotation(Annotation {
            ap: AnnotationProperty(b.iri("http://example.com/p")),
            av: Literal::Simple {
                literal: "anon".to_string(),
            }
            .into(),
            ann: Default::default(),
        }));

        let mut buf = Vec::new();
        write(&mut buf, &ont, None).expect("write should not fail");

        let b = Build::new_rc();
        let (back, incomplete) = crate::io::rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(
            &mut &buf[..],
            crate::io::ParserConfiguration::new(&b).into(),
        )
        .unwrap();
        assert!(incomplete.is_complete());
        let back: ComponentMappedOntology<RcStr, RcAnnotatedComponent> = back.into();

        assert_eq!(back.i().ontology_annotation().count(), 1);
        assert_eq!(back.i().import().count(), 1);
        assert!(back.i().the_ontology_id_or_default().iri.is_none());
    }

    // The OWL API loses most of these assertions when it writes RDF, so there
    // is no bubo fixture for them.
    #[rstest]
    fn anonymous_individual_cycles_round_trip(#[values(false, true)] streaming: bool) {
        let b: Build<RcStr> = Build::new_rc();
        let p = b.object_property("http://www.example.com/p");
        let assertion = |from: &str, to: &str| -> AnnotatedComponent<RcStr> {
            ObjectPropertyAssertion {
                ope: p.clone().into(),
                from: b.anon(from).into(),
                to: b.anon(to).into(),
            }
            .into()
        };
        let mut want: Vec<AnnotatedComponent<RcStr>> =
            vec![DeclareObjectProperty(p.clone()).into()];
        // Cycles of one, two and three nodes
        for (from, to) in [("a", "a"), ("b", "c"), ("c", "b")] {
            want.push(assertion(from, to));
        }
        for (from, to) in [("d", "e"), ("e", "f"), ("f", "d")] {
            want.push(assertion(from, to));
        }
        // A cycle which passes through a class expression and its list
        want.push(
            ClassAssertion {
                ce: ClassExpression::ObjectOneOf(vec![b.anon("g").into()]),
                i: b.anon("g").into(),
            }
            .into(),
        );

        let formatter = PrettyRdfXmlFormatter::new(
            Vec::new(),
            ChunkedRdfXmlFormatterConfig::all().prefix(indexmap![
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#".to_string() => "rdf".to_string(),
                "http://www.w3.org/2002/07/owl#".to_string() => "owl".to_string()
            ]),
        )
        .unwrap();
        let out = if streaming {
            write_stream(
                formatter,
                want.clone()
                    .into_iter()
                    .map(|ac| Ok(StreamComponent::Component(ac))),
            )
            .unwrap()
        } else {
            let ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
                want.clone().into_iter().collect();
            write_to_rdf_formatter(&ont, formatter).unwrap()
        };

        // Labels are not kept, so check that the assertions join up as before.
        let got: Vec<_> = read_ok(&mut out.as_slice()).into_iter().collect();
        assert_eq!(got.len(), want.len(), "{}", String::from_utf8_lossy(&out));
        assert_eq!(cycle_lengths(&got), [1, 2, 2, 3, 3, 3]);
        assert!(got.iter().any(|ac| matches!(
            &ac.component,
            Component::ClassAssertion(ClassAssertion {
                ce: ClassExpression::ObjectOneOf(members),
                i,
            }) if members == std::slice::from_ref(i)
        )));
    }

    /// For each node of an object property assertion between anonymous
    /// individuals, the number of assertions to follow to return to it.
    fn cycle_lengths(components: &[AnnotatedComponent<RcStr>]) -> Vec<usize> {
        let next: std::collections::HashMap<_, _> = components
            .iter()
            .filter_map(|ac| match &ac.component {
                Component::ObjectPropertyAssertion(ope) => Some((&ope.from, &ope.to)),
                _ => None,
            })
            .collect();
        let mut lengths: Vec<_> = next
            .keys()
            .map(|&start| {
                let mut node = next[start];
                let mut n = 1;
                while node != start && n <= next.len() {
                    node = next[node];
                    n += 1;
                }
                n
            })
            .collect();
        lengths.sort();
        lengths
    }

    // A key without properties is not valid OWL 2, so there is no bubo
    // fixture for it.
    #[rstest]
    fn empty_key_lax_vs_strict(
        #[values(false, true)] lax: bool,
        #[values(false, true)] named: bool,
    ) {
        let b: Build<RcStr> = Build::new_rc();
        let a: ClassExpression<RcStr> = b.class("http://www.example.com/A").into();
        let ce = if named {
            a
        } else {
            ClassExpression::ObjectIntersectionOf(vec![
                a,
                b.class("http://www.example.com/B").into(),
            ])
        };
        let mut ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
            ComponentMappedOntology::new_rc();
        ont.insert(HasKey { ce, vpe: vec![] });

        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(Vec::new()),
        );
        let out =
            write_to_rdf_formatter_with_config(&ont, formatter, RDFWriterConfiguration { lax })
                .unwrap();
        let out = String::from_utf8(out).unwrap();

        let key = "<http://www.w3.org/2002/07/owl#hasKey> \
                   <http://www.w3.org/1999/02/22-rdf-syntax-ns#nil> .";
        assert_eq!(out.contains(key), lax, "{out}");
        assert_eq!(out.is_empty(), !lax, "{out}");
    }

    #[test]
    fn empty_list_is_written_as_nil() {
        let b: Build<RcStr> = Build::new_rc();
        let mut ont: ComponentMappedOntology<RcStr, Rc<AnnotatedComponent<RcStr>>> =
            ComponentMappedOntology::new_rc();
        // One list of class expressions and one of individuals
        for sup in
            [ClassExpression::ObjectIntersectionOf(vec![]), ClassExpression::ObjectOneOf(vec![])]
        {
            ont.insert(SubClassOf {
                sub: b.class("http://www.example.com/A").into(),
                sup,
            });
        }

        let mut out = Vec::new();
        write(&mut out, &ont, None).unwrap();
        let out = String::from_utf8(out).unwrap();
        assert_eq!(out.matches("rdf-syntax-ns#nil").count(), 2, "{out}");
    }

    #[test]
    fn single_member_different_individuals_does_not_panic() {
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        ont.insert(DifferentIndividuals(vec![Individual::Named(
            NamedIndividual(b.iri("http://example.org/a")),
        )]));
        let sink = Vec::new();
        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(sink),
        );
        // Should not panic; writes owl:AllDifferent with a single-element list (matching OWL-API behaviour)
        let out = write_to_rdf_formatter(&ont, formatter).unwrap();
        assert!(!out.is_empty());
    }

    #[test]
    fn single_member_different_individuals_dropped_in_strict_mode() {
        // https://github.com/phillord/horned-owl/issues/214
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        ont.insert(DifferentIndividuals(vec![Individual::Named(
            NamedIndividual(b.iri("http://example.org/a")),
        )]));
        let sink = Vec::new();
        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(sink),
        );
        let out = write_to_rdf_formatter_with_config(
            &ont,
            formatter,
            RDFWriterConfiguration { lax: false },
        )
        .unwrap();
        assert!(out.is_empty());
    }

    #[test]
    fn single_member_disjoint_object_properties_lax_vs_strict() {
        // The same members() helper backs DisjointObjectProperties (and
        // DisjointDataProperties) as DifferentIndividuals, so the lax/strict
        // split applies uniformly (#214).
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        ont.insert(DisjointObjectProperties(vec![
            ObjectProperty(b.iri("http://example.org/p")).into(),
        ]));

        let lax_sink = Vec::new();
        let lax_formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(lax_sink),
        );
        let lax_out = write_to_rdf_formatter(&ont, lax_formatter).unwrap();
        assert!(!lax_out.is_empty());

        let strict_sink = Vec::new();
        let strict_formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(strict_sink),
        );
        let strict_out = write_to_rdf_formatter_with_config(
            &ont,
            strict_formatter,
            RDFWriterConfiguration { lax: false },
        )
        .unwrap();
        assert!(strict_out.is_empty());
    }

    #[test]
    fn unqualified_data_cardinality_written_unqualified() {
        // https://github.com/phillord/horned-owl/issues/344
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::new_rc();
        for (n, qualified) in [(1, false), (2, true)] {
            let dr: DataRange<RcStr> = if qualified {
                b.datatype("http://www.w3.org/2001/XMLSchema#integer")
                    .into()
            } else {
                b.datatype(crate::vocab::OWL2Datatype::Literal).into()
            };
            ont.insert(SubClassOf {
                sub: b.class(format!("http://example.org/C{n}")).into(),
                sup: ClassExpression::DataExactCardinality {
                    n,
                    dp: b.data_property("http://example.org/dp"),
                    dr,
                },
            });
        }
        let formatter = WriterQuadSerializerAdaptor::new(
            RdfSerializer::from_format(oxrdfio::RdfFormat::NTriples).for_writer(Vec::new()),
        );
        let out = write_to_rdf_formatter(&ont, formatter).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert_eq!(text.matches("owl#cardinality>").count(), 1, "{text}");
        assert_eq!(
            text.matches("owl#qualifiedCardinality>").count(),
            1,
            "{text}"
        );
        assert_eq!(text.matches("owl#onDataRange>").count(), 1, "{text}");
    }
}
