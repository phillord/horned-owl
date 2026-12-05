use curie::PrefixMapping;

use crate::error::HornedError;
use crate::io::ofn::reader::lex::pn_local;
use crate::io::{StreamComponent, StreamOntology};
use crate::model::*;
use crate::ontology::component_mapped::ComponentMappedOntology;
use crate::ontology::indexed::ForIndex;
use crate::vocab::Namespace::*;

use quick_xml::Writer;
use quick_xml::events::BytesDecl;
use quick_xml::events::BytesEnd;
use quick_xml::events::BytesStart;
use quick_xml::events::BytesText;
use quick_xml::events::Event;

use std::collections::BTreeSet;
use std::io::Write as StdWrite;

/// Write a `ComponentMappedOntology` to `write`, using the given
/// `PrefixMapping`.
///
/// The ontology is written in OWL
/// [XML](https://www.w3.org/TR/owl2-xml-serialization/) syntax. A caller
/// holding some other `Ontology` implementation should collect it into a
/// `ComponentMappedOntology` first (`ont.iter().cloned().collect()`, or
/// `ont.into_iter().collect()` if `ont` doesn't need to be kept).
pub fn write<A: ForIRI, AA: ForIndex<A>, W: StdWrite>(
    write: W,
    ont: &ComponentMappedOntology<A, AA>,
    mapping: Option<&PrefixMapping>,
) -> Result<W, HornedError> {
    let default_mapper = PrefixMapping::default();
    let mapping = mapping.unwrap_or(&default_mapper);

    let id = ont.i().the_ontology_id_or_default();
    let id_item: StreamComponent<AA> =
        StreamComponent::Component(AnnotatedComponent::new(id, Default::default()).into());

    write_stream(
        write,
        std::iter::once(Ok(id_item))
            .chain(crate::io::prefix_stream(mapping))
            .chain(crate::io::component_stream(ont)),
    )
}

/// Write `components` as an OWL/XML `<Ontology>...</Ontology>` document.
///
/// `write_stream` puts specific demands on the ordering of `components`
/// and cannot guarantee correct output if these are not met: the
/// `OntologyID` must come first, then `Prefix`es, then every other
/// component. Other components are written in the same order given. Use
/// [`write`] instead if this ordering can't be guaranteed.
pub fn write_stream<A: ForIRI, AA: ForIndex<A>, W: StdWrite>(
    write: W,
    mut components: impl StreamOntology<A, AA>,
) -> Result<W, HornedError> {
    let mut w = Writer::new_with_indent(write, b' ', 4);
    w.write_event(Event::Decl(BytesDecl::new("1.0", None, None)))?;

    let mut elem = BytesStart::new("Ontology");
    elem.push_attribute((b"xmlns" as &[u8], OWL.as_bytes()));

    let first = components.next().transpose()?;
    let mut pending = None;
    let mut saw_ontology_id = false;
    if let Some(StreamComponent::Component(ref ac)) = first {
        let ac: &AnnotatedComponent<A> = ac.borrow();
        if let Component::OntologyID(id) = &ac.component {
            saw_ontology_id = true;
            iri_maybe(&mut elem, "xml:base", &id.iri);
            iri_maybe(&mut elem, "ontologyIRI", &id.iri);
            iri_maybe(&mut elem, "versionIRI", &id.viri);
        } else {
            pending = first;
        }
    } else {
        pending = first;
    }

    // Buffer the leading run of `Prefix` items, if any, so each can also
    // become an `xmlns:` attribute on the opening tag below. The
    // empty/default CURIE prefix (`name=""`) has no valid `xmlns:`
    // spelling (`xmlns:` with no local name is not legal XML), so it's
    // skipped here; it's still available for CURIE expansion via the
    // `<Prefix name="" IRI="..."/>` element written further down.
    let mut mapping = PrefixMapping::default();
    let mut prefixes: Vec<(String, String)> = Vec::new();
    if saw_ontology_id {
        loop {
            match components.next().transpose()? {
                Some(StreamComponent::Prefix(name, iri)) => {
                    let _ = mapping.add_prefix(&name, &iri);
                    if name.is_empty() {
                        mapping.set_default(&iri);
                    } else {
                        elem.push_attribute((format!("xmlns:{name}").as_bytes(), iri.as_bytes()));
                    }
                    prefixes.push((name, iri));
                }
                other => {
                    pending = other;
                    break;
                }
            }
        }
    }

    let elem_end = elem.to_end();
    let ev_end = Event::End(elem_end).into_owned();
    w.write_event(Event::Start(elem))?;

    for (name, iri) in &prefixes {
        let mut prefix = BytesStart::new("Prefix");
        prefix.push_attribute(("name", &name[..]));
        prefix.push_attribute(("IRI", &iri[..]));
        w.write_event(Event::Empty(prefix))?;
    }

    for item in pending.into_iter().map(Ok).chain(components) {
        match item? {
            StreamComponent::Prefix(name, iri) => {
                let _ = mapping.add_prefix(&name, &iri);
                if name.is_empty() {
                    mapping.set_default(&iri);
                }
                let mut prefix = BytesStart::new("Prefix");
                prefix.push_attribute(("name", &name[..]));
                prefix.push_attribute(("IRI", &iri[..]));
                w.write_event(Event::Empty(prefix))?;
            }
            StreamComponent::Component(ac) => {
                let ac: &AnnotatedComponent<A> = ac.borrow();
                ac.render(&mut w, &mapping)?;
            }
        }
    }

    w.write_event(ev_end)?;
    Ok(w.into_inner())
}

/// Add an IRI to BytesStart as a element if necessary
///
/// `key` is the attribute name to use.
fn iri_maybe<A: ForIRI>(elem: &mut BytesStart, key: &str, iri: &Option<IRI<A>>) {
    if let Some(iri) = iri {
        elem.push_attribute((key, &(*iri)[..]));
    }
}

fn attribute<I>(elem: &mut BytesStart, key: &str, val: I)
where
    I: Into<String>,
{
    elem.push_attribute((key, &(val.into())[..]));
}

/// `iri` as `prefix:local`, using the longest matching named prefix which
/// leaves a valid local part.
///
/// Only named prefixes are written to the document, so the default slot of
/// `mapping` is never used.
fn abbreviate(mapping: &PrefixMapping, iri: &str) -> Option<String> {
    mapping
        .mappings()
        .filter_map(|(name, value)| {
            let local = iri.strip_prefix(value.as_str())?;
            (pn_local(local) == Some(local.len())).then_some((value.len(), name, local))
        })
        .max_by_key(|(len, _, _)| *len)
        .map(|(_, name, local)| format!("{name}:{local}"))
}

/// Add an IRI or abbreviatedIRI attribute to elem
fn iri_or_curie(mapping: &PrefixMapping, elem: &mut BytesStart, iri: &str) {
    match abbreviate(mapping, iri) {
        Some(curie) => elem.push_attribute(("abbreviatedIRI", &curie[..])),
        None => elem.push_attribute(("IRI", iri)),
    }
}

/// Write a tag with an IRI attribute.
fn with_iri<A: ForIRI, I, W>(
    w: &mut Writer<W>,
    mapping: &PrefixMapping,
    // tag: &[u8],
    tag: &str,
    into_iri: I,
) -> Result<(), HornedError>
where
    I: Into<IRI<A>>,
    W: StdWrite,
{
    let iri: IRI<_> = into_iri.into();
    // let mut bytes_start = BytesStart::borrowed(tag, tag.len());
    let mut bytes_start = BytesStart::from_content(tag, tag.len());

    let iri_string: String = iri.into();
    iri_or_curie(mapping, &mut bytes_start, &iri_string[..]);
    w.write_event(Event::Empty(bytes_start))?;

    Ok(())
}

/// Fetch the name of the tag that is used to render `ComponentKind`
fn tag_for_kind(axk: ComponentKind) -> &'static str {
    match axk {
        ComponentKind::OntologyID => {
            panic!("OntologyID found where only axioms were expected.")
        }
        ComponentKind::DocIRI => {
            panic!("DocIRI found where only axioms were expected.")
        }
        ComponentKind::Import => "Import",
        ComponentKind::OntologyAnnotation => "Annotation",
        ComponentKind::DeclareClass => "Declaration",
        ComponentKind::DeclareObjectProperty => "Declaration",
        ComponentKind::DeclareAnnotationProperty => "Declaration",
        ComponentKind::DeclareDataProperty => "Declaration",
        ComponentKind::DeclareNamedIndividual => "Declaration",
        ComponentKind::DeclareDatatype => "Declaration",
        ComponentKind::SubClassOf => "SubClassOf",
        ComponentKind::EquivalentClasses => "EquivalentClasses",
        ComponentKind::DisjointClasses => "DisjointClasses",
        ComponentKind::DisjointUnion => "DisjointUnion",
        ComponentKind::SubObjectPropertyOf => "SubObjectPropertyOf",
        ComponentKind::EquivalentObjectProperties => "EquivalentObjectProperties",
        ComponentKind::DisjointObjectProperties => "DisjointObjectProperties",
        ComponentKind::InverseObjectProperties => "InverseObjectProperties",
        ComponentKind::ObjectPropertyDomain => "ObjectPropertyDomain",
        ComponentKind::ObjectPropertyRange => "ObjectPropertyRange",
        ComponentKind::FunctionalObjectProperty => "FunctionalObjectProperty",
        ComponentKind::InverseFunctionalObjectProperty => "InverseFunctionalObjectProperty",
        ComponentKind::ReflexiveObjectProperty => "ReflexiveObjectProperty",
        ComponentKind::IrreflexiveObjectProperty => "IrreflexiveObjectProperty",
        ComponentKind::SymmetricObjectProperty => "SymmetricObjectProperty",
        ComponentKind::AsymmetricObjectProperty => "AsymmetricObjectProperty",
        ComponentKind::TransitiveObjectProperty => "TransitiveObjectProperty",
        ComponentKind::SubDataPropertyOf => "SubDataPropertyOf",
        ComponentKind::EquivalentDataProperties => "EquivalentDataProperties",
        ComponentKind::DisjointDataProperties => "DisjointDataProperties",
        ComponentKind::DataPropertyDomain => "DataPropertyDomain",
        ComponentKind::DataPropertyRange => "DataPropertyRange",
        ComponentKind::FunctionalDataProperty => "FunctionalDataProperty",
        ComponentKind::DatatypeDefinition => "DatatypeDefinition",
        ComponentKind::HasKey => "HasKey",
        ComponentKind::SameIndividual => "SameIndividual",
        ComponentKind::DifferentIndividuals => "DifferentIndividuals",
        ComponentKind::ClassAssertion => "ClassAssertion",
        ComponentKind::ObjectPropertyAssertion => "ObjectPropertyAssertion",
        ComponentKind::NegativeObjectPropertyAssertion => "NegativeObjectPropertyAssertion",
        ComponentKind::DataPropertyAssertion => "DataPropertyAssertion",
        ComponentKind::NegativeDataPropertyAssertion => "NegativeDataPropertyAssertion",
        ComponentKind::AnnotationAssertion => "AnnotationAssertion",
        ComponentKind::SubAnnotationPropertyOf => "SubAnnotationPropertyOf",
        ComponentKind::AnnotationPropertyDomain => "AnnotationPropertyDomain",
        ComponentKind::AnnotationPropertyRange => "AnnotationPropertyRange",
        ComponentKind::Rule => "DLSafeRule",
    }
}

/// A trait for rendering an entity
///
/// The implementations of this trait are somewhat inconsistent as to
/// whether they should render their own containing tag. So,
/// `Ontology` renders it's own `Ontology` tag, while `DeclareClass`
/// does not a `Declaration` tag, just the internal `Class` tag.
trait Render<'a, W: StdWrite> {
    /// Render a entity to Write
    fn render(&self, w: &mut Writer<W>, mapping: &'a PrefixMapping) -> Result<(), HornedError>;

    fn within(
        &self,
        w: &mut Writer<W>,
        m: &'a PrefixMapping,
        // tag: &[u8],
        tag: &str,
    ) -> Result<(), HornedError> {
        // let open = BytesStart::borrowed(tag, tag.len());
        let open = BytesStart::from_content(tag, tag.len());
        w.write_event(Event::Start(open))?;

        self.render(w, m)?;

        // w.write_event(Event::End(BytesEnd::borrowed(tag)))?;
        w.write_event(Event::End(BytesEnd::new(tag)))?;

        Ok(())
    }

    fn within_tag(
        &self,
        w: &mut Writer<W>,
        m: &'a PrefixMapping,
        open: BytesStart,
    ) -> Result<(), HornedError> {
        let clone = open.clone();
        w.write_event(Event::Start(clone))?;

        self.render(w, m)?;

        // w.write_event(Event::End(BytesEnd::borrowed(open.local_name())))?;
        w.write_event(Event::End(open.to_end()))?;

        Ok(())
    }
}

/// The types in `Render` are too long to type.
macro_rules! render {
    ($type:ident, $self:ident, $write:ident, $map:ident,
     $body:tt) => {

        impl <'a, A:ForIRI, W:StdWrite> Render<'a, W> for $type<A> {
            fn render(& $self, $write:&mut Writer<W>, $map: &'a PrefixMapping)
                      -> Result<(),HornedError>
                where W: StdWrite
                $body
        }
    }
}

macro_rules! contents {
    ($type:ident, $self:ident, $body:expr) => {
        render! {$type, $self, w, m,{
                $body.render(w, m)?;
                Ok(())
            }
        }
    };
}

macro_rules! content0 {
    ($type:ident) => {
        contents! {$type, self, &self.0}
    };
}

// Render Impl for container and collection types
impl<'a, T: Render<'a, W>, W: StdWrite> Render<'a, W> for BTreeSet<T> {
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError> {
        for item in self.iter() {
            item.render(w, m)?;
        }

        Ok(())
    }
}

impl<'a, A: ForIRI, W: StdWrite> Render<'a, W> for AnnotationSet<A> {
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError> {
        for item in self.iter() {
            item.render(w, m)?;
        }

        Ok(())
    }
}

impl<'a, O: Render<'a, W>, W: StdWrite> Render<'a, W> for Vec<O> {
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError>
    where
        W: StdWrite,
    {
        for a in self.iter() {
            a.render(w, m)?;
        }

        Ok(())
    }
}

impl<'a, T: Render<'a, W>, W: StdWrite> Render<'a, W> for Box<T> {
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError> {
        (**self).render(w, m)?;

        Ok(())
    }
}

impl<'a, A: Render<'a, W>, W: StdWrite> Render<'a, W> for (&'a A,) {
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError> {
        self.0.render(w, m)?;

        Ok(())
    }
}

impl<'a, A: Render<'a, W>, B: Render<'a, W>, W: StdWrite> Render<'a, W> for (&'a A, &'a B) {
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError> {
        self.0.render(w, m)?;
        self.1.render(w, m)?;

        Ok(())
    }
}

impl<'a, A: Render<'a, W>, B: Render<'a, W>, C: Render<'a, W>, W: StdWrite> Render<'a, W>
    for (&'a A, &'a B, &'a C)
{
    fn render(&self, w: &mut Writer<W>, m: &'a PrefixMapping) -> Result<(), HornedError> {
        self.0.render(w, m)?;
        self.1.render(w, m)?;
        self.2.render(w, m)?;

        Ok(())
    }
}

impl<'a, W: StdWrite> Render<'a, W> for PrefixMapping {
    fn render(&self, w: &mut Writer<W>, _: &'a PrefixMapping) -> Result<(), HornedError> {
        for pre in self.mappings() {
            // let mut prefix = BytesStart::owned_name("Prefix");
            let mut prefix = BytesStart::new("Prefix");
            prefix.push_attribute(("name", &pre.0[..]));
            prefix.push_attribute(("IRI", &pre.1[..]));
            w.write_event(Event::Empty(prefix))?;
        }

        Ok(())
    }
}

impl<'a, W: StdWrite> Render<'a, W> for String {
    fn render(&self, w: &mut Writer<W>, _: &'a PrefixMapping) -> Result<(), HornedError> {
        // w.write_event(Event::Text(BytesText::from_plain_str(&self[..])))?;
        w.write_event(Event::Text(BytesText::new(&self[..])))?;
        Ok(())
    }
}

render! {
    IRI, self, w, m,
    {
        let iri_st: String = self.into();

        match abbreviate(m, &iri_st[..]) {
            Some(curie) => curie.within(w, m, "AbbreviatedIRI"),
            None => iri_st.within(w, m, "IRI"),
        }
    }
}

content0! {DeclareClass}

content0! {DeclareObjectProperty}

content0! {DeclareAnnotationProperty}

content0! {DeclareDataProperty}

content0! {DeclareNamedIndividual}

content0! {DeclareDatatype}

render! {
    AnnotatedComponent, self, w, m,
    {
        if !self.is_meta() {
            (
                (&self.ann),
                (&self.component)
            ).within(w, m,
                     tag_for_kind(self.kind()))?;
        }

        Ok(())
    }
}

render! {
    Class, self, w, m,
    {
        with_iri(w, m, "Class", self)?;

        Ok(())
    }
}

// render! {
//     &'a ObjectProperty, self, w, m,
//     {
//         with_iri(w, m, b"ObjectProperty", *self)?;

//         Ok(())
//     }
// }

render! {
    ObjectProperty, self, w, m,
    {
        with_iri(w, m, "ObjectProperty", self)?;

        Ok(())
    }
}

render! {
    DataProperty, self, w, m,
    {
        with_iri(w, m, "DataProperty", self)?;

        Ok(())
    }
}

render! {
    Datatype, self, w, m,
    {
        with_iri(w, m, "Datatype", self)?;

        Ok(())
    }
}

render! {
    Individual, self, w, m,
    {
        match self {
            Self::Anonymous(ai) => ai.render(w, m),
            Self::Named(ni) => ni.render(w, m)
        }
    }
}

render! {
    AnonymousIndividual, self, w, _m,
    {
        // let mut prefix = BytesStart::owned_name("AnonymousIndividual");
        let mut prefix = BytesStart::new("AnonymousIndividual");
        // `nodeID` is an NCName, so it cannot hold the `_:` of a label
        // made through the API.
        prefix.push_attribute(("nodeID", self.strip_prefix("_:").unwrap_or(self)));
        w.write_event(Event::Empty(prefix))?;
        Ok(())
    }
}

render! {
    NamedIndividual, self, w, m,
    {
        with_iri(w, m, "NamedIndividual", self)?;

        Ok(())
    }
}

render! {
    AnnotationSubject, self, w, m,
    {
        match self {
            Self::AnonymousIndividual(ai) => ai.render(w, m),
            Self::IRI(iri) => iri.render(w, m),
        }
    }
}

render! {
    ClassExpression, self, w, m,
    {
        match *self {
            ClassExpression::Class(ref c) => {
                c.render(w, m)?;
            }
            ClassExpression::ObjectSomeValuesFrom {ref ope, ref bce} => {
                (ope, bce).within(w, m, "ObjectSomeValuesFrom")?;
            }
            ClassExpression::ObjectAllValuesFrom {ref ope, ref bce} => {
                (ope, bce).within(w, m, "ObjectAllValuesFrom")?;
            }
            ClassExpression::ObjectIntersectionOf(ref ope) => {
                ope.within(w, m, "ObjectIntersectionOf")?;
            }
            ClassExpression::ObjectUnionOf (ref ope) => {
                ope.within(w, m, "ObjectUnionOf")?;
            }
            ClassExpression::ObjectComplementOf (ref bce) => {
                bce.within(w, m, "ObjectComplementOf")?;
            }
            ClassExpression::ObjectHasValue {ref ope, ref i} => {
                (ope, i).within(w, m, "ObjectHasValue")?;
            }
            ClassExpression::ObjectOneOf (ref ope) => {
                ope.within(w, m, "ObjectOneOf")?;
            }
            ClassExpression::ObjectHasSelf (ref ope) => {
                ope.within(w, m, "ObjectHasSelf")?;
            }
            ClassExpression::ObjectMinCardinality{n, ref ope, ref bce} => {
                // let mut open = BytesStart::owned_name("ObjectMinCardinality");
                let mut open = BytesStart::new("ObjectMinCardinality");
                open.push_attribute(("cardinality", &n.to_string()[..]));
                (ope, bce).within_tag(w, m, open)?;
            }
            ClassExpression::ObjectMaxCardinality{n, ref ope, ref bce} => {
                // let mut open = BytesStart::owned_name("ObjectMaxCardinality");
                let mut open = BytesStart::new("ObjectMaxCardinality");
                open.push_attribute(("cardinality", &n.to_string()[..]));
                (ope, bce).within_tag(w, m, open)?;
            }
            ClassExpression::ObjectExactCardinality{n, ref ope, ref bce} => {
                // let mut open = BytesStart::owned_name("ObjectExactCardinality");
                let mut open = BytesStart::new("ObjectExactCardinality");
                open.push_attribute(("cardinality", &n.to_string()[..]));
                (ope, bce).within_tag(w, m, open)?;
            }
            ClassExpression::DataSomeValuesFrom{ref dp, ref dr} => {
                (dp, dr).within(w, m, "DataSomeValuesFrom")?;
            }
            ClassExpression::DataAllValuesFrom{ref dp, ref dr} => {
                (dp, dr).within(w, m, "DataAllValuesFrom")?;
            }
            ClassExpression::DataHasValue{ref dp, ref l} => {
                (dp, l).within(w, m, "DataHasValue")?;
            }
            ClassExpression::DataMinCardinality{n, ref dp, ref dr} => {
                // let mut open = BytesStart::owned_name("DataMinCardinality");
                let mut open = BytesStart::new("DataMinCardinality");
                open.push_attribute(("cardinality", &n.to_string()[..]));
                (dp, dr).within_tag(w, m, open)?;
            }
            ClassExpression::DataMaxCardinality{n, ref dp, ref dr} => {
                // let mut open = BytesStart::owned_name("DataMaxCardinality");
                let mut open = BytesStart::new("DataMaxCardinality");
                open.push_attribute(("cardinality", &n.to_string()[..]));
                (dp, dr).within_tag(w, m, open)?;
            }
            ClassExpression::DataExactCardinality{n, ref dp, ref dr} => {
                // let mut open = BytesStart::owned_name("DataExactCardinality");
                let mut open = BytesStart::new("DataExactCardinality");
                open.push_attribute(("cardinality", &n.to_string()[..]));
                (dp, dr).within_tag(w, m, open)?;
            }
        }
        Ok(())
    }
}

render! {
    Component, self, w, m,
    {
        match self {
            Component::OntologyID(_) => panic!("OntologyID found where only axioms were expected"),
            Component::DocIRI(_) => panic!("DocIRI found where only axioms were expected."),
            Component::Import(ax) => ax.render(w, m)?,
            Component::OntologyAnnotation(ax) => ax.render(w, m)?,
            Component::DeclareClass(ax) => ax.render(w, m)?,
            Component::DeclareObjectProperty(ax) => ax.render(w, m)?,
            Component::DeclareAnnotationProperty(ax) => ax.render(w, m)?,
            Component::DeclareDataProperty(ax) => ax.render(w, m)?,
            Component::DeclareNamedIndividual(ax) => ax.render(w, m)?,
            Component::DeclareDatatype(ax) => ax.render(w, m)?,
            Component::SubClassOf(ax) => ax.render(w, m)?,
            Component::EquivalentClasses(ax) => ax.render(w, m)?,
            Component::DisjointClasses(ax) => ax.render(w, m)?,
            Component::DisjointUnion(ax) => ax.render(w, m)?,
            Component::SubObjectPropertyOf(ax) => ax.render(w, m)?,
            Component::EquivalentObjectProperties(ax) => ax.render(w, m)?,
            Component::DisjointObjectProperties(ax) => ax.render(w, m)?,
            Component::InverseObjectProperties(ax) => ax.render(w, m)?,
            Component::ObjectPropertyDomain(ax) => ax.render(w, m)?,
            Component::ObjectPropertyRange(ax) => ax.render(w, m)?,
            Component::FunctionalObjectProperty(ax) => ax.render(w, m)?,
            Component::InverseFunctionalObjectProperty(ax) => ax.render(w, m)?,
            Component::ReflexiveObjectProperty(ax) => ax.render(w, m)?,
            Component::IrreflexiveObjectProperty(ax) => ax.render(w, m)?,
            Component::SymmetricObjectProperty(ax) => ax.render(w, m)?,
            Component::AsymmetricObjectProperty(ax) => ax.render(w, m)?,
            Component::TransitiveObjectProperty(ax) => ax.render(w, m)?,
            Component::SubDataPropertyOf(ax) => ax.render(w, m)?,
            Component::EquivalentDataProperties(ax) => ax.render(w, m)?,
            Component::DisjointDataProperties(ax) => ax.render(w, m)?,
            Component::DataPropertyDomain(ax) => ax.render(w, m)?,
            Component::DataPropertyRange(ax) => ax.render(w, m)?,
            Component::FunctionalDataProperty(ax) => ax.render(w, m)?,
            Component::DatatypeDefinition(ax) => ax.render(w, m)?,
            Component::HasKey(ax) => ax.render(w, m)?,
            Component::SameIndividual(ax) => ax.render(w, m)?,
            Component::DifferentIndividuals(ax) => ax.render(w, m)?,
            Component::ClassAssertion(ax) => ax.render(w, m)?,
            Component::ObjectPropertyAssertion(ax) => ax.render(w, m)?,
            Component::NegativeObjectPropertyAssertion(ax) => ax.render(w, m)?,
            Component::DataPropertyAssertion(ax) => ax.render(w, m)?,
            Component::NegativeDataPropertyAssertion(ax) => ax.render(w, m)?,
            Component::AnnotationAssertion(ax) => ax.render(w, m)?,
            Component::SubAnnotationPropertyOf(ax) => ax.render(w, m)?,
            Component::AnnotationPropertyDomain(ax) => ax.render(w, m)?,
            Component::AnnotationPropertyRange(ax) => ax.render(w, m)?,
            Component::Rule(ax) => ax.render(w, m)?,
        }
        Ok(())
    }
}

contents! {OntologyAnnotation, self, (&self.0.ann, &self.0.ap, &self.0.av)}

contents! {Import, self, String::from(&self.0)}

render! {
    PropertyExpression, self, w, m,
    {
        match self {
            PropertyExpression::AnnotationProperty(ap) => ap.render(w, m),
            PropertyExpression::DataProperty(dp) => dp.render(w, m),
            PropertyExpression::ObjectPropertyExpression(ope) => ope.render(w, m)
        }
    }
}

contents! {HasKey, self, (&self.ce, &self.vpe)}

content0! {FunctionalDataProperty}

contents! {DataPropertyRange, self, (&self.dp, &self.dr)}

contents! {DataPropertyDomain, self, (&self.dp, &self.ce)}

content0! {DisjointDataProperties}

content0! {EquivalentObjectProperties}

contents! {SubDataPropertyOf, self, (&self.sub, &self.sup)}

content0! {AsymmetricObjectProperty}

content0! {SymmetricObjectProperty}

content0! {IrreflexiveObjectProperty}

content0! {ReflexiveObjectProperty}

content0! {InverseFunctionalObjectProperty}

content0! {FunctionalObjectProperty}

contents! {ObjectPropertyRange, self, (&self.ope, &self.ce)}

contents! {ObjectPropertyDomain, self, (&self.ope, &self.ce)}

content0! {DisjointObjectProperties}

content0! {EquivalentDataProperties}

content0! {SameIndividual}

content0! {DifferentIndividuals}

contents! {
    ObjectPropertyAssertion, self,
    (
        &self.ope,
        &self.from,
        &self.to
    )
}

contents! {
    NegativeObjectPropertyAssertion, self,
    (&self.ope, &self.from, &self.to)
}

contents! {
    DataPropertyAssertion, self,
    (&self.dp, &self.from, &self.to)
}

contents! {
    NegativeDataPropertyAssertion, self,
    (&self.dp, &self.from, &self.to)
}

contents! {
    ClassAssertion, self, (&self.ce, &self.i)
}

contents! {
    AnnotationAssertion, self,
    (&self.ann.ap,
     &self.subject,
     &self.ann.av)
}

render! {
    Rule, self, w, m,
    {
        let body = BytesStart::new("Body");
        let head = BytesStart::new("Head");

        self.body.within_tag(w, m, body)?;
        self.head.within_tag(w, m, head)
    }
}

render! {
    Atom, self, w, m,
    {
        match self {
            Atom::BuiltInAtom{pred, args} => {
                let mut open = BytesStart::new("BuiltInAtom");
                open.push_attribute(("IRI", pred.0.borrow()));
                args.within_tag(w, m, open)?;
            }
            Atom::ClassAtom{pred, arg} => {
                (pred, arg).within(w, m, "ClassAtom")?;
            }
            Atom::DataPropertyAtom{pred, args} => {
                (pred, &args.0, &args.1).within(w, m, "DataPropertyAtom")?;
            }
            Atom::DataRangeAtom{pred, arg} => {
                (pred, arg).within(w, m, "DataRangeAtom")?;
            }
            Atom::DifferentIndividualsAtom(arg1, arg2) => {
                (arg1, arg2).within(w, m, "DifferentIndividualsAtom")?;
            }
            Atom::ObjectPropertyAtom{pred, args} => {
                (pred, &args.0, &args.1).within(w, m, "ObjectPropertyAtom")?;
            }
            Atom::SameIndividualAtom(arg1, arg2) => {
                (arg1, arg2).within(w, m, "SameIndividualAtom")?;
            }
        }
        Ok(())
    }
}

render! {
    DArgument, self, w, m,
    {
        match self {
            Self::Literal(l) => l.render(w, m)?,
            Self::Variable(v) => v.render(w, m)?
        }
        Ok(())
    }
}

render! {
    IArgument, self, w, m,
    {
        match self {
            Self::Individual(i) => i.render(w, m)?,
            Self::Variable(v) => v.render(w, m)?
        }
        Ok(())
    }
}

render! {
    Variable, self, w, m,
    {
        with_iri(w, m, "Variable", self)
    }
}

render! {
    Literal, self, w, m,
    {
        // let mut open = BytesStart::owned_name("Literal");
        let mut open = BytesStart::new("Literal");

        match self {
            Literal::Datatype{literal, datatype_iri} => {
                attribute(
                    &mut open,
                    "datatypeIRI",
                    datatype_iri,
                );
                literal
            }
            Literal::Language{literal, lang} => {
                attribute(&mut open, "xml:lang", lang);
                literal
            }
            Literal::Simple{literal} => literal

        }.within_tag(w, m, open)?;

        Ok(())
    }
}

render! {
    AnnotationValue, self, w, m,
    {
        match self {
            AnnotationValue::IRI(iri) => {
                iri.render(w, m)?;
            },
            AnnotationValue::Literal(l) => {
                l.render(w, m)?;
            }
            AnnotationValue::AnonymousIndividual(a) => {
                a.render(w, m)?;
            }
        }

        Ok(())
    }
}

render! {
    AnnotationProperty, self, w, m,
    {
        with_iri(w, m, "AnnotationProperty", self)?;

        Ok(())
    }
}

render! {
    Annotation, self, w, m,
    {
        (&self.ann, &self.ap, &self.av).within(w, m, "Annotation")?;

        Ok(())
    }
}

contents! {
    SubAnnotationPropertyOf, self,
    (&self.sub,
     &self.sup)
}

contents! {
    AnnotationPropertyDomain, self, (&self.ap, &self.iri)
}

contents! {
    AnnotationPropertyRange, self, (&self.ap, &self.iri)
}

contents! {
    SubClassOf, self,
    (&self.sub, &self.sup)
}

content0! {EquivalentClasses}

content0! {DisjointClasses}

render! {
    DisjointUnion, self, w, m,
    {
        self.0.render(w, m)?;
        self.1.render(w, m)?;

        Ok(())
    }
}

render! {
    ObjectPropertyExpression, self, w, m,
    {
        match self {
            ObjectPropertyExpression::ObjectProperty(p) => {
                p.render(w, m)?;
            }
            ObjectPropertyExpression::InverseObjectProperty(p) => {
                p.within(w, m, "ObjectInverseOf")?;
            }
        }

        Ok(())
    }
}

render! {
    SubObjectPropertyExpression, self, w, m,
    {
        match self {
            SubObjectPropertyExpression::ObjectPropertyChain(v) => {
                v.within(w, m, "ObjectPropertyChain")?;
            }
            SubObjectPropertyExpression::ObjectPropertyExpression(op) => {
                op.render(w, m)?;
            }
        }

        Ok(())
    }
}

contents! {
    SubObjectPropertyOf, self,
    (&self.sub, &self.sup)
}

content0! {TransitiveObjectProperty}

contents! {
    InverseObjectProperties, self,
    (&self.0,
     &self.1)
}

contents! {
    DatatypeDefinition, self,
    (&self.kind,
     &self.range)
}

render! {
    FacetRestriction, self, w, m,
    {
        // let mut open = BytesStart::owned_name("FacetRestriction");
        let mut open = BytesStart::new("FacetRestriction");
        // Got the facet IRI from vocab
        open.push_attribute(("facet",
                             self.f.as_ref()));
        self.l.within_tag(w, m, open)?;

        Ok(())
    }
}

render! {
    DataRange, self, w, m,
    {
        match self {
            DataRange::Datatype(d) => {
                d.render(w, m)?;
            }
            DataRange::DataIntersectionOf(d) => {
                d.within(w, m, "DataIntersectionOf")?;
            }
            DataRange::DataUnionOf(d) => {
                d.within(w, m, "DataUnionOf")?;
            }
            DataRange::DataComplementOf(d) => {
                d.within(w, m, "DataComplementOf")?;
            }
            DataRange::DataOneOf(d) => {
                d.within(w, m, "DataOneOf")?;
            }
            DataRange::DatatypeRestriction(dt, fr) => {
                (dt, fr).within(w,m, "DatatypeRestriction")?;
            }
        }

        Ok(())
    }
}

#[cfg(test)]
mod test {

    use super::*;
    use crate::io::ParserConfiguration;
    use crate::io::owx::reader::*;

    use std::collections::HashMap;

    use crate::ontology::component_mapped::RcComponentMappedOntology;
    use std::fs::File;
    use std::io::BufRead;
    use std::io::BufReader;
    use std::io::BufWriter;

    use rstest::rstest;
    use std::path::PathBuf;

    fn read_ok<R: BufRead>(bufread: &mut R) -> (RcComponentMappedOntology, PrefixMapping) {
        let r = read(bufread, Default::default());
        assert!(r.is_ok(), "Expected ontology, got failure:{:?}", r.err());
        let (o, m) = r.ok().unwrap();
        (o, m)
    }

    #[test]
    fn test_ont_rt() {
        let mut ont = ComponentMappedOntology::new_rc();
        let build = Build::new();

        let iri = build.iri("http://www.example.com/a".to_string());
        ont.insert(OntologyID {
            iri: Some(iri.clone()),
            viri: None,
        });
        let temp_file = tempfile::NamedTempFile::new().unwrap();
        let file = File::create(temp_file.path()).ok().unwrap();
        write(&mut BufWriter::new(file), &ont, None).ok().unwrap();

        let file = File::open(temp_file.path()).ok().unwrap();
        let (ont2, _) = read_ok(&mut BufReader::new(file));

        // Check ID is present and not default
        assert!(ont.i().the_ontology_id().is_some());

        // Check IDs are identical
        assert_eq!(
            ont.i().the_ontology_id_or_default().iri,
            ont2.i().the_ontology_id_or_default().iri
        );
    }

    fn roundtrip_1(
        ont: &str,
    ) -> (
        RcComponentMappedOntology,
        PrefixMapping,
        tempfile::NamedTempFile,
    ) {
        let (ont_orig, prefix_orig) = read_ok(&mut ont.as_bytes());
        let temp_file = tempfile::Builder::new().suffix(".owx").tempfile().unwrap();

        let file = File::create(temp_file.path()).ok().unwrap();
        let mut buf_writer = BufWriter::new(&file);

        write(&mut buf_writer, &ont_orig, Some(&prefix_orig))
            .ok()
            .unwrap();
        buf_writer.flush().ok();

        (ont_orig, prefix_orig, temp_file)
    }

    fn roundtrip_to_string(ont: &str) -> String {
        let t = roundtrip_1(ont).2;
        std::fs::read_to_string(t.path()).ok().unwrap()
    }

    fn roundtrip(
        ont: &str,
    ) -> (
        RcComponentMappedOntology,
        PrefixMapping,
        RcComponentMappedOntology,
        PrefixMapping,
    ) {
        let (ont_orig, prefix_orig, temp_file) = roundtrip_1(ont);

        let file = File::open(temp_file.path()).ok().unwrap();

        let (ont_round, prefix_round) = read_ok(&mut BufReader::new(&file));

        (ont_orig, prefix_orig, ont_round, prefix_round)
    }

    fn assert_round(
        ont: &str,
    ) -> (
        RcComponentMappedOntology,
        PrefixMapping,
        RcComponentMappedOntology,
        PrefixMapping,
    ) {
        let (ont_orig, prefix_orig, ont_round, prefix_round) = roundtrip(ont);

        assert_eq!(ont_orig, ont_round);

        {
            let prefix_orig_map: &HashMap<&String, &String> = &prefix_orig.mappings().collect();
            let prefix_round_map: &HashMap<&String, &String> = &prefix_round.mappings().collect();

            assert_eq!(prefix_orig_map, prefix_round_map);
        }
        (ont_orig, prefix_orig, ont_round, prefix_round)
    }

    // Regression test for #148: `eg` is inserted before `egc` so
    // insertion-order-first-match would pick the wrong (less specific) one.
    #[test]
    fn test_prefers_longest_matching_prefix() {
        let mut ont = ComponentMappedOntology::new_rc();
        let build = Build::new();
        ont.declare(build.class("http://example.com/ABCDEF"));

        let mut prefixes = PrefixMapping::default();
        prefixes.add_prefix("eg", "http://example.com/AB").unwrap();
        prefixes
            .add_prefix("egc", "http://example.com/ABC")
            .unwrap();

        let mut buf = Vec::new();
        write(&mut buf, &ont, Some(&prefixes)).unwrap();
        let s = String::from_utf8(buf).unwrap();

        assert!(
            s.contains("IRI=\"egc:DEF\""),
            "expected the longest-matching prefix egc:DEF, got: {s}"
        );
    }

    #[test]
    fn curies_are_written_as_abbreviated_iris() {
        let mut ont = ComponentMappedOntology::new_rc();
        let build = Build::new();
        ont.declare(build.class("http://example.com/A"));
        ont.declare(build.class("http://default.org/B"));
        // Not a valid local part, so not abbreviated.
        ont.declare(build.class("http://example.com/a/b"));
        ont.declare(build.class("http://example.com/c."));
        ont.insert(AnnotationAssertion {
            subject: build.iri("http://example.com/s").into(),
            ann: Annotation {
                ap: build.annotation_property("http://example.com/p"),
                av: build.iri("http://default.org/o").into(),
                ann: Default::default(),
            },
        });

        let mut prefixes = PrefixMapping::default();
        prefixes.add_prefix("ex", "http://example.com/").unwrap();
        prefixes.add_prefix("", "http://default.org/").unwrap();

        let mut buf = Vec::new();
        write(&mut buf, &ont, Some(&prefixes)).unwrap();
        let s = String::from_utf8(buf).unwrap();

        for expected in [
            r#"<Class abbreviatedIRI="ex:A"/>"#,
            r#"<Class abbreviatedIRI=":B"/>"#,
            r#"<Class IRI="http://example.com/a/b"/>"#,
            r#"<Class IRI="http://example.com/c."/>"#,
            "<AbbreviatedIRI>ex:s</AbbreviatedIRI>",
            "<AbbreviatedIRI>:o</AbbreviatedIRI>",
        ] {
            assert!(s.contains(expected), "no {expected} in: {s}");
        }

        let (ont_round, _) = read_ok(&mut s.as_bytes());
        assert_eq!(ont, ont_round);
    }

    // A default prefix which is not written to the document cannot be used.
    #[test]
    fn unwritten_default_prefix_is_not_abbreviated() {
        let mut ont = ComponentMappedOntology::new_rc();
        let build = Build::new();
        ont.declare(build.class("http://default.org/B"));

        let mut prefixes = PrefixMapping::default();
        prefixes.set_default("http://default.org/");

        let mut buf = Vec::new();
        write(&mut buf, &ont, Some(&prefixes)).unwrap();
        let s = String::from_utf8(buf).unwrap();

        assert!(s.contains(r#"<Class IRI="http://default.org/B"/>"#), "{s}");
    }

    #[test]
    fn test_namespaces() {
        let s = roundtrip_to_string(include_str!("../../ont/owl-xml/ont.owx"));

        assert!(s.contains("xmlns:xsd"));
    }

    // Regression test for #227: an ontology with an empty/default CURIE
    // prefix (`<Prefix name="" IRI="..."/>`) used to be written back out
    // with an invalid `xmlns:="..."` namespace-declaration attribute
    // (colon with no local name), which is not legal XML and made the
    // written file fail to reread. Assert the writer no longer emits that
    // attribute, and that the file survives a full write-then-reread
    // round trip.
    #[test]
    fn test_empty_prefix_no_invalid_xmlns_attribute() {
        let s = roundtrip_to_string(include_str!("../../ont/owl-xml/manual/empty-prefix.owx"));

        assert!(
            !s.contains("xmlns:=\""),
            "writer emitted an invalid xmlns:=\"...\" attribute: {s}"
        );

        assert_round(include_str!("../../ont/owl-xml/manual/empty-prefix.owx"));
    }

    #[test]
    fn round_one_ont() {
        let (ont_orig, _prefix_orig, ont_round, _prefix_round) =
            roundtrip(include_str!("../../ont/owl-xml/ont.owx"));

        assert_eq!(
            ont_orig.i().the_ontology_id(),
            ont_round.i().the_ontology_id()
        );
    }

    #[test]
    fn round_one_ont_prefix() {
        let (_ont_orig, prefix_orig, _ont_round, prefix_round) =
            roundtrip(include_str!("../../ont/owl-xml/ont.owx"));

        let prefix_orig_map: HashMap<&String, &String> = prefix_orig.mappings().collect();

        let prefix_round_map: HashMap<&String, &String> = prefix_round.mappings().collect();

        assert_eq!(prefix_orig_map, prefix_round_map);
    }

    #[rstest]
    fn roundtrip_resource(#[files("src/ont/owl-xml/*.owx")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();

        let (ont_orig, _prefix_orig, ont_round, _prefix_round) = roundtrip(resource);

        dbg!(&ont_orig);
        dbg!(&ont_round);
        assert_eq!(ont_orig, ont_round);
    }

    #[rstest]
    fn roundtrip_nonround_resource(#[files("src/ont/owl-xml/ambiguous/*.owx")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();
        assert_round(resource);
    }

    /// The streaming counterpart to `roundtrip_resource`: pipes
    /// `read_to_stream` directly into `write_stream`, with no
    /// `ComponentMappedOntology` materialized in between, and checks the
    /// result is semantically identical to the plain `read`/`write`
    /// round trip on the same file.
    #[rstest]
    fn roundtrip_resource_streamed(#[files("src/ont/owl-xml/*.owx")] resource: PathBuf) {
        let resource = &slurp::read_all_to_string(&resource).unwrap();

        let (ont_orig, _prefix_orig) = read_ok(&mut resource.as_bytes());

        let b = Build::new_rc();
        let mut buf = Vec::new();
        write_stream(
            &mut buf,
            read_to_stream(resource.as_bytes(), ParserConfiguration::new(&b)),
        )
        .unwrap();

        let (ont_streamed, _prefix_streamed): (RcComponentMappedOntology, _) =
            read_ok(&mut &buf[..]);

        assert_eq!(ont_orig, ont_streamed);
    }

    #[test]
    fn annotation_contain_iris() {
        let s = include_str!("../../ont/owl-xml/annotation.owx");

        // https://github.com/phillord/horned-owl/pull/32
        // Check that we are serializing IRIs and not NamedIndividuals
        let s = roundtrip_to_string(s);
        assert!(!s.contains("<NamedIndividual"));
        // I still do not understand IRI vs AbbreviatedIRI
        assert!(s.contains("<AbbreviatedIRI>"));
    }

    #[test]
    fn family() {
        assert_round(include_str!("../../ont/owl-xml/manual/family.owx"));
    }

    #[cfg(test)]
    mod bubo_test {
        use crate::io::owx::writer::test::*;
        use crate::io::owx::writer::write;

        use std::path::Path;

        fn parse_then_output(in_file: &Path, out: &mut dyn std::io::Write) {
            let ont = &slurp::read_all_to_string(in_file).unwrap();
            let (ont_orig, prefix_orig) = read_ok(&mut ont.as_bytes());

            write(out, &ont_orig, Some(&prefix_orig)).ok().unwrap();
        }

        #[test]
        fn reparse_owx() -> Result<(), Box<dyn std::error::Error>> {
            crate::io::tests::run_bubo_reparse("owl-xml", parse_then_output)
        }
    }
}
