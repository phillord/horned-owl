//! Reading an ontology: its signature, its told hierarchies, and what is left.

use std::collections::BTreeMap;

use horned_owl::model::{
    Build, Class, ClassExpression, Component, ComponentKind, DataProperty, EquivalentClasses,
    EquivalentDataProperties, EquivalentObjectProperties, ForIRI, IRI, Kinded, ObjectProperty,
    ObjectPropertyExpression as OPE, SubClassOf, SubDataPropertyOf,
    SubObjectPropertyExpression as SubOPE, SubObjectPropertyOf,
};
use horned_owl::visitor::immutable::Visit;
use horned_owl::vocab::OWL;

use crate::taxonomy::Builder;

/// The axioms which were not used, or only partly used, by kind.
///
/// Declarations, annotations and other components without logical meaning are
/// never counted.
#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Report {
    ignored: BTreeMap<ComponentKind, usize>,
}

impl Report {
    /// The number of axioms of each kind which were ignored, in whole or in
    /// part. This includes:
    ///
    /// - `SubClassOf` with a class expression on either side;
    /// - `EquivalentClasses` with a class expression as any member (its named
    ///   members are still used);
    /// - `SubObjectPropertyOf` with a property chain, or with an inverse on
    ///   one side only;
    /// - `EquivalentObjectProperties` which mixes inverses and named
    ///   properties (the named members are still used as equivalent, and so
    ///   are the inverted ones);
    /// - `Import`, as imports are not followed.
    pub fn ignored(&self) -> &BTreeMap<ComponentKind, usize> {
        &self.ignored
    }

    /// Was every logical axiom used in full?
    pub fn is_complete(&self) -> bool {
        self.ignored.is_empty()
    }

    fn ignore(&mut self, kind: ComponentKind) {
        *self.ignored.entry(kind).or_default() += 1;
    }
}

/// A visitor which gathers what the taxonomies are built from.
pub(crate) struct Collector<A> {
    pub(crate) classes: Builder<A>,
    pub(crate) object_properties: Builder<A>,
    pub(crate) data_properties: Builder<A>,
    pub(crate) report: Report,
}

impl<A: ForIRI> Collector<A> {
    pub(crate) fn new() -> Self {
        let build = Build::<A>::new();
        let builder = |top: OWL, bottom: OWL| {
            Builder::new(build.iri(top.as_ref()), build.iri(bottom.as_ref()))
        };
        Collector {
            classes: builder(OWL::Thing, OWL::Nothing),
            object_properties: builder(OWL::TopObjectProperty, OWL::BottomObjectProperty),
            data_properties: builder(OWL::TopDataProperty, OWL::BottomDataProperty),
            report: Report::default(),
        }
    }
}

impl<A: ForIRI> Visit<A> for Collector<A> {
    fn visit_class(&mut self, class: &Class<A>) {
        self.classes.add(&class.0);
    }

    fn visit_object_property(&mut self, property: &ObjectProperty<A>) {
        self.object_properties.add(&property.0);
    }

    fn visit_data_property(&mut self, property: &DataProperty<A>) {
        self.data_properties.add(&property.0);
    }

    fn visit_component(&mut self, component: &Component<A>) {
        use Component as C;
        match component {
            C::SubClassOf(SubClassOf {
                sub: ClassExpression::Class(sub),
                sup: ClassExpression::Class(sup),
            }) => self.classes.subsume(&sub.0, &sup.0),
            C::EquivalentClasses(EquivalentClasses(members)) => {
                let all_named = equivalent(&mut self.classes, members, named_class);
                if !all_named {
                    self.report.ignore(component.kind());
                }
            }
            // P below Q, or the inverse of P below the inverse of Q, which
            // says the same.
            C::SubObjectPropertyOf(SubObjectPropertyOf {
                sub: SubOPE::ObjectPropertyExpression(OPE::ObjectProperty(sub)),
                sup: OPE::ObjectProperty(sup),
            })
            | C::SubObjectPropertyOf(SubObjectPropertyOf {
                sub: SubOPE::ObjectPropertyExpression(OPE::InverseObjectProperty(sub)),
                sup: OPE::InverseObjectProperty(sup),
            }) => self.object_properties.subsume(&sub.0, &sup.0),
            C::EquivalentObjectProperties(EquivalentObjectProperties(members)) => {
                let properties = &mut self.object_properties;
                let all_named = equivalent(properties, members, |member| match member {
                    OPE::ObjectProperty(property) => Some(&property.0),
                    OPE::InverseObjectProperty(_) => None,
                });
                let all_inverse = equivalent(properties, members, |member| match member {
                    OPE::InverseObjectProperty(property) => Some(&property.0),
                    OPE::ObjectProperty(_) => None,
                });
                if !(all_named || all_inverse) {
                    self.report.ignore(component.kind());
                }
            }
            C::SubDataPropertyOf(SubDataPropertyOf { sub, sup }) => {
                self.data_properties.subsume(&sub.0, &sup.0)
            }
            C::EquivalentDataProperties(EquivalentDataProperties(members)) => {
                equivalent(&mut self.data_properties, members, |property| {
                    Some(&property.0)
                });
            }
            // No logical meaning.
            C::OntologyID(_)
            | C::DocIRI(_)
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
            | C::AnnotationPropertyRange(_) => {}
            _ => self.report.ignore(component.kind()),
        }
    }
}

/// The name of `expression`, if it is a named class.
pub(crate) fn named_class<A: ForIRI>(expression: &ClassExpression<A>) -> Option<&IRI<A>> {
    match expression {
        ClassExpression::Class(class) => Some(&class.0),
        _ => None,
    }
}

/// State that those of `members` which `name` gives a name are equivalent.
/// Were they all given one?
fn equivalent<'a, A: ForIRI + 'a, T>(
    builder: &mut Builder<A>,
    members: &'a [T],
    name: impl Fn(&'a T) -> Option<&'a IRI<A>>,
) -> bool {
    let names: Vec<_> = members.iter().filter_map(name).collect();
    builder.equivalent(&names);
    names.len() == members.len()
}
