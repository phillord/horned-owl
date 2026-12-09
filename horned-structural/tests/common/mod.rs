//! The parts of random class hierarchies.

use horned_owl::model::{
    ArcStr, Build, Class, ClassExpression, Component, DeclareClass, IRI, SubClassOf,
};
use horned_owl::vocab::OWL;

/// `owl:Thing`, `owl:Nothing` and then named classes, `count` in all.
pub fn iris(count: usize) -> Vec<IRI<ArcStr>> {
    let build = Build::new_arc();
    (0..count)
        .map(|a| match a {
            0 => build.iri(OWL::Thing.as_ref()),
            1 => build.iri(OWL::Nothing.as_ref()),
            _ => build.iri(format!("http://example.com/{a}")),
        })
        .collect()
}

pub fn class(iri: &IRI<ArcStr>) -> ClassExpression<ArcStr> {
    ClassExpression::Class(Class(iri.clone()))
}

pub fn declaration(iri: &IRI<ArcStr>) -> Component<ArcStr> {
    Component::DeclareClass(DeclareClass(Class(iri.clone())))
}

pub fn sub_class_of(sub: &IRI<ArcStr>, sup: &IRI<ArcStr>) -> Component<ArcStr> {
    Component::SubClassOf(SubClassOf {
        sub: class(sub),
        sup: class(sup),
    })
}
