//! The imports closure of a document, as a [`Reasoner`](crate::Reasoner) takes
//! it.

use horned_owl::{
    error::HornedError,
    io::{RDFParserConfiguration, closure_reader, rdf::reader::ConcreteRcRDFOntology},
    model::{AnonymousIndividual, Build, Component, IRI, MutableOntology, RcStr},
    ontology::set::SetOntology,
    visitor::mutable::{VisitMut, WalkMut},
};

/// The imports closure of the document at `iri` as one ontology, in which
/// anonymous individuals of different documents stay distinct.
///
/// A document that does not parse completely is an error: answers about what
/// was left of it could not be relied on.
pub fn read_closure<B: AsRef<Build<RcStr>> + Clone>(
    iri: &IRI<RcStr>,
    mut config: RDFParserConfiguration<RcStr, B>,
) -> Result<SetOntology<RcStr>, HornedError> {
    // Published ontologies often use annotation properties they do not declare.
    config.common.lax = true;
    let build = config.common.build.clone();
    let documents = closure_reader::read_to_closure::<_, _, ConcreteRcRDFOntology, _>(iri, config)?;

    let mut merged = SetOntology::new_rc();
    for (n, (ontology, incomplete)) in documents.into_iter().enumerate() {
        let ontology: SetOntology<RcStr> = ontology.into();
        if !incomplete.is_complete() {
            let name = ontology.iter().find_map(|c| match &c.component {
                Component::DocIRI(d) if n > 0 => Some(d.0.to_string()),
                _ => None,
            });
            return Err(HornedError::CommandError(format!(
                "{} did not parse completely (see horned validate)",
                name.as_deref().unwrap_or("The input")
            )));
        }
        add_document(&mut merged, ontology, n, build.as_ref());
    }
    Ok(merged)
}

/// Renames the anonymous individuals of one document of a closure.
struct Apart<'a>(usize, &'a Build<RcStr>);

impl VisitMut<RcStr> for Apart<'_> {
    fn visit_anonymous_individual(&mut self, a: &mut AnonymousIndividual<RcStr>) {
        *a = self.1.anon(format!("{}-document{}", a.0, self.0));
    }
}

/// Add the content of document `n` of a closure to `merged`.
fn add_document(
    merged: &mut SetOntology<RcStr>,
    document: SetOntology<RcStr>,
    n: usize,
    build: &Build<RcStr>,
) {
    let mut apart = WalkMut::new(Apart(n, build));
    for mut ac in document {
        if matches!(
            ac.component,
            Component::OntologyID(_)
                | Component::DocIRI(_)
                | Component::Import(_)
                | Component::OntologyAnnotation(_)
        ) {
            continue;
        }
        if n > 0 {
            apart.annotated_component(&mut ac);
        }
        merged.insert(ac);
    }
}

#[cfg(test)]
mod tests {
    use horned_owl::model::ClassAssertion;

    use super::*;

    #[test]
    fn anonymous_individuals_of_documents_stay_apart() {
        let build = Build::new_rc();
        let mut document = SetOntology::new_rc();
        document.insert(ClassAssertion {
            ce: build.class("http://example.com/C").into(),
            i: build.anon("x").into(),
        });
        let mut merged = SetOntology::new_rc();
        add_document(&mut merged, document.clone(), 0, &build);
        add_document(&mut merged, document.clone(), 1, &build);
        add_document(&mut merged, document, 2, &build);
        assert_eq!(merged.iter().count(), 3);
    }
}
