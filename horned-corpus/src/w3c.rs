//! The W3C OWL 2 test cases, run against the built-in reasoners.
//!
//! The cases are read from the W3C's own export, downloaded on first use. Each
//! carries its expected result: consistency, inconsistency, entailment or
//! non-entailment. In scope are the approved and proposed cases of the direct
//! semantics in OWL 2 DL.
//!
//! A reasoner answers questions about an ontology, not whether it entails an
//! arbitrary axiom, so each axiom of a conclusion is turned into a [`Check`]
//! on the premise, extended with fresh names where needed.

use crate::builtin::{adapter, run_worker};
use crate::model::{
    Reasoner, Record, W3cKind, W3cResult, W3cSkip, W3cVerdict, W3cVerdict as Verdict,
};
use anyhow::Context;
use horned_owl::io::{InputFormat, ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::*;
use horned_owl::ontology::declaration_mapped::DeclarationMappedIndex;
use horned_owl::ontology::indexed::OntologyIndex;
use horned_owl::ontology::set::SetOntology;
use horned_owl::resolve::path_to_file_iri;
use horned_owl::vocab::OWL;
use horned_reasoner::{Entailed, Failure, Load, Options, Session, Signature};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use std::io::BufReader;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::rc::Rc;
use std::time::Duration;

const TESTS_URL: &str = "https://www.w3.org/2009/11/owl-test/all.rdf";
const TEST: &str = "http://www.w3.org/2007/OWL/testOntology#";
const RDF_TYPE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";

/// The W3C's export of the test cases, downloaded to `dev/` if missing. It is
/// W3C's, so is not kept in this repository.
pub fn tests_ensure() -> anyhow::Result<PathBuf> {
    let local = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("dev/w3c-owl-tests.rdf");
    if !local.exists() {
        std::fs::create_dir_all(local.parent().expect("the path has a parent"))?;
        eprintln!("Downloading the W3C OWL 2 test cases...");
        let bytes = reqwest::blocking::Client::builder()
            .timeout(Duration::from_secs(120))
            .build()?
            .get(TESTS_URL)
            .send()?
            .error_for_status()?
            .bytes()?;
        let part = local.with_extension("rdf.part");
        std::fs::write(&part, &bytes)?;
        std::fs::rename(&part, &local)?;
    }
    Ok(local)
}

/// One ontology document of a test case.
#[derive(Clone, Debug, PartialEq)]
pub struct Document {
    /// The file extension for its syntax.
    pub ext: &'static str,
    pub text: String,
}

/// One test case, as the export describes it.
#[derive(Clone, Debug, Default)]
pub struct Test {
    pub id: String,
    types: BTreeSet<String>,
    status: BTreeSet<String>,
    semantics: BTreeSet<String>,
    species: BTreeSet<String>,
    pub el: bool,
    premise: Option<Document>,
    conclusion: Option<Document>,
    non_conclusion: Option<Document>,
    /// The documents the premise or conclusion import, by IRI.
    imports: Vec<(String, Document)>,
}

impl Test {
    /// The question the test asks, or why it is out of scope.
    pub fn kind(&self) -> Result<W3cKind, &'static str> {
        let has = |t: &str| self.types.contains(t);
        let kind = if has("PositiveEntailmentTest") {
            W3cKind::Entailment
        } else if has("NegativeEntailmentTest") {
            W3cKind::NonEntailment
        } else if has("InconsistencyTest") {
            W3cKind::Inconsistency
        } else if has("ConsistencyTest") {
            W3cKind::Consistency
        } else {
            return Err("profile identification only");
        };
        if !self.semantics.contains("DIRECT") {
            Err("not of the direct semantics")
        } else if !self.status.contains("Approved") && !self.status.contains("Proposed") {
            Err("neither approved nor proposed")
        } else if !self.species.contains("DL") {
            Err("not in OWL 2 DL")
        } else if self.premise.is_none() {
            Err("no premise")
        } else {
            Ok(kind)
        }
    }

    /// The premise's file name and text.
    pub fn premise(&self) -> Option<(String, &str)> {
        let name: String = self
            .id
            .chars()
            .map(|c| match c {
                c if c.is_ascii_alphanumeric() || "-_".contains(c) => c,
                _ => '_',
            })
            .collect();
        let premise = self.premise.as_ref()?;
        Some((format!("{name}.{}", premise.ext), &premise.text))
    }

    /// Write the documents of the case to `dir`, with a catalog for imports.
    fn write(&self, kind: W3cKind, dir: &Path) -> anyhow::Result<()> {
        let write = |name: &str, document: &Document| {
            std::fs::write(dir.join(format!("{name}.{}", document.ext)), &document.text)
        };
        write("premise", self.premise.as_ref().context("no premise")?)?;
        let conclusion = match kind {
            W3cKind::Entailment => &self.conclusion,
            W3cKind::NonEntailment => &self.non_conclusion,
            W3cKind::Consistency | W3cKind::Inconsistency => &None,
        };
        if let Some(conclusion) = conclusion {
            write("conclusion", conclusion)?;
        }
        let mut catalog = String::from(
            "<?xml version=\"1.0\"?>\n\
             <catalog xmlns=\"urn:oasis:names:tc:entity:xmlns:xml:catalog\">\n",
        );
        for (n, (iri, document)) in self.imports.iter().enumerate() {
            write(&format!("import{n}"), document)?;
            let iri = iri.replace('&', "&amp;").replace('"', "&quot;");
            catalog += &format!("<uri name=\"{iri}\" uri=\"import{n}.{}\"/>\n", document.ext);
        }
        catalog += "</catalog>\n";
        std::fs::write(dir.join("catalog.xml"), catalog)?;
        Ok(())
    }
}

/// `text` with the values in its DOCTYPE double quoted: the RDF/XML parser
/// takes no others, and the W3C's export single quotes them.
fn double_quoted_entities(text: String) -> String {
    let Some(start) = text.find("<!DOCTYPE") else {
        return text;
    };
    let Some(end) = text[start..].find("]>").map(|n| start + n) else {
        return text;
    };
    format!(
        "{}{}{}",
        &text[..start],
        text[start..end].replace('\'', "\""),
        &text[end..]
    )
}

/// The test cases of an export, in order of identifier.
pub fn read_tests(export: &Path) -> anyhow::Result<Vec<Test>> {
    use oxrdf::{NamedOrBlankNode, Term};

    let mut nodes: BTreeMap<String, Vec<(String, Term)>> = BTreeMap::new();
    let text = double_quoted_entities(std::fs::read_to_string(export)?);
    let parser = oxrdfio::RdfParser::from_format(oxrdfio::RdfFormat::RdfXml);
    for quad in parser.for_reader(text.as_bytes()) {
        let quad = quad?;
        let subject = match quad.subject {
            NamedOrBlankNode::NamedNode(n) => n.into_string(),
            NamedOrBlankNode::BlankNode(b) => b.to_string(),
        };
        nodes
            .entry(subject)
            .or_default()
            .push((quad.predicate.into_string(), quad.object));
    }

    // A document of a node, in its normative syntax if it says one.
    let document = |properties: &[(String, Term)], role: &str| {
        let functional = properties.iter().any(|(p, o)| {
            p.ends_with("#normativeSyntax")
                && matches!(o, Term::NamedNode(n) if n.as_str().ends_with("#FUNCTIONAL"))
        });
        let mut syntaxes = [("rdfXml", "rdf"), ("fs", "ofn"), ("owlXml", "owx")];
        if functional {
            syntaxes.swap(0, 1);
        }
        syntaxes.into_iter().find_map(|(syntax, ext)| {
            let wanted = format!("{TEST}{syntax}{role}Ontology");
            properties.iter().find_map(|(p, o)| match o {
                Term::Literal(l) if *p == wanted => Some(Document {
                    ext,
                    text: l.value().to_string(),
                }),
                _ => None,
            })
        })
    };

    let mut tests = Vec::new();
    for properties in nodes.values() {
        let mut test = Test {
            premise: document(properties, "Premise"),
            conclusion: document(properties, "Conclusion"),
            non_conclusion: document(properties, "NonConclusion"),
            ..Test::default()
        };
        for (predicate, object) in properties {
            let local = match object {
                Term::NamedNode(n) => n.as_str().strip_prefix(TEST).unwrap_or(n.as_str()),
                _ => "",
            };
            match predicate.strip_prefix(TEST) {
                None if predicate == RDF_TYPE => {
                    test.types.insert(local.into());
                }
                Some("identifier") => {
                    if let Term::Literal(l) = object {
                        test.id = l.value().into();
                    }
                }
                Some("status") => {
                    test.status.insert(local.into());
                }
                Some("semantics") => {
                    test.semantics.insert(local.into());
                }
                Some("species") => {
                    test.species.insert(local.into());
                }
                Some("profile") => test.el |= local == "EL",
                Some("importedOntology") => {
                    let Some(import) = nodes.get(local) else {
                        continue;
                    };
                    let iri = import.iter().find_map(|(p, o)| match o {
                        Term::NamedNode(n) if p.ends_with("#importedOntologyIRI") => {
                            Some(n.as_str().to_string())
                        }
                        _ => None,
                    });
                    if let (Some(iri), Some(document)) = (iri, document(import, "Input")) {
                        test.imports.push((iri, document));
                    }
                }
                _ => {}
            }
        }
        if !test.id.is_empty() {
            tests.push(test);
        }
    }
    tests.sort_by(|a, b| a.id.cmp(&b.id));
    Ok(tests)
}

/// A question about the premise that decides one claim of a conclusion.
#[derive(Debug)]
enum Check {
    /// The first class is below the second.
    Sub(ClassExpression<RcStr>, ClassExpression<RcStr>),
    /// The class can have no instances.
    Unsatisfiable(ClassExpression<RcStr>),
    Type(NamedIndividual<RcStr>, ClassExpression<RcStr>),
    Value(
        ObjectProperty<RcStr>,
        NamedIndividual<RcStr>,
        NamedIndividual<RcStr>,
    ),
    /// The property chain is below the property.
    Chain(
        Vec<ObjectPropertyExpression<RcStr>>,
        ObjectPropertyExpression<RcStr>,
    ),
    /// The premise has no model with these as well.
    Refute(Vec<Component<RcStr>>),
}

type Ce = ClassExpression<RcStr>;
type Ope = ObjectPropertyExpression<RcStr>;

/// Makes names that no test case uses.
struct Fresh<'a> {
    build: &'a Build<RcStr>,
    n: usize,
}

impl Fresh<'_> {
    fn iri(&mut self) -> String {
        self.n += 1;
        format!("urn:horned-corpus:w3c#fresh{}", self.n)
    }

    fn class(&mut self) -> Class<RcStr> {
        let iri = self.iri();
        self.build.class(iri)
    }

    fn individual(&mut self) -> Individual<RcStr> {
        let iri = self.iri();
        Individual::Named(self.build.named_individual(iri))
    }

    fn thing(&self) -> Ce {
        Ce::Class(self.build.class(OWL::Thing.as_ref()))
    }

    fn nothing(&self) -> Ce {
        Ce::Class(self.build.class(OWL::Nothing.as_ref()))
    }
}

fn some(ope: &Ope, filler: Ce) -> Ce {
    Ce::ObjectSomeValuesFrom {
        ope: ope.clone(),
        bce: Box::new(filler),
    }
}

fn inverse(ope: &Ope) -> Ope {
    match ope {
        Ope::ObjectProperty(p) => Ope::InverseObjectProperty(p.clone()),
        Ope::InverseObjectProperty(p) => Ope::ObjectProperty(p.clone()),
    }
}

fn assertion(ope: &Ope, from: &Individual<RcStr>, to: &Individual<RcStr>) -> Component<RcStr> {
    ObjectPropertyAssertion {
        ope: ope.clone(),
        from: from.clone(),
        to: to.clone(),
    }
    .into()
}

fn named(i: &Individual<RcStr>) -> Result<&NamedIndividual<RcStr>, String> {
    match i {
        Individual::Named(n) => Ok(n),
        Individual::Anonymous(_) => Err("an anonymous individual".into()),
    }
}

/// Each item with the next, the last with the first.
fn cycle<T>(items: &[T]) -> impl Iterator<Item = (&T, &T)> {
    items.iter().zip(items.iter().cycle().skip(1))
}

fn pairs<T>(items: &[T]) -> impl Iterator<Item = (&T, &T)> {
    items
        .iter()
        .enumerate()
        .flat_map(|(n, a)| items[n + 1..].iter().map(move |b| (a, b)))
}

/// The anonymous individuals of a conclusion, which say that something
/// exists: each is read as the class it must be in, which is possible where
/// they make trees.
#[derive(Default)]
struct Anonymous {
    classes: BTreeMap<String, Vec<Ce>>,
    edges: Vec<(Ope, Individual<RcStr>, Individual<RcStr>)>,
}

impl Anonymous {
    fn checks(self, fresh: &Fresh) -> Result<Vec<Check>, String> {
        let label = |i: &Individual<RcStr>| match i {
            Individual::Anonymous(a) => Some(a.0.to_string()),
            Individual::Named(_) => None,
        };
        let mut incoming = BTreeSet::new();
        let mut outgoing: BTreeMap<String, Vec<(Ope, Individual<RcStr>)>> = BTreeMap::new();
        let mut from_named = Vec::new();
        for (ope, from, to) in self.edges {
            let (ope, from, to) = match ope {
                Ope::InverseObjectProperty(p) => (Ope::ObjectProperty(p), to, from),
                ope => (ope, from, to),
            };
            if let Some(to) = label(&to)
                && !incoming.insert(to)
            {
                return Err("an anonymous individual with two incoming edges".into());
            }
            match from {
                Individual::Anonymous(a) => {
                    outgoing.entry(a.0.to_string()).or_default().push((ope, to))
                }
                Individual::Named(n) => from_named.push((n, ope, to)),
            }
        }

        // With at most one incoming edge each, what is reached from a root
        // or a named individual is a tree.
        let mut seen = BTreeSet::new();
        let mut checks = Vec::new();
        for (n, ope, to) in from_named {
            let target = label(&to).expect("one end is anonymous");
            let class = roll_up(&target, &self.classes, &outgoing, &mut seen, fresh);
            checks.push(Check::Type(n, some(&ope, class)));
        }
        let all: BTreeSet<&String> = self.classes.keys().chain(outgoing.keys()).collect();
        for root in all.iter().filter(|a| !incoming.contains(a.as_str())) {
            let class = roll_up(root, &self.classes, &outgoing, &mut seen, fresh);
            // Something is in `class` if making it empty leaves no model.
            checks.push(Check::Refute(vec![
                SubClassOf {
                    sub: class,
                    sup: fresh.nothing(),
                }
                .into(),
            ]));
        }
        if all.iter().any(|a| !seen.contains(a.as_str())) {
            return Err("a cycle of anonymous individuals".into());
        }
        Ok(checks)
    }
}

/// The class that the anonymous individual `label` stands for.
fn roll_up(
    label: &str,
    classes: &BTreeMap<String, Vec<Ce>>,
    outgoing: &BTreeMap<String, Vec<(Ope, Individual<RcStr>)>>,
    seen: &mut BTreeSet<String>,
    fresh: &Fresh,
) -> Ce {
    seen.insert(label.into());
    let mut parts = classes.get(label).cloned().unwrap_or_default();
    for (ope, to) in outgoing.get(label).into_iter().flatten() {
        parts.push(match to {
            Individual::Named(_) => Ce::ObjectHasValue {
                ope: ope.clone(),
                i: to.clone(),
            },
            Individual::Anonymous(a) => some(ope, roll_up(&a.0, classes, outgoing, seen, fresh)),
        });
    }
    match parts.len() {
        0 => fresh.thing(),
        1 => parts.remove(0),
        _ => Ce::ObjectIntersectionOf(parts),
    }
}

/// The checks that `conclusion` is entailed if all pass: none for one with no
/// logical axioms. An error says what cannot be checked.
fn checks(conclusion: &SetOntology<RcStr>, fresh: &mut Fresh) -> Result<Vec<Check>, String> {
    use Component as C;

    let mut checks = Vec::new();
    let mut anonymous = Anonymous::default();
    for ac in conclusion.iter() {
        match &ac.component {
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
            | C::AnnotationPropertyRange(_) => {}
            C::SubClassOf(a) => checks.push(Check::Sub(a.sub.clone(), a.sup.clone())),
            C::EquivalentClasses(a) => {
                checks.extend(cycle(&a.0).map(|(x, y)| Check::Sub(x.clone(), y.clone())))
            }
            C::DisjointClasses(a) => checks.extend(pairs(&a.0).map(|(x, y)| {
                Check::Unsatisfiable(Ce::ObjectIntersectionOf(vec![x.clone(), y.clone()]))
            })),
            C::DisjointUnion(a) => {
                let whole = Ce::Class(a.0.clone());
                let union = Ce::ObjectUnionOf(a.1.clone());
                checks.push(Check::Sub(whole.clone(), union.clone()));
                checks.push(Check::Sub(union, whole));
                checks.extend(pairs(&a.1).map(|(x, y)| {
                    Check::Unsatisfiable(Ce::ObjectIntersectionOf(vec![x.clone(), y.clone()]))
                }));
            }
            C::ClassAssertion(a) => match &a.i {
                Individual::Named(n) => checks.push(Check::Type(n.clone(), a.ce.clone())),
                Individual::Anonymous(b) => anonymous
                    .classes
                    .entry(b.0.to_string())
                    .or_default()
                    .push(a.ce.clone()),
            },
            C::SameIndividual(a) => {
                for (x, y) in a.0.iter().zip(a.0.iter().skip(1)) {
                    named(x)?;
                    named(y)?;
                    checks.push(Check::Refute(vec![
                        DifferentIndividuals(vec![x.clone(), y.clone()]).into(),
                    ]));
                }
            }
            C::DifferentIndividuals(a) => {
                for (x, y) in pairs(&a.0) {
                    named(x)?;
                    named(y)?;
                    checks.push(Check::Refute(vec![
                        SameIndividual(vec![x.clone(), y.clone()]).into(),
                    ]));
                }
            }
            C::ObjectPropertyAssertion(a) => match (&a.from, &a.to) {
                (Individual::Named(from), Individual::Named(to)) => checks.push(match &a.ope {
                    Ope::ObjectProperty(p) => Check::Value(p.clone(), from.clone(), to.clone()),
                    Ope::InverseObjectProperty(p) => {
                        Check::Value(p.clone(), to.clone(), from.clone())
                    }
                }),
                _ => anonymous
                    .edges
                    .push((a.ope.clone(), a.from.clone(), a.to.clone())),
            },
            C::NegativeObjectPropertyAssertion(a) => {
                named(&a.from)?;
                named(&a.to)?;
                checks.push(Check::Refute(vec![assertion(&a.ope, &a.from, &a.to)]));
            }
            C::DataPropertyAssertion(a) => {
                named(&a.from)?;
                checks.push(Check::Refute(vec![
                    NegativeDataPropertyAssertion {
                        dp: a.dp.clone(),
                        from: a.from.clone(),
                        to: a.to.clone(),
                    }
                    .into(),
                ]));
            }
            C::NegativeDataPropertyAssertion(a) => {
                named(&a.from)?;
                checks.push(Check::Refute(vec![
                    DataPropertyAssertion {
                        dp: a.dp.clone(),
                        from: a.from.clone(),
                        to: a.to.clone(),
                    }
                    .into(),
                ]));
            }
            C::SubObjectPropertyOf(a) => {
                let chain = match &a.sub {
                    SubObjectPropertyExpression::ObjectPropertyChain(c) => c.clone(),
                    SubObjectPropertyExpression::ObjectPropertyExpression(p) => vec![p.clone()],
                };
                checks.push(Check::Chain(chain, a.sup.clone()));
            }
            C::EquivalentObjectProperties(a) => {
                checks.extend(cycle(&a.0).map(|(x, y)| Check::Chain(vec![x.clone()], y.clone())))
            }
            C::InverseObjectProperties(a) => {
                let (r, s) = (
                    Ope::ObjectProperty(a.0.clone()),
                    Ope::ObjectProperty(a.1.clone()),
                );
                checks.push(Check::Chain(vec![r.clone()], inverse(&s)));
                checks.push(Check::Chain(vec![s], inverse(&r)));
            }
            C::SymmetricObjectProperty(a) => {
                checks.push(Check::Chain(vec![a.0.clone()], inverse(&a.0)))
            }
            C::TransitiveObjectProperty(a) => {
                checks.push(Check::Chain(vec![a.0.clone(), a.0.clone()], a.0.clone()))
            }
            C::AsymmetricObjectProperty(a) => {
                let (x, y) = (fresh.individual(), fresh.individual());
                checks.push(Check::Refute(vec![
                    assertion(&a.0, &x, &y),
                    assertion(&a.0, &y, &x),
                ]));
            }
            C::DisjointObjectProperties(a) => {
                for (r, s) in pairs(&a.0) {
                    let (x, y) = (fresh.individual(), fresh.individual());
                    checks.push(Check::Refute(vec![
                        assertion(r, &x, &y),
                        assertion(s, &x, &y),
                    ]));
                }
            }
            C::ReflexiveObjectProperty(a) => {
                checks.push(Check::Sub(fresh.thing(), Ce::ObjectHasSelf(a.0.clone())))
            }
            C::IrreflexiveObjectProperty(a) => {
                checks.push(Check::Unsatisfiable(Ce::ObjectHasSelf(a.0.clone())))
            }
            C::FunctionalObjectProperty(a) => checks.push(at_most_one(&a.0, fresh)),
            C::InverseFunctionalObjectProperty(a) => {
                checks.push(at_most_one(&inverse(&a.0), fresh))
            }
            C::ObjectPropertyDomain(a) => {
                checks.push(Check::Sub(some(&a.ope, fresh.thing()), a.ce.clone()))
            }
            C::ObjectPropertyRange(a) => checks.push(Check::Sub(
                fresh.thing(),
                Ce::ObjectAllValuesFrom {
                    ope: a.ope.clone(),
                    bce: Box::new(a.ce.clone()),
                },
            )),
            C::DataPropertyRange(a) => checks.push(Check::Sub(
                fresh.thing(),
                Ce::DataAllValuesFrom {
                    dp: a.dp.clone(),
                    dr: a.dr.clone(),
                },
            )),
            other => return Err(format!("a {:?} axiom", other.kind())),
        }
    }
    checks.extend(anonymous.checks(fresh)?);
    Ok(checks)
}

fn at_most_one(ope: &Ope, fresh: &Fresh) -> Check {
    Check::Sub(
        fresh.thing(),
        Ce::ObjectMaxCardinality {
            n: 1,
            ope: ope.clone(),
            bce: Box::new(fresh.thing()),
        },
    )
}

/// Whether a reasoner says a claim holds, and whether it would have said so
/// if it did: what is said to be entailed is, but a "no" is only as good as
/// the answer is complete.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Claim {
    entailed: bool,
    complete: bool,
}

fn claim<T>(reply: horned_reasoner::Reply<T>, entailed: impl FnOnce(&T) -> bool) -> Claim {
    Claim {
        entailed: entailed(&reply.value),
        complete: reply.completeness == horned_reasoner::Completeness::Complete,
    }
}

fn holds<T>(value: &Entailed<T>, check: impl FnOnce(&T) -> bool) -> bool {
    match value {
        Entailed::Everything => true,
        Entailed::Only(t) => check(t),
    }
}

struct Premise<'a> {
    reasoner: Box<dyn horned_reasoner::Reasoner<RcStr>>,
    ontology: SetOntology<RcStr>,
    /// The classes of the premise.
    classes: BTreeSet<IRI<RcStr>>,
    /// The session for the premise alone, kept as it is asked repeatedly.
    alone: Option<Box<dyn Session<RcStr>>>,
    fresh: Fresh<'a>,
}

impl Premise<'_> {
    fn load(&self, extra: Vec<Component<RcStr>>) -> Result<Box<dyn Session<RcStr>>, Failure> {
        let mut ontology = self.ontology.clone();
        for component in extra {
            ontology.insert(component);
        }
        self.reasoner.load(ontology, &Options::default())
    }

    /// Ask a question of the premise with `extra`.
    fn with<T>(
        &mut self,
        extra: Vec<Component<RcStr>>,
        question: impl FnOnce(&mut dyn Session<RcStr>) -> T,
    ) -> Result<T, Failure> {
        if !extra.is_empty() {
            return Ok(question(self.load(extra)?.as_mut()));
        }
        let mut session = match self.alone.take() {
            Some(session) => session,
            None => self.load(extra)?,
        };
        let answer = question(session.as_mut());
        self.alone = Some(session);
        Ok(answer)
    }

    /// A class equivalent to `ce`, adding what makes it so to `extra`.
    fn define(&mut self, ce: &Ce, extra: &mut Vec<Component<RcStr>>) -> Class<RcStr> {
        let class = match ce {
            Ce::Class(c) => c.clone(),
            _ => {
                let class = self.fresh.class();
                extra.push(EquivalentClasses(vec![class.clone().into(), ce.clone()]).into());
                class
            }
        };
        // A reasoner answers only about the classes it is given.
        let name = class.0.as_ref();
        if !self.classes.contains(&class.0)
            && name != OWL::Thing.as_ref()
            && name != OWL::Nothing.as_ref()
        {
            extra.push(DeclareClass(class.clone()).into());
        }
        class
    }

    fn inconsistent(&mut self, extra: Vec<Component<RcStr>>) -> Result<Claim, Failure> {
        let reply = self.with(extra, |s| s.consistency())??;
        Ok(claim(reply, |consistent| !consistent))
    }

    fn ask(&mut self, check: &Check) -> Result<Claim, Failure> {
        let mut extra = Vec::new();
        Ok(match check {
            Check::Sub(sub, sup) => {
                let sub = self.define(sub, &mut extra);
                let sup = self.define(sup, &mut extra);
                claim(self.with(extra, |s| s.classify())??, |v| {
                    holds(v, |h| h.is_below(&sub.0, &sup.0))
                })
            }
            Check::Unsatisfiable(ce) => {
                let class = self.define(ce, &mut extra);
                claim(self.with(extra, |s| s.unsatisfiable())??, |v| {
                    holds(v, |unsatisfiable| unsatisfiable.contains(&class.0))
                })
            }
            Check::Type(individual, ce) => {
                let class = self.define(ce, &mut extra);
                match self.with(extra, |s| s.realise())? {
                    Ok(reply) => claim(reply, |v| {
                        holds(v, |types| {
                            class.0.as_ref() == OWL::Thing.as_ref()
                                || types
                                    .get(&individual.0)
                                    .is_some_and(|t| t.contains(&class.0))
                        })
                    }),
                    Err(Failure::NotSupported) => self.inconsistent(vec![
                        ClassAssertion {
                            ce: Ce::ObjectComplementOf(Box::new(ce.clone())),
                            i: individual.clone().into(),
                        }
                        .into(),
                    ])?,
                    Err(failure) => return Err(failure),
                }
            }
            Check::Value(property, from, to) => {
                match self.with(extra, |s| s.object_property_values())? {
                    Ok(reply) => claim(reply, |v| {
                        holds(v, |values| {
                            values.contains(&(from.0.clone(), property.0.clone(), to.0.clone()))
                        })
                    }),
                    Err(Failure::NotSupported) => self.inconsistent(vec![
                        NegativeObjectPropertyAssertion {
                            ope: Ope::ObjectProperty(property.clone()),
                            from: from.clone().into(),
                            to: to.clone().into(),
                        }
                        .into(),
                    ])?,
                    Err(failure) => return Err(failure),
                }
            }
            // The chain holds along a path of new classes exactly when it is
            // entailed.
            Check::Chain(chain, sup) => {
                let nodes: Vec<Ce> = (0..=chain.len())
                    .map(|_| self.fresh.class().into())
                    .collect();
                for (n, ope) in chain.iter().enumerate() {
                    extra.push(
                        SubClassOf {
                            sub: nodes[n].clone(),
                            sup: some(ope, nodes[n + 1].clone()),
                        }
                        .into(),
                    );
                }
                let first = self.define(&nodes[0], &mut extra);
                let end = some(sup, nodes[chain.len()].clone());
                let end = self.define(&end, &mut extra);
                claim(self.with(extra, |s| s.classify())??, |v| {
                    holds(v, |h| h.is_below(&first.0, &end.0))
                })
            }
            Check::Refute(axioms) => self.inconsistent(axioms.clone())?,
        })
    }
}

/// The verdict on `claims`, one for each check of a test of `kind`; for the
/// consistency tests, the one claim is of inconsistency.
fn judge(kind: W3cKind, claims: &[Claim]) -> Verdict {
    let all = claims.iter().all(|c| c.entailed);
    let refuted = claims.iter().any(|c| !c.entailed && c.complete);
    match kind {
        W3cKind::Entailment | W3cKind::Inconsistency => {
            if all {
                Verdict::Pass
            } else if refuted {
                Verdict::Wrong
            } else {
                Verdict::Missed
            }
        }
        W3cKind::NonEntailment | W3cKind::Consistency => {
            if all {
                Verdict::Wrong
            } else if refuted {
                Verdict::Pass
            } else {
                Verdict::PassUnproven
            }
        }
    }
}

fn failure_verdict(failure: &Failure) -> Verdict {
    match failure {
        Failure::NotSupported | Failure::Declined(_) => Verdict::Declined,
        Failure::GaveUp(_) => Verdict::GaveUp,
        Failure::Timeout => Verdict::Timeout,
        Failure::OutOfMemory => Verdict::OutOfMemory,
        Failure::Crashed(_) => Verdict::Crashed,
        Failure::Input(_) => Verdict::Unread,
    }
}

/// What a worker says.
#[derive(Serialize, Deserialize, Debug)]
struct Response {
    verdict: W3cVerdict,
    detail: Option<String>,
}

fn response(verdict: Verdict, detail: impl Into<String>) -> Response {
    let detail: String = detail.into().chars().take(300).collect();
    Response {
        verdict,
        detail: (!detail.is_empty()).then_some(detail),
    }
}

fn find(dir: &Path, name: &str) -> Option<PathBuf> {
    ["rdf", "ofn", "owx"]
        .iter()
        .map(|ext| dir.join(format!("{name}.{ext}")))
        .find(|p| p.is_file())
}

fn config<'a>(
    build: &'a Build<RcStr>,
    path: &Path,
    catalog: &Path,
) -> anyhow::Result<RDFParserConfiguration<RcStr, &'a Build<RcStr>>> {
    let mut config = ParserConfiguration::new(build);
    config.local_only = true;
    config.catalog = Some(Rc::new(horned_catalog::Catalog::from_path(catalog)?));
    let ext = path.extension().and_then(|e| e.to_str());
    config.input_format = match ext {
        Some("ofn") => Some(InputFormat::OFN),
        Some("owx") => Some(InputFormat::OWX),
        _ => None,
    };
    let mut config: RDFParserConfiguration<RcStr, _> = config.into();
    config.format = (ext == Some("rdf")).then_some(oxrdfio::RdfFormat::RdfXml);
    Ok(config)
}

/// A `HornedError` cannot cross threads, so cannot be an `anyhow` one.
fn text(e: horned_owl::error::HornedError) -> anyhow::Error {
    anyhow::anyhow!("{e}")
}

/// The conclusion at `path`, whose RDF may rely on declarations of `premise`.
fn read_conclusion(
    build: &Build<RcStr>,
    path: &Path,
    catalog: &Path,
    premise: &SetOntology<RcStr>,
) -> anyhow::Result<SetOntology<RcStr>> {
    let mut reader = BufReader::new(std::fs::File::open(path)?);
    let config = config(build, path, catalog)?;
    Ok(match path.extension().and_then(|e| e.to_str()) {
        Some("ofn") => {
            horned_owl::io::ofn::reader::read(&mut reader, config.common)
                .map_err(text)?
                .0
        }
        Some("owx") => {
            horned_owl::io::owx::reader::read(&mut reader, config.common)
                .map_err(text)?
                .0
        }
        _ => {
            let mut declarations = DeclarationMappedIndex::<RcStr, RcAnnotatedComponent>::default();
            for ac in premise.iter() {
                declarations.index_insert(Rc::new(ac.clone()));
            }
            let mut parser = horned_owl::io::rdf::reader::parser_with_build::<
                RcStr,
                RcAnnotatedComponent,
                horned_owl::io::rdf::reader::ConcreteRcRDFOntology,
                _,
                _,
            >(&mut reader, config)
            .map_err(text)?;
            parser.parse_declarations().map_err(text)?;
            parser.finish_parse(&[&declarations]).map_err(text)?;
            let (ontology, incomplete) = parser.as_ontology_and_incomplete();
            anyhow::ensure!(incomplete.is_complete(), "did not parse completely");
            ontology.into()
        }
    })
}

fn respond(reasoner: Reasoner, kind: W3cKind, dir: &Path) -> anyhow::Result<Response> {
    let adapter = adapter(reasoner)?;
    let build = Build::new_rc();
    let catalog = dir.join("catalog.xml");
    let path = find(dir, "premise").context("no premise")?;
    let ontology = horned_reasoner::read_closure(
        &path_to_file_iri(&build, &path),
        config(&build, &path, &catalog)?,
    );
    let ontology = match ontology {
        Ok(ontology) => ontology,
        Err(e) => return Ok(response(Verdict::Unread, format!("premise: {e}"))),
    };

    let mut premise = Premise {
        reasoner: adapter,
        classes: Signature::of(&ontology).classes,
        alone: None,
        ontology,
        fresh: Fresh {
            build: &build,
            n: 0,
        },
    };
    let checks = match kind {
        W3cKind::Consistency | W3cKind::Inconsistency => vec![Check::Refute(vec![])],
        W3cKind::Entailment | W3cKind::NonEntailment => {
            let path = find(dir, "conclusion").context("no conclusion")?;
            let conclusion = match read_conclusion(&build, &path, &catalog, &premise.ontology) {
                Ok(conclusion) => conclusion,
                Err(e) => return Ok(response(Verdict::Unread, format!("conclusion: {e}"))),
            };
            match checks(&conclusion, &mut premise.fresh) {
                Ok(checks) => checks,
                Err(what) => {
                    return Ok(response(
                        Verdict::NotChecked,
                        format!("conclusion has {what}"),
                    ));
                }
            }
        }
    };
    if checks.is_empty() && kind == W3cKind::NonEntailment {
        return Ok(response(
            Verdict::NotChecked,
            "conclusion has no logical axioms",
        ));
    }

    let mut claims = Vec::new();
    let mut unproven = Vec::new();
    for check in &checks {
        match premise.ask(check) {
            Ok(claim) => {
                if !claim.entailed {
                    unproven.push(format!("{check:?}"));
                }
                claims.push(claim);
            }
            Err(failure) => {
                return Ok(response(failure_verdict(&failure), failure.to_string()));
            }
        }
    }
    let verdict = judge(kind, &claims);
    let detail = match (verdict, kind) {
        (Verdict::Wrong | Verdict::Missed, W3cKind::Entailment) => {
            format!("not entailed: {}", unproven.join(", "))
        }
        _ => String::new(),
    };
    Ok(response(verdict, detail))
}

/// Run one case, written to `dir`, writing a response to `output`.
pub fn work(reasoner: Reasoner, kind: W3cKind, dir: &Path, output: &Path) -> anyhow::Result<()> {
    let response = respond(reasoner, kind, dir)?;
    std::fs::write(output, serde_json::to_vec(&response)?)?;
    Ok(())
}

/// Runs cases in worker processes of this program.
pub struct Runner {
    pub timeout: Duration,
    /// Bytes each worker may allocate.
    pub memory: u64,
}

impl Runner {
    /// The records of `test`: one for each of `reasoners`, or why it is
    /// skipped.
    pub fn run(&self, test: &Test, reasoners: &[Reasoner]) -> anyhow::Result<Vec<Record>> {
        let kind = match test.kind() {
            Ok(kind) => kind,
            Err(reason) => {
                return Ok(vec![Record::W3cSkip(W3cSkip {
                    test: test.id.clone(),
                    reason: reason.into(),
                })]);
            }
        };
        reasoners
            .iter()
            .map(|&reasoner| {
                let dir = crate::reason::temp_dir()?;
                test.write(kind, &dir)?;
                let output = dir.join("response.json");
                let mut command = Command::new(std::env::current_exe()?);
                command
                    .arg("w3c-worker")
                    .arg(reasoner.robot_name())
                    .arg(kind.name())
                    .arg(&dir)
                    .arg(&output);
                let exit = run_worker(command, &dir, self.timeout, self.memory)?;
                let answered = std::fs::read(&output)
                    .ok()
                    .and_then(|bytes| serde_json::from_slice::<Response>(&bytes).ok());
                let response = match answered {
                    _ if exit.timed_out => response(Verdict::Timeout, ""),
                    Some(answered) if exit.success() => answered,
                    _ => {
                        let (outcome, error) = exit.death();
                        let verdict = match outcome {
                            crate::model::ReasonOutcome::OutOfMemory => Verdict::OutOfMemory,
                            _ => Verdict::Crashed,
                        };
                        response(verdict, error.unwrap_or_default())
                    }
                };
                let _ = std::fs::remove_dir_all(&dir);
                Ok(Record::W3c(W3cResult {
                    test: test.id.clone(),
                    kind,
                    el: test.el,
                    reasoner,
                    version: adapter(reasoner)?.info().version.to_string(),
                    verdict: response.verdict,
                    elapsed_ms: exit.elapsed_ms,
                    detail: response.detail,
                }))
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn claim(entailed: bool, complete: bool) -> Claim {
        Claim { entailed, complete }
    }

    #[test]
    fn what_is_not_found_counts_only_if_the_answer_is_complete() {
        let verdicts = |kind| {
            [
                judge(kind, &[claim(true, false)]),
                judge(kind, &[claim(false, true)]),
                judge(kind, &[claim(false, false)]),
            ]
        };
        for kind in [W3cKind::Entailment, W3cKind::Inconsistency] {
            assert_eq!(
                verdicts(kind),
                [Verdict::Pass, Verdict::Wrong, Verdict::Missed]
            );
        }
        for kind in [W3cKind::NonEntailment, W3cKind::Consistency] {
            assert_eq!(
                verdicts(kind),
                [Verdict::Wrong, Verdict::Pass, Verdict::PassUnproven]
            );
        }
        // A conclusion is not entailed if any one of its axioms is not.
        assert_eq!(
            judge(
                W3cKind::NonEntailment,
                &[claim(true, true), claim(false, true)]
            ),
            Verdict::Pass
        );
    }

    #[test]
    fn scope() {
        let mut test = Test {
            premise: Some(Document {
                ext: "ofn",
                text: String::new(),
            }),
            ..Test::default()
        };
        test.types.insert("ProfileIdentificationTest".into());
        assert_eq!(test.kind(), Err("profile identification only"));
        test.types.insert("ConsistencyTest".into());
        test.semantics.insert("DIRECT".into());
        test.status.insert("Approved".into());
        assert_eq!(test.kind(), Err("not in OWL 2 DL"));
        test.species.insert("DL".into());
        assert_eq!(test.kind(), Ok(W3cKind::Consistency));
        test.types.insert("PositiveEntailmentTest".into());
        assert_eq!(test.kind(), Ok(W3cKind::Entailment));
    }
}
