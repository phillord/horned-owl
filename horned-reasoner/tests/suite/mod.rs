//! Checks any reasoner against the [`cases`].

pub mod cases;

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Debug;
use std::num::NonZeroUsize;

use horned_owl::io::ParserConfiguration;
use horned_owl::model::{Build, Component, IRI, Literal, RcStr};
use horned_owl::ontology::set::SetOntology;
use horned_reasoner::{
    Answer, Completeness, DataAssertions, Entailed, Entailment, Failure, Hierarchy, Justification,
    Load, ObjectAssertions, Options, Profile, PropertyHierarchies, Reasoner, Signature, Task,
    Types,
};

use cases::{Case, Truth};

const PREFIXES: &str = "Prefix(:=<http://example.org/hr#>)\n\
                        Prefix(owl:=<http://www.w3.org/2002/07/owl#>)\n\
                        Prefix(xsd:=<http://www.w3.org/2001/XMLSchema#>)\n";
const OWL: &str = "http://www.w3.org/2002/07/owl#";

pub fn parse(text: &str) -> SetOntology<RcStr> {
    let (ontology, _) = horned_owl::io::ofn::reader::read(
        &mut text.as_bytes(),
        ParserConfiguration::new(Build::new_rc()),
    )
    .unwrap_or_else(|e| panic!("{e}\n{text}"));
    ontology
}

fn axioms(texts: &[&str]) -> Justification<RcStr> {
    parse(&format!("{PREFIXES}Ontology(\n{})", texts.join("\n")))
        .into_iter()
        .filter(|ac| {
            !matches!(
                ac.component,
                Component::OntologyID(_) | Component::DocIRI(_)
            )
        })
        .collect()
}

fn iri(name: &str) -> IRI<RcStr> {
    let build = Build::new_rc();
    match name {
        "Thing" => build.iri(format!("{OWL}Thing")),
        _ => build.iri(format!("http://example.org/hr#{name}")),
    }
}

fn literal(text: &str) -> Literal<RcStr> {
    let ontology = axioms(&[&format!("DataPropertyAssertion(:p :i {text})")]);
    match &ontology.first().expect("one axiom").component {
        Component::DataPropertyAssertion(a) => a.to.clone(),
        other => panic!("{other:?}"),
    }
}

fn hierarchy(
    kind: &str,
    members: &BTreeSet<IRI<RcStr>>,
    terms: &str,
    unsatisfiable: &str,
) -> Hierarchy<RcStr> {
    let build = Build::new_rc();
    let (top, bottom) = match kind {
        "class" => ("Thing", "Nothing"),
        "object" => ("topObjectProperty", "bottomObjectProperty"),
        _ => ("topDataProperty", "bottomDataProperty"),
    };
    let top = build.iri(format!("{OWL}{top}"));
    let name = |n: &str| if n == "Thing" { top.clone() } else { iri(n) };
    let mut pairs = Vec::new();
    for term in terms.split_whitespace() {
        if let Some((a, b)) = term.split_once('<') {
            pairs.push((name(a), name(b)));
        } else {
            let (a, b) = term.split_once('=').expect("A<B or A=B");
            pairs.push((name(a), name(b)));
            pairs.push((name(b), name(a)));
        }
    }
    Hierarchy::new(
        top.clone(),
        build.iri(format!("{OWL}{bottom}")),
        members.iter().cloned(),
        pairs,
        unsatisfiable.split_whitespace().map(iri),
    )
}

/// Everything a case entails, in the forms a session answers in.
struct Expected {
    unsatisfiable: Entailed<BTreeSet<IRI<RcStr>>>,
    classes: Entailed<Hierarchy<RcStr>>,
    properties: Entailed<PropertyHierarchies<RcStr>>,
    types: Entailed<Types<RcStr>>,
    object_values: Entailed<ObjectAssertions<RcStr>>,
    data_values: Entailed<DataAssertions<RcStr>>,
}

fn expected(signature: &Signature<RcStr>, truth: &Option<Truth>) -> Expected {
    let Some(truth) = truth else {
        return Expected {
            unsatisfiable: Entailed::Everything,
            classes: Entailed::Everything,
            properties: Entailed::Everything,
            types: Entailed::Everything,
            object_values: Entailed::Everything,
            data_values: Entailed::Everything,
        };
    };
    let classes = hierarchy(
        "class",
        &signature.classes,
        truth.classes,
        truth.unsatisfiable,
    );
    let mut types: Types<RcStr> = signature
        .individuals
        .iter()
        .map(|i| (i.clone(), BTreeSet::from([iri("Thing")])))
        .collect();
    for (individual, names) in truth.types {
        types
            .get_mut(&iri(individual))
            .expect("an individual of the ontology")
            .extend(names.split_whitespace().map(iri));
    }
    // Classes equivalent to the top are types of every individual.
    let top: Vec<_> = classes
        .equivalents(&iri("Thing"))
        .into_iter()
        .flatten()
        .cloned()
        .collect();
    for of in types.values_mut() {
        of.extend(top.iter().cloned());
    }
    let object_values = truth
        .values
        .iter()
        .map(|v| {
            let mut w = v.split_whitespace().map(iri);
            (w.next().unwrap(), w.next().unwrap(), w.next().unwrap())
        })
        .collect();
    let data_values = truth
        .data_values
        .iter()
        .map(|(i, p, v)| (iri(i), iri(p), literal(v)))
        .collect();
    Expected {
        unsatisfiable: Entailed::Only(classes.unsatisfiable().clone()),
        classes: Entailed::Only(classes),
        properties: Entailed::Only(PropertyHierarchies {
            object: hierarchy(
                "object",
                &signature.object_properties,
                truth.object_properties,
                truth.unsatisfiable_object_properties,
            ),
            data: hierarchy(
                "data",
                &signature.data_properties,
                truth.data_properties,
                "",
            ),
        }),
        types: Entailed::Only(types),
        object_values: Entailed::Only(object_values),
        data_values: Entailed::Only(data_values),
    }
}

/// Is everything `got` claims also in `truth`?
fn within<T>(got: &Entailed<T>, truth: &Entailed<T>, part: impl Fn(&T, &T) -> bool) -> bool {
    match (got, truth) {
        (_, Entailed::Everything) => true,
        (Entailed::Everything, Entailed::Only(_)) => false,
        (Entailed::Only(g), Entailed::Only(t)) => part(g, t),
    }
}

fn below(got: &Hierarchy<RcStr>, truth: &Hierarchy<RcStr>) -> bool {
    let names: Vec<_> = got.nodes().flatten().collect();
    got.unsatisfiable().is_subset(truth.unsatisfiable())
        && names.iter().all(|a| {
            names
                .iter()
                .all(|b| !got.is_below(a, b) || truth.is_below(a, b))
        })
}

fn fewer_types(got: &Types<RcStr>, truth: &Types<RcStr>) -> bool {
    let none = BTreeSet::new();
    let truth: &BTreeMap<_, _> = truth;
    got.iter()
        .all(|(i, t)| t.is_subset(truth.get(i).unwrap_or(&none)))
}

struct Check<'a> {
    tasks: &'a [Task],
    required: bool,
    wrong: Vec<String>,
}

impl Check<'_> {
    fn answer<T: PartialEq + Debug>(
        &mut self,
        what: &str,
        task: Task,
        answer: Answer<T>,
        truth: &T,
        sound: impl Fn(&T, &T) -> bool,
    ) {
        let mut wrong = |why: String| self.wrong.push(format!("{what}: {why}"));
        if !self.tasks.contains(&task) {
            if !matches!(answer, Err(Failure::NotSupported)) {
                wrong(format!("not listed in its tasks, yet gave {answer:?}"));
            }
            return;
        }
        match answer {
            Ok(reply) => {
                if !sound(&reply.value, truth) {
                    wrong(format!("claims what is not entailed: {:?}", reply.value));
                }
                let incomplete = matches!(reply.completeness, Completeness::Incomplete(_));
                let held = self.required || reply.completeness == Completeness::Complete;
                if held && reply.value != *truth {
                    wrong(format!(
                        "{:?}\n  got      {:?}\n  expected {truth:?}",
                        reply.completeness, reply.value
                    ));
                }
                if self.required && incomplete {
                    wrong(format!("{:?}", reply.completeness));
                }
            }
            Err(failure) => {
                let honest = matches!(
                    failure,
                    Failure::Declined(_) | Failure::GaveUp(_) | Failure::Timeout
                );
                if self.required || !honest {
                    wrong(failure.to_string());
                }
            }
        }
    }
}

/// Is a reasoner for `has` expected to answer an ontology in `needs`?
fn covers(has: Profile, needs: Profile) -> bool {
    has == needs || has == Profile::OWL2DL
}

/// Ask `reasoner` every question about `case`, and panic listing what is wrong.
pub fn check(reasoner: &dyn Reasoner<RcStr>, case: Case) {
    check_with(reasoner, case, &Options::default());
}

pub fn check_with(reasoner: &dyn Reasoner<RcStr>, case: Case, options: &Options) {
    let info = reasoner.info();
    let ontology = parse(case.ontology);
    let truth = expected(&Signature::of(&ontology), &case.truth);
    let mut check = Check {
        tasks: info.tasks,
        required: options.time_limit.is_none()
            && case
                .required
                .is_some_and(|p| info.profile.is_some_and(|has| covers(has, p)))
            && (info.data || !case.needs_data),
        wrong: Vec::new(),
    };
    let mut session = match reasoner.load(ontology.clone(), options) {
        Ok(session) => session,
        Err(failure) => {
            assert!(!check.required, "load: {failure}");
            return;
        }
    };

    check.answer(
        "consistency",
        Task::Consistency,
        session.consistency(),
        &case.truth.is_some(),
        |got, truth| *got || !*truth,
    );
    check.answer(
        "unsatisfiable",
        Task::Unsatisfiable,
        session.unsatisfiable(),
        &truth.unsatisfiable,
        |g, t| within(g, t, |g, t| g.is_subset(t)),
    );
    check.answer(
        "classify",
        Task::Classify,
        session.classify(),
        &truth.classes,
        |g, t| within(g, t, below),
    );
    check.answer(
        "properties",
        Task::Properties,
        session.properties(),
        &truth.properties,
        |g, t| {
            within(g, t, |g, t| {
                below(&g.object, &t.object) && below(&g.data, &t.data)
            })
        },
    );
    check.answer(
        "realise",
        Task::Realise,
        session.realise(),
        &truth.types,
        |g, t| within(g, t, fewer_types),
    );
    check.answer(
        "object property values",
        Task::ObjectPropertyValues,
        session.object_property_values(),
        &truth.object_values,
        |g, t| within(g, t, |g, t| g.is_subset(t)),
    );
    check.answer(
        "data property values",
        Task::DataPropertyValues,
        session.data_property_values(),
        &truth.data_values,
        |g, t| within(g, t, |g, t| g.is_subset(t)),
    );
    for (goal, justifications) in case.explanations {
        let words: Vec<&str> = goal.split_whitespace().collect();
        let entailment = match words[..] {
            ["inconsistent"] => Entailment::Inconsistent,
            ["unsat", c] => Entailment::Unsatisfiable(iri(c)),
            ["sub", sub, sup] => Entailment::SubClassOf {
                sub: iri(sub),
                sup: iri(sup),
            },
            ["type", i, c] => Entailment::ClassAssertion {
                individual: iri(i),
                class: iri(c),
            },
            _ => panic!("unknown goal {goal}"),
        };
        let truth: BTreeSet<_> = justifications.iter().map(|j| axioms(j)).collect();
        let answer = session
            .explain(&entailment, NonZeroUsize::new(10).unwrap())
            .map(|reply| horned_reasoner::Reply {
                value: reply.value.into_iter().collect::<BTreeSet<_>>(),
                completeness: reply.completeness,
            });
        check.answer(
            &format!("explain {goal}"),
            Task::Explain,
            answer,
            &truth,
            |g, t| g.is_subset(t),
        );
    }

    assert!(
        check.wrong.is_empty(),
        "{} is wrong:\n{}",
        info.name,
        check.wrong.join("\n")
    );
}
