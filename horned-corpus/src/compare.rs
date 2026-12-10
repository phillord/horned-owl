//! Comparing reasoners' answers: consistency, unsatisfiable classes, direct
//! subsumptions and the types of individuals.

use crate::model::{Comparison, Difference, Reasoner, TypeComparison};
use std::collections::{BTreeMap, BTreeSet};

const THING: &str = "http://www.w3.org/2002/07/owl#Thing";
const NOTHING: &str = "http://www.w3.org/2002/07/owl#Nothing";

/// How many differing items a [`Difference`] names.
const SAMPLE: usize = 3;

/// What one reasoner said about one ontology.
#[derive(Debug, Clone, PartialEq)]
pub struct Answer {
    pub consistent: bool,
    /// Unsatisfiable named classes, without `owl:Nothing`.
    pub unsatisfiable: BTreeSet<String>,
    /// `(sub, super)` pairs of satisfiable named classes where `super` is a
    /// direct superclass of `sub` or equivalent to it.
    pub subsumptions: BTreeSet<(String, String)>,
    /// Whether the reasoner is complete for this ontology.
    pub complete: bool,
    /// `None` if the individuals were not realised: there are none, the
    /// ontology is inconsistent, or the reasoner gave no types.
    pub types: Option<Types>,
}

/// The types of the named individuals.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Types {
    /// `(individual, class)` for every named class an individual is an
    /// instance of, `owl:Thing` apart.
    pub of: BTreeSet<(String, String)>,
    /// Whether the reasoner is complete for them.
    pub complete: bool,
}

impl Types {
    pub fn new(complete: bool) -> Self {
        Types {
            of: BTreeSet::new(),
            complete,
        }
    }

    /// Record that `individual` is an instance of `class`.
    pub fn instance(&mut self, individual: &str, class: &str) {
        if class != THING {
            self.of.insert((individual.into(), class.into()));
        }
    }
}

impl Answer {
    pub fn new(consistent: bool, complete: bool) -> Self {
        Answer {
            consistent,
            unsatisfiable: BTreeSet::new(),
            subsumptions: BTreeSet::new(),
            complete,
            types: None,
        }
    }

    /// A hash of what the answer says, its completeness apart.
    pub fn checksum(&self) -> String {
        use sha2::{Digest, Sha256};
        let mut hash = Sha256::new();
        hash.update([u8::from(self.consistent)]);
        for class in &self.unsatisfiable {
            hash.update(format!("unsat\t{class}\n"));
        }
        for (sub, sup) in &self.subsumptions {
            hash.update(format!("sub\t{sub}\t{sup}\n"));
        }
        for (individual, class) in self.types.iter().flat_map(|t| &t.of) {
            hash.update(format!("type\t{individual}\t{class}\n"));
        }
        short_hex(&hash.finalize())
    }

    /// Record an unsatisfiable class.
    pub fn unsatisfiable(&mut self, class: &str) {
        if class != NOTHING {
            self.unsatisfiable.insert(class.into());
        }
    }

    /// Record a direct or equivalent superclass. Trivial pairs are dropped.
    pub fn subsumption(&mut self, sub: &str, sup: &str) {
        if sub != sup && sub != NOTHING && sup != THING && sup != NOTHING {
            self.subsumptions.insert((sub.into(), sup.into()));
        }
    }
}

/// The first eight bytes of a hash, in hex.
pub(crate) fn short_hex(hash: &[u8]) -> String {
    hash.iter().take(8).map(|b| format!("{b:02x}")).collect()
}

/// Compare every answer for one ontology with the reference's: the first of
/// [`Reasoner::REFERENCES`] with a complete answer. Empty if there is none.
pub fn compare(ontology: &str, answers: &[(Reasoner, Answer)]) -> Vec<Comparison> {
    let Some((reference, expected)) = Reasoner::REFERENCES.iter().find_map(|r| {
        answers
            .iter()
            .find(|(a, answer)| a == r && answer.complete)
            .map(|(a, answer)| (*a, answer))
    }) else {
        return Vec::new();
    };

    answers
        .iter()
        .filter(|(r, _)| *r != reference)
        .map(|(reasoner, actual)| {
            let mut c = Comparison {
                ontology: ontology.into(),
                reasoner: *reasoner,
                reference,
                consistent: actual.consistent,
                reference_consistent: expected.consistent,
                incomplete: !actual.complete,
                unsatisfiable: Difference::default(),
                subsumptions: Difference::default(),
            };
            // An inconsistent ontology has no hierarchy to compare.
            if actual.consistent && expected.consistent {
                c.unsatisfiable = unsatisfiable_difference(expected, actual);
                c.subsumptions = subsumption_difference(expected, actual);
            }
            c
        })
        .collect()
}

/// Compare the types in every answer for one ontology with the reference's:
/// the first of [`Reasoner::REFERENCES`] with complete types. Empty if there is
/// none.
pub fn compare_types(ontology: &str, answers: &[(Reasoner, Answer)]) -> Vec<TypeComparison> {
    let Some((reference, expected)) = Reasoner::REFERENCES.iter().find_map(|r| {
        answers
            .iter()
            .filter(|(a, _)| a == r)
            .find_map(|(a, answer)| Some((*a, answer.types.as_ref().filter(|t| t.complete)?)))
    }) else {
        return Vec::new();
    };

    answers
        .iter()
        .filter(|(r, _)| *r != reference)
        .filter_map(|(reasoner, answer)| {
            let actual = answer.types.as_ref()?;
            Some(TypeComparison {
                ontology: ontology.into(),
                reasoner: *reasoner,
                reference,
                incomplete: !actual.complete,
                types: difference(
                    expected.of.difference(&actual.of).collect(),
                    actual.of.difference(&expected.of).collect(),
                    |(individual, class)| format!("{individual} : {class}"),
                ),
            })
        })
        .collect()
}

fn difference<T: Ord>(missing: Vec<&T>, extra: Vec<&T>, show: impl Fn(&T) -> String) -> Difference {
    Difference {
        missing: missing.len(),
        extra: extra.len(),
        sample: extra
            .iter()
            .map(|x| format!("+{}", show(x)))
            .take(SAMPLE)
            .chain(missing.iter().map(|x| format!("-{}", show(x))).take(SAMPLE))
            .collect(),
    }
}

fn unsatisfiable_difference(expected: &Answer, actual: &Answer) -> Difference {
    difference(
        expected
            .unsatisfiable
            .difference(&actual.unsatisfiable)
            .collect(),
        actual
            .unsatisfiable
            .difference(&expected.unsatisfiable)
            .collect(),
        Clone::clone,
    )
}

/// Pairs whose subclass is unsatisfiable to either side are left to the
/// unsatisfiable difference. An incomplete reasoner that misses a class
/// reports a longer link as direct, so its extra pairs count only where the
/// reference does not entail them at all.
fn subsumption_difference(expected: &Answer, actual: &Answer) -> Difference {
    let satisfiable = |(sub, _): &&(String, String)| {
        !expected.unsatisfiable.contains(sub) && !actual.unsatisfiable.contains(sub)
    };
    let missing = expected
        .subsumptions
        .difference(&actual.subsumptions)
        .filter(satisfiable)
        .collect();
    let mut extra: Vec<&(String, String)> = actual
        .subsumptions
        .difference(&expected.subsumptions)
        .filter(satisfiable)
        .collect();
    if !actual.complete {
        let mut supers: BTreeMap<&str, Vec<&str>> = BTreeMap::new();
        for (sub, sup) in &expected.subsumptions {
            supers.entry(sub).or_default().push(sup);
        }
        extra.retain(|(sub, sup)| !reaches(&supers, sub, sup));
    }
    difference(missing, extra, |(sub, sup)| format!("{sub} < {sup}"))
}

fn reaches(supers: &BTreeMap<&str, Vec<&str>>, from: &str, to: &str) -> bool {
    // Everything is below whatever is equivalent to owl:Thing.
    let mut todo = vec![from, THING];
    let mut seen = BTreeSet::new();
    while let Some(class) = todo.pop() {
        for &sup in supers.get(class).into_iter().flatten() {
            if sup == to {
                return true;
            }
            if seen.insert(sup) {
                todo.push(sup);
            }
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;

    fn answer(complete: bool, subs: &[(&str, &str)], unsat: &[&str]) -> Answer {
        let mut a = Answer::new(true, complete);
        for (sub, sup) in subs {
            a.subsumption(sub, sup);
        }
        for class in unsat {
            a.unsatisfiable(class);
        }
        a
    }

    fn one(reference: Answer, other: Answer) -> Comparison {
        let v = compare(
            "o",
            &[(Reasoner::Elk, other), (Reasoner::HermiT, reference)],
        );
        assert_eq!(v.len(), 1);
        v.into_iter().next().unwrap()
    }

    #[test]
    fn trivial_pairs_are_dropped() {
        let a = answer(
            true,
            &[("A", "A"), ("A", THING), (NOTHING, "A"), (THING, "A")],
            &[NOTHING],
        );
        assert_eq!(a.subsumptions, [(THING.into(), "A".into())].into());
        assert!(a.unsatisfiable.is_empty());
    }

    #[test]
    fn identical_answers_agree() {
        let a = answer(true, &[("A", "B")], &["C"]);
        let c = one(a.clone(), a);
        assert!(!c.disagrees());
        assert_eq!(c.reference, Reasoner::HermiT);
        assert_eq!(c.reasoner, Reasoner::Elk);
    }

    #[test]
    fn missing_and_extra_are_counted_separately() {
        let c = one(
            answer(true, &[("A", "B"), ("A", "C")], &["U"]),
            answer(true, &[("A", "D")], &["V"]),
        );
        assert_eq!((c.subsumptions.missing, c.subsumptions.extra), (2, 1));
        assert_eq!((c.unsatisfiable.missing, c.unsatisfiable.extra), (1, 1));
        assert_eq!(c.subsumptions.sample, ["+A < D", "-A < B", "-A < C"]);
        assert!(c.disagrees());
    }

    #[test]
    fn incomplete_reasoner_may_miss_but_not_invent() {
        let reference = answer(true, &[("A", "B"), ("B", "C")], &["U"]);
        // Without B in the chain, C is reported as direct; U is not seen to
        // be unsatisfiable, so it has a superclass.
        let c = one(
            reference.clone(),
            answer(false, &[("A", "C"), ("U", "C")], &[]),
        );
        assert_eq!((c.subsumptions.missing, c.subsumptions.extra), (2, 0));
        assert_eq!(c.unsatisfiable.missing, 1);
        assert!(c.incomplete);
        assert!(!c.disagrees());

        let c = one(reference, answer(false, &[("C", "A")], &[]));
        assert_eq!(c.subsumptions.extra, 1);
        assert!(c.disagrees());
    }

    #[test]
    fn consistency() {
        let yes = |complete| Answer::new(true, complete);
        let no = |complete| Answer::new(false, complete);
        assert!(one(no(true), yes(true)).disagrees());
        assert!(!one(no(true), yes(false)).disagrees());
        assert!(one(yes(true), no(false)).disagrees());
        assert!(!one(no(true), no(true)).disagrees());
    }

    fn typed(complete: bool, of: &[(&str, &str)]) -> Answer {
        let mut types = Types::new(complete);
        for (individual, class) in of {
            types.instance(individual, class);
        }
        let mut a = Answer::new(true, true);
        a.types = Some(types);
        a
    }

    #[test]
    fn types_are_compared() {
        let reference = typed(true, &[("i", "A"), ("i", "B"), ("i", THING)]);
        let compare = |other| {
            let v = compare_types(
                "o",
                &[(Reasoner::Elk, other), (Reasoner::HermiT, reference.clone())],
            );
            v.into_iter().next().unwrap()
        };
        assert!(!compare(typed(true, &[("i", "A"), ("i", "B")])).differs());
        let c = compare(typed(true, &[("i", "A")]));
        assert_eq!((c.types.missing, c.types.extra), (1, 0));
        assert_eq!(c.types.sample, ["-i : B"]);
        assert!(c.disagrees());
        assert!(!compare(typed(false, &[("i", "A")])).disagrees());
        assert!(compare(typed(false, &[("i", "C")])).disagrees());
    }

    #[test]
    fn types_are_compared_only_where_there_are_some() {
        let none = Answer::new(true, true);
        let some = typed(true, &[("i", "A")]);
        assert!(
            compare_types(
                "o",
                &[(Reasoner::HermiT, some.clone()), (Reasoner::Elk, none.clone())]
            )
            .is_empty()
        );
        // The reference for types is the first that has them.
        let v = compare_types(
            "o",
            &[(Reasoner::HermiT, none), (Reasoner::JFact, some.clone()), (Reasoner::Elk, some)],
        );
        assert_eq!(v.len(), 1);
        assert_eq!(v[0].reference, Reasoner::JFact);
    }

    #[test]
    fn types_change_the_checksum_only_when_there_are_some() {
        let none = Answer::new(true, true);
        assert_eq!(none.checksum(), typed(true, &[]).checksum());
        assert_ne!(none.checksum(), typed(true, &[("i", "A")]).checksum());
    }

    #[test]
    fn no_comparison_without_a_complete_reference() {
        let v = compare("o", &[(Reasoner::Elk, Answer::new(true, false))]);
        assert!(v.is_empty());
        let v = compare(
            "o",
            &[(Reasoner::Elk, Answer::new(true, true)), (Reasoner::JFact, Answer::new(true, true))],
        );
        assert_eq!(v[0].reference, Reasoner::JFact);
    }
}
