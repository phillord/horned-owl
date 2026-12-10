//! Every built-in reasoner against the same ontologies with known answers.

#![cfg_attr(
    not(any(
        feature = "pellet",
        feature = "rustdl",
        feature = "structural",
        feature = "whelk"
    )),
    allow(dead_code, unused_imports, unused_macros)
)]

mod suite;

use std::collections::BTreeSet;

use horned_owl::model::RcStr;
use horned_reasoner::{
    Answer, Completeness, Entailed, Hierarchy, Info, Load, Options, Profile, Reasoner, Reply,
    Session, Task,
};
use suite::{cases, check, check_with, parse};

/// One test for each case, and one with no time to answer in.
macro_rules! conformance {
    ($reasoner:expr; $($case:ident)*) => {
        $(
            #[test]
            fn $case() {
                check(&$reasoner, cases::$case());
            }
        )*

        #[test]
        fn no_time() {
            let options = Options {
                time_limit: Some(std::time::Duration::ZERO),
            };
            check_with(&$reasoner, cases::el_hierarchy(), &options);
            check_with(&$reasoner, cases::dl_disjunction(), &options);
        }
    };
    ($reasoner:expr) => {
        conformance!($reasoner;
            el_hierarchy el_unsatisfiable el_inconsistent el_individuals el_data el_properties
            el_empty_property dl_disjunction dl_unsatisfiable dl_inconsistent dl_individuals
            dl_self_loops unsupported_builtin unsupported_rule non_simple_property
        );
    };
}

#[cfg(feature = "pellet")]
mod pellet {
    use std::time::Duration;

    use horned_reasoner::{Failure, Reason, pellet::Pellet};

    use super::*;

    conformance!(Pellet);

    fn session(case: cases::Case, options: &Options) -> Box<dyn Session<RcStr>> {
        Pellet.load(parse(case.ontology), options).unwrap()
    }

    #[test]
    fn declines_an_unknown_builtin() {
        let mut s = session(cases::unsupported_builtin(), &Options::default());
        assert!(matches!(s.consistency(), Err(Failure::Declined(_))));
        assert!(matches!(s.classify(), Err(Failure::Declined(_))));
    }

    #[test]
    fn reports_what_it_dropped() {
        for case in [cases::unsupported_rule(), cases::non_simple_property()] {
            let completeness = session(case, &Options::default())
                .consistency()
                .unwrap()
                .completeness;
            assert!(
                matches!(&completeness, Completeness::Incomplete(r)
                         if matches!(r[..], [Reason::Dropped(_)])),
                "{completeness:?}"
            );
        }
    }

    #[test]
    fn times_out() {
        let options = Options {
            time_limit: Some(Duration::ZERO),
        };
        let mut s = session(cases::dl_disjunction(), &options);
        assert_eq!(s.classify(), Err(Failure::Timeout));
    }
}

#[cfg(feature = "rustdl")]
mod rustdl {
    use horned_reasoner::{Reason, rustdl::Rustdl};

    use super::*;

    conformance!(Rustdl);

    fn session(case: cases::Case) -> Box<dyn Session<RcStr>> {
        Rustdl
            .load(parse(case.ontology), &Options::default())
            .unwrap()
    }

    #[test]
    fn claims_completeness_only_where_rustdl_does() {
        let mut el = session(cases::el_hierarchy());
        assert_eq!(el.classify().unwrap().completeness, Completeness::Complete);
        assert_eq!(
            el.consistency().unwrap().completeness,
            Completeness::Unknown
        );
        let mut abox = session(cases::el_individuals());
        assert_eq!(abox.classify().unwrap().completeness, Completeness::Unknown);
        assert_eq!(abox.realise().unwrap().completeness, Completeness::Unknown);
        let mut dl = session(cases::dl_disjunction());
        assert_eq!(dl.classify().unwrap().completeness, Completeness::Unknown);
    }

    #[test]
    fn reports_what_it_dropped() {
        for case in [cases::unsupported_rule(), cases::unsupported_builtin()] {
            let completeness = session(case).consistency().unwrap().completeness;
            assert!(
                matches!(&completeness, Completeness::Incomplete(r)
                         if matches!(r[..], [Reason::Dropped(_)])),
                "{completeness:?}"
            );
        }
    }
}

#[cfg(feature = "whelk")]
mod whelk {
    use horned_reasoner::{Reason, whelk::Whelk};

    use super::*;

    conformance!(Whelk);

    fn completeness(case: cases::Case) -> Completeness {
        Whelk
            .load(parse(case.ontology), &Options::default())
            .unwrap()
            .classify()
            .unwrap()
            .completeness
    }

    #[test]
    fn reports_what_it_dropped() {
        assert_eq!(completeness(cases::el_hierarchy()), Completeness::Complete);
        for case in [cases::el_data(), cases::unsupported_rule(), cases::dl_disjunction()] {
            let completeness = completeness(case);
            assert!(
                matches!(&completeness, Completeness::Incomplete(r)
                         if matches!(r[0], Reason::Dropped(_))),
                "{completeness:?}"
            );
        }
    }
}

#[cfg(feature = "structural")]
mod structural {
    use horned_reasoner::{Failure, Reason, structural::Structural};

    use super::*;

    conformance!(Structural);

    fn session(ontology: &str) -> Box<dyn Session<RcStr>> {
        Structural
            .load(parse(ontology), &Options::default())
            .unwrap()
    }

    #[test]
    fn is_complete_only_for_a_stated_hierarchy() {
        let mut stated = session(
            "Prefix(:=<http://example.org/hr#>)\n\
             Ontology(Import(<http://example.org/other>) SubClassOf(:A :B))",
        );
        assert_eq!(
            stated.classify().unwrap().completeness,
            Completeness::Complete
        );
        let completeness = session(cases::dl_disjunction().ontology)
            .classify()
            .unwrap()
            .completeness;
        assert!(
            matches!(&completeness, Completeness::Incomplete(r)
                     if matches!(r[0], Reason::Dropped(_))),
            "{completeness:?}"
        );
    }

    #[test]
    fn finds_only_a_stated_inconsistency() {
        let mut s = session(
            "Prefix(owl:=<http://www.w3.org/2002/07/owl#>)\n\
             Ontology(SubClassOf(owl:Thing owl:Nothing))",
        );
        assert_eq!(s.consistency(), Err(Failure::NotSupported));
        assert_eq!(s.classify().unwrap().value, Entailed::Everything);
        assert_eq!(s.unsatisfiable().unwrap().value, Entailed::Everything);
        assert_eq!(s.properties().unwrap().value, Entailed::Everything);
    }
}

/// Claims to know that nothing is entailed.
struct Ignorant;

impl Reasoner<RcStr> for Ignorant {
    fn info(&self) -> Info {
        Info {
            name: "ignorant",
            version: "0",
            licence: "LGPL-3.0",
            tasks: &[Task::Consistency, Task::Unsatisfiable],
            profile: Some(Profile::EL),
            data: true,
        }
    }

    fn load_set(
        &self,
        _: horned_owl::ontology::set::SetOntology<RcStr>,
        _: &Options,
    ) -> Result<Box<dyn Session<RcStr>>, horned_reasoner::Failure> {
        Ok(Box::new(Ignorant))
    }
}

fn complete<T>(value: T) -> Answer<T> {
    Ok(Reply {
        value,
        completeness: Completeness::Complete,
    })
}

impl Session<RcStr> for Ignorant {
    fn consistency(&mut self) -> Answer<bool> {
        complete(true)
    }

    fn unsatisfiable(&mut self) -> Answer<Entailed<BTreeSet<horned_owl::model::IRI<RcStr>>>> {
        complete(Entailed::Only(BTreeSet::new()))
    }

    fn classify(&mut self) -> Answer<Entailed<Hierarchy<RcStr>>> {
        Err(horned_reasoner::Failure::NotSupported)
    }
}

#[test]
#[should_panic(expected = "ignorant is wrong")]
fn the_suite_catches_a_wrong_answer() {
    check(&Ignorant, cases::el_unsatisfiable());
}

#[test]
fn required_cases_are_in_their_profile() {
    for case in [
        cases::el_hierarchy(),
        cases::el_unsatisfiable(),
        cases::el_inconsistent(),
        cases::el_individuals(),
        cases::el_data(),
        cases::el_properties(),
        cases::dl_disjunction(),
        cases::dl_unsatisfiable(),
        cases::dl_inconsistent(),
        cases::dl_individuals(),
        cases::dl_self_loops(),
    ] {
        let ontology = parse(case.ontology);
        let required = case.required.unwrap();
        // Declarations are left out of the ontologies for brevity.
        let outside: Vec<_> = horned_profile::check(&ontology, required)
            .violations()
            .iter()
            .filter(|v| !format!("{v:?}").starts_with("UseOfUndeclared"))
            .cloned()
            .collect();
        assert!(
            outside.is_empty(),
            "{required:?}: {outside:?}\n{}",
            case.ontology
        );
        if required == Profile::OWL2DL {
            assert!(!horned_profile::check(&ontology, Profile::EL).is_conformant());
        }
    }
}
