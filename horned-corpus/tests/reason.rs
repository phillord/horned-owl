//! The built-in reasoners through `horned-corpus reason`, which need no JDK.

use horned_corpus::model::{Completeness, Format, ReasonOutcome, Reasoner, Record};
use std::process::Command;

/// The reasoners these tests run: those built in by default, and pellet-rs
/// when it is built in.
fn built_in() -> Vec<Reasoner> {
    let mut built_in = vec![Reasoner::Structural];
    if cfg!(feature = "pellet") {
        built_in.push(Reasoner::PelletRs);
    }
    built_in
}

/// The records of a `reason` run over one ontology.
fn reason(ontology: &str, limits: &[&str]) -> Vec<Record> {
    let tmp = tempfile::tempdir().unwrap();
    let corpus = tmp.path().join("corpus");
    std::fs::create_dir(&corpus).unwrap();
    std::fs::write(
        corpus.join("o.ofn"),
        format!("Prefix(:=<http://ex/>)\nOntology(<http://ex/o>\n{ontology}\n)"),
    )
    .unwrap();
    let out = tmp.path().join("r.jsonl");
    let names: Vec<_> = built_in().iter().map(|r| r.robot_name()).collect();
    let names = names.join(",");
    let status = Command::new(env!("CARGO_BIN_EXE_horned-corpus"))
        .args(["reason", "--reasoners", &names, "--corpus"])
        .arg(&corpus)
        .arg("--out")
        .arg(&out)
        .args(limits)
        .status()
        .unwrap();
    assert!(status.success());
    horned_corpus::load::load_records(&out).unwrap()
}

fn outcomes(records: &[Record]) -> Vec<(Reasoner, ReasonOutcome)> {
    records
        .iter()
        .filter_map(|r| match r {
            Record::Reason(r) => Some((r.reasoner, r.outcome)),
            _ => None,
        })
        .collect()
}

fn both(outcome: ReasonOutcome) -> Vec<(Reasoner, ReasonOutcome)> {
    built_in().into_iter().map(|r| (r, outcome)).collect()
}

#[test]
fn built_in_reasoners_answer() {
    let records = reason("SubClassOf(:A :B)", &[]);
    assert_eq!(outcomes(&records), both(ReasonOutcome::Ok));
    let completeness: Vec<_> = records
        .iter()
        .filter_map(|r| match r {
            Record::Completeness(c) => Some(c.completeness),
            _ => None,
        })
        .collect();
    assert_eq!(completeness, vec![Completeness::Complete; built_in().len()]);
    // No reasoner of ROBOT's to compare with.
    assert!(!records.iter().any(|r| matches!(r, Record::Comparison(_))));

    let records = reason("SubClassOf(:A owl:Nothing)", &[]);
    assert_eq!(outcomes(&records), both(ReasonOutcome::Inconsistent));
}

#[test]
fn built_in_reasoners_are_limited_in_time_and_memory() {
    let records = reason("SubClassOf(:A :B)", &["--timeout", "0"]);
    assert_eq!(outcomes(&records), both(ReasonOutcome::Timeout));

    if cfg!(target_os = "linux") {
        let records = reason("SubClassOf(:A :B)", &["--memory", "1"]);
        for (_, outcome) in outcomes(&records) {
            assert!(
                matches!(outcome, ReasonOutcome::OutOfMemory | ReasonOutcome::Crashed),
                "{outcome:?}"
            );
        }
    }
}

#[test]
fn rewritten_ontologies_are_reasoned_about_again() {
    let records = reason("SubClassOf(:A :B)", &["--rewrite", "owx,rdf"]);
    let rewrites: Vec<_> = records
        .iter()
        .filter_map(|r| match r {
            Record::Rewrite(w) => Some((w.reasoner, w.format, w.same)),
            _ => None,
        })
        .collect();
    let expected: Vec<_> = built_in()
        .into_iter()
        .flat_map(|r| [(r, Format::OwlXml, Some(true)), (r, Format::RdfXml, Some(true))])
        .collect();
    assert_eq!(rewrites, expected);
}

#[test]
fn individuals_do_not_unsettle_a_reasoner() {
    let records = reason("SubClassOf(:A :B) ClassAssertion(:A :i)", &[]);
    assert_eq!(outcomes(&records), both(ReasonOutcome::Ok));
    assert!(!records.iter().any(|r| matches!(r, Record::Unrealised(_))));
}

#[cfg(feature = "pellet")]
#[test]
fn types_are_part_of_an_answer() {
    let checksum = |ontology| {
        reason(ontology, &[])
            .into_iter()
            .find_map(|r| match r {
                Record::Measure(m) if m.reasoner == Reasoner::PelletRs => m.checksum,
                _ => None,
            })
            .unwrap()
    };
    assert_ne!(
        checksum("SubClassOf(:A :B) Declaration(NamedIndividual(:i))"),
        checksum("SubClassOf(:A :B) ClassAssertion(:A :i)")
    );
}
