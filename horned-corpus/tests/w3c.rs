//! `horned-corpus w3c` over a few cases made here, in the form of the W3C's
//! export.

use horned_corpus::model::{Record, W3cKind, W3cVerdict};
use std::process::Command;

/// The reasoner to judge with: pellet-rs when it is built in, else structural.
const REASONER: &str = if cfg!(feature = "pellet") {
    "pellet-rs"
} else {
    "structural"
};

fn case(id: &str, kind: &str, premise: &str, conclusion: &str) -> String {
    let document = |role: &str, axioms: &str| {
        format!(
            "<test:fs{role}Ontology>Prefix(:=&lt;http://ex/&gt;)\nOntology(\n{axioms}\n)\
             </test:fs{role}Ontology>\n"
        )
    };
    let conclusion = match kind {
        "PositiveEntailmentTest" => document("Conclusion", conclusion),
        "NegativeEntailmentTest" => document("NonConclusion", conclusion),
        _ => String::new(),
    };
    format!(
        "<test:TestCase rdf:about=\"http://ex/test/{id}\">\n\
         <rdf:type rdf:resource=\"&test;{kind}\"/>\n\
         <test:identifier>{id}</test:identifier>\n\
         <test:status rdf:resource=\"&test;Approved\"/>\n\
         <test:semantics rdf:resource=\"&test;DIRECT\"/>\n\
         <test:species rdf:resource=\"&test;DL\"/>\n\
         <test:profile rdf:resource=\"&test;EL\"/>\n\
         {}{conclusion}</test:TestCase>\n",
        document("Premise", premise)
    )
}

#[test]
fn cases_are_judged() {
    let chain = "Declaration(ObjectProperty(:p))\nTransitiveObjectProperty(:p)\n\
                 SubClassOf(:A ObjectSomeValuesFrom(:p :B))\n\
                 SubClassOf(:B ObjectSomeValuesFrom(:p :C))\n\
                 ClassAssertion(:A :a)";
    let cases = [
        case(
            "entails",
            "PositiveEntailmentTest",
            chain,
            "SubClassOf(:A ObjectSomeValuesFrom(:p :C))\n\
             ClassAssertion(ObjectSomeValuesFrom(:p :C) :a)",
        ),
        case(
            "does-not-entail",
            "NegativeEntailmentTest",
            chain,
            "SubClassOf(:C :A)",
        ),
        case("consistent", "ConsistencyTest", chain, ""),
        case(
            "inconsistent",
            "InconsistencyTest",
            "ClassAssertion(owl:Nothing :a)",
            "",
        ),
        // Wrong whatever the reasoner says, as the premise does not say it.
        case(
            "wrong",
            "PositiveEntailmentTest",
            "SubClassOf(:A :B)",
            "SubClassOf(:B :A)",
        ),
        case("skipped", "ProfileIdentificationTest", chain, ""),
    ]
    .concat();
    let tmp = tempfile::tempdir().unwrap();
    let export = tmp.path().join("export.rdf");
    std::fs::write(
        &export,
        format!(
            "<?xml version=\"1.0\"?>\n\
             <!DOCTYPE rdf:RDF [<!ENTITY test 'http://www.w3.org/2007/OWL/testOntology#'>]>\n\
             <rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\"\n\
             xmlns:test=\"http://www.w3.org/2007/OWL/testOntology#\">\n{cases}</rdf:RDF>\n"
        ),
    )
    .unwrap();

    let out = tmp.path().join("w3c.jsonl");
    let premises = tmp.path().join("premises");
    let status = Command::new(env!("CARGO_BIN_EXE_horned-corpus"))
        .args(["w3c", "--reasoners", REASONER, "--jobs", "2", "--tests"])
        .arg(&export)
        .arg("--out")
        .arg(&out)
        .arg("--premises")
        .arg(&premises)
        .status()
        .unwrap();
    assert!(status.success());

    let records = horned_corpus::load::load_records(&out).unwrap();
    let mut verdicts: Vec<_> = records
        .iter()
        .filter_map(|r| match r {
            Record::W3c(w) => Some((w.test.as_str(), w.kind, w.verdict)),
            _ => None,
        })
        .collect();
    verdicts.sort();
    // pellet-rs is complete, so it proves what it finds. structural has no
    // consistency or entailment to give, and can only agree that something is
    // not entailed, without proof.
    let expected = if cfg!(feature = "pellet") {
        [
            ("consistent", W3cKind::Consistency, W3cVerdict::Pass),
            ("does-not-entail", W3cKind::NonEntailment, W3cVerdict::Pass),
            ("entails", W3cKind::Entailment, W3cVerdict::Pass),
            ("inconsistent", W3cKind::Inconsistency, W3cVerdict::Pass),
            ("wrong", W3cKind::Entailment, W3cVerdict::Wrong),
        ]
    } else {
        [
            ("consistent", W3cKind::Consistency, W3cVerdict::Declined),
            (
                "does-not-entail",
                W3cKind::NonEntailment,
                W3cVerdict::PassUnproven,
            ),
            ("entails", W3cKind::Entailment, W3cVerdict::Declined),
            ("inconsistent", W3cKind::Inconsistency, W3cVerdict::Declined),
            ("wrong", W3cKind::Entailment, W3cVerdict::Wrong),
        ]
    };
    assert_eq!(verdicts, expected);
    assert!(
        records
            .iter()
            .any(|r| matches!(r, Record::W3cSkip(s) if s.test == "skipped"))
    );
    assert_eq!(std::fs::read_dir(premises).unwrap().count(), 5);
}
