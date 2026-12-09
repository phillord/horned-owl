//! The committed dumps of py-horned-owl, in `tests/gold`, against the fixtures
//! they were made from. Python is not needed.

use std::collections::BTreeSet;
use std::path::Path;

use structural_gold::{Dump, Meta, class_list, normalise, parse_skew, read_source};

fn tests_dir() -> &'static Path {
    Path::new(concat!(env!("CARGO_MANIFEST_DIR"), "/../tests"))
}

/// The names of the files in a directory under `tests`, without `extension`.
fn names(directory: &str, extension: &str) -> BTreeSet<String> {
    std::fs::read_dir(tests_dir().join(directory))
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .map(|file| file.strip_suffix(extension).unwrap().to_owned())
        .collect()
}

fn golden(name: &str) -> Dump {
    let path = tests_dir().join(format!("gold/{name}.jsonl"));
    Dump::parse(&std::fs::read_to_string(path).unwrap()).unwrap()
}

fn normalised(name: &str) -> Vec<u8> {
    let path = tests_dir().join(format!("ontologies/{name}.ofn"));
    normalise(read_source(&std::fs::read(path).unwrap()).unwrap()).unwrap()
}

#[test]
fn every_fixture_has_a_dump() {
    assert_eq!(names("ontologies", ".ofn"), names("gold", ".jsonl"));
}

/// A failure here usually means that `gold/regenerate.sh` should be run.
#[test]
fn dumps_are_of_the_fixtures() {
    for name in names("ontologies", ".ofn") {
        let ofn = normalised(&name);
        let (ours, theirs) = (Dump::new(&ofn).unwrap(), golden(&name));
        assert_eq!(theirs.meta.tool, "py-horned-owl");
        assert_eq!(theirs.meta.version, "3.0.0");
        assert_eq!(
            parse_skew(&ours.meta, &theirs.meta).unwrap(),
            Vec::<String>::new(),
            "{name}"
        );
        let asked: Vec<_> = theirs.answers.iter().map(|a| a.class.clone()).collect();
        assert_eq!(asked, class_list(&ofn).unwrap(), "{name}");
    }
}

/// The gold standard says what it was seen to say when it was first probed:
/// cycles, ignored equivalences and asserted-only roots.
#[test]
fn probe_answers() {
    let dump = golden("probe");
    let short = |iris: &[String]| {
        let names: Vec<_> = iris
            .iter()
            .map(|iri| iri.rsplit(['/', '#']).next().unwrap())
            .collect();
        names.join(" ")
    };
    let answer = |name: &str| {
        let iri = format!("http://example.com/{name}");
        dump.answers.iter().find(|a| a.class == iri).unwrap()
    };
    assert_eq!(short(&answer("A").subclasses), "A B U");
    assert_eq!(short(&answer("A").superclasses), "A B");
    assert_eq!(short(&answer("C").superclasses), "");
    assert_eq!(short(&answer("X").superclasses), "A B C E R T Nothing");
    assert_eq!(short(&dump.roots), "C E");
}

#[test]
fn jsonl_round_trip() {
    let dump = Dump::new(&normalised("probe")).unwrap();
    assert_eq!(Dump::parse(&dump.to_jsonl().unwrap()).unwrap(), dump);

    let cut_short = dump.to_jsonl().unwrap();
    let cut_short = cut_short.lines().next().unwrap();
    assert!(Dump::parse(cut_short).is_err());
}

#[test]
fn skew_is_found() {
    let ours = golden("probe").meta;
    let mut theirs = Meta {
        tool: "other".into(),
        ..ours.clone()
    };
    let lost = theirs.declared.remove(0);
    theirs.counts.insert("SubClassOf".into(), 0);
    assert_eq!(
        parse_skew(&ours, &theirs).unwrap(),
        [
            format!("declared class read only by py-horned-owl: {lost}"),
            "SubClassOf: 6 read by py-horned-owl, 0 by other".into(),
        ]
    );

    theirs.input_sha256 = "another".into();
    assert!(parse_skew(&ours, &theirs).is_err());
}

#[test]
fn other_syntaxes_are_read() {
    let owx = br#"<?xml version="1.0"?>
        <Ontology xmlns="http://www.w3.org/2002/07/owl#">
            <SubClassOf>
                <Class IRI="http://example.com/A"/>
                <Class IRI="http://example.com/B"/>
            </SubClassOf>
        </Ontology>"#;
    let rdf = br#"<?xml version="1.0"?>
        <rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
                 xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
                 xmlns:owl="http://www.w3.org/2002/07/owl#">
            <owl:Ontology/>
            <owl:Class rdf:about="http://example.com/A">
                <rdfs:subClassOf rdf:resource="http://example.com/B"/>
            </owl:Class>
            <owl:Class rdf:about="http://example.com/B"/>
        </rdf:RDF>"#;
    for source in [&owx[..], &rdf[..]] {
        let ofn = normalise(read_source(source).unwrap()).unwrap();
        assert_eq!(Dump::new(&ofn).unwrap().meta.counts["SubClassOf"], 1);
    }
}

/// The two checks of the comparison, over the fixtures.
#[cfg(feature = "py-compat")]
mod compat {
    use std::collections::BTreeMap;

    use horned_structural::compat::Compat;
    use structural_gold::compare::{Comparison, known_differences, report};

    use super::*;

    const KNOWN: &str = include_str!("../known_differences.toml");

    fn known() -> BTreeMap<String, String> {
        known_differences(KNOWN).unwrap()
    }

    fn comparisons() -> Vec<Comparison> {
        names("ontologies", ".ofn")
            .iter()
            .map(|name| Comparison::new(name, &normalised(name), &golden(name)).unwrap())
            .collect()
    }

    #[test]
    fn every_switch_is_py_horned_owl() {
        for name in names("ontologies", ".ofn") {
            let ours = Dump::compat(&normalised(&name), Compat::all()).unwrap();
            let theirs = golden(&name);
            assert_eq!(ours.answers, theirs.answers, "{name}");
            assert_eq!(ours.roots, theirs.roots, "{name}");
        }
    }

    #[test]
    fn no_difference_is_unexplained() {
        for comparison in comparisons() {
            let name = &comparison.ontology;
            assert_eq!(comparison.skew, Vec::<String>::new(), "{name}");
            assert_eq!(comparison.compat_mismatches, Vec::<String>::new(), "{name}");
            assert_eq!(
                comparison.default_mismatches,
                Vec::<String>::new(),
                "{name}"
            );
        }
    }

    /// Each switch makes a difference on some fixture, and is reported. Run with `--nocapture` to see the report.
    #[test]
    fn the_report_counts_each_switch() {
        let comparisons = comparisons();
        let text = report(&known(), &comparisons);
        println!("{text}");
        for (name, difference) in known() {
            let count: usize = comparisons.iter().map(|c| c.by_switch[name.as_str()]).sum();
            assert!(count > 0, "{name}");
            let row = format!("| {name} | {count} | {difference} |");
            assert!(text.contains(&row), "{row}");
        }
    }

    #[test]
    fn an_unexplained_difference_is_found() {
        let mut theirs = golden("chain");
        theirs.roots.clear();
        let comparison = Comparison::new("chain", &normalised("chain"), &theirs).unwrap();
        assert!(comparison.is_unexplained());
        assert_eq!(
            comparison.compat_mismatches,
            ["only with every switch: http://example.com/C is a root"]
        );
        assert!(report(&known(), &[comparison]).contains("## Unexplained: chain"));
    }

    #[test]
    fn each_switch_needs_a_known_difference() {
        let missing = KNOWN.split("\nroots =").next().unwrap();
        assert!(known_differences(missing).is_err());
        let extra = format!("{KNOWN}\nanother = \"none\"\n");
        assert!(known_differences(&extra).is_err());
    }
}
