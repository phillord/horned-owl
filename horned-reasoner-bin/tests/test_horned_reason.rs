use std::path::{Path, PathBuf};
use std::process::Command;

use assert_cmd::cargo;

/// The exit code, stdout and stderr of `horned-reason` with `args`.
fn reason(args: &[&str]) -> (i32, String, String) {
    run(Command::new(cargo::cargo_bin!("horned-reason"))
        .arg("--local-only")
        .args(args))
}

fn run(command: &mut Command) -> (i32, String, String) {
    let output = command.output().unwrap();
    (
        output.status.code().unwrap(),
        String::from_utf8(output.stdout).unwrap(),
        String::from_utf8(output.stderr).unwrap(),
    )
}

fn shared(name: &str) -> String {
    format!("../horned-reasoner/tests/ontologies/{name}.ofn")
}

fn ofn(body: &str) -> String {
    format!("Prefix(:=<http://example.org/hr#>)\nOntology({body})\n")
}

fn write(dir: &Path, name: &str, content: &str) -> PathBuf {
    let path = dir.join(name);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(&path, content).unwrap();
    path
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
const UNVERIFIED: &str =
    "consistent (not verified: rustdl does not say whether its answer is complete)\n";

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn list() {
    let (code, out, _) = reason(&["list"]);
    assert_eq!(code, 0);
    let rows: Vec<Vec<&str>> = out
        .lines()
        .map(|l| l.split_whitespace().collect())
        .collect();
    assert_eq!(
        rows[0],
        ["name", "version", "licence", "profile", "data", "tasks"]
    );
    assert!(rows.iter().any(|r| r[..2] == ["rustdl", "(default)"]));
    assert!(rows.iter().any(|r| r[0] == "whelk"));
    assert!(rows.iter().any(|r| r[0] == "structural" && r[3] == "-"));
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn version_states_the_licence() {
    let (code, out, _) = reason(&["--version"]);
    assert_eq!(code, 0);
    assert!(out.contains("rustdl") && out.contains("whelk"), "{out}");
    if out.contains("pellet") {
        assert!(out.contains("Licence: AGPL-3.0"), "{out}");
    } else {
        assert!(out.contains("Licence: LGPL-3.0"), "{out}");
    }
}

/// With neither rustdl, whelk nor pellet, structural is the only reasoner.
const ONLY_STRUCTURAL: bool = cfg!(not(any(
    feature = "rustdl",
    feature = "whelk",
    feature = "pellet"
)));

#[test]
fn structural_is_the_default_when_alone() {
    if !ONLY_STRUCTURAL {
        return;
    }
    let (code, out, _) = reason(&["list"]);
    assert_eq!(code, 0);
    let rows: Vec<Vec<&str>> = out
        .lines()
        .map(|l| l.split_whitespace().collect())
        .collect();
    assert_eq!(
        rows[0],
        ["name", "version", "licence", "profile", "data", "tasks"]
    );
    assert_eq!(rows.len(), 2, "{out}");
    assert_eq!(rows[1][..2], ["structural", "(default)"]);

    let (code, out, _) = reason(&["--version"]);
    assert_eq!(code, 0);
    assert!(out.contains("Licence: LGPL-3.0"), "{out}");
}

#[test]
fn structural_gives_no_verdict() {
    if !ONLY_STRUCTURAL {
        return;
    }
    let (code, out, err) = reason(&["check", &shared("el-hierarchy")]);
    assert_eq!((code, out.as_str()), (3, ""));
    assert!(err.contains("no full reasoner is built in"), "{err}");
    assert!(err.contains("does not do this task"), "{err}");
}

#[test]
fn structural_classifies_what_is_stated() {
    if !ONLY_STRUCTURAL {
        return;
    }
    let (code, out, err) = reason(&["classify", "--format", "tsv", &shared("el-hierarchy")]);
    assert_eq!(code, 0, "{err}");
    assert!(
        err.contains("the answer from structural is incomplete"),
        "{err}"
    );
    assert!(out.contains("SubClassOf\thttp://example.org/hr#A\thttp://example.org/hr#B\n"));
    assert!(out.contains("EquivalentClasses\thttp://example.org/hr#G\thttp://example.org/hr#H\n"));

    let (code, out, _) = reason(&["classify", &shared("el-unsatisfiable")]);
    assert_eq!(code, 0);
    assert!(
        out.starts_with("http://www.w3.org/2002/07/owl#Thing\n"),
        "{out}"
    );
    assert!(out.contains("  http://example.org/hr#Plant\n    http://example.org/hr#Rose\n"));
}

#[test]
fn bad_invocations_are_three() {
    let hierarchy = shared("el-hierarchy");
    for args in [
        &["check", "no-such-file.ofn"][..],
        &["check", "--reasoner", "no-such-reasoner", &hierarchy],
        &["check", "--no-such-option", &hierarchy],
        &["check"],
        &[],
    ] {
        let (code, out, err) = reason(args);
        assert_eq!((code, out.as_str()), (3, ""), "{args:?} {err}");
    }
}

#[cfg(feature = "pellet")]
#[test]
fn pellet_is_built_in() {
    assert!(reason(&["--version"]).1.contains("Licence: AGPL-3.0"));
    let (code, out, _) = reason(&["check", "--reasoner", "pellet", &shared("el-hierarchy")]);
    assert_eq!((code, out.as_str()), (0, "consistent\ncoherent\n"));
    let (code, out, err) =
        reason(&["check", "--reasoner", "pellet", &shared("unsupported-builtin")]);
    assert_eq!((code, out.as_str()), (3, ""));
    assert!(err.starts_with("No answer: pellet: declined"), "{err}");
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn check_exit_codes() {
    let (code, out, _) = reason(&["check", &shared("el-hierarchy")]);
    assert_eq!((code, out), (0, format!("{UNVERIFIED}coherent\n")));

    let (code, out, _) = reason(&["check", &shared("el-unsatisfiable")]);
    assert_eq!(code, 1);
    assert!(out.starts_with(UNVERIFIED), "{out}");
    assert!(out.contains("incoherent: 3 unsatisfiable classes\n"));
    assert!(out.contains("  http://example.org/hr#Triffid\n"));

    let (code, out, _) = reason(&["check", &shared("el-inconsistent")]);
    assert_eq!((code, out.as_str()), (2, "inconsistent\n"));
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn check_reports_what_was_left_out() {
    let (code, out, err) = reason(&["check", "--reasoner", "whelk", &shared("dl-disjunction")]);
    assert_eq!(code, 0);
    assert_eq!(
        out,
        "consistent (not verified: the answer from whelk is incomplete)\n\
         coherent (not verified: the answer from whelk is incomplete)\n"
    );
    assert_eq!(err, "whelk: left out: SubClassOf x2\n");
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn classify_tree_and_tsv() {
    let (code, out, _) = reason(&["classify", "--reasoner", "whelk", &shared("el-unsatisfiable")]);
    assert_eq!(code, 0);
    assert!(
        out.starts_with("http://www.w3.org/2002/07/owl#Thing\n"),
        "{out}"
    );
    assert!(out.contains("  http://example.org/hr#Plant\n    http://example.org/hr#Rose\n"));
    assert!(out.contains("owl#Nothing = http://example.org/hr#Sapling = "));

    let (code, out, err) = reason(&["classify", "--format", "tsv", &shared("el-hierarchy")]);
    assert_eq!((code, err.as_str()), (0, ""));
    assert!(out.contains("SubClassOf\thttp://example.org/hr#A\thttp://example.org/hr#B\n"));
    assert!(out.contains("EquivalentClasses\thttp://example.org/hr#G\thttp://example.org/hr#H\n"));

    let (code, out, _) = reason(&["classify", &shared("el-inconsistent")]);
    assert_eq!((code, out.as_str()), (2, ""));
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn no_answer_is_three() {
    let hierarchy = shared("el-hierarchy");
    let dl = shared("dl-disjunction");
    for args in [
        &["check", "--timeout", "0", &dl][..],
        &["classify", "--timeout", "0", &dl],
        &["check", "no-such-file.ofn"],
        &["check", "--reasoner", "no-such-reasoner", &hierarchy],
        &["check", "--no-such-option", &hierarchy],
        &["check"],
        &[],
    ] {
        let (code, out, err) = reason(args);
        assert_eq!((code, out.as_str()), (3, ""), "{args:?} {err}");
    }
}

const CATALOG: &str = r#"<?xml version="1.0"?>
<catalog xmlns="urn:oasis:names:tc:entity:xmlns:xml:catalog">
  <uri name="http://example.com/imported" uri="imports/imported.ofn"/>
</catalog>
"#;

/// Satisfiable alone, and not with its import.
fn importer(dir: &Path) -> String {
    write(
        dir,
        "imports/imported.ofn",
        &ofn("<http://example.com/imported> DisjointClasses(:B :C)"),
    );
    let root = ofn(
        "<http://example.com/root> Import(<http://example.com/imported>) \
         SubClassOf(:A :B) SubClassOf(:A :C)",
    );
    write(dir, "root.ofn", &root).to_str().unwrap().to_string()
}

#[cfg(all(feature = "rustdl", feature = "whelk"))]
#[test]
fn imports_are_read_through_the_catalog() {
    let dir = mktemp::Temp::new_dir().unwrap();
    let root = importer(&dir);

    let (code, _, err) = reason(&["check", &root]);
    assert_eq!(code, 3, "{err}");

    let elsewhere = CATALOG.replace("imports/", "../imports/");
    let named = write(&dir, "catalogs/named.xml", &elsewhere);
    let (code, out, err) = reason(&["check", "--catalog", named.to_str().unwrap(), &root]);
    assert_eq!(code, 1, "{err}");
    assert!(out.contains("  http://example.org/hr#A\n"), "{out}");

    write(&dir, "catalog-v001.xml", CATALOG);
    assert_eq!(reason(&["check", &root]).0, 1);
    assert_eq!(reason(&["check", "--no-catalog", &root]).0, 3);
}

/// A restriction with no property, which does not make a class expression.
const PARTIAL: &str = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#">
    <owl:Ontology rdf:about="http://example.com/imported"/>
    <owl:Class rdf:about="http://example.org/hr#A">
        <rdfs:subClassOf><owl:Restriction/></rdfs:subClassOf>
    </owl:Class>
</rdf:RDF>
"#;

#[test]
fn a_partial_parse_is_refused() {
    let dir = mktemp::Temp::new_dir().unwrap();
    let partial = write(&dir, "partial.owl", PARTIAL);
    let (code, out, err) = reason(&["check", partial.to_str().unwrap()]);
    assert_eq!((code, out.as_str()), (3, ""));
    assert!(err.contains("The input did not parse completely"), "{err}");

    let root = importer(&dir);
    write(&dir, "imports/imported.owl", PARTIAL);
    write(
        &dir,
        "catalog-v001.xml",
        &CATALOG.replace("imported.ofn", "imported.owl"),
    );
    let (code, out, err) = reason(&["classify", &root]);
    assert_eq!((code, out.as_str()), (3, ""));
    assert!(
        err.contains("imported.owl did not parse completely"),
        "{err}"
    );
}

/// `A` below `B`, with an annotation by a property that is not declared.
const UNDECLARED: &str = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
     xmlns:skos="http://www.w3.org/2004/02/skos/core#">
    <owl:Ontology rdf:about="http://example.org/hr"/>
    <owl:Class rdf:about="http://example.org/hr#B"/>
    <owl:Class rdf:about="http://example.org/hr#A">
        <rdfs:subClassOf rdf:resource="http://example.org/hr#B"/>
        <skos:prefLabel>A</skos:prefLabel>
    </owl:Class>
</rdf:RDF>
"#;

#[test]
fn an_undeclared_annotation_property_is_read() {
    let dir = mktemp::Temp::new_dir().unwrap();
    let path = write(&dir, "undeclared.owl", UNDECLARED);
    let (code, out, err) = reason(&["classify", path.to_str().unwrap()]);
    assert_eq!(code, 0, "{err}");
    assert!(out.contains("http://example.org/hr#A"), "{out}");
}
