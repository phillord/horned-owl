//! IRIs as command input, served from this process.

use assert_cmd::cargo;
use assert_cmd::prelude::*;
use predicates::prelude::*;
use std::{
    fs,
    io::{BufRead, BufReader, Write},
    net::TcpListener,
    path::Path,
    process::Command,
};

type TestResult = Result<(), Box<dyn std::error::Error>>;

/// Serve the documents that `documents` builds from the server's own base
/// URL, and 404 for anything else. Returns the base URL.
fn serve(documents: impl FnOnce(&str) -> Vec<(&'static str, String)>) -> String {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let base = format!("http://{}", listener.local_addr().unwrap());
    let documents = documents(&base);

    std::thread::spawn(move || {
        for stream in listener.incoming() {
            let mut stream = stream.unwrap();
            let mut reader = BufReader::new(stream.try_clone().unwrap());
            let mut request = String::new();
            reader.read_line(&mut request).unwrap();
            let mut header = String::new();
            while reader.read_line(&mut header).unwrap() > 2 {
                header.clear();
            }

            let path = request.split_whitespace().nth(1).unwrap_or("");
            let (status, body) = match documents.iter().find(|(p, _)| *p == path) {
                Some((_, body)) => ("200 OK", body.as_str()),
                None => ("404 Not Found", ""),
            };
            let _ = write!(
                stream,
                "HTTP/1.1 {status}\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
                body.len()
            );
        }
    });

    base
}

const OFN: &str = "Prefix(:=<http://example.com/a#>)\nOntology(<http://example.com/a>\n\
                   Declaration(Class(:A))\n)\n";

const RDF: &str = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">
    <owl:Ontology rdf:about="http://example.com/a"/>
    <owl:Class rdf:about="http://example.com/a#A"/>
</rdf:RDF>
"#;

fn command(binary: &Path, directory: &Path) -> Command {
    let mut cmd = Command::new(binary);
    cmd.current_dir(directory)
        .env("NO_PROXY", "127.0.0.1")
        .env("no_proxy", "127.0.0.1");
    cmd
}

fn horned(directory: &Path) -> Command {
    command(cargo::cargo_bin!("horned"), directory)
}

fn is_empty(directory: &Path) -> bool {
    fs::read_dir(directory).unwrap().next().is_none()
}

#[test]
fn integration_every_command_reads_an_iri() -> TestResult {
    let local = mktemp::Temp::new_dir()?;
    let file = local.join("a.owl");
    fs::write(&file, RDF)?;
    let file_iri = format!("file://{}", file.display());
    let base = serve(|_| vec![("/a.owl", RDF.to_string())]);
    let http_iri = format!("{base}/a.owl");

    let cwd = mktemp::Temp::new_dir()?;
    for iri in [&file_iri, &http_iri] {
        for (args, expected) in [
            (&["parse"][..], "Parse Complete"),
            (&["validate"], "Validation was successful"),
            (&["convert", "--to", "ofn"], "http://example.com/a#A"),
            (&["round"], "http://example.com/a#A"),
            (&["dump"], "http://example.com/a#A"),
            (&["profile", "--short"], "OWL 2 EL: conformant"),
            (&["summary"], "Declare Class"),
            (&["triples"], "http://example.com/a#A"),
            (&["unparsed"], "Incompleted Parsed"),
        ] {
            horned(&cwd)
                .args(args)
                .arg(iri)
                .assert()
                .success()
                .stdout(predicate::str::contains(expected));
        }

        horned(&cwd)
            .args(["compare", iri])
            .arg(&file)
            .assert()
            .success()
            .stdout(predicate::str::contains("Declare Class"));
    }
    assert!(is_empty(&cwd), "reading an IRI should not save files");

    Ok(())
}

#[test]
fn integration_standalone_binary_reads_an_iri() -> TestResult {
    let base = serve(|_| vec![("/a.ofn", OFN.to_string())]);
    let cwd = mktemp::Temp::new_dir()?;

    command(cargo::cargo_bin!("horned-parse"), &cwd)
        .arg(format!("{base}/a.ofn"))
        .assert()
        .success();

    Ok(())
}

#[test]
fn integration_iri_format_from_content_then_extension() -> TestResult {
    let jsonld = r#"[{"@id": "http://example.com/a",
        "@type": ["http://www.w3.org/2002/07/owl#Ontology"]}]"#;
    let base = serve(|_| {
        vec![
            ("/no-extension", OFN.to_string()),
            ("/wrong.ttl", OFN.to_string()),
            ("/query?format=owl", RDF.to_string()),
            ("/undetectable.jsonld", jsonld.to_string()),
            ("/page", "<!DOCTYPE html><html></html>".to_string()),
        ]
    });
    let cwd = mktemp::Temp::new_dir()?;

    for path in ["no-extension", "wrong.ttl", "query?format=owl", "undetectable.jsonld"] {
        horned(&cwd)
            .args(["validate", &format!("{base}/{path}")])
            .assert()
            .success();
    }

    horned(&cwd)
        .args(["parse", &format!("{base}/page")])
        .assert()
        .failure()
        .stderr(predicate::str::contains(format!("{base}/page")));

    horned(&cwd)
        .args(["parse", &format!("{base}/missing.owl")])
        .assert()
        .failure()
        .stderr(predicate::str::contains("404"));

    Ok(())
}

#[test]
fn integration_iri_imports_resolve_by_iri() -> TestResult {
    let base = serve(|base| {
        vec![
            (
                "/a.ofn",
                format!("Ontology(<http://example.com/a>\nImport(<{base}/lib/b.ofn>)\n)\n"),
            ),
            (
                "/a.owl",
                RDF.replace(
                    r#"rdf:about="http://example.com/a"/>"#,
                    &format!(
                        r#"rdf:about="http://example.com/a">
        <owl:imports rdf:resource="{base}/lib/b.ofn"/>
    </owl:Ontology>"#
                    ),
                ),
            ),
            ("/lib/b.ofn", format!("Ontology(<{base}/lib/b.ofn>)\n")),
        ]
    });

    // Files that a path-based resolution would pick up.
    let cwd = mktemp::Temp::new_dir()?;
    fs::write(cwd.join("lib_b.ofn"), "not an ontology")?;
    fs::write(cwd.join("b.ofn"), "not an ontology")?;

    for path in ["a.ofn", "a.owl"] {
        horned(&cwd)
            .args(["--imports", "parse", &format!("{base}/{path}")])
            .assert()
            .success();
    }

    Ok(())
}

#[test]
fn integration_iri_is_the_document_iri() -> TestResult {
    let base = serve(|_| vec![("/a.owl", RDF.to_string())]);
    let iri = format!("{base}/a.owl");
    let cwd = mktemp::Temp::new_dir()?;

    horned(&cwd)
        .args(["dump", &iri])
        .assert()
        .success()
        .stdout(predicate::str::contains(&iri))
        .stdout(predicate::str::contains("horned-input").not());

    Ok(())
}

#[test]
fn integration_local_only_blocks_iri_input() -> TestResult {
    let cwd = mktemp::Temp::new_dir()?;

    for command in ["parse", "triples", "unparsed", "materialize"] {
        horned(&cwd)
            .args(["--local-only", command, "http://192.0.2.1/a.owl"])
            .assert()
            .failure()
            .stderr(predicate::str::contains("local-only mode is enabled"));
    }

    Ok(())
}

#[test]
fn integration_materialize_iri_saves_to_the_working_directory() -> TestResult {
    let base = serve(|_| vec![("/a.ofn", OFN.to_string())]);
    let cwd = mktemp::Temp::new_dir()?;

    horned(&cwd)
        .args(["materialize", &format!("{base}/a.ofn")])
        .assert()
        .success();
    assert_eq!(fs::read_to_string(cwd.join("a.ofn"))?, OFN);

    let cwd = mktemp::Temp::new_dir()?;
    let local = mktemp::Temp::new_dir()?;
    let file = local.join("a.ofn");
    fs::write(&file, OFN)?;

    horned(&cwd)
        .args(["materialize", &format!("file://{}", file.display())])
        .assert()
        .success();
    assert!(is_empty(&cwd));

    Ok(())
}
