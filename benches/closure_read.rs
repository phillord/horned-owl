//! Reading an RDF/XML imports closure from local files.
//!
//! ```text
//! root -> mid0 -> leaf0, leaf1
//!      -> mid1 -> leaf1, leaf2 -> leaf3
//! ```
//!
//! The leaves declare the shared properties. Every document also uses
//! properties of its own, which the `undeclared` input never declares,
//! leaving lax mode to infer their kind from usage.

use criterion::{BenchmarkId, Criterion, Throughput, criterion_group};
use horned_owl::io::closure_reader::read_to_closure;
use horned_owl::io::rdf::reader::{ConcreteRcRDFOntology, IncompleteParse};
use horned_owl::io::{ParserConfiguration, RDFParserConfiguration};
use horned_owl::model::{Build, IRI, RcStr};
use horned_owl::resolve::path_to_file_iri;
use std::fmt::Write;
use std::fs::{create_dir_all, write};
use std::path::{Path, PathBuf};
use std::time::Duration;

const BASE: &str = "http://example.com/closure/";
const XSD: &str = "http://www.w3.org/2001/XMLSchema#";

/// Classes (and individuals) in each document.
const CLASSES: usize = 500;
/// Properties of each sort in each document that has them.
const PROPERTIES: usize = 25;

/// Name, direct imports, and the leaves in the imports closure.
const DOCUMENTS: [(&str, &[&str], &[&str]); 7] = [
    (
        "root",
        &["mid0", "mid1"],
        &["leaf0", "leaf1", "leaf2", "leaf3"],
    ),
    ("mid0", &["leaf0", "leaf1"], &["leaf0", "leaf1"]),
    ("mid1", &["leaf1", "leaf2"], &["leaf1", "leaf2", "leaf3"]),
    ("leaf0", &[], &["leaf0"]),
    ("leaf1", &[], &["leaf1"]),
    ("leaf2", &["leaf3"], &["leaf2", "leaf3"]),
    ("leaf3", &[], &["leaf3"]),
];

fn declare(s: &mut String, kind: &str, iri: &str) {
    writeln!(s, r#"<owl:{kind} rdf:about="{iri}"/>"#).unwrap();
}

fn restriction(s: &mut String, sub: &str, property: &str, filler: &str) {
    writeln!(
        s,
        r#"<owl:Class rdf:about="{sub}"><rdfs:subClassOf><owl:Restriction>
<owl:onProperty rdf:resource="{property}"/><owl:someValuesFrom rdf:resource="{filler}"/>
</owl:Restriction></rdfs:subClassOf></owl:Class>"#
    )
    .unwrap();
}

fn document(name: &str, imports: &[&str], leaves: &[&str], declare_all: bool) -> String {
    let ns = format!("{BASE}{name}#");
    let integer = format!("{XSD}integer");
    let string = format!("{XSD}string");

    let mut s = format!(
        r#"<?xml version="1.0"?>
<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"
         xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
         xmlns:owl="http://www.w3.org/2002/07/owl#">
<owl:Ontology rdf:about="{BASE}{name}.owl">
"#
    );
    for import in imports {
        writeln!(s, r#"<owl:imports rdf:resource="{BASE}{import}.owl"/>"#).unwrap();
    }
    s.push_str("</owl:Ontology>\n");

    let is_leaf = name.starts_with("leaf");
    for p in 0..PROPERTIES {
        if is_leaf {
            declare(&mut s, "ObjectProperty", &format!("{ns}op{p}"));
            declare(&mut s, "DatatypeProperty", &format!("{ns}dp{p}"));
            declare(&mut s, "AnnotationProperty", &format!("{ns}ap{p}"));
        }

        // Its own properties, each with a different sort of evidence:
        // `uo` and `ud` from restrictions, `ur` and `uc` from a range,
        // `us` from a super property, `ux` none at all.
        if declare_all {
            for prefix in ["uo", "uc", "us", "ux"] {
                declare(&mut s, "ObjectProperty", &format!("{ns}{prefix}{p}"));
            }
            for prefix in ["ud", "ur"] {
                declare(&mut s, "DatatypeProperty", &format!("{ns}{prefix}{p}"));
            }
        }
        for (property, range) in [("ur", &string), ("uc", &format!("{ns}C{p}"))] {
            writeln!(
                s,
                r#"<rdf:Description rdf:about="{ns}{property}{p}"><rdfs:range rdf:resource="{range}"/></rdf:Description>"#
            )
            .unwrap();
        }
        writeln!(
            s,
            r#"<rdf:Description rdf:about="{ns}us{p}"><rdfs:subPropertyOf rdf:resource="{ns}uc{p}"/></rdf:Description>"#
        )
        .unwrap();
    }

    for i in 0..CLASSES {
        let class = format!("{ns}C{i}");
        let next = format!("{ns}C{}", (i + 1) % CLASSES);
        let individual = format!("{ns}i{i}");
        let other = format!("{ns}i{}", (i + 1) % CLASSES);
        let leaf = format!("{BASE}{}#", leaves[i % leaves.len()]);
        let p = i % PROPERTIES;

        declare(&mut s, "Class", &class);
        writeln!(
            s,
            r#"<owl:Class rdf:about="{class}"><rdfs:label>class {i}</rdfs:label>
<rdfs:subClassOf rdf:resource="{next}"/></owl:Class>"#
        )
        .unwrap();
        restriction(&mut s, &class, &format!("{leaf}op{p}"), &next);
        restriction(&mut s, &class, &format!("{leaf}dp{p}"), &integer);
        restriction(&mut s, &class, &format!("{ns}uo{p}"), &next);
        restriction(&mut s, &class, &format!("{ns}ud{p}"), &integer);

        write!(
            s,
            r#"<owl:NamedIndividual rdf:about="{individual}">
<rdf:type rdf:resource="{class}"/>
<a:ap{p} xmlns:a="{leaf}">note</a:ap{p}>
<l:op{p} xmlns:l="{leaf}" rdf:resource="{other}"/>
<l:dp{p} xmlns:l="{leaf}">{i}</l:dp{p}>
"#
        )
        .unwrap();
        for property in ["uo", "uc", "us", "ux"] {
            writeln!(
                s,
                r#"<n:{property}{p} xmlns:n="{ns}" rdf:resource="{other}"/>"#
            )
            .unwrap();
        }
        for property in ["ud", "ur"] {
            writeln!(
                s,
                r#"<n:{property}{p} xmlns:n="{ns}">{i}</n:{property}{p}>"#
            )
            .unwrap();
        }
        // Used here, but with any evidence in an indirect import.
        if !is_leaf && leaves.contains(&"leaf3") {
            writeln!(
                s,
                r#"<f:uc{p} xmlns:f="{BASE}leaf3#" rdf:resource="{other}"/>
<f:ur{p} xmlns:f="{BASE}leaf3#">{i}</f:ur{p}>"#
            )
            .unwrap();
        }
        s.push_str("</owl:NamedIndividual>\n");
    }

    s.push_str("</rdf:RDF>\n");
    s
}

/// Write the closure to `dir`, returning the path of its root and the
/// total size in bytes.
fn write_closure(dir: &Path, declare_all: bool) -> (PathBuf, u64) {
    create_dir_all(dir).unwrap();
    let mut bytes = 0;
    for (name, imports, leaves) in DOCUMENTS {
        let content = document(name, imports, leaves, declare_all);
        bytes += content.len() as u64;
        write(dir.join(format!("{name}.owl")), content).unwrap();
    }
    (dir.join("root.owl"), bytes)
}

fn read_closure(root: &Path, lax: bool) -> Vec<(ConcreteRcRDFOntology, IncompleteParse<RcStr>)> {
    let b = Build::new_rc();
    let iri: IRI<RcStr> = path_to_file_iri(&b, root);
    let mut config: RDFParserConfiguration<RcStr, _> = ParserConfiguration::new(&b).into();
    config.common.lax = lax;
    config.common.local_only = true;
    read_to_closure(&iri, config).unwrap()
}

fn bench_closure_read(c: &mut Criterion) {
    let mut group = c.benchmark_group("closure_read");

    for (input, declare_all) in [("declared", true), ("undeclared", false)] {
        let dir = Path::new(env!("CARGO_TARGET_TMPDIR"))
            .join("closure-read")
            .join(input);
        let (root, bytes) = write_closure(&dir, declare_all);
        group.throughput(Throughput::Bytes(bytes));

        for (mode, lax) in [("strict", false), ("lax", true)] {
            // Only a strict read of undeclared properties should leave
            // anything unread.
            let closure = read_closure(&root, lax);
            assert_eq!(closure.len(), DOCUMENTS.len());
            assert_eq!(
                closure.iter().all(|(_, ic)| ic.is_complete()),
                declare_all || lax,
                "{input} {mode}"
            );

            group.bench_function(BenchmarkId::new(mode, input), |b| {
                b.iter(|| read_closure(&root, lax))
            });
        }
    }
    group.finish();
}

criterion_group! {
    name = closure_read;
    config = Criterion::default()
    .sample_size(50)
    .measurement_time(Duration::from_secs(20));
    targets = bench_closure_read
}
