//! Gold-standard harness for horned-structural, against py-horned-owl.
//!
//! Both sides read the same OFN document, written by [`normalise`], so that
//! the readers of their two versions of horned-owl see the same input. Each
//! answers about the same classes, those of [`class_list`], in a [`Dump`]:
//! this crate for horned-structural, and `pho_dump.py` for py-horned-owl.
//! [`parse_skew`] checks that the two read the same ontology.
//!
//! `structural-time`, a separate program, measures the speed and memory of
//! horned-structural.
//!
//! With the `py-compat` feature, `compare` explains the differences between
//! the answers, and `corpus` does so for every ontology of a directory.

#[cfg(feature = "py-compat")]
pub mod compare;
#[cfg(feature = "py-compat")]
pub mod corpus;

use std::collections::{BTreeMap, BTreeSet};
use std::io::Read;
use std::path::Path;

use anyhow::{Context, Result, anyhow, bail};
use flate2::read::MultiGzDecoder;
use horned_owl::error::HornedError;
use horned_owl::io::{
    ParserConfiguration, ParserOutput, RDFParserConfiguration, ResourceType, detect_format, obo,
    ofn, omn, owx, rdf,
};
use horned_owl::model::{Build, Component, ForIRI, IRI, RcAnnotatedComponent, RcStr};
use horned_owl::ontology::component_mapped::ComponentMappedOntology;
use horned_owl::ontology::set::SetOntology;
use horned_structural::Structural;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

/// horned-owl's errors are not `Sync`, so only their message is kept.
fn horned<T>(result: Result<T, HornedError>) -> Result<T> {
    result.map_err(|error| anyhow!("{error}"))
}

/// The content of a file, decompressed if it is gzipped.
pub fn load(path: &Path) -> Result<Vec<u8>> {
    let bytes = std::fs::read(path)?;
    if !bytes.starts_with(&[0x1f, 0x8b]) {
        return Ok(bytes);
    }
    let mut content = Vec::new();
    MultiGzDecoder::new(bytes.as_slice()).read_to_end(&mut content)?;
    Ok(content)
}

/// The number of roots and of direct pairs of all three taxonomies: finding
/// them is the work of the whole direct hierarchy.
pub fn direct_count<A: ForIRI>(reasoner: &Structural<A>) -> usize {
    [reasoner.classes(), reasoner.object_properties(), reasoner.data_properties()]
        .into_iter()
        .map(|taxonomy| taxonomy.roots().len() + taxonomy.direct_pairs().count())
        .sum()
}

/// Read an ontology in any syntax, which is detected from the content.
///
/// Triples of an RDF document which could not be used are reported on
/// standard error.
pub fn read_source(mut source: &[u8]) -> Result<SetOntology<RcStr>> {
    let (resource, rdf_format) = detect_format(source).context("unknown ontology syntax")?;
    let build = Build::new_rc();
    let config = ParserConfiguration::new(&build);
    Ok(match resource {
        ResourceType::OFN => read_ofn(source)?,
        ResourceType::OWX => horned(owx::reader::read(&mut source, config))?.0,
        ResourceType::OMN => horned(omn::reader::read(source, config))?.0,
        ResourceType::OBO => horned(obo::reader::read(source, config))?.0,
        ResourceType::RDF => {
            let config = RDFParserConfiguration {
                common: config,
                format: rdf_format,
            };
            let parsed =
                rdf::reader::read::<RcStr, RcAnnotatedComponent, _, _>(&mut source, config);
            let (ontology, _, incomplete) = ParserOutput::rdf(horned(parsed)?).decompose();
            if incomplete.is_some() {
                eprintln!("warning: not all of the RDF could be read");
            }
            ontology
        }
        ResourceType::OML => bail!("OML is not supported"),
    })
}

/// Write an ontology as OFN, with full IRIs. The same ontology always gives
/// the same bytes.
pub fn normalise(ontology: SetOntology<RcStr>) -> Result<Vec<u8>> {
    let ontology: ComponentMappedOntology<RcStr, RcAnnotatedComponent> = ontology.into();
    horned(ofn::writer::write(Vec::new(), &ontology, None))
}

fn read_ofn(mut source: &[u8]) -> Result<SetOntology<RcStr>> {
    let build = Build::new_rc();
    Ok(horned(ofn::reader::read(
        &mut source,
        ParserConfiguration::new(&build),
    ))?
    .0)
}

fn strings(iris: impl IntoIterator<Item = IRI<RcStr>>) -> Vec<String> {
    let sorted: BTreeSet<String> = iris.into_iter().map(|iri| iri.to_string()).collect();
    sorted.into_iter().collect()
}

/// The classes which both sides are asked about: every class of the OFN
/// document `ofn`, with `owl:Thing` and `owl:Nothing`, sorted.
pub fn class_list(ofn: &[u8]) -> Result<Vec<String>> {
    let reasoner = Structural::from_ontology(&read_ofn(ofn)?);
    Ok(strings(reasoner.classes().nodes().flatten()))
}

/// Each of `items` on a line of its own.
fn lines(items: impl IntoIterator<Item = impl std::fmt::Display>) -> String {
    items.into_iter().map(|item| format!("{item}\n")).collect()
}

/// Write `ontology` to `ofn` in the form of [`normalise`], and the
/// [`class_list`] of that to `classes`, one to a line.
pub fn write_normalised(ontology: SetOntology<RcStr>, ofn: &Path, classes: &Path) -> Result<()> {
    let text = normalise(ontology)?;
    let list = lines(class_list(&text)?);
    for (path, content) in [(ofn, text), (classes, list.into_bytes())] {
        std::fs::write(path, content).with_context(|| format!("writing {}", path.display()))?;
    }
    Ok(())
}

/// What a dump is of, and what its writer read there.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Meta {
    /// The reasoner which answered.
    pub tool: String,
    /// Its version.
    pub version: String,
    /// The SHA-256 of the OFN document, in hex.
    pub input_sha256: String,
    /// The declared classes, sorted.
    pub declared: Vec<String>,
    /// The number of `SubClassOf` and of `EquivalentClasses` axioms.
    pub counts: BTreeMap<String, usize>,
}

/// The answers about one class.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Answer {
    /// The class asked about.
    pub class: String,
    /// Its subclasses, sorted.
    pub subclasses: Vec<String>,
    /// Its superclasses, sorted.
    pub superclasses: Vec<String>,
}

/// One line of a dump in its JSON Lines form.
#[derive(Deserialize, Serialize)]
#[serde(untagged)]
enum Line {
    Meta { meta: Meta },
    Answer(Answer),
    Roots { roots: Vec<String> },
}

/// A reasoner's answers about one ontology.
///
/// In JSON Lines: the meta data, then one line for each class, then the roots.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Dump {
    /// What was read.
    pub meta: Meta,
    /// The answers, in the order of [`class_list`].
    pub answers: Vec<Answer>,
    /// The root classes, sorted.
    pub roots: Vec<String>,
}

impl Dump {
    /// The answers of horned-structural about the OFN document `ofn`.
    pub fn new(ofn: &[u8]) -> Result<Self> {
        Self::asking(&read_ofn(ofn)?, ofn, None)
    }

    /// As [`Dump::new`], of the ontology read from `ofn`, asking only about
    /// the classes of `only`, if given.
    fn asking(
        ontology: &SetOntology<RcStr>,
        ofn: &[u8],
        only: Option<&BTreeSet<String>>,
    ) -> Result<Self> {
        let mut declared = Vec::new();
        let (mut sub_class_of, mut equivalent_classes) = (0, 0);
        for component in ontology {
            match &component.component {
                Component::DeclareClass(declaration) => declared.push(declaration.0.0.clone()),
                Component::SubClassOf(_) => sub_class_of += 1,
                Component::EquivalentClasses(_) => equivalent_classes += 1,
                _ => {}
            }
        }

        let reasoner = Structural::from_ontology(ontology);
        let classes = reasoner.classes();
        // Sorted, as in `class_list`.
        let mut asked: BTreeSet<_> = classes.nodes().flatten().collect();
        if let Some(only) = only {
            asked.retain(|iri| only.contains(&**iri));
            if asked.len() != only.len() {
                bail!("asked about classes which the ontology does not have");
            }
        }
        let answers = asked
            .into_iter()
            .map(|iri| {
                let known = "a class of this ontology";
                Answer {
                    class: iri.to_string(),
                    subclasses: strings(classes.subs(&iri).expect(known)),
                    superclasses: strings(classes.supers(&iri).expect(known)),
                }
            })
            .collect();

        Ok(Dump {
            meta: Meta {
                tool: "horned-structural".into(),
                // The two crates are versioned together.
                version: env!("CARGO_PKG_VERSION").into(),
                input_sha256: Sha256::digest(ofn)
                    .iter()
                    .map(|byte| format!("{byte:02x}"))
                    .collect(),
                declared: strings(declared),
                counts: BTreeMap::from([
                    ("SubClassOf".into(), sub_class_of),
                    ("EquivalentClasses".into(), equivalent_classes),
                ]),
            },
            answers,
            roots: strings(classes.roots()),
        })
    }

    /// Read the JSON Lines form.
    pub fn parse(text: &str) -> Result<Self> {
        let (mut meta, mut roots, mut answers) = (None, None, Vec::new());
        for (number, line) in text.lines().enumerate() {
            let line = serde_json::from_str(line)
                .with_context(|| format!("line {} of the dump", number + 1))?;
            match line {
                Line::Meta { meta: found } => meta = Some(found),
                Line::Answer(answer) => answers.push(answer),
                Line::Roots { roots: found } => roots = Some(found),
            }
        }
        Ok(Dump {
            meta: meta.context("a dump without meta data")?,
            answers,
            // The last line, so this also catches a dump which was cut short.
            roots: roots.context("a dump without roots")?,
        })
    }

    /// The JSON Lines form.
    pub fn to_jsonl(&self) -> Result<String> {
        let meta = Line::Meta {
            meta: self.meta.clone(),
        };
        let answers = self.answers.iter().cloned().map(Line::Answer);
        let roots = Line::Roots {
            roots: self.roots.clone(),
        };

        let mut text = String::new();
        for line in std::iter::once(meta).chain(answers).chain([roots]) {
            text.push_str(&serde_json::to_string(&line)?);
            text.push('\n');
        }
        Ok(text)
    }
}

/// The ways in which two readers of the same document disagree about its
/// content: its declared classes, and its numbers of axioms. While there are
/// any, differences between the answers say nothing about the reasoners.
///
/// It is an error if the dumps are of different documents.
pub fn parse_skew(ours: &Meta, theirs: &Meta) -> Result<Vec<String>> {
    if ours.input_sha256 != theirs.input_sha256 {
        bail!("the dumps are of different inputs");
    }

    let mut skew = Vec::new();
    let declared = |meta: &Meta| BTreeSet::from_iter(meta.declared.iter().cloned());
    let (a, b) = (declared(ours), declared(theirs));
    for (only, tool) in [(&a - &b, &ours.tool), (&b - &a, &theirs.tool)] {
        for class in only {
            skew.push(format!("declared class read only by {tool}: {class}"));
        }
    }

    let kinds: BTreeSet<_> = ours.counts.keys().chain(theirs.counts.keys()).collect();
    for kind in kinds {
        let (a, b) = (ours.counts.get(kind), theirs.counts.get(kind));
        if a != b {
            let count = |n: Option<&usize>| n.copied().unwrap_or(0);
            skew.push(format!(
                "{kind}: {} read by {}, {} by {}",
                count(a),
                ours.tool,
                count(b),
                theirs.tool
            ));
        }
    }
    Ok(skew)
}
