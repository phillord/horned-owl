//! The comparison over a directory of gzipped ontologies.
//!
//! Each step of each ontology is a process of its own, limited in time and
//! memory, so that a crash, a hang or a large ontology costs only that
//! ontology. Only one runs at a time.
//!
//! Ontologies of more than [`CAP`] `SubClassOf` axioms are not compared. Where
//! py-horned-owl cannot answer about every class in time, it is asked about a
//! sample of [`SAMPLE`] of them.

use std::collections::{BTreeMap, BTreeSet};
use std::ffi::OsStr;
use std::fmt::Write as _;
use std::fs::File;
use std::io::Write as _;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::Instant;

use anyhow::{Context, Result, bail};
use horned_owl::model::Component;
use horned_owl::vocab::OWL;
use horned_structural::Structural;
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};

use crate::compare::{self, Comparison};
use crate::{Dump, direct_count, lines, load, read_source, write_normalised};

/// The most `SubClassOf` axioms of an ontology which is compared.
pub const CAP: usize = 20_000;
/// The number of classes asked about when not all can be.
pub const SAMPLE: usize = 500;
/// The seconds allowed to each step.
const SECONDS: u32 = 300;
/// The memory allowed to each step.
const MEMORY: &str = "4G";

const KNOWN: &str = include_str!("../known_differences.toml");
const PHO_DUMP: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/pho_dump.py");

/// What was found when an ontology was read and rewritten, and how long
/// horned-structural took over it, in milliseconds.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct Prepared {
    /// Its number of `SubClassOf` axioms.
    pub sub_class_of: usize,
    /// Reading the source.
    pub read_ms: u128,
    /// Building the reasoner.
    pub build_ms: u128,
    /// The roots, and the direct pairs of all three taxonomies.
    pub direct_ms: u128,
    /// The subs and supers of every class; not done above [`CAP`].
    pub query_ms: u128,
    /// The number of classes; zero above [`CAP`].
    pub classes: usize,
}

/// How one ontology ended.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub enum Outcome {
    /// Both answered, or their readers disagreed.
    Compared(Comparison),
    /// It has more than [`CAP`] `SubClassOf` axioms.
    OverCap,
    /// horned-structural's side could not read it.
    NotRead(String),
    /// py-horned-owl did not answer.
    NotAnswered(String),
    /// The comparison did not finish.
    NotCompared(String),
}

/// One line of `records.jsonl`.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct Record {
    /// The name of the file, without `.gz`.
    pub ontology: String,
    /// What was read, if it could be.
    pub prepared: Option<Prepared>,
    /// Was py-horned-owl asked about a sample of the classes only?
    pub sampled: bool,
    /// The time taken by py-horned-owl, in milliseconds.
    pub python_ms: u128,
    /// The result.
    pub outcome: Outcome,
}

/// Read the gzipped `source`, and, unless it is over [`CAP`], write it as OFN
/// to `ofn` with its classes in `classes`. Prints a [`Prepared`].
pub fn prepare(source: &Path, ofn: &Path, classes: &Path) -> Result<()> {
    let bytes = load(source)?;
    let start = Instant::now();
    let ontology = read_source(&bytes)?;
    let mut prepared = Prepared {
        read_ms: start.elapsed().as_millis(),
        sub_class_of: ontology
            .iter()
            .filter(|c| matches!(c.component, Component::SubClassOf(_)))
            .count(),
        ..Default::default()
    };

    let start = Instant::now();
    let reasoner = Structural::from_ontology(&ontology);
    prepared.build_ms = start.elapsed().as_millis();
    let start = Instant::now();
    std::hint::black_box(direct_count(&reasoner));
    prepared.direct_ms = start.elapsed().as_millis();

    if prepared.sub_class_of <= CAP {
        let taxonomy = reasoner.classes();
        let start = Instant::now();
        for class in taxonomy.nodes().flatten() {
            std::hint::black_box((taxonomy.subs(&class), taxonomy.supers(&class)));
            prepared.classes += 1;
        }
        prepared.query_ms = start.elapsed().as_millis();

        write_normalised(ontology, ofn, classes)?;
    }
    println!("{}", serde_json::to_string(&prepared)?);
    Ok(())
}

/// Compare on `ofn`, where `pho` is the dump by py-horned-owl, which was asked
/// about the classes listed in `classes`. Prints a [`Comparison`].
pub fn compare_one(name: &str, ofn: &Path, pho: &Path, classes: &Path) -> Result<()> {
    let theirs = Dump::parse(&std::fs::read_to_string(pho)?)?;
    let asked: BTreeSet<String> = std::fs::read_to_string(classes)?
        .lines()
        .map(str::to_owned)
        .collect();
    let answered: BTreeSet<String> = theirs.answers.iter().map(|a| a.class.clone()).collect();
    if answered != asked {
        bail!("py-horned-owl did not answer the classes it was asked about");
    }
    let comparison = Comparison::asking(name, &std::fs::read(ofn)?, &theirs, Some(&asked))?;
    println!("{}", serde_json::to_string(&comparison)?);
    Ok(())
}

/// Every `k`th of the sorted `classes`, so that there are no more than
/// [`SAMPLE`], with `owl:Thing` and `owl:Nothing`.
fn sample(classes: &str) -> String {
    let all: Vec<&str> = classes.lines().collect();
    let step = all.len().div_ceil(SAMPLE).max(1);
    lines(
        all.iter()
            .enumerate()
            .filter(|(i, class)| i % step == 0 || is_thing_or_nothing(class))
            .map(|(_, class)| class),
    )
}

fn is_thing_or_nothing(class: &str) -> bool {
    [OWL::Thing, OWL::Nothing]
        .iter()
        .any(|builtin| builtin.as_ref() == class)
}

/// Why a step failed.
enum Failure {
    TimedOut,
    Other(String),
}

impl std::fmt::Display for Failure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Failure::TimedOut => write!(f, "over {SECONDS} s"),
            Failure::Other(why) => write!(f, "{why}"),
        }
    }
}

/// Run one step under its limits, and give its standard output, or send it to
/// `stdout`.
fn limited(
    program: &OsStr,
    args: &[&OsStr],
    stdout: Option<File>,
) -> Result<std::result::Result<Vec<u8>, Failure>> {
    let memory = format!("MemoryMax={MEMORY}");
    let output = Command::new("timeout")
        .args(["-k", "10", &SECONDS.to_string()])
        .args(["systemd-run", "--user", "--scope", "-q", "-p", &memory])
        .args(["-p", "MemorySwapMax=0"])
        .arg(program)
        .args(args)
        .stdin(Stdio::null())
        .stdout(stdout.map_or_else(Stdio::piped, Stdio::from))
        .stderr(Stdio::piped())
        .output()
        .context("running timeout")?;
    if output.status.success() {
        return Ok(Ok(output.stdout));
    }
    if output.status.code() == Some(124) {
        return Ok(Err(Failure::TimedOut));
    }
    let said = gist(&String::from_utf8_lossy(&output.stderr));
    Ok(Err(Failure::Other(format!("{}: {said}", output.status))))
}

/// The most telling lines of what a failed step said: from its own error if
/// there is one, and otherwise the last, as of a Python traceback.
fn gist(error: &str) -> String {
    let lines: Vec<&str> = error
        .lines()
        .filter(|line| !line.trim().is_empty())
        .collect();
    let from = lines
        .iter()
        .position(|line| line.starts_with("error:"))
        .unwrap_or_else(|| lines.len().saturating_sub(3));
    let said: Vec<&str> = lines[from..].iter().take(3).copied().collect();
    said.join(" / ").chars().take(400).collect()
}

fn parsed<T: DeserializeOwned>(output: &[u8]) -> Result<T> {
    Ok(serde_json::from_slice(output)?)
}

/// The files of one ontology while it is compared.
struct Scratch {
    ofn: PathBuf,
    classes: PathBuf,
    pho: PathBuf,
}

impl Scratch {
    fn new(work: &Path, name: &str) -> Self {
        let file = |extension| work.join(format!("{name}.{extension}"));
        Scratch {
            ofn: file("ofn"),
            classes: file("classes"),
            pho: file("jsonl"),
        }
    }
}

impl Drop for Scratch {
    /// Delete the files, any of which may not have been written.
    fn drop(&mut self) {
        for file in [&self.ofn, &self.classes, &self.pho] {
            let _ = std::fs::remove_file(file);
        }
    }
}

/// Compare on one ontology.
fn one(name: &str, source: &Path, work: &Path, python: &Path) -> Result<Record> {
    let us = std::env::current_exe()?;
    let files = Scratch::new(work, name);
    let mut record = Record {
        ontology: name.into(),
        prepared: None,
        sampled: false,
        python_ms: 0,
        outcome: Outcome::OverCap,
    };

    let args = [
        "corpus-prepare".as_ref(),
        source.as_os_str(),
        files.ofn.as_os_str(),
        files.classes.as_os_str(),
    ];
    let prepared: Prepared = match limited(us.as_os_str(), &args, None)? {
        Ok(output) => parsed(&output)?,
        Err(failure) => {
            record.outcome = Outcome::NotRead(failure.to_string());
            return Ok(record);
        }
    };
    let over_cap = prepared.sub_class_of > CAP;
    record.prepared = Some(prepared);
    if over_cap {
        return Ok(record);
    }

    loop {
        let args = [
            "-I".as_ref(),
            "-B".as_ref(),
            PHO_DUMP.as_ref(),
            files.ofn.as_os_str(),
            files.classes.as_os_str(),
        ];
        let start = Instant::now();
        let result = limited(python.as_os_str(), &args, Some(File::create(&files.pho)?))?;
        record.python_ms = start.elapsed().as_millis();
        match result {
            Ok(_) => break,
            Err(Failure::TimedOut) if !record.sampled => {
                let all = std::fs::read_to_string(&files.classes)?;
                std::fs::write(&files.classes, sample(&all))?;
                record.sampled = true;
            }
            Err(failure) => {
                record.outcome = Outcome::NotAnswered(failure.to_string());
                return Ok(record);
            }
        }
    }

    let args = [
        "corpus-compare".as_ref(),
        name.as_ref(),
        files.ofn.as_os_str(),
        files.pho.as_os_str(),
        files.classes.as_os_str(),
    ];
    record.outcome = match limited(us.as_os_str(), &args, None)? {
        Ok(output) => Outcome::Compared(parsed(&output)?),
        Err(failure) => Outcome::NotCompared(failure.to_string()),
    };
    Ok(record)
}

/// Compare on every `*.gz` file of `directory`, with the py-horned-owl of the
/// interpreter `python`. Records are added to `results/records.jsonl`, and
/// those already there are not made again; `results/report.md` is written
/// from them all.
///
/// Is there an unexplained difference?
pub fn run(directory: &Path, results: &Path, python: &Path) -> Result<bool> {
    let work = results.join("work");
    std::fs::create_dir_all(&work)?;

    let records_file = results.join("records.jsonl");
    let mut records = Vec::new();
    if records_file.exists() {
        for line in std::fs::read_to_string(&records_file)?.lines() {
            records.push(parsed::<Record>(line.as_bytes())?);
        }
    }
    let done: BTreeSet<String> = records.iter().map(|r| r.ontology.clone()).collect();

    let mut sources = BTreeMap::new();
    for entry in std::fs::read_dir(directory)? {
        let path = entry?.path();
        let name = path.file_name().and_then(OsStr::to_str);
        if let Some(name) = name.and_then(|name| name.strip_suffix(".gz")) {
            sources.insert(name.to_owned(), path);
        }
    }

    let mut out = File::options()
        .append(true)
        .create(true)
        .open(&records_file)?;
    for (number, (name, source)) in sources.iter().enumerate() {
        if done.contains(name) {
            continue;
        }
        eprintln!("{}/{} {name}", number + 1, sources.len());
        let record = one(name, source, &work, python)?;
        writeln!(out, "{}", serde_json::to_string(&record)?)?;
        records.push(record);
    }
    // Empty, unless a run was stopped part way.
    let _ = std::fs::remove_dir(&work);

    records.sort_by(|a, b| a.ontology.cmp(&b.ontology));
    std::fs::write(results.join("report.md"), report(&records)?)?;
    Ok(records
        .iter()
        .any(|r| matches!(&r.outcome, Outcome::Compared(c) if c.is_unexplained())))
}

/// The Markdown report: what became of the ontologies, and then the report of
/// those compared.
pub fn report(records: &[Record]) -> Result<String> {
    let known = compare::known_differences(KNOWN)?;
    let comparisons: Vec<Comparison> = records
        .iter()
        .filter_map(|r| match &r.outcome {
            Outcome::Compared(comparison) => Some(comparison.clone()),
            _ => None,
        })
        .collect();
    let mut text = String::new();
    write_summary(&mut text, records)?;
    text.push('\n');
    text.push_str(&compare::report(&known, &comparisons));
    Ok(text)
}

fn write_summary(out: &mut String, records: &[Record]) -> std::fmt::Result {
    let count = |f: &dyn Fn(&Record) -> bool| records.iter().filter(|r| f(r)).count();
    let compared =
        |f: fn(&Comparison) -> bool| count(&|r| matches!(&r.outcome, Outcome::Compared(c) if f(c)));

    writeln!(out, "# Corpus run\n")?;
    writeln!(
        out,
        "Limits: {CAP} SubClassOf axioms; {SECONDS} s and {MEMORY} to a step; \
         a sample of {SAMPLE} classes if py-horned-owl is out of time.\n"
    )?;
    writeln!(out, "- Ontologies: {}", records.len())?;
    writeln!(out, "- Compared: {}", compared(|c| c.skew.is_empty()))?;
    writeln!(
        out,
        "- Of those, on a sample of classes: {}",
        count(&|r| r.sampled && matches!(&r.outcome, Outcome::Compared(c) if c.skew.is_empty()))
    )?;
    writeln!(
        out,
        "- Of those, with an unexplained difference: {}",
        compared(Comparison::is_unexplained)
    )?;
    writeln!(out, "- Parse skew: {}", compared(|c| !c.skew.is_empty()))?;
    writeln!(
        out,
        "- Over the cap: {}",
        count(&|r| matches!(r.outcome, Outcome::OverCap))
    )?;

    type Why = fn(&Outcome) -> Option<&String>;
    let failures: [(&str, Why); 3] = [
        ("Not read by horned-owl 7", |o| match o {
            Outcome::NotRead(why) => Some(why),
            _ => None,
        }),
        ("No answer from py-horned-owl", |o| match o {
            Outcome::NotAnswered(why) => Some(why),
            _ => None,
        }),
        ("Comparison not finished", |o| match o {
            Outcome::NotCompared(why) => Some(why),
            _ => None,
        }),
    ];
    for (heading, why) in failures {
        writeln!(
            out,
            "- {heading}: {}",
            count(&|r| why(&r.outcome).is_some())
        )?;
    }
    for (heading, why) in failures {
        if records.iter().any(|r| why(&r.outcome).is_some()) {
            writeln!(out, "\n## {heading}\n")?;
        }
        for r in records {
            if let Some(why) = why(&r.outcome) {
                writeln!(out, "- {}: `{}`", r.ontology, why.replace('`', "'"))?;
            }
        }
    }

    writeln!(out, "\n## Slowest for horned-structural (ms)\n")?;
    writeln!(
        out,
        "Of a release build. `queries` asks every class for its subs and \
         supers, which is not done over the cap."
    )?;
    for (heading, over_cap) in [("Up to the cap", false), ("Over the cap", true)] {
        write_timings(out, heading, records, over_cap)?;
    }
    Ok(())
}

/// The ten ontologies, up to or over the cap, which horned-structural was
/// slowest on.
fn write_timings(
    out: &mut String,
    heading: &str,
    records: &[Record],
    over_cap: bool,
) -> std::fmt::Result {
    let mut timed: Vec<(&Record, &Prepared)> = records
        .iter()
        .filter_map(|r| Some((r, r.prepared.as_ref()?)))
        .filter(|(_, p)| (p.sub_class_of > CAP) == over_cap)
        .collect();
    timed.sort_by_key(|(_, p)| std::cmp::Reverse(p.build_ms + p.direct_ms + p.query_ms));

    writeln!(out, "\n### {heading}\n")?;
    writeln!(
        out,
        "| ontology | SubClassOf | classes | read | build | direct | queries | python |"
    )?;
    writeln!(out, "|---|---|---|---|---|---|---|---|")?;
    for (r, p) in timed.iter().take(10) {
        writeln!(
            out,
            "| {} | {} | {} | {} | {} | {} | {} | {} |",
            r.ontology,
            p.sub_class_of,
            p.classes,
            p.read_ms,
            p.build_ms,
            p.direct_ms,
            p.query_ms,
            r.python_ms
        )?;
    }
    Ok(())
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn a_sample_is_spread_over_the_classes() {
        let few = "a\nb\n";
        assert_eq!(sample(few), few);

        let nothing = OWL::Nothing.as_ref();
        let many: String = (0..1201).map(|i| format!("a{i:04}\n")).collect();
        let sampled = sample(&format!("{many}{nothing}\n"));
        let classes: Vec<&str> = sampled.lines().collect();
        // Every third of 1202, and owl:Nothing, which is not one of them.
        assert_eq!(classes.len(), 402);
        assert_eq!(classes[..3], ["a0000", "a0003", "a0006"]);
        assert_eq!(classes.last(), Some(&nothing));
    }

    #[test]
    fn the_gist_of_a_failure() {
        assert_eq!(
            gist("warning: w\nerror: e\n\n  at\n  here\n  ^\n"),
            "error: e /   at /   here"
        );
        assert_eq!(
            gist("Traceback:\n a\n b\nValueError: v\n"),
            " a /  b / ValueError: v"
        );
    }

    #[test]
    fn the_report_says_what_became_of_each() {
        let record = |ontology: &str, outcome| Record {
            ontology: ontology.into(),
            prepared: Some(Prepared::default()),
            sampled: false,
            python_ms: 0,
            outcome,
        };
        let skewed = Comparison {
            ontology: "skewed".into(),
            skew: vec!["a difference".into()],
            ..Default::default()
        };
        let text = report(&[
            record("big", Outcome::OverCap),
            record("odd", Outcome::NotAnswered("no `reason`".into())),
            record("skewed", Outcome::Compared(skewed)),
        ])
        .unwrap();
        for line in [
            "- Ontologies: 3",
            "- Compared: 0",
            "- Parse skew: 1",
            "- Over the cap: 1",
            "- No answer from py-horned-owl: 1",
            "- odd: `no 'reason'`",
            "## Parse skew: skewed",
        ] {
            assert!(text.contains(line), "{line}");
        }
    }
}
