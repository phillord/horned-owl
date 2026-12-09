//! The command line of the gold-standard harness.

use std::process::ExitCode;

use anyhow::{Context, Result};
use structural_gold::{Dump, parse_skew, read_source, write_normalised};
#[cfg(feature = "py-compat")]
use structural_gold::{compare, corpus};

const USAGE: &str = "usage:
  structural-gold normalise SOURCE OUT.ofn CLASSES.txt
      rewrite SOURCE as OFN, and list the classes to ask about
  structural-gold dump FILE.ofn
      print the answers of horned-structural
  structural-gold skew A.jsonl B.jsonl
      did the writers of two dumps read the same ontology?
and, if built with the py-compat feature:
  structural-gold dump --compat SWITCHES FILE.ofn
      as dump, copying py-horned-owl as SWITCHES say: all, or such as cycles,roots
  structural-gold compare KNOWN.toml REPORT.md RECORDS.jsonl (FILE.ofn PHO.jsonl)...
      explain the differences from the dumps of py-horned-owl, naming each
      ontology after its dump; fails if one is unexplained
  structural-gold corpus CORPUS_DIR RESULTS_DIR PYTHON
      compare on every *.gz of CORPUS_DIR, running the py-horned-owl of PYTHON;
      keeps what RESULTS_DIR/records.jsonl already has, and writes
      RESULTS_DIR/report.md; fails if a difference is unexplained";

fn read(path: &str) -> Result<Vec<u8>> {
    std::fs::read(path).with_context(|| format!("reading {path}"))
}

#[cfg(feature = "py-compat")]
fn write(path: &str, content: impl AsRef<[u8]>) -> Result<()> {
    std::fs::write(path, content).with_context(|| format!("writing {path}"))
}

fn dump(path: &str) -> Result<Dump> {
    let text = String::from_utf8(read(path)?)?;
    Dump::parse(&text).with_context(|| format!("reading {path}"))
}

#[cfg(feature = "py-compat")]
fn compare_files(known: &str, report: &str, records: &str, pairs: &[&str]) -> Result<ExitCode> {
    let known = compare::known_differences(&String::from_utf8(read(known)?)?)?;
    let mut comparisons = Vec::new();
    let mut lines = String::new();
    for &[ofn, pho] in pairs.as_chunks().0 {
        let name = std::path::Path::new(pho).file_stem();
        let name = name.and_then(|stem| stem.to_str()).unwrap_or(pho);
        let comparison = compare::Comparison::new(name, &read(ofn)?, &dump(pho)?)?;
        lines.push_str(&serde_json::to_string(&comparison)?);
        lines.push('\n');
        comparisons.push(comparison);
    }
    write(report, compare::report(&known, &comparisons))?;
    write(records, lines)?;
    let unexplained = comparisons.iter().any(compare::Comparison::is_unexplained);
    Ok(verdict(unexplained))
}

/// The exit of a comparison.
#[cfg(feature = "py-compat")]
fn verdict(unexplained: bool) -> ExitCode {
    if unexplained {
        eprintln!("unexplained differences: see the report");
        ExitCode::FAILURE
    } else {
        ExitCode::SUCCESS
    }
}

fn run(args: &[&str]) -> Result<ExitCode> {
    match args {
        ["normalise", source, out, classes] => {
            let ontology = read_source(&read(source)?)?;
            write_normalised(ontology, out.as_ref(), classes.as_ref())?;
        }
        ["dump", ofn] => print!("{}", Dump::new(&read(ofn)?)?.to_jsonl()?),
        ["skew", a, b] => {
            let skew = parse_skew(&dump(a)?.meta, &dump(b)?.meta)?;
            if !skew.is_empty() {
                for difference in skew {
                    println!("parse skew: {difference}");
                }
                return Ok(ExitCode::FAILURE);
            }
        }
        #[cfg(feature = "py-compat")]
        ["dump", "--compat", switches, ofn] => {
            let compat = compare::compat_of(switches)?;
            print!("{}", Dump::compat(&read(ofn)?, compat)?.to_jsonl()?)
        }
        #[cfg(feature = "py-compat")]
        ["corpus", directory, results, python] => {
            let unexplained = corpus::run(directory.as_ref(), results.as_ref(), python.as_ref())?;
            return Ok(verdict(unexplained));
        }
        // The steps of `corpus`, each run in a process of its own.
        #[cfg(feature = "py-compat")]
        ["corpus-prepare", source, ofn, classes] => {
            corpus::prepare(source.as_ref(), ofn.as_ref(), classes.as_ref())?
        }
        #[cfg(feature = "py-compat")]
        ["corpus-compare", name, ofn, pho, classes] => {
            corpus::compare_one(name, ofn.as_ref(), pho.as_ref(), classes.as_ref())?
        }
        #[cfg(feature = "py-compat")]
        ["compare", known, report, records, pairs @ ..]
            if !pairs.is_empty() && pairs.len() % 2 == 0 =>
        {
            return compare_files(known, report, records, pairs);
        }
        _ => {
            eprintln!("{USAGE}");
            return Ok(ExitCode::from(2));
        }
    }
    Ok(ExitCode::SUCCESS)
}

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    run(&args).unwrap_or_else(|error| {
        eprintln!("error: {error:#}");
        ExitCode::from(2)
    })
}
