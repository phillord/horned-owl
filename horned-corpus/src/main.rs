use anyhow::Context;
use clap::{Parser, Subcommand};
use horned_corpus::model::{
    Format, Outcome, Reasoner, Record, RunHeader, SourceReadReport, W3cKind,
};
use horned_corpus::{corpus, fetch, history, report, roundtrip, w3c};
use std::io::Write;
use std::path::PathBuf;
use std::time::{SystemTime, UNIX_EPOCH};

/// What horned-owl this run tested, for provenance in the run header:
/// `"3.0.0 (2d20450)"`, or just `"3.0.0"` if the commit can't be read.
/// `--horned-owl-rev` overrides the whole string.
///
/// The version comes from [`horned_owl::VERSION`], which is
/// `CARGO_PKG_VERSION` of the crate that actually got linked, fixed at
/// compile time. The commit is a *runtime* question about the working
/// tree, so it can disagree with what was built -- build, commit, then run
/// and the hash is one commit ahead of the binary. It's still worth having,
/// because between releases the version alone doesn't change and cannot
/// tell two corpus runs apart; treat the version as authoritative and the
/// hash as a hint.
fn resolve_horned_owl_rev(manifest_dir: &std::path::Path, cli_override: Option<&str>) -> String {
    if let Some(r) = cli_override {
        return r.to_string();
    }
    match head_commit(manifest_dir) {
        Some(c) => format!("{} ({c})", horned_owl::VERSION),
        None => horned_owl::VERSION.to_string(),
    }
}

/// Short HEAD hash of the repository containing `dir`, if it is one.
fn head_commit(dir: &std::path::Path) -> Option<String> {
    // git exports GIT_DIR and friends to the processes it spawns for hooks.
    // Left in place they override `-C`, so under a hook this would report
    // the invoking repository's HEAD rather than ours.
    let output = std::process::Command::new("git")
        .env_remove("GIT_DIR")
        .env_remove("GIT_INDEX_FILE")
        .env_remove("GIT_WORK_TREE")
        .env_remove("GIT_PREFIX")
        .env_remove("GIT_CONFIG")
        .arg("-C")
        .arg(dir)
        .args(["rev-parse", "--short", "HEAD"])
        .output()
        .ok()?;
    if !output.status.success() {
        return None;
    }
    let s = String::from_utf8(output.stdout).ok()?.trim().to_string();
    (!s.is_empty()).then_some(s)
}

#[derive(Parser)]
struct Cli {
    #[command(subcommand)]
    cmd: Cmd,
}

#[derive(Subcommand)]
enum Cmd {
    /// Round-trip every ontology in a corpus through the requested formats.
    Roundtrip {
        /// Directory of ontologies to sweep. Read one level deep, every
        /// file tried; format is detected by content, not extension, and
        /// gzipped files are decompressed transparently.
        #[arg(long)]
        corpus: PathBuf,
        /// JSONL file to stream results into, one record per line.
        #[arg(long)]
        out: PathBuf,
        /// Which formats to write and read back, comma-separated.
        #[arg(
            long,
            default_value = "rdf,owx,ofn,ofn_nom,ofn_stream_write,ofn_nom_stream,ofn_stream_read,omn,omn_nom,omn_stream_write,omn_nom_stream,omn_stream_read,obo,obo_nom,obo_stream_write,obo_nom_stream,obo_stream_read"
        )]
        formats: String,
        /// Worker threads (default: one per core).
        #[arg(long)]
        jobs: Option<usize>,
        /// Skip any corpus file whose byte length exceeds this cap, recording
        /// it as `Outcome::Skipped` instead of running it through the engine.
        #[arg(long = "max-bytes")]
        max_bytes: Option<u64>,
        /// Override the horned-owl version recorded in the run header.
        /// Defaults to the linked horned-owl's version plus the current
        /// commit; set it by hand when that isn't what you want recorded --
        /// e.g. a dirty tree, or a build made before the commit the working
        /// tree is now on.
        #[arg(long = "horned-owl-rev")]
        horned_owl_rev: Option<String>,
        /// Run every (ontology, target format) case, including ones listed
        /// in `known_failures.json`. By default those are skipped --
        /// recorded as `Outcome::Skipped` with the known reason as the
        /// error -- since they're understood, tracked elsewhere, and would
        /// otherwise just add noise to a report's "new" findings on every
        /// run. Pass this to re-check whether a known failure still fails
        /// (e.g. after a fix attempt) or to get a full, unfiltered sweep.
        #[arg(long = "run-all")]
        run_all: bool,
        /// Print a line to stderr as each file is started.
        #[arg(long)]
        progress: bool,
    },
    /// Re-run every case listed in `known_failures.json` and check that it
    /// still fails. Exits non-zero if any entry now passes (so is stale and
    /// should be deleted) or could not be run (its ontology is not in the
    /// corpus).
    CheckKnownFailures {
        /// Directory of ontologies, as for `roundtrip`.
        #[arg(long)]
        corpus: PathBuf,
    },
    /// Check every ontology in a corpus against the OWL 2 profiles.
    Profile {
        /// Directory of ontologies to sweep, as for `roundtrip`.
        #[arg(long)]
        corpus: PathBuf,
        /// JSONL file to stream results into, one record per line.
        #[arg(long)]
        out: PathBuf,
        /// Worker threads (default: one per core).
        #[arg(long)]
        jobs: Option<usize>,
        /// Skip any corpus file whose byte length exceeds this cap, recording
        /// it as `Outcome::Skipped` instead of reading it.
        #[arg(long = "max-bytes")]
        max_bytes: Option<u64>,
        /// Override the horned-owl version recorded in the run header.
        #[arg(long = "horned-owl-rev")]
        horned_owl_rev: Option<String>,
        /// Additionally cross-validate every check against ROBOT's
        /// `validate-profile` (the OWL API's real checker). Expensive: four
        /// `robot` process spawns, each forking a JVM, per ontology -- meant
        /// for a sample, not a routine full-corpus sweep.
        #[arg(long = "robot-ground-truth")]
        robot_ground_truth: bool,
    },
    /// Reason over every ontology in a corpus, via ROBOT's reasoners and the
    /// built-in ones, and compare their consistency, unsatisfiable classes
    /// and direct subsumptions with ROBOT's.
    ///
    /// Each ontology costs a JVM startup per ROBOT reasoner, so this is much
    /// slower than the other sweeps -- budget accordingly and use
    /// --max-bytes. ROBOT's reasoners need a JDK.
    Reason {
        /// Directory of ontologies to sweep, as for `roundtrip`.
        #[arg(long)]
        corpus: PathBuf,
        /// JSONL file to stream results into, one record per line.
        #[arg(long)]
        out: PathBuf,
        /// Which reasoners to run, comma-separated: elk, hermit, jfact (from
        /// ROBOT), pellet-rs, rustdl, whelk-rs, structural (built in; pellet-rs
        /// needs the `pellet` feature).
        #[arg(long, default_value = "elk,hermit")]
        reasoners: String,
        /// Seconds each reasoner gets per ontology before being killed and
        /// recorded as a timeout. The DL reasoners will not finish on the
        /// larger ontologies; without this one of them stalls the sweep.
        #[arg(long, default_value_t = 300)]
        timeout: u64,
        /// Formats to write each ontology in, comma-separated as for
        /// `roundtrip`, and ask the built-in reasoners about again: their
        /// answers should not change.
        #[arg(long, default_value = "")]
        rewrite: String,
        /// MiB each built-in reasoner may use. ROBOT's JVMs have a 4G heap.
        #[arg(long, default_value_t = 4096)]
        memory: u64,
        /// Worker threads (default: one per core). Each runs one reasoner
        /// process at a time, so this multiplies memory use.
        #[arg(long)]
        jobs: Option<usize>,
        /// Skip any corpus file whose byte length exceeds this cap.
        #[arg(long = "max-bytes")]
        max_bytes: Option<u64>,
        /// Override the horned-owl version recorded in the run header.
        #[arg(long = "horned-owl-rev")]
        horned_owl_rev: Option<String>,
        /// Print a line to stderr as each file is started.
        #[arg(long)]
        progress: bool,
    },
    /// Run one built-in reasoner over one file, for `reason`.
    #[command(hide = true)]
    ReasonWorker {
        reasoner: String,
        input: PathBuf,
        output: PathBuf,
    },
    /// Run the W3C OWL 2 test cases against the built-in reasoners.
    W3c {
        /// JSONL file to stream results into, one record per line.
        #[arg(long)]
        out: PathBuf,
        /// The W3C's export of the test cases (default: downloaded to `dev/`).
        #[arg(long)]
        tests: Option<PathBuf>,
        /// Built-in reasoners, comma-separated: pellet-rs, rustdl, whelk-rs,
        /// structural.
        #[arg(long, default_value = "rustdl,whelk-rs")]
        reasoners: String,
        /// Seconds each reasoner gets for each case.
        #[arg(long, default_value_t = 30)]
        timeout: u64,
        /// MiB each reasoner may use.
        #[arg(long, default_value_t = 4096)]
        memory: u64,
        /// Cases run at once (default: one per core).
        #[arg(long)]
        jobs: Option<usize>,
        /// Run only these cases, by identifier, comma-separated.
        #[arg(long)]
        only: Option<String>,
        /// Write the premise of every case in scope to this directory, a
        /// corpus for `roundtrip` and `reason`.
        #[arg(long)]
        premises: Option<PathBuf>,
        /// Override the horned-owl version recorded in the run header.
        #[arg(long = "horned-owl-rev")]
        horned_owl_rev: Option<String>,
        /// Print a line to stderr as each case is started.
        #[arg(long)]
        progress: bool,
    },
    /// Run one W3C test case with one built-in reasoner, for `w3c`.
    #[command(hide = true)]
    W3cWorker {
        reasoner: String,
        kind: String,
        dir: PathBuf,
        output: PathBuf,
    },
    /// Aggregate a run's JSONL output into a report directory.
    Report {
        /// JSONL file produced by `roundtrip`, `profile`, `reason` or `w3c`.
        /// Given more than once, `report.md` has a part for each, and the
        /// other files describe the first.
        #[arg(long = "in", required = true)]
        input: Vec<PathBuf>,
        /// Directory to write cases.csv, summary.json and report.md into.
        #[arg(long = "out-dir")]
        out_dir: PathBuf,
        /// JSONL file of a timed `reason` run (`--jobs 1`), for a timing
        /// section and `timings.tsv`.
        #[arg(long)]
        timing: Option<PathBuf>,
        /// Directory holding a baseline and history of timings for each host,
        /// which `--timing` is compared with and added to.
        #[arg(long, requires = "timing")]
        history: Option<PathBuf>,
        /// The name this machine's timings are kept under (default: its
        /// host name).
        #[arg(long)]
        host: Option<String>,
    },
    /// Download a corpus of ontologies from BioPortal.
    Fetch {
        #[arg(long)]
        out: PathBuf,
        /// BioPortal API key; falls back to the BIOPORTAL_API_KEY env var.
        #[arg(long = "api-key")]
        api_key: Option<String>,
        #[arg(long)]
        limit: Option<usize>,
        /// Per-request timeout in seconds (applies to the ontology list,
        /// each submission lookup, and each download).
        #[arg(long, default_value_t = 180)]
        timeout: u64,
        /// Skip re-downloading any ontology whose `<acronym>.gz` already
        /// exists in `out`, reusing its manifest entry instead.
        #[arg(long = "skip-existing")]
        skip_existing: bool,
    },
}

/// Parse `--reasoners`, rejecting unknown names rather than silently
/// dropping them -- a typo that quietly reasoned with fewer reasoners than
/// asked for would be invisible in the results.
fn parse_reasoners(s: &str) -> anyhow::Result<Vec<Reasoner>> {
    s.split(',')
        .map(str::trim)
        .filter(|r| !r.is_empty())
        .map(|r| {
            Reasoner::parse(r).ok_or_else(|| {
                anyhow::anyhow!(
                    "unknown reasoner {r:?} (known: elk, hermit, jfact, pellet-rs, rustdl, \
                     whelk-rs, structural)"
                )
            })
        })
        .collect()
}

fn parse_formats(s: &str) -> Vec<Format> {
    s.split(',')
        .filter_map(|f| match f.trim() {
            "rdf" => Some(Format::RdfXml),
            "owx" => Some(Format::OwlXml),
            "ofn" => Some(Format::Ofn),
            "ofn_nom" => Some(Format::OfnNom),
            "ofn_stream_write" => Some(Format::OfnStreamWrite),
            "ofn_nom_stream" => Some(Format::OfnNomStream),
            "ofn_stream_read" => Some(Format::OfnStreamRead),
            "omn" => Some(Format::Omn),
            "omn_nom" => Some(Format::OmnNom),
            "omn_stream_write" => Some(Format::OmnStreamWrite),
            "omn_nom_stream" => Some(Format::OmnNomStream),
            "omn_stream_read" => Some(Format::OmnStreamRead),
            "obo" => Some(Format::Obo),
            "obo_nom" => Some(Format::OboNom),
            "obo_stream_write" => Some(Format::OboStreamWrite),
            "obo_nom_stream" => Some(Format::OboNomStream),
            "obo_stream_read" => Some(Format::OboStreamRead),
            _ => None,
        })
        .collect()
}

/// A cheap, dependency-free timestamp (seconds since the Unix epoch, as a
/// string) for the run header. Good enough for tracing a report back to when
/// it was produced without pulling in `chrono`.
fn timestamp() -> String {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs().to_string())
        .unwrap_or_else(|_| "0".to_string())
}

/// A `Source` record for a file skipped by the `--max-bytes` cap.
fn skipped_record(name: String, len: u64, cap: u64) -> Record {
    Record::Source(SourceReadReport {
        ontology: name,
        source_format: Format::Unknown,
        outcome: Outcome::Skipped,
        is_complete: false,
        incomplete: None,
        error: Some(format!("skipped: {len} bytes exceeds --max-bytes {cap}")),
        read_us: None,
    })
}

/// "roundtrip [ 300/1189   8m12s] NCIT": the `n`th of `total` files is starting.
fn progress_line(
    label: &str,
    n: usize,
    total: usize,
    elapsed: std::time::Duration,
    name: &str,
) -> String {
    let secs = elapsed.as_secs();
    let width = total.to_string().len();
    format!(
        "{label} [{n:>width$}/{total} {:>3}m{:02}s] {name}",
        secs / 60,
        secs % 60
    )
}

/// Sweep every file in `dir`, applying `per_file` to each one's raw bytes
/// and streaming the resulting records to `out` as JSONL.
///
/// Shared by `roundtrip` and `profile`, which differ only in what they do
/// with each file. Records are written and dropped as each file completes
/// rather than accumulated, so memory stays flat over a corpus of thousands
/// and partial progress survives an interruption.
fn sweep(
    dir: &std::path::Path,
    out: &std::path::Path,
    jobs: Option<usize>,
    max_bytes: Option<u64>,
    horned_owl_rev: Option<&str>,
    progress: Option<&str>,
    per_file: impl Fn(&str, &[u8]) -> Vec<Record> + Sync,
) -> anyhow::Result<()> {
    // catch_unwind inside the per-file work recovers from panics, but the
    // default hook still writes a message to stderr for each one. Across
    // ~1200 corpus files that floods the terminal, so install a no-op hook.
    // Process-wide and not restored, which is fine for a one-shot CLI but
    // would need scoping if this became reusable in a longer-lived process.
    std::panic::set_hook(Box::new(|_| {}));

    if let Some(j) = jobs {
        rayon::ThreadPoolBuilder::new()
            .num_threads(j)
            .build_global()
            .ok();
    }
    let paths = corpus::entries(dir)?;
    let manifest_dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let header = Record::Header(RunHeader {
        horned_owl_rev: resolve_horned_owl_rev(manifest_dir, horned_owl_rev),
        corpus: dir.to_string_lossy().to_string(),
        started: timestamp(),
    });

    let writer = std::sync::Mutex::new(std::io::BufWriter::new(std::fs::File::create(out)?));
    {
        let mut w = writer.lock().unwrap();
        writeln!(w, "{}", serde_json::to_string(&header)?)?;
    }
    {
        use rayon::prelude::*;
        let started = std::sync::atomic::AtomicUsize::new(0);
        let clock = std::time::Instant::now();
        paths.par_iter().try_for_each(|p| -> anyhow::Result<()> {
            let name = p
                .file_stem()
                .unwrap_or_default()
                .to_string_lossy()
                .to_string();
            if let Some(label) = progress {
                let n = started.fetch_add(1, std::sync::atomic::Ordering::Relaxed) + 1;
                eprintln!(
                    "{}",
                    progress_line(label, n, paths.len(), clock.elapsed(), &name)
                );
            }
            // Pre-read size gate: skip oversized files WITHOUT reading them
            // into memory (a multi-hundred-MB ontology would spike RAM even
            // if only to discard it). read_bytes still guards against a small
            // gzip that inflates past the cap.
            let over_cap_on_disk = match (max_bytes, std::fs::metadata(p)) {
                (Some(cap), Ok(meta)) if meta.len() > cap => Some((meta.len(), cap)),
                _ => None,
            };
            let recs: Vec<Record> = if let Some((len, cap)) = over_cap_on_disk {
                vec![skipped_record(name, len, cap)]
            } else {
                match corpus::read_bytes(p) {
                    Ok(bytes) => match max_bytes {
                        Some(cap) if bytes.len() as u64 > cap => {
                            vec![skipped_record(name, bytes.len() as u64, cap)]
                        }
                        // A panic outside the per-file work's own
                        // catch_unwind must not abort the sweep -- record it
                        // as one Outcome::Panic Source.
                        _ => match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                            per_file(&name, &bytes)
                        })) {
                            Ok(recs) => recs,
                            Err(_) => vec![Record::Source(SourceReadReport {
                                ontology: name,
                                source_format: Format::Unknown,
                                outcome: Outcome::Panic,
                                is_complete: false,
                                incomplete: None,
                                error: Some("panic during processing".into()),
                                read_us: None,
                            })],
                        },
                    },
                    Err(_) => vec![],
                }
            };
            if !recs.is_empty() {
                let mut w = writer.lock().unwrap();
                for r in &recs {
                    writeln!(w, "{}", serde_json::to_string(r)?)?;
                }
                w.flush()?;
            }
            Ok(())
        })?;
    }
    writer.lock().unwrap().flush()?;
    Ok(())
}

/// Run every case a `known_failures.json` entry covers, with the skip off,
/// and print whether each entry still fails. Returns whether every entry did.
fn check_known_failures(dir: &std::path::Path) -> anyhow::Result<bool> {
    use horned_corpus::known_failures::{self, EntryStatus};

    let known = known_failures::known_failures();
    let fmts = parse_formats(
        "rdf,owx,ofn,ofn_nom,ofn_stream_write,ofn_nom_stream,ofn_stream_read,omn,omn_nom,omn_stream_write,omn_nom_stream,omn_stream_read,obo,obo_nom,obo_stream_write,obo_nom_stream,obo_stream_read",
    );
    let mut cases = Vec::new();
    let mut sources = Vec::new();
    for p in corpus::entries(dir)? {
        let name = p.file_stem().unwrap_or_default().to_string_lossy();
        if !known.iter().any(|k| k.ontology == name) {
            continue;
        }
        let bytes = corpus::read_bytes(&p)?;
        for r in roundtrip::run_bytes(&name, &bytes, &fmts, &known, true) {
            match r {
                Record::Case(c) => cases.push(c),
                Record::Source(s) => sources.push(s),
                _ => {}
            }
        }
    }

    let mut all_fail = true;
    for (k, status) in known_failures::check_with_sources(&known, &cases, &sources) {
        let label = match status {
            EntryStatus::StillFails => "still fails",
            EntryStatus::NowPasses => "NOW PASSES (stale)",
            EntryStatus::NotChecked => "NOT CHECKED (not in corpus)",
        };
        println!("{:<14} {}", k.ontology, label);
        all_fail &= status == EntryStatus::StillFails;
    }
    Ok(all_fail)
}

fn main() -> anyhow::Result<()> {
    match Cli::parse().cmd {
        Cmd::Roundtrip {
            corpus: dir,
            out,
            formats,
            jobs,
            max_bytes,
            horned_owl_rev,
            run_all,
            progress,
        } => {
            let fmts = parse_formats(&formats);
            let known = horned_corpus::known_failures::known_failures();
            sweep(
                &dir,
                &out,
                jobs,
                max_bytes,
                horned_owl_rev.as_deref(),
                progress.then_some("roundtrip"),
                |name, bytes| roundtrip::run_bytes(name, bytes, &fmts, &known, run_all),
            )?;
        }
        Cmd::CheckKnownFailures { corpus: dir } => {
            if !check_known_failures(&dir)? {
                std::process::exit(1);
            }
        }
        Cmd::Reason {
            corpus: dir,
            out,
            reasoners,
            timeout,
            rewrite,
            memory,
            jobs,
            max_bytes,
            horned_owl_rev,
            progress,
        } => {
            let rewrites = parse_formats(&rewrite);
            let backends = horned_corpus::reason::backends(
                &parse_reasoners(&reasoners)?,
                memory.saturating_mul(1 << 20),
            )?;
            let budget = std::time::Duration::from_secs(timeout);
            sweep(
                &dir,
                &out,
                jobs,
                max_bytes,
                horned_owl_rev.as_deref(),
                progress.then_some("reason"),
                |name, bytes| {
                    horned_corpus::reason::reason_bytes(name, bytes, &backends, &rewrites, budget)
                },
            )?;
        }
        Cmd::Profile {
            corpus: dir,
            out,
            jobs,
            max_bytes,
            horned_owl_rev,
            robot_ground_truth,
        } => {
            sweep(
                &dir,
                &out,
                jobs,
                max_bytes,
                horned_owl_rev.as_deref(),
                None,
                |name, bytes| roundtrip::profile_bytes(name, bytes, robot_ground_truth),
            )?;
        }
        Cmd::ReasonWorker {
            reasoner,
            input,
            output,
        } => {
            let reasoner = parse_reasoners(&reasoner)?;
            let &[reasoner] = reasoner.as_slice() else {
                anyhow::bail!("one reasoner at a time");
            };
            horned_corpus::builtin::work(reasoner, &input, &output)?;
        }
        Cmd::W3c {
            out,
            tests,
            reasoners,
            timeout,
            memory,
            jobs,
            only,
            premises,
            horned_owl_rev,
            progress,
        } => {
            let reasoners = parse_reasoners(&reasoners)?;
            // Rejects ROBOT's, and a reasoner this build lacks.
            for &r in &reasoners {
                horned_corpus::builtin::BuiltIn::new(r, 0)?;
            }
            let export = match tests {
                Some(path) => path,
                None => w3c::tests_ensure()?,
            };
            let mut cases = w3c::read_tests(&export)?;
            if let Some(only) = only {
                let only: Vec<&str> = only.split(',').collect();
                cases.retain(|t| only.contains(&t.id.as_str()));
            }
            if let Some(dir) = premises {
                std::fs::create_dir_all(&dir)?;
                for test in cases.iter().filter(|t| t.kind().is_ok()) {
                    let (name, text) = test.premise().expect("in scope has a premise");
                    std::fs::write(dir.join(name), text)?;
                }
            }
            let header = Record::Header(RunHeader {
                horned_owl_rev: resolve_horned_owl_rev(
                    std::path::Path::new(env!("CARGO_MANIFEST_DIR")),
                    horned_owl_rev.as_deref(),
                ),
                corpus: export.to_string_lossy().to_string(),
                started: timestamp(),
            });
            let runner = w3c::Runner {
                timeout: std::time::Duration::from_secs(timeout),
                memory: memory.saturating_mul(1 << 20),
            };
            let writer =
                std::sync::Mutex::new(std::io::BufWriter::new(std::fs::File::create(&out)?));
            writeln!(
                writer.lock().unwrap(),
                "{}",
                serde_json::to_string(&header)?
            )?;
            let pool = rayon::ThreadPoolBuilder::new()
                .num_threads(jobs.unwrap_or(0))
                .build()?;
            let started = std::sync::atomic::AtomicUsize::new(0);
            let clock = std::time::Instant::now();
            pool.install(|| {
                use rayon::prelude::*;
                cases.par_iter().try_for_each(|test| -> anyhow::Result<()> {
                    if progress {
                        let n = started.fetch_add(1, std::sync::atomic::Ordering::Relaxed) + 1;
                        eprintln!(
                            "{}",
                            progress_line("w3c", n, cases.len(), clock.elapsed(), &test.id)
                        );
                    }
                    let records = runner.run(test, &reasoners)?;
                    let mut w = writer.lock().unwrap();
                    for r in &records {
                        writeln!(w, "{}", serde_json::to_string(r)?)?;
                    }
                    w.flush()?;
                    Ok(())
                })
            })?;
        }
        Cmd::W3cWorker {
            reasoner,
            kind,
            dir,
            output,
        } => {
            let reasoner = Reasoner::parse(&reasoner).context("unknown reasoner")?;
            let kind = W3cKind::parse(&kind).context("unknown kind of test")?;
            w3c::work(reasoner, kind, &dir, &output)?;
        }
        Cmd::Report {
            input,
            out_dir,
            timing,
            history: history_dir,
            host,
        } => {
            let known = horned_corpus::known_failures::known_failures();
            for (n, input) in input.iter().enumerate() {
                let recs = horned_corpus::load::load_records(input)?;
                if n == 0 {
                    report::report(&recs, &out_dir, &known)?;
                } else {
                    report::append(&recs, &out_dir, &known)?;
                }
            }
            if let Some(timing) = timing {
                let recs = horned_corpus::load::load_records(&timing)?;
                let host = host.unwrap_or_else(history::host);
                history::report(&recs, &out_dir, history_dir.as_deref(), &host)?;
            }
        }
        Cmd::Fetch {
            out,
            api_key,
            limit,
            timeout,
            skip_existing,
        } => {
            let key = api_key
                .or_else(|| std::env::var("BIOPORTAL_API_KEY").ok())
                .context("BioPortal API key required: pass --api-key or set BIOPORTAL_API_KEY")?;
            fetch::fetch(&out, &key, limit, timeout, skip_existing)?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn progress_line_names_the_file_and_its_position() {
        let line = progress_line(
            "roundtrip",
            7,
            1189,
            std::time::Duration::from_secs(492),
            "NCIT",
        );
        assert_eq!("roundtrip [   7/1189   8m12s] NCIT", line);
    }
    use std::process::Command;

    fn temp_dir() -> tempfile::TempDir {
        tempfile::tempdir().unwrap()
    }

    #[test]
    fn cli_override_replaces_the_whole_string() {
        // Not merely "takes priority": the override is recorded verbatim,
        // with no version prefix bolted on.
        let tmp = temp_dir();
        let dir = tmp.path().to_path_buf();
        assert_eq!(resolve_horned_owl_rev(&dir, Some("deadbeef")), "deadbeef");
    }

    #[test]
    fn falls_back_to_bare_version_outside_a_repository() {
        let tmp = temp_dir();
        let dir = tmp.path().to_path_buf();
        assert_eq!(resolve_horned_owl_rev(&dir, None), horned_owl::VERSION);
    }

    #[test]
    fn reports_version_and_head_inside_a_repository() {
        let tmp = temp_dir();
        let dir = tmp.path().to_path_buf();
        // git exports GIT_DIR and friends to hook subprocesses; left in
        // place they point these commands at the outer repository rather
        // than this throwaway one, and run its hooks too.
        let git = |args: &[&str]| {
            assert!(
                Command::new("git")
                    .env_remove("GIT_DIR")
                    .env_remove("GIT_INDEX_FILE")
                    .env_remove("GIT_WORK_TREE")
                    .env_remove("GIT_PREFIX")
                    .env_remove("GIT_CONFIG")
                    .arg("-C")
                    .arg(&dir)
                    .args(args)
                    .status()
                    .unwrap()
                    .success(),
                "git {args:?} failed"
            );
        };
        git(&["init", "-q"]);
        git(&["config", "user.email", "test@example.com"]);
        git(&["config", "user.name", "test"]);
        git(&["config", "core.hooksPath", "/dev/null"]);
        std::fs::write(dir.join("f"), "x").unwrap();
        git(&["add", "f"]);
        git(&["commit", "-q", "--no-verify", "-m", "c"]);

        let head = head_commit(&dir).expect("HEAD should resolve in a fresh repo");
        assert_eq!(
            resolve_horned_owl_rev(&dir, None),
            format!("{} ({head})", horned_owl::VERSION)
        );
    }
}
