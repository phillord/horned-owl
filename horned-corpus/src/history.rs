//! How long a `reason` run took, against earlier runs on the same host.
//!
//! A history directory holds two tab-separated files for each host:
//! `baseline-HOST.tsv`, the first answered run of each (ontology, reasoner),
//! and `history-HOST.tsv`, every run. Delete a row of the baseline, or the
//! file, to measure from a later run. Times are only worth comparing for
//! runs made one at a time (`--jobs 1`) on a quiet machine.

use crate::model::Record;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;

/// Slower or faster by more than this ratio, and by more than
/// [`LEAST_DIFFERENCE_MS`], is flagged.
const RATIO: f64 = 1.25;
const LEAST_DIFFERENCE_MS: u64 = 1000;

/// One reasoner on one ontology.
#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct Timing {
    /// When the run started, in seconds since the Unix epoch.
    pub date: String,
    pub rev: String,
    pub ontology: String,
    pub reasoner: String,
    pub version: String,
    /// A hash of the ontology's bytes.
    pub input: String,
    pub status: String,
    pub wall_ms: u64,
    pub cpu_ms: Option<u64>,
    pub peak_mb: Option<u64>,
    /// A hash of the answer, if there is one.
    pub checksum: Option<String>,
}

impl Timing {
    fn job(&self) -> (String, String) {
        (self.ontology.clone(), self.reasoner.clone())
    }
}

/// The name of this machine.
pub fn host() -> String {
    std::fs::read_to_string("/proc/sys/kernel/hostname")
        .map(|s| s.trim().to_string())
        .ok()
        .filter(|s| !s.is_empty())
        .unwrap_or_else(|| "unknown".into())
}

/// The timings of a `reason` run.
pub fn timings(records: &[Record]) -> Vec<Timing> {
    let header = records.iter().find_map(|r| match r {
        Record::Header(h) => Some(h),
        _ => None,
    });
    let measures: BTreeMap<_, _> = records
        .iter()
        .filter_map(|r| match r {
            Record::Measure(m) => Some(((m.ontology.as_str(), m.reasoner), m)),
            _ => None,
        })
        .collect();
    records
        .iter()
        .filter_map(|r| match r {
            Record::Reason(r) => Some(r),
            _ => None,
        })
        .filter_map(|r| {
            let m = measures.get(&(r.ontology.as_str(), r.reasoner))?;
            Some(Timing {
                date: header.map(|h| h.started.clone()).unwrap_or_default(),
                rev: header.map(|h| h.horned_owl_rev.clone()).unwrap_or_default(),
                ontology: r.ontology.clone(),
                reasoner: r.reasoner.robot_name().into(),
                version: m.version.clone(),
                input: m.input.clone(),
                status: serde_json::to_value(r.outcome)
                    .ok()
                    .and_then(|v| v.as_str().map(str::to_string))
                    .unwrap_or_default(),
                wall_ms: r.elapsed_ms,
                cpu_ms: m.cpu_ms,
                peak_mb: m.peak_mb,
                checksum: m.checksum.clone(),
            })
        })
        .collect()
}

/// What has changed since the baseline.
fn flags(baseline: &Timing, now: &Timing) -> Vec<&'static str> {
    if baseline.input != now.input {
        return vec!["new input"];
    }
    let (Some(before), after) = (&baseline.checksum, &now.checksum) else {
        return vec![];
    };
    let Some(after) = after else {
        return vec!["FAILING"];
    };
    let mut flags = Vec::new();
    let slower = |a: u64, b: u64| a as f64 > b as f64 * RATIO && a - b > LEAST_DIFFERENCE_MS;
    if slower(now.wall_ms, baseline.wall_ms) {
        flags.push("SLOWER");
    } else if slower(baseline.wall_ms, now.wall_ms) {
        flags.push("FASTER");
    }
    if before != after {
        flags.push("CHANGED");
    }
    flags
}

fn read(path: &Path) -> anyhow::Result<Vec<Timing>> {
    if !path.exists() {
        return Ok(Vec::new());
    }
    csv::ReaderBuilder::new()
        .delimiter(b'\t')
        .from_path(path)?
        .deserialize()
        .map(|r| r.map_err(Into::into))
        .collect()
}

fn write(path: &Path, rows: &[Timing]) -> anyhow::Result<()> {
    let part = path.with_extension("tsv.part");
    let mut w = csv::WriterBuilder::new()
        .delimiter(b'\t')
        .from_path(&part)?;
    for row in rows {
        w.serialize(row)?;
    }
    w.flush()?;
    drop(w);
    std::fs::rename(part, path)?;
    Ok(())
}

/// Add a timing section to the `report.md` of `out_dir` and write
/// `timings.tsv` beside it. With `history`, compare with `host`'s baseline
/// there, and add this run to its history.
pub fn report(
    records: &[Record],
    out_dir: &Path,
    history: Option<&Path>,
    host: &str,
) -> anyhow::Result<()> {
    let now = timings(records);
    write(&out_dir.join("timings.tsv"), &now)?;

    let mut baseline = BTreeMap::new();
    if let Some(dir) = history {
        std::fs::create_dir_all(dir)?;
        let baseline_path = dir.join(format!("baseline-{host}.tsv"));
        let mut rows: BTreeMap<_, _> = read(&baseline_path)?
            .into_iter()
            .map(|t| (t.job(), t))
            .collect();
        baseline = rows.clone();
        // A job's baseline is its first answer for the input it has now.
        for t in now.iter().filter(|t| t.checksum.is_some()) {
            if rows.get(&t.job()).is_none_or(|b| b.input != t.input) {
                rows.insert(t.job(), t.clone());
            }
        }
        write(&baseline_path, &rows.into_values().collect::<Vec<_>>())?;

        let history_path = dir.join(format!("history-{host}.tsv"));
        let mut all = read(&history_path)?;
        let seen: BTreeSet<_> = all.iter().map(|t| (t.date.clone(), t.job())).collect();
        all.extend(
            now.iter()
                .filter(|t| !seen.contains(&(t.date.clone(), t.job())))
                .cloned(),
        );
        write(&history_path, &all)?;
    }

    let path = out_dir.join("report.md");
    let mut s = std::fs::read_to_string(&path).unwrap_or_default();
    render(&now, &baseline, history.is_some(), host, &mut s);
    std::fs::write(path, s)?;
    Ok(())
}

fn render(
    now: &[Timing],
    baseline: &BTreeMap<(String, String), Timing>,
    compared: bool,
    host: &str,
    s: &mut String,
) {
    s.push_str(&format!("\n## Timing on {host}\n\n"));
    if compared {
        s.push_str(&format!(
            "Against the baseline of this host. `SLOWER` and `FASTER` are by a factor of \
             {RATIO} and over {} s; `CHANGED` is another answer for the same input.\n\n",
            LEAST_DIFFERENCE_MS / 1000
        ));
    }
    s.push_str(
        "| Ontology | Reasoner | Status | Wall ms | Baseline ms | CPU ms | Peak MB | Flags |\n\
         |---|---|---|---|---|---|---|---|\n",
    );
    let opt = |v: Option<u64>| v.map_or("-".into(), |v| v.to_string());
    for t in now {
        let before = baseline.get(&t.job());
        s.push_str(&format!(
            "| {} | {} | {} | {} | {} | {} | {} | {} |\n",
            t.ontology,
            t.reasoner,
            t.status,
            t.wall_ms,
            opt(before.map(|b| b.wall_ms)),
            opt(t.cpu_ms),
            opt(t.peak_mb),
            before.map(|b| flags(b, t).join(" ")).unwrap_or_default(),
        ));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn timing(wall_ms: u64, checksum: Option<&str>) -> Timing {
        Timing {
            date: "1".into(),
            rev: "r".into(),
            ontology: "o".into(),
            reasoner: "rustdl".into(),
            version: "1".into(),
            input: "i".into(),
            status: "ok".into(),
            wall_ms,
            cpu_ms: None,
            peak_mb: Some(1),
            checksum: checksum.map(str::to_string),
        }
    }

    #[test]
    fn changes_from_the_baseline_are_flagged() {
        let base = timing(10_000, Some("a"));
        assert!(flags(&base, &timing(11_000, Some("a"))).is_empty());
        assert_eq!(flags(&base, &timing(13_000, Some("a"))), ["SLOWER"]);
        assert_eq!(
            flags(&base, &timing(5_000, Some("b"))),
            ["FASTER", "CHANGED"]
        );
        assert_eq!(flags(&base, &timing(1, None)), ["FAILING"]);
        // Small times are noise.
        assert!(flags(&timing(100, Some("a")), &timing(900, Some("a"))).is_empty());
    }

    #[test]
    fn history_keeps_every_run_and_the_first_answer() {
        use crate::model::*;

        let run = |started: &str, elapsed_ms| {
            [
                Record::Header(RunHeader {
                    horned_owl_rev: "r".into(),
                    corpus: "c".into(),
                    started: started.into(),
                }),
                Record::Reason(ReasonResult {
                    ontology: "o".into(),
                    reasoner: Reasoner::Rustdl,
                    outcome: ReasonOutcome::Ok,
                    elapsed_ms,
                    error: None,
                }),
                Record::Measure(Measure {
                    ontology: "o".into(),
                    reasoner: Reasoner::Rustdl,
                    version: "1".into(),
                    input: "i".into(),
                    checksum: Some("a".into()),
                    cpu_ms: None,
                    peak_mb: None,
                }),
            ]
        };
        let tmp = tempfile::tempdir().unwrap();
        let out = tmp.path().join("out");
        let history = tmp.path().join("history");
        std::fs::create_dir(&out).unwrap();
        for (started, ms) in [("1", 5_000), ("2", 9_000), ("2", 9_000)] {
            report(&run(started, ms), &out, Some(&history), "h").unwrap();
        }
        let walls = |name: &str| -> Vec<u64> {
            let rows = read(&history.join(name)).unwrap();
            rows.iter().map(|t| t.wall_ms).collect()
        };
        assert_eq!(walls("baseline-h.tsv"), [5_000]);
        assert_eq!(walls("history-h.tsv"), [5_000, 9_000]);
        let md = std::fs::read_to_string(out.join("report.md")).unwrap();
        assert!(md.contains("| o | rustdl | ok | 9000 | 5000 | - | - | SLOWER |"));
    }
}
