//! Report aggregation: turns a slice of `Record` (as loaded from a
//! `results.jsonl`) into three artifacts written to `out_dir`:
//! - `cases.csv` — one row per `Record::Case`, flat columns for spreadsheet
//!   analysis.
//! - `summary.json` — a machine-readable rollup (per-format-pair exact
//!   rates, outcome tallies, source-incompleteness, category totals, a
//!   top-N list of the worst UNKNOWN-diff cases, and per-reasoner results).
//! - `report.md` — the same rollup rendered as a scannable Markdown report.
//!
//! Handles all three sweeps. Which sections appear depends on what the
//! records actually contain, so a `reason` or `profile` run gets a report
//! about what it did rather than a round-trip report full of zeroes.
//!
//! `report()` is a pure function of `records`: no I/O beyond writing the
//! three output files, no horned-owl, no network.

use crate::known_failures::{self, KnownFailure};
use crate::model::*;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::Path;

/// How many worst-case (highest `n_unknown`) rows to surface in
/// `summary.json`'s `top_unknown` list and in `report.md`'s ranked section.
const TOP_N: usize = 20;

/// `known` is the `known_failures.json` list (see `known_failures`) --
/// matching cases are excluded from "Cases to Investigate" and listed
/// separately in "Known Failures" instead, whether they were skipped
/// outright by `run_bytes` or (under `--run-all`) actually attempted.
pub fn report(records: &[Record], out_dir: &Path, known: &[KnownFailure]) -> anyhow::Result<()> {
    std::fs::create_dir_all(out_dir)?;
    if type_comparisons(records).next().is_some() {
        write_types_csv(records, &out_dir.join("types.csv"))?;
    }
    if comparisons(records).next().is_some() {
        write_comparisons_csv(records, &out_dir.join("comparisons.csv"))?;
    }

    // cases.csv
    let mut w = csv::Writer::from_path(out_dir.join("cases.csv"))?;
    w.write_record([
        "ontology",
        "source_format",
        "target_format",
        "outcome",
        "source_complete",
        "exact",
        "n_lost",
        "n_gained",
        "benign_inferred_decl",
        "benign_nary",
        "benign_annotation",
        "annotation_loss",
        "benign_blanknode",
        "n_unknown",
        "write_us",
        "reread_us",
        "benign_normalised",
    ])?;
    let src_complete: HashMap<&str, bool> = records
        .iter()
        .filter_map(|r| match r {
            Record::Source(s) => Some((s.ontology.as_str(), s.is_complete)),
            _ => None,
        })
        .collect();
    for r in records {
        if let Record::Case(c) = r {
            let cc = |k: Category| c.category_counts.get(&k).copied().unwrap_or(0);
            let (lost, gained) = c.side_counts.unwrap_or_else(|| {
                let n = |side: fn(&Side) -> bool| c.diffs.iter().filter(|d| side(&d.side)).count();
                (
                    n(|s| matches!(s, Side::Source)),
                    n(|s| matches!(s, Side::RoundTrip)),
                )
            });
            let row: Vec<String> = vec![
                c.ontology.clone(),
                fmt(c.source_format).to_string(),
                fmt(c.target_format).to_string(),
                out(c.outcome).to_string(),
                src_complete
                    .get(c.ontology.as_str())
                    .copied()
                    .unwrap_or(true)
                    .to_string(),
                c.exact.to_string(),
                lost.to_string(),
                gained.to_string(),
                cc(Category::InferredDeclaration).to_string(),
                cc(Category::NaryReshape).to_string(),
                cc(Category::AnnotationNormalization).to_string(),
                cc(Category::AnnotationLoss).to_string(),
                cc(Category::BlankNodeRelabel).to_string(),
                cc(Category::Unknown).to_string(),
                opt(c.write_us),
                opt(c.reread_us),
                cc(Category::Normalization).to_string(),
            ];
            w.write_record(&row)?;
        }
    }
    w.flush()?;
    // summary.json + report.md
    std::fs::write(
        out_dir.join("summary.json"),
        serde_json::to_vec_pretty(&summarize(records, known))?,
    )?;
    std::fs::write(out_dir.join("report.md"), render_md(records, known))?;
    Ok(())
}

/// Add the report of another run to the `report.md` of `out_dir`.
pub fn append(records: &[Record], out_dir: &Path, known: &[KnownFailure]) -> anyhow::Result<()> {
    let path = out_dir.join("report.md");
    let mut s = std::fs::read_to_string(&path)?;
    s.push('\n');
    s.push_str(&render_md(records, known));
    std::fs::write(path, s)?;
    Ok(())
}

fn w3c_results(records: &[Record]) -> impl Iterator<Item = &W3cResult> {
    records.iter().filter_map(|r| match r {
        Record::W3c(w) => Some(w),
        _ => None,
    })
}

/// Which cases a row of the W3C table counts.
type W3cRow = Box<dyn Fn(&W3cResult) -> bool>;

const W3C_VERDICTS: [(W3cVerdict, &str); 11] = [
    (W3cVerdict::Pass, "Pass"),
    (W3cVerdict::PassUnproven, "Pass, unproven"),
    (W3cVerdict::Missed, "Missed"),
    (W3cVerdict::Wrong, "Wrong"),
    (W3cVerdict::NotChecked, "Not checked"),
    (W3cVerdict::Unread, "Unread"),
    (W3cVerdict::Declined, "Declined"),
    (W3cVerdict::GaveUp, "Gave up"),
    (W3cVerdict::Timeout, "Timeout"),
    (W3cVerdict::OutOfMemory, "Out of memory"),
    (W3cVerdict::Crashed, "Crashed"),
];

fn render_w3c_md(records: &[Record], s: &mut String) {
    s.push_str(
        "## W3C OWL 2 Test Cases\n\n\
         Approved and proposed cases of the direct semantics in OWL 2 DL. A reasoner is \
         `Wrong` where it finds what is not so, or misses what is so while claiming to be \
         complete. `Missed` and `Pass, unproven` are the same without that claim.\n\n",
    );
    s.push_str("| Reasoner | Tests | Cases |");
    for (_, name) in W3C_VERDICTS {
        s.push_str(&format!(" {name} |"));
    }
    s.push_str("\n|---|---|---|");
    s.push_str(&"---|".repeat(W3C_VERDICTS.len()));
    s.push('\n');
    let reasoners: BTreeSet<(Reasoner, &str)> = w3c_results(records)
        .map(|w| (w.reasoner, w.version.as_str()))
        .collect();
    for &(reasoner, version) in &reasoners {
        let mut rows: Vec<(&str, W3cRow)> =
            vec![("all", Box::new(|_| true)), ("OWL 2 EL", Box::new(|w| w.el))];
        for kind in W3cKind::ALL {
            rows.push((kind.name(), Box::new(move |w| w.kind == kind)));
        }
        for (name, row) in rows {
            let cases: Vec<_> = w3c_results(records)
                .filter(|w| w.reasoner == reasoner && row(w))
                .collect();
            s.push_str(&format!(
                "| {} {version} | {name} | {} |",
                reasoner_name(reasoner),
                cases.len()
            ));
            for (verdict, _) in W3C_VERDICTS {
                s.push_str(&format!(
                    " {} |",
                    cases.iter().filter(|w| w.verdict == verdict).count()
                ));
            }
            s.push('\n');
        }
    }
    s.push('\n');

    let mut skipped: BTreeMap<&str, usize> = BTreeMap::new();
    for r in records {
        if let Record::W3cSkip(skip) = r {
            *skipped.entry(&skip.reason).or_default() += 1;
        }
    }
    if !skipped.is_empty() {
        s.push_str("Not run: ");
        let list: Vec<String> = skipped
            .iter()
            .map(|(reason, n)| format!("{n} {reason}"))
            .collect();
        s.push_str(&list.join(", "));
        s.push_str(".\n\n");
    }

    for (heading, verdicts) in [
        (
            "Wrong or Crashed",
            &[W3cVerdict::Wrong, W3cVerdict::Crashed][..],
        ),
        (
            "Unread or Not Checked",
            &[W3cVerdict::Unread, W3cVerdict::NotChecked][..],
        ),
    ] {
        // One line for a case, whichever reasoners it applies to.
        let mut cases: BTreeMap<(&str, &str, String), Vec<&str>> = BTreeMap::new();
        for w in w3c_results(records).filter(|w| verdicts.contains(&w.verdict)) {
            let detail = w.detail.as_deref().unwrap_or_default();
            let detail: String = detail.replace(['\n', '\r'], " ").replace('|', "\\|");
            cases
                .entry((&w.test, w.kind.name(), detail.chars().take(160).collect()))
                .or_default()
                .push(reasoner_name(w.reasoner));
        }
        if cases.is_empty() {
            continue;
        }
        s.push_str(&format!(
            "### {heading}\n\n| Test | Kind | Reasoners | Detail |\n|---|---|---|---|\n"
        ));
        for ((test, kind, detail), mut who) in cases {
            who.sort();
            s.push_str(&format!(
                "| {test} | {kind} | {} | {detail} |\n",
                who.join(", ")
            ));
        }
        s.push('\n');
    }
}

fn is_stream_target(f: Format) -> bool {
    matches!(
        f,
        Format::OfnStreamWrite
            | Format::OfnNomStream
            | Format::OfnStreamRead
            | Format::OmnStreamWrite
            | Format::OmnNomStream
            | Format::OmnStreamRead
            | Format::OboStreamWrite
            | Format::OboNomStream
            | Format::OboStreamRead
    )
}

fn fmt(f: Format) -> &'static str {
    match f {
        Format::RdfXml => "rdf_xml",
        Format::OwlXml => "owl_xml",
        Format::Ofn => "ofn",
        Format::OfnNom => "ofn_nom",
        Format::OfnStreamWrite => "ofn_stream_write",
        Format::OfnNomStream => "ofn_nom_stream",
        Format::OfnStreamRead => "ofn_stream_read",
        Format::Omn => "omn",
        Format::OmnNom => "omn_nom",
        Format::OmnStreamWrite => "omn_stream_write",
        Format::OmnNomStream => "omn_nom_stream",
        Format::OmnStreamRead => "omn_stream_read",
        Format::Obo => "obo",
        Format::OboNom => "obo_nom",
        Format::OboStreamWrite => "obo_stream_write",
        Format::OboNomStream => "obo_nom_stream",
        Format::OboStreamRead => "obo_stream_read",
        Format::Turtle => "turtle",
        Format::Unknown => "unknown",
    }
}

fn out(o: Outcome) -> &'static str {
    match o {
        Outcome::Ok => "ok",
        Outcome::ReadFail => "read_fail",
        Outcome::WriteFail => "write_fail",
        Outcome::RereadFail => "reread_fail",
        Outcome::Panic => "panic",
        Outcome::Skipped => "skipped",
    }
}

fn opt(v: Option<u64>) -> String {
    match v {
        Some(n) => n.to_string(),
        None => String::new(),
    }
}

fn cat_str(c: Category) -> &'static str {
    match c {
        Category::InferredDeclaration => "inferred_declaration",
        Category::NaryReshape => "nary_reshape",
        Category::AnnotationNormalization => "annotation_normalization",
        Category::AnnotationLoss => "annotation_loss",
        Category::Normalization => "normalization",
        Category::BlankNodeRelabel => "blank_node_relabel",
        Category::Unknown => "unknown",
    }
}

fn n_unknown(c: &CaseResult) -> usize {
    c.category_counts
        .get(&Category::Unknown)
        .copied()
        .unwrap_or(0)
}

fn n_annotation_loss(c: &CaseResult) -> usize {
    c.category_counts
        .get(&Category::AnnotationLoss)
        .copied()
        .unwrap_or(0)
}

/// `Unknown` and `AnnotationLoss` are both real, reported findings (as
/// opposed to the benign buckets) -- combine them for the "cases to
/// investigate" ranking in `report.md`.
fn n_investigate(c: &CaseResult) -> usize {
    n_unknown(c) + n_annotation_loss(c)
}

fn cases(records: &[Record]) -> impl Iterator<Item = &CaseResult> {
    records.iter().filter_map(|r| match r {
        Record::Case(c) => Some(c),
        _ => None,
    })
}

/// The run's `RunHeader`, if the records include one (it's written first by
/// `main`'s `roundtrip` subcommand, but `report()` is a pure function of whatever
/// slice it's handed, so callers -- and tests -- may omit it).
fn header(records: &[Record]) -> Option<&RunHeader> {
    records.iter().find_map(|r| match r {
        Record::Header(h) => Some(h),
        _ => None,
    })
}

fn sources(records: &[Record]) -> impl Iterator<Item = &SourceReadReport> {
    records.iter().filter_map(|r| match r {
        Record::Source(s) => Some(s),
        _ => None,
    })
}

fn reasonings(records: &[Record]) -> impl Iterator<Item = &ReasonResult> {
    records.iter().filter_map(|r| match r {
        Record::Reason(r) => Some(r),
        _ => None,
    })
}

fn comparisons(records: &[Record]) -> impl Iterator<Item = &Comparison> {
    records.iter().filter_map(|r| match r {
        Record::Comparison(c) => Some(c),
        _ => None,
    })
}

fn type_comparisons(records: &[Record]) -> impl Iterator<Item = &TypeComparison> {
    records.iter().filter_map(|r| match r {
        Record::TypeComparison(c) => Some(c),
        _ => None,
    })
}

fn unrealised(records: &[Record]) -> impl Iterator<Item = &Unrealised> {
    records.iter().filter_map(|r| match r {
        Record::Unrealised(u) => Some(u),
        _ => None,
    })
}

fn by_type_comparison(records: &[Record]) -> BTreeMap<(Reasoner, Reasoner), ComparisonStats> {
    let mut out: BTreeMap<_, ComparisonStats> = BTreeMap::new();
    for c in type_comparisons(records) {
        let e = out.entry((c.reasoner, c.reference)).or_default();
        e.compared += 1;
        if c.disagrees() {
            e.disagree += 1;
        } else if c.differs() {
            e.excused += 1;
        } else {
            e.identical += 1;
        }
    }
    out
}

/// The individual types half of the comparison, and what gave none.
fn render_types_md(records: &[Record], s: &mut String) {
    let stats = by_type_comparison(records);
    let mut failures: BTreeMap<(Reasoner, &str), Vec<&str>> = BTreeMap::new();
    for u in unrealised(records) {
        failures
            .entry((u.reasoner, &u.reason))
            .or_default()
            .push(&u.ontology);
    }
    if stats.is_empty() && failures.is_empty() {
        return;
    }
    s.push_str(
        "### Individual types\n\nEvery named class but owl:Thing that each named \
         individual is an instance of, against the same references. `types.csv` has \
         every comparison.\n\n",
    );
    if !stats.is_empty() {
        s.push_str(
            "| Reasoner | Reference | Compared | Identical | Missing only (incomplete) | Disagree |\n\
             |---|---|---|---|---|---|\n",
        );
        for ((r, reference), st) in stats {
            s.push_str(&format!(
                "| {} | {} | {} | {} | {} | {} |\n",
                reasoner_name(r),
                reasoner_name(reference),
                st.compared,
                st.identical,
                st.excused,
                st.disagree,
            ));
        }
        s.push('\n');
    }

    let mut dis: Vec<&TypeComparison> = type_comparisons(records)
        .filter(|c| c.disagrees())
        .collect();
    dis.sort_by_key(|c| std::cmp::Reverse(c.types.missing + c.types.extra));
    if !dis.is_empty() {
        s.push_str(&format!(
            "{} disagreements, {} shown.\n\n\
             | Ontology | Reasoner | Types -/+ | Example |\n|---|---|---|---|\n",
            dis.len(),
            dis.len().min(TOP_N),
        ));
        for c in dis.into_iter().take(TOP_N) {
            s.push_str(&format!(
                "| {} | {} | {}/{} | {} |\n",
                c.ontology,
                reasoner_name(c.reasoner),
                c.types.missing,
                c.types.extra,
                c.types.sample.first().map_or("", String::as_str),
            ));
        }
        s.push('\n');
    }

    if !failures.is_empty() {
        s.push_str(
            "Classified, but gave no types:\n\n\
             | Reasoner | Cause | Ontologies | Example |\n|---|---|---|---|\n",
        );
        for ((r, reason), ontologies) in failures {
            s.push_str(&format!(
                "| {} | {} | {} | {} |\n",
                reasoner_name(r),
                reason.replace('|', "\\|"),
                ontologies.len(),
                ontologies[0],
            ));
        }
        s.push('\n');
    }
}

fn write_types_csv(records: &[Record], path: &Path) -> anyhow::Result<()> {
    let mut w = csv::Writer::from_path(path)?;
    w.write_record([
        "ontology",
        "reasoner",
        "reference",
        "disagrees",
        "incomplete",
        "type_missing",
        "type_extra",
    ])?;
    for c in type_comparisons(records) {
        w.write_record([
            c.ontology.clone(),
            reasoner_name(c.reasoner).into(),
            reasoner_name(c.reference).into(),
            c.disagrees().to_string(),
            c.incomplete.to_string(),
            c.types.missing.to_string(),
            c.types.extra.to_string(),
        ])?;
    }
    w.flush()?;
    Ok(())
}

/// How one reasoner's answers came out against one reference's.
#[derive(Default)]
struct ComparisonStats {
    compared: usize,
    identical: usize,
    /// Different only by what an incomplete reasoner missed.
    excused: usize,
    disagree: usize,
}

fn by_comparison(records: &[Record]) -> BTreeMap<(Reasoner, Reasoner), ComparisonStats> {
    let mut out: BTreeMap<_, ComparisonStats> = BTreeMap::new();
    for c in comparisons(records) {
        let e = out.entry((c.reasoner, c.reference)).or_default();
        e.compared += 1;
        if c.disagrees() {
            e.disagree += 1;
        } else if c.differs() {
            e.excused += 1;
        } else {
            e.identical += 1;
        }
    }
    out
}

/// Every disagreement, inconsistency first, then by the number of differences.
fn disagreements(records: &[Record]) -> Vec<&Comparison> {
    let size = |c: &Comparison| {
        c.unsatisfiable.missing
            + c.unsatisfiable.extra
            + c.subsumptions.missing
            + c.subsumptions.extra
    };
    let mut v: Vec<&Comparison> = comparisons(records).filter(|c| c.disagrees()).collect();
    v.sort_by_key(|c| {
        (
            c.consistent == c.reference_consistent,
            std::cmp::Reverse(size(c)),
            &c.ontology,
            c.reasoner,
        )
    });
    v
}

fn consistency(consistent: bool) -> &'static str {
    if consistent {
        "consistent"
    } else {
        "inconsistent"
    }
}

fn render_comparison_md(records: &[Record], s: &mut String) {
    let stats = by_comparison(records);
    if stats.is_empty() {
        return;
    }
    s.push_str("### Comparison\n\n");
    s.push_str(
        "Consistency, unsatisfiable classes and direct subsumptions, each against the \
         reference: HermiT, else JFact, else ELK where the ontology is in OWL 2 EL \
         without nominals. Where an answer is not known to be complete (ELK \
         otherwise, or a built-in reasoner saying so), what it alone misses is not a disagreement.\n\n",
    );
    s.push_str(
        "| Reasoner | Reference | Compared | Identical | Missing only (incomplete) | Disagree |\n",
    );
    s.push_str("|---|---|---|---|---|---|\n");
    for ((r, reference), st) in stats {
        s.push_str(&format!(
            "| {} | {} | {} | {} | {} | {} |\n",
            reasoner_name(r),
            reasoner_name(reference),
            st.compared,
            st.identical,
            st.excused,
            st.disagree,
        ));
    }
    s.push('\n');

    let reasoned: BTreeSet<&str> = reasonings(records).map(|r| r.ontology.as_str()).collect();
    let compared: BTreeSet<&str> = comparisons(records).map(|c| c.ontology.as_str()).collect();
    s.push_str(&format!(
        "Compared {} of {} ontologies; one needs a reference answer and a second one.\n\n",
        compared.len(),
        reasoned.len(),
    ));

    let dis = disagreements(records);
    if dis.is_empty() {
        return;
    }
    s.push_str(&format!(
        "### Disagreements\n\n{} in all, {} shown; `comparisons.csv` has every comparison. \
         `-` is missing from the reference's answer, `+` is extra.\n\n",
        dis.len(),
        dis.len().min(TOP_N),
    ));
    s.push_str(
        "| Ontology | Reasoner | Consistency | Unsatisfiable -/+ | Subsumptions -/+ | Example |\n",
    );
    s.push_str("|---|---|---|---|---|---|\n");
    for c in dis.into_iter().take(TOP_N) {
        let consistency = if c.consistent == c.reference_consistent {
            "same".to_string()
        } else {
            format!(
                "{}, reference {}",
                consistency(c.consistent),
                consistency(c.reference_consistent)
            )
        };
        let example = c
            .unsatisfiable
            .sample
            .first()
            .or(c.subsumptions.sample.first())
            .map(|x| x.replace('|', "\\|"))
            .unwrap_or_default();
        s.push_str(&format!(
            "| {} | {} | {consistency} | {}/{} | {}/{} | {example} |\n",
            c.ontology,
            reasoner_name(c.reasoner),
            c.unsatisfiable.missing,
            c.unsatisfiable.extra,
            c.subsumptions.missing,
            c.subsumptions.extra,
        ));
    }
    s.push('\n');
}

fn write_comparisons_csv(records: &[Record], path: &Path) -> anyhow::Result<()> {
    let mut w = csv::Writer::from_path(path)?;
    w.write_record([
        "ontology",
        "reasoner",
        "reference",
        "disagrees",
        "consistent",
        "reference_consistent",
        "incomplete",
        "unsat_missing",
        "unsat_extra",
        "sub_missing",
        "sub_extra",
    ])?;
    for c in comparisons(records) {
        w.write_record([
            c.ontology.clone(),
            reasoner_name(c.reasoner).into(),
            reasoner_name(c.reference).into(),
            c.disagrees().to_string(),
            c.consistent.to_string(),
            c.reference_consistent.to_string(),
            c.incomplete.to_string(),
            c.unsatisfiable.missing.to_string(),
            c.unsatisfiable.extra.to_string(),
            c.subsumptions.missing.to_string(),
            c.subsumptions.extra.to_string(),
        ])?;
    }
    w.flush()?;
    Ok(())
}

fn profile_checks(records: &[Record]) -> impl Iterator<Item = &ProfileCheckResult> {
    records.iter().filter_map(|r| match r {
        Record::Profile(p) => Some(p),
        _ => None,
    })
}

/// Per-reasoner rollup over one run.
#[derive(Default)]
struct ReasonStats {
    ok: usize,
    inconsistent: usize,
    timeout: usize,
    failed: usize,
    declined: usize,
    gave_up: usize,
    out_of_memory: usize,
    crashed: usize,
    /// Elapsed times of the runs that completed, for a median. Failures and
    /// timeouts are excluded: a timeout's elapsed is just the budget, and
    /// averaging that in would say more about `--timeout` than the reasoner.
    ok_ms: Vec<u64>,
}

impl ReasonStats {
    fn total(&self) -> usize {
        self.ok
            + self.inconsistent
            + self.timeout
            + self.failed
            + self.declined
            + self.gave_up
            + self.out_of_memory
            + self.crashed
    }

    /// Median rather than mean: reasoning times are heavily skewed by a few
    /// large ontologies, and a mean mostly reports those.
    fn median_ok_ms(&self) -> Option<u64> {
        if self.ok_ms.is_empty() {
            return None;
        }
        let mut v = self.ok_ms.clone();
        v.sort_unstable();
        Some(v[v.len() / 2])
    }
}

fn by_reasoner(records: &[Record]) -> BTreeMap<Reasoner, ReasonStats> {
    let mut out: BTreeMap<Reasoner, ReasonStats> = BTreeMap::new();
    for r in reasonings(records) {
        let e = out.entry(r.reasoner).or_default();
        match r.outcome {
            ReasonOutcome::Ok => {
                e.ok += 1;
                e.ok_ms.push(r.elapsed_ms);
            }
            ReasonOutcome::Inconsistent => e.inconsistent += 1,
            ReasonOutcome::Timeout => e.timeout += 1,
            ReasonOutcome::Failed => e.failed += 1,
            ReasonOutcome::Declined => e.declined += 1,
            ReasonOutcome::GaveUp => e.gave_up += 1,
            ReasonOutcome::OutOfMemory => e.out_of_memory += 1,
            ReasonOutcome::Crashed => e.crashed += 1,
        }
    }
    out
}

/// Per-format-pair rollup: total cases, exact matches, `Outcome::Ok` count.
struct PairStats {
    count: usize,
    exact: usize,
    ok: usize,
}

fn by_format_pair(records: &[Record]) -> BTreeMap<(Format, Format), PairStats> {
    let mut m: BTreeMap<(Format, Format), PairStats> = BTreeMap::new();
    for c in cases(records) {
        let e = m
            .entry((c.source_format, c.target_format))
            .or_insert(PairStats {
                count: 0,
                exact: 0,
                ok: 0,
            });
        e.count += 1;
        if c.exact {
            e.exact += 1;
        }
        if c.outcome == Outcome::Ok {
            e.ok += 1;
        }
    }
    m
}

/// Per-source-format rollup of `Record::Source.is_complete`.
struct SourceStats {
    total: usize,
    incomplete: usize,
}

fn source_completeness(records: &[Record]) -> BTreeMap<Format, SourceStats> {
    let mut m: BTreeMap<Format, SourceStats> = BTreeMap::new();
    for s in sources(records) {
        let e = m.entry(s.source_format).or_insert(SourceStats {
            total: 0,
            incomplete: 0,
        });
        e.total += 1;
        if !s.is_complete {
            e.incomplete += 1;
        }
    }
    m
}

fn rate(n: usize, total: usize) -> f64 {
    if total == 0 {
        0.0
    } else {
        n as f64 / total as f64
    }
}

/// Source reads that did not succeed, each with the `known` entry covering
/// it (if any), ordered by ontology.
fn source_failures<'a>(
    records: &'a [Record],
    known: &'a [KnownFailure],
) -> Vec<(&'a SourceReadReport, Option<&'a KnownFailure>)> {
    let mut v: Vec<_> = sources(records)
        .filter(|s| s.outcome != Outcome::Ok)
        .map(|s| {
            (
                s,
                known_failures::find_source(known, &s.ontology, s.source_format),
            )
        })
        .collect();
    v.sort_by(|a, b| a.0.ontology.cmp(&b.0.ontology));
    v
}

/// Cases with `n_unknown > 0`, worst first (ties broken by ontology name for
/// determinism), capped at `TOP_N`.
fn top_unknown(records: &[Record]) -> Vec<&CaseResult> {
    let mut v: Vec<&CaseResult> = cases(records).filter(|c| n_unknown(c) > 0).collect();
    v.sort_by(|a, b| {
        n_unknown(b)
            .cmp(&n_unknown(a))
            .then(a.ontology.cmp(&b.ontology))
    });
    v.truncate(TOP_N);
    v
}

/// Whether `c` matches an entry in `known` -- see `known_failures`.
fn is_known(c: &CaseResult, known: &[KnownFailure]) -> bool {
    known_failures::find(known, &c.ontology, c.source_format, c.target_format).is_some()
}

/// Cases with `n_investigate() > 0` (i.e. any `Unknown` or `AnnotationLoss`
/// diff -- both are real, reported findings, not benign), excluding any
/// matching `known` (those are reported separately, see `known_cases`),
/// worst first (ties broken by ontology name for determinism), capped at
/// `TOP_N`. Used by `report.md`'s "Cases to Investigate" section.
fn top_investigate<'a>(records: &'a [Record], known: &[KnownFailure]) -> Vec<&'a CaseResult> {
    let mut v: Vec<&CaseResult> = cases(records)
        .filter(|c| n_investigate(c) > 0 && !is_known(c, known))
        .collect();
    v.sort_by(|a, b| {
        n_investigate(b)
            .cmp(&n_investigate(a))
            .then(a.ontology.cmp(&b.ontology))
    });
    v.truncate(TOP_N);
    v
}

/// Cases matching an entry in `known`, worst-outcome-first then by ontology
/// name. Usually these are `Outcome::Skipped` (the normal `run_bytes`
/// behaviour), but a `--run-all` run actually attempts them, so this also
/// surfaces whichever outcome they got -- including `Ok`, meaning the known
/// failure may no longer reproduce and the entry is worth revisiting.
fn known_cases<'a>(records: &'a [Record], known: &[KnownFailure]) -> Vec<&'a CaseResult> {
    let mut v: Vec<&CaseResult> = cases(records).filter(|c| is_known(c, known)).collect();
    v.sort_by(|a, b| {
        a.ontology
            .cmp(&b.ontology)
            .then(fmt(a.source_format).cmp(fmt(b.source_format)))
            .then(fmt(a.target_format).cmp(fmt(b.target_format)))
    });
    v
}

fn summarize(records: &[Record], known: &[KnownFailure]) -> serde_json::Value {
    let mut reason = serde_json::Map::new();
    for (r, st) in by_reasoner(records) {
        reason.insert(
            reasoner_name(r).to_string(),
            serde_json::json!({
                "total": st.total(),
                "ok": st.ok,
                "inconsistent": st.inconsistent,
                "timeout": st.timeout,
                "failed": st.failed,
                "declined": st.declined,
                "gave_up": st.gave_up,
                "out_of_memory": st.out_of_memory,
                "crashed": st.crashed,
                "median_ok_ms": st.median_ok_ms(),
            }),
        );
    }

    let mut by_pair = serde_json::Map::new();
    for ((sf, tf), s) in by_format_pair(records) {
        by_pair.insert(
            format!("{}->{}", fmt(sf), fmt(tf)),
            serde_json::json!({
                "count": s.count,
                "exact": s.exact,
                "ok": s.ok,
                "exact_rate": rate(s.exact, s.count),
                "ok_rate": rate(s.ok, s.count),
            }),
        );
    }

    let mut outcomes = serde_json::Map::new();
    for o in [
        Outcome::Ok,
        Outcome::ReadFail,
        Outcome::WriteFail,
        Outcome::RereadFail,
        Outcome::Panic,
        Outcome::Skipped,
    ] {
        let n = cases(records).filter(|c| c.outcome == o).count();
        outcomes.insert(out(o).to_string(), serde_json::json!(n));
    }

    let mut source_incomplete = serde_json::Map::new();
    for (f, s) in source_completeness(records) {
        source_incomplete.insert(
            fmt(f).to_string(),
            serde_json::json!({
                "total": s.total,
                "incomplete": s.incomplete,
                "incomplete_rate": rate(s.incomplete, s.total),
            }),
        );
    }

    let mut category_totals = serde_json::Map::new();
    for cat in [
        Category::InferredDeclaration,
        Category::NaryReshape,
        Category::AnnotationNormalization,
        Category::AnnotationLoss,
        Category::Normalization,
        Category::BlankNodeRelabel,
        Category::Unknown,
    ] {
        let n: usize = cases(records)
            .map(|c| c.category_counts.get(&cat).copied().unwrap_or(0))
            .sum();
        category_totals.insert(cat_str(cat).to_string(), serde_json::json!(n));
    }

    let top: Vec<serde_json::Value> = top_unknown(records)
        .into_iter()
        .map(|c| {
            serde_json::json!({
                "ontology": c.ontology,
                "source_format": fmt(c.source_format),
                "target_format": fmt(c.target_format),
                "n_unknown": n_unknown(c),
            })
        })
        .collect();

    let known_list: Vec<serde_json::Value> = known_cases(records, known)
        .into_iter()
        .map(|c| {
            let reason = known_failures::find(known, &c.ontology, c.source_format, c.target_format)
                .map(|k| k.reason.as_str())
                .unwrap_or_default();
            serde_json::json!({
                "ontology": c.ontology,
                "source_format": fmt(c.source_format),
                "target_format": fmt(c.target_format),
                "outcome": out(c.outcome),
                "reason": reason,
            })
        })
        .collect();

    let sf = source_failures(records, known);
    let sf_known = sf.iter().filter(|(_, k)| k.is_some()).count();

    serde_json::json!({
        "source_read_failures": {"new": sf.len() - sf_known, "known": sf_known},
        "total_cases": cases(records).count(),
        "by_format_pair": by_pair,
        "outcomes": outcomes,
        "source_incomplete": source_incomplete,
        "category_totals": category_totals,
        "top_unknown": top,
        "by_reasoner": reason,
        "comparisons": by_comparison(records)
            .into_iter()
            .map(|((r, reference), st)| serde_json::json!({
                "reasoner": reasoner_name(r),
                "reference": reasoner_name(reference),
                "compared": st.compared,
                "identical": st.identical,
                "missing_only": st.excused,
                "disagree": st.disagree,
            }))
            .collect::<Vec<_>>(),
        "type_comparisons": by_type_comparison(records)
            .into_iter()
            .map(|((r, reference), st)| serde_json::json!({
                "reasoner": reasoner_name(r),
                "reference": reasoner_name(reference),
                "compared": st.compared,
                "identical": st.identical,
                "missing_only": st.excused,
                "disagree": st.disagree,
            }))
            .collect::<Vec<_>>(),
        "unrealised": unrealised(records).count(),
        "known_failures": known_list,
    })
}

/// The reasoning half of a report: how each reasoner got on, and where two
/// of them disagreed about an ontology.
fn render_reason_md(records: &[Record], s: &mut String) {
    s.push_str("## Reasoning\n\n");
    s.push_str(
        "ELK, HermiT and JFact run from ROBOT's jar, and their times include a JVM \
         startup; the others are built in. Times are only fair compared within one \
         kind.\n\n",
    );
    s.push_str(
        "| Reasoner | Ontologies | OK | Inconsistent or incoherent | Timeout | Failed | Declined \
         | Gave up | Out of memory | Crashed | Median OK |\n",
    );
    s.push_str("|---|---|---|---|---|---|---|---|---|---|---|\n");
    for (r, st) in by_reasoner(records) {
        s.push_str(&format!(
            "| {} | {} | {} | {} | {} | {} | {} | {} | {} | {} | {} |\n",
            reasoner_name(r),
            st.total(),
            st.ok,
            st.inconsistent,
            st.timeout,
            st.failed,
            st.declined,
            st.gave_up,
            st.out_of_memory,
            st.crashed,
            st.median_ok_ms()
                .map(|ms| format!("{ms} ms"))
                .unwrap_or_else(|| "-".to_string()),
        ));
    }
    s.push('\n');

    render_completeness_md(records, s);
    render_comparison_md(records, s);
    render_types_md(records, s);
    render_rewrite_md(records, s);

    // Failures cluster on a few causes (unresolvable imports, files the OWL
    // API won't parse), so the grouped counts say more than a per-ontology
    // list would.
    let mut causes: BTreeMap<(Reasoner, &str), usize> = BTreeMap::new();
    for r in reasonings(records) {
        if let Some(e) = r.error.as_deref() {
            *causes.entry((r.reasoner, e)).or_default() += 1;
        }
    }
    if !causes.is_empty() {
        let mut v: Vec<_> = causes.into_iter().collect();
        v.sort_by_key(|(e, n)| (std::cmp::Reverse(*n), *e));
        v.truncate(TOP_N);
        s.push_str("### Failure Causes\n\n| Count | Reasoner | Message |\n|---|---|---|\n");
        for ((r, e), n) in v {
            s.push_str(&format!(
                "| {n} | {} | {} |\n",
                reasoner_name(r),
                e.replace('|', "\\|")
            ));
        }
        s.push('\n');
    }
}

/// Whether the built-in reasoners answer the same for rewritten ontologies.
fn render_rewrite_md(records: &[Record], s: &mut String) {
    let rewrites: Vec<&RewriteResult> = records
        .iter()
        .filter_map(|r| match r {
            Record::Rewrite(w) => Some(w),
            _ => None,
        })
        .collect();
    let mut counts: BTreeMap<(Reasoner, Format), [usize; 3]> = BTreeMap::new();
    for w in &rewrites {
        counts.entry((w.reasoner, w.format)).or_default()[match w.same {
            Some(true) => 0,
            Some(false) => 1,
            None => 2,
        }] += 1;
    }
    if counts.is_empty() {
        return;
    }
    s.push_str(
        "### Rewritten\n\nThe answers for each ontology as horned-owl writes it in another \
         format.\n\n| Reasoner | Format | Same | Differ | Timed out |\n\
         |---|---|---|---|---|\n",
    );
    for ((r, format), [same, differ, timeout]) in counts {
        s.push_str(&format!(
            "| {} | {} | {same} | {differ} | {timeout} |\n",
            reasoner_name(r),
            fmt(format)
        ));
    }
    s.push('\n');
    if rewrites.iter().all(|w| w.same != Some(false)) {
        return;
    }
    s.push_str("| Ontology | Reasoner | Format | Difference |\n|---|---|---|---|\n");
    for w in rewrites.iter().filter(|w| w.same == Some(false)) {
        let detail = w.detail.as_deref().unwrap_or_default();
        s.push_str(&format!(
            "| {} | {} | {} | {} |\n",
            w.ontology,
            reasoner_name(w.reasoner),
            fmt(w.format),
            detail.replace('\n', " ").replace('|', "\\|")
        ));
    }
    s.push('\n');
}

fn completenesses(records: &[Record]) -> impl Iterator<Item = &CompletenessResult> {
    records.iter().filter_map(|r| match r {
        Record::Completeness(c) => Some(c),
        _ => None,
    })
}

/// A reason without the count of axioms it ends with, so that the same reason
/// from different ontologies is one.
fn reason_kind(reason: &str) -> &str {
    match reason.rsplit_once(" x") {
        Some((kind, n)) if n.parse::<usize>().is_ok() => kind,
        _ => reason,
    }
}

/// What the built-in reasoners said of their own answers.
fn render_completeness_md(records: &[Record], s: &mut String) {
    let mut counts: BTreeMap<(Reasoner, &str), [usize; 3]> = BTreeMap::new();
    let mut reasons: BTreeMap<(Reasoner, &str), BTreeSet<&str>> = BTreeMap::new();
    for c in completenesses(records) {
        let n = counts.entry((c.reasoner, &c.version)).or_default();
        n[match c.completeness {
            Completeness::Complete => 0,
            Completeness::Incomplete => 1,
            Completeness::Unknown => 2,
        }] += 1;
        for reason in &c.reasons {
            reasons
                .entry((c.reasoner, reason_kind(reason)))
                .or_default()
                .insert(&c.ontology);
        }
    }
    if counts.is_empty() {
        return;
    }
    s.push_str(
        "### Completeness\n\nWhat each built-in reasoner says of its answers.\n\n\
         | Reasoner | Version | Complete | Incomplete | Unknown |\n|---|---|---|---|---|\n",
    );
    for ((r, version), [complete, incomplete, unknown]) in counts {
        s.push_str(&format!(
            "| {} | {version} | {complete} | {incomplete} | {unknown} |\n",
            reasoner_name(r)
        ));
    }
    s.push('\n');
    if reasons.is_empty() {
        return;
    }
    let mut v: Vec<_> = reasons.into_iter().collect();
    v.sort_by_key(|(key, ontologies)| (std::cmp::Reverse(ontologies.len()), *key));
    v.truncate(TOP_N);
    s.push_str("| Ontologies | Reasoner | Left out or abandoned |\n|---|---|---|\n");
    for ((r, reason), ontologies) in v {
        s.push_str(&format!(
            "| {} | {} | {} |\n",
            ontologies.len(),
            reasoner_name(r),
            reason.replace('|', "\\|")
        ));
    }
    s.push('\n');
}

/// The profile half of a report: how many ontologies fall in each OWL 2
/// profile, and whether ROBOT agreed when it was asked.
fn render_profile_md(records: &[Record], s: &mut String) {
    s.push_str("## OWL 2 Profiles\n\n");
    s.push_str("| Profile | Checked | Conformant | Conformant % |\n|---|---|---|---|\n");
    for p in [Profile::El, Profile::Ql, Profile::Rl, Profile::Dl] {
        let (checked, conformant) =
            profile_checks(records).fold((0, 0), |(c, k), pc| match pc.horned.get(&p) {
                Some(v) => (c + 1, k + usize::from(v.conformant)),
                None => (c, k),
            });
        s.push_str(&format!(
            "| {} | {checked} | {conformant} | {:.1}% |\n",
            profile_name(p),
            rate(conformant, checked) * 100.0,
        ));
    }
    s.push('\n');

    // Only meaningful when the run was given --robot-ground-truth; without
    // it every `agreement` map is empty and this section is skipped.
    let mut agree: BTreeMap<Profile, (usize, usize)> = BTreeMap::new();
    for pc in profile_checks(records) {
        for (p, ok) in &pc.agreement {
            let e = agree.entry(*p).or_default();
            e.0 += 1;
            e.1 += usize::from(*ok);
        }
    }
    if !agree.is_empty() {
        s.push_str("### Agreement with ROBOT\n\n");
        s.push_str(
            "ROBOT wraps the OWL API's own profile checker, so it is independent \
             ground truth rather than a second opinion from the same lineage. A \
             disagreement is a horned-profile bug until shown otherwise.\n\n",
        );
        s.push_str("| Profile | Compared | Agreed | Agreed % |\n|---|---|---|---|\n");
        for (p, (n, ok)) in agree {
            s.push_str(&format!(
                "| {} | {n} | {ok} | {:.1}% |\n",
                profile_name(p),
                rate(ok, n) * 100.0,
            ));
        }
        s.push('\n');
    }
}

fn reasoner_name(r: Reasoner) -> &'static str {
    match r {
        Reasoner::Elk => "ELK",
        Reasoner::HermiT => "HermiT",
        Reasoner::JFact => "JFact",
        Reasoner::PelletRs => "pellet-rs",
        Reasoner::Rustdl => "rustdl",
        Reasoner::WhelkRs => "whelk-rs",
        Reasoner::Structural => "structural",
    }
}

fn profile_name(p: Profile) -> &'static str {
    match p {
        Profile::El => "EL",
        Profile::Ql => "QL",
        Profile::Rl => "RL",
        Profile::Dl => "DL",
    }
}

/// The in-memory target (`X_nom`) each streaming target is held to.
fn stream_baseline(f: Format) -> Option<Format> {
    match f {
        Format::OfnStreamRead | Format::OfnNomStream => Some(Format::OfnNom),
        Format::OmnStreamRead | Format::OmnNomStream => Some(Format::OmnNom),
        Format::OboStreamRead | Format::OboNomStream => Some(Format::OboNom),
        _ => None,
    }
}

/// How a case came out, for comparing a streaming run with its in-memory one.
fn result_key(c: &CaseResult) -> (Outcome, bool, BTreeMap<Category, usize>) {
    (c.outcome, c.exact, c.category_counts.clone())
}

/// Cases where a streaming target gives a different result from the
/// in-memory read of the same ontology. Nothing that works in memory should
/// fail or differ when streamed, so each is either listed in
/// `known_failures.json` for that streaming target (with the reason it
/// cannot stream) or reported as new.
fn stream_divergences<'a>(
    records: &'a [Record],
    known: &'a [KnownFailure],
) -> Vec<(&'a CaseResult, &'a CaseResult, Option<&'a KnownFailure>)> {
    let base: BTreeMap<_, _> = cases(records)
        .map(|c| ((c.ontology.as_str(), c.source_format, c.target_format), c))
        .collect();
    cases(records)
        .filter_map(|c| {
            let b = base.get(&(
                c.ontology.as_str(),
                c.source_format,
                stream_baseline(c.target_format)?,
            ))?;
            // A skipped case was not run, so says nothing.
            if c.outcome == Outcome::Skipped || b.outcome == Outcome::Skipped {
                return None;
            }
            (result_key(c) != result_key(b)).then(|| {
                let k = known_failures::find(known, &c.ontology, c.source_format, c.target_format);
                (c, *b, k)
            })
        })
        .collect()
}

fn render_stream_divergences(records: &[Record], known: &[KnownFailure], s: &mut String) {
    let all = stream_divergences(records, known);
    let new: Vec<_> = all.iter().filter(|(_, _, k)| k.is_none()).collect();
    s.push_str("## Streaming divergences\n\n");
    s.push_str(&format!(
        "Cases where a streaming target differs from the in-memory nom read (`X_nom`): {} ({} new, {} known).\n\n",
        all.len(),
        new.len(),
        all.len() - new.len()
    ));
    if !new.is_empty() {
        s.push_str(
            "| Ontology | Source | Target | Streamed | In memory |\n|---|---|---|---|---|\n",
        );
        for (c, b, _) in new.iter().take(100) {
            s.push_str(&format!(
                "| {} | {} | {} | {} | {} |\n",
                c.ontology,
                fmt(c.source_format),
                fmt(c.target_format),
                out(c.outcome),
                out(b.outcome)
            ));
        }
        if new.len() > 100 {
            s.push_str(&format!("\n{} more not shown.\n", new.len() - 100));
        }
        s.push('\n');
    }
}

fn render_md(records: &[Record], known: &[KnownFailure]) -> String {
    let mut s = String::new();
    // One report type per sweep -- name it for what the records actually
    // are, rather than calling a reasoning run a "Round-Trip Report".
    let has_reason = reasonings(records).next().is_some();
    let has_profile = profile_checks(records).next().is_some();
    let has_w3c = w3c_results(records).next().is_some();
    // A round-trip run in which every source failed to read has sources only.
    let has_cases = cases(records).next().is_some()
        || (!has_reason && !has_profile && sources(records).next().is_some());
    s.push_str(match (has_cases, has_reason, has_profile) {
        _ if has_w3c => "# W3C Test Report\n\n",
        (false, true, false) => "# Reasoning Report\n\n",
        (false, false, true) => "# Profile Report\n\n",
        _ => "# Corpus Report\n\n",
    });

    if let Some(h) = header(records) {
        s.push_str(&format!(
            "horned-owl rev: `{}` | corpus: `{}` | started: {}\n\n",
            h.horned_owl_rev, h.corpus, h.started
        ));
    }

    if has_reason {
        render_reason_md(records, &mut s);
    }
    if has_profile {
        render_profile_md(records, &mut s);
    }
    if has_w3c {
        render_w3c_md(records, &mut s);
    }
    // Everything below is round-trip specific; on a reason- or profile-only
    // run it would be a page of zeroes and empty tables.
    if !has_cases {
        return s;
    }

    let total = cases(records).count();
    s.push_str(&format!("Total cases: {total}\n\n"));

    // The OFN, OMN and OBO targets come in four kinds. Only the nom readers
    // can stream a read, so the pest "streaming" kind streams the write only.
    if cases(records).any(|c| is_stream_target(c.target_format)) {
        s.push_str(
            "Targets by reader and mode (`X` is `ofn`, `omn` or `obo`):\n\n\
             | Target | Write | Read |\n|---|---|---|\n\
             | `X` | in memory | pest, in memory |\n\
             | `X_nom` | in memory | nom, in memory (`read`, prescans) |\n\
             | `X_stream_write` | streaming (`write_stream`) | pest, in memory (pest has no streaming read) |\n\
             | `X_nom_stream` | streaming (`write_stream`) | nom, streaming (`Reader`, no prescan) |\n\
             | `X_stream_read` | in memory | nom, streaming (`Reader`, no prescan) |\n\n",
        );
        render_stream_divergences(records, known, &mut s);
    }

    s.push_str("## Exact-Match Rates by Format Pair\n\n");
    s.push_str("| Source | Target | Cases | Exact | Exact % | OK | OK % |\n");
    s.push_str("|---|---|---|---|---|---|---|\n");
    for ((sf, tf), st) in by_format_pair(records) {
        s.push_str(&format!(
            "| {} | {} | {} | {} | {:.1}% | {} | {:.1}% |\n",
            fmt(sf),
            fmt(tf),
            st.count,
            st.exact,
            rate(st.exact, st.count) * 100.0,
            st.ok,
            rate(st.ok, st.count) * 100.0,
        ));
    }
    s.push('\n');

    s.push_str("## Outcome Breakdown\n\n");
    s.push_str("| Outcome | Count |\n|---|---|\n");
    for o in [
        Outcome::Ok,
        Outcome::ReadFail,
        Outcome::WriteFail,
        Outcome::RereadFail,
        Outcome::Panic,
        Outcome::Skipped,
    ] {
        let n = cases(records).filter(|c| c.outcome == o).count();
        s.push_str(&format!("| {} | {n} |\n", out(o)));
    }
    s.push('\n');

    s.push_str("## Source Completeness by Format\n\n");
    s.push_str("| Source Format | Total | Incomplete | Incomplete % |\n|---|---|---|---|\n");
    for (f, st) in source_completeness(records) {
        s.push_str(&format!(
            "| {} | {} | {} | {:.1}% |\n",
            fmt(f),
            st.total,
            st.incomplete,
            rate(st.incomplete, st.total) * 100.0,
        ));
    }
    s.push('\n');

    s.push_str(
        "> **Note:** `BlankNodeRelabel` is a mixed bucket -- it covers both harmless \
         blank-node canonicalization artifacts (residual ordering differences the \
         canonicalizer couldn't fully resolve) *and* possible real blank-node defects. \
         It is reported as benign by default, but is worth manual spot-checking rather \
         than assuming every case in it is harmless.\n\n",
    );

    s.push_str("## Source Read Failures\n\n");
    let sf = source_failures(records, known);
    if sf.is_empty() {
        s.push_str("None. \n\n");
    } else {
        s.push_str("| Ontology | Source | Outcome | Status | Detail |\n|---|---|---|---|---|\n");
        for (r, k) in &sf {
            let (status, detail) = match k {
                Some(k) => ("known", k.reason.as_str()),
                None => ("new", r.error.as_deref().unwrap_or_default()),
            };
            s.push_str(&format!(
                "| {} | {} | {} | {} | {} |\n",
                r.ontology,
                fmt(r.source_format),
                out(r.outcome),
                status,
                detail.replace('|', "\\|"),
            ));
        }
        s.push('\n');
    }

    s.push_str("## Known Failures\n\n");
    s.push_str(
        "Cases matching an entry in `known_failures.json` -- understood, tracked \
         elsewhere, and excluded from \"Cases to Investigate\" below. Normally \
         `Skipped` (the default `roundtrip` behaviour); a `--run-all` run instead \
         shows whichever outcome they actually got, including `ok` if the failure \
         no longer reproduces and the entry is worth revisiting.\n\n",
    );
    let kc = known_cases(records, known);
    if kc.is_empty() {
        s.push_str("None. \n\n");
    } else {
        s.push_str("| Ontology | Pair | Outcome | Reason |\n|---|---|---|---|\n");
        for c in &kc {
            let reason = known_failures::find(known, &c.ontology, c.source_format, c.target_format)
                .map(|k| k.reason.as_str())
                .unwrap_or_default();
            s.push_str(&format!(
                "| {} | {} -> {} | {} | {} |\n",
                c.ontology,
                fmt(c.source_format),
                fmt(c.target_format),
                out(c.outcome),
                reason.replace('|', "\\|"),
            ));
        }
        s.push('\n');
    }

    s.push_str("## Cases to Investigate (Unknown + AnnotationLoss)\n\n");
    s.push_str(
        "Both `Unknown` and `AnnotationLoss` diffs are real, reported findings -- \
         unlike the benign buckets (`InferredDeclaration`, `NaryReshape`, \
         `AnnotationNormalization`, `Normalization`, `BlankNodeRelabel`), they are not explained away \
         by canonicalization or reshaping and warrant manual inspection.\n\n",
    );
    let tu = top_investigate(records, known);
    if tu.is_empty() {
        s.push_str("None. \n\n");
    } else {
        for (i, c) in tu.iter().enumerate() {
            s.push_str(&format!(
                "{}. **{}** ({} -> {}): n_unknown={}, n_annotation_loss={}\n",
                i + 1,
                c.ontology,
                fmt(c.source_format),
                fmt(c.target_format),
                n_unknown(c),
                n_annotation_loss(c),
            ));
            for d in c
                .diffs
                .iter()
                .filter(|d| {
                    d.category == Category::Unknown || d.category == Category::AnnotationLoss
                })
                .take(2)
            {
                s.push_str(&format!(
                    "   - `{:?} {:?} {}`\n",
                    d.side, d.category, d.debug
                ));
            }
        }
        s.push('\n');
    }

    s.push_str("## Slowest Ontologies (write_us + reread_us)\n\n");
    s.push_str("| Ontology | Pair | Write us | Reread us | Total us |\n|---|---|---|---|---|\n");
    let mut timed: Vec<&CaseResult> = cases(records)
        .filter(|c| c.write_us.is_some() || c.reread_us.is_some())
        .collect();
    timed.sort_by_key(|c| std::cmp::Reverse(c.write_us.unwrap_or(0) + c.reread_us.unwrap_or(0)));
    for c in timed.into_iter().take(TOP_N) {
        let total_us = c.write_us.unwrap_or(0) + c.reread_us.unwrap_or(0);
        s.push_str(&format!(
            "| {} | {} -> {} | {} | {} | {} |\n",
            c.ontology,
            fmt(c.source_format),
            fmt(c.target_format),
            opt(c.write_us),
            opt(c.reread_us),
            total_us,
        ));
    }

    s
}

#[cfg(test)]
mod tests {
    use super::*;

    fn reason_rec(ont: &str, r: Reasoner, o: ReasonOutcome, ms: u64) -> Record {
        Record::Reason(ReasonResult {
            ontology: ont.into(),
            reasoner: r,
            outcome: o,
            elapsed_ms: ms,
            error: None,
        })
    }

    fn case_rec(ont: &str, target: Format, outcome: Outcome) -> Record {
        Record::Case(CaseResult {
            ontology: ont.into(),
            source_format: Format::RdfXml,
            target_format: target,
            outcome,
            error: None,
            exact: outcome == Outcome::Ok,
            diffs: vec![],
            side_counts: None,
            category_counts: BTreeMap::new(),
            write_us: None,
            reread_us: None,
        })
    }

    #[test]
    fn streaming_failure_that_works_in_memory_is_a_divergence() {
        let recs = vec![
            case_rec("a", Format::OboNom, Outcome::Ok),
            case_rec("a", Format::OboStreamRead, Outcome::RereadFail),
            case_rec("b", Format::OboNom, Outcome::Ok),
            case_rec("b", Format::OboStreamRead, Outcome::Ok),
            case_rec("c", Format::OboNom, Outcome::RereadFail),
            case_rec("c", Format::OboStreamRead, Outcome::RereadFail),
        ];
        let known = vec![];
        let d = stream_divergences(&recs, &known);
        assert_eq!(d.len(), 1);
        assert_eq!(d[0].0.ontology, "a");
        assert!(d[0].2.is_none());

        let known = vec![KnownFailure {
            ontology: "a".into(),
            source_format: None,
            target_format: Some(Format::OboStreamRead),
            reason: "header line after the first stanza".into(),
        }];
        assert!(stream_divergences(&recs, &known)[0].2.is_some());
    }

    #[test]
    fn reasoning_run_gets_a_reasoning_report_not_an_empty_round_trip_one() {
        // A reason-only run has no cases at all; the round-trip sections
        // would be a page of zeroes, so they are skipped entirely.
        let recs = vec![
            reason_rec("a", Reasoner::Elk, ReasonOutcome::Ok, 100),
            reason_rec("b", Reasoner::Elk, ReasonOutcome::Timeout, 300),
        ];
        let md = render_md(&recs, &[]);
        assert!(md.starts_with("# Reasoning Report"), "{md}");
        assert!(md.contains("| ELK | 2 | 1 | 0 | 1 | 0 |"), "{md}");
        assert!(!md.contains("Exact-Match Rates"), "{md}");
        assert!(!md.contains("Total cases"), "{md}");
    }

    #[test]
    fn median_ignores_timeouts_and_failures() {
        // A timeout's elapsed is just the budget, so counting it would
        // describe --timeout rather than the reasoner.
        let recs = vec![
            reason_rec("a", Reasoner::HermiT, ReasonOutcome::Ok, 10),
            reason_rec("b", Reasoner::HermiT, ReasonOutcome::Ok, 20),
            reason_rec("c", Reasoner::HermiT, ReasonOutcome::Ok, 30),
            reason_rec("d", Reasoner::HermiT, ReasonOutcome::Timeout, 300_000),
        ];
        let st = &by_reasoner(&recs)[&Reasoner::HermiT];
        assert_eq!(st.median_ok_ms(), Some(20));
        assert_eq!(st.total(), 4);
    }

    #[test]
    fn profile_run_gets_a_profile_report() {
        use std::collections::BTreeMap;
        let mut horned = BTreeMap::new();
        horned.insert(
            Profile::El,
            ProfileVerdict {
                conformant: true,
                violation_count: 0,
            },
        );
        horned.insert(
            Profile::Dl,
            ProfileVerdict {
                conformant: false,
                violation_count: 3,
            },
        );
        let recs = vec![Record::Profile(ProfileCheckResult {
            ontology: "o".into(),
            horned,
            robot: None,
            agreement: BTreeMap::new(),
        })];
        let md = render_md(&recs, &[]);
        assert!(md.starts_with("# Profile Report"), "{md}");
        assert!(md.contains("| EL | 1 | 1 | 100.0% |"), "{md}");
        assert!(md.contains("| DL | 1 | 0 | 0.0% |"), "{md}");
        // No --robot-ground-truth, so nothing to compare against.
        assert!(!md.contains("Agreement with ROBOT"), "{md}");
    }

    fn src_rec(o: &str, outcome: Outcome) -> Record {
        Record::Source(SourceReadReport {
            ontology: o.into(),
            source_format: Format::OwlXml,
            outcome,
            is_complete: false,
            incomplete: None,
            error: Some("Broken literal".into()),
            read_us: None,
        })
    }

    #[test]
    fn source_read_failure_is_known_only_when_an_entry_matches() {
        let known = vec![KnownFailure {
            ontology: "KNOWN".into(),
            source_format: Some(Format::OwlXml),
            target_format: None,
            reason: "bad source".into(),
        }];
        let recs = vec![
            src_rec("KNOWN", Outcome::ReadFail),
            src_rec("OTHER", Outcome::ReadFail),
            src_rec("FINE", Outcome::Ok),
        ];
        let f = source_failures(&recs, &known);
        assert_eq!(f.len(), 2);
        assert_eq!(f[0].0.ontology, "KNOWN");
        assert!(f[0].1.is_some());
        assert!(f[1].1.is_none());
        let j = summarize(&recs, &known);
        assert_eq!(j["source_read_failures"]["new"], 1);
        assert_eq!(j["source_read_failures"]["known"], 1);
        let md = render_md(&recs, &known);
        assert!(
            md.contains("| KNOWN | owl_xml | read_fail | known | bad source |"),
            "{md}"
        );
    }

    #[test]
    fn writes_three_artifacts() {
        let recs = vec![Record::Case(CaseResult {
            ontology: "o".into(),
            source_format: Format::Ofn,
            target_format: Format::Omn,
            outcome: Outcome::Ok,
            error: None,
            exact: false,
            diffs: vec![],
            side_counts: None,
            category_counts: Default::default(),
            write_us: Some(1),
            reread_us: Some(2),
        })];
        let tmp = tempfile::tempdir().unwrap();
        let dir = tmp.path().to_path_buf();
        report(&recs, &dir, &[]).unwrap();
        assert!(dir.join("cases.csv").exists());
        assert!(dir.join("summary.json").exists());
        assert!(dir.join("report.md").exists());
        let csv = std::fs::read_to_string(dir.join("cases.csv")).unwrap();
        assert!(csv.contains("ontology,source_format,target_format"));
    }

    #[test]
    fn unknown_diff_increments_n_unknown_column_and_counts() {
        let recs = vec![Record::Case(CaseResult {
            ontology: "unk-onto".into(),
            source_format: Format::RdfXml,
            target_format: Format::Ofn,
            outcome: Outcome::Ok,
            error: None,
            exact: false,
            diffs: vec![DiffItem {
                side: Side::RoundTrip,
                component_kind: "SubClassOf".into(),
                category: Category::Unknown,
                debug: "SubClassOf(...)".into(),
            }],
            side_counts: None,
            category_counts: [(Category::Unknown, 1)].into_iter().collect(),
            write_us: Some(5),
            reread_us: Some(7),
        })];
        let tmp = tempfile::tempdir().unwrap();
        let dir = tmp.path().to_path_buf();
        report(&recs, &dir, &[]).unwrap();

        let csv = std::fs::read_to_string(dir.join("cases.csv")).unwrap();
        let header = csv.lines().next().unwrap();
        assert_eq!(
            header,
            "ontology,source_format,target_format,outcome,source_complete,exact,\
n_lost,n_gained,benign_inferred_decl,benign_nary,benign_annotation,\
annotation_loss,benign_blanknode,n_unknown,write_us,reread_us,benign_normalised"
        );
        let data_line = csv.lines().nth(1).unwrap();
        let cols: Vec<&str> = data_line.split(',').collect();
        assert_eq!(cols[0], "unk-onto");
        assert_eq!(cols[1], "rdf_xml");
        assert_eq!(cols[2], "ofn");
        assert_eq!(cols[6], "0"); // n_lost
        assert_eq!(cols[7], "1"); // n_gained
        assert_eq!(cols[11], "0"); // annotation_loss
        assert_eq!(cols[13], "1"); // n_unknown

        let summary: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(dir.join("summary.json")).unwrap())
                .unwrap();
        assert_eq!(summary["category_totals"]["unknown"], 1);
        assert_eq!(summary["top_unknown"][0]["ontology"], "unk-onto");

        let md = std::fs::read_to_string(dir.join("report.md")).unwrap();
        assert!(md.contains("unk-onto"));
    }

    #[test]
    fn comparisons_are_reported() {
        let comparison = |ont: &str, incomplete, missing, extra| {
            Record::Comparison(Comparison {
                ontology: ont.into(),
                reasoner: Reasoner::Elk,
                reference: Reasoner::HermiT,
                consistent: true,
                reference_consistent: true,
                incomplete,
                unsatisfiable: Difference::default(),
                subsumptions: Difference {
                    missing,
                    extra,
                    sample: vec!["+A < B".into()],
                },
            })
        };
        let mut recs: Vec<Record> = ["same", "excused", "wrong", "alone"]
            .iter()
            .map(|o| reason_rec(o, Reasoner::HermiT, ReasonOutcome::Ok, 1))
            .collect();
        recs.push(comparison("same", false, 0, 0));
        recs.push(comparison("excused", true, 2, 0));
        recs.push(comparison("wrong", false, 0, 1));

        let md = render_md(&recs, &[]);
        assert!(md.contains("| ELK | HermiT | 3 | 1 | 1 | 1 |"), "{md}");
        assert!(md.contains("Compared 3 of 4 ontologies"), "{md}");
        assert!(
            md.contains("| wrong | ELK | same | 0/0 | 0/1 | +A < B |"),
            "{md}"
        );
        assert!(!md.contains("| excused |"), "{md}");
    }

    #[test]
    fn completeness_of_built_in_answers_is_reported() {
        let answer = |ont: &str, completeness, reasons: &[&str]| {
            Record::Completeness(CompletenessResult {
                ontology: ont.into(),
                reasoner: Reasoner::Rustdl,
                version: "1".into(),
                completeness,
                reasons: reasons.iter().map(|r| r.to_string()).collect(),
            })
        };
        let recs = vec![
            reason_rec("a", Reasoner::Rustdl, ReasonOutcome::Ok, 1),
            reason_rec("b", Reasoner::Rustdl, ReasonOutcome::OutOfMemory, 1),
            answer("a", Completeness::Incomplete, &["left out: Rule x1"]),
            answer("c", Completeness::Incomplete, &["left out: Rule x7"]),
            answer("d", Completeness::Unknown, &[]),
        ];
        let md = render_md(&recs, &[]);
        assert!(
            md.contains("| rustdl | 2 | 1 | 0 | 0 | 0 | 0 | 0 | 1 | 0 |"),
            "{md}"
        );
        assert!(md.contains("| rustdl | 1 | 0 | 2 | 1 |"), "{md}");
        assert!(md.contains("| 2 | rustdl | left out: Rule |"), "{md}");
    }
}
