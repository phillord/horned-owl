//! Times horned-structural, and measures its memory, on one ontology.
//!
//! The memory is that of the heap, counted by the allocator, so that what
//! reading the ontology used and freed does not hide what the reasoner uses.
//! The peak resident size of the whole process is given too.

use std::alloc::{GlobalAlloc, Layout, System};
use std::collections::BTreeSet;
use std::hint::black_box;
use std::sync::atomic::{AtomicUsize, Ordering::Relaxed};
use std::time::{Duration, Instant};

use anyhow::{Context, Result};
use horned_owl::model::{IRI, RcStr};
use horned_structural::{Structural, Taxonomy};
use structural_gold::{direct_count, load, read_source};

/// The number of classes asked about by each kind of query.
const QUERIES: usize = 1000;

/// The system allocator, keeping count of the bytes in use.
struct Counting;

static LIVE: AtomicUsize = AtomicUsize::new(0);
static PEAK: AtomicUsize = AtomicUsize::new(0);

fn grown(by: usize) {
    let live = LIVE.fetch_add(by, Relaxed) + by;
    PEAK.fetch_max(live, Relaxed);
}

// SAFETY: every request is passed on to `System` unchanged.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        grown(layout.size());
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        LIVE.fetch_sub(layout.size(), Relaxed);
        unsafe { System.dealloc(ptr, layout) }
    }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

fn megabytes(bytes: usize) -> f64 {
    bytes as f64 / (1 << 20) as f64
}

fn milliseconds(time: Duration) -> f64 {
    time.as_secs_f64() * 1000.0
}

fn timed<T>(work: impl FnOnce() -> T) -> (T, Duration) {
    let start = Instant::now();
    let result = work();
    (result, start.elapsed())
}

/// The peak resident size of this process, as Linux gives it.
fn peak_resident() -> Option<String> {
    let status = std::fs::read_to_string("/proc/self/status").ok()?;
    let line = status.lines().find_map(|l| l.strip_prefix("VmHWM:"))?;
    Some(line.trim().to_owned())
}

/// Time `query` on each of `classes`, and print the total and the slowest.
fn queries<T>(name: &str, classes: &[&IRI<RcStr>], query: impl Fn(&IRI<RcStr>) -> T) {
    let (mut total, mut slowest) = (Duration::ZERO, Duration::ZERO);
    for &class in classes {
        let (answer, time) = timed(|| query(class));
        black_box(answer);
        total += time;
        slowest = slowest.max(time);
    }
    println!(
        "{QUERIES} {name}: {:.1} ms, slowest {:.3} ms",
        milliseconds(total),
        milliseconds(slowest)
    );
}

fn run(path: &str) -> Result<()> {
    let bytes = load(path.as_ref()).with_context(|| format!("reading {path}"))?;
    let (ontology, read) = timed(|| read_source(&bytes));
    let ontology = ontology?;
    drop(bytes);
    let axioms = ontology.iter().count();
    println!("read: {axioms} components in {:.0} ms", milliseconds(read));

    let before = LIVE.load(Relaxed);
    PEAK.store(before, Relaxed);
    let (reasoner, build) = timed(|| Structural::from_ontology(&ontology));
    let kept = LIVE.load(Relaxed) - before;
    let (pairs, direct) = timed(|| direct_count(&reasoner));
    let extra = PEAK.load(Relaxed) - before;

    let taxonomy: &Taxonomy<RcStr> = reasoner.classes();
    let all: Vec<IRI<RcStr>> = BTreeSet::from_iter(taxonomy.nodes().flatten())
        .into_iter()
        .collect();
    println!(
        "classes: {}, told pairs: {}, direct pairs and roots of all taxonomies: {pairs}",
        all.len(),
        taxonomy.told_pairs().count()
    );
    println!("build: {:.1} ms", milliseconds(build));
    println!("direct: {:.1} ms", milliseconds(direct));
    println!(
        "memory: {:.1} MB kept, {:.1} MB at the peak of build and direct",
        megabytes(kept),
        megabytes(extra)
    );

    // Spread over the sorted classes, repeating them if there are few.
    let sample: Vec<&IRI<RcStr>> = (0..QUERIES)
        .map(|i| &all[i * all.len() / QUERIES])
        .collect();
    queries("supers", &sample, |c| taxonomy.supers(c));
    queries("subs", &sample, |c| taxonomy.subs(c));
    queries("direct_supers", &sample, |c| taxonomy.direct_supers(c));
    queries("direct_subs", &sample, |c| taxonomy.direct_subs(c));
    let other = sample[0];
    queries("is_below", &sample, |c| taxonomy.is_below(c, other));

    if let Some(peak) = peak_resident() {
        println!("peak resident size of the process: {peak}");
    }
    Ok(())
}

fn main() -> Result<()> {
    let args: Vec<String> = std::env::args().skip(1).collect();
    match args.as_slice() {
        [path] => run(path),
        _ => anyhow::bail!("usage: structural-time ONTOLOGY[.gz]"),
    }
}
