//! The comparison with py-horned-owl, in which every difference is either
//! explained by a switch of [`Compat`] or is a failure.
//!
//! Two things must hold. With every switch on, the answers are those of
//! py-horned-owl; with every switch off, those of horned-structural. The
//! differences between the two are then all the work of the switches, and a
//! switch is charged with what changes when it alone is turned off.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;

use anyhow::{Context, Result, bail};
use horned_owl::model::{Build, RcStr};
use horned_owl::ontology::set::SetOntology;
use horned_structural::compat::{Compat, PyClasses};
use serde::{Deserialize, Serialize};

use crate::{Dump, parse_skew, read_ofn, strings};

/// The switches of a comma separated list of their names, or of `all`.
pub fn compat_of(list: &str) -> Result<Compat> {
    if list == "all" {
        return Ok(Compat::all());
    }
    let mut compat = Compat::default();
    for name in list.split(',') {
        *compat
            .switch(name)
            .with_context(|| format!("no switch {name}"))? = true;
    }
    Ok(compat)
}

impl Dump {
    /// The answers about the OFN document `ofn` with the switches of `compat`.
    pub fn compat(ofn: &[u8], compat: Compat) -> Result<Self> {
        let ontology = read_ofn(ofn)?;
        Ok(Dump::asking(&ontology, ofn, None)?.with_switches(&ontology, compat))
    }

    /// The questions of this dump of `ontology`, answered with the switches of
    /// `compat`.
    fn with_switches(&self, ontology: &SetOntology<RcStr>, compat: Compat) -> Self {
        let mut dump = self.clone();
        let classes = PyClasses::new(ontology, compat);
        let build = Build::new_rc();
        for answer in &mut dump.answers {
            let class = build.iri(answer.class.as_str());
            answer.subclasses = strings(classes.subs(&class));
            answer.superclasses = strings(classes.supers(&class));
        }
        dump.roots = strings(classes.roots());
        dump
    }

    /// Everything the dump says, one statement to an item.
    fn statements(&self) -> BTreeSet<String> {
        let mut statements = BTreeSet::new();
        for answer in &self.answers {
            let class = &answer.class;
            statements.insert(format!("{class} is asked about"));
            for sub in &answer.subclasses {
                statements.insert(format!("{class} has subclass {sub}"));
            }
            for sup in &answer.superclasses {
                statements.insert(format!("{class} has superclass {sup}"));
            }
        }
        statements.extend(self.roots.iter().map(|root| format!("{root} is a root")));
        statements
    }
}

/// The statements which one of two dumps makes and the other does not.
fn difference(a: &Dump, b: &Dump) -> BTreeSet<String> {
    &a.statements() ^ &b.statements()
}

/// The statements only `a` or only `b` makes, each saying whose it is.
fn mismatches(a: &Dump, a_name: &str, b: &Dump, b_name: &str) -> Vec<String> {
    let (ours, theirs) = (a.statements(), b.statements());
    let only = |from: &BTreeSet<String>, other: &BTreeSet<String>, name| {
        from.difference(other)
            .map(|statement| format!("only {name}: {statement}"))
            .collect::<Vec<_>>()
    };
    let mut all = only(&ours, &theirs, a_name);
    all.extend(only(&theirs, &ours, b_name));
    all
}

/// `known_differences.toml`: how horned-structural differs from py-horned-owl
/// where each switch is off.
pub fn known_differences(toml: &str) -> Result<BTreeMap<String, String>> {
    let known: BTreeMap<String, String> = toml::from_str(toml)?;
    let listed: BTreeSet<&str> = known.keys().map(String::as_str).collect();
    let switches = BTreeSet::from(Compat::SWITCHES);
    if listed != switches {
        bail!("the known differences are for {listed:?}, but the switches are {switches:?}");
    }
    Ok(known)
}

/// How the two reasoners compare on one ontology.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct Comparison {
    /// The name of the ontology.
    pub ontology: String,
    /// How the two readers disagree. If they do, nothing else is compared.
    pub skew: Vec<String>,
    /// Where the answers with every switch on are not py-horned-owl's.
    pub compat_mismatches: Vec<String>,
    /// Where the answers with every switch off are not horned-structural's.
    pub default_mismatches: Vec<String>,
    /// The number of statements on which horned-structural and py-horned-owl
    /// differ.
    pub differences: usize,
    /// For each switch, the number of statements which change when it alone is
    /// turned off.
    pub by_switch: BTreeMap<String, usize>,
    /// Of the `differences`, those which no switch changes on its own.
    pub combined: usize,
}

impl Comparison {
    /// Compare on the OFN document `ofn`, of which `theirs` is the dump by
    /// py-horned-owl.
    pub fn new(ontology: &str, ofn: &[u8], theirs: &Dump) -> Result<Self> {
        Self::asking(ontology, ofn, theirs, None)
    }

    /// As [`Comparison::new`], where py-horned-owl was only asked about the
    /// classes of `only`, if given.
    pub fn asking(
        ontology: &str,
        ofn: &[u8],
        theirs: &Dump,
        only: Option<&BTreeSet<String>>,
    ) -> Result<Self> {
        let read = read_ofn(ofn)?;
        let ours = Dump::asking(&read, ofn, only)?;
        let mut comparison = Comparison {
            ontology: ontology.into(),
            skew: parse_skew(&ours.meta, &theirs.meta)?,
            ..Default::default()
        };
        if !comparison.skew.is_empty() {
            return Ok(comparison);
        }

        let all = ours.with_switches(&read, Compat::all());
        let none = ours.with_switches(&read, Compat::default());
        comparison.compat_mismatches =
            mismatches(&all, "with every switch", theirs, "py-horned-owl");
        comparison.default_mismatches =
            mismatches(&none, "with no switch", &ours, "horned-structural");

        let mut unattributed = difference(&ours, theirs);
        comparison.differences = unattributed.len();
        for name in Compat::SWITCHES {
            let mut compat = Compat::all();
            *compat.switch(name).expect("a switch") = false;
            let changed = difference(&all, &ours.with_switches(&read, compat));
            comparison.by_switch.insert(name.into(), changed.len());
            unattributed.retain(|statement| !changed.contains(statement));
        }
        comparison.combined = unattributed.len();
        Ok(comparison)
    }

    /// Is there a difference which the switches do not explain?
    pub fn is_unexplained(&self) -> bool {
        self.unexplained().next().is_some()
    }

    fn unexplained(&self) -> impl Iterator<Item = &String> {
        self.compat_mismatches
            .iter()
            .chain(&self.default_mismatches)
    }
}

/// The Markdown report of a set of comparisons.
pub fn report(known: &BTreeMap<String, String>, comparisons: &[Comparison]) -> String {
    let mut text = String::new();
    write_report(&mut text, known, comparisons).expect("writing to a String");
    text
}

fn write_report(
    out: &mut String,
    known: &BTreeMap<String, String>,
    comparisons: &[Comparison],
) -> std::fmt::Result {
    let (skewed, compared): (Vec<_>, Vec<_>) = comparisons.iter().partition(|c| !c.skew.is_empty());
    let total = |count: &dyn Fn(&Comparison) -> usize| compared.iter().map(|c| count(c)).sum();
    let of_switch = |c: &Comparison, name: &str| c.by_switch.get(name).copied().unwrap_or(0);

    writeln!(out, "# horned-structural against py-horned-owl\n")?;
    writeln!(
        out,
        "Ontologies: {} compared, {} with parse skew.\n",
        compared.len(),
        skewed.len()
    )?;
    let differences: usize = total(&|c| c.differences);
    let combined: usize = total(&|c| c.combined);
    let unexplained: usize = total(&|c| c.unexplained().count());
    writeln!(out, "- Statements which differ: {differences}")?;
    writeln!(out, "- Of those, due only to switches together: {combined}")?;
    writeln!(out, "- Unexplained: {unexplained}\n")?;

    writeln!(out, "| switch | statements | difference |")?;
    writeln!(out, "|---|---|---|")?;
    for name in Compat::SWITCHES {
        let count: usize = total(&|c| of_switch(c, name));
        let difference = known.get(name).map_or("", String::as_str);
        writeln!(out, "| {name} | {count} | {difference} |")?;
    }

    let names = Compat::SWITCHES.join(" | ");
    writeln!(out, "\n| ontology | differ | {names} | unexplained |")?;
    writeln!(
        out,
        "|---|---|{}---|",
        "---|".repeat(Compat::SWITCHES.len())
    )?;
    for c in &compared {
        write!(out, "| {} | {} |", c.ontology, c.differences)?;
        for name in Compat::SWITCHES {
            write!(out, " {} |", of_switch(c, name))?;
        }
        writeln!(out, " {} |", c.unexplained().count())?;
    }

    for c in &skewed {
        writeln!(out, "\n## Parse skew: {}\n", c.ontology)?;
        for line in &c.skew {
            writeln!(out, "- {line}")?;
        }
    }
    for c in compared.iter().filter(|c| c.is_unexplained()) {
        writeln!(out, "\n## Unexplained: {}\n", c.ontology)?;
        for line in c.unexplained() {
            writeln!(out, "- {line}")?;
        }
    }
    Ok(())
}
