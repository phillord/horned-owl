//! What `horned-reason` reads and prints.

use std::collections::{BTreeMap, BTreeSet};
use std::io::{self, Write};
use std::sync::mpsc::{self, RecvTimeoutError};
use std::time::Duration;

use horned_bin::{input::Input, parse_path, path_type, with_detected_rdf_format};
use horned_owl::{
    error::HornedError,
    io::{InputFormat, ParserConfiguration, RDFParserConfiguration, ResourceType},
    model::{Build, Component, IRI, RcStr},
    ontology::set::SetOntology,
    resolve::path_to_file_iri,
};
use horned_reasoner::{
    Completeness, Entailed, Hierarchy, Info, Profile, Reason, Reply, Session, Task, read_closure,
};

/// The exit code of a `check` that found nothing wrong, or of any other
/// command that gave its answer.
pub const OK: i32 = 0;
/// There is an unsatisfiable class.
pub const INCOHERENT: i32 = 1;
/// The ontology has no model.
pub const INCONSISTENT: i32 = 2;
/// There is no answer: bad arguments or input, or the reasoner failed.
pub const NO_ANSWER: i32 = 3;

/// The imports closure of `input`, as [`read_closure`] gives it.
pub fn closure<B: AsRef<Build<RcStr>> + Clone>(
    input: &Input,
    mut config: ParserConfiguration<RcStr, B>,
) -> Result<SetOntology<RcStr>, HornedError> {
    let path = input.path();
    let build = config.build.clone();
    config.input_format = match path_type(path, &config) {
        Some(ResourceType::OFN) => Some(InputFormat::OFN),
        Some(ResourceType::OWX) => Some(InputFormat::OWX),
        Some(ResourceType::OMN) => Some(InputFormat::OMN),
        Some(ResourceType::OBO) => Some(InputFormat::OBO),
        Some(ResourceType::RDF) => config.input_format,
        Some(ResourceType::OML) => return oml(input, config),
        None => {
            return Err(HornedError::CommandError(
                "Cannot parse a document of this format".to_string(),
            ));
        }
    };

    let iri = path_to_file_iri(build.as_ref(), path);
    let rdf = !matches!(
        config.input_format,
        Some(InputFormat::OFN | InputFormat::OWX | InputFormat::OMN | InputFormat::OBO)
    );
    let mut config: RDFParserConfiguration<RcStr, B> = config.into();
    if rdf {
        config = with_detected_rdf_format(path, config);
    }
    read_closure(&iri, config)
}

/// OML imports are not followed, so a document with any is refused.
fn oml<B: AsRef<Build<RcStr>> + Clone>(
    input: &Input,
    config: ParserConfiguration<RcStr, B>,
) -> Result<SetOntology<RcStr>, HornedError> {
    let ontology: SetOntology<RcStr> = parse_path(input.path(), config)?.into();
    if ontology
        .iter()
        .any(|c| matches!(c.component, Component::Import(_)))
    {
        return Err(HornedError::CommandError(
            "Reasoning over OML with imports is not supported".to_string(),
        ));
    }
    Ok(ontology)
}

/// Run `f`, calling `expired` from another thread if it is still running
/// after `limit`.
pub fn watched<T>(
    limit: Option<Duration>,
    expired: impl FnOnce() + Send + 'static,
    f: impl FnOnce() -> T,
) -> T {
    let Some(limit) = limit else {
        return f();
    };
    let (done, wait) = mpsc::channel::<()>();
    std::thread::spawn(move || {
        if wait.recv_timeout(limit) == Err(RecvTimeoutError::Timeout) {
            expired();
        }
    });
    let value = f();
    drop(done);
    value
}

fn task_name(task: Task) -> &'static str {
    match task {
        Task::Consistency => "consistency",
        Task::Unsatisfiable => "unsatisfiable",
        Task::Classify => "classify",
        Task::Properties => "properties",
        Task::Realise => "realise",
        Task::ObjectPropertyValues => "object-property-values",
        Task::DataPropertyValues => "data-property-values",
        Task::Explain => "explain",
    }
}

fn profile_name(profile: Profile) -> &'static str {
    match profile {
        Profile::OWL2DL => "DL",
        Profile::EL => "EL",
        Profile::QL => "QL",
        Profile::RL => "RL",
    }
}

/// The reasoners to use unasked, best first. `structural` is the fallback: it
/// is not a full reasoner.
const PREFERRED: [&str; 4] = ["rustdl", "whelk", "pellet", "structural"];

/// The name of the reasoner to use unasked, of those `built_in`.
pub fn default_reasoner(built_in: &[Info]) -> &'static str {
    PREFERRED
        .into_iter()
        .find(|&name| built_in.iter().any(|r| r.name == name))
        .unwrap_or(PREFERRED[0])
}

/// What to say before `reasoner` answers without having been asked for, if it
/// aims to be complete for no ontologies.
pub fn fallback_warning(reasoner: &Info) -> Option<String> {
    reasoner.profile.is_none().then(|| {
        format!(
            "Warning: no full reasoner is built in, so {} is answering. It reads only \
             the stated hierarchies: its answers are incomplete. Build with \
             --features pellet (AGPL-3.0) for full reasoning.",
            reasoner.name
        )
    })
}

/// Write a table of `reasoners`, marking the one named `default`.
pub fn list(reasoners: &[Info], default: &str, out: &mut dyn Write) -> io::Result<()> {
    let mut rows =
        vec![["name", "version", "licence", "profile", "data", "tasks"].map(String::from)];
    for info in reasoners {
        let mark = if info.name == default {
            " (default)"
        } else {
            ""
        };
        rows.push([
            format!("{}{mark}", info.name),
            info.version.to_string(),
            info.licence.to_string(),
            info.profile.map_or("-", profile_name).to_string(),
            if info.data { "yes" } else { "no" }.to_string(),
            info.tasks
                .iter()
                .map(|&t| task_name(t))
                .collect::<Vec<_>>()
                .join(","),
        ]);
    }
    let width = |column: usize| rows.iter().map(|r| r[column].len()).max().unwrap_or(0);
    let widths: Vec<usize> = (0..5).map(width).collect();
    for row in &rows {
        for (cell, &width) in row.iter().zip(&widths) {
            write!(out, "{cell:width$}  ")?;
        }
        writeln!(out, "{}", row[5])?;
    }
    Ok(())
}

/// What to add to a statement made on an answer that may not be everything.
fn doubt(name: &str, completeness: &Completeness) -> Option<String> {
    match completeness {
        Completeness::Complete => None,
        Completeness::Unknown => Some(format!(
            "{name} does not say whether its answer is complete"
        )),
        Completeness::Incomplete(_) => Some(format!("the answer from {name} is incomplete")),
    }
}

/// Write why answers are incomplete, each reason once.
fn reasons<'a>(
    name: &str,
    completeness: impl IntoIterator<Item = &'a Completeness>,
    err: &mut dyn Write,
) -> io::Result<()> {
    let mut seen = Vec::new();
    for c in completeness {
        let Completeness::Incomplete(reasons) = c else {
            continue;
        };
        for reason in reasons {
            if !seen.contains(&reason) {
                match reason {
                    Reason::Dropped(what) => writeln!(err, "{name}: left out: {what}")?,
                    Reason::Abandoned(what) => writeln!(err, "{name}: abandoned: {what}")?,
                }
                seen.push(reason);
            }
        }
    }
    Ok(())
}

/// Report consistency and the unsatisfiable classes, returning the exit code.
///
/// An inconsistency is a witnessed answer, so is stated without a doubt.
pub fn check(
    name: &str,
    session: &mut dyn Session<RcStr>,
    out: &mut dyn Write,
    err: &mut dyn Write,
) -> io::Result<i32> {
    let consistency = match session.consistency() {
        Ok(reply) => reply,
        Err(failure) => {
            writeln!(err, "No answer: {name}: {failure}")?;
            return Ok(NO_ANSWER);
        }
    };
    // `None` for an inconsistency, which either question can find.
    let unsatisfiable = match consistency.value.then(|| session.unsatisfiable()) {
        None
        | Some(Ok(Reply {
            value: Entailed::Everything,
            ..
        })) => None,
        Some(Ok(Reply {
            value: Entailed::Only(classes),
            completeness,
        })) => Some(Ok((classes, completeness))),
        Some(Err(failure)) => Some(Err(failure)),
    };
    let Some(unsatisfiable) = unsatisfiable else {
        writeln!(out, "inconsistent")?;
        return Ok(INCONSISTENT);
    };

    match doubt(name, &consistency.completeness) {
        None => writeln!(out, "consistent")?,
        Some(doubt) => writeln!(out, "consistent (not verified: {doubt})")?,
    }
    let (classes, completeness) = match unsatisfiable {
        Ok(answer) => answer,
        Err(failure) => {
            reasons(name, [&consistency.completeness], err)?;
            writeln!(err, "No answer on coherence: {name}: {failure}")?;
            return Ok(NO_ANSWER);
        }
    };
    reasons(name, [&consistency.completeness, &completeness], err)?;

    let doubt = doubt(name, &completeness);
    if classes.is_empty() {
        match doubt {
            None => writeln!(out, "coherent")?,
            Some(doubt) => writeln!(out, "coherent (not verified: {doubt})")?,
        }
        return Ok(OK);
    }
    let count = match classes.len() {
        1 => "1 unsatisfiable class".to_string(),
        n => format!("{n} unsatisfiable classes"),
    };
    match doubt {
        None => writeln!(out, "incoherent: {count}")?,
        Some(doubt) => writeln!(out, "incoherent: {count} (there may be more: {doubt})")?,
    }
    for class in classes {
        writeln!(out, "  {}", class.as_ref())?;
    }
    Ok(INCOHERENT)
}

/// The form in which [`classify`] writes a hierarchy.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Form {
    Tree,
    Tsv,
}

/// Write the class hierarchy, returning the exit code.
pub fn classify(
    name: &str,
    session: &mut dyn Session<RcStr>,
    form: Form,
    out: &mut dyn Write,
    err: &mut dyn Write,
) -> io::Result<i32> {
    let reply = match session.classify() {
        Ok(reply) => reply,
        Err(failure) => {
            writeln!(err, "No answer: {name}: {failure}")?;
            return Ok(NO_ANSWER);
        }
    };
    let Entailed::Only(hierarchy) = reply.value else {
        writeln!(err, "The ontology is inconsistent, so has no hierarchy")?;
        return Ok(INCONSISTENT);
    };
    reasons(name, [&reply.completeness], err)?;
    if let Some(doubt) = doubt(name, &reply.completeness) {
        writeln!(err, "The hierarchy may be missing subsumptions: {doubt}")?;
    }
    match form {
        Form::Tree => tree(&hierarchy, out)?,
        Form::Tsv => tsv(&hierarchy, out)?,
    }
    Ok(OK)
}

const THING: &str = "http://www.w3.org/2002/07/owl#Thing";
const NOTHING: &str = "http://www.w3.org/2002/07/owl#Nothing";

/// The name that stands for a node: `owl:Thing` for the top, otherwise the
/// first.
fn key(node: &BTreeSet<IRI<RcStr>>) -> &str {
    node.iter()
        .map(|i| i.as_ref())
        .find(|&i| i == THING)
        .or_else(|| node.first().map(|i| i.as_ref()))
        .unwrap_or_default()
}

/// The members of a node, the one that stands for it first.
fn members(node: &BTreeSet<IRI<RcStr>>) -> impl Iterator<Item = &str> {
    let key = key(node);
    std::iter::once(key).chain(node.iter().map(|i| i.as_ref()).filter(move |&i| i != key))
}

/// An indented tree from `owl:Thing`. A node is under each of its parents, but
/// its subclasses are written only the first time.
fn tree(hierarchy: &Hierarchy<RcStr>, out: &mut dyn Write) -> io::Result<()> {
    let nodes: BTreeMap<&str, String> = hierarchy
        .nodes()
        .map(|n| (key(n), members(n).collect::<Vec<_>>().join(" = ")))
        .collect();
    let mut below: BTreeMap<&str, BTreeSet<&str>> = BTreeMap::new();
    for (sub, sup) in hierarchy.direct() {
        below.entry(key(sup)).or_default().insert(key(sub));
    }

    let mut written = BTreeSet::new();
    let mut todo = vec![(THING, 0)];
    while let Some((node, depth)) = todo.pop() {
        let indent = 2 * depth;
        let names = &nodes[node];
        let subs = below.get(node);
        if !written.insert(node) && subs.is_some() {
            writeln!(out, "{:indent$}{names} (see above)", "")?;
            continue;
        }
        writeln!(out, "{:indent$}{names}", "")?;
        todo.extend(subs.into_iter().flatten().rev().map(|&s| (s, depth + 1)));
    }
    if !hierarchy.unsatisfiable().is_empty() {
        write!(out, "{NOTHING}")?;
        for class in hierarchy.unsatisfiable() {
            write!(out, " = {}", class.as_ref())?;
        }
        writeln!(out)?;
    }
    Ok(())
}

/// Sorted lines of `SubClassOf`, sub and super for the direct subsumptions
/// between nodes, and `EquivalentClasses`, the node's name and each other
/// member.
fn tsv(hierarchy: &Hierarchy<RcStr>, out: &mut dyn Write) -> io::Result<()> {
    let mut lines = BTreeSet::new();
    for node in hierarchy.nodes() {
        for member in members(node).skip(1) {
            lines.insert(format!("EquivalentClasses\t{}\t{member}", key(node)));
        }
    }
    for class in hierarchy.unsatisfiable() {
        lines.insert(format!("EquivalentClasses\t{NOTHING}\t{}", class.as_ref()));
    }
    for (sub, sup) in hierarchy.direct() {
        lines.insert(format!("SubClassOf\t{}\t{}", key(sub), key(sup)));
    }
    for line in lines {
        writeln!(out, "{line}")?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;

    use horned_reasoner::{Answer, Failure};

    use super::*;

    type Unsatisfiable = Answer<Entailed<BTreeSet<IRI<RcStr>>>>;

    /// A session that gives the answers it is made with.
    struct Fixed(Answer<bool>, Unsatisfiable);

    impl Session<RcStr> for Fixed {
        fn consistency(&mut self) -> Answer<bool> {
            self.0.clone()
        }

        fn unsatisfiable(&mut self) -> Unsatisfiable {
            self.1.clone()
        }

        fn classify(&mut self) -> Answer<Entailed<Hierarchy<RcStr>>> {
            Err(Failure::NotSupported)
        }
    }

    fn reply<T>(value: T, completeness: Completeness) -> Answer<T> {
        Ok(Reply {
            value,
            completeness,
        })
    }

    fn none(completeness: Completeness) -> Unsatisfiable {
        reply(Entailed::Only(BTreeSet::new()), completeness)
    }

    fn run(mut session: Fixed) -> (i32, String, String) {
        let (mut out, mut err) = (vec![], vec![]);
        let code = check("fixed", &mut session, &mut out, &mut err).unwrap();
        (
            code,
            String::from_utf8(out).unwrap(),
            String::from_utf8(err).unwrap(),
        )
    }

    fn failures() -> [Failure; 7] {
        [
            Failure::NotSupported,
            Failure::Declined("no".into()),
            Failure::GaveUp("no".into()),
            Failure::Timeout,
            Failure::OutOfMemory,
            Failure::Crashed("no".into()),
            Failure::Input("no".into()),
        ]
    }

    #[test]
    fn structural_is_the_default_only_where_there_is_no_other() {
        let info = |name, profile| Info {
            name,
            version: "0",
            licence: "LGPL-3.0",
            tasks: &[],
            profile,
            data: true,
        };
        let structural = info("structural", None);
        let pellet = info("pellet", Some(Profile::OWL2DL));
        assert_eq!(default_reasoner(&[pellet, structural]), "pellet");
        assert_eq!(default_reasoner(&[structural]), "structural");
        assert!(fallback_warning(&structural).is_some());
        assert_eq!(fallback_warning(&pellet), None);
    }

    #[test]
    fn complete_answers_are_stated_plainly() {
        let session = Fixed(
            reply(true, Completeness::Complete),
            none(Completeness::Complete),
        );
        assert_eq!(
            run(session),
            (OK, "consistent\ncoherent\n".into(), "".into())
        );
    }

    #[test]
    fn doubtful_answers_say_so() {
        let dropped = Completeness::Incomplete(vec![Reason::Dropped("Rule x1".into())]);
        let session = Fixed(reply(true, dropped.clone()), none(dropped));
        let (code, out, err) = run(session);
        assert_eq!(code, OK);
        assert_eq!(
            out,
            "consistent (not verified: the answer from fixed is incomplete)\n\
             coherent (not verified: the answer from fixed is incomplete)\n"
        );
        assert_eq!(err, "fixed: left out: Rule x1\n");

        let session = Fixed(
            reply(true, Completeness::Unknown),
            none(Completeness::Complete),
        );
        assert_eq!(
            run(session).1,
            "consistent (not verified: fixed does not say whether its answer is complete)\n\
             coherent\n"
        );
    }

    #[test]
    fn inconsistency_from_either_question() {
        let inconsistent = (INCONSISTENT, "inconsistent\n".to_string(), String::new());
        let session = Fixed(
            reply(false, Completeness::Complete),
            Err(Failure::NotSupported),
        );
        assert_eq!(run(session), inconsistent);
        let session = Fixed(
            reply(true, Completeness::Unknown),
            reply(Entailed::Everything, Completeness::Complete),
        );
        assert_eq!(run(session), inconsistent);
    }

    #[test]
    fn every_failure_is_no_answer() {
        for failure in failures() {
            let session = Fixed(Err(failure.clone()), none(Completeness::Complete));
            let (code, out, err) = run(session);
            assert_eq!((code, out.as_str()), (NO_ANSWER, ""));
            assert_eq!(err, format!("No answer: fixed: {failure}\n"));

            let session = Fixed(reply(true, Completeness::Complete), Err(failure.clone()));
            let (code, out, err) = run(session);
            assert_eq!((code, out.as_str()), (NO_ANSWER, "consistent\n"));
            assert_eq!(err, format!("No answer on coherence: fixed: {failure}\n"));
        }
    }

    #[test]
    fn classify_without_a_hierarchy() {
        let mut session = Fixed(Err(Failure::Timeout), Err(Failure::Timeout));
        let (mut out, mut err) = (vec![], vec![]);
        let code = classify("fixed", &mut session, Form::Tsv, &mut out, &mut err).unwrap();
        assert_eq!(code, NO_ANSWER);
        assert!(out.is_empty());
    }

    #[test]
    fn hierarchy_forms() {
        let build = Build::new_rc();
        let iri = |s: &str| build.iri(s);
        let hierarchy = Hierarchy::new(
            iri(THING),
            iri(NOTHING),
            [],
            [("c", "a"), ("c", "b"), ("d", "c"), ("e", "d"), ("d", "e")]
                .map(|(sub, sup)| (iri(sub), iri(sup))),
            [iri("u")],
        );
        let mut out = vec![];
        tree(&hierarchy, &mut out).unwrap();
        assert_eq!(
            String::from_utf8(out).unwrap(),
            format!("{THING}\n  a\n    c\n      d = e\n  b\n    c (see above)\n{NOTHING} = u\n")
        );

        let mut out = vec![];
        tsv(&hierarchy, &mut out).unwrap();
        assert_eq!(
            String::from_utf8(out).unwrap(),
            format!(
                "EquivalentClasses\td\te\nEquivalentClasses\t{NOTHING}\tu\n\
                 SubClassOf\ta\t{THING}\nSubClassOf\tb\t{THING}\n\
                 SubClassOf\tc\ta\nSubClassOf\tc\tb\nSubClassOf\td\tc\n"
            )
        );
    }

    #[test]
    fn watched_calls_expired_only_when_late() {
        let (tell, told) = mpsc::channel();
        let late = tell.clone();
        watched(
            Some(Duration::from_millis(1)),
            move || late.send("late").unwrap(),
            || assert_eq!(told.recv(), Ok("late")),
        );
        watched(
            Some(Duration::from_secs(600)),
            move || tell.send("early").unwrap(),
            || (),
        );
        assert!(told.recv().is_err());
    }
}
