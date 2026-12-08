//! OBO flat-file format 1.4 writer.
//!
//! Renders a horned-owl ontology back to OBO 1.4 for the OBO-expressible
//! fragment, the inverse of [`crate::io::obo::reader`], giving read/write
//! round-trip (issue #181).
//!
//! Strategy: the reader stamps every real stanza with an `oboInOwl:id`
//! annotation, so an entity gets a stanza here iff it has one. Declarations and
//! built-in property labels that the reader's finalisation passes synthesise
//! (referenced-entity declarations, `oboInOwl:*` labels) are NOT emitted — the
//! reader re-derives them, so round-trip stays stable. Correctness is checked
//! by `read(write(read(x))) == read(x)` over the oracle corpus (see tests).

use std::collections::{BTreeMap, BTreeSet};
use std::io::{Seek, SeekFrom, Write};
use std::path::PathBuf;

use curie::PrefixMapping;

use crate::error::HornedError;
use crate::io::{StreamComponent, StreamOntology, chunk_is_full, subject_iri};
use crate::model::{
    AnnotatedComponent, Annotation, AnnotationValue, ClassExpression as CE, Component, ForIRI,
    Individual, Literal, ObjectPropertyExpression as OPE, Ontology,
};
use crate::ontology::component_mapped::ComponentMappedOntology;
use crate::ontology::indexed::ForIndex;

const OBO: &str = "http://purl.obolibrary.org/obo/";
const OIO: &str = "http://www.geneontology.org/formats/oboInOwl#";
const RDFS_LABEL: &str = "http://www.w3.org/2000/01/rdf-schema#label";
const RDFS_COMMENT: &str = "http://www.w3.org/2000/01/rdf-schema#comment";
const IAO_DEF: &str = "http://purl.obolibrary.org/obo/IAO_0000115";
const IAO_REPLACED_BY: &str = "http://purl.obolibrary.org/obo/IAO_0100001";
const IAO_OBSOLESCENCE_REASON: &str = "http://purl.obolibrary.org/obo/IAO_0000231";
const OWL_DEPRECATED: &str = "http://www.w3.org/2002/07/owl#deprecated";

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Kind {
    Term,
    Typedef,
    Instance,
}

/// A stanza under construction: its OBO id and its (unordered) clause lines.
#[derive(Default)]
struct Stanza {
    id: String,
    clauses: Vec<String>,
}

/// What the writer knows about the document: the namespaces that decide how
/// IRIs are compressed, and what has been seen of each entity's id, kind and
/// xrefs. `write` fills it from the whole ontology at once; `write_stream`
/// adds to it as components arrive.
struct State<A: ForIRI> {
    onto_ns: Option<String>,
    reader_onto_ns: Option<String>,
    idspaces: Vec<(String, String)>,
    idspace_map: std::collections::HashMap<String, String>,
    id_values: BTreeMap<String, Vec<String>>,
    xref_values: BTreeMap<String, Vec<String>>,
    kinds: BTreeMap<String, Kind>,
    annotation_properties: std::collections::BTreeSet<String>,
    object_properties: std::collections::BTreeSet<String>,
    ids: BTreeMap<String, String>,
    /// Entities whose id, kind or xrefs changed since `ids` was last made.
    dirty: std::collections::BTreeSet<String>,
    /// Entities that had a clause dropped because they had no id yet. An id
    /// arriving for one later means the stream was out of order.
    no_id: std::collections::BTreeSet<String>,
    /// The kind each entity's clauses were written under.
    written_kind: BTreeMap<String, Kind>,
    /// Entities with an id whose stanza has no clause yet. It is written
    /// last, as the declaration that gives its kind may not have arrived.
    pending: std::collections::BTreeSet<String>,
    header: Vec<String>,
    unhandled: Vec<AnnotatedComponent<A>>,
}

impl<A: ForIRI> State<A> {
    fn new(onto_iri: Option<String>, mapping: Option<&PrefixMapping>) -> Self {
        // Ontology IRI drives the `#`-namespace used to compress bare-name ids.
        let onto_ns = onto_iri
            .as_deref()
            .and_then(|i| i.strip_prefix(OBO))
            .and_then(|r| r.strip_suffix(".owl"))
            .map(|o| format!("{OBO}{o}#"));
        // The onto_ns the *reader* will actually derive on reread, from whatever
        // `ontology:` line `header_line` is about to emit for this ontology's
        // IRI (mirroring the reader's own `OntologyTag` handling) -- broader
        // than `onto_ns` above, which only feeds `compress`'s bare-name branch
        // for a `.owl`-suffixed obo-purl ontology IRI specifically. Used to
        // check whether a recorded bare id would round-trip.
        let reader_onto_ns = onto_iri.as_deref().map(|iri| {
            let ont = iri
                .strip_prefix(OBO)
                .and_then(|r| r.strip_suffix(".owl"))
                .unwrap_or(iri);
            if crate::io::obo::common::is_http_iri(ont) {
                format!("{ont}#")
            } else {
                format!("{OBO}{ont}#")
            }
        });

        // The non-implicit prefixes are the document's `idspace:` declarations. They
        // must be emitted (so re-read resolves those CURIEs the same way) and used
        // to compress matching IRIs back to `PREFIX:local`. Longest URL first so the
        // most specific idspace wins. Implicit OBO prefixes are never emitted.
        const IMPLICIT: [&str; 8] = ["obo", "oboInOwl", "xsd", "rdf", "rdfs", "owl", "dc", "xml"];
        let mut idspaces: Vec<(String, String)> = mapping
            .map(|m| {
                m.mappings()
                    // The empty/default prefix has no name to write as an
                    // `IdPrefix` token -- `idspace: <iri>` is not valid OBO
                    // and its own reader can't parse it back.
                    .filter(|(p, _)| !p.is_empty() && !IMPLICIT.contains(&p.as_str()))
                    .map(|(p, u)| (p.clone(), u.clone()))
                    .collect()
            })
            .unwrap_or_default();
        idspaces.sort_by(|a, b| b.1.len().cmp(&a.1.len()));
        // For validating a candidate stanza id: `expand_id_with` is
        // `compress`'s inverse and takes a lookup map rather than the
        // longest-match list `compress` needs.
        let idspace_map = idspaces.iter().cloned().collect();
        State {
            onto_ns,
            reader_onto_ns,
            idspaces,
            idspace_map,
            id_values: BTreeMap::new(),
            xref_values: BTreeMap::new(),
            kinds: BTreeMap::new(),
            annotation_properties: Default::default(),
            object_properties: Default::default(),
            ids: BTreeMap::new(),
            dirty: Default::default(),
            no_id: Default::default(),
            written_kind: BTreeMap::new(),
            pending: Default::default(),
            header: Vec::new(),
            unhandled: Vec::new(),
        }
    }

    fn cz(&self, iri: &str) -> String {
        compress(iri, self.onto_ns.as_deref(), &self.idspaces)
    }

    /// Note the stanza entities (those with an oboInOwl:id) and their kinds.
    fn observe(&mut self, ac: &AnnotatedComponent<A>) -> Result<(), HornedError> {
        match &ac.component {
            Component::AnnotationAssertion(a) if a.ann.ap.0.as_ref() == format!("{OIO}id") => {
                if let (crate::model::AnnotationSubject::IRI(s), AnnotationValue::Literal(l)) =
                    (&a.subject, &a.ann.av)
                {
                    let iri = s.as_ref().to_string();
                    if self.no_id.contains(&iri) {
                        return Err(HornedError::invalid(format!(
                            "the oboInOwl:id of {iri} came after a component of it was \
                             already written, so that component was lost: a streamed OBO \
                             document must give each entity's id before its other components"
                        )));
                    }
                    self.dirty.insert(iri.clone());
                    self.id_values.entry(iri).or_default().push(literal_text(l));
                }
            }
            // Gathered for the shorthand check in `refresh_ids`: a `[Typedef]`
            // with a bare id and exactly one dbxref is oboformat's relation
            // shorthand (see the reader's `build_rel_map`), so its bare id
            // is safe to reuse even though it doesn't expand to the IRI
            // directly.
            Component::AnnotationAssertion(a)
                if a.ann.ap.0.as_ref() == format!("{OIO}hasDbXref") =>
            {
                if let (crate::model::AnnotationSubject::IRI(s), AnnotationValue::Literal(l)) =
                    (&a.subject, &a.ann.av)
                {
                    let iri = s.as_ref().to_string();
                    self.dirty.insert(iri.clone());
                    self.xref_values
                        .entry(iri)
                        .or_default()
                        .push(literal_text(l));
                }
            }
            Component::DeclareClass(d) => self.set_kind(d.0.0.as_ref(), Kind::Term, true)?,
            Component::DeclareObjectProperty(d) => {
                self.object_properties.insert(d.0.0.as_ref().to_string());
                self.set_kind(d.0.0.as_ref(), Kind::Typedef, true)?
            }
            // An annotation property with an oboInOwl:id is a metadata-tag
            // [Typedef] (only those get a stanza); others have no id.
            Component::DeclareAnnotationProperty(d) => {
                self.annotation_properties
                    .insert(d.0.0.as_ref().to_string());
                self.set_kind(d.0.0.as_ref(), Kind::Typedef, false)?
            }
            Component::DeclareNamedIndividual(d) => {
                self.set_kind(d.0.0.as_ref(), Kind::Instance, true)?
            }
            _ => {}
        }
        Ok(())
    }

    fn set_kind(&mut self, iri: &str, kind: Kind, overwrite: bool) -> Result<(), HornedError> {
        let new = if overwrite {
            kind
        } else {
            *self.kinds.get(iri).unwrap_or(&kind)
        };
        if self.written_kind.get(iri).is_some_and(|w| *w != new) {
            return Err(HornedError::invalid(format!(
                "the kind of {iri} came after a component of it was already written \
                 as another kind: a streamed OBO document must give each entity's \
                 declaration before its other components"
            )));
        }
        self.kinds.insert(iri.to_string(), new);
        self.dirty.insert(iri.to_string());
        Ok(())
    }

    /// Choose the stanza id of every entity seen since the last call, and
    /// give back those that have one.
    ///
    /// An entity can carry several `oboInOwl:id` values: the reader's own stamp
    /// plus one restored from `owl-axioms:` that disagrees with the IRI. The
    /// stanza id is the one that matches the IRI, else any single token that
    /// still expands (under this document's own idspaces/default namespace)
    /// back to the same IRI, else the compressed IRI itself. A value that
    /// fails that check is an id stamped by whatever *originally* produced
    /// this entity (e.g. a relation imported from another OBO namespace,
    /// still carrying that namespace's own bare id) -- reusing it verbatim
    /// here would silently re-home the entity under this ontology's own
    /// namespace instead. The rest have no clause and are written to
    /// `owl-axioms:`.
    ///
    /// The one exception: a `[Typedef]`'s bare id round-trips via the
    /// reader's relation-shorthand rule instead (a bare id with exactly one
    /// dbxref resolves through that xref, not this ontology's namespace --
    /// see `build_rel_map`), so it's accepted whenever that xref itself
    /// expands back to the IRI.
    fn refresh_ids(&mut self) -> Vec<String> {
        let mut fresh = Vec::new();
        for iri in std::mem::take(&mut self.dirty) {
            let Some(values) = self.id_values.get(&iri) else {
                continue;
            };
            let compressed = self.cz(&iri);
            let expands_to_iri = |v: &str| {
                crate::io::obo::common::expand_id_with(
                    v,
                    &self.idspace_map,
                    self.reader_onto_ns.as_deref(),
                ) == iri
            };
            let shorthand_ok = self.kinds.get(&iri) == Some(&Kind::Typedef)
                && matches!(self.xref_values.get(&iri).map(Vec::as_slice), Some([xref]) if expands_to_iri(xref));
            let id = if values.contains(&compressed) {
                compressed
            } else {
                values
                    .iter()
                    .find(|v| {
                        !v.is_empty()
                            && !v.contains(char::is_whitespace)
                            && (expands_to_iri(v)
                                || (shorthand_ok && !v.contains(':') && !v.starts_with("http")))
                    })
                    .cloned()
                    .unwrap_or(compressed)
            };
            self.ids.insert(iri.clone(), id);
            fresh.push(iri);
        }
        fresh
    }

    /// The declaration of, or an annotation on, an individual with no
    /// oboInOwl:id. It gets no `[Instance]` stanza, which ROBOT cannot read,
    /// so `owl-axioms:` carries it.
    fn is_idless_individual_component(&self, c: &Component<A>) -> bool {
        let iri: &str = match c {
            Component::DeclareNamedIndividual(d) => d.0.0.as_ref(),
            Component::AnnotationAssertion(a) => match &a.subject {
                crate::model::AnnotationSubject::IRI(s) => s.as_ref(),
                _ => return false,
            },
            _ => return false,
        };
        self.kinds.get(iri) == Some(&Kind::Instance) && !self.ids.contains_key(iri)
    }

    /// Attach the clauses of `comps` to their stanzas, and collect their
    /// header lines and the components with no OBO form.
    fn process<'a>(
        &mut self,
        comps: impl Iterator<Item = &'a AnnotatedComponent<A>>,
        fresh: &[String],
        stanzas: &mut BTreeMap<(Kind, String), Stanza>,
    ) where
        A: 'a,
    {
        // Every entity with an oboInOwl:id is a stanza, even one with no further
        // clauses (e.g. a `[Typedef]` that is just an id), so note it in case
        // the clause loop finds nothing to attach.
        for iri in fresh {
            if !self.written_kind.contains_key(iri) {
                self.pending.insert(iri.clone());
            }
        }

        let key_of = |iri: &str| self.key_of(iri);
        let cz = |iri: &str| self.cz(iri);
        let mut header = Vec::new();
        // Anything neither attached to a stanza nor emitted as a header line has
        // no native OBO representation at all (SWRL rules, complex class
        // expressions, ...) -- collected here to fall back to the owl-axioms:
        // escape hatch (spec 5.0.4) rather than being silently dropped.
        // is_never_axiom_fallback excludes the component kinds that land here
        // despite not actually being unhandled (see its own doc).
        let mut unhandled = Vec::new();
        let mut no_id = Vec::new();
        let mut written = Vec::new();
        let mut idless: BTreeMap<String, String> = BTreeMap::new();
        for ac in comps {
            if !annotations_fit(ac) {
                unhandled.push(ac.clone());
                continue;
            }
            let mut wrote = false;
            for (owner_iri, line) in clause_lines(ac, &cz) {
                // An annotation on an entity with no oboInOwl:id (typically an
                // imported one) still gets a stanza, under its compressed IRI,
                // unless it is an individual. Reading it back stamps an
                // oboInOwl:id on the entity.
                let keyed = key_of(&owner_iri);
                if keyed.is_none() {
                    no_id.push(owner_iri.clone());
                }
                let key = keyed.or_else(|| {
                    let kind = *self.kinds.get(&owner_iri).unwrap_or(&Kind::Term);
                    (kind != Kind::Instance
                        && is_idless_stanza_annotation(&ac.component)
                        && !is_builtin_property(&owner_iri))
                    .then(|| {
                        let id = idless
                            .entry(owner_iri.clone())
                            .or_insert_with(|| cz(&owner_iri));
                        (kind, id.clone())
                    })
                });
                if let Some(key) = key {
                    written.push((owner_iri, key.0));
                    let s = stanzas.entry(key.clone()).or_default();
                    s.id = key.1;
                    s.clauses.push(line);
                    wrote = true;
                }
            }
            let hlines = header_line(ac, &cz);
            wrote |= !hlines.is_empty();
            header.extend(hlines);

            if !wrote
                && (!is_never_axiom_fallback(&ac.component)
                    || is_unused_id(ac, &self.ids)
                    || self.is_idless_individual_component(&ac.component))
            {
                unhandled.push(ac.clone());
            }
        }
        // A `[Typedef]` is an object property unless it says otherwise.
        for (iri, id) in &idless {
            if self.annotation_properties.contains(iri)
                && !self.object_properties.contains(iri)
                && let Some(s) = stanzas.get_mut(&(Kind::Typedef, id.clone()))
            {
                let tag = "is_metadata_tag: true";
                if !s.clauses.iter().any(|c| c == tag) {
                    s.clauses.push(tag.to_string());
                }
            }
        }
        self.ids.extend(idless);
        self.header.extend(header);
        self.unhandled.extend(unhandled);
        self.no_id.extend(no_id);
        for (iri, kind) in written {
            self.pending.remove(&iri);
            self.written_kind.insert(iri, kind);
        }
    }

    /// The stanza of an entity with an id.
    fn key_of(&self, iri: &str) -> Option<(Kind, String)> {
        let id = self.ids.get(iri)?;
        let kind = *self.kinds.get(iri).unwrap_or(&Kind::Term);
        Some((kind, id.clone()))
    }

    /// Add the stanzas that never had a clause.
    fn add_pending(&mut self, stanzas: &mut BTreeMap<(Kind, String), Stanza>) {
        for iri in std::mem::take(&mut self.pending) {
            if let Some(key) = self.key_of(&iri) {
                stanzas.entry(key.clone()).or_insert_with(|| Stanza {
                    id: key.1,
                    clauses: Vec::new(),
                });
            }
        }
    }

    /// The header lines, sorted and without repeats: the lines collected,
    /// `owl-axioms:` for the components with no OBO form, and the idspaces.
    fn take_header(&mut self) -> Result<Vec<String>, HornedError> {
        let mut header = std::mem::take(&mut self.header);
        if !self.unhandled.is_empty() {
            header.push(format!(
                "owl-axioms: {}",
                owl_axioms_value(&self.unhandled)?
            ));
            self.unhandled.clear();
        }
        for (p, u) in &self.idspaces {
            header.push(format!("idspace: {p} {u}"));
        }
        header.sort();
        header.dedup();
        Ok(header)
    }
}

fn ontology_iri<A: ForIRI>(c: &Component<A>) -> Option<String> {
    match c {
        Component::OntologyID(o) => o.iri.as_ref().map(|i| i.to_string()),
        _ => None,
    }
}

fn write_stanzas<W: Write>(
    write: &mut W,
    stanzas: BTreeMap<(Kind, String), Stanza>,
) -> Result<(), HornedError> {
    for ((kind, _), mut s) in stanzas {
        let tag = match kind {
            Kind::Term => "Term",
            Kind::Typedef => "Typedef",
            Kind::Instance => "Instance",
        };
        writeln!(write, "\n[{tag}]")?;
        writeln!(write, "id: {}", s.id)?;
        s.clauses.sort();
        for c in s.clauses {
            writeln!(write, "{c}")?;
        }
    }
    Ok(())
}

/// Write a `ComponentMappedOntology` to `write` in OBO flat-file format 1.4.
/// A caller holding some other `Ontology` implementation should collect it
/// into a `ComponentMappedOntology` first (`ont.iter().cloned().collect()`,
/// or `ont.into_iter().collect()` if `ont` doesn't need to be kept).
pub fn write<A: ForIRI, AA: ForIndex<A>, W: Write>(
    mut write: W,
    ont: &ComponentMappedOntology<A, AA>,
    mapping: Option<&PrefixMapping>,
) -> Result<W, HornedError> {
    let mut onto_iri: Option<String> = None;
    for ac in ont.iter() {
        if let Some(i) = ontology_iri(&ac.component) {
            onto_iri = Some(i);
        }
    }
    let mut state = State::new(onto_iri, mapping);
    for ac in ont.iter() {
        state.observe(ac)?;
    }
    let fresh = state.refresh_ids();
    let mut stanzas = BTreeMap::new();
    state.process(ont.iter(), &fresh, &mut stanzas);
    state.add_pending(&mut stanzas);
    for h in state.take_header()? {
        writeln!(write, "{h}")?;
    }
    write_stanzas(&mut write, stanzas)?;
    Ok(write)
}

/// The number of components `write_stream` holds before it writes them.
pub const DEFAULT_CHUNK: usize = 10_000;

/// How `write_stream` handles the header, which comes before the first
/// stanza but may need lines from any chunk.
#[derive(Clone, Debug)]
pub enum StreamMode {
    /// Write each chunk's stanzas to a temporary file, then write the
    /// header, now complete, and copy the file after it. Memory is bounded
    /// by one chunk and the header lines. `dir` is where the file goes; the
    /// default is the system temporary directory, which honours `TMPDIR`.
    /// The file is removed when the writer returns, on error too.
    Spool { dir: Option<PathBuf> },
    /// Write the header with the first chunk and the stanzas straight
    /// after, with no temporary file. A later component that needs a
    /// header line, such as `owl-axioms:` for one with no OBO form, is an
    /// error. For callers who know the ontology fits OBO.
    FailFast,
}

impl Default for StreamMode {
    fn default() -> Self {
        StreamMode::Spool { dir: None }
    }
}

/// Configuration for [`write_stream_with_config`].
#[derive(Clone, Debug)]
pub struct OBOStreamWriterConfiguration {
    /// The number of components held before they are written.
    pub chunk: usize,
    /// How the header is handled.
    pub mode: StreamMode,
}

impl Default for OBOStreamWriterConfiguration {
    fn default() -> Self {
        OBOStreamWriterConfiguration {
            chunk: DEFAULT_CHUNK,
            mode: StreamMode::default(),
        }
    }
}

/// Write `components` as an OBO document without holding the whole ontology.
///
/// Prefixes must come first, then the ontology id, imports and ontology
/// annotations, before any other component. An entity's declaration and
/// `oboInOwl:id` must come no later than its other components, as the
/// OBO readers give them. The rest are written `DEFAULT_CHUNK` at a time,
/// each chunk as stanzas sorted by kind and id, so an entity described in
/// more than one chunk gets more than one stanza, and the document is longer
/// than the output of [`write`].
///
/// A property declaration that comes after other components is also
/// accepted, if none of the property's own clauses has been written by then.
/// Otherwise it is an error.
///
/// Give each entity's components together. A chunk then does not end within
/// them unless that would take it past twice `DEFAULT_CHUNK`. Stanzas split
/// otherwise are read separately: one with no `namespace:` gets the default
/// namespace, and a `[Typedef]` id relying on an `xref:` in a later chunk is
/// not used.
///
/// The header ends where the first stanza starts, and what goes in it,
/// including `owl-axioms:` for components with no OBO form, may arrive in
/// any chunk. This uses [`StreamMode::Spool`], which keeps the stanzas in a
/// temporary file until the header is complete, so it needs disk space for
/// the whole of the stanzas. Use [`write_stream_with_config`] with
/// [`StreamMode::FailFast`] to avoid that.
pub fn write_stream<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    components: impl StreamOntology<A, AA>,
) -> Result<W, HornedError> {
    write_stream_with_config(write, components, OBOStreamWriterConfiguration::default())
}

/// As [`write_stream`], with `chunk` components held at a time.
pub fn write_stream_chunked<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    components: impl StreamOntology<A, AA>,
    chunk: usize,
) -> Result<W, HornedError> {
    write_stream_with_config(
        write,
        components,
        OBOStreamWriterConfiguration {
            chunk,
            ..Default::default()
        },
    )
}

/// As [`write_stream`], with an explicit [`OBOStreamWriterConfiguration`].
pub fn write_stream_with_config<A: ForIRI, AA: ForIndex<A>, W: Write>(
    mut write: W,
    components: impl StreamOntology<A, AA>,
    config: OBOStreamWriterConfiguration,
) -> Result<W, HornedError> {
    let chunk = config.chunk;
    let mut mapping = PrefixMapping::default();
    let mut started = false;
    let mut in_stanzas = false;
    let mut state: Option<State<A>> = None;
    let mut held: Vec<AnnotatedComponent<A>> = Vec::new();
    let mut spool: Option<std::io::BufWriter<std::fs::File>> = None;
    let mut header_out = false;

    // Render the held components, and put the text where the mode says.
    let mut flush_held = |write: &mut W,
                          mapping: &PrefixMapping,
                          state: &mut Option<State<A>>,
                          held: &mut Vec<AnnotatedComponent<A>>,
                          last: bool|
     -> Result<(), HornedError> {
        let text = flush(mapping, state, held, last)?;
        let st = state.as_mut().expect("flush sets the state");
        match &config.mode {
            StreamMode::Spool { dir } => {
                if spool.is_none() {
                    let file = match dir {
                        Some(d) => tempfile::tempfile_in(d)?,
                        None => tempfile::tempfile()?,
                    };
                    spool = Some(std::io::BufWriter::new(file));
                }
                spool.as_mut().expect("just set").write_all(&text)?;
            }
            StreamMode::FailFast => {
                if !header_out {
                    for h in st.take_header()? {
                        writeln!(write, "{h}")?;
                    }
                    header_out = true;
                } else if !st.header.is_empty() || !st.unhandled.is_empty() {
                    return Err(HornedError::invalid(
                        "a component of a streamed OBO document needs a header line after \
                         the first stanza was written; use StreamMode::Spool, the \
                         default, to write the header last",
                    ));
                }
                write.write_all(&text)?;
            }
        }
        Ok(())
    };

    for item in components {
        match item? {
            StreamComponent::Prefix(name, iri) => {
                if started {
                    return Err(HornedError::invalid(
                        "a prefix came after the first component of a streamed OBO document",
                    ));
                }
                let _ = mapping.add_prefix(&name, &iri);
            }
            StreamComponent::Component(ac) => {
                let ac: &AnnotatedComponent<A> = ac.borrow();
                started = true;
                if matches!(ac.component, Component::DocIRI(_)) {
                    continue;
                }
                if matches!(
                    ac.component,
                    Component::OntologyID(_)
                        | Component::Import(_)
                        | Component::OntologyAnnotation(_)
                ) {
                    if in_stanzas {
                        return Err(HornedError::invalid(
                            "the ontology id, imports and annotations of a streamed OBO \
                             document must come before its other components",
                        ));
                    }
                } else {
                    let last = held.last().and_then(|h| subject_iri(&h.component));
                    if in_stanzas && chunk_is_full(held.len(), chunk, last, &ac.component) {
                        flush_held(&mut write, &mapping, &mut state, &mut held, false)?;
                    }
                    in_stanzas = true;
                }
                held.push(ac.clone());
            }
        }
    }
    flush_held(&mut write, &mapping, &mut state, &mut held, true)?;
    if let Some(st) = state.as_mut() {
        if !header_out {
            for h in st.take_header()? {
                writeln!(write, "{h}")?;
            }
        }
    }
    if let Some(spool) = spool {
        let mut file = spool.into_inner().map_err(|e| e.into_error())?;
        file.seek(SeekFrom::Start(0))?;
        std::io::copy(&mut file, &mut write)?;
    }
    Ok(write)
}

/// Render the held components as stanza text, and note their header lines.
fn flush<A: ForIRI>(
    mapping: &PrefixMapping,
    state: &mut Option<State<A>>,
    held: &mut Vec<AnnotatedComponent<A>>,
    last: bool,
) -> Result<Vec<u8>, HornedError> {
    let st = state.get_or_insert_with(|| {
        let iri = held.iter().rev().find_map(|p| ontology_iri(&p.component));
        State::new(iri, Some(mapping))
    });
    for ac in held.iter() {
        st.observe(ac)?;
    }
    let fresh = st.refresh_ids();
    let mut stanzas = BTreeMap::new();
    st.process(held.iter(), &fresh, &mut stanzas);
    if last {
        st.add_pending(&mut stanzas);
    }
    held.clear();
    let mut text = Vec::new();
    write_stanzas(&mut text, stanzas)?;
    Ok(text)
}

/// True for component kinds that must never be swept into the owl-axioms:
/// fallback, even when clause_lines/header_line emit nothing for a given
/// instance of one. Declarations are deliberately never emitted at all (the
/// reader re-derives them from what references them, see module doc).
/// AnnotationAssertion is excluded wholesale rather than
/// case-by-case: `oboInOwl:id` is handled via the separate `ids` bookkeeping
/// map, and builtin-property `rdfs:label`s are re-derived by the reader's
/// `builtin_labels` pass -- both silently produce no clause today, and
/// mistaking that for "unhandled" round-trips a spurious extra declaration
/// (the OFN reader synthesises one for whatever the embedded fragment
/// references) rather than the original axiom set.
fn is_never_axiom_fallback<A: ForIRI>(c: &Component<A>) -> bool {
    matches!(
        c,
        Component::DeclareClass(_)
            | Component::DeclareObjectProperty(_)
            | Component::DeclareDataProperty(_)
            | Component::DeclareAnnotationProperty(_)
            | Component::DeclareNamedIndividual(_)
            | Component::DeclareDatatype(_)
            | Component::AnnotationAssertion(_)
            | Component::DocIRI(_)
    )
}

/// The standard properties whose labels the reader synthesises, so they get
/// no stanza of their own.
fn is_builtin_property(iri: &str) -> bool {
    iri.starts_with(OIO) || iri == IAO_DEF || iri == IAO_REPLACED_BY
}

/// An annotation assertion that earns an id-less entity a stanza. The
/// obsolescence annotations are left out: the reader adds them to the stubs it
/// makes for `alt_id:` and `replaced_by:`, and they must not turn into stanzas.
fn is_idless_stanza_annotation<A: ForIRI>(c: &Component<A>) -> bool {
    match c {
        Component::AnnotationAssertion(a) => !matches!(
            a.ann.ap.0.as_ref(),
            OWL_DEPRECATED | IAO_REPLACED_BY | IAO_OBSOLESCENCE_REASON
        ),
        _ => false,
    }
}

/// An `oboInOwl:id` assertion whose value is not the id its stanza is written
/// with, so `annotation_clause` drops it and `owl-axioms:` must carry it.
fn is_unused_id<A: ForIRI>(ac: &AnnotatedComponent<A>, ids: &BTreeMap<String, String>) -> bool {
    match &ac.component {
        Component::AnnotationAssertion(a) if a.ann.ap.0.as_ref() == format!("{OIO}id") => {
            match (&a.subject, &a.ann.av) {
                (crate::model::AnnotationSubject::IRI(s), AnnotationValue::Literal(l)) => {
                    ids.get(s.as_ref()).map(String::as_str) != Some(literal_text(l).as_str())
                }
                _ => false,
            }
        }
        _ => false,
    }
}

/// Render components with no native OBO representation as an escaped,
/// single-line OWL functional-syntax fragment for the `owl-axioms:` header
/// tag (spec 5.0.4) -- the inverse of the reader's embedded-OFN parsing.
fn owl_axioms_value<A: ForIRI>(comps: &[AnnotatedComponent<A>]) -> Result<String, HornedError> {
    let ont: crate::ontology::set::SetOntology<A> = comps.iter().cloned().collect();
    let cmo: ComponentMappedOntology<A, AnnotatedComponent<A>> = ont.into();
    let text = String::from_utf8(crate::io::ofn::writer::write(Vec::new(), &cmo, None)?)
        .map_err(|e| HornedError::invalid(e.to_string()))?;

    let mut escaped = String::with_capacity(text.len());
    for c in text.chars() {
        match c {
            '\n' => escaped.push_str("\\n"),
            '\t' => escaped.push_str("\\t"),
            '\\' => escaped.push_str("\\\\"),
            '!' => escaped.push_str("\\!"),
            '{' => escaped.push_str("\\{"),
            _ => escaped.push(c),
        }
    }
    Ok(escaped)
}

/// Whether the clause or header line written for `ac` holds all of its
/// annotations. A component for which it does not goes to `owl-axioms:`.
fn annotations_fit<A: ForIRI>(ac: &AnnotatedComponent<A>) -> bool {
    match &ac.component {
        // Neither `remark:` nor `property_value:` holds a language or nested
        // annotations.
        Component::OntologyAnnotation(oa) => {
            ac.ann.is_empty()
                && oa.0.ann.is_empty()
                && !matches!(oa.0.av, AnnotationValue::Literal(Literal::Language { .. }))
        }
        // These are never written as clauses.
        Component::DeclareClass(_)
        | Component::DeclareObjectProperty(_)
        | Component::DeclareDataProperty(_)
        | Component::DeclareAnnotationProperty(_)
        | Component::DeclareNamedIndividual(_)
        | Component::DeclareDatatype(_) => ac.ann.is_empty(),
        Component::AnnotationAssertion(a) => {
            let ap = a.ann.ap.0.as_ref();
            if ap == format!("{OIO}id") || ap == format!("{OIO}shorthand") {
                return ac.ann.is_empty();
            }
            // A clause has room for any number of dbxrefs, but only one
            // synonym type or xref description.
            let mut single = BTreeSet::new();
            ac.ann.iter().all(|q| {
                q.ann.is_empty()
                    && if is_clause_part(ap, q) {
                        q.ap.0.as_ref() == format!("{OIO}hasDbXref") || single.insert(&q.ap)
                    } else {
                        is_qualifier_value(q)
                    }
            })
        }
        _ => ac
            .ann
            .iter()
            .all(|q| q.ann.is_empty() && is_qualifier_value(q)),
    }
}

/// Whether an annotation on an assertion of `ap` is written as part of the
/// clause itself, rather than as a qualifier: the dbxref list of `def:` and
/// `synonym:`, a synonym's type and an xref's description.
fn is_clause_part<A: ForIRI>(ap: &str, q: &Annotation<A>) -> bool {
    let is_synonym = || {
        ["Exact", "Narrow", "Broad", "Related"]
            .iter()
            .any(|scope| ap == format!("{OIO}has{scope}Synonym"))
    };
    let key = q.ap.0.as_ref();
    if key == format!("{OIO}hasDbXref") {
        (ap == IAO_DEF || is_synonym())
            && match &q.av {
                AnnotationValue::Literal(l) => is_string(l),
                AnnotationValue::IRI(_) => true,
                _ => false,
            }
    } else if key == format!("{OIO}hasSynonymType") {
        is_synonym() && matches!(q.av, AnnotationValue::IRI(_))
    } else if key == RDFS_LABEL {
        ap == format!("{OIO}hasDbXref")
            && matches!(&q.av, AnnotationValue::Literal(l) if is_string(l))
    } else {
        false
    }
}

/// Whether a `{key="value"}` qualifier reads back as `q`: the reader takes
/// `name=` and `comment=` values as English, and any other as a string.
fn is_qualifier_value<A: ForIRI>(q: &Annotation<A>) -> bool {
    let AnnotationValue::Literal(l) = &q.av else {
        return false;
    };
    match q.ap.0.as_ref() {
        RDFS_LABEL | RDFS_COMMENT => {
            matches!(l, Literal::Language { lang, .. } if lang == "en")
        }
        _ => is_string(l),
    }
}

fn is_string<A: ForIRI>(l: &Literal<A>) -> bool {
    match l {
        Literal::Simple { .. } => true,
        Literal::Datatype { datatype_iri, .. } => {
            datatype_iri.as_ref() == "http://www.w3.org/2001/XMLSchema#string"
        }
        Literal::Language { .. } => false,
    }
}

/// Header-level component → header line, or `None`.
fn header_line<A: ForIRI>(ac: &AnnotatedComponent<A>, cz: &impl Fn(&str) -> String) -> Vec<String> {
    match &ac.component {
        Component::OntologyID(o) => {
            let Some(iri) = o.iri.as_ref().map(|i| i.to_string()) else {
                return vec![];
            };
            let ont = iri
                .strip_prefix(OBO)
                .and_then(|r| r.strip_suffix(".owl"))
                .map(String::from)
                .unwrap_or(iri);
            let mut lines = vec![format!("ontology: {ont}")];
            if let Some(viri) = &o.viri {
                let dv = viri
                    .to_string()
                    .strip_prefix(OBO)
                    .map(String::from)
                    .unwrap_or_else(|| viri.to_string());
                lines.push(format!("data-version: {dv}"));
            }
            lines
        }
        Component::Import(i) => vec![format!("import: {}", i.0)],
        Component::OntologyAnnotation(oa) => {
            let ap = oa.0.ap.0.as_ref();
            let v = value_text(&oa.0.av, cz);
            match ap {
                _ if ap == format!("{OIO}hasOBOFormatVersion") => {
                    vec![format!("format-version: {v}")]
                }
                _ if ap == format!("{OIO}default-namespace") => {
                    vec![format!("default-namespace: {v}")]
                }
                _ if ap == RDFS_COMMENT => vec![format!("remark: {}", esc_unquoted(&v))],
                // Anonymous values go to `owl-axioms:`.
                _ => property_value_clause(ap, &oa.0.av, cz)
                    .into_iter()
                    .collect(),
            }
        }
        _ => vec![],
    }
}

/// A component → the `(owner-IRI, clause-line)` pairs it contributes to a stanza.
fn clause_lines<A: ForIRI>(
    ac: &AnnotatedComponent<A>,
    cz: &impl Fn(&str) -> String,
) -> Vec<(String, String)> {
    match &ac.component {
        Component::AnnotationAssertion(a) => {
            let subj = match &a.subject {
                crate::model::AnnotationSubject::IRI(i) => i.as_ref().to_string(),
                _ => return vec![],
            };
            annotation_clause(a.ann.ap.0.as_ref(), &a.ann.av, &ac.ann, cz)
                .map(|l| vec![(subj, l)])
                .unwrap_or_default()
        }
        Component::SubClassOf(s) => {
            // The subject is a plain class, or a GCI subject
            // `C ⊓ (gci_rel some gci_filler)` → recover the gci_* qualifiers.
            let (owner, gci) = match &s.sub {
                CE::Class(c) => (c.0.as_ref().to_string(), vec![]),
                CE::ObjectIntersectionOf(v) if v.len() == 2 => match (&v[0], &v[1]) {
                    (
                        CE::Class(c),
                        CE::ObjectSomeValuesFrom {
                            ope: OPE::ObjectProperty(gr),
                            bce,
                        },
                    ) => {
                        let CE::Class(gf) = bce.as_ref() else {
                            return vec![];
                        };
                        (
                            c.0.as_ref().to_string(),
                            vec![
                                ("gci_relation".to_string(), cz(gr.0.as_ref())),
                                ("gci_filler".to_string(), cz(gf.0.as_ref())),
                            ],
                        )
                    }
                    _ => return vec![],
                },
                _ => return vec![],
            };
            let quals = qualifiers(ac, &gci, cz);
            match &s.sup {
                CE::Class(p) => vec![(owner, format!("is_a: {}{quals}", cz(p.0.as_ref())))],
                CE::ObjectSomeValuesFrom {
                    ope: OPE::ObjectProperty(r),
                    bce,
                } => {
                    if let CE::Class(f) = bce.as_ref() {
                        vec![(
                            owner,
                            format!(
                                "relationship: {} {}{quals}",
                                cz(r.0.as_ref()),
                                cz(f.0.as_ref())
                            ),
                        )]
                    } else {
                        vec![]
                    }
                }
                _ => vec![],
            }
        }
        Component::EquivalentClasses(e) if e.0.len() == 2 => {
            let CE::Class(c) = &e.0[0] else { return vec![] };
            let owner = c.0.as_ref().to_string();
            match &e.0[1] {
                CE::Class(d) => {
                    let quals = qualifiers(ac, &[], cz);
                    vec![(owner, format!("equivalent_to: {}{quals}", cz(d.0.as_ref())))]
                }
                // intersection_of / union_of are multiple lines building ONE
                // order-sensitive axiom; emit them as a single block so the
                // stanza's clause sort keeps the operands in Vec order.
                CE::ObjectIntersectionOf(v) => {
                    let quals = qualifiers(ac, &[], cz);
                    let lines: Vec<String> = v
                        .iter()
                        .filter_map(|op| {
                            Some(format!("intersection_of: {}{quals}", operand(op, cz)?))
                        })
                        .collect();
                    vec![(owner, lines.join("\n"))]
                }
                CE::ObjectUnionOf(v) => {
                    let quals = qualifiers(ac, &[], cz);
                    let lines: Vec<String> = v
                        .iter()
                        .filter_map(|op| match op {
                            CE::Class(x) => Some(format!("union_of: {}{quals}", cz(x.0.as_ref()))),
                            _ => None,
                        })
                        .collect();
                    vec![(owner, lines.join("\n"))]
                }
                _ => vec![],
            }
        }
        Component::DisjointClasses(d) if d.0.len() == 2 => {
            if let (CE::Class(a), CE::Class(b)) = (&d.0[0], &d.0[1]) {
                let quals = qualifiers(ac, &[], cz);
                vec![(
                    a.0.as_ref().to_string(),
                    format!("disjoint_from: {}{quals}", cz(b.0.as_ref())),
                )]
            } else {
                vec![]
            }
        }
        Component::DisjointObjectProperties(d) if d.0.len() == 2 => {
            if let (OPE::ObjectProperty(a), OPE::ObjectProperty(b)) = (&d.0[0], &d.0[1]) {
                let quals = qualifiers(ac, &[], cz);
                vec![(
                    a.0.as_ref().to_string(),
                    format!("disjoint_from: {}{quals}", cz(b.0.as_ref())),
                )]
            } else {
                vec![]
            }
        }
        Component::SubObjectPropertyOf(s) => {
            use crate::model::SubObjectPropertyExpression as SOPE;
            if let (
                SOPE::ObjectPropertyExpression(OPE::ObjectProperty(sub)),
                OPE::ObjectProperty(sup),
            ) = (&s.sub, &s.sup)
            {
                let quals = qualifiers(ac, &[], cz);
                vec![(
                    sub.0.as_ref().to_string(),
                    format!("is_a: {}{quals}", cz(sup.0.as_ref())),
                )]
            } else {
                vec![]
            }
        }
        Component::InverseObjectProperties(a) => {
            let quals = qualifiers(ac, &[], cz);
            vec![(
                a.0.0.as_ref().to_string(),
                format!("inverse_of: {}{quals}", cz(a.1.0.as_ref())),
            )]
        }
        Component::ObjectPropertyDomain(d) => op_class(&d.ope, &d.ce, "domain", ac, cz),
        Component::ObjectPropertyRange(r) => op_class(&r.ope, &r.ce, "range", ac, cz),
        Component::TransitiveObjectProperty(p) => characteristic(&p.0, "is_transitive", ac, cz),
        Component::SymmetricObjectProperty(p) => characteristic(&p.0, "is_symmetric", ac, cz),
        Component::ReflexiveObjectProperty(p) => characteristic(&p.0, "is_reflexive", ac, cz),
        Component::AsymmetricObjectProperty(p) => characteristic(&p.0, "is_asymmetric", ac, cz),
        Component::FunctionalObjectProperty(p) => characteristic(&p.0, "is_functional", ac, cz),
        Component::InverseFunctionalObjectProperty(p) => {
            characteristic(&p.0, "is_inverse_functional", ac, cz)
        }
        Component::ClassAssertion(a) => {
            if let (CE::Class(c), Individual::Named(i)) = (&a.ce, &a.i) {
                let quals = qualifiers(ac, &[], cz);
                vec![(
                    i.0.as_ref().to_string(),
                    format!("instance_of: {}{quals}", cz(c.0.as_ref())),
                )]
            } else {
                vec![]
            }
        }
        Component::ObjectPropertyAssertion(a) => {
            if let (OPE::ObjectProperty(r), Individual::Named(from), Individual::Named(to)) =
                (&a.ope, &a.from, &a.to)
            {
                let quals = qualifiers(ac, &[], cz);
                vec![(
                    from.0.as_ref().to_string(),
                    format!(
                        "relationship: {} {}{quals}",
                        cz(r.0.as_ref()),
                        cz(to.0.as_ref())
                    ),
                )]
            } else {
                vec![]
            }
        }
        _ => vec![],
    }
}

/// An intersection_of operand: a genus (Class) or a differentia (R some F).
fn operand<A: ForIRI>(op: &CE<A>, cz: &impl Fn(&str) -> String) -> Option<String> {
    match op {
        CE::Class(c) => Some(cz(c.0.as_ref())),
        CE::ObjectSomeValuesFrom { ope, bce } => {
            if let (OPE::ObjectProperty(r), CE::Class(f)) = (ope, bce.as_ref()) {
                Some(format!("{} {}", cz(r.0.as_ref()), cz(f.0.as_ref())))
            } else {
                None
            }
        }
        _ => None,
    }
}

fn op_class<A: ForIRI>(
    ope: &OPE<A>,
    ce: &CE<A>,
    tag: &str,
    ac: &AnnotatedComponent<A>,
    cz: &impl Fn(&str) -> String,
) -> Vec<(String, String)> {
    if let (OPE::ObjectProperty(p), CE::Class(c)) = (ope, ce) {
        let quals = qualifiers(ac, &[], cz);
        vec![(
            p.0.as_ref().to_string(),
            format!("{tag}: {}{quals}", cz(c.0.as_ref())),
        )]
    } else {
        vec![]
    }
}

fn characteristic<A: ForIRI>(
    ope: &OPE<A>,
    tag: &str,
    ac: &AnnotatedComponent<A>,
    cz: &impl Fn(&str) -> String,
) -> Vec<(String, String)> {
    if let OPE::ObjectProperty(p) = ope {
        let quals = qualifiers(ac, &[], cz);
        vec![(p.0.as_ref().to_string(), format!("{tag}: true{quals}"))]
    } else {
        vec![]
    }
}

/// Map an annotation on an entity to its OBO clause line (or `None` to skip:
/// `oboInOwl:id` and `oboInOwl:shorthand` are regenerated by the reader).
fn annotation_clause<A: ForIRI>(
    ap: &str,
    av: &AnnotationValue<A>,
    axiom_ann: &crate::model::AnnotationSet<A>,
    cz: &impl Fn(&str) -> String,
) -> Option<String> {
    // def and synonym require a `[xref…]` list in the grammar even when empty,
    // so the bracket is always emitted (a source `def: "x" []` has no dbxref
    // annotations, but must still round-trip to `def: "x" []`).
    let dbxrefs = collect_dbxrefs(axiom_ann, cz);
    let brack = format!(" [{}]", dbxrefs.join(", "));
    let text = av_lit(av);
    // A synonym's type (`hasSynonymType`, an IRI) sits between the scope and the
    // `[xref…]` list; without it the synonym round-trips lossily.
    let syn_type = axiom_ann
        .iter()
        .find(|a| a.ap.0.as_ref() == format!("{OIO}hasSynonymType"))
        .and_then(|a| av_iri(&a.av, cz))
        .map(|t| format!(" {t}"))
        .unwrap_or_default();
    let scope = |s: &str| {
        Some(format!(
            "synonym: \"{}\" {s}{syn_type}{}",
            esc_quoted(&av_lit(av)?),
            brack
        ))
    };
    // A single xref's description is carried as an `rdfs:label` axiom annotation.
    let xref_desc = axiom_ann
        .iter()
        .find(|a| a.ap.0.as_ref() == RDFS_LABEL && is_clause_part(ap, a))
        .and_then(|a| av_lit(&a.av))
        .map(|d| format!(" \"{}\"", esc_quoted(&d)))
        .unwrap_or_default();
    let quals = meta_quals(ap, axiom_ann, cz);
    let base = match ap {
        _ if ap == RDFS_LABEL => format!("name: {}", esc_unquoted(&text?)),
        _ if ap == RDFS_COMMENT => format!("comment: {}", esc_unquoted(&text?)),
        _ if ap == IAO_DEF => format!("def: \"{}\"{brack}", esc_quoted(&text?)),
        // A `namespace:` value must be a single id; the OWL API's own OBO
        // parser rejects one with internal whitespace (real ontologies such
        // as DPO and FB-CV hold one anyway), so that case is written as a
        // `property_value` instead.
        _ if ap == format!("{OIO}hasOBONamespace")
            && text
                .as_deref()
                .is_some_and(|t| !t.contains(char::is_whitespace)) =>
        {
            format!("namespace: {}", esc_unquoted(&text?))
        }
        // An `alt_id:` value must be a single id; anything else (a list, or an id
        // with internal whitespace) is written as a `property_value` instead.
        _ if ap == format!("{OIO}hasAlternativeId")
            && text
                .as_deref()
                .is_some_and(|t| !t.contains(char::is_whitespace)) =>
        {
            format!("alt_id: {}", esc_unquoted(&text?))
        }
        _ if ap == format!("{OIO}is_metadata_tag") => "is_metadata_tag: true".to_string(),
        // A dbxref's value is usually a literal id string, but a source can
        // hold it as an IRI (e.g. an ORCID URL) instead -- `av_lit` alone
        // would drop it, so fall back to the compressed IRI text.
        _ if ap == format!("{OIO}hasDbXref") => {
            format!("xref: {}{xref_desc}", esc_unquoted(&dbxref_text(av, cz)?))
        }
        _ if ap == format!("{OIO}created_by") => format!("created_by: {}", esc_unquoted(&text?)),
        _ if ap == format!("{OIO}creation_date") => {
            format!("creation_date: {}", esc_unquoted(&text?))
        }
        _ if ap == format!("{OIO}hasExactSynonym") => scope("EXACT")?,
        _ if ap == format!("{OIO}hasNarrowSynonym") => scope("NARROW")?,
        _ if ap == format!("{OIO}hasBroadSynonym") => scope("BROAD")?,
        _ if ap == format!("{OIO}hasRelatedSynonym") => scope("RELATED")?,
        _ if ap == format!("{OIO}inSubset") => format!("subset: {}", av_iri(av, cz)?),
        _ if ap == format!("{OIO}consider") => format!("consider: {}", av_iri(av, cz)?),
        _ if ap == IAO_REPLACED_BY => format!("replaced_by: {}", av_iri(av, cz)?),
        _ if ap == OWL_DEPRECATED => "is_obsolete: true".to_string(),
        _ if ap == format!("{OIO}id") || ap == format!("{OIO}shorthand") => return None,
        _ => property_value_clause(ap, av, cz)?,
    };
    Some(format!("{base}{quals}"))
}

/// A `property_value:` clause: relation + IRI target or (typed) literal.
fn property_value_clause<A: ForIRI>(
    ap: &str,
    av: &AnnotationValue<A>,
    cz: &impl Fn(&str) -> String,
) -> Option<String> {
    Some(match av {
        AnnotationValue::IRI(i) => format!("property_value: {} {}", cz(ap), cz(i.as_ref())),
        AnnotationValue::Literal(Literal::Datatype {
            literal,
            datatype_iri,
        }) => format!(
            "property_value: {} \"{}\" {}",
            cz(ap),
            esc_quoted(literal),
            cz(datatype_iri.as_ref())
        ),
        AnnotationValue::Literal(l) => format!(
            "property_value: {} \"{}\" xsd:string",
            cz(ap),
            esc_quoted(&literal_text(l))
        ),
        _ => return None,
    })
}

/// The trailing `{key="value", …}` block for a meta clause: every axiom
/// annotation which is not part of the clause itself.
fn meta_quals<A: ForIRI>(
    ap: &str,
    anns: &crate::model::AnnotationSet<A>,
    cz: &impl Fn(&str) -> String,
) -> String {
    let mut qs: Vec<String> = anns
        .iter()
        .filter(|a| !is_clause_part(ap, a))
        .filter_map(|a| {
            Some(format!(
                "{}=\"{}\"",
                short_key(a.ap.0.as_ref(), cz),
                esc_quoted(&av_lit(&a.av)?)
            ))
        })
        .collect();
    qs.sort();
    if qs.is_empty() {
        String::new()
    } else {
        format!(" {{{}}}", qs.join(", "))
    }
}

fn collect_dbxrefs<A: ForIRI>(
    anns: &crate::model::AnnotationSet<A>,
    cz: &impl Fn(&str) -> String,
) -> Vec<String> {
    anns.iter()
        .filter(|a| a.ap.0.as_ref() == format!("{OIO}hasDbXref"))
        .filter_map(|a| dbxref_text(&a.av, cz).as_deref().map(esc_xref))
        .collect()
}

/// A dbxref's text: its literal id string, or, when the source recorded it
/// as an IRI (e.g. an ORCID URL) rather than a string, the compressed IRI.
fn dbxref_text<A: ForIRI>(av: &AnnotationValue<A>, cz: &impl Fn(&str) -> String) -> Option<String> {
    av_lit(av).or_else(|| av_iri(av, cz))
}

/// Escape a dbxref id for the `[…]` list: `,` and `]` delimit the list and `\`
/// is the escape char, so all three are backslash-escaped (the reader unescapes
/// them). Without this, a dbxref containing a comma re-reads as two xrefs. A
/// raw newline or tab (real ontologies such as FYPO hold one) is escaped too,
/// as `XrefChar` excludes it and would otherwise break the list mid-line.
fn esc_xref(s: &str) -> String {
    s.replace('\\', "\\\\")
        .replace(',', "\\,")
        .replace(']', "\\]")
        .replace('\n', "\\n")
        .replace('\t', "\\t")
}

/// Trailing `{key="value"}` qualifier block from an axiom's annotations.
fn qualifiers<A: ForIRI>(
    ac: &AnnotatedComponent<A>,
    extra: &[(String, String)],
    cz: &impl Fn(&str) -> String,
) -> String {
    let mut qs: Vec<String> = ac
        .ann
        .iter()
        .filter_map(|a| {
            let key = short_key(a.ap.0.as_ref(), cz);
            Some(format!("{key}=\"{}\"", esc_quoted(&av_lit(&a.av)?)))
        })
        .collect();
    qs.extend(extra.iter().map(|(k, v)| format!("{k}=\"{v}\"")));
    qs.sort();
    if qs.is_empty() {
        String::new()
    } else {
        format!(" {{{}}}", qs.join(", "))
    }
}

/// A qualifier key: an oboInOwl-local property is written bare, the two
/// builtin synonyms shared with the top-level name:/comment: tags are
/// written bare too (oboformat/ROBOT), else compressed.
fn short_key(ap: &str, cz: &impl Fn(&str) -> String) -> String {
    match ap {
        RDFS_LABEL => "name".to_string(),
        RDFS_COMMENT => "comment".to_string(),
        _ => ap
            .strip_prefix(OIO)
            .map(String::from)
            .unwrap_or_else(|| cz(ap)),
    }
}

fn av_lit<A: ForIRI>(av: &AnnotationValue<A>) -> Option<String> {
    match av {
        AnnotationValue::Literal(l) => Some(literal_text(l)),
        _ => None,
    }
}

fn av_iri<A: ForIRI>(av: &AnnotationValue<A>, cz: &impl Fn(&str) -> String) -> Option<String> {
    match av {
        AnnotationValue::IRI(i) => Some(cz(i.as_ref())),
        _ => None,
    }
}

/// Escape a value for an OBO **quoted** string (`def`/`synonym`/property_value
/// literal): a bare `"` ends the string, so `\` and `"` must be escaped, plus
/// the whitespace escapes. Reversed by the reader's `unescape`.
fn esc_quoted(s: &str) -> String {
    s.replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n")
        .replace('\t', "\\t")
}

/// Escape a value for an OBO **unquoted** clause (`name`/`comment`/…): the
/// grammar's OboChar treats `\`, `!` (comment) and `{` (qualifier) as special,
/// and the value runs to end-of-line, so those plus newlines/tabs are escaped.
fn esc_unquoted(s: &str) -> String {
    s.replace('\\', "\\\\")
        .replace('\n', "\\n")
        .replace('\t', "\\t")
        .replace('!', "\\!")
        .replace('{', "\\{")
}

fn literal_text<A: ForIRI>(l: &Literal<A>) -> String {
    match l {
        Literal::Simple { literal } => literal.clone(),
        Literal::Language { literal, .. } => literal.clone(),
        Literal::Datatype { literal, .. } => literal.clone(),
    }
}

fn value_text<A: ForIRI>(av: &AnnotationValue<A>, cz: &impl Fn(&str) -> String) -> String {
    match av {
        AnnotationValue::Literal(l) => literal_text(l),
        AnnotationValue::IRI(i) => cz(i.as_ref()),
        AnnotationValue::AnonymousIndividual(a) => a.0.as_ref().to_string(),
    }
}

/// Compress an IRI to an OBO id: the inverse of the reader's `expand`.
fn compress(iri: &str, onto_ns: Option<&str>, idspaces: &[(String, String)]) -> String {
    // A declared idspace wins (most specific first, already sorted by URL length).
    for (pre, url) in idspaces {
        if let Some(local) = iri.strip_prefix(url.as_str()) {
            return format!("{pre}:{local}");
        }
    }
    if let Some(ns) = onto_ns {
        if let Some(local) = iri.strip_prefix(ns) {
            return local.to_string(); // ontology-native bare name
        }
    }
    if let Some(rest) = iri.strip_prefix(OBO) {
        if let Some((pre, local)) = rest.split_once('_') {
            if !pre.is_empty() && !local.is_empty() && !local.contains('_') {
                return format!("{pre}:{local}");
            }
        }
        // No unambiguous `PREFIX:LOCAL` (local has underscores, or no `_` at
        // all): emitting the bare `rest` would re-read via the ontology `#`
        // namespace to a different IRI, so emit the full IRI (a URL id, which
        // round-trips exactly). e.g. `obo/OBO_REL_has_quality`.
        return iri.to_string();
    }
    for (ns, p) in [
        ("http://www.w3.org/2001/XMLSchema#", "xsd"),
        ("http://www.w3.org/1999/02/22-rdf-syntax-ns#", "rdf"),
        ("http://www.w3.org/2000/01/rdf-schema#", "rdfs"),
        ("http://www.w3.org/2002/07/owl#", "owl"),
    ] {
        if let Some(local) = iri.strip_prefix(ns) {
            return format!("{p}:{local}");
        }
    }
    iri.to_string()
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeSet;
    use std::fs::read_dir;
    use std::path::PathBuf;

    use rstest::rstest;

    use crate::model::{AnnotatedComponent, Ontology, RcStr};
    use crate::ontology::component_mapped::ComponentMappedOntology;
    use crate::ontology::set::SetOntology;

    fn read(s: &str) -> SetOntology<RcStr> {
        crate::io::obo::reader::read::<RcStr, _, SetOntology<RcStr>, _>(
            &mut s.as_bytes(),
            Default::default(),
        )
        .unwrap()
        .0
    }

    fn axioms<O: Ontology<RcStr>>(ont: &O) -> BTreeSet<String> {
        ont.iter().map(|ac| format!("{ac:?}")).collect()
    }

    #[test]
    fn doc_iri_is_not_written() {
        let b = crate::model::Build::new_rc();
        let mut cmo = ComponentMappedOntology::<RcStr, AnnotatedComponent<RcStr>>::default();
        crate::model::MutableOntology::insert(
            &mut cmo,
            crate::model::DocIRI(b.iri("file://small.owl")),
        );
        let out = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert!(!out.contains("small.owl"), "{out}");
    }

    fn idless_ontology() -> ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> {
        use crate::model::*;
        let b = Build::new_rc();
        let mut cmo = ComponentMappedOntology::<RcStr, AnnotatedComponent<RcStr>>::default();
        let c = b.class("http://purl.obolibrary.org/obo/GO_0000001");
        cmo.insert(DeclareClass(c.clone()));
        cmo.insert(AnnotationAssertion {
            subject: AnnotationSubject::IRI(c.0.clone()),
            ann: Annotation {
                ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#label"),
                av: AnnotationValue::Literal(Literal::Simple {
                    literal: "imported label".to_string(),
                }),
                ann: Default::default(),
            },
        });
        cmo
    }

    /// An entity with no oboInOwl:id, such as an imported one, keeps its
    /// annotations as a stanza.
    #[test]
    fn annotation_on_entity_without_id_gets_a_stanza() {
        let out =
            String::from_utf8(super::write(Vec::new(), &idless_ontology(), None).unwrap()).unwrap();
        assert!(
            out.contains("[Term]\nid: GO:0000001\nname: imported label"),
            "{out}"
        );
    }

    #[test]
    fn streamed_annotation_on_entity_without_id_gets_a_stanza() {
        use crate::io::StreamComponent;
        let items: Vec<crate::io::Result<StreamComponent<AnnotatedComponent<RcStr>>>> =
            idless_ontology()
                .iter()
                .cloned()
                .map(|ac| Ok(StreamComponent::Component(ac)))
                .collect();
        let out = String::from_utf8(
            super::write_stream_chunked(Vec::new(), items.into_iter(), 1).unwrap(),
        )
        .unwrap();
        assert!(
            out.contains("id: GO:0000001\nname: imported label"),
            "{out}"
        );
    }

    /// A declaration may arrive in a later chunk than the entity's id, so a
    /// stanza with no clause waits for it.
    #[test]
    fn streamed_declaration_after_id_gives_a_typedef() {
        use crate::io::StreamComponent;
        use crate::model::*;
        let b = Build::new_rc();
        let iri = "http://purl.obolibrary.org/obo/BFO_0000050";
        let id: AnnotatedComponent<RcStr> = AnnotationAssertion {
            subject: AnnotationSubject::IRI(b.iri(iri)),
            ann: Annotation {
                ap: b.annotation_property("http://www.geneontology.org/formats/oboInOwl#id"),
                av: AnnotationValue::Literal(Literal::Simple {
                    literal: "BFO:0000050".to_string(),
                }),
                ann: Default::default(),
            },
        }
        .into();
        let declaration = DeclareObjectProperty(b.object_property(iri)).into();
        // Between them, so that the two fall in different chunks.
        let other = DeclareClass(b.class("http://purl.obolibrary.org/obo/GO_0000001")).into();
        let items = [id, other, declaration].map(|ac| Ok(StreamComponent::Component(ac)));
        let out = String::from_utf8(
            super::write_stream_chunked(Vec::new(), items.into_iter(), 1).unwrap(),
        )
        .unwrap();
        assert!(out.contains("[Typedef]\nid: BFO:0000050"), "{out}");
        assert!(!out.contains("[Term]"), "{out}");
    }

    /// The annotated clauses the OWL API cannot write to every format of a
    /// fixture keep their annotations as qualifiers too.
    #[test]
    fn instance_and_inverse_annotations_round_trip() {
        let ont = read(
            "ontology: t\n\n[Instance]\nid: T:1\ninstance_of: T:2 {comment=\"a \\\"b\\\"\"}\n\
             relationship: T:3 T:4 {comment=\"fact\"}\n\n\
             [Typedef]\nid: T:5\ninverse_of: T:6 {comment=\"inverse\"}\n",
        );
        let annotated = ont.iter().filter(|ac| !ac.ann.is_empty()).count();
        assert_eq!(annotated, 3, "{ont:?}");
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> =
            ont.iter().cloned().collect();
        let out = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert_eq!(axioms(&ont), axioms(&read(&out)), "{out}");
    }

    /// Ontology annotations are written as `property_value:`, or to
    /// `owl-axioms:` where that cannot hold them, whether or not their
    /// property is declared.
    #[test]
    fn ontology_annotations_round_trip() {
        use crate::io::StreamComponent;
        use crate::model::*;
        let b = Build::new_rc();
        let iri = b.iri("http://purl.obolibrary.org/obo/t.owl");
        let comps: Vec<AnnotatedComponent<RcStr>> = vec![
            OntologyID {
                iri: Some(iri),
                viri: None,
            }
            .into(),
            OntologyAnnotation(Annotation {
                ap: b.annotation_property("http://purl.org/dc/elements/1.1/title"),
                av: AnnotationValue::Literal(Literal::Simple {
                    literal: "A title".to_string(),
                }),
                ann: Default::default(),
            })
            .into(),
            OntologyAnnotation(Annotation {
                ap: b.annotation_property("http://www.example.com/seen"),
                av: AnnotationValue::IRI(b.iri("http://www.example.com/x")),
                ann: Default::default(),
            })
            .into(),
        ];
        let mut comps = comps;
        comps.push(
            OntologyAnnotation(Annotation {
                ap: b.annotation_property("http://purl.org/dc/elements/1.1/description"),
                av: AnnotationValue::Literal(Literal::Language {
                    literal: "Une description".to_string(),
                    lang: "fr".to_string(),
                }),
                ann: Default::default(),
            })
            .into(),
        );
        let annotations = |ont: &SetOntology<RcStr>| -> BTreeSet<String> {
            ont.iter()
                .filter(|ac| matches!(ac.component, Component::OntologyAnnotation(_)))
                .map(|ac| format!("{ac:?}"))
                .collect()
        };
        let expected = annotations(&comps.iter().cloned().collect());

        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> =
            comps.iter().cloned().collect();
        let batch = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        let items = comps
            .into_iter()
            .map(|ac| Ok(StreamComponent::Component(ac)));
        let streamed =
            String::from_utf8(super::write_stream_chunked(Vec::new(), items, 1).unwrap()).unwrap();
        for out in [batch, streamed] {
            assert!(
                out.contains("property_value: http://www.example.com/seen"),
                "{out}"
            );
            assert_eq!(expected, annotations(&read(&out)), "{out}");
        }
    }

    /// An annotation property with no oboInOwl:id reads back as one, not as
    /// an object property.
    #[test]
    fn annotation_property_without_id_stays_an_annotation_property() {
        use crate::model::*;
        let b = Build::new_rc();
        let iri = "http://purl.obolibrary.org/obo/IAO_0000111";
        let mut cmo = ComponentMappedOntology::<RcStr, AnnotatedComponent<RcStr>>::default();
        cmo.insert(DeclareAnnotationProperty(b.annotation_property(iri)));
        cmo.insert(AnnotationAssertion {
            subject: AnnotationSubject::IRI(b.iri(iri)),
            ann: Annotation {
                ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#label"),
                av: AnnotationValue::Literal(Literal::Simple {
                    literal: "editor preferred term".to_string(),
                }),
                ann: Default::default(),
            },
        });
        let out = super::write(Vec::new(), &cmo, None).unwrap();
        let back = read(std::str::from_utf8(&out).unwrap());
        let kinds: Vec<_> = back
            .iter()
            .filter_map(|ac| match &ac.component {
                Component::DeclareObjectProperty(d) if d.0.0.as_ref() == iri => Some("object"),
                Component::DeclareAnnotationProperty(d) if d.0.0.as_ref() == iri => {
                    Some("annotation")
                }
                _ => None,
            })
            .collect();
        assert_eq!(kinds, ["annotation"], "{}", String::from_utf8_lossy(&out));
    }

    /// ROBOT cannot read an `[Instance]` stanza, so an individual with no
    /// oboInOwl:id is carried by `owl-axioms:`.
    #[test]
    fn individual_without_id_gets_no_instance_stanza() {
        let ont = idless_individual_ontology();
        let out = super::write(Vec::new(), &ont, None).unwrap();
        check_idless_individual(&ont, std::str::from_utf8(&out).unwrap());
    }

    /// The same through the streaming writer, a component per chunk.
    #[test]
    fn streamed_individual_without_id_gets_no_instance_stanza() {
        let ont = idless_individual_ontology();
        let items = ont
            .iter()
            .map(|ac| Ok(crate::io::StreamComponent::Component(ac.clone())));
        let out = super::write_stream_chunked(Vec::new(), items, 1).unwrap();
        check_idless_individual(&ont, std::str::from_utf8(&out).unwrap());
    }

    fn idless_individual_ontology() -> ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> {
        use crate::model::*;
        let b = Build::new_rc();
        let iri = "http://purl.obolibrary.org/obo/IAO_0000125";
        let mut cmo = ComponentMappedOntology::<RcStr, AnnotatedComponent<RcStr>>::default();
        cmo.insert(DeclareNamedIndividual(b.named_individual(iri)));
        for (ap, literal) in [
            (
                "http://www.w3.org/2000/01/rdf-schema#label",
                "an individual",
            ),
            ("http://www.w3.org/2002/07/owl#deprecated", "true"),
        ] {
            cmo.insert(AnnotationAssertion {
                subject: AnnotationSubject::IRI(b.iri(iri)),
                ann: Annotation {
                    ap: b.annotation_property(ap),
                    av: AnnotationValue::Literal(Literal::Simple {
                        literal: literal.to_string(),
                    }),
                    ann: Default::default(),
                },
            });
        }
        cmo.insert(ClassAssertion {
            ce: b.class("http://purl.obolibrary.org/obo/IAO_0000078").into(),
            i: b.named_individual(iri).into(),
        });
        cmo
    }

    fn check_idless_individual(
        ont: &ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>>,
        out: &str,
    ) {
        assert!(!out.contains("[Instance]"), "{out}");
        let back = read(out);
        for ac in ont.iter() {
            assert!(
                back.iter().any(|b| b == ac),
                "lost {:?} from:\n{out}",
                ac.component
            );
        }
    }

    /// read(write(read(x))) == read(x) over every fixture in the oracle corpus.
    #[test]
    fn round_trip_corpus() {
        let mut failures = Vec::new();
        for entry in read_dir("./src/ont/obo").unwrap() {
            let path: PathBuf = entry.unwrap().path();
            if path.extension().is_none_or(|e| e != "obo") {
                continue;
            }
            let doc = std::fs::read_to_string(&path).unwrap();
            let b = crate::model::Build::new_rc();
            let (a, prefixes) = crate::io::obo::reader::read::<RcStr, _, SetOntology<RcStr>, _>(
                &mut doc.as_bytes(),
                crate::io::ParserConfiguration::new(&b),
            )
            .unwrap();
            let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
            let out = super::write(Vec::new(), &cmo, Some(&prefixes)).unwrap();
            let text = String::from_utf8(out).unwrap();
            let b = read(&text);

            let (sa, sb) = (axioms(&a), axioms(&b));
            let name = path.file_name().unwrap().to_string_lossy().to_string();
            if sa != sb {
                let lost: Vec<_> = sa.difference(&sb).cloned().collect();
                let gained: Vec<_> = sb.difference(&sa).cloned().collect();
                println!("\n=== {name} NOT stable ===\n--- OBO written ---\n{text}");
                for l in &lost {
                    println!("  lost:   {l}");
                }
                for g in &gained {
                    println!("  gained: {g}");
                }
                failures.push(name);
            } else {
                println!("{name}: round-trip stable ({} axioms)", sa.len());
            }
        }
        assert!(failures.is_empty(), "round-trip failed for: {failures:?}");
    }

    /// read(write(read(x))) == read(x), individually per bubo-generated
    /// fixture -- the same property `round_trip_corpus` checks for the
    /// hand-written oracle corpus, but one reportable case per file.
    #[rstest]
    fn round_trip_resource(#[files("src/ont/owl-obo/*.obo")] resource: PathBuf) {
        let doc = std::fs::read_to_string(&resource).unwrap();
        let b = crate::model::Build::new_rc();
        let (a, prefixes) = crate::io::obo::reader::read::<RcStr, _, SetOntology<RcStr>, _>(
            &mut doc.as_bytes(),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap();
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let out = super::write(Vec::new(), &cmo, Some(&prefixes)).unwrap();
        let bont = read(&String::from_utf8(out).unwrap());

        assert_eq!(axioms(&a), axioms(&bont));
    }

    /// A component with no native OBO representation (a SWRL rule, here)
    /// falls back to the `owl-axioms:` escape hatch on write, the inverse of
    /// the reader parsing that tag -- #272's other half.
    #[test]
    fn unrepresentable_axiom_round_trips_via_owl_axioms() {
        let doc = "ontology: http://example.org/onto\n\
                   owl-axioms: \\n\\nOntology(\\n\\nDLSafeRule(\
                   Body(ClassAtom(<http://example.org/onto#A> Variable(<http://example.org/onto#x>)))\
                   Head(ClassAtom(<http://example.org/onto#B> Variable(<http://example.org/onto#x>))))\\n)\n";
        let a = read(doc);
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let out = super::write(Vec::new(), &cmo, None).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert!(text.contains("owl-axioms:"), "got:\n{text}");

        let b = read(&text);
        assert_eq!(axioms(&a), axioms(&b));
    }

    /// alt_id round-trips: the writer emits `alt_id:` from hasAlternativeId and
    /// omits the materialised deprecated stub (the reader regenerates it).
    /// (Kept out of the oracle corpus: our reader emits two builtin-metadata
    /// annotations ROBOT does not for alt_id stubs.)
    #[test]
    fn alt_id_round_trips() {
        let doc = "format-version: 1.2\nontology: t\n\n\
                   [Term]\nid: GO:0001\nname: c\nalt_id: GO:0002\n";
        let a = read(doc);
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let out = super::write(Vec::new(), &cmo, None).unwrap();
        let b = read(&String::from_utf8(out).unwrap());
        assert_eq!(axioms(&a), axioms(&b), "alt_id must round-trip");
        // and the written form uses `alt_id:`, not property_value
        let text = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert!(text.contains("alt_id: GO:0002"), "got:\n{text}");
    }

    /// `disjoint_from:` in a `[Typedef]` is a DisjointObjectProperties axiom.
    #[test]
    fn typedef_disjoint_from_round_trips() {
        let doc = "format-version: 1.2\nontology: t\n\n\
                   [Typedef]\nid: r\ndisjoint_from: s {comment=\"why\"}\n";
        let a = read(doc);
        assert!(a.iter().any(|ac| matches!(
            &ac.component,
            crate::model::Component::DisjointObjectProperties(d) if d.0.len() == 2 && !ac.ann.is_empty()
        )));
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let text = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert!(
            text.contains("disjoint_from: s {comment=\"why\"}"),
            "got:\n{text}"
        );
        assert_eq!(axioms(&a), axioms(&read(&text)));
    }

    /// Qualifiers on `intersection_of:` and `union_of:` clauses annotate the
    /// one equivalence axiom they build.
    #[test]
    fn intersection_and_union_qualifiers_round_trip() {
        let doc = "format-version: 1.2\nontology: t\n\n\
                   [Term]\nid: A\nintersection_of: B {comment=\"i\"}\n\
                   intersection_of: r C {comment=\"i\"}\n\n\
                   [Term]\nid: E\nunion_of: B {comment=\"u\"}\nunion_of: C\n";
        let a = read(doc);
        let annotated = a
            .iter()
            .filter(|ac| {
                matches!(&ac.component, crate::model::Component::EquivalentClasses(_))
                    && ac.ann.len() == 1
            })
            .count();
        assert_eq!(annotated, 2);
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let text = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert!(
            text.contains("intersection_of: r C {comment=\"i\"}"),
            "got:\n{text}"
        );
        assert_eq!(axioms(&a), axioms(&read(&text)));
    }

    /// The OWL API writes an IRI value as a quoted string with no datatype,
    /// and reads it back as the IRI.
    #[test]
    fn quoted_value_with_no_datatype_is_an_iri() {
        let doc = "format-version: 1.2\nontology: t\n\
                   property_value: http://example.org/p \"http://example.org/v\"\n";
        let a = read(doc);
        assert!(a.iter().any(|ac| matches!(
            &ac.component,
            crate::model::Component::OntologyAnnotation(o)
                if matches!(&o.0.av, crate::model::AnnotationValue::IRI(i) if i.as_ref() == "http://example.org/v")
        )));
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let text = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert_eq!(axioms(&a), axioms(&read(&text)), "got:\n{text}");
    }

    /// A `def:`'s dbxref is usually a literal id string, but a source can
    /// hold `hasDbXref` as an IRI instead (e.g. ROBOT emits an ORCID URL as
    /// `rdf:resource`, not a string) -- that must still reach the `[...]`
    /// list rather than being silently dropped.
    #[test]
    fn def_dbxref_as_iri_round_trips() {
        let doc = "Ontology(<http://example.org/onto>\n\
                   Declaration(Class(<http://example.org/onto#A>))\n\
                   AnnotationAssertion(<http://www.geneontology.org/formats/oboInOwl#id> <http://example.org/onto#A> \"A\")\n\
                   AnnotationAssertion(Annotation(<http://www.geneontology.org/formats/oboInOwl#hasDbXref> <http://orcid.org/0000-0002-6601-2165>) <http://purl.obolibrary.org/obo/IAO_0000115> <http://example.org/onto#A> \"some definition\")\n\
                   )\n";
        let (o, pm): (SetOntology<RcStr>, curie::PrefixMapping) =
            crate::io::ofn::reader::read(&mut doc.as_bytes(), Default::default()).unwrap();

        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = o.into();
        let out = super::write(Vec::new(), &cmo, Some(&pm)).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert!(
            text.contains("def: \"some definition\" [http://orcid.org/0000-0002-6601-2165]"),
            "got:\n{text}"
        );
    }

    /// An axiom with annotations that no qualifier can hold is written to
    /// `owl-axioms:`, and reads back with all of them.
    #[test]
    fn annotations_beyond_qualifiers_round_trip() {
        let ex = "http://example.org/onto#";
        let oio = "http://www.geneontology.org/formats/oboInOwl#";
        let comment = "http://www.w3.org/2000/01/rdf-schema#comment";
        let label = "http://www.w3.org/2000/01/rdf-schema#label";
        let annotations = [
            format!("Annotation(<{ex}p> <{ex}value>)"),
            format!("Annotation(<{ex}p> \"v\"@fr)"),
            format!("Annotation(<{ex}p> \"1\"^^<http://www.w3.org/2001/XMLSchema#integer>)"),
            format!("Annotation(Annotation(<{ex}p> \"inner\") <{ex}p> \"outer\")"),
            format!("Annotation(<{comment}> \"no language\")"),
            format!("Annotation(<{comment}> \"v\"@de)"),
        ];
        let name = |n: &str| format!("<{ex}{n}>");
        let mut axioms_in = Vec::new();
        for (i, ann) in annotations.iter().enumerate() {
            let c = name(&format!("C{i}"));
            axioms_in.push(format!("SubClassOf({ann} {c} {})", name("D")));
            axioms_in.push(format!(
                "AnnotationAssertion({ann} <{label}> {c} \"a class\")"
            ));
        }
        axioms_in.push(format!(
            "Declaration({} Class({}))",
            annotations[0],
            name("E")
        ));
        // Annotations that only mean something on another kind of clause.
        axioms_in.push(format!(
            "AnnotationAssertion(Annotation(<{label}> \"d\") <{label}> {} \"a class\")",
            name("F")
        ));
        axioms_in.push(format!(
            "AnnotationAssertion(Annotation(<{oio}hasSynonymType> {}) <{label}> {} \"a class\")",
            name("t"),
            name("G")
        ));
        let doc = format!(
            "Ontology(<http://example.org/onto>\n\
             Annotation(Annotation(<{ex}p> \"inner\") <{comment}> \"a remark\")\n{}\n)\n",
            axioms_in.join("\n")
        );
        let (a, pm): (SetOntology<RcStr>, curie::PrefixMapping) =
            crate::io::ofn::reader::read(&mut doc.as_bytes(), Default::default()).unwrap();

        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let text = String::from_utf8(super::write(Vec::new(), &cmo, Some(&pm)).unwrap()).unwrap();
        let lost: Vec<_> = axioms(&a)
            .difference(&axioms(&read(&text)))
            .cloned()
            .collect();
        assert!(lost.is_empty(), "lost {lost:#?} from:\n{text}");
    }

    /// A dbxref on a clause with no `[...]` list is written as a qualifier.
    #[test]
    fn dbxref_on_name_is_a_qualifier() {
        let doc = "format-version: 1.2\nontology: t\n\n\
                   [Term]\nid: A\nname: a {hasDbXref=\"X:1\"}\n";
        let a = read(doc);
        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = a.clone().into();
        let text = String::from_utf8(super::write(Vec::new(), &cmo, None).unwrap()).unwrap();
        assert!(text.contains("name: a {hasDbXref=\"X:1\"}"), "got:\n{text}");
        assert_eq!(axioms(&a), axioms(&read(&text)));
    }

    /// A relation imported from another OBO namespace (e.g. PATO's
    /// `different_in_magnitude_relative_to`, re-declared by an importing
    /// ontology such as PLANP) still carries PATO's own bare `oboInOwl:id`.
    /// Writing that bare id verbatim as this ontology's stanza id would
    /// silently re-home the relation under the writing ontology's own `#`
    /// namespace on reread -- it must be written as the full IRI instead.
    #[test]
    fn foreign_namespace_id_is_not_reused_verbatim() {
        let pato_iri = "http://purl.obolibrary.org/obo/pato#different_in_magnitude_relative_to";
        let doc = format!(
            "Ontology(<http://purl.obolibrary.org/obo/planp.owl>\n\
             Declaration(ObjectProperty(<{pato_iri}>))\n\
             AnnotationAssertion(<http://www.geneontology.org/formats/oboInOwl#id> <{pato_iri}> \"different_in_magnitude_relative_to\")\n\
             )\n"
        );
        let (o, pm): (SetOntology<RcStr>, curie::PrefixMapping) =
            crate::io::ofn::reader::read(&mut doc.as_bytes(), Default::default()).unwrap();

        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = o.clone().into();
        let out = super::write(Vec::new(), &cmo, Some(&pm)).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert!(
            text.contains(&format!("id: {pato_iri}")),
            "must keep the full foreign-namespace IRI as the id, got:\n{text}"
        );
        assert!(
            !text.contains("id: different_in_magnitude_relative_to"),
            "must not re-home the relation under planp's own namespace, got:\n{text}"
        );

        // Not a full `axioms(o) == axioms(b)` round-trip: `o`'s oboInOwl:id
        // disagrees with its own stanza id (it's PATO's stamp, not planp's),
        // so rereading also produces the reader's usual matching-stamp
        // bookkeeping (see `id_mismatch.obo`'s fixture for the same shape).
        // What actually matters -- and was silently broken before this fix
        // -- is that the relation keeps its real identity rather than
        // reappearing under planp's own namespace.
        let b = read(&text);
        let has_decl = |ont: &SetOntology<RcStr>, iri: &str| {
            ont.iter().any(|ac| {
                matches!(&ac.component,
                crate::model::Component::DeclareObjectProperty(d) if d.0.0.as_ref() == iri)
            })
        };
        assert!(
            has_decl(&b, pato_iri),
            "lost the relation's real identity, got: {b:#?}"
        );
        assert!(
            !has_decl(
                &b,
                "http://purl.obolibrary.org/obo/planp#different_in_magnitude_relative_to"
            ),
            "relation was silently re-homed under planp's namespace, got: {b:#?}"
        );
    }

    /// A source ontology's default (empty-key) prefix must not be written as
    /// an `idspace:` clause -- `IdspaceTag ~ IdPrefix ~ Iri` has no token for
    /// an empty prefix, so `idspace:  <iri>` is not valid OBO and the reader
    /// can't parse it back.
    #[test]
    fn default_prefix_is_not_written_as_idspace() {
        // OFN's `Prefix(:=<iri>)` is how a real reader actually records a
        // document's default namespace (as the PrefixMapping's empty-string
        // entry), matching what an RDF/XML or OWL/XML source's default
        // `xmlns` also produces.
        let doc = "Prefix(:=<http://example.org/onto#>)\n\
                   Ontology(<http://example.org/onto>\n\
                   Declaration(Class(:A))\n\
                   )\n";
        let (o, pm): (SetOntology<RcStr>, curie::PrefixMapping) =
            crate::io::ofn::reader::read(&mut doc.as_bytes(), Default::default()).unwrap();

        let cmo: ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>> = o.into();
        let out = super::write(Vec::new(), &cmo, Some(&pm)).unwrap();
        let text = String::from_utf8(out).unwrap();
        assert!(!text.contains("idspace:"), "got:\n{text}");

        crate::io::obo::reader::read::<RcStr, _, SetOntology<RcStr>, _>(
            &mut text.as_bytes(),
            Default::default(),
        )
        .unwrap();
    }

    #[cfg(test)]
    mod bubo_test {
        use crate::io::obo::writer::write;

        use std::fs::File;
        use std::io::BufReader;
        use std::path::Path;

        fn parse_then_output(in_file: &Path, out: &mut dyn std::io::Write) {
            let mut reader = BufReader::new(File::open(in_file).unwrap());
            let (ont, prefixes): (
                crate::ontology::component_mapped::ComponentMappedOntology<
                    crate::model::RcStr,
                    crate::model::AnnotatedComponent<crate::model::RcStr>,
                >,
                _,
            ) = crate::io::obo::reader::read(&mut reader, Default::default()).unwrap();

            write(out, &ont, Some(&prefixes)).ok().unwrap();
        }

        #[test]
        fn reparse_obo() -> Result<(), Box<dyn std::error::Error>> {
            crate::io::tests::run_bubo_reparse("owl-obo", parse_then_output)
        }
    }
}
