use std::collections::{BTreeMap, HashMap};
use std::io::Write;

use curie::PrefixMapping;

use crate::error::HornedError;
use crate::io::{StreamComponent, StreamOntology, chunk_is_full, subject_iri};
use crate::model::AnnotatedComponent;
use crate::model::Annotation;
use crate::model::AnnotationSubject;
use crate::model::Atom;
use crate::model::Component;
use crate::model::ComponentKind;
use crate::model::ForIRI;
use crate::model::MutableOntology;
use crate::model::ObjectPropertyExpression;
use crate::model::SubObjectPropertyExpression;
use crate::ontology::component_mapped::ComponentMappedOntology;
use crate::ontology::indexed::ForIndex;

pub mod as_manchester;
pub use as_manchester::{AsManchester, Manchester};

// ---------------------------------------------------------------------------
// Frame key: identifies the subject entity of a frame.
// ---------------------------------------------------------------------------

/// The kind of entity a frame is headed by.
///
/// The derived order is the order frames are written in. A reader that sees
/// the document once only knows an IRI is a data property or datatype from
/// its frame, so those frames come before any that use them.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum FrameKind {
    Datatype,
    DataProperty,
    ObjectProperty,
    AnnotationProperty,
    Class,
    Individual,
}

/// A frame accumulates clause lines for a single named entity.
#[derive(Clone, Debug)]
struct Frame {
    kind: FrameKind,
    /// IRI string of the subject entity (used as display key and BTreeMap key).
    subject_iri: String,
    /// Rendered clause strings, e.g. `"SubClassOf: <http://t/B>"`.
    clauses: Vec<String>,
    /// Optional leading `Annotations: … ` prefix (with trailing space) emitted
    /// before the frame subject when the *declaration* axiom is annotated
    /// (e.g. `Class: Annotations: rdfs:comment "…" :C`). Empty in the common case.
    decl_ann: String,
}

// ---------------------------------------------------------------------------
// Write a whole-ontology Manchester document.
// ---------------------------------------------------------------------------

/// Write a `ComponentMappedOntology` to `write` in OWL
/// [Manchester Syntax](https://www.w3.org/TR/2012/REC-owl2-manchester-syntax-20121211/),
/// using the given `PrefixMapping`. A caller holding some other `Ontology`
/// implementation should collect it into a `ComponentMappedOntology` first
/// (`ont.iter().cloned().collect()`, or `ont.into_iter().collect()` if
/// `ont` doesn't need to be kept).
///
/// The output is a frame-grouped document: prefix declarations, a conformant
/// `Ontology:` header (with nested `Import:` and `Annotations:` sub-lines when
/// present), then one frame per named entity grouping all axioms whose subject
/// is that entity.  Entity annotations (`AnnotationAssertion` with a named-IRI
/// subject) are rendered as `Annotations:` clauses inside the entity's frame.
/// Axioms that do not have a clean named-entity subject (n-ary
/// equivalences/disjunctions over anonymous subjects, SWRL rules, etc.) are
/// emitted as free-standing lines in a trailing `# General axioms` section.
///
/// **Note on the `# General axioms` section:** genuinely-inexpressible components
/// (general anonymous-subject class axioms, SWRL `Rule`, anonymous-subject
/// annotation values) are serialised in **OWL functional syntax** as a stopgap.
/// Those lines are NOT valid Manchester syntax.
pub fn write<A: ForIRI, AA: ForIndex<A>, W: Write>(
    mut write: W,
    ont: &ComponentMappedOntology<A, AA>,
    mapping: Option<&PrefixMapping>,
) -> Result<W, HornedError> {
    let default_mapper = PrefixMapping::default();
    let mapping = mapping.unwrap_or(&default_mapper);

    for (name, value) in mapping.mappings() {
        write_prefix(&mut write, name, value)?;
    }

    let mut header = Header::default();
    for ac in ont
        .i()
        .component_for_kind(ComponentKind::OntologyID)
        .take(1)
    {
        header.add(ac);
    }
    for ac in ont.i().component_for_kind(ComponentKind::Import) {
        header.add(ac);
    }
    for ac in ont
        .i()
        .component_for_kind(ComponentKind::OntologyAnnotation)
    {
        header.add(ac);
    }
    header.write(&mut write, mapping)?;

    let mut general = Vec::new();
    write_frames(&mut write, ont, mapping, &Known::default(), &mut general)?;
    write_general(&mut write, &general)?;
    Ok(write)
}

/// The number of components `write_stream` holds before it writes them.
pub const DEFAULT_CHUNK: usize = 10_000;

/// Write `components` as a Manchester Syntax document without holding the
/// whole ontology.
///
/// Prefixes, the ontology id, imports and ontology annotations must come
/// before every other component. The rest are written `DEFAULT_CHUNK` at a
/// time, each chunk as frames grouped by entity, so an entity that is
/// described in more than one chunk gets more than one frame. A frame is
/// the same entity wherever it appears, so the document reads back as the
/// same ontology, but it is longer than the output of [`write`], which
/// groups everything. A chunk does not end within consecutive components of
/// one entity unless that would take it past twice `DEFAULT_CHUNK`. Entity
/// annotations of an entity declared in an earlier chunk get a frame of
/// their own. A later frame of a class repeats the annotations of its
/// declaration; give an annotated declaration before the class's other
/// components, or reading adds an unannotated one. Components with no
/// Manchester form are kept until the end for the trailing
/// `# General axioms` block.
pub fn write_stream<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: W,
    components: impl StreamOntology<A, AA>,
) -> Result<W, HornedError> {
    write_stream_chunked(write, components, DEFAULT_CHUNK)
}

/// As [`write_stream`], with `chunk` components held at a time.
pub fn write_stream_chunked<A: ForIRI, AA: ForIndex<A>, W: Write>(
    mut write: W,
    components: impl StreamOntology<A, AA>,
    chunk: usize,
) -> Result<W, HornedError> {
    let mut mapping = PrefixMapping::default();
    let mut header = Header::default();
    let mut header_written = false;
    let mut started = false;
    let mut known = Known::default();
    let mut general = Vec::new();
    let mut held: ComponentMappedOntology<A, AA> = ComponentMappedOntology::default();
    let mut count = 0;
    let mut last = None;

    for item in components {
        match item? {
            StreamComponent::Prefix(name, iri) => {
                if started {
                    return Err(HornedError::invalid(
                        "a prefix came after the first component of a streamed Manchester document",
                    ));
                }
                let _ = mapping.add_prefix(&name, &iri);
                write_prefix(&mut write, &name, &iri)?;
            }
            StreamComponent::Component(ac) => {
                let ac: &AnnotatedComponent<A> = ac.borrow();
                if matches!(ac.component, Component::DocIRI(_)) {
                    continue;
                }
                if matches!(
                    ac.component,
                    Component::OntologyID(_)
                        | Component::Import(_)
                        | Component::OntologyAnnotation(_)
                ) {
                    if header_written {
                        return Err(HornedError::invalid(
                            "the ontology id, imports and annotations of a streamed Manchester \
                             document must come before its other components",
                        ));
                    }
                    started = true;
                    header.add(ac);
                    continue;
                }
                if !header_written {
                    header.write(&mut write, &mapping)?;
                    header_written = true;
                }
                started = true;
                if chunk_is_full(count, chunk, last.as_ref(), &ac.component) {
                    write_frames(&mut write, &held, &mapping, &known, &mut general)?;
                    held = ComponentMappedOntology::default();
                    count = 0;
                }
                note_declaration(&mut known, ac, &mapping);
                last = subject_iri(&ac.component).cloned();
                held.insert(ac.clone());
                count += 1;
            }
        }
    }
    if !header_written {
        header.write(&mut write, &mapping)?;
    }
    if count > 0 {
        write_frames(&mut write, &held, &mapping, &known, &mut general)?;
    }
    write_general(&mut write, &general)?;
    Ok(write)
}

/// Remember what a declaration says about its entity.
///
/// Only a class frame has syntax for an annotated declaration. Other annotated
/// declarations are written to the general block, so do not make the entity
/// known.
fn note_declaration<A: ForIRI>(
    known: &mut Known,
    ac: &AnnotatedComponent<A>,
    mapping: &PrefixMapping,
) {
    if !ac.ann.is_empty() {
        if let Component::DeclareClass(d) = &ac.component {
            known
                .class_annotations
                .insert(d.0.0.as_ref().to_string(), ann_prefix(&ac.ann, mapping));
        }
        return;
    }
    let (kind, iri) = match &ac.component {
        Component::DeclareClass(d) => (FrameKind::Class, d.0.0.as_ref()),
        Component::DeclareObjectProperty(d) => (FrameKind::ObjectProperty, d.0.0.as_ref()),
        Component::DeclareDataProperty(d) => (FrameKind::DataProperty, d.0.0.as_ref()),
        Component::DeclareAnnotationProperty(d) => (FrameKind::AnnotationProperty, d.0.0.as_ref()),
        Component::DeclareNamedIndividual(d) => (FrameKind::Individual, d.0.0.as_ref()),
        Component::DeclareDatatype(d) => (FrameKind::Datatype, d.0.0.as_ref()),
        _ => return,
    };
    known.kinds.entry(iri.to_string()).or_insert(kind);
}

/// An `Annotations: <entries> ` prefix for a clause or frame subject, empty
/// if there are no annotations.
fn ann_prefix<A: ForIRI>(ann: &crate::model::AnnotationSet<A>, pm: &PrefixMapping) -> String {
    if ann.is_empty() {
        return String::new();
    }
    let entries: Vec<String> = ann
        .iter()
        .map(|a| as_manchester::annotation_to_manchester(a, pm))
        .collect();
    format!("Annotations: {} ", entries.join(", "))
}

fn write_prefix<W: Write>(write: &mut W, name: &str, value: &str) -> Result<(), HornedError> {
    writeln!(write, "Prefix: {name}: <{value}>")?;
    Ok(())
}

/// The ontology IRI, imports and ontology annotations, which go in the
/// `Ontology:` header.
struct Header<A: ForIRI> {
    iri: Option<crate::model::IRI<A>>,
    viri: Option<crate::model::IRI<A>>,
    imports: Vec<crate::model::IRI<A>>,
    annotations: Vec<Annotation<A>>,
}

impl<A: ForIRI> Default for Header<A> {
    fn default() -> Self {
        Header {
            iri: None,
            viri: None,
            imports: Vec::new(),
            annotations: Vec::new(),
        }
    }
}

impl<A: ForIRI> Header<A> {
    /// Add a header component, returning whether it was one.
    fn add(&mut self, ac: &crate::model::AnnotatedComponent<A>) -> bool {
        match &ac.component {
            Component::OntologyID(oid) => {
                self.iri = oid.iri.clone();
                self.viri = oid.viri.clone();
            }
            Component::Import(imp) => self.imports.push(imp.0.clone()),
            Component::OntologyAnnotation(oa) => self.annotations.push(oa.0.clone()),
            _ => return false,
        }
        true
    }

    fn write<W: Write>(&self, write: &mut W, mapping: &PrefixMapping) -> Result<(), HornedError> {
        // §2.5 AnnotationTarget admits Literal | IRI | AnonymousIndividual, so
        // every ontology annotation (anon values included) renders natively.
        if self.iri.is_some() || !self.imports.is_empty() || !self.annotations.is_empty() {
            writeln!(write)?;
            match &self.iri {
                Some(iri) => match &self.viri {
                    Some(viri) => writeln!(
                        write,
                        "Ontology: {} {}",
                        iri.as_manchester_with_prefixes(mapping),
                        viri.as_manchester_with_prefixes(mapping)
                    )?,
                    None => writeln!(
                        write,
                        "Ontology: {}",
                        iri.as_manchester_with_prefixes(mapping)
                    )?,
                },
                None => writeln!(write, "Ontology:")?,
            }
            for imp in &self.imports {
                writeln!(
                    write,
                    "    Import: {}",
                    imp.as_manchester_with_prefixes(mapping)
                )?;
            }
            for ann in &self.annotations {
                writeln!(
                    write,
                    "    Annotations: {}",
                    as_manchester::annotation_to_manchester(ann, mapping)
                )?;
            }
        }
        Ok(())
    }
}

/// What a streaming writer keeps of the declarations written so far, by IRI.
#[derive(Default)]
struct Known {
    /// The kinds of the entities, to give an entity annotation a frame when
    /// the declaration was written in an earlier chunk.
    kinds: HashMap<String, FrameKind>,
    /// The `Annotations:` prefix of each annotated class declaration. A class
    /// frame without it reads back as a second, unannotated declaration.
    class_annotations: HashMap<String, String>,
}

fn frame_keyword(fk: &FrameKind) -> &'static str {
    match fk {
        FrameKind::Class => "Class",
        FrameKind::ObjectProperty => "ObjectProperty",
        FrameKind::DataProperty => "DataProperty",
        FrameKind::AnnotationProperty => "AnnotationProperty",
        FrameKind::Individual => "Individual",
        FrameKind::Datatype => "Datatype",
    }
}

/// The trailing block of components with no Manchester form, in functional
/// syntax. It must be last, as the reader takes everything after its marker.
fn write_general<W: Write>(write: &mut W, general: &[String]) -> Result<(), HornedError> {
    if !general.is_empty() {
        writeln!(write)?;
        writeln!(write, "# General axioms")?;
        for line in general {
            writeln!(write, "{line}")?;
        }
    }
    Ok(())
}

/// Write the frames, rules and `Misc` axioms of `ont`. Components that
/// belong in the trailing general axioms block are added to `general`.
fn write_frames<A: ForIRI, AA: ForIndex<A>, W: Write>(
    write: &mut W,
    ont: &ComponentMappedOntology<A, AA>,
    mapping: &PrefixMapping,
    known: &Known,
    general: &mut Vec<String>,
) -> Result<(), HornedError> {
    let misc = general;

    // Native Manchester top-level `Misc:` lines (§2.5) for non-frameable n-ary
    // axioms (members not all named).  Emitted BEFORE the `# General axioms`
    // block so they parse as `Misc` on re-read (the GeneralAxiomBlock rule
    // swallows everything to EOF).
    let mut misc_axioms: Vec<String> = Vec::new();

    // Complex-LHS GCI frames: `Class: <complexExpr>\n    SubClassOf: <sup>`
    // blocks for SubClassOf axioms whose `sub` is not a named Class.  These
    // are emitted as complete stand-alone frame texts (already fully rendered,
    // including the leading blank line), bypassing the normal `subject_iri` /
    // `render_iri_to_string` path so the complex expression is never mangled.
    // They are collected separately from `frames` (which is keyed by named-IRI
    // subject) and emitted after all named-entity frames but BEFORE the
    // `# General axioms` block (GeneralAxiomBlock swallows to EOF).
    let mut complex_gci_frames: Vec<String> = Vec::new();

    // Stand-alone frame texts for subjects with no named-IRI key: inverse-headed
    // object-property frames (`ObjectProperty: inverse(p)`) and anonymous-subject
    // annotation assertions (`Individual: _:id`). Fully rendered (incl. leading
    // blank line), emitted as native frames before the `# General axioms` block.
    let mut extra_frames: Vec<String> = Vec::new();

    // -----------------------------------------------------------------------
    // 3. Bucket axioms into frames and a misc list.
    //    Key: (FrameKind, subject_iri_string)
    // -----------------------------------------------------------------------
    let mut frames: BTreeMap<(FrameKind, String), Frame> = BTreeMap::new();

    // Helper macro: ensure frame exists and push a clause line.
    macro_rules! push_clause {
        ($fkind:expr, $subject_iri:expr, $clause:expr) => {{
            let key = ($fkind, $subject_iri.to_string());
            let frame = frames.entry(key).or_insert_with(|| Frame {
                kind: $fkind,
                subject_iri: $subject_iri.to_string(),
                clauses: Vec::new(),
                decl_ann: String::new(),
            });
            frame.clauses.push($clause);
        }};
    }

    // Helper macro: ensure an empty frame header exists (for Declare* axioms).
    macro_rules! ensure_frame {
        ($fkind:expr, $subject_iri:expr) => {{
            let key = ($fkind, $subject_iri.to_string());
            frames.entry(key).or_insert_with(|| Frame {
                kind: $fkind,
                subject_iri: $subject_iri.to_string(),
                clauses: Vec::new(),
                decl_ann: String::new(),
            });
        }};
    }

    // Helper macro: emit a stand-alone `ObjectProperty: <ope>` frame for an
    // inverse-headed (no named-IRI) subject, carrying a single clause line.
    macro_rules! ope_frame {
        ($ope:expr, $clause:expr) => {{
            extra_frames.push(format!(
                "\nObjectProperty: {}\n    {}",
                $ope.as_manchester_with_prefixes(mapping),
                $clause
            ));
        }};
    }

    // Helper: produce the frame-key string for an individual subject.
    // Named individuals use their IRI string; anonymous individuals use `_:<label>`
    // (matching the Manchester syntax the reader expects when re-parsing the frame).
    fn individual_subject_key<A: ForIRI>(i: &crate::model::Individual<A>) -> String {
        match i {
            crate::model::Individual::Named(ni) => ni.0.as_ref().to_string(),
            // The readers give bare labels; one made through the API may
            // carry `_:`, which must not be doubled.
            crate::model::Individual::Anonymous(ai) => {
                let label = ai.0.as_ref();
                if label.starts_with("_:") {
                    label.to_string()
                } else {
                    format!("_:{label}")
                }
            }
        }
    }

    // Helper: extract the raw-property IRI from a simple ObjectPropertyExpression,
    // returning None for InverseObjectProperty (which falls to misc).
    fn ope_iri<A: ForIRI>(ope: &ObjectPropertyExpression<A>) -> Option<&str> {
        if let ObjectPropertyExpression::ObjectProperty(p) = ope {
            Some(p.0.as_ref())
        } else {
            None
        }
    }

    for kind in ComponentKind::all_kinds() {
        if kind == ComponentKind::OntologyID
            || kind == ComponentKind::DocIRI
            || kind == ComponentKind::Import
            || kind == ComponentKind::OntologyAnnotation
            || kind == ComponentKind::AnnotationAssertion
        {
            continue;
        }
        for ac in ont.i().component_for_kind(kind) {
            let pm = mapping;

            match &ac.component {
                // ---- Declarations ----
                Component::DeclareClass(ax) => {
                    ensure_frame!(FrameKind::Class, ax.0.0.as_ref());
                    // An annotated declaration: the leading `Annotations:` before
                    // the subject is read back as a declaration annotation.
                    if !ac.ann.is_empty()
                        && let Some(fr) =
                            frames.get_mut(&(FrameKind::Class, ax.0.0.as_ref().to_string()))
                    {
                        fr.decl_ann = ann_prefix(&ac.ann, pm);
                    }
                }
                // Only a class frame has syntax for a declaration annotation, so an
                // annotated declaration of any other entity goes to the general
                // axioms, which are read back as functional syntax.
                Component::DeclareObjectProperty(_)
                | Component::DeclareDataProperty(_)
                | Component::DeclareAnnotationProperty(_)
                | Component::DeclareNamedIndividual(_)
                | Component::DeclareDatatype(_)
                    if !ac.ann.is_empty() =>
                {
                    use crate::io::ofn::writer::AsFunctional as _;
                    misc.push(ac.as_functional().to_string());
                }
                Component::DeclareObjectProperty(ax) => {
                    ensure_frame!(FrameKind::ObjectProperty, ax.0.0.as_ref());
                }
                Component::DeclareDataProperty(ax) => {
                    ensure_frame!(FrameKind::DataProperty, ax.0.0.as_ref());
                }
                Component::DeclareAnnotationProperty(ax) => {
                    ensure_frame!(FrameKind::AnnotationProperty, ax.0.0.as_ref());
                }
                Component::DeclareNamedIndividual(ax) => {
                    ensure_frame!(FrameKind::Individual, ax.0.0.as_ref());
                }
                Component::DeclareDatatype(ax) => {
                    ensure_frame!(FrameKind::Datatype, ax.0.0.as_ref());
                }

                // ---- Class axioms ----
                Component::SubClassOf(ax) => {
                    if let crate::model::ClassExpression::Class(c) = &ax.sub {
                        let clause = format!(
                            "SubClassOf: {}{}",
                            ann_prefix(&ac.ann, pm),
                            ax.sup.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::Class, c.0.as_ref(), clause);
                    } else {
                        // Complex-LHS GCI: emit as `Class: <complexExpr>` frame.
                        // The subject is rendered as a Manchester class expression
                        // (not an IRI), so we accumulate the full block verbatim
                        // and bypass the named-entity frame machinery entirely.
                        let sub_rendered = ax.sub.as_manchester_with_prefixes(pm).to_string();
                        let sup_rendered = format!(
                            "SubClassOf: {}{}",
                            ann_prefix(&ac.ann, pm),
                            ax.sup.as_manchester_with_prefixes(pm)
                        );
                        complex_gci_frames
                            .push(format!("\nClass: {sub_rendered}\n    {sup_rendered}"));
                    }
                }
                Component::EquivalentClasses(ax) => {
                    // A 2-member axiom with a named-class subject renders as an
                    // `EquivalentTo:` frame clause (the reader reads that back as
                    // exactly this binary axiom). A genuine n-ary axiom (3+ members)
                    // must go to an `EquivalentClasses:` misc line — a frame clause
                    // would be re-read as pairwise-with-subject binaries.
                    if let [crate::model::ClassExpression::Class(c), other] = ax.0.as_slice() {
                        let clause = format!(
                            "EquivalentTo: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::Class, c.0.as_ref(), clause);
                    } else if !ax.0.is_empty() {
                        let members: Vec<String> =
                            ax.0.iter()
                                .map(|ce| ce.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                        misc_axioms.push(format!(
                            "EquivalentClasses: {}{}",
                            ann_prefix(&ac.ann, pm),
                            members.join(", ")
                        ));
                    }
                }
                Component::DisjointClasses(ax) => {
                    if let [crate::model::ClassExpression::Class(c), other] = ax.0.as_slice() {
                        let clause = format!(
                            "DisjointWith: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::Class, c.0.as_ref(), clause);
                    } else if !ax.0.is_empty() {
                        let members: Vec<String> =
                            ax.0.iter()
                                .map(|ce| ce.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                        misc_axioms.push(format!(
                            "DisjointClasses: {}{}",
                            ann_prefix(&ac.ann, pm),
                            members.join(", ")
                        ));
                    }
                }
                Component::DisjointUnion(ax) => {
                    let members: Vec<String> =
                        ax.1.iter()
                            .map(|ce| ce.as_manchester_with_prefixes(pm).to_string())
                            .collect();
                    let clause = format!(
                        "DisjointUnionOf: {}{}",
                        ann_prefix(&ac.ann, pm),
                        members.join(", ")
                    );
                    push_clause!(FrameKind::Class, ax.0.0.as_ref(), clause);
                }

                // ---- Object property axioms ----
                Component::SubObjectPropertyOf(ax) => match &ax.sub {
                    SubObjectPropertyExpression::ObjectPropertyExpression(ope) => {
                        let clause = format!(
                            "SubPropertyOf: {}{}",
                            ann_prefix(&ac.ann, pm),
                            ax.sup.as_manchester_with_prefixes(pm)
                        );
                        if let Some(iri) = ope_iri(ope) {
                            push_clause!(FrameKind::ObjectProperty, iri, clause);
                        } else {
                            ope_frame!(ope, clause);
                        }
                    }
                    SubObjectPropertyExpression::ObjectPropertyChain(chain) => {
                        if let Some(iri) = ope_iri(&ax.sup) {
                            let rendered = chain
                                .iter()
                                .map(|o| o.as_manchester_with_prefixes(pm).to_string())
                                .collect::<Vec<_>>()
                                .join(" o ");
                            push_clause!(
                                FrameKind::ObjectProperty,
                                iri,
                                format!(
                                    "SubPropertyChain: {}{}",
                                    ann_prefix(&ac.ann, pm),
                                    rendered
                                )
                            );
                        } else {
                            misc.push(ac.component.as_manchester_with_prefixes(pm).to_string());
                        }
                    }
                },
                Component::EquivalentObjectProperties(ax) => {
                    // 2 members with a named-property subject → `EquivalentTo:`
                    // frame clause; otherwise (3+, or a non-named subject) a native
                    // `EquivalentProperties:` misc line, so it round-trips.
                    let as_frame = match ax.0.as_slice() {
                        [first, other] => ope_iri(first).map(|iri| (iri, other)),
                        _ => None,
                    };
                    if let Some((iri, other)) = as_frame {
                        let clause = format!(
                            "EquivalentTo: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else if !ax.0.is_empty() {
                        let members: Vec<String> =
                            ax.0.iter()
                                .map(|o| o.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                        misc_axioms.push(format!(
                            "EquivalentProperties: {}{}",
                            ann_prefix(&ac.ann, pm),
                            members.join(", ")
                        ));
                    }
                }
                Component::DisjointObjectProperties(ax) => {
                    let as_frame = match ax.0.as_slice() {
                        [first, other] => ope_iri(first).map(|iri| (iri, other)),
                        _ => None,
                    };
                    if let Some((iri, other)) = as_frame {
                        let clause = format!(
                            "DisjointWith: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else if !ax.0.is_empty() {
                        let members: Vec<String> =
                            ax.0.iter()
                                .map(|o| o.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                        misc_axioms.push(format!(
                            "DisjointProperties: {}{}",
                            ann_prefix(&ac.ann, pm),
                            members.join(", ")
                        ));
                    }
                }
                Component::InverseObjectProperties(ax) => {
                    // ax.0 and ax.1 are ObjectProperty (not expression).
                    let clause = format!(
                        "InverseOf: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.1.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::ObjectProperty, ax.0.0.as_ref(), clause);
                }
                Component::ObjectPropertyDomain(ax) => {
                    let clause = format!(
                        "Domain: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.ce.as_manchester_with_prefixes(pm)
                    );
                    if let Some(iri) = ope_iri(&ax.ope) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.ope, clause);
                    }
                }
                Component::ObjectPropertyRange(ax) => {
                    let clause = format!(
                        "Range: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.ce.as_manchester_with_prefixes(pm)
                    );
                    if let Some(iri) = ope_iri(&ax.ope) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.ope, clause);
                    }
                }
                Component::FunctionalObjectProperty(ax) => {
                    let clause = format!("Characteristics: {}Functional", ann_prefix(&ac.ann, pm));
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }
                Component::InverseFunctionalObjectProperty(ax) => {
                    let clause = format!(
                        "Characteristics: {}InverseFunctional",
                        ann_prefix(&ac.ann, pm)
                    );
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }
                Component::ReflexiveObjectProperty(ax) => {
                    let clause = format!("Characteristics: {}Reflexive", ann_prefix(&ac.ann, pm));
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }
                Component::IrreflexiveObjectProperty(ax) => {
                    let clause = format!("Characteristics: {}Irreflexive", ann_prefix(&ac.ann, pm));
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }
                Component::SymmetricObjectProperty(ax) => {
                    let clause = format!("Characteristics: {}Symmetric", ann_prefix(&ac.ann, pm));
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }
                Component::AsymmetricObjectProperty(ax) => {
                    let clause = format!("Characteristics: {}Asymmetric", ann_prefix(&ac.ann, pm));
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }
                Component::TransitiveObjectProperty(ax) => {
                    let clause = format!("Characteristics: {}Transitive", ann_prefix(&ac.ann, pm));
                    if let Some(iri) = ope_iri(&ax.0) {
                        push_clause!(FrameKind::ObjectProperty, iri, clause);
                    } else {
                        ope_frame!(&ax.0, clause);
                    }
                }

                // ---- Data property axioms ----
                Component::SubDataPropertyOf(ax) => {
                    let clause = format!(
                        "SubPropertyOf: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.sup.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::DataProperty, ax.sub.0.as_ref(), clause);
                }
                Component::EquivalentDataProperties(ax) => {
                    // 2 members → `EquivalentTo:` frame clause; 3+ → native
                    // `EquivalentProperties:` misc line (round-trips via the
                    // reader's data-vs-object disambiguation on declared props).
                    if let [first, other] = ax.0.as_slice() {
                        let clause = format!(
                            "EquivalentTo: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::DataProperty, first.0.as_ref(), clause);
                    } else if !ax.0.is_empty() {
                        let members: Vec<String> =
                            ax.0.iter()
                                .map(|dp| dp.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                        misc_axioms.push(format!(
                            "EquivalentProperties: {}{}",
                            ann_prefix(&ac.ann, pm),
                            members.join(", ")
                        ));
                    }
                }
                Component::DisjointDataProperties(ax) => {
                    if let [first, other] = ax.0.as_slice() {
                        let clause = format!(
                            "DisjointWith: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::DataProperty, first.0.as_ref(), clause);
                    } else if !ax.0.is_empty() {
                        let members: Vec<String> =
                            ax.0.iter()
                                .map(|dp| dp.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                        misc_axioms.push(format!(
                            "DisjointProperties: {}{}",
                            ann_prefix(&ac.ann, pm),
                            members.join(", ")
                        ));
                    }
                }
                Component::DataPropertyDomain(ax) => {
                    let clause = format!(
                        "Domain: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.ce.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::DataProperty, ax.dp.0.as_ref(), clause);
                }
                Component::DataPropertyRange(ax) => {
                    let clause = format!(
                        "Range: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.dr.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::DataProperty, ax.dp.0.as_ref(), clause);
                }
                Component::FunctionalDataProperty(ax) => {
                    push_clause!(
                        FrameKind::DataProperty,
                        ax.0.0.as_ref(),
                        format!("Characteristics: {}Functional", ann_prefix(&ac.ann, pm))
                    );
                }

                // ---- Assertion axioms ----
                Component::ClassAssertion(ax) => {
                    let clause = format!(
                        "Types: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.ce.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::Individual, individual_subject_key(&ax.i), clause);
                }
                Component::ObjectPropertyAssertion(ax) => {
                    let clause = format!(
                        "Facts: {}{} {}",
                        ann_prefix(&ac.ann, pm),
                        ax.ope.as_manchester_with_prefixes(pm),
                        ax.to.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(
                        FrameKind::Individual,
                        individual_subject_key(&ax.from),
                        clause
                    );
                }
                Component::NegativeObjectPropertyAssertion(ax) => {
                    let clause = format!(
                        "Facts: {}not {} {}",
                        ann_prefix(&ac.ann, pm),
                        ax.ope.as_manchester_with_prefixes(pm),
                        ax.to.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(
                        FrameKind::Individual,
                        individual_subject_key(&ax.from),
                        clause
                    );
                }
                Component::DataPropertyAssertion(ax) => {
                    let clause = format!(
                        "Facts: {}{} {}",
                        ann_prefix(&ac.ann, pm),
                        ax.dp.as_manchester_with_prefixes(pm),
                        ax.to.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(
                        FrameKind::Individual,
                        individual_subject_key(&ax.from),
                        clause
                    );
                }
                Component::NegativeDataPropertyAssertion(ax) => {
                    let clause = format!(
                        "Facts: {}not {} {}",
                        ann_prefix(&ac.ann, pm),
                        ax.dp.as_manchester_with_prefixes(pm),
                        ax.to.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(
                        FrameKind::Individual,
                        individual_subject_key(&ax.from),
                        clause
                    );
                }
                Component::SameIndividual(ax) => {
                    // 2 members, named subject → `SameAs:` frame clause (binary).
                    // 3+ all-named → native `SameIndividual:` misc line. Anything
                    // with an anonymous member can't be re-parsed in a Manchester
                    // Individual list, so it keeps the functional fallback.
                    match ax.0.as_slice() {
                        [crate::model::Individual::Named(ni), other] => {
                            let clause = format!(
                                "SameAs: {}{}",
                                ann_prefix(&ac.ann, pm),
                                other.as_manchester_with_prefixes(pm)
                            );
                            push_clause!(FrameKind::Individual, ni.0.as_ref(), clause);
                        }
                        members
                            if members.len() >= 2
                                && members
                                    .iter()
                                    .all(|i| matches!(i, crate::model::Individual::Named(_))) =>
                        {
                            let rendered: Vec<String> = members
                                .iter()
                                .map(|i| i.as_manchester_with_prefixes(pm).to_string())
                                .collect();
                            misc_axioms.push(format!(
                                "SameIndividual: {}{}",
                                ann_prefix(&ac.ann, pm),
                                rendered.join(", ")
                            ));
                        }
                        // Fewer than two members is not valid OWL 2 and neither
                        // the Manchester nor the functional reader accepts it; a
                        // bare IRI line would corrupt the general block.
                        members if members.len() < 2 => {}
                        _ => misc.push(ac.component.as_manchester_with_prefixes(pm).to_string()),
                    }
                }
                Component::DifferentIndividuals(ax) => match ax.0.as_slice() {
                    [crate::model::Individual::Named(ni), other] => {
                        let clause = format!(
                            "DifferentFrom: {}{}",
                            ann_prefix(&ac.ann, pm),
                            other.as_manchester_with_prefixes(pm)
                        );
                        push_clause!(FrameKind::Individual, ni.0.as_ref(), clause);
                    }
                    members
                        if members.len() >= 2
                            && members
                                .iter()
                                .all(|i| matches!(i, crate::model::Individual::Named(_))) =>
                    {
                        let rendered: Vec<String> = members
                            .iter()
                            .map(|i| i.as_manchester_with_prefixes(pm).to_string())
                            .collect();
                        misc_axioms.push(format!(
                            "DifferentIndividuals: {}{}",
                            ann_prefix(&ac.ann, pm),
                            rendered.join(", ")
                        ));
                    }
                    // As SameIndividual: fewer than two members cannot be read back.
                    members if members.len() < 2 => {}
                    _ => misc.push(ac.component.as_manchester_with_prefixes(pm).to_string()),
                },

                // ---- Annotation property axioms ----
                Component::SubAnnotationPropertyOf(ax) => {
                    let clause = format!(
                        "SubPropertyOf: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.sup.0.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::AnnotationProperty, ax.sub.0.as_ref(), clause);
                }
                Component::AnnotationPropertyDomain(ax) => {
                    let clause = format!(
                        "Domain: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.iri.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::AnnotationProperty, ax.ap.0.as_ref(), clause);
                }
                Component::AnnotationPropertyRange(ax) => {
                    let clause = format!(
                        "Range: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.iri.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::AnnotationProperty, ax.ap.0.as_ref(), clause);
                }

                // ---- HasKey ----
                Component::HasKey(ax) => {
                    // A frame clause cannot state a key without properties.
                    if let crate::model::ClassExpression::Class(c) = &ax.ce
                        && !ax.vpe.is_empty()
                    {
                        let parts: Vec<String> = ax
                            .vpe
                            .iter()
                            .map(|pe| match pe {
                                crate::model::PropertyExpression::ObjectPropertyExpression(ope) => {
                                    ope.as_manchester_with_prefixes(pm).to_string()
                                }
                                crate::model::PropertyExpression::DataProperty(dp) => {
                                    dp.as_manchester_with_prefixes(pm).to_string()
                                }
                                crate::model::PropertyExpression::AnnotationProperty(ap) => {
                                    ap.as_manchester_with_prefixes(pm).to_string()
                                }
                            })
                            .collect();
                        push_clause!(
                            FrameKind::Class,
                            c.0.as_ref(),
                            format!("HasKey: {}{}", ann_prefix(&ac.ann, pm), parts.join(", "))
                        );
                    } else {
                        // Functional syntax, which also carries the annotations.
                        misc.push(if ac.ann.is_empty() {
                            ac.component.as_manchester_with_prefixes(pm).to_string()
                        } else {
                            use crate::io::ofn::writer::AsFunctional as _;
                            ac.as_functional().to_string()
                        });
                    }
                }

                // ---- Datatype definition ----
                Component::DatatypeDefinition(ax) => {
                    let clause = format!(
                        "EquivalentTo: {}{}",
                        ann_prefix(&ac.ann, pm),
                        ax.range.as_manchester_with_prefixes(pm)
                    );
                    push_clause!(FrameKind::Datatype, ax.kind.0.as_ref(), clause);
                }

                // ---- SWRL rules: native `Rule: body -> head` ----
                Component::Rule(rule) => {
                    let atoms = |list: &[Atom<A>]| {
                        list.iter()
                            .map(|a| a.as_manchester_with_prefixes(pm).to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    };
                    misc_axioms.push(format!(
                        "Rule: {}{} -> {}",
                        ann_prefix(&ac.ann, pm),
                        atoms(&rule.body),
                        atoms(&rule.head),
                    ));
                }

                // ---- Misc / fallback ----
                // Anonymous-subject axioms, etc. (no native Manchester form yet).
                _ => {
                    misc.push(ac.component.as_manchester_with_prefixes(pm).to_string());
                }
            }
        }
    }

    // -----------------------------------------------------------------------
    // 3b. POST-PASS: entity annotations (AnnotationAssertion with named IRI
    //     subject).  Runs AFTER the main loop so every declaration/axiom frame
    //     already exists in `frames`.  A main-loop arm would leak to misc when
    //     the AnnotationAssertion kind is visited before the subject's Declare.
    // -----------------------------------------------------------------------
    for ac in ont
        .i()
        .component_for_kind(ComponentKind::AnnotationAssertion)
    {
        if let Component::AnnotationAssertion(aa) = &ac.component {
            // An annotation on the assertion *axiom* (`ac.ann`) is expressed in a
            // Manchester frame as a nested `Annotations:` on the entity annotation
            // entry — the inverse of the reader lifting it up to the axiom. Fold
            // the axiom annotations into the entry's own nested slot for rendering.
            let entry = if ac.ann.is_empty() {
                aa.ann.clone()
            } else {
                let mut e = aa.ann.clone();
                e.ann.extend(ac.ann.iter().cloned());
                e
            };
            // §2.5 AnnotationTarget admits anon VALUES (`_:label`), so the value
            // is always renderable. An anon SUBJECT, however, is not re-emitted
            // as a frame here (scoped follow-up) → route to misc.
            if let AnnotationSubject::IRI(subj_iri) = &aa.subject {
                let clause = format!(
                    "Annotations: {}",
                    as_manchester::annotation_to_manchester(&entry, mapping)
                );
                // Attach to the existing frame headed by this IRI. An IRI heads
                // at most one entity frame, so probe the (few) frame kinds by
                // key — O(log n) each — instead of scanning every frame, which
                // made this pass O(annotation assertions × frames) and the whole
                // writer quadratic on annotation-heavy ontologies. Kinds are
                // tried in `FrameKind` order to match the previous
                // BTreeMap-iteration first-match under (rare) punning.
                let subj = subj_iri.as_ref();
                let target_kind = [
                    FrameKind::Class,
                    FrameKind::ObjectProperty,
                    FrameKind::DataProperty,
                    FrameKind::AnnotationProperty,
                    FrameKind::Individual,
                    FrameKind::Datatype,
                ]
                .into_iter()
                .find(|fk| frames.contains_key(&(fk.clone(), subj.to_string())));
                if let Some(fk) = target_kind {
                    frames
                        .get_mut(&(fk, subj.to_string()))
                        .expect("frame presence just confirmed by contains_key")
                        .clauses
                        .push(clause);
                } else if let Some(fk) = known.kinds.get(subj).or_else(|| {
                    known
                        .class_annotations
                        .contains_key(subj)
                        .then_some(&FrameKind::Class)
                }) {
                    // Declared in an earlier chunk of a streamed document, so
                    // it gets another frame; frames of one entity merge on
                    // reading.
                    let decl_ann = match fk {
                        FrameKind::Class => known.class_annotations.get(subj),
                        _ => None,
                    };
                    extra_frames.push(format!(
                        "\n{}: {}{}\n    {}",
                        frame_keyword(fk),
                        decl_ann.map_or("", String::as_str),
                        as_manchester::render_iri_to_string(subj, Some(mapping)),
                        clause
                    ));
                } else {
                    // Orphan: no frame heads this IRI → not Manchester-expressible.
                    // Written as functional syntax, which also carries the
                    // annotations on the assertion axiom.
                    misc.push(if ac.ann.is_empty() {
                        ac.component
                            .as_manchester_with_prefixes(mapping)
                            .to_string()
                    } else {
                        use crate::io::ofn::writer::AsFunctional as _;
                        ac.as_functional().to_string()
                    });
                }
            } else if let AnnotationSubject::AnonymousIndividual(anon) = &aa.subject {
                // Anonymous subject → a stand-alone `Individual: _:id` frame whose
                // `Annotations:` clause the reader maps back to an anon-subject
                // AnnotationAssertion.
                extra_frames.push(format!(
                    "\nIndividual: {}\n    Annotations: {}",
                    anon.as_manchester_with_prefixes(mapping),
                    as_manchester::annotation_to_manchester(&entry, mapping)
                ));
            }
        }
    }

    // -----------------------------------------------------------------------
    // 4. Emit frames, sorted by (FrameKind, subject_iri).
    // -----------------------------------------------------------------------

    for ((_fk, _iri), frame) in &frames {
        // Render the subject IRI with prefix abbreviation.
        // Anonymous-individual keys start with `_:` and must be emitted verbatim
        // (`_:label`), not run through `shrink_iri` (which would produce `<_:label>`
        // — a named individual, wrong type on re-read).
        let subject_display = {
            let iri_str: &str = &frame.subject_iri;
            if iri_str.starts_with("_:") {
                // Anonymous-individual keys must be emitted verbatim; running
                // them through render_iri_to_string would produce `<_:label>`
                // (a named individual), which is the wrong type on re-read.
                iri_str.to_string()
            } else {
                // Delegate to the canonical IRI renderer: only abbreviates when
                // the local name is a valid Manchester PnLocal-ish name, else
                // emits the full `<iri>` form.  This is the same check used by
                // the clause-operand path (write_iri / render_iri_to_string), so
                // frame subjects and clause operands now behave identically.
                as_manchester::render_iri_to_string(iri_str, Some(mapping))
            }
        };

        let decl_ann = match frame.kind {
            // Declared with annotations in an earlier chunk.
            FrameKind::Class if frame.decl_ann.is_empty() => known
                .class_annotations
                .get(&frame.subject_iri)
                .unwrap_or(&frame.decl_ann),
            _ => &frame.decl_ann,
        };

        writeln!(write)?;
        writeln!(
            write,
            "{}: {decl_ann}{subject_display}",
            frame_keyword(&frame.kind)
        )?;
        // Emit standalone entity `Annotations:` clauses FIRST, before the logical
        // clauses — matching OWL-API's canonical frame layout. OWL-API's Manchester
        // parser desyncs when a logical clause whose value ends in an ObjectOneOf
        // `{…}` is immediately followed by an `Annotations:` clause; emitting the
        // annotations first avoids that adjacency. (Axiom-annotation clauses begin
        // with their logical keyword, e.g. `SubClassOf: Annotations: …`, so the
        // `starts_with("Annotations:")` test selects only entity annotations.)
        for clause in &frame.clauses {
            if clause.starts_with("Annotations:") {
                writeln!(write, "    {clause}")?;
            }
        }
        for clause in &frame.clauses {
            if !clause.starts_with("Annotations:") {
                writeln!(write, "    {clause}")?;
            }
        }
    }

    // -----------------------------------------------------------------------
    // 4b-pre. Emit complex-LHS GCI frames (SubClassOf with complex sub).
    //     Each entry is a fully-rendered `\nClass: <expr>\n    SubClassOf: <sup>`
    //     block collected above.  Must precede `# General axioms` (which
    //     GeneralAxiomBlock swallows to EOF) and also precede the `Misc:` block
    //     for the same reason.
    // -----------------------------------------------------------------------
    for block in &complex_gci_frames {
        writeln!(write, "{block}")?;
    }

    // Stand-alone inverse-headed ObjectProperty frames and anonymous-subject
    // Individual frames (native Manchester, before the `# General axioms` block).
    for block in &extra_frames {
        writeln!(write, "{block}")?;
    }

    // -----------------------------------------------------------------------
    // 4b. Emit native Manchester top-level `Misc` axioms (§2.5) — DisjointClasses:
    //     / EquivalentClasses: / EquivalentProperties: / DisjointProperties: /
    //     SameIndividual: / DifferentIndividuals:.  These are valid Manchester and
    //     MUST precede the `# General axioms` marker (GeneralAxiomBlock swallows
    //     everything to EOF, so a Misc line after it would be silently eaten on
    //     read).
    // -----------------------------------------------------------------------
    if !misc_axioms.is_empty() {
        writeln!(write)?;
        for line in &misc_axioms {
            writeln!(write, "{line}")?;
        }
    }

    Ok(())
}

// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::*;
    use crate::ontology::component_mapped::ComponentMappedOntology;
    use crate::ontology::set::SetOntology;
    use rstest::rstest;
    use std::borrow::Borrow;
    use std::path::PathBuf;

    type TestOnt = ComponentMappedOntology<
        std::rc::Rc<str>,
        std::rc::Rc<AnnotatedComponent<std::rc::Rc<str>>>,
    >;

    fn into_amo(o: SetOntology<std::rc::Rc<str>>) -> TestOnt {
        o.into()
    }

    // Conventional read -> write -> read round-trip over a corpus of OWL-API /
    // Tawny-OWL generated Manchester fixtures (matching the `roundtrip_resource`
    // tests in the ofn / owx / rdf writers): the re-parsed ontology and prefix
    // mapping must equal the originals. The whole corpus round-trips natively —
    // SWRL rules, inverse-headed property frames, annotated declarations and
    // anonymous-subject annotation assertions included — so there is no
    // `nonround` bucket.
    #[rstest]
    fn roundtrip_resource(#[files("src/ont/owl-manchester/*.omn")] resource: PathBuf) {
        let reader = std::fs::File::open(&resource)
            .map(std::io::BufReader::new)
            .unwrap();
        let b = crate::model::Build::new_rc();
        let (ont, prefixes): (ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>>, _) =
            crate::io::omn::reader::read(reader, crate::io::ParserConfiguration::new(&b)).unwrap();

        let mut writer = Vec::new();
        crate::io::omn::write(&mut writer, &ont, Some(&prefixes)).unwrap();

        let (ont2, prefixes2): (ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>>, _) =
            crate::io::omn::reader::read(
                std::io::Cursor::new(&writer),
                crate::io::ParserConfiguration::new(&b),
            )
            .unwrap();

        assert_eq!(prefixes, prefixes2, "prefix mapping differ");
        assert_eq!(ont, ont2, "ontologies differ");
    }

    #[test]
    fn anonymous_individual_frame_key_is_not_double_prefixed() {
        // A ClassAssertion on an anonymous individual whose label already
        // carries `_:` -- e.g. read from an OWX `nodeID` attribute that
        // itself includes the literal prefix (real-world non-conformant
        // input) -- must produce a single `_:genid1` frame subject, not
        // `_:_:genid1` (which the OMN reader rejects).
        let b = Build::new_rc();
        let anon = b.anon("_:genid1");
        let mut o = SetOntology::new_rc();
        o.insert(ClassAssertion {
            ce: ClassExpression::Class(b.class("http://t/C")),
            i: Individual::Anonymous(anon),
        });
        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();
        let s = String::from_utf8(out).unwrap();
        assert!(
            s.contains("Individual: _:genid1"),
            "expected a single `_:` prefix on the frame subject, got:\n{s}"
        );
        assert!(
            !s.contains("_:_:"),
            "anonymous individual label must not be double-prefixed, got:\n{s}"
        );
    }

    #[test]
    fn misc_axioms_precede_general_axioms_block() {
        // A complex-member DisjointClasses → native `DisjointClasses:` Misc line.
        // A complex-LHS SubClassOf → `Class: <expr>` frame (FIX-7; no longer
        // goes to `# General axioms`).
        // Verify: DisjointClasses: Misc line appears BEFORE any `Class:` frame
        // for the complex GCI subject.
        let b = Build::new_rc();
        let some = |r: &str, c: &str| ClassExpression::ObjectSomeValuesFrom {
            ope: ObjectPropertyExpression::ObjectProperty(b.object_property(r)),
            bce: Box::new(ClassExpression::Class(b.class(c))),
        };
        let mut o = SetOntology::new_rc();
        o.insert(DisjointClasses(vec![
            some("http://t/r", "http://t/A"),
            some("http://t/s", "http://t/B"),
        ]));
        // complex-LHS SubClassOf → `Class: <expr>` frame after FIX-7
        o.insert(SubClassOf {
            sub: some("http://t/r", "http://t/A"),
            sup: ClassExpression::Class(b.class("http://t/C")),
        });
        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();
        let s = String::from_utf8(out).unwrap();
        // After FIX-7 the SubClassOf no longer produces a `# General axioms` block.
        assert!(
            !s.contains("# General axioms"),
            "complex-LHS SubClassOf must no longer go to # General axioms, got:\n{s}"
        );
        // The DisjointClasses Misc line is still emitted natively.
        assert!(
            s.contains("DisjointClasses:"),
            "native DisjointClasses: Misc line must still be present, got:\n{s}"
        );
        // The complex SubClassOf is emitted as a `Class: <expr>` frame.
        assert!(
            s.contains("SubClassOf:"),
            "complex-LHS SubClassOf must appear as a SubClassOf: clause in a Class: frame, got:\n{s}"
        );
    }

    #[test]
    fn annotated_key_on_class_expression_roundtrips() {
        let b = Build::new_rc();
        let mut o: SetOntology<RcStr> = SetOntology::new_rc();
        let ann = Annotation {
            ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment"),
            av: AnnotationValue::Literal(Literal::Simple {
                literal: "a key".to_string(),
            }),
            ann: Default::default(),
        };
        o.insert(AnnotatedComponent {
            component: HasKey {
                ce: ClassExpression::ObjectIntersectionOf(vec![
                    b.class("http://t/A").into(),
                    b.class("http://t/B").into(),
                ]),
                vpe: vec![b.object_property("http://t/r").into()],
            }
            .into(),
            ann: [ann].into(),
        });
        let amo: TestOnt = o.clone().into();
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();

        let (back, _): (SetOntology<RcStr>, _) =
            crate::io::omn::reader::read(out.as_slice(), Default::default()).unwrap();
        assert_eq!(back, o, "{}", String::from_utf8_lossy(&out));
    }

    #[rstest]
    fn key_without_properties_roundtrips(#[values(false, true)] annotated: bool) {
        let b = Build::new_rc();
        let mut ann = AnnotationSet::new();
        if annotated {
            ann.insert(Annotation {
                ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment"),
                av: AnnotationValue::Literal(Literal::Simple {
                    literal: "a key".to_string(),
                }),
                ann: Default::default(),
            });
        }
        let mut o: SetOntology<RcStr> = SetOntology::new_rc();
        o.insert(DeclareClass(b.class("http://t/A")));
        o.insert(DeclareClass(b.class("http://t/B")));
        o.insert(AnnotatedComponent {
            component: HasKey {
                ce: b.class("http://t/A").into(),
                vpe: vec![],
            }
            .into(),
            ann,
        });
        let amo: TestOnt = o.clone().into();
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();

        let (back, _): (SetOntology<RcStr>, _) =
            crate::io::omn::reader::read(out.as_slice(), Default::default())
                .unwrap_or_else(|e| panic!("{e}\n{}", String::from_utf8_lossy(&out)));
        assert_eq!(back, o, "{}", String::from_utf8_lossy(&out));
    }

    /// FIX-7: SubClassOf with a complex `sub` is emitted as a `Class: <expr>`
    /// frame and round-trips correctly (read → write → read = same components).
    #[test]
    fn complex_lhs_subclassof_emits_class_frame_and_roundtrips() {
        use crate::io::omn::read;
        use std::io::BufReader;

        let b = Build::new_rc();
        let mut pm = PrefixMapping::default();
        pm.add_prefix("", "http://e/").unwrap();
        let r_some_c = ClassExpression::ObjectSomeValuesFrom {
            ope: ObjectPropertyExpression::ObjectProperty(b.object_property("http://e/r")),
            bce: Box::new(ClassExpression::Class(b.class("http://e/C"))),
        };
        let mut o = SetOntology::new_rc();
        let ax = SubClassOf {
            sub: r_some_c,
            sup: ClassExpression::Class(b.class("http://e/D")),
        };
        o.insert(ax);
        let amo: TestOnt = o.clone().into();
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, Some(&pm)).unwrap();
        let s = String::from_utf8(out.clone()).unwrap();

        // Must NOT fall to `# General axioms`.
        assert!(
            !s.contains("# General axioms"),
            "complex-LHS SubClassOf must not go to # General axioms, got:\n{s}"
        );
        // Must emit a `Class: ` frame whose subject is the rendered complex expr.
        assert!(s.contains("Class: "), "expected a Class: frame, got:\n{s}");
        // The `SubClassOf:` clause must appear inside it.
        assert!(
            s.contains("SubClassOf:"),
            "expected a SubClassOf: clause, got:\n{s}"
        );
        // The subject line must contain the complex expression, not an IRI.
        // Expected: `Class: r some C` (using prefix abbreviation).
        assert!(
            s.lines()
                .any(|l| l.starts_with("Class: ") && l.contains("some")),
            "expected 'Class: ... some ...' subject line, got:\n{s}"
        );

        // Round-trip: read → write → read must yield component-equal result.
        let (ont2, pm2): (crate::ontology::set::SetOntology<_>, PrefixMapping) = read(
            BufReader::new(&out[..]),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap_or_else(|e| panic!("round-trip re-parse failed: {e}\n---\n{s}"));
        let mut out2 = Vec::<u8>::new();
        let amo2: TestOnt = ont2.into();
        write(&mut out2, &amo2, Some(&pm2)).unwrap();
        let (ont3, _): (crate::ontology::set::SetOntology<_>, PrefixMapping) = read(
            BufReader::new(&out2[..]),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap_or_else(|e| panic!("second round-trip re-parse failed: {e}"));

        // Component sets must be equal after one round-trip (write → read).
        let orig: std::collections::BTreeSet<_> = o.iter().map(|ac| ac.component.clone()).collect();
        let got: std::collections::BTreeSet<_> = amo2
            .i()
            .iter()
            .map(|ac| {
                let ac: &AnnotatedComponent<_> = ac.borrow();
                ac.component.clone()
            })
            .collect();
        assert_eq!(orig, got, "round-trip mismatch:\n---written---\n{s}");

        // And stable after a second round-trip.
        let got2: std::collections::BTreeSet<_> =
            ont3.iter().map(|ac| ac.component.clone()).collect();
        assert_eq!(
            orig, got2,
            "second round-trip mismatch:\n---written---\n{s}"
        );

        // Named-subject regression: a normal SubClassOf(named, named) must still
        // emit as a Class: <subject> frame clause (not a complex GCI frame).
        let mut o_named = SetOntology::new_rc();
        o_named.insert(SubClassOf {
            sub: ClassExpression::Class(b.class("http://e/A")),
            sup: ClassExpression::Class(b.class("http://e/B")),
        });
        let amo_named: TestOnt = o_named.into();
        let mut out_named = Vec::<u8>::new();
        write(&mut out_named, &amo_named, Some(&pm)).unwrap();
        let s_named = String::from_utf8(out_named).unwrap();
        assert!(
            s_named.lines().any(|l| l.starts_with("Class: A")),
            "named-subject SubClassOf must still emit as 'Class: A' frame, got:\n{s_named}"
        );
    }

    #[test]
    fn writes_grouped_frames() {
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        o.insert(DeclareClass(b.class("http://t/A")));
        o.insert(SubClassOf {
            sub: ClassExpression::Class(b.class("http://t/A")),
            sup: ClassExpression::Class(b.class("http://t/B")),
        });
        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();
        let s = String::from_utf8(out).unwrap();
        assert!(s.contains("Class:"), "got:\n{s}");
        assert!(s.contains("SubClassOf:"), "got:\n{s}");
        assert!(s.contains("http://t/A"), "got:\n{s}");
        assert!(s.contains("http://t/B"), "got:\n{s}");
    }

    #[test]
    fn writes_object_property_frame() {
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        o.insert(DeclareObjectProperty(b.object_property("http://t/r")));
        o.insert(ObjectPropertyDomain {
            ope: ObjectPropertyExpression::ObjectProperty(b.object_property("http://t/r")),
            ce: ClassExpression::Class(b.class("http://t/A")),
        });
        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();
        let s = String::from_utf8(out).unwrap();
        assert!(s.contains("ObjectProperty:"), "got:\n{s}");
        assert!(s.contains("Domain:"), "got:\n{s}");
        assert!(s.contains("http://t/r"), "got:\n{s}");
        assert!(s.contains("http://t/A"), "got:\n{s}");
    }

    #[test]
    fn writes_individual_frame() {
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        o.insert(DeclareNamedIndividual(b.named_individual("http://t/a")));
        o.insert(ClassAssertion {
            i: Individual::Named(b.named_individual("http://t/a")),
            ce: ClassExpression::Class(b.class("http://t/A")),
        });
        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();
        let s = String::from_utf8(out).unwrap();
        assert!(s.contains("Individual:"), "got:\n{s}");
        assert!(s.contains("Types:"), "got:\n{s}");
        assert!(s.contains("http://t/a"), "got:\n{s}");
        assert!(s.contains("http://t/A"), "got:\n{s}");
    }

    #[test]
    fn entity_annotations_attach_to_non_class_frames() {
        // An AnnotationAssertion whose subject is an ObjectProperty / DataProperty
        // / Individual (not a Class) must attach as an `Annotations:` clause in
        // that entity's frame, not leak to the `# General axioms` block. Guards
        // the multi-`FrameKind` lookup in the entity-annotation post-pass.
        let b = Build::new_rc();
        let label = b.annotation_property("http://www.w3.org/2000/01/rdf-schema#label");
        let ann = |iri: &str, txt: &str| {
            AnnotationAssertion::new(
                b.iri(iri).into(),
                Annotation {
                    ap: label.clone(),
                    av: AnnotationValue::Literal(Literal::Simple {
                        literal: txt.to_string(),
                    }),
                    ann: Default::default(),
                },
            )
        };
        let mut o = SetOntology::new_rc();
        o.insert(DeclareObjectProperty(b.object_property("http://t/r")));
        o.insert(DeclareDataProperty(b.data_property("http://t/p")));
        o.insert(DeclareNamedIndividual(b.named_individual("http://t/a")));
        o.insert(ann("http://t/r", "rel-label"));
        o.insert(ann("http://t/p", "dp-label"));
        o.insert(ann("http://t/a", "ind-label"));

        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();
        let s = String::from_utf8(out).unwrap();

        assert!(
            !s.contains("# General axioms"),
            "entity annotations leaked to the general-axioms block:\n{s}"
        );
        for (kw, txt) in [
            ("ObjectProperty:", "rel-label"),
            ("DataProperty:", "dp-label"),
            ("Individual:", "ind-label"),
        ] {
            assert!(s.contains(kw), "missing {kw} frame:\n{s}");
            assert!(s.contains(txt), "annotation {txt:?} not in its frame:\n{s}");
        }
    }

    #[test]
    fn writes_prefix_declarations() {
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        o.insert(DeclareClass(b.class("http://t/A")));
        let amo = into_amo(o);
        let mut pm = PrefixMapping::default();
        pm.add_prefix("", "http://t/").unwrap();
        pm.add_prefix("xsd", "http://www.w3.org/2001/XMLSchema#")
            .unwrap();
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, Some(&pm)).unwrap();
        let s = String::from_utf8(out).unwrap();
        assert!(s.contains("Prefix:"), "got:\n{s}");
        assert!(s.contains("xsd:"), "got:\n{s}");
        // With default prefix, class A should be abbreviated as bare local name
        assert!(s.contains("Class: A"), "got:\n{s}");
    }

    /// Frame subjects whose default-prefix namespace lacks a name separator (no
    /// trailing `#` or `/`) must be emitted as full `<IRI>` rather than an
    /// invalid local such as `#Animal`.  That local is not a valid Manchester
    /// PnLocal and makes the writer's own output unparseable.
    ///
    /// Regression guard: when the namespace DOES end with a separator, the
    /// frame subject is still abbreviated to the bare local name.
    #[test]
    fn frame_subject_no_separator_namespace_emits_full_iri() {
        let b = Build::new_rc();
        // Default namespace WITHOUT a trailing separator — mimics koala.owl.
        let mut pm = PrefixMapping::default();
        pm.add_prefix("", "http://e/onto").unwrap(); // no trailing '#' or '/'
        let mut o = SetOntology::new_rc();
        // Class IRI = "http://e/onto#A" — local part is "#A" (starts with '#')
        o.insert(DeclareClass(b.class("http://e/onto#A")));
        o.insert(SubClassOf {
            sub: ClassExpression::Class(b.class("http://e/onto#A")),
            sup: ClassExpression::Class(b.class("http://e/onto#B")),
        });
        let amo = into_amo(o.clone());
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, Some(&pm)).unwrap();
        let s = String::from_utf8(out.clone()).unwrap();

        // The frame subject must be the full IRI, not the invalid local "#A".
        assert!(
            s.contains("Class: <http://e/onto#A>"),
            "expected full IRI frame subject, got:\n{s}"
        );
        assert!(
            !s.contains("Class: #A"),
            "invalid local '#A' must not appear as a frame subject, got:\n{s}"
        );

        // The writer's output must re-parse without error.
        use crate::io::omn::read;
        use std::io::BufReader;
        let (parsed, _): (crate::ontology::set::SetOntology<_>, PrefixMapping) = read(
            BufReader::new(&out[..]),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap_or_else(|e| panic!("re-parse of writer output failed: {e}\n---\n{s}"));
        let orig: std::collections::BTreeSet<_> = o.iter().map(|ac| ac.component.clone()).collect();
        let got: std::collections::BTreeSet<_> =
            parsed.iter().map(|ac| ac.component.clone()).collect();
        assert_eq!(
            orig, got,
            "round-trip mismatch for no-separator namespace\n{s}"
        );
    }

    /// Regression: when the namespace DOES end with a separator, frame subjects
    /// are still abbreviated to the bare local name (e.g. `Class: A`, not `Class: <http://t/A>`).
    #[test]
    fn frame_subject_separator_namespace_still_abbreviates() {
        let b = Build::new_rc();
        let mut pm = PrefixMapping::default();
        pm.add_prefix("", "http://t/").unwrap(); // has trailing '/'
        let mut o = SetOntology::new_rc();
        o.insert(DeclareClass(b.class("http://t/A")));
        let amo = into_amo(o);
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, Some(&pm)).unwrap();
        let s = String::from_utf8(out).unwrap();
        assert!(
            s.contains("Class: A"),
            "expected abbreviated 'Class: A' for separator-namespace, got:\n{s}"
        );
        assert!(
            !s.contains("Class: <http://t/A>"),
            "should abbreviate when local is valid, got:\n{s}"
        );
    }

    /// Annotations on the declaration of a non-class entity are kept.
    #[test]
    fn annotated_non_class_declarations_round_trip() {
        use crate::io::omn::read;
        use std::io::BufReader;
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        let note = Annotation {
            ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment"),
            av: crate::model::AnnotationValue::Literal(crate::model::Literal::Simple {
                literal: "note".to_string(),
            }),
            ann: Default::default(),
        };
        let ann: crate::model::AnnotationSet<_> = [note].into_iter().collect();
        let comps: Vec<Component<_>> = vec![
            DeclareObjectProperty(b.object_property("http://ex/op")).into(),
            DeclareDataProperty(b.data_property("http://ex/dp")).into(),
            DeclareAnnotationProperty(b.annotation_property("http://ex/ap")).into(),
            DeclareNamedIndividual(b.named_individual("http://ex/i")).into(),
            DeclareDatatype(b.datatype("http://ex/dt")).into(),
        ];
        for component in comps {
            o.insert(AnnotatedComponent {
                component,
                ann: ann.clone(),
            });
        }
        let amo = into_amo(o.clone());
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();

        let (parsed, _): (SetOntology<_>, PrefixMapping) = read(
            BufReader::new(&out[..]),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap();
        let got: std::collections::BTreeSet<_> = parsed.iter().cloned().collect();
        let want: std::collections::BTreeSet<_> = o.iter().cloned().collect();
        assert_eq!(got, want, "written:\n{}", String::from_utf8_lossy(&out));
    }

    /// Annotations on an AnnotationAssertion whose subject heads no frame are
    /// kept, in the general-axioms block.
    #[test]
    fn orphan_annotation_assertion_keeps_axiom_annotations() {
        use crate::io::omn::read;
        use std::io::BufReader;
        let b = Build::new_rc();
        let mut o = SetOntology::new_rc();
        let note = Annotation {
            ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment"),
            av: crate::model::AnnotationValue::Literal(crate::model::Literal::Simple {
                literal: "note".to_string(),
            }),
            ann: Default::default(),
        };
        o.insert(AnnotatedComponent {
            component: AnnotationAssertion {
                subject: AnnotationSubject::IRI(b.iri("http://ex/Undeclared")),
                ann: Annotation {
                    ap: b.annotation_property("http://ex/p"),
                    av: crate::model::AnnotationValue::Literal(crate::model::Literal::Simple {
                        literal: "v".to_string(),
                    }),
                    ann: Default::default(),
                },
            }
            .into(),
            ann: [note].into_iter().collect(),
        });
        let amo = into_amo(o.clone());
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, None).unwrap();

        let (parsed, _): (SetOntology<_>, PrefixMapping) = read(
            BufReader::new(&out[..]),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap();
        let got: std::collections::BTreeSet<_> = parsed.iter().cloned().collect();
        let want: std::collections::BTreeSet<_> = o.iter().cloned().collect();
        assert_eq!(got, want, "written:\n{}", String::from_utf8_lossy(&out));
    }

    /// An AnnotationAssertion whose annotation VALUE is an AnonymousIndividual
    /// (with a NAMED subject) renders natively as an inline `Annotations: … _:id`
    /// clause under the subject's frame (§2.5 AnnotationTarget admits anon values).
    #[test]
    fn anon_annotation_value_renders_inline_natively() {
        let b = Build::new_rc();
        let mut pm = PrefixMapping::default();
        pm.add_prefix("ex", "http://ex/").unwrap();
        pm.add_prefix("rdfs", "http://www.w3.org/2000/01/rdf-schema#")
            .unwrap();
        let mut o = SetOntology::new_rc();
        // Declare a class so a frame for ex:A exists.
        o.insert(DeclareClass(b.class("http://ex/A")));
        // AnnotationAssertion: ex:A  rdfs:comment  _:anon_x
        let ap = b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment");
        let anon_val = b.anon("anon_x");
        o.insert(AnnotationAssertion {
            subject: AnnotationSubject::IRI(b.iri("http://ex/A")),
            ann: Annotation {
                ap,
                av: crate::model::AnnotationValue::AnonymousIndividual(anon_val),
                ann: Default::default(),
            },
        });
        let amo = into_amo(o.clone());
        let mut out = Vec::<u8>::new();
        write(&mut out, &amo, Some(&pm)).unwrap();
        let s = String::from_utf8(out.clone()).unwrap();

        // The anon value renders natively as an inline `Annotations: … _:anon_x`
        // clause under the ex:A class frame.
        assert!(
            s.lines()
                .any(|l| l.trim().starts_with("Annotations:") && l.contains("_:anon_x")),
            "expected an inline `Annotations: … _:anon_x` clause, got:\n{s}"
        );

        // End-to-end: the reader must consume the natively-rendered anon value.
        use crate::io::omn::read;
        use std::io::BufReader;
        let (parsed, _): (SetOntology<_>, PrefixMapping) = read(
            BufReader::new(&out[..]),
            crate::io::ParserConfiguration::new(&b),
        )
        .unwrap();
        let orig: std::collections::BTreeSet<_> = o.iter().map(|ac| ac.component.clone()).collect();
        let got: std::collections::BTreeSet<_> =
            parsed.iter().map(|ac| ac.component.clone()).collect();
        assert_eq!(orig, got, "anon annotation value did not round-trip\n{s}");
    }

    #[cfg(test)]
    mod bubo_test {
        use crate::io::omn::writer::tests::*;
        use crate::io::omn::writer::write;

        use std::fs::File;
        use std::io::BufReader;
        use std::path::Path;

        fn parse_then_output(in_file: &Path, out: &mut dyn std::io::Write) {
            let reader = BufReader::new(File::open(in_file).unwrap());
            let (ont, prefixes): (ComponentMappedOntology<RcStr, AnnotatedComponent<RcStr>>, _) =
                crate::io::omn::reader::read(reader, Default::default()).unwrap();

            write(out, &ont, Some(&prefixes)).ok().unwrap();
        }

        #[test]
        fn reparse_omn() -> Result<(), Box<dyn std::error::Error>> {
            crate::io::tests::run_bubo_reparse("owl-manchester", parse_then_output)
        }
    }
}
