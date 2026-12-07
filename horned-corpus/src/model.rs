use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum Format {
    RdfXml,
    OwlXml,
    Ofn,
    /// OFN read by the nom reader. Never detected as a source; as a target
    /// it is written by the ofn writer and re-read by the nom reader, so
    /// that both OFN readers see every ontology.
    OfnNom,
    /// OFN: the model is written with the streaming writer (`write_stream`)
    /// and re-read by the pest reader, which has no streaming mode and reads
    /// the whole document into memory. Only the write is streamed. Never
    /// detected as a source.
    OfnStreamWrite,
    /// OFN: written with the streaming writer and re-read by the nom
    /// streaming `Reader`, one item at a time, without the prescan that the
    /// nom `read` does. Never detected as a source.
    OfnNomStream,
    /// OFN written by the ofn writer and re-read by the nom streaming
    /// `Reader`: tests that a document written in memory can be streamed.
    /// Never detected as a source.
    OfnStreamRead,
    Omn,
    /// OMN written by the omn writer and re-read by the nom reader, as
    /// `OfnNom` is for OFN.
    OmnNom,
    /// As `OfnStreamWrite`, for OMN.
    OmnStreamWrite,
    /// As `OfnNomStream`, for OMN.
    OmnNomStream,
    /// As `OfnStreamRead`, for OMN.
    OmnStreamRead,
    Obo,
    /// OBO written by the obo writer and re-read by the nom reader, as
    /// `OfnNom` is for OFN.
    OboNom,
    /// As `OfnStreamWrite`, for OBO.
    OboStreamWrite,
    /// As `OfnNomStream`, for OBO.
    OboNomStream,
    /// As `OfnStreamRead`, for OBO.
    OboStreamRead,
    /// Turtle / N-Triples (read only — via the oxrdfio-backed RDF reader with
    /// `RdfFormat::Turtle`; there is no Turtle *writer*, so it never appears as
    /// a round-trip target).
    Turtle,
    Unknown,
}

#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Outcome {
    Ok,
    ReadFail,
    WriteFail,
    RereadFail,
    Panic,
    Skipped,
}

#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum Category {
    InferredDeclaration,
    NaryReshape,
    Normalization,
    AnnotationNormalization,
    AnnotationLoss,
    BlankNodeRelabel,
    Unknown,
}

#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Side {
    Source,
    RoundTrip,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct DiffItem {
    pub side: Side,
    pub component_kind: String,
    pub category: Category,
    pub debug: String,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Default)]
pub struct IncompleteSummary {
    pub simple: usize,
    pub bnode: usize,
    pub class_expression: usize,
    pub annotation: usize,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct SourceReadReport {
    pub ontology: String,
    pub source_format: Format,
    pub outcome: Outcome,
    pub is_complete: bool,
    pub incomplete: Option<IncompleteSummary>,
    pub error: Option<String>,
    pub read_us: Option<u64>,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct CaseResult {
    pub ontology: String,
    pub source_format: Format,
    pub target_format: Format,
    pub outcome: Outcome,
    pub error: Option<String>,
    pub exact: bool,
    /// Every diff, as a sweep writes it. A report reads with `load_records`,
    /// which keeps only the diffs it prints (see `side_counts`).
    pub diffs: Vec<DiffItem>,
    /// The number of lost and gained diffs, when `diffs` has been cut down
    /// to the ones a report prints. Never written to a results file.
    #[serde(default, skip_serializing)]
    pub side_counts: Option<(usize, usize)>,
    pub category_counts: BTreeMap<Category, usize>,
    pub write_us: Option<u64>,
    pub reread_us: Option<u64>,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct RunHeader {
    pub horned_owl_rev: String,
    pub corpus: String,
    pub started: String,
}

/// The four OWL 2 profiles `horned-profile`/ROBOT's `validate-profile` both
/// check. Named to match ROBOT's `-p` flag values (`DL`/`EL`/`QL`/`RL`),
/// which the `profile` module's `robot_verdicts` passes straight through.
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum Profile {
    Dl,
    El,
    Ql,
    Rl,
}

/// One checker's (horned-profile's, or ROBOT/the OWL API's) verdict for one
/// ontology against one profile.
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub struct ProfileVerdict {
    pub conformant: bool,
    pub violation_count: usize,
}

/// Profile-conformance results for one ontology: horned-profile's own
/// verdicts (always present), ROBOT/the OWL API's ground-truth verdicts
/// (present only when the cross-check was run -- see `profile` module doc),
/// and, when both are present, whether each profile's `conformant` verdict
/// agrees between the two.
#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct ProfileCheckResult {
    pub ontology: String,
    pub horned: BTreeMap<Profile, ProfileVerdict>,
    pub robot: Option<BTreeMap<Profile, ProfileVerdict>>,
    pub agreement: BTreeMap<Profile, bool>,
}

/// A reasoner the `reason` sweep can run an ontology through.
///
/// All three are the OWL API implementations in ROBOT's jar.
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum Reasoner {
    /// OWL 2 EL.
    Elk,
    /// OWL 2 DL by hypertableau.
    // Named explicitly: deriving snake_case from `HermiT`/`JFact` yields
    // `hermi_t`/`j_fact` in the results file.
    #[serde(rename = "hermit")]
    HermiT,
    /// OWL 2 DL by tableau.
    #[serde(rename = "jfact")]
    JFact,
}

/// How one reasoner got on with one ontology.
#[derive(Serialize, Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum ReasonOutcome {
    /// Reasoning completed and the ontology is consistent.
    Ok,
    /// The reasoner reported the ontology inconsistent, or classes
    /// unsatisfiable. A genuine result about the ontology, not a failure.
    Inconsistent,
    /// Killed for exceeding the per-ontology time budget. Expected on the
    /// larger ontologies for the DL reasoners, and the main reason a run
    /// needs a timeout at all.
    Timeout,
    /// ROBOT could not reason at all -- unresolvable imports, a parse
    /// failure, an unsupported construct.
    Failed,
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct ReasonResult {
    pub ontology: String,
    pub reasoner: Reasoner,
    pub outcome: ReasonOutcome,
    /// Wall-clock time for the reasoner process, including JVM startup --
    /// which is a large fixed cost, so these are only fair compared against
    /// each other, not against an in-process Rust reasoner.
    pub elapsed_ms: u64,
    /// Axioms in `robot reason`'s output. Only found in older results files;
    /// a sweep now records a [`Comparison`] instead.
    pub inferred_axioms: Option<usize>,
    /// First line of the error, when it failed.
    pub error: Option<String>,
}

/// Where one reasoner's answer differs from the reference's.
#[derive(Serialize, Deserialize, Clone, Debug, PartialEq, Default)]
pub struct Difference {
    /// In the reference's answer only.
    pub missing: usize,
    /// In this reasoner's answer only.
    pub extra: usize,
    /// A few of each, `-` for missing and `+` for extra.
    pub sample: Vec<String>,
}

/// One reasoner's answer for one ontology against the reference reasoner's.
#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
pub struct Comparison {
    pub ontology: String,
    pub reasoner: Reasoner,
    pub reference: Reasoner,
    pub consistent: bool,
    pub reference_consistent: bool,
    /// The reasoner is not complete for this ontology, so what it misses is
    /// not a disagreement.
    pub incomplete: bool,
    pub unsatisfiable: Difference,
    pub subsumptions: Difference,
}

impl Comparison {
    /// The answers differ in a way the reasoner's completeness does not
    /// excuse.
    pub fn disagrees(&self) -> bool {
        let consistency =
            self.consistent != self.reference_consistent && (!self.incomplete || !self.consistent);
        let extra = self.unsatisfiable.extra + self.subsumptions.extra > 0;
        consistency || extra || (!self.incomplete && self.differs())
    }

    /// The answers are not identical.
    pub fn differs(&self) -> bool {
        self.consistent != self.reference_consistent
            || self.unsatisfiable.missing + self.unsatisfiable.extra > 0
            || self.subsumptions.missing + self.subsumptions.extra > 0
    }
}

#[derive(Serialize, Deserialize, Clone, Debug, PartialEq)]
#[serde(tag = "record", rename_all = "snake_case")]
pub enum Record {
    Header(RunHeader),
    Source(SourceReadReport),
    Case(CaseResult),
    Profile(ProfileCheckResult),
    Reason(ReasonResult),
    Comparison(Comparison),
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn record_json_roundtrips() {
        let rec = Record::Case(CaseResult {
            ontology: "X".into(),
            source_format: Format::RdfXml,
            target_format: Format::Omn,
            outcome: Outcome::Ok,
            error: None,
            exact: false,
            diffs: vec![DiffItem {
                side: Side::RoundTrip,
                component_kind: "DeclareClass".into(),
                category: Category::InferredDeclaration,
                debug: "…".into(),
            }],
            side_counts: None,
            category_counts: [(Category::InferredDeclaration, 1)].into_iter().collect(),
            write_us: Some(10),
            reread_us: Some(20),
        });
        let js = serde_json::to_string(&rec).unwrap();
        let back: Record = serde_json::from_str(&js).unwrap();
        assert_eq!(rec, back);
    }

    #[test]
    fn profile_record_json_roundtrips() {
        let rec = Record::Profile(ProfileCheckResult {
            ontology: "X".into(),
            horned: [(
                Profile::El,
                ProfileVerdict {
                    conformant: false,
                    violation_count: 1,
                },
            )]
            .into_iter()
            .collect(),
            robot: Some(
                [(
                    Profile::El,
                    ProfileVerdict {
                        conformant: false,
                        violation_count: 1,
                    },
                )]
                .into_iter()
                .collect(),
            ),
            agreement: [(Profile::El, true)].into_iter().collect(),
        });
        let js = serde_json::to_string(&rec).unwrap();
        let back: Record = serde_json::from_str(&js).unwrap();
        assert_eq!(rec, back);
    }
}
