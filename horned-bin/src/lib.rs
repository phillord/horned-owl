//! Support for Horned command line programmes

use horned_owl::{
    error::HornedError,
    io::{
        InputFormat, ParserConfiguration, ParserOutput, RDFParserConfiguration, ResourceType,
        rdf::reader::ConcreteRcRDFOntology,
    },
    model::{Build, ForIRI, IRI, MutableOntology, OntologyID, RcAnnotatedComponent, RcStr},
    ontology::{
        component_mapped::{ComponentMappedOntology, RcComponentMappedOntology},
        indexed::ForIndex,
        set::SetOntology,
    },
    resolve::{localize_iri_favored, path_to_file_iri, strict_resolve_iri},
};

use std::{
    fs::File,
    io::{BufReader, Write as StdWrite},
    path::{Path, PathBuf},
};

pub mod input;

pub mod error {
    use super::*;

    pub fn error_missing_input() -> HornedError {
        HornedError::CommandError("Command requires an INPUT parameter".to_string())
    }
}

/// This binary's version, combined with the horned-owl library version it
/// was compiled against -- e.g. `"2.0.0 (horned-owl 2.0.0)"`. Used as the
/// `clap::App::version` for every horned-bin binary so `--version` reports
/// something meaningful instead of a stale hardcoded literal (see
/// https://github.com/phillord/horned-owl/issues/219).
pub fn version_string() -> &'static str {
    static VERSION: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    VERSION.get_or_init(|| {
        format!(
            "{} (horned-owl {})",
            env!("CARGO_PKG_VERSION"),
            horned_owl::VERSION
        )
    })
}

/// horned-owl's long-standing default format for a bare `.owl`
/// extension, used when content sniffing can't tell RDF/XML from
/// OWL/XML apart (e.g. an empty or truncated file).
const DEFAULT_OWL_RDF_FORMAT: oxrdfio::RdfFormat = oxrdfio::RdfFormat::RdfXml;

/// The `oxrdfio::RdfFormat` that `extension` denotes, if any. Whatever
/// [`oxrdfio::RdfFormat::from_extension`] recognises (`ttl`, `nt`,
/// `nq`, `trig`, `json`/`jsonld`, `n3`, `rdf`, `xml`). `"owl"` isn't
/// resolved here: it's used in the wild for both RDF/XML and OWL/XML,
/// so it needs content sniffing rather than a fixed mapping -- see
/// [`owl_extension_resource_type`].
fn rdf_format_for_extension(extension: &str) -> Option<oxrdfio::RdfFormat> {
    oxrdfio::RdfFormat::from_extension(extension)
}

/// Resolve a `.owl`-extensioned file's actual [`ResourceType`] by
/// sniffing its content, since the extension alone is ambiguous
/// between RDF/XML and OWL/XML (see #281). Falls back to RDF, matching
/// the long-standing default, when sniffing is inconclusive.
fn owl_extension_resource_type(path: &Path) -> ResourceType {
    match detect_from_path(path) {
        Some((ResourceType::OWX, _)) => ResourceType::OWX,
        _ => ResourceType::RDF,
    }
}

pub fn write<A: ForIRI, AA: ForIndex<A>, W: StdWrite>(
    format: &str,
    write: W,
    ont: &ComponentMappedOntology<A, AA>,
) -> Result<W, HornedError> {
    match format {
        "owx" => horned_owl::io::owx::writer::write(write, ont, None),
        "ofn" => horned_owl::io::ofn::writer::write(write, ont, None),
        "omn" => horned_owl::io::omn::writer::write(write, ont, None),
        "obo" => horned_owl::io::obo::writer::write(write, ont, None),
        _ => horned_owl::io::rdf::writer::write_to_rdf_format(write, ont, format),
    }
}

pub fn path_type<A: ForIRI, B: AsRef<Build<A>>>(
    path: &Path,
    config: &ParserConfiguration<A, B>,
) -> Option<ResourceType> {
    match config.input_format {
        Some(InputFormat::OFN) => return Some(ResourceType::OFN),
        Some(InputFormat::OWX) => return Some(ResourceType::OWX),
        Some(InputFormat::OMN) => return Some(ResourceType::OMN),
        Some(InputFormat::OBO) => return Some(ResourceType::OBO),
        Some(InputFormat::Rdf(_)) => return Some(ResourceType::RDF),
        Some(InputFormat::Guess) => return detect_from_path(path).map(|(rt, _)| rt),
        None => {}
    }
    match path.extension().and_then(|s| s.to_str()) {
        Some("ofn") => Some(ResourceType::OFN),
        Some("owx") => Some(ResourceType::OWX),
        Some("omn") => Some(ResourceType::OMN),
        Some("obo") => Some(ResourceType::OBO),
        Some("oml") => Some(ResourceType::OML),
        Some("owl") => Some(owl_extension_resource_type(path)),
        Some(ext) if rdf_format_for_extension(ext).is_some() => Some(ResourceType::RDF),
        _ => detect_from_path(path).map(|(rt, _)| rt),
    }
}

/// Peek at the first 64 KiB of a file and use content sniffing as a
/// fallback when the extension is missing or unrecognised. The window
/// must be large enough to get past an XML DOCTYPE with a long entity list.
fn detect_from_path(path: &Path) -> Option<(ResourceType, Option<oxrdfio::RdfFormat>)> {
    use std::io::Read;
    let mut buf = Vec::new();
    File::open(path)
        .ok()?
        .take(64 * 1024)
        .read_to_end(&mut buf)
        .ok()?;
    horned_owl::io::detect_format(&buf)
}

pub fn parse_path<B: AsRef<Build<RcStr>> + Clone>(
    path: &Path,
    config: ParserConfiguration<RcStr, B>,
) -> Result<ParserOutput<RcStr, RcAnnotatedComponent>, HornedError> {
    Ok(match path_type(path, &config) {
        Some(ResourceType::OFN) => {
            let file = File::open(path)?;
            let mut bufreader = BufReader::new(file);
            ParserOutput::ofn(horned_owl::io::ofn::reader::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OWX) => {
            let file = File::open(path)?;
            let mut bufreader = BufReader::new(file);
            ParserOutput::owx(horned_owl::io::owx::reader::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OMN) => {
            let file = File::open(path)?;
            let mut bufreader = BufReader::new(file);
            ParserOutput::omn(horned_owl::io::omn::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OBO) => {
            let file = File::open(path)?;
            let mut bufreader = BufReader::new(file);
            ParserOutput::obo(horned_owl::io::obo::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OML) => parse_oml(path, &config)?,
        Some(ResourceType::RDF) => {
            let iri = horned_owl::resolve::path_to_file_iri(config.build.as_ref(), path);
            ParserOutput::rdf(horned_owl::io::closure_reader::read(
                &iri,
                with_detected_rdf_format(path, config.into()),
            )?)
        }
        None => {
            return Err(HornedError::CommandError(format!(
                "Cannot parse a file of this format: {path:?}"
            )));
        }
    })
}

/// Read an OML file, finding its imports through the nearest catalog.
#[cfg(feature = "oml")]
fn parse_oml<B: AsRef<Build<RcStr>>>(
    path: &Path,
    config: &ParserConfiguration<RcStr, B>,
) -> Result<ParserOutput<RcStr, RcAnnotatedComponent>, HornedError> {
    horned_oml::reader::read_path(path, config.build.as_ref())
        .map(ParserOutput::oml)
        .map_err(|e| HornedError::CommandError(e.to_string()))
}

#[cfg(not(feature = "oml"))]
fn parse_oml<B: AsRef<Build<RcStr>>>(
    _path: &Path,
    _config: &ParserConfiguration<RcStr, B>,
) -> Result<ParserOutput<RcStr, RcAnnotatedComponent>, HornedError> {
    Err(HornedError::CommandError(
        "reading OML needs horned-bin built with the oml feature".to_string(),
    ))
}

/// As [`parse_path`], and when `imports` is set also read every document in
/// the import closure, in whatever format each has, failing if any of them
/// does not parse. RDF already reads its closure; for the other formats the
/// result is still the single document at `path`.
pub fn parse_path_imports<B: AsRef<Build<RcStr>> + Clone>(
    path: &Path,
    config: ParserConfiguration<RcStr, B>,
    imports: bool,
) -> Result<ParserOutput<RcStr, RcAnnotatedComponent>, HornedError> {
    let resource_type = path_type(path, &config);
    if imports && !matches!(resource_type, Some(ResourceType::RDF) | None) {
        let iri = path_to_file_iri(config.build.as_ref(), path);
        let mut closure_config = config.clone();
        closure_config.input_format = match resource_type {
            Some(ResourceType::OFN) => Some(InputFormat::OFN),
            Some(ResourceType::OWX) => Some(InputFormat::OWX),
            Some(ResourceType::OMN) => Some(InputFormat::OMN),
            _ => Some(InputFormat::OBO),
        };
        horned_owl::io::closure_reader::read_to_closure::<_, _, ConcreteRcRDFOntology, _>(
            &iri,
            closure_config.into(),
        )?;
    }
    parse_path(path, config)
}

/// Fill in `config.format` from `path`'s extension or content, unless the
/// caller already set one explicitly.
pub fn with_detected_rdf_format<A: ForIRI, B: AsRef<Build<A>>>(
    path: &Path,
    mut config: RDFParserConfiguration<A, B>,
) -> RDFParserConfiguration<A, B> {
    if config.format.is_none() {
        config.format = match config.common.input_format {
            Some(InputFormat::Rdf(fmt)) => fmt,
            Some(InputFormat::Guess) => detect_from_path(path).and_then(|(_, fmt)| fmt),
            _ => match path.extension().and_then(|s| s.to_str()) {
                Some("owl") => match detect_from_path(path) {
                    // Genuinely OWL/XML: no RDF format applies, and callers
                    // reaching this point at all (rather than dispatching to
                    // the OWX reader via `path_type`) don't consult it.
                    Some((ResourceType::OWX, _)) => None,
                    Some((_, fmt)) => fmt,
                    None => Some(DEFAULT_OWL_RDF_FORMAT),
                },
                ext => ext
                    .and_then(rdf_format_for_extension)
                    .or_else(|| detect_from_path(path).and_then(|(_, fmt)| fmt)),
            },
        };
    }
    config
}

/// Parse but only as far as the imports, if that makes sense.
pub fn parse_imports<B: AsRef<Build<RcStr>>>(
    path: &Path,
    config: ParserConfiguration<RcStr, B>,
) -> Result<ParserOutput<RcStr, RcAnnotatedComponent>, HornedError> {
    let file = File::open(path)?;
    let mut bufreader = BufReader::new(file);
    Ok(match path_type(path, &config) {
        Some(ResourceType::OFN) => {
            ParserOutput::ofn(horned_owl::io::ofn::reader::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OWX) => {
            ParserOutput::owx(horned_owl::io::owx::reader::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OMN) => {
            // Manchester has no imports-only parse; read the whole document.
            ParserOutput::omn(horned_owl::io::omn::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OBO) => {
            // OBO has no imports-only parse; read the whole document.
            ParserOutput::obo(horned_owl::io::obo::read(&mut bufreader, config)?)
        }
        Some(ResourceType::OML) => parse_oml(path, &config)?,
        Some(ResourceType::RDF) => {
            let config = with_detected_rdf_format(path, config.into());
            let mut p = horned_owl::io::rdf::reader::parser_with_build(&mut bufreader, config)?;
            p.parse_imports()?;
            ParserOutput::rdf(p.as_ontology_and_incomplete())
        }
        None => {
            return Err(HornedError::CommandError(format!(
                "Cannot parse a file of this format: {path:?}"
            )));
        }
    })
}

pub fn materialize<B: AsRef<Build<RcStr>> + Clone>(
    file_or_iri: &str,
    config: ParserConfiguration<RcStr, B>,
) -> Result<Vec<IRI<RcStr>>, HornedError> {
    let mut v = vec![];
    let b = Build::new();

    // A remote document is saved locally, beside which its imports go.
    let file_pathbuf = match input::locate(file_or_iri) {
        input::Location::Remote(iri) => ensure_local(
            &b.iri(iri),
            None,
            config.remote_body_limit,
            config.local_only,
        )?,
        input::Location::File(path) => path,
    };

    materialize_1(&file_pathbuf, config, &mut v, true)?;
    Ok(v)
}

fn ensure_local(
    iri: &IRI<RcStr>,
    relative_doc_iri: Option<&IRI<RcStr>>,
    remote_body_limit: u64,
    local_only: bool,
) -> Result<PathBuf, HornedError> {
    let Some(local_path) = localize_iri_favored(iri, relative_doc_iri) else {
        return Err(HornedError::ImportError(format!(
            "cannot materialize IRI {iri}: it has no local file name"
        )));
    };

    if !local_path.exists() {
        println!("Retrieving Ontology: {}", iri);
        let imported_data = strict_resolve_iri(iri, remote_body_limit, local_only)?;
        println!("Saving to {}", local_path.display());
        let mut file = File::create(&local_path)?;
        file.write_all(imported_data.as_bytes())?;
    } else {
        println!("Already Present: {}", local_path.display());
    }
    Ok(local_path)
}

fn materialize_1<'a, B: AsRef<Build<RcStr>> + Clone>(
    file_location: &PathBuf,
    config: ParserConfiguration<RcStr, B>,
    done: &'a mut Vec<IRI<RcStr>>,
    recurse: bool,
) -> Result<&'a mut Vec<IRI<RcStr>>, HornedError> {
    println!("Parsing: {}", file_location.display());
    // An import is saved under the importer's extension, whatever its
    // format, so trust the content over the name where we can tell.
    let mut doc_config = config.clone();
    if doc_config.input_format.is_none() && detect_from_path(file_location).is_some() {
        doc_config.input_format = Some(InputFormat::Guess);
    }
    let amont: RcComponentMappedOntology =
        parse_imports(Path::new(file_location), doc_config)?.into();
    let import = amont.i().import();

    let doc_iri = path_to_file_iri(config.build.as_ref(), file_location.as_path());
    // Get all the imports
    for i in import {
        if !done.contains(&i.0) {
            done.push(i.0.clone());
            let local_path = ensure_local(
                &i.0,
                Some(&doc_iri),
                config.remote_body_limit,
                config.local_only,
            )?;

            if recurse {
                materialize_1(&local_path, config.clone(), done, true)?;
            }
        } else {
            println!("Already materialized: {}", i.0);
        }
    }

    Ok(done)
}

pub fn generate_big_owl<W: StdWrite>(size: isize, format: &str, w: W) -> Result<W, HornedError> {
    let b = Build::new_rc();
    let mut o = SetOntology::new_rc();

    o.insert(OntologyID {
        iri: Some(b.iri("http://www.example.com/iri")),
        viri: None,
    });

    for i in 1..size + 1 {
        o.declare(b.class(format!("https://www.example.com/o{}", i)));
    }

    let amo: RcComponentMappedOntology = o.into();
    write(format, w, &amo)
}

pub mod naming {
    use horned_owl::model::ComponentKind;
    use horned_owl::model::ComponentKind::*;

    pub fn name(axk: &ComponentKind) -> &'static str {
        match axk {
            OntologyID => "Ontology ID",
            DocIRI => "Doc IRI",
            OntologyAnnotation => "Ontology Annotation",
            Import => "Import",
            DeclareClass => "Declare Class",
            DeclareObjectProperty => "Declare Object Property",
            DeclareAnnotationProperty => "Declare Annotation Property",
            DeclareDataProperty => "Declare Data Property",
            DeclareNamedIndividual => "Declare Named Individual",
            DeclareDatatype => "Declare Datatype",
            SubClassOf => "Sub-Class Of",
            EquivalentClasses => "Equivalent Classes",
            DisjointClasses => "Disjoint Classes",
            DisjointUnion => "Disjoint Union",
            SubObjectPropertyOf => "Sub Object Property Of",
            EquivalentObjectProperties => "Equivalent Object Properties",
            DisjointObjectProperties => "Disjoint Object Properties",
            InverseObjectProperties => "Inverse Object Properties",
            ObjectPropertyDomain => "Object Property Domain",
            ObjectPropertyRange => "Object Property Range",
            FunctionalObjectProperty => "Functional Object Property",
            InverseFunctionalObjectProperty => "Inverse Functional Object Property",
            ReflexiveObjectProperty => "Reflexive Object Property",
            IrreflexiveObjectProperty => "Irreflexive Object Property",
            SymmetricObjectProperty => "Symmetric Object Property",
            AsymmetricObjectProperty => "Asymmetric Object Property",
            TransitiveObjectProperty => "Transitive Object Property",
            SubDataPropertyOf => "Sub Data Property Of",
            EquivalentDataProperties => "Equivalent Data Properties",
            DisjointDataProperties => "Disjoint Data Properties",
            DataPropertyDomain => "Data Property Domain",
            DataPropertyRange => "Data Property Range",
            FunctionalDataProperty => "Functional Data Property",
            DatatypeDefinition => "Datatype Definition",
            HasKey => "Has Key",
            SameIndividual => "Same Individual",
            DifferentIndividuals => "Different Individuals",
            ClassAssertion => "Class Assertion",
            ObjectPropertyAssertion => "Object Property Assertion",
            NegativeObjectPropertyAssertion => "Negative Object Property Assertion",
            DataPropertyAssertion => "Data Property Assertion",
            NegativeDataPropertyAssertion => "Negative Data Property Assertion",
            AnnotationAssertion => "Annotation Assertion",
            SubAnnotationPropertyOf => "Sub Annotation Property Of",
            AnnotationPropertyDomain => "Annotation Property Domain",
            AnnotationPropertyRange => "Annotation Property Range",
            Rule => "Rule",
        }
    }
}

pub mod validation {
    use horned_owl::{io::rdf::reader::IncompleteParse, model::ForIRI};

    pub fn write_incomplete<T: ForIRI>(incomplete: IncompleteParse<T>) {
        println!("\n\nIncompleted Parsed");
        println!("\tSimple Triples: {:#?}", incomplete.simple);
        println!("\tbnode: {:#?}", incomplete.bnode);
        println!("\tsequences: {:#?}", incomplete.bnode_seq);
        println!("\tClass Expressions: {:#?}", incomplete.class_expression);
        println!(
            "\tObject Property Expressions: {:#?}",
            incomplete.object_property_expression
        );
        println!("\tData Range: {:#?}", incomplete.data_range);
        println!("\tAnnotations: {:#?}", incomplete.ann_map);
    }
}

pub mod summary {

    use horned_owl::{
        model::{AnnotatedComponent, Annotation, Component, ComponentKind, ForIRI, HigherKinded},
        ontology::{component_mapped::RcComponentMappedOntology, indexed::IterableOntologyIndex},
    };
    use indexmap::map::IndexMap;
    use std::borrow::Borrow;

    #[derive(Debug)]
    pub struct SummaryStatistics {
        pub logical_axiom: usize,
        pub annotation_axiom: usize,
        pub meta_comp: usize,
        pub axiom_type: IndexMap<ComponentKind, usize>,
        pub annotations: AnnotationStatistics,
    }

    /// Statistics on the annotations carried by components.
    #[derive(Debug, Default)]
    pub struct AnnotationStatistics {
        /// Components with at least one annotation.
        pub annotated: usize,
        /// Annotations on components.
        pub total: usize,
        /// Annotations on other annotations, at any depth.
        pub nested: usize,
        /// Annotated components with 1, 2, 3-5 and 6 or more annotations.
        pub per_component: [usize; 4],
        /// Annotated components and their annotations, for each kind that
        /// has any.
        pub by_kind: IndexMap<ComponentKind, (usize, usize)>,
    }

    impl SummaryStatistics {
        pub fn with_axiom_types(&self) -> impl Iterator<Item = (&ComponentKind, &usize)> + '_ {
            self.axiom_type.iter().filter(|&(_, v)| v > &0)
        }
    }

    pub fn summarize<O: Into<RcComponentMappedOntology>>(ont: O) -> SummaryStatistics
    where
        O:,
    {
        let ont: RcComponentMappedOntology = ont.into();
        SummaryStatistics {
            logical_axiom: ont
                .i()
                .iter()
                .filter(|&c| {
                    let c: &AnnotatedComponent<_> = c.borrow();
                    c.is_axiom()
                })
                .count(),
            annotation_axiom: ont
                .i()
                .iter()
                .map(|aa| {
                    let aa: &AnnotatedComponent<_> = aa.borrow();
                    aa.ann.len()
                })
                .sum::<usize>(),
            meta_comp: ont
                .i()
                .iter()
                .filter(|&c| {
                    let c: &AnnotatedComponent<_> = c.borrow();
                    c.is_meta()
                })
                .count(),
            annotations: annotation_statistics(&ont),
            axiom_type: axiom_types(ont),
        }
    }

    fn axiom_types<O: Into<RcComponentMappedOntology>>(ont: O) -> IndexMap<ComponentKind, usize> {
        let ont: RcComponentMappedOntology = ont.into();
        let mut im = IndexMap::new();
        for ax in ComponentKind::all_kinds() {
            im.insert(ax, ont.i().component(ax).count());
        }

        im
    }

    fn annotation_statistics(ont: &RcComponentMappedOntology) -> AnnotationStatistics {
        let mut stats = AnnotationStatistics::default();
        for kind in ComponentKind::all_kinds() {
            for ac in ont.i().component_for_kind(kind) {
                // Ontology annotations and annotation assertions hold an
                // annotation which can itself be annotated.
                let inner = match &ac.component {
                    Component::OntologyAnnotation(oa) => nested(&oa.0),
                    Component::AnnotationAssertion(aa) => nested(&aa.ann),
                    _ => 0,
                };
                stats.nested += inner + ac.ann.iter().map(nested).sum::<usize>();

                let len = ac.ann.len();
                let bucket = match len {
                    0 => continue,
                    1 => 0,
                    2 => 1,
                    3..=5 => 2,
                    _ => 3,
                };
                stats.annotated += 1;
                stats.total += len;
                stats.per_component[bucket] += 1;

                let (components, annotations) = stats.by_kind.entry(kind).or_default();
                *components += 1;
                *annotations += len;
            }
        }

        stats
    }

    fn nested<A: ForIRI>(ann: &Annotation<A>) -> usize {
        ann.ann.iter().map(|a| 1 + nested(a)).sum()
    }
}

pub mod config {
    use clap::App;
    use clap::ArgAction;
    use clap::ArgMatches;
    use horned_owl::error::HornedError;
    use horned_owl::io::{InputFormat, ParserConfiguration};
    use horned_owl::model::{Build, ForIRI};
    use std::path::PathBuf;

    /// Add parser-config options as *global* args on the unified `horned`
    /// binary's top-level App (see `horned.rs`) -- with `global(true)`,
    /// clap makes them available on every subcommand's own `ArgMatches`
    /// regardless of whether the flag is given before or after the
    /// subcommand name. Not called by the standalone single-subcommand
    /// binaries (`horned-parse` etc): almost every subcommand parses
    /// something, so these options belong on the shared `horned
    /// <subcommand>` front door rather than duplicated per binary --
    /// mirrors how `git` only offers most flags on `git <subcommand>`,
    /// not on the individual `git-<subcommand>` binaries.
    pub fn parser_app_global(app: App<'static>) -> App<'static> {
        app.arg(
            clap::arg!(--"lax")
                .required(false)
                .global(true)
                .action(ArgAction::SetTrue)
                .help("Parse in a lax manner"),
        )
        .arg(
            clap::arg!(--"remote-body-limit" <BYTES>)
                .required(false)
                .global(true)
                .value_parser(clap::value_parser!(u64))
                .help(
                    "Maximum bytes to read from a remote IRI resolution \
                     (e.g. while following owl:imports); unbounded if not given",
                ),
        )
        .arg(
            clap::arg!(--"local-only")
                .required(false)
                .global(true)
                .action(ArgAction::SetTrue)
                .help(
                    "Never access the network -- fail instead of resolving \
                     an IRI (e.g. an owl:imports target) remotely",
                ),
        )
        .arg(
            clap::arg!(--"imports")
                .required(false)
                .global(true)
                .action(ArgAction::SetTrue)
                .help(
                    "Also read every document in the owl:imports closure, \
                     whatever its format (RDF input always does)",
                ),
        )
        .arg(
            clap::arg!(--"catalog" <FILE>)
                .required(false)
                .global(true)
                .value_parser(clap::value_parser!(std::path::PathBuf))
                .help(
                    "Resolve owl:imports through this OASIS XML catalog. Without it, \
                     a catalog-v001.xml in the same directory as a local input file \
                     is used if present",
                ),
        )
        .arg(
            clap::arg!(--"no-catalog")
                .required(false)
                .global(true)
                .action(ArgAction::SetTrue)
                .help(
                    "Do not look for a catalog-v001.xml beside the input file \
                     (a catalog given with --catalog is still used)",
                ),
        )
        .arg(
            clap::arg!(--"input-format" <FORMAT>)
                .required(false)
                .global(true)
                .help(
                    "Override input format detection. Accepted values: \
                     owl, rdf, xml (RDF/XML), ttl (Turtle), nt (N-Triples), \
                     owx (OWL/XML), ofn (Functional Syntax), omn (Manchester), \
                     guess (detect from content)",
                ),
        )
    }

    /// Whether `--imports` was given. Like the parser options, it is only
    /// registered on the unified `horned` binary, so it is off elsewhere.
    pub fn imports(matches: &ArgMatches) -> bool {
        matches
            .try_get_one::<bool>("imports")
            .ok()
            .flatten()
            .copied()
            .unwrap_or(false)
    }

    /// The catalog `matches` asks for, for the document `input`: the file
    /// named by `--catalog`, else a `catalog-v001.xml` in the directory of a
    /// local `input` (as ROBOT does) unless `--no-catalog` is given. A
    /// catalog that is named or found but cannot be read is an error.
    pub fn catalog(
        matches: &ArgMatches,
        input: &crate::input::Input,
    ) -> Result<Option<std::rc::Rc<horned_catalog::Catalog>>, HornedError> {
        let path = match matches.try_get_one::<PathBuf>("catalog").ok().flatten() {
            Some(path) => path.clone(),
            None => {
                let disabled = matches
                    .try_get_one::<bool>("no-catalog")
                    .ok()
                    .flatten()
                    .copied()
                    .unwrap_or(false);
                match input.discover_catalog() {
                    Some(path) if !disabled => path,
                    _ => return Ok(None),
                }
            }
        };

        horned_catalog::Catalog::from_path(&path)
            .map(|c| Some(std::rc::Rc::new(c)))
            .map_err(|e| {
                HornedError::CommandError(format!("Cannot read catalog {}: {e}", path.display()))
            })
    }

    /// `config` with the catalog that [`catalog`] chooses for `input`.
    pub fn with_catalog<A: ForIRI, B: AsRef<Build<A>>>(
        matches: &ArgMatches,
        input: &crate::input::Input,
        mut config: ParserConfiguration<A, B>,
    ) -> Result<ParserConfiguration<A, B>, HornedError> {
        config.catalog = catalog(matches, input)?;
        Ok(config)
    }

    /// `lax`/`remote-body-limit`/`local-only` are only registered on the
    /// unified `horned` binary (see `parser_app_global`), not on the
    /// standalone `horned-*` binaries -- so on those, `matches` won't have
    /// these arg ids defined at all. `try_get_one` reports that as `Err`,
    /// same as "not provided" reports `Ok(None)`; either way we fall back
    /// to the off/unbounded default, whereas `get_one` panics on an
    /// undefined id.
    pub fn parser_config<'a, A: ForIRI>(
        matches: &ArgMatches,
        build: &'a Build<A>,
    ) -> ParserConfiguration<A, &'a Build<A>> {
        let mut config = ParserConfiguration::new(build);
        config.lax = matches
            .try_get_one::<bool>("lax")
            .ok()
            .flatten()
            .copied()
            .unwrap_or(false);
        config.remote_body_limit = matches
            .try_get_one::<u64>("remote-body-limit")
            .ok()
            .flatten()
            .copied()
            .unwrap_or(u64::MAX);
        config.local_only = matches
            .try_get_one::<bool>("local-only")
            .ok()
            .flatten()
            .copied()
            .unwrap_or(false);
        config.input_format = matches
            .try_get_one::<String>("input-format")
            .ok()
            .flatten()
            .and_then(|s| s.parse::<InputFormat>().ok());
        config
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use horned_owl::{
        model::{
            AnnotatedComponent, Annotation, AnnotationSet, ComponentKind, DeclareClass,
            MutableOntology, OntologyAnnotation, SubClassOf,
        },
        ontology::set::SetOntology,
    };

    fn write_owl(dir: &mktemp::Temp, content: &str) -> PathBuf {
        let path = dir.join("test.owl");
        std::fs::write(&path, content).unwrap();
        path
    }

    const RDF_XML: &str = r#"<?xml version="1.0"?>
<rdf:RDF xmlns:owl="http://www.w3.org/2002/07/owl#"
     xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">
    <owl:Ontology rdf:about="http://www.example.com/test"/>
</rdf:RDF>
"#;

    const OWL_XML: &str = r#"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     ontologyIRI="http://www.example.com/test">
</Ontology>
"#;

    #[test]
    fn detect_from_path_gets_past_long_doctype() {
        let entities: String = (0..40)
            .map(|i| format!("  <!ENTITY e{i} \"http://www.example.com/entity/{i}.owl#\">\n"))
            .collect();
        let content = format!(
            "<?xml version=\"1.0\"?>\n<!DOCTYPE rdf:RDF [\n{entities}]>\n{}",
            RDF_XML.trim_start_matches("<?xml version=\"1.0\"?>\n")
        );
        assert!(content.find("<rdf:RDF").unwrap() > 512);

        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, &content);
        assert!(matches!(
            detect_from_path(&path),
            Some((ResourceType::RDF, Some(oxrdfio::RdfFormat::RdfXml)))
        ));
    }

    #[test]
    fn owl_extension_resource_type_sniffs_rdf_xml() {
        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, RDF_XML);
        assert!(matches!(
            owl_extension_resource_type(&path),
            ResourceType::RDF
        ));
    }

    #[test]
    fn owl_extension_resource_type_sniffs_owl_xml() {
        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, OWL_XML);
        assert!(matches!(
            owl_extension_resource_type(&path),
            ResourceType::OWX
        ));
    }

    #[test]
    fn path_type_dispatches_owl_xml_content_under_owl_extension() {
        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, OWL_XML);
        let config: ParserConfiguration<RcStr> = ParserConfiguration::default();
        assert!(matches!(path_type(&path, &config), Some(ResourceType::OWX)));
    }

    #[test]
    fn path_type_dispatches_rdf_xml_content_under_owl_extension() {
        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, RDF_XML);
        let config: ParserConfiguration<RcStr> = ParserConfiguration::default();
        assert!(matches!(path_type(&path, &config), Some(ResourceType::RDF)));
    }

    #[test]
    fn with_detected_rdf_format_sniffs_owl_xml_content_under_owl_extension() {
        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, OWL_XML);
        let config: RDFParserConfiguration<RcStr> =
            with_detected_rdf_format(&path, ParserConfiguration::default().into());
        // OWL/XML has no oxrdfio::RdfFormat -- detection correctly finds
        // nothing to pin here; dispatch to the right reader happens at the
        // `path_type`/`ResourceType` level instead.
        assert_eq!(config.format, None);
    }

    #[test]
    fn summarize_counts_annotations() {
        let b = Build::new_rc();
        let ann = |value: &str, ann: AnnotationSet<RcStr>| Annotation {
            ap: b.annotation_property("http://www.example.com/p"),
            av: b.iri(value).into(),
            ann,
        };
        let anns = |n: usize| -> AnnotationSet<RcStr> {
            (0..n)
                .map(|i| ann(&format!("http://www.example.com/{i}"), Default::default()))
                .collect()
        };
        let declare = |i: &str| DeclareClass(b.class(i));

        let mut ont = SetOntology::new_rc();
        for (i, n) in [0, 1, 2, 3, 5, 6].into_iter().enumerate() {
            let class = format!("http://www.example.com/C{i}");
            ont.insert(AnnotatedComponent::new(declare(&class), anns(n)));
        }
        // Two levels of nesting, on a component and on an ontology annotation.
        let deep = ann(
            "http://www.example.com/a",
            [ann("http://www.example.com/b", anns(1))].into(),
        );
        ont.insert(AnnotatedComponent::new(
            SubClassOf {
                sub: b.class("http://www.example.com/C0").into(),
                sup: b.class("http://www.example.com/C1").into(),
            },
            [deep.clone()].into(),
        ));
        ont.insert(OntologyAnnotation(deep));

        let stats = summary::summarize(ont).annotations;
        assert_eq!(stats.annotated, 6);
        assert_eq!(stats.total, 18);
        assert_eq!(stats.nested, 4);
        assert_eq!(stats.per_component, [2, 1, 2, 1]);
        assert_eq!(
            stats.by_kind.into_iter().collect::<Vec<_>>(),
            vec![(ComponentKind::DeclareClass, (5, 17)), (ComponentKind::SubClassOf, (1, 1)),]
        );
    }

    #[test]
    fn with_detected_rdf_format_sniffs_rdf_xml_content_under_owl_extension() {
        let dir = mktemp::Temp::new_dir().unwrap();
        let path = write_owl(&dir, RDF_XML);
        let config: RDFParserConfiguration<RcStr> =
            with_detected_rdf_format(&path, ParserConfiguration::default().into());
        assert_eq!(config.format, Some(oxrdfio::RdfFormat::RdfXml));
    }
}
