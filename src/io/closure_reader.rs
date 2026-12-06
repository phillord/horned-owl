use crate::error::HornedError;
use crate::io::IncompleteParse;
use crate::io::InputFormat;
use crate::io::ParserConfiguration;
use crate::io::RDFParserConfiguration;
use crate::io::rdf::reader::KindEvidence;
use crate::io::rdf::reader::KindEvidenceIndex;
use crate::io::rdf::reader::OntologyParser;
use crate::io::rdf::reader::RDFOntology;
use crate::io::rdf::reader::parser_with_build;
use crate::io::{ResourceType, detect_format};
use crate::model::AnnotatedComponent;
use crate::model::Build;
use crate::model::Component;
use crate::model::DocIRI;
use crate::model::ForIRI;
use crate::model::IRI;
use crate::model::Import;
use crate::ontology::declaration_mapped::DeclarationMappedIndex;
use crate::ontology::indexed::ForIndex;
use crate::ontology::set::SetIndex;
use crate::resolve::path_to_file_iri;
use crate::resolve::resolve_iri;

use std::collections::{HashMap, HashSet};
use std::path::PathBuf;

/// Name `doc` as the document that `e` came from.
fn in_document(e: HornedError, doc: &str) -> HornedError {
    HornedError::InDocument {
        document: doc.to_string(),
        source: Box::new(e),
    }
}

/// One document in the closure, in whatever state its format needs.
#[allow(clippy::large_enum_variant)]
enum Entry<A: ForIRI, AA: ForIndex<A>, O: RDFOntology<A, AA>, B: AsRef<Build<A>>> {
    /// Imports and declarations parsed; axioms await `finish_parse`.
    Rdf(OntologyParser<A, AA, O, B>),
    /// Any other format: read completely in one go. Manchester Syntax
    /// keeps its text, to be read again once its imports are known.
    Done(O, Option<Source<A>>),
}

/// A Manchester Syntax document that is read again with the
/// declarations of its imports closure.
struct Source<A: ForIRI> {
    text: String,
    doc: IRI<A>,
}

impl<A: ForIRI, AA: ForIndex<A>, O: RDFOntology<A, AA>, B: AsRef<Build<A>>> Entry<A, AA, O, B> {
    /// The index that an ontology importing this one consults.
    fn declaration_index(&self) -> &DeclarationMappedIndex<A, AA> {
        match self {
            Entry::Rdf(p) => <O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(p.ontology_ref()),
            Entry::Done(o, _) => <O as AsRef<DeclarationMappedIndex<A, AA>>>::as_ref(o),
        }
    }

    fn mut_ontology_ref(&mut self) -> &mut O {
        match self {
            Entry::Rdf(p) => p.mut_ontology_ref(),
            Entry::Done(o, _) => o,
        }
    }

    fn finish_parse(
        &mut self,
        evidence: Option<KindEvidence<A>>,
        imported: &KindEvidenceIndex<A>,
        closure: &HashSet<usize>,
        ic: &[&DeclarationMappedIndex<A, AA>],
        config: &ParserConfiguration<A, B>,
    ) -> Result<(), HornedError>
    where
        B: Clone,
    {
        match self {
            Entry::Rdf(p) => {
                let evidence = match evidence {
                    Some(evidence) => evidence,
                    None => p.prepare_parse(ic)?,
                };
                p.complete_parse(evidence, imported, closure, ic)
            }
            Entry::Done(o, Some(source)) if !ic.is_empty() => {
                let bytes = &mut source.text.as_bytes();
                let (mut read, _): (O, _) =
                    crate::io::omn::reader::read_with_imports(bytes, config.clone(), ic)?;
                read.insert(DocIRI(source.doc.clone()));
                *o = read;
                Ok(())
            }
            // Nothing is left to resolve.
            Entry::Done(..) => Ok(()),
        }
    }

    fn into_ontology_and_incomplete(self) -> (O, IncompleteParse<A>) {
        match self {
            Entry::Rdf(p) => p.as_ontology_and_incomplete(),
            Entry::Done(o, _) => (o, IncompleteParse::default()),
        }
    }
}

/// The kind evidence of one document, read ahead of the axioms of an RDF one.
struct Evidence<A: ForIRI> {
    // The document's number in `imported_evidence`.
    number: usize,
    // Taken when the document's axioms are read. None unless RDF.
    own: Option<KindEvidence<A>>,
}

pub struct ClosureOntologyParser<
    A: ForIRI,
    AA: ForIndex<A>,
    O: RDFOntology<A, AA>,
    B: AsRef<Build<A>> = Build<A>,
> {
    // A map between the resolvable IRI of an Ontology and its parse state
    entries: HashMap<IRI<A>, Entry<A, AA, O, B>>,
    // The keys of `entries` in the order they were parsed, so the
    // document the caller asked for comes first.
    order: Vec<IRI<A>>,
    // A map between the resolvable IRI of an Ontology and the
    // resolvable IRIs of any Ontology that it imports.
    import_map: HashMap<IRI<A>, Vec<IRI<A>>>,
    // A map between an Ontology's plain IRI and the key it is
    // actually stored under in `entries`/`import_map` (its version IRI),
    // for Ontologies that have both. An `owl:imports` statement may
    // legally reference either the plain IRI or the version IRI of
    // the Ontology it imports, so we need to be able to resolve
    // either back to the same entry.
    alias: HashMap<IRI<A>, IRI<A>>,
    // The key in `entries` of each document, by the IRI it was read from.
    // An import IRI that is neither the ontology IRI nor the version IRI
    // of its document is recorded in `alias`, as the OWL API does.
    documents: HashMap<IRI<A>, IRI<A>>,
    // Every IRI that a document has been asked for by or read from, so
    // that a document reachable by several import paths, or by a cycle,
    // is read once.
    visited: HashSet<IRI<A>>,
    // The evidence of the documents in `entries`, and the part of it
    // that their importers use. Both empty unless lax.
    evidence: HashMap<IRI<A>, Evidence<A>>,
    imported_evidence: KindEvidenceIndex<A>,
    config: RDFParserConfiguration<A, B>,
}

impl<A: ForIRI, AA: ForIndex<A>, O: RDFOntology<A, AA>, B: AsRef<Build<A>> + Clone>
    ClosureOntologyParser<A, AA, O, B>
{
    pub fn new(config: RDFParserConfiguration<A, B>) -> Self {
        ClosureOntologyParser {
            import_map: HashMap::new(),
            entries: HashMap::new(),
            order: Vec::new(),
            alias: HashMap::new(),
            documents: HashMap::new(),
            visited: HashSet::new(),
            evidence: HashMap::new(),
            imported_evidence: KindEvidenceIndex::default(),
            config,
        }
    }

    pub fn parse_path(&mut self, pb: &PathBuf) -> Result<Vec<IRI<A>>, HornedError> {
        let file_iri = path_to_file_iri(self.config.common.build.as_ref(), pb);
        let s = ::std::fs::read_to_string(pb)?;

        // We use the IRI that we try to parse, but we don't know that
        // this is the same as file says at this point.
        self.parse_content_from_iri(s, true, None, file_iri.clone(), &file_iri)
    }

    /// Parse content from some IRI.
    ///
    /// Content will be taken by using
    /// [resolve_iri], meaning that it
    /// will be loaded from a local resource if possible.
    ///
    /// # Arguments
    ///
    /// * `source_iri` -- the source IRI from which we should
    ///   parse. This may be the declared IRI of the ontology, or a
    ///   local document IRI. This IRI may not be used directly as the
    ///   source depending on the `relative_doc_iri`.
    /// * `relative_doc_iri` -- an IRI that `source_iri` should be
    ///   interpreted as relative to, if any.
    ///
    /// # Returns
    ///
    /// A `Vec` of the declared IRIs from the parsed Ontology and its
    /// import closure, or an error. An error from an imported document
    /// is a [`HornedError::InDocument`] naming it.
    ///
    /// Each document is read once, however many import paths reach it,
    /// and import cycles are legal. Documents are ordered depth first,
    /// by first encounter, with imports in document order (sorted, for
    /// the formats that hold them in a set).
    pub fn parse_iri(
        &mut self,
        source_iri: &IRI<A>,
        relative_doc_iri: Option<&IRI<A>>,
    ) -> Result<Vec<IRI<A>>, HornedError> {
        self.parse_iri_inner(source_iri, relative_doc_iri, true)
    }

    // `top_level` is true for the document the caller asked for, false
    // for anything reached through an import.
    fn parse_iri_inner(
        &mut self,
        source_iri: &IRI<A>,
        relative_doc_iri: Option<&IRI<A>>,
        top_level: bool,
    ) -> Result<Vec<IRI<A>>, HornedError> {
        // Imports form a set of documents and may be cyclic: an import
        // already in the closure, by any of its names, adds nothing.
        if !top_level && self.in_closure(source_iri) {
            return Ok(vec![]);
        }
        let (new_doc_iri, s) = resolve_iri(
            source_iri,
            relative_doc_iri,
            self.config.common.remote_body_limit,
            self.config.common.local_only,
            self.config.common.catalog.as_deref(),
        )
        .map_err(|e| {
            if top_level {
                e
            } else {
                in_document(e, source_iri.as_ref())
            }
        })?;
        // A document may be reached by a name other than the one it was
        // asked for, such as through a redirect or a catalog.
        let seen = self.visited.contains(&new_doc_iri);
        self.visited.insert(source_iri.clone());
        if !top_level && seen {
            if let Some(key) = self.documents.get(&new_doc_iri).cloned() {
                self.add_alias(source_iri, key);
            }
            return Ok(vec![]);
        }
        self.parse_content_from_iri(s, top_level, relative_doc_iri, new_doc_iri, source_iri)
    }

    /// Make `iri` another name for the document stored under `key`, unless
    /// it already names a document.
    fn add_alias(&mut self, iri: &IRI<A>, key: IRI<A>) {
        if *iri != key && !self.entries.contains_key(iri) {
            self.alias.entry(iri.clone()).or_insert(key);
        }
    }

    /// Whether `iri` names a document that has been, or is being, read:
    /// as the IRI it was requested by, the IRI it was read from, or the
    /// ontology IRI or version IRI that it declares.
    fn in_closure(&self, iri: &IRI<A>) -> bool {
        self.visited.contains(iri) || self.entries.contains_key(iri) || self.alias.contains_key(iri)
    }

    /// Parse content from some IRI
    ///
    /// This assumes that we already know the full content (that is we
    /// do not have to resolve the IRI to content). In addition to the
    /// content, we also need to supply the IRIs from which the
    /// ontology claims to be, and from where it actually was.
    ///
    /// # Arguments
    ///
    /// * `s` -- A string of the ontology to be parsed
    /// * `top_level` -- whether `s` is the document the caller asked
    ///   for, rather than one reached through an import.
    /// * `relative_doc_iri` -- The document IRI which was used to
    ///   determine the relative location of `s` if any.
    /// * `new_doc_iri` -- the IRI that `s` was actually read from
    /// * `requested` -- the IRI that `s` was asked for by
    ///
    /// # Returns
    ///
    /// A `Vec` of the declared IRIs from the parsed Ontology and its
    /// import closure, or an error.
    fn parse_content_from_iri(
        &mut self,
        s: String,
        top_level: bool,
        relative_doc_iri: Option<&IRI<A>>,
        new_doc_iri: IRI<A>,
        requested: &IRI<A>,
    ) -> Result<Vec<IRI<A>>, HornedError> {
        self.visited.insert(new_doc_iri.clone());
        let doc = new_doc_iri.clone();
        let parsed = (|| match self.resolve_format(&s, top_level) {
            InputFormat::Rdf(format) => {
                let mut config = self.config.clone();
                config.format = format;
                let mut p = parser_with_build(&mut s.as_bytes(), config)?;
                let imports = p.parse_imports()?;
                p.parse_declarations()?;
                Ok((Entry::Rdf(p), imports))
            }
            format => {
                let (o, imports) = self.read_complete(&s, format)?;
                let source = (format == InputFormat::OMN).then(|| Source {
                    text: s.clone(),
                    doc: doc.clone(),
                });
                Ok((Entry::Done(o, source), imports))
            }
        })();
        let (mut entry, imports) = parsed.map_err(|e: HornedError| {
            if top_level {
                e
            } else {
                in_document(e, doc.as_ref())
            }
        })?;

        // push the DocIRI onto the partially parsed ontology
        let o: &mut O = entry.mut_ontology_ref();
        o.insert(DocIRI(new_doc_iri.clone()));

        // Find the viri_or_iri
        let si: &SetIndex<A, AA> = o.as_ref();
        let id = si.the_ontology_id_or_default();

        // Use the declared ontology IRI (or version IRI) as the storage key;
        // fall back to the document IRI for anonymous ontologies so they are
        // still stored and can be returned by `as_ontology_vec_and_incomplete`.
        let storage_iri = id
            .clone()
            .viri_or_iri()
            .unwrap_or_else(|| new_doc_iri.clone());

        // Two documents may declare the same ontology; the first one
        // read is the one in the closure.
        if !top_level && self.entries.contains_key(&storage_iri) {
            self.add_alias(requested, storage_iri);
            return Ok(vec![]);
        }

        // Stuff the iri of this ontology, if we have one into a vec
        let mut res = match id.clone().viri_or_iri() {
            Some(resolved_iri) => vec![resolved_iri],
            _ => vec![],
        };

        // Add the ontology that we have parsed into import_map. An
        // `owl:imports` statement may reference either the plain IRI
        // or the version IRI of an Ontology, so if both are present
        // and differ, record the plain IRI as an alias of the
        // version IRI so that either can be used to find this entry.
        if let (Some(iri), Some(viri)) = (id.iri, id.viri)
            && iri != viri
        {
            self.alias.insert(iri, viri);
        }
        self.add_alias(requested, storage_iri.clone());
        self.documents
            .insert(new_doc_iri.clone(), storage_iri.clone());
        self.import_map.insert(storage_iri.clone(), imports.clone());
        if self.entries.insert(storage_iri.clone(), entry).is_none() {
            self.order.push(storage_iri);
        }

        // Now parse all of the imported ontologies as well
        for import in imports {
            let recursive_imports =
                self.parse_iri_inner(&import, relative_doc_iri.or(Some(&new_doc_iri)), false)?;
            res.extend(recursive_imports);
        }

        Ok(res)
    }

    /// The format to parse `content` as, which is never `Guess`.
    ///
    /// The document the caller asked for honours the configuration. An
    /// import is sniffed, since imports in one closure need not share a
    /// format.
    fn resolve_format(&self, content: &str, top_level: bool) -> InputFormat {
        if top_level {
            match self.config.common.input_format {
                Some(
                    format @ (InputFormat::OFN
                    | InputFormat::OWX
                    | InputFormat::OMN
                    | InputFormat::OBO),
                ) => return format,
                // A format set explicitly on the RDF configuration wins
                Some(InputFormat::Rdf(format)) => {
                    return InputFormat::Rdf(self.config.format.or(format));
                }
                Some(InputFormat::Guess) | None if self.config.format.is_some() => {
                    return InputFormat::Rdf(self.config.format);
                }
                Some(InputFormat::Guess) | None => {}
            }
        }

        self.sniff_format(content)
    }

    /// Detect the format of `content`; if that is inconclusive, assume
    /// the configured RDF format.
    fn sniff_format(&self, content: &str) -> InputFormat {
        // Enough to get past an XML declaration, comments and a DOCTYPE
        let head = &content.as_bytes()[..content.len().min(64 * 1024)];
        match detect_format(head) {
            Some((ResourceType::OWX, _)) => InputFormat::OWX,
            Some((ResourceType::OFN, _)) => InputFormat::OFN,
            Some((ResourceType::OMN, _)) => InputFormat::OMN,
            Some((ResourceType::OBO, _)) => InputFormat::OBO,
            Some((ResourceType::RDF, Some(format))) => InputFormat::Rdf(Some(format)),
            _ => InputFormat::Rdf(self.config.format),
        }
    }

    /// Read `content`, which is not RDF, straight into an `O`, along with
    /// the IRIs that it imports.
    fn read_complete(
        &self,
        content: &str,
        format: InputFormat,
    ) -> Result<(O, Vec<IRI<A>>), HornedError> {
        let config = self.config.common.clone();
        let bytes = &mut content.as_bytes();
        let (o, _prefixes): (O, _) = match format {
            InputFormat::OWX => crate::io::owx::reader::read(bytes, config)?,
            InputFormat::OFN => crate::io::ofn::reader::read(bytes, config)?,
            InputFormat::OMN => crate::io::omn::read(bytes, config)?,
            InputFormat::OBO => crate::io::obo::read(bytes, config)?,
            InputFormat::Guess | InputFormat::Rdf(_) => {
                unreachable!("read_complete is only for formats other than RDF")
            }
        };

        let si: &SetIndex<A, AA> = o.as_ref();
        let mut imports: Vec<IRI<A>> = si
            .iter()
            .filter_map(|c| {
                let c: &AnnotatedComponent<A> = std::borrow::Borrow::borrow(c);
                match &c.component {
                    Component::Import(Import(iri)) => Some(iri.clone()),
                    _ => None,
                }
            })
            .collect();
        // Sets iterate in no particular order
        imports.sort();

        Ok((o, imports))
    }

    /// The key in `entries` of the document that an import of `iri` names.
    fn storage_iri(&self, iri: &IRI<A>) -> Option<&IRI<A>> {
        self.entries
            .get_key_value(iri)
            .or_else(|| {
                self.alias
                    .get(iri)
                    .and_then(|canonical| self.entries.get_key_value(canonical))
            })
            .map(|(key, _)| key)
    }

    /// The keys in `entries` of the imports closure of the document
    /// stored under `iri`, nearest first. The document itself is not
    /// included, even if it is imported by a cycle.
    fn imports_closure(&self, iri: &IRI<A>) -> Result<Vec<IRI<A>>, HornedError> {
        let mut seen = HashSet::from([iri]);
        let mut closure = vec![iri];
        let mut next = 0;
        while let Some(&doc) = closure.get(next) {
            next += 1;
            for import in self.import_map.get(doc).into_iter().flatten() {
                let key = self
                    .storage_iri(import)
                    .ok_or_else(|| HornedError::ImportError(import.to_string()))?;
                if seen.insert(key) {
                    closure.push(key);
                }
            }
        }

        Ok(closure.into_iter().skip(1).cloned().collect())
    }

    /// Run `f` on the entry stored under `iri` and on the declaration
    /// indexes of `imports`, or return None if there is no such entry.
    fn with_imports<T>(
        &mut self,
        iri: &IRI<A>,
        imports: &[IRI<A>],
        f: impl FnOnce(
            &mut Entry<A, AA, O, B>,
            &[&DeclarationMappedIndex<A, AA>],
        ) -> Result<T, HornedError>,
    ) -> Result<Option<T>, HornedError> {
        // Taken out of the map so that it can be modified while the
        // others are borrowed.
        let Some(mut entry) = self.entries.remove(iri) else {
            return Ok(None);
        };
        let declarations: Vec<_> = imports
            .iter()
            .map(|i| self.entries[i].declaration_index())
            .collect();
        let result = f(&mut entry, &declarations);
        self.entries.insert(iri.clone(), entry);

        result
            .map(Some)
            .map_err(|err| in_document(err, iri.as_ref()))
    }

    /// Record the kind evidence of the document stored under `iri`, if it
    /// has not been recorded already.
    fn read_evidence(&mut self, iri: &IRI<A>) -> Result<(), HornedError> {
        if self.evidence.contains_key(iri) || !self.entries.contains_key(iri) {
            return Ok(());
        }
        let imports = self.imports_closure(iri)?;
        let evidence = self.with_imports(iri, &imports, |entry, declarations| match entry {
            Entry::Rdf(p) => {
                let own = p.prepare_parse(declarations)?;
                let importers = p.evidence_for_importers(&own);
                Ok((Some(own), importers))
            }
            // The syntax names the kind of each property it uses.
            Entry::Done(o, _) => {
                let si: &SetIndex<A, AA> = o.as_ref();
                let components = si.iter().map(|c| {
                    let c: &AnnotatedComponent<A> = std::borrow::Borrow::borrow(c);
                    &c.component
                });
                Ok((None, KindEvidence::from_components(components)))
            }
        })?;
        if let Some((own, importers)) = evidence {
            let number = self.evidence.len();
            self.imported_evidence.insert(number, importers);
            self.evidence.insert(iri.clone(), Evidence { number, own });
        }

        Ok(())
    }

    // Finish the parse for the Ontology with the declared IRI.
    //
    // In lax mode, the kinds of undeclared properties are inferred from
    // the documents of its imports closure as well as from itself.
    //
    // Returns a Result with HornedError in case of failure to parse,
    // or a boolean indicating whether the `IRI` is in the import closure.
    pub fn finish_parse(&mut self, iri: &IRI<A>) -> Result<bool, HornedError> {
        let imports = self.imports_closure(iri)?;

        // The evidence of every document in the closure is read before
        // the axioms of this one.
        if self.config.common.lax {
            for doc in imports.iter().chain([iri]) {
                self.read_evidence(doc)?;
            }
        }
        let own = self.evidence.get_mut(iri).and_then(|e| e.own.take());
        let closure: HashSet<usize> = imports
            .iter()
            .filter_map(|i| self.evidence.get(i))
            .map(|e| e.number)
            .collect();
        // Also out of the struct while `entries` is modified.
        let imported = std::mem::take(&mut self.imported_evidence);
        let config = self.config.common.clone();
        let result = self.with_imports(iri, &imports, |entry, declarations| {
            entry.finish_parse(own, &imported, &closure, declarations, &config)
        });
        self.imported_evidence = imported;

        Ok(result?.is_some())
    }

    // Return ontology in potentially incompletely parsed state
    pub fn as_ontology_vec(self) -> Vec<O> {
        self.as_ontology_vec_and_incomplete()
            .into_iter()
            .map(|(o, _)| o)
            .collect()
    }

    // Return ontology in potentially incompletely parsed state, the
    // document that was asked for first
    pub fn as_ontology_vec_and_incomplete(mut self) -> Vec<(O, IncompleteParse<A>)> {
        self.order
            .iter()
            .filter_map(|iri| self.entries.remove(iri))
            .map(|e| e.into_ontology_and_incomplete())
            .collect()
    }
}

// Returns the an Ontology and an IncompleteParse report found at a
// given IRI or an Error
#[allow(clippy::type_complexity)]
pub fn read<A: ForIRI, AA: ForIndex<A>, O: RDFOntology<A, AA>, B: AsRef<Build<A>> + Clone>(
    iri: &IRI<A>,
    config: RDFParserConfiguration<A, B>,
) -> Result<(O, IncompleteParse<A>), HornedError> {
    // Do parse, then full parse of first, drop the rest
    let mut c = ClosureOntologyParser::new(config);
    c.parse_iri(iri, None)?;

    let keys: Vec<_> = c.entries.keys().cloned().collect();
    for i in keys {
        c.finish_parse(&i)?;
    }

    let res = c.as_ontology_vec_and_incomplete();
    res.into_iter().next().ok_or_else(|| {
        HornedError::ValidityError(
            "RDF document contains no named owl:Ontology".to_string(),
            crate::error::Location::Unknown,
        )
    })
}

// Returns the import closure of an Ontology and IncompleteParse
// report found at a given IRI or an error. The Ontology at the given
// IRI is first.
#[allow(clippy::type_complexity)]
pub fn read_to_closure<
    A: ForIRI,
    AA: ForIndex<A>,
    O: RDFOntology<A, AA>,
    B: AsRef<Build<A>> + Clone,
>(
    iri: &IRI<A>,
    config: RDFParserConfiguration<A, B>,
) -> Result<Vec<(O, IncompleteParse<A>)>, HornedError> {
    // Do parse, then full parse, then result the results
    let mut c = ClosureOntologyParser::new(config);
    c.parse_iri(iri, None)?;
    let keys: Vec<_> = c.entries.keys().cloned().collect();
    for i in keys {
        c.finish_parse(&i)?;
    }

    Ok(c.as_ontology_vec_and_incomplete())
}

#[cfg(test)]
mod test {
    use crate::io::closure_reader::*;
    use crate::io::rdf::reader::ConcreteRcRDFOntology;
    use crate::ontology::set::SetOntology;
    use std::path::Path;

    #[test]
    fn test_read_single() {
        let path = Path::new("src/ont/owl-rdf/withimport/import-property.owl");
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, path);

        let (_, ic): (ConcreteRcRDFOntology, _) =
            read(&iri, ParserConfiguration::new(&b).into()).unwrap();
        assert!(ic.is_complete());
    }

    // import-property.owl should parse completely with full parse so
    // is a good test.
    #[test]
    fn test_read_to_closure() {
        let path = Path::new("src/ont/owl-rdf/withimport/import-property.owl");
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, path);

        let v: Vec<(ConcreteRcRDFOntology, _)> =
            read_to_closure(&iri, ParserConfiguration::new(&b).into()).unwrap();
        let v: Vec<SetOntology<_>> = v
            .into_iter()
            .map(|(rdfo, ic)| {
                assert!(ic.is_complete());
                rdfo.into()
            })
            .collect();

        assert_eq!(v.len(), 2);
    }

    // `withcatalog/` reuses the exact same bubo/OWL-API-generated content
    // as `withimport/import-property.owl` + `other-property.owl` (bubo is
    // just a Clojure front end to the OWL API -- these files are real OWL
    // API output, not hand-written), but with the imported file moved into
    // an `imports/` subdirectory. `localize_iri`'s heuristic never looks
    // in subdirectories, so this setup is a genuine, real-shape case
    // (an import IRI whose physical file has moved relative to where a
    // naive same-directory guess would look) -- not a synthetic one.
    //
    // `withcatalog/catalog-v001.xml` is itself real OWL API output too,
    // not hand-typed: generated by calling the actual
    // `OWLZipSaver.catalogIndex()` method (the same code Protege's own
    // catalog files are generated by, or something sharing its template
    // -- the `<group id="Folder Repository, ...">` wrapper matches real
    // Protege-generated catalogs found on disk in ~/src/knowledge/
    // ontology-clj byte for byte) via Java interop from a bubo script --
    // see `src/ont/bubo/withcatalog/generate-catalog.clj`. Only the
    // entry's *path* (`imports/other-property.owl`) is supplied by that
    // script, via `OWLZipSaver`'s own `setEntryPath` customisation hook
    // (its default just returns the ontology IRI verbatim, confirmed by
    // reading `OWLZipSaver.java` -- not meant for filesystem redirects
    // out of the box); the XML structure/escaping is 100% real
    // `catalogIndex()` output.
    #[test]
    fn test_read_to_closure_relocated_import_fails_without_catalog() {
        let path = Path::new("src/ont/owl-rdf/withcatalog/import-property.owl");
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, path);

        // local_only means no network fallback can silently paper over
        // the heuristic's failure to find the relocated file.
        let config = RDFParserConfiguration {
            common: ParserConfiguration {
                local_only: true,
                ..ParserConfiguration::new(&b)
            },
            format: None,
        };
        let result: Result<Vec<(ConcreteRcRDFOntology, _)>, _> = read_to_closure(&iri, config);
        assert!(
            result.is_err(),
            "expected resolution to fail without a catalog, since the import was moved out of \
             reach of the same-directory heuristic"
        );
    }

    #[test]
    fn test_read_to_closure_relocated_import_succeeds_with_catalog() {
        let path = Path::new("src/ont/owl-rdf/withcatalog/import-property.owl");
        let catalog_path = Path::new("src/ont/owl-rdf/withcatalog/catalog-v001.xml");
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, path);

        let catalog = horned_catalog::Catalog::from_path(catalog_path).unwrap();
        let config = RDFParserConfiguration {
            common: ParserConfiguration {
                local_only: true,
                catalog: Some(std::rc::Rc::new(catalog)),
                ..ParserConfiguration::new(&b)
            },
            format: None,
        };

        let v: Vec<(ConcreteRcRDFOntology, _)> = read_to_closure(&iri, config).unwrap();
        let v: Vec<SetOntology<_>> = v
            .into_iter()
            .map(|(rdfo, ic)| {
                assert!(ic.is_complete());
                rdfo.into()
            })
            .collect();

        // Same shape as the un-relocated withimport/ case: the importing
        // ontology plus the one it imports.
        assert_eq!(v.len(), 2);
    }

    #[test]
    fn test_read_to_closure_with_viri() {
        let path = Path::new("src/ont/owl-rdf/withimport/import-property-by-viri.owl");
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, path);

        let v: Vec<(ConcreteRcRDFOntology, _)> =
            read_to_closure(&iri, ParserConfiguration::new(&b).into()).unwrap();
        let v: Vec<SetOntology<_>> = v
            .into_iter()
            .map(|(rdfo, ic)| {
                assert!(ic.is_complete());
                rdfo.into()
            })
            .collect();

        assert_eq!(v.len(), 2);
    }

    // The importing document of each `src/ont/closure/` directory has an
    // axiom over a property declared only in the imported document, so a
    // complete parse of an RDF importer shows that the declarations of a
    // non-RDF import reached it.
    fn read_mixed_closure(importer: &str) -> Vec<SetOntology<crate::model::RcStr>> {
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, Path::new(importer));

        let v: Vec<(ConcreteRcRDFOntology, _)> =
            read_to_closure(&iri, ParserConfiguration::new(&b).into()).unwrap();
        v.into_iter()
            .map(|(rdfo, ic)| {
                assert!(ic.is_complete());
                rdfo.into()
            })
            .collect()
    }

    fn assert_importer_and_imported(v: Vec<SetOntology<crate::model::RcStr>>) {
        assert_eq!(v.len(), 2);

        let has_subclass = |o: &SetOntology<crate::model::RcStr>| {
            o.iter()
                .any(|ac| matches!(ac.component, crate::model::Component::SubClassOf(_)))
        };
        assert_eq!(v.iter().filter(|o| has_subclass(o)).count(), 1);
    }

    // Only the importer has a SubClassOf. Each read builds a fresh hash
    // map with its own ordering, so repeating makes a wrong choice of
    // document very unlikely to pass.
    #[test]
    fn test_read_returns_top_level_document() {
        let b = Build::new_rc();
        let iri = path_to_file_iri(
            &b,
            Path::new("src/ont/closure/rdf-imports-ttl/import-property.owl"),
        );

        for _ in 0..50 {
            let (o, _): (ConcreteRcRDFOntology, _) =
                read(&iri, ParserConfiguration::new(&b).into()).unwrap();
            let o: SetOntology<crate::model::RcStr> = o.into();
            assert!(
                o.iter()
                    .any(|ac| matches!(ac.component, crate::model::Component::SubClassOf(_)))
            );
        }
    }

    #[test]
    fn test_read_to_closure_puts_top_level_first() {
        let b = Build::new_rc();
        let iri = path_to_file_iri(
            &b,
            Path::new("src/ont/closure/rdf-imports-ttl/import-property.owl"),
        );

        for _ in 0..50 {
            let v: Vec<(ConcreteRcRDFOntology, _)> =
                read_to_closure(&iri, ParserConfiguration::new(&b).into()).unwrap();
            let o: SetOntology<crate::model::RcStr> = v.into_iter().next().unwrap().0.into();
            assert!(
                o.iter()
                    .any(|ac| matches!(ac.component, crate::model::Component::SubClassOf(_)))
            );
        }
    }

    #[test]
    fn test_rdf_imports_turtle() {
        assert_importer_and_imported(read_mixed_closure(
            "src/ont/closure/rdf-imports-ttl/import-property.owl",
        ));
    }

    #[test]
    fn test_rdf_imports_owx() {
        assert_importer_and_imported(read_mixed_closure(
            "src/ont/closure/rdf-imports-owx/import-property.owl",
        ));
    }

    #[test]
    fn test_owx_imports_rdf() {
        assert_importer_and_imported(read_mixed_closure(
            "src/ont/closure/owx-imports-rdf/import-property.owx",
        ));
    }

    #[test]
    fn test_obo_imports_rdf() {
        assert_importer_and_imported(read_mixed_closure(
            "src/ont/closure/obo-imports-rdf/import-property.obo",
        ));
    }

    #[test]
    fn test_ofn_imports_turtle() {
        assert_importer_and_imported(read_mixed_closure(
            "src/ont/closure/ofn-imports-ttl/import-property.ofn",
        ));
    }

    // The error from reading a document that imports `import`.
    fn import_error(dir: &Path, import: &str) -> HornedError {
        let a = dir.join("a.ofn");
        let text = format!("Ontology(<http://example.org/a>\nImport(<{import}>)\n)\n");
        std::fs::write(&a, text).unwrap();
        let b = Build::new_rc();
        let result: Result<Vec<(ConcreteRcRDFOntology, _)>, _> = read_to_closure(
            &path_to_file_iri(&b, &a),
            ParserConfiguration::new(&b).into(),
        );
        result.expect_err("the closure should fail")
    }

    #[test]
    fn test_missing_import_is_in_document() {
        let dir = tempfile::tempdir().unwrap();
        let b = Build::new_rc();
        let missing = path_to_file_iri(&b, &dir.path().join("missing.ofn")).to_string();

        let e = import_error(dir.path(), &missing);
        let HornedError::InDocument { document, source } = &e else {
            panic!("unexpected error {e}")
        };
        assert_eq!(document, &missing);
        assert!(matches!(**source, HornedError::IOError(ref e)
            if e.kind() == std::io::ErrorKind::NotFound));

        // The chain is this error, the one in the document, then its cause
        let inner = std::error::Error::source(&e).unwrap();
        assert_eq!(inner.to_string(), source.to_string());
        assert!(inner.source().unwrap().is::<std::io::Error>());
    }

    #[test]
    fn test_unparsable_import_is_in_document() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("b.ofn");
        std::fs::write(&path, "Ontology(<http://example.org/b> garbage").unwrap();
        let b = Build::new_rc();
        let import = path_to_file_iri(&b, &path).to_string();

        let e = import_error(dir.path(), &import);
        let HornedError::InDocument { document, source } = &e else {
            panic!("unexpected error {e}")
        };
        assert_eq!(document, &import);
        assert!(matches!(**source, HornedError::ParserError(..)));
        assert_eq!(e.to_string(), format!("in document {import}: {source}"));
    }

    // A format set on the configuration applies to the document asked
    // for, not to what it imports.
    #[test]
    fn test_configured_format_does_not_apply_to_imports() {
        let path = Path::new("src/ont/closure/rdf-imports-ttl/import-property.owl");
        let b = Build::new_rc();
        let iri = path_to_file_iri(&b, path);

        let config = RDFParserConfiguration {
            common: ParserConfiguration::new(&b),
            format: Some(oxrdfio::RdfFormat::RdfXml),
        };
        let v: Vec<(ConcreteRcRDFOntology, _)> = read_to_closure(&iri, config).unwrap();
        assert_eq!(v.len(), 2);
    }

    // #[test]
    // fn test_import_with_version() {
    //     let path = Path::new("src/ont/owl-rdf/manual/annodc.owl");
    //     let b = Build::new_rc();
    //     let iri = path_to_file_iri(&b, path);

    //     let (_, ic): (ConcreteRcRDFOntology, _) = read(&iri, Default::default()).unwrap();
    //     assert!(ic.is_complete());
    // }
}
