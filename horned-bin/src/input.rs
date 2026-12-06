//! Ontology documents named on the command line, by file path or IRI.

use crate::{parse_path_imports, path_type};

use horned_owl::{
    error::HornedError,
    io::{ParserConfiguration, ParserOutput, detect_format},
    model::{
        AnnotatedComponent, Build, Component, DocIRI, ForIRI, MutableOntology,
        RcAnnotatedComponent, RcStr,
    },
    resolve::{path_to_file_iri, strict_resolve_iri},
};

use std::path::{Path, PathBuf};

/// Where an input argument says its document is.
#[derive(Debug, PartialEq)]
pub enum Location<'a> {
    /// A local file, given as a path or a `file://` IRI. A `file://`
    /// IRI is not percent-decoded.
    File(PathBuf),
    /// An `http` or `https` IRI.
    Remote(&'a str),
}

/// Classify `input`. Anything without an `http://`, `https://` or
/// `file://` prefix is a file path.
pub fn locate(input: &str) -> Location<'_> {
    let strip = |prefix: &str| {
        input
            .get(..prefix.len())
            .filter(|p| p.eq_ignore_ascii_case(prefix))
            .map(|_| &input[prefix.len()..])
    };

    if strip("http://").is_some() || strip("https://").is_some() {
        Location::Remote(input)
    } else {
        Location::File(PathBuf::from(strip("file://").unwrap_or(input)))
    }
}

/// An input document, available as a local file for as long as this value
/// lives.
pub struct Input {
    path: PathBuf,
    /// The IRI a remote document was fetched from, and the temporary
    /// directory holding the copy of it.
    remote: Option<(String, tempfile::TempDir)>,
}

/// Open the document that `input` names, fetching it if it is remote.
///
/// The fetch observes `config.remote_body_limit` and `config.local_only`.
/// The copy is alone in its directory, so the document's imports are
/// resolved by IRI, never against files in the working directory.
pub fn open<A: ForIRI, B: AsRef<Build<A>>>(
    input: &str,
    config: &ParserConfiguration<A, B>,
) -> Result<Input, HornedError> {
    let url = match locate(input) {
        Location::File(path) => return Ok(Input { path, remote: None }),
        Location::Remote(url) => url,
    };

    let content = strict_resolve_iri(
        &config.build.as_ref().iri(url),
        config.remote_body_limit,
        config.local_only,
    )?;

    // As for imports, content is trusted over the name: the copy takes the
    // IRI's extension only where the content does not identify itself.
    let head = &content.as_bytes()[..content.len().min(64 * 1024)];
    let extension = if detect_format(head).is_some() {
        None
    } else {
        oxiri::Iri::parse(url).ok().and_then(|iri| {
            let extension = Path::new(iri.path()).extension()?.to_str()?;
            Some(extension.to_string())
        })
    };

    // No dots in the directory name: import resolution splits on them.
    let dir = tempfile::Builder::new().prefix("horned-input-").tempdir()?;
    let mut path = dir.path().join("horned-input-document");
    if let Some(extension) = extension {
        path.set_extension(extension);
    }
    std::fs::write(&path, content)?;

    Ok(Input {
        path,
        remote: Some((url.to_string(), dir)),
    })
}

impl Input {
    /// The local file holding the document.
    pub fn path(&self) -> &Path {
        &self.path
    }

    /// The `catalog-v001.xml` beside a local document, if there is one.
    /// A fetched document has none.
    pub fn discover_catalog(&self) -> Option<PathBuf> {
        if self.remote.is_some() || self.path.extension().is_some_and(|e| e == "oml") {
            return None;
        }
        let dir = self.path.parent().filter(|d| !d.as_os_str().is_empty());
        let catalog = dir.unwrap_or(Path::new(".")).join("catalog-v001.xml");
        catalog.is_file().then_some(catalog)
    }

    /// Parse the document as [`parse_path_imports`] does.
    pub fn parse<B: AsRef<Build<RcStr>> + Clone>(
        &self,
        config: ParserConfiguration<RcStr, B>,
        imports: bool,
    ) -> Result<ParserOutput<RcStr, RcAnnotatedComponent>, HornedError> {
        let Some((url, _)) = &self.remote else {
            return parse_path_imports(&self.path, config, imports);
        };

        if path_type(&self.path, &config).is_none() {
            return Err(HornedError::CommandError(format!(
                "Cannot parse a document of this format: {url}"
            )));
        }

        let build = config.build.clone();
        let mut output = parse_path_imports(&self.path, config, imports)?;

        // The RDF reader records where it read from: report the IRI, not
        // the temporary copy.
        if let ParserOutput::RDFParser(ontology, _) = &mut output {
            let build = build.as_ref();
            let copy = DocIRI(path_to_file_iri(build, &self.path));
            if ontology
                .take(&AnnotatedComponent::from(Component::DocIRI(copy)))
                .is_some()
            {
                ontology.insert(DocIRI(build.iri(url.as_str())));
            }
        }

        Ok(output)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn locate_classifies_inputs() {
        for url in ["http://example.com/a.owl", "https://example.com/a", "HTTP://example.com"] {
            assert_eq!(locate(url), Location::Remote(url));
        }

        assert_eq!(
            locate("file:///tmp/a.owl"),
            Location::File("/tmp/a.owl".into())
        );

        for path in ["a.owl", "/tmp/a.owl", "C:\\a.owl", "urn:a.owl", "é"] {
            assert_eq!(locate(path), Location::File(path.into()));
        }
    }
}
