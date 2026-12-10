use curie::{Curie, ExpansionError, PrefixMapping};
use quick_xml::escape::unescape;
use quick_xml::name::ResolveResult;
use quick_xml::name::ResolveResult::Bound;

use crate::error::*;
use crate::io::{ParserConfiguration, StreamComponent};
use crate::model::*;
use crate::vocab::Facet;
use crate::vocab::Namespace::*;
use crate::vocab::OWL;
use crate::vocab::OWL2Datatype;

use std::borrow::Cow;
use std::collections::HashMap;
use std::io::BufRead;

use quick_xml::NsReader;
use quick_xml::events::BytesEnd;
use quick_xml::events::BytesStart;
use quick_xml::events::Event;

struct Read<A: ForIRI, R, B: AsRef<Build<A>>>
where
    R: BufRead,
{
    build: B,
    lax: bool,
    mapping: PrefixMapping,
    reader: NsReader<R>,
    /// The root `xml:base`, which relative IRIs are appended to.
    xml_base: Option<String>,
    /// The `ontologyIRI` as written, used where there is no `xml:base`.
    base_iri: Option<String>,
    /// General entities declared in the internal DTD subset.
    entities: HashMap<String, String>,
    /// Event buffers for the nested element readers, reused so that no
    /// element allocates one of its own.
    bufs: Vec<Vec<u8>>,
    /// Scratch space for the text of `<IRI>` elements.
    text: String,
    _marker: std::marker::PhantomData<A>,
}

/// Streams an OWX document as `StreamComponent`s, one top-level `<Ontology>`
/// child element at a time -- the streaming counterpart to [`read`]. Built
/// directly on [`Read`]'s existing per-event parsing, just yielding at each
/// point [`read`] used to call `ont.insert(...)`/loop again.
pub struct Reader<A: ForIRI, R: BufRead, B: AsRef<Build<A>>> {
    r: Read<A, R, B>,
    buf: Vec<u8>,
    done: bool,
}

impl<A: ForIRI, R: BufRead, B: AsRef<Build<A>>> Reader<A, R, B> {
    /// A `Reader` over `bufread`. Does no I/O itself -- parsing starts on
    /// the first call to `next()`.
    pub fn new(bufread: R, config: ParserConfiguration<A, B>) -> Self {
        let mut reader = NsReader::from_reader(bufread);
        // `<X/>` is the same OWL/XML as `<X></X>`. Expanding it lets the
        // element loops that read to the matching End tag (`Literal`, `IRI`)
        // see one.
        reader.config_mut().expand_empty_elements = true;
        Reader {
            r: Read {
                reader,
                build: config.build,
                lax: config.lax,
                mapping: PrefixMapping::default(),
                xml_base: None,
                base_iri: None,
                entities: predefined_entities(),
                bufs: Vec::new(),
                text: String::new(),
                _marker: std::marker::PhantomData,
            },
            buf: Vec::new(),
            done: false,
        }
    }

    /// A discoverable alias for [`Reader::new`], matching
    /// `OntologyParser::from_bufread`'s naming convention. Infallible,
    /// unlike RDF's version: `OntologyParser::from_bufread` does I/O
    /// eagerly (collecting every triple before returning `Self`), which
    /// can fail, whereas `Reader::new` does no I/O at all until the
    /// caller starts pulling from the iterator, so there's nothing here
    /// that could fail up front.
    ///
    /// Takes `bufread` by value rather than `&mut R` (unlike RDF's
    /// `from_bufread`): `OntologyParser::from_bufread` fully drains its
    /// `&mut R` before returning `Self`, so it never needs to keep the
    /// reader alive past the call and can hand it back to the caller
    /// afterwards. `Reader` is different -- it keeps reading
    /// incrementally for as long as the caller pulls from it, so it
    /// must own its reader outright, exactly like `new`. A caller who
    /// still wants `&mut`-borrow semantics (to keep using their own
    /// reader afterwards) already gets them for free: `R` is generic
    /// over anything implementing `BufRead`, and `&mut R2` implements
    /// `BufRead` whenever `R2` does, so `Reader::from_bufread(&mut
    /// my_reader, config)` works today without this taking `&mut R`
    /// explicitly.
    pub fn from_bufread(bufread: R, config: ParserConfiguration<A, B>) -> Self {
        Reader::new(bufread, config)
    }

    /// One pull's worth of work: read events until there's a `StreamComponent`
    /// to yield, the `</Ontology>` close tag is reached (`Ok(None)`), or an
    /// error occurs.
    fn next_component(
        &mut self,
    ) -> Result<Option<StreamComponent<AnnotatedComponent<A>>>, HornedError> {
        loop {
            match self.r.reader.read_resolved_event_into(&mut self.buf)? {
                (ref ns, Event::Start(ref e)) | (ref ns, Event::Empty(ref e)) if is_owl(ns) => {
                    match e.local_name().as_ref() {
                        b"Ontology" => {
                            self.r.xml_base =
                                get_attr_value_str(&self.r, e, b"xml:base")?.map(Cow::into_owned);
                            let s = get_attr_value_str(&self.r, e, b"ontologyIRI")?;
                            if let Some(s) = s {
                                self.r.mapping.set_default(&s);
                                self.r.base_iri = Some(s.into_owned());
                            }
                            let iri = get_iri_value_for(&mut self.r, e, b"ontologyIRI")?;
                            let viri = get_iri_value_for(&mut self.r, e, b"versionIRI")?;
                            // An anonymous ontology has no OntologyID.
                            if iri.is_some() || viri.is_some() {
                                return Ok(Some(StreamComponent::Component(
                                    AnnotatedComponent::new(
                                        OntologyID { iri, viri },
                                        Default::default(),
                                    ),
                                )));
                            }
                        }
                        b"Prefix" => {
                            let iri = get_attr_value_str(&self.r, e, b"IRI")?;
                            let prefix = get_attr_value_str(&self.r, e, b"name")?;
                            match (prefix, iri) {
                                (Some(p), Some(i)) => {
                                    let _ = self.r.mapping.add_prefix(&p, &i);
                                    if p.is_empty() {
                                        self.r.mapping.set_default(&i);
                                    }
                                    return Ok(Some(StreamComponent::Prefix(
                                        p.into_owned(),
                                        i.into_owned(),
                                    )));
                                }
                                (None, _) => {
                                    return Err(error_missing_attribute("IRI", &mut self.r));
                                }
                                (Some(_), None) => {
                                    return Err(error_missing_attribute("name", &mut self.r));
                                }
                            }
                        }
                        b"Import" => {
                            let iri = IRI::from_xml(&mut self.r, b"Import")?;
                            return Ok(Some(StreamComponent::Component(AnnotatedComponent::new(
                                Import(iri),
                                Default::default(),
                            ))));
                        }
                        _ => {
                            let aa = AnnotatedComponent::from_start(&mut self.r, e)?;
                            return Ok(Some(StreamComponent::Component(aa)));
                        }
                    }
                }
                (ref ns, Event::End(ref e)) if is_owl_name(ns, e, b"Ontology") => {
                    return Ok(None);
                }
                (_, Event::DocType(ref d)) => {
                    let text = self.r.reader.decoder().decode(d)?;
                    self.r.entities.extend(parse_entity_declarations(&text));
                }
                (_, Event::Eof) => {
                    return Err(error_eof(&self.r));
                }
                (_, Event::Text(ref t)) if !is_blank(t) && !self.r.lax => {
                    return Err(error_unexpected_text(&mut self.r));
                }
                (_, Event::CData(ref t)) if !is_blank(t) && !self.r.lax => {
                    return Err(error_unexpected_text(&mut self.r));
                }
                _ => {}
            }
        }
    }
}

impl<A: ForIRI, R: BufRead, B: AsRef<Build<A>>> Iterator for Reader<A, R, B> {
    type Item = crate::io::Result<StreamComponent<AnnotatedComponent<A>>>;

    fn next(&mut self) -> Option<Self::Item> {
        if self.done {
            return None;
        }
        match self.next_component() {
            Ok(Some(item)) => Some(Ok(item)),
            Ok(None) => {
                self.done = true;
                None
            }
            Err(e) => {
                self.done = true;
                Some(Err(e))
            }
        }
    }
}

impl<A: ForIRI, B: AsRef<Build<A>>> Reader<A, std::io::Cursor<String>, B> {
    /// Construct a `Reader` from a document IRI's resolved content,
    /// matching `OntologyParser::from_doc_iri`'s naming convention. A
    /// one-liner over the shared `resolve_doc_iri` helper
    /// (`src/io/mod.rs`) -- unlike RDF's `from_doc_iri`, which still
    /// inlines `strict_resolve_iri` + `Cursor::new` directly (it
    /// predates the shared helper), this is the helper's first real
    /// caller. Fixed to `R = Cursor<String>` rather than living in the
    /// generic `impl<R: BufRead>` block above: the resolved content is
    /// owned right here, so `R` can't stay generic the way it does for
    /// `new`/`from_bufread`.
    pub fn from_doc_iri(
        iri: &IRI<A>,
        config: ParserConfiguration<A, B>,
    ) -> Result<Self, HornedError> {
        let cursor = crate::io::resolve_doc_iri(iri, &config)?;
        Ok(Reader::from_bufread(cursor, config))
    }
}

/// Stream `bufread` as `StreamComponent`s.
pub fn read_to_stream<A: ForIRI, B: AsRef<Build<A>>, R: BufRead>(
    bufread: R,
    config: ParserConfiguration<A, B>,
) -> Reader<A, R, B> {
    Reader::new(bufread, config)
}

/// Read the whole of `bufread` into an `O`. Drains a [`Reader`] internally,
/// so this is `read_to_stream` plus collecting every yielded item -- use
/// `read_to_stream` directly for a large document where materializing the
/// whole thing isn't necessary.
pub fn read<A: ForIRI, B: AsRef<Build<A>>, O: MutableOntology<A> + Default, R: BufRead>(
    bufread: &mut R,
    config: ParserConfiguration<A, B>,
) -> Result<(O, PrefixMapping), HornedError> {
    let mut reader = Reader::new(bufread, config);
    let mut ont: O = Default::default();

    for item in reader.by_ref() {
        match item? {
            StreamComponent::Component(aa) => {
                ont.insert(aa);
            }
            // Already applied to `reader.r.mapping` as it was read.
            StreamComponent::Prefix(..) => {}
        }
    }

    Ok((ont, reader.r.mapping))
}

/// Run `f` with an empty event buffer from `r`'s pool, returning the buffer
/// to the pool afterwards. Events read into the buffer must not outlive `f`.
fn with_buf<A, R, B, T>(
    r: &mut Read<A, R, B>,
    f: impl FnOnce(&mut Read<A, R, B>, &mut Vec<u8>) -> T,
) -> T
where
    A: ForIRI,
    R: BufRead,
    B: AsRef<Build<A>>,
{
    let mut buf = r.bufs.pop().unwrap_or_default();
    let out = f(r, &mut buf);
    buf.clear();
    r.bufs.push(buf);
    out
}

fn predefined_entities() -> HashMap<String, String> {
    [("lt", "<"), ("gt", ">"), ("amp", "&"), ("apos", "'"), ("quot", "\"")]
        .into_iter()
        .map(|(k, v)| (k.to_string(), v.to_string()))
        .collect()
}

/// Unescape XML references, resolving entities declared in the DTD as well
/// as the predefined ones.
fn unescape_entities<'a>(
    raw: &'a str,
    entities: &HashMap<String, String>,
) -> Result<Cow<'a, str>, quick_xml::escape::EscapeError> {
    quick_xml::escape::unescape_with(raw, |name| entities.get(name).map(String::as_str))
}

/// Append decoded character data to `out`.
fn push_decoded<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &Read<A, R, B>,
    raw: &[u8],
    out: &mut String,
) -> Result<(), HornedError> {
    out.push_str(&r.reader.decoder().decode(raw)?);
    Ok(())
}

/// Append the replacement text of a character or general entity reference
/// to `out`, resolving DTD-declared entities as well as predefined ones.
fn push_general_ref<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &Read<A, R, B>,
    g: &quick_xml::events::BytesRef<'_>,
    out: &mut String,
) -> Result<(), HornedError> {
    let pos = r.reader.buffer_position();
    if g.is_char_ref() {
        match g.resolve_char_ref() {
            Ok(Some(c)) => out.push(c),
            _ => return Err(invalid_at!(pos, "Invalid character reference")),
        }
    } else {
        let name = r.reader.decoder().decode(g)?;
        match r.entities.get(name.as_ref()) {
            Some(v) => out.push_str(v),
            None => return Err(invalid_at!(pos, "Unknown entity")),
        }
    }
    Ok(())
}

/// The internal general entities declared in a DOCTYPE, with character
/// references in their replacement text already resolved. Parameter and
/// external entities are ignored.
fn parse_entity_declarations(doctype: &str) -> Vec<(String, String)> {
    let mut found = Vec::new();
    let mut rest = doctype;
    while let Some(i) = rest.find("<!ENTITY") {
        rest = &rest[i + "<!ENTITY".len()..];
        let decl = rest.trim_start();
        let name_end = decl.find(char::is_whitespace).unwrap_or(decl.len());
        let (name, after) = decl.split_at(name_end);
        let after = after.trim_start();
        let Some(quote) = after.chars().next().filter(|c| matches!(c, '"' | '\'')) else {
            continue;
        };
        let body = &after[1..];
        let Some(end) = body.find(quote) else {
            break;
        };
        if name != "%" && !name.is_empty() {
            let value =
                unescape(&body[..end]).map_or_else(|_| body[..end].to_string(), |v| v.into_owned());
            found.push((name.to_string(), value));
        }
        rest = &body[end + 1..];
    }
    found
}

/// Expand `val`, split at its first colon.
///
/// `PrefixMapping::expand_curie_string` slices at a character index, so
/// panics or misreads when a non-ASCII character precedes the colon.
fn expand_curie_string(mapping: &PrefixMapping, val: &str) -> Result<String, ExpansionError> {
    match val.split_once(':') {
        Some((prefix, reference)) => mapping.expand_curie(&Curie::new(Some(prefix), reference)),
        None => mapping.expand_curie(&Curie::new(None, val)),
    }
}

/// Expand a curie if there is an appropriate prefix
fn expand_curie_maybe<'a, A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    val: Cow<'a, str>,
) -> Cow<'a, str> {
    match expand_curie_string(&r.mapping, &val) {
        // If we expand use this
        Ok(n) => Cow::Owned(n),
        // Else assume it's a complete URI
        Err(_e) => val,
    }
}

/// Whether `val` starts with an RFC 3986 scheme, so is not relative.
fn has_scheme(val: &str) -> bool {
    val.split_once(':').is_some_and(|(scheme, _)| {
        scheme.starts_with(|c: char| c.is_ascii_alphabetic())
            && scheme
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || matches!(c, '+' | '-' | '.'))
    })
}

/// `xml:base` followed by `val`, if there is a base and `val` is relative:
/// neither a scheme nor a CURIE with a declared prefix.
///
/// This is string concatenation, not RFC 3986 resolution, to match the OWL
/// API, whose writer strips the base as a string prefix.
fn join_xml_base<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &Read<A, R, B>,
    val: &str,
) -> Option<String> {
    let base = r.xml_base.as_ref()?;
    if has_scheme(val) || (val.contains(':') && expand_curie_string(&r.mapping, val).is_ok()) {
        None
    } else {
        Some(format!("{base}{val}"))
    }
}

/// Resolve the value of an `IRI` attribute or `<IRI>` element.
///
/// A CURIE with a declared prefix is expanded, as older versions of the
/// writer put them here. Without an `xml:base`, a `#fragment` is appended to
/// the ontology IRI and other values go to the default prefix.
fn resolve_iri<'a, A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    val: Cow<'a, str>,
) -> Cow<'a, str> {
    if let Some(joined) = join_xml_base(r, &val) {
        Cow::Owned(joined)
    } else if val.starts_with('#')
        && let Some(base) = &r.base_iri
    {
        Cow::Owned(format!("{base}{val}"))
    } else {
        expand_curie_maybe(r, val)
    }
}

/// Returns, if present, the byte slice corresponding to the value of the given attribute within opening tag.
///
/// ## Errors
///
/// Errors are generated by `quick-xml` and as such they are converted into a `ParserError`.
fn get_attr_value_bytes<'a>(
    event: &'a BytesStart,
    attr_key: &[u8],
) -> Result<Option<Cow<'a, [u8]>>, HornedError> {
    event
        .try_get_attribute(attr_key)
        .map_err(|err| HornedError::ParserError(Box::new(err), Location::Unknown))
        .map(|opt_attr| opt_attr.map(|attr| attr.value))
}

/// Returns, if present, the string corresponding to the value of the given attribute within opening tag.
///
/// ## Errors
///
/// Errors are generated by `quick-xml` and as such they are converted into a `ParserError`.
///
/// The value borrows from `event` whenever neither decoding nor unescaping
/// had to change it.
fn get_attr_value_str<'a, A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &Read<A, R, B>,
    event: &'a BytesStart<'_>,
    attr_key: &'a [u8],
) -> Result<Option<Cow<'a, str>>, HornedError> {
    // First, get the byte slice containing the attribute value
    get_attr_value_bytes(event, attr_key)?
        .map(|val| {
            // Next, decode it to obtain a `str`.
            let decoded: Cow<'a, str> = match val {
                Cow::Borrowed(b) => r.reader.decoder().decode(b),
                Cow::Owned(b) => r
                    .reader
                    .decoder()
                    .decode(&b)
                    .map(|s| Cow::Owned(s.into_owned())),
            }
            .map_err(|err| HornedError::ParserError(Box::new(err), Location::Unknown))?;
            // Decoding alone is not sufficient: it only resolves the byte
            // encoding, not XML entity/character references, so e.g.
            // `Alzheimer&#39;s_Disease` would otherwise survive with the
            // literal `&#39;` still in it rather than becoming `Alzheimer's_Disease`
            // (see issue #239). Mirrors the same two-step handling `<Literal>`
            // text already does below.
            match decoded {
                Cow::Borrowed(d) => unescape_entities(d, &r.entities),
                Cow::Owned(d) => {
                    unescape_entities(&d, &r.entities).map(|s| Cow::Owned(s.into_owned()))
                }
            }
            .map_err(|err| HornedError::ParserError(Box::new(err), Location::Unknown))
        })
        .transpose()
}

/// Returns, if present, the IRI for the given opening tag, from either its
/// `IRI` or its `abbreviatedIRI` attribute.
fn get_iri_value<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    event: &BytesStart,
) -> Result<Option<IRI<A>>, HornedError> {
    if let Some(raw) = get_attr_value_str(r, event, b"IRI")? {
        let resolved = resolve_iri(r, raw);
        Ok(Some(r.build.as_ref().iri(resolved)))
    } else {
        Ok(get_attr_value_str(r, event, b"abbreviatedIRI")?.map(|raw| {
            let expanded = expand_curie_maybe(r, raw);
            r.build.as_ref().iri(expanded)
        }))
    }
}

/// Returns, if present, the IRI included in the given attribute for the given
/// opening tag. For attributes holding a full or relative IRI, such as
/// `datatypeIRI`.
fn get_iri_value_for<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    event: &BytesStart,
    iri_attr: &[u8],
) -> Result<Option<IRI<A>>, HornedError> {
    Ok(get_attr_value_str(r, event, iri_attr)?.map(|raw| {
        let resolved = match join_xml_base(r, &raw) {
            Some(joined) => Cow::Owned(joined),
            None => expand_curie_maybe(r, raw),
        };
        r.build.as_ref().iri(resolved)
    }))
}

fn decode_tag<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    tag: &[u8],
    r: &mut Read<A, R, B>,
) -> Result<String, HornedError> {
    Ok(r.reader.decoder().decode(tag)?.to_string())
}

fn error_missing_end_tag<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    tag: &[u8],
    r: &mut Read<A, R, B>,
    pos: u64,
) -> HornedError {
    match decode_tag(tag, r) {
        Ok(tag) => invalid_at! {pos, "Missing End Tag: expected {tag}"},
        Err(e) => e,
    }
}

fn error_missing_attribute<A: ForIRI, AT: Into<String>, R: BufRead, B: AsRef<Build<A>>>(
    attribute: AT,
    r: &mut Read<A, R, B>,
) -> HornedError {
    let attribute = attribute.into();
    let pos = r.reader.buffer_position();
    invalid_at! {pos, "Missing Attribute: expected {attribute}"}
}

fn error_eof<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(r: &Read<A, R, B>) -> HornedError {
    invalid_at! {r.reader.buffer_position(), "Unexpected EoF"}
}

fn error_unexpected_tag<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    tag: &[u8],
    r: &mut Read<A, R, B>,
) -> HornedError {
    match decode_tag(tag, r) {
        Ok(tag) => invalid_at! {r.reader.buffer_position(), "Unexpected tag: found {tag}"},
        Err(e) => e,
    }
}

fn error_unexpected_end_tag<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    tag: &[u8],
    r: &mut Read<A, R, B>,
) -> HornedError {
    match decode_tag(tag, r) {
        Ok(tag) => invalid_at! {r.reader.buffer_position(), "Unexpected end tag: expected {tag}"},
        Err(e) => e,
    }
}

fn error_unknown_entity<A: ForIRI, AA: Into<String>, R: BufRead, B: AsRef<Build<A>>>(
    kind: AA,
    found: &[u8],
    r: &mut Read<A, R, B>,
) -> HornedError {
    match decode_tag(found, r) {
        Ok(found) => {
            invalid_at! {r.reader.buffer_position(), "Unknown Entity: expected kind of {}, found {found}", kind.into()}
        }
        Err(e) => e,
    }
}

fn error_missing_element<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    tag: &[u8],
    r: &mut Read<A, R, B>,
) -> HornedError {
    match decode_tag(tag, r) {
        Ok(tag) => invalid_at! {r.reader.buffer_position(), "Missing Element: expected {tag}"},
        Err(e) => e,
    }
}

fn error_unexpected_text<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
) -> HornedError {
    invalid_at! {r.reader.buffer_position(), "Unexpected text content"}
}

// Insignificant whitespace between elements is normal, valid XML
// formatting; anything else appearing where only child elements are
// expected is malformed and was previously silently dropped (#72).
fn is_blank(bytes: &[u8]) -> bool {
    bytes.iter().all(u8::is_ascii_whitespace)
}

fn is_owl(res: &ResolveResult) -> bool {
    match res {
        Bound(ns) => ns.as_ref() == OWL.as_bytes(),
        // No `xmlns` was declared anywhere in scope for this unprefixed
        // element -- assume OWL rather than rejecting the document, since
        // that's what every real-world OWL/XML document that omits the
        // (redundant, given `<Ontology>` is unambiguously OWL) default
        // namespace declaration means in practice. `Unknown` (an explicit
        // but undeclared prefix) is left unrecognised, since that's a
        // genuine error rather than an omission.
        ResolveResult::Unbound => true,
        ResolveResult::Unknown(_) => false,
    }
}

fn is_owl_name(res: &ResolveResult, e: &BytesEnd, tag: &[u8]) -> bool {
    is_owl(res) && e.local_name().as_ref() == tag
}

trait FromStart<A: ForIRI>: Sized {
    fn from_start<R: BufRead, B: AsRef<Build<A>>>(
        r: &mut Read<A, R, B>,
        e: &BytesStart,
    ) -> Result<Self, HornedError>;
}

macro_rules! from_start {
    ($type:ident, $r:ident, $e:ident, $body:tt) => {
        impl<A: ForIRI> FromStart<A> for $type<A> {
            fn from_start<R: BufRead, B: AsRef<Build<A>>>(
                $r: &mut Read<A, R, B>,
                $e: &BytesStart,
            ) -> Result<$type<A>, HornedError>
                $body
        }
    };
}

/// Potentially unbalanced
fn named_entity_from_start<A, R, T, B>(
    r: &mut Read<A, R, B>,
    e: &BytesStart,
    tag: &[u8],
) -> Result<T, HornedError>
where
    A: ForIRI,
    R: BufRead,
    T: From<IRI<A>>,
    B: AsRef<Build<A>>,
{
    if let Some(iri) = get_iri_value(r, e)? {
        if e.local_name().as_ref() == tag {
            return Ok(T::from(iri));
        } else {
            return Err(error_unknown_entity(
                ::std::str::from_utf8(tag).unwrap(),
                e.local_name().as_ref(),
                r,
            ));
        }
    }

    Err(error_missing_element(b"IRI", r))
}

fn from_start<A: ForIRI, R: BufRead, T: FromStart<A>, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    e: &BytesStart,
) -> Result<T, HornedError> {
    T::from_start(r, e)
}

from_start! {
    Literal, r, e,
    {
        let datatype_iri = get_iri_value_for(r, e, b"datatypeIRI")?;
        let lang = get_attr_value_str(r, e, b"xml:lang")?;

        // quick-xml only offers `r.reader.read_text()` for NsReader<'i &u8> as
        // of version 0.26.0.
        // So, we need to work around it.
        //
        // # Assumptions
        // The first closing `Literal` tag that is encountered is the one that
        // matches the opening tag we are considering.
        let mut literal = String::new();
        with_buf(r, |r, buf| -> Result<(), HornedError> {
            loop {
                buf.clear();
                match r.reader.read_event_into(buf)? {
                    Event::End(ref event) if event.local_name().as_ref() == b"Literal" => {
                        return Ok(())
                    }
                    Event::Eof => return Err(error_eof(r)),
                    Event::Text(ref t) => push_decoded(r, t, &mut literal)?,
                    Event::CData(ref t) => push_decoded(r, t, &mut literal)?,
                    Event::GeneralRef(ref g) => push_general_ref(r, g, &mut literal)?,
                    _ => {}
                }
            }
        })?;
        // Lax reading drops a language beside `xsd:string`.
        let lang = lang.filter(|_| {
            !(r.lax && datatype_iri.as_deref() == Some("http://www.w3.org/2001/XMLSchema#string"))
        });
        Ok(
            match (datatype_iri, lang, literal) {
                (None, None, literal) =>
                    Literal::Simple{literal},
                (None, Some(lang), literal) =>
                    Literal::Language{literal, lang: lang.into_owned()},
                (Some(ref datatype_iri), Some(ref lang), ref literal)
                    if **datatype_iri == *"http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral"
                    => Literal::Language{literal:literal.to_string(), lang:lang.to_string()},
                (Some(_), Some(_), _)
                    => return Err(invalid_at!(r.reader.buffer_position(), "Broken literal")),
                (Some(datatype_iri), None, literal)
                    => Literal::from_datatype(literal, datatype_iri),
            })
    }
}

from_start! {
    AnnotationValue, r, e, {
        Ok(
            match e.local_name().as_ref() {
                b"Literal" => {
                    Literal::from_start(r, e)?
                    .into()
                }
                b"AbbreviatedIRI"|b"IRI" => {
                    IRI::from_xml(r, e.local_name().as_ref())?
                    .into()
                }
                b"AnonymousIndividual" => {
                    AnonymousIndividual::from_start(r, e)?
                    .into()
                }
                _ => {
                    return Err
                        (error_unexpected_tag(e.local_name().as_ref(), r));
                }
            }
        )
    }
}

from_start! {
    AnnotationProperty, r, e,
    {
        named_entity_from_start(r, e, b"AnnotationProperty")
    }
}

fn axiom_from_start<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    e: &BytesStart,
    axiom_kind: &[u8],
) -> Result<Component<A>, HornedError> {
    Ok(match axiom_kind {
        b"Annotation" => OntologyAnnotation(Annotation {
            ap: from_start(r, e)?,
            av: from_next(r)?,
            ann: Default::default(),
        })
        .into(),
        b"Declaration" => {
            let ne: NamedOWLEntity<_> = from_start(r, e)?;
            ne.into()
        }
        b"SubClassOf" => SubClassOf {
            sub: from_start(r, e)?,
            sup: from_next(r)?,
        }
        .into(),
        b"EquivalentClasses" => {
            EquivalentClasses(from_start_to_end(r, e, b"EquivalentClasses")?).into()
        }
        b"DisjointClasses" => DisjointClasses(from_start_to_end(r, e, b"DisjointClasses")?).into(),
        b"DisjointUnion" => DisjointUnion(from_start(r, e)?, till_end(r, b"DisjointUnion")?).into(),
        b"SubObjectPropertyOf" => SubObjectPropertyOf {
            sub: from_start(r, e)?,
            sup: from_next(r)?,
        }
        .into(),
        b"EquivalentObjectProperties" => {
            EquivalentObjectProperties(from_start_to_end(r, e, b"EquivalentObjectProperties")?)
                .into()
        }
        b"DisjointObjectProperties" => {
            DisjointObjectProperties(from_start_to_end(r, e, b"DisjointObjectProperties")?).into()
        }
        b"InverseObjectProperties" => {
            InverseObjectProperties(from_start(r, e)?, from_next(r)?).into()
        }
        b"ObjectPropertyDomain" => ObjectPropertyDomain {
            ope: from_start(r, e)?,
            ce: from_next(r)?,
        }
        .into(),
        b"ObjectPropertyRange" => ObjectPropertyRange {
            ope: from_start(r, e)?,
            ce: from_next(r)?,
        }
        .into(),
        b"FunctionalObjectProperty" => FunctionalObjectProperty(from_start(r, e)?).into(),
        b"InverseFunctionalObjectProperty" => {
            InverseFunctionalObjectProperty(from_start(r, e)?).into()
        }
        b"ReflexiveObjectProperty" => ReflexiveObjectProperty(from_start(r, e)?).into(),
        b"IrreflexiveObjectProperty" => IrreflexiveObjectProperty(from_start(r, e)?).into(),
        b"SymmetricObjectProperty" => SymmetricObjectProperty(from_start(r, e)?).into(),
        b"AsymmetricObjectProperty" => AsymmetricObjectProperty(from_start(r, e)?).into(),
        b"TransitiveObjectProperty" => TransitiveObjectProperty(from_start(r, e)?).into(),
        b"SubDataPropertyOf" => SubDataPropertyOf {
            sub: from_start(r, e)?,
            sup: from_next(r)?,
        }
        .into(),
        b"EquivalentDataProperties" => {
            EquivalentDataProperties(from_start_to_end(r, e, b"EquivalentDataProperties")?).into()
        }
        b"DisjointDataProperties" => {
            DisjointDataProperties(from_start_to_end(r, e, b"DisjointDataProperties")?).into()
        }
        b"DataPropertyDomain" => DataPropertyDomain {
            dp: from_start(r, e)?,
            ce: from_next(r)?,
        }
        .into(),
        b"DataPropertyRange" => DataPropertyRange {
            dp: from_start(r, e)?,
            dr: from_next(r)?,
        }
        .into(),
        b"FunctionalDataProperty" => FunctionalDataProperty(from_start(r, e)?).into(),
        b"DatatypeDefinition" => DatatypeDefinition {
            kind: from_start(r, e)?,
            range: from_next(r)?,
        }
        .into(),
        b"HasKey" => HasKey {
            ce: from_start(r, e)?,
            vpe: till_end(r, b"HasKey")?,
        }
        .into(),
        b"SameIndividual" => SameIndividual(from_start_to_end(r, e, b"SameIndividual")?).into(),
        b"DifferentIndividuals" => {
            DifferentIndividuals(from_start_to_end(r, e, b"DifferentIndividuals")?).into()
        }
        b"ClassAssertion" => ClassAssertion {
            ce: from_start(r, e)?,
            i: from_next(r)?,
        }
        .into(),
        b"ObjectPropertyAssertion" => ObjectPropertyAssertion {
            ope: from_start(r, e)?,
            from: from_next(r)?,
            to: from_next(r)?,
        }
        .into(),
        b"NegativeObjectPropertyAssertion" => NegativeObjectPropertyAssertion {
            ope: from_start(r, e)?,
            from: from_next(r)?,
            to: from_next(r)?,
        }
        .into(),
        b"DataPropertyAssertion" => DataPropertyAssertion {
            dp: from_start(r, e)?,
            from: from_next(r)?,
            to: from_next(r)?,
        }
        .into(),
        b"NegativeDataPropertyAssertion" => NegativeDataPropertyAssertion {
            dp: from_start(r, e)?,
            from: from_next(r)?,
            to: from_next(r)?,
        }
        .into(),
        b"AnnotationAssertion" => {
            let ap = from_start(r, e)?;
            let subject = from_next(r)?;
            let av = from_next(r)?;

            AnnotationAssertion {
                subject,
                ann: Annotation {
                    ap,
                    av,
                    ann: Default::default(),
                },
            }
            .into()
        }
        b"SubAnnotationPropertyOf" => SubAnnotationPropertyOf {
            sub: from_start(r, e)?,
            sup: from_next(r)?,
        }
        .into(),
        b"AnnotationPropertyDomain" => AnnotationPropertyDomain {
            ap: from_start(r, e)?,
            iri: from_next(r)?,
        }
        .into(),
        b"AnnotationPropertyRange" => AnnotationPropertyRange {
            ap: from_start(r, e)?,
            iri: from_next(r)?,
        }
        .into(),
        b"DLSafeRule" => {
            let body = till_end(r, b"Body")?;
            discard_till_start(r, b"Head")?;
            let head = till_end(r, b"Head")?;
            discard_till(r, b"DLSafeRule")?;
            Rule { body, head }
        }
        .into(),
        _ => {
            return Err(error_unexpected_tag(axiom_kind, r));
        }
    })
}

fn from_start_to_end<
    A: ForIRI,
    R: BufRead,
    T: FromStart<A> + std::fmt::Debug,
    B: AsRef<Build<A>>,
>(
    r: &mut Read<A, R, B>,
    e: &BytesStart,
    end_tag: &[u8],
) -> Result<Vec<T>, HornedError> {
    let v = vec![from_start(r, e)?];
    till_end_with(r, end_tag, v)
}

// Keep reading entities, till end_tag is reached
fn till_end<A: ForIRI, R: BufRead, T: FromStart<A> + std::fmt::Debug, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    end_tag: &[u8],
) -> Result<Vec<T>, HornedError> {
    let operands: Vec<T> = Vec::new();
    till_end_with(r, end_tag, operands)
}

// Keep reading entities, till end_tag is reached
fn till_end_with<A: ForIRI, R: BufRead, T: FromStart<A> + std::fmt::Debug, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    end_tag: &[u8],
    mut operands: Vec<T>,
) -> Result<Vec<T>, HornedError> {
    with_buf(r, |r, buf| -> Result<_, HornedError> {
        loop {
            let e = r.reader.read_resolved_event_into(buf)?;
            match e {
                (ref ns, Event::Empty(ref e)) if is_owl(ns) => {
                    let op = from_start(r, e)?;
                    operands.push(op);
                }
                (ref ns, Event::Start(ref e)) if is_owl(ns) => {
                    let op = from_start(r, e)?;
                    operands.push(op);
                }
                (ref ns, Event::End(ref e)) if is_owl_name(ns, e, end_tag) => {
                    return Ok(operands);
                }
                (_, Event::Eof) => {
                    return Err(error_eof(r));
                }
                (_, Event::Text(ref t)) if !is_blank(t) && !r.lax => {
                    return Err(error_unexpected_text(r));
                }
                (_, Event::CData(ref t)) if !is_blank(t) && !r.lax => {
                    return Err(error_unexpected_text(r));
                }
                _ => {}
            }
        }
    })
}

#[allow(clippy::type_complexity)]
fn object_cardinality_restriction<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    e: &BytesStart,
    end_tag: &[u8],
) -> Result<(u32, ObjectPropertyExpression<A>, Box<ClassExpression<A>>), HornedError> {
    let n = get_attr_value_str(r, e, b"cardinality")?;
    let n = n.ok_or_else(|| error_missing_attribute("cardinality", r))?;

    let ope = from_next(r)?;
    let mut vce: Vec<ClassExpression<_>> = till_end(r, end_tag)?;

    Ok((
        n.parse::<u32>()
            .map_err(|_s| HornedError::invalid("Failed to parse int"))?,
        ope,
        Box::new(match vce.len() {
            0 => r.build.as_ref().class(OWL::Thing.as_ref()).into(),
            1 => vce.remove(0),
            _ => return Err(error_unexpected_tag(end_tag, r)),
        }),
    ))
}

fn data_cardinality_restriction<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    e: &BytesStart,
    end_tag: &[u8],
) -> Result<(u32, DataProperty<A>, DataRange<A>), HornedError> {
    let n = get_attr_value_str(r, e, b"cardinality")?;
    let n = n.ok_or_else(|| error_missing_attribute("cardinality", r))?;

    let dp = from_next(r)?;
    let mut vdr: Vec<DataRange<_>> = till_end(r, end_tag)?;

    Ok((
        n.parse::<u32>()
            .map_err(|_s| HornedError::invalid("Failed to parse int"))?,
        dp,
        match vdr.len() {
            0 => r
                .build
                .as_ref()
                .datatype(OWL2Datatype::Literal.as_ref())
                .into(),
            1 => vdr.remove(0),
            _ => return Err(error_unexpected_tag(end_tag, r)),
        },
    ))
}

from_start! {
    PropertyExpression, r, e,
    {
        Ok(
            match e.local_name().as_ref() {
                b"ObjectProperty" |
                b"ObjectInverseOf" => {
                    PropertyExpression::ObjectPropertyExpression
                        (from_start(r, e)?)
                }
                b"DataProperty" => {
                    PropertyExpression::DataProperty(
                        from_start(r, e)?
                    )
                }
                _ => {
                    return Err(error_unknown_entity("PropertyExpression",
                                                    e.local_name().as_ref(), r))
                }
            })
    }
}

from_start! {
    ClassExpression, r, e, {
        Ok(
            match e.local_name().as_ref() {
                b"Class" => {
                    Class::from_start(r, e)?.into()
                }
                b"ObjectSomeValuesFrom" => {
                    let ope = from_next(r)?;
                    let bce = Box::new(from_next(r)?);
                    ClassExpression::ObjectSomeValuesFrom{ope,bce}
                }
                b"ObjectAllValuesFrom" => {
                    let ope = from_next(r)?;
                    let bce = Box::new(from_next(r)?);
                    ClassExpression::ObjectAllValuesFrom{ope,bce}
                }
                b"ObjectIntersectionOf" => {
                    let o = till_end(r, b"ObjectIntersectionOf")?;
                    ClassExpression::ObjectIntersectionOf(o)
                }
                b"ObjectUnionOf" => {
                    let o = till_end(r, b"ObjectUnionOf")?;
                    ClassExpression::ObjectUnionOf(o)
                }
                b"ObjectComplementOf" => {
                    ClassExpression::ObjectComplementOf
                        (Box::new(from_next(r)?))
                }
                b"ObjectHasValue" => {
                    ClassExpression::ObjectHasValue
                    {
                        ope:from_next(r)?,
                        i:from_next(r)?
                    }
                }
                b"ObjectOneOf" => {
                    ClassExpression::ObjectOneOf(till_end(r, b"ObjectOneOf")?)
                }
                b"ObjectHasSelf" => {
                    ClassExpression::ObjectHasSelf
                        (from_next(r)?)
                }
                b"ObjectMinCardinality" => {
                    let (n, ope, bce) = object_cardinality_restriction
                        (r, e, b"ObjectMinCardinality")?;
                    ClassExpression::ObjectMinCardinality{n, ope, bce}
                }
                b"ObjectMaxCardinality" => {
                    let (n, ope, bce) = object_cardinality_restriction
                        (r, e, b"ObjectMaxCardinality")?;
                    ClassExpression::ObjectMaxCardinality{n, ope, bce}
                }
                b"ObjectExactCardinality" => {
                    let (n, ope, bce) = object_cardinality_restriction
                        (r, e, b"ObjectExactCardinality")?;
                    ClassExpression::ObjectExactCardinality{n, ope, bce}
                }
                b"DataSomeValuesFrom" => {
                    ClassExpression::DataSomeValuesFrom{
                        dp:from_next(r)?,
                        dr:from_next(r)?
                    }
                }
                b"DataAllValuesFrom" => {
                    ClassExpression::DataAllValuesFrom{
                        dp:from_next(r)?,
                        dr:from_next(r)?
                    }
                }
                b"DataHasValue" => {
                    ClassExpression::DataHasValue {
                        dp:from_next(r)?,
                        l:from_next(r)?
                    }
                }
                b"DataMinCardinality" => {
                    let (n, dp, dr) = data_cardinality_restriction
                        (r, e, b"DataMinCardinality")?;
                    ClassExpression::DataMinCardinality{n, dp, dr}
                }
                b"DataMaxCardinality" => {
                    let (n, dp, dr) = data_cardinality_restriction
                        (r, e, b"DataMaxCardinality")?;
                    ClassExpression::DataMaxCardinality{n, dp, dr}
                }
                b"DataExactCardinality" => {
                    let (n, dp, dr) = data_cardinality_restriction
                        (r, e, b"DataExactCardinality")?;
                    ClassExpression::DataExactCardinality{n, dp, dr}
                }
                _ => {
                    return Err(error_unexpected_tag(e.local_name().as_ref(), r));
                }
            }
        )
    }
}

from_start! {
    AnnotatedComponent, r, e,
    {
        let mut annotation: AnnotationSet<_> = Default::default();
        let axiom_kind = e.local_name();

        // An ontology annotation is itself the `Annotation`; its children
        // are nested annotations, not axiom annotations.
        if axiom_kind.as_ref() == b"Annotation" {
            return Ok(AnnotatedComponent{
                ann: annotation,
                component: OntologyAnnotation(Annotation::from_xml(r, b"Annotation")?).into(),
            });
        }

        with_buf(r, |r, buf| -> Result<_, HornedError> { loop {
            let e = r.reader.read_resolved_event_into(buf)?;
            match e {
                (ref ns, Event::Start(ref e))
                    |
                (ref ns, Event::Empty(ref e))
                    if is_owl(ns) =>
                {
                    match e.local_name().as_ref() {
                        b"Annotation" => {
                            annotation.insert
                                (Annotation::from_xml(r, b"Annotation")?);
                        }
                        _ => {
                            return Ok(AnnotatedComponent{
                                ann:annotation,
                                component:axiom_from_start(r,e,axiom_kind.as_ref())?
                            });
                        }
                    }
                }
                (ref ns, Event::End(ref e))
                    if is_owl_name(ns, e, axiom_kind.as_ref()) =>
                {
                    return Err(error_unexpected_end_tag(axiom_kind.as_ref(), r));
                },
                (_, Event::Eof) => {
                    return Err(error_eof(r));
                }
                _ =>{
                }
            }
        } })
    }
}

from_start! {
    Class, r, e,
    {
        named_entity_from_start(r, e, b"Class")
    }
}

from_start! {
    ObjectProperty, r, e,
    {
        named_entity_from_start(r, e, b"ObjectProperty")
    }
}

from_start! {
    DataProperty, r, e,
    {
        named_entity_from_start(r, e, b"DataProperty")
    }
}

from_start! {
    Individual,r, e,
    {
        match e.local_name().as_ref() {
            b"AnonymousIndividual" =>{
                let ai:AnonymousIndividual<_> = from_start(r, e)?;
                Ok(ai.into())
            }
            b"NamedIndividual" =>{
                let ni:NamedIndividual<_> = from_start(r, e)?;
                Ok(ni.into())
            }
            b"IRI" | b"AbbreviatedIRI" => {
                let iri:IRI<_> = from_start(r, e)?;
                let ni:NamedIndividual<_> = iri.into();
                Ok(ni.into())
            }
            _ => Err(error_unknown_entity("Individual", e.local_name().as_ref(), r))
        }
    }
}

from_start! {
    AnnotationSubject, r, e,
    {
        match e.local_name().as_ref() {
            b"AnonymousIndividual" =>{
                let ai:AnonymousIndividual<_> = from_start(r, e)?;
                Ok(ai.into())
            }
            b"IRI" | b"AbbreviatedIRI" => {
                let iri:IRI<_> = from_start(r, e)?;
                Ok(iri.into())
            }
            _ => Err(error_unknown_entity("AnnotationSubject", e.local_name().as_ref(), r))
        }

    }
}

impl<A: ForIRI> FromStart<A> for AnonymousIndividual<A> {
    fn from_start<R: BufRead, B: AsRef<Build<A>>>(
        r: &mut Read<A, R, B>,
        e: &BytesStart,
    ) -> Result<AnonymousIndividual<A>, HornedError> {
        let node_id = get_attr_value_str(r, e, b"nodeID")?
            .ok_or_else(|| error_missing_attribute("nodeID Expected", r))?;
        // The OWL API writes `nodeID="_:x"`.
        let label = node_id.strip_prefix("_:").unwrap_or(&node_id);
        let ai: AnonymousIndividual<_> = r.build.as_ref().anon(label);
        Ok(ai)
    }
}

from_start! {
    NamedIndividual, r, e,
    {
        named_entity_from_start(r, e, b"NamedIndividual")
    }
}

from_start! {
    Datatype, r, e,
    {
        named_entity_from_start(r, e, b"Datatype")
    }
}

from_start! {
    ObjectPropertyExpression, r, e,
    {
        Ok(
            match e.local_name().as_ref() {
                b"ObjectProperty" => {
                    ObjectPropertyExpression::ObjectProperty
                        (from_start(r, e)?)
                }
                b"ObjectInverseOf" => {
                    ObjectPropertyExpression::InverseObjectProperty
                        (from_next(r)?)
                }
                _ => {
                    return Err(error_unknown_entity
                                ("ObjectPropertyExpression",
                                 e.local_name().as_ref(), r));
                }
            }
        )
    }
}

from_start! {
    SubObjectPropertyExpression, r, e,
    {
        Ok(
            match e.local_name().as_ref() {
                b"ObjectPropertyChain" => {
                    let o = till_end(r, b"ObjectPropertyChain")?;
                    SubObjectPropertyExpression::ObjectPropertyChain(o)

                }
                b"ObjectProperty" | b"ObjectInverseOf" => {
                    SubObjectPropertyExpression::
                    ObjectPropertyExpression(from_start(r, e)?)
                }
                _ => {
                    return Err(error_unknown_entity("SubObjectPropertyExpression",
                                                    e.local_name().as_ref(),
                                                    r));
                }
            }
        )
    }
}

from_start! {
    FacetRestriction, r, e,
    {
        let f = get_attr_value_bytes(e, b"facet")?
            .ok_or_else(|| error_missing_attribute("facet", r))?;

        Ok(
            FacetRestriction {
                f: Facet::try_from(f.as_ref())
                    .map_err(|_| error_unknown_entity("FacetRestriction", &f, r))?,
                    // .ok_or_else(
                    //     || error_unknown_entity("facet", &f, r))?,
                l: from_next(r)?
            }
        )
    }
}

from_start! {
    DataRange, r, e,
    {
        Ok(
            match e.local_name().as_ref() {
                b"Datatype" => {
                    DataRange::Datatype(
                        from_start(r, e)?
                    )
                }
                b"DataIntersectionOf" => {
                    DataRange::DataIntersectionOf(
                        till_end(r, b"DataIntersectionOf")?
                    )
                }
                b"DataUnionOf" => {
                    DataRange::DataUnionOf(
                        till_end(r, b"DataUnionOf")?
                    )
                }
                b"DataComplementOf" => {
                    DataRange::DataComplementOf(
                        Box::new(from_next(r)?)
                    )
                }
                b"DataOneOf" => {
                    DataRange::DataOneOf(
                        till_end(r, b"DataOneOf")?
                    )
                }
                b"DatatypeRestriction" => {
                    DataRange::DatatypeRestriction (
                        from_next(r)?,
                        till_end(r, b"DatatypeRestriction")?
                    )
                }
                _=> {
                    return Err(error_unknown_entity("DataRange",
                                                    e.local_name().as_ref(),r ));
                }
            }
        )
    }
}

from_start! {
    NamedOWLEntity, r, e,
    {
        Ok(
            match e.local_name().as_ref() {
                b"Class" => {
                    Class::from_start(r, e)?.into()
                },
                b"ObjectProperty" => {
                    ObjectProperty::from_start(r, e)?.into()
                }
                b"AnnotationProperty" => {
                    AnnotationProperty::from_start(r, e)?.into()
                }
                b"DataProperty" => {
                    DataProperty::from_start(r, e)?.into()
                }
                b"NamedIndividual" => {
                    NamedIndividual::from_start(r, e)?.into()
                }
                b"Datatype" => {
                    Datatype::from_start(r, e)?.into()
                }
                _=> {
                    return Err(error_unknown_entity("NamedOWLEntity",
                                                    e.local_name().as_ref(),r ));
                }
            }
        )
    }
}

trait FromXML<A: ForIRI>: Sized {
    fn from_xml<R: BufRead, B: AsRef<Build<A>>>(
        newread: &mut Read<A, R, B>,
        end_tag: &[u8],
    ) -> Result<Self, HornedError> {
        Self::from_xml_nc(newread, end_tag)
    }

    fn from_xml_nc<R: BufRead, B: AsRef<Build<A>>>(
        newread: &mut Read<A, R, B>,
        end_tag: &[u8],
    ) -> Result<Self, HornedError>;
}

macro_rules! from_xml {
    ($type:ident, $r:ident, $end:ident, $body:tt) => {
        impl<A: ForIRI> FromXML<A> for $type<A> {
            fn from_xml_nc<R: BufRead, B: AsRef<Build<A>>>(
                $r: &mut Read<A, R, B>,
                $end: &[u8],
            ) -> Result<$type<A>, HornedError> {
                $body
            }
        }
    };
}

from_xml! {
    Annotation, r, end,
    {

        let mut ap:Option<AnnotationProperty<_>> = None;
        let mut av:Option<AnnotationValue<_>> = None;
        let mut ann:AnnotationSet<_> = Default::default();
        with_buf(r, |r, buf| -> Result<_, HornedError> { loop {
            let e = r.reader.read_resolved_event_into(buf)?;
            match e {
                (ref ns, Event::Start(ref e))
                |
                (ref ns, Event::Empty(ref e))
                    if is_owl(ns) =>
                {
                    match e.local_name().as_ref() {
                        b"AnnotationProperty" =>
                            ap = Some(from_start(r, e)?),
                        b"Annotation" => {
                            ann.insert(Annotation::from_xml(r, b"Annotation")?);
                        }
                        _ =>
                            av = Some(from_start(r, e)?),
                    }
                }
                (ref ns, Event::End(ref e))
                    if is_owl_name(ns, e, end) =>
                {
                    if ap.is_none() || av.is_none() {
                        return Err(error_unexpected_end_tag(end, r));
                    }
                    return Ok(Annotation{
                        ap:ap.unwrap(),
                        av:av.unwrap(),
                        ann,
                    });
                },
                (_, Event::Eof) => {
                    return Err(error_eof(r));
                },
                (_, Event::Text(ref t)) if !is_blank(t) && !r.lax => {
                    return Err(error_unexpected_text(r));
                },
                (_, Event::CData(ref t)) if !is_blank(t) && !r.lax => {
                    return Err(error_unexpected_text(r));
                },
                _ =>{}
            }
        } })
    }

}

fn from_next<A: ForIRI, R: BufRead, T: FromStart<A>, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
) -> Result<T, HornedError> {
    with_buf(r, |r, buf| -> Result<_, HornedError> {
        loop {
            let e = r.reader.read_resolved_event_into(buf)?;
            match e {
                (ref ns, Event::Empty(ref e)) | (ref ns, Event::Start(ref e)) if is_owl(ns) => {
                    return from_start(r, e);
                }
                (_, Event::Eof) => {
                    return Err(error_eof(r));
                }
                (_, Event::Text(ref t)) if !is_blank(t) && !r.lax => {
                    return Err(error_unexpected_text(r));
                }
                (_, Event::CData(ref t)) if !is_blank(t) && !r.lax => {
                    return Err(error_unexpected_text(r));
                }
                _ => {}
            }
        }
    })
}

fn discard_till_start<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    start: &[u8],
) -> Result<(), HornedError> {
    let pos = r.reader.buffer_position();
    with_buf(r, |r, buf| -> Result<_, HornedError> {
        loop {
            let e = r.reader.read_resolved_event_into(buf)?;

            match e {
                (ref ns, Event::Start(ref e)) if is_owl(ns) && e.local_name().as_ref() == start => {
                    return Ok(());
                }
                (_, Event::Eof) => {
                    return Err(error_missing_end_tag(start, r, pos));
                }
                _ => {}
            }
        }
    })
}

fn discard_till<A: ForIRI, R: BufRead, B: AsRef<Build<A>>>(
    r: &mut Read<A, R, B>,
    end: &[u8],
) -> Result<(), HornedError> {
    let pos = r.reader.buffer_position();
    with_buf(r, |r, buf| -> Result<_, HornedError> {
        loop {
            let e = r.reader.read_resolved_event_into(buf)?;
            match e {
                (ref ns, Event::End(ref e)) if is_owl_name(ns, e, end) => {
                    return Ok(());
                }
                (_, Event::Eof) => {
                    return Err(error_missing_end_tag(end, r, pos));
                }
                _ => {}
            }
        }
    })
}

from_xml! {
    NamedOWLEntity,r, end,
    {
        let ne = from_next(r);
        discard_till(r, end)?;
        ne
    }
}

from_start! {
    Atom, r, e,
    {
        Ok(
            match e.local_name().as_ref() {
                b"BuiltInAtom" => {
                    Atom::BuiltInAtom{
                        pred:named_entity_from_start(r, e, b"BuiltInAtom")?,
                        args:till_end(r, b"BuiltInAtom")?
                    }
                }
                b"ClassAtom" => {
                    let pred = from_next(r)?;
                    let arg = from_next(r)?;
                    Atom::ClassAtom {
                        pred,
                        arg
                    }
                },
                b"DataPropertyAtom" => {
                    let pred = from_next(r)?;
                    let args = (
                        from_next(r)?, from_next(r)?
                    );
                    Atom::DataPropertyAtom {
                        pred, args
                    }
                }
                b"DataRangeAtom" => {
                    Atom::DataRangeAtom{
                        pred: from_next(r)?,
                        arg: from_next(r)?
                    }
                }
                b"DifferentIndividualsAtom" => {
                    Atom::DifferentIndividualsAtom(from_next(r)?, from_next(r)?)
                }
                b"ObjectPropertyAtom" => {
                    let pred = from_next(r)?;
                    let args = (
                        from_next(r)?, from_next(r)?
                    );
                    Atom::ObjectPropertyAtom {
                        pred, args
                    }
                }
                b"SameIndividualAtom" => {
                    Atom::SameIndividualAtom(from_next(r)?, from_next(r)?)
                }
                _=> {
                    return Err(error_unknown_entity("Atom",
                                                    e.local_name().as_ref(),r ));
                }
            }
          )
    }
}

from_start! {
    Variable, r, e,
    {
        named_entity_from_start(r, e, b"Variable")
    }
}

from_start! {
    DArgument, r, e,
    {
            match e.local_name().as_ref() {
                b"Variable" => {
                    Ok(DArgument::Variable(Variable::from_start(r, e)?))
                }
                b"Literal" => {
                   Ok(DArgument::Literal(Literal::from_start(r, e)?))
                }
                _ => Err(error_unknown_entity("DArgument", e.local_name().as_ref(), r))
            }
    }
}

from_start! {
    IArgument, r, e,
    {

        match e.local_name().as_ref() {
                b"Variable" => {
                    Ok(IArgument::Variable(Variable::from_start(r, e)?))
                }
                b"NamedIndividual" => {
                    Ok(IArgument::Individual(NamedIndividual::from_start(r, e)?.into()))
                }
                b"AnonymousIndividual" => {
                    Ok(IArgument::Individual(AnonymousIndividual::from_start(r, e)?.into()))
                }
                _ => Err(error_unknown_entity("IArgument", e.local_name().as_ref(), r))
            }
    }
}

from_start! {
    IRI, r, e,
    {
        Self::from_xml(r, e.local_name().as_ref())
    }
}

from_xml! {IRI, r, end,
        {
            let mut text = std::mem::take(&mut r.text);
            text.clear();
            let mut seen = false;
            let res = with_buf(r, |r, buf| -> Result<_, HornedError> { loop {
                buf.clear();
                let e = r.reader.read_resolved_event_into(buf)?;
                match e {
                    (ref _ns,Event::Text(ref e)) => {
                        seen = true;
                        push_decoded(r, e, &mut text)?;
                    },
                    (ref _ns,Event::CData(ref e)) => {
                        // An empty section is no text, as in `<IRI></IRI>`.
                        seen |= !e.is_empty();
                        push_decoded(r, e, &mut text)?;
                    },
                    (ref _ns,Event::GeneralRef(ref g)) => {
                        seen = true;
                        push_general_ref(r, g, &mut text)?;
                    },
                    (ref ns, Event::End(ref e))
                        if is_owl_name(ns, e, end) =>
                    {
                        return match seen {
                            true => {
                                let val = Cow::Borrowed(text.as_str());
                                let resolved = if end == b"AbbreviatedIRI" {
                                    expand_curie_maybe(r, val)
                                } else {
                                    resolve_iri(r, val)
                                };
                                Ok(r.build.as_ref().iri(resolved))
                            }
                            // The empty relative IRI is the base itself.
                            false if r.lax => match r.xml_base.clone().or(r.base_iri.clone()) {
                                Some(base) => Ok(r.build.as_ref().iri(base)),
                                None => Ok(r.build.as_ref().iri("")),
                            },
                            false => Err(invalid_at!(
                                r.reader.buffer_position(),
                                "Empty IRI element"
                            )),
                        };
                    },
                    (_, Event::Eof) => {
                        return Err(error_eof(r));
                    },
                    _=>{}
                }
            } });
            r.text = text;
            res
        }
}

#[cfg(test)]
pub mod test {
    use super::*;
    use crate::ontology::component_mapped::ComponentMappedOntology;
    use crate::ontology::set::SetOntology;
    use std::collections::HashMap;

    pub fn read<R: BufRead>(
        bufread: &mut R,
    ) -> Result<
        (
            ComponentMappedOntology<RcStr, RcAnnotatedComponent>,
            PrefixMapping,
        ),
        HornedError,
    > {
        super::read(bufread, Default::default())
    }

    pub fn read_ok<R: BufRead>(
        bufread: &mut R,
    ) -> (
        ComponentMappedOntology<RcStr, RcAnnotatedComponent>,
        PrefixMapping,
    ) {
        let r = read(bufread);
        assert!(r.is_ok(), "Expected ontology, got failure:{:?}", r.err());
        let (o, m) = r.ok().unwrap();
        (o, m)
    }

    const EMPTY_IRI: &str = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#" xml:base="http://example.com/o" ontologyIRI="http://example.com/o">
    <Declaration><Class IRI="#A"/></Declaration>
    <AnnotationAssertion>
        <AnnotationProperty abbreviatedIRI="rdfs:seeAlso"/>
        <IRI>#A</IRI>
        <IRI></IRI>
    </AnnotationAssertion>
</Ontology>"##;

    /// A document whose `xml:base`, ontology IRI and default prefix all
    /// differ, declaring one class per entry of `classes`.
    fn declared_classes(root: &str, classes: &[&str], lax: bool) -> Vec<String> {
        let body: String = classes
            .iter()
            .map(|c| format!("<Declaration><Class {c}/></Declaration>"))
            .collect();
        let doc = format!(
            r##"<Ontology xmlns="http://www.w3.org/2002/07/owl#" {root}>
                <Prefix name="" IRI="http://default.org/p#"/>
                <Prefix name="ex" IRI="http://example.org/ex/"/>
                {body}
            </Ontology>"##
        );
        let b = Build::new_rc();
        let mut config = ParserConfiguration::new(&b);
        config.lax = lax;
        let (ont, _): (SetOntology<RcStr>, _) = super::read(&mut doc.as_bytes(), config).unwrap();
        let mut found: Vec<String> = ont
            .iter()
            .filter_map(|ac| match &ac.component {
                Component::DeclareClass(d) => Some(d.0.0.to_string()),
                _ => None,
            })
            .collect();
        found.sort();
        found
    }

    fn sorted(iris: &[&str]) -> Vec<String> {
        let mut iris: Vec<String> = iris.iter().map(|s| s.to_string()).collect();
        iris.sort();
        iris
    }

    const BASED: &str =
        r#"xml:base="http://base.org/dir/doc" ontologyIRI="http://onto.org/o/name""#;

    #[test]
    fn relative_iri_is_appended_to_xml_base() {
        for lax in [false, true] {
            let found = declared_classes(
                BASED,
                &[
                    r#"IRI="/abs""#,
                    r#"IRI="rel""#,
                    r##"IRI="#frag""##,
                    r#"IRI="""#,
                    r#"IRI="../up""#,
                    r#"IRI="?q=1""#,
                    r#"IRI="//host/p""#,
                    r#"IRI=":undeclared/a:b""#,
                    r#"IRI="a/b:c""#,
                ],
                lax,
            );
            // The default prefix is declared here, so `:...` is a CURIE.
            let expected = sorted(&[
                "http://base.org/dir/doc/abs",
                "http://base.org/dir/docrel",
                "http://base.org/dir/doc#frag",
                "http://base.org/dir/doc",
                "http://base.org/dir/doc../up",
                "http://base.org/dir/doc?q=1",
                "http://base.org/dir/doc//host/p",
                "http://default.org/p#undeclared/a:b",
                "http://base.org/dir/doca/b:c",
            ]);
            assert_eq!(found, expected);
        }
    }

    #[test]
    fn iri_with_a_scheme_or_declared_prefix_is_not_relative() {
        for lax in [false, true] {
            let found = declared_classes(
                BASED,
                &[
                    r#"IRI="urn:u:1""#,
                    r#"IRI="http://other.org/a""#,
                    r#"IRI="ex:foo""#,
                    r#"IRI=":bar""#,
                    r#"abbreviatedIRI="ex:abbr""#,
                    r#"abbreviatedIRI="bare""#,
                    r##"abbreviatedIRI="#hash""##,
                ],
                lax,
            );
            let expected = sorted(&[
                "urn:u:1",
                "http://other.org/a",
                "http://example.org/ex/foo",
                "http://default.org/p#bar",
                "http://example.org/ex/abbr",
                "http://default.org/p#bare",
                "http://default.org/p##hash",
            ]);
            assert_eq!(found, expected);
        }
    }

    #[test]
    fn relative_iri_without_xml_base() {
        let found = declared_classes(
            r#"ontologyIRI="http://onto.org/o""#,
            &[r#"IRI="rel""#, r##"IRI="#frag""##],
            false,
        );
        let expected = sorted(&["http://default.org/p#rel", "http://onto.org/o#frag"]);
        assert_eq!(found, expected);
    }

    #[test]
    fn xml_base_applies_to_every_iri_position() {
        let doc = r##"<Ontology xmlns="http://www.w3.org/2002/07/owl#"
                xml:base="http://base.org/" ontologyIRI="onto" versionIRI="version">
            <Prefix name="" IRI="http://default.org/p#"/>
            <Prefix name="ex" IRI="http://example.org/ex/"/>
            <Import>imported</Import>
            <AnnotationAssertion>
                <AnnotationProperty IRI="p"/>
                <IRI>subject</IRI>
                <Literal datatypeIRI="type">v</Literal>
            </AnnotationAssertion>
            <AnnotationAssertion>
                <AnnotationProperty IRI="p"/>
                <AbbreviatedIRI>ex:s</AbbreviatedIRI>
                <AbbreviatedIRI>bare</AbbreviatedIRI>
            </AnnotationAssertion>
        </Ontology>"##;
        let (ont, _) = read_ok(&mut doc.as_bytes());
        let b = Build::new_rc();

        let id = ont.i().the_ontology_id_or_default();
        assert_eq!(id.iri, Some(b.iri("http://base.org/onto")));
        assert_eq!(id.viri, Some(b.iri("http://base.org/version")));
        let import = ont.i().import().next().unwrap();
        assert_eq!(import.0, b.iri("http://base.org/imported"));

        let mut found: Vec<_> = ont
            .i()
            .annotation_assertion()
            .map(|a| (a.subject.clone(), a.ann.av.clone()))
            .collect();
        found.sort();
        let mut expected = vec![
            (
                b.iri("http://base.org/subject").into(),
                Literal::Datatype {
                    literal: "v".to_string(),
                    datatype_iri: b.iri("http://base.org/type"),
                }
                .into(),
            ),
            (
                b.iri("http://example.org/ex/s").into(),
                b.iri("http://default.org/p#bare").into(),
            ),
        ];
        expected.sort();
        assert_eq!(found, expected);
    }

    #[test]
    fn empty_iri_is_an_error_in_strict_mode() {
        let err = read(&mut EMPTY_IRI.as_bytes()).unwrap_err().to_string();
        assert!(err.contains("Empty IRI"), "{err}");
        assert!(err.contains("Position"), "{err}");
    }

    #[test]
    fn empty_iri_is_the_base_in_lax_mode() {
        let b = Build::new_rc();
        let mut config = ParserConfiguration::new(&b);
        config.lax = true;
        let (ont, _): (SetOntology<RcStr>, _) =
            super::read(&mut EMPTY_IRI.as_bytes(), config).unwrap();
        assert!(ont.iter().any(|ac| matches!(
            &ac.component,
            Component::AnnotationAssertion(a)
                if matches!(&a.ann.av, AnnotationValue::IRI(i) if i.as_ref() == "http://example.com/o")
        )));
    }

    #[test]
    fn read_to_stream_yields_ontology_id_then_prefixes() {
        let ont_s = include_str!("../../ont/owl-xml/ont.owx");
        let b = Build::new_rc();
        let items: Vec<_> = super::read_to_stream(ont_s.as_bytes(), ParserConfiguration::new(&b))
            .collect::<Result<Vec<_>, _>>()
            .unwrap();

        // The Ontology start tag (with its ontologyIRI/versionIRI attributes)
        // comes first in document order, before any of its <Prefix> children.
        assert!(matches!(
            &items[0],
            StreamComponent::Component(ac) if matches!(&ac.component, Component::OntologyID(_))
        ));
        let prefixes: Vec<_> = items[1..]
            .iter()
            .map(|item| match item {
                StreamComponent::Prefix(p, i) => (p.clone(), i.clone()),
                other => panic!("expected a Prefix item, got {other:?}"),
            })
            .collect();
        assert_eq!(prefixes.len(), 6);
        assert!(prefixes.contains(&("o".to_string(), "http://www.example.com/iri#".to_string())));
    }

    #[test]
    fn read_to_stream_agrees_with_read() {
        let ont_s = include_str!("../../ont/owl-xml/ont.owx");
        let b = Build::new_rc();

        let (drained, streamed_mapping): (SetOntology<RcStr>, _) =
            super::read_to_stream(ont_s.as_bytes(), ParserConfiguration::new(&b)).fold(
                (SetOntology::new_rc(), PrefixMapping::default()),
                |(mut ont, mut mapping), item| {
                    match item.unwrap() {
                        StreamComponent::Component(ac) => {
                            ont.insert(ac);
                        }
                        StreamComponent::Prefix(p, i) => {
                            let _ = mapping.add_prefix(&p, &i);
                        }
                    }
                    (ont, mapping)
                },
            );

        let (via_read, read_mapping): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            read_ok(&mut ont_s.as_bytes());
        let via_read: SetOntology<RcStr> = via_read.into();

        assert_eq!(drained, via_read);
        assert_eq!(
            streamed_mapping.mappings().collect::<HashMap<_, _>>(),
            read_mapping.mappings().collect::<HashMap<_, _>>()
        );
    }

    #[test]
    fn reader_from_bufread_agrees_with_read() {
        let ont_s = include_str!("../../ont/owl-xml/ont.owx");
        let b = Build::new_rc();

        let (via_from_bufread, from_bufread_mapping): (SetOntology<RcStr>, _) =
            super::Reader::from_bufread(ont_s.as_bytes(), ParserConfiguration::new(&b)).fold(
                (SetOntology::new_rc(), PrefixMapping::default()),
                |(mut ont, mut mapping), item| {
                    match item.unwrap() {
                        StreamComponent::Component(ac) => {
                            ont.insert(ac);
                        }
                        StreamComponent::Prefix(p, i) => {
                            let _ = mapping.add_prefix(&p, &i);
                        }
                    }
                    (ont, mapping)
                },
            );

        let (via_read, read_mapping): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            read_ok(&mut ont_s.as_bytes());
        let via_read: SetOntology<RcStr> = via_read.into();

        assert_eq!(via_from_bufread, via_read);
        assert_eq!(
            from_bufread_mapping.mappings().collect::<HashMap<_, _>>(),
            read_mapping.mappings().collect::<HashMap<_, _>>()
        );
    }

    /// Serve `body` once from a throwaway local HTTP listener and
    /// return the URL to fetch it from -- lets a `from_doc_iri` test
    /// exercise a real HTTP response without depending on outside
    /// network access.
    fn serve_once(body: &'static str) -> String {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        std::thread::spawn(move || {
            use std::io::{Read, Write};
            let (mut stream, _) = listener.accept().unwrap();
            // Discard the request -- a GET with no body, we only need
            // to see the end of its headers before replying.
            let mut buf = [0u8; 4096];
            let mut seen = Vec::new();
            loop {
                let n = stream.read(&mut buf).unwrap();
                seen.extend_from_slice(&buf[..n]);
                if seen.windows(4).any(|w| w == b"\r\n\r\n") || n == 0 {
                    break;
                }
            }
            let response = format!(
                "HTTP/1.1 200 OK\r\nContent-Type: application/rdf+xml\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{}",
                body.len(),
                body
            );
            stream.write_all(response.as_bytes()).unwrap();
            stream.flush().unwrap();
        });
        format!("http://127.0.0.1:{port}/ont.owx")
    }

    /// `resolve_doc_iri` (and so `Reader::from_doc_iri`) only resolves
    /// remotely, via `strict_resolve_iri` -- unlike the richer
    /// `resolve::resolve_iri` used elsewhere for import-closure
    /// resolution, it has no local-file fast path, so a `file://` IRI
    /// always fails here with "unknown scheme" rather than being read
    /// off disk. Exercising the success path for real therefore needs
    /// an actual HTTP response -- `serve_once` above provides one
    /// without depending on outside network access.
    #[test]
    fn reader_from_doc_iri_reads_the_resolved_content() {
        let ont_s = include_str!("../../ont/owl-xml/ont.owx");
        let url = serve_once(ont_s);

        let b = Build::new_rc();
        let iri = b.iri(url);

        let via_doc_iri: (SetOntology<RcStr>, _) =
            super::Reader::from_doc_iri(&iri, ParserConfiguration::new(&b))
                .unwrap()
                .fold(
                    (SetOntology::new_rc(), PrefixMapping::default()),
                    |(mut ont, mut mapping), item| {
                        match item.unwrap() {
                            StreamComponent::Component(ac) => {
                                ont.insert(ac);
                            }
                            StreamComponent::Prefix(p, i) => {
                                let _ = mapping.add_prefix(&p, &i);
                            }
                        }
                        (ont, mapping)
                    },
                );

        let (via_read, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            read_ok(&mut ont_s.as_bytes());
        let via_read: SetOntology<RcStr> = via_read.into();

        assert_eq!(via_doc_iri.0, via_read);
    }

    #[test]
    fn reader_from_doc_iri_surfaces_resolve_errors() {
        let b = Build::new_rc();
        // Port 1 on loopback: nothing listens there, so the connection
        // is refused -- exercises the error path without depending on
        // outside network access.
        let iri = b.iri("http://127.0.0.1:1/does-not-exist.owx");

        assert!(super::Reader::from_doc_iri(&iri, ParserConfiguration::new(&b)).is_err());
    }

    #[test]
    fn test_simple_ontology_prefix() {
        let ont_s = include_str!("../../ont/owl-xml/ont.owx");
        let (_, mapping) = read_ok(&mut ont_s.as_bytes());

        let hash_map: HashMap<&String, &String> = mapping.mappings().collect();
        assert_eq!(6, hash_map.len());
    }

    #[test]
    fn test_ontology_empty_prefix() {
        let ont_s = include_str!("../../ont/owl-xml/manual/empty-prefix.owx");
        let (_, mapping) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(
            mapping.expand_curie_string(""),
            Ok(String::from("http://example.com/"))
        );
        assert_eq!(
            mapping
                .mappings()
                .map(|(k, v)| (k.as_ref(), v.as_ref()))
                .collect::<Vec<_>>(),
            vec![
                ("", "http://example.com/"),
                ("owl", "http://www.w3.org/2002/07/owl#"),
                ("rdf", "http://www.w3.org/1999/02/22-rdf-syntax-ns#"),
                ("xml", "http://www.w3.org/XML/1998/namespace"),
                ("xsd", "http://www.w3.org/2001/XMLSchema#"),
                ("rdfs", "http://www.w3.org/2000/01/rdf-schema#"),
            ]
        )
    }

    #[test]
    fn test_simple_ontology() {
        let ont_s = include_str!("../../ont/owl-xml/ont.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());
        assert_eq!(
            ont.i()
                .the_ontology_id_or_default()
                .iri
                .as_ref()
                .unwrap()
                .as_ref(),
            "http://www.example.com/iri"
        );
    }

    #[test]
    fn test_class() {
        let ont_s = include_str!("../../ont/owl-xml/class.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 1);
        assert_eq!(
            String::from(&ont.i().declare_class().next().unwrap().0),
            "http://www.example.com/iri#C"
        );
    }

    #[test]
    fn test_class_with_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/declaration-with-annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 1);

        let aa = ont
            .i()
            .component_for_kind(ComponentKind::DeclareClass)
            .next()
            .unwrap();

        assert_eq!(aa.ann.len(), 1);

        let ann = aa.ann.iter().next().unwrap();
        assert_eq!(
            String::from(&ann.ap),
            "http://www.w3.org/2000/01/rdf-schema#comment"
        );
    }

    #[test]
    fn class_with_two_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/class_with_two_annotations.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 1);

        assert_eq!(ont.i().annotation_assertion().count(), 2);

        let aa = ont.i().annotation_assertion().next().unwrap();
        assert_eq!(*(aa.subject), *"http://www.example.com/iri#C");

        assert_eq!(
            String::from(&aa.ann.ap),
            "http://www.w3.org/2000/01/rdf-schema#comment"
        );
    }

    #[test]
    fn test_one_class_fqn() {
        let ont_s = include_str!("../../ont/owl-xml/manual/one-class-fully-qualified.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 1);
        assert_eq!(
            String::from(&ont.i().declare_class().next().unwrap().0),
            "http://www.russet.org.uk/#C"
        );
    }

    #[test]
    fn test_ten_class() {
        let ont_s = include_str!("../../ont/owl-xml/o10.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 10);
    }

    #[test]
    fn test_oproperty() {
        let ont_s = include_str!("../../ont/owl-xml/oproperty.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_object_property().count(), 1);
    }

    #[test]
    fn test_subclass() {
        let ont_s = include_str!("../../ont/owl-xml/subclass.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
    }

    #[test]
    fn annotated_subclass() {
        let ont_s = include_str!("../../ont/owl-xml/annotation-on-subclass.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let annotated_component = ont
            .i()
            .component_for_kind(ComponentKind::SubClassOf)
            .next()
            .unwrap();
        assert_eq!(annotated_component.ann.len(), 1);
    }

    #[test]
    fn test_some() {
        let ont_s = include_str!("../../ont/owl-xml/some.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().declare_object_property().count(), 1);
    }

    #[test]
    fn test_some_not() {
        let ont_s = include_str!("../../ont/owl-xml/some-not.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        let sc: &SubClassOf<_> = ont.i().sub_class_of().next().unwrap();
        match &sc.sup {
            ClassExpression::ObjectSomeValuesFrom { ope: _, bce } => {
                matches!(**bce, ClassExpression::ObjectComplementOf(_));
            }
            _ => panic!(),
        }

        assert_eq!(ont.i().declare_object_property().count(), 1);
    }

    #[test]
    fn test_only() {
        let ont_s = include_str!("../../ont/owl-xml/only.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().declare_class().count(), 2);
        assert_eq!(ont.i().declare_object_property().count(), 1);
    }

    #[test]
    fn test_and() {
        let ont_s = include_str!("../../ont/owl-xml/and.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);

        let sc = ont.i().sub_class_of().next().unwrap();
        assert!(matches!(&sc.sup, ClassExpression::ObjectIntersectionOf(_)));
    }

    #[test]
    fn test_or() {
        let ont_s = include_str!("../../ont/owl-xml/or.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);

        let sc = ont.i().sub_class_of().next().unwrap();
        assert!(matches!(&sc.sup, ClassExpression::ObjectUnionOf(_)));
    }

    #[test]
    fn test_not() {
        let ont_s = include_str!("../../ont/owl-xml/not.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
    }

    #[test]
    fn test_annotation_property() {
        let ont_s = include_str!("../../ont/owl-xml/annotation-property.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());
        assert_eq!(ont.i().declare_annotation_property().count(), 1);
    }

    #[test]
    fn test_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());
        assert_eq!(ont.i().declare_annotation_property().count(), 1);
        assert_eq!(ont.i().annotation_assertion().count(), 1);
    }

    #[test]
    fn test_one_label_non_abbreviated() {
        let ont_s = include_str!("../../ont/owl-xml/manual/one-label-non-abbreviated-iri.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().annotation_assertion().count(), 1);
    }

    #[test]
    fn test_label() {
        let ont_s = include_str!("../../ont/owl-xml/label.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().annotation_assertion().count(), 1);
    }

    #[test]
    fn test_one_ontology_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/ontology-annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().ontology_annotation().count(), 1);
    }

    #[test]
    fn test_equivalent_class() {
        let ont_s = include_str!("../../ont/owl-xml/equivalent-class.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().equivalent_class().count(), 1);
    }

    #[test]
    fn test_disjoint_class() {
        let ont_s = include_str!("../../ont/owl-xml/disjoint-class.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().disjoint_class().count(), 1);
    }

    #[test]
    fn test_disjoint_union() {
        let ont_s = include_str!("../../ont/owl-xml/disjoint-union.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().disjoint_union().count(), 1);
    }

    #[test]
    fn test_sub_oproperty() {
        let ont_s = include_str!("../../ont/owl-xml/suboproperty.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_object_property_of().count(), 1);
    }

    #[test]
    fn test_sub_oproperty_inverse() {
        let ont_s = include_str!("../../ont/owl-xml/suboproperty-inverse.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_object_property_of().count(), 1);
    }

    #[test]
    fn test_one_inverse_property() {
        let ont_s = include_str!("../../ont/owl-xml/inverse-properties.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().inverse_object_properties().count(), 1);
    }

    #[test]
    fn test_one_transitive_property() {
        let ont_s = include_str!("../../ont/owl-xml/transitive-properties.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().transitive_object_property().count(), 1);
    }

    #[test]
    fn test_inverse_transitive() {
        let ont_s = include_str!("../../ont/owl-xml/inverse-transitive.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().transitive_object_property().count(), 1);
    }

    #[test]
    fn test_subproperty_chain() {
        let ont_s = include_str!("../../ont/owl-xml/subproperty-chain.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_object_property_of().count(), 1);
    }

    #[test]
    fn test_subproperty_chain_with_inverse() {
        let ont_s = include_str!("../../ont/owl-xml/subproperty-chain-with-inverse.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_object_property_of().count(), 1);
    }

    #[test]
    fn test_annotation_on_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/annotation-with-annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let mut ann_i = ont
            .i()
            .component_for_kind(ComponentKind::AnnotationAssertion);
        let ann: &AnnotatedComponent<_> = ann_i.next().unwrap();
        assert_eq!(ann.ann.len(), 1);
    }

    // https://github.com/phillord/horned-owl/issues/175
    // Annotation lacks an `ann` field for annotationAnnotations (OWL 2 spec).
    // The OWX reader fails entirely on a nested <Annotation> inside <Annotation>
    // ("Unexpected tag: found Annotation"), rather than just silently dropping it.
    #[test]
    fn test_nested_annotation_on_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/nested-annotation-on-annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 1);

        let annotated_component = ont
            .i()
            .component_for_kind(ComponentKind::AnnotationAssertion)
            .next()
            .unwrap();

        // The AnnotationAssertion carries one axiom annotation
        assert_eq!(annotated_component.ann.len(), 1);

        let axiom_ann = annotated_component.ann.iter().next().unwrap();
        assert_eq!(
            axiom_ann.av,
            crate::model::AnnotationValue::Literal(crate::model::Literal::Language {
                literal: "Comment on Comment".to_string(),
                lang: "en".to_string(),
            })
        );

        // The axiom annotation has one nested annotation
        assert_eq!(axiom_ann.ann.len(), 1);
        let nested_ann = axiom_ann.ann.iter().next().unwrap();
        assert_eq!(
            nested_ann.av,
            crate::model::AnnotationValue::Literal(crate::model::Literal::Language {
                literal: "Nested Comment".to_string(),
                lang: "en".to_string(),
            })
        );
    }

    #[test]
    fn annotated_transitive() {
        let ont_s = include_str!("../../ont/owl-xml/annotation-on-transitive.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let annotated_component = ont
            .i()
            .component_for_kind(ComponentKind::TransitiveObjectProperty)
            .next()
            .unwrap();
        assert_eq!(annotated_component.ann.len(), 1);
    }

    #[test]
    fn two_annotated_transitive() {
        let ont_s = include_str!("../../ont/owl-xml/two-annotation-on-transitive.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let annotated_component = ont
            .i()
            .component_for_kind(ComponentKind::TransitiveObjectProperty)
            .next()
            .unwrap();

        assert_eq!(annotated_component.ann.len(), 2);
    }

    #[test]
    fn test_sub_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/sub-annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_annotation_property_of().count(), 1);
    }

    #[test]
    fn test_anon_subobjectproperty() {
        let ont_s = include_str!("../../ont/owl-xml/anon-subobjectproperty.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_object_property_of().count(), 1);
    }

    #[test]
    fn test_annotation_domain() {
        let ont_s = include_str!("../../ont/owl-xml/annotation-domain.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().annotation_property_domain().count(), 1);
    }

    #[test]
    fn test_annotation_range() {
        let ont_s = include_str!("../../ont/owl-xml/annotation-range.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().annotation_property_range().count(), 1);
    }

    #[test]
    fn test_data_property() {
        let ont_s = include_str!("../../ont/owl-xml/data-property.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_data_property().count(), 1);
    }

    #[test]
    fn test_literal_escaped() {
        let ont_s = include_str!("../../ont/owl-xml/literal-escaped.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let aa = ont.i().annotation_assertion().next().unwrap();
        match &aa.ann.av {
            AnnotationValue::Literal(l) => assert_eq!(l.literal(), &String::from("A --> B")),
            _ => panic!("expected literal annotation value"),
        }
    }

    #[test]
    fn test_named_individual() {
        let ont_s = include_str!("../../ont/owl-xml/named-individual.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_named_individual().count(), 1);
    }

    #[test]
    fn test_import() {
        let ont_s = include_str!("../../ont/owl-xml/import.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().import().count(), 1);
    }

    // Regression test for https://github.com/phillord/horned-owl/issues/229.
    // The bug itself was in the OFN writer, not the OWX reader, but an
    // ontology with both an Import and an ontology-level Annotation is the
    // trigger shape -- worth an explicit check here too, since (unlike the
    // other three formats' readers) this one has no #[files(...)]-based
    // resource test to pick new fixtures up automatically.
    #[test]
    fn test_import_and_ontology_annotation() {
        let ont_s = include_str!("../../ont/owl-xml/import-and-annotation.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().import().count(), 1);
        assert_eq!(ont.i().ontology_annotation().count(), 1);
    }

    #[test]
    fn test_datatype() {
        let ont_s = include_str!("../../ont/owl-xml/datatype.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_datatype().count(), 1);
    }

    #[test]
    fn test_has_value() {
        let ont_s = include_str!("../../ont/owl-xml/object-has-value.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let ss = ont.i().sub_class_of().next().unwrap();
        if let ClassExpression::ObjectHasValue { ope: _, i: _ } = ss.sup {
            return;
        }
        unreachable!();
    }

    #[test]
    fn test_one_of() {
        let ont_s = include_str!("../../ont/owl-xml/object-one-of.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let ss = ont.i().sub_class_of().next().unwrap();
        if let ClassExpression::ObjectOneOf(ref o) = ss.sub {
            assert_eq!(o.len(), 2);
        }
    }

    #[test]
    fn test_has_self() {
        let ont_s = include_str!("../../ont/owl-xml/object-has-self.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let ss = ont.i().sub_class_of().next().unwrap();
        match ss.sup {
            ClassExpression::ObjectHasSelf(ObjectPropertyExpression::ObjectProperty(ref op)) => {
                assert_eq!(String::from(op), "http://www.example.com/iri#op")
            }
            _ => {
                panic!("Expecting ObjectProperty");
            }
        }
    }

    #[test]
    fn test_inverse() {
        let ont_s = include_str!("../../ont/owl-xml/some-inverse.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().declare_object_property().count(), 1);

        let sc = ont.i().sub_class_of().next().unwrap();
        let some = &sc.sup;

        assert_eq!(
            match some {
                ClassExpression::ObjectSomeValuesFrom {
                    ope: ObjectPropertyExpression::InverseObjectProperty(op),
                    bce: _,
                } => String::from(op),
                _ => "It didn't match".to_string(),
            },
            "http://www.example.com/iri#r"
        );
    }

    #[test]
    fn test_min_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/object-min-cardinality.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().declare_object_property().count(), 1);

        let sc = ont.i().sub_class_of().next().unwrap();
        let some = &sc.sup;

        let (n, o, c) = match some {
            ClassExpression::ObjectMinCardinality {
                n,
                ope: ObjectPropertyExpression::ObjectProperty(o),
                bce,
            } => match **bce {
                ClassExpression::Class(ref c) => (n, String::from(o), String::from(c)),
                _ => {
                    panic!("1:Unexpected Class");
                }
            },
            _ => {
                panic!("2:Unexpected Class");
            }
        };

        assert!(n == &1);
        assert_eq!(o, "http://www.example.com/iri#r");
        assert_eq!(c, "http://www.example.com/iri#D")
    }

    #[test]
    fn test_unqualified_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/object-max-cardinality-unqualified.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
    }

    #[test]
    fn test_max_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/object-max-cardinality.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().declare_object_property().count(), 1);

        let sc = ont.i().sub_class_of().next().unwrap();
        let some = &sc.sup;

        let (n, o, c) = match some {
            ClassExpression::ObjectMaxCardinality {
                n,
                ope: ObjectPropertyExpression::ObjectProperty(o),
                bce,
            } => match **bce {
                ClassExpression::Class(ref c) => (n, String::from(o), String::from(c)),
                _ => {
                    panic!("1:Unexpected Class");
                }
            },
            _ => {
                panic!("2:Unexpected Class");
            }
        };

        assert!(n == &1);
        assert_eq!(o, "http://www.example.com/iri#r");
        assert_eq!(c, "http://www.example.com/iri#D")
    }

    #[test]
    fn test_exact_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/object-exact-cardinality.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        assert_eq!(ont.i().declare_object_property().count(), 1);

        let sc = ont.i().sub_class_of().next().unwrap();
        let some = &sc.sup;

        let (n, o, c) = match some {
            ClassExpression::ObjectExactCardinality {
                n,
                ope: ObjectPropertyExpression::ObjectProperty(o),
                bce,
            } => match **bce {
                ClassExpression::Class(ref c) => (n, String::from(o), String::from(c)),
                _ => {
                    panic!("1:Unexpected Class");
                }
            },
            _ => {
                panic!("2:Unexpected Class");
            }
        };

        assert!(n == &1);
        assert_eq!(o, "http://www.example.com/iri#r");
        assert_eq!(c, "http://www.example.com/iri#D")
    }

    #[test]
    fn datatype_alias() {
        let ont_s = include_str!("../../ont/owl-xml/datatype-alias.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().datatype_definition().count(), 1);
        let dd = ont.i().datatype_definition().next().unwrap();

        let DatatypeDefinition { kind, range } = dd;
        {
            assert_eq!(String::from(kind), "http://www.example.com/iri#D");

            match range {
                DataRange::Datatype(real) => {
                    assert_eq!(String::from(real), "http://www.w3.org/2002/07/owl#real");
                }
                _ => {
                    panic!("Unexpected type from test");
                }
            }
        }
    }

    #[test]
    fn datatype_intersection() {
        let ont_s = include_str!("../../ont/owl-xml/datatype-intersection.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().datatype_definition().count(), 1);
    }

    #[test]
    fn datatype_union() {
        let ont_s = include_str!("../../ont/owl-xml/datatype-union.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().datatype_definition().count(), 1);
    }

    #[test]
    fn datatype_complement() {
        let ont_s = include_str!("../../ont/owl-xml/datatype-complement.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().datatype_definition().count(), 1);
    }

    #[test]
    fn datatype_oneof() {
        let ont_s = include_str!("../../ont/owl-xml/datatype-oneof.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().datatype_definition().count(), 1);
    }

    #[test]
    fn data_some() {
        let ont_s = include_str!("../../ont/owl-xml/data-some.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
    }

    #[test]
    fn facet_restriction() {
        let ont_s = include_str!("../../ont/owl-xml/facet-restriction.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
    }

    #[test]
    fn data_only() {
        let ont_s = include_str!("../../ont/owl-xml/data-only.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let cl = &ont.i().sub_class_of().next().unwrap().sup;
        assert_eq!(ont.i().sub_class_of().count(), 1);

        assert!(matches!(
            cl,
            ClassExpression::DataAllValuesFrom { dp: _, dr: _ }
        ));
    }

    #[test]
    fn data_exact_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/data-exact-cardinality.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let cl = &ont.i().sub_class_of().next().unwrap().sup;
        assert_eq!(ont.i().sub_class_of().count(), 1);

        assert!(matches!(
            cl,
            ClassExpression::DataExactCardinality {
                n: _n,
                dp: _dp,
                dr: _dr
            }
        ));
    }

    #[test]
    fn data_unqualified_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/data-exact-cardinality-unqualified.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());
        let cl = &ont.i().sub_class_of().next().unwrap().sup;
        assert_eq!(ont.i().sub_class_of().count(), 1);

        assert!(matches!(
            cl,
            ClassExpression::DataExactCardinality {
                n: _n,
                dp: _dp,
                dr: _dr
            }
        ));
        if let ClassExpression::DataExactCardinality { n: _n, dp: _dp, dr } = cl {
            assert!(match dr {
                DataRange::Datatype(dt) => {
                    dt.is(&OWL2Datatype::Literal)
                }
                _ => false,
            });
        } else {
            panic!("Expecting DataExactCardinality");
        }
    }

    #[test]
    fn data_min_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/data-min-cardinality.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let cl = &ont.i().sub_class_of().next().unwrap().sup;
        assert_eq!(ont.i().sub_class_of().count(), 1);

        assert!(matches!(
            cl,
            ClassExpression::DataMinCardinality {
                n: _n,
                dp: _dp,
                dr: _dr
            }
        ));
    }

    #[test]
    fn data_max_cardinality() {
        let ont_s = include_str!("../../ont/owl-xml/data-max-cardinality.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let cl = &ont.i().sub_class_of().next().unwrap().sup;
        assert_eq!(ont.i().sub_class_of().count(), 1);

        assert!(matches!(
            cl,
            ClassExpression::DataMaxCardinality {
                n: _n,
                dp: _dp,
                dr: _dr
            }
        ));
    }

    #[test]
    fn data_has_value() {
        let ont_s = include_str!("../../ont/owl-xml/data-has-value.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(1, ont.i().sub_class_of().count());
    }

    #[test]
    fn class_assertion() {
        let ont_s = include_str!("../../ont/owl-xml/class-assertion.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(1, ont.i().class_assertion().count());
    }

    #[test]
    fn different_individuals() {
        let ont_s = include_str!("../../ont/owl-xml/different-individual.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(1, ont.i().different_individuals().count());

        let di = ont.i().different_individuals().next().unwrap();
        assert_eq!(2, di.0.len());
    }

    #[test]
    fn annotation_with_anonymous() {
        let ont_s = include_str!("../../ont/owl-xml/ambiguous/annotation-with-anonymous.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().annotation_assertion().count(), 1);

        let _aa = ont.i().annotation_assertion().next();
    }

    #[test]
    fn type_complex() {
        let ont_s = include_str!("../../ont/owl-xml/type-complex.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(1, ont.i().class_assertion().count());
        let ca = ont.i().class_assertion().next().unwrap();
        assert! {
            matches!{
                &ca.ce, ClassExpression::ObjectComplementOf(_c)
            }
        }
    }

    #[test]
    fn type_individual_datatype() {
        let ont_s = include_str!("../../ont/owl-xml/type-individual-datatype.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(1, ont.i().class_assertion().count());
        let ca = ont.i().class_assertion().next().unwrap();

        assert! {
            matches!{
                &ca.ce, ClassExpression::ObjectMinCardinality{n:_, ope:_, bce:_}
            }
        };
    }

    #[test]
    fn type_individual_datatype_unqualified() {
        let ont_s = include_str!("../../ont/owl-xml/type-individual-datatype-unqualified.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(1, ont.i().class_assertion().count());
        let ca = ont.i().class_assertion().next().unwrap();

        assert! {
            matches!{
                &ca.ce, ClassExpression::ObjectMinCardinality{n:_, ope:_, bce:_}
            }
        };
    }

    #[test]
    fn gci_and_other_class_relations() {
        let ont_s = include_str!("../../ont/owl-xml/gci_and_other_class_relations.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().sub_class_of().count(), 1);
        let cl = ont.i().sub_class_of().next().unwrap();
        assert! {
            matches! {
                &cl.sup, ClassExpression::ObjectSomeValuesFrom{ope:_, bce:_}
            }
        }

        assert! {
            matches! {
                &cl.sub, ClassExpression::ObjectSomeValuesFrom{ope:_, bce:_}
            }
        }
    }

    #[test]
    fn swrl_basic() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_basic.owx");

        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        dbg!(&ont);
        assert_eq!(ont.i().rule().count(), 1);

        let rule = ont.i().rule().next().unwrap();
        let b = Build::new_rc();
        assert_eq! {
            rule,
            &Rule{
                head:vec![Atom::ClassAtom {
                    pred: ClassExpression::Class(b.class("http://www.example.com/iri#B")),
                    arg: IArgument::Variable(b.iri("http://www.example.com/iri#x").into())
                }],
                body:vec![
                    Atom::ClassAtom {
                        pred: ClassExpression::Class(b.class("http://www.example.com/iri#A")),
                        arg: IArgument::Variable(b.iri("http://www.example.com/iri#x").into())
                    }]
            }
        }
    }

    #[test]
    fn swrl_two_variables() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_two_variables.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let rule = ont.i().rule().next().unwrap();
        assert_eq!(2, rule.head.len());
    }

    #[test]
    fn swrl_class_expression() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_class_expression.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let rule = ont.i().rule().next().unwrap();
        assert! {
            matches!{
                rule.head[0],
                Atom::ClassAtom{pred:ClassExpression::ObjectIntersectionOf(_), arg:_}
            }
        };
    }

    #[test]
    fn swrl_object_property() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_object_property_atom.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let rule = ont.i().rule().next().unwrap();
        assert!(matches!(rule.head[0], Atom::ObjectPropertyAtom { .. }));
    }

    #[test]
    fn swrl_literal() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_literal.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let rule = ont.i().rule().next().unwrap();
        if let Atom::DataPropertyAtom {
            args: (_, ref darg),
            ..
        } = rule.head[0]
        {
            assert! {
                matches!{
                    darg,
                    DArgument::Literal(Literal::Simple{literal:s}) if s == "Literal String"

                }
            }
        } else {
            panic!();
        }
    }

    #[test]
    fn swrl_individual() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_individual.owx");
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        let rule = ont.i().rule().next().unwrap();
        dbg!(rule);
        assert!(matches!(
            rule.head[0],
            Atom::ClassAtom {
                arg: IArgument::Individual(Individual::Named(_)),
                ..
            }
        ));
        assert!(matches!(
            rule.body[0],
            Atom::ClassAtom {
                arg: IArgument::Individual(Individual::Anonymous(_)),
                ..
            }
        ));
    }

    #[test]
    fn swrl_different_individual() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_different_individuals.owx");

        let (_ont, _) = read_ok(&mut ont_s.as_bytes());
    }

    #[test]
    fn swrl_same_individual() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_same_individual.owx");

        let (_ont, _) = read_ok(&mut ont_s.as_bytes());
    }

    #[test]
    fn swrl_built_in() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_built_in.owx");

        let (_ont, _) = read_ok(&mut ont_s.as_bytes());
    }

    #[test]
    fn swrl_data_range() {
        let ont_s = include_str!("../../ont/owl-xml/swrl_data_range.owx");

        let (_ont, _) = read_ok(&mut ont_s.as_bytes());
    }

    #[test]
    fn family() {
        let ont_s = include_str!("../../ont/owl-xml/manual/family.owx");
        let (_, _) = read_ok(&mut ont_s.as_bytes());
    }

    #[test]
    fn does_read_terminate() {
        let empty = "".to_string();
        let r = read(&mut empty.as_bytes());

        assert!(r.is_err());
    }

    #[test]
    fn does_read_dc_terms_terminate() {
        let ont_s = include_str!("../../ont/owl-xml/manual/terms_short.owx");
        let r = read(&mut ont_s.as_bytes());

        assert!(r.is_err());
    }

    // https://github.com/phillord/horned-owl/issues/49 -- a document with no
    // `xmlns` declared anywhere (so unprefixed elements resolve to
    // `ResolveResult::Unbound`, not `Bound(OWL)`) used to be silently skipped
    // in its entirety, failing with an "Unexpected EoF" error instead of
    // being read as OWL/XML.
    #[test]
    fn missing_default_namespace_assumes_owl() {
        let ont_s = r##"<?xml version="1.0"?>
<Ontology ontologyIRI="http://example.org/tea.owl">
    <Prefix name="owl" IRI="http://www.w3.org/2002/07/owl#"/>
    <Declaration>
        <Class IRI="Tea"/>
    </Declaration>
</Ontology>"##;
        let (ont, _) = read_ok(&mut ont_s.as_bytes());

        assert_eq!(ont.i().declare_class().count(), 1);
    }

    // An explicit but undeclared prefix is a genuine error, not an omission
    // -- it should not be assumed to be OWL the way a fully-unbound
    // (no-xmlns-at-all) element is.
    #[test]
    fn unknown_prefix_is_still_an_error() {
        let ont_s = r##"<?xml version="1.0"?>
<foo:Ontology xmlns:foo="http://example.com/not-owl#" ontologyIRI="http://example.org/tea.owl">
    <foo:Declaration>
        <foo:Class IRI="Tea"/>
    </foo:Declaration>
</foo:Ontology>"##;
        let r = read(&mut ont_s.as_bytes());

        assert!(r.is_err(), "Expected a parse error, got {r:?}");
    }

    // https://github.com/phillord/horned-owl/issues/72 -- stray free text
    // between elements was silently dropped instead of being rejected.
    const BROKEN_OWX: &str = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     ontologyIRI="http://www.example.com/iri">
    I am broken
    <Declaration>
        <Class IRI="#C"/>
    </Declaration>
</Ontology>"##;

    #[test]
    fn stray_text_is_rejected_by_default() {
        let r: Result<
            (
                ComponentMappedOntology<RcStr, RcAnnotatedComponent>,
                PrefixMapping,
            ),
            HornedError,
        > = super::read(&mut BROKEN_OWX.as_bytes(), Default::default());

        assert!(r.is_err(), "Expected a parse error, got {r:?}");
    }

    // Regression test for #22: parse errors in the OWX reader should carry a
    // byte position, not Location::Unknown.
    #[test]
    fn parse_error_carries_position() {
        let r: Result<
            (
                ComponentMappedOntology<RcStr, RcAnnotatedComponent>,
                PrefixMapping,
            ),
            HornedError,
        > = super::read(&mut BROKEN_OWX.as_bytes(), Default::default());

        match r {
            Err(HornedError::ValidityError(_, location)) => {
                assert!(
                    !matches!(location, crate::error::Location::Unknown),
                    "expected a byte position in the error location, got Unknown"
                );
            }
            other => panic!("expected a ValidityError, got {other:?}"),
        }
    }

    #[test]
    fn stray_text_is_ignored_in_lax_mode() {
        let config = ParserConfiguration {
            lax: true,
            ..Default::default()
        };
        let r: Result<
            (
                ComponentMappedOntology<RcStr, RcAnnotatedComponent>,
                PrefixMapping,
            ),
            HornedError,
        > = super::read(&mut BROKEN_OWX.as_bytes(), config);

        assert!(r.is_ok(), "Expected ontology, got failure: {:?}", r.err());
    }

    #[test]
    fn string_literal_with_language_in_lax_mode() {
        let owx = r#"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#" ontologyIRI="http://example.org/l">
    <AnnotationAssertion><AnnotationProperty IRI="http://example.org/l#p"/><IRI>http://example.org/l#a</IRI><Literal datatypeIRI="http://www.w3.org/2001/XMLSchema#string" xml:lang="fr">y</Literal></AnnotationAssertion>
</Ontology>"#;
        for lax in [false, true] {
            let config = ParserConfiguration {
                lax,
                ..Default::default()
            };
            let r: Result<(SetOntology<RcStr>, PrefixMapping), HornedError> =
                super::read(&mut owx.as_bytes(), config);
            if !lax {
                assert!(r.is_err());
                continue;
            }
            let (ont, _) = r.unwrap();
            let expected = AnnotationValue::Literal(Literal::Simple {
                literal: "y".to_string(),
            });
            assert!(ont.into_iter().any(|c| matches!(
                c.component,
                Component::AnnotationAssertion(a) if a.ann.av == expected
            )));
        }
    }

    // Regression test: when a <Prefix name="" IRI="...#"/> declaration is present, an
    // IRI="#local" attribute must expand to ontologyIRI + "#local", not
    // prefixIRI + "#local" (which would yield a doubled ##).
    #[test]
    fn relative_iri_with_empty_prefix_no_double_hash() {
        let owx = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     xml:base="http://ontriscal"
     ontologyIRI="http://ontriscal">
    <Prefix name="" IRI="http://ontriscal#"/>
    <Declaration>
        <Class IRI="#MyClass"/>
    </Declaration>
</Ontology>"##;
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        let dc = ont.i().declare_class().next().unwrap();
        assert_eq!(dc.0.0.to_string(), "http://ontriscal#MyClass");
    }

    // Regression test for #226: the same doubled-## bug as #212
    // (relative_iri_with_empty_prefix_no_double_hash above), but for a
    // fragment-only IRI given as <IRI>#local</IRI> *element content*
    // (e.g. an AnnotationAssertion subject) rather than an IRI="#local"
    // *attribute*. The #212 fix only covered the attribute form.
    #[test]
    fn relative_iri_element_content_with_empty_prefix_no_double_hash() {
        let owx = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     xml:base="http://ontriscal"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
     ontologyIRI="http://ontriscal">
    <Prefix name="" IRI="http://ontriscal#"/>
    <Prefix name="rdfs" IRI="http://www.w3.org/2000/01/rdf-schema#"/>
    <Declaration>
        <Class IRI="#MyClass"/>
    </Declaration>
    <AnnotationAssertion>
        <AnnotationProperty abbreviatedIRI="rdfs:comment"/>
        <IRI>#MyClass</IRI>
        <Literal>a comment</Literal>
    </AnnotationAssertion>
</Ontology>"##;
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        let assertion = ont.i().annotation_assertion().next().unwrap();
        assert_eq!(assertion.subject.to_string(), "http://ontriscal#MyClass");
    }

    // `curie` 0.1 sliced the string at a character index, so a non-ASCII
    // character before the colon expanded wrongly or panicked.
    #[test]
    fn non_ascii_prefix_is_expanded() {
        let owx = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     ontologyIRI="http://example.org/o">
    <Prefix name="é" IRI="http://example.org/e#"/>
    <Declaration>
        <Class abbreviatedIRI="é:Dog"/>
    </Declaration>
    <Declaration>
        <Class IRI="é/a:b"/>
    </Declaration>
</Ontology>"##;
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        let mut found: Vec<String> = ont.i().declare_class().map(|d| d.0.0.to_string()).collect();
        found.sort();
        assert_eq!(found, vec!["http://example.org/e#Dog", "é/a:b"]);
    }

    // Regression test for #329: general entities declared in the internal
    // DTD subset are expanded in attributes, IRI content and literals.
    #[test]
    fn dtd_entities_are_expanded() {
        let owx = r##"<?xml version="1.0"?>
<!DOCTYPE Ontology [
    <!ENTITY ex "http://example.org/dtd#" >
    <!ENTITY apos 'it&#39;s'>
    <!ENTITY % pe "ignored">
]>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
     ontologyIRI="http://example.org/dtd">
    <Declaration><Class IRI="&ex;A"/></Declaration>
    <AnnotationAssertion>
        <AnnotationProperty abbreviatedIRI="rdfs:comment"/>
        <IRI>&ex;A</IRI>
        <Literal>&apos;</Literal>
    </AnnotationAssertion>
</Ontology>"##;
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        let dc = ont.i().declare_class().next().unwrap();
        assert_eq!(dc.0.0.to_string(), "http://example.org/dtd#A");
        let aa = ont.i().annotation_assertion().next().unwrap();
        assert_eq!(aa.subject.to_string(), "http://example.org/dtd#A");
        assert_eq!(
            aa.ann.av,
            AnnotationValue::Literal(Literal::Simple {
                literal: "it's".to_string()
            })
        );
    }

    // Regression test for #239: an XML numeric character reference (e.g.
    // `&#39;` for an apostrophe) in an `IRI="..."` attribute must be
    // unescaped, not carried through raw. Real corpus ontologies (e.g.
    // APADISORDERS) use this for apostrophes in class-name fragments, like
    // `#Alzheimer&#39;s_Disease`.
    #[test]
    fn iri_attribute_unescapes_xml_entity() {
        let owx = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#" ontologyIRI="http://ex.com/o">
    <Declaration>
        <Class IRI="http://ex.com/o#Alzheimer&#39;s_Disease"/>
    </Declaration>
</Ontology>"##;
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        let dc = ont.i().declare_class().next().unwrap();
        assert_eq!(dc.0.0.to_string(), "http://ex.com/o#Alzheimer's_Disease");
    }

    // Same bug, but for the <IRI>text</IRI> *element content* form (e.g. an
    // AnnotationAssertion subject) rather than the IRI="..." attribute.
    #[test]
    fn iri_element_content_unescapes_xml_entity() {
        let owx = r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
     ontologyIRI="http://ex.com/o">
    <Declaration>
        <Class IRI="http://ex.com/o#Alzheimer's_Disease"/>
    </Declaration>
    <AnnotationAssertion>
        <AnnotationProperty abbreviatedIRI="rdfs:comment"/>
        <IRI>http://ex.com/o#Alzheimer&#39;s_Disease</IRI>
        <Literal>a comment</Literal>
    </AnnotationAssertion>
</Ontology>"##;
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        let assertion = ont.i().annotation_assertion().next().unwrap();
        assert_eq!(
            assertion.subject.to_string(),
            "http://ex.com/o#Alzheimer's_Disease"
        );
    }

    fn read_literal(body: &str) -> String {
        let owx = format!(
            r##"<?xml version="1.0"?>
<Ontology xmlns="http://www.w3.org/2002/07/owl#"
     xmlns:rdfs="http://www.w3.org/2000/01/rdf-schema#"
     ontologyIRI="http://ex.com/o">
    <AnnotationAssertion>
        <AnnotationProperty abbreviatedIRI="rdfs:comment"/>
        <IRI>http://ex.com/o#a</IRI>
        <Literal>{body}</Literal>
    </AnnotationAssertion>
</Ontology>"##
        );
        let (ont, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut owx.as_bytes(), Default::default()).unwrap();
        match &ont.i().annotation_assertion().next().unwrap().ann.av {
            AnnotationValue::Literal(Literal::Simple { literal }) => literal.clone(),
            other => panic!("unexpected {other:?}"),
        }
    }

    // Regression test for #348: CDATA content is read verbatim, ordinary
    // text around it is still unescaped.
    #[test]
    fn literal_cdata_is_not_unescaped() {
        assert_eq!(
            read_literal("before <![CDATA[CDATA with <markup> & a #. &amp;]]> &amp; after"),
            "before CDATA with <markup> & a #. &amp; & after"
        );
    }

    #[test]
    fn literal_text_is_unescaped() {
        assert_eq!(read_literal("a &lt; b &amp;&#39;"), "a < b &'");
    }

    #[test]
    fn literal_special_characters_round_trip_through_writer() {
        let literal = "a ]]> b <c> & &amp; &#39; \"d\"".to_string();
        let b = Build::new_rc();
        let mut ont = ComponentMappedOntology::<RcStr, RcAnnotatedComponent>::new_rc();
        ont.insert(AnnotationAssertion::new(
            b.iri("http://ex.com/o#a").into(),
            Annotation {
                ap: b.annotation_property("http://www.w3.org/2000/01/rdf-schema#comment"),
                av: Literal::Simple {
                    literal: literal.clone(),
                }
                .into(),
                ann: Default::default(),
            },
        ));
        let mut out = Vec::new();
        crate::io::owx::writer::write(&mut out, &ont, None).unwrap();
        let (back, _): (ComponentMappedOntology<RcStr, RcAnnotatedComponent>, _) =
            super::read(&mut out.as_slice(), Default::default()).unwrap();
        match &back.i().annotation_assertion().next().unwrap().ann.av {
            AnnotationValue::Literal(Literal::Simple { literal: l }) => assert_eq!(l, &literal),
            other => panic!("unexpected {other:?}"),
        }
    }

    #[test]
    fn plain_literal_is_expanded() {
        let doc = r##"<Ontology xmlns="http://www.w3.org/2002/07/owl#" ontologyIRI="http://e.com/o">
            <AnnotationAssertion><AnnotationProperty IRI="http://e.com/p"/><IRI>http://e.com/a</IRI>
              <Literal datatypeIRI="http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral">d@en</Literal></AnnotationAssertion>
            <AnnotationAssertion><AnnotationProperty IRI="http://e.com/p"/><IRI>http://e.com/a</IRI>
              <Literal datatypeIRI="http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral">c@</Literal></AnnotationAssertion>
            <AnnotationAssertion><AnnotationProperty IRI="http://e.com/p"/><IRI>http://e.com/a</IRI>
              <Literal datatypeIRI="http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral">x</Literal></AnnotationAssertion>
        </Ontology>"##;
        let (ont, _) = read_ok(&mut doc.as_bytes());
        let mut literals: Vec<_> = ont
            .i()
            .annotation_assertion()
            .filter_map(|a| match &a.ann.av {
                AnnotationValue::Literal(l) => Some(l.clone()),
                _ => None,
            })
            .collect();
        literals.sort();
        assert_eq!(literals, crate::model::plain_literal_fixture());
    }

    #[test]
    fn plain_literal_with_an_at_sign_is_kept() {
        let doc = r##"<Ontology xmlns="http://www.w3.org/2002/07/owl#" ontologyIRI="http://e.com/o">
            <AnnotationAssertion><AnnotationProperty IRI="http://e.com/p"/><IRI>http://e.com/a</IRI>
              <Literal datatypeIRI="http://www.w3.org/1999/02/22-rdf-syntax-ns#PlainLiteral">mail a@b.com. Thanks</Literal></AnnotationAssertion>
        </Ontology>"##;
        let (ont, _) = read_ok(&mut doc.as_bytes());
        match &ont.i().annotation_assertion().next().unwrap().ann.av {
            AnnotationValue::Literal(Literal::Datatype { literal, .. }) => {
                assert_eq!(literal, "mail a@b.com. Thanks")
            }
            other => panic!("unexpected {other:?}"),
        }
    }
}
