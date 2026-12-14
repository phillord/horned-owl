Version 7.1.0
=============

Lax mode reads much more of what the OWL API accepts, and reasoning over
the stated hierarchies arrives in a new crate, `horned-structural`.

Features:
- `horned-structural`, a new crate, gives the class and property
  hierarchies that an ontology states.
- `lax` mode, previously ignored by the Functional and Manchester Syntax
  readers, now takes many of the forms that the OWL API does.
- Lax RDF/XML, Turtle and OWL/XML reading accepts more, including empty
  keys and reifications with no base triple.
- The RDF reader reads more forms in both modes, including annotated keys
  and disjoint unions, and the OWL 1 forms for data ranges.
- Add `is_absolute_iri` and `IRI::is_absolute`.

Changes:
- The RDF reader no longer reports an unreferenced class expression as
  incomplete.
- Strict RDF writing drops a `HasKey` with no properties, which is invalid.

Fixes:
- The RDF/XML writer no longer hangs on a cycle of blank nodes.
- Literals containing newlines, carriage returns or tabs survive RDF/XML.
- The writers no longer panic on an empty key or list, and the Functional
  and Manchester Syntax writers keep the annotations of `HasKey`.
- The OWL/XML reader no longer panics on a non-ASCII prefix.

Contributors:
- Phillip Lord


Version 7.0.0
=============

Annotations are now held in `AnnotationSet` rather than `BTreeSet`, and
several readers give different, more correct, results, hence a major
version.

Features:
- The RDF reader reads anonymous individuals in assertions.
- The RDF reader's `lax` mode takes evidence for the kind of a property
  from the whole imports closure.
- The `horned` tools accept IRIs as input, and use an XML catalog, given
  by `--catalog` or found beside the input.
- `horned reason` runs `horned-reason`, from the `horned-reasoner-bin`
  crate, once that is installed.
- The streaming OBO writer accepts header lines at any point in the
  stream.
- Reading RDF, and holding unannotated components, takes less memory.

Changes:
- `AnnotatedComponent::ann` and `Annotation::ann` are an
  `AnnotationSet`. `VisitMut::visit_annotation_vec` is now
  `visit_annotation_set`.
- `IterableOntologyIndex` no longer has an `Iter` type.
- `localize_iri_favored` returns an `Option`.
- `HornedError` gains `InDocument`, for errors in an imported document.
- An anonymous ontology with no version IRI is read without an
  `OntologyID`.
- Anonymous individual labels no longer include `_:`.
- `xsd:string` and `rdf:PlainLiteral` literals are read as simple or
  language literals.
- Relative IRIs in OWL/XML are resolved against `xml:base`.
- Strict RDF reading leaves one-member n-ary axioms unparsed.
- The Functional and Manchester Syntax readers fail on nesting deeper
  than 128 levels.
- `omn!` and `ofn!` check their syntax with the `nom` readers, so some
  errors now arrive at compile time.
- `horned-profile` rejects more ontologies in EL, QL, RL and DL.
- `horned-catalog` moves to `quick-xml` 0.41, which changes its error
  type.

Fixes:
- Many RDF reader and writer fixes, including losses and panics on blank
  nodes, collections, SWRL rules and annotations.
- Cyclic imports no longer overflow the stack.
- Many OBO writer fixes, so that more annotations survive a round trip.
- The Functional and Manchester Syntax readers know the predefined
  prefixes.
- OWL/XML empty elements, CDATA and CURIEs are handled correctly.

Contributors:
- Phillip Lord
- Robin Nolte


Version 6.0.0
=============

The OFN, Manchester and OBO readers are now written with `nom`, and
the original `pest` readers have moved out to a new crate,
`horned-pest`, hence a major version.

Features:
- The OFN, Manchester and OBO readers can stream, reading one
  component at a time.
- Streaming writers for Manchester and OBO, alongside the existing
  OFN one.
- The RDF reader's `lax` mode infers the kind of a property from how it
  is used.

Changes:
- `horned-owl` no longer depends on `pest`. The `pest` readers, with
  their `Rule` enums and grammars, are in `horned-pest`, which is
  deprecated in favour of the `nom` readers; it requires `pest` 2.9.7.
- The `nom` readers are now `io::{ofn,omn,obo}::reader`.
- `horned-macro` checks its syntax with `horned-pest`.

Fixes:
- Many Manchester and OBO writer fixes, including the order of data
  property and datatype frames.


Version 5.0.0
=============

Many parser fixes since 4.0.0, plus a few interface changes to the
readers, hence a major version.

Features:
- The import closure follows imports in any format, and the `horned`
  tools gain `--imports`.
- `horned-bin` reads OML, and gains `horned-oml2owl` and
  `horned-owl2oml`.
- The RDF reader's `lax` mode is more lenient.
- The RDF reader reads `owl:AllDisjointProperties`.

Changes:
- `finish_parse` takes imports as declaration indexes.
- `ClosureOntologyParser` moves to `io::closure_reader`;
  `io::rdf::closure_reader::{read, read_to_closure}` are deprecated.
- `ResourceType` and `ParserOutput` gain OML variants.
- `OWL` gains `AllDisjointClasses`, which shifts the discriminants.
- The OBO lexer `Rule` enum changes.
- The RDF reader keeps axioms that differ only in their annotations
  as separate axioms, as the OWL 2 structural specification requires
  and as the other readers already do. Previously it folded them
  together, so the result depended on triple order.
- `RDFOntology` no longer requires `LogicallyEqualIndex`, and
  `ConcreteRDFOntology` no longer carries it. The `logically_equal`
  module remains as a library tool.
- A property typed as both a data and an object property is read as a
  data property.

Fixes:
- Many OBO reader and writer fixes.
- The RDF/XML writer no longer loses pairs of an `AllDisjointClasses`
  with three or more members.
- The RDF/XML writer keeps the `rdf:nodeID` of untyped blank nodes
  referenced more than once, so shared lists, and the annotated
  property chains that use them, survive a round trip.


Contributor:
- Phillip Lord


Version 4.0.0
=============

This version makes a major change to the reader/writer interface. In
addition to providing as much regularity as possible, it also adds the
abstract ability to stream ontologies, by simply including prefixes
into an Iterator interface.

Features:
- Streaming read/write via a new `StreamComponent`/`StreamOntology`
  interface: OWL/XML gains both `read_to_stream` and `write_stream`;
  RDF/XML and Functional Syntax gain `write_stream` only (their
  readers still need the whole document before any axiom can be
  produced); Manchester and OBO gain neither (their writers need the
  whole axiom set to group into frames/stanzas regardless of how the
  input arrives).

Changes:
- `read`/`write` are now consistent in shape across every format:
  `read(bufread, config) -> (O, ...)`, `write(w, &ComponentMappedOntology, mapping)`.
- `read_with_build` is removed from every format; share a `Build`
  across parses via `ParserConfiguration`'s `build` field instead.
- The RDF/XML writer gained a `mapping: Option<&PrefixMapping>`
  parameter, matching every other format.
- The RDF/XML reader is now generic over the IRI backing type, rather
  than fixed to `RcStr`.
- Functional Syntax and OBO's readers now borrow their input
  (`&mut R`) instead of consuming it, matching OWL/XML and RDF/XML.
- Fixed `Import`/`OntologyAnnotation` ordering in OWL/XML output.


Contributor:
- Phillip Lord


Version 3.0.0
=============

Features:
- OBO 1.4 format support: a lenient-by-default reader and a
  read/write-round-tripping writer
- `horned-catalog`: OASIS XML Catalog support for resolving imports to
  local, relocated files.
- `horned-macro`: write Manchester and Functional Syntax directly in
  Rust source via `omn!`/`ofn!` macros.
- `horned-profile`: OWL 2 EL/QL/RL/DL profile conformance checking
  both library and CLI support.
- The RDF/XML reader now understands OWL 1 constructs

Enhancements:
- OWL/XML, Manchester, and Functional Syntax writers now prefer the
  longest (most specific) matching prefix when abbreviating IRIs
- The RDF writer gained a `lax`/`strict` configuration for
  spec-invalid degenerate axioms (e.g. a single-member
  `DifferentIndividuals`), matching real-world OWL API output in lax
  mode (the default) while allowing strict mode to reject them.
- The OFN writer now degrades a single-operand
  `ObjectIntersectionOf`/`ObjectUnionOf` to its bare operand rather
  than emitting unparseable syntax.
- The `Ontology` interface is now used more widely replacing `SetOntolgy`
- `horned` CLI exit-code semantics, including the parse-vs-validate
  incomplete-parse distinction, are now documented.
- Added `CITATION.cff` and `MAINTAINERS.md`.

Bugs:
- Fixed several RDF/XML and OWL/XML writer/reader issues found via
  round-trip testing against a real-world ontology corpus.
- RDF/XML and Functional Syntax writers now percent-encode characters
  that are invalid in an IRI, so ontologies containing them can be
  written and re-read without data loss.

Contributors:
- Phillip Lord
- Michel Dumontier
- Konrad Höffner



Version 2.1.0
=============

Features:
- New `--input-format` CLI option, with automatic content-sniffing as
  a fallback when a file's extension doesn't indicate its format.
- The `horned` CLI gained `--lax`, `--remote-body-limit`, and
  `--local-only` (guarantees no network access) as global options.
- `Ontology` now guarantees an `Iterator` which was previously by
  convention.
- pretty_rdf is now bundled directly as the `horned-pretty-rdf`
  workspace subcrate (previously a separate crate).

Enhancements:
- `horned-bin` binaries now report the horned-owl version they were
  compiled against in `--version` output.
- `ureq` updated to 3.3.0, with a configurable remote body size limit.
- OWL/XML reader errors now report byte positions.

Bugs:
- Several RDF/XML round-trip panics fixed (duplicate annotations,
  single-member DifferentIndividuals, malformed input now errors
  instead of panicking).
- `rdfs:Class` is now recognised in the RDFS vocabulary, fixing
  mis-parsing of RDFS-only ontologies (e.g. GEXO) as spurious class
  assertions.
- Fixed doubled-hash IRIs when an empty prefix ends with '#' in the
  OWL/XML reader.
- Unqualified `owl:minCardinality`/`owl:maxCardinality` now dispatch
  correctly on the property's declared kind.
- Stray text in OWL/XML input is now rejected by default (opt out with
  the new `lax` flag).

Contributors:
- Phillip Lord



Version 2.0.0
=============

Features:
- Manchester Syntax is now supported

Enhancements:
- The ForIRI interface has been updated to avoid an allocation which
  results in 5-10% performance gains.
- Other performance enchancements, including several in pretty_rdf.

Contributors:
- Michel Dumontier
- Phillip Lord
- Jim Balhoff



Version 1.4.0
=============

Last release was not fully complete

Version 1.3.0
=============

Features:
 - The RDF parser has been substantially re-written, and the
   mechanisms that it uses for distinguish properties changed, meaning
   it now has a more meaningful "lax" mode which will parse more ontologies.
 - The Rio dependency has been replaced by oxrdfio and all RDF output
   formats that it provides are now supported.
 - XML and RDF writer interface has been updated to return the Write instance.

Bugs:
 - The test suite is now more extensive and will reparse output from
   Horned-OWL with the OWL API to test for errors.
 - Lots of `todo!` statements have been removed.

Version 1.2.0
=============

Features:
 - The resolution mechanism for imported ontologies now supports the OWL2 versioning mechanism.
 - Rust edition has been upgraded to 2024

Bugs:
 - Punning now works in all syntaxes
 - Some error handling improvements

Version 1.1.0
=============

Features

  - Adds horned-validate
  - Many small interface extensions
  - IRI::is allows comparison between different generic IRIs

Bugs
  - Non deterministic parsing in RDF
  - Make more indexes usable cross thread

Version 1.0.0
=============

This release brings Horned-OWL to a first stable release.

Notable additions include:
  - Support for SWRL rules
  - Addition of Functional Syntax parser/renderer

There is now documentation for all modules. Code has been regularized.

Version 0.15.0
==============

This release adds nothing but breaks all the interfaces!

Ontologies are not an iterator of Components, rather than axioms. This
regularizes the way that OntologyID and DocIRIs are treated -- this
has the subsidary advantage that DocIRIs should work better now. The
main purpose, though, it to pave the way for support of SWRL rules.

Version 0.14.0
==============

All commands have now been moved to their own crate. This will all
library uses to have access to a slighly smaller binary with fewer
dependencies.

Version 0.13.0
==============

This release includes a lot of clean ups, including many version
bumps.

RDF parsing now has better location reporting for errors.

Version 0.12.0
==============

The core data model has been updated to make `IRI` generic. This
resolves a long standing problem that Horned-OWL was a single threaded
library. This has also meant that `SetOntology` has now been rewritten
to use `SetIndex`.

A general purpose visitor library has been added. At some point, we
should use them for rendering, but for now, an IRIMappedIndex has been
written.

A closure parser has been added for RDF, as it is often necessary to
parse the whole import closure to make a complete RDF parse.

Updated error handling to use a single unified hierarchy.

Many type aliases are now new types meaning that defaults work better.

Parsing of GCIs has now been fixed for RDF/XML.

The methods for retrieving axioms for axiom kinds and for IRIs in the
`AxiomMappedIndex` and the `IRIMappedIndex` have been renamed to disambiguate
them - as `axiom_for_kind` and `axiom_for_iri` respectively.


Version 0.11.0
==============

This release includes a new command `horned` which multiplexes all the
other commands. Thanks for Filippo De Bortoli for this addition.

There has been one model change with the introduction of
AnnotationSubject.

There has been a significant refactoring and updating of dependencies,
particularly the removal of the `failure` crate dependency.

There have been a number of performance updates thanks to Martin Larralde.

Version 0.10.0
==============

The major change is to move the RDF parser to RIO. RDF parsing now has
preliminary support for ontologies which require knowledge from
outside the current one to parse fully.

An RDF writer has been added.

Version 0.9.0
=============

A variety of advances and fixes, including an IRI resolver and
a horned-materialize command.

Version 0.8.0
=============

The RDF parser has been made several orders of magnitude faster, by
removing quadratic updating of axioms.

Version 0.7.0
=============

`Ontology` and `MutableOntology` are now traits, allowing different
implementations. An `OntologyIndex` trait has also been introduced,
allowing composable indexing of ontologies.

More specifically:

 - a new index module has been introduced, with the `OntologyIndex`
   trait, as well as `MutableOntology` implementations supporting one,
   two (and potentially more) indexes.
 - the old concrete `Ontology` struct is now an `AxiomMappedOntology`,
   with an underlying `AxiomMappedIndex` which provides all the
   functionality.
 - A new `SetOntology` has been introduced which is the simplest (and
   hopefully fastest) implementation, simply backed by a `HashSet`. A
   `SetIndex` is also available which is composable with other
   indexes.

Version 0.6.0
=============

## Functionally complete OWL/RDF parser.

There is now a functionally complete OWL/RDF parser.

Performance is current unimpressive!
