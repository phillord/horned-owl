Horned-Bin
==========

This is a set of command line tools built using the [horned-owl](https://github.com/phillord/horned-owl) library, providing core services for the manipulation of OWL ontologies.

### Installing

```bash
cargo install horned-bin
```

Reading OML needs the `oml` feature (`cargo install horned-bin --features oml`).

### Building

The tool suite is available as a single binary `horned`, collecting all tools as subcommands:

```bash
cargo build --release --bin horned
```

or as a collection of standalone binaries, each can be built using:

```bash
cargo build --release --bin horned-[TOOLNAME]
```

using the tools listed below.

### Reasoning

`horned reason` runs `horned-reason`, a program of its own, which must be beside `horned` or on
the path. It comes with the `horned-reasoner-bin` crate, and has its own options and exit codes.

### Running

To use one of the utilities described below, run

```bash
horned [TOOLNAME] <ARGUMENT_LIST>
```

or

```bash
horned-[TOOLNAME] <ARGUMENT_LIST>
```

using the requested arguments. For example:

```bash
horned convert --to omn --to-file pizza.omn pizza.owl
```

Input may be RDF (RDF/XML, Turtle and so on), OWL/XML, Functional Syntax, Manchester Syntax or
OBO. The `horned` binary, but not the standalone binaries, also accepts these options:

| Option | Meaning |
| --- | --- |
| `--input-format <FORMAT>` | Override format detection; `guess` detects from the content. |
| `--imports` | Also read the whole `owl:imports` closure (RDF input always does). |
| `--catalog <FILE>` | Resolve imports through this OASIS XML catalog. Wins over discovery. |
| `--no-catalog` | Do not look for a catalog beside the input. |
| `--lax` | Parse leniently. |
| `--local-only` | Never access the network. |
| `--remote-body-limit <BYTES>` | Maximum size of each remote document. |

### Catalogs

For an input that is a local file, the commands that read imports (`parse`, `validate`,
`summary`, `compare`, `convert`, `dump`, `round`, `profile`) use a `catalog-v001.xml` (the Protege
and ROBOT name) in the input's own directory, if there is one. Other names and other
directories are not searched. `--catalog <FILE>` names a catalog explicitly and replaces that
search; `--no-catalog` turns the search off. A catalog that is named or found but cannot be read
is an error. Remote inputs have no catalog unless `--catalog` is given. OML input finds its own
catalog and ignores these options, as do `materialize`, `triples` and `unparsed`.

### Description

| `TOOLNAME` | Arguments | Summary | Source file |
| ---  | ---       | ---     | ---         |
| *big*  | `n`: unsigned integer, `--format`: format | Generates an ontology containing `n` class declarations.     | [source](src/bin/horned_big.rs) |
| *compare*  | `ont-1`, `ont-2`: paths     | Compares the statistics of ontologies specified in `ont-1` and `ont-2`. | [source](src/bin/horned_compare.rs) |
| *convert*  | `ont`: path, `--to`: format, `--to-file`: path     | Converts `ont` to another format: `owx`, `ofn`, `omn`, `obo`, `owl` (RDF/XML) or another RDF syntax such as `ttl` or `nt`. | [source](src/bin/horned_convert.rs) |
| *dump*  | `ont`: path     | Parses `ont` and returns the content of the data structures created by the parser. | [source](src/bin/horned_dump.rs) |
| *materialize*  | `ont`: path     | Parses `ont`, downloading and resolving all of the ontologies imported by `ont`. | [source](src/bin/horned_materialize.rs) |
| *parse*  | `ont`: path     | Parses `ont` and exits. | [source](src/bin/horned_parse.rs) |
| *profile*  | `ont`: path, `--profile`: `dl`, `el`, `ql`, `rl` or `all`, `--short`     | Reports which OWL 2 profile(s) (EL/QL/RL/DL) `ont` conforms to. | [source](src/bin/horned_profile.rs) |
| *reason*  | those of `horned-reason` | Reasons over an ontology. Needs [`horned-reason`](#reasoning). | [source](src/bin/horned.rs) |
| *round*  | `ont`: path     | Parses `ont` and renders the obtained ontology. | [source](src/bin/horned_round.rs) |
| *summary*  | `ont`: path     | Parses `ont` and returns statistics related to the obtained ontology. | [source](src/bin/horned_summary.rs) |
| *triples*  | `ont`: path     | Parses `ont` as RDF/XML and returns the obtained triples. | [source](src/bin/horned_triples.rs) |
| *unparsed*  | `ont`: path     | Parses `ont` as an ontology written using the OWL/RDF format and shows what has not been successfully parsed. | [source](src/bin/horned_unparsed.rs) |
| *validate*  | `ont`: path     | Parses `ont` and fails if any part of it could not be parsed. | [source](src/bin/horned_validate.rs) |

### Exit codes

Every tool exits `0` on success. I/O errors, syntax errors and other failures
exit `1`, printing the error to stderr; invalid command line arguments exit
`2`.

What differs between tools is whether a **semantically incomplete parse**
also counts as failure. Some OWL/RDF/Turtle input can parse without a syntax
error yet still leave part of the model unrepresented -- e.g. leftover
triples an `AnnotatedComponent` couldn't be built from (see
[`IncompleteParse`](../src/io/rdf/reader.rs)). Whether that counts as
success or failure depends on the tool:

- **`validate`** treats an incomplete parse as failure: it prints the
  unparsed remainder and exits `1`. This is the tool to use in a script or
  CI check that needs to know an ontology parsed *completely*, not just
  that it parsed at all.
- **`parse`**, **`unparsed`**, **`dump`**, **`round`**, **`convert`**,
  **`summary`**, **`compare`**, **`materialize`**, and **`profile`** all
  exit `0` as long as parsing didn't throw a syntax/IO error, *even if*
  the resulting model is incomplete -- they discard the `IncompleteParse`
  the parser returns rather than checking it. `unparsed` (always) and
  `dump` (for RDF/XML/Turtle input, unless run with `--incomplete`/`-l` to
  suppress the full ontology dump) still *print* the unparsed remainder to
  stdout -- they just don't fail the process over it. This is deliberate,
  not an oversight: these tools' job is to show you what parsed, not to
  gate on completeness (see #135/#138, where `validate` was added
  specifically to fill that gap rather than changing `parse`'s existing
  contract, which scripts may already depend on).
- **`big`** and **`triples`** don't parse a pre-existing ontology into a
  `MutableOntology` at all (`big` only generates one; `triples` reads raw
  RDF quads directly, bypassing the axiom-building parser entirely), so
  the concept of an incomplete parse doesn't apply to them.

If you need a hard failure on incomplete parses, use `validate` rather than
relying on `parse`'s exit code -- or inspect `unparsed`'s/`dump`'s printed
output yourself if you need the incomplete remainder itself, not just a
pass/fail signal.


### IRI input

Every tool that reads an ontology accepts an `http`, `https` or `file` IRI
wherever it accepts a path. A remote document is fetched to a temporary
copy, its format detected from its content or, failing that, the IRI's
extension, and its imports are resolved by IRI. `materialize` instead saves
the document and its imports in the working directory.
