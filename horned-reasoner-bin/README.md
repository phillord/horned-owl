# horned-reasoner-bin

Reason over an OWL ontology from the command line, as `horned-reason` or, where
[horned-bin](../horned-bin) is installed too, `horned reason`.

## Building

horned-structural is built in. rustdl and whelk-rs are built in from local checkouts, so build from a source tree that has them
beside it:

```bash
cargo build --release -p horned-reasoner-bin
```

The `oml` feature reads OML input, and the `pellet` feature adds pellet-rs:

```bash
cargo build --release -p horned-reasoner-bin --features pellet
```

**pellet-rs is AGPL-3.0, so a `horned-reason` built with `pellet` is AGPL-3.0**; without it, the
licence is LGPL-3.0. `horned reason --version` states which. `horned` itself links no reasoner.
Cargo unifies features across a build, so build a release with `-p horned-reasoner-bin` and an
explicit feature list: `--all-features`, or building it together with a package that enables
pellet, links pellet in.

## Commands

The options of `horned` for reading input, such as `--catalog` and `--local-only`, are also taken.

```bash
horned reason list
horned reason check [--reasoner NAME] [--timeout SECONDS] ont
horned reason classify [--reasoner NAME] [--timeout SECONDS] [--format tree|tsv] ont
```

`list` shows the reasoners built in. The default reasoner is the first built in of `rustdl`,
`whelk`, `pellet` and `structural`. `structural` is not a full reasoner: it reads only the class
and property hierarchies that the ontology states, so its answers are incomplete, and it does not
check consistency, so `check` gives no answer with it. Where it is used because nothing else is
built in, a warning says so. The whole `owl:imports`
closure is read, whether or not `--imports` is given, and a document in it which does not parse
completely is an error. OML input with imports is not supported.

`check` reports whether the ontology is consistent, and its unsatisfiable classes. A statement
that the reasoner cannot vouch for is marked `not verified`, and what it left out is listed on
stderr. rustdl never vouches for `consistent`.

| Exit code | `check` | `classify` |
| --- | --- | --- |
| `0` | nothing wrong found | hierarchy written |
| `1` | consistent, with unsatisfiable classes | |
| `2` | inconsistent | inconsistent |
| `3` | no answer, including bad arguments or input | the same |

`classify` writes an indented tree from `owl:Thing`, in which a class with several parents has its
subclasses listed once and is otherwise marked `(see above)`. With `--format tsv` it writes
`SubClassOf`, subclass, superclass for each direct subsumption, and `EquivalentClasses`, the name
used for a set of equivalent classes and each other member. Unsatisfiable classes are equivalent
to `owl:Nothing`.

The reasoner runs in a separate process, so a crash is reported as no answer. `--timeout` applies
to each question put to the reasoner, not to reading the input; a reasoner that does not stop
itself is stopped a few seconds later. Memory is not limited.
