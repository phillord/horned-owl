# horned-structural

A structural OWL reasoner, built on
[horned-owl](https://github.com/phillord/horned-owl). It gives the class,
object property and data property hierarchies that an ontology states, closed
under transitivity. It is sound but far from complete: it reads only the axioms
listed below, and counts the rest.

## Usage

```rust
use horned_owl::io::{ParserConfiguration, ofn};
use horned_owl::model::{Build, ComponentKind, RcStr};
use horned_owl::ontology::set::SetOntology;
use horned_structural::Structural;

let source = "
    Prefix(:=<http://example.com/>)
    Ontology(
        SubClassOf(:Cat :Mammal)
        SubClassOf(:Mammal :Animal)
        SubClassOf(:Cat ObjectSomeValuesFrom(:has :Tail))
    )";
let build = Build::new_rc();
let (ontology, _): (SetOntology<RcStr>, _) =
    ofn::reader::read(&mut source.as_bytes(), ParserConfiguration::new(&build)).unwrap();

let reasoner = Structural::from_ontology(&ontology);
let classes = reasoner.classes();
let cat = build.iri("http://example.com/Cat");
let animal = build.iri("http://example.com/Animal");

assert!(classes.is_below(&cat, &animal));
// Mammal, Animal and owl:Thing.
assert_eq!(classes.supers(&cat).unwrap().len(), 3);

// The class expression was not used, so there may be more to find.
assert!(!reasoner.report().is_complete());
assert_eq!(reasoner.report().ignored()[&ComponentKind::SubClassOf], 1);
```

The reasoner is a snapshot: after the ontology changes, build a new one.

## What it reads

There are three hierarchies, each over its top, its bottom, and every name of
its sort which the ontology mentions, declared or not.

| hierarchy | top and bottom | used | ignored, and counted |
|---|---|---|---|
| classes | `owl:Thing`, `owl:Nothing` | `SubClassOf` between named classes; `EquivalentClasses` between the named members | `SubClassOf` with a class expression on either side; the class expressions of `EquivalentClasses` |
| object properties | `owl:topObjectProperty`, `owl:bottomObjectProperty` | `SubObjectPropertyOf` between two named properties, or between two inverses (`inverse P` below `inverse Q` means `P` below `Q`); `EquivalentObjectProperties` between the named members, and between the inverted ones | property chains; an inverse on one side only; a mix of inverses and named properties in an equivalence |
| data properties | `owl:topDataProperty`, `owl:bottomDataProperty` | `SubDataPropertyOf`; `EquivalentDataProperties` | |

Every other logical axiom is ignored and counted: disjointness, domains and
ranges, property characteristics, `InverseObjectProperties`, keys, datatype
definitions, assertions about individuals and rules. So is `Import`: imports
are not followed, and the `Import` is counted even if you pass in the imported
axioms too. Declarations, annotations and the axioms about annotation
properties have no logical meaning, and are not counted.

## What it answers

Each hierarchy is a `Taxonomy`. Names which are below each other, by a cycle or
an equivalence, are equivalent. A name equivalent to the bottom is
*unsatisfiable*.

| query | answer |
|---|---|
| `contains` | is the name in this hierarchy? |
| `equivalents` | the names equivalent to it, itself included |
| `supers` | every name strictly above it, the top included |
| `subs` | every satisfiable name strictly below it |
| `direct_supers`, `direct_subs` | those of `supers` and `subs` with nothing between |
| `roots` | the direct subs of the top |
| `is_below` | is one name below, or equivalent to, another? |
| `unsatisfiable` | the unsatisfiable names, the bottom not counted |
| `told_supers`, `told_pairs` | what is stated, without closure |
| `direct_pairs`, `nodes` | the whole direct hierarchy, and the sets of equivalent names |

A query about a name which is not in the hierarchy gives `None`, or `false` from
`is_below`. `Structural::told_inconsistent` says whether the axioms put the top
of any of the three hierarchies below its bottom, such as `owl:Thing` below
`owl:Nothing`.

## When an answer may be incomplete

Every subsumption, equivalence and unsatisfiability reported follows from the
ontology. What is *not* reported may still follow, so directness and roots hold
only for what was read.

`Structural::report` says what was left out: `ignored` counts, by kind, the
axioms not used in full, and `is_complete` is true if there are none. Then
nothing is missing from the hierarchies of a consistent ontology.

An inconsistent ontology entails every subsumption. The hierarchies do not show
this: a top below its bottom collapses only its own hierarchy. `false` from
`told_inconsistent` does not show that an ontology is consistent.

## Differences from py-horned-owl

These are the intended differences from the structural reasoner of
[py-horned-owl](https://github.com/ontology-tools/py-horned-owl) 3.0.0, which
answers about classes only. Each has an example ontology.

| switch | py-horned-owl | horned-structural | example |
|---|---|---|---|
| `cycles` | A class in a stated cycle is its own sub and superclass. | The classes of a cycle are equivalent; none is its own sub or superclass. | [cycle](https://github.com/phillord/horned-owl/blob/devel/horned-structural/tests/ontologies/cycle.ofn) |
| `nothing` | `owl:Nothing`, and a class stated below it, have every declared class but `owl:Thing` as a superclass. | A class below `owl:Nothing` is unsatisfiable: it is equivalent to `owl:Nothing`, and every satisfiable class is above it. | [nothing](https://github.com/phillord/horned-owl/blob/devel/horned-structural/tests/ontologies/nothing.ofn) |
| `thing` | `owl:Thing` is a superclass only where stated, and what it is stated to be below is not followed. Its subclasses are all declared classes, `owl:Nothing` included. | `owl:Thing` is above every class not equivalent to it. `owl:Nothing` and unsatisfiable classes are never listed as subclasses. | [thing](https://github.com/phillord/horned-owl/blob/devel/horned-structural/tests/ontologies/thing.ofn) |
| `declared` | A list of "all classes" holds the declared ones. | Every class the ontology uses counts. | [undeclared](https://github.com/phillord/horned-owl/blob/devel/horned-structural/tests/ontologies/undeclared.ofn) |
| `equivalence` | `EquivalentClasses` is ignored. | Its named members are equivalent. | [equivalence](https://github.com/phillord/horned-owl/blob/devel/horned-structural/tests/ontologies/equivalence.ofn) |
| `roots` | The roots are the declared classes, but for `owl:Thing` and `owl:Nothing`, which are the subclass of no `SubClassOf`. | The roots are the direct subclasses of `owl:Thing`. | [anonymous](https://github.com/phillord/horned-owl/blob/devel/horned-structural/tests/ontologies/anonymous.ofn) |

The `py-compat` feature, for testing only, has a switch for each which copies
py-horned-owl instead.

## Development

In the [repository](https://github.com/phillord/horned-owl/tree/devel/horned-structural):

- `src/`: the `horned-structural` library.
- `gold/`: the unpublished `structural-gold` tool, for comparison with
  py-horned-owl, and `structural-time`.
- `tests/gold/`: the answers of py-horned-owl 3.0.0 about the fixtures in
  `tests/ontologies/`. After changing a fixture, run `gold/regenerate.sh`,
  which needs py-horned-owl; `cargo test` does not.

`cargo test --features py-compat` checks that with every switch on the answers
are py-horned-owl's. `structural-gold compare` writes a report of the
differences. `structural-gold corpus` makes the same comparison over a
directory of gzipped ontologies; build it with
`--release --features structural-gold/py-compat`. It needs `systemd-run`, to
limit the memory of each step.

`structural-time ONTOLOGY[.gz]`, built with
`--release -p structural-gold --bin structural-time`, times reading, building,
the direct hierarchy and 1000 queries of each kind, and measures the heap used
by the reasoner.

## Licence

LGPL-3.0; see `COPYING` and `COPYING.lesser`.
