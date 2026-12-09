//! The hierarchies of the fixtures in `tests/ontologies`.

use std::collections::{BTreeMap, BTreeSet};

use horned_owl::io::ParserConfiguration;
use horned_owl::io::ofn::reader::read;
use horned_owl::model::{Build, ComponentKind, IRI, RcStr};
use horned_owl::ontology::set::SetOntology;
use horned_structural::{Structural, Taxonomy};

const OWL_NAMES: [&str; 6] = [
    "Thing",
    "Nothing",
    "topObjectProperty",
    "bottomObjectProperty",
    "topDataProperty",
    "bottomDataProperty",
];

type Query = fn(&Taxonomy<RcStr>, &IRI<RcStr>) -> Option<BTreeSet<IRI<RcStr>>>;

/// The reasoner for one fixture, with queries about one of its taxonomies over
/// short names: the local part of the IRI of an OWL top or bottom, or of an
/// `http://example.com/` IRI. Sets of names are written as space separated
/// strings, in order.
struct Fixture {
    reasoner: Structural<RcStr>,
    build: Build<RcStr>,
    view: fn(&Structural<RcStr>) -> &Taxonomy<RcStr>,
}

/// The reasoner for an OFN document, and the builder which read it.
fn read_ontology(source: &str) -> (Structural<RcStr>, Build<RcStr>) {
    let build = Build::new_rc();
    let (ontology, _): (SetOntology<RcStr>, _) =
        read(&mut source.as_bytes(), ParserConfiguration::new(&build)).unwrap();
    (Structural::from_ontology(&ontology), build)
}

fn fixture(name: &str) -> Fixture {
    let path = format!("{}/tests/ontologies/{name}.ofn", env!("CARGO_MANIFEST_DIR"));
    let (reasoner, build) = read_ontology(&std::fs::read_to_string(path).unwrap());
    Fixture {
        reasoner,
        build,
        view: Structural::classes,
    }
}

fn short(iri: &IRI<RcStr>) -> &str {
    iri.rsplit(['/', '#']).next().unwrap()
}

fn shorten(iris: BTreeSet<IRI<RcStr>>) -> String {
    let names: BTreeSet<_> = iris.iter().map(short).collect();
    Vec::from_iter(names).join(" ")
}

impl Fixture {
    fn object_properties(mut self) -> Self {
        self.view = Structural::object_properties;
        self
    }

    fn data_properties(mut self) -> Self {
        self.view = Structural::data_properties;
        self
    }

    fn taxonomy(&self) -> &Taxonomy<RcStr> {
        (self.view)(&self.reasoner)
    }

    fn iri(&self, name: &str) -> IRI<RcStr> {
        if OWL_NAMES.contains(&name) {
            self.build
                .iri(format!("http://www.w3.org/2002/07/owl#{name}"))
        } else {
            self.build.iri(format!("http://example.com/{name}"))
        }
    }

    fn ask(&self, query: Query, name: &str) -> String {
        shorten(query(self.taxonomy(), &self.iri(name)).expect("a known name"))
    }

    fn equivalents(&self, name: &str) -> String {
        self.ask(Taxonomy::equivalents, name)
    }

    fn supers(&self, name: &str) -> String {
        self.ask(Taxonomy::supers, name)
    }

    fn subs(&self, name: &str) -> String {
        self.ask(Taxonomy::subs, name)
    }

    fn direct_supers(&self, name: &str) -> String {
        self.ask(Taxonomy::direct_supers, name)
    }

    fn direct_subs(&self, name: &str) -> String {
        self.ask(Taxonomy::direct_subs, name)
    }

    fn told_supers(&self, name: &str) -> String {
        self.ask(Taxonomy::told_supers, name)
    }

    fn roots(&self) -> String {
        shorten(self.taxonomy().roots())
    }

    fn unsatisfiable(&self) -> String {
        shorten(self.taxonomy().unsatisfiable())
    }

    fn ignored(&self) -> BTreeMap<ComponentKind, usize> {
        self.reasoner.report().ignored().clone()
    }
}

#[test]
fn chain() {
    let f = fixture("chain");
    assert_eq!(f.supers("A"), "B C Thing");
    assert_eq!(f.direct_supers("A"), "B");
    assert_eq!(f.told_supers("A"), "B C");
    assert_eq!(f.subs("C"), "A B");
    assert_eq!(f.direct_subs("C"), "B");
    assert_eq!(f.roots(), "C");
    assert!(f.taxonomy().is_below(&f.iri("A"), &f.iri("C")));
    assert!(f.taxonomy().is_below(&f.iri("A"), &f.iri("A")));
    assert!(!f.taxonomy().is_below(&f.iri("C"), &f.iri("A")));
    assert!(f.reasoner.report().is_complete());
    assert!(!f.reasoner.told_inconsistent());
}

#[test]
fn unknown_names() {
    let f = fixture("chain");
    let unknown = f.iri("Z");
    assert!(!f.taxonomy().contains(&unknown));
    assert_eq!(f.taxonomy().supers(&unknown), None);
    assert_eq!(f.taxonomy().told_supers(&unknown), None);
    assert!(!f.taxonomy().is_below(&unknown, &f.iri("Thing")));
}

#[test]
fn diamond() {
    let f = fixture("diamond");
    assert_eq!(f.supers("D"), "A B C Thing");
    assert_eq!(f.direct_supers("D"), "B C");
    assert_eq!(f.direct_subs("A"), "B C");
    assert_eq!(f.direct_supers("Nothing"), "D");
    assert_eq!(f.direct_subs("D"), "");
    assert_eq!(f.taxonomy().direct_pairs().count(), 5);
    assert_eq!(f.taxonomy().told_pairs().count(), 4);
    assert_eq!(f.taxonomy().nodes().count(), 6);
}

/// A class in a cycle is not its own sub or super.
#[test]
fn cycle() {
    let f = fixture("cycle");
    assert_eq!(f.equivalents("A"), "A B");
    assert_eq!(f.subs("A"), "U");
    assert_eq!(f.supers("A"), "Thing V");
    assert_eq!(f.direct_supers("U"), "A B");
    assert_eq!(f.direct_subs("V"), "A B");
}

/// Classes below `owl:Nothing` are unsatisfiable.
#[test]
fn nothing() {
    let f = fixture("nothing");
    assert_eq!(f.unsatisfiable(), "X Y");
    assert_eq!(f.equivalents("X"), "Nothing X Y");
    assert_eq!(f.supers("X"), "A B Thing");
    assert_eq!(f.direct_supers("X"), "A");
    assert_eq!(f.subs("Thing"), "A B");
    assert_eq!(f.subs("X"), "");
    assert_eq!(f.direct_subs("A"), "");
    assert!(f.taxonomy().is_below(&f.iri("X"), &f.iri("A")));
}

/// `owl:Thing` is a super whether or not it is stated.
#[test]
fn thing() {
    let f = fixture("thing");
    assert_eq!(f.equivalents("A"), "A Thing");
    assert_eq!(f.supers("A"), "");
    assert_eq!(f.supers("D"), "A Thing");
    assert_eq!(f.told_supers("D"), "Thing");
    assert_eq!(f.subs("A"), "B D");
    assert_eq!(f.roots(), "D");
}

#[test]
fn inconsistent() {
    let f = fixture("inconsistent");
    assert!(f.reasoner.told_inconsistent());
    assert_eq!(f.unsatisfiable(), "A B Thing");
    assert_eq!(f.supers("A"), "");
    assert_eq!(f.subs("Thing"), "");
    assert_eq!(f.roots(), "");
}

/// A class need only be used.
#[test]
fn undeclared() {
    let f = fixture("undeclared");
    assert_eq!(f.subs("Thing"), "A U V W");
    assert_eq!(f.roots(), "A V W");
    assert_eq!(
        f.ignored(),
        BTreeMap::from([(ComponentKind::DisjointClasses, 1)])
    );
}

/// `EquivalentClasses` counts.
#[test]
fn equivalence() {
    let f = fixture("equivalence");
    assert_eq!(f.equivalents("C"), "C E F");
    assert_eq!(f.supers("C"), "A Thing");
    assert_eq!(f.subs("C"), "B");
    assert_eq!(f.told_supers("C"), "E F");
    assert_eq!(f.told_supers("E"), "A C F");
    assert!(f.reasoner.report().is_complete());
}

#[test]
fn anonymous() {
    let f = fixture("anonymous");
    assert_eq!(f.roots(), "A R S");
    assert_eq!(f.equivalents("S"), "S");
    assert_eq!(
        f.ignored(),
        BTreeMap::from([(ComponentKind::SubClassOf, 2), (ComponentKind::EquivalentClasses, 1),])
    );
}

#[test]
fn punning() {
    let f = fixture("punning");
    assert_eq!(f.supers("A"), "B Thing");
    assert!(!f.taxonomy().contains(&f.iri("C")));
    assert_eq!(
        f.ignored(),
        BTreeMap::from([(ComponentKind::ClassAssertion, 1)])
    );
}

/// The ontology on which py-horned-owl's behaviour was probed: cycles,
/// equivalences, roots, and `owl:Thing` and `owl:Nothing` are handled as OWL
/// says.
#[test]
fn probe() {
    let f = fixture("probe");
    assert_eq!(f.equivalents("A"), "A B");
    assert_eq!(f.subs("A"), "U");
    assert_eq!(f.supers("A"), "Thing");
    assert_eq!(f.equivalents("C"), "C E");
    assert_eq!(f.subs("C"), "");
    assert_eq!(f.supers("C"), "Thing");
    assert_eq!(f.supers("E"), "Thing");
    assert_eq!(f.unsatisfiable(), "X");
    assert_eq!(f.supers("X"), "A B C E R T Thing U");
    assert_eq!(f.subs("Thing"), "A B C E R T U");
    assert_eq!(f.supers("Nothing"), "A B C E R T Thing U");
    assert_eq!(f.roots(), "A B C E R T");
}

#[test]
fn object_properties() {
    let f = fixture("object_properties").object_properties();
    assert_eq!(f.supers("a"), "b c t topObjectProperty");
    assert_eq!(f.direct_supers("a"), "b");
    assert_eq!(f.subs("c"), "a b d");
    // From two inverses.
    assert_eq!(f.direct_supers("d"), "a");
    assert_eq!(f.equivalents("e"), "e f");
    assert_eq!(f.equivalents("g"), "g h");
    // Mixed: like with like only.
    assert_eq!(f.equivalents("i"), "i j");
    assert_eq!(f.equivalents("k"), "k");
    // One inverse, or a chain, says nothing here.
    for name in ["l", "m", "n", "o"] {
        assert_eq!(f.supers(name), "t topObjectProperty");
    }
    assert_eq!(f.unsatisfiable(), "z");
    assert_eq!(f.equivalents("t"), "t topObjectProperty");
    // Members need only be used.
    assert_eq!(f.supers("u"), "t topObjectProperty");
    assert_eq!(f.supers("v"), "t topObjectProperty");
    assert_eq!(f.roots(), "c e f g h i j k l m n o u v");
    assert!(!f.taxonomy().contains(&f.iri("C")));
    assert_eq!(
        f.ignored(),
        BTreeMap::from([
            (ComponentKind::SubObjectPropertyOf, 3),
            (ComponentKind::EquivalentObjectProperties, 1),
            (ComponentKind::InverseObjectProperties, 1),
            (ComponentKind::SubClassOf, 1),
        ])
    );
    assert!(!f.reasoner.told_inconsistent());
}

#[test]
fn data_properties() {
    let f = fixture("data_properties").data_properties();
    assert_eq!(f.supers("a"), "b c topDataProperty");
    assert_eq!(f.direct_subs("c"), "b d e");
    assert_eq!(f.equivalents("d"), "d e");
    assert_eq!(f.direct_supers("d"), "c");
    assert_eq!(f.unsatisfiable(), "z");
    assert_eq!(f.supers("u"), "topDataProperty");
    assert_eq!(f.roots(), "c u");
    assert_eq!(
        f.ignored(),
        BTreeMap::from([(ComponentKind::FunctionalDataProperty, 1)])
    );
}

/// A top property below the bottom one cannot be, as there is always an
/// individual, and a literal.
#[test]
fn inconsistent_properties() {
    for sort in ["Object", "Data"] {
        let source = format!(
            "Prefix(owl:=<http://www.w3.org/2002/07/owl#>)
             Ontology(Sub{sort}PropertyOf(owl:top{sort}Property owl:bottom{sort}Property))"
        );
        assert!(read_ontology(&source).0.told_inconsistent(), "{sort}");
    }
}

/// The three hierarchies keep to themselves, and each has a top and a bottom
/// even if nothing else.
#[test]
fn separate_hierarchies() {
    let f = fixture("data_properties");
    assert!(!f.taxonomy().contains(&f.iri("a")));
    let f = f.object_properties();
    assert!(!f.taxonomy().contains(&f.iri("a")));
    assert_eq!(f.subs("topObjectProperty"), "");
    assert_eq!(f.supers("bottomObjectProperty"), "topObjectProperty");
}
