//! The class answers of py-horned-owl 3.0.0's structural reasoner, for testing
//! against it. This module is only there with the `py-compat` feature, and is
//! not for other use.
//!
//! Where horned-structural differs from py-horned-owl on purpose, there is a
//! switch in [`Compat`] which restores py-horned-owl's behaviour. With every
//! switch on, [`PyClasses`] answers as py-horned-owl does; with every switch
//! off, as [`Structural::classes`](crate::Structural::classes) does.
//!
//! As py-horned-owl does, a traversal visits what is next in IRI order and
//! does not return to a class it has found. With the `nothing` or `thing`
//! switch on, `owl:Nothing` or `owl:Thing` adds the list of all classes
//! without looking beyond them, so what is above or below a listed class is
//! only found if the class was visited first: the answers depend on how the
//! classes are named.

use std::collections::{BTreeMap, BTreeSet};

use horned_owl::model::{
    AnnotatedComponent, Build, Class, ClassExpression, Component, DeclareClass, EquivalentClasses,
    ForIRI, IRI, SubClassOf,
};
use horned_owl::visitor::immutable::{Visit, Walk};
use horned_owl::vocab::OWL;

use crate::collect::named_class;

type Names<A> = BTreeSet<IRI<A>>;
type Edges<A> = BTreeMap<IRI<A>, Names<A>>;

/// Which of py-horned-owl's behaviours to copy. Each field is one difference,
/// and none is set by default.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct Compat {
    /// A class in a stated cycle is its own sub and super.
    pub cycles: bool,
    /// The supers of `owl:Nothing`, and so of a class below it, are all
    /// classes, and such a class is not otherwise unsatisfiable.
    pub nothing: bool,
    /// `owl:Thing` is a super only where stated, its own stated supers
    /// are not followed, and its subs are all classes, `owl:Nothing` included.
    pub thing: bool,
    /// "All classes" are the declared ones, not all those used.
    pub declared: bool,
    /// `EquivalentClasses` is ignored.
    pub equivalence: bool,
    /// The roots are the classes which are the sub of no `SubClassOf`.
    pub roots: bool,
}

impl Compat {
    /// The names of the switches.
    pub const SWITCHES: [&str; 6] =
        ["cycles", "nothing", "thing", "declared", "equivalence", "roots"];

    /// Every switch on.
    pub fn all() -> Self {
        let mut compat = Self::default();
        for name in Self::SWITCHES {
            *compat.switch(name).expect("a switch") = true;
        }
        compat
    }

    /// The switch of a name in [`Compat::SWITCHES`].
    pub fn switch(&mut self, name: &str) -> Option<&mut bool> {
        Some(match name {
            "cycles" => &mut self.cycles,
            "nothing" => &mut self.nothing,
            "thing" => &mut self.thing,
            "declared" => &mut self.declared,
            "equivalence" => &mut self.equivalence,
            "roots" => &mut self.roots,
            _ => return None,
        })
    }
}

/// Where a traversal goes from a class.
enum Step<'a, A> {
    /// On to each of these, and from there further.
    Follow(BTreeSet<&'a IRI<A>>),
    /// These are found, but nothing is looked for beyond them.
    List(&'a Names<A>),
}

/// The class hierarchy as py-horned-owl would give it, as far as [`Compat`]
/// says so.
///
/// Every query is a traversal of the stated axioms, so this is slow on large
/// ontologies.
pub struct PyClasses<A> {
    compat: Compat,
    thing: IRI<A>,
    nothing: IRI<A>,
    /// The stated supers of each class.
    up: Edges<A>,
    /// The stated subs of each class.
    down: Edges<A>,
    /// "All classes", other than `owl:Thing`: see [`Compat::declared`].
    all: Names<A>,
    /// The classes which are the sub of a `SubClassOf`, whatever its super.
    has_super: Names<A>,
    /// `owl:Nothing` and what is below it.
    unsatisfiable: Names<A>,
}

impl<A: ForIRI> PyClasses<A> {
    /// Read a set of components.
    pub fn new<'a>(
        components: impl IntoIterator<Item = &'a AnnotatedComponent<A>>,
        compat: Compat,
    ) -> Self
    where
        A: 'a,
    {
        let mut walk = Walk::new(Stated {
            compat,
            up: Edges::new(),
            down: Edges::new(),
            used: Names::new(),
            declared: Names::new(),
            has_super: Names::new(),
        });
        for component in components {
            walk.component(&component.component);
        }
        let stated = walk.into_visit();

        let build = Build::<A>::new();
        let thing = build.iri(OWL::Thing.as_ref());
        let mut all = if compat.declared {
            stated.declared
        } else {
            stated.used
        };
        all.remove(&thing);

        let mut classes = PyClasses {
            compat,
            thing,
            nothing: build.iri(OWL::Nothing.as_ref()),
            up: stated.up,
            down: stated.down,
            all,
            has_super: stated.has_super,
            unsatisfiable: Names::new(),
        };
        let mut unsatisfiable = classes.below(&classes.nothing);
        unsatisfiable.insert(classes.nothing.clone());
        classes.unsatisfiable = unsatisfiable;
        classes
    }

    /// The superclasses of `class`.
    pub fn supers(&self, class: &IRI<A>) -> BTreeSet<IRI<A>> {
        let mut supers = self.above(class);
        if !self.compat.cycles {
            remove_node(&mut supers, class, &self.below(class));
        }
        // An unsatisfiable class is equivalent to all the others.
        if !self.compat.nothing && self.unsatisfiable.contains(class) {
            supers.retain(|sup| !self.unsatisfiable.contains(sup));
        }
        supers
    }

    /// The subclasses of `class`.
    pub fn subs(&self, class: &IRI<A>) -> BTreeSet<IRI<A>> {
        let mut subs = self.below(class);
        if !self.compat.cycles {
            remove_node(&mut subs, class, &self.above(class));
        }
        if !self.compat.thing {
            subs.retain(|sub| !self.unsatisfiable.contains(sub));
        }
        subs
    }

    /// The root classes.
    pub fn roots(&self) -> BTreeSet<IRI<A>> {
        if self.compat.roots {
            let mut roots = &self.all - &self.has_super;
            roots.remove(&self.nothing);
            return roots;
        }

        // owl:Thing and what it is below, which all are equivalent to it.
        let mut top = self.above(&self.thing);
        top.insert(self.thing.clone());
        let is_root = |class: &&IRI<A>| {
            !self.unsatisfiable.contains(*class)
                && !top.contains(*class)
                && self
                    .above(class)
                    .iter()
                    .all(|sup| top.contains(sup) || self.above(sup).contains(*class))
        };
        self.all.iter().filter(is_root).cloned().collect()
    }

    /// Every class found above `class`, which is itself one if in a cycle.
    fn above(&self, class: &IRI<A>) -> Names<A> {
        let mut found = self.reach(class, |class| self.step_up(class));
        if !self.compat.thing && *class != self.thing {
            found.insert(self.thing.clone());
        }
        found
    }

    /// Every class found below `class`, which is itself one if in a cycle.
    fn below(&self, class: &IRI<A>) -> Names<A> {
        self.reach(class, |class| self.step_down(class))
    }

    fn step_up<'a>(&'a self, class: &IRI<A>) -> Step<'a, A> {
        let is_thing = *class == self.thing;
        let is_nothing = *class == self.nothing;
        if is_thing && self.compat.thing {
            return Step::Follow(BTreeSet::new());
        }
        if is_nothing && self.compat.nothing {
            return Step::List(&self.all);
        }

        let mut next: BTreeSet<_> = self.up.get(class).into_iter().flatten().collect();
        // owl:Nothing is below every class.
        if is_nothing {
            next.extend(&self.all);
        }
        if !is_thing && !self.compat.thing {
            next.insert(&self.thing);
        }
        Step::Follow(next)
    }

    fn step_down<'a>(&'a self, class: &IRI<A>) -> Step<'a, A> {
        let is_thing = *class == self.thing;
        if *class == self.nothing && self.compat.nothing {
            return Step::Follow(BTreeSet::new());
        }
        if is_thing && self.compat.thing {
            return Step::List(&self.all);
        }

        let mut next: BTreeSet<_> = self.down.get(class).into_iter().flatten().collect();
        // What is below owl:Nothing is below every class.
        if !self.compat.nothing {
            next.extend(self.down.get(&self.nothing).into_iter().flatten());
        }
        if is_thing {
            next.extend(&self.all);
        }
        Step::Follow(next)
    }

    /// A depth-first search, without recursion, in IRI order.
    fn reach<'a>(&'a self, from: &IRI<A>, step: impl Fn(&IRI<A>) -> Step<'a, A>) -> Names<A> {
        let mut found = Names::new();
        let mut path = Vec::new();
        let mut here = Some(from.clone());
        loop {
            if let Some(class) = here.take() {
                match step(&class) {
                    Step::Follow(next) => path.push(next.into_iter()),
                    Step::List(list) => found.extend(list.iter().cloned()),
                }
            }
            let Some(next) = path.last_mut() else {
                return found;
            };
            match next.next() {
                Some(class) => {
                    if found.insert(class.clone()) {
                        here = Some(class.clone());
                    }
                }
                None => {
                    path.pop();
                }
            }
        }
    }
}

/// Take from `found` the class asked about, and its equivalents: those which
/// are also `opposite`, that is, found in the other direction.
fn remove_node<A: ForIRI>(found: &mut Names<A>, class: &IRI<A>, opposite: &Names<A>) {
    found.retain(|other| other != class && !opposite.contains(other));
}

/// A visitor which gathers what the ontology states about classes.
struct Stated<A> {
    compat: Compat,
    up: Edges<A>,
    down: Edges<A>,
    used: Names<A>,
    declared: Names<A>,
    has_super: Names<A>,
}

impl<A: ForIRI> Stated<A> {
    fn subsume(&mut self, sub: &IRI<A>, sup: &IRI<A>) {
        self.up.entry(sub.clone()).or_default().insert(sup.clone());
        self.down
            .entry(sup.clone())
            .or_default()
            .insert(sub.clone());
    }
}

impl<A: ForIRI> Visit<A> for Stated<A> {
    fn visit_class(&mut self, class: &Class<A>) {
        self.used.insert(class.0.clone());
    }

    fn visit_component(&mut self, component: &Component<A>) {
        match component {
            Component::DeclareClass(DeclareClass(class)) => {
                self.declared.insert(class.0.clone());
            }
            Component::SubClassOf(SubClassOf {
                sub: ClassExpression::Class(sub),
                sup,
            }) => {
                self.has_super.insert(sub.0.clone());
                if let ClassExpression::Class(sup) = sup {
                    self.subsume(&sub.0, &sup.0);
                }
            }
            Component::EquivalentClasses(EquivalentClasses(members))
                if !self.compat.equivalence =>
            {
                let named = || members.iter().filter_map(named_class);
                for sub in named() {
                    for sup in named().filter(|&sup| sup != sub) {
                        self.subsume(sub, sup);
                    }
                }
            }
            _ => {}
        }
    }
}
