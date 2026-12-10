//! A hierarchy of classes or properties, in one form for every reasoner.

use std::collections::{BTreeMap, BTreeSet};

use horned_owl::model::{ForIRI, IRI};

/// Sets of equivalent names, ordered by direct subsumption below a top.
///
/// Names equivalent to the bottom are held apart, in
/// [`unsatisfiable`](Self::unsatisfiable). Two hierarchies with the same
/// entailments are equal.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hierarchy<A> {
    top: IRI<A>,
    bottom: IRI<A>,
    /// The members of each node, keyed by the least of them.
    nodes: BTreeMap<IRI<A>, BTreeSet<IRI<A>>>,
    /// The key of the node of each member.
    node_of: BTreeMap<IRI<A>, IRI<A>>,
    /// The keys of the nodes directly above each node.
    above: BTreeMap<IRI<A>, BTreeSet<IRI<A>>>,
    unsatisfiable: BTreeSet<IRI<A>>,
}

impl<A: ForIRI> Hierarchy<A> {
    /// The hierarchy over `members` given by `subsumptions`, as (sub, super)
    /// pairs, and `unsatisfiable`.
    ///
    /// The pairs may be any set whose transitive closure is the subsumption:
    /// direct, all of them, or in between. Names found only in the pairs are
    /// members too, and whatever is below an unsatisfiable name or `bottom` is
    /// unsatisfiable.
    pub fn new(
        top: IRI<A>,
        bottom: IRI<A>,
        members: impl IntoIterator<Item = IRI<A>>,
        subsumptions: impl IntoIterator<Item = (IRI<A>, IRI<A>)>,
        unsatisfiable: impl IntoIterator<Item = IRI<A>>,
    ) -> Self {
        let mut up: BTreeMap<IRI<A>, BTreeSet<IRI<A>>> = BTreeMap::new();
        let mut down: BTreeMap<IRI<A>, BTreeSet<IRI<A>>> = BTreeMap::new();
        up.entry(top.clone()).or_default();
        for m in members {
            up.entry(m).or_default();
        }
        for (sub, sup) in subsumptions {
            down.entry(sup.clone()).or_default().insert(sub.clone());
            up.entry(sup.clone()).or_default();
            up.entry(sub).or_default().insert(sup);
        }

        let mut empty = BTreeSet::new();
        let mut todo: Vec<IRI<A>> = unsatisfiable.into_iter().collect();
        todo.push(bottom.clone());
        while let Some(x) = todo.pop() {
            if empty.insert(x.clone()) {
                todo.extend(down.get(&x).into_iter().flatten().cloned());
            }
        }
        up.retain(|x, _| !empty.contains(x));
        for (x, supers) in up.iter_mut() {
            supers.retain(|s| !empty.contains(s));
            if *x != top {
                supers.insert(top.clone());
            }
        }
        empty.remove(&bottom);

        // Everything at or above each name.
        let closure: BTreeMap<&IRI<A>, BTreeSet<&IRI<A>>> = up
            .keys()
            .map(|x| {
                let mut seen = BTreeSet::from([x]);
                let mut todo = vec![x];
                while let Some(y) = todo.pop() {
                    for s in up.get(y).into_iter().flatten() {
                        if seen.insert(s) {
                            todo.push(s);
                        }
                    }
                }
                (x, seen)
            })
            .collect();

        let mut nodes: BTreeMap<IRI<A>, BTreeSet<IRI<A>>> = BTreeMap::new();
        let mut node_of = BTreeMap::new();
        for (&x, over) in &closure {
            let key = over
                .iter()
                .copied()
                .find(|y| closure[y].contains(x))
                .unwrap_or(x);
            nodes.entry(key.clone()).or_default().insert(x.clone());
            node_of.insert(x.clone(), key.clone());
        }

        let above = nodes
            .keys()
            .map(|key| {
                let higher: BTreeSet<&IRI<A>> = closure[key]
                    .iter()
                    .map(|&y| &node_of[y])
                    .filter(|&y| y != key)
                    .collect();
                let direct = higher
                    .iter()
                    .filter(|&&y| !higher.iter().any(|&z| z != y && closure[z].contains(y)))
                    .map(|&y| y.clone())
                    .collect();
                (key.clone(), direct)
            })
            .collect();

        Hierarchy {
            top,
            bottom,
            nodes,
            node_of,
            above,
            unsatisfiable: empty,
        }
    }

    /// The sets of equivalent names, the top's included.
    pub fn nodes(&self) -> impl Iterator<Item = &BTreeSet<IRI<A>>> {
        self.nodes.values()
    }

    /// The direct subsumptions, as (sub node, super node).
    pub fn direct(&self) -> impl Iterator<Item = (&BTreeSet<IRI<A>>, &BTreeSet<IRI<A>>)> {
        self.above
            .iter()
            .flat_map(|(sub, sups)| sups.iter().map(|sup| (&self.nodes[sub], &self.nodes[sup])))
    }

    /// The names equivalent to the bottom, not counting it.
    pub fn unsatisfiable(&self) -> &BTreeSet<IRI<A>> {
        &self.unsatisfiable
    }

    /// `name` and the names equivalent to it, or `None` if it is unsatisfiable
    /// or not in the hierarchy.
    pub fn equivalents(&self, name: &IRI<A>) -> Option<&BTreeSet<IRI<A>>> {
        self.node_of.get(name).map(|key| &self.nodes[key])
    }

    /// The names of the nodes directly above that of `name`.
    pub fn direct_supers(&self, name: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        let key = self.node_of.get(name)?;
        Some(
            self.above[key]
                .iter()
                .flat_map(|k| self.nodes[k].iter().cloned())
                .collect(),
        )
    }

    /// Does the hierarchy have `sub` below, or equivalent to, `sup`?
    pub fn is_below(&self, sub: &IRI<A>, sup: &IRI<A>) -> bool {
        if sub == sup || *sub == self.bottom || self.unsatisfiable.contains(sub) {
            return true;
        }
        let top = &self.node_of[&self.top];
        let to = if *sup == self.top {
            Some(top)
        } else {
            self.node_of.get(sup)
        };
        let Some(to) = to else {
            return false;
        };
        if to == top {
            return true;
        }
        let Some(from) = self.node_of.get(sub) else {
            return false;
        };
        let mut seen = BTreeSet::new();
        let mut todo = vec![from];
        while let Some(key) = todo.pop() {
            if key == to {
                return true;
            }
            if seen.insert(key) {
                todo.extend(&self.above[key]);
            }
        }
        false
    }
}

#[cfg(test)]
mod tests {
    use horned_owl::model::{Build, RcStr};

    use super::*;

    fn hierarchy(pairs: &[(&str, &str)], unsat: &[&str]) -> Hierarchy<RcStr> {
        let build = Build::<RcStr>::new();
        let iri = |s: &str| build.iri(s);
        Hierarchy::new(
            iri("top"),
            iri("bottom"),
            [],
            pairs.iter().map(|(a, b)| (iri(a), iri(b))),
            unsat.iter().map(|a| iri(a)),
        )
    }

    fn names(set: &BTreeSet<IRI<RcStr>>) -> Vec<&str> {
        set.iter().map(|i| i.as_ref()).collect()
    }

    #[test]
    fn redundant_pairs_do_not_matter() {
        let direct = hierarchy(&[("a", "b"), ("b", "c")], &[]);
        let all = hierarchy(&[("a", "b"), ("b", "c"), ("a", "c"), ("c", "top")], &[]);
        assert_eq!(direct, all);
        let a = Build::<RcStr>::new().iri("a");
        assert_eq!(names(&direct.direct_supers(&a).unwrap()), ["b"]);
    }

    #[test]
    fn cycles_make_one_node() {
        let h = hierarchy(&[("b", "a"), ("a", "c"), ("c", "b"), ("c", "d")], &[]);
        let build = Build::<RcStr>::new();
        assert_eq!(
            names(h.equivalents(&build.iri("c")).unwrap()),
            ["a", "b", "c"]
        );
        assert_eq!(names(&h.direct_supers(&build.iri("a")).unwrap()), ["d"]);
    }

    #[test]
    fn below_unsatisfiable_is_unsatisfiable() {
        let h = hierarchy(&[("a", "b"), ("c", "bottom"), ("d", "a")], &["b"]);
        assert_eq!(names(h.unsatisfiable()), ["a", "b", "c", "d"]);
        assert_eq!(h.nodes().count(), 1);
    }

    #[test]
    fn a_name_equivalent_to_top_is_above_everything() {
        let h = hierarchy(&[("top", "t"), ("a", "b")], &[]);
        let build = Build::<RcStr>::new();
        assert!(h.is_below(&build.iri("a"), &build.iri("t")));
        assert!(h.is_below(&build.iri("unknown"), &build.iri("t")));
        assert!(!h.is_below(&build.iri("t"), &build.iri("a")));
        assert_eq!(
            names(&h.direct_supers(&build.iri("b")).unwrap()),
            ["t", "top"]
        );
    }
}
