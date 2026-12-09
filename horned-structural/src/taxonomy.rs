//! A hierarchy of names, built from told subsumptions.

use std::collections::{BTreeSet, HashMap, HashSet};

use horned_owl::model::{ForIRI, IRI};

use crate::scc;

/// The index of the top name, in every taxonomy.
const TOP: u32 = 0;
/// The index of the bottom name, in every taxonomy.
const BOTTOM: u32 = 1;

/// A hierarchy over a set of names, with a top and a bottom: for classes,
/// `owl:Thing` and `owl:Nothing`; for properties, the top and bottom property
/// of that sort.
///
/// Names which are told to be below each other, whether by a cycle or by an
/// equivalence, form one *node* and are equivalent. Every name is below the
/// top and above the bottom, so the names in the bottom's node are
/// unsatisfiable: for a property, it can relate nothing.
///
/// Queries about a name return `None` if the name is not in the taxonomy.
#[derive(Clone, Debug)]
pub struct Taxonomy<A> {
    names: Vec<IRI<A>>,
    index: HashMap<IRI<A>, u32>,
    /// The told superiors of each name.
    told: Vec<Vec<u32>>,
    /// The node of each name.
    node_of: Vec<u32>,
    /// The names of each node.
    members: Vec<Vec<u32>>,
    /// Edges to the nodes above each node, including those to the top.
    up: Vec<Vec<u32>>,
    /// The reverse of `up`.
    down: Vec<Vec<u32>>,
}

impl<A: ForIRI> Taxonomy<A> {
    /// Is `iri` a name in this taxonomy?
    pub fn contains(&self, iri: &IRI<A>) -> bool {
        self.index.contains_key(iri)
    }

    /// The names equivalent to `iri`, including itself.
    pub fn equivalents(&self, iri: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        self.node(iri).map(|node| self.names_of([node]))
    }

    /// All names strictly above `iri`, which includes the top. For an
    /// unsatisfiable name, this is every satisfiable name.
    pub fn supers(&self, iri: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        self.node(iri)
            .map(|node| self.names_of(beyond(node, &self.up)))
    }

    /// All satisfiable names strictly below `iri`. The bottom and other
    /// unsatisfiable names are not listed; see [`Taxonomy::unsatisfiable`].
    pub fn subs(&self, iri: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        self.node(iri)
            .map(|node| self.satisfiable_names_of(beyond(node, &self.down)))
    }

    /// The names of [`Taxonomy::supers`] with nothing between them and `iri`.
    pub fn direct_supers(&self, iri: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        self.node(iri)
            .map(|node| self.names_of(self.direct_up(node)))
    }

    /// The names of [`Taxonomy::subs`] with nothing between them and `iri`.
    pub fn direct_subs(&self, iri: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        self.node(iri)
            .map(|node| self.satisfiable_names_of(self.direct_down(node)))
    }

    /// The names which `iri` is stated to be below, either directly or by an
    /// equivalence. These are as asserted: they need not be direct, and the
    /// top is only listed if it is stated.
    pub fn told_supers(&self, iri: &IRI<A>) -> Option<BTreeSet<IRI<A>>> {
        self.index.get(iri).map(|&name| {
            self.told[name as usize]
                .iter()
                .map(|&sup| self.name(sup))
                .cloned()
                .collect()
        })
    }

    /// Every stated pair `(sub, super)`, as in [`Taxonomy::told_supers`], in
    /// no particular order.
    pub fn told_pairs(&self) -> impl Iterator<Item = (&IRI<A>, &IRI<A>)> {
        self.names
            .iter()
            .zip(&self.told)
            .flat_map(move |(sub, sups)| sups.iter().map(move |&sup| (sub, self.name(sup))))
    }

    /// Every pair `(sub, super)` where `sub` is satisfiable and `super` is one
    /// of its [`Taxonomy::direct_supers`], in no particular order.
    pub fn direct_pairs(&self) -> impl Iterator<Item = (&IRI<A>, &IRI<A>)> {
        let bottom = self.bottom_node();
        (0..self.members.len() as u32)
            .filter(move |&node| node != bottom)
            .flat_map(move |node| {
                self.direct_up(node).into_iter().flat_map(move |sup| {
                    self.names_in(node).flat_map(move |sub_name| {
                        self.names_in(sup).map(move |sup_name| (sub_name, sup_name))
                    })
                })
            })
    }

    /// The nodes: each is a set of equivalent names. In no particular order.
    pub fn nodes(&self) -> impl Iterator<Item = BTreeSet<IRI<A>>> {
        (0..self.members.len() as u32).map(|node| self.names_of([node]))
    }

    /// The direct subs of the top.
    pub fn roots(&self) -> BTreeSet<IRI<A>> {
        self.satisfiable_names_of(self.direct_down(self.top_node()))
    }

    /// Is `sub` below, or equivalent to, `sup`? False if either is not in the
    /// taxonomy.
    pub fn is_below(&self, sub: &IRI<A>, sup: &IRI<A>) -> bool {
        match (self.node(sub), self.node(sup)) {
            (Some(sub), Some(sup)) => sub == sup || beyond(sub, &self.up).contains(&sup),
            _ => false,
        }
    }

    /// The unsatisfiable names, not counting the bottom itself.
    pub fn unsatisfiable(&self) -> BTreeSet<IRI<A>> {
        let mut names = self.names_of([self.bottom_node()]);
        names.remove(self.name(BOTTOM));
        names
    }

    /// Are the top and bottom equivalent?
    pub(crate) fn is_collapsed(&self) -> bool {
        self.top_node() == self.bottom_node()
    }

    fn top_node(&self) -> u32 {
        self.node_of[TOP as usize]
    }

    fn bottom_node(&self) -> u32 {
        self.node_of[BOTTOM as usize]
    }

    fn node(&self, iri: &IRI<A>) -> Option<u32> {
        self.index.get(iri).map(|&name| self.node_of[name as usize])
    }

    /// The nodes immediately above `node`.
    fn direct_up(&self, node: u32) -> Vec<u32> {
        direct(node, &self.up, self.top_node())
    }

    /// The nodes immediately below `node`.
    fn direct_down(&self, node: u32) -> Vec<u32> {
        direct(node, &self.down, self.bottom_node())
    }

    fn name(&self, name: u32) -> &IRI<A> {
        &self.names[name as usize]
    }

    fn names_in(&self, node: u32) -> impl Iterator<Item = &IRI<A>> {
        self.members[node as usize]
            .iter()
            .map(|&name| self.name(name))
    }

    fn names_of(&self, nodes: impl IntoIterator<Item = u32>) -> BTreeSet<IRI<A>> {
        nodes
            .into_iter()
            .flat_map(|node| self.names_in(node))
            .cloned()
            .collect()
    }

    fn satisfiable_names_of(&self, nodes: impl IntoIterator<Item = u32>) -> BTreeSet<IRI<A>> {
        let bottom = self.bottom_node();
        self.names_of(nodes.into_iter().filter(|&node| node != bottom))
    }
}

/// All the nodes reachable from `node` along `edges`, which have no cycles.
fn beyond(node: u32, edges: &[Vec<u32>]) -> HashSet<u32> {
    reach(edges[node as usize].iter().copied(), edges)
}

/// The nodes in `from`, and all those reachable from them along `edges`.
fn reach(from: impl IntoIterator<Item = u32>, edges: &[Vec<u32>]) -> HashSet<u32> {
    let mut seen = HashSet::new();
    let mut todo: Vec<u32> = from.into_iter().collect();
    while let Some(node) = todo.pop() {
        if seen.insert(node) {
            todo.extend(&edges[node as usize]);
        }
    }
    seen
}

/// The neighbours of `node` which cannot also be reached through another
/// neighbour. `edges` must have no cycles, and lead from every other node to
/// `end`.
fn direct(node: u32, edges: &[Vec<u32>], end: u32) -> Vec<u32> {
    let next = &edges[node as usize];
    // `end` can be reached through any other neighbour.
    let mut others: Vec<u32> = next.iter().copied().filter(|&n| n != end).collect();
    match others.len() {
        0 => next.clone(),
        // No search is needed, which keeps long chains cheap.
        1 => others,
        _ => {
            let further = reach(
                others.iter().flat_map(|&n| &edges[n as usize]).copied(),
                edges,
            );
            others.retain(|n| !further.contains(n));
            others
        }
    }
}

/// Collects names and told subsumptions, to make a [`Taxonomy`].
pub(crate) struct Builder<A> {
    names: Vec<IRI<A>>,
    index: HashMap<IRI<A>, u32>,
    told: Vec<(u32, u32)>,
}

impl<A: ForIRI> Builder<A> {
    pub(crate) fn new(top: IRI<A>, bottom: IRI<A>) -> Self {
        let mut builder = Builder {
            names: Vec::new(),
            index: HashMap::new(),
            told: Vec::new(),
        };
        builder.add(&top);
        builder.add(&bottom);
        builder
    }

    /// Add a name, if it is new, and return its index.
    pub(crate) fn add(&mut self, iri: &IRI<A>) -> u32 {
        if let Some(&name) = self.index.get(iri) {
            return name;
        }
        let name = u32::try_from(self.names.len()).expect("fewer than 2^32 names");
        self.names.push(iri.clone());
        self.index.insert(iri.clone(), name);
        name
    }

    /// State that `sub` is below `sup`.
    pub(crate) fn subsume(&mut self, sub: &IRI<A>, sup: &IRI<A>) {
        let pair = (self.add(sub), self.add(sup));
        self.told.push(pair);
    }

    /// State that all of `names` are equivalent.
    pub(crate) fn equivalent(&mut self, names: &[&IRI<A>]) {
        for &sub in names {
            for &sup in names {
                self.subsume(sub, sup);
            }
        }
    }

    pub(crate) fn build(self) -> Taxonomy<A> {
        let mut told = vec![Vec::new(); self.names.len()];
        for (sub, sup) in self.told {
            if sub != sup {
                told[sub as usize].push(sup);
            }
        }
        told.iter_mut().for_each(sort_dedup);

        // Add what is implicit: everything is below the top and above the
        // bottom.
        let mut graph = told.clone();
        graph.iter_mut().for_each(|sups| sups.push(TOP));
        graph[BOTTOM as usize] = (0..self.names.len() as u32).collect();

        let (node_of, count) = scc::components(&graph);
        let mut members = vec![Vec::new(); count];
        let mut up = vec![Vec::new(); count];
        let mut down = vec![Vec::new(); count];
        for (name, sups) in graph.iter().enumerate() {
            let node = node_of[name];
            members[node as usize].push(name as u32);
            let above = sups.iter().map(|&sup| node_of[sup as usize]);
            up[node as usize].extend(above.filter(|&other| other != node));
        }
        up.iter_mut().for_each(sort_dedup);
        for (node, above) in up.iter().enumerate() {
            for &other in above {
                down[other as usize].push(node as u32);
            }
        }

        Taxonomy {
            names: self.names,
            index: self.index,
            told,
            node_of,
            members,
            up,
            down,
        }
    }
}

fn sort_dedup(v: &mut Vec<u32>) {
    v.sort_unstable();
    v.dedup();
}
