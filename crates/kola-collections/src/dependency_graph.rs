//! Track dependencies between items and traverse them in either direction.

use std::{
    collections::{HashMap, HashSet, VecDeque, hash_map::Entry},
    fmt::{self, Debug, Display},
    hash::Hash,
};

use graphwiz::{Builder, Graph, Kind, attributes as attrs};

use crate::visit_map::{VisitMap, VisitState};

/// Error representing a dependency cycle
#[derive(Debug)]
pub struct CycleError<T>(Vec<T>);

impl<T> CycleError<T> {
    /// Create a new cycle error
    pub fn new(path: Vec<T>) -> Self {
        Self(path)
    }

    /// Get the cycle path
    pub fn path(&self) -> &[T] {
        &self.0
    }
}

impl<T: fmt::Display> fmt::Display for CycleError<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Dependency cycle detected: ")?;

        let mut iter = self.0.iter();

        if let Some(first) = iter.next() {
            write!(f, "{}", first)?;
        }

        for el in iter {
            write!(f, " -> {}", el)?;
        }

        Ok(())
    }
}

/// Nodes reached from a set of sources, with a shortest dependency chain to a source.
#[derive(Debug, Clone)]
pub struct Reach<T> {
    predecessors: HashMap<T, Predecessor<T>>,
}

/// The dependency used to reach a node in the breadth-first traversal.
#[derive(Debug, Clone, Copy)]
enum Predecessor<T> {
    Source,
    Via(T),
}

impl<T: Eq + Hash + Copy> Reach<T> {
    /// Return the chain from `item` to a source, including both endpoints.
    /// A source has a one-item chain. An unreached item yields `None`.
    pub fn chain(&self, mut item: T) -> Option<Vec<T>> {
        let mut predecessor = *self.predecessors.get(&item)?;
        let mut chain = vec![item];
        while let Predecessor::Via(next) = predecessor {
            item = next;
            chain.push(item);
            predecessor = self.predecessors[&item];
        }
        Some(chain)
    }
}

/// A directed graph of dependencies between items.
///
/// Each edge goes from an item to one of its dependencies.
#[derive(Debug, Clone)]
pub struct DependencyGraph<T> {
    /// Items needed by each item.
    forward: HashMap<T, HashSet<T>>,

    /// Items that need each item.
    reverse: HashMap<T, HashSet<T>>,
}

impl<T> Default for DependencyGraph<T> {
    fn default() -> Self {
        Self {
            forward: HashMap::default(),
            reverse: HashMap::default(),
        }
    }
}

impl<T> DependencyGraph<T> {
    /// Create a new empty dependency graph
    pub fn new() -> Self {
        Self {
            forward: HashMap::new(),
            reverse: HashMap::new(),
        }
    }
}

impl<T: Eq + Hash> DependencyGraph<T> {
    /// Get dependencies of an item
    pub fn dependencies_of(&self, item: T) -> impl Iterator<Item = &T> {
        self.forward
            .get(&item)
            .map(|deps| deps.iter())
            .into_iter()
            .flatten()
    }

    /// Get dependents of an item
    pub fn dependents_of(&self, item: T) -> impl Iterator<Item = &T> {
        self.reverse
            .get(&item)
            .map(|deps| deps.iter())
            .into_iter()
            .flatten()
    }
}

impl<T: Eq + Hash + Copy> DependencyGraph<T> {
    pub fn add_node(&mut self, item: T) {
        // Ensure the item exists in both forward and reverse maps
        self.forward.entry(item).or_default();
        self.reverse.entry(item).or_default();
    }

    /// Record that `from` depends on `to`.
    pub fn add_dependency(&mut self, from: T, to: T) {
        // Add forward dependency
        self.forward.entry(from).or_default().insert(to);

        // Add reverse dependency
        self.reverse.entry(to).or_default().insert(from);
    }

    /// Reach the sources and everything that transitively depends on them.
    /// Breadth-first traversal preserves a shortest witness even in a cyclic graph.
    pub fn dependents_closure(&self, sources: impl IntoIterator<Item = T>) -> Reach<T> {
        let mut predecessors = HashMap::new();
        let mut queue = VecDeque::new();
        for source in sources {
            if predecessors.insert(source, Predecessor::Source).is_none() {
                queue.push_back(source);
            }
        }
        while let Some(item) = queue.pop_front() {
            for &dependent in self.dependents_of(item) {
                if let Entry::Vacant(slot) = predecessors.entry(dependent) {
                    slot.insert(Predecessor::Via(item));
                    queue.push_back(dependent);
                }
            }
        }
        Reach { predecessors }
    }

    /// Order items so each dependency comes before the items that need it.
    ///
    /// The order of independent items may vary. A cyclic graph returns the
    /// path of a cycle.
    pub fn topological_sort(&self) -> Result<Vec<T>, CycleError<T>>
    where
        T: Debug,
    {
        let mut visited = VisitMap::new();
        let mut order = Vec::new();
        let mut stack = self.forward.keys().copied().collect::<Vec<_>>();
        let mut path = Vec::new();

        while let Some(item) = stack.pop() {
            match visited.get(&item) {
                VisitState::Unvisited => {
                    // Mark as visiting
                    visited.insert(item, VisitState::Visiting);
                    stack.push(item);
                    path.push(item);

                    // Visit dependencies
                    for &dep in self.dependencies_of(item) {
                        match visited.get(&dep) {
                            VisitState::Unvisited => {
                                stack.push(dep);
                            }
                            VisitState::Visiting => {
                                let start = path.iter().position(|&m| m == dep).unwrap(); // Safety: If dep is Visiting, it must also be in path
                                let mut cycle = path[start..].to_vec();
                                cycle.push(dep);
                                return Err(CycleError::new(cycle));
                            }
                            VisitState::Visited => {}
                        }
                    }
                }
                VisitState::Visiting => {
                    // A finished branch no longer belongs to the active cycle trace.
                    path.pop();
                    visited.insert(item, VisitState::Visited);
                    order.push(item);
                }
                VisitState::Visited => {}
            }
        }
        Ok(order)
    }

    pub fn to_dot(&self) -> String
    where
        T: Display,
    {
        let mut root = Graph::new_builder();

        root.defaults_mut(Kind::Node).extend([
            (attrs::FILLCOLOR, "lavender".to_owned()),
            (attrs::STYLE, "filled".to_owned()),
        ]);

        let mut nodes = HashMap::new();

        for (from, neigh) in &self.forward {
            let from_str = from.to_string();
            let from = nodes
                .entry(from_str.clone())
                .or_insert_with(|| root.new_node(from_str))
                .clone();
            for to in neigh {
                let to_str = to.to_string();
                let to = nodes
                    .entry(to_str.clone())
                    .or_insert_with(|| root.new_node(to_str))
                    .clone();
                root.new_edge(from, to);
            }
        }

        let graph = root.build();
        graphwiz::render_digraph(&graph)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn closure_chains_end_at_the_nearest_source() {
        let mut graph = DependencyGraph::new();
        graph.add_dependency(2, 1);
        graph.add_dependency(3, 2);
        graph.add_dependency(1, 3);
        graph.add_dependency(4, 3);
        graph.add_dependency(4, 5);
        graph.add_node(6);

        let reached = graph.dependents_closure([1, 1, 5]);

        assert_eq!(reached.chain(1), Some(vec![1]));
        assert_eq!(reached.chain(3), Some(vec![3, 2, 1]));
        assert_eq!(reached.chain(4), Some(vec![4, 5]));
        assert_eq!(reached.chain(6), None);
    }
}
