use std::{
    collections::HashMap,
    fmt::{Debug, Display},
    hash::Hash,
};

use indexmap::IndexMap;
use kola_collections::DependencyGraph;
use kola_span::{Issue, Report};
use kola_tree::prelude::Id;
use log::debug;

use crate::symbol::ModuleSym;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct OrderEntry<S, B> {
    pub sym: S,
    pub id: Id<B>,
}

#[derive(Debug, Clone)]
pub struct NamespaceGraph<S, B> {
    graph: DependencyGraph<S>,
    ids: HashMap<S, Id<B>>,
}

impl<S, B> Default for NamespaceGraph<S, B> {
    fn default() -> Self {
        Self {
            graph: DependencyGraph::new(),
            ids: HashMap::new(),
        }
    }
}

impl<S: Copy + Eq + Hash, B> NamespaceGraph<S, B> {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn add_node(&mut self, sym: S, id: Id<B>) {
        self.graph.add_node(sym);
        self.ids.insert(sym, id);
    }

    #[inline]
    pub fn add_dependency(&mut self, from: S, to: S) {
        self.graph.add_dependency(from, to);
    }
}

impl<S, B> NamespaceGraph<S, B>
where
    S: Copy + Eq + Hash + Debug + Display,
{
    pub(super) fn sort(&self, report: &mut Report, kind: OrderKind) -> Vec<OrderEntry<S, B>> {
        let order = match self.graph.topological_sort() {
            Ok(order) => order,
            Err(cycle) => {
                report.add_issue(Issue::error(cycle.to_string(), 0).with_help(kind.help()));

                debug!(
                    "Internal {} dependency cycle detected:\n{}",
                    kind.label(),
                    self.graph.to_dot()
                );

                return Vec::new();
            }
        };

        order
            .into_iter()
            .map(|sym| OrderEntry {
                sym,
                id: *self.ids.get(&sym).expect("ordered symbol has no source id"),
            })
            .collect()
    }
}

#[derive(Debug, Clone)]
pub struct NamespaceGraphs<S, B> {
    graphs: IndexMap<ModuleSym, NamespaceGraph<S, B>>,
}

impl<S, B> Default for NamespaceGraphs<S, B> {
    fn default() -> Self {
        Self {
            graphs: IndexMap::new(),
        }
    }
}

impl<S, B> NamespaceGraphs<S, B> {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn insert(&mut self, module: ModuleSym, graph: NamespaceGraph<S, B>) {
        self.graphs.insert(module, graph);
    }

    #[inline]
    pub fn get_mut(&mut self, module: ModuleSym) -> Option<&mut NamespaceGraph<S, B>> {
        self.graphs.get_mut(&module)
    }
}

impl<S, B> NamespaceGraphs<S, B>
where
    S: Copy + Eq + Hash + Debug + Display,
{
    pub fn orders(&self, report: &mut Report, kind: OrderKind) -> NamespaceOrders<S, B> {
        let orders = self
            .graphs
            .iter()
            .map(|(&module, graph)| (module, graph.sort(report, kind)))
            .collect();

        NamespaceOrders { orders }
    }
}

#[derive(Debug, Clone)]
pub struct NamespaceOrders<S, B> {
    orders: IndexMap<ModuleSym, Vec<OrderEntry<S, B>>>,
}

impl<S, B> Default for NamespaceOrders<S, B> {
    fn default() -> Self {
        Self {
            orders: IndexMap::new(),
        }
    }
}

impl<S, B> NamespaceOrders<S, B> {
    #[inline]
    pub fn get(&self, module: ModuleSym) -> Option<&[OrderEntry<S, B>]> {
        self.orders.get(&module).map(Vec::as_slice)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OrderKind {
    Values,
    Types,
    ModuleTypes,
}

impl OrderKind {
    pub const fn label(self) -> &'static str {
        match self {
            OrderKind::Values => "value",
            OrderKind::Types => "type",
            OrderKind::ModuleTypes => "module type",
        }
    }

    pub const fn help(self) -> &'static str {
        match self {
            OrderKind::Values => "Check for circular dependencies in value definitions.",
            OrderKind::Types => "Check for circular dependencies in type definitions.",
            OrderKind::ModuleTypes => "Check for circular dependencies in module type definitions.",
        }
    }
}
