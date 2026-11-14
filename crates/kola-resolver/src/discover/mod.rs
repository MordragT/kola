use kola_interner::StrInterner;
use kola_span::{Loc, Report, SourceId};
use kola_tree::{
    node::{ModuleTypeBind, TypeBind, ValueBind},
    prelude::*,
};

mod bodies;
mod collect;

use crate::{
    compose::{AliasJob, ComposeJob},
    index::ModuleIndex,
    module::{ModuleData, ModuleTable},
    order::{NamespaceGraph, NamespaceGraphs},
    refs::ReferenceJobs,
    symbol::{ModuleGraph, ModuleSym, ModuleTypeSym, TypeSym, ValueSym},
};

use bodies::BodyVisitor;
use collect::Collector;

#[derive(Debug, Clone)]
pub struct DiscoverOutput {
    pub report: Report,
    pub compose_jobs: Vec<ComposeJob>,
    pub aliases: Vec<AliasJob>,
}

/// Immutable input shared by both discovery stages.
pub(super) struct Inputs<'a> {
    pub sym: ModuleSym,
    pub source: SourceId,
    pub key: ModuleKey,
    pub loc: Loc,
    pub tree: &'a Tree,
    pub index: &'a ModuleIndex,
    pub interner: &'a StrInterner,
}

impl Inputs<'_> {
    #[inline]
    pub fn span<T: 'static>(&self, id: Id<T>) -> Loc
    where
        Tree: TotalSpan<T, Loc>,
    {
        *self.tree.get_span(id)
    }
}

/// Per-module state that is built by collection and consumed by body traversal.
pub(super) struct ModuleState {
    pub module: ModuleData,
    pub composed: Vec<(ModuleSym, ModuleData)>,
    pub compose_jobs: Vec<ComposeJob>,
    pub aliases: Vec<AliasJob>,
    pub value_graph: NamespaceGraph<ValueSym, ValueBind>,
    pub type_graph: NamespaceGraph<TypeSym, TypeBind>,
    pub module_type_graph: NamespaceGraph<ModuleTypeSym, ModuleTypeBind>,
    pub report: Report,
}

impl ModuleState {
    pub fn new(loc: Loc, source: SourceId, key: ModuleKey, parent: Option<ModuleSym>) -> Self {
        Self {
            module: ModuleData::source(loc, source, key, parent),
            composed: Vec::new(),
            compose_jobs: Vec::new(),
            aliases: Vec::new(),
            value_graph: NamespaceGraph::new(),
            type_graph: NamespaceGraph::new(),
            module_type_graph: NamespaceGraph::new(),
            report: Report::new(),
        }
    }
}

pub fn discover(
    sym: ModuleSym,
    source: SourceId,
    key: ModuleKey,
    index: &ModuleIndex,
    interner: &StrInterner,
    modules: &mut ModuleTable,
    entry_points: &mut Vec<ValueSym>,
    value_graphs: &mut NamespaceGraphs<ValueSym, ValueBind>,
    type_graphs: &mut NamespaceGraphs<TypeSym, TypeBind>,
    module_type_graphs: &mut NamespaceGraphs<ModuleTypeSym, ModuleTypeBind>,
    module_graph: &mut ModuleGraph,
    references: &mut ReferenceJobs,
) -> DiscoverOutput {
    let tree = index.tree(source, key);
    let loc = *tree.get_span(tree.root_id());
    module_graph.add_node(sym);

    let inputs = Inputs {
        sym,
        source,
        key,
        loc,
        tree,
        index,
        interner,
    };

    let collector = Collector::new(&inputs, entry_points, module_graph);
    let state = collector.collect();

    let mut bodies = BodyVisitor::new(&inputs, state, references);
    bodies.visit_bodies();

    let mut state = bodies.into_state();
    state.module.nodes.set(tree.root_id(), sym);

    for (composed_sym, module) in state.composed {
        modules.insert(composed_sym, module);
    }

    let ModuleState {
        module,
        compose_jobs,
        aliases,
        value_graph,
        type_graph,
        module_type_graph,
        report,
        ..
    } = state;

    value_graphs.insert(sym, value_graph);
    type_graphs.insert(sym, type_graph);
    module_type_graphs.insert(sym, module_type_graph);
    modules.insert(sym, module);

    DiscoverOutput {
        report,
        compose_jobs,
        aliases,
    }
}
