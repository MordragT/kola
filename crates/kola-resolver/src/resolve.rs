use std::io;

use kola_interner::StrInterner;
use kola_print::prelude::*;
use kola_span::{Diagnostic, Issue, Report, SourceManager};
use kola_tree::{
    node::{ModuleName, ModuleTypeBind, TypeBind, ValueBind},
    print::{Decorators, TreePrinter},
    source::TreeMap,
};
use log::{debug, trace};

use crate::{
    compose::{AliasJob, ComposeJob, compose},
    db::Db,
    discover::{DiscoverOutput, discover},
    index::ModuleIndex,
    module::{ModuleOrders, ModuleTable},
    order::{NamespaceGraphs, OrderKind},
    print::ResolutionDecorator,
    refs::{ReferenceJobs, resolve_refs},
    symbol::{ModuleGraph, ModuleSym, ModuleTypeSym, TypeSym, ValueSym},
};

struct Workspace {
    index: ModuleIndex,
    source_manager: SourceManager,
    modules: ModuleTable,
    entry_points: Vec<ValueSym>,
    references: ReferenceJobs,
    compose_jobs: Vec<ComposeJob>,
    aliases: Vec<AliasJob>,
    value_graphs: NamespaceGraphs<ValueSym, ValueBind>,
    type_graphs: NamespaceGraphs<TypeSym, TypeBind>,
    module_type_graphs: NamespaceGraphs<ModuleTypeSym, ModuleTypeBind>,
    module_graph: ModuleGraph,
    module_order: Vec<ModuleSym>,
    super_name: ModuleName,
}

impl Workspace {
    fn new(tree_map: TreeMap, source_manager: SourceManager, super_name: ModuleName) -> Self {
        Self {
            index: ModuleIndex::new(tree_map),
            source_manager,
            modules: ModuleTable::new(),
            entry_points: Vec::new(),
            references: ReferenceJobs::new(),
            compose_jobs: Vec::new(),
            aliases: Vec::new(),
            value_graphs: NamespaceGraphs::new(),
            type_graphs: NamespaceGraphs::new(),
            module_type_graphs: NamespaceGraphs::new(),
            module_graph: ModuleGraph::new(),
            module_order: Vec::new(),
            super_name,
        }
    }

    fn finish(self) -> Db {
        let ModuleIndex {
            tree_map,
            files,
            root,
            ..
        } = self.index;

        Db {
            root,
            source_manager: self.source_manager,
            tree_map,
            files,
            modules: self.modules,
            module_graph: self.module_graph,
            module_order: self.module_order,
            entry_points: self.entry_points,
        }
    }
}

pub fn resolve(
    source_manager: SourceManager,
    tree_map: TreeMap,
    arena: &Bump,
    interner: &mut StrInterner,
    report: &mut Report,
    print_options: PrintOptions,
) -> io::Result<Db> {
    let super_name = ModuleName::new(interner.intern("super"));
    let mut workspace = Workspace::new(tree_map, source_manager, super_name);

    let source_ids = workspace.index.tree_map.keys().copied().collect::<Vec<_>>();

    for source_id in source_ids {
        let source = &workspace.index.tree_map[&source_id];
        let root_key = source.root;
        let mut keys = source.trees.keys().copied().collect::<Vec<_>>();
        keys.sort_by_key(|key| *key != root_key);

        for key in keys {
            let sym = workspace.index.module_of[&(source_id, key)];

            let DiscoverOutput {
                report: module_report,
                compose_jobs,
                aliases,
            } = discover(
                sym,
                source_id,
                key,
                &workspace.index,
                interner,
                &mut workspace.modules,
                &mut workspace.entry_points,
                &mut workspace.value_graphs,
                &mut workspace.type_graphs,
                &mut workspace.module_type_graphs,
                &mut workspace.module_graph,
                &mut workspace.references,
            );

            workspace.compose_jobs.extend(compose_jobs);
            workspace.aliases.extend(aliases);

            if !module_report.is_empty() {
                report.append(module_report);
                return Ok(workspace.finish());
            }
        }
    }

    debug!(
        "{} Module Graph:\n{}",
        "Module Graph".bold().bright_white(),
        workspace.module_graph.to_dot()
    );

    compose(
        &mut workspace.modules,
        &workspace.compose_jobs,
        &workspace.aliases,
        &workspace.index.files,
        &workspace.index.module_of,
        &workspace.index.tree_map,
        &mut workspace.module_graph,
        report,
        workspace.super_name,
    );

    if !report.is_empty() {
        return Ok(workspace.finish());
    }

    resolve_refs(
        &mut workspace.modules,
        &workspace.index.tree_map,
        &workspace.references,
        &mut workspace.module_graph,
        report,
        workspace.super_name,
    );

    if !report.is_empty() {
        return Ok(workspace.finish());
    }

    check_root(&workspace.modules, workspace.index.root, report);

    if !report.is_empty() {
        return Ok(workspace.finish());
    }

    let module_order = match workspace.module_graph.topological_sort() {
        Ok(order) => order,
        Err(cycle) => {
            report.add_issue(
                Issue::error(cycle.to_string(), 0)
                    .with_help("Check for circular dependencies in module definitions."),
            );
            return Ok(workspace.finish());
        }
    };

    workspace.module_order = module_order;

    let module_type_orders = workspace
        .module_type_graphs
        .orders(report, OrderKind::ModuleTypes);

    if !report.is_empty() {
        return Ok(workspace.finish());
    }

    let type_orders = workspace.type_graphs.orders(report, OrderKind::Types);

    if !report.is_empty() {
        return Ok(workspace.finish());
    }

    let value_orders = workspace.value_graphs.orders(report, OrderKind::Values);

    if !report.is_empty() {
        return Ok(workspace.finish());
    }

    for (sym, module) in workspace.modules.iter_mut() {
        module.orders = ModuleOrders::from_namespace_orders(
            &value_orders,
            &type_orders,
            &module_type_orders,
            sym,
        );
    }

    for (source_id, sym) in &workspace.index.files {
        let trees = &workspace.index.tree_map[source_id];
        let tree = trees.root_tree();

        let resolution_decorator = ResolutionDecorator(&workspace.modules[*sym].nodes);
        let decorators = Decorators::new().with(&resolution_decorator);

        let tree_printer = TreePrinter::new(tree, interner, decorators, false);

        trace!(
            "{} SourceId {}, ModuleSym {}\n{}",
            "Resolved Abstract Syntax Tree".bold().bright_white(),
            source_id,
            sym,
            tree_printer.render(&tree.root_id(), print_options, arena)
        );
    }

    Ok(workspace.finish())
}

fn check_root(modules: &ModuleTable, root: ModuleSym, report: &mut Report) {
    let module = &modules[root];

    if module.members.outstanding_values().next().is_some()
        || module.members.outstanding_modules().next().is_some()
    {
        report.add_diagnostic(
            Diagnostic::error(module.loc, "Entry module has outstanding members")
                .with_help("Supply all abstract members of the entry module before running it."),
        );
    }
}
