use kola_span::{Diagnostic, Loc, Report};
use kola_tree::{
    node::{self, ModuleName, Vis},
    prelude::*,
    source::TreeMap,
    tree::Tree,
};

use crate::{
    metadata::ResolvedModule,
    module::ModuleTable,
    symbol::{ModuleGraph, ModuleSym},
};

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ModuleLookup {
    pub path: node::ModulePath,
    pub id: Id<node::ModulePath>,
    pub source: ModuleSym,
    pub loc: Loc,
}

impl ModuleLookup {
    pub fn new(
        path: node::ModulePath,
        id: Id<node::ModulePath>,
        source: ModuleSym,
        loc: Loc,
    ) -> Self {
        Self {
            path,
            id,
            source,
            loc,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PathError {
    NotFound,
    MissingParent,
    IncompleteParent,
    NotExported { definition: Loc },
}

pub fn resolve_segment(
    modules: &ModuleTable,
    source: ModuleSym,
    current: ModuleSym,
    name: ModuleName,
    tree_map: &TreeMap,
) -> Result<ModuleSym, PathError> {
    let module = &modules[current];
    let Some(binding) = module.members.get_module(name) else {
        return Err(PathError::NotFound);
    };

    if binding.vis == Vis::Private && current != source {
        let definition = module
            .members
            .private
            .modules
            .definition(name)
            .expect("private module binding has no definition");
        let tree = module
            .tree(tree_map)
            .expect("private module has no source tree");
        let definition = *tree.get_span(definition.site.1);

        return Err(PathError::NotExported { definition });
    }

    Ok(binding.sym)
}

pub fn resolve_path(
    modules: &ModuleTable,
    source: ModuleSym,
    path: &node::ModulePath,
    tree: &Tree,
    tree_map: &TreeMap,
    super_name: ModuleName,
) -> Result<ModuleSym, PathError> {
    let mut current = source;

    for name_id in tree.get_slice(path.0).iter().copied() {
        let name = *name_id.get(tree);

        if name == super_name {
            current = modules[current]
                .syntax
                .parent()
                .ok_or(PathError::MissingParent)?;

            let parent = &modules[current];
            if parent.members.outstanding_values().next().is_some()
                || parent.members.outstanding_modules().next().is_some()
            {
                return Err(PathError::IncompleteParent);
            }

            continue;
        }

        current = resolve_segment(modules, source, current, name, tree_map)?;
    }

    Ok(current)
}

pub fn resolve_module_paths(
    modules: &mut ModuleTable,
    queries: &[ModuleLookup],
    tree_map: &TreeMap,
    module_graph: &mut ModuleGraph,
    report: &mut Report,
    super_name: ModuleName,
) {
    'outer: for ModuleLookup {
        path,
        id,
        source,
        loc,
    } in queries
    {
        let Some(tree) = modules[*source].tree(tree_map) else {
            report.add_diagnostic(
                Diagnostic::error(*loc, "Module path source has no syntax tree")
                    .with_help("Only source modules can contain module paths."),
            );
            continue;
        };

        let current = match resolve_path(modules, *source, path, tree, tree_map, super_name) {
            Ok(current) => current,
            Err(PathError::NotFound) => {
                report.add_diagnostic(
                    Diagnostic::error(*loc, "Module not found")
                        .with_trace([("Within this module path".into(), *loc)]),
                );
                continue 'outer;
            }
            Err(PathError::MissingParent) => {
                report.add_diagnostic(
                    Diagnostic::error(*loc, "Module has no lexical parent")
                        .with_help("`super` can only be used inside an inline module."),
                );
                continue 'outer;
            }
            Err(PathError::IncompleteParent) => {
                report.add_diagnostic(
                    Diagnostic::error(*loc, "Parent module is incomplete")
                        .with_help("A `super` path requires a complete lexical parent."),
                );
                continue 'outer;
            }
            Err(PathError::NotExported { definition }) => {
                report.add_diagnostic(
                    Diagnostic::error(definition, "Module not exported")
                        .with_help("Only exported modules can be used in paths.")
                        .with_trace([("Within this module path".into(), *loc)]),
                );
                continue 'outer;
            }
        };

        if *source != current {
            module_graph.add_dependency(*source, current);
        }

        if let Some(source_module) = modules.get_mut(*source) {
            source_module.nodes.set(*id, ResolvedModule(current));
        }
    }
}
