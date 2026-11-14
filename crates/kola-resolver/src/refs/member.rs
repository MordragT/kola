use kola_span::{Diagnostic, Loc, Report};
use kola_tree::{
    node::{self, ModuleTypeName, TypeName, ValueName},
    prelude::Id,
};

use crate::{
    metadata::{ResolvedModule, ResolvedModuleType, ResolvedType, ResolvedValue},
    module::ModuleTable,
    symbol::ModuleSym,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MemberLookup {
    Value {
        id: Id<node::QualifiedExpr>,
        source: ModuleSym,
        path: Id<node::ModulePath>,
        name: ValueName,
        loc: Loc,
    },
    Type {
        id: Id<node::QualifiedType>,
        source: ModuleSym,
        path: Id<node::ModulePath>,
        name: TypeName,
        loc: Loc,
    },
    ModuleType {
        id: Id<node::QualifiedModuleType>,
        source: ModuleSym,
        path: Id<node::ModulePath>,
        name: ModuleTypeName,
        loc: Loc,
    },
}

pub fn resolve_members(modules: &mut ModuleTable, queries: &[MemberLookup], report: &mut Report) {
    for query in queries {
        match *query {
            MemberLookup::Value {
                id,
                source,
                path,
                name,
                loc,
            } => {
                let Some(target) = resolved_target(modules, source, path) else {
                    continue;
                };

                if let Some(diagnostic) = incomplete_target(modules, source, target, loc) {
                    report.add_diagnostic(diagnostic);
                    continue;
                }

                let (target_loc, definition) = {
                    let module = &modules[target];
                    (
                        module.loc,
                        module
                            .members
                            .public
                            .definitions
                            .values
                            .definition(name)
                            .copied(),
                    )
                };

                if let Some(definition) = definition {
                    modules
                        .get_mut(source)
                        .expect("source module missing")
                        .nodes
                        .set(id, ResolvedValue::Reference(definition.sym));
                } else {
                    report.add_diagnostic(missing_member(loc, target_loc, "Value"));
                }
            }
            MemberLookup::Type {
                id,
                source,
                path,
                name,
                loc,
            } => {
                let Some(target) = resolved_target(modules, source, path) else {
                    continue;
                };

                if let Some(diagnostic) = incomplete_target(modules, source, target, loc) {
                    report.add_diagnostic(diagnostic);
                    continue;
                }

                let (target_loc, definition) = {
                    let module = &modules[target];
                    (
                        module.loc,
                        module
                            .members
                            .public
                            .definitions
                            .types
                            .definition(name)
                            .copied(),
                    )
                };

                if let Some(definition) = definition {
                    modules
                        .get_mut(source)
                        .expect("source module missing")
                        .nodes
                        .set(id, ResolvedType::Reference(definition.sym));
                } else {
                    report.add_diagnostic(missing_member(loc, target_loc, "Type"));
                }
            }
            MemberLookup::ModuleType {
                id,
                source,
                path,
                name,
                loc,
            } => {
                let Some(target) = resolved_target(modules, source, path) else {
                    continue;
                };

                if let Some(diagnostic) = incomplete_target(modules, source, target, loc) {
                    report.add_diagnostic(diagnostic);
                    continue;
                }

                let (target_loc, definition) = {
                    let module = &modules[target];
                    (
                        module.loc,
                        module
                            .members
                            .public
                            .definitions
                            .module_types
                            .definition(name)
                            .copied(),
                    )
                };

                if let Some(definition) = definition {
                    modules
                        .get_mut(source)
                        .expect("source module missing")
                        .nodes
                        .set(id, ResolvedModuleType(definition.sym));
                } else {
                    report.add_diagnostic(missing_member(loc, target_loc, "Module type"));
                }
            }
        }
    }
}

fn resolved_target(
    modules: &ModuleTable,
    source: ModuleSym,
    path: Id<node::ModulePath>,
) -> Option<ModuleSym> {
    let ResolvedModule(target) = *modules.get(source)?.nodes.get_opt(path)?;
    Some(target)
}

fn incomplete_target(
    modules: &ModuleTable,
    source: ModuleSym,
    target: ModuleSym,
    loc: Loc,
) -> Option<Diagnostic> {
    if source == target {
        return None;
    }

    let module = &modules[target];

    if module.members.outstanding_values().next().is_some()
        || module.members.outstanding_modules().next().is_some()
    {
        Some(
            Diagnostic::error(loc, "Module is incomplete")
                .with_help("Only complete modules can be selected from outside.")
                .with_trace([("In this module".to_owned(), module.loc)]),
        )
    } else {
        None
    }
}

fn missing_member(loc: Loc, target: Loc, kind: &str) -> Diagnostic {
    Diagnostic::error(loc, format!("{kind} not found in module"))
        .with_help(format!("The {kind} is missing or not public."))
        .with_trace([("In this module".to_owned(), target)])
}
