use kola_span::{Diagnostic, Loc, Report};
use kola_tree::{
    node::{self, ModuleTypeName, TypeName, ValueName},
    prelude::Id,
};

use crate::{
    env::ModuleMap,
    phase::{ResolvedModule, ResolvedModuleType, ResolvedType, ResolvedValue},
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

pub fn resolve_members(modules: &mut ModuleMap, queries: &[MemberLookup], report: &mut Report) {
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

                let (target_loc, definition) = {
                    let module = &modules[&target];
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
                        .get_mut(&source)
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

                let (target_loc, definition) = {
                    let module = &modules[&target];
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
                        .get_mut(&source)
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

                let (target_loc, definition) = {
                    let module = &modules[&target];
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
                        .get_mut(&source)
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
    modules: &ModuleMap,
    source: ModuleSym,
    path: Id<node::ModulePath>,
) -> Option<ModuleSym> {
    let ResolvedModule(target) = *modules.get(&source)?.nodes.get_opt(path)?;
    Some(target)
}

fn missing_member(loc: Loc, target: Loc, kind: &str) -> Diagnostic {
    Diagnostic::error(loc, format!("{kind} not found in module"))
        .with_help(format!("The {kind} is missing or not public."))
        .with_trace([("In this module".to_owned(), target)])
}
