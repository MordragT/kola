use std::collections::HashMap;

use kola_span::{Diagnostic, Loc, Report, SourceId};
use kola_tree::{
    node::{self, ModuleName, ModuleOp, Vis},
    prelude::*,
    source::{ModuleKey, TreeMap},
};

use crate::{
    metadata::ResolvedModule,
    module::ModuleTable,
    refs::{PathError, resolve_segment},
    surface::{
        Definition, Definitions, ModuleDefinitions, ModuleMembers, ModuleObligations, ModuleScope,
        Obligations,
    },
    symbol::{FileMap, ModuleGraph, ModuleSym},
};

#[derive(Debug, Clone, Copy)]
pub struct ComposeJob {
    pub sym: ModuleSym,
    pub parent: ModuleSym,
    pub source: SourceId,
    pub key: ModuleKey,
    pub merge: Id<node::ModuleMergeExpr>,
    pub loc: Loc,
}

#[derive(Debug, Clone, Copy)]
pub struct AliasJob {
    pub name: ModuleName,
    pub bind: Id<node::ModuleBind>,
    pub vis: Vis,
    pub parent: ModuleSym,
    pub source: SourceId,
    pub key: ModuleKey,
    pub path: Id<node::ModulePath>,
    pub loc: Loc,
}

type AliasKey = (ModuleSym, ModuleName);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ComposeState {
    Visiting,
    Done,
}

pub fn compose(
    modules: &mut ModuleTable,
    jobs: &[ComposeJob],
    aliases: &[AliasJob],
    files: &FileMap,
    module_of: &HashMap<(SourceId, ModuleKey), ModuleSym>,
    tree_map: &TreeMap,
    module_graph: &mut ModuleGraph,
    report: &mut Report,
    super_name: ModuleName,
) {
    let jobs = jobs
        .iter()
        .map(|job| (job.sym, *job))
        .collect::<HashMap<_, _>>();

    let aliases = aliases
        .iter()
        .map(|alias| ((alias.parent, alias.name), *alias))
        .collect::<HashMap<_, _>>();

    let mut composer = Composer {
        modules,
        jobs: &jobs,
        aliases: &aliases,
        files,
        module_of,
        tree_map,
        module_graph,
        state: HashMap::new(),
        alias_state: HashMap::new(),
        alias_targets: HashMap::new(),
        super_name,
    };

    for job in jobs.values() {
        if let Err(error) = composer.compose(job.sym) {
            report.add_diagnostic(error);
            return;
        }
    }

    for alias in aliases.values() {
        if let Err(error) = composer.resolve_alias(*alias) {
            report.add_diagnostic(error);
            break;
        }
    }
}

struct Composer<'a> {
    modules: &'a mut ModuleTable,
    jobs: &'a HashMap<ModuleSym, ComposeJob>,
    aliases: &'a HashMap<AliasKey, AliasJob>,
    files: &'a FileMap,
    module_of: &'a HashMap<(SourceId, ModuleKey), ModuleSym>,
    tree_map: &'a TreeMap,
    module_graph: &'a mut ModuleGraph,
    state: HashMap<ModuleSym, ComposeState>,
    alias_state: HashMap<AliasKey, ComposeState>,
    alias_targets: HashMap<AliasKey, ModuleSym>,
    super_name: ModuleName,
}

impl Composer<'_> {
    fn compose(&mut self, sym: ModuleSym) -> Result<(), Diagnostic> {
        match self.state.get(&sym) {
            Some(ComposeState::Done) => return Ok(()),
            Some(ComposeState::Visiting) => {
                let loc = self
                    .jobs
                    .get(&sym)
                    .expect("compose job missing for a cycle")
                    .loc;

                return Err(
                    Diagnostic::error(loc, "Module composition cycle").with_help(
                        "A module composition expression depends on itself. Break the cycle.",
                    ),
                );
            }
            None => {}
        }

        let job = *self
            .jobs
            .get(&sym)
            .expect("compose job missing for a composed module");

        self.state.insert(sym, ComposeState::Visiting);

        let result = self.compose_job(job);

        match result {
            Ok(()) => {
                self.state.insert(sym, ComposeState::Done);
                Ok(())
            }
            Err(error) => {
                self.state.remove(&sym);
                Err(error)
            }
        }
    }

    fn compose_job(&mut self, job: ComposeJob) -> Result<(), Diagnostic> {
        let tree = self.tree_map[&job.source].trees[&job.key].clone();
        let merge = *tree.get(job.merge);

        let lhs = self.resolve_expr(merge.lhs, job.parent, job.source, &tree, job.loc)?;
        let rhs = self.resolve_expr(merge.rhs, job.parent, job.source, &tree, job.loc)?;

        let (Some(lhs), Some(rhs)) = (lhs, rhs) else {
            return Ok(());
        };

        self.module_graph.add_dependency(job.sym, lhs);
        self.module_graph.add_dependency(job.sym, rhs);

        let members = compose_op(
            merge.op,
            &self.modules[lhs].members,
            &self.modules[rhs].members,
            job.loc,
        )?;

        self.modules
            .get_mut(job.sym)
            .expect("composed module missing")
            .members = members;

        Ok(())
    }

    fn resolve_expr(
        &mut self,
        id: Id<node::ModuleExpr>,
        parent: ModuleSym,
        source: SourceId,
        tree: &Tree,
        loc: Loc,
    ) -> Result<Option<ModuleSym>, Diagnostic> {
        match *tree.get(id) {
            node::ModuleExpr::Error(_) => Ok(None),
            node::ModuleExpr::Import(import_id) => {
                let target = import_id.get(tree).0;

                self.files.get(&target).copied().map(Some).ok_or_else(|| {
                    Diagnostic::error(loc, "Imported module not found")
                        .with_help("Check the import path.")
                })
            }
            node::ModuleExpr::Body(module_ref) => {
                let key = module_ref.get(tree).0;

                self.module_of
                    .get(&(source, key))
                    .copied()
                    .map(Some)
                    .ok_or_else(|| {
                        Diagnostic::error(loc, "Module body not found")
                            .with_help("The inline module body was not discovered.")
                    })
            }
            node::ModuleExpr::Path(path_id) => {
                self.resolve_path(path_id, parent, tree, loc).map(Some)
            }
            node::ModuleExpr::Merge(merge_id) => {
                let target = self.modules[parent]
                    .nodes
                    .get_opt(merge_id)
                    .copied()
                    .ok_or_else(|| {
                        Diagnostic::error(loc, "Composed module not found")
                            .with_help("The nested composition was not collected.")
                    })?;

                self.compose(target)?;
                Ok(Some(target))
            }
        }
    }

    fn resolve_path(
        &mut self,
        path_id: Id<node::ModulePath>,
        parent: ModuleSym,
        tree: &Tree,
        loc: Loc,
    ) -> Result<ModuleSym, Diagnostic> {
        let path = *tree.get(path_id);
        let mut current = parent;

        for name_id in tree.get_slice(path.0).iter().copied() {
            let name = *name_id.get(tree);

            if name == self.super_name {
                current = self.modules[current].syntax.parent().ok_or_else(|| {
                    Diagnostic::error(loc, "Module has no lexical parent")
                        .with_help("`super` can only be used inside an inline module.")
                })?;

                let parent_module = &self.modules[current];
                if parent_module.members.outstanding_values().next().is_some()
                    || parent_module.members.outstanding_modules().next().is_some()
                {
                    return Err(Diagnostic::error(loc, "Parent module is incomplete")
                        .with_help("A `super` path requires a complete lexical parent."));
                }

                continue;
            }

            if self.jobs.contains_key(&current) {
                self.compose(current)?;
            }

            current = self.resolve_name(parent, current, name, loc)?;
        }

        if self.jobs.contains_key(&current) {
            self.compose(current)?;
        }

        self.modules
            .get_mut(parent)
            .expect("parent module missing")
            .nodes
            .set(path_id, ResolvedModule(current));

        Ok(current)
    }

    fn resolve_name(
        &mut self,
        source: ModuleSym,
        current: ModuleSym,
        name: ModuleName,
        loc: Loc,
    ) -> Result<ModuleSym, Diagnostic> {
        match resolve_segment(self.modules, source, current, name, self.tree_map) {
            Ok(sym) => Ok(sym),
            Err(PathError::NotExported { definition }) => {
                Err(path_diagnostic(PathError::NotExported { definition }, loc))
            }
            Err(PathError::NotFound) => {
                let Some(alias) = self.aliases.get(&(current, name)).copied() else {
                    return Err(path_diagnostic(PathError::NotFound, loc));
                };

                if alias.vis == Vis::Private && current != source {
                    return Err(Diagnostic::error(alias.loc, "Module not exported")
                        .with_help("Only exported modules can be used in module composition."));
                }

                self.resolve_alias(alias)
            }
            Err(PathError::MissingParent) => Err(path_diagnostic(PathError::MissingParent, loc)),
            Err(PathError::IncompleteParent) => {
                Err(path_diagnostic(PathError::IncompleteParent, loc))
            }
        }
    }

    fn resolve_alias(&mut self, alias: AliasJob) -> Result<ModuleSym, Diagnostic> {
        let key = (alias.parent, alias.name);

        if let Some(target) = self.alias_targets.get(&key) {
            return Ok(*target);
        }

        if matches!(self.alias_state.get(&key), Some(ComposeState::Visiting)) {
            return Err(Diagnostic::error(alias.loc, "Module alias cycle")
                .with_help("A module alias ultimately refers back to itself. Break the cycle."));
        }

        self.alias_state.insert(key, ComposeState::Visiting);

        let result = self.resolve_alias_inner(alias);

        match result {
            Ok(target) => {
                self.alias_state.insert(key, ComposeState::Done);
                self.alias_targets.insert(key, target);
                Ok(target)
            }
            Err(error) => {
                self.alias_state.remove(&key);
                Err(error)
            }
        }
    }

    fn resolve_alias_inner(&mut self, alias: AliasJob) -> Result<ModuleSym, Diagnostic> {
        let tree = self.tree_map[&alias.source].trees[&alias.key].clone();
        let target = self.resolve_path(alias.path, alias.parent, &tree, alias.loc)?;

        self.module_graph.add_dependency(alias.parent, target);

        let definition = Definition {
            sym: target,
            origin: target,
            site: (alias.parent, alias.bind),
        };

        let parent = self
            .modules
            .get_mut(alias.parent)
            .expect("alias parent module missing");

        match alias.vis {
            Vis::Public => parent
                .members
                .public
                .definitions
                .modules
                .define(alias.name, definition),
            Vis::Private => parent
                .members
                .private
                .modules
                .define(alias.name, definition),
        }

        parent.nodes.set(alias.bind, target);

        Ok(target)
    }
}

fn path_diagnostic(error: PathError, loc: Loc) -> Diagnostic {
    match error {
        PathError::NotFound => Diagnostic::error(loc, "Module not found")
            .with_help("Check that the module is defined in this scope."),
        PathError::MissingParent => Diagnostic::error(loc, "Module has no lexical parent")
            .with_help("`super` can only be used inside an inline module."),
        PathError::IncompleteParent => Diagnostic::error(loc, "Parent module is incomplete")
            .with_help("A `super` path requires a complete lexical parent."),
        PathError::NotExported { definition } => Diagnostic::error(loc, "Module not exported")
            .with_help("Only exported modules can be used in module composition.")
            .with_trace([("Defined here".to_owned(), definition)]),
    }
}

fn compose_op(
    op: ModuleOp,
    lhs: &ModuleMembers,
    rhs: &ModuleMembers,
    loc: Loc,
) -> Result<ModuleMembers, Diagnostic> {
    match op {
        ModuleOp::With => compose_with(lhs, rhs, loc),
        ModuleOp::Over => Ok(compose_over(lhs, rhs)),
        ModuleOp::Using => compose_using(lhs, rhs, loc),
    }
}

fn compose_with(
    lhs: &ModuleMembers,
    rhs: &ModuleMembers,
    loc: Loc,
) -> Result<ModuleMembers, Diagnostic> {
    Ok(ModuleMembers {
        public: ModuleScope {
            definitions: ModuleDefinitions {
                values: merge_with(
                    &lhs.public.definitions.values,
                    &rhs.public.definitions.values,
                    loc,
                )?,
                types: merge_with(
                    &lhs.public.definitions.types,
                    &rhs.public.definitions.types,
                    loc,
                )?,
                modules: merge_with(
                    &lhs.public.definitions.modules,
                    &rhs.public.definitions.modules,
                    loc,
                )?,
                module_types: merge_with(
                    &lhs.public.definitions.module_types,
                    &rhs.public.definitions.module_types,
                    loc,
                )?,
            },
            obligations: ModuleObligations {
                values: merge_obligations(
                    &lhs.public.obligations.values,
                    &rhs.public.obligations.values,
                ),
                modules: merge_obligations(
                    &lhs.public.obligations.modules,
                    &rhs.public.obligations.modules,
                ),
            },
        },
        private: ModuleDefinitions::default(),
    })
}

fn compose_over(lhs: &ModuleMembers, rhs: &ModuleMembers) -> ModuleMembers {
    ModuleMembers {
        public: ModuleScope {
            definitions: ModuleDefinitions {
                values: merge_over(
                    &lhs.public.definitions.values,
                    &rhs.public.definitions.values,
                ),
                types: merge_over(&lhs.public.definitions.types, &rhs.public.definitions.types),
                modules: merge_over(
                    &lhs.public.definitions.modules,
                    &rhs.public.definitions.modules,
                ),
                module_types: merge_over(
                    &lhs.public.definitions.module_types,
                    &rhs.public.definitions.module_types,
                ),
            },
            obligations: ModuleObligations {
                values: merge_obligations(
                    &lhs.public.obligations.values,
                    &rhs.public.obligations.values,
                ),
                modules: merge_obligations(
                    &lhs.public.obligations.modules,
                    &rhs.public.obligations.modules,
                ),
            },
        },
        private: ModuleDefinitions::default(),
    }
}

fn compose_using(
    lhs: &ModuleMembers,
    rhs: &ModuleMembers,
    loc: Loc,
) -> Result<ModuleMembers, Diagnostic> {
    if rhs.outstanding_values().next().is_some() || rhs.outstanding_modules().next().is_some() {
        return Err(
            Diagnostic::error(loc, "Module provider is incomplete").with_help(
                "A `using` provider must be complete; compose the provider before using it.",
            ),
        );
    }

    let mut members = lhs.clone();

    supply(
        &mut members.public.definitions.values,
        &lhs.public.obligations.values,
        &rhs.public.definitions.values,
    );

    supply(
        &mut members.public.definitions.modules,
        &lhs.public.obligations.modules,
        &rhs.public.definitions.modules,
    );

    Ok(members)
}

fn merge_with<K, S, B>(
    lhs: &Definitions<K, S, B>,
    rhs: &Definitions<K, S, B>,
    loc: Loc,
) -> Result<Definitions<K, S, B>, Diagnostic>
where
    K: Ord + Copy,
    S: Copy + PartialEq,
    B: Copy,
{
    let mut merged = lhs.clone();

    for &(key, definition) in &rhs.entries {
        match merged.definition(key) {
            Some(existing) if existing.origin != definition.origin => {
                return Err(Diagnostic::error(loc, "Conflicting module definitions").with_help(
                    "The two sides define the same public member. Use `over` if the left-hand definition should win.",
                ));
            }
            Some(_) => {}
            None => merged.define(key, definition),
        }
    }

    Ok(merged)
}

fn merge_over<K, S, B>(
    lhs: &Definitions<K, S, B>,
    rhs: &Definitions<K, S, B>,
) -> Definitions<K, S, B>
where
    K: Ord + Copy,
    S: Copy,
    B: Copy,
{
    let mut merged = lhs.clone();

    for &(key, definition) in &rhs.entries {
        if merged.definition(key).is_none() {
            merged.define(key, definition);
        }
    }

    merged
}

fn merge_obligations<K, S, B, D>(
    lhs: &Obligations<K, S, B, D>,
    rhs: &Obligations<K, S, B, D>,
) -> Obligations<K, S, B, D>
where
    K: Ord + Copy,
    S: Copy,
    B: Copy,
    D: Copy,
{
    let mut merged = lhs.clone();

    for &(key, obligation) in &rhs.entries {
        if merged.obligation(key).is_none() {
            merged.obligate(key, obligation);
        }
    }

    merged
}

fn supply<K, S, B, D>(
    definitions: &mut Definitions<K, S, B>,
    obligations: &Obligations<K, S, B, D>,
    provider: &Definitions<K, S, B>,
) where
    K: Ord + Copy,
    S: Copy,
    B: Copy,
{
    for &(key, _) in &obligations.entries {
        if definitions.definition(key).is_none() {
            if let Some(definition) = provider.definition(key) {
                definitions.define(key, *definition);
            }
        }
    }
}
