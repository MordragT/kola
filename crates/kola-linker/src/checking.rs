//! Collect contextual reads, order their dependencies, and check selection demands.
//!
//! A source seed checks a written literal's public surface and its private
//! declarations. A surface seed checks the receiver's effective public members.
//! Both include generated children, whose members would otherwise have no
//! checking boundary unless a read selected them.
//!
//! Scheduling a member opens its winner and retained contracts in its receiver.
//! A closure demand additionally rejects any transitive read of an outstanding
//! value. The entry file's public `main`, when present, has an implicit demand.
//! The separate entry surface check in [`Linker::resolve`] requires a winner for
//! each of the file's own public slots.

use crate::{
    Definition, LinkError, Linker, Origin, Part, Receiver, SourceLinkError, Target, diagnostic,
    open::DeclarationParts,
    receiver::{At, Demand, Root, Seed},
};
use kola_binder::{DeclarationSite, ReferenceId, TreeId, TreeSite};
use kola_collections::{DependencyGraph, Reach, Worklist};
use kola_tree::node::Vis;
use std::collections::{BTreeMap, BTreeSet};

/// Reads from one part of a written declaration interpreted in a particular receiver.
pub(super) type ReadTable = BTreeMap<(DeclarationSite, Receiver, Part), Vec<(ReferenceId, Target)>>;

/// Prepared inputs for the type checker after structural validation.
pub(super) struct Checked {
    pub reads: ReadTable,
    pub order: Vec<Definition>,
    pub members: BTreeSet<Root>,
}

/// A witness from a definition or contract to an unresolved read.
#[derive(Debug, PartialEq, Eq)]
pub struct OpenDependency {
    /// Contextual definitions from the start of the dependency chain to the unresolved read.
    pub path: Vec<Definition>,
    /// The assumption read in the last definition.
    pub read: TreeSite<ReferenceId>,
    /// The unresolved slot that was read.
    pub outstanding: Root,
}

impl Root {
    /// Enumerate definitions to open for a winner and its retained contracts.
    fn definitions(self, linker: &Linker) -> impl Iterator<Item = Definition> + '_ {
        let member = linker
            .surface(self.receiver)
            .and_then(|surface| surface.member(self.key))
            .expect("a root names an existing member");
        member
            .winner
            .into_iter()
            .filter(|origin| !matches!(origin, Origin::MergedModule(_)))
            .chain(member.obligations.iter().copied().map(Origin::Written))
            .map(move |origin| Definition {
                origin,
                receiver: self.receiver,
            })
    }
}

/// A worklist over `(origin, receiver)` definitions. Each is scheduled once, but a
/// dependency edge is recorded on every read, including reads whose target was
/// already scheduled from another root.
#[derive(Default)]
pub(super) struct Checking {
    /// Members already expanded into their winner and obligations.
    members: BTreeSet<Root>,
    /// Receivers whose entire surface has been walked, including generated children.
    surfaces: BTreeSet<Receiver>,
    /// Keep each selection for the closure check, even when its root was already scheduled.
    demands: Vec<Demand>,
    pending: Worklist<Definition>,
    dependencies: DependencyGraph<Definition>,
    /// One written witness per definition that reads an assumption directly.
    sources: BTreeMap<Definition, (TreeSite<ReferenceId>, Root)>,
    reads: ReadTable,
}

impl Checking {
    /// Open every required definition and collect its reads, dependencies, and selection demands.
    pub(super) fn collect(linker: &Linker, entry: Receiver) -> Result<Self, LinkError> {
        let mut work = Self::default();
        for seed in linker.receivers.seeds() {
            work.seed(linker, seed);
        }
        work.open_all(linker)?;

        // The file boundary already checked this definition. Prefer a written
        // selection's location if it reports the same open dependency.
        if let Some((root, _)) = linker.entry_member(entry) {
            work.demands.push(Demand {
                root,
                at: At::Entry,
            });
        }
        Ok(work)
    }

    /// Order definitions, then verify every selection demand before returning the reads.
    pub(super) fn finish(self, linker: &Linker) -> Result<Checked, LinkError> {
        let order = self.dependencies.topological_sort().map_err(|cycle| {
            let path = cycle.path();
            let span =
                |definition: &Definition| diagnostic::origin(&linker.bound, definition.origin);
            SourceLinkError::DependencyCycle {
                loc: span(&path[0]),
                path: path.to_vec(),
                related: path[1..path.len() - 1].iter().map(span).collect(),
            }
        })?;
        if !self.sources.is_empty() {
            let reached = self
                .dependencies
                .dependents_closure(self.sources.keys().copied());
            self.check_demands(linker, &reached)?;
        }
        Ok(Checked {
            reads: self.reads,
            order,
            members: self.members,
        })
    }

    /// Enqueue a boundary or a member selection discovered during construction.
    fn seed(&mut self, linker: &Linker, seed: Seed) {
        match seed {
            Seed::Source(tree) => self.source(linker, tree),
            Seed::Surface(receiver) => self.surface(linker, receiver),
            Seed::Selection(demand) => self.demand(linker, demand),
        }
    }

    /// Independently check a named literal: its effective surface and every private
    /// declaration, including those nothing uses.
    fn source(&mut self, linker: &Linker, tree: TreeId) {
        let receiver = Receiver::Literal(tree);
        self.surface(linker, receiver);
        let bindings = linker.bound.module(tree).expect("bound source literal");
        for (_, header) in bindings.declarations.iter() {
            if header.visibility == Vis::Private {
                self.schedule(Definition {
                    origin: Origin::Written(tree.site(header.declaration)),
                    receiver,
                });
            }
        }
    }

    /// Walk a validation boundary and its generated children once, even when
    /// individual members have already been scheduled.
    fn surface(&mut self, linker: &Linker, receiver: Receiver) {
        let mut pending = vec![receiver];
        while let Some(receiver) = pending.pop() {
            if !self.surfaces.insert(receiver) {
                continue;
            }
            let surface = linker
                .surface(receiver)
                .expect("checking root has a surface");
            for (&key, member) in surface.members() {
                self.member(linker, Root { receiver, key });
                if let Some(Origin::MergedModule(child)) = member.winner {
                    pending.push(child);
                }
            }
        }
    }

    /// Schedule the selected member and retain the reason its closure is required.
    fn demand(&mut self, linker: &Linker, demand: Demand) {
        self.member(linker, demand.root);
        self.demands.push(demand);
    }

    /// Seed the winner and every retained obligation of one public member.
    fn member(&mut self, linker: &Linker, root: Root) {
        if !self.members.insert(root) {
            return;
        }
        for definition in root.definitions(linker) {
            self.schedule(definition);
        }
    }

    /// Enqueue a definition on first discovery, including isolated graph nodes.
    fn schedule(&mut self, definition: Definition) {
        if self.pending.push(definition) {
            self.dependencies.add_node(definition);
        }
    }

    /// Record the edge even when a different occurrence already discovered its target.
    fn dependency(&mut self, from: Definition, to: Definition) {
        self.dependencies.add_dependency(from, to);
        self.schedule(to);
    }

    /// Concrete reads contribute graph edges. Symbolic reads identify where a dependency
    /// chain can end at an outstanding slot. Operand targets were handled in construction.
    fn record_read(&mut self, from: Definition, read: TreeSite<ReferenceId>, target: &Target) {
        let outstanding = match *target {
            Target::Definition(to) => return self.dependency(from, to),
            Target::Module(_) => return,
            Target::Assumption { receiver, key } => Root::new(receiver, key),
        };
        self.sources.entry(from).or_insert((read, outstanding));
    }

    /// Require each selected winner and its retained contracts to be closed.
    fn check_demands(&self, linker: &Linker, reached: &Reach<Definition>) -> Result<(), LinkError> {
        for demand in &self.demands {
            if let Some(path) = demand
                .root
                .definitions(linker)
                .find_map(|definition| reached.chain(definition))
            {
                let cause = self.open_dependency(path);
                let bound = &linker.bound;
                let loc = match demand.at {
                    At::Entry => diagnostic::origin(bound, cause.path[0].origin),
                    at => diagnostic::selection(bound, at),
                };
                return Err(SourceLinkError::SelectsOpenMember {
                    loc,
                    at: demand.at,
                    selected: demand.root,
                    read_loc: diagnostic::occurrence(bound, cause.read),
                    cause: Box::new(cause),
                }
                .into());
            }
        }
        Ok(())
    }

    /// Locate the assumption read at the end of the dependency chain.
    fn open_dependency(&self, path: Vec<Definition>) -> OpenDependency {
        let reader = path.last().expect("a closure witness ends at a source");
        let (read, outstanding) = self.sources[reader];
        OpenDependency {
            path,
            read,
            outstanding,
        }
    }

    /// Drain the worklist. Operand reads describe module construction, so their
    /// targets are never scheduled from here.
    fn open_all(&mut self, linker: &Linker) -> Result<(), LinkError> {
        while let Some(definition) = self.pending.pop() {
            match definition.origin {
                Origin::Written(site) => {
                    for part in linker.bound.written_parts(site) {
                        let opened = linker.open_part(site, definition.receiver, part)?;
                        for root in opened.selections.members {
                            self.member(linker, root);
                        }
                        for demand in opened.selections.demands {
                            self.demand(linker, demand);
                        }
                        for (id, target) in &opened.reads {
                            self.record_read(definition, site.tree.site(*id), target);
                        }
                        self.reads
                            .insert((site, definition.receiver, part), opened.reads);
                    }
                }
                Origin::Forwarded { provider, key } => {
                    let target = linker.forward_target(provider, key);
                    self.demand(
                        linker,
                        Demand {
                            root: Root::new(provider, key),
                            at: At::Forwarder(Root::new(definition.receiver, key)),
                        },
                    );
                    self.dependency(definition, target);
                }
                Origin::MergedModule(_) => unreachable!("a generated module has no body to open"),
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    //! Exercise demand collection through construction, opening, and whole-program checking.

    use super::*;
    use kola_binder::{
        BoundModuleExpr,
        fixture::{Project, bind_project},
    };
    use kola_tree::{
        node::{BinaryExpr, ModuleName, QualifiedExpr, ValueName},
        prelude::Run,
    };

    /// Repeated reads retain separate syntax addresses. Plain operands, unmatched provider
    /// members and an internal child read add no selection demands.
    #[test]
    fn collects_each_selection_with_its_origin() {
        let project = Project::new(
            "test.kl",
            "{ module api = { module child = { x = 1, extra = 2 } },
               module alias = api::child,
               module linked = { x : Num } using alias,
               module openlib = { module backend = { read : Num }, run = backend::read },
               module caller = { run = api::child::x + api::child::x },
               main = caller::run }",
        );
        let (bound, context) = bind_project(&project).expect("fixture binds");
        let entry = bound.root(context.entry.unwrap()).unwrap();
        let mut names = context.names;
        let linker = Linker::new(bound).unwrap();
        let bound = linker.bound();
        let declarations = &bound.module(entry).unwrap().declarations;
        let [api, alias, linked] = ["api", "alias", "linked"].map(|name| {
            let header = &declarations.modules[&ModuleName::new(names.intern(name))];
            bound.module_value(entry.site(header.declaration))
        });
        let child = ModuleName::new(names.intern("child"));
        let x = ValueName::new(names.intern("x"));
        let child_root = Root::new(linker.receiver_of(api).unwrap(), child);
        let x_root = Root::new(linker.receiver_of(alias).unwrap(), x);
        let BoundModuleExpr::Path(operand) = bound.module_expr(alias) else {
            panic!("expected an operand path");
        };
        let mut expected = vec![
            Demand {
                root: Root::new(
                    Receiver::Literal(entry),
                    ValueName::new(names.intern("main")),
                ),
                at: At::Entry,
            },
            Demand {
                root: child_root,
                at: At::Segment {
                    path: operand,
                    index: 1,
                },
            },
            Demand {
                root: x_root,
                at: At::Forwarder(Root::new(linker.receiver_of(linked).unwrap(), x)),
            },
        ];

        let caller = declarations.modules[&ModuleName::new(names.intern("caller"))].declaration;
        let expr = bound.module_value(entry.site(caller));
        let BoundModuleExpr::Literal(caller) = bound.module_expr(expr) else {
            panic!("expected caller literal");
        };
        let run = bound.module(caller).unwrap().declarations.values
            [&ValueName::new(names.intern("run"))]
            .declaration;
        let body = run
            .query()
            .project_opt_as::<BinaryExpr, _>(|decl| decl.value)
            .assert_some();
        let (lhs, rhs) = (
            body.project_as::<QualifiedExpr, _>(|expr| expr.lhs)
                .get_row(),
            body.project_as::<QualifiedExpr, _>(|expr| expr.rhs)
                .get_row(),
        )
            .run(bound.tree(caller));
        assert_ne!(lhs.0, rhs.0);
        for (id, expr) in [lhs, rhs] {
            let path = caller.site(expr.module_path.expect("expected a module-qualified read"));
            expected.push(Demand {
                root: child_root,
                at: At::Segment { path, index: 1 },
            });
            expected.push(Demand {
                root: x_root,
                at: At::Terminal(caller.site(ReferenceId::Value(id))),
            });
        }

        let actual = Checking::collect(&linker, Receiver::Literal(entry))
            .unwrap()
            .demands;
        assert_eq!(actual.len(), expected.len(), "{actual:?}");
        for demand in expected {
            assert!(actual.contains(&demand), "missing {demand:?}");
        }
    }
}
