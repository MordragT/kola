//! Whole-program structural checks and the handoff to downstream consumers.

use crate::{
    Definition, LinkError, Linker, Origin, Part, Receiver, Target, open::DeclarationParts,
    receiver::Receivers,
};
use kola_binder::{DeclarationSite, ReferenceId, TreeId};
use kola_collections::DependencyGraph;
use kola_span::SourceId;
use kola_tree::node::{ModuleExpr, Vis};
use std::collections::{BTreeMap, BTreeSet};

/// Reads from one part of a written declaration interpreted in a particular receiver.
type ReadTable = BTreeMap<(DeclarationSite, Receiver, Part), Vec<(ReferenceId, Target)>>;

impl Linker {
    /// Construct named receivers, open the required declarations, and order their dependencies.
    pub fn resolve(mut self, entry_file: SourceId) -> Result<ResolvedProgram, LinkError> {
        let entry = Receivers::file_root(&self.bound, entry_file)?;
        self.receivers.require_complete(entry)?;

        let mut work = Checking::default();
        for (&file, source) in self.bound.trees() {
            work.source(&self, TreeId::new(file, source.root));
        }

        for (tree, bindings) in self.bound.modules() {
            for header in bindings.declarations.modules.values() {
                let Some(node) = self.bound.node(tree.site(header.declaration)).value else {
                    continue;
                };
                let expr = tree.site(node);
                let receiver = self.receivers.receiver_of(&self.bound, expr)?;
                if let ModuleExpr::Body(body) = *self.bound.node(expr) {
                    let literal = TreeId::new(tree.file, self.bound.tree(tree).get(body).0);
                    work.source(&self, literal);
                } else {
                    work.surface(&self, receiver);
                }
            }
        }

        for receiver in self.receivers.external_roots() {
            work.surface(&self, receiver);
        }
        work.open_all(&self)?;
        let order = work
            .dependencies
            .topological_sort()
            .map_err(|cycle| LinkError::DependencyCycle(cycle.path().to_vec()))?;

        Ok(ResolvedProgram {
            entry,
            linker: self,
            reads: work.reads,
            order,
        })
    }
}

/// Each origin is scheduled once per receiver. Dependency edges are recorded on every read,
/// including reads whose target was already scheduled from another root.
#[derive(Default)]
struct Checking {
    surfaces: BTreeSet<Receiver>,
    scheduled: BTreeSet<Definition>,
    pending: Vec<Definition>,
    dependencies: DependencyGraph<Definition>,
    reads: ReadTable,
}

impl Checking {
    /// Independently check private declarations of files and explicitly named literals.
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

    /// Seed effective winners and every retained obligation at a checking boundary.
    fn surface(&mut self, linker: &Linker, receiver: Receiver) {
        if !self.surfaces.insert(receiver) {
            return;
        }
        let surface = linker
            .surface(receiver)
            .expect("checking root has a surface");
        for (_, member) in surface.members() {
            if let Some(origin) = member.winner {
                self.schedule(Definition { origin, receiver });
            }
            for &site in &member.obligations {
                self.schedule(Definition {
                    origin: Origin::Written(site),
                    receiver,
                });
            }
        }
    }

    /// Enqueue an origin in this receiver on first discovery, including isolated graph nodes.
    fn schedule(&mut self, definition: Definition) {
        if self.scheduled.insert(definition) {
            self.dependencies.add_node(definition);
            self.pending.push(definition);
        }
    }

    /// Record the edge even when a different occurrence already discovered its target.
    fn dependency(&mut self, from: Definition, to: Definition) {
        self.dependencies.add_dependency(from, to);
        self.schedule(to);
    }

    /// Drain contextual uses. Standalone operand reads describe module construction;
    /// their target's mere existence does not introduce another effective checking root.
    fn open_all(&mut self, linker: &Linker) -> Result<(), LinkError> {
        while let Some(definition) = self.pending.pop() {
            match definition.origin {
                Origin::Written(site) => {
                    for part in linker.bound.written_parts(site) {
                        let reads = linker.open_with_boundaries(
                            site,
                            definition.receiver,
                            part,
                            &mut |boundary| self.surface(linker, boundary),
                        )?;
                        for (_, target) in &reads {
                            if let Target::Definition(target) = target {
                                self.dependency(definition, *target);
                            }
                        }
                        self.reads.insert((site, definition.receiver, part), reads);
                    }
                }
                Origin::Forwarded { provider, key } => {
                    let Target::Definition(target) = linker.lookup(provider, key)? else {
                        unreachable!("a generated forwarder selects a provider winner");
                    };
                    self.dependency(definition, target);
                }
            }
        }
        Ok(())
    }
}

/// Prepared reads and dependency-first definition order for the requested entry file.
pub struct ResolvedProgram {
    pub entry: Receiver,
    pub linker: Linker,
    pub reads: ReadTable,
    pub order: Vec<Definition>,
}
