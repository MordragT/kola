//! Whole-program structural checks and the handoff to downstream consumers.

use crate::{
    Definition, LinkError, Linker, Origin, Part, Receiver, Target,
    open::DeclarationParts,
    receiver::{Root, Seed},
};
use kola_binder::{DeclarationSite, ReferenceId, TreeId};
use kola_collections::DependencyGraph;
use kola_span::SourceId;
use kola_tree::node::Vis;
use std::collections::{BTreeMap, BTreeSet};

/// Reads from one part of a written declaration interpreted in a particular receiver.
type ReadTable = BTreeMap<(DeclarationSite, Receiver, Part), Vec<(ReferenceId, Target)>>;

impl Linker {
    /// Check the entry, open everything the receivers asked to be checked, and order
    /// the resulting dependencies.
    pub fn resolve(self, entry_file: SourceId) -> Result<ResolvedProgram, LinkError> {
        let entry = Receiver::of_file(&self.bound, entry_file)?;
        self.require_entry_complete(entry)?;

        let mut work = Checking::default();
        for seed in self.receivers.seeds() {
            work.seed(&self, seed);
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

    /// The program entry is the one place an open module is rejected outright.
    fn require_entry_complete(&self, entry: Receiver) -> Result<(), LinkError> {
        let surface = self.surface(entry).expect("a file root has a surface");
        if surface.is_complete() {
            Ok(())
        } else {
            Err(LinkError::Incomplete(entry))
        }
    }
}

/// A worklist over `(origin, receiver)` definitions. Each is scheduled once, but a
/// dependency edge is recorded on every read, including reads whose target was
/// already scheduled from another root.
#[derive(Default)]
struct Checking {
    /// Members already expanded into their winner and obligations.
    members: BTreeSet<Root>,
    scheduled: BTreeSet<Definition>,
    pending: Vec<Definition>,
    dependencies: DependencyGraph<Definition>,
    reads: ReadTable,
}

impl Checking {
    fn seed(&mut self, linker: &Linker, seed: Seed) {
        match seed {
            Seed::Source(tree) => self.source(linker, tree),
            Seed::Surface(receiver) => self.surface(linker, receiver),
            Seed::Member(root) => self.member(linker, root),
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

    /// A validation boundary: every member of the receiver's public surface.
    fn surface(&mut self, linker: &Linker, receiver: Receiver) {
        let surface = linker
            .surface(receiver)
            .expect("checking root has a surface");
        for (&key, _) in surface.members() {
            self.member(linker, Root { receiver, key });
        }
    }

    /// Seed the winner and every retained obligation of one public member.
    fn member(&mut self, linker: &Linker, root: Root) {
        if !self.members.insert(root) {
            return;
        }
        let member = linker
            .surface(root.receiver)
            .and_then(|surface| surface.member(root.key))
            .expect("a root names an existing member");
        if let Some(origin) = member.winner {
            self.schedule(Definition {
                origin,
                receiver: root.receiver,
            });
        }
        for &site in &member.obligations {
            self.schedule(Definition {
                origin: Origin::Written(site),
                receiver: root.receiver,
            });
        }
    }

    /// Enqueue a definition on first discovery, including isolated graph nodes.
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

    /// Drain the worklist. Operand reads describe module construction, so their
    /// targets are never scheduled from here.
    fn open_all(&mut self, linker: &Linker) -> Result<(), LinkError> {
        while let Some(definition) = self.pending.pop() {
            match definition.origin {
                Origin::Written(site) => {
                    for part in linker.bound.written_parts(site) {
                        let opened = linker.open_part(site, definition.receiver, part)?;
                        for root in opened.roots {
                            self.member(linker, root);
                        }
                        for (_, target) in &opened.reads {
                            if let Target::Definition(target) = target {
                                self.dependency(definition, *target);
                            }
                        }
                        self.reads
                            .insert((site, definition.receiver, part), opened.reads);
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
