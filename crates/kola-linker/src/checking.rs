//! Collect contextual reads, order their dependencies, and check selection demands.

use crate::{
    Definition, LinkError, Linker, Origin, Part, Receiver, Target,
    open::DeclarationParts,
    receiver::{At, Demand, Root, Seed},
};
use kola_binder::{DeclarationSite, ReferenceId, TreeId, TreeSite};
use kola_collections::DependencyGraph;
use kola_tree::node::Vis;
use std::collections::{BTreeMap, BTreeSet};

#[cfg(test)]
mod tests;

/// Reads from one part of a written declaration interpreted in a particular receiver.
pub(super) type ReadTable = BTreeMap<(DeclarationSite, Receiver, Part), Vec<(ReferenceId, Target)>>;

/// A witness from the selected winner or a retained contract to an unresolved read.
#[derive(Debug, PartialEq, Eq)]
pub struct OpenDependency {
    /// Contextual definitions in dependency order from the selected member to the reader.
    pub path: Vec<Definition>,
    /// The assumption read or symbolic projection in the last definition.
    pub read: TreeSite<ReferenceId>,
    /// The unresolved slot, or the assumed module at the head of the projection.
    pub outstanding: Root,
}

impl Root {
    /// Enumerate the winner and every retained contract interpreted in this receiver.
    fn definitions(self, linker: &Linker) -> impl Iterator<Item = Definition> + '_ {
        let member = linker
            .surface(self.receiver)
            .and_then(|surface| surface.member(self.key))
            .expect("a root names an existing member");
        member
            .winner
            .into_iter()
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
    /// Keep each selection for the closure check, even when its root was already scheduled.
    demands: Vec<Demand>,
    scheduled: BTreeSet<Definition>,
    pending: Vec<Definition>,
    dependencies: DependencyGraph<Definition>,
    /// One written witness per definition that reads an assumption directly.
    sources: BTreeMap<Definition, (TreeSite<ReferenceId>, Root)>,
    reads: ReadTable,
}

impl Checking {
    /// Open every required definition and collect its reads, dependencies, and selection demands.
    pub(super) fn collect(linker: &Linker) -> Result<Self, LinkError> {
        let mut work = Self::default();
        for seed in linker.receivers.seeds() {
            work.seed(linker, seed);
        }
        work.open_all(linker)?;
        Ok(work)
    }

    /// Order definitions, then verify every selection demand before returning the reads.
    pub(super) fn finish(self, linker: &Linker) -> Result<(ReadTable, Vec<Definition>), LinkError> {
        let order = self
            .dependencies
            .topological_sort()
            .map_err(|cycle| LinkError::DependencyCycle(cycle.path().to_vec()))?;
        self.check_demands(linker)?;
        Ok((self.reads, order))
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

    /// A validation boundary: every member of the receiver's public surface.
    fn surface(&mut self, linker: &Linker, receiver: Receiver) {
        let surface = linker
            .surface(receiver)
            .expect("checking root has a surface");
        for (&key, _) in surface.members() {
            self.member(linker, Root { receiver, key });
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

    /// Concrete reads contribute graph edges. Symbolic reads identify where a dependency
    /// chain can end at an outstanding slot. Operand targets were handled in construction.
    fn record_read(&mut self, from: Definition, read: TreeSite<ReferenceId>, target: &Target) {
        let outstanding = match *target {
            Target::Definition(to) => return self.dependency(from, to),
            Target::Module(_) => return,
            Target::Assumption { receiver, key } => Root::new(receiver, key),
            Target::Projection { receiver, head, .. } => Root::new(receiver, head),
        };
        self.sources.entry(from).or_insert((read, outstanding));
    }

    /// Check selection demands once all contextual reads are known and cycles have been checked.
    fn check_demands(&self, linker: &Linker) -> Result<(), LinkError> {
        if self.sources.is_empty() || self.demands.is_empty() {
            return Ok(());
        }
        let reached = self
            .dependencies
            .dependents_closure(self.sources.keys().copied());
        for demand in &self.demands {
            let Some(mut reader) = demand
                .root
                .definitions(linker)
                .find(|d| reached.contains_key(d))
            else {
                continue;
            };

            // Each predecessor is one step closer to a direct symbolic read.
            let mut path = vec![reader];
            while let Some(next) = reached[&reader] {
                reader = next;
                path.push(reader);
            }
            let (read, outstanding) = self.sources[&reader];
            return Err(LinkError::SelectsOpenMember {
                at: demand.at,
                selected: demand.root,
                cause: Box::new(OpenDependency {
                    path,
                    read,
                    outstanding,
                }),
            });
        }
        Ok(())
    }

    /// Drain the worklist. Operand reads describe module construction, so their
    /// targets are never scheduled from here.
    fn open_all(&mut self, linker: &Linker) -> Result<(), LinkError> {
        while let Some(definition) = self.pending.pop() {
            match definition.origin {
                Origin::Written(site) => {
                    for part in linker.bound.written_parts(site) {
                        let opened = linker.open_part(site, definition.receiver, part)?;
                        for demand in opened.demands {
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
                    let Target::Definition(target) = linker.lookup(provider, key)? else {
                        unreachable!("a generated forwarder selects a provider winner");
                    };
                    self.demand(
                        linker,
                        Demand {
                            root: Root::new(provider, key),
                            at: At::Forwarder(Root::new(definition.receiver, key)),
                        },
                    );
                    self.dependency(definition, target);
                }
            }
        }
        Ok(())
    }
}
