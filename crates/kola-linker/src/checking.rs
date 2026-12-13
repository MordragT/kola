//! Collect contextual reads, order their dependencies, and check selection demands.
//!
//! Scheduling a member opens its winner and retained contracts in its receiver.
//! A closure demand additionally rejects any transitive read of an outstanding
//! value. The entry file's public `main`, when present, has an implicit demand.

use std::collections::{BTreeMap, BTreeSet};

use kola_bindings::{BoundProgram, DeclarationSite, ReferenceId, TreeSite};
use kola_collections::{DependencyGraph, Reach};

use crate::{
    At, Definition, LinkError, Member, Origin, Part, Receiver, Root, SourceLinkError, Target,
    diagnostic,
    link::{Demand, LinkContext},
    open::open_part,
    receiver::{ReceiverBuilder, Receivers},
};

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

/// Contextual reads and dependencies discovered while checking declarations.
#[derive(Default)]
pub(super) struct Checking {
    members: BTreeSet<Root>,
    dependencies: DependencyGraph<Definition>,
    /// One written witness per definition that reads an assumption directly.
    sources: BTreeMap<Definition, (TreeSite<ReferenceId>, Root)>,
    reads: ReadTable,
}

impl Checking {
    /// Check the winner and every retained obligation of one public member.
    pub(super) fn expand_member(
        &mut self,
        root: Root,
        member: &Member,
        context: &mut LinkContext<'_>,
    ) {
        if self.members.insert(root) {
            for definition in member.definitions_to_open(root.receiver) {
                context.schedule_definition(definition);
            }
        }
    }

    /// Order definitions, then verify every selection demand before returning the reads.
    pub(super) fn finish(
        self,
        bound: &BoundProgram,
        receivers: &Receivers,
        demands: &[Demand],
    ) -> Result<Checked, LinkError> {
        let order = self.dependencies.topological_sort().map_err(|cycle| {
            let path = cycle.path();
            let span = |definition: &Definition| diagnostic::origin(bound, definition.origin);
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
            self.check_demands(bound, receivers, demands, &reached)?;
        }
        Ok(Checked {
            reads: self.reads,
            order,
            members: self.members,
        })
    }

    /// Record the edge even when a different occurrence already discovered its target.
    fn dependency(&mut self, from: Definition, to: Definition, context: &mut LinkContext<'_>) {
        self.dependencies.add_dependency(from, to);
        context.schedule_definition(to);
    }

    /// Concrete reads contribute graph edges. Symbolic reads identify where a dependency
    /// chain can end at an outstanding slot. Operand targets were handled in construction.
    fn record_read(
        &mut self,
        from: Definition,
        read: TreeSite<ReferenceId>,
        target: &Target,
        context: &mut LinkContext<'_>,
    ) {
        let outstanding = match *target {
            Target::Definition(to) => return self.dependency(from, to, context),
            Target::Module(_) => return,
            Target::Assumption { receiver, key } => Root::new(receiver, key),
        };
        self.sources.entry(from).or_insert((read, outstanding));
    }

    /// Require each selected winner and its retained contracts to be closed.
    fn check_demands(
        &self,
        bound: &BoundProgram,
        receivers: &Receivers,
        demands: &[Demand],
        reached: &Reach<Definition>,
    ) -> Result<(), LinkError> {
        for demand in demands {
            let root = demand.root;
            let member = receivers
                .surface(root.receiver)
                .and_then(|surface| surface.member(root.key))
                .expect("a demand names an existing member");
            if let Some(path) = member
                .definitions_to_open(root.receiver)
                .find_map(|definition| reached.chain(definition))
            {
                let cause = self.open_dependency(path);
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

    /// Open the written parts or follow the anchored target of a forwarder.
    pub(super) fn open_definition(
        &mut self,
        definition: Definition,
        builder: &mut ReceiverBuilder,
        context: &mut LinkContext<'_>,
    ) -> Result<(), LinkError> {
        // Definitions without reads still need a position in the dependency order.
        self.dependencies.add_node(definition);
        match definition.origin {
            Origin::Written(site) => {
                for part in Part::written_at(builder.bound(), site)
                    .into_iter()
                    .flatten()
                {
                    let reads = open_part(builder, context, site, definition.receiver, part)?;
                    for (id, target) in &reads {
                        self.record_read(definition, site.tree.site(*id), target, context);
                    }
                    self.reads.insert((site, definition.receiver, part), reads);
                }
            }
            Origin::Forwarded { provider, key } => {
                let target = Definition {
                    origin: builder.winner(provider, key)?,
                    receiver: provider,
                };
                context.require_closed(
                    Root::new(provider, key),
                    At::Forwarder(Root::new(definition.receiver, key)),
                );
                self.dependency(definition, target, context);
            }
            Origin::MergedModule(_) => unreachable!("a generated module has no body to open"),
        }
        Ok(())
    }
}
