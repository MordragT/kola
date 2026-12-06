//! Link a bound Kola program and resolve its references under composition.
//!
//! [`Linker::new`] constructs receivers and their public [`Surface`]s. A receiver
//! identifies the module in which a declaration is used. Public references look
//! up members in that receiver, while private references keep their lexical
//! declaration and use the incoming receiver for its public dependencies.
//!
//! `with` combines shared children recursively. `using` descends through shared
//! children and fills the consumer's outstanding value slots with anchored
//! forwarders. `over` chooses whole submodule winners.
//!
//! Once construction finishes, [`Linker::open`] resolves the references in a
//! declaration part against a receiver. A qualified read can use an outstanding
//! value as an assumption while its path stays relative through contained
//! children. [`Linker::resolve`] opens the declarations required for whole-program
//! checking, orders their dependencies, and verifies that anchored selections
//! and the entry file's public `main`, when present, reach no outstanding values.

mod checking;
mod open;
pub mod print;
mod receiver;
mod surface;

pub use checking::OpenDependency;
pub use open::{Definition, Part, Target};
pub use receiver::{At, ExprSite, ModuleMember, Receiver, Root};
pub use surface::{Member, Origin, Surface};

use std::collections::BTreeSet;

use checking::{Checked, Checking};
use kola_binder::{BoundProgram, DeclarationSite, ReferenceId, SourceSite};
use kola_span::SourceId;
use kola_tree::node::{AnyName, ModuleMergeExpr, ModuleName};
use receiver::Receivers;

/// Structural failures found while building receivers or opening declarations.
#[derive(Debug, PartialEq, Eq)]
pub enum LinkError {
    // Construction.
    MissingFile(SourceId),
    Conflict(AnyName, Origin, Origin),
    MissingMember(Receiver, AnyName),
    /// A module path requires a winner for an existing public slot.
    Outstanding(Receiver, AnyName),
    InvalidModuleExpression,
    ModuleCycle(Vec<ExprSite>),
    /// Recursive composition revisited an active pair of operand receivers.
    DeepMergeCycle {
        merge: SourceSite<ModuleMergeExpr>,
        path: Vec<ModuleName>,
        /// Ordered operand pairs on the cycle, with the first repeated at the end.
        pairs: Vec<(Receiver, Receiver)>,
    },
    /// A shared child contained incompatible provisions.
    NestedConflict {
        merge: SourceSite<ModuleMergeExpr>,
        path: Vec<ModuleName>,
        conflict: Box<LinkError>,
    },
    NoLexicalParent(Receiver),

    // Opening and checking.
    UnknownDeclaration(DeclarationSite),
    UnknownReceiver(Receiver),
    ReceiverNotPrepared(ExprSite),
    /// A selection named a key absent from the public surface.
    SelectsMissing {
        at: At,
        receiver: Receiver,
        key: AnyName,
    },
    /// A selection named a member that has no winner in its receiver.
    SelectsOutstanding {
        at: At,
        receiver: Receiver,
        key: AnyName,
    },
    /// The selected winner or a retained contract reaches an outstanding slot.
    SelectsOpenMember {
        at: At,
        selected: Root,
        cause: Box<OpenDependency>,
    },
    DependencyCycle(Vec<Definition>),

    /// The program entry still has outstanding members.
    Incomplete(Receiver),
}

impl LinkError {
    /// Attach the selecting occurrence to an absent or outstanding member lookup.
    fn at_selection(self, at: At) -> Self {
        match self {
            Self::MissingMember(receiver, key) => Self::SelectsMissing { at, receiver, key },
            Self::Outstanding(receiver, key) => Self::SelectsOutstanding { at, receiver, key },
            other => other,
        }
    }

    /// Add the child step through which this written merge reached a failure.
    fn within_merge(mut self, site: SourceSite<ModuleMergeExpr>, name: ModuleName) -> Self {
        match &mut self {
            Self::DeepMergeCycle { merge, path, .. } | Self::NestedConflict { merge, path, .. }
                if *merge == site =>
            {
                path.insert(0, name);
                self
            }
            Self::Conflict(..) => Self::NestedConflict {
                merge: site,
                path: vec![name],
                conflict: Box::new(self),
            },
            _ => self,
        }
    }
}

/// Owns the bound syntax and the finished receivers.
pub struct Linker {
    bound: BoundProgram,
    receivers: Receivers,
}

impl Linker {
    /// Build the receiver of every module expression in the program.
    pub fn new(bound: BoundProgram) -> Result<Self, LinkError> {
        let mut builder = Receivers::builder(&bound);
        builder.build_all()?;
        let receivers = builder.finish();
        Ok(Self { bound, receivers })
    }

    /// Look up the receiver of a module expression prepared by [`Linker::new`].
    /// Use [`Linker::module_member`] when the way a public member reaches that
    /// receiver also matters.
    pub fn receiver_of(&self, site: ExprSite) -> Result<Receiver, LinkError> {
        self.receivers
            .prepared_module(site)
            .map(ModuleMember::receiver)
    }

    /// Access lexical bindings and recover the syntax of an occurrence or declaration.
    pub fn bound(&self) -> &BoundProgram {
        &self.bound
    }

    /// Read the public surface of a receiver, including a generated child.
    pub fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.receivers.surface(receiver)
    }

    /// Look up a public submodule's target and how selection reaches it.
    ///
    /// The same target can be [`ModuleMember::Contained`] through one member and
    /// [`ModuleMember::Anchored`] through another.
    pub fn module_member(
        &self,
        receiver: Receiver,
        name: ModuleName,
    ) -> Result<ModuleMember, LinkError> {
        self.receivers.module_member(&self.bound, receiver, name)
    }

    /// Look up the current public winner in this receiver.
    fn winner(&self, receiver: Receiver, key: AnyName) -> Option<Definition> {
        let origin = self.surface(receiver)?.member(key)?.winner?;
        Some(Definition { origin, receiver })
    }

    /// Find the public entry-point member and its winner in the requested file.
    fn entry_member(&self, entry: Receiver) -> Option<(Root, Definition)> {
        let root = Root::new(entry, self.bound.main_name()?);
        Some((root, self.winner(root.receiver, root.key)?))
    }

    /// A checked forwarder always names a public winner in its saved provider receiver.
    pub fn forward_target(&self, provider: Receiver, key: AnyName) -> Definition {
        self.winner(provider, key)
            .expect("generated forwarder has a provider winner")
    }

    /// Validate selections and prepare contextual reads and a dependency-first definition order.
    ///
    /// Every public slot in the entry file's own surface must have a winner. If
    /// the file has a public `main`, its dependencies must also be closed, including
    /// any dependencies reached through a contained child.
    pub fn resolve(self, entry_file: SourceId) -> Result<ResolvedProgram, LinkError> {
        let entry = Receiver::of_file(&self.bound, entry_file)?;
        self.require_entry_complete(entry)?;

        let work = Checking::collect(&self, entry)?;
        let checked = work.finish(&self)?;

        Ok(ResolvedProgram {
            entry,
            linker: self,
            checked,
        })
    }

    /// Require the entry file's own surface to have a winner for every slot.
    fn require_entry_complete(&self, entry: Receiver) -> Result<(), LinkError> {
        let surface = self.surface(entry).expect("a file root has a surface");
        if surface.is_complete() {
            Ok(())
        } else {
            Err(LinkError::Incomplete(entry))
        }
    }
}

/// Prepared reads and dependency-first definition order for the requested entry file.
pub struct ResolvedProgram {
    pub entry: Receiver,
    pub linker: Linker,
    checked: Checked,
}

impl ResolvedProgram {
    /// The entry file's public `main` definition, when present.
    pub fn entry_definition(&self) -> Option<Definition> {
        self.linker
            .entry_member(self.entry)
            .map(|(_, winner)| winner)
    }

    /// Iterate over public members whose winner and contracts were scheduled for checking.
    pub fn checked_members(&self) -> impl Iterator<Item = Root> + '_ {
        self.checked.members.iter().copied()
    }

    /// Inspect a member's winner and retained contract sites in the given receiver.
    pub fn member(&self, root: Root) -> Option<&Member> {
        self.linker.surface(root.receiver)?.member(root.key)
    }

    /// Iterate over checked public values with retained contracts.
    /// Each item includes the member, its optional winner, and its contract sites.
    pub fn checked_value_contracts(
        &self,
    ) -> impl Iterator<Item = (Root, Option<Definition>, &BTreeSet<DeclarationSite>)> + '_ {
        self.checked_members()
            .filter(|root| matches!(root.key, AnyName::Value(_)))
            .filter_map(|root| {
                let member = self.member(root).expect("checked member exists");
                if member.obligations.is_empty() {
                    return None;
                }
                let winner = member.winner.map(|origin| Definition {
                    origin,
                    receiver: root.receiver,
                });
                Some((root, winner, &member.obligations))
            })
    }

    /// Iterate over contextual definitions and retained contracts in dependency-first order.
    /// Generated child modules are represented by their surfaces.
    pub fn definitions(&self) -> impl Iterator<Item = Definition> + '_ {
        self.checked.order.iter().copied()
    }

    /// Borrow the prepared reads for a written declaration part.
    /// A written part with zero reads yields an empty slice.
    /// An absent or unprepared part yields `None`, as does a generated origin.
    pub fn reads(&self, definition: Definition, part: Part) -> Option<&[(ReferenceId, Target)]> {
        let Origin::Written(site) = definition.origin else {
            return None;
        };
        self.checked
            .reads
            .get(&(site, definition.receiver, part))
            .map(Vec::as_slice)
    }

    /// Whether this written part was prepared, including parts with zero references.
    pub fn has_part(&self, definition: Definition, part: Part) -> bool {
        self.reads(definition, part).is_some()
    }

    /// Access the original syntax and lexical bindings.
    pub fn bound(&self) -> &BoundProgram {
        self.linker.bound()
    }

    /// Look up a public winner, including a forwarder or generated child module.
    /// Unknown receivers, absent keys and outstanding slots yield `None`.
    pub fn winner(&self, receiver: Receiver, key: AnyName) -> Option<Definition> {
        self.linker.winner(receiver, key)
    }
}
