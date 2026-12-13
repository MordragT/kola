//! Queries over the bindings, receivers, and reads published by one link.

use std::collections::BTreeSet;

use kola_bindings::{BoundProgram, DeclarationSite, ReferenceId};
use kola_tree::node::{AnyName, ModuleName};

use crate::{
    Definition, ExprSite, LinkQueryError, Member, ModuleMember, Origin, Part, Receiver, Root,
    Surface, Target, checking::Checked, receiver::Receivers,
};

/// Bound files, receiver surfaces, and checked definitions published by one link.
pub struct LinkedProgram {
    entry: Receiver,
    bound: BoundProgram,
    receivers: Receivers,
    checked: Checked,
}

impl LinkedProgram {
    pub(super) fn new(
        entry: Receiver,
        bound: BoundProgram,
        receivers: Receivers,
        checked: Checked,
    ) -> Self {
        Self {
            entry,
            bound,
            receivers,
            checked,
        }
    }

    /// The receiver of the source file that seeded the link.
    pub fn entry(&self) -> Receiver {
        self.entry
    }

    /// Look up the receiver of an expression reached during this link.
    /// Use [`Self::module_member`] when the way a public member reaches that
    /// receiver also matters.
    pub fn receiver_of(&self, site: ExprSite) -> Result<Receiver, LinkQueryError> {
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

    /// Look up a public slot in a prepared surface. Outstanding slots supply assumptions.
    pub fn lookup(&self, receiver: Receiver, key: AnyName) -> Result<Target, LinkQueryError> {
        self.surface(receiver)
            .ok_or(LinkQueryError::UnknownReceiver(receiver))?
            .lookup_target(receiver, key)
    }

    /// Look up a public submodule's target and how selection reaches it.
    ///
    /// The same target can be [`ModuleMember::Contained`] through one member and
    /// [`ModuleMember::Anchored`] through another.
    pub fn module_member(
        &self,
        receiver: Receiver,
        name: ModuleName,
    ) -> Result<ModuleMember, LinkQueryError> {
        self.receivers.module_member(&self.bound, receiver, name)
    }

    /// Look up the public winner using the provider and key saved by [`Origin::Forwarded`].
    ///
    /// # Panics
    ///
    /// Panics if the provider or key is absent, or if the slot has no winner.
    pub fn forward_target(&self, provider: Receiver, key: AnyName) -> Definition {
        self.winner(provider, key)
            .expect("generated forwarder has a provider winner")
    }

    /// The entry file's public `main` definition, when present.
    pub fn entry_definition(&self) -> Option<Definition> {
        self.winner(self.entry, self.bound.main_name()?.into())
    }

    /// Iterate over public members whose winner and contracts were scheduled for checking.
    pub fn checked_members(&self) -> impl Iterator<Item = Root> + '_ {
        self.checked.members.iter().copied()
    }

    /// Inspect a member's winner and retained contract sites in the given receiver.
    pub fn member(&self, root: Root) -> Option<&Member> {
        self.surface(root.receiver)?.member(root.key)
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

    /// Look up a public winner, including a forwarder or generated child module.
    /// Unknown receivers, absent keys and outstanding slots yield `None`.
    pub fn winner(&self, receiver: Receiver, key: AnyName) -> Option<Definition> {
        let origin = self.surface(receiver)?.member(key)?.winner?;
        Some(Definition { origin, receiver })
    }
}
