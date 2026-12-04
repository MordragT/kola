//! Public members available before any body is opened in a receiver.
//!
//! Union and forwarding clone the left member map, including its obligation sets,
//! so each operand remains available under its original receiver. Long composition
//! chains can retain many copies. A persistent map could share unchanged entries
//! if profiling shows this cost matters.

use crate::{LinkError, Receiver};
use kola_binder::{
    BoundProgram, DeclarationForm, DeclarationSite, Declarations, SourceSite, TreeId,
};
use kola_tree::node::{AnyName, Bind, ModuleBind, ModuleName, Vis};
use std::{
    collections::{BTreeMap, BTreeSet},
    ops::Index,
};

/// The identity compared when two provisions meet under `with`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Origin {
    Written(DeclarationSite),
    Forwarded { provider: Receiver, key: AnyName },
}

/// Every obligation survives composition, including those with a current winner.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Member {
    pub winner: Option<Origin>,
    pub obligations: BTreeSet<DeclarationSite>,
}

/// The public member table for one literal or composition.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Surface(BTreeMap<AnyName, Member>);

impl Surface {
    /// Build the literal's initial winners and obligations from the binder's headers.
    pub(crate) fn literal(tree: TreeId, headers: &Declarations) -> Self {
        let mut surface = Self::default();
        for (name, header) in headers.iter() {
            if header.visibility == Vis::Private {
                continue;
            }

            let site = tree.site(header.declaration);
            let member = surface.0.entry(name).or_default();
            match header.form {
                DeclarationForm::Definition => member.winner = Some(Origin::Written(site)),
                DeclarationForm::Requirement => {
                    member.obligations.insert(site);
                }
            }
        }
        surface
    }

    /// Inspect a member, including the contracts on an outstanding slot.
    pub fn member(&self, key: AnyName) -> Option<&Member> {
        self.0.get(&key)
    }

    /// Enumerate winners and obligations in all four namespaces.
    pub fn members(&self) -> impl Iterator<Item = (&AnyName, &Member)> {
        self.0.iter()
    }

    /// Enumerate public names that still need a winner in this receiver.
    pub fn outstanding(&self) -> impl Iterator<Item = AnyName> + '_ {
        self.0
            .iter()
            .filter_map(|(&name, member)| member.winner.is_none().then_some(name))
    }

    /// Completeness is local to this surface. A provided module may itself be open.
    pub fn is_complete(&self) -> bool {
        self.outstanding().next().is_none()
    }

    /// Compatible union checks winner identity. Preferential union keeps the left winner.
    pub(crate) fn union(&self, right: &Self, compatible: bool) -> Result<Self, LinkError> {
        let mut result = self.clone();
        for (&key, other) in &right.0 {
            let member = result.0.entry(key).or_default();
            if compatible
                && let (Some(a), Some(b)) = (member.winner, other.winner)
                && a != b
            {
                return Err(LinkError::Conflict(key, a, b));
            }
            member.winner = member.winner.or(other.winner);
            member.obligations.extend(&other.obligations);
        }
        Ok(result)
    }

    /// Introduce one anchored forwarder per matched outstanding key. The caller
    /// checks the returned module origins before publishing this surface.
    pub(crate) fn using(&self, provider: Receiver, offered: &Self) -> Self {
        let mut result = self.clone();

        for (&key, member) in &mut result.0 {
            if member.winner.is_some() {
                continue;
            }

            if offered.member(key).is_some_and(|m| m.winner.is_some()) {
                member.winner = Some(Origin::Forwarded { provider, key });
            }
        }
        result
    }
}

/// The public surface of every literal and composition built so far.
#[derive(Debug, Default)]
pub(crate) struct Surfaces(BTreeMap<Receiver, Surface>);

impl Surfaces {
    /// Build the surface of each bound literal. Compositions are added later with
    /// [`Surfaces::insert`].
    pub(crate) fn literals(bound: &BoundProgram) -> Self {
        let mut table = BTreeMap::new();
        for (tree, bindings) in bound.modules() {
            table.insert(
                Receiver::Literal(tree),
                Surface::literal(tree, &bindings.declarations),
            );
        }
        Self(table)
    }

    /// Publish the surface of a newly built composition.
    pub(crate) fn insert(&mut self, receiver: Receiver, surface: Surface) {
        self.0.insert(receiver, surface);
    }

    /// The surface of a receiver, or `None` for one this table never produced.
    /// Use this at API boundaries that accept arbitrary receivers.
    pub(crate) fn get(&self, receiver: Receiver) -> Option<&Surface> {
        self.0.get(&receiver)
    }

    pub(crate) fn contains(&self, receiver: Receiver) -> bool {
        self.0.contains_key(&receiver)
    }

    pub(crate) fn len(&self) -> usize {
        self.0.len()
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = (Receiver, &Surface)> {
        self.0
            .iter()
            .map(|(&receiver, surface)| (receiver, surface))
    }

    /// The origin currently winning `key` in `receiver`.
    pub(crate) fn winner(&self, receiver: Receiver, key: AnyName) -> Result<Origin, LinkError> {
        let member = self[receiver]
            .member(key)
            .ok_or(LinkError::MissingMember(receiver, key))?;
        member.winner.ok_or(LinkError::Outstanding(receiver, key))
    }

    /// Follow anchored forwarders until a written declaration supplies the origin.
    ///
    /// This terminates because a forwarder names a key that already had a winner in
    /// its provider when the composition was built, and a provider is always
    /// constructed before any composition that forwards from it. A chain therefore
    /// moves strictly toward earlier receivers.
    pub(crate) fn resolve_origin(&self, mut origin: Origin) -> Result<Origin, LinkError> {
        while let Origin::Forwarded { provider, key } = origin {
            origin = self.winner(provider, key)?;
        }
        Ok(origin)
    }

    /// The module declaration supplying a module winner, after following forwarders.
    pub(crate) fn module_declaration(
        &self,
        origin: Origin,
    ) -> Result<SourceSite<ModuleBind>, LinkError> {
        match self.resolve_origin(origin)? {
            Origin::Written(site) => match site.node {
                Bind::Module(node) => Ok(site.tree.site(node)),
                _ => Err(LinkError::InvalidModuleExpression),
            },
            Origin::Forwarded { .. } => unreachable!("resolve_origin removes forwarders"),
        }
    }

    /// The declaration of the public submodule `name` in `receiver`.
    pub(crate) fn submodule_declaration(
        &self,
        receiver: Receiver,
        name: ModuleName,
    ) -> Result<SourceSite<ModuleBind>, LinkError> {
        let origin = self.winner(receiver, AnyName::from(name))?;
        self.module_declaration(origin)
    }
}

/// Indexing asserts the invariant that every receiver in circulation has a surface.
/// Receivers from outside the linker go through [`Surfaces::get`] instead.
impl Index<Receiver> for Surfaces {
    type Output = Surface;

    fn index(&self, receiver: Receiver) -> &Surface {
        self.0
            .get(&receiver)
            .expect("a receiver is only handed out after its surface exists")
    }
}
