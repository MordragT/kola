//! Public members available before any body is opened in a receiver.
//!
//! Union and forwarding clone the left member map, including its obligation sets,
//! so each operand remains available under its original receiver. Long composition
//! chains can retain many copies. A persistent map could share unchanged entries
//! if profiling shows this cost matters.

use crate::{LinkError, Receiver};
use kola_binder::{DeclarationForm, DeclarationSite, Declarations, TreeId};
use kola_tree::node::{AnyName, Vis};
use std::collections::{BTreeMap, BTreeSet};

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
    pub(crate) fn using(
        &self,
        provider: Receiver,
        offered: &Self,
    ) -> Result<(Self, Vec<Origin>), LinkError> {
        if !offered.is_complete() {
            return Err(LinkError::Incomplete(provider));
        }

        let mut result = self.clone();
        let mut modules = Vec::new();
        for (&key, member) in &mut result.0 {
            if member.winner.is_some() {
                continue;
            }

            if let Some(winner) = offered.member(key).and_then(|m| m.winner) {
                if matches!(key, AnyName::Module(_)) {
                    modules.push(winner);
                }
                member.winner = Some(Origin::Forwarded { provider, key });
            }
        }
        Ok((result, modules))
    }
}
