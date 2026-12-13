//! Public members available before any body is opened in a receiver.
//!
//! Plan composition one level at a time. The receiver builder resolves shared
//! children and publishes a new surface, preserving the operands' surfaces.

use crate::{Definition, LinkQueryError, Receiver, Target};
use kola_bindings::{DeclarationForm, DeclarationSite, Declarations, TreeId};
use kola_tree::node::{AnyName, ModuleOp, Vis};
use std::{
    cmp::Ordering,
    collections::{BTreeMap, BTreeSet},
    ops::Index,
};

/// The source of a winning provision. Forwarded values keep their original
/// provider receiver. Compatible union compares origins after resolving shared children.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Origin {
    Written(DeclarationSite),
    Forwarded {
        provider: Receiver,
        key: AnyName,
    },
    /// A recursively composed child whose surface has already been published.
    MergedModule(Receiver),
}

/// The winner and retained value obligations for a public name.
///
/// `with` and `over` retain obligations from both operands, including obligations
/// with a winner. `using` retains the consumer's obligations and checks the
/// provider at its own boundary.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Member {
    pub winner: Option<Origin>,
    pub obligations: BTreeSet<DeclarationSite>,
}

impl Member {
    /// Enumerate the definitions to open for a winner and its retained contracts.
    pub(super) fn definitions_to_open(
        &self,
        receiver: Receiver,
    ) -> impl Iterator<Item = Definition> + '_ {
        self.winner
            .into_iter()
            .filter(|origin| !matches!(origin, Origin::MergedModule(_)))
            .chain(self.obligations.iter().copied().map(Origin::Written))
            .map(move |origin| Definition { origin, receiver })
    }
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

    /// Find a slot and translate its winner or outstanding requirement to a target.
    pub(super) fn lookup_target(
        &self,
        receiver: Receiver,
        key: AnyName,
    ) -> Result<Target, LinkQueryError> {
        let member = self
            .member(key)
            .ok_or(LinkQueryError::MissingMember(receiver, key))?;

        Ok(match member.winner {
            Some(origin) => Target::Definition(Definition { origin, receiver }),
            None => Target::Assumption { receiver, key },
        })
    }

    /// Enumerate winners and obligations.
    pub fn members(&self) -> impl Iterator<Item = (&AnyName, &Member)> {
        self.0.iter()
    }

    /// Enumerate public names that still need a winner in this receiver.
    pub fn outstanding(&self) -> impl Iterator<Item = AnyName> + '_ {
        self.0
            .iter()
            .filter_map(|(&name, member)| member.winner.is_none().then_some(name))
    }

    /// Whether every public slot in this surface has a winner. A child can remain
    /// open, and a winner can still depend on an outstanding value.
    pub fn is_complete(&self) -> bool {
        self.outstanding().next().is_none()
    }

    /// Compute the local choices and retained obligations before descending into children.
    pub(super) fn composition<'a>(
        &'a self,
        right: &'a Self,
        op: ModuleOp,
    ) -> impl Iterator<Item = (AnyName, Decision, BTreeSet<DeclarationSite>)> + 'a {
        zip_with(&self.0, &right.0, move |&key, left, right| {
            let decision = decide(op, key, left, right);
            let mut obligations = left
                .map(|member| member.obligations.clone())
                .unwrap_or_default();
            if op != ModuleOp::Using
                && let Some(right) = right
            {
                obligations.extend(&right.obligations);
            }
            (key, decision, obligations)
        })
    }

    /// Publish the planned winner and obligations for one member of a new surface.
    pub(super) fn insert(&mut self, key: AnyName, member: Member) {
        self.0.insert(key, member);
    }
}

/// The winner decision for one public name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Decision {
    Omit,
    Keep(Option<Origin>),
    Forward,
    Descend { left: Origin, right: Origin },
    Conflict(Origin, Origin),
}

/// Decide a winner or the work needed to obtain one, without resolving any receivers.
fn decide(op: ModuleOp, key: AnyName, left: Option<&Member>, right: Option<&Member>) -> Decision {
    if op == ModuleOp::Using && left.is_none() {
        return Decision::Omit;
    }

    let l = left.and_then(|m| m.winner);
    let r = right.and_then(|m| m.winner);
    match (op, l, r) {
        (ModuleOp::With | ModuleOp::Using, Some(left), Some(right))
            if left != right && matches!(key, AnyName::Module(_)) =>
        {
            Decision::Descend { left, right }
        }
        (ModuleOp::With, Some(left), Some(right)) if left != right => {
            Decision::Conflict(left, right)
        }
        (ModuleOp::Using, None, Some(_)) => Decision::Forward,
        (ModuleOp::Using, winner, _) => Decision::Keep(winner),
        (_, left, right) => Decision::Keep(left.or(right)),
    }
}

/// Visit each key in sorted order with the entries from either map.
fn zip_with<'a, K: Ord, V, W>(
    left: &'a BTreeMap<K, V>,
    right: &'a BTreeMap<K, V>,
    mut combine: impl FnMut(&'a K, Option<&'a V>, Option<&'a V>) -> W + 'a,
) -> impl Iterator<Item = W> + 'a {
    let mut left = left.iter().peekable();
    let mut right = right.iter().peekable();
    std::iter::from_fn(move || {
        let (a, b) = match (left.peek(), right.peek()) {
            (Some((a, _)), Some((b, _))) => match a.cmp(b) {
                Ordering::Less => (left.next(), None),
                Ordering::Equal => (left.next(), right.next()),
                Ordering::Greater => (None, right.next()),
            },
            (Some(_), None) => (left.next(), None),
            (None, Some(_)) => (None, right.next()),
            (None, None) => return None,
        };
        let key = a.or(b)?.0;
        Some(combine(
            key,
            a.map(|(_, value)| value),
            b.map(|(_, value)| value),
        ))
    })
}

/// The public surface of every literal and composition built so far.
#[derive(Debug, Default)]
pub(crate) struct Surfaces(BTreeMap<Receiver, Surface>);

impl Surfaces {
    /// Publish the surface of a newly built composition.
    pub(crate) fn insert(&mut self, receiver: Receiver, surface: Surface) {
        self.0.insert(receiver, surface);
    }

    /// The surface of a receiver, or `None` for one this table never produced.
    /// Use this at API boundaries that accept arbitrary receivers.
    pub(crate) fn get(&self, receiver: Receiver) -> Option<&Surface> {
        self.0.get(&receiver)
    }

    /// The origin currently winning `key` in `receiver`.
    pub(crate) fn winner(
        &self,
        receiver: Receiver,
        key: AnyName,
    ) -> Result<Origin, LinkQueryError> {
        let member = self
            .get(receiver)
            .ok_or(LinkQueryError::UnknownReceiver(receiver))?
            .member(key)
            .ok_or(LinkQueryError::MissingMember(receiver, key))?;
        member
            .winner
            .ok_or(LinkQueryError::Outstanding(receiver, key))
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

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8PathBuf;
    use kola_interner::{PathInterner, StrInterner};
    use kola_tree::{
        node::{Bind, ModuleName, ValueName},
        prelude::{Id, ModuleKey},
    };

    #[test]
    fn zip_visits_the_union_in_key_order() {
        let left = BTreeMap::from([(1, 'a'), (3, 'b'), (5, 'c')]);
        let right = BTreeMap::from([(2, 'd'), (3, 'e'), (4, 'f')]);
        let actual: Vec<_> =
            zip_with(&left, &right, |&key, a, b| (key, a.copied(), b.copied())).collect();
        assert_eq!(
            actual,
            [
                (1, Some('a'), None),
                (2, None, Some('d')),
                (3, Some('b'), Some('e')),
                (4, None, Some('f')),
                (5, Some('c'), None),
            ]
        );
    }

    #[test]
    fn decides_public_winners_and_shared_children() {
        let mut names = StrInterner::default();
        let value = ValueName::new(names.intern("value")).into();
        let child = ModuleName::new(names.intern("child")).into();
        let file = PathInterner::default().intern(Utf8PathBuf::from("test"));
        let tree = TreeId::new(file, ModuleKey::new(0));
        let origins = [
            Origin::Written(tree.site(Bind::Value(Id::new(0)))),
            Origin::Written(tree.site(Bind::Value(Id::new(1)))),
            Origin::Written(tree.site(Bind::Module(Id::new(0)))),
            Origin::Written(tree.site(Bind::Module(Id::new(1)))),
        ];
        let [a, b, c, d] = origins.map(|origin| Member {
            winner: Some(origin),
            ..Member::default()
        });
        let [a_origin, b_origin, left, right] = origins;
        let slot = Member::default();
        use ModuleOp::*;
        for (op, key, lhs, rhs, expected) in [
            (With, value, None, Some(&a), Decision::Keep(Some(a_origin))),
            (With, value, Some(&slot), None, Decision::Keep(None)),
            (
                With,
                value,
                Some(&a),
                Some(&a),
                Decision::Keep(Some(a_origin)),
            ),
            (
                With,
                value,
                Some(&a),
                Some(&b),
                Decision::Conflict(a_origin, b_origin),
            ),
            (
                Over,
                value,
                Some(&a),
                Some(&b),
                Decision::Keep(Some(a_origin)),
            ),
            (Over, child, Some(&c), Some(&d), Decision::Keep(Some(left))),
            (Using, value, None, Some(&b), Decision::Omit),
            (Using, value, Some(&slot), Some(&b), Decision::Forward),
            (Using, value, Some(&slot), None, Decision::Keep(None)),
            (
                Using,
                value,
                Some(&a),
                Some(&b),
                Decision::Keep(Some(a_origin)),
            ),
            (
                With,
                child,
                Some(&c),
                Some(&d),
                Decision::Descend { left, right },
            ),
            (
                Using,
                child,
                Some(&c),
                Some(&d),
                Decision::Descend { left, right },
            ),
            (With, child, Some(&c), Some(&c), Decision::Keep(Some(left))),
        ] {
            assert_eq!(decide(op, key, lhs, rhs), expected, "{op:?} {key:?}");
        }
    }
}
