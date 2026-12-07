//! Traverse values while applying caller-defined substitutions.
//!
//! [`Substitutable`] is generic over the substitution state. Containers forward
//! operations to their elements, and domain types define how replacement works.
//! The type checker supplies a substitution for type variables through
//! `kola-types`.
//!
//! Derive `Substitutable` for structs whose fields can forward the operation.
//! Use [`merge`] to combine optional replacement results when rebuilding a value.

pub use kola_subst_macro::Substitutable;

use indexmap::IndexMap;
use std::{
    borrow::Cow,
    collections::{BTreeMap, HashMap, VecDeque},
    hash::Hash,
};

/// A value to which a substitution of type `S` can be applied.
///
/// A `None` result from [`Self::try_apply`] lets callers reuse the original
/// value without cloning it.
pub trait Substitutable<S>: Sized {
    /// Return a replacement, or `None` to keep the original value.
    /// The substitution state can change in either case, for example to cache a lookup.
    fn try_apply(&self, s: &mut S) -> Option<Self>;

    /// Apply a substitution, returning `self` unchanged if nothing applied.
    fn apply(self, s: &mut S) -> Self {
        self.try_apply(s).unwrap_or(self)
    }

    /// Apply a substitution to this value in place.
    /// The default assigns any replacement from [`Self::try_apply`]. Containers
    /// can override this method to update their elements directly.
    fn apply_mut(&mut self, s: &mut S) {
        if let Some(new) = self.try_apply(s) {
            *self = new;
        }
    }

    /// Apply a substitution, borrowing when nothing changed.
    fn apply_cow(&self, s: &mut S) -> Cow<'_, Self>
    where
        Self: Clone,
    {
        match self.try_apply(s) {
            Some(t) => Cow::Owned(t),
            None => Cow::Borrowed(self),
        }
    }
}

impl<S> Substitutable<S> for ! {
    fn try_apply(&self, _s: &mut S) -> Option<Self> {
        None
    }
}

impl<S, T, U> Substitutable<S> for (T, U)
where
    T: Substitutable<S> + Clone,
    U: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        let mut result = None;

        if let Some(t) = self.0.try_apply(s) {
            result.get_or_insert_with(|| self.clone()).0 = t;
        }

        if let Some(u) = self.1.try_apply(s) {
            result.get_or_insert_with(|| self.clone()).1 = u;
        }

        result
    }
}

impl<S, T> Substitutable<S> for Option<T>
where
    T: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        match self {
            Some(t) => t.try_apply(s).map(Some),
            None => None,
        }
    }

    fn apply_mut(&mut self, s: &mut S) {
        if let Some(value) = self {
            value.apply_mut(s);
        }
    }
}

impl<S, T> Substitutable<S> for Vec<T>
where
    T: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        let mut result = None;

        for (i, item) in self.iter().enumerate() {
            if let Some(next) = item.try_apply(s) {
                result.get_or_insert_with(|| self.clone())[i] = next;
            }
        }

        result
    }

    fn apply_mut(&mut self, s: &mut S) {
        for item in self.iter_mut() {
            item.apply_mut(s);
        }
    }
}

impl<S, T> Substitutable<S> for VecDeque<T>
where
    T: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        let mut result = None;

        for (i, item) in self.iter().enumerate() {
            if let Some(next) = item.try_apply(s) {
                result.get_or_insert_with(|| self.clone())[i] = next;
            }
        }

        result
    }

    fn apply_mut(&mut self, s: &mut S) {
        for item in self.iter_mut() {
            item.apply_mut(s);
        }
    }
}

impl<S, K, V> Substitutable<S> for HashMap<K, V>
where
    K: Eq + Clone + Hash,
    V: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        let mut result = None;

        for (key, value) in self.iter() {
            if let Some(next) = value.try_apply(s) {
                result
                    .get_or_insert_with(|| self.clone())
                    .insert(key.clone(), next);
            }
        }

        result
    }

    fn apply_mut(&mut self, s: &mut S) {
        for value in self.values_mut() {
            value.apply_mut(s);
        }
    }
}

impl<S, K, V> Substitutable<S> for IndexMap<K, V>
where
    K: Eq + Clone + Hash,
    V: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        let mut result = None;

        for (key, value) in self.iter() {
            if let Some(next) = value.try_apply(s) {
                result
                    .get_or_insert_with(|| self.clone())
                    .insert(key.clone(), next);
            }
        }

        result
    }

    fn apply_mut(&mut self, s: &mut S) {
        for value in self.values_mut() {
            value.apply_mut(s);
        }
    }
}

impl<S, K, V> Substitutable<S> for BTreeMap<K, V>
where
    K: Ord + Clone,
    V: Substitutable<S> + Clone,
{
    fn try_apply(&self, s: &mut S) -> Option<Self> {
        let mut result = None;

        for (key, value) in self.iter() {
            if let Some(next) = value.try_apply(s) {
                result
                    .get_or_insert_with(|| self.clone())
                    .insert(key.clone(), next);
            }
        }

        result
    }
}

/// Combine two substitution results into a tuple when either has a replacement.
///
/// Call the fallback for a missing side only when the other side has a
/// replacement. If both sides are `None`, return `None` without calling either
/// fallback.
pub fn merge<A, B, DA, DB>(
    a: Option<A>,
    default_a: DA,
    b: Option<B>,
    default_b: DB,
) -> Option<(A, B)>
where
    DA: FnOnce() -> A,
    DB: FnOnce() -> B,
{
    match (a, b) {
        (Some(a), Some(b)) => Some((a, b)),
        (Some(a), None) => Some((a, default_b())),
        (None, Some(b)) => Some((default_a(), b)),
        (None, None) => None,
    }
}
