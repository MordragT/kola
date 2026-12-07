use std::{borrow::Borrow, fmt, hash::Hash};

use camino::Utf8Path;
use kola_utils::{DisplayWith, SerializeWith};
use serde::Serialize;

use crate::Interner;

/// Pairs a value with the interner used to resolve its keys for output.
///
/// The wrapper supports [`Display`](fmt::Display) when the value implements
/// [`DisplayWith`], and [`Serialize`] when it implements [`SerializeWith`].
pub struct WithInterner<'a, T, I> {
    pub value: &'a T,
    pub interner: &'a I,
}

impl<'a, T, I> WithInterner<'a, T, I> {
    pub fn new(value: &'a T, interner: &'a I) -> Self {
        Self { value, interner }
    }
}

impl<T, I> fmt::Display for WithInterner<'_, T, I>
where
    T: DisplayWith<I>,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.value.fmt(f, self.interner)
    }
}

impl<T, I> Serialize for WithInterner<'_, T, I>
where
    T: SerializeWith<I>,
{
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        self.value.serialize(serializer, self.interner)
    }
}

/// Display and serialization helpers for values that need a string or path interner.
pub trait InternerExt<B, S>: Sized
where
    B: ?Sized + ToOwned + Eq + Hash + 'static,
    <B as ToOwned>::Owned: Borrow<B> + 'static,
{
    /// Borrow the value and this interner together for output.
    fn with<'a, T>(&'a self, value: &'a T) -> WithInterner<'a, T, Interner<B, S>>;

    /// Format the value using this interner.
    #[inline]
    fn to_string<T>(&self, value: &T) -> String
    where
        T: DisplayWith<Interner<B, S>>,
    {
        self.with(value).to_string()
    }

    /// Serialize the value to pretty-printed JSON using this interner.
    #[inline]
    fn to_json<T>(&self, value: &T) -> serde_json::Result<String>
    where
        T: SerializeWith<Interner<B, S>>,
    {
        serde_json::to_string_pretty(&self.with(value))
    }
}

impl<S> InternerExt<str, S> for Interner<str, S> {
    fn with<'a, T>(&'a self, value: &'a T) -> WithInterner<'a, T, Interner<str, S>> {
        WithInterner::new(value, self)
    }
}

impl<S> InternerExt<Utf8Path, S> for Interner<Utf8Path, S> {
    fn with<'a, T>(&'a self, value: &'a T) -> WithInterner<'a, T, Interner<Utf8Path, S>> {
        WithInterner::new(value, self)
    }
}
