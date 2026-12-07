/// Determines whether a query result is represented directly or wrapped in `Option`.
pub trait Presence: Copy + 'static {
    /// The representation of a payload with this presence.
    type Wrap<T>;

    /// Transform a present payload while preserving its presence.
    fn map<T, U>(wrap: Self::Wrap<T>, f: impl FnOnce(T) -> U) -> Self::Wrap<U>;

    /// Convert either representation to an `Option`.
    fn into_option<T>(wrap: Self::Wrap<T>) -> Option<T>;
}

/// A query step that yields a result for each valid input ID.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct Required;

/// A query step whose result can be absent, represented by `Option`.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct Optional;

impl Presence for Required {
    type Wrap<T> = T;

    #[inline]
    fn map<T, U>(wrap: T, f: impl FnOnce(T) -> U) -> U {
        f(wrap)
    }

    #[inline]
    fn into_option<T>(wrap: T) -> Option<T> {
        Some(wrap)
    }
}

impl Presence for Optional {
    type Wrap<T> = Option<T>;

    #[inline]
    fn map<T, U>(wrap: Option<T>, f: impl FnOnce(T) -> U) -> Option<U> {
        wrap.map(f)
    }

    #[inline]
    fn into_option<T>(wrap: Option<T>) -> Option<T> {
        wrap
    }
}
