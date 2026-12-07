//! Context-aware display and serialization traits shared across Kola.
//!
//! [`DisplayWith`] and [`SerializeWith`] pass borrowed context to the formatter
//! or serializer. Interners and the runtime heap use these traits to render
//! values that contain keys or arena handles.

use std::fmt;

/// Format a value using a borrowed context of type `T`.
pub trait DisplayWith<T> {
    /// Write the value to `f` using `t` to resolve any contextual data.
    fn fmt(&self, f: &mut fmt::Formatter<'_>, t: &T) -> fmt::Result;
}

/// Serialize a value using a borrowed context of type `T`.
pub trait SerializeWith<T> {
    /// Serialize the value using `t` to resolve any contextual data.
    fn serialize<S>(&self, serializer: S, t: &T) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer;
}

/// Extract the payload from any of the listed single-field enum variants.
/// Other variants yield `None`.
#[macro_export]
macro_rules! as_variant {
    ($enum: expr, $($variant: path), *) => {
        match $enum {
            $( $variant(inner) )|* => ::core::option::Option::Some(inner),
            _ => ::core::option::Option::None
        }
    }
}
