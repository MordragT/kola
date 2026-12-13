//! Derive the formatting implementations used by `kola-print`.
//!
//! The `Notate` derive implements the formatting trait for a caller-supplied
//! context. The context can format child values, and attributes control how
//! individual fields appear. The parent crate re-exports the derive alongside
//! the trait and shows a complete rendering example.

use proc_macro::TokenStream;
use syn::{DeriveInput, parse_macro_input};

mod notate;

/// Generates a `Notate` implementation for the context type specified by
/// `#[notate(with = Context)]`.
///
/// Set the heading with `#[notate(name = "Name", color = "red")]`. The default
/// heading is the type name in bright blue.
///
/// Named fields support `skip`, `display`, and `custom = "function_name"` in
/// their `#[notate(...)]` attributes. By default, the macro calls the context's
/// `Notate` implementation for the field type. Fields rendered with
/// `Arena::empty()` omit their label and separator.
#[proc_macro_derive(Notate, attributes(notate))]
pub fn derive_notate(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input as DeriveInput);

    match notate::generate_notate_impl(&input) {
        Ok(tokens) => tokens,
        Err(err) => err.to_compile_error().into(),
    }
}
