//! Lexical binding data shared between the binder and consumers of bound syntax.
//!
//! A [`BoundFile`] groups a file's original module trees with their declarations
//! and occurrence bindings. A [`BoundProgram`] indexes shared files by source ID.
//! A [`BoundFileProvider`] can serve the same artifact from memory or prepare
//! it on demand.

mod bindings;
mod program;

pub use bindings::*;
pub use program::{BoundFile, BoundFileProvider, BoundProgram};
