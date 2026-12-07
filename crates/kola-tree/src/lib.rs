//! Kola syntax nodes, source trees, and typed traversal.
//!
//! [`tree::Tree`] stores one tree's nodes and their source locations. Typed IDs
//! are local to that tree. [`source::SourceTrees`] groups a file's module trees
//! and records their lexical parent links.
//!
//! Use typed relation queries for inspection and [`visit::Visitor`] for traversal.
//! [`print::TreePrinter`] accepts decorators so the compiler can display bindings,
//! resolved targets, or inferred types alongside the original syntax.

pub mod inspect;
pub mod node;
pub mod print;
pub mod source;
pub mod tree;
pub mod visit;

pub mod prelude {
    pub use crate::inspect::{AssertQueryNameExt, IdExt, SliceIdExt};
    pub use crate::node;
    pub use crate::print::{Decorator, Decorators, TreePrinter};
    pub use crate::source::{ModuleKey, SourceTrees, TreeMap};
    pub use crate::tree::{AnyId, Node, NodeKind, TotalSpan, Tree, TreeCheckpoint};
    pub use crate::visit::{Visitable, Visitor};
    pub use kola_relations::slice::{SliceBuilder, SliceId, SliceStorage};
    pub use kola_relations::*;
}
