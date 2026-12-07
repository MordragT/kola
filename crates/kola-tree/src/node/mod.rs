//! Node types for written Kola syntax.
//!
//! [`ModuleBody`] stores declarations as [`Bind`] IDs. [`Expr`], [`Pat`],
//! [`TypeExpr`], and [`ModuleExpr`] dispatch to concrete nodes through typed
//! IDs. [`Name`] pairs an interned spelling with its namespace.

mod expr;
mod module;
mod namespace;
mod pat;
mod ty;

pub use expr::*;
pub use module::*;
pub use namespace::*;
pub use pat::*;
pub use ty::*;

pub use crate::tree::{AnyId, Node, NodeKind};
