//! Type representations and operations used by Kola's type checker.
//!
//! [`types::MonoType`] can contain free type variables. [`types::PolyType`] pairs
//! a monotype with its universally quantified variables. Rows represent the
//! fields of records and variants as well as computation effects.
//!
//! The crate provides kind checking, type classes, and [`subst::Substitution`].
//! Constraint generation and solving live in `kola-typer`.

pub mod builtins;
pub mod class;
pub mod kind;
pub mod subst;
pub mod types;
pub mod visit;
