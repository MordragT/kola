//! # Constraint-Based Type Inference
//!
//! This crate implements a constraint-based Hindley-Milner type system with:
//! - **Immediate generalization**: Top-level bindings generalized immediately after constraint solving
//! - **Incremental processing**: Each binding fully processed before proceeding to the next
//! - **Monomorphic let-bindings**: Local let-binds are not generalized for simplicity
//! - **Row polymorphism**: Extensible records with proper constraint handling
//! - **Module-aware inference**: Types resolved respecting module boundaries
//!
//! ## Algorithm Overview
//! 1. **Per-binding constraint generation and solving**: Each bind generates and solves constraints immediately
//! 2. **Immediate generalization**: Generalize each binding as soon as it's processed
//! 3. **Incremental type environment**: Generalized types immediately available to subsequent bindings
//! 4. **Cross-module consistency**: Polymorphic types available both within and across modules

//! Algorithm W with addition in Polymoprhic Type System for Extensible Records
//! https://github.com/miguel-nascimento/algorithm-j-rs/
//! https://github.com/nwoeanhinnogaehr/algorithmw-rust/

pub mod constraints;
pub mod driver;
pub mod env;
pub mod error;
pub mod exhaust;
#[cfg(feature = "fixture")]
pub mod fixture;
pub mod nodes;
pub mod pattern_typer;
pub mod print;
pub mod typer;
pub mod unify;

#[cfg(test)]
mod test;

pub mod prelude {
    pub use crate::constraints::{Constraint, Constraints};
    pub use crate::driver::{TypedProgram, type_check};
    pub use crate::error::{TypeError, TypeErrors};
    pub use crate::nodes::TypedNodes;
    pub use crate::print::TypeDecorator;
    pub use crate::typer::{Typer, TypingInputs};
    pub use crate::unify::Unifiable;
}
