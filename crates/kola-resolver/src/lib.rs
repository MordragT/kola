//! # Kola Resolver: Forward Reference Symbol Resolution
//!
//! This crate implements a **forward reference symbol system** for resolving module dependencies,
//! imports, and symbol bindings in the Kola language.

pub mod db;
pub mod discover;
pub mod error;
pub mod index;
pub mod metadata;
pub mod module;
pub mod order;
pub mod print;
pub mod refs;
pub mod resolve;
pub mod surface;
pub mod symbol;

mod compose;

pub mod prelude {
    pub use crate::{
        db::{Db, Module},
        resolve::resolve,
    };
}
