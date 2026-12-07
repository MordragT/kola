//! Lower linked Kola definitions to executable IR.
//!
//! [`module::lower`] starts from the public entry definition and follows its
//! runtime dependencies. It emits reachable value bodies in dependency order
//! and uses the linked read targets for symbol resolution.
//!
//! The driver type-checks the linked program before lowering. The returned
//! [`module::Program`] carries the IR consumed by the machine.

#[cfg(feature = "fixture")]
pub mod fixture;
pub mod module;
mod normalizer;

pub mod prelude {
    pub use crate::module::{Program, lower};
}
