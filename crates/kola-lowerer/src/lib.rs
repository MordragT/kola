#[cfg(feature = "fixture")]
pub mod fixture;
pub mod module;
mod normalizer;

pub mod prelude {
    pub use crate::module::{Program, lower};
}
