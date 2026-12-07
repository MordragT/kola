//! Infer types and validate value contracts in linked Kola programs.
//!
//! [`driver::type_check`] consumes the linker's dependency order and prepared
//! reads. It checks type aliases, interprets retained monomorphic contracts,
//! then checks value bodies and verifies that their provisions satisfy those
//! contracts.
//!
//! Top-level value bindings generalize after constraint solving. Local
//! `let` bindings are monomorphic.
//!
//! One written declaration can be checked in several receivers. Query
//! [`driver::TypedProgram`] with the contextual definition to obtain its scheme
//! or node annotations. Consult the report to determine whether the returned
//! results are complete.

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
