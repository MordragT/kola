//! Executable intermediate representation for the Kola machine.
//!
//! The lowerer constructs atom and expression nodes with [`ir::IrBuilder`], then
//! finishes the arena with a root expression. Calls take atoms as operands, and
//! expressions carry the sequencing and branches needed to evaluate them.
//!
//! Use [`ir::IrView`] to inspect typed instruction IDs and [`visit::IrVisitor`]
//! to walk the representation. [`print::render_ir`] is the entry point for
//! displaying the resulting IR.

pub mod attrs;
pub mod convert;
pub mod id;
pub mod instr;
pub mod ir;
pub mod print;
pub mod visit;

pub mod prelude {
    pub use crate::id::Id;
    pub use crate::instr;
    pub use crate::ir::{Ir, IrBuilder};
}
