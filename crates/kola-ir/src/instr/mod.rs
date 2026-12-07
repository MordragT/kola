use crate::impl_try_as;
use derive_more::From;
use kinded::Kinded;
use std::{fmt, mem, num::NonZeroU32};

mod atom;
mod expr;
mod pattern;

pub use atom::{Atom, Func, Label, Tag, Witness};
pub use expr::*;
pub use pattern::*;

/// A nonzero identifier for a value binding in the machine's environment.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Symbol(NonZeroU32);

impl Symbol {
    /// Create a symbol from its numeric identifier.
    ///
    /// # Panics
    ///
    /// Panics if `id` is zero.
    pub const fn new(id: u32) -> Self {
        let id = NonZeroU32::new(id).expect("Symbol id cannot be zero");
        Self(id)
    }
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "s{}", self.0)
    }
}

/// A node stored in an IR arena slot.
///
/// The variants store expressions, atomic operands, and auxiliary nodes such
/// as pattern matchers and record fields. The type parameter of an
/// [`Id<T>`](crate::id::Id) identifies the payload read from its slot.
#[derive(Debug, From, Clone, Copy, PartialEq, Kinded)]
#[kinded(attrs(doc = "Identifies the variant of an [`Instr`]."))]
pub enum Instr {
    Atom(Atom),
    Expr(Expr),
    Field(RecordField),
    Item(ListItem),
    Path(FieldPath),
    PatternMatcher(PatternMatcher),
    HandlerClause(HandlerClause),
}

impl Instr {
    pub const BYTES: usize = mem::size_of::<Self>();
}

// Ensure that the size of Instr is not too large
const _: () = assert!(mem::size_of::<Instr>() <= 32);

impl<T> From<&T> for Instr
where
    T: Into<Instr> + Copy,
{
    fn from(value: &T) -> Self {
        (*value).into()
    }
}

impl_try_as!(
    Instr,
    Atom(Atom),
    Expr(Expr),
    Field(RecordField),
    Item(ListItem),
    Path(FieldPath),
    PatternMatcher(PatternMatcher),
    HandlerClause(HandlerClause)
);
