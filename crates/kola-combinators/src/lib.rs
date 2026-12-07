//! Parser combinators over checkpointable, source-spanned token streams.
//!
//! A [`parser::Parser`] produces a value from an [`input::Input`]. Use
//! [`combinator::Combinator`] to sequence parsers or choose between alternatives.
//! An alternative can backtrack on [`parser::Failure::Abort`].
//! [`parser::Failure::Throw`] carries the checkpoint of a reported diagnostic and
//! propagates until an enclosing recovery step handles it.
//!
//! [`pratt::Pratt`] combines an atom parser with operators that specify their
//! binding powers. Kola's concrete grammar lives in `kola-syntax`.

#![feature(const_trait_impl)]
#![feature(array_try_from_fn)]

pub mod collection;
pub mod combinator;
pub mod input;
pub mod parser;
pub mod pratt;
pub mod primitive;
pub mod skip;
