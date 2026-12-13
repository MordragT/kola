//! Scan a Kola source buffer into located lexical tokens.

#![feature(const_convert)]
#![feature(const_cmp)]
#![feature(derive_const)]
#![feature(const_trait_impl)]

mod lexer;
pub mod token;

pub use lexer::lex_file;
