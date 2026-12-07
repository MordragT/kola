//! Tokenize and parse Kola source files.
//!
//! [`lexer::try_tokenize`] loads an entry and follows its imports through the
//! source manager. [`parser::parse`] consumes one file's tokens and returns its
//! syntax tree, semantic tokens, and any recovered issues. The caller collects
//! the trees before binding a project.
//!
//! A recovered tree is available for inspection when the parser can continue
//! after an error. Check both the parser report and
//! [`parser::ParseOutput::recovered`] before passing the tree to the binder.

#![feature(const_trait_impl)]
#![feature(const_convert)]
#![feature(const_cmp)]
#![feature(derive_const)]
#![feature(impl_trait_in_assoc_type)]

#[cfg(feature = "fixture")]
pub mod fixture;
pub mod lexer;
pub mod parser;
pub mod token;

pub mod prelude {
    pub use crate::lexer::tokenize;
    pub use crate::parser::{ParseInput, ParseOutput, parse};
    pub use crate::token::{SemanticToken, SemanticTokens, Token, TokenPrinter, Tokens};
}
