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
