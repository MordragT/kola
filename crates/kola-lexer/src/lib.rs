//! Scan a Kola source buffer into lexical tokens with byte spans.

mod lexer;
pub mod token;
pub mod vocabulary;

pub use lexer::lex_file;
