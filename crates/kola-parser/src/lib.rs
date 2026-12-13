//! Parse Kola files into module trees and semantic token classifications.
//!
//! The parser consumes one file's lexical tokens and registers candidate import
//! paths in the source registry. It can return partial syntax after recovering
//! from an error. Check both the parser report and
//! [`parser::ParseOutput::recovered`] before binding a file.

#![feature(const_trait_impl)]
#![feature(const_convert)]
#![feature(const_cmp)]
#![feature(impl_trait_in_assoc_type)]

#[cfg(feature = "fixture")]
pub mod fixture;
pub mod parser;
pub mod semantic;
