//! Language Server Protocol support for Kola source files.
//!
//! The `kola-ls` executable runs a stdio server. [`server::Server`] keeps the
//! current text and parse output for open documents. The document handlers parse
//! editor buffers and publish diagnostics, and the semantic-token handlers
//! use the recorded syntax classifications.

pub mod handlers;
pub mod server;
pub mod utils;
