//! Evaluate Kola IR with a CEK-style abstract machine.
//!
//! [`machine::Ctx`] carries the IR, builtin lexicon, and working directory.
//! [`machine::Machine::run`] advances configurations using the caller's runtime
//! heap. The configurations carry the current expression, environment, and
//! continuation, or the data needed while matching a pattern or dispatching an
//! effect operation.
//!
//! Keep the heap with the returned value so that arena-backed results can be
//! inspected or rendered.
//!
//! See the [CEK machine overview](https://matt.might.net/articles/cek-machines/)
//! and §4 of *Liberating Effects with Rows and Handlers* for background.

pub mod builtins;
pub mod config;
pub mod cont;
pub mod eval;
#[cfg(feature = "fixture")]
pub mod fixture;
pub mod handler;
pub mod machine;
