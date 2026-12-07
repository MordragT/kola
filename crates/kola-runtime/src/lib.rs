//! Runtime values and their arena storage.
//!
//! [`value::Value`] represents scalar values and handles to arena-backed values.
//! [`heap::Heap`] owns the arenas for strings, lists, records, variants, and
//! environments. Closures use environments from the same heap.
//!
//! Keep the originating heap when inspecting a value. [`heap::Heap::with`]
//! supplies it for display, and [`heap::Heap::to_json`] supplies it for serialization.

pub mod closure;
pub mod env;
pub mod heap;
pub mod list;
pub mod record;
pub mod string;
pub mod value;
pub mod variant;
