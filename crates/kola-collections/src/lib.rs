//! Collections for traversal, dependency analysis, and lexical scope.
//!
//! Use [`Worklist`] for pending items that should each be scheduled once. [`Memo`]
//! stores recursive results and detects revisits to active keys. [`DependencyGraph`]
//! orders items by dependency and can trace a dependent back to a source.
//!
//! [`StackMap`] keeps bindings in insertion order, and [`LinearScope`] uses it to
//! enter and exit one binding at a time. [`ShadowMap`] keeps entries in key order
//! and exposes the currently visible value for each key.

pub mod dependency_graph;
pub mod errors;
pub mod memo;
pub mod scope;
pub mod shadow_map;
pub mod stack_map;
pub mod visit_map;
pub mod worklist;

pub use dependency_graph::{CycleError, DependencyGraph, Reach};
pub use errors::Errors;
pub use memo::{Begin, Cycle, Memo};
pub use scope::LinearScope;
pub use shadow_map::ShadowMap;
pub use stack_map::StackMap;
pub use visit_map::{VisitMap, VisitState};
pub use worklist::Worklist;
