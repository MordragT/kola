//! Typed queries over rows and their related data.
//!
//! [`Id`] identifies a row in its owning store. [`TotalRelation`] reads rows
//! defined for every ID in its domain, while [`PartialRelation`] can omit a value.
//! A [`Query`] can filter rows, project through stored IDs, and join data on
//! the resulting ID. Kola uses these operations for syntax, bindings, and types.
//!
//! Run a query against the underlying rows and the metadata table together. A
//! left join keeps a row visible even if it has no metadata.
//!
//! ```rust
//! use kola_relations::{Allocate, MaybeVec, Run};
//!
//! let mut nodes = Vec::new();
//! let id = nodes.alloc(42_u32);
//! let mut labels = MaybeVec::new();
//! labels.insert(id, "answer");
//!
//! let tables = (&nodes, &labels);
//! let (number, label) = id.query().left_join::<&str>().get().run(&tables);
//! assert_eq!((*number, label.copied()), (42, Some("answer")));
//! ```

pub mod id;
pub mod presence;
pub mod query;
pub mod relation;
pub mod side_table;
pub mod slice;

// Re-exports
pub use id::{Id, IdIter};
pub use kola_relations_macro::{Merge, RelationStorage, TryCast};
pub use presence::{Optional, Presence, Required};
pub use query::*;
pub use relation::{
    Allocate, Merge, PartialRelation, PartialRelationMut, PartialRelationSet, RelationIds,
    SliceRelation, SliceRelationMut, TotalRelation, TotalRelationMut,
};
pub use side_table::{MaybeVec, SideMap, SideVec};
pub use slice::{SliceBuilder, SliceId, SliceStorage};
