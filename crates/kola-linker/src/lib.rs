//! Link a bound Kola program and resolve its references under composition.
//!
//! A receiver identifies the module in which a declaration is used. Public
//! references look up members in that receiver's surface, while private
//! references keep their lexical declaration and use the incoming receiver
//! for their public dependencies.
//!
//! `with` combines shared children recursively. `using` descends through shared
//! children and fills the consumer's outstanding value slots with anchored
//! forwarders. `over` chooses whole submodule winners.
//!
//! [`link_project`] checks the entry file and its imports, including the
//! full provider surface of each `using` composition. [`link_entry`]
//! starts from public `main` and follows the members and contracts it needs.
//! Both build receivers as needed and order definitions by their dependencies.
//! A qualified read can use an outstanding value as an assumption while its
//! path stays relative through contained children. Anchored selections and
//! public `main` require closed dependency chains.
//!
//! [`LinkedProgram`] keeps the prepared reads and definition order used by
//! the typer and lowerer.

mod checking;
mod diagnostic;
#[cfg(feature = "fixture")]
pub mod fixture;
mod link;
mod open;
pub mod print;
mod program;
mod receiver;
mod surface;

pub use checking::OpenDependency;
pub use diagnostic::{LinkError, LinkQueryError, SourceLinkError};
pub use link::{link_entry, link_project};
pub use open::{Definition, Part, Target};
pub use program::LinkedProgram;
pub use receiver::{At, ExprSite, ModuleMember, Receiver, Root};
pub use surface::{Member, Origin, Surface};
