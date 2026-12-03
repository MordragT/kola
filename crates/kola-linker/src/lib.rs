//! Receiver-aware resolution over a bound Kola program.
//!
//! Linking runs in two phases, separated by a type boundary.
//!
//! 1. [`Linker::new`] builds the receiver of every module expression: literals,
//!    aliases, and the compositions `with`, `over` and `using`. Each receiver has a
//!    public [`Surface`] of winners and obligations. Construction is the only
//!    phase that mutates, and it reports construction cycles.
//! 2. Everything afterwards is a read-only query. [`Linker::open`] interprets one
//!    declaration's reference list under a receiver, and [`Linker::resolve`] opens
//!    the declarations that whole-program checking requires and orders their
//!    dependencies.
//!
//! A receiver is the module a body is used in. Public references resolve against
//! it, private references keep their lexical declaration, and qualified references
//! are anchored to the module they name.

mod open;
mod receiver;
mod resolve;
mod surface;

pub use open::{Definition, Part, Target};
pub use receiver::{ExprSite, Receiver};
pub use resolve::ResolvedProgram;
pub use surface::{Member, Origin, Surface};

use kola_binder::{BoundProgram, DeclarationSite};
use kola_span::SourceId;
use kola_tree::node::{AnyName, ModuleName};
use receiver::Receivers;

/// Structural failures found while building receivers or opening declarations.
#[derive(Debug, PartialEq, Eq)]
pub enum LinkError {
    // Construction.
    MissingFile(SourceId),
    Conflict(AnyName, Origin, Origin),
    MissingMember(Receiver, AnyName),
    InvalidModuleExpression,
    ModuleCycle(Vec<ExprSite>),
    RequiredModuleOperand(DeclarationSite),
    NoLexicalParent(Receiver),
    /// A path stepped to the parent of a module that is only assumed, such as an
    /// outstanding abstract submodule. An assumption has no lexical position.
    ParentOfAssumption {
        receiver: Receiver,
        head: ModuleName,
    },

    // Opening and checking.
    UnknownDeclaration(DeclarationSite),
    UnknownReceiver(Receiver),
    ReceiverNotPrepared(ExprSite),
    /// A qualified read named a member that has no winner in its receiver.
    SelectsOutstanding {
        site: DeclarationSite,
        receiver: Receiver,
        key: AnyName,
    },
    DependencyCycle(Vec<Definition>),

    /// The program entry still has outstanding members.
    Incomplete(Receiver),
}

/// Owns the bound syntax and the finished receivers.
pub struct Linker {
    bound: BoundProgram,
    receivers: Receivers,
}

impl Linker {
    /// Build the receiver of every module expression in the program.
    pub fn new(bound: BoundProgram) -> Result<Self, LinkError> {
        let mut builder = Receivers::builder(&bound);
        builder.build_all()?;
        let receivers = builder.finish();
        Ok(Self { bound, receivers })
    }

    /// The receiver a module expression denotes. Every expression was built by
    /// [`Linker::new`], so this is a lookup.
    pub fn receiver_of(&self, site: ExprSite) -> Result<Receiver, LinkError> {
        self.receivers.prepared_receiver(site)
    }

    /// Access lexical bindings and recover the syntax of an occurrence or declaration.
    pub fn bound(&self) -> &BoundProgram {
        &self.bound
    }

    /// Read the surface of a literal or composition.
    pub fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.receivers.surface(receiver)
    }
}
