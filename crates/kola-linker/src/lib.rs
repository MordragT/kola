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

mod checking;
mod open;
mod receiver;
mod surface;

pub use checking::OpenDependency;
pub use open::{Definition, Part, Target};
pub use receiver::{At, ExprSite, Receiver, Root};
pub use surface::{Member, Origin, Surface};

use checking::{Checking, ReadTable};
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
    /// A module path requires a winner for an existing public slot.
    Outstanding(Receiver, AnyName),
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
    /// A selection named a key absent from the public surface.
    SelectsMissing {
        at: At,
        receiver: Receiver,
        key: AnyName,
    },
    /// A selection named a member that has no winner in its receiver.
    SelectsOutstanding {
        at: At,
        receiver: Receiver,
        key: AnyName,
    },
    /// The selected winner or a retained contract reaches an outstanding slot.
    SelectsOpenMember {
        at: At,
        selected: Root,
        cause: Box<OpenDependency>,
    },
    DependencyCycle(Vec<Definition>),

    /// The program entry still has outstanding members.
    Incomplete(Receiver),
}

impl LinkError {
    /// Attach the selecting occurrence to an absent or outstanding member lookup.
    fn at_selection(self, at: At) -> Self {
        match self {
            Self::MissingMember(receiver, key) => Self::SelectsMissing { at, receiver, key },
            Self::Outstanding(receiver, key) => Self::SelectsOutstanding { at, receiver, key },
            other => other,
        }
    }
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

    /// A checked forwarder always names a public winner in its saved provider receiver.
    pub fn forward_target(&self, provider: Receiver, key: AnyName) -> Definition {
        let origin = self
            .surface(provider)
            .and_then(|surface| surface.member(key))
            .and_then(|member| member.winner)
            .expect("generated forwarder has a provider winner");
        Definition {
            origin,
            receiver: provider,
        }
    }

    /// Check the entry, open everything the receivers asked to be checked, and order
    /// the resulting dependencies.
    pub fn resolve(self, entry_file: SourceId) -> Result<ResolvedProgram, LinkError> {
        let entry = Receiver::of_file(&self.bound, entry_file)?;
        self.require_entry_complete(entry)?;

        let work = Checking::collect(&self)?;
        let (reads, order) = work.finish(&self)?;

        Ok(ResolvedProgram {
            entry,
            linker: self,
            reads,
            order,
        })
    }

    /// The program entry is the one place an open module is rejected outright.
    fn require_entry_complete(&self, entry: Receiver) -> Result<(), LinkError> {
        let surface = self.surface(entry).expect("a file root has a surface");
        if surface.is_complete() {
            Ok(())
        } else {
            Err(LinkError::Incomplete(entry))
        }
    }
}

/// Prepared reads and dependency-first definition order for the requested entry file.
pub struct ResolvedProgram {
    pub entry: Receiver,
    pub linker: Linker,
    pub reads: ReadTable,
    pub order: Vec<Definition>,
}
