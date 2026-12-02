//! Sketch of receiver-aware resolution over a bound Kola program.
//!
//! [`Linker::receiver_of`] builds the public surface of a module expression.
//! [`Linker::open`] interprets one declaration's reference list in that surface.
//! [`Linker::resolve`] prepares contextual reads at whole-program checking roots.

mod open;
mod receiver;
mod resolve;
mod surface;

pub use open::{Definition, Part, Target};
pub use receiver::{ExprSite, Receiver};
pub use resolve::ResolvedProgram;
pub use surface::{Member, Origin, Surface};

use kola_binder::{BoundProgram, DeclarationSite, SourceSite};
use kola_span::SourceId;
use kola_tree::node::{AnyName, ModulePath};
use receiver::Receivers;

/// Structural failures represented in the executable portion of the sketch.
#[derive(Debug, PartialEq, Eq)]
pub enum LinkError {
    MissingFile(SourceId),
    UnknownDeclaration(DeclarationSite),
    UnknownReceiver(Receiver),
    Conflict(AnyName, Origin, Origin),
    Incomplete(Receiver),
    MissingMember(Receiver, AnyName),
    InvalidModuleExpression,
    ModuleCycle(Vec<ExprSite>),
    DependencyCycle(Vec<Definition>),
    RequiredModuleOperand(DeclarationSite),
    NoLexicalParent(Receiver),
    ReceiverNotPrepared(ExprSite),
    OperandNotPrepared(SourceSite<ModulePath>),
}

/// Owns the bound syntax and the public surfaces constructed so far.
pub struct Linker {
    bound: BoundProgram,
    receivers: Receivers,
}

impl Linker {
    /// Index literal surfaces. Module expressions are constructed on demand.
    pub fn new(bound: BoundProgram) -> Self {
        let receivers = Receivers::new(&bound);
        Self { bound, receivers }
    }

    /// Construct the receiver for a module expression, reusing previously built receivers.
    pub fn receiver_of(&mut self, site: ExprSite) -> Result<Receiver, LinkError> {
        self.receivers.receiver_of(&self.bound, site)
    }

    /// Access lexical bindings and recover the syntax of an occurrence or declaration.
    pub fn bound(&self) -> &BoundProgram {
        &self.bound
    }

    /// Read a previously constructed literal or composition.
    pub fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.receivers.surface(receiver)
    }
}
