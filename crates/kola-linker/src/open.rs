//! Interpret the binder's recorded occurrences under a particular receiver.
//!
//! Opening is a pure query over the bound program and the finished receivers. It
//! never builds a receiver. Besides the targets of each read, it reports which
//! members of which receivers a qualified read selected, so the caller can schedule
//! them without this module knowing about the checker.

use crate::{
    LinkError, Linker, Origin, Receiver,
    receiver::{At, Demand, Root},
};
use kola_binder::{
    BoundModuleType, BoundProgram, BoundType, BoundValue, DeclarationSite, ModuleBindings,
    ModuleHead, PathSegment, ReferenceId, SourceSite, TreeSite,
};
use kola_tree::{node::*, prelude::*};

/// An abstract declaration keeps its annotation as a contract. A concrete
/// declaration's annotation accompanies its own implementation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Part {
    Implementation,
    Annotation,
}

/// Source queries for deciding which parts of a declaration the linker must open.
pub(super) trait DeclarationParts {
    /// Enumerate written parts, including parts with zero bound reads.
    fn written_parts(&self, site: DeclarationSite) -> impl Iterator<Item = Part>;
}

impl DeclarationParts for BoundProgram {
    fn written_parts(&self, site: DeclarationSite) -> impl Iterator<Item = Part> {
        let (body, annotation) = match site.node {
            Bind::Value(id) => {
                let decl = self.node(site.tree.site(id));
                (decl.value.is_some(), decl.ty_scheme.is_some())
            }
            Bind::Module(id) => {
                let decl = self.node(site.tree.site(id));
                (decl.value.is_some(), decl.ty.is_some())
            }
            Bind::Type(_) | Bind::ModuleType(_) => (true, false),
            Bind::Error(_) => unreachable!("a bound declaration header identifies valid syntax"),
        };

        body.then_some(Part::Implementation)
            .into_iter()
            .chain(annotation.then_some(Part::Annotation))
    }
}

/// A winner and the receiver supplying its public dependencies.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Definition {
    pub origin: Origin,
    pub receiver: Receiver,
}

/// What one module-relevant occurrence denotes in its incoming receiver.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Target {
    Definition(Definition),
    Module(Receiver),
    Assumption {
        receiver: Receiver,
        key: AnyName,
    },
    /// The typer checks the remaining fields against the outstanding module's contracts.
    Projection {
        receiver: Receiver,
        head: ModuleName,
        remaining: Vec<AnyName>,
    },
}

/// The result of opening one part of a declaration in a receiver.
pub(super) struct Opened {
    /// The target of every listed occurrence, in the binder's order.
    pub reads: Vec<(ReferenceId, Target)>,
    /// Concrete member selections with the occurrence that introduced each demand.
    pub demands: Vec<Demand>,
}

impl Linker {
    /// Resolve just the bookmarks owned by this declaration part. The original
    /// IDs remain available for source locations and downstream occurrence lookup.
    pub fn open(
        &self,
        site: DeclarationSite,
        receiver: Receiver,
        part: Part,
    ) -> Result<Vec<(ReferenceId, Target)>, LinkError> {
        self.open_part(site, receiver, part)
            .map(|opened| opened.reads)
    }

    /// Open a part and also report the members its qualified reads selected.
    pub(super) fn open_part(
        &self,
        site: DeclarationSite,
        receiver: Receiver,
        part: Part,
    ) -> Result<Opened, LinkError> {
        if self.surface(receiver).is_none() {
            return Err(LinkError::UnknownReceiver(receiver));
        }

        let bindings = self
            .bound
            .module(site.tree)
            .ok_or(LinkError::UnknownDeclaration(site))?;
        let lists = self
            .bound
            .declaration_references(site)
            .ok_or(LinkError::UnknownDeclaration(site))?;
        let references = match part {
            Part::Implementation => &lists.implementation,
            Part::Annotation => &lists.annotation,
        };

        let mut demands = Vec::new();
        let reads = references
            .iter()
            .map(|&id| {
                let target = self.read(bindings, site, receiver, id, &mut demands)?;
                Ok((id, target))
            })
            .collect::<Result<Vec<_>, LinkError>>()?;
        Ok(Opened { reads, demands })
    }

    /// Look up an internal public read. Outstanding slots supply abstract assumptions.
    pub fn lookup(&self, receiver: Receiver, key: AnyName) -> Result<Target, LinkError> {
        let surface = self
            .surface(receiver)
            .ok_or(LinkError::UnknownReceiver(receiver))?;
        let member = surface
            .member(key)
            .ok_or(LinkError::MissingMember(receiver, key))?;

        Ok(match member.winner {
            Some(origin) => Target::Definition(Definition { origin, receiver }),
            None => Target::Assumption { receiver, key },
        })
    }

    /// Dispatch through the binder's typed tables. Locals and builtins already
    /// have their final lexical answers and never appear in these lists.
    fn read(
        &self,
        bindings: &ModuleBindings,
        site: DeclarationSite,
        receiver: Receiver,
        id: ReferenceId,
        demands: &mut Vec<Demand>,
    ) -> Result<Target, LinkError> {
        let occurrence = site.tree.site(id);
        match id {
            ReferenceId::Value(id) => {
                match *bindings.value_reference(id).expect("recorded value") {
                    BoundValue::Public(name) => self.lookup(receiver, AnyName::Value(name)),
                    BoundValue::Private(decl) => Ok(Self::private(decl, receiver)),
                    BoundValue::Qualified(s) => self.select(
                        receiver,
                        site.tree.site(s.path),
                        AnyName::Value(s.name),
                        occurrence,
                        demands,
                    ),
                    BoundValue::Local(_) | BoundValue::Builtin(_) => {
                        unreachable!("lexical value in module reference list")
                    }
                }
            }
            ReferenceId::Type(id) => match *bindings.type_reference(id).expect("recorded type") {
                BoundType::Public(name) => self.lookup(receiver, AnyName::Type(name)),
                BoundType::Private(decl) => Ok(Self::private(decl, receiver)),
                BoundType::Qualified(s) => self.select(
                    receiver,
                    site.tree.site(s.path),
                    AnyName::Type(s.name),
                    occurrence,
                    demands,
                ),
                BoundType::Local(_) | BoundType::Builtin(_) => {
                    unreachable!("lexical type in module reference list")
                }
            },
            ReferenceId::ModuleType(id) => match *bindings
                .module_type_reference(id)
                .expect("recorded module type")
            {
                BoundModuleType::Public(name) => self.lookup(receiver, AnyName::ModuleType(name)),
                BoundModuleType::Private(decl) => Ok(Self::private(decl, receiver)),
                BoundModuleType::Qualified(s) => self.select(
                    receiver,
                    site.tree.site(s.path),
                    AnyName::ModuleType(s.name),
                    occurrence,
                    demands,
                ),
            },
            ReferenceId::Operand(id) => self
                .receivers
                .prepared_receiver(site.tree.site(id))
                .map(Target::Module),
        }
    }

    /// Pair the fixed lexical declaration with the receiver of the calling body.
    fn private<T>(site: SourceSite<T>, receiver: Receiver) -> Target
    where
        Bind: From<Id<T>>,
    {
        Target::Definition(Definition {
            origin: Origin::Written(site.declaration()),
            receiver,
        })
    }

    /// Open a qualified read. Only the head can use the enclosing receiver's private
    /// bindings or public assumptions. Subsequent names select through concrete surfaces.
    /// Each concrete selection carries the same site in its demand or diagnostic.
    fn select(
        &self,
        incoming: Receiver,
        path: SourceSite<ModulePath>,
        key: AnyName,
        occurrence: TreeSite<ReferenceId>,
        demands: &mut Vec<Demand>,
    ) -> Result<Target, LinkError> {
        let bound = &self.bound;
        let mut receiver = match bound.path_head(path) {
            // An internal read of Self is legal even when the incoming receiver is open.
            ModuleHead::Public(name) => match self
                .lookup(incoming, name.into())
                .map_err(|error| error.at_selection(At::Segment { path, index: 0 }))?
            {
                Target::Definition(def) => self.receivers.module_target(bound, def.origin)?,
                Target::Assumption { .. } => {
                    // Signature conformance is checked later in this receiver.
                    let mut remaining = Vec::new();
                    for segment in bound.path_suffix(path) {
                        match segment {
                            PathSegment::Member(step) => remaining.push(AnyName::Module(step)),
                            PathSegment::Parent => {
                                return Err(LinkError::ParentOfAssumption {
                                    receiver: incoming,
                                    head: name,
                                });
                            }
                        }
                    }
                    remaining.push(key);
                    return Ok(Target::Projection {
                        receiver: incoming,
                        head: name,
                        remaining,
                    });
                }
                _ => unreachable!("internal lookup returns a definition or an assumption"),
            },
            ModuleHead::Private(decl) | ModuleHead::Lexical(decl) => {
                self.receivers.declared_receiver(bound, decl)?
            }
            ModuleHead::Super(parent) => Receiver::Literal(parent),
        };

        for (index, segment) in (1..).zip(bound.path_suffix(path)) {
            receiver = match segment {
                PathSegment::Parent => receiver.parent(bound)?,
                PathSegment::Member(name) => {
                    let at = At::Segment { path, index };
                    let next = self
                        .receivers
                        .member_receiver(bound, receiver, name)
                        .map_err(|error| error.at_selection(at))?;
                    demands.push(Demand {
                        root: Root::new(receiver, name),
                        at,
                    });
                    next
                }
            };
        }

        let at = At::Terminal(occurrence);
        match self
            .lookup(receiver, key)
            .map_err(|error| error.at_selection(at))?
        {
            Target::Assumption { receiver, key } => {
                Err(LinkError::SelectsOutstanding { at, receiver, key })
            }
            target => {
                demands.push(Demand {
                    root: Root::new(receiver, key),
                    at,
                });
                Ok(target)
            }
        }
    }
}
