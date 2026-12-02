//! Interpret the binder's recorded occurrences under a particular receiver.

use crate::{LinkError, Linker, Origin, Receiver, receiver::Receivers};
use kola_binder::{
    BoundModuleType, BoundProgram, BoundType, BoundValue, DeclarationSite, ModuleBindings,
    ModuleHead, PathSegment, ReferenceId, SourceSite,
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

impl Linker {
    /// Resolve just the bookmarks owned by this declaration part. The original
    /// IDs remain available for source locations and downstream occurrence lookup. For
    /// module operands and targets denoted by aliases or compositions, prepare the
    /// defining expression with [Self::receiver_of] first.
    pub fn open(
        &self,
        site: DeclarationSite,
        receiver: Receiver,
        part: Part,
    ) -> Result<Vec<(ReferenceId, Target)>, LinkError> {
        self.open_with_boundaries(site, receiver, part, &mut |_| {})
    }

    /// Record every receiver crossed by a concrete selection while opening a use.
    pub(super) fn open_with_boundaries(
        &self,
        site: DeclarationSite,
        receiver: Receiver,
        part: Part,
        boundary: &mut impl FnMut(Receiver),
    ) -> Result<Vec<(ReferenceId, Target)>, LinkError> {
        if self.surface(receiver).is_none() {
            return Err(LinkError::UnknownReceiver(receiver));
        }

        let bindings = self
            .bound
            .module(site.tree)
            .ok_or(LinkError::UnknownDeclaration(site))?;
        let lists = bindings
            .declaration_references(site.node)
            .ok_or(LinkError::UnknownDeclaration(site))?;
        let references = match part {
            Part::Implementation => &lists.implementation,
            Part::Annotation => &lists.annotation,
        };
        references
            .iter()
            .map(|&id| {
                let target = self.read(bindings, site, receiver, id, boundary)?;
                Ok((id, target))
            })
            .collect()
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
        boundary: &mut impl FnMut(Receiver),
    ) -> Result<Target, LinkError> {
        match id {
            ReferenceId::Value(id) => {
                match *bindings.value_reference(id).expect("recorded value") {
                    BoundValue::Public(name) => self.lookup(receiver, AnyName::Value(name)),
                    BoundValue::Private(decl) => Ok(Self::private(decl, receiver)),
                    BoundValue::Qualified(s) => {
                        self.select(site, receiver, s.path, AnyName::Value(s.name), boundary)
                    }
                    BoundValue::Local(_) | BoundValue::Builtin(_) => {
                        unreachable!("lexical value in module reference list")
                    }
                }
            }
            ReferenceId::Type(id) => match *bindings.type_reference(id).expect("recorded type") {
                BoundType::Public(name) => self.lookup(receiver, AnyName::Type(name)),
                BoundType::Private(decl) => Ok(Self::private(decl, receiver)),
                BoundType::Qualified(s) => {
                    self.select(site, receiver, s.path, AnyName::Type(s.name), boundary)
                }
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
                    site,
                    receiver,
                    s.path,
                    AnyName::ModuleType(s.name),
                    boundary,
                ),
            },
            ReferenceId::ModulePath(id) => {
                let path = site.tree.site(id);
                self.receivers.operand_target(path).map(Target::Module)
            }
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
    fn select(
        &self,
        site: DeclarationSite,
        incoming: Receiver,
        path: Id<ModulePath>,
        key: AnyName,
        boundary: &mut impl FnMut(Receiver),
    ) -> Result<Target, LinkError> {
        let head = self
            .bound
            .module(site.tree)
            .expect("bound declaration")
            .module_path(path)
            .expect("bound member path");
        let path = site.tree.site(path);
        let mut receiver = match *head {
            ModuleHead::Public(name) => {
                // An internal read of Self is legal even when the incoming receiver is open.
                match self.lookup(incoming, name.into())? {
                    Target::Definition(def) => {
                        let expr = self.receivers.module_expression(&self.bound, def.origin)?;
                        self.receivers.prepared_receiver(&self.bound, expr)?
                    }
                    Target::Assumption { .. } => {
                        // Signature conformance is checked later in this receiver.
                        let tree = self.bound.tree(path.tree);
                        let syntax = self.bound.node(path);
                        let mut remaining: Vec<_> = (1..self.bound.path_len(path))
                            .map(|index| AnyName::Module(syntax.get(index, tree)))
                            .collect();
                        remaining.push(key);
                        return Ok(Target::Projection {
                            receiver: incoming,
                            head: name,
                            remaining,
                        });
                    }
                    _ => unreachable!("internal lookup returns a definition or an assumption"),
                }
            }
            ModuleHead::Private(decl) | ModuleHead::Lexical(decl) => {
                let expr = Receivers::written_expression(&self.bound, decl)?;
                self.receivers.prepared_receiver(&self.bound, expr)?
            }
            ModuleHead::Super(parent) => {
                let parent = Receiver::Literal(parent);
                self.receivers.require_complete(parent)?;
                boundary(parent);
                parent
            }
        };

        for index in 1..self.bound.path_len(path) {
            receiver = match self.bound.path_segment(path, index) {
                PathSegment::Parent => {
                    let parent = self.receivers.lexical_parent(&self.bound, receiver)?;
                    boundary(parent);
                    parent
                }
                PathSegment::Member(name) => {
                    let expr = self
                        .receivers
                        .selected_module(&self.bound, receiver, name)?;
                    boundary(receiver);
                    self.receivers.prepared_receiver(&self.bound, expr)?
                }
            };
        }

        self.receivers.require_complete(receiver)?;
        boundary(receiver);
        self.lookup(receiver, key)
    }
}
