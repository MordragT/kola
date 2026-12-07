//! Interpret the binder's recorded occurrences under a particular receiver.
//!
//! Opening reads the bound program and the finished receivers. It returns the
//! target of each occurrence and the checking work discovered along qualified paths.
//! A relative path through contained children can end at an assumed value.
//! An anchored path requires a winner and records a demand so checking can
//! verify that the winner and retained contracts reach no outstanding values.

use crate::{
    LinkError, LinkQueryError, Linker, ModuleMember, Origin, Receiver, SourceLinkError, diagnostic,
    receiver::{At, Demand, Root},
};
use kola_binder::{
    BoundProgram, BoundType, BoundValue, DeclarationSite, ModuleBindings, ModuleHead, PathSegment,
    ReferenceId, SourceSite, TreeSite,
};
use kola_tree::{node::*, prelude::*};

/// A written part of a declaration with its own reference list.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Part {
    /// The body of a value, type, or module definition.
    Implementation,
    /// A value contract or a concrete value's written type annotation.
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
            Bind::Type(_) | Bind::Module(_) => (true, false),
            Bind::Error(_) => unreachable!("a bound declaration header identifies valid syntax"),
        };

        body.then_some(Part::Implementation)
            .into_iter()
            .chain(annotation.then_some(Part::Annotation))
    }
}

/// A provision or retained contract paired with the receiver for its public reads.
///
/// The same written origin can be checked in several receivers, producing a
/// separate definition for each.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Definition {
    pub origin: Origin,
    pub receiver: Receiver,
}

/// What one module-relevant occurrence denotes in its incoming receiver.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Target {
    /// A resolved public winner or private declaration.
    Definition(Definition),
    /// A module operand's receiver, fixed during construction.
    Module(Receiver),
    /// An outstanding value whose contract supplies the type of an internal read.
    Assumption { receiver: Receiver, key: AnyName },
}

/// The result of opening one part of a declaration in a receiver.
pub(super) struct Opened {
    /// The target of every listed occurrence, in the binder's order.
    pub reads: Vec<(ReferenceId, Target)>,
    pub selections: Selections,
}

/// Whether selection can still use the incoming receiver's contained children.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Access {
    Relative,
    Anchored,
}

impl Access {
    /// A contained child preserves the current access. An alias or import anchors it.
    fn then(self, member: ModuleMember) -> Self {
        match member {
            ModuleMember::Contained(_) => self,
            ModuleMember::Anchored(_) => Self::Anchored,
        }
    }
}

/// Relative reads schedule checks. Anchored selections also require closure.
#[derive(Default)]
pub(super) struct Selections {
    /// Relative member reads, including outstanding slots with contracts to check.
    pub members: Vec<Root>,
    /// Anchored selections that must also be checked for transitive closure.
    pub demands: Vec<Demand>,
}

impl Selections {
    /// Record the selection in the appropriate list for checking.
    fn record(&mut self, receiver: Receiver, key: impl Into<AnyName>, access: Access, at: At) {
        let root = Root::new(receiver, key);
        match access {
            Access::Relative => self.members.push(root),
            Access::Anchored => self.demands.push(Demand { root, at }),
        }
    }
}

impl Linker {
    /// Resolve the recorded references of one declaration part in a receiver.
    ///
    /// Each pair includes the original occurrence ID. Use [`Linker::resolve`]
    /// to validate transitive selection demands for the whole program.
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
            return Err(LinkQueryError::UnknownReceiver(receiver).into());
        }

        let bindings = self
            .bound
            .module(site.tree)
            .ok_or(LinkQueryError::UnknownDeclaration(site))?;
        let lists = self
            .bound
            .declaration_references(site)
            .ok_or(LinkQueryError::UnknownDeclaration(site))?;
        let references = match part {
            Part::Implementation => &lists.implementation,
            Part::Annotation => &lists.annotation,
        };

        let mut selections = Selections::default();
        let reads = references
            .iter()
            .map(|&id| {
                let target = self.read(bindings, site, receiver, id, &mut selections)?;
                Ok((id, target))
            })
            .collect::<Result<Vec<_>, LinkError>>()?;
        Ok(Opened { reads, selections })
    }

    /// Look up an internal public read. Outstanding slots supply abstract assumptions.
    pub fn lookup(&self, receiver: Receiver, key: AnyName) -> Result<Target, LinkQueryError> {
        let surface = self
            .surface(receiver)
            .ok_or(LinkQueryError::UnknownReceiver(receiver))?;
        let member = surface
            .member(key)
            .ok_or(LinkQueryError::MissingMember(receiver, key))?;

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
        selections: &mut Selections,
    ) -> Result<Target, LinkError> {
        let occurrence = site.tree.site(id);
        match id {
            ReferenceId::Value(id) => {
                match *bindings.value_reference(id).expect("recorded value") {
                    BoundValue::Public(name) => self
                        .lookup(receiver, AnyName::Value(name))
                        .map_err(|error| error.at_selection(&self.bound, At::Terminal(occurrence))),
                    BoundValue::Private(decl) => Ok(Self::private(decl, receiver)),
                    BoundValue::Qualified(s) => self.select(
                        receiver,
                        site.tree.site(s.path),
                        AnyName::Value(s.name),
                        occurrence,
                        selections,
                    ),
                    BoundValue::Local(_) | BoundValue::Builtin(_) => {
                        unreachable!("lexical value in module reference list")
                    }
                }
            }
            ReferenceId::Type(id) => match *bindings.type_reference(id).expect("recorded type") {
                BoundType::Public(name) => self
                    .lookup(receiver, AnyName::Type(name))
                    .map_err(|error| error.at_selection(&self.bound, At::Terminal(occurrence))),
                BoundType::Private(decl) => Ok(Self::private(decl, receiver)),
                BoundType::Qualified(s) => self.select(
                    receiver,
                    site.tree.site(s.path),
                    AnyName::Type(s.name),
                    occurrence,
                    selections,
                ),
                BoundType::Local(_) | BoundType::Builtin(_) => {
                    unreachable!("lexical type in module reference list")
                }
            },
            ReferenceId::Operand(id) => self
                .receiver_of(site.tree.site(id))
                .map(Target::Module)
                .map_err(Into::into),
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

    /// Resolve a qualified path and record the checking work for its selected members.
    /// A lexical head, alias, import, or parent step anchors the remaining path.
    fn select(
        &self,
        incoming: Receiver,
        path: SourceSite<ModulePath>,
        key: AnyName,
        occurrence: TreeSite<ReferenceId>,
        selections: &mut Selections,
    ) -> Result<Target, LinkError> {
        let bound = &self.bound;
        let head = match bound.path_head(path) {
            ModuleHead::Public(name) => self
                .module_member(incoming, name)
                .map_err(|error| error.at_selection(bound, At::Segment { path, index: 0 }))?,
            ModuleHead::Private(decl) => self.receivers.declared_module(bound, decl)?,
            ModuleHead::Lexical(decl) => {
                let module = self.receivers.declared_module(bound, decl)?;
                ModuleMember::Anchored(module.receiver())
            }
            ModuleHead::Super(parent) => ModuleMember::Anchored(Receiver::Literal(parent)),
        };
        let mut receiver = head.receiver();
        let mut access = Access::Relative.then(head);

        for (index, segment) in (1..).zip(bound.path_suffix(path)) {
            receiver = match segment {
                PathSegment::Parent => {
                    access = Access::Anchored;
                    receiver
                        .parent(bound)
                        .map_err(|error| error.at_selection(bound, At::Segment { path, index }))?
                }
                PathSegment::Member(name) => {
                    let at = At::Segment { path, index };
                    let module = self
                        .module_member(receiver, name)
                        .map_err(|error| error.at_selection(bound, at))?;
                    selections.record(receiver, name, access, at);
                    access = access.then(module);
                    module.receiver()
                }
            };
        }

        let at = At::Terminal(occurrence);
        let target = self
            .lookup(receiver, key)
            .map_err(|error| error.at_selection(bound, at))?;
        if let Target::Assumption { receiver, key } = target
            && access == Access::Anchored
        {
            return Err(SourceLinkError::SelectsOutstanding {
                loc: diagnostic::occurrence(bound, occurrence),
                at,
                receiver,
                key,
            }
            .into());
        }
        selections.record(receiver, key, access, at);
        Ok(target)
    }
}
