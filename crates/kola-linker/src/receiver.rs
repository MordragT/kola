//! Construct receiver identities and resolve module operands.
//!
//! A [`Receiver`] identifies a literal, written composition, or generated child.
//! Independently constructed receivers have distinct identities even when their
//! public surfaces agree. Aliases reuse their target's receiver.
//!
//! A [`ModuleMember`] also records how selection reaches its target. In
//! `module child = { n : Num }, module alias = child`, both members target the
//! same receiver. A relative path through `child` stays relative and can use
//! the promise for `n`. A path through `alias` anchors subsequent selection,
//! so `alias::n` requires a concrete, closed member.
//!
//! # Construction and lookup
//!
//! [`ReceiverBuilder`] resolves operands from their lexical heads. An operand
//! keeps its target when the containing declaration is inherited. The memo
//! stores one [`ModuleMember`] per expression site and detects alias and operand
//! cycles. A separate memo tracks ordered operand pairs for each written merge.
//! An active pair is a cycle. A completed pair shares its receiver with later
//! requests from other children of that merge.
//!
//! An operand can name an open module. Construction records selections along
//! operand paths for the checker, which has the dependency graph needed to
//! verify closure. Providers are built before their forwarders, so a chain of
//! value forwarders ends at a written declaration.
//!
//! The builder can queue checks through a borrowed link context. Finished
//! [`Receivers`] retain the surfaces and resolved expressions for queries.

use crate::{
    LinkError, LinkQueryError, Member, Origin, SourceLinkError, Surface, diagnostic,
    link::LinkContext,
    surface::{Decision, Surfaces},
};
use kola_bindings::{
    BoundModuleExpr, BoundProgram, DeclarationSite, ModuleHead, PathSegment, ReferenceId,
    SourceSite, TreeId, TreeSite,
};
use kola_collections::{Begin, Memo};
use kola_span::{Loc, SourceId};
use kola_tree::node::*;
use std::collections::BTreeMap;

/// A module expression addressed in its defining file and literal.
pub type ExprSite = SourceSite<ModuleExpr>;

/// The identity of a module within a link.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Receiver {
    /// A written module body or a file root.
    Literal(TreeId),
    /// A written composition, identified by its operator site.
    Composition(SourceSite<ModuleMergeExpr>),
    /// A child identified by its written merge and ordered operand pair.
    /// The allocated ID is local to this link and follows construction order.
    Nested {
        merge: SourceSite<ModuleMergeExpr>,
        id: usize,
    },
}

impl Receiver {
    /// The enclosing literal or importing file. Compositions have no parent.
    pub(super) fn parent(self, bound: &BoundProgram) -> Result<Self, LinkQueryError> {
        match self {
            Self::Literal(tree) => bound
                .parent(tree)
                .map(Self::Literal)
                .ok_or(LinkQueryError::NoLexicalParent(self)),
            Self::Composition(_) | Self::Nested { .. } => {
                Err(LinkQueryError::NoLexicalParent(self))
            }
        }
    }
}

/// A resolved module member's target and how selection reaches it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModuleMember {
    /// A literal, written composition, or child produced by a deep merge.
    Contained(Receiver),
    /// An alias or import anchors subsequent selections at its target.
    Anchored(Receiver),
}

impl ModuleMember {
    /// The receiver denoted by this member.
    pub fn receiver(self) -> Receiver {
        match self {
            Self::Contained(receiver) | Self::Anchored(receiver) => receiver,
        }
    }

    /// Whether a relative selection can stay relative through this member.
    pub fn is_contained(self) -> bool {
        matches!(self, Self::Contained(_))
    }
}

/// Recover a written module winner's defining expression.
fn written_expr(bound: &BoundProgram, site: DeclarationSite) -> ExprSite {
    let Bind::Module(node) = site.node else {
        unreachable!("a module winner is a module declaration");
    };
    bound.module_value(site.tree.site(node))
}

/// A public slot addressed by its receiver and namespaced key.
///
/// A slot can have a [`Definition`](crate::Definition) for its winner and one
/// for each retained contract.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Root {
    pub receiver: Receiver,
    pub key: AnyName,
}

impl Root {
    pub(super) fn new(receiver: Receiver, key: impl Into<AnyName>) -> Self {
        Self {
            receiver,
            key: key.into(),
        }
    }
}

/// The written or implicit cause of a selection error or closure demand.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum At {
    /// Index in the written module path, including its head at index zero.
    Segment {
        path: SourceSite<ModulePath>,
        index: usize,
    },
    /// Qualified value or type occurrence containing the final name.
    Terminal(TreeSite<ReferenceId>),
    /// A generated forwarder, identified by its receiver and member key.
    Forwarder(Root),
    /// The implicit demand on the entry file's public `main`.
    Entry,
}

/// The operands of a merge at one written operator site.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct MergeKey {
    site: SourceSite<ModuleMergeExpr>,
    left: Receiver,
    right: Receiver,
}

/// Owns the bound files, active construction memos, and published surfaces.
#[derive(Default)]
pub(super) struct ReceiverBuilder {
    bound: BoundProgram,
    surfaces: Surfaces,
    expressions: Memo<ExprSite, ModuleMember>,
    merges: Memo<MergeKey, Receiver>,
    next_child: usize,
}

impl ReceiverBuilder {
    pub(super) fn bound(&self) -> &BoundProgram {
        &self.bound
    }

    pub(super) fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.surfaces.get(receiver)
    }

    pub(super) fn winner(
        &self,
        receiver: Receiver,
        key: AnyName,
    ) -> Result<Origin, LinkQueryError> {
        self.surfaces.winner(receiver, key)
    }

    /// Keep the bound files and published receivers for the linked program.
    pub(super) fn finish(self) -> (BoundProgram, Receivers) {
        let receivers = Receivers {
            surfaces: self.surfaces,
            resolved: self.expressions.into_results(),
        };
        (self.bound, receivers)
    }

    /// Publish this file's literal surfaces before following any of its imports.
    pub(super) fn load_file(
        &mut self,
        file: SourceId,
        imported_at: Option<Loc>,
        context: &mut LinkContext<'_>,
    ) -> Result<TreeId, LinkError> {
        if let Some(root) = self.bound.root(file) {
            return Ok(root);
        }
        let bound_file = context.bound_file(file, imported_at)?;
        assert_eq!(bound_file.id(), file, "provider returned a different file");
        for (tree, bindings) in bound_file.modules() {
            self.surfaces.insert(
                Receiver::Literal(tree),
                Surface::literal(tree, &bindings.declarations),
            );
        }
        let root = self.bound.insert(bound_file);
        context.file_registered(root, self.bound.file(file).expect("file just registered"));
        Ok(root)
    }

    /// Resolve an expression once. A request for an expression whose own receiver
    /// is still being built reports the active path.
    pub(super) fn resolve_expr(
        &mut self,
        site: ExprSite,
        context: &mut LinkContext<'_>,
    ) -> Result<ModuleMember, LinkError> {
        match self.expressions.begin(site).map_err(|cycle| {
            let path = cycle.into_path();
            let span = |site: ExprSite| *self.bound.tree(site.tree).get_span(site.node);
            SourceLinkError::ModuleCycle {
                loc: span(path[0]),
                related: path[1..path.len() - 1].iter().copied().map(span).collect(),
                path,
            }
        })? {
            Begin::Cached(module) => Ok(module),
            Begin::Compute => {
                let result = self.build(site, context);
                self.expressions.finish(&site, &result);
                result
            }
        }
    }

    /// Build the expression's receiver and record how the expression reaches it.
    fn build(
        &mut self,
        site: ExprSite,
        context: &mut LinkContext<'_>,
    ) -> Result<ModuleMember, LinkError> {
        match self.bound.module_expr(site) {
            BoundModuleExpr::Literal(tree) => Ok(ModuleMember::Contained(Receiver::Literal(tree))),
            BoundModuleExpr::Import(file) => {
                let loc = *self.bound.tree(site.tree).get_span(site.node);
                self.load_file(file, Some(loc), context)
                    .map(|tree| ModuleMember::Anchored(Receiver::Literal(tree)))
            }
            BoundModuleExpr::Path(path) => self.operand(path, context).map(ModuleMember::Anchored),
            BoundModuleExpr::Merge {
                site: merge,
                op,
                lhs,
                rhs,
            } => {
                let left = self.resolve_expr(lhs, context)?.receiver();
                let right = self.resolve_expr(rhs, context)?.receiver();
                let key = MergeKey {
                    site: merge,
                    left,
                    right,
                };
                let receiver = self.merged(key, op, Some(Receiver::Composition(merge)), context)?;
                if op == ModuleOp::Using {
                    context.using_provider(right);
                }
                Ok(ModuleMember::Contained(receiver))
            }
            BoundModuleExpr::Error => Err(SourceLinkError::InvalidModuleExpression {
                loc: *self.bound.tree(site.tree).get_span(site.node),
            }
            .into()),
        }
    }

    /// Compute each operand pair once. The first call at a site is for its written receiver.
    fn merged(
        &mut self,
        key: MergeKey,
        op: ModuleOp,
        written: Option<Receiver>,
        context: &mut LinkContext<'_>,
    ) -> Result<Receiver, LinkError> {
        match self
            .merges
            .begin(key)
            .map_err(|cycle| SourceLinkError::DeepMergeCycle {
                loc: *self.bound.tree(key.site.tree).get_span(key.site.node),
                merge: key.site,
                path: Vec::new(),
                pairs: cycle
                    .path()
                    .iter()
                    .map(|key| (key.left, key.right))
                    .collect(),
            })? {
            Begin::Cached(receiver) => Ok(receiver),
            Begin::Compute => {
                let result = self.compose(key, op, context).map(|surface| {
                    let receiver = written.unwrap_or_else(|| {
                        let id = self.next_child;
                        self.next_child += 1;
                        Receiver::Nested {
                            merge: key.site,
                            id,
                        }
                    });
                    self.surfaces.insert(receiver, surface);
                    receiver
                });
                self.merges.finish(&key, &result);
                result
            }
        }
    }

    /// Apply each local choice, descending only for shared module winners.
    fn compose(
        &mut self,
        merge: MergeKey,
        op: ModuleOp,
        context: &mut LinkContext<'_>,
    ) -> Result<Surface, LinkError> {
        // Own the plan so recursion can publish surfaces while we process it.
        let plan: Vec<_> = self.surfaces[merge.left]
            .composition(&self.surfaces[merge.right], op)
            .collect();

        let mut surface = Surface::default();
        for (key, decision, obligations) in plan {
            let winner = match decision {
                Decision::Omit => continue,
                Decision::Keep(winner) => winner,
                Decision::Forward => Some(Origin::Forwarded {
                    provider: merge.right,
                    key,
                }),
                Decision::Conflict(left, right) => {
                    return Err(SourceLinkError::Conflict {
                        loc: *self.bound.tree(merge.site.tree).get_span(merge.site.node),
                        key,
                        provisions: [left, right]
                            .map(|origin| (origin, diagnostic::origin(&self.bound, origin))),
                    }
                    .into());
                }
                Decision::Descend { left, right } => {
                    let AnyName::Module(name) = key else {
                        unreachable!("only modules can be composed recursively");
                    };
                    let origin = self
                        .merge_child(merge.site, op, left, right, context)
                        .map_err(|error| error.within_merge(merge.site, name))?;
                    Some(origin)
                }
            };
            surface.insert(
                key,
                Member {
                    winner,
                    obligations,
                },
            );
        }
        Ok(surface)
    }

    /// Preserve the winning origin for a shared target, otherwise compose the two receivers.
    fn merge_child(
        &mut self,
        site: SourceSite<ModuleMergeExpr>,
        op: ModuleOp,
        lhs: Origin,
        rhs: Origin,
        context: &mut LinkContext<'_>,
    ) -> Result<Origin, LinkError> {
        let lhs_module = self.module_target(lhs, context)?;
        let rhs_module = self.module_target(rhs, context)?;
        let left = lhs_module.receiver();
        let right = rhs_module.receiver();
        if left == right {
            // Union preserves containment in either order. Using retains the consumer's choice.
            return Ok(if op == ModuleOp::With && rhs_module.is_contained() {
                rhs
            } else {
                lhs
            });
        }

        self.merged(MergeKey { site, left, right }, op, None, context)
            .map(Origin::MergedModule)
    }

    /// Resolve a written module on demand, or reuse a contained generated child.
    fn module_target(
        &mut self,
        origin: Origin,
        context: &mut LinkContext<'_>,
    ) -> Result<ModuleMember, LinkError> {
        match origin {
            Origin::Written(site) => self.resolve_expr(written_expr(&self.bound, site), context),
            Origin::MergedModule(receiver) => Ok(ModuleMember::Contained(receiver)),
            Origin::Forwarded { .. } => unreachable!("only value obligations are forwarded"),
        }
    }

    /// Follow the fixed head in its defining scope, then each suffix segment.
    /// Naming an open module as an operand is legal.
    fn operand(
        &mut self,
        path: SourceSite<ModulePath>,
        context: &mut LinkContext<'_>,
    ) -> Result<Receiver, LinkError> {
        let mut receiver = self.operand_head(path, context)?;
        for index in 1..self.bound.path_len(path) {
            let segment = self.bound.path_segment(path, index);
            receiver = self.step(receiver, segment, At::Segment { path, index }, context)?;
        }
        Ok(receiver)
    }

    /// Resolve the name that anchors an operand. Operands cannot name `Public` or
    /// `Private` heads, because those would read the receiver under construction.
    fn operand_head(
        &mut self,
        path: SourceSite<ModulePath>,
        context: &mut LinkContext<'_>,
    ) -> Result<Receiver, LinkError> {
        match self.bound.path_head(path) {
            ModuleHead::Lexical(decl) => {
                let expr = self.bound.module_value(decl);
                self.resolve_expr(expr, context).map(ModuleMember::receiver)
            }
            ModuleHead::Super(parent) => Ok(Receiver::Literal(parent)),
            ModuleHead::FileParent => Receiver::Literal(path.tree)
                .parent(&self.bound)
                .map_err(|error| error.at_selection(&self.bound, At::Segment { path, index: 0 })),
            ModuleHead::Private(_) | ModuleHead::Public(_) => {
                Err(SourceLinkError::InvalidModuleExpression {
                    loc: diagnostic::selection(&self.bound, At::Segment { path, index: 0 }),
                }
                .into())
            }
        }
    }

    /// One concrete step. A parent step only moves to the enclosing literal.
    /// A member step selects from the receiver it leaves and records the written step that selected it.
    fn step(
        &mut self,
        receiver: Receiver,
        segment: PathSegment,
        at: At,
        context: &mut LinkContext<'_>,
    ) -> Result<Receiver, LinkError> {
        match segment {
            PathSegment::Parent => receiver
                .parent(&self.bound)
                .map_err(|error| error.at_selection(&self.bound, at)),
            PathSegment::Member(name) => {
                let origin = self
                    .surfaces
                    .winner(receiver, name.into())
                    .map_err(|error| error.at_selection(&self.bound, at))?;
                context.require_closed(Root::new(receiver, name), at);
                self.module_target(origin, context)
                    .map(ModuleMember::receiver)
            }
        }
    }

    /// Resolve the winner of a module selection, loading its receiver if needed.
    pub(super) fn select_module(
        &mut self,
        receiver: Receiver,
        name: ModuleName,
        at: At,
        context: &mut LinkContext<'_>,
    ) -> Result<ModuleMember, LinkError> {
        let origin = self
            .surfaces
            .winner(receiver, name.into())
            .map_err(|error| error.at_selection(&self.bound, at))?;
        self.module_target(origin, context)
    }
}

/// The finished receivers. Everything here is a lookup.
pub(super) struct Receivers {
    surfaces: Surfaces,
    /// Receiver and containment of each resolved module expression.
    resolved: BTreeMap<ExprSite, ModuleMember>,
}

impl Receivers {
    /// The surface of a receiver, or `None` for one this link never produced.
    pub(super) fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.surfaces.get(receiver)
    }

    /// Look up the result of resolving an expression during this link.
    pub(super) fn prepared_module(&self, expr: ExprSite) -> Result<ModuleMember, LinkQueryError> {
        self.resolved
            .get(&expr)
            .copied()
            .ok_or(LinkQueryError::ReceiverNotPrepared(expr))
    }

    /// The winning module member of a receiver, including how it reaches its target.
    pub(super) fn module_member(
        &self,
        bound: &BoundProgram,
        receiver: Receiver,
        name: ModuleName,
    ) -> Result<ModuleMember, LinkQueryError> {
        let origin = self.surfaces.winner(receiver, name.into())?;
        match origin {
            Origin::Written(site) => self.prepared_module(written_expr(bound, site)),
            Origin::MergedModule(receiver) => Ok(ModuleMember::Contained(receiver)),
            Origin::Forwarded { .. } => unreachable!("only value obligations are forwarded"),
        }
    }
}
