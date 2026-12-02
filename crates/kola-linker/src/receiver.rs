//! Resolve module expressions and lexical operands to their receivers.

use crate::{LinkError, Origin, Surface};
use kola_binder::{BoundProgram, ModuleHead, PathSegment, SourceSite, TreeId};
use kola_span::SourceId;
use kola_tree::node::*;
use std::collections::{BTreeMap, BTreeSet};

/// A module expression addressed in its defining file and literal.
pub type ExprSite = SourceSite<ModuleExpr>;

/// A producing expression identifies its receiver. An alias returns its target receiver.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Receiver {
    Literal(TreeId),
    Composition(SourceSite<ModuleMergeExpr>),
}

/// State of an expression during this link. A finished alias stores its target's receiver.
#[derive(Debug, Clone, Copy)]
enum ReceiverMemo {
    Resolving { stack_index: usize },
    Resolved(Receiver),
}

/// Owns the surfaces and memoized targets produced by module expression resolution.
pub(super) struct Receivers {
    surfaces: BTreeMap<Receiver, Surface>,
    // Providers and selected receivers encountered while constructing module expressions.
    external_roots: BTreeSet<Receiver>,
    receiver_memo: BTreeMap<ExprSite, ReceiverMemo>,
    active_expressions: Vec<ExprSite>,
    // Body bookmarks identify the path node inside the memoized module expression.
    operands: BTreeMap<SourceSite<ModulePath>, Receiver>,
}

impl Receivers {
    /// Build the surface of each bound literal before any expression can select from it.
    pub(super) fn new(bound: &BoundProgram) -> Self {
        let mut surfaces = BTreeMap::new();
        for (tree, bindings) in bound.modules() {
            surfaces.insert(
                Receiver::Literal(tree),
                Surface::literal(tree, &bindings.declarations),
            );
        }
        Self {
            surfaces,
            external_roots: BTreeSet::new(),
            receiver_memo: BTreeMap::new(),
            active_expressions: Vec::new(),
            operands: BTreeMap::new(),
        }
    }

    /// Read the surface of a literal or a previously constructed composition.
    pub(super) fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.surfaces.get(&receiver)
    }

    /// Receivers whose public declarations need checking after a selection or forwarding.
    pub(super) fn external_roots(&self) -> impl Iterator<Item = Receiver> + '_ {
        self.external_roots.iter().copied()
    }

    /// Recover the target saved when the operand's enclosing expression was built.
    pub(super) fn operand_target(
        &self,
        path: SourceSite<ModulePath>,
    ) -> Result<Receiver, LinkError> {
        self.operands
            .get(&path)
            .copied()
            .ok_or(LinkError::OperandNotPrepared(path))
    }

    /// Resolve an expression once. Return the active path when an alias or operand
    /// demands its own unfinished receiver.
    pub(super) fn receiver_of(
        &mut self,
        bound: &BoundProgram,
        site: ExprSite,
    ) -> Result<Receiver, LinkError> {
        match self.receiver_memo.get(&site).copied() {
            Some(ReceiverMemo::Resolved(receiver)) => return Ok(receiver),
            Some(ReceiverMemo::Resolving { stack_index }) => {
                let mut cycle = self.active_expressions[stack_index..].to_vec();
                cycle.push(site);
                return Err(LinkError::ModuleCycle(cycle));
            }
            None => {}
        }

        let stack_index = self.active_expressions.len();
        self.receiver_memo
            .insert(site, ReceiverMemo::Resolving { stack_index });
        self.active_expressions.push(site);

        // Unwind before propagating an error so another query can retry the expression.
        let result = self.build_receiver(bound, site);
        self.active_expressions.pop();
        match result {
            Ok(receiver) => {
                self.receiver_memo
                    .insert(site, ReceiverMemo::Resolved(receiver));
                Ok(receiver)
            }
            Err(error) => {
                self.receiver_memo.remove(&site);
                Err(error)
            }
        }
    }

    /// Build the surface or follow a lexical alias. Recursive requests go through the memo.
    fn build_receiver(
        &mut self,
        bound: &BoundProgram,
        site: ExprSite,
    ) -> Result<Receiver, LinkError> {
        let tree = bound.tree(site.tree);
        match *tree.get(site.node) {
            ModuleExpr::Body(id) => Ok(Receiver::Literal(TreeId::new(
                site.tree.file,
                tree.get(id).0,
            ))),
            ModuleExpr::Import(id) => Self::file_root(bound, tree.get(id).0),
            ModuleExpr::Path(id) => {
                let path = site.tree.site(id);
                let receiver = self.operand(bound, path)?;
                self.operands.insert(path, receiver);
                Ok(receiver)
            }
            ModuleExpr::Merge(id) => {
                let receiver = Receiver::Composition(site.tree.site(id));
                let merge = *tree.get(id);
                let left = self.receiver_of(bound, site.tree.site(merge.lhs))?;
                let right = self.receiver_of(bound, site.tree.site(merge.rhs))?;
                let lhs = &self.surfaces[&left];
                let rhs = &self.surfaces[&right];
                let surface = match merge.op {
                    ModuleOp::With => lhs.union(rhs, true)?,
                    ModuleOp::Over => lhs.union(rhs, false)?,
                    ModuleOp::Using => {
                        let (surface, modules) = lhs.using(right, rhs)?;
                        for module in modules {
                            let expr = self.module_expression(bound, module)?;
                            let target = self.receiver_of(bound, expr)?;
                            self.require_complete(target)?;
                            self.external_roots.insert(target);
                        }
                        self.external_roots.insert(right);
                        surface
                    }
                };
                self.surfaces.insert(receiver, surface);
                Ok(receiver)
            }
            ModuleExpr::Error(_) => Err(LinkError::InvalidModuleExpression),
        }
    }

    /// Follow the fixed head in its defining scope. Naming an open module as an
    /// operand is legal. Each selection from a receiver requires completeness.
    fn operand(
        &mut self,
        bound: &BoundProgram,
        path: SourceSite<ModulePath>,
    ) -> Result<Receiver, LinkError> {
        let mut receiver = self.operand_head(bound, path)?;
        for index in 1..bound.path_len(path) {
            let segment = bound.path_segment(path, index);
            receiver = self.step_operand(bound, receiver, segment)?;
        }
        Ok(receiver)
    }

    /// Resolve the name that anchors an operand in its defining lexical scope.
    fn operand_head(
        &mut self,
        bound: &BoundProgram,
        path: SourceSite<ModulePath>,
    ) -> Result<Receiver, LinkError> {
        let bindings = bound.module(path.tree).expect("bound module expression");
        match *bindings.module_path(path.node).expect("bound module path") {
            ModuleHead::Lexical(site) => {
                let expr = Self::written_expression(bound, site)?;
                self.receiver_of(bound, expr)
            }
            ModuleHead::Super(parent) => {
                let parent = Receiver::Literal(parent);
                self.require_complete(parent)?;
                self.external_roots.insert(parent);
                Ok(parent)
            }
            ModuleHead::Private(_) | ModuleHead::Public(_) => {
                Err(LinkError::InvalidModuleExpression)
            }
        }
    }

    /// Follow one concrete step. A parent step checks the parent it reaches.
    /// A member step checks the receiver whose public surface it reads.
    fn step_operand(
        &mut self,
        bound: &BoundProgram,
        receiver: Receiver,
        segment: PathSegment,
    ) -> Result<Receiver, LinkError> {
        match segment {
            PathSegment::Parent => {
                let parent = self.lexical_parent(bound, receiver)?;
                self.external_roots.insert(parent);
                Ok(parent)
            }
            PathSegment::Member(name) => {
                let expr = self.selected_module(bound, receiver, name)?;
                self.external_roots.insert(receiver);
                self.receiver_of(bound, expr)
            }
        }
    }

    /// Follow a parent step and enforce completeness at that parent.
    pub(super) fn lexical_parent(
        &self,
        bound: &BoundProgram,
        receiver: Receiver,
    ) -> Result<Receiver, LinkError> {
        let Receiver::Literal(tree) = receiver else {
            return Err(LinkError::NoLexicalParent(receiver));
        };
        let parent = bound.trees()[&tree.file]
            .parent(tree.module)
            .ok_or(LinkError::NoLexicalParent(receiver))?;
        let parent = Receiver::Literal(TreeId::new(tree.file, parent));
        self.require_complete(parent)?;
        Ok(parent)
    }

    /// Select a public submodule through a concrete, complete receiver.
    pub(super) fn selected_module(
        &self,
        bound: &BoundProgram,
        receiver: Receiver,
        name: ModuleName,
    ) -> Result<ExprSite, LinkError> {
        self.require_complete(receiver)?;
        let key = name.into();
        let origin = self.surfaces[&receiver]
            .member(key)
            .and_then(|member| member.winner)
            .ok_or(LinkError::MissingMember(receiver, key))?;
        self.module_expression(bound, origin)
    }

    /// Locate the expression written for a concrete module declaration.
    pub(super) fn written_expression(
        bound: &BoundProgram,
        site: SourceSite<ModuleBind>,
    ) -> Result<ExprSite, LinkError> {
        let node = bound
            .node(site)
            .value
            .ok_or(LinkError::RequiredModuleOperand(site.declaration()))?;
        Ok(site.tree.site(node))
    }

    /// Follow any anchored forwarders to the expression supplying a module winner.
    pub(super) fn module_expression(
        &self,
        bound: &BoundProgram,
        mut origin: Origin,
    ) -> Result<ExprSite, LinkError> {
        loop {
            match origin {
                Origin::Written(site) => {
                    let Bind::Module(node) = site.node else {
                        return Err(LinkError::InvalidModuleExpression);
                    };
                    return Self::written_expression(bound, site.tree.site(node));
                }
                Origin::Forwarded { provider, key } => {
                    origin = self.surfaces[&provider]
                        .member(key)
                        .and_then(|member| member.winner)
                        .ok_or(LinkError::MissingMember(provider, key))?;
                }
            }
        }
    }

    /// Read the target of an already-built expression. All literal surfaces exist at startup.
    pub(super) fn prepared_receiver(
        &self,
        bound: &BoundProgram,
        expr: ExprSite,
    ) -> Result<Receiver, LinkError> {
        if let Some(ReceiverMemo::Resolved(receiver)) = self.receiver_memo.get(&expr) {
            return Ok(*receiver);
        }
        let tree = bound.tree(expr.tree);
        match *tree.get(expr.node) {
            ModuleExpr::Body(id) => Ok(Receiver::Literal(TreeId::new(
                expr.tree.file,
                tree.get(id).0,
            ))),
            ModuleExpr::Import(id) => Self::file_root(bound, tree.get(id).0),
            _ => Err(LinkError::ReceiverNotPrepared(expr)),
        }
    }

    /// Enforce completeness on the receiver at a concrete selection boundary.
    pub(super) fn require_complete(&self, receiver: Receiver) -> Result<(), LinkError> {
        if self.surfaces[&receiver].is_complete() {
            Ok(())
        } else {
            Err(LinkError::Incomplete(receiver))
        }
    }

    /// Find a file's root using the identity assigned during loading.
    pub(super) fn file_root(bound: &BoundProgram, file: SourceId) -> Result<Receiver, LinkError> {
        let source = bound
            .trees()
            .get(&file)
            .ok_or(LinkError::MissingFile(file))?;
        Ok(Receiver::Literal(TreeId::new(file, source.root)))
    }
}
