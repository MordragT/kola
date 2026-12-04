//! Resolve module expressions to their receivers.
//!
//! A *receiver* identifies one resolved module: a literal (an inline body or a
//! file's top-level binds) or a composition (`with`, `over`, `using`) named by the
//! site of its operator. An alias denotes its target's receiver. Identity is
//! nominal. Two independently written expressions are distinct receivers even when
//! their public surfaces agree, which is also what decides whether two automatic
//! forwarders from "the same" provider are the same origin.
//!
//! # Phases
//!
//! Linking is split by a type boundary. [`ReceiversBuilder`] constructs the receiver of
//! every module expression, mutating as it goes and reporting construction cycles
//! through its memo. [`ReceiversBuilder::finish`] drops the construction state and returns
//! [`Receivers`], which only answers lookups. Nothing in phase 2 can create a
//! receiver, so the set of receivers is closed. Every worklist over
//! `(origin, receiver)` pairs is therefore finite.
//!
//! # Operands are static
//!
//! A module operand is resolved from its lexical head: a named module or `super`.
//! It never reads the receiver being built, so `Public` and `Private` heads are
//! rejected, and an operand can never observe an override from a later composition.
//! This keeps construction independent of any body and is why operand targets are
//! keyed by the path alone, with no receiver. Naming an open module as an operand
//! is legal.
//!
//! Construction does not check completeness. Whether a selection may run depends
//! on what the selected member reaches, and that needs the dependency graph, so it
//! is decided when bodies are opened.
//!
//! # Selection demands
//!
//! Each concrete member step records its receiver, key, and written occurrence.
//! A parent step only changes the receiver. A provider seeds ordinary surface
//! checking. Checking a generated forwarder records a demand on its provider key.
//!
//! # Invariants and limits
//!
//! - Providers are built before the compositions that forward from them, so a
//!   chain of forwarders always ends at a written declaration.
//! - [`ReceiversBuilder::build_all`] builds every declared module value, so phase 2 treats a
//!   missing expression as a bug rather than building it.
//! - Construction recurses with the nesting depth of module expressions. Cycles are
//!   reported through the memo, so recursion is bounded by the input. Source that
//!   nests expressions very deeply, such as generated code, would need an explicit
//!   worklist.
//! - Construction stops at the first error.

use crate::{LinkError, Origin, Surface, surface::Surfaces};
use kola_binder::{
    BoundModuleExpr, BoundProgram, ModuleHead, PathSegment, ReferenceId, SourceSite, TreeId,
    TreeSite,
};
use kola_collections::{Begin, Memo};
use kola_span::SourceId;
use kola_tree::node::*;
use std::collections::BTreeMap;

/// A module expression addressed in its defining file and literal.
pub type ExprSite = SourceSite<ModuleExpr>;

/// A producing expression identifies its receiver. An alias returns its target receiver.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Receiver {
    Literal(TreeId),
    Composition(SourceSite<ModuleMergeExpr>),
}

impl Receiver {
    /// The root literal of a loaded file.
    pub(super) fn of_file(bound: &BoundProgram, file: SourceId) -> Result<Self, LinkError> {
        bound
            .root(file)
            .map(Self::Literal)
            .ok_or(LinkError::MissingFile(file))
    }

    /// The lexically enclosing literal. Compositions and file roots have none.
    pub(super) fn parent(self, bound: &BoundProgram) -> Result<Self, LinkError> {
        match self {
            Self::Literal(tree) => bound
                .parent(tree)
                .map(Self::Literal)
                .ok_or(LinkError::NoLexicalParent(self)),
            Self::Composition(_) => Err(LinkError::NoLexicalParent(self)),
        }
    }
}

/// The expression written as the value of a module declaration.
fn declared_expr(
    bound: &BoundProgram,
    decl: SourceSite<ModuleBind>,
) -> Result<ExprSite, LinkError> {
    bound
        .module_value(decl)
        .ok_or(LinkError::RequiredModuleOperand(decl.declaration()))
}

/// A public member that must be checked in a receiver because something selected it.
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

/// A selection whose target must be closed, together with the use that requires it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct Demand {
    pub root: Root,
    pub at: At,
}

/// Written selections retain their syntax addresses. A generated selection identifies
/// the forwarder by its key and the consumer receiver where it is being checked.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum At {
    /// Index in the written module path, including its head at index zero.
    Segment {
        path: SourceSite<ModulePath>,
        index: usize,
    },
    /// Qualified value, type, or module type occurrence containing the final name.
    Terminal(TreeSite<ReferenceId>),
    Forwarder(Root),
}

/// Work discovered during receiver construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Seed {
    /// A named literal or file: every declaration, including unused privates.
    Source(TreeId),
    /// A receiver whose whole effective surface is a validation boundary.
    Surface(Receiver),
    /// One member selected from a receiver.
    Selection(Demand),
}

/// Constructs the receiver of every module expression.
/// Module operands are static: their heads are lexical,
/// so nothing here reads an assumption and no completeness is required.
pub(super) struct ReceiversBuilder<'a> {
    bound: &'a BoundProgram,
    surfaces: Surfaces,
    memo: Memo<ExprSite, Receiver>,
    seeds: Vec<Seed>,
}

impl<'a> ReceiversBuilder<'a> {
    /// Start with the surface of every bound literal.
    pub(super) fn new(bound: &'a BoundProgram) -> Self {
        Self {
            bound,
            surfaces: Surfaces::literals(bound),
            memo: Memo::new(),
            seeds: Vec::new(),
        }
    }

    /// Build the receiver of every written module declaration, so phase 2 never has
    /// to construct anything.
    pub(super) fn build_all(&mut self) -> Result<(), LinkError> {
        // TODO: do not abort on first failure but give memo a failed state and collect errors here
        // via the Report

        let bound = self.bound;

        // Every loaded file is an independent source boundary, whether it is the entry
        // or only imported. Its own declarations, including unused privates, are checked here.
        for &file in bound.trees().keys() {
            if let Some(root) = bound.root(file) {
                self.seeds.push(Seed::Source(root));
            }
        }

        for (tree, bindings) in bound.modules() {
            for header in bindings.declarations.modules.values() {
                let Some(expr) = bound.module_value(tree.site(header.declaration)) else {
                    continue;
                };
                let receiver = self.receiver_of(expr)?;
                self.seeds.push(match bound.module_expr(expr) {
                    BoundModuleExpr::Literal(literal) => Seed::Source(literal),
                    _ => Seed::Surface(receiver),
                });
            }
        }
        Ok(())
    }

    /// Drop the construction state and keep what phase 2 reads.
    pub(super) fn finish(self) -> Receivers {
        Receivers {
            surfaces: self.surfaces,
            resolved: self.memo.into_results(),
            seeds: self.seeds,
        }
    }

    /// Resolve an expression once. A request for an expression whose own receiver
    /// is still being built reports the active path.
    pub(super) fn receiver_of(&mut self, site: ExprSite) -> Result<Receiver, LinkError> {
        match self
            .memo
            .begin(site)
            .map_err(|cycle| LinkError::ModuleCycle(cycle.into_path()))?
        {
            Begin::Cached(receiver) => Ok(receiver),
            Begin::Compute => {
                let result = self.build(site);
                self.memo.finish(&site, &result);
                result
            }
        }
    }

    /// Build a literal's receiver, follow an alias, or compose two operands.
    fn build(&mut self, site: ExprSite) -> Result<Receiver, LinkError> {
        let bound = self.bound;
        match bound.module_expr(site) {
            BoundModuleExpr::Literal(tree) => Ok(Receiver::Literal(tree)),
            BoundModuleExpr::Import(file) => Receiver::of_file(bound, file),
            BoundModuleExpr::Path(path) => self.operand(path),
            BoundModuleExpr::Merge {
                site: merge,
                op,
                lhs,
                rhs,
            } => {
                let left = self.receiver_of(lhs)?;
                let right = self.receiver_of(rhs)?;
                let surface = self.compose(op, left, right)?;
                if op == ModuleOp::Using {
                    self.seeds.push(Seed::Surface(right));
                }
                let receiver = Receiver::Composition(merge);
                self.surfaces.insert(receiver, surface);
                Ok(receiver)
            }
            BoundModuleExpr::Error => Err(LinkError::InvalidModuleExpression),
        }
    }

    /// Combine two built operands. `using` introduces a forwarder for each matched outstanding key.
    fn compose(&self, op: ModuleOp, left: Receiver, right: Receiver) -> Result<Surface, LinkError> {
        let (lhs, rhs) = (&self.surfaces[left], &self.surfaces[right]);
        match op {
            ModuleOp::With => lhs.union(rhs, true),
            ModuleOp::Over => lhs.union(rhs, false),
            ModuleOp::Using => Ok(lhs.using(right, rhs)),
        }
    }

    /// Follow the fixed head in its defining scope, then each suffix segment.
    /// Naming an open module as an operand is legal.
    fn operand(&mut self, path: SourceSite<ModulePath>) -> Result<Receiver, LinkError> {
        let bound = self.bound;
        let mut receiver = self.operand_head(path)?;
        for (index, segment) in (1..).zip(bound.path_suffix(path)) {
            receiver = self.step(receiver, segment, At::Segment { path, index })?;
        }
        Ok(receiver)
    }

    /// Resolve the name that anchors an operand. Operands cannot name `Public` or
    /// `Private` heads, because those would read the receiver under construction.
    fn operand_head(&mut self, path: SourceSite<ModulePath>) -> Result<Receiver, LinkError> {
        let bound = self.bound;
        match bound.path_head(path) {
            ModuleHead::Lexical(decl) => {
                let expr = declared_expr(bound, decl)?;
                self.receiver_of(expr)
            }
            ModuleHead::Super(parent) => Ok(Receiver::Literal(parent)),
            ModuleHead::Private(_) | ModuleHead::Public(_) => {
                Err(LinkError::InvalidModuleExpression)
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
    ) -> Result<Receiver, LinkError> {
        match segment {
            PathSegment::Parent => receiver.parent(self.bound),
            PathSegment::Member(name) => {
                let decl = self
                    .surfaces
                    .submodule_declaration(receiver, name)
                    .map_err(|error| error.at_selection(at))?;
                let expr = declared_expr(self.bound, decl)?;
                self.seeds.push(Seed::Selection(Demand {
                    root: Root::new(receiver, name),
                    at,
                }));
                self.receiver_of(expr)
            }
        }
    }
}

/// The finished receivers. Everything here is a lookup.
pub(super) struct Receivers {
    surfaces: Surfaces,
    /// Receiver of every module expression built in phase 1.
    resolved: BTreeMap<ExprSite, Receiver>,
    seeds: Vec<Seed>,
}

impl Receivers {
    pub(super) fn builder(bound: &BoundProgram) -> ReceiversBuilder<'_> {
        ReceiversBuilder::new(bound)
    }

    /// The surface of a receiver, or `None` for one this link never produced.
    pub(super) fn surface(&self, receiver: Receiver) -> Option<&Surface> {
        self.surfaces.get(receiver)
    }

    /// Source and surface boundaries and individual selections discovered during construction.
    pub(super) fn seeds(&self) -> impl Iterator<Item = Seed> + '_ {
        self.seeds.iter().copied()
    }

    /// The receiver of an expression built in phase 1.
    pub(super) fn prepared_receiver(&self, expr: ExprSite) -> Result<Receiver, LinkError> {
        self.resolved
            .get(&expr)
            .copied()
            .ok_or(LinkError::ReceiverNotPrepared(expr))
    }

    /// The receiver denoted by a module declaration's written value.
    pub(super) fn declared_receiver(
        &self,
        bound: &BoundProgram,
        decl: SourceSite<ModuleBind>,
    ) -> Result<Receiver, LinkError> {
        self.prepared_receiver(declared_expr(bound, decl)?)
    }

    /// The receiver of the module supplying a module winner, through any forwarders.
    pub(super) fn module_target(
        &self,
        bound: &BoundProgram,
        origin: Origin,
    ) -> Result<Receiver, LinkError> {
        let decl = self.surfaces.module_declaration(origin)?;
        self.declared_receiver(bound, decl)
    }

    /// The receiver of the public submodule `name` of `receiver`.
    pub(super) fn member_receiver(
        &self,
        bound: &BoundProgram,
        receiver: Receiver,
        name: ModuleName,
    ) -> Result<Receiver, LinkError> {
        let decl = self.surfaces.submodule_declaration(receiver, name)?;
        self.declared_receiver(bound, decl)
    }
}
