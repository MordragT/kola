//! Bind source occurrences while walking the lexical scopes of one module.

use crate::{
    BoundModuleType, BoundType, BoundValue, DeclarationReferences, Declarations, ModuleHead,
    ReferenceId, Selection, SourceSite, TreeId, bindings::References,
};
use kola_builtins::{BuiltinType, find_builtin_id};
use kola_collections::scope::LinearScope;
use kola_interner::StrInterner;
use kola_span::{Diagnostic, Loc, Report};
use kola_tree::node::*;
use kola_tree::prelude::*;
use std::collections::BTreeMap;
use std::ops::ControlFlow;

type Walk = ControlFlow<std::convert::Infallible>;

/// A path used to build a module has a fixed lexical starting point. A path
/// in a member body or its annotation may start at a public slot in the receiver.
#[derive(Clone, Copy)]
enum PathUse {
    Operand,
    Member,
}

/// Per-tree visitor. Headers are shared across the file; term and type scopes
/// track the binders introduced while walking the current declaration.
pub(crate) struct ModuleBinder<'a> {
    tree_id: TreeId,
    source: &'a SourceTrees,
    headers: &'a BTreeMap<ModuleKey, Declarations>,
    names: &'a StrInterner,
    report: &'a mut Report,
    terms: LinearScope<ValueName, Id<ValueName>>,
    types: LinearScope<TypeName, Id<TypeVarBind>>,
    references: References,
    reads: Vec<ReferenceId>,
}

impl<'a> ModuleBinder<'a> {
    /// Start with empty lexical scopes and occurrence tables for this tree.
    pub fn new(
        tree_id: TreeId,
        source: &'a SourceTrees,
        headers: &'a BTreeMap<ModuleKey, Declarations>,
        names: &'a StrInterner,
        report: &'a mut Report,
    ) -> Self {
        Self {
            tree_id,
            source,
            headers,
            names,
            report,
            terms: LinearScope::new(),
            types: LinearScope::new(),
            references: References::default(),
            reads: Vec::new(),
        }
    }

    /// Walk a syntax subtree and return its recorded bindings.
    pub fn bind<T>(mut self, root: Id<T>, tree: &Tree) -> References
    where
        Id<T>: Visitable<Loc>,
    {
        let _ = root.visit_by(&mut self, tree);
        self.references
    }

    /// Store the declaration's reads before visiting its sibling.
    fn finish_declaration(&mut self, declaration: Bind, annotation: Vec<ReferenceId>) {
        self.references.by_declaration.insert(
            declaration,
            DeclarationReferences {
                implementation: std::mem::take(&mut self.reads),
                annotation,
            },
        );
    }

    /// Qualify a tree-local node ID with its file and module.
    fn site<T>(&self, node: Id<T>) -> SourceSite<T> {
        self.tree_id.site(node)
    }

    /// Report an unresolved name at the token that used it.
    fn missing(&mut self, loc: Loc, kind: &str, name: kola_interner::StrKey) {
        let spelling = self.names.get(name).unwrap_or("<unknown>");
        self.report.add_diagnostic(Diagnostic::error(
            loc,
            format!("Unknown {kind} `{spelling}`"),
        ));
    }

    /// Bind the first segment. Field selection and completeness checks need a receiver.
    fn bind_path(&mut self, id: Id<ModulePath>, tree: &Tree, usage: PathUse) {
        let Some(&first) = tree.get_slice(tree.get(id).0).first() else {
            self.report
                .add_diagnostic(Diagnostic::error(*tree.get_span(id), "Empty module path"));
            return;
        };

        let name = *tree.get(first);
        let head = if self.names.get(name.0) == Some("super") {
            let Some(parent) = self.source.parent(self.tree_id.module) else {
                self.report.add_diagnostic(Diagnostic::error(
                    *tree.get_span(first),
                    "Module has no lexical parent",
                ));
                return;
            };
            ModuleHead::Super(TreeId::new(self.tree_id.file, parent))
        } else if let Some(head) = self.named_head(name, usage) {
            head
        } else {
            self.missing(*tree.get_span(first), "module", name.0);
            return;
        };

        self.references.set(id, head);
    }

    /// The nearest declaration wins. Only a member read in its own literal
    /// distinguishes a public slot from a private declaration.
    fn named_head(&self, name: ModuleName, usage: PathUse) -> Option<ModuleHead> {
        let scopes = std::iter::successors(Some(self.tree_id.module), |&scope| {
            self.source.parent(scope)
        });
        for scope in scopes {
            let Some(header) = self.headers[&scope].modules.get(&name) else {
                continue;
            };
            let site = TreeId::new(self.tree_id.file, scope).site(header.declaration);

            return Some(
                match (usage, scope == self.tree_id.module, header.visibility) {
                    (PathUse::Member, true, Vis::Public) => ModuleHead::Public(name),
                    (PathUse::Member, true, Vis::Private) => ModuleHead::Private(site),
                    _ => ModuleHead::Lexical(site),
                },
            );
        }

        None
    }

    /// Enter a term binder using its name token as its lexical identity.
    fn introduce(&mut self, name: Id<ValueName>, tree: &Tree) {
        self.terms.enter(*tree.get(name), name);
    }

    /// Expose the parameter or let binder for the duration of its body.
    fn scoped_body(&mut self, name: Id<ValueName>, body: Id<Expr>, tree: &Tree) -> Walk {
        self.introduce(name, tree);
        self.visit_expr(body, tree)?;
        self.terms.exit(tree.get(name));
        ControlFlow::Continue(())
    }

    /// Resolve a row extension against the active type quantifiers.
    fn bind_row_variable(&mut self, id: Id<TypeName>, tree: &Tree) {
        let name = *tree.get(id);
        if let Some(&binder) = self.types.get(&name) {
            self.references.set(id, self.site(binder));
        } else {
            self.missing(*tree.get_span(id), "row variable", name.0);
        }
    }
}

impl Visitor<Loc> for ModuleBinder<'_> {
    type BreakValue = std::convert::Infallible;

    /// Bind alias and composition operands in their defining lexical scope.
    fn visit_module_expr(&mut self, id: Id<ModuleExpr>, tree: &Tree) -> Walk {
        if let ModuleExpr::Path(path) = *tree.get(id) {
            self.bind_path(path, tree, PathUse::Operand);
            self.reads.push(ReferenceId::Operand(id));
            ControlFlow::Continue(())
        } else {
            self.walk_module_expr(id, tree)
        }
    }

    /// Bind a path appearing in a member body, annotation, or signature.
    fn visit_module_path(&mut self, id: Id<ModulePath>, tree: &Tree) -> Walk {
        self.bind_path(id, tree, PathUse::Member);
        ControlFlow::Continue(())
    }

    /// Bind a value read. For a bare name, locals shadow module members and builtins.
    fn visit_qualified_expr(&mut self, id: Id<QualifiedExpr>, tree: &Tree) -> Walk {
        let expr = tree.get(id);
        let name = *tree.get(expr.source);

        let binding = if let Some(path) = expr.module_path {
            self.visit_module_path(path, tree)?;
            BoundValue::Qualified(Selection { path, name })
        } else if let Some(&local) = self.terms.get(&name) {
            BoundValue::Local(self.site(local))
        } else if let Some(header) = self.headers[&self.tree_id.module].values.get(&name) {
            match header.visibility {
                Vis::Public => BoundValue::Public(name),
                Vis::Private => BoundValue::Private(self.site(header.declaration)),
            }
        } else if let Some(builtin) = self.names.get(name.0).and_then(find_builtin_id) {
            BoundValue::Builtin(builtin)
        } else {
            self.missing(*tree.get_span(expr.source), "value", name.0);
            return ControlFlow::Continue(());
        };

        if !matches!(binding, BoundValue::Local(_) | BoundValue::Builtin(_)) {
            self.reads.push(ReferenceId::Value(id));
        }
        self.references.set(id, binding);
        ControlFlow::Continue(())
    }

    /// Resolve a type occurrence with quantified variables in scope.
    fn visit_qualified_type(&mut self, id: Id<QualifiedType>, tree: &Tree) -> Walk {
        let ty = tree.get(id);
        let name = *tree.get(ty.ty);

        let binding = if let Some(path) = ty.path {
            self.visit_module_path(path, tree)?;
            BoundType::Qualified(Selection { path, name })
        } else if let Some(&local) = self.types.get(&name) {
            BoundType::Local(self.site(local))
        } else if let Some(header) = self.headers[&self.tree_id.module].types.get(&name) {
            match header.visibility {
                Vis::Public => BoundType::Public(name),
                Vis::Private => BoundType::Private(self.site(header.declaration)),
            }
        } else if let Some(builtin) = self.names.get(name.0).and_then(BuiltinType::from_name) {
            BoundType::Builtin(builtin)
        } else {
            self.missing(*tree.get_span(ty.ty), "type", name.0);
            return ControlFlow::Continue(());
        };

        if !matches!(binding, BoundType::Local(_) | BoundType::Builtin(_)) {
            self.reads.push(ReferenceId::Type(id));
        }
        self.references.set(id, binding);
        ControlFlow::Continue(())
    }

    /// Bind an optionally qualified signature name in the module-type namespace.
    fn visit_qualified_module_type(&mut self, id: Id<QualifiedModuleType>, tree: &Tree) -> Walk {
        let sig = tree.get(id);
        let name = *tree.get(sig.ty);

        let binding = if let Some(path) = sig.path {
            self.visit_module_path(path, tree)?;
            BoundModuleType::Qualified(Selection { path, name })
        } else if let Some(header) = self.headers[&self.tree_id.module].module_types.get(&name) {
            match header.visibility {
                Vis::Public => BoundModuleType::Public(name),
                Vis::Private => BoundModuleType::Private(self.site(header.declaration)),
            }
        } else {
            self.missing(*tree.get_span(sig.ty), "module type", name.0);
            return ControlFlow::Continue(());
        };

        self.reads.push(ReferenceId::ModuleType(id));
        self.references.set(id, binding);
        ControlFlow::Continue(())
    }

    /// Visit the annotation and initializer before introducing the let-bound name.
    fn visit_let_expr(&mut self, id: Id<LetExpr>, tree: &Tree) -> Walk {
        let bind = tree.get(id);
        if let Some(ty) = bind.value_type {
            self.visit_type_expr(ty, tree)?;
        }

        self.visit_expr(bind.value, tree)?;
        self.scoped_body(bind.name, bind.body, tree)
    }

    /// Visit the parameter annotation in the outer scope, then bind the function body.
    fn visit_lambda_expr(&mut self, id: Id<LambdaExpr>, tree: &Tree) -> Walk {
        let lambda = tree.get(id);
        if let Some(ty) = lambda.param_type {
            self.visit_type_expr(ty, tree)?;
        }

        self.scoped_body(lambda.param, lambda.body, tree)
    }

    /// Limit the operation parameter to this handler clause.
    fn visit_handler_clause(&mut self, id: Id<HandlerClause>, tree: &Tree) -> Walk {
        let clause = tree.get(id);
        self.scoped_body(clause.param, clause.body, tree)
    }

    /// Keep every binder introduced by the pattern in scope until the end of this branch.
    fn visit_case_branch(&mut self, id: Id<CaseBranch>, tree: &Tree) -> Walk {
        let depth = self.terms.depth();
        self.walk_case_branch(id, tree)?;
        self.terms.restore_depth(depth);
        ControlFlow::Continue(())
    }

    /// Introduce a name bound directly by a pattern.
    fn visit_bind_pat(&mut self, id: Id<BindPat>, tree: &Tree) -> Walk {
        self.introduce(tree.get(id).0, tree);
        ControlFlow::Continue(())
    }

    /// A named spread introduces a binder alongside ordinary list patterns.
    fn visit_list_el_pat(&mut self, id: Id<ListElPat>, tree: &Tree) -> Walk {
        if let ListElPat::Spread(Some(name)) = *tree.get(id) {
            self.introduce(name, tree);
        }
        self.walk_list_el_pat(id, tree)
    }

    /// A punned field binds its own label; an explicit field pattern supplies its own binders.
    fn visit_record_field_pat(&mut self, id: Id<RecordFieldPat>, tree: &Tree) -> Walk {
        let field = tree.get(id);
        if field.pat.is_none() {
            self.introduce(field.field, tree);
        }
        self.walk_record_field_pat(id, tree)
    }

    /// Keep annotation quantifiers in scope throughout the value body.
    fn visit_value_bind(&mut self, id: Id<ValueBind>, tree: &Tree) -> Walk {
        let decl = tree.get(id);
        let depth = self.types.depth();
        if let Some(scheme) = decl.ty_scheme {
            self.walk_type_scheme(scheme, tree)?;
        }
        let annotation = std::mem::take(&mut self.reads);
        if let Some(value) = decl.value {
            self.visit_expr(value, tree)?;
        }
        self.types.restore_depth(depth);
        self.finish_declaration(Bind::Value(id), annotation);
        ControlFlow::Continue(())
    }

    /// Keep the signature reads separate from the module operands.
    fn visit_module_bind(&mut self, id: Id<ModuleBind>, tree: &Tree) -> Walk {
        let decl = tree.get(id);
        if let Some(signature) = decl.ty {
            self.visit_module_type(signature, tree)?;
        }
        let annotation = std::mem::take(&mut self.reads);
        if let Some(expr) = decl.value {
            self.visit_module_expr(expr, tree)?;
        }
        self.finish_declaration(Bind::Module(id), annotation);
        ControlFlow::Continue(())
    }

    /// Bind the scheme that defines a type.
    fn visit_type_bind(&mut self, id: Id<TypeBind>, tree: &Tree) -> Walk {
        self.walk_type_bind(id, tree)?;
        self.finish_declaration(Bind::Type(id), Vec::new());
        ControlFlow::Continue(())
    }

    /// Bind the signature that defines a module type.
    fn visit_module_type_bind(&mut self, id: Id<ModuleTypeBind>, tree: &Tree) -> Walk {
        self.walk_module_type_bind(id, tree)?;
        self.finish_declaration(Bind::ModuleType(id), Vec::new());
        ControlFlow::Continue(())
    }

    /// Limit quantifiers in a standalone scheme to that scheme.
    fn visit_type_scheme(&mut self, id: Id<TypeScheme>, tree: &Tree) -> Walk {
        let depth = self.types.depth();
        self.walk_type_scheme(id, tree)?;

        self.types.restore_depth(depth);
        ControlFlow::Continue(())
    }

    /// Use the quantifier site as the identity of this type variable.
    fn visit_type_var_bind(&mut self, id: Id<TypeVarBind>, tree: &Tree) -> Walk {
        let name = tree.get(tree.get(id).var).0;
        self.types.enter(name.into(), id);
        ControlFlow::Continue(())
    }

    /// Record which quantifier supplies a variable used as a type-level label.
    fn visit_type_var(&mut self, id: Id<TypeVar>, tree: &Tree) -> Walk {
        let name = tree.get(id).0;
        if let Some(&binder) = self.types.get(&name.into()) {
            self.references.set(id, self.site(binder));
        } else {
            self.missing(*tree.get_span(id), "type variable", name);
        }
        ControlFlow::Continue(())
    }

    /// Bind the optional row tail, then visit the field types.
    fn visit_record_type(&mut self, id: Id<RecordType>, tree: &Tree) -> Walk {
        if let Some(ext) = tree.get(id).extension {
            self.bind_row_variable(ext, tree);
        }
        self.walk_record_type(id, tree)
    }

    /// Bind the optional row tail, then visit the variant tags.
    fn visit_variant_type(&mut self, id: Id<VariantType>, tree: &Tree) -> Walk {
        if let Some(ext) = tree.get(id).extension {
            self.bind_row_variable(ext, tree);
        }
        self.walk_variant_type(id, tree)
    }
}
