use std::{collections::BTreeMap, ops::ControlFlow};

use kola_binder::{BoundType, BoundValue, ModuleBindings, ReferenceId};
use kola_ir::prelude::{Id as InstrId, instr as ir, *};
use kola_linker::{Definition, Target};
use kola_tree::prelude::{Id as TreeId, *};

/// Allocates symbols from a single namespace for a lowered program.
#[derive(Debug, Default)]
pub(crate) struct Symbols {
    next: u32,
    definitions: BTreeMap<Definition, ir::Symbol>,
}

impl Symbols {
    /// Allocate a symbol for a local binding, a temporary, or a contextual definition.
    fn fresh(&mut self) -> ir::Symbol {
        self.next = self.next.checked_add(1).expect("IR symbol space exhausted");
        ir::Symbol::new(self.next)
    }

    /// Reuse the symbol for this definition and its receiver.
    pub(crate) fn definition(&mut self, definition: Definition) -> ir::Symbol {
        if let Some(&symbol) = self.definitions.get(&definition) {
            return symbol;
        }
        let symbol = self.fresh();
        self.definitions.insert(definition, symbol);
        symbol
    }
}

/// The lexical bindings and prepared reads for one written body.
#[derive(Debug)]
pub(crate) struct Inputs<'a> {
    bindings: &'a ModuleBindings,
    reads: BTreeMap<ReferenceId, &'a Target>,
    locals: BTreeMap<TreeId<node::ValueName>, ir::Symbol>,
    type_parameters: BTreeMap<TreeId<node::TypeVarBind>, ir::Symbol>,
    symbols: &'a mut Symbols,
}

impl<'a> Inputs<'a> {
    pub(crate) fn new(
        bindings: &'a ModuleBindings,
        reads: &'a [(ReferenceId, Target)],
        symbols: &'a mut Symbols,
    ) -> Self {
        Self {
            bindings,
            reads: reads.iter().map(|(id, target)| (*id, target)).collect(),
            locals: BTreeMap::new(),
            type_parameters: BTreeMap::new(),
            symbols,
        }
    }

    /// Resolve a binder's introducing name token to an IR symbol for this body.
    fn local(&mut self, name: TreeId<node::ValueName>) -> ir::Symbol {
        *self
            .locals
            .entry(name)
            .or_insert_with(|| self.symbols.fresh())
    }

    /// Get the contextual definition named by a prepared reference in an executable body.
    fn target(&self, id: ReferenceId) -> Definition {
        let Target::Definition(definition) = self.reads[&id] else {
            unreachable!("a reachable runtime reference must have a concrete definition");
        };
        *definition
    }

    /// Lower a value read to the atom identified by lexical binding or linking.
    fn value(&mut self, id: TreeId<node::QualifiedExpr>) -> ir::Atom {
        match *self
            .bindings
            .value_reference(id)
            .expect("value occurrence is bound")
        {
            BoundValue::Local(site) => ir::Atom::Symbol(self.local(site.node)),
            BoundValue::Builtin(builtin) => ir::Atom::Builtin(builtin),
            BoundValue::Public(_) | BoundValue::Private(_) | BoundValue::Qualified(_) => {
                let definition = self.target(ReferenceId::Value(id));
                ir::Atom::Symbol(self.symbols.definition(definition))
            }
        }
    }

    /// Preserve the IR's opaque witness identity for a type reference.
    fn witness(&mut self, id: TreeId<node::QualifiedType>) -> ir::Atom {
        let symbol = match *self
            .bindings
            .type_reference(id)
            .expect("type occurrence is bound")
        {
            BoundType::Builtin(builtin) => return ir::Atom::BuiltinWitness(builtin),
            BoundType::Local(site) => *self
                .type_parameters
                .entry(site.node)
                .or_insert_with(|| self.symbols.fresh()),
            BoundType::Public(_) | BoundType::Private(_) | BoundType::Qualified(_) => {
                let definition = self.target(ReferenceId::Type(id));
                self.symbols.definition(definition)
            }
        };
        ir::Atom::Witness(ir::Witness(symbol))
    }
}

// https://matt.might.net/articles/cps-conversion/

#[derive(Debug)]
pub(crate) struct Normalizer<'a, 'p, Node> {
    root_id: TreeId<Node>,
    next: InstrId<ir::Expr>,
    hole: ir::Symbol,
    inputs: &'a mut Inputs<'p>,
    builder: &'a mut IrBuilder,
}

impl<'a, 'p, Node> Normalizer<'a, 'p, Node> {
    pub(crate) fn new(
        root_id: TreeId<Node>,
        next: InstrId<ir::Expr>,
        hole: ir::Symbol,
        inputs: &'a mut Inputs<'p>,
        builder: &'a mut IrBuilder,
    ) -> Self {
        Self {
            root_id,
            next,
            hole,
            inputs,
            builder,
        }
    }

    /// emit(atom) ~= let self.hole = atom; self.next
    fn emit(&mut self, atom: InstrId<ir::Atom>) {
        let next = ir::Expr::Let(ir::LetExpr {
            bind: self.hole,
            value: atom,
            next: self.next,
        });
        self.next = self.builder.add(next);
    }

    /// Run a nested normalization with fresh state, then restore original state
    /// Returns the normalized expression
    fn with_fresh_context<M: 'static, F>(&mut self, tree: &Tree<M>, f: F) -> InstrId<ir::Expr>
    where
        F: FnOnce(&mut Self, &Tree<M>) -> ControlFlow<!>,
    {
        // Create fresh symbols for the nested context
        let fresh_hole = self.inputs.symbols.fresh();
        let fresh_arg = self.builder.add(ir::Atom::Symbol(fresh_hole));
        let fresh_ret = self
            .builder
            .add(ir::Expr::Ret(ir::RetExpr { arg: fresh_arg }));

        // Save current state
        let saved_next = self.next;
        let saved_hole = self.hole;

        // Set up fresh state
        self.next = fresh_ret;
        self.hole = fresh_hole;

        // Run the nested normalization
        let _ = f(self, tree);
        let result = self.next;

        // Restore original state
        self.next = saved_next;
        self.hole = saved_hole;

        result
    }

    pub(crate) fn run<M: 'static>(mut self, tree: &Tree<M>) -> InstrId<ir::Expr>
    where
        TreeId<Node>: Visitable<M>,
    {
        let root = self.root_id;

        ControlFlow::Continue(()) = root.visit_by(&mut self, tree);

        self.next
    }

    // Helper method to build FieldPath from AST field path
    fn build_field_path<M: 'static>(
        &mut self,
        field_path: &[TreeId<node::ValueName>],
        tree: &Tree<M>,
    ) -> InstrId<ir::FieldPath> {
        field_path
            .iter()
            .rfold(None, |path_id, &field_id| {
                let label = field_id.get(tree).0;
                Some(self.builder.add(ir::FieldPath::new(label, path_id)))
            })
            .expect("Field path should not be empty")
    }
}

impl<Node, M: 'static> Visitor<M> for Normalizer<'_, '_, Node> {
    type BreakValue = !;

    fn visit_literal_expr(
        &mut self,
        id: TreeId<node::LiteralExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let atom = match *id.get(tree) {
            node::LiteralExpr::Unit => ir::Atom::Noop,
            node::LiteralExpr::Num(n) => ir::Atom::Num(n),
            node::LiteralExpr::Str(s) => ir::Atom::Str(s),
            node::LiteralExpr::Bool(b) => ir::Atom::Bool(b),
            node::LiteralExpr::Char(c) => ir::Atom::Char(c),
        };

        let atom = self.builder.add(atom);
        self.emit(atom);
        ControlFlow::Continue(())
    }

    fn visit_qualified_expr(
        &mut self,
        id: TreeId<node::QualifiedExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let field_path = id.get(tree).field_path;
        let source_atom = self.inputs.value(id);
        let source_atom = self.builder.add(source_atom);

        if let Some(field_path) = field_path {
            let field_path = field_path.get(tree).0;

            // The final field access in the chain always binds to self.hole
            let mut current_sym = self.hole;

            // Build the access chain from right to left (last field to first field)
            // This ensures proper execution order
            let mut continuation = self.next;

            for (i, field_id) in field_path.get(tree).iter().copied().enumerate().rev() {
                let field_label = field_id.get(tree).0;
                let bind_sym = current_sym;

                // Determine the base atom for this access
                let base_atom = if i == 0 {
                    source_atom // First field accesses the original source
                } else {
                    let next_sym = self.inputs.symbols.fresh();
                    current_sym = next_sym;
                    self.builder.add(ir::Atom::Symbol(next_sym))
                };

                // Create the record access expression
                let access_expr = self
                    .builder
                    .add(ir::Expr::RecordAccess(ir::RecordAccessExpr {
                        bind: bind_sym,
                        base: base_atom,
                        label: field_label,
                        next: continuation,
                    }));

                continuation = access_expr;
            }

            self.next = continuation;
        } else {
            // If there are no fields, we just return the source atom
            self.emit(source_atom);
        }

        ControlFlow::Continue(())
    }

    fn visit_tag_expr(
        &mut self,
        id: TreeId<node::TagExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let tag = id.get(tree).0.get(tree).0;
        let tag_atom = self.builder.add(ir::Atom::Tag(tag.into()));

        self.emit(tag_atom);
        ControlFlow::Continue(())
    }

    fn visit_type_witness_expr(
        &mut self,
        id: TreeId<node::TypeWitnessExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let wit = *id.get(tree);

        let atom = match wit {
            node::TypeWitnessExpr::Label(l) => {
                let label = l.get(tree).0;
                ir::Atom::Label(ir::Label(label))
            }
            node::TypeWitnessExpr::Qualified(t) => self.inputs.witness(t),
        };

        let atom = self.builder.add(atom);
        self.emit(atom);

        ControlFlow::Continue(())
    }

    /// normalize(let x = e1 in e2, hole, ctx) =
    /// normalize(e1,x,normalize(e2,hole,ctx))
    fn visit_let_expr(
        &mut self,
        id: TreeId<node::LetExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::LetExpr {
            name, value, body, ..
        } = *id.get(tree);

        self.visit_expr(body, tree)?;
        self.hole = self.inputs.local(name);
        self.visit_expr(value, tree)
    }

    // normalize(\x => e, hole, ctx) =
    // let f = \x => normalize_with(e) in ctx[hole:=f]
    fn visit_lambda_expr(
        &mut self,
        id: TreeId<node::LambdaExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::LambdaExpr { param, body, .. } = *id.get(tree);

        let param = self.inputs.local(param);
        let body = self.with_fresh_context(tree, |this, tree| this.visit_expr(body, tree));
        let func = self.builder.add(ir::Atom::Func(ir::Func { param, body }));

        self.emit(func);
        ControlFlow::Continue(())
    }

    // normalize((e0 e1), hole, ctx) =
    // normalize(e1,x, normalize(e0,f, let hole = (f x) in ctx))
    fn visit_call_expr(
        &mut self,
        id: TreeId<node::CallExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::CallExpr { func, arg } = *id.get(tree);

        // Create fresh symbols and corresponding atoms
        let f_sym = self.inputs.symbols.fresh();
        let x_sym = self.inputs.symbols.fresh();

        let f_atom = self.builder.add(ir::Atom::Symbol(f_sym));
        let x_atom = self.builder.add(ir::Atom::Symbol(x_sym));

        // Create the call expression context and set continuation
        let call_expr = self.builder.add(ir::Expr::Call(ir::CallExpr {
            bind: self.hole,
            func: f_atom,
            arg: x_atom,
            next: self.next,
        }));
        self.next = call_expr;

        // Normalize in reverse order (CPS style)
        self.hole = x_sym;
        self.visit_expr(arg, tree)?;

        self.hole = f_sym;
        self.visit_expr(func, tree)?;

        ControlFlow::Continue(())
    }

    fn visit_handle_expr(
        &mut self,
        id: TreeId<node::HandleExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::HandleExpr { source, clauses } = id.get(tree);

        // Create a fresh symbol and atom for the source
        let source_sym = self.inputs.symbols.fresh();
        let source_atom = self.builder.add(ir::Atom::Symbol(source_sym));

        let mut next = None;

        for clause_id in clauses.get(tree).iter().copied().rev() {
            let node::HandlerClause { op, param, body } = *clause_id.get(tree);

            // Get the operation name as StrKey
            let op_name = op.get(tree).0;

            // Get the parameter symbol
            let param_sym = self.inputs.local(param);

            // Normalize the handler body with fresh context
            let body =
                self.with_fresh_context(tree, |normalizer, tree| normalizer.visit_expr(body, tree));

            // Create the handler clause
            let clause = self.builder.add(ir::HandlerClause {
                op: op_name,
                param: param_sym,
                body,
                next, // Link to the previous clause (building backwards)
            });

            next = Some(clause);
        }

        let clause = next.expect("HandleExpr should have at least one clause");

        // Create the handle expression context and set continuation
        let handle_expr = self.builder.add(ir::Expr::Handle(ir::HandleExpr {
            bind: self.hole,
            source: source_atom,
            clause,
            next: self.next,
        }));
        self.next = handle_expr;

        // Normalize in reverse order (CPS style)
        self.hole = source_sym;
        self.visit_expr(*source, tree)
    }

    fn visit_do_expr(
        &mut self,
        id: TreeId<node::DoExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::DoExpr { op, arg } = *id.get(tree);

        let op = op.get(tree).0;

        // Create fresh symbols and corresponding atoms
        let arg_sym = self.inputs.symbols.fresh();
        let arg_atom = self.builder.add(ir::Atom::Symbol(arg_sym));

        // Create the do expression context and set continuation
        let do_expr = self.builder.add(ir::Expr::Do(ir::DoExpr {
            bind: self.hole,
            op,
            arg: arg_atom,
            next: self.next,
        }));
        self.next = do_expr;

        // Normalize in reverse order (CPS style)
        self.hole = arg_sym;
        self.visit_expr(arg, tree)
    }

    fn visit_if_expr(
        &mut self,
        id: TreeId<node::IfExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::IfExpr {
            pred,
            then,
            or_else,
        } = *id.get(tree);

        // Create fresh symbol and corresponding atom
        let pred_sym = self.inputs.symbols.fresh();
        let pred_atom = self.builder.add(ir::Atom::Symbol(pred_sym));

        let then_expr = self.with_fresh_context(tree, |this, tree| this.visit_expr(then, tree));
        let or_else_expr =
            self.with_fresh_context(tree, |this, tree| this.visit_expr(or_else, tree));

        // Create the if expression context and set continuation
        let if_expr = self.builder.add(ir::Expr::If(ir::IfExpr {
            bind: self.hole,
            predicate: pred_atom,
            then: then_expr,
            or: or_else_expr,
            next: self.next,
        }));
        self.next = if_expr;

        // Normalize predicate
        self.hole = pred_sym;
        self.visit_expr(pred, tree)
    }

    fn visit_unary_expr(
        &mut self,
        id: TreeId<node::UnaryExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::UnaryExpr { op, operand } = *id.get(tree);

        // Create fresh symbol and corresponding atom
        let operand_sym = self.inputs.symbols.fresh();
        let operand_atom = self.builder.add(ir::Atom::Symbol(operand_sym));

        let unary_op = match *op.get(tree) {
            node::UnaryOp::Neg => ir::UnaryOp::Neg,
            node::UnaryOp::Not => ir::UnaryOp::Not,
        };

        // Create the unary expression context and set continuation
        let unary_expr = self.builder.add(ir::Expr::Unary(ir::UnaryExpr {
            bind: self.hole,
            op: unary_op,
            arg: operand_atom,
            next: self.next,
        }));
        self.next = unary_expr;

        // Normalize operand
        self.hole = operand_sym;
        self.visit_expr(operand, tree)
    }

    fn visit_binary_expr(
        &mut self,
        id: TreeId<node::BinaryExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::BinaryExpr { lhs, op, rhs } = *id.get(tree);

        // Create fresh symbols and correpsonding atoms
        let lhs_sym = self.inputs.symbols.fresh();
        let rhs_sym = self.inputs.symbols.fresh();

        let lhs_atom = self.builder.add(ir::Atom::Symbol(lhs_sym));
        let rhs_atom = self.builder.add(ir::Atom::Symbol(rhs_sym));

        let binary_op = match *op.get(tree) {
            node::BinaryOp::Add => ir::BinaryOp::Add,
            node::BinaryOp::Sub => ir::BinaryOp::Sub,
            node::BinaryOp::Mul => ir::BinaryOp::Mul,
            node::BinaryOp::Div => ir::BinaryOp::Div,
            node::BinaryOp::Rem => ir::BinaryOp::Rem,
            node::BinaryOp::Eq => ir::BinaryOp::Eq,
            node::BinaryOp::NotEq => ir::BinaryOp::NotEq,
            node::BinaryOp::Less => ir::BinaryOp::Less,
            node::BinaryOp::LessEq => ir::BinaryOp::LessEq,
            node::BinaryOp::Greater => ir::BinaryOp::Greater,
            node::BinaryOp::GreaterEq => ir::BinaryOp::GreaterEq,
            node::BinaryOp::And => ir::BinaryOp::And,
            node::BinaryOp::Or => ir::BinaryOp::Or,
            node::BinaryOp::Concat => ir::BinaryOp::Concat,
        };

        // Create the binary expression that will be the "context" for our normalizations
        let binary_expr = self.builder.add(ir::Expr::Binary(ir::BinaryExpr {
            bind: self.hole,
            op: binary_op,
            lhs: lhs_atom,
            rhs: rhs_atom,
            next: self.next,
        }));
        self.next = binary_expr;

        // Normalize in reverse order (CPS style):
        self.hole = rhs_sym;
        self.visit_expr(rhs, tree)?;

        self.hole = lhs_sym;
        self.visit_expr(lhs, tree)?;

        ControlFlow::Continue(())
    }

    fn visit_list_expr(
        &mut self,
        id: TreeId<node::ListExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let items = &id.get(tree).0;

        // Create fresh symbols for each item
        let item_syms = (0..items.len())
            .map(|_| self.inputs.symbols.fresh())
            .collect::<Vec<_>>();

        // Create the list expression context and set continuation
        let mut list_expr = ir::ListExpr {
            bind: self.hole,
            head: None,
            tail: None,
            next: self.next,
        };
        list_expr.prepend_all(item_syms.iter().map(ir::Atom::from), self.builder);
        self.next = self.builder.add(ir::Expr::List(list_expr));

        // Normalize expressions in reverse order (CPS style)
        for (expr, sym) in items.get(tree).iter().copied().rev().zip(item_syms) {
            self.hole = sym;
            self.visit_expr(expr, tree)?;
        }

        ControlFlow::Continue(())
    }

    fn visit_record_expr(
        &mut self,
        id: TreeId<node::RecordExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let fields = &id.get(tree).0;

        // Create fresh symbols for each field value
        let field_value_syms: Vec<_> = (0..fields.len())
            .map(|_| self.inputs.symbols.fresh())
            .collect();

        //  Build the IR field pairs and SORT them statically by key.
        // We use a stable sort to preserve original shadowing order if duplicate keys exist
        // and reverse the order because the ir builder prepends fields to the head of the list.
        let mut field_pairs: Vec<_> = fields
            .get(tree)
            .iter()
            .copied()
            .zip(&field_value_syms)
            .map(|(field_id, &value_sym)| {
                let field = field_id.get(tree);
                let label = field.label.get(tree).0;
                (label, ir::Atom::Symbol(value_sym))
            })
            .collect();
        field_pairs.sort_by_key(|(label, _)| std::cmp::Reverse(*label));

        // Create the record expression context and set continuation
        let mut record_expr = ir::RecordExpr {
            bind: self.hole,
            head: None,
            next: self.next,
        };
        record_expr.extend(field_pairs, self.builder);
        self.next = self.builder.add(ir::Expr::Record(record_expr));

        // Normalize field values in reverse order (CPS style)
        for (field_id, &value_sym) in fields
            .get(tree)
            .iter()
            .copied()
            .rev()
            .zip(field_value_syms.iter().rev())
        {
            let field = field_id.get(tree);
            self.hole = value_sym;
            self.visit_expr(field.value, tree)?;
        }

        ControlFlow::Continue(())
    }

    fn visit_record_extend_expr(
        &mut self,
        id: TreeId<node::RecordExtendExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::RecordExtendExpr {
            source,
            field_path,
            value,
            ..
        } = *id.get(tree);

        // Create fresh symbols and corresponding atoms
        let value_sym = self.inputs.symbols.fresh();
        let source_sym = self.inputs.symbols.fresh();

        let value_atom = self.builder.add(ir::Atom::Symbol(value_sym));
        let source_atom = self.builder.add(ir::Atom::Symbol(source_sym));

        // Build FieldPath from AST field path
        let field_path = field_path.get(tree).0.get(tree);
        let path = self.build_field_path(field_path, tree);

        // Create the record extend expression context and set continuation
        let extend_expr = self
            .builder
            .add(ir::Expr::RecordExtend(ir::RecordExtendExpr {
                bind: self.hole,
                base: source_atom,
                path,
                value: value_atom,
                next: self.next,
            }));
        self.next = extend_expr;

        // Normalize in reverse order (CPS style)
        self.hole = value_sym;
        self.visit_expr(value, tree)?;

        self.hole = source_sym;
        self.visit_expr(source, tree)?;

        ControlFlow::Continue(())
    }

    fn visit_record_restrict_expr(
        &mut self,
        id: TreeId<node::RecordRestrictExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::RecordRestrictExpr {
            source, field_path, ..
        } = *id.get(tree);

        // Create fresh symbol and corresponding atom
        let source_sym = self.inputs.symbols.fresh();
        let source_atom = self.builder.add(ir::Atom::Symbol(source_sym));

        // Build FieldPath from AST field path
        let field_path = field_path.get(tree).0.get(tree);
        let path = self.build_field_path(field_path, tree);

        // Create the record restrict expression context and set continuation
        let restrict_expr = self
            .builder
            .add(ir::Expr::RecordRestrict(ir::RecordRestrictExpr {
                bind: self.hole,
                base: source_atom,
                path,
                next: self.next,
            }));
        self.next = restrict_expr;

        // Normalize in reverse order (CPS style)
        self.hole = source_sym;
        self.visit_expr(source, tree)?;

        ControlFlow::Continue(())
    }

    fn visit_record_update_expr(
        &mut self,
        id: TreeId<node::RecordUpdateExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::RecordUpdateExpr {
            source,
            field_path,
            op,
            value,
            ..
        } = *id.get(tree);

        // Create fresh symbols and corresponding atoms
        let value_sym = self.inputs.symbols.fresh();
        let source_sym = self.inputs.symbols.fresh();

        let value_atom = self.builder.add(ir::Atom::Symbol(value_sym));
        let source_atom = self.builder.add(ir::Atom::Symbol(source_sym));

        // Build FieldPath from AST field path
        let field_path = field_path.get(tree).0.get(tree);
        let path = self.build_field_path(field_path, tree);

        let op = match *op.get(tree) {
            node::RecordUpdateOp::Assign => ir::RecordUpdateOp::Assign,
            node::RecordUpdateOp::AddAssign => ir::RecordUpdateOp::AddAssign,
            node::RecordUpdateOp::SubAssign => ir::RecordUpdateOp::SubAssign,
            node::RecordUpdateOp::MulAssign => ir::RecordUpdateOp::MulAssign,
            node::RecordUpdateOp::DivAssign => ir::RecordUpdateOp::DivAssign,
            node::RecordUpdateOp::RemAssign => ir::RecordUpdateOp::RemAssign,
        };

        // Create the record update expression context and set continuation
        let update_expr = self
            .builder
            .add(ir::Expr::RecordUpdate(ir::RecordUpdateExpr {
                bind: self.hole,
                base: source_atom,
                path,
                op,
                value: value_atom,
                next: self.next,
            }));
        self.next = update_expr;

        // Normalize in reverse order (CPS style)
        self.hole = value_sym;
        self.visit_expr(value, tree)?;

        self.hole = source_sym;
        self.visit_expr(source, tree)?;

        ControlFlow::Continue(())
    }

    fn visit_record_merge_expr(
        &mut self,
        id: TreeId<node::RecordMergeExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::RecordMergeExpr { lhs, rhs } = *id.get(tree);

        // Create fresh symbols and correpsonding atoms
        let lhs_sym = self.inputs.symbols.fresh();
        let rhs_sym = self.inputs.symbols.fresh();

        let lhs_atom = self.builder.add(ir::Atom::Symbol(lhs_sym));
        let rhs_atom = self.builder.add(ir::Atom::Symbol(rhs_sym));

        // Create the binary expression that will be the "context" for our normalizations
        let binary_expr = self.builder.add(ir::Expr::Binary(ir::BinaryExpr {
            bind: self.hole,
            op: ir::BinaryOp::Merge,
            lhs: lhs_atom,
            rhs: rhs_atom,
            next: self.next,
        }));
        self.next = binary_expr;

        // Normalize in reverse order (CPS style):
        self.hole = rhs_sym;
        self.visit_expr(rhs, tree)?;

        self.hole = lhs_sym;
        self.visit_expr(lhs, tree)?;

        ControlFlow::Continue(())
    }

    fn visit_case_expr(
        &mut self,
        id: TreeId<node::CaseExpr>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::CaseExpr { source, branches } = id.get(tree);

        // Save the current hole - this is where the case result should go
        let result_hole = self.hole;

        // Create symbol for the value being matched
        let source_sym = self.inputs.symbols.fresh();

        let mut on_failure = self
            .builder
            .add(ir::PatternMatcher::Failure(ir::PatternFailure));

        for branch_id in branches.get(tree).iter().copied().rev() {
            let node::CaseBranch { pat, body } = *branch_id.get(tree);

            // Save the current continuation
            let saved_next = self.next;

            // Set hole to result_hole for the branch body
            self.hole = result_hole;

            self.visit_expr(body, tree)?;
            let branch_next = self.next; // Capture the branch expression

            // Restore the continuation for the next iteration
            self.next = saved_next;

            let on_success = self
                .builder
                .add(ir::PatternMatcher::Success(ir::PatternSuccess {
                    next: branch_next, // Use the captured branch expression
                }));

            let mut pat_normalizer = PatternNormalizer::new(
                result_hole, // result binding
                source_sym,  // value being matched
                on_success,
                on_failure,
                self.inputs,
                self.builder,
            );
            pat.visit_by(&mut pat_normalizer, tree)?;

            on_failure = pat_normalizer.on_success; // This is now the root pattern matcher
        }

        // Create the case expression with the final pattern matcher
        let case_expr = ir::PatternMatchExpr {
            bind: result_hole, // Use the saved hole
            matcher: on_failure,
            next: self.next,
        };
        self.next = self.builder.add(ir::Expr::PatternMatch(case_expr));

        // Normalize the source (CPS style)
        self.hole = source_sym;
        self.visit_expr(*source, tree)?;

        ControlFlow::Continue(())
    }
}

#[derive(Debug)]
struct PatternNormalizer<'a, 'p> {
    hole: ir::Symbol,   // Where case result goes
    source: ir::Symbol, // What we're matching against
    on_success: InstrId<ir::PatternMatcher>,
    on_failure: InstrId<ir::PatternMatcher>,
    inputs: &'a mut Inputs<'p>,
    builder: &'a mut IrBuilder,
}

impl<'a, 'p> PatternNormalizer<'a, 'p> {
    fn new(
        hole: ir::Symbol,
        source: ir::Symbol,
        on_success: InstrId<ir::PatternMatcher>,
        on_failure: InstrId<ir::PatternMatcher>,
        inputs: &'a mut Inputs<'p>,
        builder: &'a mut IrBuilder,
    ) -> Self {
        Self {
            hole,
            source,
            on_success,
            on_failure,
            inputs,
            builder,
        }
    }
}

impl<M: 'static> Visitor<M> for PatternNormalizer<'_, '_> {
    type BreakValue = !;

    fn visit_any_pat(
        &mut self,
        _id: TreeId<node::AnyPat>,
        _tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        // No testing nor extraction needed
        // Not even a symbol needed so maybe just do nothing here ?

        ControlFlow::Continue(())
    }

    fn visit_bind_pat(
        &mut self,
        id: TreeId<node::BindPat>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let bind = self.inputs.local(id.get(tree).0);

        // Here is the correct place to extract, probably not elsewhere
        self.on_success = self.builder.add(ir::PatternMatcher::Identity(ir::Identity {
            bind,
            source: self.source,
            next: self.on_success,
        }));

        ControlFlow::Continue(())
    }
    fn visit_literal_pat(
        &mut self,
        id: TreeId<node::LiteralPat>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        // I think I should actually only create ExtractIdentity in the bind pat
        // LiteralPat are only tests anyway and will never be doing any binding
        // self.on_success =
        //     self.builder
        //         .add(ir::PatternMatcher::ExtractIdentity(ir::ExtractIdentity {
        //             bind: self.hole,
        //             source: self.source,
        //             next: self.on_success,
        //         }));

        self.on_success = match *id.get(tree) {
            node::LiteralPat::Unit => self.builder.add(ir::PatternMatcher::IsUnit(ir::IsUnit {
                source: self.source,
                on_success: self.on_success,
                on_failure: self.on_failure,
            })),
            node::LiteralPat::Bool(payload) => {
                self.builder.add(ir::PatternMatcher::IsBool(ir::IsBool {
                    source: self.source,
                    payload,
                    on_success: self.on_success,
                    on_failure: self.on_failure,
                }))
            }
            node::LiteralPat::Num(payload) => {
                self.builder.add(ir::PatternMatcher::IsNum(ir::IsNum {
                    source: self.source,
                    payload,
                    on_success: self.on_success,
                    on_failure: self.on_failure,
                }))
            }
            node::LiteralPat::Char(payload) => {
                self.builder.add(ir::PatternMatcher::IsChar(ir::IsChar {
                    source: self.source,
                    payload,
                    on_success: self.on_success,
                    on_failure: self.on_failure,
                }))
            }
            node::LiteralPat::Str(payload) => {
                self.builder.add(ir::PatternMatcher::IsStr(ir::IsStr {
                    source: self.source,
                    payload,
                    on_success: self.on_success,
                    on_failure: self.on_failure,
                }))
            }
        };

        ControlFlow::Continue(())
    }

    fn visit_list_pat(
        &mut self,
        id: TreeId<node::ListPat>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let elements = &id.get(tree).0;

        let mut iter = elements.get(tree).iter().copied();
        let mut source = self.source;
        let mut spread_sym = None;

        struct El {
            head: ir::Symbol,
            tail: ir::Symbol,
            source: ir::Symbol,
            pat: TreeId<node::Pat>,
        }

        let mut heads = Vec::new();
        let mut tails = Vec::new();

        while let Some(el) = iter.next() {
            match *el.get(tree) {
                node::ListElPat::Pat(pat) => {
                    // Create a fresh symbols for this element
                    let head = self.inputs.symbols.fresh();
                    let tail_list = self.inputs.symbols.fresh();

                    let el = El {
                        head,
                        tail: tail_list,
                        source,
                        pat,
                    };

                    heads.push(el);
                    source = tail_list;
                }
                node::ListElPat::Spread(name) => {
                    if let Some(name) = name {
                        spread_sym = Some(self.inputs.local(name));
                    } else {
                        spread_sym = Some(self.inputs.symbols.fresh());
                    }

                    break;
                }
            }
        }

        while let Some(el) = iter.next_back() {
            match *el.get(tree) {
                node::ListElPat::Pat(pat) => {
                    // Create a fresh symbols for this element
                    let tail = self.inputs.symbols.fresh();
                    let head_list = self.inputs.symbols.fresh();

                    let el = El {
                        head: head_list,
                        tail,
                        source,
                        pat,
                    };

                    tails.push(el);
                    source = head_list;
                }
                node::ListElPat::Spread(_) => {
                    // There should only be one spread,
                    // TODO handle gracefully somewhere else
                    panic!("Only one spread allowed in list patterns");
                }
            }
        }

        // Spread must be processed first as it happens last in execution
        if let Some(bind) = spread_sym {
            // Add extractor for the spread
            self.on_success = self.builder.add(ir::PatternMatcher::Identity(ir::Identity {
                bind,
                source,
                next: self.on_success,
            }));
        }

        for El {
            head,
            tail,
            source,
            pat,
        } in tails
        {
            // Create nested pattern normalizer for this element
            let mut nested_normalizer = PatternNormalizer::new(
                self.hole,
                tail,
                self.on_success,
                self.on_failure,
                self.inputs,
                self.builder,
            );

            // Visit the nested pattern
            pat.visit_by(&mut nested_normalizer, tree)?;
            let next = nested_normalizer.on_success;

            self.on_success =
                self.builder
                    .add(ir::PatternMatcher::ListSplitTail(ir::ListSplitTail {
                        head_list: head,
                        tail,
                        source,
                        next,
                    }));
        }

        // Add all head patterns in reverse order
        for El {
            head,
            tail,
            source,
            pat,
        } in heads.into_iter().rev()
        {
            // Create nested pattern normalizer for this element
            let mut nested_normalizer = PatternNormalizer::new(
                self.hole,
                head,
                self.on_success,
                self.on_failure,
                self.inputs,
                self.builder,
            );

            // Visit the nested pattern
            pat.visit_by(&mut nested_normalizer, tree)?;
            let next = nested_normalizer.on_success;

            self.on_success =
                self.builder
                    .add(ir::PatternMatcher::ListSplitHead(ir::ListSplitHead {
                        head,
                        tail_list: tail,
                        source,
                        next,
                    }));
        }

        let length = elements.len() as u32;

        // Determine what list tests we need and spread extraction
        if spread_sym.is_some() {
            // Has spread - need at least `regular_count` elements
            self.on_success =
                self.builder
                    .add(ir::PatternMatcher::ListIsAtLeast(ir::ListIsAtLeast {
                        source: self.source,
                        min_length: length - 1,
                        on_success: self.on_success,
                        on_failure: self.on_failure,
                    }));
        } else {
            // No spread - need exactly `regular_count` elements
            self.on_success = self
                .builder
                .add(ir::PatternMatcher::ListIsExact(ir::ListIsExact {
                    source: self.source,
                    length,
                    on_success: self.on_success,
                    on_failure: self.on_failure,
                }))
        }

        // Add IsList test
        self.on_success = self.builder.add(ir::PatternMatcher::IsList(ir::IsList {
            source: self.source,
            on_success: self.on_success,
            on_failure: self.on_failure,
        }));

        ControlFlow::Continue(())
    }

    // TODO this is a weird implementation maybe record patterns need a different design
    fn visit_record_pat(
        &mut self,
        id: TreeId<node::RecordPat>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let node::RecordPat { fields, .. } = id.get(tree);

        // Build the chain backwards, starting from the final success
        let mut current_success = self.on_success;

        // Process fields in reverse order to build the chain backwards
        for field_id in fields.get(tree).iter().copied().rev() {
            let node::RecordFieldPat { pat, field } = *field_id.get(tree);

            let name = field;
            let field = field.get(tree).0;

            if let Some(pat_id) = pat {
                // Field has a pattern - need to extract and match
                let field_sym = self.inputs.symbols.fresh();

                // Create nested pattern normalizer for the field pattern
                let mut nested_normalizer = PatternNormalizer::new(
                    self.hole,
                    field_sym,
                    current_success,
                    self.on_failure,
                    self.inputs,
                    self.builder,
                );

                // Visit the nested pattern
                pat_id.visit_by(&mut nested_normalizer, tree)?;
                let next = nested_normalizer.on_success;

                // Create field extraction
                current_success =
                    self.builder
                        .add(ir::PatternMatcher::RecordGetAt(ir::RecordGetAt {
                            bind: field_sym,
                            source: self.source,
                            field,
                            next,
                        }));
            } else {
                // Field has no pattern - it's a binding like { a }
                let field_sym = self.inputs.local(name);

                // Create field extraction and binding
                current_success =
                    self.builder
                        .add(ir::PatternMatcher::RecordGetAt(ir::RecordGetAt {
                            bind: field_sym,
                            source: self.source,
                            field,
                            next: current_success,
                        }));
            }

            // TODO not needed ?
            // // Add field existence check
            // current_success =
            //     self.builder
            //         .add(ir::PatternMatcher::RecordHasField(ir::RecordHasField {
            //             source: self.source,
            //             field,
            //             on_success: current_success,
            //             on_failure: self.on_failure,
            //         }));
        }

        // Add IsRecord test (happens first)
        self.on_success = self.builder.add(ir::PatternMatcher::IsRecord(ir::IsRecord {
            source: self.source,
            on_success: current_success,
            on_failure: self.on_failure,
        }));

        ControlFlow::Continue(())
    }

    fn visit_variant_pat(
        &mut self,
        id: TreeId<node::VariantPat>,
        tree: &Tree<M>,
    ) -> ControlFlow<Self::BreakValue> {
        let variant_pat = id.get(tree);
        let tags = &variant_pat.0;

        if tags.is_empty() {
            // Empty variant pattern - shouldn't happen, but handle gracefully
            self.on_success = self
                .builder
                .add(ir::PatternMatcher::Failure(ir::PatternFailure));
            return ControlFlow::Continue(());
        }

        // For variant patterns, we need to try each tag in sequence
        // Build the chain from right to left (last tag to first tag)
        let mut current_failure = self.on_failure;

        for tag_id in tags.get(tree).iter().copied().rev() {
            let tag_pat = tag_id.get(tree);
            let tag_name = tag_pat.tag.get(tree).0;

            let mut tag_success = self.on_success;

            if let Some(pat_id) = tag_pat.pat {
                let pat_sym = self.inputs.symbols.fresh();

                // Tag has a pattern - need to match against variant value
                // Note: The variant value extraction is handled implicitly by IsVariant
                // The pattern should match against the same source symbol
                let mut nested_normalizer = PatternNormalizer::new(
                    self.hole,
                    pat_sym, // Variant value is in here after VariantGet extraction
                    tag_success,
                    current_failure,
                    self.inputs,
                    self.builder,
                );

                // Visit the nested pattern
                pat_id.visit_by(&mut nested_normalizer, tree)?;
                tag_success = nested_normalizer.on_success;

                // Create the variant extraction
                tag_success = self
                    .builder
                    .add(ir::PatternMatcher::VariantGet(ir::VariantGet {
                        bind: pat_sym,
                        source: self.source,
                        next: tag_success,
                    }));
            }

            // Create variant tag test
            let variant_test = self
                .builder
                .add(ir::PatternMatcher::IsVariant(ir::IsVariant {
                    source: self.source,
                    tag: tag_name,
                    on_success: tag_success,
                    on_failure: current_failure,
                }));

            // This test becomes the failure continuation for the next test
            current_failure = variant_test;
        }

        // The first tag test becomes our success continuation
        self.on_success = current_failure;

        ControlFlow::Continue(())
    }
}
