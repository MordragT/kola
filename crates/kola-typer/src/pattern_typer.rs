use kola_span::Loc;
use kola_tree::prelude::*;
use std::ops::ControlFlow;

use kola_types::types::{Label, LabeledType, MonoType, Row};

use crate::{constraints::Constraints, env::LocalTypeEnv};

/// Constrains a pattern against its input type and records its local bindings.
pub struct PatternTyper<'a> {
    env: &'a mut LocalTypeEnv,
    cons: &'a mut Constraints,
    source: MonoType,
    span: Loc,
}

impl<'a> PatternTyper<'a> {
    pub fn new(
        env: &'a mut LocalTypeEnv,
        cons: &'a mut Constraints,
        source: MonoType,
        span: Loc,
    ) -> Self {
        Self {
            env,
            cons,
            source,
            span,
        }
    }

    pub fn run<N>(mut self, id: Id<N>, tree: &Tree)
    where
        Id<N>: Visitable<Loc>,
    {
        ControlFlow::Continue(()) = id.visit_by(&mut self, tree)
    }
}

impl<'a> Visitor<Loc> for PatternTyper<'a> {
    type BreakValue = !;

    /// **Error Pattern:**
    /// Pattern parsing error - no typing rules apply
    fn visit_pat_error(
        &mut self,
        _id: Id<node::PatError>,
        _tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        todo!()
    }

    /// **Wildcard Pattern:**
    /// ```text
    /// α fresh
    /// -----------------------
    /// ∆;Γ ⊢ _ ⇒ α ⊣ Γ
    /// ```
    /// Wildcard matches any type without binding variables.
    fn visit_any_pat(
        &mut self,
        _id: Id<node::AnyPat>,
        _tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        // Wildcard pattern matches any type - no constraints needed
        // The source type can be anything, and we don't bind any variables
        // This implements the rule: ∆;Γ ⊢ _ ⇒ α ⊣ Γ (where α is the source type)
        ControlFlow::Continue(())
    }

    /// **Literal Patterns:**
    /// ```text
    /// ∆;Γ ⊢ 42 ⇒ Num ⊣ Γ
    /// ∆;Γ ⊢ true ⇒ Bool ⊣ Γ
    /// ∆;Γ ⊢ () ⇒ Unit ⊣ Γ
    /// ```
    /// Literal patterns must match the source type exactly.
    fn visit_literal_pat(
        &mut self,
        id: Id<node::LiteralPat>,
        _tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        // Get the literal pattern and determine its type
        let literal_type = match *id.get(_tree) {
            node::LiteralPat::Unit => MonoType::UNIT,
            node::LiteralPat::Bool(_) => MonoType::BOOL,
            node::LiteralPat::Num(_) => MonoType::NUM,
            node::LiteralPat::Char(_) => MonoType::CHAR,
            node::LiteralPat::Str(_) => MonoType::STR,
        };

        // Constrain the source type to match the literal type exactly
        // This implements the rule: ∆;Γ ⊢ literal ⇒ literal_type ⊣ Γ
        self.cons
            .constrain_equal(self.source.clone(), literal_type, self.span);

        // Literal patterns don't bind any variables, so no environment changes
        ControlFlow::Continue(())
    }

    /// **Bind Pattern:**
    /// ```text
    /// α fresh
    /// -----------------------
    /// ∆;Γ ⊢ x ⇒ α ⊣ Γ[x : α]
    /// ```
    /// Bind pattern matches any type and binds the variable to that type.
    fn visit_bind_pat(
        &mut self,
        id: Id<node::BindPat>,
        tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        // Get the variable name from the bind pattern
        let var_name = id.get(tree).0.get(tree).0;

        // Bind the variable to the source type in the environment
        // This implements the rule: ∆;Γ ⊢ x ⇒ α ⊣ Γ[x : α]
        // where α is the source type and x is the variable name
        self.env.enter(var_name, self.source.clone());

        // No constraints needed - bind patterns accept any type
        // The environment is now extended with the new binding
        ControlFlow::Continue(())
    }

    /// **List Patterns:**
    /// ```text
    /// ∆;Γ ⊢ p₁ ⇒ τ ⊣ Γ₁    ∆;Γ₁ ⊢ p₂ ⇒ τ ⊣ Γ₂    ...    ∆;Γₙ₋₁ ⊢ pₙ ⇒ τ ⊣ Γₙ
    /// -----------------------
    /// ∆;Γ ⊢ [p₁, p₂, ..., pₙ] ⇒ List τ ⊣ Γₙ
    /// ```
    ///
    /// **List Spread Patterns:**
    /// ```text
    /// ∆;Γ ⊢ p₁ ⇒ τ ⊣ Γ₁    ∆;Γ₁ ⊢ p₂ ⇒ τ ⊣ Γ₂    ...    ∆;Γₙ₋₁ ⊢ pₙ ⇒ τ ⊣ Γₙ
    /// -----------------------
    /// ∆;Γ ⊢ [p₁, p₂, ..., pₙ, ...x] ⇒ List τ ⊣ Γₙ[x : List τ]
    /// ```
    fn visit_list_pat(
        &mut self,
        id: Id<node::ListPat>,
        tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        // Get the list elements from the pattern
        let elements = id.get(tree).0;

        // Create a fresh type variable for the element type
        let element_type = MonoType::var();

        // Constrain the source type to be List(element_type)
        // This implements: ∆;Γ ⊢ [p₁, p₂, ..., pₙ] ⇒ List τ ⊣ Γₙ
        let expected_list_type = MonoType::list(element_type.clone());
        self.cons
            .constrain_equal(self.source.clone(), expected_list_type, self.span);

        // Process each element in the list pattern
        for element_id in elements.get(tree).iter().copied() {
            match *element_id.get(tree) {
                node::ListElPat::Pat(pat_id) => {
                    // Regular pattern element - type it against the element type
                    // TODO create better functionality for this
                    let element_typer =
                        PatternTyper::new(self.env, self.cons, element_type.clone(), self.span);
                    element_typer.run::<node::Pat>(pat_id, tree);
                }
                node::ListElPat::Spread(maybe_name) => {
                    // Spread pattern - if there's a name, bind it to List(element_type)
                    if let Some(name_id) = maybe_name {
                        let var_name = name_id.get(tree).0.clone();
                        let rest_type = MonoType::list(element_type.clone());
                        self.env.enter(var_name, rest_type);
                    }
                    // If no name (anonymous spread), no binding needed
                }
            }
        }

        ControlFlow::Continue(())
    }

    /// **Record Patterns:**
    /// - Exact record: `{ l₁ : p₁, ..., lₙ : pₙ } ⇒ { l₁ : τ₁, ..., lₙ : τₙ }`
    /// - Polymorphic record: `{ l₁ : p₁, ..., lₙ : pₙ, ... } ⇒ { l₁ : τ₁, ..., lₙ : τₙ | ρ }`
    fn visit_record_pat(
        &mut self,
        id: Id<node::RecordPat>,
        tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        let node::RecordPat { fields, polymorph } = id.get(tree);

        // Build the record type from right to left (inside-out)
        // This creates: { field₁ : τ₁, field₂ : τ₂, ... | tail }

        // For polymorphic records: { ... } creates a row variable
        let mut expected = if *polymorph { Row::var() } else { Row::Empty };

        // Process fields in reverse to build the row type correctly // TODO probably not necessary ?
        for field_id in fields.get(tree).iter().copied().rev() {
            let node::RecordFieldPat { field, pat } = *field_id.get(tree);
            let field_name = field.get(tree).0;

            let field_type = MonoType::var();
            let labeled_field = LabeledType::new(Label(field_name), field_type.clone());

            expected = expected.extend(labeled_field);

            if let Some(pat_id) = pat {
                let field_typer = PatternTyper::new(self.env, self.cons, field_type, self.span);
                field_typer.run::<node::Pat>(pat_id, tree);
            } else {
                // Field shorthand: { field } means { field: field }
                // Bind the field name to the field type
                self.env.enter(field_name, field_type);
            }
        }

        // Constrain the source type to match our expected record type
        // This implements both rules:
        // - Exact: { l₁ : p₁, ..., lₙ : pₙ } ⇒ { l₁ : τ₁, ..., lₙ : τₙ }
        // - Polymorphic: { l₁ : p₁, ..., lₙ : pₙ, ... } ⇒ { l₁ : τ₁, ..., lₙ : τₙ | ρ }
        self.cons
            .constrain_equal(self.source.clone(), MonoType::record(expected), self.span);

        ControlFlow::Continue(())
    }

    /// **Variant Patterns:**
    /// ```text
    /// ∆;Γ ⊢ p₁ ⇒ τ₁ ⊣ Γ₁    ∆;Γ₁ ⊢ p₂ ⇒ τ₂ ⊣ Γ₂    ...    ρ fresh
    /// -----------------------
    /// ∆;Γ ⊢ < l₁ : p₁, l₂ : p₂, ... > ⇒ < l₁ : τ₁, l₂ : τ₂, ... | ρ > ⊣ Γₙ
    /// ```
    fn visit_variant_pat(
        &mut self,
        id: Id<node::VariantPat>,
        tree: &Tree,
    ) -> ControlFlow<Self::BreakValue> {
        let cases = id.get(tree).0;

        // Build the expected variant type by processing each case pattern
        // This creates: < case₁ : τ₁, case₂ : τ₂, ... | ρ >

        // Variant patterns are always polymorphic - they create an open variant
        // with a row variable to allow additional cases
        let mut expected = Row::var();

        // Process cases in reverse to build the row type correctly (inside-out)
        for case_id in cases.get(tree).iter().copied().rev() {
            let node::VariantTagPat { tag, pat } = *case_id.get(tree);
            let tag_name = tag.get(tree).0;

            let tag_type = MonoType::var();
            let labeled_case = LabeledType::new(Label(tag_name), tag_type.clone());

            expected = expected.extend(labeled_case);

            if let Some(pat_id) = pat {
                let case_typer = PatternTyper::new(self.env, self.cons, tag_type, self.span);
                case_typer.run::<node::Pat>(pat_id, tree);
            }
            // If no pattern, the case has Unit type (no additional constraint needed)
            // TODO but I then must restrict the case type to be Unit ?
        }

        // Constrain the source type to match our expected variant type
        // This implements: ∆;Γ ⊢ < l₁ : p₁, l₂ : p₂, ... > ⇒ < l₁ : τ₁, l₂ : τ₂, ... | ρ > ⊣ Γₙ
        self.cons
            .constrain_equal(self.source.clone(), MonoType::variant(expected), self.span);

        ControlFlow::Continue(())
    }

    fn visit_pat(&mut self, id: Id<node::Pat>, tree: &Tree) -> ControlFlow<Self::BreakValue> {
        match *id.get(tree) {
            node::Pat::Error(error_id) => self.visit_pat_error(error_id, tree),
            node::Pat::Any(any_id) => self.visit_any_pat(any_id, tree),
            node::Pat::Literal(literal_id) => self.visit_literal_pat(literal_id, tree),
            node::Pat::Bind(bind_id) => self.visit_bind_pat(bind_id, tree),
            node::Pat::List(list_id) => self.visit_list_pat(list_id, tree),
            node::Pat::Record(record_id) => self.visit_record_pat(record_id, tree),
            node::Pat::Variant(variant_id) => self.visit_variant_pat(variant_id, tree),
        }
    }
}

#[cfg(test)]
mod tests {

    use kola_interner::StrInterner;
    use kola_tree::prelude::*;
    use kola_types::types::*;

    use crate::{
        error::TypeError,
        test::{run_typer, test_loc},
    };

    #[test]
    fn case_literal_pattern() {
        let mut builder = Tree::new();

        // case 42 of 42 => true, _ => false
        let source = builder.alloc_located((node::LiteralExpr::Num(42.0), test_loc()));

        let pat1 = builder.alloc_located((node::LiteralPat::Num(42.0), test_loc()));
        let expr1 = builder.alloc_located((node::LiteralExpr::Bool(true), test_loc()));
        let branch1 = node::CaseBranch::new_in(pat1, expr1, test_loc(), &mut builder);

        let pat2 = builder.alloc_located((node::AnyPat, test_loc()));
        let expr2 = builder.alloc_located((node::LiteralExpr::Bool(false), test_loc()));
        let branch2 = node::CaseBranch::new_in(pat2, expr2, test_loc(), &mut builder);

        let case_expr =
            node::CaseExpr::new_in(source, vec![branch1, branch2], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, StrInterner::default()).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::BOOL);
    }

    #[test]
    fn case_literal_pattern_mismatch() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case "hello" of 42 => true, _ => false (should fail: string vs number)
        let source =
            builder.alloc_located((node::LiteralExpr::Str(interner.intern("hello")), test_loc()));

        let pat1 = builder.alloc_located((node::LiteralPat::Num(42.0), test_loc()));
        let expr1 = builder.alloc_located((node::LiteralExpr::Bool(true), test_loc()));
        let branch1 = node::CaseBranch::new_in(pat1, expr1, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch1], test_loc(), &mut builder);

        let (errors, _) = run_typer(builder, case_expr, interner).unwrap_err();

        assert_eq!(
            errors[0],
            TypeError::CannotUnify {
                expected: MonoType::STR,
                actual: MonoType::NUM
            }
        );
    }

    #[test]
    fn case_wildcard_pattern() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case 42 of _ => "anything"
        let source = builder.alloc_located((node::LiteralExpr::Num(42.0), test_loc()));
        let pat = builder.alloc_located((node::AnyPat, test_loc()));
        let expr = builder.alloc_located((
            node::LiteralExpr::Str(interner.intern("anything")),
            test_loc(),
        ));
        let branch = node::CaseBranch::new_in(pat, expr, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::STR);
    }

    #[test]
    fn case_bind_pattern() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case 42 of x => x
        let source = builder.alloc_located((node::LiteralExpr::Num(42.0), test_loc()));

        let x = interner.intern("x");
        let pat = node::BindPat::new_in(x, test_loc(), &mut builder);
        let expr = node::QualifiedExpr::new_in(None, x, None, test_loc(), &mut builder);
        let branch = node::CaseBranch::new_in(pat, expr, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::NUM);
    }

    #[test]
    fn case_list_pattern_empty() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case [] of [] => "empty", _ => "not empty"
        let source = node::ListExpr::empty_in(test_loc(), &mut builder);

        let pat1 = builder.alloc_located((node::ListPat(SliceId::empty()), test_loc()));
        let expr1 =
            builder.alloc_located((node::LiteralExpr::Str(interner.intern("empty")), test_loc()));
        let branch1 = node::CaseBranch::new_in(pat1, expr1, test_loc(), &mut builder);

        let pat2 = builder.alloc_located((node::AnyPat, test_loc()));
        let expr2 = builder.alloc_located((
            node::LiteralExpr::Str(interner.intern("not empty")),
            test_loc(),
        ));
        let branch2 = node::CaseBranch::new_in(pat2, expr2, test_loc(), &mut builder);

        let case_expr =
            node::CaseExpr::new_in(source, vec![branch1, branch2], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::STR);
    }

    #[test]
    fn case_list_pattern_with_elements() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case [1, 2, 3] of [x, y, z] => x
        let elem1 = builder.alloc_located((node::LiteralExpr::Num(1.0), test_loc()));
        let elem2 = builder.alloc_located((node::LiteralExpr::Num(2.0), test_loc()));
        let elem3 = builder.alloc_located((node::LiteralExpr::Num(3.0), test_loc()));
        let source = node::ListExpr::new_in(vec![elem1, elem2, elem3], test_loc(), &mut builder);

        let x = interner.intern("x");
        let y = interner.intern("y");
        let z = interner.intern("z");

        let pat_x = node::BindPat::new_in(x, test_loc(), &mut builder);
        let pat_y = node::BindPat::new_in(y, test_loc(), &mut builder);
        let pat_z = node::BindPat::new_in(z, test_loc(), &mut builder);

        let el_x = node::ListElPat::pat(pat_x, test_loc(), &mut builder);
        let el_y = node::ListElPat::pat(pat_y, test_loc(), &mut builder);
        let el_z = node::ListElPat::pat(pat_z, test_loc(), &mut builder);

        let list_pat_slice = builder.alloc_slice([el_x, el_y, el_z]);
        let list_pat = builder.alloc_located((node::ListPat(list_pat_slice), test_loc()));
        let expr = node::QualifiedExpr::new_in(None, x, None, test_loc(), &mut builder);
        let branch = node::CaseBranch::new_in(list_pat, expr, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::NUM);
    }

    #[test]
    fn case_list_pattern_with_spread() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case [1, 2, 3] of [head, ...tail] => head
        let elem1 = builder.alloc_located((node::LiteralExpr::Num(1.0), test_loc()));
        let elem2 = builder.alloc_located((node::LiteralExpr::Num(2.0), test_loc()));
        let elem3 = builder.alloc_located((node::LiteralExpr::Num(3.0), test_loc()));
        let source = node::ListExpr::new_in(vec![elem1, elem2, elem3], test_loc(), &mut builder);

        let head = interner.intern("head");
        let tail = interner.intern("tail");

        let pat_head = node::BindPat::new_in(head, test_loc(), &mut builder);
        let el_head = node::ListElPat::pat(pat_head, test_loc(), &mut builder);

        let el_spread = node::ListElPat::spread(Some(tail.into()), test_loc(), &mut builder);

        let list_pat_slice = builder.alloc_slice([el_head, el_spread]);
        let list_pat = builder.alloc_located((node::ListPat(list_pat_slice), test_loc()));
        let expr = node::QualifiedExpr::new_in(None, head, None, test_loc(), &mut builder);
        let branch = node::CaseBranch::new_in(list_pat, expr, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::NUM);
    }

    #[test]
    fn case_record_pattern_exact() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case {x = 10, y = 20} of {x, y} => x
        let x_field = interner.intern("x");
        let y_field = interner.intern("y");

        let val_x = builder.alloc_located((node::LiteralExpr::Num(10.0), test_loc()));
        let val_y = builder.alloc_located((node::LiteralExpr::Num(20.0), test_loc()));

        let field_x = node::RecordField::new_in(x_field, None, val_x, test_loc(), &mut builder);
        let field_y = node::RecordField::new_in(y_field, None, val_y, test_loc(), &mut builder);
        let source = node::RecordExpr::new_in(vec![field_x, field_y], test_loc(), &mut builder);

        // Pattern: {x, y} (shorthand for {x: x, y: y})
        let pat_field_x = node::RecordFieldPat {
            field: builder.alloc_located((x_field.into(), test_loc())),
            pat: None,
        };
        let pat_field_y = node::RecordFieldPat {
            field: builder.alloc_located((y_field.into(), test_loc())),
            pat: None,
        };

        let record_pat =
            node::RecordPat::new_in([pat_field_x, pat_field_y], false, test_loc(), &mut builder);

        let expr = node::QualifiedExpr::new_in(None, x_field, None, test_loc(), &mut builder);
        let branch = node::CaseBranch::new_in(record_pat, expr, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::NUM);
    }

    #[test]
    fn case_record_pattern_polymorphic() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case {x = 10, y = 20, z = "hello"} of {x, y, ...} => x
        let x_field = interner.intern("x");
        let y_field = interner.intern("y");
        let z_field = interner.intern("z");

        let val_x = builder.alloc_located((node::LiteralExpr::Num(10.0), test_loc()));
        let val_y = builder.alloc_located((node::LiteralExpr::Num(20.0), test_loc()));
        let val_z =
            builder.alloc_located((node::LiteralExpr::Str(interner.intern("hello")), test_loc()));

        let field_x = node::RecordField::new_in(x_field, None, val_x, test_loc(), &mut builder);
        let field_y = node::RecordField::new_in(y_field, None, val_y, test_loc(), &mut builder);
        let field_z = node::RecordField::new_in(z_field, None, val_z, test_loc(), &mut builder);
        let source =
            node::RecordExpr::new_in(vec![field_x, field_y, field_z], test_loc(), &mut builder);

        // Pattern: {x, y, ...} (polymorphic - allows extra fields)
        let pat_field_x = node::RecordFieldPat {
            field: builder.alloc_located((x_field.into(), test_loc())),
            pat: None,
        };
        let pat_field_y = node::RecordFieldPat {
            field: builder.alloc_located((y_field.into(), test_loc())),
            pat: None,
        };

        let record_pat = node::RecordPat::new_in(
            [pat_field_x, pat_field_y],
            true, // polymorphic
            test_loc(),
            &mut builder,
        );

        let expr = node::QualifiedExpr::new_in(None, x_field, None, test_loc(), &mut builder);
        let branch = node::CaseBranch::new_in(record_pat, expr, test_loc(), &mut builder);

        let case_expr = node::CaseExpr::new_in(source, vec![branch], test_loc(), &mut builder);

        let types = run_typer(builder, case_expr, interner).unwrap();

        assert_eq!(types.get_unchecked(case_expr), &MonoType::NUM);
    }

    #[test]
    fn case_branch_type_mismatch() {
        let mut interner = StrInterner::default();
        let mut builder = Tree::new();

        // case 42 of
        //   x => 10,     // returns Num
        //   _ => "hello" // returns Str - should fail!
        let source = builder.alloc_located((node::LiteralExpr::Num(42.0), test_loc()));

        let x = interner.intern("x");
        let pat1 = node::BindPat::new_in(x, test_loc(), &mut builder);
        let expr1 = builder.alloc_located((node::LiteralExpr::Num(10.0), test_loc()));
        let branch1 = node::CaseBranch::new_in(pat1, expr1, test_loc(), &mut builder);

        let pat2 = builder.alloc_located((node::AnyPat, test_loc()));
        let expr2 =
            builder.alloc_located((node::LiteralExpr::Str(interner.intern("hello")), test_loc()));
        let branch2 = node::CaseBranch::new_in(pat2, expr2, test_loc(), &mut builder);

        let case_expr =
            node::CaseExpr::new_in(source, vec![branch1, branch2], test_loc(), &mut builder);

        let (errors, _) = run_typer(builder, case_expr, interner).unwrap_err();

        assert_eq!(
            errors[0],
            TypeError::CannotUnify {
                expected: MonoType::NUM,
                actual: MonoType::STR
            }
        );
    }
}
