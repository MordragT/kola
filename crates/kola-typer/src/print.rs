use std::fmt::Display;

use kola_print::prelude::*;
use kola_tree::{
    node::AnyId,
    prelude::{Id, PartialRelation},
    print::Decorator,
};
use kola_types::types::{CompType, LabelOrVar, LabeledType, MonoType, PolyType, Row, TypeVar};
use owo_colors::OwoColorize;

use crate::nodes::TypedNodes;

/// Adds inferred type annotations to a printed syntax tree.
#[derive(Debug, Clone)]
pub struct TypeDecorator<'a>(pub &'a TypedNodes);

impl TypeDecorator<'_> {
    /// Format a node's annotation when inference recorded one.
    fn annotation<'a, T: 'static, V: Display + 'static>(
        &self,
        id: Id<T>,
        arena: &'a Bump,
    ) -> Option<Notation<'a>>
    where
        TypedNodes: PartialRelation<T, V>,
    {
        self.0
            .get_opt::<T, V>(id)
            .map(|ty| ty.green().display_in(arena))
    }
}

impl<'a> Decorator<'a> for TypeDecorator<'a> {
    fn decorate(&self, notation: Notation<'a>, with: AnyId, arena: &'a Bump) -> Notation<'a> {
        let ty = match with {
            // Patterns
            AnyId::AnyPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::LiteralPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::BindPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::ListElPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::ListPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordFieldPat(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::RecordPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::VariantTagPat(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::VariantPat(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::Pat(id) => self.annotation::<_, MonoType>(id, arena),

            // Expressions
            AnyId::LiteralExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::ListExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordField(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::RecordExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordExtendExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordRestrictExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordUpdateOp(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordUpdateExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::RecordMergeExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::QualifiedExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::UnaryOp(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::UnaryExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::BinaryOp(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::BinaryExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::LetExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::CaseBranch(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::CaseExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::IfExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::LambdaExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::CallExpr(id) => self.annotation::<_, CompType>(id, arena),
            AnyId::HandlerClause(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::HandleExpr(id) => self.annotation::<_, CompType>(id, arena),
            AnyId::DoExpr(id) => self.annotation::<_, CompType>(id, arena),
            AnyId::TagExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::TypeWitnessExpr(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::Expr(id) => self.annotation::<_, MonoType>(id, arena),

            // Effects
            AnyId::EffectOpType(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::EffectType(id) => self.annotation::<_, Row>(id, arena),

            // Types
            AnyId::QualifiedType(id) => self.annotation::<_, PolyType>(id, arena),
            AnyId::LabelOrVar(id) => self.annotation::<_, LabelOrVar>(id, arena),
            AnyId::RecordFieldType(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::RecordType(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::TagType(id) => self.annotation::<_, LabeledType>(id, arena),
            AnyId::VariantType(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::FuncType(id) => self.annotation::<_, MonoType>(id, arena),
            AnyId::TypeApplication(id) => self.annotation::<_, PolyType>(id, arena),
            AnyId::CompType(id) => self.annotation::<_, CompType>(id, arena),
            AnyId::TypeExpr(id) => self.annotation::<_, PolyType>(id, arena),
            AnyId::TypeVarBind(id) => self.annotation::<_, TypeVar>(id, arena),
            AnyId::TypeScheme(id) => self.annotation::<_, PolyType>(id, arena),

            // Binds
            AnyId::ValueBind(id) => self.annotation::<_, PolyType>(id, arena),
            AnyId::TypeBind(id) => self.annotation::<_, PolyType>(id, arena),

            _ => None,
        };
        let Some(ty) = ty else {
            return notation;
        };

        let single = [notation.clone(), arena.notate(" : "), ty.clone()]
            .concat_in(arena)
            .flatten(arena);

        let multi = [notation, arena.newline(), arena.notate(": "), ty]
            .concat_in(arena)
            .indent(arena);

        single.or(multi, arena)
    }
}
