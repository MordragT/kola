use derive_more::Display;
use kola_collections::Errors;
use kola_span::{Loc, Located};
use kola_subst::Substitutable;
use kola_types::{
    class::{CheckClass, TypeClass, TypeClassEnv},
    subst::{BoundVars, Substitution},
    types::{MonoType, TypeVar},
};
use log::trace;

use crate::{
    error::{TypeError, TypeErrors},
    unify::Unifiable,
};

/// Selects which type-level record merge to apply to the operands.
#[derive(Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MergeKind {
    Left,
    Right,
    Deep,
}

/// A requirement emitted during inference, with a source location when applicable.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Constraint {
    /// Carry class requirements from a scheme variable to its fresh instance.
    Inst {
        from: TypeVar, // the variable from the scheme
        to: TypeVar,   // the fresh variable created
    },
    /// Require a type to support a type class.
    Class {
        expected: TypeClass,
        actual: MonoType,
        span: Loc,
    },
    /// Require two types to agree under unification.
    Equal {
        expected: MonoType,
        actual: MonoType,
        span: Loc,
    },
    /// Determine the result type of a record merge.
    Merge {
        result: TypeVar,
        lhs: MonoType,
        rhs: MonoType,
        kind: MergeKind,
        span: Loc,
    },
}

/// Constraints accumulated in the order they were generated.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Constraints(Vec<Constraint>);

impl Constraints {
    pub fn new() -> Self {
        Self(Vec::new())
    }

    pub fn constrain_inst(&mut self, from: TypeVar, to: TypeVar) {
        let c = Constraint::Inst { from, to };
        self.0.push(c);
    }

    pub fn check_class(&mut self, expected: TypeClass, actual: MonoType, span: Loc) {
        let c = Constraint::Class {
            expected,
            actual,
            span,
        };
        self.0.push(c);
    }

    pub fn constrain_equal(&mut self, expected: MonoType, actual: MonoType, span: Loc) {
        let c = Constraint::Equal {
            expected,
            actual,
            span,
        };
        self.0.push(c);
    }

    pub fn constrain_merge(
        &mut self,
        result: TypeVar,
        lhs: MonoType,
        rhs: MonoType,
        kind: MergeKind,
        span: Loc,
    ) {
        let c = Constraint::Merge {
            result,
            lhs,
            rhs,
            kind,
            span,
        };
        self.0.push(c);
    }

    /// Solve constraints in the order they were generated during inference.
    /// Each constraint sees the substitutions learned from earlier constraints.
    /// A failure carries the source location of the constraint that introduced
    /// the requirement, such as the operator that required an addable type.
    ///
    /// Unification applies current substitutions before attempting a new binding.
    /// This resolves variables already bound and avoids assigning them conflicting
    /// types. Kind mismatches can be caught at the equality that exposes them.
    /// For example, a row variable must resolve to a type of kind `Row`.
    ///
    /// After processing the constraints, revisit deferred class requirements
    /// for variables that now have substitutions. Check a concrete result
    /// immediately, or carry the requirement forward to another variable. Keep
    /// the original source location in either case so a later failure can still
    /// point to the operation that required the class.
    pub fn solve(
        self,
        s: &mut Substitution,
        class_env: &mut TypeClassEnv,
    ) -> Result<(), Located<TypeErrors>> {
        for c in self.0 {
            match c {
                Constraint::Inst { from, to } => {
                    // Apply current substitutions to the variables
                    let from = from.apply(s);
                    let to = to.apply(s);

                    trace!("INSTANTIATE: {} => {}", from, to);

                    // Fresh variables must not have a class
                    // If they have it is a compiler bug and therefore we panic
                    assert!(!class_env.contains_key(&to));

                    if let Some(from_classes) = class_env.get(&from).cloned() {
                        class_env.insert(to, from_classes);
                    }
                }
                Constraint::Class {
                    expected,
                    actual,
                    span,
                } => {
                    let actual = actual.apply_cow(s);

                    trace!("CLASS: {} :: {}", actual, expected);

                    actual
                        .check_class((expected, span), class_env)
                        .map_err(|e| (Errors::unit(e.into()), span))?;
                }
                Constraint::Equal {
                    expected,
                    actual,
                    span,
                } => {
                    let lhs = expected.apply_cow(s);
                    let rhs = actual.apply_cow(s);

                    trace!("EQUALITY: {} ≈ {}", lhs, rhs);

                    // TODO remove this when unification is iterative
                    stacker::maybe_grow(32 * 1024, 1024 * 1024, || {
                        lhs.try_unify(&rhs, s).map_err(|errors| (errors, span))
                    })?;
                }
                Constraint::Merge {
                    result,
                    lhs,
                    rhs,
                    kind: MergeKind::Left,
                    span,
                } => {
                    let lhs = lhs.apply_cow(s);
                    let rhs = rhs.apply_cow(s);

                    trace!("MERGE LEFT: {} ⊑ {}", lhs, rhs);

                    let (MonoType::Record(lhs), MonoType::Record(rhs)) =
                        (lhs.as_ref(), rhs.as_ref())
                    else {
                        let mut errs = Errors::new();

                        if !lhs.is_record() {
                            errs.push(TypeError::ExpectedRecord(lhs.into_owned()));
                        }

                        if !rhs.is_record() {
                            errs.push(TypeError::ExpectedRecord(rhs.into_owned()));
                        }
                        return Err((errs, span));
                    };

                    let result_t = lhs
                        .merge_left(&rhs)
                        .map_err(|e| (Errors::unit(e.into()), span))?;

                    s.insert(result, MonoType::Record(Box::new(result_t)));
                }
                Constraint::Merge {
                    result,
                    lhs,
                    rhs,
                    kind: MergeKind::Right,
                    span,
                } => {
                    let lhs = lhs.apply_cow(s);
                    let rhs = rhs.apply_cow(s);

                    trace!("MERGE RIGHT: {} ⊒ {}", lhs, rhs);

                    let (MonoType::Record(lhs), MonoType::Record(rhs)) =
                        (lhs.as_ref(), rhs.as_ref())
                    else {
                        let mut errs = Errors::new();

                        if !lhs.is_record() {
                            errs.push(TypeError::ExpectedRecord(lhs.into_owned()));
                        }

                        if !rhs.is_record() {
                            errs.push(TypeError::ExpectedRecord(rhs.into_owned()));
                        }
                        return Err((errs, span));
                    };

                    let result_t = lhs
                        .merge_right(&rhs)
                        .map_err(|e| (Errors::unit(e.into()), span))?;

                    s.insert(result, MonoType::Record(Box::new(result_t)));
                }
                Constraint::Merge {
                    result,
                    lhs,
                    rhs,
                    kind: MergeKind::Deep,
                    span,
                } => {
                    let lhs = lhs.apply_cow(s);
                    let rhs = rhs.apply_cow(s);

                    trace!("MERGE DEEP: {} ⊑ {}", lhs, rhs); // better symbol ?

                    let (MonoType::Record(lhs), MonoType::Record(rhs)) =
                        (lhs.as_ref(), rhs.as_ref())
                    else {
                        let mut errs = Errors::new();

                        if !lhs.is_record() {
                            errs.push(TypeError::ExpectedRecord(lhs.into_owned()));
                        }

                        if !rhs.is_record() {
                            errs.push(TypeError::ExpectedRecord(rhs.into_owned()));
                        }
                        return Err((errs, span));
                    };

                    let result_t = lhs
                        .merge_deep(&rhs)
                        .map_err(|e| (Errors::unit(e.into()), span))?;

                    s.insert(result, MonoType::Record(Box::new(result_t)));
                }
            }
        }

        // A substitution may move a requirement to another variable or give it
        // a concrete type. In either case keep the span that introduced it.
        for variable in s.bound_vars() {
            let Some(requirements) = class_env.swap_remove(&variable) else {
                continue;
            };
            let actual = MonoType::Var(variable).apply(s);
            for requirement in requirements {
                actual
                    .check_class(requirement, class_env)
                    .map_err(|error| (Errors::unit(error.into()), requirement.1))?;
            }
        }

        Ok(())
    }
}
