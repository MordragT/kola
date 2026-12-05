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

#[derive(Debug, Display, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum MergeKind {
    Left,
    Right,
    Deep,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Constraint {
    Inst {
        from: TypeVar, // the variable from the scheme
        to: TypeVar,   // the fresh variable created
    },
    Class {
        expected: TypeClass,
        actual: MonoType,
        span: Loc,
    },
    Equal {
        expected: MonoType,
        actual: MonoType,
        span: Loc,
    },
    Merge {
        result: TypeVar,
        lhs: MonoType,
        rhs: MonoType,
        kind: MergeKind,
        span: Loc,
    },
}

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

    /// Solves type and kind constraints in the order they were generated during inference.
    ///
    /// This mixed approach is preferred over separating unification and kind checking because:
    /// 1. **Preserves logical flow**: Constraints are solved in the same order as type inference,
    ///    maintaining the semantic relationship between type construction and validation
    /// 2. **Fail-fast**: Kind violations are caught immediately when the relevant substitution
    ///    becomes available, rather than deferring all kind checks to the end
    /// 3. **Better error locality**: Errors are reported at the point where the constraint
    ///    was actually generated, making debugging easier
    /// 4. **Theoretical soundness**: Matches constraint satisfaction solving where constraints
    ///    interact and should be resolved incrementally rather than in isolated phases
    ///
    /// For row polymorphism, this ensures that row variable bindings are validated against
    /// their Kind::Record constraints as soon as the unification occurs.
    ///
    /// **Important**: The unification algorithm applies current substitutions before binding
    /// new variables, ensuring that already-bound variables are properly resolved and
    /// preventing conflicting bindings to the same variable.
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
