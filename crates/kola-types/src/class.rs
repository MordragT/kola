use std::fmt;

use indexmap::IndexMap;
use kola_span::Located;
use kola_subst::Substitutable;
use serde::{Deserialize, Serialize};
use thiserror::Error;

use crate::{
    subst::Substitution,
    types::{MonoType, TypeVar},
};

/// Deferred class requirements, including the source operation that introduced each one.
pub type TypeClassEnv = IndexMap<TypeVar, Vec<Located<TypeClass>>>;

/// An internal requirement on a type, such as support for addition or equality.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub enum TypeClass {
    Addable,
    Comparable,
    Equatable,
    Stringable,
}

impl Substitutable<Substitution> for TypeClass {
    fn try_apply(&self, _s: &mut Substitution) -> Option<Self> {
        None
    }
}

impl fmt::Display for TypeClass {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TypeClass::Addable => write!(f, "addable"),
            TypeClass::Comparable => write!(f, "comparable"),
            TypeClass::Equatable => write!(f, "equatable"),
            TypeClass::Stringable => write!(f, "stringable"),
        }
    }
}

#[derive(Debug, Clone, Error, PartialEq, Eq)]
#[error("Cannot Constrain Class: {expected} {actual}")]
pub struct TypeClassError {
    pub expected: TypeClass,
    pub actual: MonoType,
}

/// Check a class requirement or defer it in a [`TypeClassEnv`].
pub trait CheckClass {
    /// Validate the requirement against the type. A variable can retain it for
    /// later checking together with the location that introduced it.
    fn check_class(
        &self,
        requirement: Located<TypeClass>,
        env: &mut TypeClassEnv,
    ) -> Result<(), TypeClassError>;
}
