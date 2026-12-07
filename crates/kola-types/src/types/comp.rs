use std::fmt::{self};

use kola_subst::{Substitutable, merge};
use serde::{Deserialize, Serialize};

use super::{MonoType, Row};
use crate::subst::Substitution;

/// The returned value type and the algebraic effects a computation may perform.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct CompType {
    /// Type of the value returned by the computation.
    pub ty: MonoType,
    /// Row of operations the computation may perform. An empty row is pure.
    pub effect: Row,
}

impl CompType {
    /// Construct a computation type with an empty effect row.
    pub fn pure(ty: MonoType) -> Self {
        Self {
            ty,
            effect: Row::Empty,
        }
    }

    pub fn new(ty: MonoType, effect: Row) -> Self {
        Self { ty, effect }
    }
}

impl fmt::Display for CompType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { ty, effect } = self;

        ty.fmt(f)?;

        if *effect != Row::Empty {
            write!(f, " ~ {effect}")?;
        }

        Ok(())
    }
}

impl Substitutable<Substitution> for CompType {
    fn try_apply(&self, s: &mut Substitution) -> Option<Self> {
        let ty = self.ty.try_apply(s);
        let effect = self.effect.try_apply(s);

        merge(ty, || self.ty.clone(), effect, || self.effect.clone())
            .map(|(ty, effect)| CompType { ty, effect })
    }
}

impl From<MonoType> for CompType {
    fn from(ty: MonoType) -> Self {
        Self::pure(ty)
    }
}
