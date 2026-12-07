use kola_span::Located;
use kola_subst::Substitutable;
use serde::{Deserialize, Serialize};
use std::{
    fmt,
    sync::atomic::{AtomicU32, Ordering},
};

use super::{MonoType, Typed};
use crate::{
    class::{CheckClass, TypeClass, TypeClassEnv, TypeClassError},
    kind::{CheckKind, Kind},
    subst::Substitution,
};

/// A variable identified by its numeric ID and its kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize)]
pub struct TypeVar {
    id: u32,
    kind: Kind,
}

// TODO this is just to make the compiler happy, the actual implementation of try_apply is under here
// This should be removed and handled in some better way, but is required,
// because TypeVar is inside the TypePhase and therefore to implement Substitutable for TypedNodes
// this is also required.
impl Substitutable<Substitution> for TypeVar {
    fn try_apply(&self, _s: &mut Substitution) -> Option<Self> {
        None
    }
}

impl fmt::Display for TypeVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.kind {
            Kind::Type => write!(f, "'t{}", self.id),
            Kind::Row => write!(f, "'r{}", self.id),
            Kind::Label => write!(f, "'l{}", self.id),
        }
    }
}
/// Efficient generalization with levels
/// https://okmij.org/ftp/ML/generalization.html#levels
// static LEVEL: AtomicU32 = AtomicU32::new(0);
static GENERATOR: AtomicU32 = AtomicU32::new(0);

impl TypeVar {
    pub fn new(kind: Kind) -> Self {
        let id = GENERATOR.fetch_add(1, Ordering::Relaxed);
        Self { id, kind }
    }

    pub fn id(&self) -> u32 {
        self.id
    }

    pub fn kind(&self) -> Kind {
        self.kind
    }

    /// Check whether the two variables have the same kind.
    pub fn can_unify(&self, other: &TypeVar) -> bool {
        // Two TypeVars can unify if they have the same kind
        // (or if they are equal of course but then they already have the same kind)
        self.kind == other.kind
    }

    /// Allocate a new variable of this variable's kind.
    pub fn fresh(&self) -> Self {
        // Generate a new TypeVar with the same kind but a new id
        Self {
            id: GENERATOR.fetch_add(1, Ordering::Relaxed),
            kind: self.kind,
        }
    }

    /// Resolve this variable through `s` and cache the resolved replacement if present.
    pub fn try_apply(&self, s: &mut Substitution) -> Option<MonoType> {
        let ty = s.get(self).cloned();
        ty.map(|mut ty| {
            ty.apply_mut(s);
            s.cache(*self, &ty);
            ty
        })
    }
}

impl Default for TypeVar {
    fn default() -> Self {
        Self::new(Kind::Type)
    }
}

impl CheckKind for TypeVar {
    fn kind(&self) -> Kind {
        self.kind
    }
}

impl CheckClass for TypeVar {
    fn check_class(
        &self,
        requirement: Located<TypeClass>,
        env: &mut TypeClassEnv,
    ) -> Result<(), TypeClassError> {
        env.entry(*self)
            .and_modify(|constraint| constraint.push(requirement))
            .or_insert_with(|| vec![requirement]);
        Ok(())
    }
}

impl Typed for TypeVar {}
