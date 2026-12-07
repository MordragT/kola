use kola_span::Located;
use std::fmt;

use kola_subst::Substitutable;
use serde::{Deserialize, Serialize};

use crate::{
    class::{CheckClass, TypeClass, TypeClassEnv, TypeClassError},
    kind::{CheckKind, Kind},
    subst::Substitution,
};

use super::{Row, Typed};

/// A variant type carrying the row of its tags and payload types.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct VariantType(pub Row);

impl fmt::Display for VariantType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Variant {}", self.0)
    }
}

impl CheckKind for VariantType {
    fn kind(&self) -> Kind {
        Kind::Type
    }
}

impl CheckClass for VariantType {
    fn check_class(
        &self,
        (with, _): Located<TypeClass>,
        _env: &mut TypeClassEnv,
    ) -> Result<(), TypeClassError> {
        match with {
            TypeClass::Equatable => Ok(()),
            _ => Err(TypeClassError {
                expected: with,
                actual: self.clone().into(),
            }),
        }
    }
}

impl Typed for VariantType {}

impl Substitutable<Substitution> for VariantType {
    fn try_apply(&self, s: &mut Substitution) -> Option<Self> {
        self.0.try_apply(s).map(Self)
    }
}
