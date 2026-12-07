use kola_span::Located;
use kola_subst::{Substitutable, merge};
use serde::{Deserialize, Serialize};
use std::fmt;

use super::{CompType, MonoType, Typed};
use crate::{
    class::{CheckClass, TypeClass, TypeClassEnv, TypeClassError},
    kind::{CheckKind, Kind},
    subst::Substitution,
};

/// A function's argument type and the computation type of its body.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct FuncType {
    pub input: MonoType,
    pub output: CompType,
}

impl FuncType {
    pub fn new(input: MonoType, output: CompType) -> Self {
        Self { input, output }
    }
}

impl fmt::Display for FuncType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} -> {}", self.input, self.output)
    }
}

impl CheckKind for FuncType {
    fn kind(&self) -> Kind {
        Kind::Type
    }
}

impl CheckClass for FuncType {
    fn check_class(
        &self,
        (with, _): Located<TypeClass>,
        _env: &mut TypeClassEnv,
    ) -> Result<(), TypeClassError> {
        Err(TypeClassError {
            expected: with,
            actual: self.clone().into(),
        })
    }
}

impl Typed for FuncType {}

impl Substitutable<Substitution> for FuncType {
    fn try_apply(&self, s: &mut Substitution) -> Option<Self> {
        let input = self.input.try_apply(s);
        let output = self.output.try_apply(s);

        merge(input, || self.input.clone(), output, || self.output.clone())
            .map(|(input, output)| FuncType { input, output })
    }
}
