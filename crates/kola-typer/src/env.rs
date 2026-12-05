//! Lexical scopes used during inference.

use kola_collections::scope::LinearScope;
use kola_interner::StrKey;
use kola_types::types::MonoType;

/// The monomorphic types introduced by local binders.
pub type LocalTypeEnv = LinearScope<StrKey, MonoType>;
