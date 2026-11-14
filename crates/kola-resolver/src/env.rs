use indexmap::IndexMap;
use kola_span::Loc;
use kola_tree::source::ModuleKey;

use crate::{phase::NodeMap, surface::ModuleMembers, symbol::ModuleSym};

pub type ModuleMap = IndexMap<ModuleSym, ModuleBuilder>;

#[derive(Debug, Clone)]
pub struct ModuleBuilder {
    pub loc: Loc,
    /// Which module tree this module's syntax lives in.
    pub key: ModuleKey,
    pub is_composed: bool,
    pub nodes: NodeMap,
    pub members: ModuleMembers,
}

impl ModuleBuilder {
    pub fn new(loc: Loc, key: ModuleKey) -> Self {
        Self {
            loc,
            key,
            is_composed: false,
            nodes: NodeMap::new(),
            members: ModuleMembers::new(),
        }
    }

    pub fn composed(loc: Loc, key: ModuleKey) -> Self {
        Self {
            loc,
            key,
            is_composed: true,
            nodes: NodeMap::new(),
            members: ModuleMembers::new(),
        }
    }
}
