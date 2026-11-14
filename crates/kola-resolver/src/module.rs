use indexmap::IndexMap;
use kola_span::{Loc, SourceId};
use kola_tree::{
    node::{ModuleTypeBind, TypeBind, ValueBind},
    source::ModuleKey,
    tree::Tree,
};

use crate::{
    metadata::NodeMap,
    order::{NamespaceOrders, OrderEntry},
    surface::ModuleMembers,
    symbol::{ModuleSym, ModuleTypeSym, TypeSym, ValueSym},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModuleSyntax {
    Source {
        source: SourceId,
        key: ModuleKey,
        parent: Option<ModuleSym>,
    },
    Composed,
}

impl ModuleSyntax {
    pub fn parent(&self) -> Option<ModuleSym> {
        match self {
            ModuleSyntax::Source { parent, .. } => *parent,
            ModuleSyntax::Composed => None,
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct ModuleOrders {
    pub values: Vec<OrderEntry<ValueSym, ValueBind>>,
    pub types: Vec<OrderEntry<TypeSym, TypeBind>>,
    pub module_types: Vec<OrderEntry<ModuleTypeSym, ModuleTypeBind>>,
}

impl ModuleOrders {
    pub fn from_namespace_orders(
        values: &NamespaceOrders<ValueSym, ValueBind>,
        types: &NamespaceOrders<TypeSym, TypeBind>,
        module_types: &NamespaceOrders<ModuleTypeSym, ModuleTypeBind>,
        module: ModuleSym,
    ) -> Self {
        Self {
            values: values.get(module).unwrap_or(&[]).to_vec(),
            types: types.get(module).unwrap_or(&[]).to_vec(),
            module_types: module_types.get(module).unwrap_or(&[]).to_vec(),
        }
    }
}

#[derive(Debug, Clone)]
pub struct ModuleData {
    pub loc: Loc,
    pub syntax: ModuleSyntax,
    pub members: ModuleMembers,
    pub nodes: NodeMap,
    pub orders: ModuleOrders,
}

impl ModuleData {
    pub fn source(loc: Loc, source: SourceId, key: ModuleKey, parent: Option<ModuleSym>) -> Self {
        Self {
            loc,
            syntax: ModuleSyntax::Source {
                source,
                key,
                parent,
            },
            members: ModuleMembers::new(),
            nodes: NodeMap::new(),
            orders: ModuleOrders::default(),
        }
    }

    pub fn composed(loc: Loc) -> Self {
        Self {
            loc,
            syntax: ModuleSyntax::Composed,
            members: ModuleMembers::new(),
            nodes: NodeMap::new(),
            orders: ModuleOrders::default(),
        }
    }

    pub fn is_composed(&self) -> bool {
        matches!(self.syntax, ModuleSyntax::Composed)
    }

    pub fn tree<'a>(&self, tree_map: &'a kola_tree::source::TreeMap) -> Option<&'a Tree> {
        match self.syntax {
            ModuleSyntax::Source { source, key, .. } => Some(&tree_map[&source].trees[&key]),
            ModuleSyntax::Composed => None,
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct ModuleTable {
    modules: IndexMap<ModuleSym, ModuleData>,
}

impl ModuleTable {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn insert(&mut self, sym: ModuleSym, module: ModuleData) {
        self.modules.insert(sym, module);
    }

    #[inline]
    pub fn get(&self, sym: ModuleSym) -> Option<&ModuleData> {
        self.modules.get(&sym)
    }

    #[inline]
    pub fn get_mut(&mut self, sym: ModuleSym) -> Option<&mut ModuleData> {
        self.modules.get_mut(&sym)
    }

    #[inline]
    pub fn iter(&self) -> impl Iterator<Item = (ModuleSym, &ModuleData)> {
        self.modules.iter().map(|(&sym, module)| (sym, module))
    }

    #[inline]
    pub fn iter_mut(&mut self) -> impl Iterator<Item = (ModuleSym, &mut ModuleData)> {
        self.modules.iter_mut().map(|(&sym, module)| (sym, module))
    }
}

impl std::ops::Index<ModuleSym> for ModuleTable {
    type Output = ModuleData;

    fn index(&self, sym: ModuleSym) -> &Self::Output {
        &self.modules[&sym]
    }
}

impl std::ops::IndexMut<ModuleSym> for ModuleTable {
    fn index_mut(&mut self, sym: ModuleSym) -> &mut Self::Output {
        self.modules.get_mut(&sym).expect("module not found")
    }
}
