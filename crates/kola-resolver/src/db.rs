use kola_span::{Loc, SourceManager};
use kola_tree::{node, source::TreeMap, tree::Tree};

use crate::{
    metadata::NodeMap,
    module::{ModuleData, ModuleTable},
    order::OrderEntry,
    surface::ModuleMembers,
    symbol::{FileMap, ModuleGraph, ModuleSym, TypeSym, ValueSym},
};

#[derive(Default)]
pub struct Db {
    pub root: ModuleSym,
    pub source_manager: SourceManager,
    pub tree_map: TreeMap,
    pub files: FileMap,
    pub modules: ModuleTable,
    pub module_graph: ModuleGraph,
    pub module_order: Vec<ModuleSym>,
    pub entry_points: Vec<ValueSym>,
}

#[derive(Clone, Copy)]
pub struct Module<'db> {
    db: &'db Db,
    sym: ModuleSym,
}

impl Db {
    pub fn module(&self, sym: ModuleSym) -> Module<'_> {
        Module { db: self, sym }
    }

    pub fn all_modules(&self) -> impl DoubleEndedIterator<Item = Module<'_>> + '_ {
        self.module_order.iter().map(|&sym| self.module(sym))
    }

    pub fn sources(&self) -> &SourceManager {
        &self.source_manager
    }
}

impl<'db> Module<'db> {
    #[inline]
    pub fn sym(self) -> ModuleSym {
        self.sym
    }

    #[inline]
    fn data(self) -> &'db ModuleData {
        self.db
            .modules
            .get(self.sym)
            .expect("module symbol not found")
    }

    #[inline]
    pub fn loc(self) -> Loc {
        self.data().loc
    }

    #[inline]
    pub fn members(self) -> &'db ModuleMembers {
        &self.data().members
    }

    #[inline]
    pub fn nodes(self) -> &'db NodeMap {
        &self.data().nodes
    }

    #[inline]
    pub fn value_order(self) -> &'db [OrderEntry<ValueSym, node::ValueBind>] {
        &self.data().orders.values
    }

    #[inline]
    pub fn type_order(self) -> &'db [OrderEntry<TypeSym, node::TypeBind>] {
        &self.data().orders.types
    }

    #[inline]
    pub fn is_composed(self) -> bool {
        self.data().is_composed()
    }

    pub fn tree(self) -> Option<&'db Tree> {
        self.data().tree(&self.db.tree_map)
    }
}
