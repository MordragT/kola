use std::collections::HashMap;

use kola_span::SourceId;
use kola_tree::{
    source::{ModuleKey, SourceTrees, TreeMap},
    tree::Tree,
};

use crate::symbol::{FileMap, ModuleSym};

#[derive(Debug, Clone)]
pub struct ModuleIndex {
    pub tree_map: TreeMap,
    pub files: FileMap,
    pub module_of: HashMap<(SourceId, ModuleKey), ModuleSym>,
    pub parents: HashMap<(SourceId, ModuleKey), ModuleSym>,
    pub root: ModuleSym,
}

impl ModuleIndex {
    pub fn new(tree_map: TreeMap) -> Self {
        let mut module_of = HashMap::new();

        for (source_id, source) in &tree_map {
            for key in source.trees.keys() {
                module_of.insert((*source_id, *key), ModuleSym::new());
            }
        }

        let files = tree_map
            .iter()
            .map(|(id, source)| (*id, module_of[&(*id, source.root)]))
            .collect::<FileMap>();

        let parents = tree_map
            .iter()
            .flat_map(|(source_id, source)| {
                source.parents.iter().map(|(&child, &parent)| {
                    ((*source_id, child), module_of[&(*source_id, parent)])
                })
            })
            .collect();

        let root = *files
            .first()
            .expect("module index requires at least one source")
            .1;

        Self {
            tree_map,
            files,
            module_of,
            parents,
            root,
        }
    }

    pub fn module(&self, source: SourceId, key: ModuleKey) -> ModuleSym {
        self.module_of[&(source, key)]
    }

    pub fn parent(&self, source: SourceId, key: ModuleKey) -> Option<ModuleSym> {
        self.parents.get(&(source, key)).copied()
    }

    pub fn tree(&self, source: SourceId, key: ModuleKey) -> &Tree {
        &self.tree_map[&source].trees[&key]
    }

    pub fn source(&self, source: SourceId) -> &SourceTrees {
        &self.tree_map[&source]
    }
}
