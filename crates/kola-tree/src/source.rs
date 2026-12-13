use std::fmt;

use indexmap::IndexMap;
use kola_relations::Id;
use kola_span::{Loc, SourceId};

use crate::{node::Bind, tree::Tree};

/// Identifies a module's syntax tree within one source file.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, serde::Serialize, serde::Deserialize,
)]
pub struct ModuleKey(u32);

impl ModuleKey {
    #[inline]
    pub const fn new(id: u32) -> Self {
        Self(id)
    }

    #[inline]
    pub const fn as_usize(self) -> usize {
        self.0 as usize
    }

    #[inline]
    pub const fn id(self) -> u32 {
        self.0
    }
}

impl fmt::Display for ModuleKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "module{}", self.0)
    }
}

impl From<u32> for ModuleKey {
    #[inline]
    fn from(id: u32) -> Self {
        Self::new(id)
    }
}

/// Identity of one syntax tree within the loaded files.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TreeId {
    pub file: SourceId,
    pub module: ModuleKey,
}

impl TreeId {
    /// Qualify a file-local module key with the file that owns it.
    pub fn new(file: SourceId, module: ModuleKey) -> Self {
        Self { file, module }
    }

    /// Address a node belonging to this tree.
    pub fn site<T>(self, node: T) -> TreeSite<T> {
        TreeSite { tree: self, node }
    }
}

/// A tree-local identifier together with the file and module tree that own it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TreeSite<T> {
    pub tree: TreeId,
    pub node: T,
}

/// The address of a typed syntax node.
pub type SourceSite<T> = TreeSite<Id<T>>;

/// The address of a declaration in any binding namespace.
pub type DeclarationSite = TreeSite<Bind>;

impl<T> SourceSite<T>
where
    Id<T>: Into<Bind>,
{
    /// Preserve the source address when referring to a typed declaration across namespaces.
    pub fn declaration(self) -> DeclarationSite {
        self.tree.site(self.node.into())
    }
}

/// The set of module ASTs belonging to one source file.
///
/// A source file has one root module and may contain any number of inline
/// modules. Each module is a self-contained `Tree`, so AST IDs never cross a
/// module boundary. Only `ModuleKey` crosses.
#[derive(Debug, Clone)]
pub struct SourceTrees {
    pub root: ModuleKey,
    pub trees: IndexMap<ModuleKey, Tree<Loc>>,
    pub parents: IndexMap<ModuleKey, ModuleKey>,
}

impl SourceTrees {
    #[inline]
    pub fn new(root: ModuleKey) -> Self {
        Self {
            root,
            trees: IndexMap::new(),
            parents: IndexMap::new(),
        }
    }

    #[inline]
    pub fn from_root(root: ModuleKey, tree: Tree<Loc>) -> Self {
        let mut trees = IndexMap::new();
        trees.insert(root, tree);
        Self {
            root,
            trees,
            parents: IndexMap::new(),
        }
    }

    #[inline]
    pub fn insert(&mut self, key: ModuleKey, tree: Tree<Loc>) -> Option<Tree<Loc>> {
        self.trees.insert(key, tree)
    }

    #[inline]
    pub fn set_parent(&mut self, child: ModuleKey, parent: ModuleKey) {
        self.parents.insert(child, parent);
    }

    #[inline]
    pub fn parent(&self, child: ModuleKey) -> Option<ModuleKey> {
        self.parents.get(&child).copied()
    }

    #[inline]
    pub fn get(&self, key: ModuleKey) -> Option<&Tree<Loc>> {
        self.trees.get(&key)
    }

    #[inline]
    pub fn get_mut(&mut self, key: ModuleKey) -> Option<&mut Tree<Loc>> {
        self.trees.get_mut(&key)
    }

    #[inline]
    pub fn root_tree(&self) -> &Tree<Loc> {
        self.get(self.root).expect("root module tree is missing")
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.trees.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.trees.is_empty()
    }

    #[inline]
    pub fn iter(&self) -> impl Iterator<Item = (ModuleKey, &Tree<Loc>)> + '_ {
        self.trees.iter().map(|(&key, tree)| (key, tree))
    }
}

/// All parsed source files.
pub type TreeMap = IndexMap<SourceId, SourceTrees>;
