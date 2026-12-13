//! File-grained bound syntax and the contract for obtaining it.

use std::{collections::BTreeMap, sync::Arc};

use kola_interner::StrInterner;
use kola_span::{Report, SourceId};
use kola_tree::{
    node::{ModuleBind, ModuleExpr, ModuleImport, ModuleName, ModulePath, ValueName},
    prelude::*,
};

use crate::{
    BoundModuleExpr, DeclarationReferences, DeclarationSite, ModuleBindings, ModuleHead,
    PathSegment, SourceSite, TreeId,
};

/// One file's immutable syntax and lexical bindings.
#[derive(Debug)]
pub struct BoundFile {
    id: SourceId,
    source: SourceTrees,
    modules: BTreeMap<ModuleKey, ModuleBindings>,
    super_name: Option<ModuleName>,
    main_name: Option<ValueName>,
}

impl BoundFile {
    /// Store the syntax and bindings for every module in a file.
    pub fn new(
        id: SourceId,
        source: SourceTrees,
        modules: BTreeMap<ModuleKey, ModuleBindings>,
        names: &StrInterner,
    ) -> Self {
        Self {
            id,
            source,
            modules,
            super_name: names.lookup("super").map(ModuleName::new),
            main_name: names.lookup("main").map(ValueName::new),
        }
    }

    /// The source ID used to qualify this file's syntax.
    pub fn id(&self) -> SourceId {
        self.id
    }

    /// The file's syntax, including its root and inline modules.
    pub fn source(&self) -> &SourceTrees {
        &self.source
    }

    /// The bindings for a module within this file.
    pub fn module(&self, module: ModuleKey) -> Option<&ModuleBindings> {
        self.modules.get(&module)
    }

    /// Iterate over the file's bindings with their qualified tree addresses.
    pub fn modules(&self) -> impl Iterator<Item = (TreeId, &ModuleBindings)> + '_ {
        self.modules
            .iter()
            .map(|(&key, bindings)| (TreeId::new(self.id, key), bindings))
    }
}

/// Supplies bound syntax from an existing store or prepares it on demand.
pub trait BoundFileProvider {
    /// Return a bound file, or report why an existing source could not be prepared.
    /// An absent file returns `None` without adding messages to the report.
    fn bound_file(&mut self, file: SourceId, report: &mut Report) -> Option<Arc<BoundFile>>;
}

/// Immutable source trees and lexical facts published after successful binding.
#[derive(Debug, Default)]
pub struct BoundProgram {
    super_name: Option<ModuleName>,
    main_name: Option<ValueName>,
    files: BTreeMap<SourceId, Arc<BoundFile>>,
    import_parents: BTreeMap<SourceId, SourceId>,
}

impl BoundProgram {
    /// Index a shared file and record the parent of each of its imports.
    pub fn insert(&mut self, file: Arc<BoundFile>) -> TreeId {
        assert!(!self.files.contains_key(&file.id), "file already bound");
        for (_, tree) in file.source.iter() {
            for (_, import) in <Tree as TotalRelation<ModuleImport, ModuleImport>>::rows(tree) {
                self.import_parents.entry(import.0).or_insert(file.id);
            }
        }
        self.super_name = self.super_name.or(file.super_name);
        self.main_name = self.main_name.or(file.main_name);
        let root = TreeId::new(file.id, file.source.root);
        self.files.insert(file.id, file);
        root
    }

    /// The entry-point name, if it occurs in the source interner.
    pub fn main_name(&self) -> Option<ValueName> {
        self.main_name
    }

    /// The literal tree of a loaded file's top-level binds. `None` if the file was
    /// not loaded.
    pub fn root(&self, file: SourceId) -> Option<TreeId> {
        self.file(file)
            .map(|bound| TreeId::new(file, bound.source.root))
    }

    /// The enclosing literal, or the importing file's root for an imported file.
    pub fn parent(&self, tree: TreeId) -> Option<TreeId> {
        let source = self.files[&tree.file].source();
        if tree.module == source.root {
            self.import_parents
                .get(&tree.file)
                .and_then(|&file| self.root(file))
        } else {
            source
                .parent(tree.module)
                .map(|module| TreeId::new(tree.file, module))
        }
    }

    /// Look up the shared artifact for a loaded file.
    pub fn file(&self, file: SourceId) -> Option<&Arc<BoundFile>> {
        self.files.get(&file)
    }

    /// Iterate over the loaded source keys.
    pub fn file_ids(&self) -> impl Iterator<Item = SourceId> + '_ {
        self.files.keys().copied()
    }

    /// Read the syntax tree for an address issued by this program.
    pub fn tree(&self, id: TreeId) -> &Tree {
        &self.files[&id.file].source.trees[&id.module]
    }

    /// Read a typed node in its owning tree.
    pub fn node<T: 'static>(&self, site: SourceSite<T>) -> &T
    where
        Tree: TotalRelation<T, T>,
    {
        self.tree(site.tree).get(site.node)
    }

    /// Number of written segments, including the lexically bound head.
    pub fn path_len(&self, path: SourceSite<ModulePath>) -> usize {
        self.node(path).0.len()
    }

    /// Where traversal of a path starts. The remaining segments come from
    /// [`BoundProgram::path_suffix`].
    pub fn path_head(&self, path: SourceSite<ModulePath>) -> ModuleHead {
        *self
            .module(path.tree)
            .expect("a path site names a bound tree")
            .module_path(path.node)
            .expect("every written path has a recorded head")
    }

    /// The segments after the head, in order. Each is classified in the tree where
    /// it was written. The index of a segment in the written path is its position
    /// here plus one.
    pub fn path_suffix(
        &self,
        path: SourceSite<ModulePath>,
    ) -> impl Iterator<Item = PathSegment> + '_ {
        (1..self.path_len(path)).map(move |index| self.path_segment(path, index))
    }

    /// Recognize a lexical-parent step anywhere in a bound path, including its suffix.
    fn is_super(&self, name: ModuleName) -> bool {
        self.super_name == Some(name)
    }

    /// Classify one path segment in its written tree.
    /// The same path and index identify its name token for diagnostics.
    pub fn path_segment(&self, path: SourceSite<ModulePath>, index: usize) -> PathSegment {
        let tree = self.tree(path.tree);
        let name = tree.get(path.node).get(index, tree);
        if self.is_super(name) {
            PathSegment::Parent
        } else {
            PathSegment::Member(name)
        }
    }

    /// Iterate over the bindings of every file and inline literal with their owning keys.
    pub fn modules(&self) -> impl Iterator<Item = (TreeId, &ModuleBindings)> {
        self.files.values().flat_map(|file| file.modules())
    }

    /// Inspect the declarations and bindings belonging to a single source tree.
    pub fn module(&self, tree: TreeId) -> Option<&ModuleBindings> {
        self.file(tree.file)?.module(tree.module)
    }

    /// Classify a module expression and address its parts.
    pub fn module_expr(&self, site: SourceSite<ModuleExpr>) -> BoundModuleExpr {
        let tree = self.tree(site.tree);
        match *tree.get(site.node) {
            ModuleExpr::Body(id) => {
                BoundModuleExpr::Literal(TreeId::new(site.tree.file, tree.get(id).0))
            }
            ModuleExpr::Import(id) => BoundModuleExpr::Import(tree.get(id).0),
            ModuleExpr::Path(id) => BoundModuleExpr::Path(site.tree.site(id)),
            ModuleExpr::Merge(id) => {
                let merge = *tree.get(id);
                BoundModuleExpr::Merge {
                    site: site.tree.site(id),
                    op: merge.op,
                    lhs: site.tree.site(merge.lhs),
                    rhs: site.tree.site(merge.rhs),
                }
            }
            ModuleExpr::Error(_) => BoundModuleExpr::Error,
        }
    }

    /// The expression written as a module declaration's value.
    pub fn module_value(&self, decl: SourceSite<ModuleBind>) -> SourceSite<ModuleExpr> {
        decl.tree.site(self.node(decl).value)
    }

    /// The occurrences listed for a declaration. `None` if the declaration has no
    /// recorded entry, which the linker reports as an unknown declaration.
    pub fn declaration_references(&self, site: DeclarationSite) -> Option<&DeclarationReferences> {
        self.module(site.tree)?.declaration_references(site.node)
    }
}

impl BoundFileProvider for BoundProgram {
    fn bound_file(&mut self, file: SourceId, _report: &mut Report) -> Option<Arc<BoundFile>> {
        self.file(file).cloned()
    }
}
