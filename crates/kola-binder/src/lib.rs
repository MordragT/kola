//! Bind names in parsed Kola modules.
//!
//! [`Binder::bind`] takes the parsed trees and the interner that named their nodes.
//! The resulting [`BoundProgram`] owns the trees, declaration headers, and bindings
//! for individual occurrences. [`SourceSite`] pairs a node ID with its owning tree.
//!
//! Local and private references retain their lexical addresses. Public members
//! remain relative to the receiver in which the linker opens the declaration.
//! [`References`] exposes the typed relations for one tree at a time.

mod bindings;
#[cfg(feature = "fixture")]
pub mod fixture;
pub mod print;
mod visitor;

pub use bindings::*;
use kola_interner::StrInterner;
use kola_span::{Loc, Report, SourceId};
use kola_tree::{
    node::{ModuleBind, ModuleExpr, ModuleName, ModulePath, ValueName},
    prelude::*,
};
use std::collections::BTreeMap;
use visitor::ModuleBinder;

/// Collects lexical bindings for the supplied parsed files.
pub struct Binder<'a> {
    trees: TreeMap,
    names: &'a StrInterner,
}

impl<'a> Binder<'a> {
    /// Take ownership of the trees and borrow the interner used to parse them.
    pub fn new(trees: TreeMap, names: &'a StrInterner) -> Self {
        Self { trees, names }
    }

    /// Bind a visitable subtree in an empty module scope while preserving its node IDs.
    /// Lexical introductions inside the subtree and builtins are available.
    pub fn bind_node<T>(
        tree: &Tree,
        root: Id<T>,
        tree_id: TreeId,
        names: &StrInterner,
    ) -> Result<ModuleBindings, Report>
    where
        Id<T>: Visitable<Loc>,
    {
        let source = SourceTrees::new(tree_id.module);
        let mut headers = BTreeMap::from([(tree_id.module, Declarations::default())]);
        let mut report = Report::new();
        let references =
            ModuleBinder::new(tree_id, &source, &headers, names, &mut report).bind(root, tree);
        if report.is_empty() {
            Ok(ModuleBindings {
                declarations: headers
                    .remove(&tree_id.module)
                    .expect("standalone scope has headers"),
                references,
            })
        } else {
            Err(report)
        }
    }

    /// Collect all headers first so paths can refer to later declarations,
    /// including independently named modules in an enclosing literal.
    pub fn bind(self) -> Result<BoundProgram, Report> {
        let mut report = Report::new();
        let mut modules = BTreeMap::new();

        for (&file, source) in &self.trees {
            let headers = source
                .iter()
                .map(|(key, tree)| (key, Declarations::collect(tree, self.names, &mut report)))
                .collect::<BTreeMap<_, _>>();

            // Every visitor sees the completed headers, including those of enclosing literals.
            let mut occurrences = BTreeMap::new();
            for (key, tree) in source.iter() {
                let visitor = ModuleBinder::new(
                    TreeId::new(file, key),
                    source,
                    &headers,
                    self.names,
                    &mut report,
                );
                occurrences.insert(key, visitor.bind(tree.root_id(), tree));
            }

            for (key, declarations) in headers {
                modules.insert(
                    TreeId::new(file, key),
                    ModuleBindings {
                        declarations,
                        references: occurrences.remove(&key).expect("visited each module"),
                    },
                );
            }
        }

        if report.is_empty() {
            Ok(BoundProgram {
                super_name: self.names.lookup("super").map(ModuleName::new),
                main_name: self.names.lookup("main").map(ValueName::new),
                trees: self.trees,
                modules,
            })
        } else {
            Err(report)
        }
    }
}

/// Immutable source trees and lexical facts published after successful binding.
#[derive(Debug)]
pub struct BoundProgram {
    super_name: Option<ModuleName>,
    main_name: Option<ValueName>,
    trees: TreeMap,
    modules: BTreeMap<TreeId, ModuleBindings>,
}

impl BoundProgram {
    /// The entry-point name, if it occurs in the source interner.
    pub fn main_name(&self) -> Option<ValueName> {
        self.main_name
    }

    /// The literal tree of a loaded file's top-level binds. `None` if the file was
    /// not loaded.
    pub fn root(&self, file: SourceId) -> Option<TreeId> {
        self.trees
            .get(&file)
            .map(|source| TreeId::new(file, source.root))
    }

    /// The literal lexically enclosing this one. `None` for a file root.
    pub fn parent(&self, tree: TreeId) -> Option<TreeId> {
        self.trees[&tree.file]
            .parent(tree.module)
            .map(|module| TreeId::new(tree.file, module))
    }

    /// Access original syntax, source spans, file roots, and lexical parent links.
    pub fn trees(&self) -> &TreeMap {
        &self.trees
    }

    /// Read the syntax tree for an address issued by this program.
    pub fn tree(&self, id: TreeId) -> &Tree {
        &self.trees[&id.file].trees[&id.module]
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

    /// Copy the step at a source index so receiver traversal can continue after the borrow.
    /// The same path and index identify its name token for diagnostics.
    fn path_segment(&self, path: SourceSite<ModulePath>, index: usize) -> PathSegment {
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
        self.modules.iter().map(|(&key, module)| (key, module))
    }

    /// Inspect the declarations and bindings belonging to a single source tree.
    pub fn module(&self, tree: TreeId) -> Option<&ModuleBindings> {
        self.modules.get(&tree)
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
