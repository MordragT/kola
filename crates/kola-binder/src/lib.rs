//! Lexical binding of parsed Kola modules. Public member reads stay relative
//! to the receiver in which the resolver later opens the body.
//!
//! A resolver can keep a [`BoundProgram`], follow a [`SourceSite`] into its
//! trees, and read the declarations and references of that same tree. The
//! driver supplies the entry file ID and retains the source manager and name
//! interner used to render diagnostics.

mod bindings;
mod visitor;

pub use bindings::*;
use kola_interner::StrInterner;
use kola_span::Report;
use kola_tree::{
    node::{ModuleName, ModulePath},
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
                occurrences.insert(key, visitor.bind(tree));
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
    trees: TreeMap,
    modules: BTreeMap<TreeId, ModuleBindings>,
}

impl BoundProgram {
    /// Recognize a lexical-parent step anywhere in a bound path, including its suffix.
    pub fn is_super(&self, name: ModuleName) -> bool {
        self.super_name == Some(name)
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

    /// Copy the step at a source index so receiver traversal can continue after the borrow.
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
        self.modules.iter().map(|(&key, module)| (key, module))
    }

    /// Inspect the declarations and bindings belonging to a single source tree.
    pub fn module(&self, tree: TreeId) -> Option<&ModuleBindings> {
        self.modules.get(&tree)
    }
}
