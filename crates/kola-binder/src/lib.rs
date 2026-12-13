//! Bind names in parsed Kola modules.
//!
//! [`Binder::bind`] takes the parsed trees and the interner that named their nodes.
//! The resulting [`BoundProgram`] owns the trees, declaration headers, and bindings
//! for individual occurrences. [`SourceSite`] pairs a node ID with its owning tree.
//!
//! Local and private references retain their lexical addresses. Public members
//! remain relative to the receiver in which the linker opens the declaration.
//! [`References`] exposes the typed relations for one tree at a time.

#[cfg(feature = "fixture")]
pub mod fixture;
mod headers;
pub mod print;
mod visitor;

pub use kola_bindings::*;
use kola_interner::StrInterner;
use kola_span::{Loc, Report, SourceId};
use kola_tree::prelude::*;
use std::{collections::BTreeMap, sync::Arc};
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
            Ok(ModuleBindings::new(
                headers
                    .remove(&tree_id.module)
                    .expect("standalone scope has headers"),
                references,
            ))
        } else {
            Err(report)
        }
    }

    /// Collect all headers first so paths can refer to later declarations,
    /// including independently named modules in an enclosing literal.
    pub fn bind(self) -> Result<BoundProgram, Report> {
        let mut report = Report::new();
        let mut program = BoundProgram::default();
        for (file, source) in self.trees {
            program.insert(Arc::new(Self::bind_source(
                file,
                source,
                self.names,
                &mut report,
            )));
        }
        if report.is_empty() {
            Ok(program)
        } else {
            Err(report)
        }
    }

    /// Bind one file and its inline modules using the interner that named its syntax.
    pub fn bind_file(
        file: SourceId,
        source: SourceTrees,
        names: &StrInterner,
        report: &mut Report,
    ) -> Option<BoundFile> {
        let checkpoint = report.checkpoint();
        let bound = Self::bind_source(file, source, names, report);
        (!report.has_messages_since(checkpoint)).then_some(bound)
    }

    fn bind_source(
        file: SourceId,
        source: SourceTrees,
        names: &StrInterner,
        report: &mut Report,
    ) -> BoundFile {
        let headers = source
            .iter()
            .map(|(key, tree)| (key, headers::collect(tree, names, report)))
            .collect::<BTreeMap<_, _>>();

        // Every visitor sees the completed headers, including those of enclosing literals.
        let mut occurrences = BTreeMap::new();
        for (key, tree) in source.iter() {
            let visitor =
                ModuleBinder::new(TreeId::new(file, key), &source, &headers, names, report);
            occurrences.insert(key, visitor.bind(tree.root_id(), tree));
        }
        let modules = headers
            .into_iter()
            .map(|(key, declarations)| {
                let references = occurrences.remove(&key).expect("visited each module");
                (key, ModuleBindings::new(declarations, references))
            })
            .collect();

        BoundFile::new(file, source, modules, names)
    }
}
