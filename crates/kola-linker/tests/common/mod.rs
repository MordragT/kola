//! Shared parser and binder fixtures for linker integration tests.

use camino::Utf8PathBuf;
use kola_binder::{Binder, TreeId};
use kola_interner::StrInterner;
use kola_linker::*;
use kola_span::{Report, SourceManager, io::MockFileSystem};
use kola_syntax::{
    lexer::try_tokenize,
    parser::{ParseInput, parse},
};
use kola_tree::{node::*, prelude::*};
use std::sync::Arc;

/// Parse and bind one named module expression, returning its source address.
pub fn fixture(source: &str) -> (Linker, ExprSite, StrInterner) {
    let path = Utf8PathBuf::from("test.kl");
    let mut fs = MockFileSystem::new();
    fs.add_file(path.clone(), source.to_owned());
    let mut sources = SourceManager::new(Arc::new(fs));
    let lexer = try_tokenize(&mut sources, &path).unwrap();
    let file = lexer.root_id;
    let mut names = StrInterner::default();
    let mut report = Report::new();
    let parsed = parse(
        ParseInput::new(file, lexer.token_map[&file].clone(), &mut names),
        &mut report,
    );
    assert!(report.is_empty(), "{report:?}");
    let tree = parsed.tree.unwrap();
    let root = tree.root;
    let mut trees = TreeMap::new();
    trees.insert(file, tree);
    let bound = Binder::new(trees, &names).bind().unwrap();
    let header = bound
        .module(TreeId::new(file, root))
        .unwrap()
        .declarations
        .modules
        .values()
        .next()
        .unwrap();
    let node = bound.trees()[&file]
        .root_tree()
        .get(header.declaration)
        .value
        .unwrap();
    (
        Linker::new(bound),
        TreeId::new(file, root).site(node),
        names,
    )
}

/// Find a named sibling expression without relying on declaration or interning order.
pub fn sibling(linker: &Linker, scope: ExprSite, name: ModuleName) -> ExprSite {
    let bindings = linker.bound().module(scope.tree).unwrap();
    let declaration = bindings.declarations.modules[&name].declaration;
    let tree = linker.bound().tree(scope.tree);
    ExprSite {
        node: tree.get(declaration).value.unwrap(),
        ..scope
    }
}
