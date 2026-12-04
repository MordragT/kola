//! Parse and bind source fixtures for linker tests.

use camino::Utf8PathBuf;
use kola_binder::{Binder, BoundProgram, TreeId};
use kola_interner::StrInterner;
use kola_span::{Report, SourceManager, io::MockFileSystem};
use kola_syntax::{
    lexer::try_tokenize,
    parser::{ParseInput, parse},
};
use kola_tree::prelude::*;
use std::sync::Arc;

/// Load the entry and its imports, returning the bound program before receiver construction.
pub fn bind(source: &str, imports: &[(&str, &str)]) -> (BoundProgram, TreeId, StrInterner) {
    let path = Utf8PathBuf::from("test.kl");
    let mut fs = MockFileSystem::new();
    fs.add_file(path.clone(), source.to_owned());
    for &(path, contents) in imports {
        fs.add_file(path.into(), contents.to_owned());
    }
    let mut sources = SourceManager::new(Arc::new(fs));
    let lexer = try_tokenize(&mut sources, &path).unwrap();
    let file = lexer.root_id;
    let mut names = StrInterner::default();
    let mut report = Report::new();
    let mut trees = TreeMap::new();
    for (id, tokens) in lexer.token_map {
        let parsed = parse(ParseInput::new(id, tokens, &mut names), &mut report);
        assert!(report.is_empty(), "{report:?}");
        trees.insert(id, parsed.tree.unwrap());
    }
    let entry = TreeId::new(file, trees[&file].root);
    let bound = Binder::new(trees, &names).bind().unwrap();
    (bound, entry, names)
}
