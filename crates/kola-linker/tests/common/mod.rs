//! Shared fixtures for linker integration tests.

mod bind;
pub use bind::bind;

use kola_interner::StrInterner;
use kola_linker::{ExprSite, Linker};
use kola_tree::node::ModuleName;

/// Build a successful single-file fixture and locate its first named module expression.
pub fn fixture(source: &str) -> (Linker, ExprSite, StrInterner) {
    let (bound, entry, names) = bind(source, &[]);
    let header = bound
        .module(entry)
        .unwrap()
        .declarations
        .modules
        .values()
        .next()
        .unwrap();
    let expr = bound.module_value(entry.site(header.declaration)).unwrap();
    (Linker::new(bound).unwrap(), expr, names)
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
