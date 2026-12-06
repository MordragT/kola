//! Shared fixtures for linker integration tests.

use kola_binder::{
    BoundProgram, TreeId,
    fixture::{Project, bind_project},
};
use kola_interner::StrInterner;
use kola_linker::{ExprSite, Linker};
use kola_tree::node::ModuleName;

/// Load the entry and its imports, returning the bound program before receiver construction.
pub fn bind(source: &str, imports: &[(&str, &str)]) -> (BoundProgram, TreeId, StrInterner) {
    let (bound, context) = bind_project(&Project::new("test.kl", source).with_imports(imports))
        .expect("fixture binds");
    let root = bound
        .root(context.entry.unwrap())
        .expect("fixture entry is bound");
    (bound, root, context.names)
}

/// Build the receivers for a single-file fixture and return its entry tree.
pub fn build_linker(source: &str) -> (Linker, TreeId, StrInterner) {
    let (bound, entry, names) = bind(source, &[]);
    (
        Linker::new(bound).expect("receiver construction succeeds"),
        entry,
        names,
    )
}

/// Find the expression of a named module declaration in its source tree.
pub fn module_expr_site(bound: &BoundProgram, tree: TreeId, name: ModuleName) -> ExprSite {
    let bindings = bound.module(tree).unwrap();
    let declaration = bindings.declarations.modules[&name].declaration;
    bound.module_value(tree.site(declaration))
}
