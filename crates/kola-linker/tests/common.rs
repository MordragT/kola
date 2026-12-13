//! Shared fixtures for linker integration tests.

use kola_binder::{
    BoundProgram, TreeId,
    fixture::{Project, bind_project},
};
use kola_interner::StrInterner;
use kola_linker::{ExprSite, LinkError, LinkMode, LinkedProgram};
use kola_span::Report;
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

/// Check a project from its entry using the in-memory file provider.
pub fn link(mut bound: BoundProgram, entry: TreeId) -> Result<LinkedProgram, LinkError> {
    kola_linker::link(
        &mut bound,
        entry.file,
        LinkMode::Project,
        &mut Report::new(),
    )
}

/// Check a single-file fixture and return its entry tree.
pub fn link_source(source: &str) -> (LinkedProgram, TreeId, StrInterner) {
    let (bound, entry, names) = bind(source, &[]);
    (link(bound, entry).expect("fixture links"), entry, names)
}

/// Find the expression of a named module declaration in its source tree.
pub fn module_expr_site(bound: &BoundProgram, tree: TreeId, name: ModuleName) -> ExprSite {
    let bindings = bound.module(tree).unwrap();
    let declaration = bindings.declarations.modules[&name].declaration;
    bound.module_value(tree.site(declaration))
}
