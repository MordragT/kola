use camino::Utf8PathBuf;
use kola_binder::Binder;
use kola_builtins::BuiltinLexicon;
use kola_interner::{PathInterner, StrInterner};
use kola_span::{Loc, Located, Report, SourceId, Span};
use kola_subst::Substitutable;
use kola_tree::prelude::*;
use kola_types::{class::TypeClassEnv, subst::Substitution};

use crate::{
    constraints::Constraints,
    error::TypeErrors,
    nodes::TypedNodes,
    typer::{Typer, TypingInputs},
};

pub fn mocked_source() -> SourceId {
    let mut interner = PathInterner::default();
    interner.intern(Utf8PathBuf::from("test"))
}

pub fn test_loc() -> Loc {
    Loc::new(mocked_source(), Span::new(0, 0))
}

/// Bind an inference fixture in an empty module scope and solve its constraints.
pub fn run_typer<T>(
    tree: Tree,
    root_id: Id<T>,
    mut interner: StrInterner,
) -> Result<TypedNodes, Located<TypeErrors>>
where
    Id<T>: Visitable<Loc>,
    T: 'static,
    Tree: TotalSpan<T, Loc>,
{
    let loc = *tree.get_span(root_id);
    let lexicon = BuiltinLexicon::new(&mut interner);
    let tree_id = kola_binder::TreeId::new(loc.path, ModuleKey::new(0));
    let bindings = Binder::bind_node(&tree, root_id, tree_id, &interner).expect("fixture binds");
    let inputs = TypingInputs {
        checked: &Default::default(),
        bindings: &bindings,
        reads: Default::default(),
        is_entry: false,
    };

    let mut cons = Constraints::new();
    let mut report = Report::new();
    let (mut types, _) = Typer::new(root_id, &tree, inputs, &mut cons, &mut interner, &lexicon)
        .run(&tree, &mut report)
        .unwrap_or_else(|| panic!("fixture inference failed: {report:?}"));

    let mut subs = Substitution::empty();
    let mut class_env = TypeClassEnv::new();

    cons.solve(&mut subs, &mut class_env)?;
    types.apply_mut(&mut subs);

    Ok(types)
}
