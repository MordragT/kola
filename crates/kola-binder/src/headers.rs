//! Collect declaration headers and diagnose duplicate and reserved names.

use std::collections::{BTreeMap, btree_map::Entry};

use kola_interner::StrInterner;
use kola_span::{Diagnostic, Loc, Report};
use kola_tree::{node::*, prelude::*};

use kola_bindings::{DeclarationForm, Declarations, Header};

/// Index headers before binding bodies so source order permits forward references.
pub(super) fn collect(tree: &Tree, names: &StrInterner, report: &mut Report) -> Declarations {
    let mut headers = Declarations::default();

    for &bind in tree.get_slice(tree.get(tree.root_id()).0) {
        match *tree.get(bind) {
            Bind::Value(id) => {
                let decl = tree.get(id);
                insert(
                    &mut headers.values,
                    id,
                    decl.name,
                    decl.vis,
                    if decl.value.is_some() {
                        DeclarationForm::Definition
                    } else {
                        DeclarationForm::Requirement
                    },
                    tree,
                    report,
                );
            }
            Bind::Type(id) => {
                let decl = tree.get(id);
                insert(
                    &mut headers.types,
                    id,
                    decl.name,
                    decl.vis,
                    DeclarationForm::Definition,
                    tree,
                    report,
                );
            }
            Bind::Module(id) => {
                let decl = tree.get(id);
                if names.get(tree.get(decl.name).0) == Some("super") {
                    report.add_diagnostic(Diagnostic::error(
                        *tree.get_span(decl.name),
                        "`super` is reserved",
                    ));
                }
                insert(
                    &mut headers.modules,
                    id,
                    decl.name,
                    decl.vis,
                    DeclarationForm::Definition,
                    tree,
                    report,
                );
            }
            Bind::Error(_) => {}
        }
    }

    headers
}

/// Keep the first declaration and report both sites on a same-namespace collision.
fn insert<N: Copy + Ord + 'static, T>(
    map: &mut BTreeMap<N, Header<Id<T>>>,
    declaration: Id<T>,
    name: Id<N>,
    vis: Id<Vis>,
    form: DeclarationForm,
    tree: &Tree,
    report: &mut Report,
) where
    Tree: TotalRelation<N, N> + TotalSpan<N, Loc>,
{
    let location = *tree.get_span(name);

    match map.entry(*tree.get(name)) {
        Entry::Vacant(slot) => {
            slot.insert(Header {
                declaration,
                form,
                visibility: *tree.get::<Vis>(vis),
                location,
            });
        }
        Entry::Occupied(first) => report.add_diagnostic(
            Diagnostic::error(location, "Duplicate declaration")
                .with_trace_element(first.get().location, "First declared here"),
        ),
    }
}
