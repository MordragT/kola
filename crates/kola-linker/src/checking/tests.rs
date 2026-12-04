//! Exercise demand collection through construction, opening, and whole-program checking.

#[path = "../../tests/common/bind.rs"]
mod bind;

use super::*;
use kola_binder::BoundModuleExpr;
use kola_tree::node::{Bind, ModuleName, ValueName};

/// Repeated reads retain separate syntax addresses. Plain operands, unmatched provider
/// members and an internal projection add no selection demands.
#[test]
fn collects_each_selection_with_its_origin() {
    let (bound, entry, mut names) = bind::bind(
        "{ module api = { module child = { x = 1, extra = 2 } },
           module alias = api::child,
           module linked = { x : Num } using alias,
           module openlib = { module backend : { read : Num }, run = backend::read },
           main = api::child::x + api::child::x }",
        &[],
    );
    let linker = Linker::new(bound).unwrap();
    let bound = linker.bound();
    let declarations = &bound.module(entry).unwrap().declarations;
    let [api, alias, linked] = ["api", "alias", "linked"].map(|name| {
        let header = &declarations.modules[&ModuleName::new(names.intern(name))];
        bound.module_value(entry.site(header.declaration)).unwrap()
    });
    let child = ModuleName::new(names.intern("child"));
    let x = ValueName::new(names.intern("x"));
    let child_root = Root::new(linker.receiver_of(api).unwrap(), child);
    let x_root = Root::new(linker.receiver_of(alias).unwrap(), x);
    let BoundModuleExpr::Path(operand) = bound.module_expr(alias) else {
        panic!("expected an operand path");
    };
    let mut expected = vec![
        Demand {
            root: child_root,
            at: At::Segment {
                path: operand,
                index: 1,
            },
        },
        Demand {
            root: x_root,
            at: At::Forwarder(Root::new(linker.receiver_of(linked).unwrap(), x)),
        },
    ];

    let main = declarations.values[&ValueName::new(names.intern("main"))].declaration;
    let reads = &bound
        .declaration_references(entry.site(Bind::Value(main)))
        .unwrap()
        .implementation;
    assert_eq!(reads.len(), 2);
    assert_ne!(reads[0], reads[1]);
    for &read in reads {
        let ReferenceId::Value(id) = read else {
            panic!("expected a qualified value")
        };
        let path = entry.site(bound.node(entry.site(id)).module_path.unwrap());
        expected.push(Demand {
            root: child_root,
            at: At::Segment { path, index: 1 },
        });
        expected.push(Demand {
            root: x_root,
            at: At::Terminal(entry.site(read)),
        });
    }

    let actual = Checking::collect(&linker).unwrap().demands;
    assert_eq!(actual.len(), expected.len(), "{actual:?}");
    for demand in expected {
        assert!(actual.contains(&demand), "missing {demand:?}");
    }
}
