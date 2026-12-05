//! Closure of concrete selections under whole-program resolution.

mod common;

use common::{bind, fixture, sibling};
use kola_binder::ReferenceId;
use kola_linker::*;
use kola_tree::node::{Bind, ModuleName, ValueName};

/// The same inherited code can be open in its source receiver and closed in a composition.
#[test]
fn selects_closed_members_of_open_modules() {
    let source = "{ module api = { required : Num, constant = 1, answer = required },
        module ready = api with { required = 2 }, a = api::constant, b = ready::answer }";
    let (bound, entry, _) = bind(source, &[]);
    Linker::new(bound).unwrap().resolve(entry.file).unwrap();
}

/// The witness starts at the selected winner and ends at the helper's exact symbolic read.
#[test]
fn selected_winner_reports_chain_to_assumption() {
    let (linker, api, mut names) = fixture(
        "{ module api = { required : Num, private helper = required, answer = helper },
           main = api::answer }",
    );
    let receiver = linker.receiver_of(api).unwrap();
    let Receiver::Literal(tree) = receiver else {
        panic!("expected literal api")
    };
    let value = |tree, name| {
        let header = &linker.bound().module(tree).unwrap().declarations.values[&name];
        tree.site(Bind::Value(header.declaration))
    };
    let [answer, helper, required, main] =
        ["answer", "helper", "required", "main"].map(|s| ValueName::new(names.intern(s)));
    let main = value(api.tree, main);
    let helper = value(tree, helper);
    let path = [value(tree, answer), helper].map(|site| Definition {
        origin: Origin::Written(site),
        receiver,
    });
    let only_read = |site| {
        let [read] = linker
            .bound()
            .declaration_references(site)
            .unwrap()
            .implementation
            .as_slice()
        else {
            panic!("expected one value read")
        };
        site.tree.site(*read)
    };
    let expected = LinkError::SelectsOpenMember {
        at: At::Terminal(only_read(main)),
        selected: Root {
            receiver,
            key: answer.into(),
        },
        cause: Box::new(OpenDependency {
            path: path.into(),
            read: only_read(helper),
            outstanding: Root {
                receiver,
                key: required.into(),
            },
        }),
    };
    assert_eq!(linker.resolve(api.tree.file).err(), Some(expected));
}

/// A constant winner can owe several contracts. A symbolic type projection in any one
/// of those contracts blocks selection until the effective receiver supplies the module.
#[test]
fn checks_retained_contracts_in_the_selected_receiver() {
    let modules = "module api = { module backend : {}, x : backend::T },
        module m = api with { x : Num } with { x = 1 },
        module ready = m with { module backend = { type T = Num } }";
    let (bound, entry, _) = bind(&format!("{{ {modules}, main = ready::x }}"), &[]);
    Linker::new(bound).unwrap().resolve(entry.file).unwrap();

    let (linker, scope, mut names) = fixture(&format!("{{ {modules}, main = m::x }}"));
    let receiver = linker
        .receiver_of(sibling(&linker, scope, ModuleName::new(names.intern("m"))))
        .unwrap();
    let key = ValueName::new(names.intern("x")).into();
    let backend = ModuleName::new(names.intern("backend")).into();
    let member = linker.surface(receiver).unwrap().member(key).unwrap();
    assert_eq!(member.obligations.len(), 2);
    let (contract, read) = member
        .obligations
        .iter()
        .find_map(|&site| {
            linker
                .bound()
                .declaration_references(site)
                .unwrap()
                .annotation
                .first()
                .map(|&id| (site, site.tree.site(id)))
        })
        .unwrap();
    let Err(LinkError::SelectsOpenMember {
        selected, cause, ..
    }) = linker.resolve(scope.tree.file)
    else {
        panic!("expected open retained contract");
    };
    assert_eq!(selected, Root { receiver, key });
    assert_eq!(
        cause.path,
        [Definition {
            origin: Origin::Written(contract),
            receiver
        }]
    );
    assert_eq!(
        cause.outstanding,
        Root {
            receiver,
            key: backend
        }
    );
    assert_eq!(cause.read, read);
    assert!(matches!(read.node, ReferenceId::Type(_)));
}

/// Checking the generated forwarder demands the provider's member in its own receiver.
#[test]
fn forwarder_demands_its_anchored_provider() {
    let (linker, scope, mut names) = fixture(
        "{ module provider = { required : Num, x = required },
           module consumer = { x : Num, required = 1 } using provider }",
    );
    let [provider, consumer] = ["provider", "consumer"].map(|name| {
        linker
            .receiver_of(sibling(&linker, scope, ModuleName::new(names.intern(name))))
            .unwrap()
    });
    let key = ValueName::new(names.intern("x")).into();
    let Err(LinkError::SelectsOpenMember {
        at,
        selected,
        cause,
    }) = linker.resolve(scope.tree.file)
    else {
        panic!("expected provider selection to fail")
    };
    assert_eq!(
        at,
        At::Forwarder(Root {
            receiver: consumer,
            key
        })
    );
    assert_eq!(
        selected,
        Root {
            receiver: provider,
            key
        }
    );
    assert_eq!(cause.outstanding.receiver, provider);
}

/// An operand selection is subject to the retained signature on the selected submodule.
#[test]
fn operand_demands_the_selected_module_contract() {
    let (bound, entry, _) = bind(
        "{ module api = { module backend : {}, module child : { n : backend::T } }
                        with { module child = { n = 1 } },
           module alias = api::child }",
        &[],
    );
    assert!(matches!(
        Linker::new(bound).unwrap().resolve(entry.file),
        Err(LinkError::SelectsOpenMember {
            at: At::Segment { index: 1, .. },
            ..
        })
    ));
}

/// Only signatures demand closure of their external type dependencies.
#[test]
fn rejects_signature_dependencies_on_assumed_modules() {
    for (signature, chain_length) in [
        ("module type S = { read : backend::Item }", 1),
        ("type T = backend::Item, module type S = { read : T }", 2),
        ("type T = backend::Item, module child : { read : T }", 2),
    ] {
        let (bound, entry, mut names) = bind(
            &format!("{{ module api = {{ module backend : {{}}, {signature} }} }}"),
            &[],
        );
        let backend = ModuleName::new(names.intern("backend"));
        let linker = Linker::new(bound).unwrap();
        let Err(LinkError::OpenSignature { cause }) = linker.resolve(entry.file) else {
            panic!("expected an open signature for {signature}");
        };
        assert_eq!(cause.path.len(), chain_length, "{cause:?}");
        assert_eq!(cause.outstanding.key, backend.into());
        assert_eq!(cause.outstanding.receiver, cause.path[0].receiver);
        assert!(matches!(cause.read.node, ReferenceId::Type(_)));
    }
}

/// A signature can read a closed alias even when its surrounding module is open.
/// Other declarations may interpret a symbolic type projection.
#[test]
fn allows_closed_signature_dependencies_and_symbolic_body_types() {
    let source = "{ module api = {
        module backend : {}, type Closed = Num, type Open = backend::Item,
        module type S = { read : Closed }, module child : S,
        value : Open
    } }";
    let (bound, entry, _) = bind(source, &[]);
    Linker::new(bound).unwrap().resolve(entry.file).unwrap();
}
