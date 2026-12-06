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
           module caller = { main = api::answer } }",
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
    let caller = sibling(&linker, api, ModuleName::new(names.intern("caller")));
    let Receiver::Literal(caller) = linker.receiver_of(caller).unwrap() else {
        panic!("expected literal caller");
    };
    let main = value(caller, main);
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
    let at_expected = At::Terminal(only_read(main));
    let cause_expected = OpenDependency {
        path: path.into(),
        read: only_read(helper),
        outstanding: Root {
            receiver,
            key: required.into(),
        },
    };
    let Err(LinkError::Source(SourceLinkError::SelectsOpenMember {
        at,
        selected,
        cause,
        ..
    })) = linker.resolve(api.tree.file)
    else {
        panic!("expected an open selection");
    };
    assert_eq!(at, at_expected);
    assert_eq!(
        selected,
        Root {
            receiver,
            key: answer.into()
        }
    );
    assert_eq!(*cause, cause_expected);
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
    let Err(LinkError::Source(SourceLinkError::SelectsOpenMember {
        at,
        selected,
        cause,
        ..
    })) = linker.resolve(scope.tree.file)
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

/// Naming a nested module as an operand does not demand closure of all its exports.
#[test]
fn operand_can_select_an_open_child() {
    let (bound, entry, _) = bind(
        "{ module api = { module child = { n : Num } } with
                        { module child = { ready = 1 } },
           module alias = api::child, main = alias::ready }",
        &[],
    );
    Linker::new(bound).unwrap().resolve(entry.file).unwrap();
}

/// The entry point cannot use an open value through a receiver-relative child path.
#[test]
fn entry_requires_closure_through_relative_child_reads() {
    let (bound, entry, mut names) = bind(
        "{ module api = { module child = { n : Num }, answer = child::n },
           main = api::answer }",
        &[],
    );
    let Err(LinkError::Source(SourceLinkError::SelectsOpenMember {
        at: At::Entry,
        selected,
        cause,
        ..
    })) = Linker::new(bound).unwrap().resolve(entry.file)
    else {
        panic!("expected an open entry point");
    };
    assert_eq!(selected.receiver, Receiver::Literal(entry));
    assert_eq!(selected.key, ValueName::new(names.intern("main")).into());
    assert_eq!(cause.path.len(), 2);
    assert_eq!(
        cause.outstanding.key,
        ValueName::new(names.intern("n")).into()
    );
    assert!(matches!(cause.read.node, ReferenceId::Value(_)));
}
