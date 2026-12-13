//! Closure of concrete selections under whole-program resolution.

mod common;

use common::{bind, link, link_source, module_expr_site};
use kola_binder::{BoundModuleExpr, ReferenceId};
use kola_linker::fixture::{Project, link_project};
use kola_linker::*;
use kola_tree::node::{Bind, ModuleName, ValueName};

/// The same inherited code can be open in its source receiver and closed in a composition.
#[test]
fn selects_closed_members_of_open_modules() {
    let source = "{ module api = { required : Num, constant = 1, answer = required },
        module ready = api with { required = 2 }, a = api::constant, b = ready::answer }";
    link_source(source);
}

/// The witness starts at the selected winner and ends at the helper's exact symbolic read.
#[test]
fn selected_winner_reports_chain_to_assumption() {
    let (bound, entry, mut names) = bind(
        "{ module api = { required : Num, private helper = required, answer = helper },
           module caller = { main = api::answer } }",
        &[],
    );
    let api = module_expr_site(&bound, entry, ModuleName::new(names.intern("api")));
    let BoundModuleExpr::Literal(tree) = bound.module_expr(api) else {
        panic!("expected literal api")
    };
    let receiver = Receiver::Literal(tree);
    let value = |tree, name| {
        let header = &bound.module(tree).unwrap().declarations.values[&name];
        tree.site(Bind::Value(header.declaration))
    };
    let [answer, helper, required, main] =
        ["answer", "helper", "required", "main"].map(|s| ValueName::new(names.intern(s)));
    let caller = module_expr_site(&bound, entry, ModuleName::new(names.intern("caller")));
    let BoundModuleExpr::Literal(caller) = bound.module_expr(caller) else {
        panic!("expected literal caller");
    };
    let main = value(caller, main);
    let helper = value(tree, helper);
    let path = [value(tree, answer), helper].map(|site| Definition {
        origin: Origin::Written(site),
        receiver,
    });
    let only_read = |site| {
        let [read] = bound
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
    })) = link(bound, entry)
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
    let (bound, entry, mut names) = bind(
        "{ module provider = { required : Num, x = required },
           module consumer = { x : Num, required = 1 } using provider }",
        &[],
    );
    let [provider, consumer] = ["provider", "consumer"]
        .map(|name| module_expr_site(&bound, entry, ModuleName::new(names.intern(name))));
    let BoundModuleExpr::Literal(provider) = bound.module_expr(provider) else {
        panic!("expected literal provider");
    };
    let BoundModuleExpr::Merge { site, .. } = bound.module_expr(consumer) else {
        panic!("expected composed consumer");
    };
    let provider = Receiver::Literal(provider);
    let consumer = Receiver::Composition(site);
    let key = ValueName::new(names.intern("x")).into();
    let Err(LinkError::Source(SourceLinkError::SelectsOpenMember {
        at,
        selected,
        cause,
        ..
    })) = link(bound, entry)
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
    let source = "{ module api = { module child = { n : Num } } with
                        { module child = { ready = 1 } },
           module alias = api::child, main = alias::ready }";
    link_project(&Project::new("test.kl", source)).expect("fixture links");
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
    })) = link(bound, entry)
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
