//! Exercise the implemented sketch through the parser, binder and linker.

mod common;

use common::{fixture, sibling};
use kola_linker::*;
use kola_tree::node::*;
/// The inherited private helper keeps its origin. Opening its public read
/// selects a different declaration under the override, using the same occurrence ID.
#[test]
fn inherited_private_helper_carries_the_receiver() {
    let (mut linker, expr, mut names) = fixture(
        "{
        module dev = { x = 2 } over { run = helper, private helper = x, x = 1 }
    }",
    );
    let dev = linker.receiver_of(expr).unwrap();
    let run = AnyName::Value(ValueName::new(names.intern("run")));
    let Origin::Written(run) = linker
        .surface(dev)
        .unwrap()
        .member(run)
        .unwrap()
        .winner
        .unwrap()
    else {
        panic!("expected inherited declaration");
    };
    let base = Receiver::Literal(run.tree);
    let open_helper = |receiver| {
        let run_reads = linker.open(run, receiver, Part::Implementation).unwrap();
        let [
            (
                _,
                Target::Definition(Definition {
                    origin: Origin::Written(helper),
                    receiver: incoming,
                }),
            ),
        ] = run_reads[..]
        else {
            panic!("expected private helper");
        };
        assert_eq!(incoming, receiver);
        let helper_reads = linker.open(helper, incoming, Part::Implementation).unwrap();
        let [(id, Target::Definition(target))] = helper_reads[..] else {
            panic!("expected public read")
        };
        (helper, id, target)
    };

    let (helper, id, original) = open_helper(base);
    let (inherited, same_id, replacement) = open_helper(dev);
    assert_eq!((helper, id), (inherited, same_id));
    assert_eq!((original.receiver, replacement.receiver), (base, dev));
    assert_ne!(original.origin, replacement.origin);
}

/// Forwarding fills only outstanding consumer slots and preserves both contracts.
#[test]
fn using_keeps_contracts_and_points_at_the_provider() {
    let (mut linker, expr, mut names) = fixture(
        "{
        module app = ({ x : Num } with { x : Num, y : Num }) using { x = 1, extra = 2 }
    }",
    );
    let receiver = linker.receiver_of(expr).unwrap();
    let surface = linker.surface(receiver).unwrap();
    let x = AnyName::Value(ValueName::new(names.intern("x")));
    let member = surface.member(x).unwrap();
    let Some(Origin::Forwarded { provider, key }) = member.winner else {
        panic!("expected forwarder")
    };
    assert_ne!(provider, receiver);
    assert_eq!(key, x);
    assert!(matches!(
        linker.lookup(provider, x),
        Ok(Target::Definition(Definition {
            origin: Origin::Written(_),
            ..
        }))
    ));
    assert_eq!(member.obligations.len(), 2);
    assert_eq!(surface.members().count(), 2);
    let y = AnyName::Value(ValueName::new(names.intern("y")));
    assert!(surface.outstanding().eq([y]));
    assert!(
        surface
            .member(AnyName::Kind(KindName::new(names.intern("x"))))
            .is_none()
    );
    assert_eq!(
        linker.lookup(receiver, y),
        Ok(Target::Assumption { receiver, key: y })
    );
}

/// Structural failures arise while building a surface, including failure of an
/// open provider even when the consumer has no outstanding slots.
#[test]
fn composition_reports_conflicts_and_incomplete_providers() {
    let (mut linker, expr, _) = fixture("{ module bad = { x = 1 } with { x = 1 } }");
    assert!(matches!(
        linker.receiver_of(expr),
        Err(LinkError::Conflict(_, _, _))
    ));

    let (mut linker, expr, _) = fixture("{ module bad = {} using { x : Num } }");
    assert!(matches!(
        linker.receiver_of(expr),
        Err(LinkError::Incomplete(_))
    ));
}

/// Building a literal surface from headers preserves each namespace and its written form.
#[test]
fn literal_headers_distinguish_requirements_and_hide_private_names() {
    let (mut linker, expr, mut names) = fixture(
        "{ module app = { backend = 1, module backend : S, module type S = { n : T },
                          type T = Num, private helper = 2 } }",
    );
    let receiver = linker.receiver_of(expr).unwrap();
    let surface = linker.surface(receiver).unwrap();
    let shared = names.intern("backend");
    let required = AnyName::Module(ModuleName::new(shared));
    assert!(surface.outstanding().eq([required]));
    assert_eq!(surface.member(required).unwrap().obligations.len(), 1);
    assert_eq!(surface.members().count(), 4);

    for key in [
        AnyName::Value(ValueName::new(shared)),
        AnyName::Type(TypeName::new(names.intern("T"))),
        AnyName::ModuleType(ModuleTypeName::new(names.intern("S"))),
    ] {
        assert!(matches!(
            surface.member(key).unwrap().winner,
            Some(Origin::Written(_))
        ));
    }
    let private = AnyName::Value(ValueName::new(names.intern("helper")));
    assert!(surface.member(private).is_none());
}

/// A diamond of aliases shares its receiver, including an independently memoized composition.
#[test]
fn aliases_share_receivers_and_prepared_operand_reads() {
    let (mut linker, scope, mut names) = fixture(
        "{ module base = {}, module mix = base with {}, module left = mix,
           module right = mix, module app = left with right }",
    );
    let [base, mix, left, right, app] = ["base", "mix", "left", "right", "app"]
        .map(|name| sibling(&linker, scope, ModuleName::new(names.intern(name))));
    let app_receiver = linker.receiver_of(app).unwrap();
    let mix_receiver = linker.receiver_of(mix).unwrap();
    assert_ne!(app_receiver, mix_receiver);
    assert_ne!(mix_receiver, linker.receiver_of(base).unwrap());
    assert_eq!(linker.receiver_of(left), Ok(mix_receiver));
    assert_eq!(linker.receiver_of(right), Ok(mix_receiver));

    let root = Receiver::Literal(scope.tree);
    let key = AnyName::Module(ModuleName::new(names.intern("left")));
    let Origin::Written(alias) = linker
        .surface(root)
        .unwrap()
        .member(key)
        .unwrap()
        .winner
        .unwrap()
    else {
        panic!("expected written alias");
    };
    let reads = linker.open(alias, root, Part::Implementation).unwrap();
    assert!(matches!(reads.as_slice(), [(_, Target::Module(target))] if *target == mix_receiver));
}

/// Only the active loop appears in the error. Failed requests can be retried on the same linker.
#[test]
fn alias_cycles_report_the_closed_path() {
    let (mut linker, scope, mut names) =
        fixture("{ module start = a, module a = b, module b = a, module independent = {} }");
    let [start, a, b, independent] = ["start", "a", "b", "independent"]
        .map(|name| sibling(&linker, scope, ModuleName::new(names.intern(name))));
    assert_eq!(
        linker.receiver_of(start),
        Err(LinkError::ModuleCycle(vec![a, b, a]))
    );
    assert!(linker.receiver_of(independent).is_ok());
    assert_eq!(
        linker.receiver_of(b),
        Err(LinkError::ModuleCycle(vec![b, a, b]))
    );
}

/// Open literals can supply operands. Selecting a child requires a complete containing receiver.
#[test]
fn qualified_operands_check_each_selection_boundary() {
    let (mut linker, scope, mut names) = fixture(
        "{ module base = { x : Num, module child = {} }, module alias = base,
           module bad = alias::child, module ready = base with { x = 1 },
           module good = ready::child, module parent = ready::child::super }",
    );
    let [base, alias, bad, good, parent] = ["base", "alias", "bad", "good", "parent"]
        .map(|name| sibling(&linker, scope, ModuleName::new(names.intern(name))));
    let base_receiver = linker.receiver_of(base).unwrap();
    assert_eq!(linker.receiver_of(alias), Ok(base_receiver));
    assert_eq!(
        linker.receiver_of(bad),
        Err(LinkError::Incomplete(base_receiver))
    );
    assert!(linker.receiver_of(good).is_ok());
    assert_eq!(
        linker.receiver_of(parent),
        Err(LinkError::Incomplete(base_receiver))
    );
}

/// Selecting a forwarded module follows the anchored provider and checks the matched child.
#[test]
fn module_operands_follow_anchored_forwarders() {
    let (mut linker, scope, mut names) = fixture(
        "{ module needs = { module api : {} }, module provider = { module api = {} },
           module linked = needs using (needs using provider), module via = linked::api,
           module original = provider::api, module bad = needs using { module api = { n : Num } } }"
    );
    let [via, original, bad] = ["via", "original", "bad"]
        .map(|name| sibling(&linker, scope, ModuleName::new(names.intern(name))));
    let target = linker.receiver_of(original).unwrap();
    assert_eq!(linker.receiver_of(via), Ok(target));
    assert!(matches!(
        linker.receiver_of(bad),
        Err(LinkError::Incomplete(_))
    ));
}
