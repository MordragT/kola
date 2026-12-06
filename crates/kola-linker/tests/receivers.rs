//! Exercise the implemented sketch through the parser, binder and linker.

mod common;

use common::{bind, build_linker, module_expr_site};
use kola_linker::*;
use kola_tree::node::*;

/// The inherited private helper keeps its origin. Opening its public read
/// selects a different declaration under the override, using the same occurrence ID.
#[test]
fn inherited_private_helper_carries_the_receiver() {
    let (linker, entry, mut names) = build_linker(
        "{
        module dev = { x = 2 } over { run = helper, private helper = x, x = 1 }
    }",
    );
    let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern("dev")));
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
    let (linker, entry, mut names) = build_linker(
        "{
        module app = ({ x : Num } with { x : Num, y : Num }) using { x = 1, extra = 2 }
    }",
    );
    let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern("app")));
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

/// A conflicting union fails during construction, before a linker can answer queries.
#[test]
fn construction_reports_conflicts() {
    let (bound, _, _) = bind("{ module bad = { x = 1 } with { x = 1 } }", &[]);
    assert!(matches!(
        Linker::new(bound),
        Err(LinkError::Source(SourceLinkError::Conflict { .. }))
    ));
}

/// Unmatched requirements in the provider leave an empty consumer complete.
#[test]
fn using_accepts_an_open_provider() {
    let (linker, entry, mut names) = build_linker("{ module app = {} using { x : Num } }");
    let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern("app")));
    let receiver = linker.receiver_of(expr).unwrap();
    assert_eq!(linker.surface(receiver).unwrap().members().count(), 0);
    linker.resolve(entry.file).unwrap();
}

/// Building a literal surface from headers preserves each namespace and its written form.
#[test]
fn literal_headers_distinguish_requirements_and_hide_private_names() {
    let (linker, entry, mut names) = build_linker(
        "{ module app = { backend = 1, module backend = {}, need : Num,
                          type T = Num, private helper = 2 } }",
    );
    let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern("app")));
    let receiver = linker.receiver_of(expr).unwrap();
    let surface = linker.surface(receiver).unwrap();
    let shared = names.intern("backend");
    let required = AnyName::Value(ValueName::new(names.intern("need")));
    assert!(surface.outstanding().eq([required]));
    assert_eq!(surface.member(required).unwrap().obligations.len(), 1);
    assert_eq!(surface.members().count(), 4);

    for key in [
        AnyName::Value(ValueName::new(shared)),
        AnyName::Type(TypeName::new(names.intern("T"))),
        AnyName::Module(ModuleName::new(shared)),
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
    let (linker, entry, mut names) = build_linker(
        "{ module base = {}, module mix = base with {}, module left = mix,
           module right = mix, module app = left with right }",
    );
    let [base, mix, left, right, app] = ["base", "mix", "left", "right", "app"]
        .map(|name| module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name))));
    let app_receiver = linker.receiver_of(app).unwrap();
    let mix_receiver = linker.receiver_of(mix).unwrap();
    assert_ne!(app_receiver, mix_receiver);
    assert_ne!(mix_receiver, linker.receiver_of(base).unwrap());
    assert_eq!(linker.receiver_of(left), Ok(mix_receiver));
    assert_eq!(linker.receiver_of(right), Ok(mix_receiver));

    let root = Receiver::Literal(entry);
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

/// The construction error contains only the two aliases in the active cycle.
#[test]
fn alias_cycles_report_the_closed_path() {
    let (bound, entry, mut names) = bind(
        "{ module start = a, module a = b, module b = a, module independent = {} }",
        &[],
    );
    let [a, b] =
        ["a", "b"].map(|name| module_expr_site(&bound, entry, ModuleName::new(names.intern(name))));
    let Err(LinkError::Source(SourceLinkError::ModuleCycle { path, .. })) = Linker::new(bound)
    else {
        panic!("expected alias cycle during construction");
    };
    assert!(path == [a, b, a] || path == [b, a, b], "{path:?}");
}

/// Selecting a provided child works in an open literal and preserves its lexical parent.
#[test]
fn qualified_operands_follow_child_and_lexical_parent() {
    let (linker, entry, mut names) = build_linker(
        "{ module base = { x : Num, module child = {} }, module alias = base,
           module child = alias::child, module ready = base with { x = 1 },
           module good = ready::child, module parent = ready::child::super }",
    );
    let [base, alias, child, good, parent] = ["base", "alias", "child", "good", "parent"]
        .map(|name| module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name))));
    let base_receiver = linker.receiver_of(base).unwrap();
    assert_eq!(linker.receiver_of(alias), Ok(base_receiver));
    assert_eq!(
        linker.receiver_of(child).unwrap(),
        linker.receiver_of(good).unwrap()
    );
    assert_eq!(linker.receiver_of(parent), Ok(base_receiver));
}

/// A missing operand segment identifies the written selection.
#[test]
fn operand_error_locates_the_absent_member() {
    let (bound, entry, mut names) = bind(
        "{ module base = { module child = {} }, module selected = base::absent }",
        &[],
    );
    let expr = module_expr_site(&bound, entry, ModuleName::new(names.intern("base")));
    let kola_binder::BoundModuleExpr::Literal(tree) = bound.module_expr(expr) else {
        panic!("expected literal base");
    };
    let receiver = Receiver::Literal(tree);
    let key = AnyName::Module(ModuleName::new(names.intern("absent")));
    let operand = module_expr_site(&bound, entry, ModuleName::new(names.intern("selected")));
    let kola_binder::BoundModuleExpr::Path(path) = bound.module_expr(operand) else {
        panic!("expected a path operand");
    };
    let at = At::Segment { path, index: 1 };
    assert!(matches!(
        Linker::new(bound).err(),
        Some(LinkError::Source(SourceLinkError::SelectsMissing {
            at: actual_at, receiver: actual_receiver, key: actual_key, ..
        })) if (actual_at, actual_receiver, actual_key) == (at, receiver, key)
    ));
}
