//! Recursive composition through the parser, binder, receiver builder, and checker.

mod common;

use common::{bind, build_linker, module_expr_site};
use kola_linker::{
    At, LinkError, Linker, ModuleMember, Origin, Part, Receiver, SourceLinkError, Target,
};
use kola_tree::node::{ModuleName, ValueName};

/// The body can read an open grandchild in its source receiver. Its inherited
/// instance reads the fulfilled member in the grandchild constructed by the merge.
#[test]
fn with_reopens_inherited_code_in_the_merged_children() {
    let (linker, entry, mut names) = build_linker(
        "{ module client = {
               module store = { module io = { n : Num, read = helper, private helper = n } },
               run = store::io::read
           },
           module app = client with { module store = { module io = { n = 1, extra = 2 } } },
           module io = app::store::io,
           main = app::run + io::extra }",
    );
    let [client, app, io] = ["client", "app", "io"].map(|name| {
        let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name)));
        linker.receiver_of(expr).unwrap()
    });
    let store = ModuleName::new(names.intern("store"));
    let [run, read, n, extra] =
        ["run", "read", "n", "extra"].map(|name| ValueName::new(names.intern(name)).into());
    let Ok(ModuleMember::Contained(store @ Receiver::Nested { .. })) =
        linker.module_member(app, store)
    else {
        panic!("expected a contained, generated store");
    };
    assert!(matches!(io, Receiver::Nested { .. }));
    let io_name = ModuleName::new(names.intern("io"));
    assert_eq!(
        linker.module_member(store, io_name),
        Ok(ModuleMember::Contained(io))
    );
    assert_eq!(
        linker.module_member(Receiver::Literal(entry), io_name),
        Ok(ModuleMember::Anchored(io)),
    );

    let program = linker.resolve(entry.file).unwrap();
    let original = program.winner(client, run).unwrap();
    let inherited = program.winner(app, run).unwrap();
    assert_eq!(original.origin, inherited.origin);
    let get_read = |definition| {
        let [(_, Target::Definition(target))] =
            program.reads(definition, Part::Implementation).unwrap()
        else {
            panic!("expected a read of the written grandchild member");
        };
        *target
    };
    let original = get_read(original);
    let inherited = get_read(inherited);
    assert_eq!(original.origin, inherited.origin);
    assert_ne!(original.receiver, inherited.receiver);
    assert_eq!(inherited, program.winner(io, read).unwrap());
    assert_eq!(
        program
            .member(kola_linker::Root {
                receiver: io,
                key: n
            })
            .unwrap()
            .obligations
            .len(),
        1
    );
    assert!(program.winner(io, extra).is_some());
}

/// Each recursive level forwards only matched requirements, retaining the consumer's provisions.
#[test]
fn using_fills_deep_slots_without_importing_extra_names() {
    let (linker, entry, mut names) = build_linker(
        "{ module client = {
               module store = { module io = { n : Num, keep = 0 } },
               run = store::io::n
           },
           module provider = {
               extra = 10, module store = { module extra = {},
                   module io = { helper = 1, n = helper, keep = 2 } }
           },
           module app = client using provider,
           module io = app::store::io, module store = app::store,
           module offered = provider::store::io,
           main = app::run }",
    );
    let [app, store, io, offered] = ["app", "store", "io", "offered"].map(|name| {
        let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name)));
        linker.receiver_of(expr).unwrap()
    });
    let extra = names.intern("extra");
    assert!(
        linker
            .surface(app)
            .unwrap()
            .member(ValueName::new(extra).into())
            .is_none()
    );
    assert!(
        linker
            .surface(store)
            .unwrap()
            .member(ModuleName::new(extra).into())
            .is_none()
    );

    let program = linker.resolve(entry.file).unwrap();
    let key = ValueName::new(names.intern("n")).into();
    assert_eq!(
        program.winner(io, key).unwrap().origin,
        Origin::Forwarded {
            provider: offered,
            key
        },
    );
    assert!(
        program
            .winner(io, ValueName::new(names.intern("helper")).into())
            .is_none()
    );
    let keep = ValueName::new(names.intern("keep")).into();
    assert_ne!(
        program.winner(io, keep).unwrap().origin,
        program.winner(offered, keep).unwrap().origin,
    );
}

/// `over` chooses the whole left child. The right child's provisions cannot fill it.
#[test]
fn over_remains_shallow() {
    let (linker, entry, _) = build_linker(
        "{ module app = { module store = { n : Num }, run = store::n }
                   over { module store = { n = 1 } },
           main = app::run }",
    );
    assert!(matches!(
        linker.resolve(entry.file),
        Err(LinkError::Source(SourceLinkError::SelectsOpenMember {
            at: At::Entry,
            ..
        }))
    ));
}

/// A recursive revisit reports the active pair cycle and its written path.
#[test]
fn deep_recursion_reports_active_pairs_and_child_path() {
    for (expression, steps) in [
        ("a with b", &["peer", "peer"][..]),
        (
            "{ module start = a } with { module start = b }",
            &["start", "peer", "peer"][..],
        ),
    ] {
        let (bound, _, mut names) = bind(
            &format!(
                "{{ module a = {{ module peer = b, x = 1 }},
                    module b = {{ module peer = a, y = 2 }},
                    module m = {expression} }}"
            ),
            &[],
        );
        let Err(LinkError::Source(SourceLinkError::DeepMergeCycle { path, pairs, .. })) =
            Linker::new(bound)
        else {
            panic!("expected a recursive merge cycle");
        };
        let expected: Vec<_> = steps
            .iter()
            .map(|&name| ModuleName::new(names.intern(name)))
            .collect();
        assert_eq!(path, expected);
        let [(a, b), reverse, repeated] = pairs[..] else {
            panic!("expected a two-pair cycle, got {pairs:?}");
        };
        assert_eq!(reverse, (b, a));
        assert_eq!(repeated, (a, b));
    }
}

/// One written merge shares a child across sibling slots with the same operand pair.
#[test]
fn repeats_of_an_operand_pair_share_one_child() {
    let (linker, entry, mut names) = build_linker(
        "{ module a = { x = 1 }, module b = { y = 2 },
           module m = { module p = a, module q = a }
                 with { module p = b, module q = b },
           module first = m::p, module again = m::p, module second = m::q }",
    );
    let [first, again, second] = ["first", "again", "second"].map(|name| {
        let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name)));
        linker.receiver_of(expr).unwrap()
    });
    assert!(matches!(first, Receiver::Nested { .. }));
    assert_eq!(first, again);
    assert_eq!(first, second);
    linker.resolve(entry.file).unwrap();
}

/// Separate written merges each keep their own generated child.
#[test]
fn separate_using_sites_keep_distinct_children() {
    let (linker, entry, mut names) = build_linker(
        "{ module client = { module child = { n : Num } },
           module provider = { module child = { n = 1 } },
           module a = client using provider,
           module b = client using provider,
           module first = a::child, module second = b::child }",
    );
    let [first, second] = ["first", "second"].map(|name| {
        let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name)));
        linker.receiver_of(expr).unwrap()
    });
    assert!(matches!(first, Receiver::Nested { .. }));
    assert!(matches!(second, Receiver::Nested { .. }));
    assert_ne!(first, second);
    assert_eq!(linker.surface(first), linker.surface(second));
    linker.resolve(entry.file).unwrap();
}

/// Incompatible provisions and attempts to take the parent of a generated child
/// identify the composition involved.
#[test]
fn diagnoses_conflicts_and_parent_steps_in_generated_children() {
    let (bound, _, mut names) = bind(
        "{ module m = { module a = { module b = { n = 1 } } }
                 with { module a = { module b = { n = 2 } } } }",
        &[],
    );
    let Err(LinkError::Source(SourceLinkError::NestedConflict { path, conflict, .. })) =
        Linker::new(bound)
    else {
        panic!("expected a nested conflict");
    };
    assert_eq!(
        path,
        ["a", "b"].map(|name| ModuleName::new(names.intern(name)))
    );
    assert!(matches!(*conflict, SourceLinkError::Conflict { .. }));

    let (bound, _, _) = bind(
        "{ module m = { module a = {} } with { module a = {} },
           module parent = m::a::super }",
        &[],
    );
    assert!(matches!(
        Linker::new(bound),
        Err(LinkError::Source(SourceLinkError::SelectsNoLexicalParent {
            receiver: Receiver::Nested { .. },
            ..
        }))
    ));
}

/// An alias to an already-contained child does not change how inherited code
/// opens that child, regardless of union order.
#[test]
fn shared_target_preserves_relative_reads_in_either_union_order() {
    let (linker, entry, mut names) = build_linker(
        "{ module a = { module child = { n : Num }, run = child::n },
           module b = { module child = a::child },
           module ab = a with b, module ba = b with a,
           module consumer = b using a,
           main = 0 }",
    );
    let [a, b, ab, ba, consumer] = ["a", "b", "ab", "ba", "consumer"].map(|name| {
        let expr = module_expr_site(linker.bound(), entry, ModuleName::new(names.intern(name)));
        linker.receiver_of(expr).unwrap()
    });
    let child = ModuleName::new(names.intern("child"));
    let contained = linker.module_member(a, child).unwrap();
    assert!(contained.is_contained());
    let anchored = ModuleMember::Anchored(contained.receiver());
    assert_eq!(linker.module_member(b, child), Ok(anchored));
    assert_eq!(linker.module_member(ab, child), Ok(contained));
    assert_eq!(linker.module_member(ba, child), Ok(contained));
    assert_eq!(linker.module_member(consumer, child), Ok(anchored));
    linker.resolve(entry.file).unwrap();
}

/// An anchored alias in the entry point reports the written selection first.
#[test]
fn alias_selections_still_demand_closure() {
    let (linker, entry, _) = build_linker(
        "{ module client = { module child = { n : Num }, run = child::n },
           module alias = client, main = alias::run }",
    );
    assert!(matches!(
        linker.resolve(entry.file),
        Err(LinkError::Source(SourceLinkError::SelectsOpenMember {
            at: At::Terminal(_),
            ..
        }))
    ));
}
