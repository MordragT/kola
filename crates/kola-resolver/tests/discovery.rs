use std::sync::Arc;

use camino::Utf8PathBuf;
use kola_interner::StrInterner;
use kola_print::{PrintOptions, bumpalo::Bump};
use kola_relations::TotalRelation;
use kola_resolver::metadata::ResolvedValue;
use kola_resolver::prelude::resolve;
use kola_resolver::symbol::ValueSym;
use kola_span::{Report, SourceManager, io::MockFileSystem};
use kola_syntax::lexer::try_tokenize;
use kola_syntax::parser::{ParseInput, parse};
use kola_tree::node::{ModuleName, ValueName};
use kola_tree::source::TreeMap;

fn compile_source(text: &str) -> (kola_resolver::db::Db, StrInterner, Report) {
    let path = Utf8PathBuf::from("test.kl");
    let mut fs = MockFileSystem::new();
    fs.add_file(path.clone(), text.to_owned());

    let mut sources = SourceManager::new(Arc::new(fs));
    let mut interner = StrInterner::default();
    let mut report = Report::new();

    let output = try_tokenize(&mut sources, path.as_path()).unwrap();
    let source_id = output.root_id;
    let tokens = output.token_map[&source_id].clone();
    let output = parse(
        ParseInput::new(source_id, tokens, &mut interner),
        &mut report,
    );

    let trees = output.tree.expect("parse produced no tree");
    assert!(report.is_empty(), "{report:?}");

    let mut tree_map = TreeMap::new();
    tree_map.insert(source_id, trees);

    let arena = Bump::new();
    let db = resolve(
        sources,
        tree_map,
        &arena,
        &mut interner,
        &mut report,
        PrintOptions::default(),
    )
    .unwrap();

    (db, interner, report)
}

fn resolve_source(text: &str) -> (kola_resolver::db::Db, StrInterner) {
    let (db, interner, report) = compile_source(text);
    assert!(report.is_empty(), "{report:?}");
    (db, interner)
}

#[test]
fn same_module_forward_reference_resolves() {
    let (db, mut interner) = resolve_source(
        "{
            a = b,
            b = 1,
            main = a,
        }",
    );

    let root = db.module(db.root);
    for name in ["a", "b", "main"] {
        let key = ValueName::new(interner.intern(name));
        assert!(
            root.members()
                .public
                .definitions
                .values
                .definition(key)
                .is_some(),
            "missing surface entry for {name}"
        );
    }
}

#[test]
fn value_order_carries_matching_symbol_and_bind() {
    let (db, _) = resolve_source(
        "{
            a = 1,
            b = 2,
            main = a,
        }",
    );

    let root = db.module(db.root);
    let tree = root.tree().expect("source module has no tree");

    assert_eq!(root.value_order().len(), 3);

    for entry in root.value_order() {
        let sym: &ValueSym = root.nodes().get_unchecked(entry.id);
        assert_eq!(*sym, entry.sym);
        assert!(tree.get(entry.id).value.is_some());
    }
}

#[test]
fn unresolved_unqualified_value_reports_during_discovery() {
    let (_, _, report) = compile_source("{ a = missing }");
    assert!(!report.is_empty());
}

#[test]
fn abstract_value_in_submodule_is_an_obligation() {
    let (db, mut interner) = resolve_source(
        "{
            module inner = {
                abstract : Num,
                defined = 1,
            },
            main = 1,
        }",
    );

    let root = db.module(db.root);
    let inner_key = ModuleName::new(interner.intern("inner"));
    let inner_def = root
        .members()
        .public
        .definitions
        .modules
        .definition(inner_key)
        .expect("missing inner module definition");
    let inner_sym = inner_def.sym;

    let inner = db.module(inner_sym);
    let abstract_key = ValueName::new(interner.intern("abstract"));
    let defined_key = ValueName::new(interner.intern("defined"));

    assert!(
        inner
            .members()
            .public
            .definitions
            .values
            .definition(defined_key)
            .is_some()
    );
    assert!(
        inner
            .members()
            .public
            .definitions
            .values
            .definition(abstract_key)
            .is_none()
    );
    assert!(
        inner
            .members()
            .public
            .obligations
            .values
            .obligation(abstract_key)
            .is_some()
    );
    assert_eq!(inner.members().outstanding_values().count(), 1);
}

#[test]
fn using_supplies_only_outstanding_members() {
    let (db, mut interner) = resolve_source(
        "{
            module service = {
                port : Num,
                url = \"http://localhost\",
            },
            module configured = service using { port = 8080, host = \"localhost\" },
            main = 1,
        }",
    );

    let root = db.module(db.root);
    let configured_key = ModuleName::new(interner.intern("configured"));
    let configured_sym = root
        .members()
        .public
        .definitions
        .modules
        .definition(configured_key)
        .expect("missing configured module")
        .sym;

    let configured = db.module(configured_sym);
    let port = ValueName::new(interner.intern("port"));
    let url = ValueName::new(interner.intern("url"));
    let host = ValueName::new(interner.intern("host"));

    assert!(
        configured
            .members()
            .public
            .definitions
            .values
            .definition(port)
            .is_some()
    );
    assert!(
        configured
            .members()
            .public
            .definitions
            .values
            .definition(url)
            .is_some()
    );
    assert!(
        configured
            .members()
            .public
            .definitions
            .values
            .definition(host)
            .is_none()
    );
    assert!(
        configured
            .members()
            .public
            .obligations
            .values
            .obligation(port)
            .is_some()
    );
    assert_eq!(configured.members().outstanding_values().count(), 0);
}

#[test]
fn over_prefers_left_and_unions_both_sides() {
    let (db, mut interner) = resolve_source(
        "{
            module a = { x = 1, y = 2 },
            module b = { x = 3, z = 4 },
            module c = a over b,
            main = 1,
        }",
    );

    let root = db.module(db.root);
    let c_key = ModuleName::new(interner.intern("c"));
    let c_sym = root
        .members()
        .public
        .definitions
        .modules
        .definition(c_key)
        .expect("missing composed module")
        .sym;
    let c = db.module(c_sym);

    for name in ["x", "y", "z"] {
        let key = ValueName::new(interner.intern(name));
        assert!(
            c.members()
                .public
                .definitions
                .values
                .definition(key)
                .is_some(),
            "missing {name} in composed module"
        );
    }

    assert_eq!(c.members().outstanding_values().count(), 0);
}

#[test]
fn with_unions_compatible_members() {
    let (db, mut interner) = resolve_source(
        "{
            module a = { x = 1 },
            module b = { y = 2 },
            module c = a with b,
            main = 1,
        }",
    );

    let root = db.module(db.root);
    let c_key = ModuleName::new(interner.intern("c"));
    let c_sym = root
        .members()
        .public
        .definitions
        .modules
        .definition(c_key)
        .expect("missing composed module")
        .sym;
    let c = db.module(c_sym);

    for name in ["x", "y"] {
        let key = ValueName::new(interner.intern(name));
        assert!(
            c.members()
                .public
                .definitions
                .values
                .definition(key)
                .is_some(),
            "missing {name} in composed module"
        );
    }
}

#[test]
fn with_rejects_competing_definitions() {
    let (_, _, report) = compile_source(
        "{
            module a = { x = 1 },
            module b = { x = 2 },
            module c = a with b,
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn private_members_are_recorded_in_private_scope() {
    let (db, mut interner) = resolve_source(
        "{
            module inner = {
                private x = 1,
                visible = 2,
            },
            main = 1,
        }",
    );

    let root = db.module(db.root);
    let inner_key = ModuleName::new(interner.intern("inner"));
    let inner_sym = root
        .members()
        .public
        .definitions
        .modules
        .definition(inner_key)
        .expect("missing inner module")
        .sym;
    let inner = db.module(inner_sym);
    let private_key = ValueName::new(interner.intern("x"));
    let visible_key = ValueName::new(interner.intern("visible"));

    assert!(
        inner
            .members()
            .private
            .values
            .definition(private_key)
            .is_some()
    );
    assert!(
        inner
            .members()
            .public
            .definitions
            .values
            .definition(private_key)
            .is_none()
    );
    assert!(
        inner
            .members()
            .public
            .definitions
            .values
            .definition(visible_key)
            .is_some()
    );
}

#[test]
fn duplicate_value_binding_reports_collision() {
    let (_, _, report) = compile_source(
        "{
            x = 1,
            x = 2,
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn private_module_path_reports_not_exported() {
    let (_, _, report) = compile_source(
        "{
            module outer = {
                private module hidden = { x = 1 },
                visible = 1,
            },
            main = outer::hidden::x,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn entry_module_outstanding_member_reports() {
    let (_, _, report) = compile_source(
        "{
            required : Num,
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn external_selection_of_incomplete_module_reports() {
    let (_, _, report) = compile_source(
        "{
            module open = {
                port : Num,
                value = 1,
            },
            main = open::value,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn using_incomplete_provider_reports() {
    let (_, _, report) = compile_source(
        "{
            module app = { port : Num },
            module provider = { other : Num },
            module configured = app using provider,
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn module_alias_resolves_to_target_symbol() {
    let (db, mut interner) = resolve_source(
        "{
            module inner = { x = 1 },
            module alias = inner,
            main = alias::x,
        }",
    );

    let root = db.module(db.root);
    let inner_key = ModuleName::new(interner.intern("inner"));
    let alias_key = ModuleName::new(interner.intern("alias"));
    let inner = root
        .members()
        .public
        .definitions
        .modules
        .definition(inner_key)
        .expect("missing inner module");
    let alias = root
        .members()
        .public
        .definitions
        .modules
        .definition(alias_key)
        .expect("missing alias module");

    assert_eq!(alias.sym, inner.sym);
}

#[test]
fn module_alias_through_composed_module_resolves() {
    resolve_source(
        "{
            module a = { x = 1 },
            module b = { y = 2 },
            module composed = a with b,
            module alias = composed,
            main = alias::x,
        }",
    );
}

#[test]
fn module_alias_chain_resolves() {
    resolve_source(
        "{
            module inner = { x = 1 },
            module first = inner,
            module second = first,
            main = second::x,
        }",
    );
}

#[test]
fn module_alias_cycle_reports() {
    let (_, _, report) = compile_source(
        "{
            module a = b,
            module b = a,
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn module_alias_collision_reports() {
    let (_, _, report) = compile_source(
        "{
            module a = { x = 1 },
            module a = x,
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn super_path_resolves_to_lexical_parent() {
    resolve_source(
        "{
            x = 1,
            module child = { main = super::x },
        }",
    );
}

#[test]
fn nested_super_path_resolves() {
    resolve_source(
        "{
            x = 1,
            module outer = {
                module inner = { main = super::super::x },
            },
        }",
    );
}

#[test]
fn module_alias_can_use_super_path() {
    resolve_source(
        "{
            module inner = { value = 1 },
            module child = {
                module alias = super::inner,
                main = alias::value,
            },
        }",
    );
}

#[test]
fn super_at_root_reports() {
    let (_, _, report) = compile_source(
        "{
            main = super::x,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn super_selecting_incomplete_parent_reports() {
    let (_, _, report) = compile_source(
        "{
            required : Num,
            module child = { main = super::required },
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn super_path_in_type_annotation_resolves() {
    resolve_source(
        "{
            type T = Num,
            module child = { value : super::T = 1 },
        }",
    );
}

#[test]
fn module_binding_named_super_reports() {
    let (_, _, report) = compile_source(
        "{
            module super = {},
            main = 1,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn super_after_module_path_resolves() {
    resolve_source(
        "{
            x = 1,
            module a = {},
            main = a::super::x,
        }",
    );
}

#[test]
fn super_after_composed_module_reports() {
    let (_, _, report) = compile_source(
        "{
            module a = { x = 1 } with { y = 2 },
            main = a::super::x,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn qualified_member_resolves_to_target_symbol() {
    let (db, _) = resolve_source(
        "{
            module inner = { x = 1 },
            main = inner::x,
        }",
    );

    let root = db.module(db.root);
    let rows = root.nodes().qualified_exprs.rows().collect::<Vec<_>>();

    assert_eq!(rows.len(), 1);
    assert!(matches!(rows[0].1, ResolvedValue::Reference(_)));
}

#[test]
fn missing_qualified_member_reports_during_resolution() {
    let (_, _, report) = compile_source(
        "{
            module inner = { x = 1 },
            main = inner::missing,
        }",
    );

    assert!(!report.is_empty());
}

#[test]
fn private_qualified_member_reports_during_resolution() {
    let (_, _, report) = compile_source(
        "{
            module inner = { private x = 1 },
            main = inner::x,
        }",
    );

    assert!(!report.is_empty());
}
