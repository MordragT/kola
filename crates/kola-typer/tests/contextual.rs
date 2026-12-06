//! Exercise contextual type checking through parsing, binding, and linking.

use camino::Utf8PathBuf;
use kola_binder::Binder;
use kola_builtins::BuiltinLexicon;
use kola_interner::StrInterner;
use kola_linker::{Linker, Origin, Receiver, ResolvedProgram, Root};
use kola_span::{Report, SourceManager, io::MockFileSystem};
use kola_syntax::{
    lexer::try_tokenize,
    parser::{ParseInput, parse},
};
use kola_tree::{
    node::{Bind, ModuleName, ValueName},
    prelude::*,
};
use kola_typer::driver::type_check;
use kola_types::types::{MonoType, PolyType};
use std::sync::Arc;

/// Build the same source definitions with an optional annotation inherited by the override.
fn program(annotation: &str, replacement: &str) -> (ResolvedProgram, StrInterner, BuiltinLexicon) {
    link(&format!(
        "{{ module base = {{ x = 1, private helper = x, result {annotation} = helper }},
            module changed = {{ x = {replacement} }} over base }}"
    ))
}

/// Parse, bind, and structurally validate a source fixture.
fn link(source: &str) -> (ResolvedProgram, StrInterner, BuiltinLexicon) {
    let path = Utf8PathBuf::from("test.kl");
    let mut fs = MockFileSystem::new();
    fs.add_file(path.clone(), source.to_owned());
    let mut sources = SourceManager::new(Arc::new(fs));
    let lexer = try_tokenize(&mut sources, &path).unwrap();
    let file = lexer.root_id;
    let mut names = StrInterner::default();
    let lexicon = BuiltinLexicon::new(&mut names);
    let mut report = Report::new();
    let mut trees = TreeMap::new();
    for (id, tokens) in lexer.token_map {
        let parsed = parse(ParseInput::new(id, tokens, &mut names), &mut report);
        assert!(report.is_empty(), "{report:?}");
        trees.insert(id, parsed.tree.unwrap());
    }
    let bound = Binder::new(trees, &names).bind().unwrap();
    (
        Linker::new(bound).unwrap().resolve(file).unwrap(),
        names,
        lexicon,
    )
}

/// The helper's one source node has two independently stored inferred types.
#[test]
fn inherited_helper_gets_one_type_per_receiver() {
    let (program, mut names, lexicon) = program("", r#""text""#);
    let mut report = Report::new();
    let checked = type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
    let helper = ValueName::new(names.lookup("helper").unwrap());
    let helpers: Vec<_> = checked
        .iter()
        .filter_map(|(definition, nodes)| {
            let Origin::Written(site) = definition.origin else {
                return None;
            };
            let Bind::Value(id) = site.node else {
                return None;
            };
            let tree = program.bound().tree(site.tree);
            if *tree.get(tree.get(id).name) != helper {
                return None;
            }
            let annotated = nodes.get_unchecked::<_, PolyType>(id).to_mono().unwrap();
            let scheme = checked.scheme(definition).unwrap().to_mono().unwrap();
            assert_eq!(annotated, scheme);
            Some((site, scheme))
        })
        .collect();
    let [(base_site, base_type), (changed_site, changed_type)] = helpers.as_slice() else {
        panic!("expected exactly two instances of helper");
    };
    assert_eq!(base_site, changed_site);
    assert_eq!(base_type, &MonoType::NUM);
    assert_eq!(changed_type, &MonoType::STR);
}

/// The override's helper type conflicts with the annotation on the inherited result.
#[test]
fn inherited_annotation_is_checked_in_the_effective_receiver() {
    let (program, mut names, lexicon) = program(": Num", r#""text""#);
    let mut report = Report::new();
    let checked = type_check(&program, &mut names, &lexicon, &mut report);
    assert!(
        !report.is_empty(),
        "expected the inherited Num annotation to reject Str"
    );
    let entry = program
        .bound()
        .root(report.diagnostics[0].loc.path)
        .unwrap();
    let changed = program.bound().module(entry).unwrap().declarations.modules
        [&ModuleName::new(names.lookup("changed").unwrap())]
        .declaration;
    let expr = program.bound().module_value(entry.site(changed));
    let receiver = program.linker.receiver_of(expr).unwrap();
    let key = ValueName::new(names.lookup("result").unwrap()).into();
    let definition = program.winner(receiver, key).unwrap();
    let Origin::Written(site) = definition.origin else {
        panic!("expected an inherited value")
    };
    let Bind::Value(id) = site.node else {
        panic!("expected a value binding")
    };
    assert_eq!(
        report.diagnostics[0].loc,
        *program.bound().tree(site.tree).get_span(id),
    );
    assert!(checked.nodes(definition).is_none());
}

/// The same inherited annotation accepts an override with a compatible type.
#[test]
fn inherited_annotation_accepts_a_compatible_override() {
    let (program, mut names, lexicon) = program(": Num", "2");
    let mut report = Report::new();
    let checked = type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
    let result = ValueName::new(names.lookup("result").unwrap());
    let instances = checked
        .iter()
        .filter(|(def, _)| {
            let Origin::Written(site) = def.origin else {
                return false;
            };
            let Bind::Value(id) = site.node else {
                return false;
            };
            let tree = program.bound().tree(site.tree);
            *tree.get(tree.get(id).name) == result
        })
        .count();
    assert_eq!(instances, 2);
}

/// Resolve a named module from the fixture's entry surface.
fn named_receiver(program: &ResolvedProgram, names: &StrInterner, name: &str) -> Receiver {
    let key = ModuleName::new(names.lookup(name).unwrap());
    let winner = program.winner(program.entry, key.into()).unwrap();
    let Origin::Written(site) = winner.origin else {
        panic!("expected written module")
    };
    let Bind::Module(id) = site.node else {
        panic!("expected module binding")
    };
    let expr = program.bound().module_value(site.tree.site(id));
    program.linker.receiver_of(expr).unwrap()
}

/// The open source reads its promise and the filled receiver reads the winner.
#[test]
fn value_requirement_supports_an_open_source_and_a_filled_receiver() {
    let (program, mut names, lexicon) = link(
        "{ module api = { required : Num, answer = required },
           module ready = api with { required = 1 },
           result = ready::answer }",
    );
    let mut report = Report::new();
    let typed = type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
    let api = named_receiver(&program, &names, "api");
    let ready = named_receiver(&program, &names, "ready");
    let required = ValueName::new(names.lookup("required").unwrap()).into();
    let answer = ValueName::new(names.lookup("answer").unwrap()).into();
    let root = Root {
        receiver: api,
        key: required,
    };
    assert!(program.checked_members().any(|member| member == root));
    assert_eq!(typed.assumption(root), Some(&MonoType::NUM));
    assert_eq!(
        typed.assumption(Root {
            receiver: ready,
            key: required
        }),
        None
    );
    for receiver in [api, ready] {
        let winner = program.winner(receiver, answer).unwrap();
        assert_eq!(
            typed.scheme(winner).unwrap().as_mono().unwrap(),
            &MonoType::NUM
        );
    }
}

/// Interpret the same contract against the alias winner in each receiver.
#[test]
fn retained_value_contract_follows_an_overridden_type_alias() {
    let (program, mut names, lexicon) = link(
        "{ module api = { type T = Num, required : T, answer = required },
           module ready = { type T = Str, required = \"text\" } over api,
           result = ready::answer }",
    );
    let mut report = Report::new();
    let typed = type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
    let answer = ValueName::new(names.lookup("answer").unwrap()).into();
    for (name, expected) in [("api", MonoType::NUM), ("ready", MonoType::STR)] {
        let receiver = named_receiver(&program, &names, name);
        let definition = program.winner(receiver, answer).unwrap();
        assert_eq!(
            typed.scheme(definition).unwrap().as_mono().unwrap(),
            &expected
        );
    }
}

/// Every checked winner owes its retained consumer contract, including an unused forwarder.
#[test]
fn rejects_a_wrong_provision_even_when_unused() {
    for composition in [
        "module wrong = api with { required = \"text\" }",
        "module wrong = api using { required = \"text\" }",
    ] {
        let (program, mut names, lexicon) = link(&format!(
            "{{ module api = {{ required : Num, answer = required }}, {composition} }}"
        ));
        let mut report = Report::new();
        type_check(&program, &mut names, &lexicon, &mut report);
        let [diagnostic] = report.diagnostics.as_slice() else {
            panic!("expected one conformance diagnostic: {report:?}");
        };
        assert!(
            diagnostic
                .notes
                .iter()
                .any(|note| note.contains("winning value")),
            "{report:?}"
        );
    }
}

/// The contract family must agree while the member remains open.
#[test]
fn rejects_incompatible_contracts_without_a_winner() {
    let (program, mut names, lexicon) =
        link("{ module api = { required : Num } with { required : Str } }");
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    let [diagnostic] = report.diagnostics.as_slice() else {
        panic!("expected one conflicting-contract diagnostic: {report:?}");
    };
    assert!(
        diagnostic
            .notes
            .iter()
            .any(|note| note.contains("contracts disagree"))
    );
    assert_eq!(diagnostic.trace.len(), 1);
}

/// An annotation-only private binding has no public contract to prepare.
#[test]
fn diagnoses_value_without_a_prepared_contract() {
    let (program, mut names, lexicon) = link("{ private required : Num }");
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    let [diagnostic] = report.diagnostics.as_slice() else {
        panic!("expected one missing-contract diagnostic: {report:?}");
    };
    assert_eq!(
        diagnostic.message,
        "Value obligation has no checked contract"
    );
}

/// A polymorphic provider can specialize to a closed promise without losing its public scheme.
#[test]
fn checks_a_monomorphic_contract_against_a_polymorphic_winner() {
    let (program, mut names, lexicon) = link(
        "{ module api = { xs : List Num },
           module ready = api using { xs = [] },
           result = ready::xs }",
    );
    let mut report = Report::new();
    let typed = type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
    let ready = named_receiver(&program, &names, "ready");
    let xs = ValueName::new(names.lookup("xs").unwrap()).into();
    assert_eq!(
        typed
            .scheme(program.winner(ready, xs).unwrap())
            .unwrap()
            .forall
            .len(),
        1
    );
}

/// A quantified promise gets an explicit diagnostic until rigid conformance is available.
#[test]
fn rejects_quantified_contracts_in_the_monomorphic_slice() {
    let (program, mut names, lexicon) = link("{ module api = { f : forall a . a -> a } }");
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    assert_eq!(
        report.diagnostics[0].message,
        "Value contracts must be closed monotypes in this typing pass"
    );
}

/// Matching the monomorphic shape also has to satisfy any classes on the instance.
#[test]
fn rejects_a_contract_that_violates_the_winners_type_class() {
    let source = "{ module api = { check : Bool -> Bool },
                    module provided = api with { check = fn x => x < x } }";
    let (program, mut names, lexicon) = link(source);
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    let [diagnostic] = report.diagnostics.as_slice() else {
        panic!("expected a class constraint diagnostic: {report:?}");
    };
    assert!(diagnostic.message.contains("comparable"), "{report:?}");
    let span = diagnostic.loc.span();
    assert_eq!(&source[span.start..span.end], "<");
    let [(_, contract)] = diagnostic.trace.as_slice() else {
        panic!("expected a trace to the retained contract: {diagnostic:?}");
    };
    let span = contract.span();
    assert_eq!(&source[span.start..span.end], "Bool -> Bool");
    assert!(
        diagnostic
            .notes
            .iter()
            .any(|note| note.contains("retained contract"))
    );
}

/// Specializing a read preserves the source of a deferred class constraint.
#[test]
fn instantiated_class_error_points_to_the_original_operator() {
    let source = "{ check = fn x => x < x, rejected = (check true) }";
    let (program, mut names, lexicon) = link(source);
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    let [diagnostic] = report.diagnostics.as_slice() else {
        panic!("expected one class constraint diagnostic: {report:?}");
    };
    assert!(diagnostic.message.contains("comparable"), "{report:?}");
    let span = diagnostic.loc.span();
    assert_eq!(&source[span.start..span.end], "<");
}

/// An open child supplies a typed assumption. After linking, the same inherited
/// body reads a checked provision through its generated child receiver.
#[test]
fn nested_value_assumptions_survive_deep_linking() {
    for op in ["with", "using"] {
        let (program, mut names, lexicon) = link(&format!(
            "{{ module client = {{ module child = {{ n : Num }}, answer = child::n }},
                module ready = client {op} {{ module child = {{ n = 1 }} }},
                main = ready::answer }}"
        ));
        let mut report = Report::new();
        let typed = type_check(&program, &mut names, &lexicon, &mut report);
        assert!(report.is_empty(), "{op}: {report:?}");
        for name in ["client", "ready"] {
            let receiver = named_receiver(&program, &names, name);
            let key = ValueName::new(names.lookup("answer").unwrap()).into();
            let definition = program.winner(receiver, key).unwrap();
            assert_eq!(
                typed.scheme(definition).unwrap().as_mono().unwrap(),
                &MonoType::NUM
            );
        }
    }
}

/// A generated child is checked as part of a named composition even if its
/// provision is unused by every other definition.
#[test]
fn unused_deep_provision_must_meet_its_contract() {
    let (program, mut names, lexicon) = link(
        r#"{ module client = { module child = { n : Num } },
             module ready = client using { module child = { n = "wrong" } },
             main = 0 }"#,
    );
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    assert!(
        !report.is_empty(),
        "expected the generated child's contract to be checked"
    );
}

/// Reopening a contract in a generated child preserves its original lexical parent.
#[test]
fn generated_children_preserve_lexical_super_in_contracts() {
    let (program, mut names, lexicon) = link(
        "{ module base = { type T = Num, module child = { n : super::T } },
           module ready = ({ type T = Str } over base) with { module child = { n = 1 } },
           main = ready::child::n }",
    );
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
}

/// The comparison prelude supplies a nested value contract through deep using.
#[test]
fn comparison_prelude_uses_nested_value_requirements() {
    let (program, mut names, lexicon) = link(include_str!("../../../prelude/prelude/cmp.kl"));
    let mut report = Report::new();
    type_check(&program, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");
}
