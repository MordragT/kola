//! Exercise normalization and execution through the linked program.

use std::sync::Arc;

use camino::Utf8PathBuf;
use kola_binder::Binder;
use kola_builtins::BuiltinLexicon;
use kola_interner::StrInterner;
use kola_linker::Linker;
use kola_lowerer::module::lower;
use kola_machine::machine::{Ctx, Machine};
use kola_runtime::{heap::Heap, value::Value};
use kola_span::{Report, SourceManager, io::MockFileSystem};
use kola_syntax::{
    lexer::try_tokenize,
    parser::{ParseInput, parse},
};
use kola_tree::source::TreeMap;
use kola_typer::driver::type_check;

/// Run a checked fixture through the same phases as the executable driver.
fn run(source: &str) -> Value {
    let path = Utf8PathBuf::from("test.kl");
    let mut fs = MockFileSystem::new();
    fs.add_file(path.clone(), source.to_owned());
    let mut sources = SourceManager::new(Arc::new(fs));
    let tokens = try_tokenize(&mut sources, &path).expect("fixture tokenizes");
    let mut names = StrInterner::default();
    let lexicon = BuiltinLexicon::new(&mut names);
    let mut report = Report::new();
    let mut trees = TreeMap::new();
    for (id, tokens) in tokens.token_map {
        let parsed = parse(ParseInput::new(id, tokens, &mut names), &mut report);
        assert!(report.is_empty(), "{report:?}");
        assert!(parsed.recovered.is_empty(), "{:?}", parsed.recovered);
        trees.insert(id, parsed.tree.expect("fixture parses"));
    }

    let bound = Binder::new(trees, &names).bind().expect("fixture binds");
    let linked = Linker::new(bound)
        .expect("receiver construction")
        .resolve(tokens.root_id)
        .expect("closed entry point");
    type_check(&linked, &mut names, &lexicon, &mut report);
    assert!(report.is_empty(), "{report:?}");

    let program = lower(&linked).expect("fixture has a public main");
    let mut machine = Machine::new(Ctx::new(program.ir, lexicon, "/"));
    machine.run(&mut Heap::new(names)).expect("fixture runs")
}

/// Two instances of the same helper read through different merged children.
#[test]
fn runs_contextual_helpers_and_deep_forwarders() {
    let result = run("{ module client = {
               module store = { item : Num },
               private helper = fn extra => let offset = extra in store::item + offset,
               run = (helper 1)
           },
           module provider = { module store = { seed = 40, item = seed + 1 } },
           module first = client using provider,
           module second = client using { module store = { item = 5 } },
           main = first::run + second::run }");
    assert_eq!(result, Value::Num(48.0));
}

/// A module-qualified record still goes through every field in its suffix.
#[test]
fn follows_record_suffixes_after_module_selection() {
    let result = run("{ module m = { value = { a = { b = 42 } } }, main = m::value.a.b }");
    assert_eq!(result, Value::Num(42.0));
}

/// Open code outside the entry point's dependency closure is still type-checked.
#[test]
fn lowers_only_the_runtime_dependencies_of_main() {
    let result = run("{ module unused = { required : Num, helper = required }, main = 42 }");
    assert_eq!(result, Value::Num(42.0));
}

/// Parameters, let bindings, and patterns use their own introducing name tokens.
#[test]
fn lowers_lexical_bindings_and_record_patterns() {
    let result = run("{ main = let n = 1 in
            ((fn n => let record = { field = n } in case record | { field } => field) 42) }");
    assert_eq!(result, Value::Num(42.0));
}

/// Qualified type witnesses keep an opaque identity for the linked type.
#[test]
fn lowers_linked_type_witnesses() {
    let result = run("{ module m = { type Item = Num }, main = @m::Item }");
    assert!(matches!(result, Value::Witness(_)));
}
