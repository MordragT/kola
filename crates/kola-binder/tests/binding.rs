//! Exercise the public binder interface using source programs accepted by the parser.

use camino::Utf8PathBuf;
use kola_binder::*;
use kola_interner::StrInterner;
use kola_span::{Report, SourceId, SourceManager, io::MockFileSystem};
use kola_syntax::{
    lexer::try_tokenize,
    parser::{ParseInput, parse},
};
use kola_tree::{node::*, prelude::*};
use std::sync::Arc;

/// Owns the parser outputs and their shared name interner for one in-memory file.
struct Fixture {
    file: SourceId,
    names: StrInterner,
    trees: TreeMap,
}

impl Fixture {
    /// Parse a fixture and fail immediately if it contains syntax errors.
    fn parse(source: &str) -> Self {
        let path = Utf8PathBuf::from("test.kl");
        let mut fs = MockFileSystem::new();
        fs.add_file(path.clone(), source.to_owned());
        let mut sources = SourceManager::new(Arc::new(fs));
        let mut names = StrInterner::default();
        let lexer = try_tokenize(&mut sources, &path).unwrap();
        let file = lexer.root_id;
        let mut report = Report::new();
        let parsed = parse(
            ParseInput::new(file, lexer.token_map[&file].clone(), &mut names),
            &mut report,
        );
        assert!(report.is_empty(), "{report:?}");
        let mut trees = TreeMap::new();
        trees.insert(file, parsed.tree.unwrap());
        Self { file, names, trees }
    }

    /// Bind with the same interner that assigned the tree's name keys.
    fn bind(self) -> Result<BoundProgram, Report> {
        Binder::new(self.trees, &self.names).bind()
    }
}

/// Check each read against the binder in scope at its source occurrence.
#[test]
fn public_private_and_local_shadowing_are_distinct() {
    let fixture =
        Fixture::parse("{ run = helper, private helper = x, f = fn x => let x = x in x, x = 1 }");
    let file = fixture.file;
    let program = fixture.bind().unwrap();
    let source = &program.trees()[&file];
    let tree = source.root_tree();
    let module = program.module(TreeId::new(file, source.root)).unwrap();
    let mut reads =
        RelationIds::<QualifiedExpr>::ids(tree).map(|id| module.value_reference(id).unwrap());
    assert!(
        matches!(reads.next(),Some(BoundValue::Private(site)) if tree.get(tree.get(site.node).vis) == &Vis::Private)
    );
    assert!(matches!(reads.next(), Some(BoundValue::Public(_))));
    let lambda = TotalRelation::<LambdaExpr, LambdaExpr>::rows(tree)
        .next()
        .unwrap()
        .1;
    let let_expr = TotalRelation::<LetExpr, LetExpr>::rows(tree)
        .next()
        .unwrap()
        .1;
    assert!(matches!(reads.next(),Some(BoundValue::Local(site)) if site.node == lambda.param));
    assert!(matches!(reads.next(),Some(BoundValue::Local(site)) if site.node == let_expr.name));
    assert!(reads.next().is_none());
}

/// An alias and a body may use the same path spelling with different anchors.
#[test]
fn path_heads_depend_on_source_scope_and_operand_position() {
    let fixture = Fixture::parse(
        "{
        module child = { a = backend::n, b = super::n },
        module alias = backend,
        module backend = { n = 1 },
        n = backend::n,
    }",
    );
    let file = fixture.file;
    let program = fixture.bind().unwrap();
    let source = &program.trees()[&file];
    let root = program.module(TreeId::new(file, source.root)).unwrap();
    let paths = |tree: &Tree, module: &ModuleBindings| {
        RelationIds::<ModulePath>::ids(tree)
            .map(|id| *module.module_path(id).unwrap())
            .collect::<Vec<_>>()
    };
    let heads = paths(source.root_tree(), root);
    let [ModuleHead::Lexical(backend), ModuleHead::Public(_)] = heads.as_slice() else {
        panic!("{heads:?}")
    };
    for (key, tree) in source.iter().filter(|(k, _)| *k != source.root) {
        let heads = paths(tree, program.module(TreeId::new(file, key)).unwrap());
        if !heads.is_empty() {
            assert_eq!(
                heads,
                [
                    ModuleHead::Lexical(*backend),
                    ModuleHead::Super(TreeId::new(file, source.root))
                ]
            );
        }
    }
}

/// A quantified variable stays in scope through the annotated function body.
#[test]
fn schemes_bind_types_in_the_body_and_in_signatures() {
    let fixture = Fixture::parse(
        "{
        f : forall a . a -> a = fn x : a => x,
        module backend : Backend,
        module type Backend = { read : Num },
    }",
    );
    let file = fixture.file;
    let program = fixture.bind().unwrap();
    let source = &program.trees()[&file];
    let module = program.module(TreeId::new(file, source.root)).unwrap();
    let tree = source.root_tree();
    let var = RelationIds::<TypeVarBind>::ids(tree).next().unwrap();
    let mut locals = 0;
    for id in RelationIds::<QualifiedType>::ids(tree) {
        match module.type_reference(id).unwrap() {
            BoundType::Local(site) => {
                assert_eq!(site.node, var);
                locals += 1;
            }
            BoundType::Builtin(_) => (),
            other => panic!("{other:?}"),
        }
    }
    assert_eq!(locals, 3);
    let sig = RelationIds::<QualifiedModuleType>::ids(tree)
        .next()
        .unwrap();
    assert!(matches!(
        module.module_type_reference(sig),
        Some(BoundModuleType::Public(_))
    ));
}

/// Independent binding failures are reported together.
#[test]
fn binding_errors_preserve_scope_and_source_locations() {
    let report = Fixture::parse("{ private x = 1, x = 2, f = fn y => y, g = y, n = super::x }")
        .bind()
        .unwrap_err();
    assert_eq!(report.diagnostics.len(), 3);
    let messages: Vec<_> = report.diagnostics.iter().map(ToString::to_string).collect();
    for expected in [
        "Duplicate declaration",
        "Unknown value `y`",
        "no lexical parent",
    ] {
        assert!(
            messages.iter().any(|message| message.contains(expected)),
            "{messages:?}"
        );
    }
}

/// Pattern and handler binders with the same spelling retain distinct sites.
#[test]
fn patterns_and_handler_parameters_end_at_their_branch() {
    let fixture = Fixture::parse(
        "{
        x = 1,
        f = fn xs => case xs | [a, ...tail] => tail | { x } => x | _ => x,
        g = handle do op x | op x => x,
    }",
    );
    let file = fixture.file;
    let program = fixture.bind().unwrap();
    let source = &program.trees()[&file];
    let module = program.module(TreeId::new(file, source.root)).unwrap();
    let tree = source.root_tree();
    let reads = RelationIds::<QualifiedExpr>::ids(tree)
        .map(|id| module.value_reference(id).unwrap())
        .collect::<Vec<_>>();
    let [
        BoundValue::Local(_),
        BoundValue::Local(tail),
        BoundValue::Local(field),
        BoundValue::Public(_),
        BoundValue::Public(_),
        BoundValue::Local(param),
    ] = reads.as_slice()
    else {
        panic!("Unexpected reads: {reads:?}");
    };
    assert_ne!(tail.node, field.node);
    assert_ne!(param.node, field.node);
}

/// An abstract declaration also ends the scope of its quantifiers.
#[test]
fn forall_does_not_leak_into_the_next_declaration() {
    let report = Fixture::parse("{ id : forall a . a -> a, bad : a }")
        .bind()
        .unwrap_err();
    assert_eq!(report.diagnostics.len(), 1);
    assert!(
        report.diagnostics[0]
            .to_string()
            .contains("Unknown type `a`")
    );
}

/// An outstanding module and a defined value may share a name.
#[test]
fn provider_fields_are_deferred_and_namespaces_stay_separate() {
    let fixture = Fixture::parse(
        "{
        module api : { read : Num },
        api = 1,
        run = api::read,
        another = api,
    }",
    );
    let file = fixture.file;
    let program = fixture.bind().unwrap();
    let source = &program.trees()[&file];
    let tree = source.root_tree();
    let module = program.module(TreeId::new(file, source.root)).unwrap();
    let mut reads =
        RelationIds::<QualifiedExpr>::ids(tree).map(|id| module.value_reference(id).unwrap());
    let BoundValue::Qualified(selection) = reads.next().unwrap() else {
        panic!("expected projection");
    };
    assert!(matches!(
        module.module_path(selection.path),
        Some(ModuleHead::Public(_))
    ));
    assert!(matches!(reads.next(), Some(BoundValue::Public(_))));
}

/// A resolver can enumerate bound reads and recover the declaration and path suffix from syntax.
#[test]
fn downstream_can_follow_a_private_module_head() {
    let fixture = Fixture::parse(
        "{ private module backend = { module io = { n = 1 } }, run = backend::io::n }",
    );
    let file = fixture.file;
    let program = fixture.bind().unwrap();
    let source = &program.trees()[&file];
    let bindings = program.module(TreeId::new(file, source.root)).unwrap();

    let mut reads = TotalRelation::<QualifiedExpr, BoundValue>::rows(bindings.references());
    let (expr, BoundValue::Qualified(selection)) = reads.next().unwrap() else {
        panic!("expected a qualified value");
    };
    assert!(reads.next().is_none());

    let Some(ModuleHead::Private(site)) = bindings.module_path(selection.path) else {
        panic!("expected the declaration site of the private backend");
    };
    let owner = program.tree(site.tree);
    let backend = owner.get(site.node);
    let ModuleExpr::Body(body) = owner.get(backend.value.unwrap()) else {
        panic!("expected an inline backend");
    };

    let root = source.root_tree();
    let occurrence = root.get(expr);
    assert_eq!(occurrence.module_path, Some(selection.path));
    assert_eq!(*root.get(occurrence.source), selection.name);

    let segments = root.get_slice(root.get(selection.path).0);
    let [first, next] = segments else {
        panic!("expected backend::io");
    };
    assert_eq!(owner.get(backend.name), root.get(*first));

    let inner = program
        .module(TreeId::new(site.tree.file, owner.get(*body).0))
        .unwrap();
    assert!(inner.declarations.modules.contains_key(root.get(*next)));
}

/// Only module-dependent occurrences reach the declaration lists. A qualified
/// terminal owns its path, while a standalone operand appears as its own entry.
#[test]
fn reference_lists_follow_declaration_and_annotation_boundaries() {
    let mut fixture = Fixture::parse(
        "{
        type T = Num, f : T = fn x => let y = x in api::n,
        module type S = { n : T }, module alias : S = api,
        module api = { n = 1 },
    }",
    );
    let file = fixture.file;
    let f = ValueName::new(fixture.names.intern("f"));
    let alias = ModuleName::new(fixture.names.intern("alias"));
    let s = ModuleTypeName::new(fixture.names.intern("S"));
    let api = ModuleName::new(fixture.names.intern("api"));
    let program = fixture.bind().unwrap();
    let module = program
        .module(TreeId::new(file, program.trees()[&file].root))
        .unwrap();
    let reads = |binding| module.declaration_references(binding).unwrap();

    let function = reads(Bind::Value(module.declarations.values[&f].declaration));
    assert!(matches!(
        function.annotation.as_slice(),
        [ReferenceId::Type(_)]
    ));
    let [ReferenceId::Value(id)] = function.implementation[..] else {
        panic!("expected only api::n")
    };
    let Some(BoundValue::Qualified(selection)) = module.value_reference(id) else {
        panic!("expected qualified terminal")
    };
    assert_eq!(
        module.module_path(selection.path),
        Some(&ModuleHead::Public(api))
    );

    let named = reads(Bind::ModuleType(
        module.declarations.module_types[&s].declaration,
    ));
    assert!(matches!(
        named.implementation.as_slice(),
        [ReferenceId::Type(_)]
    ));
    assert!(named.annotation.is_empty());

    let alias = reads(Bind::Module(
        module.declarations.modules[&alias].declaration,
    ));
    assert!(matches!(
        alias.annotation.as_slice(),
        [ReferenceId::ModuleType(_)]
    ));
    assert!(matches!(
        alias.implementation.as_slice(),
        [ReferenceId::Operand(_)]
    ));
    assert!(
        reads(Bind::Module(module.declarations.modules[&api].declaration))
            .implementation
            .is_empty()
    );
}

/// Binding a concrete declaration ID preserves the annotation's lexical scope in its body.
#[test]
fn binds_value_declaration_directly() {
    let fixture = Fixture::parse("{ f : forall a . a -> a = fn x : a => x }");
    let source = &fixture.trees[&fixture.file];
    let tree = source.root_tree();
    let tree_id = TreeId::new(fixture.file, source.root);
    let value = RelationIds::<ValueBind>::ids(tree).next().unwrap();
    let bindings = Binder::bind_node(tree, value, tree_id, &fixture.names).unwrap();
    let var = RelationIds::<TypeVarBind>::ids(tree).next().unwrap();
    for ty in RelationIds::<QualifiedType>::ids(tree) {
        assert_eq!(
            bindings.type_reference(ty),
            Some(&BoundType::Local(tree_id.site(var))),
        );
    }
    assert!(
        bindings
            .declaration_references(Bind::Value(value))
            .is_some()
    );
}

/// The decorator shows lexical binding categories and leaves undecorated syntax printable.
#[test]
fn renders_bound_names() {
    use kola_binder::print::BindingDecorator;
    use kola_print::prelude::*;
    use kola_tree::print::{Decorators, TreePrinter};

    let fixture = Fixture::parse(
        "{ module api = { n = 1 }, private x = 1, fn_value : Num -> Num = fn arg => arg,
           answer = x, from_api = api::n }",
    );
    let program = Binder::new(fixture.trees, &fixture.names).bind().unwrap();
    let root = program.root(fixture.file).unwrap();
    let tree = program.tree(root);
    let binding = BindingDecorator(program.module(root).unwrap());
    let printer = TreePrinter::new(
        tree,
        &fixture.names,
        Decorators::new().with(&binding),
        false,
    );
    let rendered = printer.render(&tree.root_id(), PrintOptions::default(), &Bump::new());
    for annotation in [
        "builtin Num",
        "local value",
        "private value",
        "public module head",
        "qualified value",
    ] {
        assert!(
            rendered.contains(annotation),
            "missing {annotation:?} in {rendered}"
        );
    }
}
