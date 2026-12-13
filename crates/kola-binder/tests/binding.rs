//! Exercise the public binder interface using source programs accepted by the parser.

use kola_binder::fixture::{Outcome, Pass, Project, ProjectRun, bind_project};
use kola_binder::*;
use kola_parser::fixture::parse_project;
use kola_tree::{node::*, prelude::*};

/// Bind a single-file fixture through the public binder entry point.
fn bind(source: &str) -> ProjectRun<BoundProgram> {
    bind_project(&Project::new("test.kl", source))
}

/// Check each read against the binder in scope at its source occurrence.
#[test]
fn public_private_and_local_shadowing_are_distinct() {
    let (program, context) =
        bind("{ run = helper, private helper = x, f = fn x => let x = x in x, x = 1 }")
            .expect("fixture binds");
    let file = context.entry.unwrap();
    let source = program.file(file).unwrap().source();
    let tree = source.root_tree();
    let tree_id = TreeId::new(file, source.root);
    let module = program.module(tree_id).unwrap();
    let syntax_and_bindings = (tree, module.references());
    let reads: Vec<_> = query::<QualifiedExpr>()
        .left_join::<BoundValue>()
        .iter(
            &syntax_and_bindings,
            RelationIds::<QualifiedExpr>::ids(tree),
        )
        .collect();
    let [
        (helper_read, Some(BoundValue::Private(helper))),
        (public_read, Some(BoundValue::Public(public))),
        (_, Some(BoundValue::Local(parameter))),
        (_, Some(BoundValue::Local(local))),
    ] = reads.as_slice()
    else {
        panic!("expected private, public, parameter, and let reads: {reads:?}");
    };

    assert_eq!(helper.tree, tree_id);
    let helper = program.node(*helper);
    assert_eq!(helper.vis.get(tree), &Vis::Private);
    assert_eq!(helper.name.get(tree), helper_read.source.get(tree));
    assert_eq!(public, public_read.source.get(tree));
    let lambda = TotalRelation::<LambdaExpr, LambdaExpr>::rows(tree)
        .next()
        .unwrap()
        .1;
    let let_expr = TotalRelation::<LetExpr, LetExpr>::rows(tree)
        .next()
        .unwrap()
        .1;
    assert_eq!(*parameter, tree_id.site(lambda.param));
    assert_eq!(*local, tree_id.site(let_expr.name));
}

/// An alias and a body may use the same path spelling with different anchors.
#[test]
fn path_heads_depend_on_source_scope_and_operand_position() {
    let (program, context) = bind(
        "{
        module child = { a = backend::n, b = super::n },
        module alias = backend,
        module backend = { n = 1 },
        n = backend::n,
    }",
    )
    .expect("fixture binds");
    let file = context.entry.unwrap();
    let source = program.file(file).unwrap().source();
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
fn schemes_bind_types_in_the_body() {
    let (program, context) = bind(
        "{
        f : forall a . a -> a = fn x : a => x,
    }",
    )
    .expect("fixture binds");
    let file = context.entry.unwrap();
    let source = program.file(file).unwrap().source();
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
}

/// Independent binding failures are reported together.
#[test]
fn binding_errors_preserve_scope_and_source_locations() {
    let run = bind("{ private x = 1, x = 2, f = fn y => y, g = y }");
    assert!(matches!(run.outcome, Outcome::Stopped { partial: None }));
    let report = run.context.report(Pass::Bind).expect("binding ran");
    assert_eq!(report.diagnostics.len(), 2);
    let messages: Vec<_> = report.diagnostics.iter().map(ToString::to_string).collect();
    for expected in ["Duplicate declaration", "Unknown value `y`"] {
        assert!(
            messages.iter().any(|message| message.contains(expected)),
            "{messages:?}"
        );
    }
}

/// Pattern and handler binders with the same spelling retain distinct sites.
#[test]
fn patterns_and_handler_parameters_end_at_their_branch() {
    let (program, context) = bind(
        "{
        x = 1,
        f = fn xs => case xs | [a, ...tail] => tail | { x } => x | _ => x,
        g = handle do op x | op x => x,
    }",
    )
    .expect("fixture binds");
    let file = context.entry.unwrap();
    let source = program.file(file).unwrap().source();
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
    let run = bind("{ id : forall a . a -> a, bad : a }");
    let report = run.context.report(Pass::Bind).expect("binding ran");
    assert_eq!(report.diagnostics.len(), 1);
    assert!(
        report.diagnostics[0]
            .to_string()
            .contains("Unknown type `a`")
    );
}

/// A module and a value may share a name.
#[test]
fn provider_fields_are_deferred_and_namespaces_stay_separate() {
    let (program, context) = bind(
        "{
        module api = { read : Num },
        api = 1,
        run = api::read,
        another = api,
    }",
    )
    .expect("fixture binds");
    let file = context.entry.unwrap();
    let source = program.file(file).unwrap().source();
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
    let (program, context) =
        bind("{ private module backend = { module io = { n = 1 } }, run = backend::io::n }")
            .expect("fixture binds");
    let file = context.entry.unwrap();
    let source = program.file(file).unwrap().source();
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
    let ModuleExpr::Body(body) = owner.get(backend.value) else {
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
    let (program, context) = bind(
        "{
        type T = Num, f : T = fn x => let y = x in api::n,
        module alias = api,
        module api = { n = 1 },
    }",
    )
    .expect("fixture binds");
    let file = context.entry.unwrap();
    let f = ValueName::new(context.names.lookup("f").unwrap());
    let alias = ModuleName::new(context.names.lookup("alias").unwrap());
    let api = ModuleName::new(context.names.lookup("api").unwrap());
    let module = program
        .module(TreeId::new(file, program.file(file).unwrap().source().root))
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

    let alias = reads(Bind::Module(
        module.declarations.modules[&alias].declaration,
    ));
    assert!(alias.annotation.is_empty());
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
    let project = Project::new("test.kl", "{ f : forall a . a -> a = fn x : a => x }");
    let (trees, context) = parse_project(&project).expect("fixture parses");
    let file = context.entry.unwrap();
    let source = &trees[&file];
    let tree = source.root_tree();
    let tree_id = TreeId::new(file, source.root);
    let value = RelationIds::<ValueBind>::ids(tree).next().unwrap();
    let bindings = Binder::bind_node(tree, value, tree_id, &context.names).unwrap();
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

    let (program, context) = bind(
        "{ module api = { n = 1 }, private x = 1, fn_value : Num -> Num = fn arg => arg,
           read : forall (r : Row) . { n : Num | r } -> Num = fn record => record.n,
           answer = x, from_api = api::n }",
    )
    .expect("fixture binds");
    let root = program.root(context.entry.unwrap()).unwrap();
    let tree = program.tree(root);
    let binding = BindingDecorator(program.module(root).unwrap());
    let printer = TreePrinter::new(
        tree,
        &context.names,
        Decorators::new().with(&binding),
        false,
    );
    let rendered = printer.render(&tree.root_id(), PrintOptions::default(), &Bump::new());
    for (field, count) in [
        ("vis =", 1),
        ("ty_scheme =", 2),
        ("module_path =", 1),
        ("field_path =", 1),
    ] {
        assert_eq!(
            rendered.matches(field).count(),
            count,
            "{field} in {rendered}"
        );
    }
    for (tag, target) in [
        ("@builtin", " Num"),
        ("@local", " #"),
        ("@private", " #"),
        ("@public", ""),
        ("@qualified", ""),
        ("@row-param", " #"),
    ] {
        let annotation = format!("{}{target}", tag.red());
        assert!(
            rendered.contains(&annotation),
            "missing {annotation:?} in {rendered}"
        );
    }
}
