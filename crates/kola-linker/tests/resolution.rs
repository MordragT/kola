//! The same qualified occurrence viewed under a named literal and its override.

mod common;

use common::{bind, link, module_expr_site};
use kola_binder::{DeclarationSite, ReferenceId, TreeId};
use kola_interner::StrInterner;
use kola_linker::fixture::{Project, link_project};
use kola_linker::*;
use kola_span::SourcePaths;
use kola_tree::node::*;

/// Source-derived expectations, independent of the linker's winner selection.
struct Example {
    entry: TreeId,
    dev_expr: ExprSite,
    run: DeclarationSite,
    main: DeclarationSite,
    base_backend: TreeId,
    dev_backend: TreeId,
    n: ValueName,
}

impl Example {
    /// Identify the handwritten bodies and the two distinct backend literals from syntax.
    fn build() -> (LinkedProgram, Self, StrInterner, SourcePaths) {
        let (program, context) = link_project(&Project::new(
            "/fixtures/test.kl",
            "{
            module base = { module backend = { n = 1 }, run = backend::n },
            module dev = { module backend = { n = 2 } } over base,
            main = dev::run,
        }",
        ))
        .expect("fixture links");
        let mut names = context.names;
        let bound = program.bound();
        let entry = bound.root(context.entry.unwrap()).unwrap();
        let base_expr = module_expr_site(bound, entry, ModuleName::new(names.intern("base")));
        let dev_expr = module_expr_site(bound, entry, ModuleName::new(names.intern("dev")));
        let literal = |expr: ExprSite| {
            let ModuleExpr::Body(id) = *bound.node(expr) else {
                panic!("expected literal")
            };
            TreeId::new(expr.tree.file, bound.tree(expr.tree).get(id).0)
        };
        let base = literal(base_expr);
        let ModuleExpr::Merge(id) = *bound.node(dev_expr) else {
            panic!("expected override")
        };
        let replacement = literal(dev_expr.tree.site(bound.tree(entry).get(id).lhs));
        let backend = ModuleName::new(names.intern("backend"));
        let backend_in = |tree| literal(module_expr_site(bound, tree, backend));
        let value = |tree, name| {
            let id = bound.module(tree).unwrap().declarations.values[&name].declaration;
            tree.site(Bind::Value(id))
        };
        let example = Self {
            entry,
            dev_expr,
            run: value(base, ValueName::new(names.intern("run"))),
            main: value(entry, ValueName::new(names.intern("main"))),
            base_backend: backend_in(base),
            dev_backend: backend_in(replacement),
            n: ValueName::new(names.intern("n")),
        };
        (program, example, names, context.paths)
    }

    /// Check the exact written target and receiver of every concrete read in the fixture.
    fn check(
        &self,
        program: &LinkedProgram,
        mut reads: impl FnMut(DeclarationSite, Receiver) -> Vec<(ReferenceId, Target)>,
    ) {
        let tree = program.bound().tree(self.entry);
        let ModuleExpr::Merge(id) = *tree.get(self.dev_expr.node) else {
            panic!("expected override")
        };
        let dev = Receiver::Composition(self.entry.site(id));
        let read = |rows: Vec<(ReferenceId, Target)>| {
            let [(id, Target::Definition(target))] = rows.as_slice() else {
                panic!("expected one concrete read: {rows:?}")
            };
            (*id, *target)
        };
        let (base_id, base_n) = read(reads(self.run, Receiver::Literal(self.run.tree)));
        let (dev_id, dev_n) = read(reads(self.run, dev));
        assert_eq!(base_id, dev_id);
        for (target, backend) in [(base_n, self.base_backend), (dev_n, self.dev_backend)] {
            let n =
                program.bound().module(backend).unwrap().declarations.values[&self.n].declaration;
            assert_eq!(
                target,
                Definition {
                    origin: Origin::Written(backend.site(Bind::Value(n))),
                    receiver: Receiver::Literal(backend)
                }
            );
        }
        let (_, main_target) = read(reads(self.main, Receiver::Literal(self.entry)));
        assert_eq!(
            main_target,
            Definition {
                origin: Origin::Written(self.run),
                receiver: dev
            }
        );
    }
}

/// A successful whole-program resolve must publish the same answers without manual preparation.
#[test]
fn resolve_publishes_both_receivers() {
    let (program, example, _, _) = Example::build();
    assert_eq!(program.entry(), Receiver::Literal(example.entry));
    assert_eq!(
        program.entry_definition(),
        Some(Definition {
            origin: Origin::Written(example.main),
            receiver: program.entry(),
        })
    );
    example.check(&program, |site, receiver| {
        program
            .reads(
                Definition {
                    origin: Origin::Written(site),
                    receiver,
                },
                Part::Implementation,
            )
            .unwrap()
            .to_vec()
    });
    // Every concrete read has an earlier target in the published dependency order.
    let position = |definition| {
        program
            .definitions()
            .position(|item| item == definition)
            .unwrap()
    };
    for user in program.definitions() {
        for part in [Part::Implementation, Part::Annotation] {
            for (_, target) in program.reads(user, part).unwrap_or_default() {
                if let Target::Definition(target) = target {
                    assert!(position(*target) < position(user));
                }
            }
        }
    }
}

/// The same syntax prints the target chosen in the receiver being inspected.
#[test]
fn decorator_prints_the_effective_target() {
    use kola_binder::print::BindingDecorator;
    use kola_linker::print::{LinkDecorator, declaration_label};
    use kola_print::prelude::*;
    use kola_tree::print::{Decorators, TreePrinter};

    let (program, example, names, paths) = Example::build();
    let changed = program.receiver_of(example.dev_expr).unwrap();
    let tree = program.bound().tree(example.run.tree);
    let Bind::Value(run) = example.run.node else {
        panic!("expected a value definition");
    };
    let binding = BindingDecorator(program.bound().module(example.run.tree).unwrap());
    let base = Some(std::path::Path::new("/fixtures"));
    for (receiver, expected, other) in [
        (
            Receiver::Literal(example.run.tree),
            example.base_backend,
            example.dev_backend,
        ),
        (changed, example.dev_backend, example.base_backend),
    ] {
        let definition = Definition {
            origin: Origin::Written(example.run),
            receiver,
        };
        let link = LinkDecorator::new(&program, definition, &names, &paths, base);
        let heading = declaration_label(&program, definition, &names, &paths, base).unwrap();
        assert!(heading.starts_with(&format!("run  test.kl[{}]", example.run.tree.module)));
        assert_eq!(heading.contains(" in test.kl["), receiver == changed);
        let absolute = declaration_label(&program, definition, &names, &paths, None).unwrap();
        assert!(
            absolute.starts_with("run  /fixtures/test.kl["),
            "{absolute}"
        );
        let decorators = Decorators::new().with(&binding).with(&link);
        let printer = TreePrinter::new(tree, &names, decorators, false);
        let text = printer.render(&run, PrintOptions::default(), &Bump::new());
        assert!(text.contains(&"@qualified".red().to_string()), "{text}");
        assert!(
            text.contains(&format!(
                "{} test.kl[{}]#",
                "$value".cyan(),
                expected.module
            )),
            "{text}"
        );
        assert!(
            !text.contains(&format!("test.kl[{}]#", other.module)),
            "{text}"
        );
    }
}

/// Checking an unused named source follows dependencies through its private declarations.
#[test]
fn unused_named_module_rejects_contextual_cycle() {
    let (bound, entry, _) = bind(
        "{ main = 0, module broken = { private x = y, private y = x } }",
        &[],
    );
    let Err(LinkError::Source(SourceLinkError::DependencyCycle { path, .. })) = link(bound, entry)
    else {
        panic!("expected the cycle in broken");
    };
    assert_eq!(path.len(), 3);
    assert_eq!(path.first(), path.last());
    assert_ne!(path[0].origin, path[1].origin);
    assert_eq!(path[0].receiver, path[1].receiver);
    assert_ne!(path[0].receiver, Receiver::Literal(entry));
}

/// An outer override repairs a temporary cycle, unless the intermediate has its own boundary.
#[test]
fn anonymous_intermediate_is_only_checked_at_its_enclosing_boundary() {
    let parts = "module a = { x : Num, y = x }, module b = { y : Num, x = y }";
    let source =
        format!("{{ {parts}, module fixed = {{ x = 1 }} over (a with b), main = fixed::y }}");
    link_project(&Project::new("test.kl", &source)).expect("the override repairs the cycle");

    let (bound, entry, _) = bind(
        &format!(
            "{{ {parts}, module intermediate = a with b, module fixed = {{ x = 1 }} over intermediate, main = 0 }}"
        ),
        &[],
    );
    assert!(matches!(
        link(bound, entry),
        Err(LinkError::Source(SourceLinkError::DependencyCycle { .. }))
    ));
}

/// A using-provider has its own effective boundary even when nothing is forwarded.
#[test]
fn unused_provider_still_checks_its_winners() {
    let (bound, entry, _) = bind(
        "{ module app = {} using { unused = unused }, main = 0 }",
        &[],
    );
    assert!(matches!(
        link(bound, entry),
        Err(LinkError::Source(SourceLinkError::DependencyCycle { .. }))
    ));
}

/// Only written parts have read entries, even when a part contains zero references.
#[test]
fn scheduled_origins_open_their_written_parts() {
    let source = "{ module app = { type T = Num, port : T, n : Num = 1, run : T = n } }";
    let (program, context) = link_project(&Project::new("test.kl", source)).expect("fixture links");
    let mut names = context.names;
    let bound = program.bound();
    let entry = bound.root(context.entry.unwrap()).unwrap();
    let expr = module_expr_site(bound, entry, ModuleName::new(names.intern("app")));
    let ModuleExpr::Body(body) = *bound.node(expr) else {
        panic!("expected literal")
    };
    let tree = TreeId::new(expr.tree.file, bound.tree(expr.tree).get(body).0);
    let receiver = Receiver::Literal(tree);
    let values = &bound.module(tree).unwrap().declarations.values;
    let site = |name| tree.site(Bind::Value(values[&name].declaration));
    let [port, n, run] = ["port", "n", "run"].map(|name| site(ValueName::new(names.intern(name))));

    let reads = |site, part| {
        program.reads(
            Definition {
                origin: Origin::Written(site),
                receiver,
            },
            part,
        )
    };
    assert_eq!(reads(port, Part::Implementation), None);
    assert!(matches!(
        reads(port, Part::Annotation),
        Some([(ReferenceId::Type(_), _)])
    ));
    assert_eq!(reads(n, Part::Implementation), Some([].as_slice()));
    assert_eq!(reads(n, Part::Annotation), Some([].as_slice()));
    assert!(matches!(
        reads(run, Part::Implementation),
        Some([(ReferenceId::Value(_), _)])
    ));
    assert!(matches!(
        reads(run, Part::Annotation),
        Some([(ReferenceId::Type(_), _)])
    ));
}

/// Seeding the entry file exposes cycles even in a program without named modules.
#[test]
fn entry_file_checks_its_own_declarations() {
    let (bound, entry, mut names) = bind("{ main = main }", &[]);
    let main = bound.module(entry).unwrap().declarations.values
        [&ValueName::new(names.intern("main"))]
        .declaration;
    let definition = Definition {
        origin: Origin::Written(entry.site(Bind::Value(main))),
        receiver: Receiver::Literal(entry),
    };
    let Err(LinkError::Source(SourceLinkError::DependencyCycle { path, .. })) = link(bound, entry)
    else {
        panic!("expected entry-file cycle");
    };
    assert_eq!(path, [definition, definition]);
}

/// An unused import still contributes its private file-root declarations to checking.
#[test]
fn imported_file_checks_unused_private_declarations() {
    let (bound, entry, mut names) = bind(
        "{ module lib = import lib, main = 0 }",
        &[("test/lib.kl", "{ private hidden = hidden }")],
    );
    let (tree, _) = bound
        .modules()
        .find(|(tree, _)| tree.file != entry.file)
        .unwrap();
    let hidden = bound.module(tree).unwrap().declarations.values
        [&ValueName::new(names.intern("hidden"))]
        .declaration;
    let definition = Definition {
        origin: Origin::Written(tree.site(Bind::Value(hidden))),
        receiver: Receiver::Literal(tree),
    };
    let Err(LinkError::Source(SourceLinkError::DependencyCycle { path, .. })) = link(bound, entry)
    else {
        panic!("expected private cycle in imported file");
    };
    assert_eq!(path, [definition, definition]);
}

/// Open library reads retain symbolic annotations, and lexical aliases print their receiver.
#[test]
fn decorator_prints_symbolic_reads_and_operand_targets() {
    use kola_linker::print::LinkDecorator;
    use kola_print::prelude::*;
    use kola_tree::print::{Decorators, TreePrinter};

    let source = "{ module api = { required : Num, module backend = { read : Num },
                          answer = required, project = backend::read },
           module alias = api }";
    let (program, context) = link_project(&Project::new("test.kl", source)).expect("fixture links");
    let mut names = context.names;
    let bound = program.bound();
    let entry = bound.root(context.entry.unwrap()).unwrap();
    let [api, alias] = ["api", "alias"]
        .map(|name| module_expr_site(bound, entry, ModuleName::new(names.intern(name))));
    let api = program.receiver_of(api).unwrap();
    let arena = Bump::new();
    for (name, expected) in [("answer", "required"), ("project", "read")] {
        let key = ValueName::new(names.intern(name)).into();
        let definition = program.winner(api, key).unwrap();
        let Origin::Written(site) = definition.origin else {
            panic!("expected written value")
        };
        let Bind::Value(id) = site.node else {
            panic!("expected value declaration")
        };
        let decorator = LinkDecorator::new(&program, definition, &names, &context.paths, None);
        let printer = TreePrinter::new(
            program.bound().tree(site.tree),
            &names,
            Decorators::new().with(&decorator),
            false,
        );
        let text = printer.render(&id, PrintOptions::default(), &arena);
        assert!(
            text.contains(&format!("{} {expected}", "$requires".cyan())),
            "{text}"
        );
    }

    let definition = program
        .winner(
            program.entry(),
            ModuleName::new(names.intern("alias")).into(),
        )
        .unwrap();
    let decorator = LinkDecorator::new(&program, definition, &names, &context.paths, None);
    let printer = TreePrinter::new(
        program.bound().tree(alias.tree),
        &names,
        Decorators::new().with(&decorator),
        false,
    );
    let text = printer.render(&alias.node, PrintOptions::default(), &arena);
    assert!(text.contains(&"$module".cyan().to_string()), "{text}");
}
