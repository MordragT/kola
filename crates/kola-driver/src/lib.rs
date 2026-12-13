//! Run Kola compiler stages on a project entry file.
//!
//! [`Driver`] selects and prints compiler stages. A [`Workspace`] owns
//! the sources, name table, and cached bindings used by those stages.
//!
//! `lex`, `parse`, and `bind` inspect explicitly supplied files.
//! `link` and `type-check` inspect their reachable project.
//! `compile` and `run` start from the public entry point.

mod workspace;

use std::{fmt, io, sync::Arc};

use camino::Utf8Path;
use kola_binder::print::BindingDecorator;
use kola_bindings::BoundProgram;
use kola_interner::StrInterner;
use kola_ir::print::render_ir;
use kola_lexer::token::{TokenPrinter, Tokens};
use kola_linker::{
    Definition, LinkMode, LinkedProgram, Origin,
    print::{LinkDecorator, declaration_label},
};
use kola_lowerer::module::Program;
use kola_machine::machine::{Ctx, Machine};
use kola_print::{PrintOptions, prelude::*};
use kola_runtime::heap::Heap;
use kola_span::{DiagnosticSources, Issue, Source, SourceId};
use kola_tree::{
    prelude::Tree,
    print::{Decorators, TreePrinter},
    source::TreeMap,
};
pub use workspace::Workspace;

use kola_typer::{driver::TypedProgram, nodes::TypedNodes, print::TypeDecorator};

/// Runs compiler commands and owns their reusable print storage.
#[derive(Default)]
pub struct Driver {
    print_options: PrintOptions,
    arena: Bump,
}

impl Driver {
    /// Print tokens for the requested files.
    pub fn lex(
        &mut self,
        workspace: &mut Workspace,
        paths: impl IntoIterator<Item = impl AsRef<Utf8Path>>,
    ) -> io::Result<()> {
        self.for_files(workspace, paths, |driver, workspace, file| {
            if let Some(source) = Self::read_source(workspace, file) {
                driver.print_tokens(source.text(), &workspace.lex(file, source.text()));
            }
        })
    }

    /// Print tokens and syntax for the requested files.
    pub fn parse(
        &mut self,
        workspace: &mut Workspace,
        paths: impl IntoIterator<Item = impl AsRef<Utf8Path>>,
    ) -> io::Result<TreeMap> {
        let mut trees = TreeMap::new();
        self.for_files(workspace, paths, |driver, workspace, file| {
            let Some(source) = Self::read_source(workspace, file) else {
                return;
            };
            let checkpoint = workspace.report().checkpoint();
            let tokens = workspace.lex(file, source.text());
            if workspace.report().has_messages_since(checkpoint) {
                return;
            }
            if let Some(tree) = workspace.parse(file, source.text(), tokens) {
                let root = tree.root_tree();
                driver.print_tree(
                    workspace.names(),
                    root,
                    &root.root_id(),
                    Decorators::new(),
                    None,
                );
                trees.insert(file, tree);
            }
        })?;
        Ok(trees)
    }

    /// Print bindings for the requested files without following their imports.
    pub fn bind(
        &mut self,
        workspace: &mut Workspace,
        paths: impl IntoIterator<Item = impl AsRef<Utf8Path>>,
    ) -> io::Result<BoundProgram> {
        let mut bound = BoundProgram::default();
        self.for_files(workspace, paths, |driver, workspace, file| {
            if bound.file(file).is_none()
                && let Some(file) = workspace.bind(file)
            {
                for (id, bindings) in file.modules() {
                    let tree = &file.source().trees[&id.module];
                    let decorator = BindingDecorator(bindings);
                    driver.print_tree(
                        workspace.names(),
                        tree,
                        &tree.root_id(),
                        Decorators::new().with(&decorator),
                        None,
                    );
                }
                bound.insert(file);
            }
        })?;
        Ok(bound)
    }

    /// Link the project and print its contextual declarations.
    pub fn link(
        &mut self,
        workspace: &mut Workspace,
        path: impl AsRef<Utf8Path>,
    ) -> io::Result<Option<LinkedProgram>> {
        self.command(workspace, path.as_ref(), |driver, workspace, entry| {
            let program = workspace.link(entry, LinkMode::Project)?;
            let declarations = program.definitions().map(|definition| (definition, None));
            driver.print_declarations(workspace, &program, "Linked declaration", declarations);
            Some(program)
        })
    }

    /// Link and type-check the whole project, then print its typed declarations.
    pub fn type_check(
        &mut self,
        workspace: &mut Workspace,
        path: impl AsRef<Utf8Path>,
    ) -> io::Result<Option<TypedProgram>> {
        self.command(workspace, path.as_ref(), |driver, workspace, entry| {
            let program = workspace.link(entry, LinkMode::Project)?;
            let typed = workspace.type_check(&program)?;
            let declarations = program.definitions().filter_map(|definition| {
                typed
                    .nodes(definition)
                    .map(|nodes| (definition, Some(nodes)))
            });
            driver.print_declarations(workspace, &program, "Typed declaration", declarations);
            Some(typed)
        })
    }

    /// Compile the public entry point and print its executable IR.
    pub fn compile(
        &mut self,
        workspace: &mut Workspace,
        path: impl AsRef<Utf8Path>,
    ) -> io::Result<Option<Program>> {
        self.command(workspace, path.as_ref(), |driver, workspace, entry| {
            let program = workspace.compile(entry)?;
            println!(
                "{}\n{}",
                "Intermediate Representation".bold().bright_white(),
                render_ir(
                    &program.ir,
                    &driver.arena,
                    workspace.names(),
                    driver.print_options
                ),
            );
            Some(program)
        })
    }

    /// Compile and evaluate the public entry point, consuming the workspace.
    pub fn run(&mut self, mut workspace: Workspace, path: impl AsRef<Utf8Path>) -> io::Result<()> {
        let Some((Program { ir }, path)) =
            self.command(&mut workspace, path.as_ref(), |_, workspace, entry| {
                let program = workspace.compile(entry)?;
                Some((program, workspace.path(entry).to_owned()))
            })?
        else {
            return Ok(());
        };

        let (names, lexicon) = workspace.into_runtime_parts();
        let context = Ctx::new(ir, lexicon, path.parent().unwrap());
        let mut machine = Machine::new(context);
        let mut heap = Heap::new(names);
        match machine.run(&mut heap) {
            Ok(value) => println!("\nExecution result: {}", heap.with(&value)),
            Err(e) => eprintln!("\nRuntime error: {}", e),
        }
        Ok(())
    }

    fn command<T>(
        &mut self,
        workspace: &mut Workspace,
        path: &Utf8Path,
        stages: impl FnOnce(&Self, &mut Workspace, SourceId) -> Option<T>,
    ) -> io::Result<Option<T>> {
        self.arena.reset();
        let entry = workspace.register_source(path)?;
        let result = stages(self, workspace, entry);
        workspace.render_report()?;
        Ok(result)
    }

    fn for_files(
        &mut self,
        workspace: &mut Workspace,
        paths: impl IntoIterator<Item = impl AsRef<Utf8Path>>,
        mut stage: impl FnMut(&Self, &mut Workspace, SourceId),
    ) -> io::Result<()> {
        self.arena.reset();
        for path in paths {
            let path = path.as_ref();
            match workspace.register_source(path) {
                Ok(file) => stage(self, workspace, file),
                Err(error) => workspace.report_mut().add_issue(Issue::error(
                    format!("Could not canonicalize {path}: {error}"),
                    0,
                )),
            }
        }
        workspace.render_report()
    }

    fn read_source(workspace: &mut Workspace, file: SourceId) -> Option<Arc<Source>> {
        match workspace.read_source(file) {
            Ok(source) => Some(source),
            Err(error) => {
                let issue = workspace::read_error(workspace.path(file), error);
                workspace.report_mut().add_issue(issue);
                None
            }
        }
    }

    fn print_tokens(&self, text: &str, tokens: &Tokens) {
        TokenPrinter(text).print(tokens, self.print_options, &self.arena);
    }

    /// Print the chosen written definitions with their contextual annotations.
    fn print_declarations<'a>(
        &self,
        workspace: &Workspace,
        program: &LinkedProgram,
        heading: &str,
        declarations: impl Iterator<Item = (Definition, Option<&'a TypedNodes>)>,
    ) {
        let names = workspace.names();
        let paths = workspace.paths();
        let working_dir = std::env::current_dir().ok();
        let base = working_dir.as_deref();
        let bound = program.bound();
        for (definition, nodes) in declarations {
            let Origin::Written(site) = definition.origin else {
                continue;
            };
            let bindings = bound
                .module(site.tree)
                .expect("a written declaration was bound");
            let binding = BindingDecorator(bindings);
            let linked = LinkDecorator::new(program, definition, names, paths, base);
            let label = declaration_label(program, definition, names, paths, base)
                .expect("a written declaration has a label");
            let types = nodes.map(TypeDecorator);
            let mut decorators = Decorators::new().with(&binding).with(&linked);
            if let Some(types) = &types {
                decorators = decorators.with(types);
            }
            self.print_tree(
                names,
                bound.tree(site.tree),
                &site.node,
                decorators,
                Some(format_args!("{heading} {label}")),
            );
        }
    }

    /// Print a tree node with the decorators selected by its caller.
    fn print_tree<'a, T>(
        &'a self,
        names: &'a StrInterner,
        tree: &'a Tree,
        node: &T,
        decorators: Decorators<'a>,
        heading: Option<fmt::Arguments<'_>>,
    ) where
        TreePrinter<'a>: Notate<'a, T>,
    {
        if let Some(heading) = heading {
            println!("\n{heading}");
        }
        TreePrinter::new(tree, names, decorators, false).print(
            node,
            self.print_options,
            &self.arena,
        );
    }
}
