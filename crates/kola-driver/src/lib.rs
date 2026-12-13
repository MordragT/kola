//! Run Kola compiler stages on a project entry file.
//!
//! [`Driver`] selects and prints compiler stages. A [`Workspace`] owns
//! the sources, name table, and cached bindings used by those stages.
//!
//! `lex`, `parse`, and `bind` inspect explicitly supplied files.
//! `link` and `type-check` inspect their reachable project.
//! `compile` and `run` start from the public entry point.

mod workspace;

use std::{io, sync::Arc};

use camino::Utf8Path;
use kola_binder::print::BindingDecorator;
use kola_bindings::{BoundProgram, DeclarationSite, TreeId};

use kola_interner::StrInterner;
use kola_ir::print::render_ir;
use kola_lexer::token::TokenPrinter;
use kola_linker::{Definition, LinkedProgram, Origin, print::LinkDecorator};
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

use kola_typer::{driver::TypedProgram, print::TypeDecorator};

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
                driver.print_tokens(&workspace.lex(file, source.text()));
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
            if let Some(tree) = driver.lex_and_print(workspace, file) {
                let root = tree.root_tree();
                driver.print_tree(workspace.names(), root, &root.root_id(), Decorators::new());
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
            let program = workspace.link(entry, true)?;
            driver.print_linked_declarations(workspace.names(), &program);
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
            let program = workspace.link(entry, true)?;
            let typed = workspace.type_check(&program)?;
            driver.print_typed_declarations(workspace.names(), &program, &typed);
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
        let entry = workspace.source_id(path)?;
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
            match workspace.source_id(path) {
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

    fn lex_and_print(
        &self,
        workspace: &mut Workspace,
        file: SourceId,
    ) -> Option<kola_tree::source::SourceTrees> {
        let source = Self::read_source(workspace, file)?;
        let checkpoint = workspace.report().checkpoint();
        let tokens = workspace.lex(file, source.text());
        self.print_tokens(&tokens);
        if workspace.report().has_messages_since(checkpoint) {
            return None;
        }
        workspace.parse(file, tokens)
    }

    fn print_tokens(&self, tokens: &kola_lexer::token::Tokens<'_>) {
        TokenPrinter(self.print_options).print(tokens, self.print_options, &self.arena);
    }

    /// Print the binder and linker annotations for each written definition.
    fn print_linked_declarations(&self, names: &StrInterner, program: &LinkedProgram) {
        for (definition, site) in written_definitions(program) {
            let (binding, linked) = self.link_decorators(names, program, definition, site.tree);
            println!("\nLinked declaration {:?}", definition.receiver);
            self.print_tree(
                names,
                program.bound().tree(site.tree),
                &site.node,
                Decorators::new().with(&binding).with(&linked),
            );
        }
    }

    /// Print type annotations for the written definitions the typer annotated.
    fn print_typed_declarations(
        &self,
        names: &StrInterner,
        program: &LinkedProgram,
        typed: &TypedProgram,
    ) {
        for (definition, site) in written_definitions(program) {
            let Some(nodes) = typed.nodes(definition) else {
                continue;
            };
            let (binding, linked) = self.link_decorators(names, program, definition, site.tree);
            let types = TypeDecorator(nodes);
            println!("\nTyped declaration {:?}", definition.receiver);
            self.print_tree(
                names,
                program.bound().tree(site.tree),
                &site.node,
                Decorators::new().with(&binding).with(&linked).with(&types),
            );
        }
    }

    /// Prepare the lexical and contextual decorators shared by both print stages.
    fn link_decorators<'a>(
        &self,
        names: &'a StrInterner,
        program: &'a LinkedProgram,
        definition: Definition,
        tree: TreeId,
    ) -> (BindingDecorator<'a>, LinkDecorator<'a>) {
        let bindings = program
            .bound()
            .module(tree)
            .expect("a written declaration was bound");
        (
            BindingDecorator(bindings),
            LinkDecorator::new(program, definition, names),
        )
    }

    /// Print a tree node with the decorators selected by its caller.
    fn print_tree<'a, T>(
        &'a self,
        names: &'a StrInterner,
        tree: &'a Tree,
        node: &T,
        decorators: Decorators<'a>,
    ) where
        TreePrinter<'a>: Notate<'a, T>,
    {
        TreePrinter::new(tree, names, decorators, false).print(
            node,
            self.print_options,
            &self.arena,
        );
    }
}

/// Walk contextual definitions with source syntax in dependency order.
fn written_definitions(
    program: &LinkedProgram,
) -> impl Iterator<Item = (Definition, DeclarationSite)> + '_ {
    program
        .definitions()
        .filter_map(|definition| match definition.origin {
            Origin::Written(site) => Some((definition, site)),
            Origin::Forwarded { .. } | Origin::MergedModule(_) => None,
        })
}
