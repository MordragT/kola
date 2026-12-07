//! Run Kola compiler stages on a project entry file.
//!
//! [`Driver`] owns the interner, builtin lexicon, and printing options for CLI
//! invocations. Each invocation supplies the compiler passes with a source
//! manager and a shared diagnostic report.
//!
//! [`Driver::parse`], [`Driver::bind`], [`Driver::link`], and [`Driver::type_check`]
//! print the corresponding representation. [`Driver::compile`] prints executable
//! IR, and [`Driver::run`] evaluates the public entry point.

use std::{io, sync::Arc};

use camino::Utf8Path;
use kola_binder::{Binder, BoundProgram, DeclarationSite, TreeId, print::BindingDecorator};
use kola_builtins::BuiltinLexicon;

use kola_interner::StrInterner;
use kola_ir::print::render_ir;
use kola_linker::{Definition, Linker, Origin, ResolvedProgram, print::LinkDecorator};
use kola_lowerer::module::{Program, lower};
use kola_machine::machine::{Ctx, Machine};
use kola_print::{PrintOptions, prelude::*};
use kola_runtime::heap::Heap;
use kola_span::{Issue, Report, SourceId, SourceManager, io::FileSystem};
use kola_syntax::{
    lexer::{TokenOutput, tokenize},
    parser::{ParseInput, ParseOutput, parse},
    token::TokenPrinter,
};
use kola_tree::{
    prelude::Tree,
    print::{Decorators, TreePrinter},
    source::TreeMap,
};
use kola_typer::{
    driver::{TypedProgram, type_check},
    print::TypeDecorator,
};

/// Runs the compiler stages and evaluator for CLI commands.
///
/// The stage methods return `Ok(Some(output))` on success and `Ok(None)` after
/// reporting a compiler failure. I/O errors from canonicalizing the entry path
/// or writing diagnostics are returned as `Err`.
pub struct Driver {
    io: Arc<dyn FileSystem>,
    arena: Bump,
    str_interner: StrInterner,
    lexicon: BuiltinLexicon,
    print_options: PrintOptions,
}

impl Driver {
    /// Create a driver with the filesystem used to load project sources.
    ///
    /// Command methods canonicalize the entry path on the host filesystem before
    /// passing it to the source manager.
    pub fn new(io: impl FileSystem + 'static) -> Self {
        let mut str_interner = StrInterner::default();
        let lexicon = BuiltinLexicon::new(&mut str_interner);

        Self {
            io: Arc::new(io),
            arena: Bump::new(),
            str_interner,
            lexicon,
            print_options: PrintOptions::default(),
        }
    }

    /// Parse the project from its entry file and print the tokens and syntax trees.
    pub fn parse(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<TreeMap>> {
        self.with_report(path.as_ref(), |driver, path, sources, report| {
            driver
                .parse_files(path, sources, report, true)
                .map(|(trees, _)| trees)
        })
    }

    /// Bind the project and print its lexical bindings.
    pub fn bind(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<BoundProgram>> {
        self.with_report(path.as_ref(), |driver, path, sources, report| {
            driver
                .bind_files(path, sources, report, true)
                .map(|(bound, _)| bound)
        })
    }

    /// Link the project and print its contextual declarations.
    pub fn link(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<ResolvedProgram>> {
        self.with_report(path.as_ref(), |driver, path, sources, report| {
            driver.link_files(path, sources, report, true)
        })
    }

    /// Link and type-check the project from its entry file, then print its typed declarations.
    pub fn type_check(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<TypedProgram>> {
        self.with_report(path.as_ref(), |driver, path, sources, report| {
            let program = driver.link_files(path, sources, report, false)?;
            driver.type_check_program(&program, report, true)
        })
    }

    /// Compile the project from its entry file and print the IR for its public `main`.
    pub fn compile(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<Program>> {
        self.with_report(path.as_ref(), |driver, path, sources, report| {
            driver.compile_files(path, sources, report, true)
        })
    }

    /// Compile and evaluate the public entry point.
    ///
    /// Prints the execution result on success. A reported compiler or runtime
    /// failure also returns `Ok(())`. Uses the same I/O error convention as the
    /// other [`Driver`] commands.
    pub fn run(mut self, path: impl AsRef<Utf8Path>) -> io::Result<()> {
        let path = path.as_ref().canonicalize_utf8()?;
        let Some(Program { ir }) = self.with_report(&path, |driver, path, sources, report| {
            driver.compile_files(path, sources, report, false)
        })?
        else {
            return Ok(());
        };

        let context = Ctx::new(ir, self.lexicon, path.parent().unwrap());
        let mut machine = Machine::new(context);

        let mut heap = Heap::new(self.str_interner);

        match machine.run(&mut heap) {
            Ok(value) => {
                println!("\nExecution result: {}", heap.with(&value))
            }
            Err(e) => eprintln!("\nRuntime error: {}", e),
        }

        Ok(())
    }

    /// Give one invocation a source manager and a report shared by its stages.
    fn with_report<T>(
        &mut self,
        path: &Utf8Path,
        stages: impl FnOnce(&mut Self, &Utf8Path, &mut SourceManager, &mut Report) -> Option<T>,
    ) -> io::Result<Option<T>> {
        let path = path.canonicalize_utf8()?;
        let mut sources = SourceManager::new(Arc::clone(&self.io));
        let mut report = Report::new();
        let result = stages(self, &path, &mut sources, &mut report);
        if !report.is_empty() {
            report.eprint(&sources)?;
        }
        Ok(result)
    }

    /// Parse the entry file and its imports, stopping the pipeline on diagnostics.
    fn parse_files(
        &mut self,
        path: &Utf8Path,
        sources: &mut SourceManager,
        report: &mut Report,
        print: bool,
    ) -> Option<(TreeMap, SourceId)> {
        let TokenOutput { root_id, token_map } = tokenize(sources, path, report);
        if print {
            for tokens in token_map.values() {
                TokenPrinter(self.print_options).print(tokens, self.print_options, &self.arena);
            }
        }
        if !report.is_empty() {
            return None;
        }

        let mut trees = TreeMap::new();
        for (source_id, tokens) in token_map {
            let ParseOutput {
                tree, recovered, ..
            } = parse(
                ParseInput::new(source_id, tokens, &mut self.str_interner),
                report,
            );
            report.append(recovered);
            if !report.is_empty() {
                return None;
            }

            let tree = tree?;
            if print {
                let root = tree.root_tree();
                self.print_tree(root, &root.root_id(), Decorators::new());
            }
            trees.insert(source_id, tree);
        }
        Some((trees, root_id))
    }

    /// Bind the parsed project and add binder failures to the shared report.
    fn bind_files(
        &mut self,
        path: &Utf8Path,
        sources: &mut SourceManager,
        report: &mut Report,
        print: bool,
    ) -> Option<(BoundProgram, SourceId)> {
        let (trees, entry) = self.parse_files(path, sources, report, false)?;
        let bound = match Binder::new(trees, &self.str_interner).bind() {
            Ok(bound) => bound,
            Err(failure) => {
                report.append(failure);
                return None;
            }
        };
        if print {
            for (id, bindings) in bound.modules() {
                let tree = bound.tree(id);
                let binding = BindingDecorator(bindings);
                let decorators = Decorators::new().with(&binding);
                self.print_tree(tree, &tree.root_id(), decorators);
            }
        }
        Some((bound, entry))
    }

    /// Link the bound project using the shared report.
    fn link_files(
        &mut self,
        path: &Utf8Path,
        sources: &mut SourceManager,
        report: &mut Report,
        print: bool,
    ) -> Option<ResolvedProgram> {
        let (bound, entry) = self.bind_files(path, sources, report, false)?;
        let program = Linker::link(bound, entry, &self.str_interner, report)?;
        if print {
            self.print_linked_declarations(&program);
        }
        Some(program)
    }

    /// Print the binder and linker annotations for each written definition.
    fn print_linked_declarations(&self, program: &ResolvedProgram) {
        for (definition, site) in written_definitions(program) {
            let (binding, linked) = self.link_decorators(program, definition, site.tree);
            println!("\nLinked declaration {:?}", definition.receiver);
            self.print_tree(
                program.bound().tree(site.tree),
                &site.node,
                Decorators::new().with(&binding).with(&linked),
            );
        }
    }

    /// Print type annotations for the written definitions the typer annotated.
    fn print_typed_declarations(&self, program: &ResolvedProgram, typed: &TypedProgram) {
        for (definition, site) in written_definitions(program) {
            let Some(nodes) = typed.nodes(definition) else {
                continue;
            };
            let (binding, linked) = self.link_decorators(program, definition, site.tree);
            let types = TypeDecorator(nodes);
            println!("\nTyped declaration {:?}", definition.receiver);
            self.print_tree(
                program.bound().tree(site.tree),
                &site.node,
                Decorators::new().with(&binding).with(&linked).with(&types),
            );
        }
    }

    /// Prepare the lexical and contextual decorators shared by both print stages.
    fn link_decorators<'a>(
        &'a self,
        program: &'a ResolvedProgram,
        definition: Definition,
        tree: TreeId,
    ) -> (BindingDecorator<'a>, LinkDecorator<'a>) {
        let bindings = program
            .bound()
            .module(tree)
            .expect("a written declaration was bound");
        (
            BindingDecorator(bindings),
            LinkDecorator::new(program, definition, &self.str_interner),
        )
    }

    /// Print a tree node with the decorators selected by its caller.
    fn print_tree<'a, T>(&'a self, tree: &'a Tree, node: &T, decorators: Decorators<'a>)
    where
        TreePrinter<'a>: Notate<'a, T>,
    {
        TreePrinter::new(tree, &self.str_interner, decorators, false).print(
            node,
            self.print_options,
            &self.arena,
        );
    }

    /// Return typing results only when checking completed without diagnostics.
    fn type_check_program(
        &mut self,
        program: &ResolvedProgram,
        report: &mut Report,
        print: bool,
    ) -> Option<TypedProgram> {
        let typed = type_check(program, &mut self.str_interner, &self.lexicon, report);
        if !report.is_empty() {
            return None;
        }
        if print {
            self.print_typed_declarations(program, &typed);
        }
        Some(typed)
    }

    /// Use the same linked program for checking and lowering.
    fn compile_files(
        &mut self,
        path: &Utf8Path,
        sources: &mut SourceManager,
        report: &mut Report,
        print: bool,
    ) -> Option<Program> {
        let program = self.link_files(path, sources, report, false)?;
        self.type_check_program(&program, report, false)?;
        let program = lower(&program).or_else(|| {
            report.add_issue(Issue::error(
                "The entry file needs a public main definition",
                0,
            ));
            None
        })?;
        if print {
            println!(
                "{}\n{}",
                "Intermediate Representation".bold().bright_white(),
                render_ir(
                    &program.ir,
                    &self.arena,
                    &self.str_interner,
                    self.print_options
                ),
            );
        }
        Some(program)
    }
}

/// Walk contextual definitions with source syntax in dependency order.
fn written_definitions(
    program: &ResolvedProgram,
) -> impl Iterator<Item = (Definition, DeclarationSite)> + '_ {
    program
        .definitions()
        .filter_map(|definition| match definition.origin {
            Origin::Written(site) => Some((definition, site)),
            Origin::Forwarded { .. } | Origin::MergedModule(_) => None,
        })
}
