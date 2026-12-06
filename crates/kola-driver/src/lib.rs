use std::{io, sync::Arc};

use camino::Utf8Path;
use kola_binder::{Binder, print::BindingDecorator};
use kola_builtins::BuiltinLexicon;

use kola_interner::StrInterner;
use kola_ir::print::render_ir;
use kola_linker::{Linker, Origin, ResolvedProgram, print::LinkDecorator};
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
    print::{Decorators, TreePrinter},
    source::TreeMap,
};
use kola_typer::{
    driver::{TypedProgram, type_check},
    print::TypeDecorator,
};

pub enum DriverOptions {}

pub struct Driver {
    io: Arc<dyn FileSystem>,
    arena: Bump,
    str_interner: StrInterner,
    lexicon: BuiltinLexicon,
    print_options: PrintOptions,
}

/// Parsed source trees and the entry file, when parsing completed successfully.
struct Parsed {
    trees: TreeMap,
    sources: SourceManager,
    entry: Option<SourceId>,
}

impl Driver {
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

    #[inline]
    pub fn parse(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<(TreeMap, SourceManager)> {
        let parsed = self.parse_files(path.as_ref(), true)?;
        Ok((parsed.trees, parsed.sources))
    }

    /// Read and parse the entry file and its imports.
    fn parse_files(&mut self, path: &Utf8Path, print: bool) -> io::Result<Parsed> {
        let mut report = Report::new();
        let mut source_manager = SourceManager::new(Arc::clone(&self.io));

        let path = path.canonicalize_utf8()?;

        let TokenOutput { root_id, token_map } = tokenize(&mut source_manager, &path, &mut report);

        if print {
            for tokens in token_map.values() {
                let printer = TokenPrinter(self.print_options);
                printer.print(&tokens, self.print_options, &self.arena);
            }
        }

        let mut tree_map = TreeMap::new();
        let mut entry = Some(root_id);
        if !report.is_empty() {
            report.eprint(&source_manager)?;
            return Ok(Parsed {
                trees: tree_map,
                sources: source_manager,
                entry: None,
            });
        }

        for (source_id, tokens) in token_map {
            let ParseOutput {
                tokens: _,
                tree,
                recovered,
            } = parse(
                ParseInput::new(source_id, tokens, &mut self.str_interner),
                &mut report,
            );

            if let Some(tree) = tree {
                if print {
                    let decorators = Decorators::new();
                    let printer =
                        TreePrinter::new(tree.root_tree(), &self.str_interner, decorators, false);
                    printer.print(&tree.root_tree().root_id(), self.print_options, &self.arena);
                }
                tree_map.insert(source_id, tree);
            }

            if !report.is_empty() {
                report.eprint(&source_manager)?;
                entry = None;
                break;
            }

            if !recovered.is_empty() {
                eprintln!(
                    "{} issues recovered during parsing.",
                    "Warning:".bold().yellow(),
                );
                recovered.eprint(&source_manager)?;
                entry = None;
                break;
            }
        }

        Ok(Parsed {
            trees: tree_map,
            sources: source_manager,
            entry,
        })
    }

    /// Bind and link a project and print its contextual declarations.
    pub fn resolve(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<ResolvedProgram>> {
        let Some((program, _)) = self.link_files(path.as_ref())? else {
            return Ok(None);
        };
        self.print_declarations(&program, None);
        Ok(Some(program))
    }

    /// Keep the source manager available for diagnostics from subsequent stages.
    fn link_files(
        &mut self,
        path: &Utf8Path,
    ) -> io::Result<Option<(ResolvedProgram, SourceManager)>> {
        let Parsed {
            trees,
            sources,
            entry,
        } = self.parse_files(path, false)?;
        let Some(entry) = entry else {
            return Ok(None);
        };
        let bound = match Binder::new(trees, &self.str_interner).bind() {
            Ok(bound) => bound,
            Err(report) => {
                report.eprint(&sources)?;
                return Ok(None);
            }
        };
        match Linker::new(bound).and_then(|linker| linker.resolve(entry)) {
            Ok(program) => Ok(Some((program, sources))),
            Err(error) => {
                let mut report = Report::new();
                report.add_issue(Issue::error(format!("Linking failed: {error:?}"), 0));
                report.eprint(&sources)?;
                Ok(None)
            }
        }
    }

    /// Print each declaration in the receiver where its references were opened.
    fn print_declarations(&self, program: &ResolvedProgram, typed: Option<&TypedProgram>) {
        for definition in program.definitions() {
            let Origin::Written(site) = definition.origin else {
                continue;
            };
            let bound = program.bound();
            let bindings = bound
                .module(site.tree)
                .expect("a written declaration was bound");
            let binding = BindingDecorator(bindings);
            let linked = LinkDecorator::new(program, definition, &self.str_interner);
            let mut decorators = Decorators::new().with(&binding).with(&linked);
            let types = typed
                .and_then(|typed| typed.nodes(definition))
                .map(TypeDecorator);
            if let Some(types) = &types {
                decorators = decorators.with(types);
            }
            let printer =
                TreePrinter::new(bound.tree(site.tree), &self.str_interner, decorators, false);
            println!(
                "\n{} {:?}\n{}",
                if types.is_some() {
                    "Typed declaration"
                } else {
                    "Linked declaration"
                },
                definition.receiver,
                printer.render(&site.node, self.print_options, &self.arena),
            );
        }
    }

    /// Type-check a linked program and print each contextual declaration.
    pub fn type_check(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<TypedProgram>> {
        let Some((program, sources)) = self.link_files(path.as_ref())? else {
            return Ok(None);
        };
        let Some(typed) = self.check_program(&program, &sources)? else {
            return Ok(None);
        };
        self.print_declarations(&program, Some(&typed));
        Ok(Some(typed))
    }

    /// Return typing results only when checking completed without diagnostics.
    fn check_program(
        &mut self,
        program: &ResolvedProgram,
        sources: &SourceManager,
    ) -> io::Result<Option<TypedProgram>> {
        let mut report = Report::new();
        let typed = type_check(program, &mut self.str_interner, &self.lexicon, &mut report);
        if !report.is_empty() {
            report.eprint(sources)?;
            return Ok(None);
        }
        Ok(Some(typed))
    }

    /// Compile a checked entry point and print the resulting IR.
    pub fn compile(&mut self, path: impl AsRef<Utf8Path>) -> io::Result<Option<Program>> {
        let Some(program) = self.compile_files(path.as_ref())? else {
            return Ok(None);
        };
        println!(
            "{}\n{}",
            "Intermediate Representation".bold().bright_white(),
            render_ir(
                &program.ir,
                &self.arena,
                &self.str_interner,
                self.print_options
            )
        );
        Ok(Some(program))
    }

    /// Use the same linked program for checking and lowering.
    fn compile_files(&mut self, path: &Utf8Path) -> io::Result<Option<Program>> {
        let Some((program, sources)) = self.link_files(path)? else {
            return Ok(None);
        };
        if self.check_program(&program, &sources)?.is_none() {
            return Ok(None);
        }
        match lower(&program) {
            Some(program) => Ok(Some(program)),
            None => {
                let mut report = Report::new();
                report.add_issue(Issue::error(
                    "The entry file needs a public main definition",
                    0,
                ));
                report.eprint(&sources)?;
                Ok(None)
            }
        }
    }

    /// Compile and evaluate the public entry point.
    pub fn run(mut self, path: impl AsRef<Utf8Path>) -> io::Result<()> {
        let path = path.as_ref().canonicalize_utf8()?;
        let Some(Program { ir }) = self.compile_files(&path)? else {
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
}
