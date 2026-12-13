//! Own the compiler state shared by commands.

use std::{io, sync::Arc};

use camino::Utf8Path;
use kola_binder::Binder;
use kola_bindings::{BoundFile, BoundFileProvider, BoundProgram};
use kola_builtins::BuiltinLexicon;
use kola_interner::StrInterner;
use kola_lexer::{lex_file, token::Tokens};
use kola_linker::{LinkMode, LinkedProgram, link};
use kola_lowerer::module::{Program, lower};
use kola_parser::parser::{ParseInput, parse};
use kola_span::{
    DiagnosticSources, Issue, Report, Source, SourceCache, SourceId, SourcePaths, io::FileSystem,
};
use kola_tree::source::SourceTrees;
use kola_typer::driver::{TypedProgram, type_check};

/// Compiler state for one source snapshot and its shared name table.
pub struct Workspace {
    files: SourceFiles,
    lexicon: BuiltinLexicon,
    report: Report,
}

impl Workspace {
    /// Start a workspace backed by the supplied filesystem.
    pub fn new(fs: impl FileSystem + 'static) -> Self {
        let mut names = StrInterner::default();
        let lexicon = BuiltinLexicon::new(&mut names);
        Self {
            files: SourceFiles {
                fs: Box::new(fs),
                paths: SourcePaths::default(),
                sources: SourceCache::default(),
                names,
                bound: BoundProgram::default(),
            },
            lexicon,
            report: Report::new(),
        }
    }

    /// Canonicalize an explicit input path and register its source ID.
    pub fn register_source(&mut self, path: &Utf8Path) -> io::Result<SourceId> {
        self.files.register_source(path)
    }

    /// Return the cached snapshot or read the registered source into the cache.
    pub fn read_source(&mut self, file: SourceId) -> io::Result<Arc<Source>> {
        self.files.read_source(file)
    }

    pub(super) fn lex(&mut self, file: SourceId, text: &str) -> Tokens {
        lex_file(file, text, &mut self.report)
    }

    pub(super) fn parse(
        &mut self,
        file: SourceId,
        text: &str,
        tokens: Tokens,
    ) -> Option<SourceTrees> {
        self.files.parse(file, text, tokens, &mut self.report)
    }

    pub(super) fn bind(&mut self, file: SourceId) -> Option<Arc<BoundFile>> {
        let checkpoint = self.report.checkpoint();
        let bound = self.files.bound_file(file, &mut self.report);
        if bound.is_none() && !self.report.has_messages_since(checkpoint) {
            self.report.add_issue(read_error(
                self.files.paths.get(file),
                io::ErrorKind::NotFound.into(),
            ));
        }
        bound
    }

    pub(super) fn link(&mut self, entry: SourceId, mode: LinkMode) -> Option<LinkedProgram> {
        link(&mut self.files, entry, mode, &mut self.report)
            .map_err(|error| error.report(&self.files.names, &mut self.report))
            .ok()
    }

    pub(super) fn type_check(&mut self, linked: &LinkedProgram) -> Option<TypedProgram> {
        let checkpoint = self.report.checkpoint();
        let typed = type_check(
            linked,
            &mut self.files.names,
            &self.lexicon,
            &mut self.report,
        );
        (!self.report.has_messages_since(checkpoint)).then_some(typed)
    }

    pub(super) fn compile(&mut self, entry: SourceId) -> Option<Program> {
        let linked = self.link(entry, LinkMode::Entry)?;
        self.type_check(&linked)?;
        lower(&linked).or_else(|| {
            self.report.add_issue(Issue::error(
                "The entry file needs a public main definition",
                0,
            ));
            None
        })
    }

    pub(super) fn names(&self) -> &StrInterner {
        &self.files.names
    }

    pub(super) fn paths(&self) -> &SourcePaths {
        &self.files.paths
    }

    pub(super) fn report(&self) -> &Report {
        &self.report
    }

    pub(super) fn report_mut(&mut self) -> &mut Report {
        &mut self.report
    }

    pub(super) fn render_report(&mut self) -> io::Result<()> {
        self.report
            .drain_to(io::stderr(), &(&self.files.paths, &self.files.sources))
    }

    pub(super) fn into_runtime_parts(self) -> (StrInterner, BuiltinLexicon) {
        (self.files.names, self.lexicon)
    }
}

impl DiagnosticSources for Workspace {
    fn source(&self, id: SourceId) -> Option<&Source> {
        self.files.sources.get(id).map(Arc::as_ref)
    }

    fn path(&self, id: SourceId) -> &Utf8Path {
        self.files.paths.get(id)
    }
}

impl BoundFileProvider for Workspace {
    fn bound_file(&mut self, file: SourceId, report: &mut Report) -> Option<Arc<BoundFile>> {
        self.files.bound_file(file, report)
    }
}

/// File preparation state that can be lent to the linker alongside the report.
struct SourceFiles {
    fs: Box<dyn FileSystem>,
    paths: SourcePaths,
    sources: SourceCache,
    names: StrInterner,
    bound: BoundProgram,
}

impl SourceFiles {
    fn register_source(&mut self, path: &Utf8Path) -> io::Result<SourceId> {
        let path = self.fs.canonicalize(path)?;
        Ok(self.paths.intern(path))
    }

    fn read_source(&mut self, file: SourceId) -> io::Result<Arc<Source>> {
        if let Some(source) = self.sources.get(file) {
            return Ok(Arc::clone(source));
        }
        let text = self.fs.read_file(self.paths.get(file))?;
        Ok(self.sources.insert(file, text))
    }

    fn parse(
        &mut self,
        file: SourceId,
        text: &str,
        tokens: Tokens,
        report: &mut Report,
    ) -> Option<SourceTrees> {
        let checkpoint = report.checkpoint();
        let parsed = parse(
            ParseInput::new(file, text, tokens, &mut self.names, &mut self.paths),
            report,
        );
        report.append(parsed.recovered);
        if report.has_messages_since(checkpoint) {
            return None;
        }
        parsed.tree
    }
}

impl BoundFileProvider for SourceFiles {
    fn bound_file(&mut self, file: SourceId, report: &mut Report) -> Option<Arc<BoundFile>> {
        if let Some(bound) = self.bound.file(file) {
            return Some(Arc::clone(bound));
        }
        let source = match self.read_source(file) {
            Ok(source) => source,
            Err(error) if error.kind() == io::ErrorKind::NotFound => return None,
            Err(error) => {
                report.add_issue(read_error(self.paths.get(file), error));
                return None;
            }
        };
        let checkpoint = report.checkpoint();
        let tokens = lex_file(file, source.text(), report);
        if report.has_messages_since(checkpoint) {
            return None;
        }
        let syntax = self.parse(file, source.text(), tokens, report)?;
        let bound = Arc::new(Binder::bind_file(file, syntax, &self.names, report)?);
        self.bound.insert(Arc::clone(&bound));
        Some(bound)
    }
}

pub(super) fn read_error(path: &Utf8Path, error: io::Error) -> Issue {
    Issue::error(format!("Could not read {path}: {error}"), 0)
}
