use std::{collections::HashMap, sync::Arc};

use ariadne::Cache;
use camino::Utf8Path;

use crate::{SourceId, SourcePaths};

/// Source text and the line index used when rendering diagnostics.
pub type Source = ariadne::Source<String>;

/// Retains source snapshots supplied by the caller.
#[derive(Debug, Clone, Default)]
pub struct SourceCache {
    sources: HashMap<SourceId, Arc<Source>>,
}

impl SourceCache {
    /// Index the text and store its snapshot.
    pub fn insert(&mut self, id: SourceId, text: String) -> Arc<Source> {
        let source = Arc::new(Source::from(text));
        self.sources.insert(id, Arc::clone(&source));
        source
    }

    /// Look up a shared snapshot.
    pub fn get(&self, id: SourceId) -> Option<&Arc<Source>> {
        self.sources.get(&id)
    }
}

/// Read-only access to the paths and loaded text used in diagnostics.
pub trait DiagnosticSources {
    /// Find a source snapshot that has already been loaded.
    fn source(&self, id: SourceId) -> Option<&Source>;
    /// Look up the display path for a registered source ID.
    fn path(&self, id: SourceId) -> &Utf8Path;
}

impl DiagnosticSources for (&SourcePaths, &SourceCache) {
    fn source(&self, id: SourceId) -> Option<&Source> {
        self.1.get(id).map(Arc::as_ref)
    }

    fn path(&self, id: SourceId) -> &Utf8Path {
        self.0.get(id)
    }
}

pub(crate) struct AriadneSources<'a, S: ?Sized>(pub &'a S);

impl<S: DiagnosticSources + ?Sized> Cache<SourceId> for AriadneSources<'_, S> {
    type Storage = String;

    fn fetch(&mut self, id: &SourceId) -> Result<&Source, impl std::fmt::Debug> {
        self.0.source(*id).ok_or("Source not loaded")
    }

    fn display<'a>(&self, id: &'a SourceId) -> Option<impl std::fmt::Display + 'a> {
        Some(self.0.path(*id).to_owned())
    }
}
