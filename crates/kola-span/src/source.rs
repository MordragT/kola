use std::{borrow::Cow, collections::HashMap, fmt, io, ops::Index, sync::Arc};

use ariadne::Cache;
use camino::{Utf8Path, Utf8PathBuf};
use kola_interner::{PathInterner, PathKey};

use crate::io::{FileSystem, MockFileSystem, RealFileSystem};

/// An interned path ID used with the source manager that loaded it.
pub type SourceId = PathKey;
/// Source text and the line index used when rendering diagnostics.
pub type Source = ariadne::Source<&'static str>;

/// Loads sources and retains their paths and text for diagnostic rendering.
pub struct SourceManager {
    interner: PathInterner,
    sources: HashMap<SourceId, Source>,
    fs: Arc<dyn FileSystem>,
}

impl fmt::Debug for SourceManager {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SourceManager")
            .field("interner", &self.interner)
            .field("sources", &self.sources)
            .finish()
    }
}

impl Clone for SourceManager {
    fn clone(&self) -> Self {
        Self {
            interner: self.interner.clone(),
            sources: self.sources.clone(),
            fs: Arc::clone(&self.fs),
        }
    }
}

impl Default for SourceManager {
    fn default() -> Self {
        Self::new(Arc::new(RealFileSystem))
    }
}

impl SourceManager {
    /// Use the supplied filesystem to load source text.
    pub fn new(fs: Arc<dyn FileSystem>) -> Self {
        Self {
            interner: PathInterner::default(),
            sources: HashMap::new(),
            fs,
        }
    }

    /// Create a source manager that reads the supplied files from memory.
    pub fn from_memory<P, S>(files: impl IntoIterator<Item = (P, S)>) -> Self
    where
        P: Into<Utf8PathBuf>,
        S: Into<String>,
    {
        let mut fs = MockFileSystem::new();
        for (path, text) in files {
            fs.add_file(path.into(), text.into());
        }
        Self::new(Arc::new(fs))
    }

    /// Read the path, assign or reuse its ID, and return the text of this read.
    ///
    /// Each successful call retains the returned text for the process lifetime.
    /// Rendering uses the text from the first successful read for that ID.
    pub fn fetch<'p>(
        &mut self,
        path: impl Into<Cow<'p, Utf8Path>>,
    ) -> io::Result<(SourceId, &'static str)> {
        let path = path.into();

        let text: Box<str> = self.fs.read_file(&path)?.into();
        let leaked: &'static str = Box::leak(text);
        let key = self.interner.intern(path);
        self.sources.entry(key).or_insert(Source::from(leaked));

        Ok((key, leaked))
    }

    /// Look up the ID of an absolute path that has already been loaded.
    pub fn lookup(&self, path: &Utf8Path) -> Option<SourceId> {
        assert!(path.is_absolute());
        self.interner.lookup(path)
    }

    /// Check whether an absolute path has already been loaded.
    pub fn contains(&self, path: &Utf8Path) -> bool {
        assert!(path.is_absolute());
        self.interner.contains(path)
    }

    /// Check whether this manager has cached source text for the ID.
    pub fn contains_key(&self, path: SourceId) -> bool {
        self.sources.contains_key(&path)
    }

    /// Get the cached source text and line index for a loaded ID.
    pub fn get(&self, id: SourceId) -> &Source {
        &self.sources[&id]
    }

    /// Get the path associated with a loaded ID.
    pub fn get_path(&self, id: SourceId) -> &Utf8Path {
        self.interner[id].as_path()
    }

    /// Borrow the filesystem used to load sources.
    pub fn fs(&self) -> &dyn FileSystem {
        &*self.fs
    }
}

impl Cache<SourceId> for &SourceManager {
    type Storage = &'static str;

    fn fetch(&mut self, path: &SourceId) -> Result<&Source, impl fmt::Debug> {
        self.sources.get(path).ok_or("Path key not found")
    }

    fn display<'a>(&self, id: &'a SourceId) -> Option<impl fmt::Display + 'a> {
        Some(self.interner[*id].to_owned())
    }
}

impl Index<SourceId> for SourceManager {
    type Output = Source;

    fn index(&self, index: SourceId) -> &Self::Output {
        self.sources.get(&index).unwrap()
    }
}
