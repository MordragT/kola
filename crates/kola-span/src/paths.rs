use std::{borrow::Cow, path::Path};

use camino::Utf8Path;
use kola_interner::{PathInterner, PathKey};

/// An interned path ID used with the registry that assigned it.
pub type SourceId = PathKey;

/// Assigns source IDs and stores their paths without filesystem access.
#[derive(Debug, Clone, Default)]
pub struct SourcePaths(PathInterner);

impl SourcePaths {
    /// Assign or reuse a key for a path, whether or not it exists.
    pub fn intern<'p>(&mut self, path: impl Into<Cow<'p, Utf8Path>>) -> SourceId {
        self.0.intern(path)
    }

    /// Assign a candidate key using Kola's import directory rule.
    pub fn intern_import(&mut self, from: SourceId, name: &str) -> SourceId {
        let path = self
            .get(from)
            .with_extension("")
            .join(name)
            .with_extension("kl");
        self.intern(path)
    }

    /// Find a previously assigned key.
    pub fn lookup(&self, path: &Utf8Path) -> Option<SourceId> {
        self.0.lookup(path)
    }

    /// Get the path registered for a source key.
    pub fn get(&self, id: SourceId) -> &Utf8Path {
        self.0[id].as_path()
    }

    /// Return the registered path relative to `base` when it lies under that directory.
    pub fn display_path(&self, id: SourceId, base: Option<&Path>) -> &Path {
        let path = self.get(id).as_std_path();
        base.and_then(|base| path.strip_prefix(base).ok())
            .unwrap_or(path)
    }
}
