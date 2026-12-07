use std::fmt::Debug;

use crate::StackMap;

/// A lexical scope stack with one binding per level.
///
/// Lookup starts at the newest level. Save [`depth`](Self::depth) before
/// introducing several bindings and use [`restore_depth`](Self::restore_depth)
/// to leave them together.
///
/// ```rust
/// use kola_collections::LinearScope;
///
/// let mut scope = LinearScope::new();
/// scope.enter("x", 42);
/// scope.enter("x", 100);
/// assert_eq!(scope.get(&"x"), Some(&100));
/// assert_eq!(scope.exit(&"x"), 100);
/// assert_eq!(scope.get(&"x"), Some(&42));
/// ```
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct LinearScope<K, V>(StackMap<K, V>);

impl<K, V> Default for LinearScope<K, V> {
    #[inline]
    fn default() -> Self {
        Self(StackMap::new())
    }
}

impl<K, V> LinearScope<K, V> {
    /// Creates a new empty scope stack
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    /// Clears all scope levels from the stack
    #[inline]
    pub fn clear(&mut self) {
        self.0.clear();
    }

    /// Returns the number of scope levels in the stack
    #[inline]
    pub fn depth(&self) -> usize {
        self.0.len()
    }

    /// Keep at most the first `depth` bindings.
    pub fn restore_depth(&mut self, depth: usize) {
        self.0.truncate(depth)
    }

    /// Returns true if the scope stack contains no bindings
    #[inline]
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Returns an iterator over all key-value pairs in insertion order
    #[inline]
    pub fn iter(&self) -> impl Iterator<Item = (&K, &V)> {
        self.0.iter()
    }

    /// Returns an iterator over all keys in insertion order
    #[inline]
    pub fn keys(&self) -> impl Iterator<Item = &K> {
        self.0.keys()
    }

    /// Returns an iterator over all values in insertion order
    #[inline]
    pub fn values(&self) -> impl Iterator<Item = &V> {
        self.0.values()
    }
}

impl<K, V> LinearScope<K, V>
where
    K: PartialEq,
{
    /// Returns the topmost (most recent) binding in the stack
    #[inline]
    pub fn current(&self) -> Option<(&K, &V)> {
        self.0.last()
    }

    /// Returns a mutable reference to the topmost binding in the stack
    #[inline]
    pub fn current_mut(&mut self) -> Option<(&K, &mut V)> {
        self.0.last_mut()
    }

    /// Gets the topmost (most recent) binding for the key
    #[inline]
    pub fn get(&self, key: &K) -> Option<&V> {
        self.0.get_last(key)
    }

    /// Gets a mutable reference to the topmost binding for the key
    #[inline]
    pub fn get_mut(&mut self, key: &K) -> Option<&mut V> {
        self.0.get_last_mut(key)
    }

    /// Returns true if any scope level contains the given key
    #[inline]
    pub fn contains(&self, key: &K) -> bool {
        self.0.contains_key(key)
    }

    /// Enters a new scope by pushing a binding onto the stack
    #[inline]
    pub fn enter(&mut self, key: K, value: V) {
        self.0.push(key, value);
    }

    /// Exit the current scope and return its binding's value.
    ///
    /// # Panics
    ///
    /// Panics if the scope is empty or `key` differs from the top binding's key.
    #[inline]
    pub fn exit(&mut self, key: &K) -> V
    where
        K: Debug,
    {
        let (k, v) = self.0.pop().expect("no binding to exit");
        assert_eq!(k, *key, "exiting scope for different key");
        v
    }

    // pub fn try_exit(&mut self, key: &K) -> Result<V, TODO> {
    //     todo!()
    // }
}

impl<K, V> FromIterator<(K, V)> for LinearScope<K, V> {
    #[inline]
    fn from_iter<I: IntoIterator<Item = (K, V)>>(iter: I) -> Self {
        Self(StackMap::from_iter(iter))
    }
}
