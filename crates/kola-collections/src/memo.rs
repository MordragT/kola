//! A memo table for recursive computations that can detect cycles.
//!
//! The memo owns two things that usually leak into the caller: the table of
//! finished results, and the stack of keys currently being computed. A request
//! for a key that is already on the stack is a cycle, and the memo reports the
//! path through the stack.
//!
//! The API is split into [`Memo::begin`] and [`Memo::finish`] instead of taking
//! a closure. A recursive computation usually needs `&mut` access to both the
//! memo and the state around it, and a closure that receives neither would
//! fight the borrow checker.
//!
//! ```ignore
//! # use memo::{Begin, Memo};
//! fn fib(memo: &mut Memo<u64, u64>, n: u64) -> Result<u64, Vec<u64>> {
//!     match memo.begin(n).map_err(|c| c.into_path())? {
//!         Begin::Cached(v) => Ok(v),
//!         Begin::Compute => {
//!             let result = if n < 2 {
//!                 Ok(n)
//!             } else {
//!                 fib(memo, n - 1).and_then(|a| Ok(a + fib(memo, n - 2)?))
//!             };
//!             memo.finish(&n, &result);
//!             result
//!         }
//!     }
//! }
//! let mut memo = Memo::new();
//! assert_eq!(fib(&mut memo, 30), Ok(832040));
//! ```

use std::collections::BTreeMap;

/// The outcome of [`Memo::begin`] when no cycle was found.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Begin<V> {
    /// The key was already computed.
    Cached(V),
    /// The key is now active. The caller must compute it and call [`Memo::finish`].
    Compute,
}

/// A key was requested while its own computation was still running.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cycle<K> {
    path: Vec<K>,
}

impl<K> Cycle<K> {
    /// The keys on the cycle in request order. The first and last key are equal.
    pub fn path(&self) -> &[K] {
        &self.path
    }

    pub fn into_path(self) -> Vec<K> {
        self.path
    }
}

// TODO: Add failed state
#[derive(Debug, Clone)]
enum State<V> {
    /// The key is on the stack at this depth.
    Active {
        depth: usize,
    },
    Done(V),
}

/// Memoized results plus the stack of computations in progress.
#[derive(Debug, Clone)]
pub struct Memo<K, V> {
    states: BTreeMap<K, State<V>>,
    stack: Vec<K>,
}

impl<K, V> Default for Memo<K, V> {
    fn default() -> Self {
        Self {
            states: BTreeMap::new(),
            stack: Vec::new(),
        }
    }
}

impl<K, V> Memo<K, V> {
    pub fn new() -> Self {
        Self::default()
    }

    /// Keys currently being computed, outermost first.
    pub fn active(&self) -> &[K] {
        &self.stack
    }
}

impl<K: Ord + Clone, V: Clone> Memo<K, V> {
    /// Start computing `key`.
    ///
    /// Returns the cached value, asks the caller to compute it, or reports a
    /// cycle when `key` is already being computed. A reported cycle leaves the
    /// memo unchanged. The caller propagates the error, and the enclosing
    /// computations unwind through their own [`Memo::finish`] calls.
    pub fn begin(&mut self, key: K) -> Result<Begin<V>, Cycle<K>> {
        match self.states.get(&key) {
            Some(State::Done(value)) => return Ok(Begin::Cached(value.clone())),
            Some(State::Active { depth }) => {
                let mut path = self.stack[*depth..].to_vec();
                path.push(key);
                return Err(Cycle { path });
            }
            None => {}
        }

        self.states.insert(
            key.clone(),
            State::Active {
                depth: self.stack.len(),
            },
        );
        self.stack.push(key);
        Ok(Begin::Compute)
    }

    /// End the computation started by the matching [`Memo::begin`].
    ///
    /// A success is cached. A failure removes the key, so a later request
    /// computes it again. Calls must nest like the calls to `begin`.
    pub fn finish<E>(&mut self, key: &K, result: &Result<V, E>) {
        let top = self.stack.pop();
        debug_assert!(top.as_ref() == Some(key), "finish out of order");

        match result {
            Ok(value) => {
                self.states.insert(key.clone(), State::Done(value.clone()));
            }
            Err(_) => {
                self.states.remove(key);
            }
        }
    }

    /// The finished value for `key`, if any.
    pub fn get(&self, key: &K) -> Option<&V> {
        match self.states.get(key) {
            Some(State::Done(value)) => Some(value),
            _ => None,
        }
    }

    /// Whether `key` is currently being computed.
    pub fn is_active(&self, key: &K) -> bool {
        matches!(self.states.get(key), Some(State::Active { .. }))
    }

    /// Number of finished entries.
    pub fn len(&self) -> usize {
        self.states
            .values()
            .filter(|s| matches!(s, State::Done(_)))
            .count()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Iterate over the finished entries in key order.
    pub fn iter(&self) -> impl Iterator<Item = (&K, &V)> {
        self.states.iter().filter_map(|(k, s)| match s {
            State::Done(v) => Some((k, v)),
            State::Active { .. } => None,
        })
    }

    /// Drop all entries and the active stack.
    pub fn clear(&mut self) {
        self.states.clear();
        self.stack.clear();
    }

    /// Consume the memo and return its finished entries.
    ///
    /// Panics in debug builds if a computation is still active.
    pub fn into_results(self) -> BTreeMap<K, V> {
        debug_assert!(self.stack.is_empty(), "computation still active");
        self.states
            .into_iter()
            .filter_map(|(k, s)| match s {
                State::Done(v) => Some((k, v)),
                State::Active { .. } => None,
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each key depends on the keys listed for it. The value is the key count reached.
    fn walk(
        memo: &mut Memo<u32, usize>,
        graph: &BTreeMap<u32, Vec<u32>>,
        key: u32,
        runs: &mut Vec<u32>,
    ) -> Result<usize, Vec<u32>> {
        match memo.begin(key).map_err(Cycle::into_path)? {
            Begin::Cached(v) => Ok(v),
            Begin::Compute => {
                runs.push(key);
                let mut total = 1;
                let mut result = Ok(0);
                for &next in &graph[&key] {
                    match walk(memo, graph, next, runs) {
                        Ok(n) => total += n,
                        Err(e) => {
                            result = Err(e);
                            break;
                        }
                    }
                }
                let result = result.map(|_| total);
                memo.finish(&key, &result);
                result
            }
        }
    }

    fn graph(edges: &[(u32, &[u32])]) -> BTreeMap<u32, Vec<u32>> {
        edges.iter().map(|&(k, v)| (k, v.to_vec())).collect()
    }

    #[test]
    fn caches_results() {
        let g = graph(&[(1, &[2, 3]), (2, &[3]), (3, &[])]);
        let mut memo = Memo::new();
        let mut runs = Vec::new();
        assert_eq!(walk(&mut memo, &g, 1, &mut runs), Ok(4));
        assert_eq!(runs, vec![1, 2, 3], "node 3 is computed once");
        assert_eq!(memo.get(&3), Some(&1));
        assert!(memo.active().is_empty());
    }

    #[test]
    fn reports_cycle_path() {
        let g = graph(&[(1, &[2]), (2, &[3]), (3, &[2])]);
        let mut memo = Memo::new();
        let err = walk(&mut memo, &g, 1, &mut Vec::new()).unwrap_err();
        assert_eq!(err, vec![2, 3, 2]);
    }

    #[test]
    fn self_cycle() {
        let g = graph(&[(1, &[1])]);
        let mut memo = Memo::new();
        let err = walk(&mut memo, &g, 1, &mut Vec::new()).unwrap_err();
        assert_eq!(err, vec![1, 1]);
    }

    #[test]
    fn failure_unwinds_and_can_retry() {
        let g = graph(&[(1, &[2]), (2, &[1])]);
        let mut memo = Memo::new();
        assert!(walk(&mut memo, &g, 1, &mut Vec::new()).is_err());
        assert!(memo.active().is_empty());
        assert!(memo.is_empty());
        // The failed keys are recomputed, not remembered.
        let mut runs = Vec::new();
        assert!(walk(&mut memo, &g, 2, &mut runs).is_err());
        assert_eq!(runs, vec![2, 1]);
    }

    #[test]
    fn successes_survive_a_sibling_failure() {
        let g = graph(&[(1, &[2, 3]), (2, &[]), (3, &[3])]);
        let mut memo = Memo::new();
        assert!(walk(&mut memo, &g, 1, &mut Vec::new()).is_err());
        assert_eq!(memo.get(&2), Some(&1));
        assert_eq!(memo.get(&1), None);
        assert_eq!(memo.len(), 1);
    }

    #[test]
    fn active_tracking() {
        let mut memo: Memo<u32, u32> = Memo::new();
        assert_eq!(memo.begin(7), Ok(Begin::Compute));
        assert!(memo.is_active(&7));
        assert_eq!(memo.active(), &[7]);
        memo.finish::<()>(&7, &Ok(1));
        assert!(!memo.is_active(&7));
        assert_eq!(memo.begin(7), Ok(Begin::Cached(1)));
    }
}
