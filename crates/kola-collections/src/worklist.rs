use std::collections::BTreeSet;

/// A stack that schedules each item at most once.
pub struct Worklist<T> {
    seen: BTreeSet<T>,
    pending: Vec<T>,
}

impl<T> Default for Worklist<T> {
    fn default() -> Self {
        Self {
            seen: BTreeSet::new(),
            pending: Vec::new(),
        }
    }
}

impl<T> Worklist<T> {
    /// Create an empty worklist.
    pub fn new() -> Self {
        Self::default()
    }

    /// Take the most recently scheduled item. It remains in the seen set.
    pub fn pop(&mut self) -> Option<T> {
        self.pending.pop()
    }
}

impl<T: Ord + Clone> Worklist<T> {
    /// Schedule an item and return whether this is its first insertion.
    pub fn push(&mut self, item: T) -> bool {
        if self.seen.insert(item.clone()) {
            self.pending.push(item);
            true
        } else {
            false
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pops_in_reverse_order_and_remembers_completed_items() {
        let mut work = Worklist::new();
        assert!(work.push(1));
        assert!(work.push(2));
        assert!(!work.push(1));
        assert_eq!(work.pop(), Some(2));
        assert!(!work.push(2));
        assert_eq!(work.pop(), Some(1));
        assert_eq!(work.pop(), None);
    }
}
