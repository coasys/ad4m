//! An index from changed quads to the queries that read them.

use crate::{ByHash, ReadPattern, ReadSet, Shared};
use oxrdf::{NamedNode, Quad, Term};
use std::collections::{HashMap, HashSet};
use std::hash::Hash;
use std::sync::Arc;

/// The read sets of many queries, each under a key `K`.
///
/// The index keeps each distinct pattern once and each distinct read set
/// once. A read set is the sorted list of the ids of its patterns. A key
/// holds only the id of its read set. A read set holds its keys, and a
/// pattern holds the read sets that contain it. A pattern or a read set
/// leaves the index with its last key.
///
/// A bucket holds the patterns of one (predicate, subject). A wildcard in
/// either position is `None`. A quad finds its candidates in four lookups
/// (exact, any subject, any predicate, neither).
#[derive(Debug)]
pub struct ReadIndex<K> {
    /// The distinct patterns by id.
    patterns: Slots<Pattern>,
    /// The id of each distinct pattern.
    pattern_ids: HashMap<Shared, u32, ByHash>,
    /// The pattern ids of each (predicate, subject).
    buckets: HashMap<BucketKey, Vec<u32>>,
    /// The distinct read sets by id.
    sets: Slots<Set<K>>,
    /// The id of each distinct read set.
    set_ids: HashMap<Arc<[u32]>, u32>,
    /// The read set of each key. A key with no reads has none.
    held: HashMap<K, u32>,
}

/// One distinct pattern and the read sets that contain it.
#[derive(Debug)]
struct Pattern {
    pattern: Shared,
    sets: HashSet<u32>,
}

/// One distinct read set and the keys that hold it.
#[derive(Debug)]
struct Set<K> {
    patterns: Arc<[u32]>,
    readers: HashSet<K>,
}

/// Values by `u32` id. A free id is `None` and serves the next insert.
#[derive(Debug)]
struct Slots<T> {
    items: Vec<Option<T>>,
    free: Vec<u32>,
}

impl<T> Default for Slots<T> {
    fn default() -> Self {
        Slots {
            items: Vec::new(),
            free: Vec::new(),
        }
    }
}

impl<T> Slots<T> {
    fn insert(&mut self, value: T) -> u32 {
        match self.free.pop() {
            Some(id) => {
                self.items[id as usize] = Some(value);
                id
            }
            None => {
                self.items.push(Some(value));
                (self.items.len() - 1) as u32
            }
        }
    }

    fn take(&mut self, id: u32) -> Option<T> {
        let value = self.items.get_mut(id as usize)?.take();
        if value.is_some() {
            self.free.push(id);
        }
        value
    }

    fn get(&self, id: u32) -> Option<&T> {
        self.items.get(id as usize)?.as_ref()
    }

    fn get_mut(&mut self, id: u32) -> Option<&mut T> {
        self.items.get_mut(id as usize)?.as_mut()
    }
}

/// The (predicate, subject) of a bucket. `None` is a wildcard.
type BucketKey = (Option<NamedNode>, Option<Term>);

impl<K> Default for ReadIndex<K> {
    fn default() -> Self {
        ReadIndex {
            patterns: Slots::default(),
            pattern_ids: HashMap::default(),
            buckets: HashMap::new(),
            sets: Slots::default(),
            set_ids: HashMap::new(),
            held: HashMap::new(),
        }
    }
}

impl<K: Clone + Eq + Hash> ReadIndex<K> {
    /// Replaces the patterns of `key` with those of `reads`.
    pub fn set(&mut self, key: &K, reads: &ReadSet) {
        self.remove(key);
        if reads.is_empty() {
            return;
        }
        let mut ids: Vec<u32> = reads
            .patterns
            .iter()
            .map(|pattern| match self.pattern_ids.get(pattern) {
                Some(id) => *id,
                None => self.add(pattern),
            })
            .collect();
        ids.sort_unstable();
        ids.dedup();
        // A new pattern makes a new read set, so an existing read set refers
        // only to existing patterns.
        let set = match self.set_ids.get(&ids[..]) {
            Some(set) => *set,
            None => {
                let patterns: Arc<[u32]> = ids.into();
                let set = self.sets.insert(Set {
                    patterns: patterns.clone(),
                    readers: HashSet::new(),
                });
                for id in patterns.iter() {
                    if let Some(p) = self.patterns.get_mut(*id) {
                        p.sets.insert(set);
                    }
                }
                self.set_ids.insert(patterns, set);
                set
            }
        };
        if let Some(s) = self.sets.get_mut(set) {
            s.readers.insert(key.clone());
        }
        self.held.insert(key.clone(), set);
    }

    /// Stores a new distinct pattern in no read set and returns its id.
    fn add(&mut self, pattern: &Shared) -> u32 {
        let pattern = pattern.clone();
        let id = self.patterns.insert(Pattern {
            pattern: pattern.clone(),
            sets: HashSet::new(),
        });
        self.buckets
            .entry((pattern.p.clone(), pattern.s.clone()))
            .or_default()
            .push(id);
        self.pattern_ids.insert(pattern, id);
        id
    }

    /// The patterns of `key`, in no set order.
    pub fn patterns(&self, key: &K) -> Vec<ReadPattern> {
        let Some(set) = self.held.get(key).and_then(|s| self.sets.get(*s)) else {
            return Vec::new();
        };
        set.patterns
            .iter()
            .filter_map(|id| self.patterns.get(*id))
            .map(|p| (*p.pattern.pattern).clone())
            .collect()
    }

    /// Removes all patterns of `key`. A read set or a pattern that no key
    /// reads any more leaves the index.
    pub fn remove(&mut self, key: &K) {
        let Some(id) = self.held.remove(key) else {
            return;
        };
        let Some(set) = self.sets.get_mut(id) else {
            return;
        };
        set.readers.remove(key);
        if !set.readers.is_empty() {
            return;
        }
        let Some(set) = self.sets.take(id) else {
            return;
        };
        self.set_ids.remove(&set.patterns[..]);
        for pid in set.patterns.iter() {
            let Some(p) = self.patterns.get_mut(*pid) else {
                continue;
            };
            p.sets.remove(&id);
            if !p.sets.is_empty() {
                continue;
            }
            let pattern = p.pattern.clone();
            self.patterns.take(*pid);
            self.pattern_ids.remove(&pattern);
            let bucket = (pattern.p.clone(), pattern.s.clone());
            if let Some(ids) = self.buckets.get_mut(&bucket) {
                ids.retain(|i| i != pid);
                if ids.is_empty() {
                    self.buckets.remove(&bucket);
                }
            }
        }
    }

    pub fn clear(&mut self) {
        *self = Self::default();
    }

    /// Adds to `out` each key with a pattern that contains `quad` and for
    /// which `admit` accepts the pattern. `admit` checks the guards
    /// ([`ReadPattern::admits`]) against the dataset of the key.
    pub fn affected(
        &self,
        quad: &Quad,
        mut admit: impl FnMut(&ReadPattern, &K) -> bool,
        out: &mut HashSet<K>,
    ) {
        let s = Some(Term::from(quad.subject.clone()));
        let p = Some(quad.predicate.clone());
        for bucket in [(p.clone(), s.clone()), (p, None), (None, s), (None, None)] {
            for id in self.buckets.get(&bucket).into_iter().flatten() {
                let Some(p) = self.patterns.get(*id).filter(|p| p.pattern.matches(quad)) else {
                    continue;
                };
                for set in p.sets.iter().filter_map(|s| self.sets.get(*s)) {
                    for key in &set.readers {
                        if !out.contains(key) && admit(&p.pattern, key) {
                            out.insert(key.clone());
                        }
                    }
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxrdf::GraphName;

    fn n(local: &str) -> NamedNode {
        NamedNode::new(format!("urn:t#{local}")).unwrap()
    }

    fn pat(s: Option<&str>, p: Option<&str>) -> ReadPattern {
        ReadPattern {
            s: s.map(|s| n(s).into()),
            p: p.map(n),
            g: Some(GraphName::DefaultGraph),
            ..Default::default()
        }
    }

    fn affected(index: &ReadIndex<u32>, quad: &Quad) -> Vec<u32> {
        let mut out = HashSet::new();
        index.affected(quad, |_, _| true, &mut out);
        let mut out: Vec<u32> = out.into_iter().collect();
        out.sort();
        out
    }

    fn quad(s: &str, p: &str) -> Quad {
        Quad::new(n(s), n(p), n("o"), GraphName::DefaultGraph)
    }

    #[test]
    fn index_finds_exact_and_wildcard_readers() {
        let mut index: ReadIndex<u32> = ReadIndex::default();
        for (key, pattern) in [
            (1, pat(Some("s"), Some("p"))),
            (2, pat(None, Some("p"))),
            (3, pat(None, None)),
            (4, pat(Some("other"), Some("p"))),
        ] {
            let mut set = ReadSet::default();
            set.insert(pattern);
            index.set(&key, &set);
        }
        assert_eq!(affected(&index, &quad("s", "p")), vec![1, 2, 3]);
        assert_eq!(affected(&index, &quad("s", "q")), vec![3]);
        index.remove(&3);
        assert_eq!(affected(&index, &quad("s", "q")), Vec::<u32>::new());
    }

    #[test]
    fn index_keeps_a_shared_pattern_once_until_its_last_reader_goes() {
        let mut index: ReadIndex<u32> = ReadIndex::default();
        let mut set = ReadSet::default();
        set.insert(pat(Some("s"), Some("p")));
        index.set(&1, &set);
        index.set(&2, &set);
        assert_eq!(index.pattern_ids.len(), 1);
        assert_eq!(index.set_ids.len(), 1);
        index.remove(&1);
        assert_eq!(affected(&index, &quad("s", "p")), vec![2]);
        index.remove(&2);
        assert!(index.pattern_ids.is_empty());
        assert!(index.buckets.is_empty());
        assert!(index.patterns(&2).is_empty());
    }

    #[test]
    fn a_reader_the_admit_check_refuses_is_not_affected() {
        let mut index: ReadIndex<u32> = ReadIndex::default();
        let mut set = ReadSet::default();
        set.insert(pat(None, Some("p")));
        index.set(&1, &set);
        index.set(&2, &set);
        let mut out = HashSet::new();
        index.affected(&quad("s", "p"), |_, key| *key == 2, &mut out);
        assert_eq!(out, HashSet::from([2]));
    }
}
