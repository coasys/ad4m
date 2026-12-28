//! The walk that tells what one revision holds that another does not.
//!
//! Every entry carries a `generation` (`PerspectiveDiffEntryReference::generation`): a parent
//! has a lower generation than its child. The walk takes the entry of the highest generation
//! first from a queue, so it has seen every child of an entry when it takes the entry itself, and
//! the set of revisions that reach the entry is final. It stops when no entry that only `theirs`
//! reaches is left in the queue. Its cost follows the entries newer than the merge bases of the
//! two revisions, not the length of the history.
use perspective_diff_sync_integrity::PerspectiveDiffEntryReference;
use std::collections::{BinaryHeap, HashMap};
use std::marker::PhantomData;

use crate::errors::{SocialContextError, SocialContextResult};
use crate::retriever::PerspectiveDiffRetreiver;
use crate::Hash;

/// Reached from the `base` revision.
const OURS: u8 = 0b01;
/// Reached from the `theirs` revision.
const THEIRS: u8 = 0b10;

/// What the revision `theirs` holds that the revision `base` does not, and how the two relate.
pub(crate) struct Gap {
    /// `theirs` is an ancestor of `base`.
    pub base_has_theirs: bool,
    /// `base` is an ancestor of `theirs`.
    pub theirs_has_base: bool,
    /// The entries of `theirs` that `base` does not hold, oldest first. `base` is not one of them.
    pub unseen: Vec<(Hash, PerspectiveDiffEntryReference)>,
}

/// Where one walk stands: who reaches an entry, the entries still to take, and how many of them
/// only `theirs` reaches.
#[derive(Default)]
struct Walk {
    reached: HashMap<Hash, Reached>,
    queue: BinaryHeap<(u64, Hash)>,
    theirs_only_in_queue: usize,
}

struct Reached {
    flags: u8,
    queued: bool,
}

/// The entries that the walks of one call load. Each entry is loaded once per `History`, however
/// many walks ask for it.
pub(crate) struct History<Retriever> {
    entries: HashMap<Hash, PerspectiveDiffEntryReference>,
    retriever: PhantomData<Retriever>,
}

impl<Retriever: PerspectiveDiffRetreiver> History<Retriever> {
    pub fn new() -> Self {
        History {
            entries: HashMap::new(),
            retriever: PhantomData,
        }
    }

    fn entry(&mut self, hash: &Hash) -> SocialContextResult<&PerspectiveDiffEntryReference> {
        if !self.entries.contains_key(hash) {
            let entry = Retriever::get::<PerspectiveDiffEntryReference>(hash.clone())?;
            self.entries.insert(hash.clone(), entry);
        }
        Ok(&self.entries[hash])
    }

    /// Marks `hash` as reached by `flags`, and queues it when the walk meets it first.
    fn reach(&mut self, walk: &mut Walk, hash: &Hash, flags: u8) -> SocialContextResult<()> {
        if let Some(known) = walk.reached.get_mut(hash) {
            if !known.queued && known.flags | flags != known.flags {
                return Err(SocialContextError::InternalError(
                    "An entry has a generation that is not above the generation of its parent",
                ));
            }
            if known.queued && known.flags == THEIRS && flags & OURS != 0 {
                walk.theirs_only_in_queue -= 1;
            }
            known.flags |= flags;
            return Ok(());
        }
        let generation = self.entry(hash)?.generation;
        walk.reached.insert(
            hash.clone(),
            Reached {
                flags,
                queued: true,
            },
        );
        walk.queue.push((generation, hash.clone()));
        if flags == THEIRS {
            walk.theirs_only_in_queue += 1;
        }
        Ok(())
    }

    /// Takes entries from the queue until no entry that only `theirs` reaches is left. Returns
    /// those entries newest first, and the bases: entries that `is_base` accepts. A base is not
    /// one of the entries; the walk takes every ancestor of it as held by `base`.
    fn drain(
        &mut self,
        walk: &mut Walk,
        is_base: &mut dyn FnMut(&Hash, &PerspectiveDiffEntryReference) -> SocialContextResult<bool>,
    ) -> SocialContextResult<(Vec<Hash>, Vec<Hash>)> {
        let mut newest_first = vec![];
        let mut bases = vec![];
        while walk.theirs_only_in_queue > 0 {
            let (_, hash) = walk
                .queue
                .pop()
                .ok_or(SocialContextError::InternalError("The walk queue ran empty"))?;
            let reached = walk
                .reached
                .get_mut(&hash)
                .ok_or(SocialContextError::InternalError("A queued entry was not reached"))?;
            reached.queued = false;
            let mut flags = reached.flags;
            let entry = self.entry(&hash)?;
            if flags == THEIRS {
                walk.theirs_only_in_queue -= 1;
                if is_base(&hash, entry)? {
                    bases.push(hash.clone());
                    flags = OURS;
                } else {
                    newest_first.push(hash.clone());
                }
            }
            let parents = entry.parents.clone().unwrap_or_default();
            for parent in &parents {
                self.reach(walk, parent, flags)?;
            }
        }
        Ok((newest_first, bases))
    }

    /// The entries of `head` that no base holds, oldest first, and the bases. `is_base` tells
    /// whether an entry other than `head` stands for all its ancestors (a snapshot). A base that
    /// another base holds is not returned. The cost follows the entries newer than the bases.
    pub fn since_bases(
        &mut self,
        head: &Hash,
        is_base: &mut dyn FnMut(&Hash, &PerspectiveDiffEntryReference) -> SocialContextResult<bool>,
    ) -> SocialContextResult<(Vec<(Hash, PerspectiveDiffEntryReference)>, Vec<Hash>)> {
        let mut walk = Walk::default();
        self.reach(&mut walk, head, THEIRS)?;
        let (newest_first, bases) =
            self.drain(&mut walk, &mut |hash, entry| {
                if hash == head {
                    Ok(false)
                } else {
                    is_base(hash, entry)
                }
            })?;
        let mut unseen = Vec::with_capacity(newest_first.len());
        for hash in newest_first.into_iter().rev() {
            let entry = self.entry(&hash)?.clone();
            unseen.push((hash, entry));
        }
        Ok((unseen, bases))
    }

    /// The entries of `theirs` that `base` does not hold, and how the two relate.
    pub fn gap(&mut self, theirs: &Hash, base: &Hash) -> SocialContextResult<Gap> {
        if theirs == base {
            return Ok(Gap {
                base_has_theirs: true,
                theirs_has_base: false,
                unseen: vec![],
            });
        }
        let mut walk = Walk::default();
        self.reach(&mut walk, base, OURS)?;
        self.reach(&mut walk, theirs, THEIRS)?;

        let (newest_first, _) = self.drain(&mut walk, &mut |_, _| Ok(false))?;

        let flags_of = |hash: &Hash| walk.reached.get(hash).map_or(0, |reached| reached.flags);
        if flags_of(theirs) & OURS != 0 {
            return Ok(Gap {
                base_has_theirs: true,
                theirs_has_base: false,
                unseen: vec![],
            });
        }
        let theirs_has_base = flags_of(base) & THEIRS != 0;
        let mut unseen = Vec::with_capacity(newest_first.len());
        for hash in newest_first.into_iter().rev() {
            let entry = self.entry(&hash)?.clone();
            unseen.push((hash, entry));
        }
        Ok(Gap {
            base_has_theirs: false,
            theirs_has_base,
            unseen,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::retriever::{
        node_id_hash, MockPerspectiveGraph, PerspectiveDiffRetreiver, GET_COUNT,
        GLOBAL_MOCKED_GRAPH,
    };
    use perspective_diff_sync_integrity::PerspectiveDiff;
    use std::collections::HashSet;
    use std::sync::atomic::Ordering;

    fn node(name: &str) -> Hash {
        node_id_hash(&dot_structures::Id::Plain(String::from(name)))
    }

    fn load(dot: &str) {
        *GLOBAL_MOCKED_GRAPH.lock().unwrap() = MockPerspectiveGraph::from_dot(dot).unwrap();
    }

    /// Every ancestor of `start`, `start` included, by a walk over the whole graph.
    fn ancestors(start: &Hash) -> HashSet<Hash> {
        let mut seen = HashSet::new();
        let mut stack = vec![start.clone()];
        while let Some(hash) = stack.pop() {
            if seen.insert(hash.clone()) {
                let entry =
                    MockPerspectiveGraph::get::<PerspectiveDiffEntryReference>(hash).unwrap();
                stack.extend(entry.parents.unwrap_or_default());
            }
        }
        seen
    }

    /// The walk gives what a walk over the whole graph gives, and `unseen` is what the test
    /// expects, in an order that puts a parent before its children.
    fn assert_gap(theirs: &str, base: &str, unseen: &[&str]) {
        let (theirs, base) = (node(theirs), node(base));
        let gap = History::<MockPerspectiveGraph>::new()
            .gap(&theirs, &base)
            .unwrap();

        let theirs_all = ancestors(&theirs);
        let base_all = ancestors(&base);
        assert_eq!(gap.base_has_theirs, base_all.contains(&theirs));
        assert_eq!(
            gap.theirs_has_base,
            !gap.base_has_theirs && theirs_all.contains(&base)
        );
        let expected: HashSet<Hash> = if gap.base_has_theirs {
            HashSet::new()
        } else {
            theirs_all.difference(&base_all).cloned().collect()
        };
        let got: HashSet<Hash> = gap.unseen.iter().map(|(hash, _)| hash.clone()).collect();
        assert_eq!(got, expected);
        assert_eq!(gap.unseen.len(), expected.len(), "an entry came twice");
        assert_eq!(got, unseen.iter().map(|name| node(name)).collect());

        let mut placed = HashSet::new();
        for (hash, entry) in &gap.unseen {
            for parent in entry.parents.iter().flatten() {
                assert!(
                    placed.contains(parent) || !got.contains(parent),
                    "a parent comes after its child"
                );
            }
            placed.insert(hash.clone());
        }
    }

    #[test]
    fn a_fork_gives_the_entries_of_the_other_branch() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            6
            7
            8
            9
            10
            11
            12
            1 -> 0
            2 -> 1
            3 -> 2
            4 -> 3
            5 -> 4
            6 -> 5
            7 -> 1
            8 -> 7
            9 -> 8
            10 -> 9
            11 -> 10
            12 -> 11
        }"#,
        );
        assert_gap("12", "6", &["7", "8", "9", "10", "11", "12"]);
        assert_gap("6", "12", &["2", "3", "4", "5", "6"]);
    }

    #[test]
    fn a_descendant_of_a_merge_gives_the_merge_and_the_other_branch() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            6
            7
            8
            9
            10
            11
            12
            13
            1 -> 0
            2 -> 1
            3 -> 2
            4 -> 3
            5 -> 4
            6 -> 5
            7 -> 1
            8 -> 7
            9 -> 8
            10 -> 9
            11 -> 10
            12 -> 11
            12 -> 6
            13 -> 12
        }"#,
        );
        assert_gap("13", "6", &["7", "8", "9", "10", "11", "12", "13"]);
    }

    #[test]
    fn branches_from_one_root_are_independent() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            1 -> 0
            2 -> 1
            3 -> 0
            4 -> 0
            5 -> 4
        }"#,
        );
        assert_gap("3", "2", &["3"]);
        assert_gap("5", "2", &["4", "5"]);
    }

    #[test]
    fn a_fork_on_top_of_a_merge_of_two_roots() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            6
            7
            8
            9
            10
            1 -> 0
            2 -> 1
            3 -> 2
            4 -> 3
            5 -> 4
            7 -> 6
            8 -> 7
            9 -> 8
            10 -> 9
            8 -> 0
        }"#,
        );
        assert_gap("5", "10", &["1", "2", "3", "4", "5"]);
        assert_gap("10", "5", &["6", "7", "8", "9", "10"]);
    }

    #[test]
    fn two_unconnected_histories_give_everything() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            6
            7
            8
            9
            10
            1 -> 0
            2 -> 1
            3 -> 2
            4 -> 3
            5 -> 4
            7 -> 6
            8 -> 7
            9 -> 8
            10 -> 9
        }"#,
        );
        assert_gap("5", "10", &["0", "1", "2", "3", "4", "5"]);
    }

    #[test]
    fn the_merge_of_two_branches_gives_one_of_them_and_the_merge() {
        load(
            r#"digraph {
            0
            1
            2
            3
            1 -> 0
            2 -> 0
            3 -> 1
            3 -> 2
        }"#,
        );
        assert_gap("1", "3", &[]);
        assert_gap("3", "1", &["2", "3"]);
    }

    #[test]
    fn a_complex_merge_gives_the_entries_between() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            6
            1 -> 0
            2 -> 0
            3 -> 0
            4 -> 2
            5 -> 4
            5 -> 3
            6 -> 5
        }"#,
        );
        assert_gap("1", "6", &["1"]);
        assert_gap("6", "1", &["2", "3", "4", "5", "6"]);
    }

    #[test]
    fn several_roots_give_all_of_them() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            6
            4 -> 0
            4 -> 1
            5 -> 2
            5 -> 3
            6 -> 4
            6 -> 5
        }"#,
        );
        assert_gap("6", "4", &["2", "3", "5", "6"]);
        assert_gap("6", "2", &["0", "1", "3", "4", "5", "6"]);
    }

    /// The walk stops at the entries `base` holds: it does not read the history below them.
    #[test]
    fn the_walk_does_not_read_below_the_merge_base() {
        let mut dot = String::from("digraph {\n 0\n 1001\n 1002\n");
        for i in 1..=300 {
            dot.push_str(&format!(" {i}\n"));
        }
        for i in 1..=300 {
            dot.push_str(&format!(" {i} -> {}\n", i - 1));
        }
        dot.push_str(" 1001 -> 300\n 1002 -> 1001\n}");
        load(&dot);
        let before = GET_COUNT.load(Ordering::Relaxed);
        let gap = History::<MockPerspectiveGraph>::new()
            .gap(&node("1002"), &node("300"))
            .unwrap();
        let loaded = GET_COUNT.load(Ordering::Relaxed) - before;
        assert_eq!(
            gap.unseen.into_iter().map(|(hash, _)| hash).collect::<Vec<_>>(),
            vec![node("1001"), node("1002")]
        );
        assert!(gap.theirs_has_base);
        assert!(loaded <= 3, "the walk loaded {loaded} entries");
        assert_gap("1002", "300", &["1001", "1002"]);
    }

    /// The entries of `head` that the ancestors of no base hold, and the bases that no other base
    /// holds, by a walk over the whole graph.
    fn assert_since_bases(head: &str, bases: &[&str], unseen: &[&str], kept: &[&str]) {
        let head = node(head);
        let base_hashes: Vec<Hash> = bases.iter().map(|name| node(name)).collect();
        let (got, got_bases) = History::<MockPerspectiveGraph>::new()
            .since_bases(&head, &mut |hash, _| Ok(base_hashes.contains(hash)))
            .unwrap();
        let held: HashSet<Hash> = base_hashes.iter().flat_map(ancestors).collect();
        let by_graph: HashSet<Hash> = ancestors(&head)
            .into_iter()
            .filter(|hash| !held.contains(hash))
            .collect();
        let got_hashes: HashSet<Hash> = got.iter().map(|(hash, _)| hash.clone()).collect();
        assert_eq!(got.len(), got_hashes.len(), "an entry came twice");
        assert_eq!(got_hashes, by_graph);
        assert_eq!(got_hashes, unseen.iter().map(|name| node(name)).collect());
        assert_eq!(
            got_bases.into_iter().collect::<HashSet<_>>(),
            kept.iter().map(|name| node(name)).collect()
        );
    }

    #[test]
    fn a_base_stands_for_its_ancestors_and_a_base_below_it_is_not_returned() {
        let mut dot = String::from("digraph {\n");
        for i in 0..=300 {
            dot.push_str(&format!(" {i}\n"));
        }
        for i in 1..=300 {
            dot.push_str(&format!(" {i} -> {}\n", i - 1));
        }
        dot.push('}');
        load(&dot);
        let names: Vec<String> = (201..=300).map(|i| i.to_string()).collect();
        let names: Vec<&str> = names.iter().map(String::as_str).collect();
        assert_since_bases("300", &["100", "200"], &names, &["200"]);
        // The assertion walks the whole graph itself, so count the walk of `since_bases` alone.
        let before_walk = GET_COUNT.load(Ordering::Relaxed);
        History::<MockPerspectiveGraph>::new()
            .since_bases(&node("300"), &mut |hash, _| Ok(*hash == node("200")))
            .unwrap();
        let loaded = GET_COUNT.load(Ordering::Relaxed) - before_walk;
        assert!(loaded <= 105, "the walk loaded {loaded} entries for 100 new ones");
    }

    #[test]
    fn a_branch_that_forked_below_the_base_is_new() {
        load(
            r#"digraph {
            0
            1
            2
            3
            4
            5
            7
            8
            9
            1 -> 0
            2 -> 1
            3 -> 2
            4 -> 3
            5 -> 4
            7 -> 1
            8 -> 7
            9 -> 5
            9 -> 8
        }"#,
        );
        assert_since_bases("9", &["3"], &["4", "5", "7", "8", "9"], &["3"]);
        assert_since_bases("9", &[], &["0", "1", "2", "3", "4", "5", "7", "8", "9"], &[]);
    }

    /// An entry whose generation is not above its parent's breaks the order the walk relies on.
    #[test]
    fn a_generation_that_does_not_increase_is_an_error() {
        load("digraph {\n 0\n 1\n 1 -> 0\n}");
        let mut graph = GLOBAL_MOCKED_GRAPH.lock().unwrap();
        for (name, generation, parents) in [
            ("2", 5, Some(vec![node("1")])),
            ("3", 0, Some(vec![node("2"), node("1")])),
        ] {
            let entry = PerspectiveDiffEntryReference::new(
                PerspectiveDiff::new(),
                parents,
                generation,
            );
            graph
                .graph_map
                .insert(node(name), entry.try_into().unwrap());
        }
        drop(graph);
        assert!(History::<MockPerspectiveGraph>::new()
            .gap(&node("3"), &node("1"))
            .is_err());
    }
}
