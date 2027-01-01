//! RGA (Replicated Growable Array) ordering over parent-sourced entries.
//!
//! Each item records the item it follows. Concurrent inserts at the same
//! predecessor fork, and reconstruction linearises the fork deterministically by
//! `pid`.
//!
//! # Why a linked list rather than fractional indices
//!
//! On the criteria usually cited — no chain traversal, O(1) moves, no cleanup —
//! fractional indexing wins. It is not chosen because `{item, after, pid}`
//! **encodes the causal graph** and a position string destroys it: two entries
//! sharing an `after` are a fork, and an entry whose `after` names an item from
//! another fork is a merge. That is what a future partitioned-conversation view
//! needs, where linearising two independently-coherent threads renders both
//! unreadable. It is the property not to trade away.

use std::collections::{HashMap, HashSet};

use super::types::{make_pid, OrderingDiff, OrderingEntry, LIST_HEAD};
use super::OrderingStrategy;

pub struct LinkedListStrategy;

impl LinkedListStrategy {
    pub fn new() -> Self {
        LinkedListStrategy
    }
}

impl Default for LinkedListStrategy {
    fn default() -> Self {
        Self::new()
    }
}

/// Rank two entries for the same item.
///
/// `pid` decides it, and `after` is the tiebreak that makes the comparison a
/// **total** order. A pid is `{timestamp}_{seq}_{did}`, so two agents can never
/// mint the same one — but one agent can: `seq` restarts at zero on every call,
/// so two separate saves landing in the same millisecond produce equal pids. On
/// a `>`-only comparison equal pids are resolved by whichever entry the loop
/// reaches first, i.e. by link arrival order, and peers do not share that. Two
/// peers would seat the same item differently and stay that way.
///
/// Which of the two wins is arbitrary — equal pids carry no information about
/// which came first — but *every peer choosing the same one* is the invariant
/// that matters, and it is the one a pid alone does not give.
fn resolution_key(entry: &OrderingEntry) -> (&str, &str) {
    (
        entry.pid.as_str(),
        entry.after.as_deref().unwrap_or(LIST_HEAD),
    )
}

/// Keep one entry per item — the highest `pid` wins.
///
/// This is what resolves a concurrent move: two agents each add an entry for the
/// same item, and every peer picks the same one. It is also why nothing is ever
/// deleted; superseded entries are simply never selected.
fn latest_per_item(ordering: &[OrderingEntry]) -> Vec<&OrderingEntry> {
    let mut winners: HashMap<&str, &OrderingEntry> = HashMap::new();
    for entry in ordering {
        winners
            .entry(entry.item.as_str())
            .and_modify(|best| {
                if resolution_key(entry) > resolution_key(best) {
                    *best = entry;
                }
            })
            .or_insert(entry);
    }
    let mut out: Vec<&OrderingEntry> = winners.into_values().collect();
    // Deterministic input order for everything downstream.
    out.sort_by(|a, b| a.item.cmp(&b.item));
    out
}

/// `items` with each item once, at its last position. A caller may name an item twice, and
/// the last position is the one that counts. Written as given, the two entries of one item
/// can close a loop with the items between them.
fn last_occurrences(items: &[String]) -> Vec<String> {
    let mut seen: HashSet<&str> = HashSet::new();
    let mut out: Vec<String> = items
        .iter()
        .rev()
        .filter(|item| seen.insert(item.as_str()))
        .cloned()
        .collect();
    out.reverse();
    out
}

impl OrderingStrategy for LinkedListStrategy {
    fn reconstruct(
        &self,
        data_links: &[(String, String)],
        ordering: &[OrderingEntry],
    ) -> Vec<String> {
        let members: HashSet<&str> = data_links.iter().map(|(t, _)| t.as_str()).collect();
        let winners = latest_per_item(ordering);

        // predecessor → the items claiming to follow it.
        let mut after_map: HashMap<&str, Vec<&OrderingEntry>> = HashMap::new();
        for entry in &winners {
            let key = entry.after.as_deref().unwrap_or(LIST_HEAD);
            after_map.entry(key).or_default().push(entry);
        }
        // Concurrent inserts at one predecessor are a fork; higher pid first, so
        // every peer linearises it the same way. `item` breaks a pid tie, which
        // makes this sort total on its own rather than leaning on
        // `latest_per_item` having already sorted its output by item — that
        // holds today, but it is a guarantee established two functions away,
        // and a tie falling through to a stable sort would resolve by input
        // order, which here is link arrival order.
        for followers in after_map.values_mut() {
            followers.sort_by(|a, b| b.pid.cmp(&a.pid).then_with(|| b.item.cmp(&a.item)));
        }

        let mut out: Vec<String> = Vec::new();
        let mut visited: HashSet<&str> = HashSet::new();
        walk_followers(LIST_HEAD, &members, &after_map, &mut visited, &mut out);

        // Whatever the head could not reach: two agents that move
        // already-placed members at the same time can write entries that
        // point at each other, and the merged winners close into a loop no
        // walk enters — reaching it would mean following an `after` edge into
        // it, which is the loop itself. Break each loop at its lowest
        // (pid, item) entry — the oldest claim — so that member forfeits its
        // `after` and opens the run while every other member keeps its
        // recorded predecessor. Peers holding the same entries read the same
        // order whatever the links' arrival order, and no member repeats,
        // because `visited` carries over from the head walk.
        for start in broken_cycle_starts(&winners, &visited) {
            if visited.insert(start.item.as_str()) {
                walk_followers(
                    start.item.as_str(),
                    &members,
                    &after_map,
                    &mut visited,
                    &mut out,
                );
            }
        }

        // Members with no surviving entry go last, oldest first. Covers the
        // unordered→ordered migration, a peer that wrote data links without
        // ordering ones, a crash between the two writes — and a chain that
        // dead-ends at an item with no entry, whose followers land here.
        let mut unpositioned: Vec<&(String, String)> = data_links
            .iter()
            .filter(|(t, _)| !visited.contains(t.as_str()))
            .collect();
        unpositioned.sort_by(|a, b| a.1.cmp(&b.1).then_with(|| a.0.cmp(&b.0)));
        let mut seen_tail: HashSet<&str> = HashSet::new();
        for (target, _) in unpositioned {
            if seen_tail.insert(target.as_str()) {
                out.push(target.clone());
            }
        }

        out
    }

    fn generate_full(
        &self,
        items: &[String],
        predicate: &str,
        agent_did: &str,
        now_ms: u64,
    ) -> Vec<OrderingEntry> {
        let items = last_occurrences(items);
        let mut entries = Vec::with_capacity(items.len());
        let mut previous = LIST_HEAD.to_string();
        for (i, item) in items.iter().enumerate() {
            entries.push(OrderingEntry {
                predicate: predicate.to_string(),
                item: item.clone(),
                pid: make_pid(now_ms, i as u64, agent_did),
                after: Some(previous.clone()),
                position: None,
            });
            previous = item.clone();
        }
        entries
    }

    fn diff(
        &self,
        current_ordering: &[OrderingEntry],
        current_members: &[(String, String)],
        desired_items: &[String],
        predicate: &str,
        agent_did: &str,
        now_ms: u64,
    ) -> OrderingDiff {
        let desired_items = last_occurrences(desired_items);
        // What the order *would* be after this save if no new entry were
        // written: the existing entries, read against the membership the save
        // is establishing. Items being added have no link timestamp yet, so
        // they are given the one their links are about to get, which sorts them
        // to the tail — where an unpositioned item goes.
        //
        // Two things about that stand-in matter, because this projection is
        // what decides whether an entry can be *skipped*, and a projection that
        // errs optimistically ships a wrong order in silence.
        //
        // It is in the link format. `reconstruct` orders the unpositioned tail
        // by string comparison and links carry RFC3339 milliseconds, so a
        // zero-padded number sorts before every existing member ('0' < '2')
        // rather than after them — projecting a new item at the head of the
        // tail instead of the end of it.
        //
        // And every new item gets the *same* value rather than a spread, so the
        // tail sort falls through to its target-URI tiebreak. That is the worst
        // case the real write can produce: its links may land on distinct
        // milliseconds and read back in array order, or collide onto one and
        // read back by URI. Projecting the collision can write an entry that
        // turns out to have been unnecessary, which is inert. Projecting the
        // spread would skip one that turns out to be needed, which is not.
        let new_item_ts = rfc3339_millis(now_ms);
        let known_ts: HashMap<&str, &str> = current_members
            .iter()
            .map(|(t, ts)| (t.as_str(), ts.as_str()))
            .collect();
        let projected_members: Vec<(String, String)> = desired_items
            .iter()
            .map(|item| {
                let ts = known_ts
                    .get(item.as_str())
                    .map(|s| s.to_string())
                    .unwrap_or_else(|| new_item_ts.clone());
                (item.clone(), ts)
            })
            .collect();
        let projected = self.reconstruct(&projected_members, current_ordering);

        // A member that already has an entry, whose predecessor in this
        // projection is the one the desired order asks for, needs nothing
        // new. That covers a save that changed nothing and a removal — the
        // data link going away is the whole deletion, and the stale entry is
        // inert because `reconstruct` walks it without emitting it.
        //
        // A member with *no* entry is not that case, even when the projection
        // already equals the desired array. The projection is a timestamp
        // sort. The include path that names a target class does not sort by
        // link timestamp: it keeps the getter's own row order, and two links
        // signed in one millisecond tie. Skipping the entry there is how the
        // first ordered writes in a perspective come back swapped.
        // Record a position for every desired member that does not have one.
        let winners = latest_per_item(current_ordering);
        let recorded: HashMap<&str, &OrderingEntry> =
            winners.iter().map(|e| (e.item.as_str(), *e)).collect();
        let desired_pos: HashMap<&str, usize> = desired_items
            .iter()
            .enumerate()
            .map(|(i, item)| (item.as_str(), i))
            .collect();

        // Write an entry for every item whose predecessor is not already what
        // the desired order asks for.
        //
        // Not a longest-increasing-subsequence diff, which is what an earlier
        // draft of this called for. LIS answers "which items are already in the
        // right relative order", and for a linked list that is the wrong
        // question: `after` is a pointer, so moving one item silently changes
        // the predecessor of the item that followed it. Leaving that neighbour
        // alone because it was in the LIS leaves it pointing at the moved item —
        // producing, in the simplest reordering there is (`[A,B,C,D]` →
        // `[A,C,B,D]`), a chain where B follows C and C follows B.
        //
        // Comparing predecessors gets the same economy honestly: an untouched
        // run costs nothing because every predecessor in it still matches, one
        // append costs one entry, and one move costs about three — the item, the
        // one it left, and the one it landed behind.
        let projected_predecessors = predecessors(&projected);
        let mut add = Vec::new();
        let mut previous = LIST_HEAD.to_string();
        let mut seq = 0u64;
        for (i, item) in desired_items.iter().enumerate() {
            // Only a recorded entry can be "already there". An unrecorded
            // member that the timestamp projection happens to place correctly
            // still needs an entry: the getter-backed read will not repeat
            // that projection.
            //
            // A recorded one is not kept blindly: its `after` has to descend
            // the desired order — the head, a member placed before it, or a
            // name outside this collection (a removed item's entry is inert
            // and keeps traversing). A pointer at a member the desired order
            // puts *later* is the edge a merged loop is made of: keeping it
            // seals the loop in, and the head walk can never reach the items
            // it strands. Restating it is what lets the next save after a
            // cycle write a chain without one — every member edge the save
            // keeps or writes then points backwards in the desired order, and
            // a graph of such edges cannot close. A pointer off the
            // collection is the narrow exception: its chain can re-enter this
            // order through an entry nobody rewrote, so a loop can still be
            // stored by conspiring edges — as one always could; that shape is
            // how a removed item's entry stays useful, so it stays.
            let already_there = recorded
                .get(item.as_str())
                .map(|entry| {
                    let descends = match entry.after.as_deref() {
                        None | Some(LIST_HEAD) => true,
                        Some(target) => desired_pos.get(target).map(|&j| j < i).unwrap_or(true),
                    };
                    descends
                        && projected_predecessors
                            .get(item.as_str())
                            .map(|p| p == &previous)
                            .unwrap_or(false)
                })
                .unwrap_or(false);
            if !already_there {
                add.push(OrderingEntry {
                    predicate: predicate.to_string(),
                    item: item.clone(),
                    pid: make_pid(now_ms, seq, agent_did),
                    after: Some(previous.clone()),
                    position: None,
                });
                seq += 1;
            }
            previous = item.clone();
        }

        // The comparison above reads the order as it was before this save. The new entries
        // can move a member whose own entry was kept: one that shares its `after` with
        // another member goes behind the newer of the two. So read back what the save
        // produces, and write the whole chain when it is not the order asked for.
        let mut after_save = current_ordering.to_vec();
        after_save.extend(add.iter().cloned());
        if self.reconstruct(&projected_members, &after_save) != desired_items {
            add = self.generate_full(&desired_items, predicate, agent_did, now_ms);
        }

        OrderingDiff { add }
    }

    fn generate_append(
        &self,
        item_uri: &str,
        current_ordering: &[OrderingEntry],
        current_members: &[(String, String)],
        predicate: &str,
        agent_did: &str,
        now_ms: u64,
    ) -> OrderingEntry {
        let order = self.reconstruct(current_members, current_ordering);
        let after = order
            .last()
            .cloned()
            .unwrap_or_else(|| LIST_HEAD.to_string());
        OrderingEntry {
            predicate: predicate.to_string(),
            item: item_uri.to_string(),
            pid: make_pid(now_ms, 0, agent_did),
            after: Some(after),
            position: None,
        }
    }
}

/// A millisecond epoch in the format link timestamps are written in.
///
/// Must stay in step with `agent::create_signed_expression`, which stamps every
/// link with `to_rfc3339_opts(SecondsFormat::Millis, true)`. `diff` compares
/// projected members against stored ones by string, so a projection in any
/// other format is not comparable with the data it is standing in for.
///
/// The fallback is unreachable for any clock this runs on — it needs a
/// millisecond epoch outside chrono's calendar range — but it substitutes a
/// timestamp the caller did not ask for, which would show up as a projection
/// that silently disagrees with the links it stands in for. Say so if it ever
/// fires.
///
/// The conversion is checked rather than an `as` cast for the same reason: a
/// `u64` past `i64::MAX` wraps to a negative epoch, which chrono accepts as a
/// pre-1970 date, so the cast would hand back a plausible timestamp for exactly
/// the input the fallback is here to catch.
fn rfc3339_millis(ms: u64) -> String {
    i64::try_from(ms)
        .ok()
        .and_then(chrono::DateTime::from_timestamp_millis)
        .unwrap_or_else(|| {
            log::error!(
                "ordering: timestamp {ms} is out of range for RFC3339 rendering; \
                 projecting new members at the current time instead"
            );
            chrono::Utc::now()
        })
        .to_rfc3339_opts(chrono::SecondsFormat::Millis, true)
}

/// Each item mapped to the item before it in `order` (or the head).
fn predecessors(order: &[String]) -> HashMap<&str, String> {
    let mut out = HashMap::new();
    let mut previous = LIST_HEAD.to_string();
    for item in order {
        out.insert(item.as_str(), previous.clone());
        previous = item.clone();
    }
    out
}

/// Depth-first from `start`, emitting members on visit. The explicit stack
/// keeps a long collection off the call stack, and `visited` — marked when an
/// item is pushed, shared by every caller — makes a loop one lap rather than
/// a hang or a double emit.
///
/// Emitting when an item is *popped* rather than when it is pushed is what
/// makes a fork come out in pid order: the whole of the higher-pid branch has
/// to be walked before the lower-pid sibling is reached.
fn walk_followers<'a>(
    start: &'a str,
    members: &HashSet<&'a str>,
    after_map: &HashMap<&'a str, Vec<&'a OrderingEntry>>,
    visited: &mut HashSet<&'a str>,
    out: &mut Vec<String>,
) {
    let mut stack: Vec<&'a str> = vec![start];
    while let Some(current) = stack.pop() {
        // An entry whose item is not in the collection is traversed — later
        // items may hang off it — but not emitted. This is what makes
        // tombstones unnecessary: the data links already say who is a member.
        if current != LIST_HEAD && members.contains(current) {
            out.push(current.to_string());
        }
        if let Some(followers) = after_map.get(current) {
            // Pushed in reverse so the highest pid is popped first.
            for entry in followers.iter().rev() {
                let item = entry.item.as_str();
                if visited.insert(item) {
                    stack.push(item);
                }
            }
        }
    }
}

/// The entry at which each broken run begins, in the order the runs emit —
/// one per loop the walk from the head could not reach.
///
/// Every entry holds one `after`, so the unreachable part of the graph is a
/// set of components and each component holds at most one loop. A component
/// whose `after` chains end — at the head, or at an item with no entry — is
/// acyclic and keeps its tail behaviour; a component whose chains close is
/// cyclic, and its loop's lowest `(pid, item)` entry is its break point: the
/// oldest claim in the ring is the one to forfeit. Pid first because
/// concurrent saves disagree most often on which single save's entries won —
/// letting the newest entries keep their neighbours — and `item` after it
/// because an agent writing twice in one millisecond can mint equal pids.
fn broken_cycle_starts<'a>(
    winners: &[&'a OrderingEntry],
    visited: &HashSet<&str>,
) -> Vec<&'a OrderingEntry> {
    let by_item: HashMap<&str, &'a OrderingEntry> =
        winners.iter().map(|e| (e.item.as_str(), *e)).collect();

    /// Where an `after` chain ends once walked to its end: the head or a
    /// memberless name makes the whole chain's component acyclic; arriving
    /// back on the chain itself makes it cyclic.
    #[derive(Clone, Copy, PartialEq)]
    enum Chain {
        Walking,
        Acyclic,
        Cyclic,
    }
    use Chain::{Acyclic, Cyclic, Walking};

    let mut state: HashMap<&str, Chain> = HashMap::new();
    let mut starts: Vec<&'a OrderingEntry> = Vec::new();
    for entry in winners {
        if visited.contains(entry.item.as_str()) || state.contains_key(entry.item.as_str()) {
            continue;
        }
        // Follow `after` pointers until the chain ends or meets a labelled
        // node, labelling every node on the way.
        let mut path: Vec<&str> = Vec::new();
        let mut at: HashMap<&str, usize> = HashMap::new();
        let mut item = entry.item.as_str();
        let mut cyclic = false;
        loop {
            if visited.contains(item) {
                break;
            }
            let Some(next) = by_item.get(item).copied() else {
                break;
            };
            match state.get(item).copied() {
                None => {
                    state.insert(item, Walking);
                    at.insert(item, path.len());
                    path.push(item);
                    item = next.after.as_deref().unwrap_or(LIST_HEAD);
                }
                Some(Walking) => {
                    // The chain arrived back on itself: the suffix from `item`
                    // on is the loop, and its lowest entry opens the run.
                    let cut = path[at[item]..]
                        .iter()
                        .map(|n| by_item[n])
                        .min_by(|a, b| a.pid.cmp(&b.pid).then_with(|| a.item.cmp(&b.item)))
                        .expect("a loop's path is never empty");
                    starts.push(cut);
                    cyclic = true;
                    break;
                }
                Some(Cyclic) => {
                    cyclic = true;
                    break;
                }
                Some(Acyclic) => break,
            }
        }
        for node in path {
            state.insert(node, if cyclic { Cyclic } else { Acyclic });
        }
    }
    starts.sort_by(|a, b| a.pid.cmp(&b.pid).then_with(|| a.item.cmp(&b.item)));
    starts
}
