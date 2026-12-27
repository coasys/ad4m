//! Ordering tests, with the concurrent cases stated explicitly.
//!
//! The tombstone-free design rests on one claim — that membership is already
//! derivable from the data links, so a `deleted` flag adds nothing — and CRDT
//! reasoning is exactly where a confident-sounding wrong answer survives review.
//! The `deletion` module below is that claim's evidence.

use super::linked_list::LinkedListStrategy;
use super::types::{make_pid, OrderingEntry, LIST_HEAD};
use super::*;
use itertools::Itertools;

const PRED: &str = "we://children";

fn entry(item: &str, after: &str, pid: &str) -> OrderingEntry {
    OrderingEntry {
        predicate: PRED.to_string(),
        item: item.to_string(),
        pid: pid.to_string(),
        after: Some(after.to_string()),
        position: None,
    }
}

/// Data links as `(target, timestamp)`, timestamps ascending by position.
fn members(items: &[&str]) -> Vec<(String, String)> {
    items
        .iter()
        .enumerate()
        .map(|(i, t)| (t.to_string(), format!("{:016}", 1000 + i)))
        .collect()
}

fn s() -> LinkedListStrategy {
    LinkedListStrategy::new()
}

#[test]
fn ordering_timestamp_moves_past_an_entry_at_the_same_millisecond() {
    let entries = vec![entry("a", LIST_HEAD, &make_pid(1_000, 0, "did:x"))];
    assert_eq!(ordering_timestamp_ms(1_000, &entries), 1_001);
    assert_eq!(ordering_timestamp_ms(999, &entries), 1_001);
    assert_eq!(
        ordering_timestamp_ms(1_002, &entries),
        1_002,
        "a clock already past the newest entry is left alone"
    );
    assert_eq!(ordering_timestamp_ms(1_000, &[]), 1_000);
}

// ---- reconstruction ------------------------------------------------------

#[test]
fn reconstructs_a_simple_chain() {
    let ordering = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("b", "a", "0000000000000002_did:x"),
        entry("c", "b", "0000000000000003_did:x"),
    ];
    assert_eq!(
        s().reconstruct(&members(&["c", "a", "b"]), &ordering),
        vec!["a", "b", "c"],
        "order comes from the chain, not from link order",
    );
}

#[test]
fn empty_collection_is_empty() {
    assert_eq!(s().reconstruct(&[], &[]), Vec::<String>::new());
}

#[test]
fn members_without_entries_are_appended_oldest_first() {
    // The unordered→ordered migration, and any peer that wrote data links
    // without ordering ones.
    let ordering = vec![entry("b", LIST_HEAD, "0000000000000001_did:x")];
    assert_eq!(
        s().reconstruct(&members(&["a", "b", "c"]), &ordering),
        vec!["b", "a", "c"],
        "positioned items first, then the rest by link timestamp",
    );
}

// ---- cycles ---------------------------------------------------------------

#[test]
fn a_cycle_is_broken_at_its_lowest_entry() {
    // `a` and `b` point at each other. `a` carries the lower (pid, item), so
    // it forfeits its `after` claim and opens the broken run while `b` keeps
    // its claim on `a` — the read terminates, loses nothing, and every peer
    // agrees on the same break.
    let ordering = vec![
        entry("a", "b", "0000000000000001_did:x"),
        entry("b", "a", "0000000000000002_did:x"),
    ];
    assert_eq!(
        s().reconstruct(&members(&["a", "b"]), &ordering),
        vec!["a", "b"],
    );
}

#[test]
fn every_arrival_order_of_the_same_entries_reads_one_order() {
    // A peer learns of links in the order they reach it, and no two peers
    // share it — so the same merged set has to reconstruct to one order on
    // all of them. Here: an anchored member, a three-entry loop, and a
    // member hanging off it.
    let ordering = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("z", "x", "0000000000000001_did:y"),
        entry("y", "z", "0000000000000002_did:y"),
        entry("x", "y", "0000000000000003_did:y"),
        entry("f", "x", "0000000000000004_did:y"),
    ];
    let m = members(&["a", "x", "y", "z", "f"]);
    // The loop's lowest (pid, item) entry is `z`'s: `z` opens the run, and
    // `y`, `x` and `f` keep their recorded predecessors.
    let want = vec!["a", "z", "y", "x", "f"];
    for perm in ordering.iter().permutations(ordering.len()) {
        let ordering: Vec<OrderingEntry> = perm.into_iter().cloned().collect();
        assert_eq!(s().reconstruct(&m, &ordering), want);
    }
}

#[test]
fn a_self_reference_is_broken_like_any_other_loop() {
    let ordering = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("z", "z", "0000000000000002_did:x"),
    ];
    assert_eq!(
        s().reconstruct(&members(&["a", "z"]), &ordering),
        vec!["a", "z"],
        "a one-member loop is still broken and still emits its member",
    );
}

#[test]
fn two_loops_break_independently() {
    // {x,y} and {p,q} share no entry; each is broken at its own lowest
    // (pid, item), and the runs emit in that order.
    let ordering = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("y", "x", "0000000000000002_did:x"),
        entry("x", "y", "0000000000000003_did:x"),
        entry("q", "p", "0000000000000004_did:x"),
        entry("p", "q", "0000000000000005_did:x"),
    ];
    assert_eq!(
        s().reconstruct(&members(&["a", "x", "y", "p", "q"]), &ordering),
        vec!["a", "y", "x", "q", "p"],
    );
}

#[test]
fn a_loop_through_removed_members_still_delivers_its_followers() {
    // x and y are gone as members, but their entries still loop — and `f`,
    // which recorded `after: x`, must not be lost with them.
    let ordering = vec![
        entry("x", "y", "0000000000000001_did:x"),
        entry("y", "x", "0000000000000002_did:x"),
        entry("f", "x", "0000000000000003_did:x"),
    ];
    assert_eq!(s().reconstruct(&members(&["f"]), &ordering), vec!["f"],);
}

#[test]
fn members_behind_a_loop_keep_their_recorded_positions() {
    // `f` recorded `after: y`, which later got caught in a merge's loop. The
    // break forfeits only the cut's claim: `f` still lands behind `y`.
    let ordering = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("x", "y", "0000000000000002_did:x"),
        entry("y", "x", "0000000000000003_did:x"),
        entry("f", "y", "0000000000000004_did:x"),
    ];
    assert_eq!(
        s().reconstruct(&members(&["a", "x", "y", "f"]), &ordering),
        vec!["a", "x", "y", "f"],
    );
}

#[test]
fn the_next_save_after_a_cycle_writes_a_plain_chain() {
    // The stored winners loop a→c→b→a, which the read breaks as [a,b,c]. A
    // save restating exactly that order still writes: `a`, the member that
    // opened the run, is the one whose `after` leapt forward, so it is
    // restated onto the head — and what remains is a chain a walk completes.
    let ordering = vec![
        entry("a", "c", "0000000000000001_did:x"),
        entry("c", "b", "0000000000000002_did:x"),
        entry("b", "a", "0000000000000003_did:x"),
    ];
    let m = members(&["a", "b", "c"]);
    let read = s().reconstruct(&m, &ordering);
    assert_eq!(read, vec!["a", "b", "c"]);

    let diff = s().diff(&ordering, &m, &read, PRED, "did:y", 2_000);
    let moved: Vec<&str> = diff.add.iter().map(|e| e.item.as_str()).collect();
    assert_eq!(
        moved,
        vec!["a"],
        "only the member that forfeited its claim is restated",
    );

    let mut repaired = ordering.clone();
    repaired.extend(diff.add);
    assert_eq!(s().reconstruct(&m, &repaired), read);
    assert!(
        s().diff(&repaired, &m, &read, PRED, "did:y", 3_000)
            .add
            .is_empty(),
        "the chain is now plain: restating it writes nothing",
    );
}

// ---- concurrency ---------------------------------------------------------

#[test]
fn concurrent_inserts_at_one_predecessor_linearise_by_pid() {
    // Two agents each insert after `a`, neither having seen the other.
    let ordering = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("b", "a", "0000000000000009_did:agentB"),
        entry("c", "a", "0000000000000005_did:agentA"),
    ];
    assert_eq!(
        s().reconstruct(&members(&["a", "b", "c"]), &ordering),
        vec!["a", "b", "c"],
        "higher pid first, so every peer agrees",
    );
}

#[test]
fn concurrent_moves_of_one_item_resolve_last_write_wins() {
    // A moves `b` after `c`; X moves `b` after `d`. Inherently conflicting —
    // no CRDT merges these — so the requirement is agreement, not correctness.
    let base = vec![
        entry("a", LIST_HEAD, "0000000000000001_did:x"),
        entry("c", "a", "0000000000000002_did:x"),
        entry("d", "c", "0000000000000003_did:x"),
        entry("b", "a", "0000000000000004_did:x"),
    ];
    let mut peer1 = base.clone();
    peer1.push(entry("b", "c", "0000000000000010_did:A"));
    peer1.push(entry("b", "d", "0000000000000011_did:X"));

    let mut peer2 = base.clone();
    // Same entries, opposite arrival order.
    peer2.push(entry("b", "d", "0000000000000011_did:X"));
    peer2.push(entry("b", "c", "0000000000000010_did:A"));

    let m = members(&["a", "b", "c", "d"]);
    assert_eq!(s().reconstruct(&m, &peer1), s().reconstruct(&m, &peer2));
    assert_eq!(s().reconstruct(&m, &peer1), vec!["a", "c", "d", "b"]);
}

#[test]
fn two_moves_sharing_a_pid_still_converge() {
    // The same agent moving one item twice inside a millisecond. `seq` restarts
    // at zero on every call, so the two entries carry an identical pid — the
    // one case a pid cannot separate, and the case that used to leave the
    // winner to whichever entry arrived first.
    let base = vec![
        entry("a", LIST_HEAD, "0000000000000001_0000000000000000_did:x"),
        entry("c", "a", "0000000000000002_0000000000000000_did:x"),
        entry("d", "c", "0000000000000003_0000000000000000_did:x"),
        entry("b", "a", "0000000000000004_0000000000000000_did:x"),
    ];
    let same_pid = "0000000000000010_0000000000000000_did:A";
    let move_after_c = entry("b", "c", same_pid);
    let move_after_d = entry("b", "d", same_pid);

    let mut peer1 = base.clone();
    peer1.push(move_after_c.clone());
    peer1.push(move_after_d.clone());

    let mut peer2 = base.clone();
    // Same entries, opposite arrival order.
    peer2.push(move_after_d);
    peer2.push(move_after_c);

    let m = members(&["a", "b", "c", "d"]);
    assert_eq!(
        s().reconstruct(&m, &peer1),
        s().reconstruct(&m, &peer2),
        "equal pids must resolve the same way on every peer — which entry wins \
         is arbitrary, agreement is not",
    );
}

#[test]
fn concurrent_moves_of_placed_members_close_a_loop_the_reader_breaks() {
    // Made with the real `diff`, not a hand-rolled loop: on [a,b,c,d] one
    // agent moves `a` to the end while another swaps `b` and `c`, neither
    // having seen the other's entries. The merged winners are
    // a→d, b→c, c→a, d→b — a ring the walk from the head cannot enter, so
    // until the break rule existed every member fell to the timestamp tail
    // and the recorded positions were lost.
    let m = members(&["a", "b", "c", "d"]);
    let base = s().generate_full(
        &["a".into(), "b".into(), "c".into(), "d".into()],
        PRED,
        "did:x",
        1_000,
    );
    let one = s().diff(
        &base,
        &m,
        &["b".into(), "c".into(), "d".into(), "a".into()],
        PRED,
        "did:one",
        2_000,
    );
    let two = s().diff(
        &base,
        &m,
        &["a".into(), "c".into(), "b".into(), "d".into()],
        PRED,
        "did:two",
        3_000,
    );
    let mut merged = base;
    merged.extend(one.add);
    merged.extend(two.add);

    // The loop's lowest (pid, item) entry is `a`'s — the only one the
    // earlier save wrote — so `a` forfeits its `after` claim and opens the
    // broken run; the newer save's order is what every peer reads.
    assert_eq!(s().reconstruct(&m, &merged), vec!["a", "c", "b", "d"]);
}

#[test]
fn two_items_sharing_a_pid_at_one_predecessor_still_converge() {
    // The same collision one level down: two *different* items forked off `a`
    // with the same pid. This one already held before the tiebreak went in —
    // `latest_per_item` sorts its output by item, so the fork arrives at the
    // sort in a deterministic order and a stable sort keeps it. Pinned because
    // that is an invariant established two functions away from the sort that
    // depends on it.
    let same_pid = "0000000000000010_0000000000000000_did:A";
    let b = entry("b", "a", same_pid);
    let c = entry("c", "a", same_pid);

    let head = entry("a", LIST_HEAD, "0000000000000001_0000000000000000_did:x");
    let peer1 = vec![head.clone(), b.clone(), c.clone()];
    let peer2 = vec![head, c, b];

    let m = members(&["a", "b", "c"]);
    assert_eq!(s().reconstruct(&m, &peer1), s().reconstruct(&m, &peer2));
}

// ---- deletion, without tombstones ----------------------------------------

mod deletion {
    use super::*;

    #[test]
    fn a_removed_member_disappears_from_the_order() {
        let ordering = vec![
            entry("a", LIST_HEAD, "0000000000000001_did:x"),
            entry("b", "a", "0000000000000002_did:x"),
            entry("c", "b", "0000000000000003_did:x"),
        ];
        // b's data link is gone; its entry remains and is simply not a member.
        assert_eq!(
            s().reconstruct(&members(&["a", "c"]), &ordering),
            vec!["a", "c"],
        );
    }

    #[test]
    fn an_insert_after_a_deleted_item_still_resolves() {
        // The case tombstones existed for: agent A deletes `b` while agent X,
        // not knowing, inserts `d` after it. `d` must not be orphaned.
        let ordering = vec![
            entry("a", LIST_HEAD, "0000000000000001_did:x"),
            entry("b", "a", "0000000000000002_did:x"),
            entry("c", "b", "0000000000000003_did:x"),
            entry("d", "b", "0000000000000009_did:X"),
        ];
        assert_eq!(
            s().reconstruct(&members(&["a", "c", "d"]), &ordering),
            vec!["a", "d", "c"],
            "the chain is traversed through the absent item, which is what \
             kept `d` reachable — no tombstone needed to bridge it",
        );
    }

    #[test]
    fn deleting_the_head_keeps_the_rest() {
        let ordering = vec![
            entry("a", LIST_HEAD, "0000000000000001_did:x"),
            entry("b", "a", "0000000000000002_did:x"),
        ];
        assert_eq!(s().reconstruct(&members(&["b"]), &ordering), vec!["b"]);
    }

    #[test]
    fn deleting_a_whole_run_keeps_the_ends() {
        let ordering = vec![
            entry("a", LIST_HEAD, "0000000000000001_did:x"),
            entry("b", "a", "0000000000000002_did:x"),
            entry("c", "b", "0000000000000003_did:x"),
            entry("d", "c", "0000000000000004_did:x"),
        ];
        assert_eq!(
            s().reconstruct(&members(&["a", "d"]), &ordering),
            vec!["a", "d"],
        );
    }

    #[test]
    fn two_agents_deleting_the_same_item_is_idempotent() {
        let ordering = vec![
            entry("a", LIST_HEAD, "0000000000000001_did:x"),
            entry("b", "a", "0000000000000002_did:x"),
        ];
        // Deletion writes nothing, so "both deleted it" is indistinguishable
        // from "one did" — which is the desired outcome and needs no merge.
        assert_eq!(s().reconstruct(&members(&["a"]), &ordering), vec!["a"]);
    }

    #[test]
    fn resurrect_restores_the_original_position() {
        // Strictly better than the tombstone design, where the tombstone's
        // higher pid would keep the item hidden after its data link returned.
        let ordering = vec![
            entry("a", LIST_HEAD, "0000000000000001_did:x"),
            entry("b", "a", "0000000000000002_did:x"),
            entry("c", "b", "0000000000000003_did:x"),
        ];
        assert_eq!(
            s().reconstruct(&members(&["a", "c"]), &ordering),
            vec!["a", "c"]
        );
        assert_eq!(
            s().reconstruct(&members(&["a", "b", "c"]), &ordering),
            vec!["a", "b", "c"],
            "b comes back where it was",
        );
    }
}

// ---- generation and diffing ----------------------------------------------

#[test]
fn generate_full_chains_the_array() {
    let entries = s().generate_full(
        &["a".into(), "b".into(), "c".into()],
        PRED,
        "did:x",
        1_700_000_000_000,
    );
    assert_eq!(entries[0].after.as_deref(), Some(LIST_HEAD));
    assert_eq!(entries[1].after.as_deref(), Some("a"));
    assert_eq!(entries[2].after.as_deref(), Some("b"));
    assert!(
        entries[0].pid < entries[1].pid && entries[1].pid < entries[2].pid,
        "pids are zero-padded so string order is numeric order",
    );
    assert_eq!(
        s().reconstruct(&members(&["c", "b", "a"]), &entries),
        vec!["a", "b", "c"],
    );
}

#[test]
fn a_pid_keeps_its_sequence_out_of_its_timestamp() {
    // Folded into the timestamp, the last entry of a batch minted at t and the
    // first of one minted a millisecond later would be the same pid — and
    // `latest_per_item` resolves equal pids by arrival order, which is exactly
    // the machine-dependent tiebreak the padding exists to rule out.
    assert_ne!(
        make_pid(1_000, 1, "did:x"),
        make_pid(1_001, 0, "did:x"),
        "different (timestamp, seq) pairs must never collide",
    );
    assert!(
        make_pid(1_000, 1, "did:x") < make_pid(1_001, 0, "did:x"),
        "and the later timestamp still sorts higher",
    );
    assert!(
        make_pid(1_000, 2, "did:x") < make_pid(1_000, 10, "did:x"),
        "seq is padded too, so its string order is numeric order",
    );
}

/// An item named twice counts at its last position, on a first save and on a later one, also
/// when the stored entries hold a loop.
#[test]
fn an_item_named_twice_counts_at_its_last_position() {
    let names = |v: &[&str]| v.iter().map(|x| x.to_string()).collect::<Vec<_>>();
    let members: Vec<(String, String)> = [("a", 1), ("b", 2), ("c", 3)]
        .iter()
        .map(|(t, n)| (t.to_string(), format!("2026-09-01T00:00:00.00{n}Z")))
        .collect();

    let first = s().generate_full(&names(&["a", "b", "c", "a"]), PRED, "did:x", 1_000);
    assert_eq!(s().reconstruct(&members, &first), names(&["b", "c", "a"]));

    let looped = vec![
        entry("a", LIST_HEAD, &make_pid(1_000, 0, "did:x")),
        entry("c", "b", &make_pid(1_000, 1, "did:x")),
        entry("b", "c", &make_pid(1_000, 2, "did:x")),
    ];
    let desired = names(&["b", "c", "a", "c"]);
    let mut all = looped.clone();
    all.extend(
        s().diff(&looped, &members, &desired, PRED, "did:x", 2_000)
            .add,
    );
    assert_eq!(s().reconstruct(&members, &all), names(&["b", "a", "c"]));
}

/// A kept entry can read at another place once the save's new entries are there: `d` keeps
/// `after: c`, and `b`, now also after `c`, does not take `a` with it.
#[test]
fn a_save_that_would_read_back_in_another_order_writes_the_whole_chain() {
    let names = |v: &[&str]| v.iter().map(|x| x.to_string()).collect::<Vec<_>>();
    let members: Vec<(String, String)> = names(&["a", "b", "c", "d"])
        .into_iter()
        .map(|t| (t, "2026-09-01T00:00:00.000Z".to_string()))
        .collect();
    let stored = vec![
        entry("a", LIST_HEAD, &make_pid(1_000, 0, "did:x")),
        entry("b", LIST_HEAD, &make_pid(1_000, 1, "did:x")),
        entry("d", "c", &make_pid(1_000, 2, "did:x")),
        entry("c", "d", &make_pid(1_000, 3, "did:x")),
    ];
    let desired = names(&["c", "b", "a", "d"]);
    let mut all = stored.clone();
    all.extend(
        s().diff(&stored, &members, &desired, PRED, "did:x", 2_000)
            .add,
    );
    assert_eq!(s().reconstruct(&members, &all), desired);
}

/// Whatever is stored (forks, loops, entries of removed members, members without an entry),
/// a save reads back in the order asked for. The seed is fixed, so a failure repeats.
#[test]
fn any_save_over_any_entries_reads_back_in_the_order_asked_for() {
    let mut state: u64 = 0x2348_0001_2348_0001;
    let mut next = move |below: usize| {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        (state % below as u64) as usize
    };
    for round in 0..5_000 {
        let names: Vec<String> = (0..7).map(|n| format!("m{n}")).collect();
        let stored: Vec<OrderingEntry> = (0..next(12))
            .map(|n| {
                let after = match next(8) {
                    7 => LIST_HEAD.to_string(),
                    k => names[k % 7].clone(),
                };
                let pid = make_pid(1_000 + next(4) as u64, n as u64, "did:x");
                entry(&names[next(7)], &after, &pid)
            })
            .collect();
        // Some of the seven are members, in a random order.
        let mut desired = names.clone();
        for i in (1..desired.len()).rev() {
            desired.swap(i, next(i + 1));
        }
        desired.truncate(1 + next(7));
        let members: Vec<(String, String)> = desired
            .iter()
            .map(|t| (t.clone(), format!("2026-09-01T00:00:00.00{}Z", next(3))))
            .collect();

        let mut all = stored.clone();
        all.extend(
            s().diff(&stored, &members, &desired, PRED, "did:x", 2_000)
                .add,
        );
        assert_eq!(
            s().reconstruct(&members, &all),
            desired,
            "round {round}, stored {stored:?}"
        );
    }
}

#[test]
fn diff_of_an_unchanged_array_writes_nothing() {
    let ordering = s().generate_full(&["a".into(), "b".into(), "c".into()], PRED, "did:x", 1_000);
    let m = members(&["a", "b", "c"]);
    let diff = s().diff(
        &ordering,
        &m,
        &["a".into(), "b".into(), "c".into()],
        PRED,
        "did:x",
        2_000,
    );
    assert!(
        diff.add.is_empty(),
        "a save that changed nothing costs nothing"
    );
}

#[test]
fn diff_moves_only_what_has_to_move() {
    // [A,B,C,D] → [A,C,B,D] — the case that shows why this cannot be a
    // longest-increasing-subsequence diff. LIS says only B has to move, and
    // moving only B leaves C still pointing at B while B now points at C: a
    // two-item cycle where the list used to be.
    let ordering = s().generate_full(
        &["a".into(), "b".into(), "c".into(), "d".into()],
        PRED,
        "did:x",
        1_000,
    );
    let m = members(&["a", "b", "c", "d"]);
    let diff = s().diff(
        &ordering,
        &m,
        &["a".into(), "c".into(), "b".into(), "d".into()],
        PRED,
        "did:x",
        2_000,
    );

    let moved: Vec<&str> = diff.add.iter().map(|e| e.item.as_str()).collect();
    assert!(moved.contains(&"b"), "b moved: {moved:?}");
    assert!(
        !moved.contains(&"a"),
        "a's predecessor is unchanged, so it must be left alone — regenerating \
         it would clobber a remote agent's move with a higher pid: {moved:?}",
    );

    let mut merged = ordering.clone();
    merged.extend(diff.add.clone());
    assert_eq!(
        s().reconstruct(&m, &merged),
        vec!["a", "c", "b", "d"],
        "and the diff actually produces the requested order",
    );
}

#[test]
fn diff_positions_a_new_item() {
    let ordering = s().generate_full(&["a".into(), "b".into()], PRED, "did:x", 1_000);
    let m = members(&["a", "b", "n"]);
    let diff = s().diff(
        &ordering,
        &m,
        &["a".into(), "n".into(), "b".into()],
        PRED,
        "did:x",
        2_000,
    );
    let mut merged = ordering.clone();
    merged.extend(diff.add.clone());
    assert_eq!(s().reconstruct(&m, &merged), vec!["a", "n", "b"]);
}

#[test]
fn diff_projects_a_new_item_the_way_its_link_will_read_back() {
    // The projection stands in for members whose links do not exist yet, and it
    // is what decides whether an entry can be skipped — so it has to be in the
    // format `reconstruct` will actually compare, RFC3339 milliseconds. As a
    // zero-padded number it sorted *ahead* of every real timestamp, so a new
    // item was projected at the head of the unpositioned tail.
    //
    // `n` is asked for last, which is where its link will read back. Projected
    // first, `projected != desired` and diff writes entries that pin an order
    // the data already gives — and, worse, the mirror case (`n` asked for
    // first) compared equal and wrote nothing, leaving the save to hydrate as
    // [a, b, n].
    let existing = vec![
        ("a".to_string(), "2026-08-31T10:00:00.000Z".to_string()),
        ("b".to_string(), "2026-08-31T10:00:01.000Z".to_string()),
    ];
    // The save happens after both of them. Its RFC3339 form is spelled out
    // rather than derived, so this test pins the format `diff` must project in
    // — the one `agent::create_signed_expression` stamps on every link.
    let now_ms = 1_788_220_800_000;
    let now_rfc3339 = "2026-09-01T00:00:00.000Z";

    // `a` and `b` already have entries. `n` does not. Its timestamp would put
    // it last, which is where hydration would read it — and where a getter
    // backed read would not. The entry is what makes those two agree.
    // A projection that sorted `n` *before* `a` (the old zero-padded stand-in)
    // would also rewrite `a`, so `a` staying out of the diff pins the format.
    let ordering = s().generate_full(&["a".into(), "b".into()], PRED, "did:x", 1_000);
    let appended = s().diff(
        &ordering,
        &existing,
        &["a".into(), "b".into(), "n".into()],
        PRED,
        "did:x",
        now_ms,
    );
    let added: Vec<&str> = appended.add.iter().map(|e| e.item.as_str()).collect();
    assert_eq!(
        added,
        vec!["n"],
        "the append is recorded and the members that already have entries are left alone: {added:?}",
    );
    assert_eq!(appended.add[0].after.as_deref(), Some("b"));

    let prepended = s().diff(
        &[],
        &existing,
        &["n".into(), "a".into(), "b".into()],
        PRED,
        "did:x",
        now_ms,
    );
    assert!(
        !prepended.add.is_empty(),
        "but putting the new item first contradicts its link timestamp, so that \
         has to be written down",
    );
    let mut members_after: Vec<(String, String)> = existing.clone();
    members_after.push(("n".to_string(), now_rfc3339.to_string()));
    assert_eq!(
        s().reconstruct(&members_after, &prepended.add),
        vec!["n", "a", "b"],
        "and the entries produce the requested order once the link is stored",
    );
}

#[test]
fn diff_needs_no_entry_to_remove_an_item() {
    let ordering = s().generate_full(&["a".into(), "b".into(), "c".into()], PRED, "did:x", 1_000);
    let diff = s().diff(
        &ordering,
        &members(&["a", "c"]),
        &["a".into(), "c".into()],
        PRED,
        "did:x",
        2_000,
    );
    assert!(
        diff.add.is_empty(),
        "dropping the data link is the whole deletion: {:?}",
        diff.add,
    );
}

#[test]
fn generate_append_lands_at_the_end() {
    let ordering = s().generate_full(&["a".into(), "b".into()], PRED, "did:x", 1_000);
    let e = s().generate_append("c", &ordering, &members(&["a", "b"]), PRED, "did:x", 2_000);
    assert_eq!(e.after.as_deref(), Some("b"));

    let mut merged = ordering.clone();
    merged.push(e);
    assert_eq!(
        s().reconstruct(&members(&["a", "b", "c"]), &merged),
        vec!["a", "b", "c"],
    );
}

#[test]
fn generate_append_into_an_empty_collection_starts_the_chain() {
    let e = s().generate_append("a", &[], &[], PRED, "did:x", 1_000);
    assert_eq!(e.after.as_deref(), Some(LIST_HEAD));
}

// ---- scoping and encoding ------------------------------------------------

#[test]
fn entries_are_scoped_to_their_relation() {
    // One parent may own several ordered collections; they share the predicate
    // the links are stored under, so the entry has to say which it belongs to.
    let mut other = entry("z", LIST_HEAD, "0000000000000001_did:x");
    other.predicate = "we://comments".to_string();
    let targets = vec![
        encode_ordering_entry(&entry("a", LIST_HEAD, "0000000000000001_did:x")).unwrap(),
        encode_ordering_entry(&other).unwrap(),
    ];

    let parsed = parse_ordering_entries(&targets, PRED);
    assert_eq!(parsed.len(), 1);
    assert_eq!(parsed[0].item, "a");
}

#[test]
fn an_unparseable_entry_is_skipped_not_fatal() {
    let targets = vec![
        "literal:json:{not json".to_string(),
        encode_ordering_entry(&entry("a", LIST_HEAD, "0000000000000001_did:x")).unwrap(),
    ];
    assert_eq!(parse_ordering_entries(&targets, PRED).len(), 1);
}

#[test]
fn entries_round_trip_through_their_link_target() {
    let e = entry("a", LIST_HEAD, "0000000000000001_did:x");
    let encoded = encode_ordering_entry(&e).unwrap();
    assert_eq!(parse_ordering_entries(&[encoded], PRED), vec![e]);
}

#[test]
fn an_item_uri_holding_a_percent_sequence_survives_the_round_trip() {
    // The reader percent-decodes, so an unencoded payload would hand back
    // "ad4m://item one" — an item that matches no membership link, silently
    // demoting it to the by-timestamp tail.
    let e = entry(
        "ad4m://item%20one",
        "ad4m://after%2Fslash",
        "0000000000000001_did:x",
    );
    let encoded = encode_ordering_entry(&e).unwrap();
    assert_eq!(parse_ordering_entries(&[encoded], PRED), vec![e]);
}

#[test]
fn fractional_index_is_reserved_but_refused() {
    assert!(create_strategy("linkedList").is_ok());
    let err = match create_strategy("fractionalIndex") {
        Ok(_) => panic!("fractionalIndex must not be constructible"),
        Err(e) => e.to_string(),
    };
    assert!(err.contains("causal graph"), "{err}");
    assert!(create_strategy("nonsense").is_err());
}
