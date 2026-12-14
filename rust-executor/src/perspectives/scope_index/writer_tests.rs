//! The index the write paths keep: membership by admitted flag links, the key
//! from the earliest of them, `Under` scopes, counts, the layout version.

use chrono::{TimeZone, Utc};

use super::compact::{Compactor, HEAD_WINDOW_MS, PERIOD, THRESHOLD};
use super::test_support::*;
use super::writer::{Record, ScopeChange, ScopeDelta};
use super::{class_hash, member_hash, record_key, Scope, ScopeId, LAYOUT_VERSION, VERSION_KEY};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;

const CHANNEL: &str = "si://channel/1";

/// A store whose type rules are those of `Message`, installed over an empty store.
fn indexed_store(path: Option<&str>) -> SparqlStore {
    let store = SparqlStore::new(path).unwrap();
    store.set_type_rules(message_rules()).unwrap();
    store
}

fn class_scope() -> Scope {
    Scope::Class {
        class: "Message".to_string(),
    }
}

fn under(parent: &str) -> Scope {
    Scope::Under {
        class: "Message".to_string(),
        parent: parent.to_string(),
        relation: IN_CHANNEL.to_string(),
    }
}

/// The entries of `scope`, newest first, as `(name, ms)`.
fn page(store: &SparqlStore, scope: &Scope) -> Vec<(String, u64)> {
    store
        .scope_reader()
        .entries(scope, true)
        .map(|e| {
            let (name, ns) = e.unwrap();
            (name, ns / 1_000_000)
        })
        .collect()
}

fn count(store: &SparqlStore, scope: &Scope) -> i64 {
    store.scope_reader().count(scope).unwrap()
}

#[test]
fn a_flag_link_makes_a_member_newest_first() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    for (i, id) in ["si://m/a", "si://m/b", "si://m/c"].iter().enumerate() {
        store.add_link(&flag_link(&s, id, T0 + i as u64)).unwrap();
    }
    let class = class_scope();
    assert_eq!(
        page(&store, &class),
        vec![
            ("si://m/c".into(), T0 + 2),
            ("si://m/b".into(), T0 + 1),
            ("si://m/a".into(), T0)
        ]
    );
    assert_eq!(count(&store, &class), 3);
    // A link that is not the flag does nothing to the class.
    store
        .add_link(&signed(
            &s,
            "si://m/x",
            "si://body",
            "literal:string:hi",
            T0,
        ))
        .unwrap();
    assert_eq!(count(&store, &class), 3);
    assert_consistent(&store);
}

#[test]
fn a_reload_moves_the_members_with_the_links() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    let kept = flag_link(&s, "si://m/kept", T0 + 1);
    store.add_link(&flag_link(&s, "si://m/gone", T0)).unwrap();
    store.add_link(&kept).unwrap();
    store
        .reload(vec![kept, flag_link(&s, "si://m/new", T0 + 2)])
        .unwrap();
    let class = class_scope();
    assert_eq!(
        page(&store, &class),
        vec![
            ("si://m/new".into(), T0 + 2),
            ("si://m/kept".into(), T0 + 1)
        ]
    );
    assert_eq!(count(&store, &class), 2);
    assert_consistent(&store);
}

#[test]
fn members_at_one_instant_are_ordered_by_name() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    for id in ["si://m/b", "si://m/c", "si://m/a"] {
        store.add_link(&flag_link(&s, id, T0)).unwrap();
    }
    let reader = store.scope_reader();
    let names = |reverse| -> Vec<String> {
        reader
            .entries(&class_scope(), reverse)
            .map(|e| e.unwrap().0)
            .collect()
    };
    assert_eq!(names(false), ["si://m/a", "si://m/b", "si://m/c"]);
    assert_eq!(names(true), ["si://m/c", "si://m/b", "si://m/a"]);
}

#[test]
fn a_member_has_a_record_with_its_time_and_author() {
    let store = indexed_store(None);
    let alice = TestSigner::generate();
    let bob = TestSigner::generate();
    store
        .add_link(&flag_link(&alice, "si://m/1", T0 + 7))
        .unwrap();
    let key = record_key(&member_hash("si://m/1"), &class_hash("Message"));
    let record = |store: &SparqlStore| {
        Record::decode(&store.raw_store().aux_get(&key).unwrap().unwrap()).unwrap()
    };
    let first = record(&store);
    assert_eq!(first.time_ns, (T0 + 7) * 1_000_000);
    assert!(first.exact);
    assert_eq!(first.author, alice.did);
    // An earlier assertion by another author takes the record over.
    store
        .add_link(&flag_link(&bob, "si://m/1", T0 + 3))
        .unwrap();
    let second = record(&store);
    assert_eq!(second.time_ns, (T0 + 3) * 1_000_000);
    assert_eq!(second.author, bob.did);
    // A later one changes nothing.
    store
        .add_link(&flag_link(&TestSigner::generate(), "si://m/1", T0 + 50))
        .unwrap();
    assert_eq!(record(&store), second);
    assert_eq!(
        page(&store, &class_scope()),
        vec![("si://m/1".into(), T0 + 3)]
    );
    assert_eq!(count(&store, &class_scope()), 1);
}

#[test]
fn both_arrival_orders_give_one_index() {
    let s = TestSigner::generate();
    let flag = flag_link(&s, "si://m/1", T0 + 5);
    let edge = channel_link(&s, CHANNEL, "si://m/1", T0 + 9);

    let first = indexed_store(None);
    first.add_link(&flag).unwrap();
    first.add_link(&edge).unwrap();

    let second = indexed_store(None);
    second.add_link(&edge).unwrap();
    second.add_link(&flag).unwrap();

    for store in [&first, &second] {
        assert_eq!(
            page(store, &under(CHANNEL)),
            vec![("si://m/1".into(), T0 + 5)]
        );
        assert_eq!(count(store, &under(CHANNEL)), 1);
        assert_eq!(count(store, &class_scope()), 1);
        assert_consistent(store);
    }
    assert_eq!(index_view(&first), index_view(&second));

    // In one diff, in either order, the same again.
    let third = indexed_store(None);
    third
        .apply_diff(&[], &[edge.clone(), flag.clone()], &|_| true)
        .unwrap();
    assert_eq!(index_view(&third), index_view(&first));
}

#[test]
fn one_triple_from_two_authors_is_one_entry_keyed_by_the_earliest() {
    let store = indexed_store(None);
    let alice = TestSigner::generate();
    let bob = TestSigner::generate();
    let late = flag_link(&alice, "si://m/1", T0 + 100);
    let early = flag_link(&bob, "si://m/1", T0 + 10);
    let class = class_scope();

    store.add_link(&late).unwrap();
    assert_eq!(page(&store, &class), vec![("si://m/1".into(), T0 + 100)]);
    // The earlier link moves the key; still one entry.
    store.add_link(&early).unwrap();
    assert_eq!(page(&store, &class), vec![("si://m/1".into(), T0 + 10)]);
    assert_eq!(count(&store, &class), 1);
    assert_consistent(&store);

    // Removing the earlier link moves it back; removing the last ends it.
    store.remove_link(&early).unwrap();
    assert_eq!(page(&store, &class), vec![("si://m/1".into(), T0 + 100)]);
    store.remove_link(&late).unwrap();
    assert!(page(&store, &class).is_empty());
    assert_eq!(count(&store, &class), 0);
    assert_consistent(&store);
}

#[test]
fn an_invalid_flag_makes_no_member() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    let class = class_scope();
    store
        .add_link(&forged(&s, "si://m/1", TYPE, MESSAGE, T0))
        .unwrap();
    assert!(page(&store, &class).is_empty());

    // A forged channel link puts a real member under no channel.
    store.add_link(&flag_link(&s, "si://m/2", T0 + 1)).unwrap();
    store
        .add_link(&forged(&s, CHANNEL, IN_CHANNEL, "si://m/2", T0 + 2))
        .unwrap();
    assert_eq!(count(&store, &under(CHANNEL)), 0);
    assert_eq!(page(&store, &class), vec![("si://m/2".into(), T0 + 1)]);
    assert_consistent(&store);
}

#[test]
fn an_entry_goes_only_when_no_support_remains() {
    let store = indexed_store(None);
    let alice = TestSigner::generate();
    let bob = TestSigner::generate();
    let scope = under(CHANNEL);
    store.add_link(&flag_link(&alice, "si://m/1", T0)).unwrap();
    let edge_a = channel_link(&alice, CHANNEL, "si://m/1", T0 + 1);
    let edge_b = channel_link(&bob, CHANNEL, "si://m/1", T0 + 2);
    store.add_link(&edge_a).unwrap();
    store.add_link(&edge_b).unwrap();
    assert_eq!(count(&store, &scope), 1);

    store.remove_link(&edge_a).unwrap();
    assert_eq!(page(&store, &scope), vec![("si://m/1".into(), T0)]);
    store.remove_link(&edge_b).unwrap();
    assert!(page(&store, &scope).is_empty());
    assert_eq!(count(&store, &scope), 0);

    // A member that leaves the class leaves every scope of it.
    store.add_link(&edge_a).unwrap();
    assert_eq!(count(&store, &scope), 1);
    let deltas = store
        .apply_diff(&[flag_link(&alice, "si://m/1", T0)], &[], &|_| true)
        .unwrap()
        .deltas;
    assert_eq!(
        deltas
            .iter()
            .filter(|d| d.change == ScopeChange::Removed)
            .count(),
        3,
        "the class scope, the channel, and the link scope of the flag"
    );
    assert_eq!(count(&store, &scope), 0);
    assert_eq!(count(&store, &class_scope()), 0);
    assert_consistent(&store);
}

#[test]
fn applying_a_diff_twice_changes_nothing_the_second_time() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    let links = vec![
        flag_link(&s, "si://m/1", T0),
        channel_link(&s, CHANNEL, "si://m/1", T0 + 1),
    ];
    let first = store.apply_diff(&[], &links, &|_| true).unwrap();
    assert_eq!(first.counts, (2, 0));
    assert_eq!(
        first.deltas.len(),
        4,
        "the class scope, the channel, and the link scope of each link"
    );
    let before = index_view(&store);
    assert_eq!(count(&store, &under(CHANNEL)), 1);
    let replay = store.apply_diff(&[], &links, &|_| true).unwrap();
    assert_eq!(replay.counts, (0, 0));
    assert!(replay.deltas.is_empty());
    assert_eq!(index_view(&store), before);
}

#[test]
fn a_rebuild_gives_the_index_the_writes_made() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    for i in 0..12u64 {
        let id = format!("si://m/{i}");
        store.add_link(&flag_link(&s, &id, T0 + i)).unwrap();
        if i % 2 == 0 {
            store
                .add_link(&channel_link(&s, CHANNEL, &id, T0 + 100 + i))
                .unwrap();
        }
    }
    store
        .remove_link(&flag_link(&s, "si://m/3", T0 + 3))
        .unwrap();
    store
        .remove_link(&channel_link(&s, CHANNEL, "si://m/4", T0 + 104))
        .unwrap();
    let written = index_view(&store);
    assert!(!written.entries.is_empty());
    // Installing the rules again computes everything from the stored links.
    store.set_type_rules(message_rules()).unwrap();
    assert_eq!(index_view(&store), written);
    assert_consistent(&store);
}

#[test]
fn counts_survive_a_reopen() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().to_str().unwrap();
    let s = TestSigner::generate();
    {
        let store = indexed_store(Some(path));
        for i in 0..40u64 {
            let id = format!("si://m/{i}");
            store.add_link(&flag_link(&s, &id, T0 + i)).unwrap();
            if i % 2 == 0 {
                store
                    .add_link(&channel_link(&s, CHANNEL, &id, T0 + i))
                    .unwrap();
            }
        }
        store.remove_link(&flag_link(&s, "si://m/0", T0)).unwrap();
        store.flush().unwrap();
    }
    let store = SparqlStore::new(Some(path)).unwrap();
    assert_eq!(count(&store, &class_scope()), 39);
    assert_eq!(count(&store, &under(CHANNEL)), 19);
    // Writes after the reopen keep counting from there.
    store.set_type_rules(message_rules()).unwrap();
    store
        .add_link(&flag_link(&s, "si://m/new", T0 + 39))
        .unwrap();
    assert_eq!(count(&store, &class_scope()), 40);
    assert_consistent(&store);
}

#[test]
fn a_time_that_is_no_instant_is_counted_for_the_class() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    // A time before 1970 verifies, but its nanoseconds since the epoch are
    // negative: it has no exact key, so the class is not read from the index.
    let old = signed_at(
        &s,
        "si://m/old",
        TYPE,
        MESSAGE,
        Utc.timestamp_millis_opt(-1000).single().unwrap(),
    );
    assert!(old.compute_proof_valid());
    store.add_link(&flag_link(&s, "si://m/1", T0)).unwrap();
    store.add_link(&old).unwrap();
    let reader = store.scope_reader();
    assert_eq!(reader.noncanonical(&class_scope()).unwrap(), 1);
    assert_eq!(count(&store, &class_scope()), 2);
    store.remove_link(&old).unwrap();
    assert_eq!(reader.noncanonical(&class_scope()).unwrap(), 0);
    assert_consistent(&store);
}

#[test]
fn many_head_removals_start_one_compaction() {
    let store = indexed_store(None);
    let s = TestSigner::generate();
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis() as u64;
    let compactor = store.scope_compactor();
    let links: Vec<_> = (0..THRESHOLD as u64)
        .map(|i| flag_link(&s, &format!("si://m/{i}"), now - 1000 + i))
        .collect();
    store.apply_diff(&[], &links, &|_| true).unwrap();
    assert_eq!(compactor.started(), 0);
    // Removals older than the head window do not count.
    let old = flag_link(&s, "si://m/old", now - HEAD_WINDOW_MS - 60_000);
    store.add_link(&old).unwrap();
    store.remove_link(&old).unwrap();
    assert_eq!(compactor.started(), 0);
    // One removal short of the threshold, then the one that crosses it.
    store
        .apply_diff(&links[..THRESHOLD as usize - 1], &[], &|_| true)
        .unwrap();
    assert_eq!(compactor.started(), 0);
    store
        .apply_diff(&links[THRESHOLD as usize - 1..], &[], &|_| true)
        .unwrap();
    assert_eq!(compactor.started(), 1);
    assert_eq!(count(&store, &class_scope()), 0);
}

/// A scope's count of head removals is dropped once its period ends, so the
/// compactor keeps no count for scopes that stay below the threshold.
#[test]
fn a_count_whose_period_ended_is_dropped() {
    let store = std::sync::Arc::new(oxigraph::store::Store::new().unwrap());
    let compactor = Compactor::default();
    let removal = |scope: u8| ScopeDelta {
        scope: ScopeId([scope; 16]),
        time_ms: T0,
        change: ScopeChange::Removed,
    };
    let start = std::time::Instant::now();
    let deltas: Vec<_> = (1..=10).map(removal).collect();
    assert!(compactor.note_at(&store, &deltas, T0, start).is_empty());
    assert_eq!(compactor.tracked(), 10);
    // Within the period the counts stay.
    compactor.note_at(&store, &[removal(11)], T0, start + PERIOD / 2);
    assert_eq!(compactor.tracked(), 11);
    // After it, only the scopes counted since remain.
    let later = start + PERIOD + std::time::Duration::from_secs(1);
    compactor.note_at(&store, &[removal(12)], T0, later);
    assert_eq!(compactor.tracked(), 2);
    assert_eq!(compactor.started(), 0);
    assert_eq!(compactor.running(), 0);
}

/// A store whose index has the previous layout loses its keys when it opens, and
/// carries the current version; the next rebuild fills it.
#[test]
fn an_index_of_the_old_layout_is_wiped_when_the_store_opens() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().to_str().unwrap();
    let s = TestSigner::generate();
    {
        // No type rules: the store holds the link and none of the new layout's records.
        let store = SparqlStore::new(Some(path)).unwrap();
        store.add_link(&flag_link(&s, "si://m/1", T0)).unwrap();
        // The previous layout: entries, member and flag records, counters, build
        // marks and the version 1.
        let mut tx = store.raw_store().start_transaction().unwrap();
        for key in [b"Eold-entry".as_slice(), b"Mold-member", b"Fold-flag"] {
            tx.aux_put(key, b"x");
        }
        tx.aux_merge_add(b"Bold-build", 1);
        tx.aux_put(&VERSION_KEY, &[1]);
        tx.commit().unwrap();
        store.flush().unwrap();
    }
    let store = SparqlStore::new(Some(path)).unwrap();
    let raw = store.raw_store();
    assert_eq!(
        raw.aux_get(&VERSION_KEY).unwrap(),
        Some(vec![LAYOUT_VERSION])
    );
    assert_eq!(LAYOUT_VERSION, 2);
    assert!(
        raw.aux_scan(&[], &[], false)
            .all(|item| item.unwrap().0 == VERSION_KEY),
        "no index key of any layout stays but the version"
    );
    assert_eq!(count(&store, &class_scope()), 0);
    // The next rebuild of the type index fills it from the stored links.
    store.set_type_rules(message_rules()).unwrap();
    assert_eq!(page(&store, &class_scope()), vec![("si://m/1".into(), T0)]);
    // A store of the current version keeps its keys across an open.
    drop(store);
    let again = SparqlStore::new(Some(path)).unwrap();
    assert_eq!(count(&again, &class_scope()), 1);
}
