//! The index the write paths keep: membership by the type index (verified
//! flag links), the key from the earliest of them, `Under` scopes, counts and
//! support.

use super::compact::{Compactor, HEAD_WINDOW_MS, PERIOD, THRESHOLD};
use super::test_support::*;
use super::writer::{ScopeChange, ScopeDelta};
use super::{class_key, ClassId, MemberKey, Scope, ScopeId};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;

const CHANNEL: &str = "si://channel/1";

/// A store with the type rules of `Message` installed (over an empty store).
fn indexed_store(path: Option<&str>) -> (SparqlStore, TestClass) {
    let store = SparqlStore::new(path).unwrap();
    store.set_type_rules(message_rules()).unwrap();
    (store, TestClass::all(MESSAGE))
}

fn page(store: &SparqlStore, scope: &Scope) -> Vec<(String, u64)> {
    store
        .scope_reader()
        .page(scope, None, 1000)
        .unwrap()
        .members
        .into_iter()
        .map(|(m, k)| (m, k.t_ms()))
        .collect()
}

fn count(store: &SparqlStore, scope: &Scope) -> i64 {
    store.scope_reader().count(scope).unwrap()
}

#[test]
fn a_flag_link_makes_a_member_newest_first() {
    let (store, rule) = indexed_store(None);
    let s = TestSigner::generate();
    for (i, id) in ["si://m/a", "si://m/b", "si://m/c"].iter().enumerate() {
        store.add_link(&flag_link(&s, id, T0 + i as u64)).unwrap();
    }
    let class = rule.class_scope();
    assert_eq!(
        page(&store, &class),
        vec![
            ("si://m/c".into(), T0 + 2),
            ("si://m/b".into(), T0 + 1),
            ("si://m/a".into(), T0)
        ]
    );
    assert_eq!(count(&store, &class), 3);
    assert!(store.scope_reader().contains(&class, "si://m/b").unwrap());
    assert!(!store.scope_reader().contains(&class, "si://m/x").unwrap());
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
fn both_arrival_orders_give_one_index() {
    let s = TestSigner::generate();
    let flag = flag_link(&s, "si://m/1", T0 + 5);
    let edge = channel_link(&s, CHANNEL, "si://m/1", T0 + 9);

    let (first, rule) = indexed_store(None);
    first.add_link(&flag).unwrap();
    first.add_link(&edge).unwrap();

    let (second, _) = indexed_store(None);
    second.add_link(&edge).unwrap();
    second.add_link(&flag).unwrap();

    let under = rule.under(CHANNEL, IN_CHANNEL);
    for store in [&first, &second] {
        assert_eq!(page(store, &under), vec![("si://m/1".into(), T0 + 5)]);
        assert_eq!(count(store, &under), 1);
        assert_eq!(count(store, &rule.class_scope()), 1);
        assert_consistent(store);
    }
    assert_eq!(index_view(&first), index_view(&second));

    // In one diff, in either order, the same again.
    let (third, _) = indexed_store(None);
    third
        .apply_diff(&[], &[edge.clone(), flag.clone()], false)
        .unwrap();
    assert_eq!(index_view(&third), index_view(&first));
}

#[test]
fn one_triple_from_two_authors_is_one_entry_keyed_by_the_earliest() {
    let (store, rule) = indexed_store(None);
    let alice = TestSigner::generate();
    let bob = TestSigner::generate();
    let late = flag_link(&alice, "si://m/1", T0 + 100);
    let early = flag_link(&bob, "si://m/1", T0 + 10);
    let class = rule.class_scope();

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
    let (store, rule) = indexed_store(None);
    let s = TestSigner::generate();
    let class = rule.class_scope();
    store
        .add_link(&forged(&s, "si://m/1", TYPE, MESSAGE, T0))
        .unwrap();
    assert!(page(&store, &class).is_empty());

    // A forged channel link puts a real member under no channel.
    store.add_link(&flag_link(&s, "si://m/2", T0 + 1)).unwrap();
    store
        .add_link(&forged(&s, CHANNEL, IN_CHANNEL, "si://m/2", T0 + 2))
        .unwrap();
    assert_eq!(count(&store, &rule.under(CHANNEL, IN_CHANNEL)), 0);

    // A verified flag whose verdict goes away ends the membership.
    let flag = flag_link(&s, "si://m/3", T0 + 3);
    store.add_link(&flag).unwrap();
    assert_eq!(count(&store, &class), 2);
    store.remove_proof_valid_annotation(&flag).unwrap();
    assert_eq!(page(&store, &class), vec![("si://m/2".into(), T0 + 1)]);
    assert_consistent(&store);
}

#[test]
fn an_entry_goes_only_when_no_support_remains() {
    let (store, rule) = indexed_store(None);
    let alice = TestSigner::generate();
    let bob = TestSigner::generate();
    let under = rule.under(CHANNEL, IN_CHANNEL);
    store.add_link(&flag_link(&alice, "si://m/1", T0)).unwrap();
    let edge_a = channel_link(&alice, CHANNEL, "si://m/1", T0 + 1);
    let edge_b = channel_link(&bob, CHANNEL, "si://m/1", T0 + 2);
    store.add_link(&edge_a).unwrap();
    store.add_link(&edge_b).unwrap();
    assert_eq!(count(&store, &under), 1);

    store.remove_link(&edge_a).unwrap();
    assert_eq!(page(&store, &under), vec![("si://m/1".into(), T0)]);
    store.remove_link(&edge_b).unwrap();
    assert!(page(&store, &under).is_empty());
    assert_eq!(count(&store, &under), 0);

    // A member that leaves the class leaves every scope of it.
    store.add_link(&edge_a).unwrap();
    assert_eq!(count(&store, &under), 1);
    store
        .apply_diff(&[flag_link(&alice, "si://m/1", T0)], &[], false)
        .unwrap();
    assert_eq!(count(&store, &under), 0);
    assert_eq!(count(&store, &rule.class_scope()), 0);
    assert_consistent(&store);
}

#[test]
fn applying_a_diff_twice_changes_nothing_the_second_time() {
    let (store, _) = indexed_store(None);
    let s = TestSigner::generate();
    let links = vec![
        flag_link(&s, "si://m/1", T0),
        channel_link(&s, CHANNEL, "si://m/1", T0 + 1),
    ];
    store.apply_diff(&[], &links, false).unwrap();
    let before = index_view(&store);
    assert_eq!(count(&store, &TestClass::all(MESSAGE).class_scope()), 1);
    store.apply_diff(&[], &links, false).unwrap();
    assert_eq!(index_view(&store), before);
}

#[test]
fn counts_survive_a_reopen_and_a_rebuild_gives_the_same_index() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().to_str().unwrap();
    let s = TestSigner::generate();
    let rule = TestClass::all(MESSAGE);
    let before = {
        let (store, _) = indexed_store(Some(path));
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
        index_view(&store)
    };
    // The index is on disk: it reads before any rule is installed.
    let store = SparqlStore::new(Some(path)).unwrap();
    assert_eq!(index_view(&store), before);
    assert_eq!(count(&store, &rule.class_scope()), 39);
    assert_eq!(count(&store, &rule.under(CHANNEL, IN_CHANNEL)), 19);
    // Installing the rules again rebuilds the same index.
    store.set_type_rules(message_rules()).unwrap();
    assert_eq!(index_view(&store), before);
    // Writes after the reopen keep counting from there, with fresh keys.
    store
        .add_link(&flag_link(&s, "si://m/new", T0 + 39))
        .unwrap();
    assert_eq!(count(&store, &rule.class_scope()), 40);
    assert_consistent(&store);
}

#[test]
fn a_time_that_is_not_canonical_is_counted_for_the_class() {
    let (store, rule) = indexed_store(None);
    let s = TestSigner::generate();
    // Signed at a whole second, stored without the milliseconds: it verifies
    // (the signature covers the time, not its text), but its string does not
    // sort as the executor's form does.
    let mut odd = flag_link(&s, "si://m/odd", T0 - T0 % 1000);
    odd.timestamp = odd.timestamp.replace(".000Z", "Z");
    assert!(odd.compute_proof_valid());
    store.add_link(&flag_link(&s, "si://m/1", T0)).unwrap();
    store.add_link(&odd).unwrap();
    assert_eq!(
        store
            .scope_reader()
            .noncanonical(ClassId::of(&rule.class))
            .unwrap(),
        1
    );
    assert_eq!(count(&store, &rule.class_scope()), 2);
    store.remove_link(&odd).unwrap();
    assert_eq!(
        store
            .scope_reader()
            .noncanonical(ClassId::of(&rule.class))
            .unwrap(),
        0
    );
    assert_consistent(&store);
}

#[test]
fn reader_windows_and_catch_up() {
    let (store, rule) = indexed_store(None);
    let s = TestSigner::generate();
    for i in 0..10u64 {
        store
            .add_link(&flag_link(&s, &format!("si://m/{i}"), T0 + i * 10))
            .unwrap();
    }
    let reader = store.scope_reader();
    let class = rule.class_scope();
    let first = reader.page(&class, None, 4).unwrap();
    let ids: Vec<&str> = first.members.iter().map(|(m, _)| m.as_str()).collect();
    assert_eq!(ids, ["si://m/9", "si://m/8", "si://m/7", "si://m/6"]);
    let second = reader.page(&class, first.after, 4).unwrap();
    assert_eq!(second.members[0].0, "si://m/5");

    let window = reader.window(&class, T0 + 20, T0 + 50, None, 10).unwrap();
    let ids: Vec<&str> = window.members.iter().map(|(m, _)| m.as_str()).collect();
    assert_eq!(ids, ["si://m/4", "si://m/3", "si://m/2"]);

    let newest = first.newest.unwrap();
    assert!(reader
        .newer_than(&class, newest, 10)
        .unwrap()
        .members
        .is_empty());
    store
        .add_link(&flag_link(&s, "si://m/late", T0 + 1000))
        .unwrap();
    let caught = reader.newer_than(&class, newest, 10).unwrap();
    assert_eq!(caught.members.len(), 1);
    assert_eq!(caught.members[0].0, "si://m/late");

    let parents = vec![
        (CHANNEL.to_string(), rule.under(CHANNEL, IN_CHANNEL)),
        ("all".to_string(), class.clone()),
    ];
    let pages = reader.children(&parents, 2).unwrap();
    assert!(pages[0].members.is_empty());
    assert_eq!(pages[1].members.len(), 2);
}

#[test]
fn many_head_removals_start_one_compaction_per_scope() {
    let (store, rule) = indexed_store(None);
    let s = TestSigner::generate();
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis() as u64;
    let compactor = store.scope_compactor();
    let links: Vec<_> = (0..THRESHOLD as u64)
        .map(|i| flag_link(&s, &format!("si://m/{i}"), now - 1000 + i))
        .collect();
    store.apply_diff(&[], &links, false).unwrap();
    assert_eq!(compactor.started(), 0);
    // Removals older than the head window do not count.
    let old = flag_link(&s, "si://m/old", now - HEAD_WINDOW_MS - 60_000);
    store.add_link(&old).unwrap();
    store.remove_link(&old).unwrap();
    assert_eq!(compactor.started(), 0);
    // One removal short of the threshold, then the one that crosses it.
    store
        .apply_diff(&links[..THRESHOLD as usize - 1], &[], false)
        .unwrap();
    assert_eq!(compactor.started(), 0);
    store
        .apply_diff(&links[THRESHOLD as usize - 1..], &[], false)
        .unwrap();
    // Shared links are members of two views, each with its own class scope.
    assert_eq!(compactor.started(), 2);
    assert_eq!(count(&store, &rule.class_scope()), 0);
}

/// A scope's count of head removals is dropped once its period ends, so the
/// compactor keeps no count for scopes that stay below the threshold.
#[test]
fn a_count_whose_period_ended_is_dropped() {
    let store = std::sync::Arc::new(oxigraph::store::Store::new().unwrap());
    let compactor = Compactor::default();
    let removal = |scope: u8| ScopeDelta {
        scope: ScopeId([scope; 16]),
        member: "si://m/1".to_string(),
        key: MemberKey::new(T0, 0),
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

/// Every key of one millisecond is taken in the class scope (2^20 members at
/// one time, as a bulk import with one timestamp can make). A new member at
/// that millisecond still gets a key, so the write ends, and the class goes to
/// the SPARQL path while that member is in it.
#[test]
fn a_full_millisecond_does_not_stop_the_writer() {
    use super::{entry_key, SEQ_BITS};
    let (store, rule) = indexed_store(None);
    let scope = rule.class_scope();
    {
        let mut tx = store.raw_store().start_transaction().unwrap();
        for seq in 0..(1u64 << SEQ_BITS) {
            tx.aux_put(
                &entry_key(scope.id(), MemberKey::new(T0, seq)),
                format!("si://filler/{seq}").as_bytes(),
            );
        }
        tx.commit().unwrap();
    }
    let s = TestSigner::generate();
    let flag = flag_link(&s, "si://m/new", T0);
    let (done, result) = std::sync::mpsc::channel();
    let writer = store.clone();
    let link = flag.clone();
    std::thread::spawn(move || {
        let _ = done.send(writer.add_link(&link).map_err(|e| e.to_string()));
    });
    result
        .recv_timeout(std::time::Duration::from_secs(120))
        .expect("the write ends")
        .expect("the write succeeds");
    let reader = store.scope_reader();
    assert!(reader.contains(&scope, "si://m/new").unwrap());
    assert_eq!(
        reader.noncanonical(ClassId::of(&rule.class)).unwrap(),
        1,
        "its key is not at its time, so the class is not read from the index"
    );
    store.remove_link(&flag).unwrap();
    assert!(!reader.contains(&scope, "si://m/new").unwrap());
    assert_eq!(reader.noncanonical(ClassId::of(&rule.class)).unwrap(), 0);
}

const NOTE: &str = "si://Note";
const BODY: &str = "si://body";
const TEXT: &str = "si://TextContent";
const TITLE: &str = "si://title";

/// `Message` (a flag), `Note` (a required `body`, no flag) and an abstract
/// class `Text` that holds both.
fn two_class_rules() -> crate::perspectives::sparql_store::type_index::TypeRules {
    use crate::perspectives::sparql_store::type_index::ClassRule;
    let mut rules = message_rules();
    rules.classes.push(ClassRule {
        class: NOTE.to_string(),
        required: vec![BODY.to_string()],
        hydrated: vec![BODY.to_string(), TITLE.to_string()],
        ..ClassRule::default()
    });
    rules.abstracts = vec![(
        TEXT.to_string(),
        vec![MESSAGE.to_string(), NOTE.to_string()],
    )];
    rules
}

fn shared_view(class: &str) -> TestClass {
    TestClass {
        class: class_key(
            crate::perspectives::sparql_store::type_index::SHARED_GRAPH,
            class,
        ),
    }
}

#[test]
fn a_class_with_a_required_predicate_is_keyed_by_that_predicate() {
    let store = SparqlStore::new(None).unwrap();
    store.set_type_rules(two_class_rules()).unwrap();
    let s = TestSigner::generate();
    // The key is the earliest `body` link, not the earliest link.
    store
        .add_link(&signed(&s, "si://n/1", "si://other", "si://x", T0))
        .unwrap();
    store
        .add_link(&signed(&s, "si://n/1", BODY, "literal:string:a", T0 + 5))
        .unwrap();
    store
        .add_link(&signed(&s, "si://n/2", BODY, "literal:string:b", T0 + 2))
        .unwrap();
    let note = TestClass::all(NOTE).class_scope();
    assert_eq!(
        page(&store, &note),
        vec![("si://n/1".into(), T0 + 5), ("si://n/2".into(), T0 + 2)]
    );
    assert_eq!(count(&store, &note), 2);
    // Without the required link it is no member.
    store
        .remove_link(&signed(&s, "si://n/1", BODY, "literal:string:a", T0 + 5))
        .unwrap();
    assert_eq!(page(&store, &note), vec![("si://n/2".into(), T0 + 2)]);
    assert_eq!(count(&store, &note), 1);
    assert_consistent(&store);
}

#[test]
fn local_links_make_members_of_the_all_view_only() {
    let store = SparqlStore::new(None).unwrap();
    store.set_type_rules(message_rules()).unwrap();
    let s = TestSigner::generate();
    store.add_link(&flag_link(&s, "si://m/shared", T0)).unwrap();
    store
        .add_link(&local(flag_link(&s, "si://m/local", T0 + 1)))
        .unwrap();
    let all = TestClass::all(MESSAGE).class_scope();
    let shared = shared_view(MESSAGE).class_scope();
    assert_eq!(count(&store, &all), 2);
    assert_eq!(
        page(&store, &shared),
        vec![("si://m/shared".into(), T0)],
        "a Local flag is no evidence in the shared view"
    );
    // A Shared link to a Local member is no parent in the shared view.
    store
        .add_link(&channel_link(&s, CHANNEL, "si://m/local", T0 + 2))
        .unwrap();
    assert_eq!(
        count(&store, &TestClass::all(MESSAGE).under(CHANNEL, IN_CHANNEL)),
        1
    );
    assert_eq!(
        count(&store, &shared_view(MESSAGE).under(CHANNEL, IN_CHANNEL)),
        0
    );
    assert_consistent(&store);
}

#[test]
fn an_abstract_class_holds_the_members_of_its_concrete_classes() {
    let store = SparqlStore::new(None).unwrap();
    store.set_type_rules(two_class_rules()).unwrap();
    let s = TestSigner::generate();
    store.add_link(&flag_link(&s, "si://m/1", T0 + 3)).unwrap();
    store
        .add_link(&signed(&s, "si://n/1", BODY, "literal:string:a", T0 + 1))
        .unwrap();
    // Both: a member of the abstract class once, with the earlier time.
    store.add_link(&flag_link(&s, "si://n/1", T0 + 7)).unwrap();
    let text = TestClass::all(TEXT).class_scope();
    assert_eq!(count(&store, &text), 2);
    assert_eq!(
        page(&store, &text),
        vec![("si://m/1".into(), T0 + 3), ("si://n/1".into(), T0 + 1)]
    );
    // It stays a member while one concrete class holds it.
    store
        .remove_link(&flag_link(&s, "si://n/1", T0 + 7))
        .unwrap();
    assert_eq!(count(&store, &text), 2);
    store
        .remove_link(&signed(&s, "si://n/1", BODY, "literal:string:a", T0 + 1))
        .unwrap();
    assert_eq!(count(&store, &text), 1);
    assert_consistent(&store);
}

/// The abstract class orders by creation time: every link that hydration reads counts, not
/// only the ones that make the member.
#[test]
fn an_abstract_key_follows_the_earliest_hydrated_link() {
    let store = SparqlStore::new(None).unwrap();
    store.set_type_rules(two_class_rules()).unwrap();
    let s = TestSigner::generate();
    let body = signed(&s, "si://n/1", BODY, "literal:string:a", T0 + 5);
    let early = signed(&s, "si://n/1", TITLE, "literal:string:t", T0 + 1);
    let late = signed(&s, "si://n/1", TITLE, "literal:string:u", T0 + 9);
    let text = TestClass::all(TEXT).class_scope();
    let note = TestClass::all(NOTE).class_scope();
    store.add_link(&body).unwrap();
    store.add_link(&late).unwrap();
    assert_eq!(page(&store, &text), vec![("si://n/1".into(), T0 + 5)]);
    store.add_link(&early).unwrap();
    assert_eq!(page(&store, &text), vec![("si://n/1".into(), T0 + 1)]);
    // The concrete class orders by its probe.
    assert_eq!(page(&store, &note), vec![("si://n/1".into(), T0 + 5)]);
    store.remove_link(&early).unwrap();
    assert_eq!(page(&store, &text), vec![("si://n/1".into(), T0 + 5)]);
    assert_consistent(&store);
}

/// A member of two concrete classes whose creation times differ has no one key: the query
/// chooses the class it reads the record as. The abstract class goes to SPARQL.
#[test]
fn two_creation_times_make_an_abstract_key_inexact() {
    let store = SparqlStore::new(None).unwrap();
    store.set_type_rules(two_class_rules()).unwrap();
    let s = TestSigner::generate();
    let title = signed(&s, "si://n/1", TITLE, "literal:string:t", T0);
    store
        .add_link(&signed(&s, "si://n/1", BODY, "literal:string:a", T0 + 1))
        .unwrap();
    store.add_link(&flag_link(&s, "si://n/1", T0 + 2)).unwrap();
    let class = ClassId::of(&TestClass::all(TEXT).class);
    assert_eq!(store.scope_reader().noncanonical(class).unwrap(), 0);
    // `Note` reads the title and `Message` does not.
    store.add_link(&title).unwrap();
    assert_eq!(store.scope_reader().noncanonical(class).unwrap(), 1);
    store.remove_link(&title).unwrap();
    assert_eq!(store.scope_reader().noncanonical(class).unwrap(), 0);
    assert_consistent(&store);
}

#[test]
fn new_rules_give_the_index_that_writing_under_them_gives() {
    let s = TestSigner::generate();
    let links = vec![
        flag_link(&s, "si://m/1", T0),
        flag_link(&s, "si://m/2", T0 + 1),
        signed(&s, "si://m/2", BODY, "literal:string:a", T0 + 2),
        signed(&s, "si://n/1", BODY, "literal:string:b", T0 + 3),
        local(signed(&s, "si://n/2", BODY, "literal:string:c", T0 + 4)),
        channel_link(&s, CHANNEL, "si://m/1", T0 + 5),
        channel_link(&s, CHANNEL, "si://n/1", T0 + 6),
    ];
    // Rules first, then the links.
    let written = SparqlStore::new(None).unwrap();
    written.set_type_rules(two_class_rules()).unwrap();
    for l in &links {
        written.add_link(l).unwrap();
    }
    // The links first, the rules after: a rebuild.
    let rebuilt = SparqlStore::new(None).unwrap();
    for l in &links {
        rebuilt.add_link(l).unwrap();
    }
    rebuilt.set_type_rules(two_class_rules()).unwrap();
    assert_eq!(index_view(&rebuilt), index_view(&written));
    assert_consistent(&rebuilt);
    // Rules that drop a class and rules that add one again: the same index.
    rebuilt.set_type_rules(message_rules()).unwrap();
    assert_eq!(count(&rebuilt, &TestClass::all(NOTE).class_scope()), 0);
    rebuilt.set_type_rules(two_class_rules()).unwrap();
    assert_eq!(index_view(&rebuilt), index_view(&written));
}
