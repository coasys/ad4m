//! A scoped rebuild of the type index (a shape change that names some classes) moves the scope
//! index of those classes in the transactions that rewrite their derived rows, and leaves the
//! lists of every other class as they are. During the rebuild a read of another class keeps the
//! ordered index; a read of a rebuilt class runs on the plain path.

use super::*;
use crate::perspectives::sparql_store::type_index::FAIL_TYPE_REBUILD;
use crate::perspectives::sparql_store::TYPE_DIRT_MARK;
use std::cell::RefCell;
use std::rc::Rc;

/// The flag value of `Message` after the shape change.
const MESSAGE_TWO: &str = "si://Message2";

/// Rules of `Message` (flagged `message_flag`) and `Channel`.
fn rules_with(message_flag: &str) -> TypeRules {
    let class = |name: &str, flag: &str| ClassRule {
        class: name.to_string(),
        flags: vec![(TYPE.to_string(), flag.to_string())],
        required: Vec::new(),
        single: Vec::new(),
    };
    TypeRules {
        classes: vec![class("Message", message_flag), class("Channel", CHANNEL)],
        ..TypeRules::default()
    }
}

/// The newest members of `class` from the derived graph, as a caller of `querySparql` writes it.
fn page_of(class: &str) -> String {
    format!(
        "SELECT ?m (MIN(?t) AS ?first) WHERE {{ GRAPH <{ALL}> {{ ?m <ad4m://derived/since/{class}> ?t . \
         ?m a ?c }} FILTER(STR(?c) = \"{class}\") }} GROUP BY ?m \
         ORDER BY DESC(?first) ASC(?m) LIMIT 50"
    )
}

fn count_of(class: &str) -> String {
    format!(
        "SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ GRAPH <{ALL}> {{ ?m a ?c }} \
         FILTER(STR(?c) = \"{class}\") FILTER(isIRI(?m)) }}"
    )
}

fn local(mut link: LinkExpression) -> LinkExpression {
    link.status = Some(crate::types::LinkStatus::Local);
    link
}

/// Four members flagged `Message`, four flagged `Message2`, two channels; `Message` rules.
fn world_of_two_flags() -> (World, TestSigner) {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..4u64 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    for i in 4..8u64 {
        world.add(&signed(
            &s,
            &format!("si://m/{i}"),
            TYPE,
            MESSAGE_TWO,
            T0 + 10 + i,
        ));
    }
    for i in 0..2u64 {
        world.add(&signed(&s, &format!("si://ch/{i}"), TYPE, CHANNEL, T0 + i));
    }
    world.indexed.set_type_rules(rules_with(MESSAGE)).unwrap();
    (world, s)
}

/// The entries of the list of `class`, newest first.
fn list_of(store: &SparqlStore, class: &str) -> Vec<(String, u64)> {
    store
        .scope_reader()
        .entries(
            &Scope::Class {
                class: class.to_string(),
            },
            true,
        )
        .map(|entry| entry.unwrap())
        .collect()
}

/// The page and the count of `class` on `store` from the index and from plain SPARQL: they are
/// equal, and `served` says whether the index answered both.
fn answers(store: &SparqlStore, class: &str, served: bool) -> (String, u64) {
    let read = |sparql: String| {
        let (plain, off) = raw(store, &sparql, true);
        let (fast, used) = raw(store, &sparql, false);
        assert!(!off);
        assert_eq!(fast, plain, "{class}: {sparql}");
        assert_eq!(used, served, "{class}: the index answered: {used}");
        fast
    };
    let page = read(page_of(class));
    let count = counted_rows(&read(count_of(class)));
    (page, count)
}

/// A scoped rebuild that moves four members out of `Message` and four in: the list, the counter
/// and the `since` rows of `Message` follow, the ordered index and plain SPARQL agree, the list of
/// `Channel` is untouched, and the shape change did not rebuild the store in full.
#[test]
fn a_scoped_rebuild_moves_the_scope_index_of_its_class() {
    let (world, _) = world_of_two_flags();
    let store = &world.indexed;
    let (page, count) = answers(store, "Message", true);
    assert_eq!(count, 4);
    assert!(
        page.contains("si://m/3") && !page.contains("si://m/4"),
        "{page}"
    );
    let channels_before = list_of(store, "Channel");
    let channel_page = answers(store, "Channel", true);
    assert_eq!(channels_before.len(), 2);
    let rebuilds = store.rebuilds();

    store.set_type_rules(rules_with(MESSAGE_TWO)).unwrap();

    assert_eq!(
        store.rebuilds(),
        rebuilds,
        "a shape change rebuilds the classes it names"
    );
    let (page, count) = answers(store, "Message", true);
    assert_eq!(count, 4);
    for i in 4..8 {
        assert!(
            page.contains(&format!("si://m/{i}\"")),
            "m{i} moved in: {page}"
        );
    }
    for i in 0..4 {
        assert!(
            !page.contains(&format!("si://m/{i}\"")),
            "m{i} moved out: {page}"
        );
    }
    let names: Vec<String> = list_of(store, "Message")
        .into_iter()
        .map(|(n, _)| n)
        .collect();
    assert_eq!(names, ["si://m/7", "si://m/6", "si://m/5", "si://m/4"]);
    let counter = store
        .scope_reader()
        .count(&Scope::Class {
            class: "Message".into(),
        })
        .unwrap();
    assert_eq!(counter, 4);
    assert_eq!(list_of(store, "Channel"), channels_before);
    assert_eq!(answers(store, "Channel", true), channel_page);
}

/// The same change in the private store of a viewer: a private member moves out of `Message`,
/// another moves in, and the viewer's reads still agree with plain SPARQL, from the index.
#[test]
fn a_scoped_rebuild_moves_the_private_scope_entries() {
    let (world, _) = world_of_two_flags();
    let mine = TestSigner::generate();
    let out = local(flag_link(&mine, "si://p/out", T0 + 30));
    let into = local(signed(&mine, "si://p/in", TYPE, MESSAGE_TWO, T0 + 31));
    world.add(&out);
    world.add(&into);
    // The private store takes the rules of the shared one when it opens; the change comes after.
    world.indexed.set_type_rules(rules_with(MESSAGE)).unwrap();
    let view = world.indexed.view_for(&out.author);
    let (page, count) = answers(&view, "Message", true);
    assert_eq!(count, 5);
    assert!(
        page.contains("si://p/out") && !page.contains("si://p/in"),
        "{page}"
    );

    world
        .indexed
        .set_type_rules(rules_with(MESSAGE_TWO))
        .unwrap();

    let (page, count) = answers(&view, "Message", true);
    assert_eq!(count, 5);
    assert!(
        page.contains("si://p/in") && !page.contains("si://p/out"),
        "{page}"
    );
    answers(&view, "Channel", true);
}

/// While a scoped rebuild of `Message` runs, the ordered index answers a read of `Channel` and
/// a read of `Message` runs on the plain path.
#[test]
fn a_scoped_rebuild_keeps_the_ordered_index_for_other_classes() {
    let (world, _) = world_of_two_flags();
    let seen: Rc<RefCell<Vec<(String, bool, bool)>>> = Rc::default();
    let log = seen.clone();
    TYPE_DIRT_MARK.with(|hook| {
        *hook.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
            for class in ["Channel", "Message"] {
                for sparql in [page_of(class), count_of(class)] {
                    let (plain, _) = raw(store, &sparql, true);
                    let (fast, used) = raw(store, &sparql, false);
                    log.borrow_mut()
                        .push((class.to_string(), used, fast == plain));
                }
            }
            assert!(store.class_dirty("Message") && !store.class_dirty("Channel"));
            assert!(
                store.writer_held(),
                "the rules install holds the writer lock of its store"
            );
        }));
    });
    world
        .indexed
        .set_type_rules(rules_with(MESSAGE_TWO))
        .unwrap();
    TYPE_DIRT_MARK.with(|hook| *hook.borrow_mut() = None);
    let seen = seen.borrow();
    assert_eq!(seen.len(), 4);
    for (class, used, equal) in seen.iter() {
        assert!(equal, "{class}: the answers differ");
        assert_eq!(*used, class == "Channel", "{class}: served by the index");
    }
}

/// A scoped rebuild that fails while a read of another class runs: the dirt moved during the
/// read, so the read is made again, and the second read is served. `Message` stays on the plain
/// path, with its dirt left, and the next install of the same rules finishes the rebuild.
#[test]
fn a_dirt_that_moves_during_a_read_makes_the_read_again() {
    use crate::perspectives::sparql_store::ordered::INDEX_READS;
    let (world, _) = world_of_two_flags();
    let store = world.indexed.clone();
    let channel = page_of("Channel");
    let (plain, _) = raw(&store, &channel, true);
    let reads = INDEX_READS.load(Ordering::SeqCst);
    let pages = pages_served();
    *BEFORE_READS.lock().unwrap() = None;
    *AFTER_READS.lock().unwrap() = Some(Box::new(|store: &SparqlStore| {
        *AFTER_READS.lock().unwrap() = None;
        FAIL_TYPE_REBUILD.with(|f| f.set(true));
        assert!(store.set_type_rules(rules_with(MESSAGE_TWO)).is_err());
        FAIL_TYPE_REBUILD.with(|f| f.set(false));
    }));
    let (fast, _) = raw(&store, &channel, false);
    assert_eq!(fast, plain);
    assert_eq!(INDEX_READS.load(Ordering::SeqCst) - reads, 2, "read again");
    assert_eq!(pages_served() - pages, 1, "the second read was served");
    // `Message` is out of date: its reads go to the plain path.
    assert!(store.class_dirty("Message") && !store.class_dirty("Channel"));
    let (_, used) = raw(&store, &page_of("Message"), false);
    assert!(!used);
    // The same rules again finish the rebuild, and the index answers `Message` again.
    store.set_type_rules(rules_with(MESSAGE_TWO)).unwrap();
    assert!(!store.class_dirty("Message"));
    let (page, count) = answers(&store, "Message", true);
    assert_eq!(count, 4);
    assert!(page.contains("si://m/7"), "{page}");
}
