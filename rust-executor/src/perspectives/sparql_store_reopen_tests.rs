//! A stored store opened again, as after an executor restart: it rebuilds its type index and
//! scope index only when it was not built from the rules it is then given.

use super::type_index::{self, types_of, TypeRules, ALL_GRAPH};
use super::SparqlStore;
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::test_support::{
    assert_consistent, flag_link, message_rules, signed, T0,
};
use crate::perspectives::scope_index::{Scope, BUILT_FROM_KEY};
use crate::types::{LinkExpression, LinkStatus};

const SHARED: &str = "si://m/shared";
const LOCAL: &str = "si://m/local";

/// A stored store of `Message`s: a shared one and a local one of `signer`, built with `rules`
/// and closed.
struct Stored {
    dir: tempfile::TempDir,
    signer: TestSigner,
}

impl Stored {
    fn new(rules: TypeRules) -> Self {
        let stored = Stored {
            dir: tempfile::tempdir().unwrap(),
            signer: TestSigner::generate(),
        };
        let store = stored.open();
        store.set_type_rules(rules).unwrap();
        store.add_link(&stored.flag(SHARED)).unwrap();
        store
            .view_for(&stored.signer.did)
            .add_link(&stored.local_flag(LOCAL))
            .unwrap();
        stored
    }

    fn open(&self) -> SparqlStore {
        SparqlStore::new(Some(self.dir.path().to_str().unwrap())).unwrap()
    }

    /// Open the store and give it `rules`, as an executor start does.
    fn start(&self, rules: TypeRules) -> SparqlStore {
        let store = self.open();
        store.set_type_rules(rules).unwrap();
        store
    }

    fn private(&self, store: &SparqlStore) -> SparqlStore {
        store
            .view_private_of(&self.signer.did)
            .expect("the private store of the signer")
    }

    fn flag(&self, id: &str) -> LinkExpression {
        flag_link(&self.signer, id, T0)
    }

    fn local_flag(&self, id: &str) -> LinkExpression {
        let mut link = self.flag(id);
        link.status = Some(LinkStatus::Local);
        link
    }

    fn body(&self, id: &str) -> LinkExpression {
        signed(&self.signer, id, "si://body", "literal:string:hi", T0 + 1)
    }

    /// The rebuilds of the shared store and of the private one.
    fn rebuilds(&self, store: &SparqlStore) -> (usize, usize) {
        (store.rebuilds(), self.private(store).rebuilds())
    }

    /// The members the scope index of the shared store and of the private one list.
    fn listed(&self, store: &SparqlStore) -> (i64, i64) {
        let private = self.private(store);
        assert_consistent(store);
        assert_consistent(&private);
        (members(store), members(&private))
    }
}

fn members(store: &SparqlStore) -> i64 {
    let class = Scope::Class {
        class: "Message".to_string(),
    };
    store.scope_reader().count(&class).unwrap()
}

/// `Message` with a required body.
fn with_body() -> TypeRules {
    let mut rules = message_rules();
    rules.classes[0].required.push("si://body".to_string());
    rules
}

/// Remove the record of what `store` was built from, as a store written before the record was
/// kept has none.
fn forget_build(store: &SparqlStore) {
    let mut tx = store.raw_store().start_transaction().unwrap();
    tx.aux_delete(&BUILT_FROM_KEY);
    tx.commit().unwrap();
}

fn built_from(store: &SparqlStore) -> Option<Vec<u8>> {
    store.raw_store().aux_get(&BUILT_FROM_KEY).unwrap()
}

#[test]
fn a_reopened_store_given_the_same_rules_rebuilds_nothing() {
    let stored = Stored::new(message_rules());
    let store = stored.start(message_rules());
    assert_eq!(stored.rebuilds(&store), (0, 0));
    assert_eq!(stored.listed(&store), (1, 1));
    assert!(store.scope_index.is_ready());

    // Writes after the reopen reach both indexes.
    store.add_link(&stored.flag("si://m/2")).unwrap();
    store
        .view_for(&stored.signer.did)
        .add_link(&stored.local_flag("si://m/3"))
        .unwrap();
    store.remove_link(&stored.flag(SHARED)).unwrap();
    assert_eq!(stored.listed(&store), (1, 2));
    assert_eq!(types_of(&store, ALL_GRAPH, "si://m/2"), ["Message"]);
    assert!(types_of(&store, ALL_GRAPH, SHARED).is_empty());
    drop(store);

    // And they leave the record true: the next start rebuilds nothing either.
    let store = stored.start(message_rules());
    assert_eq!(stored.rebuilds(&store), (0, 0));
    assert_eq!(stored.listed(&store), (1, 2));
}

#[test]
fn a_reopened_store_given_other_rules_rebuilds() {
    let stored = Stored::new(message_rules());
    let store = stored.start(with_body());
    assert_eq!(stored.rebuilds(&store), (1, 1));
    assert_eq!(stored.listed(&store), (0, 0));
    drop(store);

    let store = stored.start(with_body());
    assert_eq!(stored.rebuilds(&store), (0, 0));
}

#[test]
fn a_store_with_no_record_of_its_build_rebuilds_once() {
    let stored = Stored::new(message_rules());
    let store = stored.open();
    forget_build(&store);
    forget_build(&stored.private(&store));
    drop(store);

    let store = stored.start(message_rules());
    assert_eq!(stored.rebuilds(&store), (1, 1));
    assert_eq!(stored.listed(&store), (1, 1));
    drop(store);

    let store = stored.start(message_rules());
    assert_eq!(stored.rebuilds(&store), (0, 0));
}

/// The record is written by the rebuild's own transaction: a rebuild that does not commit
/// leaves none, and a committed one has it.
#[test]
fn only_a_committed_rebuild_records_its_rules() {
    let store = SparqlStore::new(None).unwrap();
    forget_build(&store);
    let mut tx = store.raw_store().start_transaction().unwrap();
    type_index::rebuild(&mut tx, store.raw_store(), None, &message_rules()).unwrap();
    drop(tx);
    assert_eq!(built_from(&store), None);

    store.set_type_rules(message_rules()).unwrap();
    assert!(built_from(&store).is_some());
}

/// A write before the rules are given (the start-up sweep and migrations) leaves the derived
/// state behind the links, so the install rebuilds.
#[test]
fn a_shared_write_before_the_rules_rebuilds() {
    let stored = Stored::new(message_rules());
    let store = stored.open();
    store.add_link(&stored.flag("si://m/early")).unwrap();
    store.set_type_rules(message_rules()).unwrap();
    assert_eq!(stored.rebuilds(&store), (1, 1));
    assert_eq!(stored.listed(&store), (2, 1));
}

#[test]
fn a_local_write_before_the_rules_rebuilds_the_private_store() {
    let stored = Stored::new(message_rules());
    let store = stored.open();
    store
        .view_for(&stored.signer.did)
        .add_link(&stored.local_flag("si://m/early"))
        .unwrap();
    store.set_type_rules(message_rules()).unwrap();
    assert_eq!(stored.rebuilds(&store), (0, 1));
    assert_eq!(stored.listed(&store), (1, 2));
}

/// A private store's derived state follows the shared links in a second transaction. A process
/// that stops between the two leaves the private store marked to rebuild.
#[test]
fn a_stop_before_the_private_refresh_rebuilds_the_private_store() {
    let stored = Stored::new(with_body());
    let store = stored.start(with_body());
    store.stop_before_derived_refresh();
    store
        .view_for(&stored.signer.did)
        .add_link(&stored.body(LOCAL))
        .expect_err("the induced stop");
    assert_eq!(members(&stored.private(&store)), 0, "not refreshed");
    drop(store);

    let store = stored.start(with_body());
    assert_eq!(stored.rebuilds(&store), (0, 1));
    assert_eq!(members(&stored.private(&store)), 1);
}

#[test]
fn a_cleared_store_rebuilds_at_the_next_start() {
    let stored = Stored::new(message_rules());
    let store = stored.start(message_rules());
    store.clear().unwrap();
    drop(store);

    let store = stored.start(message_rules());
    assert_eq!(stored.rebuilds(&store), (1, 1));
    assert_eq!(stored.listed(&store), (0, 0));
}

/// A private store that opens while the executor runs, and its first writes, need no rebuild
/// at the next start.
#[test]
fn a_private_store_opened_after_the_rules_is_not_rebuilt() {
    let dir = tempfile::tempdir().unwrap();
    let stored = Stored {
        dir,
        signer: TestSigner::generate(),
    };
    let store = stored.start(message_rules());
    store
        .view_for(&stored.signer.did)
        .add_link(&stored.local_flag(LOCAL))
        .unwrap();
    drop(store);

    let store = stored.start(message_rules());
    assert_eq!(stored.rebuilds(&store), (0, 0));
    assert_eq!(stored.listed(&store), (0, 1));
}
