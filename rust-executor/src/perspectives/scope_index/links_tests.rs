//! The link scope: the admitted links of one source and predicate, by time,
//! kept by the link write and remove paths and needing no type rule.

use super::test_support::*;
use super::Scope;
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;

fn links(source: &str, predicate: &str) -> Scope {
    Scope::Links {
        source: source.to_string(),
        predicate: predicate.to_string(),
    }
}

/// The times, in milliseconds and newest first, of the entries of `scope`.
fn times(store: &SparqlStore, scope: &Scope) -> Vec<u64> {
    store
        .scope_reader()
        .entries(scope, true)
        .map(|e| e.unwrap().1 / 1_000_000)
        .collect()
}

#[test]
fn a_written_link_is_in_the_scope_of_its_source_and_predicate() {
    // No type rule is installed: the link scope needs none.
    let store = SparqlStore::new(None).unwrap();
    let s = TestSigner::generate();
    let scope = links("si://a", "si://likes");
    store
        .add_link(&signed(&s, "si://a", "si://likes", "si://x", T0 + 5))
        .unwrap();
    store
        .add_link(&signed(&s, "si://a", "si://likes", "si://y", T0 + 9))
        .unwrap();
    // Another predicate and another source are other scopes.
    store
        .add_link(&signed(&s, "si://a", "si://knows", "si://x", T0))
        .unwrap();
    store
        .add_link(&signed(&s, "si://b", "si://likes", "si://x", T0))
        .unwrap();
    assert_eq!(times(&store, &scope), [T0 + 9, T0 + 5]);
    assert_eq!(store.scope_reader().count(&scope).unwrap(), 2);
    assert_eq!(times(&store, &links("si://a", "si://knows")), [T0]);
    assert_eq!(times(&store, &links("si://b", "si://likes")), [T0]);
    assert_consistent(&store);
}

#[test]
fn a_removed_link_leaves_its_scope() {
    let store = SparqlStore::new(None).unwrap();
    let s = TestSigner::generate();
    let scope = links("si://a", "si://likes");
    let x = signed(&s, "si://a", "si://likes", "si://x", T0 + 5);
    let y = signed(&s, "si://a", "si://likes", "si://y", T0 + 9);
    store.add_link(&x).unwrap();
    store.add_link(&y).unwrap();
    store.remove_link(&x).unwrap();
    assert_eq!(times(&store, &scope), [T0 + 9]);
    assert_eq!(store.scope_reader().count(&scope).unwrap(), 1);
    store.remove_link(&y).unwrap();
    assert!(times(&store, &scope).is_empty());
    assert_eq!(store.scope_reader().count(&scope).unwrap(), 0);
    // Writing it again after its removal puts the entry back.
    store.add_link(&x).unwrap();
    assert_eq!(times(&store, &scope), [T0 + 5]);
    assert_consistent(&store);
}

#[test]
fn writing_a_link_again_keeps_one_entry() {
    let store = SparqlStore::new(None).unwrap();
    let s = TestSigner::generate();
    let x = signed(&s, "si://a", "si://likes", "si://x", T0);
    store.add_link(&x).unwrap();
    store.add_link(&x).unwrap();
    store
        .apply_diff(&[], std::slice::from_ref(&x), &|_| true)
        .unwrap();
    assert_eq!(
        store
            .scope_reader()
            .count(&links("si://a", "si://likes"))
            .unwrap(),
        1
    );
    assert_consistent(&store);
}

#[test]
fn a_link_that_is_not_admitted_has_no_entry() {
    let store = SparqlStore::new(None).unwrap();
    let s = TestSigner::generate();
    store
        .add_link(&forged(&s, "si://a", "si://likes", "si://x", T0))
        .unwrap();
    assert_eq!(
        store
            .scope_reader()
            .count(&links("si://a", "si://likes"))
            .unwrap(),
        0
    );
    assert_consistent(&store);
}

#[test]
fn an_index_of_links_is_the_same_after_a_rebuild() {
    let store = SparqlStore::new(None).unwrap();
    let s = TestSigner::generate();
    let kept = signed(&s, "si://a", "si://likes", "si://x", T0 + 1);
    let gone = signed(&s, "si://a", "si://likes", "si://y", T0 + 2);
    store.add_link(&kept).unwrap();
    store.add_link(&gone).unwrap();
    store.remove_link(&gone).unwrap();
    let written = index_view(&store);
    assert_eq!(written.entries.len(), 1);
    // A change of type rules rebuilds the index from the stored links.
    store.set_type_rules(message_rules()).unwrap();
    assert_eq!(index_view(&store), written);
}
