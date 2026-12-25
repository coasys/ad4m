//! The scope index is on in the web executor: the type index writes it in the store's own
//! transaction, so no write of it needs a thread, and a compaction that cannot start a thread
//! is skipped. `SparqlStore` opens it through `ScopeIndex::open`, which writes the layout
//! version of the index into a new store.
#![cfg(target_arch = "wasm32")]

use oxigraph::store::Store;
use rust_executor::perspectives::scope_index::ScopeIndex;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
fn the_scope_index_opens_without_a_thread() {
    let store = Store::new().expect("an in-memory store");
    ScopeIndex::open(&store).expect("open the index");
    assert!(
        store.aux_scan(&[], &[], false).next().is_some(),
        "the index wrote its layout version"
    );
}
