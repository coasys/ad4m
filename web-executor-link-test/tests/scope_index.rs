//! The scope index is off in the web executor: its builds and compactions run on threads,
//! which a browser does not have. `SparqlStore` opens it through `ScopeIndex::open`, and an
//! index that is off registers no class, so it starts no build.
#![cfg(target_arch = "wasm32")]

use oxigraph::store::Store;
use rust_executor::perspectives::scope_index::ScopeIndex;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
fn the_scope_index_opens_off_and_writes_nothing() {
    let store = Store::new().expect("an in-memory store");
    let index = ScopeIndex::open(&store).expect("open the index");
    assert!(!index.enabled(), "no threads to build or compact with");
    assert!(
        index.unfinished(&store).expect("read the marks").is_empty(),
        "no build to resume"
    );
    assert!(
        store.aux_scan(&[], &[], false).next().is_none(),
        "an index that is off leaves the store as it was"
    );
}
