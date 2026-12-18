//! A saved perspective is open again after a reload. `boot` calls `open_at_start`, so a
//! perspective (and its link rows) kept in the database image of an earlier run is open with
//! its links once the start-up has finished — the web boot lost this call once, when the AI
//! init replaced it (#2161 review round 4).
//!
//! Its own test binary: the storage choice and the file store are per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::rt::fs;
use rust_executor::types::{
    ExpressionProof, Link, LinkExpression, LinkQuery, LinkStatus, PerspectiveHandle,
    PerspectiveState,
};
use rust_executor::web::{boot, db};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
const stored = new Map();
export function fakeStore() {
  return {
    load() { return Promise.resolve([...stored.entries()]); },
    put(path, bytes) { stored.set(path, bytes.slice()); return Promise.resolve(); },
  };
}
export function seed(path, bytes) { stored.set(path, bytes); }
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store() -> js_sys::Object;
    fn seed(path: &str, bytes: &[u8]);
}

const UUID: &str = "persistent-reload-perspective";

fn link(target: &str) -> LinkExpression {
    LinkExpression {
        author: "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK".into(),
        timestamp: "2026-12-09T00:00:00.000Z".into(),
        data: Link {
            source: "test://reload/s".into(),
            predicate: Some("test://reload/p".into()),
            target: target.into(),
        },
        proof: ExpressionProof {
            key: "#key".into(),
            signature: "00".into(),
            anchor: Some(7),
        },
        status: Some(LinkStatus::Local),
    }
}

/// The database image an earlier run left: a perspective with two links, serialized.
fn previous_run() -> Vec<u8> {
    rust_executor::db::Ad4mDb::init_global_instance(":memory:").expect("scratch database");
    let db = rust_executor::db::Ad4mDb::global_instance();
    let db = db.lock().unwrap();
    let db = db.as_ref().expect("the database is open");
    db.add_perspective(&PerspectiveHandle {
        uuid: UUID.into(),
        name: Some("kept across reload".into()),
        neighbourhood: None,
        shared_url: None,
        state: PerspectiveState::Private,
        owners: None,
    })
    .unwrap();
    db.add_many_links(
        UUID,
        vec![link("test://reload/one"), link("test://reload/two")],
        &LinkStatus::Local,
    )
    .unwrap();
    db.connection()
        .serialize(rusqlite::MAIN_DB)
        .unwrap()
        .to_vec()
}

#[wasm_bindgen_test]
async fn a_saved_perspective_is_open_with_its_links_after_a_reload() {
    seed(db::SNAPSHOT_PATH, &previous_run());
    fs::restore(fake_store()).await.unwrap();
    let opened = db::open_storage(true).await.expect("open_storage");
    assert_eq!(opened.backend, db::Backend::FileStore);

    boot::boot("{}").expect("boot on the restored database");
    rust_executor::perspectives::opened().await;

    let perspective = rust_executor::perspectives::get_perspective(UUID)
        .expect("the saved perspective is open after boot");
    let mut targets: Vec<String> = perspective
        .get_links(&LinkQuery {
            include_unverified: Some(true),
            ..Default::default()
        })
        .await
        .expect("read links")
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    targets.sort();
    assert_eq!(targets, ["test://reload/one", "test://reload/two"]);
}
