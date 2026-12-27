//! `GET /v1/health` names the store's version and the interface number (`protocol`) an executor
//! checks before it uses the store.

mod common;

use common::TestStore;

#[tokio::test]
async fn health_names_the_version_and_the_protocol() {
    let store = TestStore::new();
    let reply = store.get("/v1/health").await;
    assert_eq!(reply.status, 200);
    assert_eq!(reply.body["ok"], true);
    assert_eq!(reply.body["version"], env!("CARGO_PKG_VERSION"));
    assert_eq!(
        reply.body["protocol"],
        u64::from(ad4m_ldk::identity::STORE_PROTOCOL)
    );
}
