//! On a pool host a tenant whose entitlement `exp` has passed answers 403
//! `entitlement-invalid: expired` to every call but reads, exports, usage, leave and
//! `host.renew`. The one place sessions are admitted is the dispatcher's `admit_entry`, so the
//! test walks `HandlerMap::admit`, the dispatcher's steps before the handler.

use std::sync::atomic::Ordering;
use std::sync::Arc;

use serde_json::{json, Value};

use crate::agent::capabilities::get_user_default_capabilities;
use crate::api::ws_handler::{build_handler_map, WsRpcError};
use crate::db::TenantRow;
use crate::hosting::entitlement_gate::test_support::POOL_FORCED;
use crate::perspectives::interpretation_test_support::ensure_db_init;
use crate::types::RequestContext;

const DID: &str = "did:key:pool-tenant";

/// Turns the pool gate on for the test and off again when it ends, even on a panic.
struct PoolGate;

impl PoolGate {
    fn on() -> Self {
        POOL_FORCED.store(true, Ordering::SeqCst);
        PoolGate
    }
}

impl Drop for PoolGate {
    fn drop(&mut self) {
        POOL_FORCED.store(false, Ordering::SeqCst);
    }
}

fn world(exp: u64) {
    ensure_db_init();
    crate::config::set_global_config(crate::config::Ad4mConfig::default());
    let db = crate::db_backend::db_backend();
    crate::db::Ad4mDb::with_global_instance(|db| db.clear_hosting_for_test().unwrap());
    db.insert_tenant(&TenantRow {
        id: "t-pool".into(),
        did_scid: "did:scid:coasys:1:pool".into(),
        device_key_name: Some("user:t-pool".into()),
        device_did: Some(DID.into()),
        state: "active".into(),
        joined_via: "\"anyone\"".into(),
        created_at: 10,
        activated_at: Some(11),
        detached_at: None,
        pending_expires_at: None,
        moving_to: None,
    })
    .unwrap();
    db.set_tenant_entitlement_exp("t-pool", exp).unwrap();
}

fn now() -> u64 {
    chrono::Utc::now().timestamp() as u64
}

async fn admit(method: &str, params: Value) -> Result<(), WsRpcError> {
    let session = Arc::new(RequestContext::user_for_test(
        DID,
        get_user_default_capabilities(),
    ));
    build_handler_map().admit(method, &params, &session).await
}

fn expired(answer: &Result<(), WsRpcError>) -> bool {
    matches!(answer, Err(e) if e.code == 403 && e.message == "entitlement-invalid: expired")
}

fn writes() -> Vec<(&'static str, Value)> {
    vec![
        ("perspective.create", json!({ "name": "p" })),
        ("ai.embed", json!({ "modelId": "m", "text": "t" })),
        ("neighbourhood.join", json!({ "url": "neighbourhood://Qm" })),
    ]
}

#[tokio::test]
async fn a_tenant_past_its_exp_answers_403_entitlement_invalid_expired() {
    let _pool = PoolGate::on();
    world(now() - 1);
    for (method, params) in writes() {
        let answer = admit(method, params).await;
        assert!(expired(&answer), "{method}: {answer:?}");
    }
}

#[tokio::test]
async fn a_tenant_past_its_exp_may_still_read_renew_see_usage_export_and_leave() {
    let _pool = PoolGate::on();
    world(now() - 1);
    for (method, params) in [
        ("perspective.all", json!(null)),
        ("host.renew", json!({ "entitlement": "e" })),
        ("host.usage", json!(null)),
        ("host.leave", json!({ "keepData": true })),
        ("data.exportPrepare", json!({})),
    ] {
        let answer = admit(method, params).await;
        assert!(!expired(&answer), "{method}: {answer:?}");
    }
}

#[tokio::test]
async fn a_tenant_before_its_exp_is_admitted() {
    let _pool = PoolGate::on();
    world(now() + 600);
    for (method, params) in writes() {
        let answer = admit(method, params).await;
        assert!(!expired(&answer), "{method}: {answer:?}");
    }
}

#[tokio::test]
async fn a_host_without_a_pool_gate_ignores_the_exp() {
    world(now() - 1);
    for (method, params) in writes() {
        let answer = admit(method, params).await;
        assert!(!expired(&answer), "{method}: {answer:?}");
    }
}

/// The renewal itself reaches its handler and the handler refuses a host with no pool gate
/// by answering none, not by an error.
#[tokio::test]
async fn host_renew_on_a_host_without_a_pool_gate_answers_no_exp() {
    world(now() - 1);
    let session = Arc::new(RequestContext::user_for_test(
        DID,
        get_user_default_capabilities(),
    ));
    let answer = build_handler_map()
        .dispatch("host.renew", json!({ "entitlement": "e" }), session)
        .await
        .unwrap();
    assert_eq!(answer, json!({ "exp": null }));
}
