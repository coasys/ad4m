//! Tenants of a multi-user host right after an executor restart: the perspectives open in the
//! background while the API already answers, and a tenant that lists its perspectives in that
//! window must get all of its own. The client keeps the list it was first given and changes it
//! only by events, and no event announces a perspective the start-up opens.

use std::sync::Arc;

use futures::future::join_all;
use serde_json::json;

use crate::agent::capabilities::ALL_CAPABILITY;
use crate::api::ws_handler::build_handler_map;
use crate::perspectives::interpretation_test_support::ensure_db_init;
use crate::perspectives::{all_perspectives, remove_perspective, set_opened};
use crate::types::{PerspectiveHandle, RequestContext};

const TENANTS: [&str; 3] = [
    "did:key:restart-tenant-a",
    "did:key:restart-tenant-b",
    "did:key:restart-tenant-c",
];

#[tokio::test]
async fn a_tenant_listing_while_the_start_up_opens_perspectives_gets_all_its_own() {
    crate::test_utils::setup_wallet();
    ensure_db_init();
    crate::agent::AgentService::init_global_test_instance();
    let open_before: Vec<String> = all_perspectives().iter().map(|p| p.uuid.clone()).collect();

    // What the first life left in the database: one perspective per tenant, no instance.
    let stored: Vec<PerspectiveHandle> = TENANTS
        .iter()
        .map(|did| {
            let handle = PerspectiveHandle::new_with_owner(format!("of {did}"), did.to_string());
            crate::db_backend::db_backend()
                .add_perspective(&handle)
                .unwrap();
            handle
        })
        .collect();

    // The restart: the start-up begins to open the perspectives, and the tenants ask at once.
    set_opened(false);
    crate::perspectives::open_at_start();
    let handlers = build_handler_map();
    let listed = join_all(TENANTS.iter().map(|did| {
        let ctx = Arc::new(RequestContext::user_for_test(
            did,
            vec![ALL_CAPABILITY.clone()],
        ));
        handlers.dispatch("perspective.all", json!(null), ctx)
    }))
    .await;

    for ((did, handle), listed) in TENANTS.iter().zip(&stored).zip(listed) {
        let uuids: Vec<String> = listed
            .unwrap()
            .as_array()
            .unwrap()
            .iter()
            .filter_map(|p| p["uuid"].as_str().map(str::to_string))
            .collect();
        assert_eq!(uuids, vec![handle.uuid.clone()], "{did} lists its own");
    }

    // The start-up opened every perspective the database holds: close what this test opened.
    for p in all_perspectives() {
        if !open_before.contains(&p.uuid) {
            remove_perspective(&p.uuid).await;
        }
    }
}
