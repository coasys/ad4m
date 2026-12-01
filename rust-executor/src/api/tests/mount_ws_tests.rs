//! `perspective.mount` and `perspective.syncMount` over RPC. A mount reads
//! the language as the perspective's owner (#1775), so a managed user mounts
//! and syncs its own perspectives as itself.

use std::sync::Arc;

use serde_json::{json, Value};

use crate::agent::capabilities::perspective_update_capability;
use crate::api::tests::support::registered_perspective;
use crate::api::ws_handler::build_handler_map;
use crate::languages::mount_tests::load_mount_test_language;
use crate::types::RequestContext;

async fn call_as(ctx: RequestContext, method: &str, params: Value) -> Result<Value, (u16, String)> {
    build_handler_map()
        .dispatch(method, params, Arc::new(ctx))
        .await
        .map_err(|e| (e.code, e.message))
}

fn update_everywhere() -> Vec<crate::agent::capabilities::Capability> {
    vec![perspective_update_capability(vec!["*".to_string()])]
}

#[tokio::test]
async fn a_managed_users_mount_and_sync_read_the_language_as_that_user() {
    let lang = load_mount_test_language().await;
    let p = registered_perspective(&[]).await;
    let alice_did = crate::test_utils::create_test_user("alicemountuser@mount.test");
    let alice = alice_did.as_str();
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .persisted
        .update(|h| h.add_owner(alice))
        .await;
    let params = json!({ "uuid": p.0, "languageAddress": lang });

    for method in ["perspective.mount", "perspective.syncMount"] {
        call_as(
            RequestContext::user_for_test(alice, update_everywhere()),
            method,
            params.clone(),
        )
        .await
        .unwrap_or_else(|e| panic!("{method}: {e:?}"));
    }
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    assert_eq!(perspective.mounts().await.unwrap(), vec![lang.clone()]);
    crate::perspectives::unregister_mount(&lang, &p.0);

    let agents =
        crate::languages::mount_tests::interact(&format!("{lang}://project"), "agents", json!({}))
            .await
            .unwrap();
    let snapshots: Vec<&Value> = agents
        .as_array()
        .unwrap()
        .iter()
        .filter(|a| a["what"] == "mountSnapshot")
        .collect();
    assert_eq!(snapshots.len(), 2, "{agents}");
    for read in snapshots {
        assert_eq!(read["agent"], json!(alice), "{agents}");
    }
}

#[tokio::test]
async fn the_main_agent_may_mount_and_sync() {
    let lang = load_mount_test_language().await;
    let p = registered_perspective(&[]).await;
    let params = json!({ "uuid": p.0, "languageAddress": lang });

    let mounted = call_as(
        RequestContext::app_for_test(update_everywhere()),
        "perspective.mount",
        params.clone(),
    )
    .await
    .unwrap();
    assert_eq!(mounted, json!(true));
    call_as(
        RequestContext::app_for_test(update_everywhere()),
        "perspective.syncMount",
        params,
    )
    .await
    .unwrap();

    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    assert_eq!(perspective.mounts().await.unwrap(), vec![lang.clone()]);
    crate::perspectives::unregister_mount(&lang, &p.0);
}

#[test]
fn a_mount_and_a_sync_get_the_long_timeout() {
    // A first mount fetches and writes the whole snapshot inside the call,
    // like a sync: on the short timeout a client gives up while it runs.
    let map = build_handler_map();
    for method in ["perspective.mount", "perspective.syncMount"] {
        let spec = map
            .specs()
            .into_iter()
            .find(|s| s.name == method)
            .unwrap_or_else(|| panic!("{method} is not registered"));
        assert!(spec.long, "{method} has the short timeout");
    }
}

/// `perspective.mount` runs as its caller, who must own the perspective
/// (hook H1; design step 8: any owner, several owners share one mirror). An
/// app acting as the main agent cannot mount Alice's perspective; Alice can
/// mount one she owns together with Bob.
#[tokio::test]
async fn a_mount_needs_the_caller_to_be_an_owner() {
    let lang = load_mount_test_language().await;
    let alice_did = crate::test_utils::create_test_user("aliceanowner@mount.test");
    let alice = alice_did.as_str();
    let bob_did = crate::test_utils::create_test_user("bobanowner@mount.test");
    let as_alice = || RequestContext::user_for_test(alice, update_everywhere());
    let as_main = || RequestContext::app_for_test(update_everywhere());

    let p = registered_perspective(&[]).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    perspective.persisted.update(|h| h.add_owner(alice)).await;
    let params = json!({ "uuid": p.0, "languageAddress": lang });
    let refused = call_as(as_main(), "perspective.mount", params).await;
    assert!(
        refused.is_err(),
        "the main agent mounted Alice's perspective"
    );
    assert!(perspective.mounts().await.unwrap().is_empty());

    let shared = registered_perspective(&[]).await;
    let perspective = crate::perspectives::get_perspective(&shared.0).unwrap();
    for owner in [alice, bob_did.as_str()] {
        perspective.persisted.update(|h| h.add_owner(owner)).await;
    }
    let params = json!({ "uuid": shared.0, "languageAddress": lang, "purpose": "things" });
    let error = call_as(as_alice(), "perspective.mount", params.clone())
        .await
        .unwrap_err();
    assert!(error.1.contains("per-user"), "{error:?}");
    assert!(perspective.mounts().await.unwrap().is_empty());
    crate::languages::mount_tests::interact(
        &format!("{lang}://project"),
        "setSharedDataset",
        json!({"shared": true}),
    )
    .await
    .unwrap();
    call_as(as_alice(), "perspective.mount", params)
        .await
        .unwrap();
    let list = perspective.mount_list().await.unwrap();
    crate::perspectives::unregister_mount(&lang, &shared.0);
    assert_eq!(list.len(), 1, "{list:?}");
    assert_eq!(list[0].purpose, "things");
    assert_eq!(list[0].author, alice_did);
}

/// Finding 4: `perspective.unmount` goes through the same gate as
/// `perspective.mount` (hook H1: the caller must own the perspective), and
/// `perspective.syncMount` needs the caller to be its owner. An app acting
/// as the main agent on Alice's perspective can do neither; Alice can.
#[tokio::test]
async fn unmount_and_sync_mount_refuse_a_caller_who_is_not_an_owner() {
    let lang = load_mount_test_language().await;
    let alice_did = crate::test_utils::create_test_user("aliceunmountgate@mount.test");
    let alice = alice_did.as_str();
    let as_alice = || RequestContext::user_for_test(alice, update_everywhere());
    let as_main = || RequestContext::app_for_test(update_everywhere());
    let p = registered_perspective(&[]).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    perspective.persisted.update(|h| h.add_owner(alice)).await;
    let params = json!({ "uuid": p.0, "languageAddress": lang });
    call_as(as_alice(), "perspective.mount", params.clone())
        .await
        .unwrap();

    for method in ["perspective.unmount", "perspective.syncMount"] {
        let refused = call_as(as_main(), method, params.clone()).await;
        assert!(refused.is_err(), "{method} by a non-owner went through");
    }
    assert_eq!(perspective.mounts().await.unwrap(), vec![lang.clone()]);

    call_as(as_alice(), "perspective.syncMount", params.clone())
        .await
        .unwrap();
    call_as(as_alice(), "perspective.unmount", params.clone())
        .await
        .unwrap();
    assert!(perspective.mounts().await.unwrap().is_empty());
    crate::perspectives::unregister_mount(&lang, &p.0);
}
