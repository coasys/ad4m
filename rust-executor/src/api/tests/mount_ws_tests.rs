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

/// `perspective.mount` runs as its caller, who must be the perspective's single owner (#1775):
/// a perspective owned by main + Alice or Bob + Alice mounts nothing, whoever asks, and
/// another agent cannot mount Alice's perspective as her.
#[tokio::test]
async fn a_mount_needs_the_caller_to_be_the_single_owner() {
    let lang = load_mount_test_language().await;
    let alice_did = crate::test_utils::create_test_user("alicesingleowner@mount.test");
    let alice = alice_did.as_str();
    let bob = "did:key:z6MkBobSingleOwner";
    let main_did =
        crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()).unwrap();
    let as_alice = || RequestContext::user_for_test(alice, update_everywhere());
    let as_bob = || RequestContext::user_for_test(bob, update_everywhere());
    let as_main = || RequestContext::app_for_test(update_everywhere());
    let cases: Vec<(Vec<String>, Vec<(&str, RequestContext)>)> = vec![
        (
            vec![main_did.clone(), alice.to_string()],
            vec![("alice", as_alice()), ("main", as_main())],
        ),
        (
            vec![bob.to_string(), alice.to_string()],
            vec![("alice", as_alice()), ("bob", as_bob())],
        ),
        (vec![alice.to_string()], vec![("main", as_main())]),
    ];
    for (owners, callers) in cases {
        for (who, ctx) in callers {
            let p = registered_perspective(&[]).await;
            let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
            for owner in &owners {
                perspective.persisted.update(|h| h.add_owner(owner)).await;
            }
            let params = json!({ "uuid": p.0, "languageAddress": lang });
            let result = call_as(ctx, "perspective.mount", params).await;
            let mounts = perspective.mounts().await.unwrap();
            crate::perspectives::unregister_mount(&lang, &p.0);
            assert!(
                result.is_err(),
                "owners {owners:?}: {who}'s mount went through"
            );
            assert!(mounts.is_empty(), "owners {owners:?}, caller {who}");
        }
    }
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

/// Joining through RPC must preserve the owner's mirror and membership on refusal.
#[tokio::test]
async fn a_second_owner_cannot_join_a_mounted_neighbourhood_over_rpc() {
    let lang = load_mount_test_language().await;
    let p = registered_perspective(&[]).await;
    let mut perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    let alice = crate::test_utils::create_test_user("rpcmountowner@mount.test");
    let bob = crate::test_utils::create_test_user("rpcmountjoiner@mount.test");
    let url = format!("neighbourhood://mounted-{}", p.0);
    perspective
        .persisted
        .update(|h| {
            h.add_owner(&alice);
            h.shared_url = Some(url.clone());
            crate::db::Ad4mDb::with_global_instance(|db| db.add_perspective(h)).unwrap();
        })
        .await;
    perspective.mount(&lang).await.unwrap();
    let result = call_as(
        RequestContext::user_for_test(
            &bob,
            vec![crate::agent::capabilities::NEIGHBOURHOOD_READ_CAPABILITY.clone()],
        ),
        "neighbourhood.join",
        json!({"url": url}),
    )
    .await;
    let error = result.unwrap_err();
    assert!(
        error.1.contains("mount requires a single owner"),
        "{error:?}"
    );
    assert_eq!(perspective.persisted.load().get_owners(), vec![alice]);
    assert_eq!(perspective.mounts().await.unwrap(), vec![lang.clone()]);
    crate::perspectives::unregister_mount(&lang, &p.0);
}

#[tokio::test]
async fn m2d_mount_cleanup_retry_requires_the_owner_even_for_the_operator() {
    use crate::perspectives::perspective_instance::mount_gates::gates;
    let lang = load_mount_test_language().await;
    crate::languages::mount_tests::interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title":"private"}),
    )
    .await
    .unwrap();
    let alice = crate::test_utils::create_test_user("m2d-cleanup@mount.test");
    let p = registered_perspective(&[]).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    perspective.persisted.update(|h| h.add_owner(&alice)).await;
    let params = json!({"uuid": p.0, "languageAddress": lang});
    let owner = || RequestContext::user_for_test(&alice, update_everywhere());
    call_as(owner(), "perspective.mount", params.clone())
        .await
        .unwrap();
    gates::fail_next_cleanup(&lang);
    let failed = call_as(owner(), "perspective.unmount", params.clone())
        .await
        .unwrap_err();
    assert!(
        failed.1.contains("injected mirror cleanup failure"),
        "{failed:?}"
    );
    assert!(perspective.mounts().await.unwrap().is_empty());
    assert!(perspective.active_mount_generation(&lang).await.is_none());
    let before = perspective.sparql_store.mount_marked_links(&lang).unwrap();
    assert!(!before.is_empty());
    let denied = call_as(
        RequestContext::operator_for_test(),
        "perspective.unmount",
        params.clone(),
    )
    .await;
    let after = perspective.sparql_store.mount_marked_links(&lang).unwrap();
    call_as(owner(), "perspective.unmount", params)
        .await
        .unwrap();
    assert_eq!(denied.unwrap_err().0, 403);
    assert_eq!(after, before, "non-owner removed residual mirror data");
    assert!(perspective
        .sparql_store
        .mount_marked_links(&lang)
        .unwrap()
        .is_empty());
}

/// Final review P2-4: `perspective.mount` with a template builds and
/// installs a language, as `language.applyTemplateLocal` does, so it needs
/// the language-create capability too. Without it nothing is mounted.
#[tokio::test]
async fn a_template_mount_needs_the_language_create_capability() {
    let source = load_mount_test_language().await;
    let p = registered_perspective(&[]).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    let params = json!({
        "uuid": p.0,
        "purpose": "things",
        "template": {"source": source, "data": {"uid": uuid::Uuid::new_v4().to_string()}},
    });

    let (status, error) = call_as(
        RequestContext::app_for_test(update_everywhere()),
        "perspective.mount",
        params.clone(),
    )
    .await
    .unwrap_err();
    assert_eq!(status, 403, "{error}");
    assert!(perspective.mounts().await.unwrap().is_empty());

    let mut caps = update_everywhere();
    caps.push(crate::agent::capabilities::LANGUAGE_CREATE_CAPABILITY.clone());
    call_as(
        RequestContext::app_for_test(caps),
        "perspective.mount",
        params,
    )
    .await
    .unwrap();
    let mounts = perspective.mounts().await.unwrap();
    for m in &mounts {
        crate::perspectives::unregister_mount(m, &p.0);
    }
    assert_eq!(mounts.len(), 1);
}
