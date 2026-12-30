//! Host-rate and membrane-proof runtime handlers. No case here reaches the
//! global DB, which other tests share.

use serde_json::json;
use std::sync::Arc;

use crate::api::runtime_ws::register_ws_handlers;
use crate::api::ws_handler::HandlerMap;
use crate::types::RequestContext;

/// The error code of `method` for the operator, or for an app token without capabilities.
async fn error_code(method: &str, params: serde_json::Value, operator: bool) -> u16 {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let ctx = Arc::new(if operator {
        RequestContext::operator_for_test()
    } else {
        RequestContext::app_for_test(vec![])
    });
    map.dispatch(method, params, ctx).await.unwrap_err().code
}

#[tokio::test]
async fn host_rate_and_membrane_proof_handlers_check_access() {
    assert_eq!(error_code("runtime.hostRates", json!({}), false).await, 403);
    assert_eq!(
        error_code("runtime.setHostRates", json!({ "rates": [] }), false).await,
        403
    );
    let proof = json!({ "proof": "cHJvb2Y=" });
    assert_eq!(
        error_code("runtime.setUnytMembraneProof", proof, false).await,
        403
    );
    assert_eq!(
        error_code("runtime.unytVersionInfo", json!({}), false).await,
        403
    );
}

#[tokio::test]
async fn host_rate_and_membrane_proof_setters_refuse_invalid_params() {
    for (method, params) in [
        ("runtime.setHostRates", json!({})),
        ("runtime.setHostRates", json!({ "rates": "[]" })),
        (
            "runtime.setHostRates",
            json!({ "rates": [{ "description": "a" }] }),
        ),
        (
            "runtime.setHostRates",
            json!({ "rates": [{ "description": "a", "priceInHOT": -1 }] }),
        ),
        (
            "runtime.setHostRates",
            json!({ "rates": [{ "description": "", "priceInHOT": 1 }] }),
        ),
        ("runtime.setUnytMembraneProof", json!({})),
        ("runtime.setUnytMembraneProof", json!({ "proof": "" })),
        (
            "runtime.setUnytMembraneProof",
            json!({ "proof": "not base64!" }),
        ),
        (
            "runtime.setHostRates",
            json!({ "rates": [
                { "description": "a", "priceInHOT": 1 },
                { "description": "a", "priceInHOT": 2 },
            ] }),
        ),
    ] {
        assert_eq!(
            error_code(method, params.clone(), true).await,
            400,
            "{method} {params}"
        );
    }
}

// Only the admin credential: an app that holds every capability is refused too, and a user
// with the default capabilities. No call here gets past the check, so none touches the host
// or the DB. The guard refuses, with its message.
#[tokio::test]
async fn operator_only_methods_refuse_an_app_holding_every_capability_and_users() {
    use crate::agent::capabilities::{get_user_default_capabilities, ALL_CAPABILITY};
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let app = RequestContext::app_for_test(vec![ALL_CAPABILITY.clone()]);
    let user =
        RequestContext::user_for_test("did:key:operator-only", get_user_default_capabilities());
    for (method, params) in [
        ("runtime.openLink", json!({ "url": "https://example.org" })),
        ("runtime.restartHolochain", json!({})),
        ("runtime.setHostRates", json!({ "rates": [] })),
        (
            "runtime.setUnytMembraneProof",
            json!({ "proof": "cHJvb2Y=" }),
        ),
        (
            "runtime.grantNotification",
            json!({ "id": "n1", "granted": true }),
        ),
        (
            "runtime.importData",
            json!({ "type": "db", "filePath": "/nonexistent/dump.json" }),
        ),
        (
            "runtime.importData",
            json!({ "type": "perspective", "filePath": "/nonexistent/export.json", "perspectiveUuid": "p1" }),
        ),
        ("runtime.unytReset", json!({})),
        ("runtime.unytAgentKey", json!({})),
        (
            "runtime.unytSendHot",
            json!({ "recipient": "r", "amount": "1" }),
        ),
        ("runtime.unytIncomingProposals", json!({})),
        ("runtime.unytCommit", json!({ "proposal": "p" })),
    ] {
        for ctx in [&app, &user] {
            let err = map
                .dispatch(method, params.clone(), Arc::new(ctx.clone()))
                .await
                .unwrap_err();
            assert_eq!(
                (err.code, err.message.as_str()),
                (403, crate::api::guards::OPERATOR_ONLY),
                "{method}"
            );
        }
    }
}

// The Unyt wallet methods need the conductor: without one the operator gets 409 at once,
// not a 501 and not a hang.
#[tokio::test]
async fn unyt_wallet_methods_answer_409_without_a_conductor() {
    let running = crate::holochain_service::interface::take_holochain_service().await;
    for (method, params) in [
        ("runtime.unytReset", json!({})),
        ("runtime.unytAgentKey", json!({})),
        ("runtime.unytWalletBalance", json!({})),
        ("runtime.unytWalletHistory", json!({})),
        ("runtime.unytHotAgentPubkey", json!({})),
        ("runtime.unytIncomingProposals", json!({})),
    ] {
        assert_eq!(error_code(method, params, true).await, 409, "{method}");
    }
    if let Some(service) = running {
        crate::holochain_service::interface::set_holochain_service(service).await;
    }
}

// A provision without the alliance role or its proof is refused before anything is stored.
#[tokio::test]
async fn unyt_join_refuses_a_malformed_provision() {
    for provision in [
        json!({}),
        json!({ "membrane_proofs": { "uhC0k": "cHJvb2Y=" } }),
        json!({ "roles": { "alliance": { "dna_modifiers": {
            "network_seed": "prod-1-0-0",
            "properties": { "progenitor_pubkey": "uhCAkA", "joining_server_signer": "uhCAkB" }
        } } } }),
    ] {
        assert_eq!(
            error_code("runtime.unytJoin", json!({ "provision": provision }), true).await,
            400
        );
    }
    assert_eq!(error_code("runtime.unytJoin", json!({}), true).await, 400);
}

// A recipient that is no agent key is refused before a proposal is made.
#[tokio::test]
async fn unyt_send_hot_refuses_a_bad_recipient() {
    assert_eq!(
        error_code(
            "runtime.unytSendHot",
            json!({ "recipient": "r", "amount": "1" }),
            true
        )
        .await,
        400
    );
}

// A1: the calls that move funds or remove the wallet cell are for the operator on this machine,
// and only with the admin credential. A tokenless loopback operator (an executor started without
// an admin credential: any local process or web page), the admin credential on a network
// listener, and an operator from a key login all get 403 before the handler runs.
#[tokio::test]
async fn unyt_funds_and_wallet_cell_calls_need_the_admin_credential_on_this_machine() {
    use crate::agent::capabilities::ListenerReach;
    use crate::agent::session::{Principal, Session};
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let recipient = holochain::prelude::AgentPubKey::from_raw_32(vec![7u8; 32]).to_string();
    let tokenless = Session::open("", &None, ListenerReach::Loopback).unwrap();
    assert!(
        tokenless.is_operator(),
        "the tokenless loopback caller is the operator"
    );
    let callers = [
        ("tokenless loopback", tokenless),
        (
            "credential on network",
            Session::for_test(Principal::Operator).on_network(),
        ),
        (
            "key login",
            Session::for_test(Principal::Operator).with_key_login(),
        ),
    ];
    for (who, session) in callers {
        for (method, params) in [
            (
                "runtime.unytSendHot",
                json!({ "recipient": recipient, "amount": "1" }),
            ),
            ("runtime.unytReset", json!({})),
            ("runtime.unytReinstallDna", json!({})),
            ("runtime.unytInitializeNetwork", json!({})),
            ("runtime.unytJoin", json!({ "provision": {} })),
            (
                "runtime.unytCommit",
                json!({ "proposal": "uhCkkAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" }),
            ),
            // A second install path: same guard as the join (review P2-5).
            (
                "runtime.setUnytMembraneProof",
                json!({ "proof": "cHJvb2Y=" }),
            ),
        ] {
            let err = map
                .dispatch(
                    method,
                    params,
                    Arc::new(RequestContext::for_session(session.clone())),
                )
                .await
                .unwrap_err();
            assert_eq!(err.code, 403, "{who}: {method}: {}", err.message);
        }
    }
}

// A proposal that is no action hash is refused before any zome call; so is an empty one or
// a body without one.
#[tokio::test]
async fn unyt_commit_refuses_a_proposal_that_is_no_action_hash() {
    for params in [
        json!({}),
        json!({ "proposal": "" }),
        json!({ "proposal": "not-a-hash" }),
    ] {
        assert_eq!(
            error_code("runtime.unytCommit", params.clone(), true).await,
            400,
            "{params}"
        );
    }
}

// The reset answers the new Unyt agent key as `string`, no params.
#[test]
fn unyt_reset_is_a_string_method() {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let specs = map.specs();
    let reset = specs
        .iter()
        .find(|spec| spec.name == "runtime.unytReset")
        .expect("runtime.unytReset is registered");
    assert_eq!(reset.params.name, "Record<string, never>");
    assert_eq!(reset.result.name, "string");
}

// A1: an amount that is not a positive decimal is refused before any zome call.
#[tokio::test]
async fn unyt_send_hot_refuses_an_amount_that_is_not_a_positive_decimal() {
    let recipient = holochain::prelude::AgentPubKey::from_raw_32(vec![7u8; 32]).to_string();
    for amount in [
        "0", "0.000", "-1", "--5", "abc", "1e400", "1.", ".5", " 1", "1,5", "NaN", "",
    ] {
        assert_eq!(
            error_code(
                "runtime.unytSendHot",
                json!({ "recipient": recipient, "amount": amount }),
                true
            )
            .await,
            400,
            "amount {amount:?}"
        );
    }
}

// Free hosting is a billing decision for the whole executor: an app approved for "quit" may not
// switch it (#1328). The refusal comes before the handler, so the shared DB stays untouched.
#[tokio::test]
async fn set_free_hosting_enabled_refuses_an_app_without_every_capability() {
    use crate::agent::capabilities::RUNTIME_QUIT_CAPABILITY;
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let quit_app = Arc::new(RequestContext::app_for_test(vec![
        RUNTIME_QUIT_CAPABILITY.clone()
    ]));
    let err = map
        .dispatch(
            "runtime.setFreeHostingEnabled",
            json!({ "enabled": true }),
            quit_app,
        )
        .await
        .unwrap_err();
    assert_eq!(err.code, 403, "{}", err.message);
}

// `runtime.importData {type:"perspective"}` bulk-loads a snapshot file into a named
// perspective: without `perspectiveUuid` it is a 400 before any lookup. An unknown uuid is
// `get_perspective_or_404`'s usual 404 (it reads the global config on a miss, which this
// file's cases leave alone), and a caller the operator guard turns away never reaches
// either (`operator_only_methods_refuse_an_app_holding_every_capability_and_users`).
#[tokio::test]
async fn perspective_import_needs_a_perspective_uuid() {
    assert_eq!(
        error_code(
            "runtime.importData",
            json!({ "type": "perspective", "filePath": "/nonexistent/export.json" }),
            true,
        )
        .await,
        400
    );
}

// A file that is not a perspective export is the caller's mistake: 400, not 500.
#[tokio::test]
async fn perspective_import_of_a_malformed_file_is_a_400() {
    use crate::perspectives::perspective_instance::PerspectiveInstance;
    use crate::perspectives::register_perspective;
    use crate::types::{PerspectiveHandle, PerspectiveState};

    let uuid = uuid::Uuid::new_v4().to_string();
    let perspective = PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: uuid.clone(),
            name: Some("import refusal".to_string()),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: None,
        },
        None,
    );
    register_perspective(uuid.clone(), perspective);
    let _registered = super::support::Registered(uuid.clone());
    let file = tempfile::NamedTempFile::new().unwrap();
    std::fs::write(file.path(), "{\"nope\": 1}").unwrap();

    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let err = map
        .dispatch(
            "runtime.importData",
            json!({
                "type": "perspective",
                "filePath": file.path().to_str().unwrap(),
                "perspectiveUuid": uuid,
            }),
            Arc::new(RequestContext::operator_for_test()),
        )
        .await
        .unwrap_err();
    assert_eq!(err.code, 400, "{}", err.message);
}

// The operator's import lands in the perspective's store: links a query then finds,
// with the counts the load reports.
#[tokio::test]
async fn operator_imports_a_perspective_snapshot_into_the_store() {
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::perspective_instance::PerspectiveInstance;
    use crate::perspectives::register_perspective;
    use crate::types::domain::Perspective as DomainPerspective;
    use crate::types::{
        DecoratedLinkExpression, Link, LinkStatus, PerspectiveHandle, PerspectiveState,
    };

    let uuid = uuid::Uuid::new_v4().to_string();
    let perspective = PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: uuid.clone(),
            name: Some("import test".to_string()),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: None,
        },
        None,
    );
    register_perspective(uuid.clone(), perspective.clone());
    let _registered = super::support::Registered(uuid.clone());

    // The snapshot file, as `runtime.exportData {type:"perspective"}` writes it.
    let signer = TestSigner::generate();
    let links: Vec<DecoratedLinkExpression> = (0..3)
        .map(|i| {
            let signed = signer.sign(
                Link {
                    source: format!("ad4m://s/{i}"),
                    predicate: Some("ad4m://p".to_string()),
                    target: format!("ad4m://t/{i}"),
                }
                .normalize(),
            );
            DecoratedLinkExpression {
                author: signed.author,
                timestamp: signed.timestamp,
                data: signed.data,
                proof: crate::types::DecoratedExpressionProof {
                    key: signed.proof.key,
                    signature: signed.proof.signature,
                    valid: None,
                    invalid: None,
                    anchor: signed.proof.anchor,
                },
                status: Some(LinkStatus::Shared),
                verdict: None,
                person: None,
                by_bot: None,
            }
        })
        .collect();
    let file = tempfile::NamedTempFile::new().unwrap();
    let snapshot = DomainPerspective { links };
    std::fs::write(
        file.path(),
        serde_json::to_string_pretty(&snapshot).unwrap(),
    )
    .unwrap();

    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let result = map
        .dispatch(
            "runtime.importData",
            json!({
                "type": "perspective",
                "filePath": file.path().to_str().unwrap(),
                "perspectiveUuid": uuid,
            }),
            Arc::new(RequestContext::operator_for_test()),
        )
        .await
        .unwrap();
    assert_eq!(result, json!({ "imported": 3, "covered": 0, "skipped": 0 }));

    let stored = perspective
        .with_unadmitted()
        .get_links(&crate::types::LinkQuery::default())
        .await
        .unwrap();
    assert_eq!(stored.len(), 3);
    assert!(
        perspective
            .get_links(&crate::types::LinkQuery::default())
            .await
            .unwrap()
            .is_empty(),
        "a cantCheck link is not admitted"
    );
    // The import is offline: the signer's key log is not in the store's key map, so its
    // unanchored links wait (`cantCheck`) for the periodic re-check, never `valid` unseen.
    assert!(stored.iter().all(|l| l.proof.valid == Some(false)
        && l.verdict == Some(crate::identity::verdict::LinkVerdict::CantCheck)));

    // An export is the backup of the perspective: it carries the links that wait, too.
    let exported = tempfile::NamedTempFile::new().unwrap();
    map.dispatch(
        "runtime.exportData",
        json!({
            "type": "perspective",
            "filePath": exported.path().to_str().unwrap(),
            "perspectiveUuid": uuid,
        }),
        Arc::new(RequestContext::operator_for_test()),
    )
    .await
    .unwrap();
    let exported: DomainPerspective =
        serde_json::from_str(&std::fs::read_to_string(exported.path()).unwrap()).unwrap();
    assert_eq!(exported.links.len(), 3);
}

// The backup holds what the caller sees, their `Local` links with it, and an import
// gives them back as `Local` links.
#[tokio::test]
async fn a_perspective_export_carries_the_callers_local_links() {
    use super::support::{admin_ctx, registered_perspective};
    use crate::api::ws_handler::build_handler_map;

    let handlers = build_handler_map();
    let call = |method: &'static str, params: serde_json::Value| {
        let handlers = &handlers;
        async move {
            handlers
                .dispatch(method, params, admin_ctx())
                .await
                .unwrap_or_else(|e| panic!("{method}: {} {}", e.code, e.message))
        }
    };
    let statuses = |links: &serde_json::Value| {
        let mut statuses: Vec<String> = links
            .as_array()
            .expect("links")
            .iter()
            .map(|l| l["status"].as_str().expect("status").to_string())
            .collect();
        statuses.sort();
        statuses
    };

    // Both before the first write: the fixture makes a new main agent each time.
    let from = registered_perspective(&[]).await;
    let into = registered_perspective(&[]).await;
    for (target, status) in [("ad4m://t/shared", "shared"), ("ad4m://t/local", "local")] {
        call(
            "perspective.addLink",
            json!({
                "uuid": from.0,
                "link": { "source": "ad4m://s", "predicate": "ad4m://p", "target": target },
                "status": status,
            }),
        )
        .await;
    }

    let file = tempfile::NamedTempFile::new().unwrap();
    let path = file.path().to_str().unwrap();
    call(
        "runtime.exportData",
        json!({ "type": "perspective", "filePath": path, "perspectiveUuid": from.0 }),
    )
    .await;
    let exported: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(file.path()).unwrap()).unwrap();
    assert_eq!(statuses(&exported["links"]), ["LOCAL", "SHARED"]);

    // The file does not name who stored its `local` link: the import must, and only an agent
    // of this executor can own it.
    let refused = |params: serde_json::Value| {
        let handlers = &handlers;
        async move {
            handlers
                .dispatch("runtime.importData", params, admin_ctx())
                .await
                .expect_err("refused")
        }
    };
    let import = json!({ "type": "perspective", "filePath": path, "perspectiveUuid": into.0 });
    let no_owner = refused(import.clone()).await;
    assert!(
        no_owner.message.contains("names no owner"),
        "{}",
        no_owner.message
    );
    let mut stranger = import.clone();
    stranger["owner"] = json!(crate::agent::signatures::TestSigner::generate().did);
    let stranger = refused(stranger).await;
    assert!(
        stranger.message.contains("not an agent of this executor"),
        "{}",
        stranger.message
    );

    let owner = crate::agent::did_for_context(&admin_ctx().acts_as()).unwrap();
    let mut import = import;
    import["owner"] = json!(owner);
    let stats = call("runtime.importData", import).await;
    assert_eq!(stats, json!({ "imported": 2, "covered": 0, "skipped": 0 }));
    // The import is offline, so the links may wait for their check: read with those.
    let links = crate::perspectives::get_perspective(&into.0)
        .expect("registered perspective")
        .for_caller(&admin_ctx().acts_as())
        .with_unadmitted()
        .get_links(&crate::types::LinkQuery::default())
        .await
        .unwrap();
    assert_eq!(
        statuses(&serde_json::to_value(links).unwrap()),
        ["LOCAL", "SHARED"]
    );
}

// Nothing delivers a friend message and the outbox has no owner, so storing one would let
// every user read it through `runtime.outbox`.
#[tokio::test]
async fn send_friend_message_is_not_implemented_and_stores_nothing() {
    use crate::agent::capabilities::RUNTIME_MESSAGES_CREATE_CAPABILITY;
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let ctx = Arc::new(RequestContext::app_for_test(vec![
        RUNTIME_MESSAGES_CREATE_CAPABILITY.clone(),
    ]));
    let message = json!({ "did": "did:key:friend", "message": { "links": [] } });
    let err = map
        .dispatch("runtime.sendFriendMessage", message, ctx)
        .await
        .unwrap_err();
    assert_eq!(err.code, 501, "{}", err.message);
}

/// `runtime.setLogFilter` turns `ws_rpc=debug` on for its ttl, and `runtime.logFilter`
/// reports it and when it reverts; after the ttl the startup filter is back by itself. Only
/// the operator may do either: an app, a user, even with every capability, gets 403.
#[tokio::test]
async fn the_operator_sets_a_log_filter_for_a_while_and_nobody_else_may() {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let debug_ws_rpc = || {
        crate::log_filter::state().enabled(
            &log::Metadata::builder()
                .target("rust_executor::api::ws_rpc")
                .level(log::Level::Debug)
                .build(),
        )
    };
    let set = json!({ "filter": "ws_rpc=debug", "ttlSeconds": 1 });

    for ctx in [
        RequestContext::app_for_test(vec![]),
        RequestContext::app_for_test(vec![crate::agent::capabilities::ALL_CAPABILITY.clone()]),
        RequestContext::user_for_test("did:key:log-filter-user", vec![]),
    ] {
        let ctx = Arc::new(ctx);
        for (method, params) in [
            ("runtime.setLogFilter", set.clone()),
            ("runtime.logFilter", json!({})),
        ] {
            let refused = map.dispatch(method, params, ctx.clone()).await.unwrap_err();
            assert_eq!(refused.code, 403, "{method}: {}", refused.message);
        }
    }
    assert!(!debug_ws_rpc(), "a refused call changed the filter");

    let operator = Arc::new(RequestContext::operator_for_test());
    let reply = map
        .dispatch("runtime.setLogFilter", set, operator.clone())
        .await
        .unwrap();
    // The in-force filter, with the rule that keeps MCP session ids out of the log.
    assert_eq!(reply["overrideFilter"], "ws_rpc=debug,rmcp=warn");
    assert!(reply["revertsAt"].is_string(), "{reply}");
    assert!(debug_ws_rpc());
    let status = map
        .dispatch("runtime.logFilter", json!({}), operator.clone())
        .await
        .unwrap();
    assert_eq!(status["overrideFilter"], "ws_rpc=debug,rmcp=warn");

    tokio::time::sleep(std::time::Duration::from_millis(1100)).await;
    assert!(!debug_ws_rpc(), "the filter did not revert after its ttl");
    let status = map
        .dispatch("runtime.logFilter", json!({}), operator.clone())
        .await
        .unwrap();
    assert_eq!(status["overrideFilter"], serde_json::Value::Null);
    assert_eq!(status["revertsAt"], serde_json::Value::Null);

    for bad in [
        json!({ "filter": "ws_rpc=loud" }),
        json!({ "filter": "ws_rpc=debug", "ttlSeconds": 0 }),
        json!({ "filter": "ws_rpc=debug", "ttlSeconds": 14401 }),
    ] {
        let refused = map
            .dispatch("runtime.setLogFilter", bad.clone(), operator.clone())
            .await
            .unwrap_err();
        assert_eq!(refused.code, 400, "{bad}");
    }
}

// The index-PoW calls sit in the same A1 class as unytJoin: start/cancel spend the
// machine's CPU for the wallet's key behind the admin credential, and status is
// operator-only. A grant holding every capability is refused on all three before the
// handler runs.
#[tokio::test]
async fn unyt_pow_calls_are_operator_only() {
    use crate::agent::capabilities::ALL_CAPABILITY;
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let app = RequestContext::app_for_test(vec![ALL_CAPABILITY.clone()]);
    let challenge = json!({
        "algorithm": "argon2id-v1", "challenge": "c1", "subject": "s1",
        "agent_key": "uhCAkT", "difficulty": 4, "solutions": 1,
        "memory_kib": 8, "passes": 1, "expires_at": "2999-01-01T00:00:00Z"
    });
    for (method, params) in [
        ("runtime.unytPowStart", json!({ "challenge": challenge })),
        ("runtime.unytPowStatus", json!({})),
        ("runtime.unytPowCancel", json!({})),
    ] {
        let err = map
            .dispatch(method, params, Arc::new(app.clone()))
            .await
            .unwrap_err();
        assert_eq!(
            (err.code, err.message.as_str()),
            (403, crate::api::guards::OPERATOR_ONLY),
            "{method}"
        );
    }
}

// A1 again: the tokenless loopback operator, the admin credential on a network
// listener and a key-login operator are all refused on start/cancel before the
// handler runs, exactly like unytJoin.
#[tokio::test]
async fn unyt_pow_start_and_cancel_need_the_admin_credential_on_this_machine() {
    use crate::agent::capabilities::ListenerReach;
    use crate::agent::session::{Principal, Session};
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let tokenless = Session::open("", &None, ListenerReach::Loopback).unwrap();
    assert!(tokenless.is_operator());
    let challenge = json!({
        "algorithm": "argon2id-v1", "challenge": "c1", "subject": "s1",
        "agent_key": "uhCAkT", "difficulty": 4, "solutions": 1,
        "memory_kib": 8, "passes": 1, "expires_at": "2999-01-01T00:00:00Z"
    });
    for (who, session) in [
        ("tokenless loopback", tokenless),
        (
            "credential on network",
            Session::for_test(Principal::Operator).on_network(),
        ),
        (
            "key login",
            Session::for_test(Principal::Operator).with_key_login(),
        ),
    ] {
        for (method, params) in [
            ("runtime.unytPowStart", json!({ "challenge": challenge })),
            ("runtime.unytPowCancel", json!({})),
        ] {
            let err = map
                .dispatch(
                    method,
                    params,
                    Arc::new(RequestContext::for_session(session.clone())),
                )
                .await
                .unwrap_err();
            assert_eq!(err.code, 403, "{who}: {method}: {}", err.message);
        }
    }
}

// A malformed, expired or over-limit challenge is refused with 400 before the
// wallet/agent-key lookup — these cases never reach Holochain or the shared DB.
#[tokio::test]
async fn unyt_pow_start_refuses_bad_challenges_first() {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let ctx = Arc::new(RequestContext::operator_for_test());
    let base = json!({
        "algorithm": "argon2id-v1", "challenge": "c1", "subject": "s1",
        "agent_key": "uhCAkT", "difficulty": 4, "solutions": 1,
        "memory_kib": 8, "passes": 1, "expires_at": "2999-01-01T00:00:00Z"
    });
    for (name, mut c) in [
        ("algorithm", {
            let mut c = base.clone();
            c["algorithm"] = json!("argon2i");
            c
        }),
        ("expired", {
            let mut c = base.clone();
            c["expires_at"] = json!("2020-01-01T00:00:00Z");
            c
        }),
        ("over-limit memory", {
            let mut c = base.clone();
            c["memory_kib"] = json!(crate::unyt_pow::MAX_POW_MEMORY_KIB + 1);
            c
        }),
        ("over-limit difficulty", {
            let mut c = base.clone();
            c["difficulty"] = json!(crate::unyt_pow::MAX_POW_DIFFICULTY + 1);
            c
        }),
        ("over-limit solutions", {
            let mut c = base.clone();
            c["solutions"] = json!(crate::unyt_pow::MAX_POW_SOLUTIONS + 1);
            c
        }),
        ("over-limit passes", {
            let mut c = base.clone();
            c["passes"] = json!(crate::unyt_pow::MAX_POW_PASSES + 1);
            c
        }),
    ] {
        let _ = &mut c;
        let err = map
            .dispatch(
                "runtime.unytPowStart",
                json!({ "challenge": c }),
                ctx.clone(),
            )
            .await
            .unwrap_err();
        assert_eq!(err.code, 400, "{name}: {}", err.message);
    }
    // The expired refusal alone carries its code in `error.data`, so a client
    // maps exactly it to a fresh challenge — the other 400s carry no data.
    let mut expired = base.clone();
    expired["expires_at"] = json!("2020-01-01T00:00:00Z");
    let err = map
        .dispatch(
            "runtime.unytPowStart",
            json!({ "challenge": expired }),
            ctx.clone(),
        )
        .await
        .unwrap_err();
    assert_eq!(err.code, 400, "{}", err.message);
    assert_eq!(err.data, Some(json!({ "code": "pow_expired" })));
    // Params that do not even deserialize are refused the same way.
    for params in [json!({}), json!({ "challenge": {} })] {
        let err = map
            .dispatch("runtime.unytPowStart", params.clone(), ctx.clone())
            .await
            .unwrap_err();
        assert_eq!(err.code, 400, "{params}");
    }
    // No run was registered: the status of the challenge's key stays null.
    let reply = map
        .dispatch(
            "runtime.unytPowStatus",
            json!({ "agentKey": "uhCAkT" }),
            ctx.clone(),
        )
        .await
        .unwrap();
    assert_eq!(reply, serde_json::Value::Null);
}

// Status with an explicit agentKey answers null without touching the DB; a
// cancel of a never-started key is 404; params that do not deserialize are 400.
#[tokio::test]
async fn unyt_pow_status_and_cancel_edge_cases() {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let ctx = Arc::new(RequestContext::operator_for_test());
    let reply = map
        .dispatch(
            "runtime.unytPowStatus",
            json!({ "agentKey": "uhCAkNoRun" }),
            ctx.clone(),
        )
        .await
        .unwrap();
    assert_eq!(reply, serde_json::Value::Null);
    for params in [json!({ "agentKey": 42 }), json!({ "agentKey": ["x"] })] {
        let err = map
            .dispatch("runtime.unytPowStatus", params.clone(), ctx.clone())
            .await
            .unwrap_err();
        assert_eq!(err.code, 400, "{params}");
    }
    let err = map
        .dispatch(
            "runtime.unytPowCancel",
            json!({ "agentKey": "uhCAkNoRun" }),
            ctx.clone(),
        )
        .await
        .unwrap_err();
    assert_eq!(err.code, 404, "{}", err.message);
}

// The pow methods register the same flag shape as unytJoin: start is long +
// local_only, cancel is local_only, status is a plain read, all Operator.
#[test]
fn unyt_pow_methods_have_the_join_flags() {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    let local: Vec<&str> = map.local_only_methods();
    for m in ["runtime.unytPowStart", "runtime.unytPowCancel"] {
        assert!(local.contains(&m), "{m} must be local_only");
    }
    assert!(!local.contains(&"runtime.unytPowStatus"));
    for spec in map.specs() {
        match spec.name.as_str() {
            "runtime.unytPowStart" => {
                assert!(spec.long && !spec.read);
            }
            "runtime.unytPowStatus" => {
                assert!(spec.read && !spec.long);
            }
            "runtime.unytPowCancel" => {
                assert!(!spec.read && !spec.long);
            }
            _ => {}
        }
    }
}
