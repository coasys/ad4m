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

// A join names the email its Coasys ID was vouched with: no email, one that is no address,
// and a provision handed in (the params of before) are refused before anything is asked.
#[tokio::test]
async fn unyt_join_refuses_params_without_an_email() {
    for params in [
        json!({}),
        json!({ "email": "" }),
        json!({ "email": "not-an-address" }),
        json!({ "email": "@example.com" }),
        json!({ "provision": {} }),
        json!({ "email": "person@example.com", "provision": {} }),
    ] {
        assert_eq!(
            error_code("runtime.unytJoin", params.clone(), true).await,
            400,
            "{params}"
        );
    }
}

// A refusal of identity services keeps its status, and its code and correlation id reach the
// client in `data`; a join without a Coasys ID is a 403 with no identity-services code.
#[test]
fn unyt_join_answers_identity_services_refusals_with_their_status_and_code() {
    use crate::api::runtime_ws::unyt_join_error;
    use crate::unyt_join::JoinRequestError;
    let refused = unyt_join_error(
        JoinRequestError::Refused {
            status: 403,
            code: "email-not-vouched".into(),
            message: "no".into(),
            correlation_id: Some("c-1".into()),
        }
        .into(),
    );
    assert_eq!(refused.code, 403);
    assert!(
        refused.message.contains("vouched with"),
        "{}",
        refused.message
    );
    assert_eq!(
        refused.data,
        Some(json!({ "code": "email-not-vouched", "correlationId": "c-1" }))
    );

    let failed = unyt_join_error(
        JoinRequestError::Refused {
            status: 502,
            code: "joining-failed".into(),
            message: String::new(),
            correlation_id: None,
        }
        .into(),
    );
    assert_eq!(failed.code, 502);
    assert_eq!(
        failed.data,
        Some(json!({ "code": "joining-failed", "correlationId": null }))
    );

    let bare = unyt_join_error(JoinRequestError::NoCoasysId(Some("not-vouched".into())).into());
    assert_eq!(bare.code, 403);
    assert!(
        bare.message.contains("must join a Coasys ID first"),
        "{}",
        bare.message
    );
    assert_eq!(bare.data, None);

    let replace = unyt_join_error(
        crate::unyt_join::ReplaceNeeded {
            installed: None,
            new: "uhC0k".into(),
        }
        .into(),
    );
    assert_eq!(replace.code, 409);
    assert_eq!(replace.data, Some(json!({ "code": "replace-needed" })));
}

// The SDK closes a socket that answers 401 (a refused executor session), so identity services'
// refusal of the membrane answers 403 and keeps its code for the client.
#[test]
fn a_membrane_refusal_of_identity_services_is_no_session_401() {
    use crate::api::runtime_ws::unyt_join_error;
    use crate::unyt_join::JoinRequestError;
    for code in ["membrane-required", "membrane-invalid"] {
        let refused = unyt_join_error(
            JoinRequestError::Refused {
                status: 401,
                code: code.into(),
                message: "no".into(),
                correlation_id: Some("c-2".into()),
            }
            .into(),
        );
        assert_eq!(refused.code, 403, "{code}");
        assert_eq!(
            refused.data,
            Some(json!({ "code": code, "correlationId": "c-2" }))
        );
    }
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
            ("runtime.unytJoin", json!({ "email": "person@example.com" })),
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
