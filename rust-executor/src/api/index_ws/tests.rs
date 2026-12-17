use super::*;
use crate::agent::capabilities::AGENT_UPDATE_CAPABILITY;
use crate::db::Ad4mDb;
use crate::hosting::index_client::tests::{signer, start, SCID};
use serde_json::json;

fn init_db() {
    if Ad4mDb::global_instance().lock().unwrap().is_none() {
        Ad4mDb::init_global_instance(":memory:").unwrap();
    }
}

fn map() -> HandlerMap {
    let mut map = HandlerMap::new();
    register_ws_handlers(&mut map);
    map
}

async fn call(method: &str, params: Value, ctx: RequestContext) -> Result<Value, WsRpcError> {
    map().dispatch(method, params, Arc::new(ctx)).await
}

#[tokio::test]
async fn only_the_operator_calls_index_methods() {
    init_db();
    for (method, params) in [
        ("index.configure", json!({ "url": "", "enabled": false })),
        ("index.status", json!({})),
        (
            "index.publish",
            json!({ "name": "n", "description": "", "location": "l", "url": "https://h.example" }),
        ),
        ("index.withdraw", json!({})),
    ] {
        let err = call(
            method,
            params,
            RequestContext::app_for_test(vec![AGENT_UPDATE_CAPABILITY.clone()]),
        )
        .await
        .unwrap_err();
        assert_eq!(err.code, 403, "{method}: {}", err.message);
    }
}

#[tokio::test]
async fn an_index_that_is_off_makes_no_call() {
    init_db();
    let off = call(
        "index.configure",
        json!({ "url": "", "enabled": false }),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(off, json!({ "url": "", "enabled": false }));

    let status = call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(status["config"]["enabled"], false);
    assert!(status["allowed"].is_null() && status["listing"].is_null());

    for (method, params) in [
        (
            "index.publish",
            json!({ "name": "n", "description": "", "location": "l", "url": "https://h.example" }),
        ),
        ("index.withdraw", json!({})),
    ] {
        let err = call(method, params, RequestContext::operator_for_test())
            .await
            .unwrap_err();
        assert_eq!(err.code, 400, "{method}: {}", err.message);
        assert!(err.message.contains("off"), "{}", err.message);
    }
}

#[tokio::test]
async fn configure_refuses_a_url_the_client_would_not_use() {
    init_db();
    let err = call(
        "index.configure",
        json!({ "url": "http://index.example.org/v1/index", "enabled": true }),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap_err();
    assert!(err.message.contains("https"), "{}", err.message);
    // Nothing was stored.
    assert!(!load_config().unwrap().enabled);
}

fn own_listing(state: &str, reason: Option<&str>) -> OwnListing {
    OwnListing {
        listing_id: "l1".into(),
        name: "Host".into(),
        description: "d".into(),
        location: "AU".into(),
        url: "https://h.example".into(),
        executor_did: "did:key:z6Mk".into(),
        operator_did: "did:scid:coasys:1:Qm".into(),
        run_by_coasys: false,
        ai_models: vec![ListedModel {
            name: "m".into(),
            kind: "llm".into(),
        }],
        rates: vec![],
        signup: "anyone".into(),
        admits_guests: true,
        free_access: true,
        full: false,
        approval: json!({ "kind": "approved", "since": "2026-11-01" }),
        last_seen_at: "2026-11-20T00:00:00Z".into(),
        version: "0.1".into(),
        state: state.into(),
        reason: reason.map(str::to_string),
    }
}

#[tokio::test]
async fn the_index_answering_a_new_state_updates_the_record_once() {
    init_db();
    // A record from an earlier publish, in another state than the index now answers.
    store_local(&LocalListing {
        index_url: "https://h.example/v1/index".into(),
        listing_id: "l1".into(),
        draft: ListingText {
            name: "Host".into(),
            description: "d".into(),
            location: "AU".into(),
            url: "https://h.example".into(),
        },
        state: "unreachable".into(),
        reason: None,
        published_at: 5,
        rates_hash: "sent".into(),
    })
    .unwrap();
    assert!(observe(
        &own_listing("listed", None),
        false,
        "https://h.example/v1/index"
    )
    .unwrap());
    let first = load_local().unwrap().unwrap();
    assert_eq!((first.state.as_str(), first.published_at), ("listed", 5));
    assert_eq!(first.draft.name, "Host");
    // The same answer again: nothing changed, nothing sent.
    assert!(!observe(
        &own_listing("listed", None),
        false,
        "https://h.example/v1/index"
    )
    .unwrap());
    // The index delisted it: the record follows, and keeps the text and the last send.
    assert!(observe(
        &own_listing("delisted", Some("charging")),
        false,
        "https://h.example/v1/index"
    )
    .unwrap());
    let after = load_local().unwrap().unwrap();
    assert_eq!(after.state, "delisted");
    assert_eq!(after.reason.as_deref(), Some("charging"));
    assert_eq!(after.draft, first.draft);
    assert_eq!(after.rates_hash, first.rates_hash);
    assert_eq!(after.published_at, first.published_at);
    // A publish or a withdraw is a change whatever the record says.
    assert!(observe(
        &own_listing("delisted", Some("charging")),
        true,
        "https://h.example/v1/index"
    )
    .unwrap());
}

#[tokio::test]
async fn status_answers_from_the_record_while_the_index_cannot_be_asked() {
    init_db();
    // An index nothing listens on, with the record of an earlier publish to it.
    call(
        "index.configure",
        json!({ "url": "http://127.0.0.1:1/v1/index", "enabled": true }),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    store_local(&LocalListing {
        index_url: "http://127.0.0.1:1/v1/index".into(),
        listing_id: "l1".into(),
        draft: ListingText {
            name: "Host".into(),
            description: String::new(),
            location: "AU".into(),
            url: "https://h.example".into(),
        },
        state: "listed".into(),
        reason: None,
        published_at: 1,
        rates_hash: "h".into(),
    })
    .unwrap();
    let status = call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(status["local"]["state"], "listed");
    assert_eq!(status["local"]["draft"]["name"], "Host");
    assert!(
        status["indexError"].as_str().is_some_and(|e| !e.is_empty()),
        "{status}"
    );
    assert!(status["listing"].is_null() && status["allowed"].is_null());
    call(
        "index.configure",
        json!({ "url": "", "enabled": false }),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
}

#[tokio::test]
async fn the_republisher_makes_no_call_while_the_index_is_off() {
    init_db();
    call(
        "index.configure",
        json!({ "url": "", "enabled": false }),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    let mut state = RepublishState {
        pending: Some(PendingChange {
            hash: "x".into(),
            since: 1,
        }),
        ..Default::default()
    };
    republish_tick(&mut state, 10_000_000).await;
    assert_eq!(state.pending, None);
    assert_eq!(state.hold_until, 0);
}

#[test]
fn the_config_files_index_is_the_runtime_config_at_start() {
    init_db();
    seed_config(&IndexConfig {
        url: " https://api.example.org/v1/index ".into(),
        enabled: true,
    })
    .unwrap();
    assert_eq!(
        load_config().unwrap(),
        IndexConfig {
            url: "https://api.example.org/v1/index".into(),
            enabled: true,
        }
    );
    // A URL the client would not use stops the start with a reason.
    let err = seed_config(&IndexConfig {
        url: "http://index.example.org".into(),
        enabled: true,
    })
    .unwrap_err();
    assert!(err.contains("https"), "{err}");
    seed_config(&IndexConfig::default()).unwrap();
    assert!(!load_config().unwrap().enabled);
}

fn stored_listing(state: &str) -> LocalListing {
    LocalListing {
        index_url: "http://127.0.0.1:1/v1/index".into(),
        listing_id: "l1".into(),
        draft: ListingText {
            name: "Host".into(),
            description: "d".into(),
            location: "AU".into(),
            url: "https://h.example".into(),
        },
        state: state.into(),
        reason: None,
        published_at: 5,
        rates_hash: "sent".into(),
    }
}

async fn configure(url: &str, enabled: bool) {
    call(
        "index.configure",
        json!({ "url": url, "enabled": enabled }),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
}

#[test]
fn a_hosting_index_value_the_next_start_would_refuse_is_refused_now() {
    check_config_value(json!({ "url": "https://api.example.org/v1/index", "enabled": true }))
        .unwrap();
    check_config_value(json!({ "url": "", "enabled": false })).unwrap();
    let err =
        check_config_value(json!({ "url": "http://index.example.org/v1/index", "enabled": true }))
            .unwrap_err();
    assert!(err.contains("https"), "{err}");
    assert!(check_config_value(json!({ "enabled": "yes" })).is_err());
}

#[tokio::test]
async fn another_index_does_not_inherit_the_listing_record() {
    init_db();
    let (a, _fa) = start().await;
    let (b, _fb) = start().await;
    configure(a.url(), true).await;
    store_local(&LocalListing {
        index_url: a.url().into(),
        ..stored_listing("listed")
    })
    .unwrap();
    // Another index: the record stays, bound to the index it was published to, and nothing
    // renews it there: the republisher makes no call (a send would fail here and set a hold).
    configure(b.url(), true).await;
    let kept = load_local().unwrap().unwrap();
    assert_eq!(
        (kept.index_url.as_str(), kept.state.as_str()),
        (a.url(), "listed")
    );
    let mut state = RepublishState::default();
    republish_tick(&mut state, 10_000_000).await;
    assert_eq!(state.hold_until, 0);
    assert_eq!(load_local().unwrap().unwrap(), kept);
    configure("", false).await;
}

#[tokio::test]
async fn a_withdrawal_that_completes_during_a_republish_is_not_undone() {
    init_db();
    configure("http://127.0.0.1:1/v1/index", true).await;
    store_local(&stored_listing("listed")).unwrap();
    // A withdrawal is in flight: it holds the lock; the republisher has already looked at the
    // `listed` record and waits for it.
    let withdrawing = LISTING_LOCK.lock().await;
    let republish = tokio::spawn(async { republish_listing().await });
    store_local(&stored_listing("withdrawn")).unwrap();
    drop(withdrawing);
    // Nothing is sent: a send would fail here (no index listens, no operator), and the record
    // would not stay withdrawn.
    republish.await.unwrap().unwrap();
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawn");
    configure("", false).await;
}

async fn session_at(client: &IndexClient) -> IndexSession {
    client.sign_in(&signer(), SCID, now()).await.unwrap()
}

#[tokio::test]
async fn a_session_of_one_index_is_never_used_at_another() {
    init_db();
    let (a, _fa) = start().await;
    let (b, fb) = start().await;
    // An operation against A finished storing its session after the config moved to B.
    *SESSION.lock().await = Some(session_at(&a).await);
    // B gets its own sign-in (which fails here: no operator), never A's token.
    if let Ok(s) = session(&b, false).await {
        assert!(s.is_for(&b));
    }
    assert_eq!(*fb.sessions_opened.lock().unwrap(), 0);
    *SESSION.lock().await = None;
}

#[tokio::test]
async fn a_withdrawal_goes_to_the_index_the_listing_was_published_to() {
    init_db();
    let (a, fa) = start().await;
    let (b, fb) = start().await;
    let listed = serde_json::to_value(own_listing("listed", None)).unwrap();
    *fa.listing.lock().unwrap() = Some(listed);
    configure(a.url(), true).await;
    store_local(&LocalListing {
        index_url: a.url().into(),
        ..stored_listing("listed")
    })
    .unwrap();
    // The operator moves to B, then withdraws the listing that still stands on A.
    configure(b.url(), true).await;
    *SESSION.lock().await = Some(session_at(&a).await);
    call(
        "index.withdraw",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(
        fa.listing.lock().unwrap().as_ref().unwrap()["state"],
        "withdrawn"
    );
    assert!(fb.listing.lock().unwrap().is_none());
    let kept = load_local().unwrap().unwrap();
    assert_eq!(
        (kept.index_url.as_str(), kept.state.as_str()),
        (a.url(), "withdrawn")
    );
    *SESSION.lock().await = None;
    configure("", false).await;
}

/// A listed record, an index that answers `delisted`, and a session for it.
async fn delisting_index() -> IndexClient {
    init_db();
    let (a, fa) = start().await;
    *fa.listing.lock().unwrap() =
        Some(serde_json::to_value(own_listing("delisted", Some("charging"))).unwrap());
    configure(a.url(), true).await;
    store_local(&LocalListing {
        index_url: a.url().into(),
        ..stored_listing("listed")
    })
    .unwrap();
    *SESSION.lock().await = Some(session_at(&a).await);
    a
}

const HELD: std::time::Duration = std::time::Duration::from_millis(300);

#[tokio::test]
async fn a_status_read_waits_for_a_withdrawal_in_flight() {
    let _a = delisting_index().await;
    let withdrawing = LISTING_LOCK.lock().await;
    let mut status = tokio::spawn(call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    ));
    // Its observation cannot land while the withdrawal holds the listing.
    assert!(tokio::time::timeout(HELD, &mut status).await.is_err());
    assert_eq!(load_local().unwrap().unwrap().state, "listed");
    drop(withdrawing);
    status.await.unwrap().unwrap();
    assert_eq!(load_local().unwrap().unwrap().state, "delisted");
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn the_hourly_read_waits_for_a_withdrawal_in_flight() {
    let _a = delisting_index().await;
    let withdrawing = LISTING_LOCK.lock().await;
    let mut tick = tokio::spawn(async {
        let mut state = RepublishState::default();
        // Not due for a publish (sent a moment ago, same rates): only the hourly read is.
        let mut local = load_local().unwrap().unwrap();
        local.published_at = 9_999_999;
        local.rates_hash = {
            let (m, r) = models_and_rates().unwrap();
            rates_hash(&m, &r)
        };
        store_local(&local).unwrap();
        republish_tick(&mut state, 10_000_000).await;
    });
    assert!(tokio::time::timeout(HELD, &mut tick).await.is_err());
    assert_eq!(load_local().unwrap().unwrap().state, "listed");
    drop(withdrawing);
    tick.await.unwrap();
    assert_eq!(load_local().unwrap().unwrap().state, "delisted");
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[test]
fn the_calls_that_sign_in_and_reach_the_index_are_long() {
    let map = map();
    let long: Vec<(&str, bool)> = map
        .specs()
        .into_iter()
        .filter(|s| s.name.starts_with("index."))
        .map(|s| (s.name.as_str(), s.long))
        .collect();
    assert_eq!(
        long,
        [
            ("index.configure", false),
            ("index.publish", true),
            ("index.status", true),
            ("index.withdraw", true),
        ]
    );
}

#[tokio::test]
async fn a_status_answers_from_one_config_and_one_record() {
    init_db();
    configure("http://127.0.0.1:1/v1/index", true).await;
    store_local(&stored_listing("listed")).unwrap();
    // A configure and a withdrawal are in flight and hold the lock; the status starts now.
    let held = LISTING_LOCK.lock().await;
    let mut status = tokio::spawn(call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    ));
    assert!(tokio::time::timeout(HELD, &mut status).await.is_err());
    store_config(IndexConfig {
        url: String::new(),
        enabled: false,
    })
    .unwrap();
    store_local(&stored_listing("withdrawn")).unwrap();
    drop(held);
    let status = status.await.unwrap().unwrap();
    assert_eq!(status["config"]["enabled"], false);
    assert_eq!(status["local"]["state"], "withdrawn");
}

#[tokio::test]
async fn a_withdrawal_that_fails_at_the_index_is_not_renewed() {
    init_db();
    // No index listens: the remote call fails after the stop was recorded.
    configure("http://127.0.0.1:1/v1/index", true).await;
    store_local(&stored_listing("listed")).unwrap();
    call(
        "index.withdraw",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap_err();
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawing");
    // A republish does nothing; an answer of the index that still lists it does not undo it.
    republish_listing().await.unwrap();
    assert!(!observe(
        &own_listing("listed", None),
        false,
        "http://127.0.0.1:1/v1/index"
    )
    .unwrap());
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawing");
    // The index's own word that it is withdrawn completes it.
    assert!(observe(
        &own_listing("withdrawn", None),
        false,
        "http://127.0.0.1:1/v1/index"
    )
    .unwrap());
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawn");
    configure("", false).await;
}

#[tokio::test]
async fn a_publish_waits_until_the_old_index_has_withdrawn_the_listing() {
    init_db();
    let (a, _fa) = start().await;
    let (b, fb) = start().await;
    configure(b.url(), true).await;
    for state in ["listed", "unreachable", "delisted", "withdrawing"] {
        store_local(&LocalListing {
            index_url: a.url().into(),
            ..stored_listing(state)
        })
        .unwrap();
        let err = call(
            "index.publish",
            json!({ "name": "n", "description": "", "location": "l", "url": "https://h.example" }),
            RequestContext::operator_for_test(),
        )
        .await
        .unwrap_err();
        assert_eq!(err.code, 400, "{state}: {}", err.message);
        assert!(err.message.contains(a.url()), "{}", err.message);
        assert_eq!(*fb.sessions_opened.lock().unwrap(), 0);
        assert_eq!(load_local().unwrap().unwrap().index_url, a.url());
    }
    // Withdrawn there, but the index never answered for this record (no listing id): a publish
    // it took whose answer was lost may stand there, so the record does not move.
    store_local(&LocalListing {
        index_url: a.url().into(),
        listing_id: String::new(),
        ..stored_listing("withdrawn")
    })
    .unwrap();
    let err = publish_text("n").await.unwrap_err();
    assert!(err.message.contains(a.url()), "{}", err.message);
    assert_eq!(load_local().unwrap().unwrap().index_url, a.url());
    // Withdrawn there and confirmed: the publish goes on to sign in at the new index (it fails
    // here: no operator), not to the refusal.
    store_local(&LocalListing {
        index_url: a.url().into(),
        ..stored_listing("withdrawn")
    })
    .unwrap();
    let err = publish_text("n").await.unwrap_err();
    assert!(!err.message.contains(a.url()), "{}", err.message);
    // The record names the new index, with the text about to be sent and no listing id, before
    // the publish is sent: had the new index taken the publish and its answer been lost,
    // index.withdraw and index.status would reach it.
    let local = load_local().unwrap().unwrap();
    assert_eq!(local.index_url, b.url());
    assert_eq!(local.state, "withdrawn");
    assert_eq!(local.listing_id, "");
    assert_eq!(local.draft.name, "n");
    configure("", false).await;
}

async fn publish_text(name: &str) -> Result<Value, WsRpcError> {
    call(
        "index.publish",
        json!({ "name": name, "description": "", "location": "l", "url": "https://h.example" }),
        RequestContext::operator_for_test(),
    )
    .await
}

/// A record withdrawn at `a` (confirmed), the operator at `b` with a session there.
async fn moving_to(a: &IndexClient, b: &IndexClient) {
    store_local(&LocalListing {
        index_url: a.url().into(),
        listing_id: "old".into(),
        ..stored_listing("withdrawn")
    })
    .unwrap();
    configure(b.url(), true).await;
    *SESSION.lock().await = Some(session_at(b).await);
}

#[tokio::test]
async fn a_publish_the_new_index_took_but_did_not_answer_is_found_and_withdrawn() {
    init_db();
    let (a, _fa) = start().await;
    let (b, fb) = start().await;
    let (c, fc) = start().await;
    moving_to(&a, &b).await;
    *fb.lose_publish_answer.lock().unwrap() = true;
    publish_text("new").await.unwrap_err();
    assert!(fb.listing.lock().unwrap().is_some());
    let kept = load_local().unwrap().unwrap();
    assert_eq!(
        (kept.index_url.as_str(), kept.listing_id.as_str()),
        (b.url(), "")
    );

    // A publish at C is refused: the listing at B has no record that could withdraw it.
    configure(c.url(), true).await;
    let err = publish_text("third").await.unwrap_err();
    assert!(err.message.contains(b.url()), "{}", err.message);
    assert_eq!(load_local().unwrap().unwrap().index_url, b.url());
    assert!(fc.listing.lock().unwrap().is_none());

    // The status at B adopts B's listing: its id and its text, not the old index's.
    configure(b.url(), true).await;
    *SESSION.lock().await = Some(session_at(&b).await);
    call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    let adopted = load_local().unwrap().unwrap();
    assert_eq!(adopted.listing_id, "l1");
    assert_eq!(adopted.draft.name, "new");
    assert_eq!(adopted.state, "listed");
    // A republish sends B's text.
    fb.listing.lock().unwrap().as_mut().unwrap()["name"] = json!("changed at the index");
    call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    republish_listing().await.unwrap();
    assert_eq!(
        fb.listing.lock().unwrap().as_ref().unwrap()["name"],
        "changed at the index"
    );

    // The operator moves on: the withdrawal goes to B, then the publish at C goes through.
    configure(c.url(), true).await;
    *SESSION.lock().await = Some(session_at(&b).await);
    call(
        "index.withdraw",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(
        fb.listing.lock().unwrap().as_ref().unwrap()["state"],
        "withdrawn"
    );
    *SESSION.lock().await = Some(session_at(&c).await);
    publish_text("third").await.unwrap();
    assert_eq!(load_local().unwrap().unwrap().index_url, c.url());
    assert!(fc.listing.lock().unwrap().is_some());
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn a_publish_the_new_index_never_received_is_recovered_by_a_withdrawal() {
    init_db();
    let (a, _fa) = start().await;
    let (b, fb) = start().await;
    let (c, fc) = start().await;
    // B was named in the record, and the request never reached it.
    moving_to(&a, &b).await;
    store_local(&LocalListing {
        index_url: b.url().into(),
        listing_id: String::new(),
        ..stored_listing("withdrawn")
    })
    .unwrap();
    configure(c.url(), true).await;
    publish_text("third").await.unwrap_err();
    assert_eq!(load_local().unwrap().unwrap().index_url, b.url());

    // The status at B finds no listing: nothing is confirmed.
    configure(b.url(), true).await;
    *SESSION.lock().await = Some(session_at(&b).await);
    call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(load_local().unwrap().unwrap().listing_id, "");

    // The withdrawal goes to B, which holds nothing: the record no longer blocks the move.
    configure(c.url(), true).await;
    *SESSION.lock().await = Some(session_at(&b).await);
    call(
        "index.withdraw",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert!(fb.listing.lock().unwrap().is_none());
    *SESSION.lock().await = Some(session_at(&c).await);
    publish_text("third").await.unwrap();
    assert_eq!(load_local().unwrap().unwrap().index_url, c.url());
    assert!(fc.listing.lock().unwrap().is_some());
    *SESSION.lock().await = None;
    configure("", false).await;
}
