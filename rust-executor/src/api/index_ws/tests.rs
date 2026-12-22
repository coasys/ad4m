use super::*;
use crate::agent::capabilities::AGENT_UPDATE_CAPABILITY;
use crate::db::Ad4mDb;
use crate::hosting::index_client::tests::{signer, start, SCID};
use crate::hosting::index_client::REPUBLISH_DAILY_S;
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
    // The caller's URL is at fault: a client error, not an upstream failure.
    assert_eq!(err.code, 400, "{}", err.message);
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
    let mut republish = Box::pin(renew());
    // The republish is waiting for the lock, not finished.
    still_waits(&mut republish).await;
    store_local(&stored_listing("withdrawn")).unwrap();
    drop(withdrawing);
    // Nothing is sent: a send would fail here (no index listens, no operator), and the record
    // would not stay withdrawn.
    assert!(!republish.await.unwrap());
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawn");
    configure("", false).await;
}

/// The republish of a listing last sent long ago.
async fn renew() -> Result<bool, WsRpcError> {
    republish_listing(&mut None, now() + 2 * REPUBLISH_DAILY_S).await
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

/// The record stays `withdrawing` until the read-back (`/me`) confirms: a 404 that is not the
/// index's own, and a read-back that fails, leave it so; a later withdraw completes it.
#[tokio::test]
async fn a_withdrawal_stays_withdrawing_until_the_read_back_confirms() {
    init_db();
    let (a, fa) = start().await;
    *fa.listing.lock().unwrap() = Some(serde_json::to_value(own_listing("listed", None)).unwrap());
    configure(a.url(), true).await;
    store_local(&LocalListing {
        index_url: a.url().into(),
        ..stored_listing("listed")
    })
    .unwrap();
    *SESSION.lock().await = Some(session_at(&a).await);
    let withdraw = || {
        call(
            "index.withdraw",
            json!({}),
            RequestContext::operator_for_test(),
        )
    };

    // A 404 from a wrong path or proxy: an error, the record is not withdrawn.
    *fa.foreign_delete_404.lock().unwrap() = Some(json!("<html>404</html>"));
    withdraw().await.unwrap_err();
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawing");
    *fa.foreign_delete_404.lock().unwrap() = None;

    // The index withdrew, but the read-back fails: still withdrawing, and a move is blocked.
    *fa.fail_me.lock().unwrap() = true;
    withdraw().await.unwrap_err();
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawing");
    assert!(load_local().unwrap().unwrap().may_be_listed());

    // The read-back shows the withdrawn listing: complete.
    *fa.fail_me.lock().unwrap() = false;
    withdraw().await.unwrap();
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawn");
    assert!(!load_local().unwrap().unwrap().may_be_listed());
    *SESSION.lock().await = None;
    configure("", false).await;
}

/// The index holds no listing and the read-back shows none: the unconfirmed record (no listing
/// id) is dropped, so it blocks no move.
#[tokio::test]
async fn a_withdrawal_with_no_listing_at_the_index_drops_the_unconfirmed_record() {
    init_db();
    let (a, fa) = start().await;
    configure(a.url(), true).await;
    store_local(&LocalListing {
        index_url: a.url().into(),
        listing_id: String::new(),
        state: "publishing".into(),
        ..stored_listing("listed")
    })
    .unwrap();
    *SESSION.lock().await = Some(session_at(&a).await);
    call(
        "index.withdraw",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert!(load_local().unwrap().is_none());
    assert!(fa.listing.lock().unwrap().is_none());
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

/// Polls `call` here, a few times with yields between, and asserts it has not finished: it has
/// started and waits (for the listing lock the test holds).
async fn still_waits<F: std::future::Future + Unpin>(call: &mut F) {
    for _ in 0..10 {
        assert!(futures::poll!(&mut *call).is_pending());
        tokio::task::yield_now().await;
    }
}

#[tokio::test]
async fn a_status_read_waits_for_a_withdrawal_in_flight() {
    let _a = delisting_index().await;
    let withdrawing = LISTING_LOCK.lock().await;
    let mut status = Box::pin(call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    ));
    // Its observation cannot land while the withdrawal holds the listing.
    still_waits(&mut status).await;
    assert_eq!(load_local().unwrap().unwrap().state, "listed");
    drop(withdrawing);
    status.await.unwrap();
    assert_eq!(load_local().unwrap().unwrap().state, "delisted");
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn the_hourly_read_waits_for_a_withdrawal_in_flight() {
    let _a = delisting_index().await;
    let withdrawing = LISTING_LOCK.lock().await;
    let mut tick = Box::pin(async {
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
    still_waits(&mut tick).await;
    assert_eq!(load_local().unwrap().unwrap().state, "listed");
    drop(withdrawing);
    tick.await;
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
            ("index.configure", true),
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
    let mut status = Box::pin(call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    ));
    still_waits(&mut status).await;
    store_config(IndexConfig {
        url: String::new(),
        enabled: false,
    })
    .unwrap();
    store_local(&stored_listing("withdrawn")).unwrap();
    drop(held);
    let status = status.await.unwrap();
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
    assert!(!renew().await.unwrap());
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

/// A withdrawal with no record (the settings were lost) that fails at the index still leaves a
/// `withdrawing` marker for that index: a later read does not adopt the index's listing as one
/// to renew.
#[tokio::test]
async fn a_withdrawal_without_a_record_that_fails_is_not_renewed() {
    init_db();
    configure("http://127.0.0.1:1/v1/index", true).await;
    drop_local().unwrap();
    call(
        "index.withdraw",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap_err();
    let marker = load_local().unwrap().unwrap();
    assert_eq!(
        (
            marker.index_url.as_str(),
            marker.listing_id.as_str(),
            marker.state.as_str()
        ),
        ("http://127.0.0.1:1/v1/index", "", "withdrawing")
    );
    assert!(!observe(
        &own_listing("listed", None),
        false,
        "http://127.0.0.1:1/v1/index"
    )
    .unwrap());
    assert!(!renew().await.unwrap());
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawing");
    configure("", false).await;
}

/// An explicit publish replaces a withdrawal in flight: when the index takes it and its answer
/// is lost, the next read of the index adopts the listing.
#[tokio::test]
async fn a_publish_that_replaces_a_withdrawal_and_loses_its_answer_is_adopted() {
    init_db();
    let (b, fb) = start().await;
    configure(b.url(), true).await;
    store_local(&LocalListing {
        index_url: b.url().into(),
        ..stored_listing("withdrawing")
    })
    .unwrap();
    *SESSION.lock().await = Some(session_at(&b).await);
    *fb.lose_publish_answer.lock().unwrap() = true;
    publish_text("again").await.unwrap_err();
    let sent = load_local().unwrap().unwrap();
    assert_eq!(
        (sent.state.as_str(), sent.listing_id.as_str()),
        ("publishing", "")
    );
    call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    let adopted = load_local().unwrap().unwrap();
    assert_eq!(adopted.state, "listed");
    assert_eq!(adopted.draft.name, "again");
    *SESSION.lock().await = None;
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
    // The sign-in failed, so nothing was sent: the record stays where it was.
    assert_eq!(load_local().unwrap().unwrap().index_url, a.url());
    // Signed in at the new index, the record names it, with the text about to be sent and no
    // listing id, before the publish is sent: the new index takes the publish and its answer is
    // lost, and index.withdraw and index.status reach it.
    *SESSION.lock().await = Some(session_at(&b).await);
    *fb.lose_publish_answer.lock().unwrap() = true;
    publish_text("n").await.unwrap_err();
    let local = load_local().unwrap().unwrap();
    assert_eq!(local.index_url, b.url());
    assert_eq!(local.state, "publishing");
    assert_eq!(local.listing_id, "");
    assert_eq!(local.draft.name, "n");
    *SESSION.lock().await = None;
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
    assert!(renew().await.unwrap());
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

    // The status at B finds no listing: the record it never answered for is dropped.
    configure(b.url(), true).await;
    *SESSION.lock().await = Some(session_at(&b).await);
    call(
        "index.status",
        json!({}),
        RequestContext::operator_for_test(),
    )
    .await
    .unwrap();
    assert_eq!(load_local().unwrap(), None);
    store_local(&LocalListing {
        index_url: b.url().into(),
        listing_id: String::new(),
        ..stored_listing("withdrawn")
    })
    .unwrap();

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

/// A publish at `a` whose answer is lost, with `record` stored before it (none when `None`).
async fn lost_publish_at(
    a: &IndexClient,
    fa: &crate::hosting::index_client::tests::Shared,
    record: Option<LocalListing>,
    name: &str,
) {
    match record {
        Some(record) => store_local(&record).unwrap(),
        None => drop_local().unwrap(),
    }
    configure(a.url(), true).await;
    *SESSION.lock().await = Some(session_at(a).await);
    *fa.lose_publish_answer.lock().unwrap() = true;
    publish_text(name).await.unwrap_err();
    assert!(fa.listing.lock().unwrap().is_some());
}

/// The operator moves to `b`: the publish there is refused for the listing that may stand at
/// `a`, and `b` is not called.
async fn refuses_a_move_from(
    a: &IndexClient,
    b: &IndexClient,
    fb: &crate::hosting::index_client::tests::Shared,
) {
    configure(b.url(), true).await;
    let err = publish_text("elsewhere").await.unwrap_err();
    assert!(err.message.contains(a.url()), "{}", err.message);
    assert_eq!(*fb.sessions_opened.lock().unwrap(), 0);
    assert!(fb.listing.lock().unwrap().is_none());
}

#[tokio::test]
async fn a_first_publish_the_index_took_but_did_not_answer_can_be_withdrawn_there() {
    init_db();
    let (a, fa) = start().await;
    let (b, fb) = start().await;
    lost_publish_at(&a, &fa, None, "first").await;
    let kept = load_local().unwrap().unwrap();
    assert_eq!(
        (
            kept.index_url.as_str(),
            kept.listing_id.as_str(),
            kept.state.as_str(),
            kept.draft.name.as_str()
        ),
        (a.url(), "", "publishing", "first")
    );
    refuses_a_move_from(&a, &b, &fb).await;
    // The withdrawal goes to A, where the listing stands.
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
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn a_relist_the_index_took_but_did_not_answer_blocks_a_move() {
    init_db();
    let (a, fa) = start().await;
    let (b, fb) = start().await;
    // Withdrawn at A and confirmed (a listing id), then the operator publishes there again.
    let confirmed = LocalListing {
        index_url: a.url().into(),
        listing_id: "old".into(),
        ..stored_listing("withdrawn")
    };
    lost_publish_at(&a, &fa, Some(confirmed), "again").await;
    let kept = load_local().unwrap().unwrap();
    assert_eq!(
        (
            kept.listing_id.as_str(),
            kept.state.as_str(),
            kept.draft.name.as_str()
        ),
        ("", "publishing", "again")
    );
    refuses_a_move_from(&a, &b, &fb).await;
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn an_update_the_index_took_but_did_not_answer_is_not_renewed_with_older_text() {
    init_db();
    let (a, fa) = start().await;
    let listed = LocalListing {
        index_url: a.url().into(),
        ..stored_listing("listed")
    };
    lost_publish_at(&a, &fa, Some(listed), "new").await;
    // The listing is the confirmed one, with the text last attempted.
    let kept = load_local().unwrap().unwrap();
    assert_eq!(
        (
            kept.listing_id.as_str(),
            kept.state.as_str(),
            kept.draft.name.as_str()
        ),
        ("l1", "listed", "new")
    );
    // A renewal sends the new text.
    assert!(renew().await.unwrap());
    assert_eq!(fa.listing.lock().unwrap().as_ref().unwrap()["name"], "new");
    *SESSION.lock().await = None;
    configure("", false).await;
}

/// A republisher tick that has decided and waits for the listing lock; `change` runs while it
/// waits (what a call that held the lock did).
async fn tick_waiting_for_the_lock(change: impl FnOnce()) -> RepublishState {
    let held = LISTING_LOCK.lock().await;
    let mut tick = Box::pin(async {
        let mut state = RepublishState::default();
        republish_tick(&mut state, 10_000_000).await;
        state
    });
    still_waits(&mut tick).await;
    change();
    drop(held);
    tick.await
}

/// Stores the record as a publish that just ran leaves it: sent a moment ago, with these rates.
fn stored_as_just_published() {
    let mut local = load_local().unwrap().unwrap();
    local.published_at = 9_999_999;
    local.rates_hash = {
        let (m, r) = models_and_rates().unwrap();
        rates_hash(&m, &r)
    };
    store_local(&local).unwrap();
}

#[tokio::test]
async fn a_renewal_that_waited_for_an_explicit_publish_is_not_sent_again() {
    let _a = delisting_index().await;
    // Due by the day (sent at 5), so the tick waits for the lock; the publish that held it has
    // renewed the listing. A send would set `refreshed_at`.
    let state = tick_waiting_for_the_lock(stored_as_just_published).await;
    assert_eq!((state.refreshed_at, state.hold_until), (0, 0));
    assert_eq!(load_local().unwrap().unwrap().published_at, 9_999_999);
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn an_hourly_read_that_waited_for_a_withdrawal_or_a_configure_is_skipped() {
    let _a = delisting_index().await;
    stored_as_just_published();
    // A withdrawal completed while the read waited.
    let state = tick_waiting_for_the_lock(|| {
        let mut local = load_local().unwrap().unwrap();
        local.state = "withdrawn".into();
        store_local(&local).unwrap();
    })
    .await;
    // The index was not read (it answers `delisted`, which would have replaced the record's
    // state), and the read is still due.
    assert_eq!(state.refreshed_at, 0);
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawn");

    // A configure to another index completed while the read waited.
    let mut local = load_local().unwrap().unwrap();
    local.state = "listed".into();
    store_local(&local).unwrap();
    let state = tick_waiting_for_the_lock(|| {
        store_config(IndexConfig {
            url: "http://127.0.0.1:1/v1/index".into(),
            enabled: true,
        })
        .unwrap();
    })
    .await;
    assert_eq!(state.refreshed_at, 0);
    assert_eq!(load_local().unwrap().unwrap().state, "listed");
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn a_withdrawal_the_index_answers_with_no_listing_clears_an_unconfirmed_record_only_after_a_read(
) {
    init_db();
    let (a, fa) = start().await;
    // A record the index never answered for, and an index that holds nothing and cannot be read.
    store_local(&LocalListing {
        index_url: a.url().into(),
        listing_id: String::new(),
        ..stored_listing("publishing")
    })
    .unwrap();
    configure(a.url(), true).await;
    *SESSION.lock().await = Some(session_at(&a).await);
    *fa.fail_me.lock().unwrap() = true;
    let withdraw = || {
        call(
            "index.withdraw",
            json!({}),
            RequestContext::operator_for_test(),
        )
    };
    // The index's `404 NOT_FOUND` alone confirms nothing: the record stays, withdrawing.
    withdraw().await.unwrap_err();
    assert_eq!(load_local().unwrap().unwrap().state, "withdrawing");
    // The read-back shows no listing: the record goes.
    *fa.fail_me.lock().unwrap() = false;
    withdraw().await.unwrap();
    assert_eq!(load_local().unwrap(), None);
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn host_info_names_the_operator_and_the_device_only_while_listed() {
    init_db();
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(Some(SCID))).unwrap();
    let mut hosts = HandlerMap::new();
    crate::api::host_ws::register_ws_handlers(&mut hosts);
    let info = || async {
        hosts
            .dispatch(
                "host.info",
                json!({}),
                Arc::new(RequestContext::operator_for_test()),
            )
            .await
            .unwrap()
    };
    let named = |info: &Value| {
        (
            info["operatorDid"].is_string(),
            info["executorDid"].is_string(),
        )
    };

    // Off, or no listing yet: neither is shown.
    drop_local().unwrap();
    configure("", false).await;
    assert_eq!(named(&info().await), (false, false));
    configure("http://127.0.0.1:1/v1/index", true).await;
    assert_eq!(named(&info().await), (false, false));
    // A publish in flight or live, and a withdrawn one the index never answered for, may stand.
    for (state, id, shown) in [
        ("listed", "l1", true),
        ("withdrawing", "l1", true),
        ("withdrawn", "", true),
        ("withdrawn", "l1", false),
    ] {
        store_local(&LocalListing {
            listing_id: id.into(),
            ..stored_listing(state)
        })
        .unwrap();
        assert_eq!(named(&info().await), (shown, shown), "{state} {id}");
    }
    // A live listing with the switch off: nothing to compare.
    store_local(&stored_listing("listed")).unwrap();
    configure("", false).await;
    assert_eq!(named(&info().await), (false, false));
    Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(None)).unwrap();
}

#[tokio::test]
async fn a_publish_whose_sign_in_fails_leaves_no_record() {
    init_db();
    let (a, fa) = start().await;
    let (b, fb) = start().await;
    drop_local().unwrap();
    configure(a.url(), true).await;
    *SESSION.lock().await = None;
    // The sign-in cannot complete (here: no session and no operator to sign in as).
    *fa.refuse_sign_in.lock().unwrap() = true;
    publish_text("first").await.unwrap_err();
    assert_eq!(*fa.sessions_opened.lock().unwrap(), 0);
    assert_eq!(load_local().unwrap(), None);
    assert!(!is_listed());
    // Another index is not refused for a listing that was never sent.
    configure(b.url(), true).await;
    *SESSION.lock().await = Some(session_at(&b).await);
    publish_text("elsewhere").await.unwrap();
    assert_eq!(load_local().unwrap().unwrap().index_url, b.url());
    assert!(fb.listing.lock().unwrap().is_some());
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn a_publish_the_index_refuses_restores_the_previous_record() {
    init_db();
    let (a, fa) = start().await;
    let confirmed = LocalListing {
        index_url: a.url().into(),
        listing_id: "old".into(),
        ..stored_listing("withdrawn")
    };
    store_local(&confirmed).unwrap();
    configure(a.url(), true).await;
    *SESSION.lock().await = Some(session_at(&a).await);
    *fa.reject_publish.lock().unwrap() = true;
    let err = publish_text("again").await.unwrap_err();
    assert_eq!(err.code, 422, "{}", err.message);
    assert_eq!(load_local().unwrap(), Some(confirmed));
    // With no record before it, none is kept.
    drop_local().unwrap();
    *fa.reject_publish.lock().unwrap() = true;
    publish_text("first").await.unwrap_err();
    assert_eq!(load_local().unwrap(), None);
    *SESSION.lock().await = None;
    configure("", false).await;
}

#[tokio::test]
async fn an_unconfirmed_publish_is_reconciled_on_the_next_tick() {
    init_db();
    let (a, fa) = start().await;
    lost_publish_at(&a, &fa, None, "first").await;
    assert_eq!(load_local().unwrap().unwrap().state, "publishing");
    // The next tick reads the index (no hourly wait) and adopts the listing it holds.
    let mut state = RepublishState {
        refreshed_at: 10_000_000,
        ..Default::default()
    };
    republish_tick(&mut state, 10_000_001).await;
    let adopted = load_local().unwrap().unwrap();
    assert_eq!(
        (adopted.listing_id.as_str(), adopted.state.as_str()),
        ("l1", "listed")
    );
    // An unconfirmed publish the index does not hold is dropped by the next tick.
    store_local(&LocalListing {
        listing_id: String::new(),
        state: "publishing".into(),
        ..adopted
    })
    .unwrap();
    *fa.listing.lock().unwrap() = None;
    republish_tick(&mut state, 10_000_002).await;
    assert_eq!(load_local().unwrap(), None);
    *SESSION.lock().await = None;
    configure("", false).await;
}
