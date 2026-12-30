//! Admission by a vouching token and notes, against a local vouching service
//! (`common::vouch`) that implements the redeem contract of the identity services
//! (`POST /api/vouch/redeem {token, did}` with the store's bearer, `GET /api/vouch/key`): a note
//! with event #0, the setting that requires one, a note beside a log, and how the service's
//! answers map.

mod common;

use ad4m_identity_core::{verify_note, Event, VouchNote};
use ad4m_ldk::identity::LogPage;
use axum::http::StatusCode;
use identity_store::Settings;
use serde_json::{json, Value};

use common::agent::Person;
use common::vouch::{vouching_key, vouching_multikey, VouchServer};
use common::{Reply, TestStore, T0};

/// The time the test service writes into its notes.
const NOTE_TIME: u64 = T0 - 5;

async fn world() -> (TestStore, VouchServer) {
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    (t, server)
}

/// `POST` of the person's #0 with `extra` members (`vouch`, `pow`).
async fn post_new(t: &TestStore, person: &Person, extra: Value) -> Reply {
    let mut body = json!({ "events": [serde_json::to_value(&person.events[0]).unwrap()] });
    for (name, value) in extra.as_object().unwrap() {
        body[name] = value.clone();
    }
    t.post(&format!("/v1/logs/{}/events", person.scid()), &body)
        .await
}

async fn page(t: &TestStore, person: &Person) -> LogPage {
    let reply = t.get(&format!("/v1/logs/{}", person.scid())).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    serde_json::from_value(reply.body).unwrap()
}

fn core(note: &ad4m_ldk::identity::VouchNote) -> VouchNote {
    serde_json::from_value(serde_json::to_value(note).unwrap()).unwrap()
}

fn assert_error(reply: &Reply, status: StatusCode, error: &str) {
    assert_eq!(reply.status, status, "{}", reply.body);
    assert_eq!(reply.body["error"], error, "{}", reply.body);
}

/// `POST /v1/notes/{scid} {token}` signed by `key_id`/`signer` of `person`.
async fn ask_note(
    t: &TestStore,
    person: &Person,
    key_id: &str,
    signer: &ed25519_dalek::SigningKey,
    token: &str,
) -> Reply {
    let path = format!("/v1/notes/{}", person.scid());
    let body = serde_json::to_vec(&json!({ "token": token })).unwrap();
    let header = person.request(key_id, signer, "POST", &path, &body, t.now() + 60);
    t.send("POST", &path, Some(body), Some(header)).await
}

#[tokio::test]
async fn a_new_log_with_a_token_and_a_proof_is_400_and_redeems_nothing() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    let proof = ad4m_identity_core::pow::solve(&alice.scid(), 8);
    let reply = post_new(
        &t,
        &alice,
        json!({ "vouch": "t-alice", "pow": { "nonce": proof.nonce, "bits": 8 } }),
    )
    .await;
    assert_error(&reply, StatusCode::BAD_REQUEST, "vouch-and-pow");
    assert_eq!(server.redeems(), 0);
    assert_eq!(t.count("logs"), 0);
}

#[tokio::test]
async fn a_new_log_with_a_valid_token_is_admitted_as_vouch_and_the_page_says_vouched() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    let reply = post_new(&t, &alice, json!({ "vouch": "t-alice" })).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let read = page(&t, &alice).await;
    assert!(read.vouched);
    let note = read.note.expect("the note beside the log");
    assert_eq!(note.did, alice.did());
    assert_eq!(note.method, "email");
    assert_eq!(note.time, NOTE_TIME);
    assert_eq!(note.voucher, format!("did:key:{}", vouching_multikey()));
    assert!(verify_note(&core(&note), &[vouching_multikey()]));
    assert_eq!(t.admitted_by(&alice.scid()), "vouch");
    assert_eq!(t.count("notes"), 1);
}

#[tokio::test]
async fn a_replayed_or_unknown_or_spent_token_is_403_vouch_and_commits_nothing() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    assert_eq!(
        post_new(&t, &alice, json!({ "vouch": "t-alice" }))
            .await
            .status,
        StatusCode::OK
    );
    let bob = Person::new("bob");
    // The used token for another identity.
    assert_error(
        &post_new(&t, &bob, json!({ "vouch": "t-alice" })).await,
        StatusCode::FORBIDDEN,
        "vouch",
    );
    // A spent token and a token the service never gave.
    server.give("t-spent", "bob@example.org");
    server.spend("t-spent");
    assert_error(
        &post_new(&t, &bob, json!({ "vouch": "t-spent" })).await,
        StatusCode::FORBIDDEN,
        "vouch",
    );
    assert_error(
        &post_new(&t, &bob, json!({ "vouch": "t-never" })).await,
        StatusCode::FORBIDDEN,
        "vouch",
    );
    // A fresh token for an address that already vouched another identity (409 at the service).
    server.give("t-alice-again", "alice@example.org");
    assert_error(
        &post_new(&t, &bob, json!({ "vouch": "t-alice-again" })).await,
        StatusCode::FORBIDDEN,
        "vouch",
    );
    assert_eq!(
        t.get(&format!("/v1/logs/{}", bob.scid())).await.status,
        StatusCode::NOT_FOUND
    );
    assert_eq!((t.count("logs"), t.count("notes")), (1, 1));

    // A repeat of #0 with its token on the log the store holds (the answer of the first
    // append was lost) is the plain `409` with the stored head, and nothing is redeemed.
    let redeems = server.redeems();
    let reply = post_new(&t, &alice, json!({ "vouch": "t-alice" })).await;
    assert_error(&reply, StatusCode::CONFLICT, "conflict");
    let stored = t.get(&format!("/v1/heads/{}", alice.scid())).await;
    assert_eq!(stored.status, StatusCode::OK, "{}", stored.body);
    assert_eq!(reply.body["head"]["hash"], stored.body["hash"]);
    assert_eq!(server.redeems(), redeems);
    // A token on a later event stays a `400`.
    let next = alice.rotate(&[]);
    let reply = t
        .post(
            &format!("/v1/logs/{}/events", alice.scid()),
            &json!({ "events": [serde_json::to_value(&next).unwrap()], "vouch": "t-alice" }),
        )
        .await;
    assert_error(&reply, StatusCode::BAD_REQUEST, "malformed");
    assert_eq!(server.redeems(), redeems);
}

#[tokio::test]
async fn a_token_is_redeemed_only_after_event_0_replays() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    let mut unsigned = alice.json(0);
    unsigned["proof"] = json!([]);
    let reply = t
        .post(
            &format!("/v1/logs/{}/events", alice.scid()),
            &json!({ "events": [unsigned], "vouch": "t-alice" }),
        )
        .await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(server.redeems(), 0);
    // The token is still good for the valid event.
    let reply = post_new(&t, &alice, json!({ "vouch": "t-alice" })).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    assert_eq!(server.redeems(), 1);
}

#[tokio::test]
async fn a_failing_unreachable_or_untrusted_service_is_503() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    let unavailable =
        |reply: Reply| assert_error(&reply, StatusCode::SERVICE_UNAVAILABLE, "vouch-unavailable");
    // A 5xx.
    server.fail(true);
    unavailable(post_new(&t, &alice, json!({ "vouch": "t-alice" })).await);
    server.fail(false);
    assert_eq!(t.count("logs"), 0);

    // Unreachable: a port nothing listens on.
    let closed = {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        listener.local_addr().unwrap()
    };
    let down = TestStore::with_settings(TestStore::vouch_settings(&format!("http://{closed}")));
    unavailable(post_new(&down, &alice, json!({ "vouch": "t-alice" })).await);
    // Another credential: the service answers 401.
    let wrong = TestStore::with_settings(Settings {
        vouch_credential: Some(identity_store::vouch::Credential("another".into())),
        ..TestStore::vouch_settings(&server.url())
    });
    unavailable(post_new(&wrong, &alice, json!({ "vouch": "t-alice" })).await);
    // A configured key that is not the voucher's: the note does not verify.
    let other_key = common::agent::multikey(&common::agent::key("another voucher"));
    let untrusting = TestStore::with_settings(Settings {
        vouch_keys: vec![other_key],
        ..TestStore::vouch_settings(&server.url())
    });
    unavailable(post_new(&untrusting, &alice, json!({ "vouch": "t-alice" })).await);
    assert_eq!(untrusting.count("logs"), 0);
    // No identity services configured at all.
    let none = TestStore::new();
    unavailable(post_new(&none, &alice, json!({ "vouch": "t-alice" })).await);

    // The same token for the same identity answers the same note again: the first store takes it.
    let reply = post_new(&t, &alice, json!({ "vouch": "t-alice" })).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

#[tokio::test]
async fn a_bad_note_signature_is_503_and_commits_nothing() {
    let server = VouchServer::start(NOTE_TIME).await;
    server.give("t-alice", "alice@example.org");
    server.corrupt_notes(true);
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let alice = Person::new("alice");
    let reply = post_new(&t, &alice, json!({ "vouch": "t-alice" })).await;
    assert_error(&reply, StatusCode::SERVICE_UNAVAILABLE, "vouch-unavailable");
    assert_eq!((t.count("logs"), t.count("notes")), (0, 0));
    // A note that verifies is taken (the service keeps the note of the first token).
    server.corrupt_notes(false);
    server.give("t-alice-2", "alice@example.org");
    let reply = post_new(&t, &alice, json!({ "vouch": "t-alice-2" })).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

#[tokio::test]
async fn a_required_token_refuses_a_new_log_without_one_and_a_proof_does_not_replace_it() {
    let server = VouchServer::start(NOTE_TIME).await;
    let required = TestStore::with_settings(Settings {
        vouch_required: true,
        ..TestStore::vouch_settings(&server.url())
    });
    let alice = Person::new("alice");
    let reply = required.append(&alice.scid(), &[&alice.events[0]]).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "vouch-required");
    let proof = ad4m_identity_core::pow::solve(&alice.scid(), 8);
    let reply = post_new(
        &required,
        &alice,
        json!({ "pow": { "nonce": proof.nonce, "bits": 8 } }),
    )
    .await;
    assert_error(&reply, StatusCode::FORBIDDEN, "vouch-required");
    assert_eq!(required.count("logs"), 0);
    // With a token it is admitted.
    server.give("t-alice", "alice@example.org");
    let reply = post_new(&required, &alice, json!({ "vouch": "t-alice" })).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    // Later events of a log the store holds need no token.
    let mut alice = alice;
    let rotate = alice.rotate(&[]);
    assert_eq!(
        required.append_push(&mut alice, rotate).await.status,
        StatusCode::OK
    );

    // Not required: a proof of work (or none) still admits, as before.
    let open = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let bob = Person::new("bob");
    let proof = ad4m_identity_core::pow::solve(&bob.scid(), 8);
    let reply = post_new(
        &open,
        &bob,
        json!({ "pow": { "nonce": proof.nonce, "bits": 8 } }),
    )
    .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    assert_eq!(open.admitted_by(&bob.scid()), "brake");
    assert!(!page(&open, &bob).await.vouched);
}

#[tokio::test]
async fn the_store_refuses_to_start_requiring_a_token_it_cannot_redeem() {
    let settings = Settings {
        vouch_required: true,
        ..Settings::default()
    };
    assert!(settings.check().unwrap_err().contains("IDENTITY_SERVICES"));
    let bad_key = Settings {
        vouch_keys: vec!["not-a-key".into()],
        ..Settings::default()
    };
    assert!(bad_key.check().unwrap_err().contains("VOUCH_KEYS"));
}

#[tokio::test]
async fn a_second_redeem_of_a_token_for_the_same_identity_answers_the_same_note() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let did = Person::new("alice").did();
    let first = t.store.redeem("t-alice", &did).await.unwrap();
    let again = t.store.redeem("t-alice", &did).await.unwrap();
    assert_eq!(first, again);
    let other = t
        .store
        .redeem("t-alice", &Person::new("bob").did())
        .await
        .unwrap_err();
    assert_eq!(other.status, StatusCode::FORBIDDEN);
    let made = ad4m_identity_core::sign_note(&did, "email", NOTE_TIME, &vouching_key()).unwrap();
    assert_eq!(core(&first), made);
}

#[tokio::test]
async fn a_note_beside_a_log_is_201_and_a_second_is_409_already_vouched() {
    let (t, server) = world().await;
    let alice = Person::new("alice");
    t.publish(&alice).await;
    assert!(!page(&t, &alice).await.vouched);
    server.give("t-alice", "alice@example.org");
    let reply = ask_note(&t, &alice, "d1", &alice.device_key(1), "t-alice").await;
    assert_eq!(reply.status, StatusCode::CREATED, "{}", reply.body);
    let note: ad4m_ldk::identity::VouchNote = serde_json::from_value(reply.body).unwrap();
    assert_eq!(note.did, alice.did());
    let read = page(&t, &alice).await;
    assert!(read.vouched);
    assert_eq!(read.note, Some(note));
    // The log keeps how it was admitted.
    assert_eq!(t.admitted_by(&alice.scid()), "brake");

    // A second note: 409, and no token is spent on it.
    server.give("t-alice-2", "alice2@example.org");
    let redeems = server.redeems();
    let reply = ask_note(&t, &alice, "d1", &alice.device_key(1), "t-alice-2").await;
    assert_error(&reply, StatusCode::CONFLICT, "already-vouched");
    assert_eq!(server.redeems(), redeems);

    // A token the service refuses: 403 vouch, nothing stored.
    let carol = Person::new("carol");
    t.publish(&carol).await;
    let reply = ask_note(&t, &carol, "d1", &carol.device_key(1), "t-alice").await;
    assert_error(&reply, StatusCode::FORBIDDEN, "vouch");
    assert!(page(&t, &carol).await.note.is_none());
}

#[tokio::test]
async fn a_note_request_by_the_master_is_201_and_by_a_key_revoked_at_the_head_403() {
    let (t, server) = world().await;
    server.give("t-1", "one@example.org");
    server.give("t-2", "two@example.org");
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    let revoke = alice.revoke(&["d1"]);
    assert_eq!(
        t.append_push(&mut alice, revoke).await.status,
        StatusCode::OK
    );
    let reply = ask_note(&t, &alice, "d1", &alice.device_key(1), "t-1").await;
    assert_eq!(reply.status, StatusCode::FORBIDDEN, "{}", reply.body);
    assert_eq!(server.redeems(), 0);
    let master = alice.current_master();
    let reply = ask_note(&t, &alice, &alice.master_id(), &master, "t-2").await;
    assert_eq!(reply.status, StatusCode::CREATED, "{}", reply.body);
    assert!(page(&t, &alice).await.vouched);
}

/// A web page's key takes no note slot of the identity, and spends no token on trying.
#[tokio::test]
async fn a_note_request_by_a_sign_in_key_is_403_and_redeems_nothing() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    let page_key = common::agent::Device::new("alice browser");
    let id = t
        .link(
            &mut alice,
            &page_key,
            ad4m_identity_core::link::OfferKind::SignIn,
        )
        .await;
    let refused = ask_note(&t, &alice, &id, &page_key.key, "t-alice").await;
    assert_error(&refused, StatusCode::FORBIDDEN, "vouch");
    assert_eq!((server.redeems(), t.count("notes")), (0, 0));
}

#[tokio::test]
async fn a_restarted_store_reads_vouched_by_fetching_the_service_key_and_not_under_another_key() {
    let (t, server) = world().await;
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    assert_eq!(
        post_new(&t, &alice, json!({ "vouch": "t-alice" }))
            .await
            .status,
        StatusCode::OK
    );
    // A restarted store knows no service key yet: the page fetches it.
    let t = t.restarted_with(TestStore::vouch_settings(&server.url()));
    assert!(page(&t, &alice).await.vouched);
    // A store that trusts another key shows the note but not `vouched`.
    let other_key = common::agent::multikey(&common::agent::key("another voucher"));
    let t = t.restarted_with(Settings {
        vouch_keys: vec![other_key],
        ..TestStore::vouch_settings(&server.url())
    });
    let read = page(&t, &alice).await;
    assert!(read.note.is_some());
    assert!(!read.vouched);
}

#[tokio::test]
async fn a_settled_page_carries_no_note_and_the_page_with_the_head_does() {
    let (t, server) = world().await;
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    // 257 rotations on #0: the first page of 256 ends below the head and is cached for good.
    let mut rotations: Vec<Event> = Vec::new();
    for _ in 0..257 {
        let rotate = alice.rotate(&[]);
        alice.push(rotate.clone());
        rotations.push(rotate);
    }
    for batch in rotations.chunks(32) {
        let batch: Vec<&Event> = batch.iter().collect();
        let reply = t.append(&alice.scid(), &batch).await;
        assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    }
    // The note comes after the first page settled: a cached copy of that page could never
    // show it, so no settled page carries one.
    server.give("t-alice", "alice@example.org");
    let reply = ask_note(&t, &alice, "d1", &alice.device_key(1), "t-alice").await;
    assert_eq!(reply.status, StatusCode::CREATED, "{}", reply.body);

    let settled = t.get(&format!("/v1/logs/{}?from=0", alice.scid())).await;
    assert_eq!(
        settled
            .headers
            .get("cache-control")
            .and_then(|v| v.to_str().ok()),
        Some("public, max-age=31536000, immutable")
    );
    let settled: LogPage = serde_json::from_value(settled.body).unwrap();
    assert!(settled.note.is_none());
    assert!(!settled.vouched);

    let last: LogPage = serde_json::from_value(
        t.get(&format!("/v1/logs/{}?from=256", alice.scid()))
            .await
            .body,
    )
    .unwrap();
    assert!(last.vouched);
    assert!(last.note.is_some());
}

// A store that requires a token asks for no work: with `POW_BITS` above what a client solves, a
// new log with a token and no proof is admitted, and one without a token is refused for the
// token (`vouch-required`), not for the proof.
#[tokio::test]
async fn a_required_token_admits_a_new_log_with_no_proof_at_any_pow_bits() {
    let server = VouchServer::start(NOTE_TIME).await;
    let required = TestStore::with_settings(Settings {
        vouch_required: true,
        pow_bits: 27,
        ..TestStore::vouch_settings(&server.url())
    });
    let alice = Person::new("alice");
    let reply = required.append(&alice.scid(), &[&alice.events[0]]).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "vouch-required");
    server.give("t-alice", "alice@example.org");
    let reply = post_new(&required, &alice, json!({ "vouch": "t-alice" })).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}
