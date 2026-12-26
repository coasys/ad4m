//! The wall time of one signed request on a miss in the held folds, for the costliest log an
//! owner can make (a full log of rotations), and of a rival event on that log. A measurement,
//! not a check (the checks count replays and signature checks, `tests/miss.rs`), so it is
//! ignored by default:
//!
//! ```bash
//! cargo test --release -p identity-store --test miss_cost -- --ignored --nocapture
//! ```

mod common;

use std::time::Instant;

use ad4m_identity_core::build;
use ad4m_identity_core::{event_hash, fold_stored, Event, Op};
use axum::http::StatusCode;
use identity_store::held::held_bytes_of;
use identity_store::log::{MAX_EVENTS, MAX_LOG_EVENTS};
use serde_json::json;

use common::agent::{multikey, Person};
use common::{Reply, TestStore};

async fn note_by_d1(t: &TestStore, person: &Person) -> Reply {
    let path = format!("/v1/notes/{}", person.scid());
    let body = serde_json::to_vec(&json!({ "token": "a-token" })).unwrap();
    let header = person.request(
        "d1",
        &person.device_key(1),
        "POST",
        &path,
        &body,
        t.now() + 60,
    );
    t.send("POST", &path, Some(body), Some(header)).await
}

/// Restarts the store (nothing held), then times a request on a miss and one on the held fold.
async fn time_requests(t: TestStore, person: &Person, label: &str) {
    let t = t.restarted();
    for what in ["miss", "held"] {
        let folds = t.store.held.folds();
        let start = Instant::now();
        let reply = note_by_d1(&t, person).await;
        let took = start.elapsed();
        assert_eq!(
            reply.status,
            StatusCode::SERVICE_UNAVAILABLE,
            "{}",
            reply.body
        );
        eprintln!(
            "{label}: one signed request, {what}: {:.1} ms ({} replay)",
            took.as_secs_f64() * 1000.0,
            t.store.held.folds() - folds
        );
    }
}

/// The event after `prev` with `op`, signed as `key_id` (built without folding).
fn next_event(prev: &Event, op: Op, key_id: &str, signer: &ed25519_dalek::SigningKey) -> Event {
    let mut event = Event {
        format: prev.format.clone(),
        scid: prev.scid.clone(),
        seq: prev.seq + 1,
        prev: Some(event_hash(prev).unwrap()),
        op,
        proof: Vec::new(),
    };
    build::cosign(&mut event, key_id, signer).unwrap();
    event
}

#[tokio::test]
#[ignore]
async fn a_miss_on_a_full_rotation_log() {
    let t = TestStore::new();
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    let mut events = alice.events.clone();
    let mut batch = Vec::new();
    for i in 1..MAX_LOG_EVENTS as u32 {
        let op = Op::Rotate {
            master: multikey(&alice.master(i)),
            salt: alice.salt(i),
            next: Some(alice.next(i + 1)),
            unlink: Vec::new(),
            recovery: None,
        };
        let event = next_event(
            events.last().unwrap(),
            op,
            &format!("m{i}"),
            &alice.master(i),
        );
        events.push(event.clone());
        batch.push(event);
        if batch.len() == MAX_EVENTS || i == MAX_LOG_EVENTS as u32 - 1 {
            let refs: Vec<_> = batch.iter().collect();
            let reply = t.append(&alice.scid(), &refs).await;
            assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
            batch.clear();
        }
    }
    alice.chain = fold_stored(&events).unwrap();
    alice.events = events;
    eprintln!(
        "a full rotation log: {} events, fold {} B",
        alice.events.len(),
        held_bytes_of(&alice.chain)
    );
    time_requests(t, &alice, "a full rotation log").await;
}

/// Times `events` sent as one append, `rounds` times, each answered `want`.
async fn time_appends(
    t: &TestStore,
    scid: &str,
    events: &[Event],
    want: (StatusCode, &str),
    label: &str,
) {
    let refs: Vec<_> = events.iter().collect();
    for round in 0..3 {
        let folds = t.store.held.folds();
        let start = Instant::now();
        let reply = t.append(scid, &refs).await;
        let took = start.elapsed();
        assert_eq!(reply.status, want.0, "{}", reply.body);
        assert_eq!(reply.body["error"], want.1, "{}", reply.body);
        eprintln!(
            "{label}, round {round}: {:.1} ms ({} replay)",
            took.as_secs_f64() * 1000.0,
            t.store.held.folds() - folds
        );
    }
}

#[tokio::test]
#[ignore]
async fn a_rival_at_the_head_of_a_held_full_rotation_log_that_does_not_replay() {
    let t = TestStore::new();
    let alice = Person::new("alice");
    t.publish(&alice).await;
    let mut events = alice.events.clone();
    let mut batch = Vec::new();
    for i in 1..MAX_LOG_EVENTS as u32 {
        let op = Op::Rotate {
            master: multikey(&alice.master(i)),
            salt: alice.salt(i),
            next: Some(alice.next(i + 1)),
            unlink: Vec::new(),
            recovery: None,
        };
        let event = next_event(
            events.last().unwrap(),
            op,
            &format!("m{i}"),
            &alice.master(i),
        );
        events.push(event.clone());
        batch.push(event);
        if batch.len() == MAX_EVENTS || i == MAX_LOG_EVENTS as u32 - 1 {
            let refs: Vec<_> = batch.iter().collect();
            let reply = t.append(&alice.scid(), &refs).await;
            assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
            batch.clear();
        }
    }
    assert!(t.store.held.holds(&alice.scid()));
    // At the head's seq, signed by the master current there (retired by the head's rotate),
    // revoking a key the log never listed: it does not replay, so it is a plain conflict.
    let at = events.len() - 1;
    let signer = at as u32 - 1;
    let rival = next_event(
        &events[at - 1],
        Op::Revoke {
            revoke: vec!["d99".into()],
            since: None,
        },
        &format!("m{signer}"),
        &alice.master(signer),
    );
    time_appends(
        &t,
        &alice.scid(),
        &[rival],
        (StatusCode::CONFLICT, "conflict"),
        "a rival at the head of a held full rotation log that does not replay",
    )
    .await;
}
