//! A revoke or rotate never commits between a device-slice write's request check and its
//! write: the check and the write are one `Immediate` transaction.

use std::sync::{Arc, Mutex, OnceLock, Weak};
use std::time::Duration;

use ad4m_hash_chain::canonical_json;
use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::requests::{posted_bytes, PostedRequest};
use ad4m_identity_core::Event;
use ad4m_ldk::identity::{AppendRequest, InboxBind, InboxWrite};
use serde_json::{json, Value};

use crate::db::Db;
use crate::error::ApiError;
use crate::request::Incoming;
use crate::{Settings, Store, StoreKey};

#[path = "../tests/common/agent.rs"]
mod agent;

use agent::{Device, Person, TEST_STORE_SECRET, UNOPENABLE_SEALED};

const NOW: u64 = 1_800_000_000;

fn open_store(dir: &tempfile::TempDir) -> Arc<Store> {
    Store::new(
        Db::open(dir.path().join("store.sqlite")).unwrap(),
        StoreKey::from_secret(TEST_STORE_SECRET),
        Arc::new(|| NOW),
        Settings::default(),
    )
}

fn append(store: &Store, scid: &str, event: &Event) -> Result<(), ApiError> {
    let body = serde_json::to_vec(&json!({ "events": [event] })).unwrap();
    let request: AppendRequest = serde_json::from_slice(&body).unwrap();
    store.append_without_token(scid, &request, &body).map(drop)
}

fn bytes(value: &Value) -> Vec<u8> {
    canonical_json(value).unwrap().into_bytes()
}

fn count(store: &Store, table: &str) -> i64 {
    store
        .db
        .lock()
        .unwrap()
        .query_row(&format!("SELECT COUNT(*) FROM {table}"), [], |r| r.get(0))
        .unwrap()
}

/// A store with alice published, and a second process on the same file that gives up at once
/// instead of waiting for the write lock.
fn published() -> (tempfile::TempDir, Arc<Store>, Arc<Store>, Person) {
    let dir = tempfile::tempdir().unwrap();
    let store = open_store(&dir);
    let alice = Person::new("alice");
    append(&store, &alice.scid(), &alice.events[0]).unwrap();
    let other = open_store(&dir);
    other
        .db
        .lock()
        .unwrap()
        .busy_timeout(Duration::ZERO)
        .unwrap();
    (dir, store, other, alice)
}

/// Runs `write` while `other` tries to append `event` between the write's check and the write
/// itself. The append must not commit there; it commits once the write is done.
fn append_during<T>(
    store: &Store,
    other: &Arc<Store>,
    scid: &str,
    event: Event,
    write: impl FnOnce() -> Result<T, ApiError>,
) -> T {
    let committed = Arc::new(Mutex::new(None));
    let (seen, second, id, attempt) = (
        committed.clone(),
        other.clone(),
        scid.to_string(),
        event.clone(),
    );
    *store.after_check.lock().unwrap() = Some(Box::new(move || {
        *seen.lock().unwrap() = Some(append(&second, &id, &attempt).is_ok());
    }));
    let written = write();
    assert_eq!(
        *committed.lock().unwrap(),
        Some(false),
        "the log changed between the check and the write"
    );
    // The same event appends now: only the write's transaction held it back.
    assert!(append(other, scid, &event).is_ok());
    written.unwrap_or_else(|_| panic!("the write is refused"))
}

#[test]
fn no_revoke_commits_between_a_record_writes_check_and_its_write() {
    let (_dir, store, other, alice) = published();
    let scid = alice.scid();
    let path = format!("/v1/private/{scid}");
    let record = alice.sealed_record(1, None);
    let body = bytes(&serde_json::to_value(&record).unwrap());
    let header = alice.request("d1", &alice.device_key(1), "PUT", &path, &body, NOW + 60);
    let incoming = Incoming {
        header: Some(&header),
        method: "PUT",
        path: &path,
        body: &body,
    };
    let checked_at = alice.head_seq();
    let reply = append_during(&store, &other, &scid, alice.revoke(&["d1"]), || {
        store.put_record(&scid, &record, &incoming)
    });
    // The receipt names the head the write was checked at, before the revoke.
    assert_eq!(reply["receipt"]["seq"], checked_at);
}

#[test]
fn no_revoke_commits_between_a_joined_writes_check_and_its_write() {
    let (_dir, store, other, alice) = published();
    let scid = alice.scid();
    let path = format!("/v1/inbox/{scid}/d1");
    let write = InboxWrite {
        sealed: UNOPENABLE_SEALED.into(),
        bind: None,
        ttl: None,
    };
    let body = bytes(&serde_json::to_value(&write).unwrap());
    let header = alice.master_request("PUT", &path, &body, NOW + 60);
    let incoming = Incoming {
        header: Some(&header),
        method: "PUT",
        path: &path,
        body: &body,
    };
    append_during(&store, &other, &scid, alice.revoke(&["d1"]), || {
        store.inbox_put_joined(&scid, "d1", &write, &incoming)
    });
    // So the revoke, which commits after the write, deletes the message.
    assert_eq!(count(&store, "inbox"), 0);
}

#[test]
fn no_rotate_commits_between_a_pre_join_writes_check_and_its_write() {
    let (_dir, store, other, mut alice) = published();
    let scid = alice.scid();
    let phone = Device::new("alice phone");
    let (offer, _) = alice.offer(OfferKind::Device, Some(phone.sign_key()), NOW + 300);
    assert!(store.open_offer(&scid, &offer).is_ok());
    let address = phone.pre_address();
    let path = format!("/v1/inbox/pre/{address}");
    let write = InboxWrite {
        sealed: UNOPENABLE_SEALED.into(),
        bind: Some(InboxBind {
            scid: scid.clone(),
            offer_id: offer.offer.offer_id.clone(),
            sign: phone.sign_key(),
        }),
        ttl: None,
    };
    let body = bytes(&serde_json::to_value(&write).unwrap());
    let header = alice.master_request("PUT", &path, &body, NOW + 60);
    let incoming = Incoming {
        header: Some(&header),
        method: "PUT",
        path: &path,
        body: &body,
    };
    append_during(&store, &other, &scid, alice.rotate(&[]), || {
        store.inbox_put_pre(&address, &write, &incoming)
    });
}

#[test]
fn no_revoke_commits_between_a_request_posts_check_and_its_write() {
    let (_dir, store, other, alice) = published();
    let scid = alice.scid();
    let path = format!("/v1/requests/{scid}");
    let post: PostedRequest =
        serde_json::from_value(json!({"body": {"kind": "send-master"}, "expires": NOW + 60}))
            .unwrap();
    let body = posted_bytes(&post).unwrap().into_bytes();
    let header = alice.request("d1", &alice.device_key(1), "POST", &path, &body, NOW + 60);
    let incoming = Incoming {
        header: Some(&header),
        method: "POST",
        path: &path,
        body: &body,
    };
    append_during(&store, &other, &scid, alice.revoke(&["d1"]), || {
        store.post_request(&scid, &post, &incoming)
    });
    assert_eq!(count(&store, "requests"), 0);
}

#[test]
fn no_rotate_commits_between_an_offer_cancels_check_and_its_write() {
    let (_dir, store, other, mut alice) = published();
    let scid = alice.scid();
    let (offer, _) = alice.offer(OfferKind::Device, None, NOW + 300);
    assert!(store.open_offer(&scid, &offer).is_ok());
    let path = format!("/v1/offers/{scid}/{}", offer.offer.offer_id);
    let header = alice.master_request("DELETE", &path, b"", NOW + 60);
    let incoming = Incoming {
        header: Some(&header),
        method: "DELETE",
        path: &path,
        body: b"",
    };
    append_during(&store, &other, &scid, alice.rotate(&[]), || {
        store.cancel_offer(&scid, &offer.offer.offer_id, &incoming)
    });
    // The cancel committed first: the rotation found no open offer to supersede.
    let state: String = store
        .db
        .lock()
        .unwrap()
        .query_row("SELECT state FROM offers", [], |r| r.get(0))
        .unwrap();
    assert_eq!(state, "cancelled");
}

#[test]
fn an_inbox_page_reads_the_clock_once_it_holds_the_database_lock() {
    let dir = tempfile::tempdir().unwrap();
    let held = Arc::new(Mutex::new(Vec::new()));
    let watched: Arc<OnceLock<Weak<Store>>> = Arc::default();
    let (seen, of) = (held.clone(), watched.clone());
    let store = Store::new(
        Db::open(dir.path().join("store.sqlite")).unwrap(),
        StoreKey::from_secret(TEST_STORE_SECRET),
        Arc::new(move || {
            if let Some(store) = of.get().and_then(Weak::upgrade) {
                seen.lock().unwrap().push(store.db.is_locked());
            }
            NOW
        }),
        Settings::default(),
    );
    watched.set(Arc::downgrade(&store)).unwrap();
    assert!(store.inbox_list("pre/zAddress", 0).is_ok());
    assert_eq!(*held.lock().unwrap(), [true]);
}

/// The sweep's append of a pending event is one transaction with its check: a second process
/// that appends to the log between the sweep's replay and its write waits for the lock, so the
/// log has exactly one event at the pending event's seq.
#[cfg(feature = "format-2")]
#[test]
fn no_append_commits_between_the_sweeps_check_and_its_write_of_a_pending_event() {
    use std::sync::atomic::{AtomicU64, Ordering};

    let dir = tempfile::tempdir().unwrap();
    let clock = Arc::new(AtomicU64::new(NOW));
    let open = |dir: &tempfile::TempDir| {
        let read = clock.clone();
        Store::new(
            Db::open(dir.path().join("store.sqlite")).unwrap(),
            StoreKey::from_secret(TEST_STORE_SECRET),
            Arc::new(move || read.load(Ordering::SeqCst)),
            Settings {
                accept_format_2: true,
                ..Settings::default()
            },
        )
    };
    let store = open(&dir);
    let alice = Person::new("alice");
    let gina = Person::new("gina");
    append(&store, &alice.scid(), &alice.events[0]).unwrap();
    let other = open(&dir);
    other
        .db
        .lock()
        .unwrap()
        .busy_timeout(Duration::ZERO)
        .unwrap();

    let scid = alice.scid();
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, 86_400));
    let body = serde_json::to_vec(&guard).unwrap();
    store.accept_pending(&scid, &body).unwrap();
    clock.store(NOW + store.settings.change_delay_s, Ordering::SeqCst);

    // A revoke at the same seq: a rival of the guard.
    let rival = alice.revoke(&["d1"]);
    let committed = Arc::new(Mutex::new(None));
    let (seen, second, id, attempt) = (
        committed.clone(),
        other.clone(),
        scid.clone(),
        rival.clone(),
    );
    *store.after_check.lock().unwrap() = Some(Box::new(move || {
        *seen.lock().unwrap() = Some(append(&second, &id, &attempt).is_ok());
    }));
    assert_eq!(store.sweep_pending().unwrap(), 1);
    assert_eq!(
        *committed.lock().unwrap(),
        Some(false),
        "the log changed between the sweep's check and its write"
    );
    // The guard is in the log, and the rival no longer extends the head.
    assert_eq!(store.head(&scid).unwrap().unwrap().seq, 1);
    assert!(append(&other, &scid, &rival).is_err());
    assert_eq!(store.head(&scid).unwrap().unwrap().seq, 1);
    assert_eq!(
        count(&store, "pending WHERE state = 'appended'"),
        1,
        "the pending row ends in the transaction of the append"
    );
}
