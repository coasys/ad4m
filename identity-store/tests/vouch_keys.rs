//! The vouching keys across a rotation of the service's signing key, against the local vouching
//! service of `common::vouch`: the store keeps every key it learned (across a restart too), so
//! the notes of the old key still pass; `VOUCH_KEYS` lists the old key and the new one; a key
//! the operator removes (from `VOUCH_KEYS`, or a learned key with `forget-vouch-key`) ends its
//! notes, and the identity takes a fresh note that replaces the old one, while a log whose note
//! still passes gets `409 already-vouched` and spends no token.

mod common;

use std::process::Command;

use ad4m_ldk::identity::{LogPage, VouchNote};
use axum::http::StatusCode;
use identity_store::Settings;
use serde_json::json;

use common::agent::Person;
use common::vouch::{vouching_multikey, VouchServer};
use common::{Reply, TestStore, T0};

const NOTE_TIME: u64 = T0 - 5;

/// The name of the key the service rotates to.
const ROTATED: &str = "rotated vouching key";

/// A person published with event #0 and the token `t-{name}` for `{name}@example.org`.
async fn vouched(t: &TestStore, server: &VouchServer, name: &str) -> Person {
    server.give(&format!("t-{name}"), &format!("{name}@example.org"));
    let person = Person::new(name);
    let body = json!({
        "events": [serde_json::to_value(&person.events[0]).unwrap()],
        "vouch": format!("t-{name}"),
    });
    let reply = t
        .post(&format!("/v1/logs/{}/events", person.scid()), &body)
        .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    person
}

/// `POST /v1/pass` signed by the person's device key `d1`.
async fn ask_pass(t: &TestStore, person: &Person) -> Reply {
    let header = person.request(
        "d1",
        &person.device_key(1),
        "POST",
        "/v1/pass",
        b"",
        t.now() + 60,
    );
    t.send("POST", "/v1/pass", Some(Vec::new()), Some(header))
        .await
}

/// `POST /v1/notes/{scid} {token}` signed by the person's device key `d1`.
async fn ask_note(t: &TestStore, person: &Person, token: &str) -> Reply {
    let path = format!("/v1/notes/{}", person.scid());
    let body = serde_json::to_vec(&json!({ "token": token })).unwrap();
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

async fn page(t: &TestStore, person: &Person) -> LogPage {
    let reply = t.get(&format!("/v1/logs/{}", person.scid())).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    serde_json::from_value(reply.body).unwrap()
}

fn assert_error(reply: &Reply, status: StatusCode, error: &str) {
    assert_eq!(reply.status, status, "{}", reply.body);
    assert_eq!(reply.body["error"], error, "{}", reply.body);
}

fn assert_passes(reply: &Reply) {
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

fn sorted(mut keys: Vec<String>) -> Vec<String> {
    keys.sort();
    keys
}

fn voucher(key: &str) -> String {
    format!("did:key:{key}")
}

/// `identity-store <args> --db <the test store's file>`: its exit success and stdout.
fn run_cli(t: &TestStore, args: &[&str]) -> (bool, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_identity-store"))
        .args(args)
        .arg("--db")
        .arg(t.dir.path().join("store.sqlite"))
        .output()
        .expect("identity-store runs");
    (
        output.status.success(),
        String::from_utf8(output.stdout).unwrap(),
    )
}

#[tokio::test]
async fn a_note_of_the_old_fetched_key_still_passes_after_the_service_rotates_and_after_a_restart()
{
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let old = vouching_multikey();
    let alice = vouched(&t, &server, "alice").await;
    assert_passes(&ask_pass(&t, &alice).await);

    // The service rotates its key: the next note makes the store learn the new key.
    let new = server.rotate_key(ROTATED);
    let bob = vouched(&t, &server, "bob").await;
    assert_eq!(page(&t, &bob).await.note.unwrap().voucher, voucher(&new));
    assert_eq!(
        sorted(t.store.vouch_keys_known().unwrap()),
        sorted(vec![old.clone(), new.clone()])
    );
    // The old key's note still passes, and the new key's note passes.
    assert_passes(&ask_pass(&t, &alice).await);
    assert_passes(&ask_pass(&t, &bob).await);
    assert!(page(&t, &alice).await.vouched);

    // A note that still passes holds the slot: 409, and no token is spent on it.
    server.give("t-alice-2", "alice@example.org");
    let redeems = server.redeems();
    assert_error(
        &ask_note(&t, &alice, "t-alice-2").await,
        StatusCode::CONFLICT,
        "already-vouched",
    );
    assert_eq!(server.redeems(), redeems);

    // A restart keeps both learned keys: the store asks the service for nothing.
    server.fail(true);
    let t = t.restarted_with(TestStore::vouch_settings(&server.url()));
    assert_eq!(
        sorted(t.store.vouch_keys_known().unwrap()),
        sorted(vec![old, new])
    );
    assert_passes(&ask_pass(&t, &alice).await);
    assert_passes(&ask_pass(&t, &bob).await);
    assert!(page(&t, &alice).await.vouched);
}

#[tokio::test]
async fn vouch_keys_with_the_old_and_the_new_key_pass_both_and_without_the_old_a_fresh_note_replaces_its_note(
) {
    let server = VouchServer::start(NOTE_TIME).await;
    let old = vouching_multikey();
    let new = common::agent::multikey(&common::vouch::rotated_key(ROTATED));
    let both = Settings {
        vouch_keys: vec![old.clone(), new.clone()],
        ..TestStore::vouch_settings(&server.url())
    };
    let t = TestStore::with_settings(both);
    let alice = vouched(&t, &server, "alice").await;
    assert_eq!(server.rotate_key(ROTATED), new);
    let bob = vouched(&t, &server, "bob").await;
    assert_passes(&ask_pass(&t, &alice).await);
    assert_passes(&ask_pass(&t, &bob).await);
    // `VOUCH_KEYS` is the whole list: the store learned no key from the service.
    assert_eq!(t.count("vouch_keys"), 0);

    // The operator removes the old key: its note stops passing, the new key's note passes.
    let t = t.restarted_with(Settings {
        vouch_keys: vec![new.clone()],
        ..TestStore::vouch_settings(&server.url())
    });
    assert_error(
        &ask_pass(&t, &alice).await,
        StatusCode::FORBIDDEN,
        "not-vouched",
    );
    assert!(!page(&t, &alice).await.vouched);
    assert_passes(&ask_pass(&t, &bob).await);

    // Alice passes a new email check: the fresh note replaces the old one.
    server.give("t-alice-again", "alice@example.org");
    let redeems = server.redeems();
    let reply = ask_note(&t, &alice, "t-alice-again").await;
    assert_eq!(reply.status, StatusCode::CREATED, "{}", reply.body);
    assert_eq!(server.redeems(), redeems + 1);
    let note: VouchNote = serde_json::from_value(reply.body).unwrap();
    assert_eq!(note.voucher, voucher(&new));
    let read = page(&t, &alice).await;
    assert!(read.vouched);
    assert_eq!(read.note, Some(note));
    assert_eq!(t.count("notes"), 2);
    assert_passes(&ask_pass(&t, &alice).await);
    // The fresh note holds the slot again.
    server.give("t-alice-third", "alice@example.org");
    let redeems = server.redeems();
    assert_error(
        &ask_note(&t, &alice, "t-alice-third").await,
        StatusCode::CONFLICT,
        "already-vouched",
    );
    assert_eq!(server.redeems(), redeems);
}

#[tokio::test]
async fn a_forgotten_learned_key_ends_its_notes_in_the_running_store_and_a_fresh_note_replaces_one()
{
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let old = vouching_multikey();
    let alice = vouched(&t, &server, "alice").await;
    let new = server.rotate_key(ROTATED);
    let bob = vouched(&t, &server, "bob").await;

    // The operator lists the learned keys and drops the old one on the running store's file.
    let (listed, out) = run_cli(&t, &["vouch-keys"]);
    assert!(listed);
    assert_eq!(
        sorted(out.lines().map(String::from).collect()),
        sorted(vec![old.clone(), new.clone()])
    );
    // Anything but a multikey is refused, and changes nothing.
    for junk in ["junk", "did:key:junk", ""] {
        assert!(!run_cli(&t, &["forget-vouch-key", junk]).0);
    }
    let (_, out) = run_cli(&t, &["vouch-keys"]);
    assert_eq!(out.lines().count(), 2);
    // The form a note names its voucher in.
    assert!(run_cli(&t, &["forget-vouch-key", &voucher(&old)]).0);
    // A key the store no longer holds: the command still records it as forgotten.
    assert!(run_cli(&t, &["forget-vouch-key", &old]).0);
    let (_, out) = run_cli(&t, &["vouch-keys"]);
    assert_eq!(out.lines().collect::<Vec<_>>(), vec![new.as_str()]);

    // The running store reads the keys at every check: the old note stops passing at once.
    assert_error(
        &ask_pass(&t, &alice).await,
        StatusCode::FORBIDDEN,
        "not-vouched",
    );
    assert!(!page(&t, &alice).await.vouched);
    assert_passes(&ask_pass(&t, &bob).await);

    // A fresh note under the new key replaces the old one.
    server.give("t-alice-again", "alice@example.org");
    let reply = ask_note(&t, &alice, "t-alice-again").await;
    assert_eq!(reply.status, StatusCode::CREATED, "{}", reply.body);
    let read = page(&t, &alice).await;
    assert!(read.vouched);
    assert_eq!(read.note.unwrap().voucher, voucher(&new));
    assert_passes(&ask_pass(&t, &alice).await);
    assert_eq!(t.count("notes"), 2);
}

/// A forgotten key is never learned again: not even when the service answers it once more, as a
/// fetch that was in flight during the forget would.
#[tokio::test]
async fn a_forgotten_key_is_not_learned_again_when_the_service_answers_it() {
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let old = vouching_multikey();
    vouched(&t, &server, "alice").await;
    let new = server.rotate_key(ROTATED);
    vouched(&t, &server, "bob").await;
    assert!(run_cli(&t, &["forget-vouch-key", &old]).0);

    // The service signs under the old key again: the store fetches it, does not learn it, and
    // refuses the note.
    assert_eq!(server.rotate_key("test vouching key"), old);
    let carol = Person::new("carol");
    server.give("t-carol", "carol@example.org");
    let body = json!({
        "events": [serde_json::to_value(&carol.events[0]).unwrap()],
        "vouch": "t-carol",
    });
    let created = t
        .post(&format!("/v1/logs/{}/events", carol.scid()), &body)
        .await;
    assert_error(
        &created,
        StatusCode::SERVICE_UNAVAILABLE,
        "vouch-unavailable",
    );
    let (_, out) = run_cli(&t, &["vouch-keys"]);
    assert_eq!(out.lines().collect::<Vec<_>>(), vec![new.as_str()]);
}

/// The only learned key is forgotten while the service still answers it: the store fetches the
/// key, does not learn it, and so trusts no key. The note it signed gets no pass.
#[tokio::test]
async fn the_only_learned_key_forgotten_while_the_service_answers_it_gives_no_pass() {
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let old = vouching_multikey();
    let alice = vouched(&t, &server, "alice").await;
    assert_passes(&ask_pass(&t, &alice).await);
    assert!(run_cli(&t, &["forget-vouch-key", &old]).0);

    assert_error(
        &ask_pass(&t, &alice).await,
        StatusCode::FORBIDDEN,
        "not-vouched",
    );
    assert!(!page(&t, &alice).await.vouched);
    let (_, out) = run_cli(&t, &["vouch-keys"]);
    assert_eq!(out.trim(), "");
}

/// Two fresh notes for one log whose note no longer passes: both redeems reach the service,
/// and the transaction that stores the note lets only the first take the slot.
#[tokio::test]
async fn two_fresh_notes_at_once_store_one_and_the_other_is_409() {
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    let alice = vouched(&t, &server, "alice").await;
    let new = server.rotate_key(ROTATED);
    let t = t.restarted_with(Settings {
        vouch_keys: vec![new.clone()],
        ..TestStore::vouch_settings(&server.url())
    });
    server.give("t-a", "alice@example.org");
    server.give("t-b", "alice@example.org");
    server.hold();
    let redeems = server.redeems();
    let release = async {
        while server.redeems() < redeems + 2 {
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
        server.release();
    };
    let (a, b, ()) = tokio::join!(
        ask_note(&t, &alice, "t-a"),
        ask_note(&t, &alice, "t-b"),
        release
    );
    let mut statuses = [a.status, b.status];
    statuses.sort();
    assert_eq!(statuses, [StatusCode::CREATED, StatusCode::CONFLICT]);
    let conflict = if a.status == StatusCode::CONFLICT {
        &a
    } else {
        &b
    };
    assert_eq!(conflict.body["error"], "already-vouched");
    let stored = page(&t, &alice).await.note.unwrap();
    let created = if a.status == StatusCode::CREATED {
        &a
    } else {
        &b
    };
    assert_eq!(serde_json::to_value(&stored).unwrap(), created.body);
    assert_eq!(stored.voucher, voucher(&new));
}
