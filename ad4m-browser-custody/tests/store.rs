//! The browser custody against a real identity store, its router in process: the browser's
//! `Custody` over in-memory ports, a computer (`ViaStore` with its master key in a `MemoryVault`)
//! on the other side that makes the identity and shows the offer.

mod common;

use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::future::Future;
use std::rc::Rc;
use std::time::{SystemTime, UNIX_EPOCH};

use ad4m_browser_custody::custody::{ClaimProgress, StoreConfig};
use ad4m_browser_custody::ports::{Env, Sealer, Storage};
use ad4m_browser_custody::session::{SessionPurpose, SessionRequest};
use ad4m_browser_custody::{Custody, Error};
use ad4m_identity_client::flows::link::LinkFlow;
use ad4m_identity_client::{OsRandom, SystemClock};
use ad4m_identity_core::link::{OfferKind, OfferString};
use ad4m_identity_core::record::DeviceKind;
use ad4m_identity_core::{verify_signed, SESSION_DOMAIN};
use async_trait::async_trait;
use common::{
    computer, entry, make_identity, store_keys, world, Computer, RouterHttp, World, STORE_URL,
};

// ─── the browser's ports ────────────────────────────────────────────────────────────────

#[derive(Default)]
struct MemStorage {
    items: RefCell<HashMap<String, Vec<u8>>>,
    /// Refuse every write, as a full or blocked IndexedDB does.
    refuse: Cell<bool>,
}

#[async_trait(?Send)]
impl Storage for MemStorage {
    async fn get(&self, key: &str) -> Result<Option<Vec<u8>>, String> {
        Ok(self.items.borrow().get(key).cloned())
    }
    async fn put(&self, key: &str, value: Vec<u8>) -> Result<(), String> {
        if self.refuse.get() {
            return Err("QuotaExceededError".into());
        }
        self.items.borrow_mut().insert(key.into(), value);
        Ok(())
    }
}

/// Seals by XOR with a one-byte key and the label as a prefix: not secure, but the label is bound
/// and the plain seed is never what is stored.
struct XorSealer {
    key: u8,
}

#[async_trait(?Send)]
impl Sealer for XorSealer {
    async fn seal(&self, label: &str, plain: &[u8]) -> Result<Vec<u8>, String> {
        let mut out = label.as_bytes().to_vec();
        out.extend(plain.iter().map(|b| b ^ self.key));
        Ok(out)
    }
    async fn open(&self, label: &str, sealed: &[u8]) -> Result<Vec<u8>, String> {
        let body = sealed
            .strip_prefix(label.as_bytes())
            .ok_or("the sealed bytes carry another label")?;
        Ok(body.iter().map(|b| b ^ self.key).collect())
    }
}

/// The system time plus what `sleep_ms` was asked to pass: waits cost no real time.
#[derive(Default)]
struct TestEnv {
    slept_ms: Cell<u64>,
}

#[async_trait(?Send)]
impl Env for TestEnv {
    fn now_ms(&self) -> u64 {
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_millis() as u64
            + self.slept_ms.get()
    }
    async fn sleep_ms(&self, ms: u32) {
        self.slept_ms.set(self.slept_ms.get() + u64::from(ms));
    }
}

struct Browser {
    custody: Rc<Custody>,
    storage: Rc<MemStorage>,
    http: Rc<RouterHttp>,
    env: Rc<TestEnv>,
}

fn store_config() -> StoreConfig {
    StoreConfig {
        url: STORE_URL.into(),
        keys: store_keys(),
    }
}

async fn open_with(world: &World, storage: Rc<MemStorage>, sealer_key: u8) -> Browser {
    let http = RouterHttp::new(&world.router);
    let env = Rc::new(TestEnv::default());
    let custody = Custody::open(
        storage.clone(),
        Rc::new(XorSealer { key: sealer_key }),
        http.clone(),
        env.clone(),
        store_config(),
    )
    .await
    .unwrap();
    Browser {
        custody,
        storage,
        http,
        env,
    }
}

async fn browser(world: &World) -> Browser {
    open_with(world, Rc::new(MemStorage::default()), 0x5a).await
}

// ─── the computer ───────────────────────────────────────────────────────────────────────

/// The browser joins `did` through the computer's offer: the holder opens it, the browser claims
/// it, both show the match code, the holder confirms. Returns the code.
async fn join(computer: &Computer, browser: &Browser, did: &str, name: &str) -> String {
    let flow = LinkFlow::open(
        &computer.exec,
        &computer.vault,
        did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let joining = browser
        .custody
        .join(&flow.link(), Some("Chrome on Linux".into()))
        .await
        .unwrap();
    assert_eq!(joining.did, did);
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(claimed.match_code, joining.match_code);
    assert!(
        !claimed.can_keep_master,
        "a browser's claim says it cannot keep a master key"
    );
    assert!(!flow.may_keep(&claimed));
    assert_eq!(claimed.hint.as_deref(), Some("Chrome on Linux"));
    flow.confirm(&claimed, entry(name, DeviceKind::Browser), false)
        .await
        .unwrap();
    joining.match_code
}

fn scid_of(did: &str) -> String {
    ad4m_identity_core::scid_of(did).unwrap().to_string()
}

fn challenge() -> String {
    use base64::engine::general_purpose::URL_SAFE_NO_PAD;
    use base64::Engine;
    URL_SAFE_NO_PAD.encode([9u8; 32])
}

fn login() -> SessionRequest {
    SessionRequest {
        purpose: SessionPurpose::Login,
        executor: "did:key:z6MkExecutor".into(),
        url: "https://Node.Example:443/graphql".into(),
        challenge: challenge(),
        grant: None,
    }
}

// ─── the tests ──────────────────────────────────────────────────────────────────────────

#[test]
fn a_browser_makes_its_keys_once_and_keeps_them_sealed() {
    let w = world();
    w.on(async {
        let b = browser(&w).await;
        let none = b.custody.status();
        assert_eq!(none.keys, None);
        assert_eq!(none.protection, "none");

        let made = b.custody.create().await.unwrap();
        assert!(made.keys.sign.starts_with("z6Mk"), "{}", made.keys.sign);
        assert!(made.keys.enc.starts_with("z6LS"), "{}", made.keys.enc);
        assert_eq!(made.keys.did_key, format!("did:key:{}", made.keys.sign));
        assert_eq!(made.protection, "software");
        assert_eq!(
            b.custody.create().await.unwrap_err().code(),
            "KeysExist",
            "a key that has been made is never replaced"
        );

        // The file names the public keys and holds the seeds only as the sealer's output.
        let file = b.storage.items.borrow()["device-keys"].clone();
        let text = String::from_utf8(file).unwrap();
        assert!(text.contains(&made.keys.sign));
        assert!(text.contains("sealedSign"));
        assert!(!text.contains("identity"));

        // A page load later: the same keys, no new ones.
        let again = open_with(&w, b.storage.clone(), 0x5a).await;
        let status = again.custody.status();
        assert_eq!(status.keys, Some(made.keys.clone()));
        assert_eq!(status.protection, "software");
        assert_eq!(
            again.custody.create().await.unwrap_err().code(),
            "KeysExist"
        );
    });
}

#[test]
fn two_makes_at_once_make_one_key() {
    let w = world();
    w.on(async {
        let b = browser(&w).await;
        let (first, second) = futures_executor::block_on(async {
            futures_util_join(b.custody.create(), b.custody.create()).await
        });
        assert_eq!([first.is_ok(), second.is_ok()], [true, false]);
        assert_eq!(second.unwrap_err().code(), "KeysExist");
    });
}

/// Polls both futures to the end, alternately: the second starts while the first awaits.
async fn futures_util_join<A: Future, B: Future>(a: A, b: B) -> (A::Output, B::Output) {
    use std::pin::pin;
    use std::task::Poll;
    let mut a = pin!(a);
    let mut b = pin!(b);
    let (mut ra, mut rb) = (None, None);
    std::future::poll_fn(|cx| {
        if ra.is_none() {
            if let Poll::Ready(v) = a.as_mut().poll(cx) {
                ra = Some(v);
            }
        }
        if rb.is_none() {
            if let Poll::Ready(v) = b.as_mut().poll(cx) {
                rb = Some(v);
            }
        }
        if ra.is_some() && rb.is_some() {
            Poll::Ready(())
        } else {
            Poll::Pending
        }
    })
    .await;
    (ra.unwrap(), rb.unwrap())
}

#[test]
fn a_failed_write_makes_no_key() {
    let w = world();
    w.on(async {
        let b = browser(&w).await;
        b.storage.refuse.set(true);
        assert_eq!(b.custody.create().await.unwrap_err().code(), "Io");
        assert_eq!(b.custody.status().keys, None);
        b.storage.refuse.set(false);
        b.custody.create().await.unwrap();
    });
}

#[test]
fn a_browser_joins_by_offer_and_the_store_lists_its_key() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 42).await;
        let b = browser(&w).await;
        let keys = b.custody.create().await.unwrap().keys;

        // Before the join: nothing to wait for, no identity to show.
        assert_eq!(
            b.custody.wait_joined(Some(1)).await.unwrap_err(),
            Error::NoClaim
        );
        assert_eq!(
            b.custody.identity_status().await.unwrap_err(),
            Error::NoIdentity
        );
        assert_eq!(b.custody.devices().await.unwrap_err(), Error::NoIdentity);
        assert_eq!(
            b.custody.sign_session(&login()).unwrap_err(),
            Error::NoIdentity
        );

        let code = join(&laptop, &b, &did, "Chrome").await;
        let status = b.custody.status();
        assert_eq!(status.pending.as_ref().unwrap().match_code, code);
        assert_eq!(
            status.identity, None,
            "claimed, not joined until it is confirmed"
        );

        let progress = b.custody.wait_joined(Some(5)).await.unwrap();
        let ClaimProgress::Joined {
            did: joined,
            scid,
            seq,
        } = progress
        else {
            panic!("expected joined, got {progress:?}");
        };
        assert_eq!(joined, did);
        assert_eq!(scid, scid_of(&did));
        assert!(seq.is_some());

        let status = b.custody.status();
        assert_eq!(status.pending, None);
        assert_eq!(status.identity.as_ref().unwrap().did, did);
        let kept = String::from_utf8(b.storage.items.borrow()["device-keys"].clone()).unwrap();
        assert!(kept.contains("\"store\":\"http://store.test\""), "{kept}");

        // A later page load is still in the identity.
        let again = open_with(&w, b.storage.clone(), 0x5a).await;
        assert_eq!(again.custody.status().identity, status.identity);

        // The store's view of this browser.
        let view = b.custody.identity_status().await.unwrap();
        assert_eq!(view.did, did);
        assert_eq!(view.key_id.as_deref(), Some("d2"));
        assert_eq!(view.revoked, None);
        assert_eq!(view.master_index, None);
        assert!(!view.biometrics);
        assert_eq!(view.store, STORE_URL);
        assert!(view.head.is_some());
        assert_eq!(
            view.fingerprint.replace(' ', ""),
            keys.sign[keys.sign.len() - 8..]
        );

        // Joined: no second join, no second claim.
        assert_eq!(
            b.custody.join("coasys:offer:1:x", None).await.unwrap_err(),
            Error::AlreadyJoined { did: did.clone() }
        );

        let devices = b.custody.devices().await.unwrap();
        assert_eq!(devices.len(), 2);
        let me = devices.iter().find(|d| d.this_device).unwrap();
        assert_eq!(me.key_id, "d2");
        assert_eq!(me.name, "Chrome");
        assert_eq!(me.revoked_seq, None);
        assert_eq!(me.holds_master, "no");
        assert!(!me.may_keep_master);
        let laptop_device = devices.iter().find(|d| !d.this_device).unwrap();
        assert_eq!(laptop_device.name, "Laptop");
        assert_eq!(laptop_device.kind.as_deref(), Some("desktop-app"));
        assert_eq!(laptop_device.holds_master, "yes");
        assert_eq!(laptop_device.master_index, Some(0));
        assert!(laptop_device.may_keep_master);
    });
}

#[test]
fn a_signed_session_verifies_as_the_executor_checks_it() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 44).await;
        let b = browser(&w).await;
        let keys = b.custody.create().await.unwrap().keys;
        join(&laptop, &b, &did, "Chrome").await;
        b.custody.wait_joined(Some(5)).await.unwrap();

        let signed = b.custody.sign_session(&login()).unwrap();
        let json = serde_json::to_value(&signed).unwrap();
        let statement = &json["statement"];
        assert_eq!(statement["v"], 1);
        assert_eq!(statement["purpose"], "login");
        assert_eq!(statement["scid"], did.as_str());
        assert_eq!(statement["key"], keys.sign.as_str());
        assert_eq!(statement["executor"], "did:key:z6MkExecutor");
        assert_eq!(statement["audience"], "https://node.example");
        assert_eq!(statement["challenge"], challenge().as_str());
        assert_eq!(statement["client"], serde_json::json!({ "kind": "native" }));
        assert!(statement.get("grant").is_none());
        assert!(statement["issuedAt"].as_u64().unwrap() > 1_700_000_000);

        // As `key_login.rs` checks it: `verify_signed` over the statement under the key it names.
        let sig = signature_bytes(&signed.sig);
        assert!(verify_signed(
            SESSION_DOMAIN,
            &signed.statement,
            &keys.sign,
            &sig
        ));
        let mut tampered = json["statement"].clone();
        tampered["audience"] = "https://elsewhere.example".into();
        assert!(!verify_signed(SESSION_DOMAIN, &tampered, &keys.sign, &sig));

        // A renewal names its grant, a login none.
        let renew = SessionRequest {
            purpose: SessionPurpose::Renew,
            grant: Some("g1".into()),
            ..login()
        };
        let renewed = serde_json::to_value(b.custody.sign_session(&renew).unwrap()).unwrap();
        assert_eq!(renewed["statement"]["purpose"], "renew");
        assert_eq!(renewed["statement"]["grant"], "g1");
        let bad = [
            SessionRequest {
                grant: Some("g1".into()),
                ..login()
            },
            SessionRequest {
                purpose: SessionPurpose::Renew,
                ..login()
            },
            SessionRequest {
                challenge: "short".into(),
                ..login()
            },
            SessionRequest {
                executor: "node.example".into(),
                ..login()
            },
            SessionRequest {
                url: "https://faß.de/".into(),
                ..login()
            },
        ];
        for request in bad {
            assert_eq!(
                b.custody.sign_session(&request).unwrap_err().code(),
                "Invalid",
                "{request:?}"
            );
        }
    });
}

#[test]
fn the_devices_are_the_logs_until_the_holder_has_wrapped_the_record_to_this_browser() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 43).await;
        let b = browser(&w).await;
        b.custody.create().await.unwrap();

        // The holder adds the key to the log, and its write of the record to the store is lost.
        laptop.http.lose_record_writes.set(true);
        join(&laptop, &b, &did, "Chrome").await;
        b.custody.wait_joined(Some(5)).await.unwrap();
        let devices = b.custody.devices().await.unwrap();
        assert_eq!(devices.len(), 2);
        let me = devices.iter().find(|d| d.this_device).unwrap();
        assert_eq!((me.key_id.as_str(), me.name.as_str()), ("d2", "Device d2"));
        assert_eq!(me.holds_master, "no");
        assert!(devices.iter().all(|d| d.kind.is_none()));
    });
}

fn signature_bytes(proof: &str) -> Vec<u8> {
    bs58::decode(proof.strip_prefix('z').unwrap())
        .into_vec()
        .unwrap()
}

#[test]
fn the_origin_vectors_shared_with_the_phone_hold() {
    let file: serde_json::Value = serde_json::from_str(include_str!(
        "../../ad4m-phone-custody/tests/origin_vectors.json"
    ))
    .unwrap();
    let vectors = file["vectors"].as_array().unwrap();
    assert!(vectors.len() > 30);
    for v in vectors {
        let url = v["url"].as_str().unwrap();
        match v["origin"].as_str() {
            Some(origin) => assert_eq!(
                ad4m_browser_custody::session::origin_of(url).unwrap(),
                origin,
                "{url}"
            ),
            None => assert!(
                ad4m_browser_custody::session::origin_of(url).is_err(),
                "{url}"
            ),
        }
    }
}

#[test]
fn a_claim_on_an_offer_the_store_does_not_know_ends() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 45).await;
        let b = browser(&w).await;
        b.custody.create().await.unwrap();
        let offer = OfferString {
            store: STORE_URL.into(),
            scid: scid_of(&did),
            offer_id: bs58::encode([5u8; 16]).into_string(),
            s: bs58::encode([3u8; 32]).into_string(),
        };
        let joining = b.custody.join(&offer.encode(), None).await.unwrap();
        assert_eq!(
            joining.progress,
            ClaimProgress::Ended {
                reason: "not-found".into()
            }
        );
        assert_eq!(
            b.custody.status().pending,
            None,
            "an ended claim is dropped"
        );
        assert_eq!(b.custody.status().identity, None);
    });
}

#[test]
fn a_join_refuses_what_is_no_offer_and_needs_keys() {
    let w = world();
    w.on(async {
        let b = browser(&w).await;
        assert_eq!(
            b.custody
                .join("https://x.test/#nope", None)
                .await
                .unwrap_err(),
            Error::NoKeys
        );
        b.custody.create().await.unwrap();
        assert_eq!(
            b.custody
                .join("not an offer", None)
                .await
                .unwrap_err()
                .code(),
            "Invalid"
        );
        assert!(
            b.http.sent.borrow().is_empty(),
            "a bad link reaches no store"
        );
        assert_eq!(
            b.custody.cancel_join().await,
            Ok(()),
            "nothing pending is no error"
        );
    });
}

#[test]
fn a_claim_waits_until_the_holder_confirms_and_can_be_cancelled() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 46).await;
        let b = browser(&w).await;
        b.custody.create().await.unwrap();
        let flow = LinkFlow::open(
            &laptop.exec,
            &laptop.vault,
            &did,
            OfferKind::Device,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        let joining = b.custody.join(&flow.link(), None).await.unwrap();
        assert_eq!(
            joining.progress,
            ClaimProgress::Waiting {
                detail: "claimed".into()
            }
        );
        // The holder has not confirmed: the wait runs out and says so.
        let waited = b.custody.wait_joined(Some(1)).await.unwrap();
        assert!(
            matches!(waited, ClaimProgress::Waiting { .. }),
            "{waited:?}"
        );
        assert!(b.custody.status().pending.is_some());

        // The state route is asked with this browser's key and a hold of at most 8 seconds.
        let asked = b.http.sent.borrow().last().cloned().unwrap();
        assert_eq!(asked.0, "GET");
        assert!(asked.1.contains("/state?key=z6Mk"), "{}", asked.1);
        assert!(asked.1.ends_with("&wait=1"), "{}", asked.1);

        b.custody.cancel_join().await.unwrap();
        assert_eq!(b.custody.status().pending, None);
        assert_eq!(
            b.custody.wait_joined(Some(1)).await.unwrap_err(),
            Error::NoClaim
        );

        // The holder's claim was never confirmed: the offer stays at the store, and the browser
        // is in no identity.
        assert_eq!(b.custody.status().identity, None);
    });
}

#[test]
fn a_store_that_does_not_answer_leaves_the_claim_to_follow() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 47).await;
        let b = browser(&w).await;
        b.custody.create().await.unwrap();
        let flow = LinkFlow::open(
            &laptop.exec,
            &laptop.vault,
            &did,
            OfferKind::Device,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();

        // The post is lost: Unavailable, and the claim stays pending so it can be followed.
        b.http.offline.set(true);
        assert_eq!(
            b.custody.join(&flow.link(), None).await.unwrap_err().code(),
            "Unavailable"
        );
        assert!(b.custody.status().pending.is_some());

        // The wait rides out the offline store: it says waiting, and sleeps instead of spinning.
        let waited = b.custody.wait_joined(Some(2)).await.unwrap();
        let ClaimProgress::Waiting { detail } = waited else {
            panic!("expected waiting");
        };
        assert!(detail.contains("offline"), "{detail}");
        assert!(b.env.slept_ms.get() >= 1500, "{}", b.env.slept_ms.get());
    });
}

#[test]
fn a_sealer_that_cannot_open_the_seed_refuses_the_calls_that_need_it() {
    let w = world();
    w.on(async {
        let laptop = computer(&w, 1, STORE_URL);
        let did = make_identity(&laptop, 48).await;
        let b = browser(&w).await;
        let keys = b.custody.create().await.unwrap().keys;
        join(&laptop, &b, &did, "Chrome").await;
        b.custody.wait_joined(Some(5)).await.unwrap();

        // The sealing key changed (a cleared profile, another browser's copy of the file).
        let other = open_with(&w, b.storage.clone(), 0x11).await;
        let status = other.custody.status();
        assert_eq!(status.keys, Some(keys), "the public keys are still shown");
        assert_eq!(
            other.custody.sign_session(&login()).unwrap_err(),
            Error::Mismatch
        );
        assert_eq!(other.custody.devices().await.unwrap_err(), Error::Mismatch);
    });
}

#[test]
fn a_damaged_key_file_is_named() {
    let w = world();
    w.on(async {
        let storage = Rc::new(MemStorage::default());
        storage
            .items
            .borrow_mut()
            .insert("device-keys".into(), b"{ not json".to_vec());
        let opened = Custody::open(
            storage,
            Rc::new(XorSealer { key: 1 }),
            RouterHttp::new(&w.router),
            Rc::new(TestEnv::default()),
            store_config(),
        )
        .await;
        assert_eq!(opened.err().unwrap().code(), "Damaged");
    });
}
