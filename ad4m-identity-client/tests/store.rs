//! The real flows through `ViaExecutor<ViaStore>`: the phone's transport against a real
//! `identity-store` router in process, the way `tests/flows.rs` drives them through a test
//! executor. Both sides are `ViaStore` devices here — the "holder" is a phone too — so every
//! signed store call is checked end to end: the device key signs `X-Coasys-Request` and the
//! pre-join auth, `SoftEncKey` opens inbox messages and unwraps record keys, and `RouterHttp`
//! is the `HttpClient` a phone's surface implements.
#![cfg(not(target_arch = "wasm32"))]

use ad4m_hash_chain::{Head, Multikey};
use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::flows::link::LinkFlow;
use ad4m_identity_client::flows::master::{refresh_master, remove_master, take_master, Refreshed};
use ad4m_identity_client::flows::requests::{answer, ask_for_master, check_poster, Answered};
use ad4m_identity_client::flows::revoke::revoke;
use ad4m_identity_client::flows::rotate::rotate;
use ad4m_identity_client::flows::unlink::{unlink_key, unlink_self};
use ad4m_identity_client::record::{self, Change};
use ad4m_identity_client::store::{
    Checkpoint, CheckpointError, HttpClient, HttpError, HttpRequest, HttpResponse, LogCheckpoints,
    MemoryCheckpoints, StoreEndpoint, ViaStore,
};
use ad4m_identity_client::{
    ClientError, Clock, EncKey, EncOpenError, ExecutorRpc, MemoryVault, OsRandom, Random, RpcError,
    Secret, SoftEncKey, SystemClock, Vault, ViaExecutor,
};
use ad4m_identity_core::inbox::{
    pre_address, seal, InboxAddress, InboxError, InboxPayload, MASTER_TTL_S,
};
use ad4m_identity_core::link::{match_code, DeviceString, OfferKind, CONFIRM_GRACE_S, OFFER_TTL_S};
use ad4m_identity_core::record::{
    DeviceEntry, DeviceKind, HoldsMaster, RecordError, RecordReceipt, RECORD_KEY_LEN,
};
use ad4m_identity_core::{event_hash, words};
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request;
use axum::Router;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use base64::Engine;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::{router, system_clock, Settings, Store, StoreKey};
use rand_core::OsRng;
use serde_json::{json, Value};
use std::cell::{Cell, RefCell};
use std::future::Future;
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::sync::oneshot;
use tower::ServiceExt;

const STORE_URL: &str = "http://store.test";
const STORE_SECRET: [u8; 32] = [7; 32];

/// The test `HttpClient`: the store's router, in process.
struct RouterHttp {
    router: Router,
}

#[async_trait(?Send)]
impl HttpClient for RouterHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let mut builder = Request::builder()
            .method(request.method.as_str())
            .uri(request.url.as_str());
        for (name, value) in request.headers {
            builder = builder.header(name, value);
        }
        let response = self
            .router
            .clone()
            .oneshot(builder.body(Body::from(request.body)).unwrap())
            .await
            .map_err(|e| HttpError(e.to_string()))?;
        let status = response.status().as_u16();
        let headers = response
            .headers()
            .iter()
            .map(|(k, v)| (k.to_string(), v.to_str().unwrap_or_default().to_string()))
            .collect();
        let body = response
            .into_body()
            .collect()
            .await
            .map_err(|e| HttpError(e.to_string()))?
            .to_bytes()
            .to_vec();
        Ok(HttpResponse {
            status,
            headers,
            body,
        })
    }
}

/// A store router on a temp SQLite file (as `flows.rs`'s `TestStore`).
fn store() -> (Router, tempfile::TempDir) {
    store_with(Settings::default())
}

/// [`store`] with `settings` on top of the test's proof-of-work and burst values.
fn store_with(settings: Settings) -> (Router, tempfile::TempDir) {
    let dir = tempfile::tempdir().unwrap();
    let db = Db::open(dir.path().join("store.sqlite")).unwrap();
    let store = Store::new(
        db,
        StoreKey::from_secret(STORE_SECRET),
        system_clock(),
        Settings {
            pow_bits: 8,
            identity_burst: 100,
            ..settings
        },
    );
    (router(store), dir)
}

/// The store key's multikey, for `StoreEndpoint::keys`.
fn store_keys() -> Vec<String> {
    let did = StoreKey::from_secret(STORE_SECRET).did();
    vec![did.strip_prefix("did:key:").unwrap().to_string()]
}

/// A phone on the store: `seed` makes its Ed25519 device key and its `enc` (as an executor's
/// wallet derives both from one secret).
fn phone(router: &Router, seed: u8, identity: Option<String>) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(ViaStore::new(
        Box::new(RouterHttp {
            router: router.clone(),
        }),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: store_keys(),
        },
        identity,
    ))
}

/// An `EncKey` over `SoftEncKey` that answers `Unavailable` while `lock` is set — a keystore
/// that cannot open right now (an Android Keystore error, a locked key, an I/O failure).
struct LockableEncKey {
    inner: SoftEncKey,
    lock: Arc<AtomicBool>,
}

impl EncKey for LockableEncKey {
    fn enc(&self) -> Multikey {
        self.inner.enc()
    }

    fn open(
        &self,
        address: &InboxAddress,
        r: Option<&str>,
        sealed: &str,
    ) -> Result<InboxPayload, EncOpenError<InboxError>> {
        if self.lock.load(Ordering::Relaxed) {
            return Err(EncOpenError::Unavailable("the keystore is locked".into()));
        }
        self.inner.open(address, r, sealed)
    }

    fn unwrap_record_key(
        &self,
        scid: &str,
        wrapped: &str,
    ) -> Result<Secret<[u8; RECORD_KEY_LEN]>, EncOpenError<RecordError>> {
        if self.lock.load(Ordering::Relaxed) {
            return Err(EncOpenError::Unavailable("the keystore is locked".into()));
        }
        self.inner.unwrap_record_key(scid, wrapped)
    }
}

/// A phone whose `enc` the test locks and unlocks on demand.
fn lockable_phone(router: &Router, seed: u8, lock: Arc<AtomicBool>) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = LockableEncKey {
        inner: SoftEncKey::from_ed25519(&key),
        lock,
    };
    ViaExecutor::new(ViaStore::new(
        Box::new(RouterHttp {
            router: router.clone(),
        }),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: store_keys(),
        },
        None,
    ))
}

/// `identity.status` of a `ViaStore` executor.
async fn status(e: &ViaExecutor<ViaStore>) -> Value {
    e.rpc().call("identity.status", json!({})).await.unwrap()
}

/// `identity.claimOffer` on the joining phone.
async fn claim(e: &ViaExecutor<ViaStore>, offer: &str, hint: Option<&str>) -> Value {
    e.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": offer, "hint": hint, "canKeepMaster": true }),
        )
        .await
        .unwrap()
}

/// `identity.joinStatus` on the joining phone.
async fn join_status(e: &ViaExecutor<ViaStore>, offer_id: &Value) -> Value {
    e.rpc()
        .call("identity.joinStatus", json!({ "offerId": offer_id }))
        .await
        .unwrap()
}

/// `identity.inbox` on the phone: the waiting messages, by `id` and `kind` (with `did`,
/// `offerId` and `matchCode` when a ticket was claimed).
async fn inbox(e: &ViaExecutor<ViaStore>) -> Vec<Value> {
    e.rpc()
        .call("identity.inbox", json!({}))
        .await
        .unwrap()
        .as_array()
        .unwrap()
        .clone()
}

/// A `DeviceEntry` for a linked device, as `flows.rs` builds one.
fn entry(name: &str, kind: DeviceKind) -> DeviceEntry {
    DeviceEntry {
        name: name.to_string(),
        kind,
        place: None,
        address: None,
        runs_executor: false,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    }
}

fn this_phone() -> DeviceEntry {
    entry("My phone", DeviceKind::PhoneApp)
}

/// A `create` flow over fixed words, at the confirmed step.
fn confirmed(entropy: u8) -> CreateFlow {
    let (mut flow, screen) = CreateFlow::from_words(words::from_entropy(&[entropy; 16]));
    let list = shown(screen);
    let CreateScreen::ConfirmWords { positions } = flow.words_written(&OsRandom).unwrap() else {
        panic!("expected the confirm screen");
    };
    flow.confirm([&list[positions[0] - 1], &list[positions[1] - 1]])
        .unwrap();
    flow
}

fn shown(screen: CreateScreen) -> Vec<String> {
    match screen {
        CreateScreen::ShowWords(secret) => secret.expose().clone(),
        _ => panic!("expected the words"),
    }
}

/// `create` on a `ViaStore` executor; answers the identity.
async fn create(executor: &ViaExecutor<ViaStore>, vault: &MemoryVault, entropy: u8) -> String {
    confirmed(entropy)
        .finish(executor, vault, this_phone(), &SystemClock, &OsRandom)
        .await
        .unwrap()
        .did
}

// The vouching token of `finish` is the one the store gets with event #0: a store that requires
// vouching refuses a create without one (`vouch-required`), and one with a token reaches the
// redeem, which has no vouching service here (`503 vouch-unavailable`). A retry that finds the
// incept kept sends no token.
#[tokio::test]
async fn a_create_sends_its_vouching_token_with_event_zero() {
    let (router, _dir) = store_with(Settings {
        vouch_required: true,
        ..Settings::default()
    });
    let phone = phone(&router, 1, None);
    let vault = MemoryVault::new();

    let without = confirmed(60)
        .finish(&phone, &vault, this_phone(), &SystemClock, &OsRandom)
        .await
        .expect_err("a store that requires vouching admits no log without a token");
    assert!(
        matches!(&without, ClientError::Rpc(e) if e.message.contains("vouch-required")),
        "{without:?}"
    );

    // A vault of its own: the first try kept its incept, which a retry publishes without a token.
    let mut flow = confirmed(60);
    flow.vouched_by("a-token");
    let with = flow
        .finish(
            &phone,
            &MemoryVault::new(),
            this_phone(),
            &SystemClock,
            &OsRandom,
        )
        .await
        .expect_err("the token reaches the store, which has no vouching service to redeem it");
    assert!(
        matches!(&with, ClientError::Rpc(e) if e.code == 503 && e.message.contains("vouch-unavailable")),
        "{with:?}"
    );
}

// A create with no vouching token solves the proof of work of `GET /v1/pow` and sends it with
// event #0: the store admits no new log without one (`pow-required`).
#[tokio::test]
async fn a_create_with_no_token_carries_a_proof_of_work() {
    let (router, _dir) = store();
    let phone = phone(&router, 1, None);
    let did = create(&phone, &MemoryVault::new(), 60).await;
    let page = RouterHttp {
        router: router.clone(),
    }
    .send(HttpRequest {
        method: "GET".into(),
        url: format!("{STORE_URL}/v1/logs/{}", did.rsplit(':').next().unwrap()),
        headers: Vec::new(),
        body: Vec::new(),
    })
    .await
    .unwrap();
    assert_eq!(page.status, 200);
}

/// A store that asks for more bits than a device solves, and requires a vouching token or not.
fn costly_store(vouch_required: bool) -> (Router, tempfile::TempDir) {
    let dir = tempfile::tempdir().unwrap();
    let store = Store::new(
        Db::open(dir.path().join("store.sqlite")).unwrap(),
        StoreKey::from_secret(STORE_SECRET),
        system_clock(),
        Settings {
            pow_bits: ad4m_identity_core::pow::MAX_SOLVE_BITS + 1,
            vouch_required,
            ..Settings::default()
        },
    );
    (router(store), dir)
}

// A proof-only store that asks for more bits than a device solves: the device does not solve
// (the test would not end), the append goes without a proof, and the store's own
// `pow-required` is the refusal. No log is made.
#[tokio::test]
async fn a_proof_only_store_that_asks_for_too_many_bits_refuses_the_append_without_a_solve() {
    let (router, _dir) = costly_store(false);
    let phone = phone(&router, 1, None);
    let vault = MemoryVault::new();
    let refused = confirmed(60)
        .finish(&phone, &vault, this_phone(), &SystemClock, &OsRandom)
        .await
        .expect_err("a proof this costly is not solved");
    assert!(
        matches!(&refused, ClientError::Rpc(e) if e.code == 400 && e.message == "invalid: pow-required"),
        "{refused:?}"
    );
    assert_eq!(
        vault.pending_incepts().unwrap().len(),
        1,
        "the incept is kept"
    );
}

// A store that requires a vouching token asks for no work, whatever its bits: a fresh create
// is answered `vouch-required` (which custody turns into the email check), not refused for
// its difficulty, and the resume of the kept incept with a token sends the token and no proof
// (the store reaches the redeem; this store has no vouching service).
#[tokio::test]
async fn a_vouch_required_store_with_costly_bits_asks_for_a_token_not_for_work() {
    let (router, _dir) = costly_store(true);
    let phone = phone(&router, 1, None);
    let vault = MemoryVault::new();
    let fresh = confirmed(60)
        .finish(&phone, &vault, this_phone(), &SystemClock, &OsRandom)
        .await
        .expect_err("a new log needs a token");
    assert!(
        matches!(&fresh, ClientError::Rpc(e) if e.code == 400 && e.message.starts_with("invalid: vouch-required")),
        "{fresh:?}"
    );
    assert_eq!(
        vault.pending_incepts().unwrap().len(),
        1,
        "the incept is kept"
    );

    let resumed = ad4m_identity_client::flows::create::resume(&phone, &vault, Some("a-token"))
        .await
        .expect_err("the token reaches the store, which has no vouching service to redeem it");
    assert!(
        matches!(&resumed, ClientError::Rpc(e) if e.code == 503 && e.message.contains("vouch-unavailable")),
        "{resumed:?}"
    );
}

// The DID is known from the confirmed words and the executor's keys, before anything is
// published: the one the vouching service binds its token to is the one `finish` makes.
#[tokio::test]
async fn a_confirmed_flow_names_the_did_finish_makes() {
    let (router, _dir) = store();
    let phone = phone(&router, 1, None);
    let flow = confirmed(62);
    let before = flow
        .new_did(&phone.status().await.unwrap())
        .expect("the words are confirmed");
    let made = create(&phone, &MemoryVault::new(), 62).await;
    assert_eq!(before, made);
}

/// The SCID of a `did:scid` DID.
fn scid(did: &str) -> &str {
    ad4m_identity_core::scid_of(did).unwrap()
}

/// `identity.acceptJoin`: the person on the phone accepts the claim of `offer_id`.
async fn accept(e: &ViaExecutor<ViaStore>, offer_id: &Value) {
    e.accept_join(offer_id.as_str().unwrap()).await.unwrap();
}

/// A device offer of identity `did`, opened by `holder`.
async fn open_offer<'a>(
    holder: &'a ViaExecutor<ViaStore>,
    vault: &'a MemoryVault,
    did: &str,
    random: &'a dyn Random,
) -> LinkFlow<'a, ViaStore> {
    LinkFlow::open(
        holder,
        vault,
        did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        random,
    )
    .await
    .unwrap()
}

/// The holder confirms the claim that waits on `flow`: its log lists the claimer's key.
async fn confirm(flow: &LinkFlow<'_, ViaStore>) {
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, this_phone(), false).await.unwrap();
}

/// The phone is a device of nothing: no `did` in its status, no binding.
async fn assert_unbound(e: &ViaExecutor<ViaStore>) {
    let status = status(e).await;
    assert!(status["did"].is_null(), "the phone joined: {status}");
    assert_eq!(e.rpc().identity(), None);
}

// A claim binds nothing on its own, even once the identity that made the offer lists the
// phone's key: `joinStatus` and `status` bind it only after `identity.acceptJoin`.
#[tokio::test]
async fn a_phone_binds_no_identity_before_the_person_accepts() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 101).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;

    let phone_rpc = phone(&router, 2, None);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    confirm(&flow).await;

    let join = join_status(&phone_rpc, &claimed["offerId"]).await;
    assert_eq!(join["state"], json!("awaiting-accept"), "{join}");
    assert!(join["keyId"].is_null(), "{join}");
    assert_unbound(&phone_rpc).await;
    assert!(take_master(&phone_rpc, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_none());
    assert_unbound(&phone_rpc).await;
    assert_eq!(claimed["needsAccept"], json!(true), "{claimed}");

    // The accept is what binds.
    accept(&phone_rpc, &claimed["offerId"]).await;
    assert_eq!(status(&phone_rpc).await["did"], json!(did));
    assert_eq!(phone_rpc.rpc().identity().as_deref(), Some(scid(&did)));
    let join = join_status(&phone_rpc, &claimed["offerId"]).await;
    assert_eq!(join["state"], json!("spent"), "{join}");
    assert_eq!(join["keyId"], json!("d2"), "{join}");
}

// Whoever sees the phone's device string can deliver a ticket first. That claim is only held,
// and the phone goes on reading its pre-join inbox, so the person's own ticket still arrives
// and is the one they accept.
#[tokio::test]
async fn a_ticket_of_another_identity_delivered_first_does_not_block_the_persons_link() {
    let (router, _dir) = store();
    let attacker = phone(&router, 1, None);
    let attacker_vault = MemoryVault::new();
    let attacker_did = create(&attacker, &attacker_vault, 102).await;
    let person = phone(&router, 2, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 103).await;

    let phone_rpc = phone(&router, 3, None);
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();

    LinkFlow::scan(
        &attacker,
        &attacker_vault,
        &attacker_did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let first = inbox(&phone_rpc).await;
    assert_eq!(first.len(), 1);
    assert_eq!(first[0]["did"], json!(attacker_did));
    assert_unbound(&phone_rpc).await;

    let flow = LinkFlow::scan(
        &person,
        &person_vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let second = inbox(&phone_rpc).await;
    assert_eq!(second.len(), 1, "the person's ticket was not read");
    assert_eq!(second[0]["did"], json!(did));
    assert_eq!(second[0]["needsAccept"], json!(true), "{second:?}");

    accept(&phone_rpc, &second[0]["offerId"]).await;
    confirm(&flow).await;
    let join = join_status(&phone_rpc, &second[0]["offerId"]).await;
    assert_eq!(join["state"], json!("spent"), "{join}");
    assert_eq!(status(&phone_rpc).await["did"], json!(did));
}

// A claim made after an accept replaces nothing: it is held, and the accepted identity stays
// the only one that can bind, even when the later offer's holder confirms.
#[tokio::test]
async fn a_later_claim_does_not_replace_an_accepted_one() {
    let (router, _dir) = store();
    let person = phone(&router, 1, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 104).await;
    let other = phone(&router, 2, None);
    let other_vault = MemoryVault::new();
    let other_did = create(&other, &other_vault, 105).await;

    let theirs = open_offer(&person, &person_vault, &did, &OsRandom).await;
    let later = open_offer(&other, &other_vault, &other_did, &OsRandom).await;
    let phone_rpc = phone(&router, 3, None);
    let accepted = claim(&phone_rpc, &theirs.offer_string(), None).await;
    accept(&phone_rpc, &accepted["offerId"]).await;
    let pending = claim(&phone_rpc, &later.offer_string(), None).await;
    assert_eq!(pending["needsAccept"], json!(true), "{pending}");

    confirm(&later).await;
    let join = join_status(&phone_rpc, &pending["offerId"]).await;
    assert_eq!(join["state"], json!("awaiting-accept"), "{join}");
    assert_unbound(&phone_rpc).await;
    // The accepted claim is still held.
    let join = join_status(&phone_rpc, &accepted["offerId"]).await;
    assert_eq!(join["state"], json!("claimed"), "{join}");
}

// Once the phone is bound, no other claim is accepted and the bound one is not cancelled.
#[tokio::test]
async fn a_bound_phone_accepts_no_second_claim_and_cancels_no_join() {
    let (router, _dir) = store();
    let person = phone(&router, 1, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 106).await;
    let other = phone(&router, 2, None);
    let other_vault = MemoryVault::new();
    let other_did = create(&other, &other_vault, 107).await;

    let theirs = open_offer(&person, &person_vault, &did, &OsRandom).await;
    let second = open_offer(&other, &other_vault, &other_did, &OsRandom).await;
    let phone_rpc = phone(&router, 3, None);
    let accepted = claim(&phone_rpc, &theirs.offer_string(), None).await;
    let pending = claim(&phone_rpc, &second.offer_string(), None).await;
    accept(&phone_rpc, &accepted["offerId"]).await;
    // The accept dropped the claim the person did not pick.
    let gone = phone_rpc
        .rpc()
        .call(
            "identity.joinStatus",
            json!({ "offerId": pending["offerId"] }),
        )
        .await
        .unwrap_err();
    assert_eq!(gone.code, 404, "{gone}");
    let pending = claim(&phone_rpc, &second.offer_string(), None).await;
    confirm(&theirs).await;

    let refused = phone_rpc
        .rpc()
        .call(
            "identity.acceptJoin",
            json!({ "offerId": pending["offerId"] }),
        )
        .await
        .unwrap_err();
    assert_eq!(refused.code, 409, "{refused}");
    assert!(refused.message.starts_with("already-linked"), "{refused}");
    let refused = phone_rpc
        .rpc()
        .call(
            "identity.cancelJoin",
            json!({ "offerId": accepted["offerId"] }),
        )
        .await
        .unwrap_err();
    assert_eq!(refused.code, 409, "{refused}");
    assert!(refused.message.starts_with("already-joined"), "{refused}");
    assert_eq!(status(&phone_rpc).await["did"], json!(did));
}

// A cancelled claim never binds: it is forgotten, so a later confirm changes nothing.
#[tokio::test]
async fn a_cancelled_claim_never_binds() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 108).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;

    let phone_rpc = phone(&router, 2, None);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    phone_rpc
        .cancel_join(claimed["offerId"].as_str().unwrap())
        .await
        .unwrap();
    confirm(&flow).await;

    assert_unbound(&phone_rpc).await;
    let params = json!({ "offerId": claimed["offerId"] });
    for method in ["identity.joinStatus", "identity.acceptJoin"] {
        let refused = phone_rpc
            .rpc()
            .call(method, params.clone())
            .await
            .unwrap_err();
        assert_eq!(refused.code, 404, "{method}: {refused}");
    }
}

/// Holds one request until the test releases it, so another call can land while a call of the
/// phone waits for the store.
#[derive(Default)]
struct Gate(RefCell<Option<Held>>);

struct Held {
    url_part: &'static str,
    reached: oneshot::Sender<()>,
    release: oneshot::Receiver<()>,
}

impl Gate {
    /// Holds the next request whose URL has `url_part`: `(reached, release)`. The store gets
    /// it after the release. `reached` fails the test when no such request comes.
    fn hold(&self, url_part: &'static str) -> (impl Future<Output = ()>, oneshot::Sender<()>) {
        let (reached, on_reached) = oneshot::channel();
        let (release, on_release) = oneshot::channel();
        *self.0.borrow_mut() = Some(Held {
            url_part,
            reached,
            release: on_release,
        });
        let reached = async move {
            tokio::time::timeout(Duration::from_secs(60), on_reached)
                .await
                .unwrap_or_else(|_| panic!("no request for {url_part} reached the gate"))
                .unwrap();
        };
        (reached, release)
    }
}

struct GateHttp {
    inner: RouterHttp,
    gate: Rc<Gate>,
}

#[async_trait(?Send)]
impl HttpClient for GateHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let held = {
            let mut slot = self.gate.0.borrow_mut();
            match slot.as_ref() {
                Some(held) if request.url.contains(held.url_part) => slot.take(),
                _ => None,
            }
        };
        if let Some(held) = held {
            held.reached.send(()).unwrap();
            held.release.await.unwrap();
        }
        self.inner.send(request).await
    }
}

/// A clock the test moves.
#[derive(Clone)]
struct TestClock(Rc<Cell<u64>>);

impl Clock for TestClock {
    fn now(&self) -> u64 {
        self.0.get()
    }
}

/// A phone over the `http` and `clock` the test supplies.
fn phone_with_clock(
    http: Box<dyn HttpClient>,
    clock: Box<dyn Clock>,
    seed: u8,
) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(ViaStore::new(
        http,
        Box::new(key),
        Box::new(enc),
        clock,
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: store_keys(),
        },
        None,
    ))
}

/// A phone whose requests the test can hold.
fn gated_phone(router: &Router, seed: u8) -> (ViaExecutor<ViaStore>, Rc<Gate>) {
    let gate = Rc::new(Gate::default());
    let http = GateHttp {
        inner: RouterHttp {
            router: router.clone(),
        },
        gate: gate.clone(),
    };
    (
        phone_with_clock(Box::new(http), Box::new(SystemClock), seed),
        gate,
    )
}

/// `identity.cancelJoin` on the phone.
async fn cancel(e: &ViaExecutor<ViaStore>, offer_id: &Value) {
    e.cancel_join(offer_id.as_str().unwrap()).await.unwrap();
}

/// The phone holds no claim under `offer_id`: neither call knows it.
async fn assert_no_claim(e: &ViaExecutor<ViaStore>, offer_id: &Value) {
    for method in ["identity.joinStatus", "identity.acceptJoin"] {
        let refused = e
            .rpc()
            .call(method, json!({ "offerId": offer_id }))
            .await
            .unwrap_err();
        assert_eq!(refused.code, 404, "{method}: {refused}");
    }
}

// A call that reads the log for an accepted claim decides on the claim as it is after the read:
// one cancelled meanwhile binds nothing, even though the log then lists the key.
#[tokio::test]
async fn a_claim_cancelled_during_the_log_read_does_not_bind() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 140).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    let (phone_rpc, gate) = gated_phone(&router, 2);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;

    let (reached, release) = gate.hold("/v1/logs/");
    let (answer, ()) = tokio::join!(status(&phone_rpc), async {
        reached.await;
        cancel(&phone_rpc, &claimed["offerId"]).await;
        confirm(&flow).await;
        release.send(()).unwrap();
    });

    assert!(answer["did"].is_null(), "the phone joined: {answer}");
    assert_eq!(phone_rpc.rpc().identity(), None);
}

// `joinStatus` answers for the claim as it is after its reads: one cancelled meanwhile is not
// reported and does not bind.
#[tokio::test]
async fn a_claim_cancelled_during_join_status_is_not_answered_as_joined() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 141).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    let (phone_rpc, gate) = gated_phone(&router, 2);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;

    let (reached, release) = gate.hold("/state?key=");
    let (answer, ()) = tokio::join!(
        phone_rpc.rpc().call(
            "identity.joinStatus",
            json!({ "offerId": claimed["offerId"] })
        ),
        async {
            reached.await;
            cancel(&phone_rpc, &claimed["offerId"]).await;
            confirm(&flow).await;
            release.send(()).unwrap();
        }
    );

    assert_eq!(phone_rpc.rpc().identity(), None);
    let refused = answer.unwrap_err();
    assert_eq!(refused.code, 404, "{refused}");
}

// An accept that waits for the log of an earlier accepted claim does not bring back a claim
// cancelled meanwhile.
#[tokio::test]
async fn a_claim_cancelled_during_its_accept_stays_cancelled() {
    let (router, _dir) = store();
    let person = phone(&router, 1, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 143).await;
    let other = phone(&router, 2, None);
    let other_vault = MemoryVault::new();
    let other_did = create(&other, &other_vault, 144).await;
    let first = open_offer(&person, &person_vault, &did, &OsRandom).await;
    let second = open_offer(&other, &other_vault, &other_did, &OsRandom).await;
    let (phone_rpc, gate) = gated_phone(&router, 3);
    let earlier = claim(&phone_rpc, &first.offer_string(), None).await;
    accept(&phone_rpc, &earlier["offerId"]).await;
    let later = claim(&phone_rpc, &second.offer_string(), None).await;

    let (reached, release) = gate.hold("/v1/logs/");
    let (accepted, ()) = tokio::join!(
        phone_rpc.accept_join(later["offerId"].as_str().unwrap()),
        async {
            reached.await;
            cancel(&phone_rpc, &later["offerId"]).await;
            release.send(()).unwrap();
        }
    );

    assert!(accepted.is_err(), "a cancelled claim was accepted");
    confirm(&second).await;
    assert_unbound(&phone_rpc).await;
    assert_no_claim(&phone_rpc, &later["offerId"]).await;
}

// An accept is for the claim the person saw: one cancelled and made again while the accept
// waited is another claim, which nobody accepted.
#[tokio::test]
async fn an_accept_does_not_reach_a_claim_made_again_while_it_waited() {
    let (router, _dir) = store();
    let person = phone(&router, 1, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 147).await;
    let other = phone(&router, 2, None);
    let other_vault = MemoryVault::new();
    let other_did = create(&other, &other_vault, 148).await;
    let first = open_offer(&person, &person_vault, &did, &OsRandom).await;
    let second = open_offer(&other, &other_vault, &other_did, &OsRandom).await;
    let (phone_rpc, gate) = gated_phone(&router, 3);
    let earlier = claim(&phone_rpc, &first.offer_string(), None).await;
    accept(&phone_rpc, &earlier["offerId"]).await;
    let later = claim(&phone_rpc, &second.offer_string(), None).await;

    let (reached, release) = gate.hold("/v1/logs/");
    let (accepted, ()) = tokio::join!(
        phone_rpc.accept_join(later["offerId"].as_str().unwrap()),
        async {
            reached.await;
            cancel(&phone_rpc, &later["offerId"]).await;
            let again = claim(&phone_rpc, &second.offer_string(), None).await;
            assert_eq!(again["needsAccept"], true, "{again}");
            release.send(()).unwrap();
        }
    );

    assert!(accepted.is_err(), "the new claim was accepted");
    confirm(&second).await;
    assert_unbound(&phone_rpc).await;
    let answer = phone_rpc
        .rpc()
        .call(
            "identity.joinStatus",
            json!({ "offerId": later["offerId"] }),
        )
        .await
        .unwrap();
    assert_eq!(answer["state"], "awaiting-accept", "{answer}");
}

// A claim nobody accepted is dropped once the store can no longer take its offer's `add`; an
// accepted one stays.
#[tokio::test]
async fn a_held_claim_expires_with_its_offer_and_an_accepted_one_does_not() {
    let (router, _dir) = store();
    let person = phone(&router, 1, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 145).await;
    let other = phone(&router, 2, None);
    let other_vault = MemoryVault::new();
    let other_did = create(&other, &other_vault, 146).await;
    let theirs = open_offer(&person, &person_vault, &did, &OsRandom).await;
    let unanswered = open_offer(&other, &other_vault, &other_did, &OsRandom).await;

    let start = SystemClock.now();
    let clock = TestClock(Rc::new(Cell::new(start)));
    let http = RouterHttp {
        router: router.clone(),
    };
    let phone_rpc = phone_with_clock(Box::new(http), Box::new(clock.clone()), 3);
    let held = claim(&phone_rpc, &unanswered.offer_string(), None).await;
    clock.0.set(start + OFFER_TTL_S + CONFIRM_GRACE_S - 1);
    let join = join_status(&phone_rpc, &held["offerId"]).await;
    assert_eq!(join["state"], json!("awaiting-accept"), "{join}");
    clock.0.set(start + OFFER_TTL_S + CONFIRM_GRACE_S);
    assert_no_claim(&phone_rpc, &held["offerId"]).await;

    clock.0.set(start);
    let accepted = claim(&phone_rpc, &theirs.offer_string(), None).await;
    accept(&phone_rpc, &accepted["offerId"]).await;
    clock.0.set(start + OFFER_TTL_S + CONFIRM_GRACE_S);
    confirm(&theirs).await;
    let join = join_status(&phone_rpc, &accepted["offerId"]).await;
    assert_eq!(join["keyId"], json!("d2"), "{join}");
}

// Whoever saw the device string can deliver tickets without end: three claims are held at once,
// and a later ticket waits in the store until one of them is cancelled.
#[tokio::test]
async fn a_ticket_past_three_held_claims_waits_for_a_free_place() {
    let (router, _dir) = store();
    let phone_rpc = phone(&router, 9, None);
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();

    let mut held = Vec::new();
    let mut waiting = String::new();
    for n in 0..4u8 {
        let holder = phone(&router, 1 + n, None);
        let vault = MemoryVault::new();
        let did = create(&holder, &vault, 147 + n).await;
        LinkFlow::scan(
            &holder,
            &vault,
            &did,
            OfferKind::Device,
            &device,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        let entries = inbox(&phone_rpc).await;
        if n < 3 {
            assert_eq!(entries.len(), 1, "ticket {n}: {entries:?}");
            held.push(entries[0]["offerId"].clone());
        } else {
            assert!(entries.is_empty(), "a fourth claim was held: {entries:?}");
            waiting = did;
        }
    }

    cancel(&phone_rpc, &held[0]).await;
    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1, "the waiting ticket: {entries:?}");
    assert_eq!(entries[0]["did"], json!(waiting));
}

/// A `Random` that counts: two of them draw the same bytes in the same order, so two offers
/// opened with them have the same id.
#[derive(Default)]
struct CountingRandom(Cell<u8>);

impl Random for CountingRandom {
    fn fill(&self, bytes: &mut [u8]) {
        self.0.set(self.0.get().wrapping_add(1));
        bytes.fill(self.0.get());
    }
}

// `acceptJoin` names an offer by its id alone, and the id is whoever opened the offer's to
// choose: a second identity's offer under a held id is refused, so it never takes the place
// (or the accept) of the claim held under it.
#[tokio::test]
async fn another_identitys_offer_under_a_held_id_is_refused() {
    let (router, _dir) = store();
    let person = phone(&router, 1, None);
    let person_vault = MemoryVault::new();
    let did = create(&person, &person_vault, 109).await;
    let other = phone(&router, 2, None);
    let other_vault = MemoryVault::new();
    let other_did = create(&other, &other_vault, 110).await;

    let (first_random, second_random) = (CountingRandom::default(), CountingRandom::default());
    let theirs = open_offer(&person, &person_vault, &did, &first_random).await;
    let copy = open_offer(&other, &other_vault, &other_did, &second_random).await;

    let phone_rpc = phone(&router, 3, None);
    let claimed = claim(&phone_rpc, &theirs.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    let refused = phone_rpc
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": copy.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap_err();
    assert_eq!(refused.code, 409, "{refused}");
    assert!(refused.message.starts_with("offer-held"), "{refused}");

    confirm(&theirs).await;
    assert_eq!(status(&phone_rpc).await["did"], json!(did));
}

// The phone's adapter and its vault are one process: the master key and the record key leave
// the adapter as `Secret`s only, never as a JSON answer.
#[tokio::test]
async fn the_master_and_record_keys_have_no_json_form() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 111).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;

    let phone_rpc = phone(&router, 2, None);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, this_phone(), true).await.unwrap();
    join_status(&phone_rpc, &claimed["offerId"]).await;

    let answer = phone_rpc.rpc().call("identity.takeMaster", json!({})).await;
    assert!(answer.is_err(), "the master key was answered as JSON");
    let stored = phone_rpc
        .rpc()
        .call("identity.record", json!({}))
        .await
        .unwrap();
    let wrapped = &stored["record"]["wrapped"]["d2"];
    assert!(wrapped.is_string(), "{stored}");
    let answer = phone_rpc
        .rpc()
        .call("identity.unwrapRecordKey", json!({ "wrapped": wrapped }))
        .await;
    assert!(answer.is_err(), "the record key was answered as JSON");

    // The typed calls the flows use still carry both.
    let phone_vault = MemoryVault::new();
    take_master(&phone_rpc, &phone_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key waits");
    assert_eq!(phone_vault.master_index(scid(&did)).unwrap(), Some(0));
    let opened = record::read(&phone_rpc, &phone_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices["d2"].name, "My phone");
}

// A phone-side claimer joins through a holder's offer: `identity.claimOffer` claims, the
// holder confirms with "keep the master key", the phone reads it from its joined inbox over
// the store — the vault gets it, the message is acknowledged, and the record says it holds
// it.
#[tokio::test]
async fn a_phone_claims_an_offer_and_takes_the_master_key_from_its_inbox() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 42).await;

    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let phone_rpc = phone(&router, 2, None);
    let phone_vault = MemoryVault::new();
    let claimed = claim(&phone_rpc, &flow.offer_string(), Some("My phone")).await;
    assert_eq!(claimed["did"].as_str().unwrap(), did);
    assert_eq!(claimed["kind"].as_str().unwrap(), "device");
    accept(&phone_rpc, &claimed["offerId"]).await;

    let seen = flow.wait_for_claim().await.unwrap();
    assert_eq!(seen.match_code, claimed["matchCode"].as_str().unwrap());
    let linked = flow
        .confirm(&seen, entry("My phone", DeviceKind::PhoneApp), true)
        .await
        .unwrap();
    assert_eq!(linked.key_id, "d2");

    let join = join_status(&phone_rpc, &claimed["offerId"]).await;
    assert_eq!(join["state"].as_str().unwrap(), "spent");
    assert_eq!(join["keyId"].as_str().unwrap(), "d2");
    assert_eq!(join["did"].as_str().unwrap(), did);

    let taken = take_master(&phone_rpc, &phone_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits in the phone's inbox");
    assert_eq!(taken.index, 0);
    assert_eq!(phone_vault.master_index(scid(&taken.did)).unwrap(), Some(0));
    assert_eq!(
        phone_rpc.rpc().identity().as_deref(),
        Some(scid(&taken.did))
    );

    // The message is acknowledged: the inbox is empty.
    assert_eq!(inbox(&phone_rpc).await, Vec::<Value>::new());

    // The record, read by the phone's own entry, says it holds the master key.
    let opened = record::read(&phone_rpc, &phone_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.record.devices["d2"].master_index, Some(0));

    // A new `ViaStore` of the same key is bound by the identity the app stored, never by the
    // key index: the log lists the key, and that alone binds nothing.
    assert_eq!(status(&phone_rpc).await["did"].as_str().unwrap(), did);
    let reloaded = phone(&router, 2, phone_rpc.rpc().identity());
    assert_eq!(status(&reloaded).await["did"].as_str().unwrap(), did);
    assert_unbound(&phone(&router, 2, None)).await;
}

// A holder scans the phone's device string: the ticket lands in the phone's pre-join inbox;
// the phone's `identity.inbox` opens it, checks it against the log and claims the offer —
// the holder sees the same match code and confirms; the phone's `joinStatus` is `spent`.
#[tokio::test]
async fn a_phone_claims_a_ticket_from_its_pre_join_inbox() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 43).await;

    // `identity.prepareDevice` answers the device string the holder scans.
    let phone_rpc = phone(&router, 3, None);
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();

    let flow = LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    // The ticket is in the phone's pre-join inbox; `identity.inbox` claims it at once, and
    // holds the claim for the person.
    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1);
    let seen_ticket = &entries[0];
    assert_eq!(seen_ticket["kind"].as_str().unwrap(), "offer-ticket");
    assert_eq!(seen_ticket["did"].as_str().unwrap(), did);
    accept(&phone_rpc, &seen_ticket["offerId"]).await;

    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(
        claimed.match_code,
        seen_ticket["matchCode"].as_str().unwrap()
    );
    flow.confirm(&claimed, entry("My phone", DeviceKind::PhoneApp), true)
        .await
        .unwrap();

    let join = join_status(&phone_rpc, &seen_ticket["offerId"]).await;
    assert_eq!(join["state"].as_str().unwrap(), "spent");
    assert_eq!(join["keyId"].as_str().unwrap(), "d2");

    // The ticket was acknowledged at the claim; the joined inbox carries the master key.
    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1);
    assert_eq!(entries[0]["kind"].as_str().unwrap(), "master");
}

// An app that ships two store keys while the store rotates its key, the store's own second: the
// pre-join read the store refuses under the first is signed again under the next.
#[tokio::test]
async fn a_pre_join_read_moves_to_the_store_key_the_store_holds() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 44).await;

    let other = StoreKey::from_secret([99; 32]).did();
    let mut keys = vec![other.strip_prefix("did:key:").unwrap().to_string()];
    keys.extend(store_keys());
    let key = SigningKey::from_bytes(&[3; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    let sent = Arc::new(Mutex::new(Vec::new()));
    let phone_rpc = ViaExecutor::new(ViaStore::new(
        Box::new(TapHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            sent: sent.clone(),
            reseal: Arc::new(Mutex::new(None)),
        }),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys,
        },
        None,
    ));
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();
    LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1);
    assert_eq!(entries[0]["did"].as_str().unwrap(), did);

    // The key that worked is kept: one read per call now, and the claimed ticket is gone.
    sent.lock().unwrap().clear();
    assert_eq!(inbox(&phone_rpc).await, Vec::<Value>::new());
    let pre_reads = sent
        .lock()
        .unwrap()
        .iter()
        .filter(|r| r.method == "GET" && r.url.contains("/v1/inbox/pre/"))
        .count();
    assert_eq!(pre_reads, 1);
}

/// The seed of the phone whose pre-join traffic the `r` tests watch.
const SCANNED_SEED: u8 = 3;

/// Rewrites one `sealed` text of a pre-join read's reply.
type Reseal = Box<dyn Fn(&str) -> String + Send>;

/// An `HttpClient` that keeps every request the phone sends and, once `reseal` is set,
/// rewrites the messages the store serves from the pre-join inbox.
struct TapHttp {
    inner: RouterHttp,
    sent: Arc<Mutex<Vec<HttpRequest>>>,
    reseal: Arc<Mutex<Option<Reseal>>>,
}

#[async_trait(?Send)]
impl HttpClient for TapHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let pre_read = request.method == "GET" && request.url.contains("/v1/inbox/pre/");
        self.sent.lock().unwrap().push(HttpRequest {
            method: request.method.clone(),
            url: request.url.clone(),
            headers: request.headers.clone(),
            body: request.body.clone(),
        });
        let mut response = self.inner.send(request).await?;
        if let Some(reseal) = self.reseal.lock().unwrap().as_ref().filter(|_| pre_read) {
            let mut listed: Vec<Value> = serde_json::from_slice(&response.body).unwrap();
            for message in &mut listed {
                message["sealed"] = json!(reseal(message["sealed"].as_str().unwrap()));
            }
            response.body = serde_json::to_vec(&listed).unwrap();
        }
        Ok(response)
    }
}

/// A phone whose requests and pre-join replies the test sees, a holder that scanned its
/// device string, and the identity's offer whose ticket waits for it.
struct Scanned {
    router: Router,
    _dir: tempfile::TempDir,
    phone: ViaExecutor<ViaStore>,
    sent: Arc<Mutex<Vec<HttpRequest>>>,
    reseal: Arc<Mutex<Option<Reseal>>>,
    device: DeviceString,
}

impl Scanned {
    async fn new() -> Scanned {
        let (router, dir) = store();
        let sent = Arc::new(Mutex::new(Vec::new()));
        let reseal = Arc::new(Mutex::new(None));
        let key = SigningKey::from_bytes(&[SCANNED_SEED; 32]);
        let enc = SoftEncKey::from_ed25519(&key);
        let phone = ViaExecutor::new(ViaStore::new(
            Box::new(TapHttp {
                inner: RouterHttp {
                    router: router.clone(),
                },
                sent: sent.clone(),
                reseal: reseal.clone(),
            }),
            Box::new(key),
            Box::new(enc),
            Box::new(SystemClock),
            Box::new(OsRandom),
            StoreEndpoint {
                url: STORE_URL.to_string(),
                keys: store_keys(),
            },
            None,
        ));
        let prepared = phone
            .rpc()
            .call("identity.prepareDevice", json!({}))
            .await
            .unwrap();
        let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();
        Scanned {
            router,
            _dir: dir,
            phone,
            sent,
            reseal,
            device,
        }
    }

    /// Serves the phone every ticket opened with its device string's `r` and sealed again
    /// under `under_r`, to the same address.
    fn reseal_under(&self, under_r: String) {
        let r = self.device.r.clone();
        let address = InboxAddress::Pre(pre_address(&self.device.sign, &r).unwrap());
        let enc = SoftEncKey::from_ed25519(&SigningKey::from_bytes(&[SCANNED_SEED; 32]));
        *self.reseal.lock().unwrap() = Some(Box::new(move |sealed| {
            let payload = enc.open(&address, Some(&r), sealed).unwrap();
            seal(&enc.enc(), &address, Some(&under_r), &payload, &mut OsRng).unwrap()
        }));
    }
}

/// A device string's `r` that is not `r`.
fn another_r(r: &str) -> String {
    let other = bs58::encode([9u8; 16]).into_string();
    assert_ne!(other, r);
    other
}

// `r` is the secret the phone shares with the holder that scanned its string. From the
// pre-join read to the joined inbox, no URL, header or body the phone sends carries it.
#[tokio::test]
async fn nothing_a_phone_sends_to_the_store_carries_r() {
    let scanned = Scanned::new().await;
    let holder = phone(&scanned.router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 61).await;
    let flow = LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &scanned.device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let ticket = inbox(&scanned.phone).await.remove(0);
    accept(&scanned.phone, &ticket["offerId"]).await;
    let claimed = flow.wait_for_claim().await.unwrap();
    flow.confirm(&claimed, this_phone(), true).await.unwrap();
    join_status(&scanned.phone, &ticket["offerId"]).await;
    take_master(&scanned.phone, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .expect("the master key arrived");

    let r = &scanned.device.r;
    let sent = scanned.sent.lock().unwrap();
    let mut pre_auths = 0;
    for request in sent.iter() {
        let line = format!("{} {}", request.method, request.url);
        assert!(!request.url.contains(r), "r in the URL: {line}");
        assert!(
            !String::from_utf8_lossy(&request.body).contains(r),
            "r in the body of {line}"
        );
        for (name, value) in &request.headers {
            assert!(!value.contains(r), "r in {name} of {line}");
            if !name.starts_with("x-coasys-") {
                continue;
            }
            let json = String::from_utf8(URL_SAFE_NO_PAD.decode(value).unwrap()).unwrap();
            assert!(!json.contains(r), "r in {name} of {line}: {json}");
            if name == "x-coasys-inbox" {
                let auth: Value = serde_json::from_str(&json).unwrap();
                assert!(auth.get("r").is_none(), "{auth}");
                pre_auths += 1;
            }
        }
    }
    // The pre-join read and the ticket's acknowledgement were among the requests.
    assert!(pre_auths >= 2, "{pre_auths} pre-join requests");
}

// The ticket's seal covers `r`: the phone opens a ticket sealed under its own `r` only, so a
// sender that knows its public keys and its inbox but not `r` gets no claim from it.
#[tokio::test]
async fn a_ticket_sealed_under_another_r_does_not_open_on_the_phone() {
    for own_r in [true, false] {
        let scanned = Scanned::new().await;
        let holder = phone(&scanned.router, 1, None);
        let holder_vault = MemoryVault::new();
        let did = create(&holder, &holder_vault, 62).await;
        LinkFlow::scan(
            &holder,
            &holder_vault,
            &did,
            OfferKind::Device,
            &scanned.device,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        let r = &scanned.device.r;
        scanned.reseal_under(if own_r { r.clone() } else { another_r(r) });

        let entries = inbox(&scanned.phone).await;
        // The same rewrite under the right `r` is claimed: only `r` tells the two apart.
        assert_eq!(entries.len(), usize::from(own_r), "{entries:?}");
    }
}

// A ticket opens neither without `r` nor under another one, through the phone's `EncKey`.
#[tokio::test]
async fn a_phones_enc_key_does_not_open_a_ticket_without_r() {
    let scanned = Scanned::new().await;
    let holder = phone(&scanned.router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 63).await;
    LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &scanned.device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    // Keeps the sealed text the store serves.
    let served = Arc::new(Mutex::new(String::new()));
    let keep = served.clone();
    *scanned.reseal.lock().unwrap() = Some(Box::new(move |sealed| {
        *keep.lock().unwrap() = sealed.to_string();
        sealed.to_string()
    }));
    assert_eq!(inbox(&scanned.phone).await.len(), 1);

    let sealed = served.lock().unwrap().clone();
    let r = &scanned.device.r;
    let address = InboxAddress::Pre(pre_address(&scanned.device.sign, r).unwrap());
    let enc = SoftEncKey::from_ed25519(&SigningKey::from_bytes(&[SCANNED_SEED; 32]));
    assert!(enc.open(&address, Some(r), &sealed).is_ok());
    for wrong in [None, Some(another_r(r))] {
        assert!(
            matches!(
                enc.open(&address, wrong.as_deref(), &sealed),
                Err(EncOpenError::Sealed(_))
            ),
            "opened with r = {wrong:?}"
        );
    }
}

/// A `HttpClient` over the router that answers `503` to a record write or to the deletion of
/// an inbox message while the matching flag is set: the request never reaches the store.
struct OutageHttp {
    inner: RouterHttp,
    record_puts: Rc<Cell<bool>>,
    inbox_deletes: Rc<Cell<bool>>,
}

#[async_trait(?Send)]
impl HttpClient for OutageHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let down = |path: &str| request.url.starts_with(&format!("{STORE_URL}{path}"));
        if (self.record_puts.get() && request.method == "PUT" && down("/v1/private/"))
            || (self.inbox_deletes.get() && request.method == "DELETE" && down("/v1/inbox/"))
        {
            return Ok(HttpResponse {
                status: 503,
                headers: Vec::new(),
                body: Vec::new(),
            });
        }
        self.inner.send(request).await
    }
}

/// The phone's removal through `ViaStore`: a take whose record write failed leaves its message
/// in the phone's inbox, and `remove_master` deletes it before the vault forgets the key, so no
/// later refresh or take brings the key back. A removal whose deletion fails answers the error
/// and keeps the key, and its retry finishes.
#[tokio::test]
async fn a_phones_removed_master_key_does_not_come_back_from_a_waiting_message() {
    for fail_ack in [false, true] {
        let (router, _dir) = store();
        let holder = phone(&router, 1, None);
        let holder_vault = MemoryVault::new();
        let did = create(&holder, &holder_vault, 61).await;
        let record_puts = Rc::new(Cell::new(false));
        let inbox_deletes = Rc::new(Cell::new(false));
        let phone_rpc = phone_with(
            OutageHttp {
                inner: RouterHttp {
                    router: router.clone(),
                },
                record_puts: record_puts.clone(),
                inbox_deletes: inbox_deletes.clone(),
            },
            2,
            None,
        );
        let phone_vault = MemoryVault::new();
        let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
        let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
        accept(&phone_rpc, &claimed["offerId"]).await;
        let seen = flow.wait_for_claim().await.unwrap();
        flow.confirm(&seen, this_phone(), true).await.unwrap();
        join_status(&phone_rpc, &claimed["offerId"]).await;

        record_puts.set(true);
        let taken = take_master(&phone_rpc, &phone_vault, &OsRandom)
            .await
            .unwrap()
            .expect("a master key waits in the phone's inbox");
        assert!(taken.record.is_err(), "{:?}", taken.record);
        record_puts.set(false);
        assert_eq!(phone_vault.master_index(scid(&did)).unwrap(), Some(0));
        assert_eq!(inbox(&phone_rpc).await.len(), 1);

        if fail_ack {
            inbox_deletes.set(true);
            let failed = remove_master(&phone_rpc, &phone_vault, &did, &OsRandom).await;
            assert!(
                matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
                "{failed:?}"
            );
            assert_eq!(phone_vault.master_index(scid(&did)).unwrap(), Some(0));
            inbox_deletes.set(false);
        }
        remove_master(&phone_rpc, &phone_vault, &did, &OsRandom)
            .await
            .unwrap();
        assert_eq!(inbox(&phone_rpc).await, Vec::<Value>::new());

        let refreshed = refresh_master(&phone_rpc, &phone_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert!(
            matches!(refreshed, Refreshed::Unknown),
            "fail_ack: {fail_ack}: {refreshed:?}"
        );
        assert_eq!(phone_vault.master_index(scid(&did)).unwrap(), None);
        let opened = record::read(&holder, &holder_vault, &did)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::No);
    }
}

// The two screens compare the match code: the phone's is the holder's for the same offer and
// `r` and `reveal`, and it is not the code of the claim alone.
#[tokio::test]
async fn a_phones_match_code_is_the_holders_and_covers_more_than_the_claim() {
    let scanned = Scanned::new().await;
    let holder = phone(&scanned.router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 64).await;
    let flow = LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &scanned.device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let ticket = inbox(&scanned.phone).await.remove(0);
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(ticket["matchCode"], json!(claimed.match_code));
    let offer_id = ticket["offerId"].as_str().unwrap();
    // It covers the string's `r` and the claim's `reveal`, not the claim alone.
    assert_ne!(
        claimed.match_code,
        match_code(scid(&did), offer_id, &scanned.device.sign, None)
    );
}

// A phone without the master key posts `send-master` (signed by its device key); the holder
// checks the poster against the log, answers it into the phone's joined inbox, and the phone
// takes it from there.
#[tokio::test]
async fn a_phone_posts_send_master_and_the_holder_answers() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 44).await;

    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let phone_rpc = phone(&router, 4, None);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    // No "keep the master key": the phone joins without it.
    flow.confirm(&seen, entry("My phone", DeviceKind::PhoneApp), false)
        .await
        .unwrap();
    assert_eq!(
        join_status(&phone_rpc, &claimed["offerId"]).await["state"]
            .as_str()
            .unwrap(),
        "spent"
    );
    assert!(take_master(&phone_rpc, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_none());

    // The phone asks; the request is signed by its device key.
    let id = ask_for_master(&phone_rpc, None).await.unwrap();

    let listed = holder.requests(0).await.unwrap();
    let request = listed
        .iter()
        .find(|r| r.id == id)
        .expect("the holder sees the request");
    let events = holder.events(&did).await.unwrap();
    let chain = ad4m_identity_core::fold(&events).unwrap();
    check_poster(request, &did, &chain).unwrap();
    let answered = answer(
        &holder,
        &holder_vault,
        &did,
        request,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(matches!(answered, Answered::MasterSent { .. }));

    // The holder's `ttl` went through `ViaStore` to the store: the master key waits 24 hours,
    // not the 30 days of a write without one.
    let waiting = inbox(&phone_rpc).await;
    assert_eq!(waiting.len(), 1);
    assert_eq!(
        waiting[0]["expires"].as_u64().unwrap() - waiting[0]["storedAt"].as_u64().unwrap(),
        MASTER_TTL_S
    );

    let phone_vault = MemoryVault::new();
    let taken = take_master(&phone_rpc, &phone_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key arrived");
    assert_eq!(taken.index, 0);
    assert_eq!(phone_vault.master_index(scid(&taken.did)).unwrap(), Some(0));
    assert!(inbox(&phone_rpc).await.is_empty());
}

// The phone's device reads and writes the private record with its own device key: the
// write's receipt is the version stored; a write after the holder's builds on the holder's
// version, and the read shows both names.
#[tokio::test]
async fn a_device_reads_writes_and_merges_the_record() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 45).await;

    let phone_rpc = phone(&router, 5, None);
    let phone_vault = MemoryVault::new();
    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("My phone", DeviceKind::PhoneApp), false)
        .await
        .unwrap();
    join_status(&phone_rpc, &claimed["offerId"]).await;

    // The phone writes its own name into the record (its device key signs); the answer is the
    // stored version.
    let version = record::write(
        &phone_rpc,
        &phone_vault,
        &did,
        &[Change::Rename {
            key_id: "d2".to_string(),
            name: "Josh's phone".to_string(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();

    // The holder writes; the phone's next write merges onto that newer version.
    let holder_version = record::write(
        &holder,
        &holder_vault,
        &did,
        &[Change::Rename {
            key_id: "d1".to_string(),
            name: "Holder's phone".to_string(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(holder_version, version + 1);
    let merged = record::write(
        &phone_rpc,
        &phone_vault,
        &did,
        &[Change::Rename {
            key_id: "d2".to_string(),
            name: "My other phone".to_string(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(merged, version + 2);

    // Both writes landed in the record the phone reads through its own entry.
    let opened = record::read(&phone_rpc, &phone_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.version, version + 2);
    assert_eq!(opened.record.devices["d1"].name, "Holder's phone");
    assert_eq!(opened.record.devices["d2"].name, "My other phone");
}

/// A `HttpClient` over the router that rewrites the `receipt` of every
/// `GET /v1/private/{scid}` answer through `tamper` — a store that serves the record it
/// holds under a receipt that is not for it: one naming another envelope, or signed for a
/// store key the phone does not trust.
struct LyingReceiptHttp {
    inner: RouterHttp,
    tamper: Rc<dyn Fn(&mut Value)>,
}

#[async_trait(?Send)]
impl HttpClient for LyingReceiptHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let private =
            request.method == "GET" && request.url.starts_with(&format!("{STORE_URL}/v1/private/"));
        let mut response = self.inner.send(request).await?;
        if private && response.status == 200 {
            let mut body: Value = serde_json::from_slice(&response.body).unwrap();
            (self.tamper)(&mut body["receipt"]);
            response.body = serde_json::to_vec(&body).unwrap();
        }
        Ok(response)
    }
}

/// `receipt` with `change` applied, signed again with the store key of `secret`.
fn resign(receipt: &mut Value, secret: [u8; 32], change: impl FnOnce(&mut RecordReceipt)) {
    let mut said: RecordReceipt = serde_json::from_value(receipt.clone()).unwrap();
    change(&mut said);
    let signer = SigningKey::from_bytes(&secret);
    let sig = ed25519_dalek::Signer::sign(&signer, &said.signing_bytes().unwrap());
    said.sig = ad4m_hash_chain::encode_proof_value(&sig.to_bytes());
    *receipt = serde_json::to_value(said).unwrap();
}

// `ViaStore` passes the store's `{record, receipt}` of
// `GET /v1/private/{scid}` through as `identity.record`, and `record::read` checks the
// receipt before it trusts a field (`decrypt_record` → `verify_stored`): the store key the
// phone trusts for signed heads vouches for this identity, version and envelope at the seq
// it accepted it. A record served under a receipt that is not for it — the envelope of
// another record, or a key that is no trusted store key — is refused, though the signature
// over the receipt holds; the honest store reads.
#[tokio::test]
async fn a_record_served_under_a_receipt_that_is_not_for_it_is_refused() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 101).await;

    // The honest store reads: the create wrote the record's first version.
    let opened = record::read(&holder, &holder_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.version, 1);
    assert_eq!(opened.record.devices["d1"].name, "My phone");

    // A receipt naming another envelope: the store never accepted this record as it.
    let foreign = ad4m_hash_chain::hash_bytes(b"another record's envelope");
    let lying = phone_with(
        LyingReceiptHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            tamper: Rc::new(move |receipt: &mut Value| {
                resign(receipt, STORE_SECRET, |said| {
                    said.envelope = foreign.clone()
                });
            }),
        },
        1,
        Some(scid(&did).to_string()),
    );
    let refused = record::read(&lying, &MemoryVault::new(), &did).await;
    assert!(
        matches!(&refused, Err(ClientError::Record(RecordError::Receipt(why))) if why.contains("envelope")),
        "a receipt of another envelope passed: {refused:?}"
    );

    // A receipt of a key that is not the store key the phone trusts for signed heads.
    let not_the_store = StoreKey::from_secret([9; 32]).did();
    let lying = phone_with(
        LyingReceiptHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            tamper: Rc::new(move |receipt: &mut Value| {
                resign(receipt, [9; 32], |said| said.store = not_the_store.clone());
            }),
        },
        1,
        Some(scid(&did).to_string()),
    );
    let refused = record::read(&lying, &MemoryVault::new(), &did).await;
    assert!(
        matches!(&refused, Err(ClientError::Record(RecordError::Receipt(why))) if why.contains("not a trusted store")),
        "a receipt of an untrusted store key passed: {refused:?}"
    );
}

// The phone as the holder's side: it opens an offer for another device, confirms the claim,
// and revokes that device — all with the master key it took from the first holder's inbox.
#[tokio::test]
async fn a_phone_links_another_device_and_revokes_it() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 46).await;

    // The phone claims the holder's offer and takes the master key.
    let phone_rpc = phone(&router, 6, None);
    let phone_vault = MemoryVault::new();
    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("Phone one", DeviceKind::PhoneApp), true)
        .await
        .unwrap();
    join_status(&phone_rpc, &claimed["offerId"]).await;
    take_master(&phone_rpc, &phone_vault, &OsRandom)
        .await
        .unwrap()
        .unwrap();

    // The phone, now a holder, opens an offer for a second device and confirms it.
    let other = phone(&router, 7, None);
    let flow = LinkFlow::open(
        &phone_rpc,
        &phone_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_other = claim(&other, &flow.offer_string(), None).await;
    accept(&other, &claimed_other["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    let linked = flow
        .confirm(&seen, entry("Phone two", DeviceKind::PhoneApp), false)
        .await
        .unwrap();
    assert_eq!(linked.key_id, "d3");
    join_status(&other, &claimed_other["offerId"]).await;

    // The phone revokes it: `identity.devices` marks `d3` revoked and the record drops it.
    let revoked = revoke(
        &phone_rpc,
        &phone_vault,
        &did,
        &["d3".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    revoked.record.unwrap();
    let devices = phone_rpc
        .rpc()
        .call("identity.devices", json!({}))
        .await
        .unwrap();
    let d3 = devices
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["keyId"] == "d3")
        .unwrap();
    assert!(d3["revokedSeq"].is_number());
    let opened = record::read(&phone_rpc, &phone_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert!(!opened.record.devices.contains_key("d3"));

    // The revoked device speaks for the identity no longer: its signed calls refuse.
    let refusal = other
        .rpc()
        .call("identity.requests", json!({ "since": 0 }))
        .await
        .unwrap_err();
    assert_eq!(refusal.code, 409);
}

// A bot offer passes through `ViaStore` like any offer: the phone-held identity opens and
// confirms it, the claiming key binds with the bot mark, `identity.devices` says so, and the
// bot's key signs no call for the person.
#[tokio::test]
async fn a_bot_offer_links_through_via_store_and_the_bot_signs_nothing_for_the_person() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 47).await;

    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Bot,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let bot = phone(&router, 8, None);
    let claimed = claim(&bot, &flow.offer_string(), Some("helper")).await;
    assert_eq!(claimed["kind"], "bot");
    accept(&bot, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    assert!(!flow.may_keep(&seen));
    let linked = flow
        .confirm(&seen, entry("helper", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!(linked.key_id, "d2");
    let join = join_status(&bot, &claimed["offerId"]).await;
    assert_eq!(join["state"], "spent");
    assert_eq!(join["keyId"], "d2");

    let devices = holder
        .rpc()
        .call("identity.devices", json!({}))
        .await
        .unwrap();
    let marks: Vec<(&str, bool)> = devices
        .as_array()
        .unwrap()
        .iter()
        .map(|d| (d["keyId"].as_str().unwrap(), d["bot"].as_bool().unwrap()))
        .collect();
    assert_eq!(marks, [("d1", false), ("d2", true)]);

    let refusal = bot
        .rpc()
        .call("identity.requests", json!({ "since": 0 }))
        .await
        .unwrap_err();
    assert_eq!(refusal.code, 409);
    assert!(
        refusal.message.starts_with("no-identity"),
        "{}",
        refusal.message
    );
}

// A linked browser's sign-in key, held by a `ViaStore`: it has no position in the log, so it signs no
// request for the person.
#[tokio::test]
async fn a_sign_in_key_signs_nothing_for_the_person_through_via_store() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 47).await;
    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::SignIn,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let page = phone(&router, 8, None);
    let params = json!({ "offer": flow.offer_string(), "canKeepMaster": false });
    let claimed = page
        .rpc()
        .call("identity.claimOffer", params)
        .await
        .unwrap();
    accept(&page, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("Browser", DeviceKind::Browser), false)
        .await
        .unwrap();
    let join = join_status(&page, &claimed["offerId"]).await;
    assert_eq!(join["state"], "spent");

    let refusal = page
        .rpc()
        .call("identity.requests", json!({ "since": 0 }))
        .await
        .unwrap_err();
    assert_eq!(refusal.code, 409);
    assert!(
        refusal.message.starts_with("no-identity"),
        "{}",
        refusal.message
    );
}

// A device the log shows unlinked: `identity.devices` names the seq in `unlinkedSeq` and the
// device's own `identity.status` in `unlinked`, as the executor answers both from the log. A
// live key has `null`, and an unlink is no revoke.
#[tokio::test]
async fn an_unlinked_device_shows_the_unlink_seq_in_devices_and_status() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 48).await;

    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    let other = phone(&router, 9, None);
    let claimed = claim(&other, &flow.offer_string(), None).await;
    accept(&other, &claimed["offerId"]).await;
    confirm(&flow).await;
    join_status(&other, &claimed["offerId"]).await;
    let linked = status(&other).await;
    assert_eq!(linked["keyId"], "d2");
    assert_eq!(linked.get("unlinked"), Some(&Value::Null), "{linked}");

    let unlinked = unlink_key(
        &holder,
        &holder_vault,
        &did,
        &"d2".to_string(),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let seq = unlinked.head.seq;

    let devices = holder
        .rpc()
        .call("identity.devices", json!({}))
        .await
        .unwrap();
    let seqs: Vec<(&str, Option<&Value>, Option<&Value>)> = devices
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            (
                d["keyId"].as_str().unwrap(),
                d.get("unlinkedSeq"),
                d.get("revokedSeq"),
            )
        })
        .collect();
    let (none, at) = (Value::Null, json!(seq));
    assert_eq!(
        seqs,
        [
            ("d1", Some(&none), Some(&none)),
            ("d2", Some(&at), Some(&none)),
        ]
    );

    let own = status(&other).await;
    assert_eq!(own["unlinked"], json!(seq), "{own}");
    assert!(own["revoked"].is_null(), "{own}");
    let holders = status(&holder).await;
    assert_eq!(holders.get("unlinked"), Some(&Value::Null), "{holders}");
}

// The restore's record reads and writes: a record sealed with `recoveryKey` is read through
// the words' recovery secret, and a master-signed request passes the phone through to the
// store — as `record::read_as`/`write_as` with `Reader::Recovery` do it. Then the full
// `RestoreFlow` on a phone that never joined: it claims a bound offer of its own, publishes
// the rotation and writes the record.
#[tokio::test]
async fn a_restore_reads_and_writes_the_record_with_the_recovery_key() {
    use ad4m_identity_client::flows::restore::RestoreFlow;
    use ad4m_identity_client::record::Reader;
    use ad4m_identity_client::vault::KeySigner;

    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 47).await;

    // The recovery key of `confirmed(47)`'s words opens the record the create wrote.
    let seed = words::seed(&words::from_entropy(&[47; 16]));
    let recovery = words::recovery_secret(&seed);
    let master = words::master_key(&seed, 0).unwrap();
    let signer = KeySigner::new(&master.to_bytes(), 0);

    let fresh = phone(&router, 8, None);
    let fresh_vault = MemoryVault::new();
    let events = fresh.events(&did).await.unwrap();
    let mut chain = ad4m_identity_core::fold(&events).unwrap();

    // The recovery reader sees the record through the restore's master-signed request.
    let reader = Reader::Recovery {
        secret: &recovery,
        master: &signer,
        clock: &SystemClock,
    };
    let opened = record::read_as(&fresh, &fresh_vault, &did, &mut chain, &reader, &OsRandom)
        .await
        .unwrap()
        .expect("the record is readable before this device joins");
    assert_eq!(opened.record.devices["d1"].name, "My phone");

    // The restore's enrol claims a bound offer of the restore flow's own — here: the full
    // `RestoreFlow` on a device that never joined, which drives `link_this`, `claim_offer`,
    // `recordPut` with the master-signed request, and the take.
    let new_phone = phone(&router, 9, None);
    let new_vault = MemoryVault::new();
    let mut flow = RestoreFlow::start(
        &new_phone,
        &new_vault,
        words::from_entropy(&[47; 16]).phrase(),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    // Lock out the first holder (d1 is a phone: ticked by default).
    let lock_out: Vec<String> = flow.devices().iter().map(|d| d.key_id.clone()).collect();
    let restored = flow.finish(&lock_out, None, this_phone()).await.unwrap();
    assert_eq!(restored.did, did);
    let enrolled = restored.enrolled.as_ref().expect("the phone enrolled");
    assert_eq!(new_vault.master_index(scid(&did)).unwrap(), Some(1));
    assert_eq!(status(&new_phone).await["did"].as_str().unwrap(), did);

    // The restored phone reads and writes the record as a device of the identity.
    let opened = record::read(&new_phone, &new_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert!(opened.record.devices.contains_key(&enrolled.key_id));
}

// The 12 words restore an identity from a store that holds only what `identity-store export`
// wrote and `import` replayed into an empty database under the same head key: the log, and the
// private record the recovery key opens.
#[tokio::test]
async fn the_words_restore_an_identity_from_an_imported_store() {
    use ad4m_identity_client::flows::restore::RestoreFlow;

    let (old_router, old_dir) = store();
    let holder = phone(&old_router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 47).await;

    let mut ndjson = Vec::new();
    identity_store::transfer::export(&old_dir.path().join("store.sqlite"), &mut ndjson).unwrap();
    assert!(!ndjson.is_empty());

    let new_dir = tempfile::tempdir().unwrap();
    let new_store = Store::new(
        Db::open(new_dir.path().join("store.sqlite")).unwrap(),
        StoreKey::from_secret(STORE_SECRET),
        system_clock(),
        Settings {
            pow_bits: 8,
            identity_burst: 100,
            ..Settings::default()
        },
    );
    let mut errors = Vec::new();
    let summary = identity_store::transfer::import(&new_store, &ndjson[..], &mut errors).unwrap();
    assert_eq!(
        summary.identities,
        1,
        "{}",
        String::from_utf8_lossy(&errors)
    );
    assert_eq!(summary.failed, 0);
    let imported = router(new_store);

    let new_phone = phone(&imported, 9, None);
    let new_vault = MemoryVault::new();
    let mut flow = RestoreFlow::start(
        &new_phone,
        &new_vault,
        words::from_entropy(&[47; 16]).phrase(),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    // The device names come from the private record only: they show the import kept it.
    assert!(
        flow.devices()
            .iter()
            .any(|d| d.name.as_deref() == Some("My phone")),
        "the imported store lost the private record: {:?}",
        flow.devices()
    );
    let lock_out: Vec<String> = flow.devices().iter().map(|d| d.key_id.clone()).collect();
    let restored = flow.finish(&lock_out, None, this_phone()).await.unwrap();
    assert_eq!(restored.did, did);
    let enrolled = restored.enrolled.as_ref().expect("the phone enrolled");
    let opened = record::read(&new_phone, &new_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert!(opened.record.devices.contains_key(&enrolled.key_id));
}

// Methods the phone has no use for answer a clear refusal, and a call through the flow keeps
// working after one.
#[tokio::test]
async fn methods_the_phone_does_not_serve_are_refused() {
    let (router, _dir) = store();
    let e = phone(&router, 1, None);
    for method in ["identity.resolve", "identity.rekey"] {
        let refusal = e
            .rpc()
            .call(method, json!({ "did": "did:scid:coasys:1:xyz" }))
            .await
            .unwrap_err();
        assert_eq!(refusal.code, 501);
        assert!(refusal.message.contains("not served"), "{refusal}");
    }
    // `identity.inbox` before any join answers an empty list.
    assert_eq!(inbox(&e).await, Vec::<Value>::new());
    // `identity.takeMaster` before any join answers `null`.
    assert!(take_master(&e, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_none());
}

// A keystore that cannot open right now is not a sealed message: `takeMaster` and the inbox
// listing answer 503 (`unavailable: the wallet is locked, so the inbox does not open`, as the
// executor) and keep the master key for the next try — once the key opens again it is taken.
#[tokio::test]
async fn a_keystore_that_cannot_open_keeps_the_master_key_in_the_inbox() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 48).await;

    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let lock = Arc::new(AtomicBool::new(true));
    let phone_rpc = lockable_phone(&router, 10, lock.clone());
    let phone_vault = MemoryVault::new();
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("My phone", DeviceKind::PhoneApp), true)
        .await
        .unwrap();
    join_status(&phone_rpc, &claimed["offerId"]).await;

    // The keystore cannot open: `takeMaster` is a 503 and the message stays.
    let refusal = take_master(&phone_rpc, &phone_vault, &OsRandom)
        .await
        .expect_err("an unavailable keystore answers 503 and keeps the message");
    assert!(
        matches!(&refusal, ClientError::Rpc(e) if e.code == 503),
        "{refusal}"
    );

    // The inbox listing answers 503 too, rather than dropping what it cannot open.
    let refusal = phone_rpc
        .rpc()
        .call("identity.inbox", json!({}))
        .await
        .unwrap_err();
    assert_eq!(refusal.code, 503);
    assert!(refusal.message.contains("unavailable"), "{refusal}");

    // With the key back the master key is still waiting and is taken.
    lock.store(false, Ordering::Relaxed);
    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1, "the master key waited in the inbox");
    assert_eq!(entries[0]["kind"].as_str().unwrap(), "master");
    let taken = take_master(&phone_rpc, &phone_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key waited");
    assert_eq!(taken.index, 0);
    assert_eq!(phone_vault.master_index(scid(&taken.did)).unwrap(), Some(0));
    assert!(inbox(&phone_rpc).await.is_empty());
}

// The same for a pre-join ticket: while the keystore cannot open, `identity.inbox` answers
// 503 and keeps the ticket; once it opens, the ticket is claimed.
#[tokio::test]
async fn a_keystore_that_cannot_open_keeps_the_pre_join_ticket() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 49).await;

    let lock = Arc::new(AtomicBool::new(true));
    let phone_rpc = lockable_phone(&router, 11, lock.clone());
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();

    let flow = LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    // The ticket waits in the pre-join inbox but the keystore cannot open it: 503, kept.
    let refusal = phone_rpc
        .rpc()
        .call("identity.inbox", json!({}))
        .await
        .unwrap_err();
    assert_eq!(refusal.code, 503);
    assert!(refusal.message.contains("unavailable"), "{refusal}");

    // With the key back the ticket is still there and is claimed at once.
    lock.store(false, Ordering::Relaxed);
    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1, "the ticket waited in the pre-join inbox");
    assert_eq!(entries[0]["kind"].as_str().unwrap(), "offer-ticket");
    assert_eq!(entries[0]["did"].as_str().unwrap(), did);
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(
        claimed.match_code,
        entries[0]["matchCode"].as_str().unwrap()
    );
}

/// A `HttpClient` over the router that can swap the head of every log page for one identity
/// (`foreign_head`), or serve one recorded log page for it (`replay`), as a store that lies
/// about the log would. Tests of the head binding and the rollback checkpoint.
struct LyingHttp {
    inner: RouterHttp,
    /// The log whose pages are tampered with, by SCID.
    scid: Rc<RefCell<String>>,
    /// A signed head of another log, put on every page of `scid`'s log.
    foreign_head: Rc<RefCell<Option<Value>>>,
    /// A recorded page body, served for every page of `scid`'s log.
    replay: Rc<RefCell<Option<Vec<u8>>>>,
}

#[async_trait(?Send)]
impl HttpClient for LyingHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let logs = request.method == "GET"
            && request
                .url
                .starts_with(&format!("{STORE_URL}/v1/logs/{}", self.scid.borrow()));
        let mut response = self.inner.send(request).await?;
        if logs && response.status == 200 {
            if let Some(body) = self.replay.borrow().as_ref() {
                response.body = body.clone();
            } else if let Some(head) = self.foreign_head.borrow().as_ref() {
                let mut page: Value = serde_json::from_slice(&response.body).unwrap();
                page["head"] = head.clone();
                response.body = serde_json::to_vec(&page).unwrap();
            }
        }
        Ok(response)
    }
}

/// `GET /v1/logs/{scid}?from=0` straight from the router: the page as the store serves it.
async fn log_page(router: &Router, scid: &str) -> Vec<u8> {
    RouterHttp {
        router: router.clone(),
    }
    .send(HttpRequest {
        method: "GET".into(),
        url: format!("{STORE_URL}/v1/logs/{scid}?from=0"),
        headers: Vec::new(),
        body: Vec::new(),
    })
    .await
    .unwrap()
    .body
}

/// A phone on `http` speaking for `identity`.
fn phone_over(http: LyingHttp, seed: u8, identity: Option<String>) -> ViaExecutor<ViaStore> {
    phone_with(http, seed, identity)
}

/// A phone on `http` speaking for `identity`, keeping its accepted heads in `checkpoints`.
fn phone_over_checkpoints(
    http: impl HttpClient + 'static,
    seed: u8,
    identity: Option<String>,
    checkpoints: impl LogCheckpoints + 'static,
) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(
        ViaStore::new(
            Box::new(http),
            Box::new(key),
            Box::new(enc),
            Box::new(SystemClock),
            Box::new(OsRandom),
            StoreEndpoint {
                url: STORE_URL.to_string(),
                keys: store_keys(),
            },
            identity,
        )
        .with_checkpoints(Box::new(checkpoints)),
    )
}

/// A phone on any `HttpClient`.
fn phone_with(
    http: impl HttpClient + 'static,
    seed: u8,
    identity: Option<String>,
) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(ViaStore::new(
        Box::new(http),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: store_keys(),
        },
        identity,
    ))
}

/// `log_from` checking only the head's signature is not enough: the head must also name the
/// requested log. Else a store can sign a head under another log's SCID with this log's seq
/// and hash, and the phone takes the events as confirmed under it.
#[tokio::test]
async fn a_signed_head_of_another_log_does_not_confirm_this_one() {
    let (router, _dir) = store();
    let a = phone(&router, 1, None);
    let did_a = create(&a, &MemoryVault::new(), 61).await;
    let b = phone(&router, 2, None);
    let did_b = create(&b, &MemoryVault::new(), 62).await;
    let page_a: Value = serde_json::from_slice(&log_page(&router, scid(&did_a)).await).unwrap();
    let foreign = StoreKey::from_secret(STORE_SECRET).sign_head(
        scid(&did_b),
        page_a["head"]["seq"].as_u64().unwrap(),
        page_a["head"]["hash"].as_str().unwrap(),
        page_a["head"]["time"].as_u64().unwrap(),
    );

    let lying = LyingHttp {
        inner: RouterHttp {
            router: router.clone(),
        },
        scid: Rc::new(RefCell::new(scid(&did_a).to_string())),
        foreign_head: Rc::new(RefCell::new(Some(serde_json::to_value(foreign).unwrap()))),
        replay: Rc::new(RefCell::new(None)),
    };
    let fooled = phone_over(lying, 1, Some(scid(&did_a).to_string()));
    let answer = fooled.rpc().call("identity.status", json!({})).await;
    assert!(
        answer.is_err(),
        "a head of another log confirmed this one: {answer:?}"
    );
    let message = answer.unwrap_err().message;
    assert!(message.contains("names another log"), "{message}");
}

/// Without a checkpoint, after the phone has seen the log at seq 1 a store could serve the
/// (validly signed) page of seq 0 again and take the phone back to the older history.
#[tokio::test]
async fn a_lower_signed_head_after_a_newer_one_is_refused() {
    let (router, _dir) = store();
    let lied_about = Rc::new(RefCell::new(String::new()));
    let replay = Rc::new(RefCell::new(None));
    let lying = LyingHttp {
        inner: RouterHttp {
            router: router.clone(),
        },
        scid: lied_about.clone(),
        foreign_head: Rc::new(RefCell::new(None)),
        replay: replay.clone(),
    };
    // The holder's own transport is the lying one; it is honest until `replay` is set.
    let holder_vault = MemoryVault::new();
    let holder = phone_over(lying, 1, None);
    let did = create(&holder, &holder_vault, 63).await;
    let old_page = log_page(&router, scid(&did)).await;
    assert_eq!(
        serde_json::from_slice::<Value>(&old_page).unwrap()["head"]["seq"],
        json!(0)
    );

    // The log grows to seq 1 (a device joins), and the holder reads it there.
    let other = phone(&router, 8, None);
    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed = claim(&other, &flow.offer_string(), None).await;
    accept(&other, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("Other", DeviceKind::PhoneApp), false)
        .await
        .unwrap();
    join_status(&other, &claimed["offerId"]).await;
    let status = holder
        .rpc()
        .call("identity.status", json!({}))
        .await
        .unwrap();
    assert_eq!(status["head"]["seq"], json!(1), "{status}");

    // The store serves the seq-0 page again.
    *lied_about.borrow_mut() = scid(&did).to_string();
    *replay.borrow_mut() = Some(old_page);
    let answer = holder.rpc().call("identity.status", json!({})).await;
    assert!(
        answer.is_err(),
        "the phone went back to seq 0 after reading seq 1: {answer:?}"
    );
}

/// `identity.log`, the path the flows read the log through (`request::log_of`), needs more than
/// `log_from`, which checks the head's signature and its SCID: also the binding to the folded
/// log and the checkpoint. Here the store serves the seq-0 events under the log's own (validly
/// signed) seq-1 head: the read must fail. Then the checkpoint: after the holder read seq 1,
/// the seq-0 page replayed is refused, until `identity.resetLog` names this identity (a reset
/// of another identity changes nothing).
#[tokio::test]
async fn identity_log_binds_the_head_to_the_events_and_keeps_the_checkpoint() {
    let (router, _dir) = store();
    let lied_about = Rc::new(RefCell::new(String::new()));
    let replay = Rc::new(RefCell::new(None));
    let lying = LyingHttp {
        inner: RouterHttp {
            router: router.clone(),
        },
        scid: lied_about.clone(),
        foreign_head: Rc::new(RefCell::new(None)),
        replay: replay.clone(),
    };
    let holder_vault = MemoryVault::new();
    let holder = phone_over(lying, 1, None);
    let did = create(&holder, &holder_vault, 73).await;
    let other_did = create(&phone(&router, 2, None), &MemoryVault::new(), 74).await;
    let old_page = log_page(&router, scid(&did)).await;

    // The log grows to seq 1, and the holder reads it there.
    let other = phone(&router, 8, None);
    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed = claim(&other, &flow.offer_string(), None).await;
    accept(&other, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("Other", DeviceKind::PhoneApp), false)
        .await
        .unwrap();
    join_status(&other, &claimed["offerId"]).await;
    let read = |from: u64| {
        holder
            .rpc()
            .call("identity.log", json!({ "did": did, "from": from }))
    };
    let at_one = read(0).await.unwrap();
    assert_eq!(at_one["head"]["seq"], json!(1), "{at_one}");
    let new_page: Value = serde_json::from_slice(&log_page(&router, scid(&did)).await).unwrap();

    // The seq-0 events under the seq-1 head: a valid head of this log, not of these events.
    let mut mismatched: Value = serde_json::from_slice(&old_page).unwrap();
    mismatched["head"] = new_page["head"].clone();
    *lied_about.borrow_mut() = scid(&did).to_string();
    *replay.borrow_mut() = Some(serde_json::to_vec(&mismatched).unwrap());
    let answer = read(0).await;
    assert!(
        answer.is_err(),
        "identity.log confirmed seq-0 events under the seq-1 head: {answer:?}"
    );

    // The seq-0 page as the store once served it: under the seq 1 read before.
    *replay.borrow_mut() = Some(old_page);
    let answer = read(0).await;
    assert!(
        answer.is_err(),
        "identity.log went back to seq 0 after reading seq 1: {answer:?}"
    );
    holder
        .rpc()
        .call("identity.resetLog", json!({ "did": other_did }))
        .await
        .unwrap();
    assert!(
        read(0).await.is_err(),
        "a reset of another identity let it through"
    );
    holder
        .rpc()
        .call("identity.resetLog", json!({ "did": did }))
        .await
        .unwrap();
    let back = read(0).await.unwrap();
    assert_eq!(back["head"]["seq"], json!(0), "{back}");
}

/// A `HttpClient` over the router that answers every `GET /v1/keys/{key}` with a chosen
/// `did` — a key index whose answer does not come from the logs — and that can fail every
/// log read (`fail_logs`).
struct LyingIndexHttp {
    inner: RouterHttp,
    /// The `did` every key-index answer names.
    did: String,
    /// While set, `GET /v1/logs/…` is a transport error.
    fail_logs: Rc<Cell<bool>>,
}

#[async_trait(?Send)]
impl HttpClient for LyingIndexHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        if request.method == "GET" {
            if request.url.starts_with(&format!("{STORE_URL}/v1/keys/")) {
                return Ok(HttpResponse {
                    status: 200,
                    headers: Vec::new(),
                    body: serde_json::to_vec(&json!({
                        "did": self.did,
                        "keyId": "d1",
                        "added": 0,
                        "head": {
                            "scid": "", "seq": 0, "hash": "",
                            "time": 0, "store": "", "sig": "",
                        },
                    }))
                    .unwrap(),
                });
            }
            if self.fail_logs.get() && request.url.starts_with(&format!("{STORE_URL}/v1/logs/")) {
                return Err(HttpError("the connection was refused".into()));
            }
        }
        self.inner.send(request).await
    }
}

/// The key index's answer binds nothing, whether it is false or true: only a stored binding,
/// a create or an accepted claim does. A claim and a create stay possible.
#[tokio::test]
async fn an_index_answer_naming_another_identity_binds_nothing() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did_a = create(&holder, &holder_vault, 81).await;

    // The index answers the other identity for every key.
    let fresh = phone_with(
        LyingIndexHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            did: did_a.clone(),
            fail_logs: Rc::new(Cell::new(false)),
        },
        20,
        None,
    );
    assert_unbound(&fresh).await;

    // A claim is still possible (no false `already-linked`): the holder opens an offer,
    // the phone claims it.
    let flow = open_offer(&holder, &holder_vault, &did_a, &OsRandom).await;
    let claimed = claim(&fresh, &flow.offer_string(), None).await;
    assert_eq!(claimed["did"].as_str().unwrap(), did_a);

    // And a create: `cosignIncept` and `publish` are not refused, and the publish binds.
    let did_new = create(&fresh, &MemoryVault::new(), 82).await;
    assert_eq!(fresh.rpc().identity().as_deref(), Some(scid(&did_new)));
    assert_eq!(status(&fresh).await["did"], json!(did_new));
}

/// Binding the signed head's seq and hash to the folded log, and the head's `scid` label to the
/// SCID read (`check_head`), does not compare the folded log's own, self-certifying SCID with
/// the one read. A store whose signing key is compromised labels a genuine log that lists this
/// device's key with another SCID (the head names it, signed). The folded log's SCID must be
/// the one read.
#[tokio::test]
async fn a_genuine_log_relabelled_with_another_scid_is_refused() {
    let (router, _dir) = store();
    // This device's key (seed 1) is in A's log; B's is another identity's.
    let did_a = create(&phone(&router, 1, None), &MemoryVault::new(), 84).await;
    let did_b = create(&phone(&router, 2, None), &MemoryVault::new(), 85).await;
    let (scid_a, scid_b) = (scid(&did_a), scid(&did_b));

    // A's genuine page, under a head labelled B and signed with the store's own key.
    let mut relabelled: Value = serde_json::from_slice(&log_page(&router, scid_a).await).unwrap();
    let head_a = relabelled["head"].clone();
    relabelled["head"] = serde_json::to_value(StoreKey::from_secret(STORE_SECRET).sign_head(
        scid_b,
        head_a["seq"].as_u64().unwrap(),
        head_a["hash"].as_str().unwrap(),
        head_a["time"].as_u64().unwrap(),
    ))
    .unwrap();

    let fooled = phone_over(
        LyingHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            scid: Rc::new(RefCell::new(scid_b.to_string())),
            foreign_head: Rc::new(RefCell::new(None)),
            replay: Rc::new(RefCell::new(Some(serde_json::to_vec(&relabelled).unwrap()))),
        },
        1,
        Some(scid_b.to_string()),
    );
    let answer = fooled.rpc().call("identity.status", json!({})).await;
    assert!(
        answer.is_err(),
        "a relabelled log was read as another SCID's: {answer:?}"
    );
    let message = answer.unwrap_err().message;
    assert!(message.starts_with("bad-log"), "{message}");
}

/// An accepted claim whose log the store will not serve installs nothing — no binding is
/// cached or exposed.
#[tokio::test]
async fn an_accepted_claim_whose_log_fails_to_read_binds_nothing() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did_a = create(&holder, &holder_vault, 83).await;
    let flow = open_offer(&holder, &holder_vault, &did_a, &OsRandom).await;

    let fail_logs = Rc::new(Cell::new(false));
    let fresh = phone_with(
        LyingIndexHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            did: did_a.clone(),
            fail_logs: fail_logs.clone(),
        },
        21,
        None,
    );
    let claimed = claim(&fresh, &flow.offer_string(), None).await;
    accept(&fresh, &claimed["offerId"]).await;
    confirm(&flow).await;

    fail_logs.set(true);
    let answer = fresh.rpc().call("identity.status", json!({})).await;
    assert!(answer.is_err(), "the failed read was ignored: {answer:?}");
    assert_eq!(
        fresh.rpc().identity(),
        None,
        "an unread log installed a binding"
    );
}

/// A `HttpClient` that answers each `GET` of a paged route itself — `make_page` computes the
/// body for the requested cursor, the number after `prefix` — and passes everything else to
/// the router. A store whose log pages never reach the head it signs, whose head moves
/// mid-read, or whose log or inbox pages run past the byte budget. Past 100 pages it refuses, so a client without a page cap
/// fails here instead of hanging the test.
struct PagingHttp {
    inner: RouterHttp,
    /// The paged route's URL up to its cursor.
    prefix: String,
    /// The page body for a requested cursor, as the store would serve it.
    make_page: Rc<dyn Fn(u64) -> Vec<u8>>,
    /// How many pages were served.
    served: Rc<Cell<usize>>,
}

#[async_trait(?Send)]
impl HttpClient for PagingHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        if request.method == "GET" && request.url.starts_with(&self.prefix) {
            let cursor: u64 = request.url[self.prefix.len()..]
                .parse()
                .expect("the cursor is a seq");
            self.served.set(self.served.get() + 1);
            if self.served.get() > 100 {
                return Err(HttpError("the fake store gave up".into()));
            }
            return Ok(HttpResponse {
                status: 200,
                headers: Vec::new(),
                body: (self.make_page)(cursor),
            });
        }
        self.inner.send(request).await
    }
}

/// The paged log route of `did`, up to its cursor.
fn log_prefix(did: &str) -> String {
    format!("{STORE_URL}/v1/logs/{}?from=", scid(did))
}

/// `page` (a real log page, as `log_page` serves it) reshaped: the events and the head's
/// seq replaced; `head_hash` changes the head's hash (and so the head) when given.
fn fake_page(page: &Value, events: Value, head_seq: u64, head_hash: Option<String>) -> Vec<u8> {
    let mut page = page.clone();
    page["appendedAt"] = json!(vec![0; events.as_array().map(Vec::len).unwrap_or_default()]);
    page["events"] = events;
    page["head"]["seq"] = json!(head_seq);
    if let Some(hash) = head_hash {
        page["head"]["hash"] = json!(hash);
    }
    serde_json::to_vec(&page).unwrap()
}

/// `log_from` pages until the served events pass the page's head seq, so a store that signs a
/// head its pages never reach could keep the client reading forever. The read is bounded: a
/// strictly advancing cursor, at most 64 pages (the executor's `MAX_PAGES`), then the read is
/// refused (before the fake store's own 100-page give-up).
#[tokio::test]
async fn a_log_whose_pages_never_reach_the_head_is_refused() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let did = create(&holder, &MemoryVault::new(), 91).await;
    let page: Value = serde_json::from_slice(&log_page(&router, scid(&did)).await).unwrap();

    // Every page serves one "event" at the cursor and signs a head at seq 1_000_000: the
    // read advances strictly and never reaches it.
    let served = Rc::new(Cell::new(0));
    let e = phone_with(
        PagingHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            prefix: log_prefix(&did),
            served: served.clone(),
            make_page: Rc::new(move |from| {
                fake_page(&page, json!([{ "seq": from }]), 1_000_000, None)
            }),
        },
        30,
        None,
    );
    let answer = e.rpc().call("identity.log", json!({ "did": did })).await;
    let message = answer.expect_err("the read must end").message;
    assert!(message.contains("pages"), "{message}");
    assert_eq!(served.get(), 64, "the read stops at the page cap");
}

/// The head a read checks at the end is the last page's, so that check alone never catches a
/// store that moves it between pages (a different signature over another statement). One read
/// wants one head across all pages.
#[tokio::test]
async fn a_head_that_moves_between_pages_is_refused() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let did = create(&holder, &MemoryVault::new(), 92).await;
    let page: Value = serde_json::from_slice(&log_page(&router, scid(&did)).await).unwrap();

    // The head's seq stays at 5 but its hash changes every page: the read can never hold
    // one confirmed head.
    let e = phone_with(
        PagingHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            prefix: log_prefix(&did),
            served: Rc::new(Cell::new(0)),
            make_page: Rc::new(move |from| {
                fake_page(
                    &page,
                    json!([{ "seq": from }]),
                    5,
                    Some(format!("hash-{from}")),
                )
            }),
        },
        30,
        None,
    );
    let answer = e.rpc().call("identity.log", json!({ "did": did })).await;
    let message = answer
        .expect_err("a moved head is no confirmed log")
        .message;
    assert!(
        message.contains("changed"),
        "the failure names the moved head: {message}"
    );
}

/// A store that serves the same old events on every page never advances the
/// read; the cursor must advance strictly.
#[tokio::test]
async fn a_log_page_that_does_not_advance_is_refused() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let did = create(&holder, &MemoryVault::new(), 93).await;
    let page: Value = serde_json::from_slice(&log_page(&router, scid(&did)).await).unwrap();

    // Every page serves the seq-0 "event" again under a head at seq 5.
    let served = Rc::new(Cell::new(0));
    let e = phone_with(
        PagingHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            prefix: log_prefix(&did),
            served: served.clone(),
            make_page: Rc::new(move |_| fake_page(&page, json!([{ "seq": 0 }]), 5, None)),
        },
        30,
        None,
    );
    let answer = e.rpc().call("identity.log", json!({ "did": did })).await;
    let message = answer.expect_err("no progress is no read").message;
    assert!(message.contains("advance"), "{message}");
    assert_eq!(
        served.get(),
        2,
        "the second page is the first that cannot advance"
    );
}

/// A reply's size is bounded per page; what a read holds over all its pages is bounded by the
/// executor's 32 MiB (`MAX_STORE_LOG_BYTES`), copies included.
#[tokio::test]
async fn a_log_past_the_byte_budget_is_refused() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let did = create(&holder, &MemoryVault::new(), 94).await;
    let page: Value = serde_json::from_slice(&log_page(&router, scid(&did)).await).unwrap();

    // Each page is padded (trailing whitespace parses) to the per-reply maximum; the
    // second page passes 32 MiB together with the first.
    let mut padded = fake_page(&page, json!([{ "seq": 0 }]), 5, None);
    padded.resize(ad4m_ldk::identity::MAX_LOG_PAGE_BYTES, b' ');
    let served = Rc::new(Cell::new(0));
    let e = phone_with(
        PagingHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            prefix: log_prefix(&did),
            served: served.clone(),
            make_page: Rc::new(move |_| padded.clone()),
        },
        30,
        None,
    );
    let answer = e.rpc().call("identity.log", json!({ "did": did })).await;
    let message = answer
        .expect_err("a read past the budget is refused")
        .message;
    assert!(message.contains("bytes"), "{message}");
    assert_eq!(served.get(), 2);
}

/// The joined inbox is bounded in bytes over its pages, not only per reply. An honest store
/// serves at most `MAX_INBOX_PAGE_BYTES` a page, so a full round of such pages is read; a
/// store that serves per-reply maxima is refused at the second page.
#[tokio::test]
async fn a_joined_inbox_past_the_byte_budget_is_refused() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let did = create(&holder, &MemoryVault::new(), 96).await;
    let key_id = status(&holder).await["keyId"].as_str().unwrap().to_string();
    // The inbox read over pages of `page_bytes` (trailing whitespace parses), and how many
    // were served.
    let read = |page_bytes: usize| {
        let served = Rc::new(Cell::new(0));
        let e = phone_with(
            PagingHttp {
                inner: RouterHttp {
                    router: router.clone(),
                },
                prefix: format!("{STORE_URL}/v1/inbox/{}/{key_id}?after=", scid(&did)),
                served: served.clone(),
                make_page: Rc::new(move |after| {
                    let message = json!({
                        "id": format!("m{after}"),
                        "seq": after + 1,
                        "sealed": "no sealed message",
                        "storedAt": 0,
                        "expires": 0,
                    });
                    let mut body = serde_json::to_vec(&json!([message])).unwrap();
                    body.resize(page_bytes, b' ');
                    body
                }),
            },
            1,
            Some(scid(&did).to_string()),
        );
        async move {
            let answer = e.rpc().call("identity.inbox", json!({})).await;
            (answer, served.get())
        }
    };

    let (answer, served) = read(ad4m_ldk::identity::MAX_INBOX_PAGE_BYTES).await;
    answer.expect("a full round of the store's largest pages is read");
    assert_eq!(served, 8);

    let (answer, served) = read(ad4m_ldk::identity::MAX_LOG_PAGE_BYTES).await;
    let message = answer
        .expect_err("a read past the budget is refused")
        .message;
    assert!(message.contains("bytes"), "{message}");
    assert_eq!(served, 2);
}

/// Answers every request with `status` and a body one byte past the per-reply maximum.
struct OversizedHttp {
    status: u16,
}

#[async_trait(?Send)]
impl HttpClient for OversizedHttp {
    async fn send(&self, _: HttpRequest) -> Result<HttpResponse, HttpError> {
        Ok(HttpResponse {
            status: self.status,
            headers: Vec::new(),
            body: vec![b' '; ad4m_ldk::identity::MAX_LOG_PAGE_BYTES + 1],
        })
    }
}

/// An error status stays what it is whatever its body's size: a flow keeps a push for retry on
/// 5xx and 429 only, so an oversized error page must not read as a refusal, nor a refusal as
/// anything else.
#[tokio::test]
async fn an_oversized_error_reply_keeps_its_status() {
    let (router, _dir) = store();
    let did = create(&phone(&router, 1, None), &MemoryVault::new(), 95).await;
    // The code a call answers over a store whose every reply is oversized.
    let code = |status: u16| {
        let e = phone_with(OversizedHttp { status }, 31, None);
        let did = did.clone();
        async move {
            e.rpc()
                .call("identity.log", json!({ "did": did }))
                .await
                .expect_err("an oversized reply is no answer")
                .code
        }
    };
    assert_eq!(code(500).await, 503);
    assert_eq!(code(503).await, 503);
    assert_eq!(code(429).await, 429);
    assert_eq!(code(400).await, 400);
    assert_eq!(code(404).await, 404);
    // A success too large to read: the size is the refusal.
    assert_eq!(code(200).await, 400);
}

/// A derived `Debug` on `HttpRequest` would print the signed `X-Coasys-*` headers and the body
/// (claim secrets, sealed messages) into any log a transport writes.
#[test]
fn a_request_debug_never_prints_headers_or_body() {
    let request = HttpRequest {
        method: "POST".into(),
        url: format!("{STORE_URL}/v1/offers/scid/offer/claim"),
        headers: vec![
            ("x-coasys-request".into(), "the-signed-request".into()),
            ("content-type".into(), "application/json".into()),
        ],
        body: b"{\"s\":\"the-claim-secret\"}".to_vec(),
    };
    let debug = format!("{request:?}");
    assert!(!debug.contains("the-signed-request"), "{debug}");
    assert!(!debug.contains("the-claim-secret"), "{debug}");
}

/// `identity.keyOwner` maps a store `404` — a key in no log — to `null` (its documented
/// contract), not to the error path, so a restore from words whose `m0` no identity has answers
/// `NotTheseWords` instead of an RPC failure.
#[tokio::test]
async fn a_key_in_no_log_answers_null_and_the_restore_not_these_words() {
    use ad4m_identity_client::flows::restore::RestoreFlow;

    let (router, _dir) = store();
    let e = phone(&router, 22, None);

    // A device key in no log: `keyOwner` answers `null`.
    let key = ad4m_hash_chain::encode_ed25519_multikey(
        SigningKey::from_bytes(&[99; 32]).verifying_key().as_bytes(),
    );
    let owner = e.key_owner(&key).await.unwrap();
    assert!(owner.is_none(), "a key in no log answers null: {owner:?}");

    // Words whose master #0 sits in no log: the restore names them, not an RPC error.
    let vault = MemoryVault::new();
    let refusal = RestoreFlow::start(
        &e,
        &vault,
        words::from_entropy(&[230; 16]).phrase(),
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(refusal) = refusal else {
        panic!("words of no identity are refused")
    };
    assert!(
        matches!(refusal, ClientError::NotTheseWords(_)),
        "{refusal}"
    );
}

/// An accepted-head checkpoint held only in the `ViaStore` instance would be forgotten on a
/// restart (a new `ViaStore` over the same surface state), and a store could replay the older
/// page again. The checkpoint is a caller-supplied port: a persisting one keeps the refusal
/// across `ViaStore`s.
#[tokio::test]
async fn a_checkpoint_kept_by_the_port_survives_a_new_via_store() {
    let (router, _dir) = store();
    let lied_about = Rc::new(RefCell::new(String::new()));
    let replay = Rc::new(RefCell::new(None));
    let http = || LyingHttp {
        inner: RouterHttp {
            router: router.clone(),
        },
        scid: lied_about.clone(),
        foreign_head: Rc::new(RefCell::new(None)),
        replay: replay.clone(),
    };
    let port = MemoryCheckpoints::default();
    let holder_vault = MemoryVault::new();
    let holder = phone_over_checkpoints(http(), 1, None, port.clone());
    let did = create(&holder, &holder_vault, 95).await;
    let old_page = log_page(&router, scid(&did)).await;
    assert_eq!(
        serde_json::from_slice::<Value>(&old_page).unwrap()["head"]["seq"],
        json!(0)
    );

    // The log grows to seq 1 (a device joins), and the holder reads it there.
    let other = phone(&router, 8, None);
    let flow = LinkFlow::open(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed = claim(&other, &flow.offer_string(), None).await;
    accept(&other, &claimed["offerId"]).await;
    let seen = flow.wait_for_claim().await.unwrap();
    flow.confirm(&seen, entry("Other", DeviceKind::PhoneApp), false)
        .await
        .unwrap();
    join_status(&other, &claimed["offerId"]).await;
    let at_one = status(&holder).await;
    assert_eq!(at_one["head"]["seq"], json!(1), "{at_one}");

    // A restart: a new `ViaStore` over the same port. The store replays the seq-0 page —
    // the port's checkpoint still refuses it.
    *lied_about.borrow_mut() = scid(&did).to_string();
    *replay.borrow_mut() = Some(old_page);
    let stored = Some(scid(&did).to_string());
    let restarted = phone_over_checkpoints(http(), 1, stored.clone(), port);
    let answer = restarted.rpc().call("identity.status", json!({})).await;
    let message = answer
        .expect_err("the replayed seq-0 page stays refused across a restart")
        .message;
    assert!(message.contains("store-behind"), "{message}");

    // A port that kept nothing (the in-memory default after a real restart without
    // persistence) accepts the same page: the refusal lived in the port.
    let fresh = phone_over_checkpoints(http(), 1, stored, MemoryCheckpoints::default());
    let forgotten = status(&fresh).await;
    assert_eq!(forgotten["head"]["seq"], json!(0), "{forgotten}");
}

/// A checkpoint port whose storage fails (a persistent adapter's disk error): the phone fails
/// closed, it admits no log it cannot hold to its checkpoint, and `identity.resetLog` reports
/// the failure rather than pretending to forget. The port returns errors so that a persistent
/// adapter (as WE's) has a channel for them.
struct BrokenCheckpoints;

impl LogCheckpoints for BrokenCheckpoints {
    fn get(&self, _scid: &str) -> Result<Option<Checkpoint>, CheckpointError> {
        Err(CheckpointError("the disk is full".into()))
    }

    fn set(&self, _scid: &str, _checkpoint: Checkpoint) -> Result<(), CheckpointError> {
        Err(CheckpointError("the disk is full".into()))
    }

    fn forget(&self, _scid: &str) -> Result<(), CheckpointError> {
        Err(CheckpointError("the disk is full".into()))
    }
}

/// A checkpoint port that holds nothing for a log and cannot write one.
struct UnwritableCheckpoints;

impl LogCheckpoints for UnwritableCheckpoints {
    fn get(&self, _scid: &str) -> Result<Option<Checkpoint>, CheckpointError> {
        Ok(None)
    }

    fn set(&self, _scid: &str, _checkpoint: Checkpoint) -> Result<(), CheckpointError> {
        Err(CheckpointError("the disk is full".into()))
    }

    fn forget(&self, _scid: &str) -> Result<(), CheckpointError> {
        Ok(())
    }
}

#[tokio::test]
async fn a_checkpoint_port_that_fails_closes_the_read() {
    let (router, _dir) = store();
    let did = create(&phone(&router, 1, None), &MemoryVault::new(), 81).await;
    let http = || RouterHttp {
        router: router.clone(),
    };
    let broken = phone_over_checkpoints(http(), 1, None, BrokenCheckpoints);
    let read = broken
        .rpc()
        .call("identity.log", json!({ "did": did, "from": 0 }))
        .await;
    assert!(
        matches!(&read, Err(e) if e.code == 503 && e.message.contains("checkpoints")),
        "{read:?}"
    );
    let reset = broken
        .rpc()
        .call("identity.resetLog", json!({ "did": did }))
        .await;
    assert!(
        matches!(&reset, Err(e) if e.code == 503 && e.message.contains("checkpoints")),
        "{reset:?}"
    );
    // A log that folds and whose checkpoint cannot be written is not admitted either.
    let unwritable = phone_over_checkpoints(http(), 1, None, UnwritableCheckpoints);
    let read = unwritable
        .rpc()
        .call("identity.log", json!({ "did": did, "from": 0 }))
        .await;
    assert!(
        matches!(&read, Err(e) if e.code == 503 && e.message.contains("checkpoints")),
        "{read:?}"
    );
    // The same phone over a working port reads fine: the failure was the port's.
    let working = phone_over_checkpoints(http(), 1, None, MemoryCheckpoints::default());
    assert!(working
        .rpc()
        .call("identity.log", json!({ "did": did, "from": 0 }))
        .await
        .is_ok());
}

/// What a [`FaultHttp`] does to the traffic.
#[derive(Clone, Copy, PartialEq)]
enum Fault {
    None,
    /// No request reaches the store.
    Offline,
    /// A claim does not reach the store.
    ClaimDropped,
    /// The store takes an append, then refuses every log read after it.
    NoLogAfterAppend,
    /// The store takes an append and answers it with more than a reply may hold.
    OversizedAppendReply,
    /// An append is answered `400` with more than a reply may hold; the store takes nothing.
    OversizedAppendRefusal,
    /// A joined inbox page holds one message.
    OneMessagePages,
    /// As `OneMessagePages`, and the first page's message does not open.
    FirstPageDoesNotOpen,
    /// Every event of a log page claims the last seq a number holds.
    LastSeq,
}

/// The router behind a [`GateHttp`], with the fault the test sets.
struct FaultHttp {
    inner: GateHttp,
    fault: Rc<Cell<Fault>>,
    appended: Cell<bool>,
}

#[async_trait(?Send)]
impl HttpClient for FaultHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let fault = self.fault.get();
        let lost = || HttpError("the connection dropped".to_string());
        let url = request.url.clone();
        let get = request.method == "GET";
        let append = request.method == "POST" && url.ends_with("/events");
        let claim = request.method == "POST" && url.ends_with("/claim");
        let logs = get && url.contains("/v1/logs/");
        let joined = get && url.contains("/v1/inbox/") && !url.contains("/v1/inbox/pre/");
        if fault == Fault::Offline || (fault == Fault::ClaimDropped && claim) {
            return Err(lost());
        }
        if fault == Fault::NoLogAfterAppend && logs && self.appended.get() {
            return Ok(HttpResponse {
                status: 400,
                headers: Vec::new(),
                body: br#"{"error":"too-large"}"#.to_vec(),
            });
        }
        if fault == Fault::OversizedAppendRefusal && append {
            return Ok(HttpResponse {
                status: 400,
                headers: Vec::new(),
                body: vec![b' '; ad4m_ldk::identity::MAX_LOG_PAGE_BYTES + 1],
            });
        }
        let mut response = self.inner.send(request).await?;
        if append {
            self.appended.set(true);
        }
        match fault {
            Fault::OversizedAppendReply if append => {
                // Past `ViaStore`'s `MAX_REPLY_BYTES`.
                response.body.resize(32 * 1024 * 1024, b' ');
            }
            Fault::OneMessagePages | Fault::FirstPageDoesNotOpen if joined => {
                let mut listed: Vec<Value> = serde_json::from_slice(&response.body).unwrap();
                listed.truncate(1);
                let first = !url.contains("after=") || url.ends_with("after=0");
                if fault == Fault::FirstPageDoesNotOpen && first {
                    for message in &mut listed {
                        message["sealed"] = json!("no sealed message");
                    }
                }
                response.body = serde_json::to_vec(&listed).unwrap();
            }
            Fault::LastSeq if logs => {
                let mut page: Value = serde_json::from_slice(&response.body).unwrap();
                for event in page["events"].as_array_mut().unwrap() {
                    event["seq"] = json!(u64::MAX);
                }
                response.body = serde_json::to_vec(&page).unwrap();
            }
            _ => {}
        }
        Ok(response)
    }
}

/// A phone whose traffic the test faults and holds.
fn faulty_phone(router: &Router, seed: u8) -> (ViaExecutor<ViaStore>, Rc<Cell<Fault>>, Rc<Gate>) {
    let fault = Rc::new(Cell::new(Fault::None));
    let gate = Rc::new(Gate::default());
    let http = FaultHttp {
        inner: GateHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            gate: gate.clone(),
        },
        fault: fault.clone(),
        appended: Cell::new(false),
    };
    (phone_with(http, seed, None), fault, gate)
}

/// `identity.publish` of `events`.
async fn publish(e: &ViaExecutor<ViaStore>, events: &Value) -> Result<Value, RpcError> {
    e.rpc()
        .call("identity.publish", json!({ "events": events }))
        .await
}

// The store took the append; what the log read after it answers says nothing about that, so
// the publish is not refused (a flow would discard what it staged for it).
#[tokio::test]
async fn a_publish_whose_confirmation_cannot_be_read_is_no_refusal() {
    let (elsewhere, _dir_elsewhere) = store();
    let author = phone(&elsewhere, 1, None);
    let did = create(&author, &MemoryVault::new(), 70).await;
    let events = serde_json::to_value(author.events(&did).await.unwrap()).unwrap();

    let (router, _dir) = store();
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 1);
    fault.set(Fault::NoLogAfterAppend);
    // A fresh append, then the same events again (the `409` path).
    for attempt in ["appended", "held already"] {
        let refused = publish(&phone_rpc, &events).await.unwrap_err();
        assert!(refused.code >= 500, "{attempt}: {refused}");
    }
    fault.set(Fault::None);
    publish(&phone_rpc, &events).await.unwrap();
}

// The store took a rotation and its reply is too large to read: that refuses nothing, so the
// flow finds the event in the log and the rotation stands, with its new key kept.
#[tokio::test]
async fn a_rotation_answered_with_an_oversized_reply_stands() {
    let (router, _dir) = store();
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 1);
    let vault = MemoryVault::new();
    let did = create(&phone_rpc, &vault, 77).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();

    fault.set(Fault::OversizedAppendReply);
    let words = words::from_entropy(&[77; 16]);
    let rotated = rotate(
        &phone_rpc,
        &vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(rotated.index, 1);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
}

// A `400` is the store's refusal whatever its body's size: the rotation fails, discards the key
// it staged, and no later flow sends the refused event again.
#[tokio::test]
async fn a_rotation_refused_with_an_oversized_reply_is_not_sent_again() {
    let (router, _dir) = store();
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 1);
    let vault = MemoryVault::new();
    let did = create(&phone_rpc, &vault, 78).await;

    fault.set(Fault::OversizedAppendRefusal);
    let words = words::from_entropy(&[78; 16]);
    let refused = rotate(
        &phone_rpc,
        &vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .map(|rotated| rotated.index)
    .expect_err("the store refused the rotation");
    assert!(
        matches!(&refused, ClientError::Rpc(e) if e.code == 400),
        "{refused}"
    );
    assert_eq!(vault.staged_index(scid(&did)).unwrap(), None);
    let kept = vault
        .pending_publish(scid(&did))
        .unwrap()
        .expect("the refused rotation stays kept");
    let place = Head {
        seq: kept.seq,
        hash: event_hash(&kept).unwrap(),
    };
    assert_eq!(place.seq, 1);
    assert!(vault.publish_refused(scid(&did), &place).unwrap());

    // A link's `add` would first send what the master still keeps to send. It sends nothing:
    // the kept rotation is marked refused, and its seq stays used, as after any `400`.
    fault.set(Fault::None);
    let opened = LinkFlow::open(
        &phone_rpc,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(opened, Err(ClientError::ServedLog { served: 0, used: 1 })),
        "the link opens on no log the rotation reached"
    );
    assert_eq!(phone_rpc.events(&did).await.unwrap().len(), 1);
}

// A claim that has bound nothing is cancelled even while the store cannot be reached, and a
// confirm that lands after it binds nothing.
#[tokio::test]
async fn a_claim_is_cancelled_while_the_store_is_unreachable() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 71).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 2);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;

    fault.set(Fault::Offline);
    cancel(&phone_rpc, &claimed["offerId"]).await;
    fault.set(Fault::None);

    confirm(&flow).await;
    assert_no_claim(&phone_rpc, &claimed["offerId"]).await;
    assert_unbound(&phone_rpc).await;
}

// A claim cancelled while `joinStatus` reads the log of a spent offer is not answered.
#[tokio::test]
async fn a_claim_cancelled_during_the_spent_log_read_is_not_answered() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 72).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    let (phone_rpc, fault, gate) = faulty_phone(&router, 2);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    confirm(&flow).await;

    let (reached, release) = gate.hold("/v1/logs/");
    let (answer, ()) = tokio::join!(
        phone_rpc.rpc().call(
            "identity.joinStatus",
            json!({ "offerId": claimed["offerId"] })
        ),
        async {
            reached.await;
            fault.set(Fault::Offline);
            cancel(&phone_rpc, &claimed["offerId"]).await;
            fault.set(Fault::None);
            release.send(()).unwrap();
        }
    );

    let refused = answer.unwrap_err();
    assert_eq!(refused.code, 404, "{refused}");
    assert_eq!(phone_rpc.rpc().identity(), None);
}

// The joined inbox is read over its pages: a message on a later page is listed, and a master
// key there is taken.
#[tokio::test]
async fn a_master_key_on_a_later_inbox_page_is_listed_and_taken() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 73).await;
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 2);
    let claimed = claim(&phone_rpc, &flow.offer_string(), None).await;
    accept(&phone_rpc, &claimed["offerId"]).await;
    confirm(&flow).await;
    join_status(&phone_rpc, &claimed["offerId"]).await;

    // Two asks, each answered: two master messages wait.
    for _ in 0..2 {
        let id = ask_for_master(&phone_rpc, None).await.unwrap();
        let listed = holder.requests(0).await.unwrap();
        let request = listed.iter().find(|r| r.id == id).unwrap();
        answer(
            &holder,
            &holder_vault,
            &did,
            request,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
    }

    fault.set(Fault::OneMessagePages);
    assert_eq!(inbox(&phone_rpc).await.len(), 2);
    fault.set(Fault::FirstPageDoesNotOpen);
    let taken = take_master(&phone_rpc, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .expect("the key on the second page");
    assert_eq!(taken.index, 0);
}

// A ticket whose claim got no answer from the store stays for the next read.
#[tokio::test]
async fn a_ticket_whose_claim_does_not_arrive_is_claimed_by_the_next_read() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 74).await;
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 3);
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();
    let _flow = LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    fault.set(Fault::ClaimDropped);
    assert_eq!(inbox(&phone_rpc).await, Vec::<Value>::new());
    fault.set(Fault::None);
    let entries = inbox(&phone_rpc).await;
    assert_eq!(entries.len(), 1, "the ticket waited");
    assert_eq!(entries[0]["did"].as_str().unwrap(), did);
}

// A ticket signed past the head of the log the phone reads is not judged: it stays until the
// log catches up.
#[tokio::test]
async fn a_ticket_signed_past_the_log_read_waits_for_a_newer_log() {
    let (router, _dir) = store();
    let holder = phone(&router, 1, None);
    let holder_vault = MemoryVault::new();
    let did = create(&holder, &holder_vault, 75).await;
    let old_page = log_page(&router, scid(&did)).await;
    // The log moves to seq 1.
    let other = phone(&router, 8, None);
    let flow = open_offer(&holder, &holder_vault, &did, &OsRandom).await;
    claim(&other, &flow.offer_string(), None).await;
    confirm(&flow).await;

    let replay = Rc::new(RefCell::new(Some(old_page)));
    let lying = LyingHttp {
        inner: RouterHttp {
            router: router.clone(),
        },
        scid: Rc::new(RefCell::new(scid(&did).to_string())),
        foreign_head: Rc::new(RefCell::new(None)),
        replay: replay.clone(),
    };
    let phone_rpc = phone_over(lying, 3, None);
    let prepared = phone_rpc
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
        .unwrap();
    let device = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();
    let _scanned = LinkFlow::scan(
        &holder,
        &holder_vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    assert_eq!(inbox(&phone_rpc).await, Vec::<Value>::new());
    *replay.borrow_mut() = None;
    assert_eq!(inbox(&phone_rpc).await.len(), 1, "the ticket waited");
}

// A seq no log reaches is refused, not counted past.
#[tokio::test]
async fn a_log_page_with_the_last_seq_is_refused() {
    let (router, _dir) = store();
    let (phone_rpc, fault, _gate) = faulty_phone(&router, 1);
    let did = create(&phone_rpc, &MemoryVault::new(), 76).await;
    fault.set(Fault::LastSeq);
    let refused = phone_rpc
        .rpc()
        .call("identity.log", json!({ "did": did }))
        .await
        .unwrap_err();
    assert_eq!(refused.code, 502, "{refused}");
}

// With no store key the phone signs nothing and writes nothing, a caller's signed request
// included.
#[tokio::test]
async fn a_phone_with_no_store_key_signs_and_commits_nothing() {
    let (router, _dir) = store();
    let key = SigningKey::from_bytes(&[1; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    let untrusting = ViaStore::new(
        Box::new(RouterHttp { router }),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: Vec::new(),
        },
        None,
    );
    for method in [
        "identity.cosignIncept",
        "identity.publish",
        "identity.openOffer",
        "identity.claimOffer",
        "identity.prepareDevice",
        "identity.inboxAck",
        "identity.inboxPut",
        "identity.recordPut",
        "identity.signHolderFact",
        "identity.postRequest",
        "identity.deleteRequest",
    ] {
        let refused = untrusting.call(method, json!({})).await.unwrap_err();
        assert!(
            refused.message.starts_with("no-store-keys"),
            "{method}: {refused}"
        );
    }
}

/// What the store answers a log read with, besides the real log.
#[derive(Clone, Copy, PartialEq)]
enum LogRead {
    /// The real log.
    Plain,
    /// The real log with one more event, `coasys/2`, after its signed head.
    LaterFormat,
    /// The store cannot be reached.
    Down,
}

/// The test store, whose log reads answer as `mode` says.
struct LogReadHttp {
    inner: RouterHttp,
    mode: Rc<Cell<LogRead>>,
}

#[async_trait(?Send)]
impl HttpClient for LogReadHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        if !request.url.contains("/v1/logs/") {
            return self.inner.send(request).await;
        }
        match self.mode.get() {
            LogRead::Plain => self.inner.send(request).await,
            LogRead::Down => Err(HttpError("the store is down".into())),
            LogRead::LaterFormat => {
                let mut response = self.inner.send(request).await?;
                let mut page: Value = serde_json::from_slice(&response.body).unwrap();
                let seq = page["head"]["seq"].as_u64().unwrap() + 1;
                page["events"]
                    .as_array_mut()
                    .unwrap()
                    .push(json!({ "format": "coasys/2", "seq": seq }));
                response.body = serde_json::to_vec(&page).unwrap();
                Ok(response)
            }
        }
    }
}

/// The phone of `seed` on the store, reading logs as `mode` says.
fn phone_reading(
    router: &Router,
    seed: u8,
    identity: &str,
    mode: &Rc<Cell<LogRead>>,
) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(ViaStore::new(
        Box::new(LogReadHttp {
            inner: RouterHttp {
                router: router.clone(),
            },
            mode: mode.clone(),
        }),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: store_keys(),
        },
        Some(identity.to_string()),
    ))
}

/// A log whose next event the store serves in a later format ends every flow that signs with
/// `NewerFormat`, before anything is signed or published; a store that cannot be reached is
/// the store-unavailable error instead, and the flow works once the log reads again.
#[tokio::test]
async fn a_later_format_in_the_stores_log_is_the_named_error_and_an_outage_is_not() {
    let (router, _dir) = store();
    let mode = Rc::new(Cell::new(LogRead::Plain));
    let a = phone(&router, 1, None);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 71).await;
    let reader = phone_reading(&router, 1, &did, &mode);
    let signer = SigningKey::from_bytes(&[1; 32]);
    let head = reader.events(&did).await.unwrap().len();
    let unlocks = vault.unlocks().len();

    mode.set(LogRead::LaterFormat);
    let later = unlink_self(&reader, &did, &"d1".to_string(), &signer).await;
    assert!(
        matches!(&later, Err(ClientError::NewerFormat { detail }) if detail.contains("coasys/2")),
        "{later:?}"
    );
    let later = revoke(
        &reader,
        &vault,
        &did,
        &["d1".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(later, Err(ClientError::NewerFormat { .. })),
        "{later:?}"
    );
    assert_eq!(
        vault.unlocks().len(),
        unlocks,
        "the master key was not opened"
    );

    mode.set(LogRead::Down);
    let down = unlink_self(&reader, &did, &"d1".to_string(), &signer).await;
    assert!(
        matches!(&down, Err(ClientError::Rpc(e)) if e.code == 503),
        "{down:?}"
    );

    mode.set(LogRead::Plain);
    assert_eq!(
        reader.events(&did).await.unwrap().len(),
        head,
        "nothing was published"
    );
    let done = unlink_self(&reader, &did, &"d1".to_string(), &signer)
        .await
        .unwrap();
    assert_eq!(done.destroy_key, "d1");
}
