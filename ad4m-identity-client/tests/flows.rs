//! The flows against a real `identity-store` (its router, in process, on a temp SQLite file),
//! through a test executor that answers the executor's `identity.*` calls the way
//! `rust-executor/src/identity` does: it holds one device key, co-signs, claims, and passes
//! everything else to the store's routes. The real executor runs these flows in `tests/js`
//! (`identity.test.ts`).
#![cfg(not(target_arch = "wasm32"))]

use std::cell::{Cell, RefCell};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};

use ad4m_hash_chain::{canonical_json, encode_proof_value, hash_bytes};
use ad4m_identity_client::flows::create::{resume, CreateFlow, CreateScreen};
use ad4m_identity_client::flows::link::{Claimed, LinkFlow};
use ad4m_identity_client::flows::master::{
    complete_pending_mark, complete_taken, hold_mark, reattest_recovery, refresh_master,
    remove_master, retry_pushes, send_master, take_master, unlist_lost_master, Refreshed, Taken,
};
use ad4m_identity_client::flows::requests::{
    answer, answer_with_words, ask_confirm_revoke, ask_for_master, check_poster, finish_answer,
    Answered,
};
use ad4m_identity_client::flows::restore::{ListedDevice, RestoreFlow};
use ad4m_identity_client::flows::revoke::{
    finish_revoke, key_id_of, revoke, revoke_and_rotate, PendingRevoke,
};
use ad4m_identity_client::flows::rotate::{rotate, MAX_TRIES};
use ad4m_identity_client::flows::unlink::{unlink_key, unlink_self};
use ad4m_identity_client::record::{self, Change};
use ad4m_identity_client::vault::KeySigner;
use ad4m_identity_client::{
    ClientError, Clock, CustodyNote, EncKey, ExecutorRpc, Head, KeyCalls, MasterSigner, MasterUse,
    MemoryVault, OsRandom, PendingPush, Random, RpcError, SoftEncKey, StageToken, SystemClock,
    Unlocked, Vault, VaultError, ViaExecutor, WithEncKey,
};
use ad4m_identity_core::build::{self, cosign, Signer};
use ad4m_identity_core::inbox::{
    self, check_payload, pre_address, sign_pre_auth, Accept, InboxAddress, InboxBody,
};
use ad4m_identity_core::link::{self, DeviceString, OfferKind, OfferString};
use ad4m_identity_core::record::{
    self as record_core, held_master, DeviceEntry, DeviceKind, HoldsMaster, PendingRevocation,
    RevocationReason,
};
use ad4m_identity_core::words;
use ad4m_identity_core::{
    did_of, signing_bytes, Event, KelChain, Op, X25519Secret, REQUEST_DOMAIN,
};
use ad4m_ldk::identity::{DeviceRequestBody, RequestBody, SignedRequest};
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request;
use axum::Router;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::inbox::PRE_INBOX_HEADER;
use identity_store::request::{encode_header, REQUEST_HEADER};
use identity_store::{router, system_clock, Settings, Store, StoreKey};
use serde_json::{json, Value};
use tokio::sync::oneshot;
use tower::ServiceExt;

const STORE_URL: &str = "http://store.test";
const STORE_SECRET: [u8; 32] = [7; 32];

/// The log of a store page, folded.
fn fold_page(page: &Value) -> KelChain {
    let events: Vec<Event> = page["events"]
        .as_array()
        .unwrap()
        .iter()
        .map(|e| Event::from_json(e).unwrap())
        .collect();
    ad4m_identity_core::fold(&events).unwrap()
}

struct TestStore {
    router: Router,
    /// Seconds the store's clock runs ahead of the system clock.
    ahead_s: Arc<AtomicU64>,
    /// While not 0, the time the store's clock stands at.
    held_at: Arc<AtomicU64>,
    _dir: tempfile::TempDir,
}

impl TestStore {
    fn new() -> Arc<TestStore> {
        let dir = tempfile::tempdir().unwrap();
        let db = Db::open(dir.path().join("store.sqlite")).unwrap();
        let ahead_s = Arc::new(AtomicU64::new(0));
        let held_at = Arc::new(AtomicU64::new(0));
        let (system, ahead, held) = (system_clock(), ahead_s.clone(), held_at.clone());
        let store = Store::new(
            db,
            StoreKey::from_secret(STORE_SECRET),
            Arc::new(move || match held.load(Ordering::SeqCst) {
                0 => system() + ahead.load(Ordering::SeqCst),
                at => at,
            }),
            Settings {
                pow_bits: 8,
                // A test makes an identity's writes (offers, inbox puts, record writes, posts)
                // within a second (one test runs 200 removals); the store's bucket is not under
                // test here.
                identity_burst: 1000,
                ..Settings::default()
            },
        );
        Arc::new(TestStore {
            router: router(store),
            ahead_s,
            held_at,
            _dir: dir,
        })
    }

    /// Stops the store's clock at the time answered, until [`TestStore::run_clock_ahead`]: however
    /// long a test takes, a `since` ahead of that time stays ahead of the store.
    fn hold_clock(&self) -> u64 {
        let at = SystemClock.now();
        self.held_at.store(at, Ordering::SeqCst);
        at
    }

    /// The store's clock runs again, `seconds` ahead of the system clock.
    fn run_clock_ahead(&self, seconds: u64) {
        self.ahead_s.store(seconds, Ordering::SeqCst);
        self.held_at.store(0, Ordering::SeqCst);
    }

    async fn send(
        &self,
        method: &str,
        path: &str,
        body: Option<&Value>,
        header: Option<String>,
    ) -> (u16, Value) {
        match header {
            Some(header) => {
                self.send_with(method, path, body, REQUEST_HEADER, header)
                    .await
            }
            None => self.request(method, path, body, None).await,
        }
    }

    /// `send` with the header `name` (a pre-join read's).
    async fn send_with(
        &self,
        method: &str,
        path: &str,
        body: Option<&Value>,
        name: &str,
        header: String,
    ) -> (u16, Value) {
        self.request(method, path, body, Some((name, header))).await
    }

    async fn request(
        &self,
        method: &str,
        path: &str,
        body: Option<&Value>,
        header: Option<(&str, String)>,
    ) -> (u16, Value) {
        let mut request = Request::builder().method(method).uri(path);
        if body.is_some() {
            request = request.header("content-type", "application/json");
        }
        if let Some((name, value)) = header {
            request = request.header(name, value);
        }
        let body = body
            .map(|b| Body::from(canonical_json(b).unwrap()))
            .unwrap_or_else(Body::empty);
        let response = self
            .router
            .clone()
            .oneshot(request.body(body).unwrap())
            .await
            .unwrap();
        let status = response.status().as_u16();
        let raw = response.into_body().collect().await.unwrap().to_bytes();
        let value = serde_json::from_slice(&raw).unwrap_or(Value::Null);
        (status, value)
    }
}

/// The signed request a record call passes, if any.
fn given_request(p: &Value) -> Option<SignedRequest> {
    (!p["request"].is_null()).then(|| serde_json::from_value(p["request"].clone()).unwrap())
}

/// The scid of a given record request, refused (as the executor does) unless it is a
/// `method` of `/v1/private/{scid}`.
fn record_scid(request: &SignedRequest, method: &str) -> Result<String, RpcError> {
    let scid = request
        .req
        .path
        .strip_prefix("/v1/private/")
        .filter(|_| request.req.method == method)
        .ok_or(RpcError {
            code: 400,
            message: "invalid: the request is not for this identity's record".into(),
        })?;
    Ok(scid.to_string())
}

/// An executor with one device key on the shared store.
struct TestExecutor {
    store: Arc<TestStore>,
    device: SigningKey,
    identity: RefCell<Option<String>>,
    joins: RefCell<Vec<(String, String)>>,
    /// A desktop executor with no operator record: a claim for its unbound agent is held
    /// until `identity.acceptJoin`.
    first_run: Cell<bool>,
    /// The offer id of the held claim: the listed key binds nothing while it is set.
    held: RefCell<Option<String>>,
    /// The offer id of the claim `identity.acceptJoin` accepted.
    accepted: RefCell<Option<String>>,
    /// `identity.publish` calls that reached the store.
    publishes: Cell<usize>,
    /// The next `identity.publish` commits, then its answer is lost (a transport failure).
    lose_publish_answer: Cell<bool>,
    /// The next `identity.publish` fails before it reaches the store.
    refuse_publish: Cell<bool>,
    /// The next `identity.publish` commits, then the executor's binding write fails: it
    /// records no identity and answers 500.
    fail_binding: Cell<bool>,
    /// The next `identity.inboxPut` fails before it reaches the store.
    refuse_inbox_put: Cell<bool>,
    /// The next `identity.recordPut` fails before it reaches the store.
    refuse_record_put: Cell<bool>,
    /// The next `identity.inboxAck` fails before it reaches the store.
    refuse_inbox_ack: Cell<bool>,
    /// The next `identity.inboxAck` deletes the message, then its answer is lost.
    lose_inbox_ack_answer: Cell<bool>,
    /// The next `identity.deleteRequest` fails before it reaches the store.
    refuse_request_delete: Cell<bool>,
    /// The next so many `identity.recordPut` calls fail before they reach the store (an
    /// outage over more than one write).
    refuse_record_puts: Cell<usize>,
    /// The next `identity.recordPut` is stored, and its answer is lost.
    lose_record_put_answer: Cell<bool>,
    /// `identity.record` answers this stored record instead of the store's (a store that
    /// serves back an older version).
    serve_record: RefCell<Option<Value>>,
    /// `identity.log` answers only this many events (a stale copy: a valid prefix of the log),
    /// while the store's key index answers as it stands.
    serve_log_prefix: Cell<Option<usize>>,
    /// The next `identity.recordPut` answers a stale version, as when another writer was first.
    stale_record_put: Cell<bool>,
    /// `identity.recordPut` calls that reached the store.
    record_puts: Cell<usize>,
    /// Changes every claim view `identity.offers` answers (a store that swaps a field).
    tamper_claim: Cell<Option<fn(&mut Value)>>,
    /// `identity.cosignIncept` answers another valid incept (its own master) listing this key.
    swap_incept: Cell<bool>,
    /// `identity.openOffer` answers another offer id.
    other_offer_id: Cell<bool>,
    /// `identity.signHolderFact` answers 403, as to a caller that is not the custody service
    /// (a holder app on an executor without the custody channel).
    not_custody: Cell<bool>,
    /// Each call that reached this executor: its method, params and answer, as JSON text.
    seen: RefCell<Vec<String>>,
    /// `identity.openOffer` calls.
    opened: Cell<usize>,
}

impl TestExecutor {
    fn new(store: &Arc<TestStore>, seed: u8) -> Self {
        TestExecutor {
            store: store.clone(),
            device: SigningKey::from_bytes(&[seed; 32]),
            identity: RefCell::new(None),
            joins: RefCell::new(Vec::new()),
            first_run: Cell::new(false),
            held: RefCell::new(None),
            accepted: RefCell::new(None),
            publishes: Cell::new(0),
            lose_publish_answer: Cell::new(false),
            refuse_publish: Cell::new(false),
            fail_binding: Cell::new(false),
            refuse_inbox_put: Cell::new(false),
            refuse_record_put: Cell::new(false),
            refuse_request_delete: Cell::new(false),
            refuse_inbox_ack: Cell::new(false),
            lose_inbox_ack_answer: Cell::new(false),
            refuse_record_puts: Cell::new(0),
            lose_record_put_answer: Cell::new(false),
            serve_record: RefCell::new(None),
            serve_log_prefix: Cell::new(None),
            stale_record_put: Cell::new(false),
            record_puts: Cell::new(0),
            tamper_claim: Cell::new(None),
            swap_incept: Cell::new(false),
            other_offer_id: Cell::new(false),
            not_custody: Cell::new(false),
            seen: RefCell::new(Vec::new()),
            opened: Cell::new(0),
        }
    }

    /// Logs one call that reached this executor.
    fn note(&self, method: &str, params: &str, answer: &Result<Value, RpcError>) {
        let shown = match answer {
            Ok(value) => value.to_string(),
            Err(e) => e.to_string(),
        };
        self.seen
            .borrow_mut()
            .push(format!("{method} {params} {shown}"));
    }

    /// The methods of the calls that reached this executor.
    fn methods(&self) -> Vec<String> {
        self.seen
            .borrow()
            .iter()
            .map(|s| s.split(' ').next().unwrap().to_string())
            .collect()
    }

    fn device_key(&self) -> String {
        Signer::key(&self.device)
    }

    fn device_enc(&self) -> String {
        let montgomery = self.device.verifying_key().to_montgomery();
        ad4m_identity_core::encode_x25519_multikey(montgomery.as_bytes())
    }

    fn refused(code: u16, body: &Value) -> RpcError {
        RpcError {
            code,
            message: body.to_string(),
        }
    }

    async fn log(&self, scid: &str) -> Result<Value, RpcError> {
        let (code, page) = self
            .store
            .send("GET", &format!("/v1/logs/{scid}?from=0"), None, None)
            .await;
        if code != 200 {
            return Err(Self::refused(code, &page));
        }
        Ok(page)
    }

    /// Claims `offer` with the device key. `r` is set for the ticket of a device string this
    /// executor showed, whose match code covers it; a claim of an offer string passes `None`.
    /// With `custody_enc` the claim carries that key and says the device may keep the master
    /// key; without, it carries the wallet enc key and says not.
    async fn claim_offer(
        &self,
        offer: OfferString,
        hint: Option<&str>,
        r: Option<&str>,
        custody_enc: Option<&str>,
    ) -> Result<Value, RpcError> {
        let s = link::decode_secret(&offer.s).unwrap();
        let claim = link::make_claim(
            &offer.scid,
            &offer.offer_id,
            *s,
            &self.device,
            custody_enc.map_or_else(|| self.device_enc(), str::to_string),
            custody_enc.is_some(),
            hint.map(str::to_string),
        )
        .unwrap();
        let (code, body) = self
            .store
            .send(
                "POST",
                &format!("/v1/offers/{}/{}/claim", offer.scid, offer.offer_id),
                Some(&serde_json::to_value(&claim).unwrap()),
                None,
            )
            .await;
        if code != 201 && code != 200 {
            return Err(Self::refused(code, &body));
        }
        self.joins
            .borrow_mut()
            .push((offer.offer_id.clone(), offer.scid.clone()));
        // An executor with an operator record needs no accept. A first-run desktop holds the
        // claim until one.
        let needs_accept = self.first_run.get() && self.identity.borrow().is_none();
        if needs_accept {
            *self.held.borrow_mut() = Some(offer.offer_id.clone());
        }
        Ok(json!({
            "did": did_of(&offer.scid),
            "offerId": offer.offer_id,
            "matchCode": link::match_code(&offer.scid, &offer.offer_id, &self.device_key(), r),
            "kind": body["kind"],
            "expires": body["expires"],
            "needsAccept": needs_accept,
        }))
    }

    /// Records the identity when its log lists this executor's key and no held claim listed it.
    async fn record_if_listed(&self, scid: &str) -> Result<Option<String>, RpcError> {
        let chain = fold_page(&self.log(scid).await?);
        let id = chain.state().key_id_of(&self.device_key()).cloned();
        if id.is_some() && self.held.borrow().is_none() {
            self.identity.borrow_mut().get_or_insert(scid.to_string());
        }
        Ok(id)
    }

    /// The identity this executor's key joined, its key's id there, the log and the head the
    /// store signed.
    async fn position(&self) -> Result<(String, String, KelChain, Value), RpcError> {
        let no_identity = || RpcError {
            code: 409,
            message: "no-identity".into(),
        };
        let scid = self.identity.borrow().clone().ok_or_else(no_identity)?;
        let page = self.log(&scid).await?;
        let chain = fold_page(&page);
        let key_id = chain
            .state()
            .key_id_of(&self.device_key())
            .cloned()
            .ok_or_else(no_identity)?;
        Ok((scid, key_id, chain, page["head"].clone()))
    }

    /// A store request for `method path` with the JSON `body` (none for a read), signed by
    /// this executor's device key at the log's head, as `DevicePosition::request` does.
    async fn device_request(
        &self,
        method: &str,
        path: &str,
        body: Option<&Value>,
    ) -> Result<String, RpcError> {
        let (scid, key_id, chain, head) = self.position().await?;
        let bytes = body
            .map(|b| canonical_json(b).unwrap().into_bytes())
            .unwrap_or_default();
        let mut nonce = [0u8; 16];
        OsRandom.fill(&mut nonce);
        let req = RequestBody {
            did: did_of(&scid),
            store: head["store"].as_str().unwrap().to_string(),
            key_id,
            kel_seq: chain.head().seq,
            kel_hash: chain.head().hash.clone(),
            method: method.into(),
            path: path.into(),
            body_hash: hash_bytes(&bytes),
            nonce: bs58::encode(nonce).into_string(),
            expires: SystemClock.now() + 60,
        };
        let bytes = signing_bytes(REQUEST_DOMAIN, &req).unwrap();
        let sig = encode_proof_value(&Signer::sign(&self.device, &bytes));
        Ok(encode_header(&SignedRequest { req, sig }))
    }

    /// `method path` at the store with a device-signed request; a refusal as the executor
    /// answers it.
    async fn as_device(
        &self,
        method: &str,
        path: &str,
        body: Option<&Value>,
    ) -> Result<(u16, Value), RpcError> {
        let signed_path = path.split('?').next().unwrap();
        let header = self.device_request(method, signed_path, body).await?;
        let (code, answer) = self.store.send(method, path, body, Some(header)).await;
        if code >= 400 && code != 404 {
            return Err(Self::refused(code, &answer));
        }
        Ok((code, answer))
    }

    /// The device's X25519 `enc` secret.
    fn enc_secret(&self) -> ad4m_identity_core::X25519Secret {
        ad4m_identity_core::x25519_secret_of_ed25519(&self.device)
    }

    /// What this executor does while its device string `r` shows (`identity.prepareDevice`):
    /// reads its pre-join inbox, opens the ticket with its wallet enc key (the device string's),
    /// checks it against the log, and claims it. With the custody enc key `enc` (the custody
    /// service's `prepareDevice {enc}`) the claim carries it and says it may keep the master key;
    /// without, it carries the wallet enc key and says not. Answers the claim.
    async fn take_ticket(&self, r: &str, enc: Option<&str>) -> Result<Value, RpcError> {
        let address = pre_address(&self.device_key(), r).unwrap();
        let path = format!("/v1/inbox/pre/{address}");
        let mut nonce = [0u8; 16];
        OsRandom.fill(&mut nonce);
        let auth = sign_pre_auth(
            r,
            &StoreKey::from_secret(STORE_SECRET).did(),
            "GET",
            &path,
            &bs58::encode(nonce).into_string(),
            SystemClock.now() + 60,
            &self.device,
        )
        .unwrap();
        let header = {
            use base64::Engine;
            base64::engine::general_purpose::URL_SAFE_NO_PAD
                .encode(canonical_json(&serde_json::to_value(&auth).unwrap()).unwrap())
        };
        let (code, messages) = self
            .store
            .send_with("GET", &path, None, PRE_INBOX_HEADER, header)
            .await;
        assert_eq!(code, 200, "{messages}");
        let sealed = messages[0]["sealed"].as_str().unwrap();
        let payload = inbox::open(
            &self.enc_secret(),
            &InboxAddress::Pre(address),
            Some(r),
            sealed,
        )
        .unwrap();
        let InboxBody::OfferTicket(ticket) = &payload.body else {
            panic!("expected a ticket");
        };
        let chain = fold_page(&self.log(&ticket.scid).await?);
        let accept =
            check_payload(&payload, &self.device_key(), &chain, SystemClock.now()).unwrap();
        let Accept::ClaimOffer(ticket) = accept else {
            panic!("expected a ticket to claim");
        };
        let params = json!({
            "offer": ticket.offer_string().encode(),
            "canKeepMaster": enc.is_some(),
            "enc": enc,
        });
        // As the executor's pre-join read, not an RPC: a claim of the device-string path shows
        // the match code that covers the string's `r`. It is logged as the claim it is.
        let claimed = self
            .claim_offer(ticket.offer_string(), None, Some(r), enc)
            .await;
        self.note("identity.claimOffer", &params.to_string(), &claimed);
        claimed
    }
}

#[async_trait(?Send)]
impl KeyCalls for TestExecutor {}

#[async_trait(?Send)]
impl ExecutorRpc for TestExecutor {
    fn keys(&self) -> &dyn KeyCalls {
        self
    }

    async fn call(&self, method: &str, p: Value) -> Result<Value, RpcError> {
        let params = p.to_string();
        let answer = self.answer(method, p).await;
        self.note(method, &params, &answer);
        answer
    }
}

impl TestExecutor {
    async fn answer(&self, method: &str, p: Value) -> Result<Value, RpcError> {
        match method {
            "identity.status" => {
                let scid = self.identity.borrow().clone();
                let mut key_id = None;
                let mut revoked = None;
                if let Some(scid) = &scid {
                    let chain = fold_page(&self.log(scid).await?);
                    key_id = chain.state().key_id_of(&self.device_key()).cloned();
                    revoked = key_id
                        .as_ref()
                        .and_then(|id| chain.state().keys.get(id))
                        .and_then(|r| r.revoked);
                }
                Ok(json!({
                    "did": scid.map(|s| did_of(&s)),
                    "deviceKey": self.device_key(),
                    "deviceEnc": self.device_enc(),
                    "keyId": key_id,
                    "revoked": revoked,
                    "head": null,
                    "fork": null,
                    "storeBehind": null,
                    "store": { "url": STORE_URL, "trusted": true },
                }))
            }
            "identity.cosignIncept" => {
                if self.identity.borrow().is_some() {
                    return Err(RpcError {
                        code: 409,
                        message: "identity-exists".into(),
                    });
                }
                let mut event = Event::from_json(&p["event"]).unwrap();
                let Op::Incept { add, .. } = &event.op else {
                    return Err(RpcError {
                        code: 400,
                        message: "not an incept".into(),
                    });
                };
                // The custody service names its own enc key for this device key (the real
                // executor takes it only from the custody credential).
                let listed = add
                    .iter()
                    .find(|d| d.sign == self.device_key())
                    .ok_or(RpcError {
                        code: 400,
                        message: "not-listed".into(),
                    })?;
                let (id, enc) = (listed.id.clone(), listed.enc.clone());
                if self.swap_incept.get() {
                    use ad4m_identity_core::{DeviceKey, KeyLife};
                    let master = SigningKey::from_bytes(&[77; 32]);
                    let next = ad4m_identity_core::commitment(&Signer::key(&master), "salt");
                    let device = DeviceKey {
                        id: id.clone(),
                        sign: self.device_key(),
                        enc,
                        life: KeyLife::Standing,
                    };
                    event = ad4m_identity_core::build::incept_human(&master, next, vec![device])
                        .unwrap();
                }
                cosign(&mut event, &id, &self.device).unwrap();
                ad4m_identity_core::fold(std::slice::from_ref(&event)).unwrap();
                Ok(serde_json::to_value(&event).unwrap())
            }
            "identity.publish" => {
                let events: Vec<Event> = p["events"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|e| Event::from_json(e).unwrap())
                    .collect();
                let scid = events[0].scid.clone();
                if self.refuse_publish.replace(false) {
                    return Err(RpcError {
                        code: 503,
                        message: "unavailable: the store did not answer".into(),
                    });
                }
                self.publishes.set(self.publishes.get() + 1);
                let (code, body) = self
                    .store
                    .send(
                        "POST",
                        &format!("/v1/logs/{scid}/events"),
                        Some(&json!({ "events": p["events"] })),
                        None,
                    )
                    .await;
                let head = match code {
                    200 => body["head"].clone(),
                    // As the executor does: a 409 whose log holds these very events (the
                    // append happened before) answers the store's head.
                    409 => {
                        let page = self.log(&scid).await?;
                        let held: Vec<Event> = page["events"]
                            .as_array()
                            .unwrap()
                            .iter()
                            .map(|e| Event::from_json(e).unwrap())
                            .collect();
                        let same = events.iter().all(|ours| {
                            held.iter().any(|t| {
                                t.seq == ours.seq
                                    && ad4m_identity_core::event_hash(t).unwrap()
                                        == ad4m_identity_core::event_hash(ours).unwrap()
                            })
                        });
                        if !same {
                            return Err(Self::refused(code, &body));
                        }
                        page["head"].clone()
                    }
                    _ => return Err(Self::refused(code, &body)),
                };
                if self.fail_binding.replace(false) {
                    return Err(RpcError {
                        code: 500,
                        message: "the identity was not recorded".into(),
                    });
                }
                self.record_if_listed(&scid).await?;
                if self.lose_publish_answer.replace(false) {
                    return Err(RpcError {
                        code: 503,
                        message: "the connection closed".into(),
                    });
                }
                Ok(head)
            }
            "identity.log" => {
                let did = p["did"].as_str().unwrap();
                let scid = ad4m_identity_core::scid_of(did).unwrap();
                let mut page = self.log(scid).await?;
                if let Some(len) = self.serve_log_prefix.get() {
                    page["events"].as_array_mut().unwrap().truncate(len);
                }
                Ok(json!({
                    "did": did, "events": page["events"], "head": page["head"], "fork": null,
                }))
            }
            "identity.openOffer" => {
                self.opened.set(self.opened.get() + 1);
                let offer = &p["signedOffer"];
                let scid = offer["offer"]["scid"].as_str().unwrap();
                let (code, body) = self
                    .store
                    .send("POST", &format!("/v1/offers/{scid}"), Some(offer), None)
                    .await;
                if code != 201 {
                    return Err(Self::refused(code, &body));
                }
                let mut body = body;
                if self.other_offer_id.get() {
                    body["offerId"] = json!("another-offer");
                }
                Ok(body)
            }
            "identity.offers" => {
                let request: ad4m_ldk::identity::SignedRequest =
                    serde_json::from_value(p["request"].clone()).unwrap();
                let scid = ad4m_identity_core::scid_of(&request.req.did)
                    .unwrap()
                    .to_string();
                let wait = p["wait"].as_u64().unwrap_or(0);
                let (code, body) = self
                    .store
                    .send(
                        "GET",
                        &format!("/v1/offers/{scid}?wait={wait}"),
                        None,
                        Some(encode_header(&request)),
                    )
                    .await;
                if code != 200 {
                    return Err(Self::refused(code, &body));
                }
                let mut body = body;
                if let (Some(tamper), Some(listings)) =
                    (self.tamper_claim.get(), body.as_array_mut())
                {
                    for listing in listings {
                        if listing["state"]["state"] == "claimed" {
                            tamper(&mut listing["state"]["claim"]);
                        }
                    }
                }
                Ok(body)
            }
            "identity.claimOffer" => {
                let link = p["offer"].as_str().unwrap();
                let offer = OfferString::parse_link(link)
                    .or_else(|_| OfferString::parse(link))
                    .unwrap();
                // As a custody executor: a claim that may keep the master key carries the
                // custody enc key, and only such a claim names one.
                let can_keep_master = p["canKeepMaster"].as_bool().unwrap_or(false);
                let custody_enc = match (can_keep_master, p["enc"].as_str()) {
                    (true, Some(enc)) => Some(enc),
                    (true, None) => {
                        return Err(RpcError {
                            code: 400,
                            message: "no-custody-enc".into(),
                        })
                    }
                    (false, Some(_)) => {
                        return Err(RpcError {
                            code: 400,
                            message: "enc: only with canKeepMaster".into(),
                        })
                    }
                    (false, None) => None,
                };
                self.claim_offer(offer, p["hint"].as_str(), None, custody_enc)
                    .await
            }
            "identity.joinStatus" => {
                let offer_id = p["offerId"].as_str().unwrap();
                let scid = self
                    .joins
                    .borrow()
                    .iter()
                    .find(|(o, _)| o == offer_id)
                    .map(|(_, s)| s.clone())
                    .ok_or(RpcError {
                        code: 404,
                        message: "not-found".into(),
                    })?;
                let (code, body) = self
                    .store
                    .send(
                        "GET",
                        &format!(
                            "/v1/offers/{scid}/{offer_id}/state?key={}",
                            self.device_key()
                        ),
                        None,
                        None,
                    )
                    .await;
                if code != 200 {
                    return Err(Self::refused(code, &body));
                }
                if self.held.borrow().as_deref() == Some(offer_id)
                    && (body["state"] == "claimed" || body["state"] == "spent")
                {
                    return Ok(json!({
                        "state": "awaiting-accept", "did": did_of(&scid), "keyId": null,
                        "seq": body["seq"],
                    }));
                }
                let mut key_id = None;
                if body["state"] == "spent" {
                    key_id = self.record_if_listed(&scid).await?;
                }
                Ok(json!({
                    "state": body["state"], "did": did_of(&scid), "keyId": key_id, "seq": body["seq"],
                }))
            }
            "identity.acceptJoin" => {
                if self.held.borrow().as_deref() != p["offerId"].as_str() {
                    return Err(RpcError {
                        code: 404,
                        message: "not-found: no claim of this offer awaits accept".into(),
                    });
                }
                *self.held.borrow_mut() = None;
                // As the executor: one claim is accepted at a time, until its offer ends.
                let accepted = p["offerId"].as_str().unwrap().to_string();
                let other = self.accepted.borrow().clone();
                if let Some(other) = other.filter(|other| *other != accepted) {
                    return Err(RpcError {
                        code: 409,
                        message: format!(
                            "another-accepted: the claim of offer {other} is accepted"
                        ),
                    });
                }
                *self.accepted.borrow_mut() = Some(accepted);
                Ok(json!({ "accepted": true }))
            }
            "identity.inboxPut" => {
                if self.refuse_inbox_put.replace(false) {
                    return Err(RpcError {
                        code: 503,
                        message: "unavailable: the store is down".into(),
                    });
                }
                let path = match &p["address"] {
                    a if a["pre"].is_string() => {
                        format!("/v1/inbox/pre/{}", a["pre"].as_str().unwrap())
                    }
                    a => format!(
                        "/v1/inbox/{}/{}",
                        a["scid"].as_str().unwrap(),
                        a["keyId"].as_str().unwrap()
                    ),
                };
                let mut write = json!({ "sealed": p["sealed"] });
                for field in ["bind", "ttl"] {
                    if !p[field].is_null() {
                        write[field] = p[field].clone();
                    }
                }
                let request: SignedRequest = serde_json::from_value(p["request"].clone()).unwrap();
                let (code, body) = self
                    .store
                    .send("PUT", &path, Some(&write), Some(encode_header(&request)))
                    .await;
                if code != 201 {
                    return Err(Self::refused(code, &body));
                }
                Ok(body)
            }
            // As the executor with the custody channel: its joined inbox as the store keeps it,
            // opened by no one here.
            "identity.inboxSealed" => {
                let (scid, key_id, ..) = self.position().await?;
                let (_, messages) = self
                    .as_device("GET", &format!("/v1/inbox/{scid}/{key_id}"), None)
                    .await?;
                let messages = messages.as_array().cloned().unwrap_or_default();
                Ok(Value::Array(
                    messages
                        .iter()
                        .map(|m| {
                            json!({
                                "id": m["id"],
                                "sealed": m["sealed"],
                                "scid": scid,
                                "keyId": key_id,
                                "storedAt": m["storedAt"],
                                "expires": m["expires"],
                            })
                        })
                        .collect(),
                ))
            }
            "identity.inboxAck" => {
                let down = || RpcError {
                    code: 503,
                    message: "unavailable: the store is down".into(),
                };
                if self.refuse_inbox_ack.replace(false) {
                    return Err(down());
                }
                let (scid, key_id, _, _) = self.position().await?;
                let id = p["id"].as_str().unwrap();
                self.as_device("DELETE", &format!("/v1/inbox/{scid}/{key_id}/{id}"), None)
                    .await?;
                if self.lose_inbox_ack_answer.replace(false) {
                    return Err(down());
                }
                Ok(json!(true))
            }
            // As the executor does: a caller's signed request (the master key's, on a restore)
            // goes to the store unchanged; without one, its device key signs.
            "identity.record" => {
                if let Some(served) = self.serve_record.borrow().as_ref() {
                    return Ok(served.clone());
                }
                let (code, body) = match given_request(&p) {
                    Some(request) => {
                        let scid = record_scid(&request, "GET")?;
                        let path = format!("/v1/private/{scid}");
                        let (code, body) = self
                            .store
                            .send("GET", &path, None, Some(encode_header(&request)))
                            .await;
                        if code >= 400 && code != 404 {
                            return Err(Self::refused(code, &body));
                        }
                        (code, body)
                    }
                    None => {
                        let (scid, ..) = self.position().await?;
                        self.as_device("GET", &format!("/v1/private/{scid}"), None)
                            .await?
                    }
                };
                Ok(if code == 404 { Value::Null } else { body })
            }
            "identity.recordPut" => {
                if self.refuse_record_put.replace(false) || self.refuse_record_puts.get() > 0 {
                    self.refuse_record_puts
                        .set(self.refuse_record_puts.get().saturating_sub(1));
                    return Err(RpcError {
                        code: 503,
                        message: "unavailable: the store is down".into(),
                    });
                }
                if self.stale_record_put.replace(false) {
                    return Err(Self::refused(409, &json!({ "error": "version" })));
                }
                self.record_puts.set(self.record_puts.get() + 1);
                // As `DevicePosition::sign_envelope`: an unsigned envelope naming this device's
                // key is signed by it.
                let mut sealed: record_core::SealedRecord =
                    serde_json::from_value(p["record"].clone()).map_err(|e| RpcError {
                        code: 400,
                        message: e.to_string(),
                    })?;
                if sealed.sig.is_empty() {
                    let (_, key_id, chain, _) = self.position().await?;
                    if sealed.signer != key_id {
                        return Err(RpcError {
                            code: 400,
                            message: format!("signer: not this device's key {key_id}"),
                        });
                    }
                    record_core::sign_envelope(&chain, &mut sealed, &self.device).unwrap();
                }
                let record = serde_json::to_value(&sealed).unwrap();
                let mut body = if let Some(request) = given_request(&p) {
                    let scid = record_scid(&request, "PUT")?;
                    let (code, body) = self
                        .store
                        .send(
                            "PUT",
                            &format!("/v1/private/{scid}"),
                            Some(&record),
                            Some(encode_header(&request)),
                        )
                        .await;
                    if code >= 400 {
                        return Err(Self::refused(code, &body));
                    }
                    body
                } else {
                    let (scid, ..) = self.position().await?;
                    self.as_device("PUT", &format!("/v1/private/{scid}"), Some(&record))
                        .await?
                        .1
                };
                if self.lose_record_put_answer.replace(false) {
                    return Err(RpcError {
                        code: 503,
                        message: "unavailable: the answer was lost".into(),
                    });
                }
                // As the executor: the store's answer with the envelope's signature.
                body["sig"] = json!(sealed.sig);
                Ok(body)
            }
            // As `IdentityService::sign_holder_fact`: this device's key about its own id.
            "identity.signHolderFact" => {
                if self.not_custody.get() {
                    return Err(RpcError {
                        code: 403,
                        message: "no-custody-channel: only the custody credential".into(),
                    });
                }
                let (scid, key_id, ..) = self.position().await?;
                let kept = p["masterIndex"].as_u64().map(|index| {
                    let vault = p["vault"].as_str().expect("a kept master names a vault");
                    (u32::try_from(index).unwrap(), vault.parse().unwrap())
                });
                let n = p["n"].as_u64().expect("signHolderFact takes n");
                let mut fact = record_core::HolderFact::unsigned(&scid, &key_id, kept, n);
                let sig = Signer::sign(&self.device, &fact.signing_bytes().unwrap());
                fact.sig = ad4m_hash_chain::encode_proof_value(&sig);
                Ok(serde_json::to_value(&fact).unwrap())
            }
            "identity.unwrapRecordKey" => {
                let (scid, ..) = self.position().await?;
                let key = record_core::unwrap_key(
                    p["wrapped"].as_str().unwrap(),
                    &scid,
                    &self.enc_secret(),
                )
                .map_err(|e| RpcError {
                    code: 400,
                    message: format!("open: {e}"),
                })?;
                Ok(json!({ "key": bs58::encode(key.as_ref()).into_string() }))
            }
            "identity.requests" => {
                let (scid, ..) = self.position().await?;
                let since = p["since"].as_u64().unwrap_or(0);
                let (_, body) = self
                    .as_device("GET", &format!("/v1/requests/{scid}?since={since}"), None)
                    .await?;
                Ok(body)
            }
            "identity.postRequest" => {
                let (scid, ..) = self.position().await?;
                let expires = p["expires"]
                    .as_u64()
                    .unwrap_or(SystemClock.now() + 7 * 86_400);
                let post = json!({ "body": p["body"], "expires": expires });
                let (_, body) = self
                    .as_device("POST", &format!("/v1/requests/{scid}"), Some(&post))
                    .await?;
                Ok(body)
            }
            "identity.deleteRequest" => {
                if self.refuse_request_delete.replace(false) {
                    return Err(RpcError {
                        code: 503,
                        message: "unavailable: the store is down".into(),
                    });
                }
                let (scid, ..) = self.position().await?;
                let request: SignedRequest = serde_json::from_value(p["request"].clone()).unwrap();
                let (code, body) = self
                    .store
                    .send(
                        "DELETE",
                        &format!("/v1/requests/{scid}/{}", p["id"].as_str().unwrap()),
                        None,
                        Some(encode_header(&request)),
                    )
                    .await;
                if code != 204 {
                    return Err(Self::refused(code, &body));
                }
                Ok(json!(true))
            }
            "identity.keyOwner" => {
                let key = p["key"].as_str().unwrap();
                let (code, body) = self
                    .store
                    .send("GET", &format!("/v1/keys/{key}"), None, None)
                    .await;
                match code {
                    200 => Ok(json!({
                        "did": body["did"], "keyId": body["keyId"],
                        "added": body["added"], "revoked": body["revoked"],
                    })),
                    404 => Ok(Value::Null),
                    _ => Err(Self::refused(code, &body)),
                }
            }
            other => Err(RpcError {
                code: 404,
                message: format!("the test executor has no {other}"),
            }),
        }
    }
}

/// The test executor under the custody service's adapter: the calls that need the device's
/// enc key run in the app with the custody enc key, a key of its own (not the wallet's).
type Adapted = WithEncKey<TestExecutor>;

/// A desktop computer: its custody service over its executor.
type Custody = ViaExecutor<Adapted>;

/// The custody enc key of executor `seed`.
fn custody_enc(seed: u8) -> SoftEncKey {
    SoftEncKey::new(X25519Secret::from([seed.wrapping_add(100); 32]))
}

/// The custody service's adapter over executor `seed` on `store`.
fn adapted(store: &Arc<TestStore>, seed: u8) -> Adapted {
    WithEncKey::new(
        TestExecutor::new(store, seed),
        Box::new(custody_enc(seed)),
        Box::new(SystemClock),
    )
}

/// The desktop computer with executor `seed` on `store`.
fn custody(store: &Arc<TestStore>, seed: u8) -> Custody {
    ViaExecutor::new(adapted(store, seed))
}

/// The test executor under a custody service.
trait Fake {
    fn fake(&self) -> &TestExecutor;
}

impl Fake for Custody {
    fn fake(&self) -> &TestExecutor {
        self.rpc().rpc()
    }
}

/// The desktop's executor takes the ticket of its device string `r`, as after the custody
/// service's `identity.prepareDevice {enc}`: its claim may keep the master key.
async fn take_ticket(device: &Custody, r: &str) -> Result<Value, RpcError> {
    device
        .fake()
        .take_ticket(r, Some(&device.rpc().enc()))
        .await
}

/// A `Random` that counts up, so word positions are known.
struct Counting(RefCell<u8>);

impl Random for Counting {
    fn fill(&self, out: &mut [u8]) {
        for b in out.iter_mut() {
            let next = *self.0.borrow();
            *b = next;
            *self.0.borrow_mut() = next.wrapping_add(1);
        }
    }
}

fn shown(screen: CreateScreen) -> Vec<String> {
    match screen {
        CreateScreen::ShowWords(words) => words.expose().clone(),
        other => panic!("expected the words, got {other:?}"),
    }
}

/// `identity.claimOffer` on the joining executor (the operator's call; the CLI makes it).
async fn claim(b: &Custody, offer: &str, hint: Option<&str>) -> Result<Value, RpcError> {
    b.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": offer, "hint": hint }),
        )
        .await
}

/// `identity.joinStatus` on the joining executor.
async fn join(b: &Custody, offer_id: &Value) -> Value {
    b.rpc()
        .call("identity.joinStatus", json!({ "offerId": offer_id }))
        .await
        .unwrap()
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

/// `create` on `executor` with fixed words; answers the identity.
/// The seqs at which `key` of `did` was unlinked and revoked in the log, if it was.
async fn key_end<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
    key: &str,
) -> (Option<u64>, Option<u64>) {
    let chain = ad4m_identity_core::fold(&executor.events(did).await.unwrap()).unwrap();
    let record = &chain.state().keys[key];
    (record.unlinked, record.revoked)
}

async fn create(executor: &Custody, vault: &MemoryVault, entropy: u8) -> String {
    confirmed(entropy)
        .finish(executor, vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap()
        .did
}

/// [`create`] whose record write the store did not take: the identity has no record yet.
async fn create_without_record(executor: &Custody, vault: &MemoryVault, entropy: u8) -> String {
    executor.fake().refuse_record_put.set(true);
    let did = create(executor, vault, entropy).await;
    assert_eq!(record::read(executor, vault, &did).await.unwrap(), None);
    did
}

/// A create whose first record write failed left its receipt: the next refresh writes the first
/// record, with this device listed as the holder.
#[tokio::test]
async fn a_refresh_writes_the_first_record_a_create_could_not() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 207).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    assert!(matches!(
        note_of(&vault, &scid, "d1"),
        Some(CustodyNote::MarkOwed { acquired: true, .. })
    ));

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(proven_index(&a, &vault, &did, "d1").await, Some(0));
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::Yes, Some(0))
    );
    assert_eq!(note_of(&vault, &scid, "d1"), None);
}

/// The vault can fail to tell its key right after the publish. The receipt is kept by then: the
/// create reports the vault on the record, and the next refresh writes the first record with the
/// words' recovery key, without the words.
#[tokio::test]
async fn a_create_whose_index_read_fails_leaves_its_receipt_for_a_refresh() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let inner = Arc::new(MemoryVault::new());
    let vault = FaultVault::new(inner.clone());
    vault
        .fail_index_after_incept
        .store(true, std::sync::atomic::Ordering::SeqCst);

    let created = confirmed(220)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(created.record, Some(Err(ClientError::Vault(_)))),
        "{:?}",
        created.record
    );
    assert!(inner.pending_incepts().unwrap().is_empty());
    assert_eq!(record::read(&a, &*inner, &created.did).await.unwrap(), None);

    let refreshed = refresh_master(&a, &*inner, &created.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(proven_index(&a, &*inner, &created.did, "d1").await, Some(0));
    let opened = record::read(&a, &*inner, &created.did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.recovery.unwrap().key, recovery_key_of_words(220));
    assert_eq!(note_of(&*inner, &created.scid, "d1"), None);
    words_open_the_record(&store, 220).await;
}

/// A vault that cannot keep the create's custody note stops the create before its store and its
/// publish: no key is kept, nothing is public, no incept is left for a `resume` without the
/// receipt, and the same words start again.
#[tokio::test]
async fn a_create_that_cannot_keep_its_receipt_publishes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = RefusingVault(MemoryVault::new(), &["keep_note"]);

    let failed = confirmed(221)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await;
    assert!(matches!(failed, Err(ClientError::Vault(_))), "{failed:?}");
    assert_eq!(a.status().await.unwrap().did, None);
    assert!(vault.0.pending_incepts().unwrap().is_empty());

    let created = confirmed(221)
        .finish(&a, &vault.0, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(created.record, Some(Ok(_))), "{created:?}");

    // The same words and device keys make the same identity: the refused try kept no key of it.
    let refusing = RefusingVault(MemoryVault::new(), &["keep_note"]);
    let other = custody(&TestStore::new(), 1);
    assert!(confirmed(221)
        .finish(&other, &refusing, this_computer(), &SystemClock, &OsRandom)
        .await
        .is_err());
    assert_eq!(refusing.0.master_index(&created.scid).unwrap(), None);
}

/// `resume` has no words. The receipt the create kept before its publish has their recovery key:
/// the next refresh writes the first record.
#[tokio::test]
async fn a_refresh_writes_the_first_record_of_a_resumed_create() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    a.fake().lose_publish_answer.set(true);
    assert!(confirmed(222)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .is_err());
    let created = resume(&a, &vault).await.unwrap().expect("a kept incept");

    let refreshed = refresh_master(&a, &vault, &created.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(proven_index(&a, &vault, &created.did, "d1").await, Some(0));
    assert_eq!(note_of(&vault, &created.scid, "d1"), None);
    words_open_the_record(&store, 222).await;
}

/// Another app on the vault asks to remove the key while the create's publish is out, and is
/// refused: the record has no other copy. Its release stood over the create's record write, so
/// that says the device holds none. The receipt stays below the release, and the next refresh
/// marks the device.
#[tokio::test]
async fn a_removal_refused_during_a_create_leaves_its_receipt_for_a_refresh() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();

    let ((create_paused, on_create), (removal_paused, on_removal)) =
        (oneshot::channel(), oneshot::channel());
    let ((release_create, create_released), (finish, finished)) =
        (oneshot::channel(), oneshot::channel());
    let creating = PausedAt::executor(
        a.rpc(),
        "identity.publish",
        true,
        create_paused,
        create_released,
        None,
    );
    // Paused with its release written, before it reads the record.
    let removing = PausedAt::executor(
        a.rpc(),
        "identity.log",
        false,
        removal_paused,
        finished,
        None,
    );
    let (created, removed) = raced(
        async {
            let created = confirmed(223)
                .finish(&creating, &vault, this_computer(), &SystemClock, &OsRandom)
                .await
                .unwrap();
            finish.send(()).expect("the removal waits");
            created
        },
        async {
            on_create.await.expect("the create published its incept");
            let did = a.status().await.unwrap().did.expect("the incept landed");
            let (removed, ()) =
                tokio::join!(remove_master(&removing, &vault, &did, &OsRandom), async {
                    on_removal.await.expect("the removal wrote its release");
                    release_create.send(()).expect("the create waits");
                });
            removed
        },
    )
    .await;
    assert!(matches!(removed, Err(ClientError::OnlyCopy)), "{removed:?}");
    created.record.unwrap().unwrap();
    let holds = |opened: record::Opened| opened.record.devices["d1"].holds_master;
    let before = record::read(&a, &vault, &created.did).await.unwrap();
    assert_eq!(holds(before.unwrap()), HoldsMaster::No);

    let refreshed = refresh_master(&a, &vault, &created.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    let after = record::read(&a, &vault, &created.did).await.unwrap();
    assert_eq!(holds(after.unwrap()), HoldsMaster::Yes);
    assert_eq!(proven_index(&a, &vault, &created.did, "d1").await, Some(0));
}

/// The release on top of note `id` goes and the note below it comes back, as a removal takes its
/// own release out.
fn take_back_release(vault: &dyn Vault, scid: &str, id: &str) {
    let note = note_of(vault, scid, id);
    let Some(CustodyNote::Released { restores, .. }) = &note else {
        panic!("expected a release on {id}: {note:?}");
    };
    assert!(vault
        .swap_custody_note(scid, id, note.as_ref(), restores.as_deref())
        .unwrap());
}

/// Another app's removal puts its release on the notes after the create's store and before its
/// receipt, and is then refused. The receipt stays below the release, so the next refresh writes
/// the first record with the words' recovery key.
#[tokio::test]
async fn a_release_written_before_a_creates_receipt_does_not_drop_it() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let inner = Arc::new(MemoryVault::new());
    let vault = FaultVault::new(inner.clone());
    vault
        .release_before_receipt
        .store(true, std::sync::atomic::Ordering::SeqCst);
    a.fake().refuse_record_put.set(true);

    let created = confirmed(224)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(record::read(&a, &*inner, &created.did).await.unwrap(), None);
    take_back_release(&*inner, &created.scid, ad4m_identity_client::VAULT_NOTE);
    take_back_release(&*inner, &created.scid, "d1");
    let note = note_of(&*inner, &created.scid, "d1");
    assert!(
        matches!(
            &note,
            Some(CustodyNote::MarkOwed {
                acquired: true,
                recovery: Some(recovery),
                ..
            }) if recovery.key == recovery_key_of_words(224)
        ),
        "{note:?}"
    );

    let refreshed = refresh_master(&a, &*inner, &created.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    let opened = record::read(&a, &*inner, &created.did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.recovery.unwrap().key, recovery_key_of_words(224));
    assert_eq!(proven_index(&a, &*inner, &created.did, "d1").await, Some(0));
}

/// The publish answer is lost, a refresh writes the first record and clears the receipt, and the
/// same words finish the create: master #0 is stored again. A release written before that
/// store's receipt, by a removal that is then refused, leaves the receipt: the next refresh marks
/// the device.
#[tokio::test]
async fn a_release_written_before_a_retried_creates_receipt_does_not_drop_it() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let inner = Arc::new(MemoryVault::new());
    let vault = FaultVault::new(inner.clone());
    a.fake().lose_publish_answer.set(true);
    assert!(confirmed(225)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .is_err());
    let did = a.status().await.unwrap().did.expect("the incept landed");
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(note_of(&*inner, &scid, "d1"), None);

    vault
        .release_before_receipt
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let created = confirmed(225)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    created.record.unwrap().unwrap();
    take_back_release(&*inner, &scid, ad4m_identity_client::VAULT_NOTE);
    take_back_release(&*inner, &scid, "d1");

    let refreshed = refresh_master(&a, &*inner, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    let opened = record::read(&a, &*inner, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.recovery.unwrap().key, recovery_key_of_words(225));
    assert_eq!(proven_index(&a, &*inner, &did, "d1").await, Some(0));
}

/// A removal that succeeds between the create's store and its receipt wins: the record says this
/// device holds none, and a key that another app keeps in the vault later is not marked as this
/// device's.
#[tokio::test]
async fn a_removal_that_succeeds_before_a_creates_receipt_stays_won() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let inner = Arc::new(MemoryVault::new());
    let vault = FaultVault::new(inner.clone());
    vault
        .release_before_receipt
        .store(true, std::sync::atomic::Ordering::SeqCst);
    vault
        .forget_before_receipt
        .store(true, std::sync::atomic::Ordering::SeqCst);

    let created = confirmed(226)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    created.record.unwrap().unwrap();
    let holds = |opened: Option<record::Opened>| opened.unwrap().record.devices["d1"].holds_master;
    assert_eq!(inner.master_index(&created.scid).unwrap(), None);
    let opened = record::read(&a, &*inner, &created.did).await.unwrap();
    assert_eq!(holds(opened), HoldsMaster::No);

    let key = words::master_key(&words::seed(&words::from_entropy(&[226; 16])), 0).unwrap();
    inner
        .store_master(
            &created.scid,
            0,
            ad4m_identity_client::Secret::new(key.to_bytes()),
        )
        .unwrap();
    let refreshed = refresh_master(&a, &*inner, &created.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    let opened = record::read(&a, &*inner, &created.did).await.unwrap();
    assert_eq!(holds(opened), HoldsMaster::No);
}

/// The words of `entropy` alone, on a computer the log does not list, open the record.
async fn words_open_the_record(store: &Arc<TestStore>, entropy: u8) {
    let new = custody(store, 9);
    let vault = MemoryVault::new();
    let words = words::from_entropy(&[entropy; 16]);
    let flow = RestoreFlow::start(&new, &vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(flow.record_error().is_none(), "{:?}", flow.record_error());
    // No error is also the answer where there is no record. A device's name comes only from an
    // opened one: a repair has no name for the creator, so it records its key id.
    let named: Vec<_> = flow
        .devices()
        .iter()
        .filter_map(|device| device.name.as_deref())
        .collect();
    assert_eq!(named, ["d1"]);
}

/// The first record a repair writes carries the words' recovery key, as the create's own write
/// would have: the words alone open it.
#[tokio::test]
async fn the_first_record_a_repair_writes_opens_with_the_words() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 208).await;

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    words_open_the_record(&store, 208).await;
}

/// [`complete_pending_mark`] writes the same first record.
#[tokio::test]
async fn the_first_record_a_pending_mark_writes_opens_with_the_words() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 209).await;

    complete_pending_mark(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    words_open_the_record(&store, 209).await;
}

/// Another write can make the first record before the repair runs, with no recovery key: the
/// repair still installs the one the create kept.
#[tokio::test]
async fn a_repair_adds_the_recovery_key_to_a_record_made_without_it() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 210).await;
    record::write(&a, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    words_open_the_record(&store, 210).await;
}

/// A create whose first record write failed, a second device it linked (the link's record writes
/// failed too), and that device's write as the first record: it opens for `d1` and lists no entry
/// for it. Answers the identity and the second device's entry.
async fn first_record_by_a_second_device(
    store: &Arc<TestStore>,
    a: &Custody,
    vault: &MemoryVault,
    entropy: u8,
) -> (String, DeviceEntry) {
    let b = custody(store, 2);
    let did = create_without_record(a, vault, entropy).await;
    let flow = LinkFlow::open(
        a,
        vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = claim(&b, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    a.fake().refuse_record_puts.set(2);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), false)
        .await
        .unwrap();
    assert!(linked.record.is_err(), "{:?}", linked.record);
    join(&b, &claimed_b["offerId"]).await;
    record::write(&b, &MemoryVault::new(), &did, &[], &OsRandom)
        .await
        .unwrap();
    let opened = record::read(a, vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.recovery_key, None);
    assert_eq!(
        opened.record.devices.keys().collect::<Vec<_>>(),
        [&linked.key_id]
    );
    (did, opened.record.devices[&linked.key_id].clone())
}

/// `d1` is listed as the holder of master #0 in `vault`, with its proof and the words' recovery
/// key; the second device's entry is as it was; the create's receipt is gone.
async fn creator_listed_beside(
    a: &Custody,
    vault: &MemoryVault,
    did: &str,
    entropy: u8,
    second: &DeviceEntry,
) {
    let scid = ad4m_identity_core::scid_of(did).unwrap().to_string();
    let opened = record::read(a, vault, did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(
        (mine.holds_master, mine.master_index, mine.vault),
        (
            HoldsMaster::Yes,
            Some(0),
            Some(vault.vault_id(&scid).unwrap())
        )
    );
    assert_eq!(proven_index(a, vault, did, "d1").await, Some(0));
    assert_eq!(opened.recovery.unwrap().key, recovery_key_of_words(entropy));
    assert_eq!(opened.record.devices.len(), 2);
    assert_eq!(
        opened.record.devices.values().find(|e| e.name != "d1"),
        Some(second)
    );
    assert_eq!(note_of(vault, &scid, "d1"), None);
}

/// Another device can make the first record before the creator's repair runs, and lists only
/// itself: the repair adds the creator's entry and installs the recovery key the create kept.
#[tokio::test]
async fn a_repair_lists_the_creator_in_a_record_another_device_made_first() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let (did, second) = first_record_by_a_second_device(&store, &a, &vault, 227).await;

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    creator_listed_beside(&a, &vault, &did, 227, &second).await;
}

/// [`complete_pending_mark`] makes the same write.
#[tokio::test]
async fn a_pending_mark_lists_the_creator_in_a_record_another_device_made_first() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let (did, second) = first_record_by_a_second_device(&store, &a, &vault, 228).await;

    complete_pending_mark(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    creator_listed_beside(&a, &vault, &did, 228, &second).await;
}

/// Without the receipt, a device the record does not list owes nothing: no write.
#[tokio::test]
async fn an_unlisted_creator_without_a_receipt_writes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let (did, _) = first_record_by_a_second_device(&store, &a, &vault, 229).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let note = note_of(&vault, &scid, "d1");
    assert!(vault
        .swap_custody_note(&scid, "d1", note.as_ref(), None)
        .unwrap());

    let puts = a.fake().record_puts.get();
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// The custody note is not secret: a recovery key it carries that master #0 did not attest is
/// never installed.
#[tokio::test]
async fn a_repair_installs_no_recovery_key_the_master_did_not_attest() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 212).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let note = note_of(&vault, &scid, "d1").unwrap();
    let mut forged = note.clone();
    let CustodyNote::MarkOwed {
        recovery: Some(recovery),
        ..
    } = &mut forged
    else {
        panic!("the create keeps the recovery key: {forged:?}");
    };
    let other = words::seed(&words::from_entropy(&[213; 16]));
    recovery.key = ad4m_identity_core::x25519_multikey_of(&words::recovery_secret(&other));
    assert!(vault
        .swap_custody_note(&scid, "d1", Some(&note), Some(&forged))
        .unwrap());

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.recovery_key, None);
}

/// A mark the device signs writes no recovery key: it does not meet the receipt that carries
/// one, and the next refresh installs it.
#[tokio::test]
async fn a_holder_mark_without_the_recovery_key_keeps_the_creates_receipt() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 214).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();

    hold_mark(&a, &vault, &did, &record::Reader::Executor, &OsRandom)
        .await
        .unwrap();
    let owed = note_of(&vault, &scid, "d1");
    assert!(
        matches!(
            owed,
            Some(CustodyNote::MarkOwed {
                recovery: Some(_),
                ..
            })
        ),
        "{owed:?}"
    );

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(note_of(&vault, &scid, "d1"), None);
    words_open_the_record(&store, 214).await;
}

/// A newer receipt met by such a mark leaves the older one that carries the recovery key.
#[tokio::test]
async fn clearing_a_newer_receipt_keeps_the_one_that_carries_the_recovery_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 215).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let created = note_of(&vault, &scid, "d1").unwrap();
    let newer = CustodyNote::MarkOwed {
        index: 0,
        epoch: vault.custody_epoch(&scid).unwrap(),
        token: ad4m_identity_client::NoteToken([7; 16]),
        acquired: true,
        recovery: None,
        restores: Some(Box::new(created.clone())),
    };
    assert!(vault
        .swap_custody_note(&scid, "d1", Some(&created), Some(&newer))
        .unwrap());

    hold_mark(&a, &vault, &did, &record::Reader::Executor, &OsRandom)
        .await
        .unwrap();
    assert_eq!(note_of(&vault, &scid, "d1"), Some(created));
}

/// The recovery key of the words of `entropy`.
fn recovery_key_of_words(entropy: u8) -> ad4m_identity_core::Multikey {
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));
    ad4m_identity_core::x25519_multikey_of(&words::recovery_secret(&seed))
}

/// A master-signed write that installs `key` as the record's recovery key.
async fn install_recovery_key(
    executor: &Custody,
    vault: &MemoryVault,
    did: &str,
    key: &ad4m_identity_core::Multikey,
) {
    let scid = ad4m_identity_core::scid_of(did).unwrap();
    let unlocked = vault
        .unlock(scid, MasterUse::Record, SystemClock.now())
        .unwrap();
    let reader = record::Reader::Master {
        master: &unlocked,
        clock: &SystemClock,
    };
    record::write_as(executor, vault, did, &reader, &[], Some(key), &OsRandom)
        .await
        .unwrap();
}

/// The key a receipt carries is only for a record that has none: one installed since stays.
#[tokio::test]
async fn a_pending_mark_keeps_a_recovery_key_installed_since() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 216).await;
    let given = recovery_key_of_words(217);
    install_recovery_key(&a, &vault, &did, &given).await;

    complete_pending_mark(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.recovery.unwrap().key, given);
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    assert_eq!(note_of(&vault, scid, "d1"), None);
}

/// Installs `key` right before the first record put through it.
struct KeyInstalledFirst<'a> {
    inner: &'a Custody,
    vault: &'a MemoryVault,
    did: String,
    key: ad4m_identity_core::Multikey,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for KeyInstalledFirst<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" && !self.done.replace(true) {
            install_recovery_key(self.inner, self.vault, &self.did, &self.key).await;
        }
        self.inner.rpc().call(method, params).await
    }
}

/// The same when the other key lands between the repair's read and its put: the write's retry
/// decides again on the version it builds on.
#[tokio::test]
async fn a_repair_keeps_a_recovery_key_installed_under_its_write() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 218).await;
    let given = recovery_key_of_words(219);
    let racing = ViaExecutor::new(KeyInstalledFirst {
        inner: &a,
        vault: &vault,
        did: did.clone(),
        key: given.clone(),
        done: Cell::new(false),
    });

    let refreshed = refresh_master(&racing, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert!(racing.rpc().done.get());
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.recovery.unwrap().key, given);
    assert_eq!(proven_index(&a, &vault, &did, "d1").await, Some(0));
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    assert_eq!(note_of(&vault, scid, "d1"), None);
}

#[tokio::test]
async fn create_makes_an_identity_that_lists_the_executor_as_d1() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();

    let (mut flow, screen) = CreateFlow::start(&Counting(RefCell::new(3)));
    let list = shown(screen);
    assert_eq!(list.len(), 12);
    // Finishing before the words are confirmed is refused.
    assert!(matches!(
        flow.confirm(["a", "b"]),
        Err(ClientError::Step(_))
    ));
    let CreateScreen::ConfirmWords { positions } = flow.words_written(&OsRandom).unwrap() else {
        panic!("expected the confirm screen");
    };
    assert!(positions[0] < positions[1] && positions[1] <= 12);
    // A wrong word asks again for the same positions.
    assert!(matches!(
        flow.confirm(["zzz", &list[positions[1] - 1]]),
        Err(ClientError::WrongWords)
    ));
    flow.confirm([
        &list[positions[0] - 1],
        &list[positions[1] - 1].to_uppercase(),
    ])
    .unwrap();
    let created = flow
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();

    assert_eq!(created.device_key_id, "d1");
    assert_eq!(created.head.seq, 0);
    assert!(vault.pending_incepts().unwrap().is_empty());
    assert_eq!(a.fake().publishes.get(), 1);
    let status = a.status().await.unwrap();
    assert_eq!(status.did.as_deref(), Some(created.did.as_str()));
    assert_eq!(status.key_id.as_deref(), Some("d1"));
    // The record's first version lists this computer as holding master #0.
    assert_eq!(created.record.as_ref().unwrap().as_ref().unwrap(), &1);
    let opened = record::read(&a, &vault, &created.did)
        .await
        .unwrap()
        .unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!(
        (d1.name.as_str(), d1.holds_master, d1.master_index),
        ("This computer", HoldsMaster::Yes, Some(0))
    );
    // The typed status carries the executor's store, as `identity.status` answers it.
    assert_eq!(
        status.store,
        Some(ad4m_identity_client::executor::StoreInfo {
            url: STORE_URL.into(),
            trusted: true,
            protocol: None,
            outdated: false,
        })
    );
    let events = a.events(&created.did).await.unwrap();
    assert_eq!(events.len(), 1);
    let kept = vault.unlock(&created.scid, MasterUse::Link, 0).unwrap();
    assert_eq!(kept.signer(0).unwrap().index(), 0);
    // The master key is the words' master #0, and the log commits to master #1.
    let seed = words::seed(&words::from_entropy(&{
        let mut e = [0u8; 16];
        Counting(RefCell::new(3)).fill(&mut e);
        e
    }));
    let chain = ad4m_identity_core::fold(&events).unwrap();
    assert_eq!(
        chain.state().masters[0].sign,
        Signer::key(&words::master_key(&seed, 0).unwrap())
    );
    assert_eq!(
        chain.state().next.clone().unwrap(),
        words::next_commitment(&seed, 1).unwrap().0
    );

    // A second identity for the same executor is refused before anything is published.
    let again = CreateFlow::from_words(words::from_entropy(&[9; 16]));
    let (mut again, screen) = again;
    let list = shown(screen);
    let CreateScreen::ConfirmWords { positions } = again.words_written(&OsRandom).unwrap() else {
        panic!()
    };
    again
        .confirm([&list[positions[0] - 1], &list[positions[1] - 1]])
        .unwrap();
    assert!(matches!(
        again.finish(&a, &vault, this_computer(), &SystemClock, &OsRandom).await,
        Err(ClientError::HasIdentity(did)) if did == created.did
    ));
}

/// A vault that refuses the calls named (the person cancelled, no screen lock, a broken file,
/// …) and answers every other one as its [`MemoryVault`] does. `clear_note` is a write that
/// leaves no custody note; `custody_epoch_after_release` an epoch read while `d1`'s note
/// stands released.
struct RefusingVault(MemoryVault, &'static [&'static str]);

/// What a broken vault cannot write, of what a flow writes before and after it signs.
const NO_WRITES: &[&str] = &[
    "mark_head_used",
    "keep_publish",
    "publish_done",
    "mark_publish_refused",
];

/// [`NO_WRITES`], and the mark and the kept event cannot be read either.
const NO_WRITES_OR_READS: &[&str] = &[
    "mark_head_used",
    "keep_publish",
    "publish_done",
    "mark_publish_refused",
    "head_used",
    "pending_publish",
    "publish_refused",
];

impl RefusingVault {
    fn allows(&self, call: &str) -> Result<(), ad4m_identity_client::VaultError> {
        match self.1.contains(&call) {
            true => Err(ad4m_identity_client::VaultError::Cancelled),
            false => Ok(()),
        }
    }
}

impl Vault for RefusingVault {
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        // Not a refusal: another app's removal reserves between the install and this keep.
        if self.1.contains(&"reserve_before_keep") {
            self.0.reserve_removal(&fact.scid)?;
        }
        self.0.keep_holder_fact(fact, epoch)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.0.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.allows("reserve_removal")?;
        self.0.reserve_removal(scid)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.allows("custody_epoch")?;
        let note = self.0.custody_note(scid, "d1")?;
        if note.is_some_and(|note| matches!(note, CustodyNote::Released { .. })) {
            self.allows("custody_epoch_after_release")?;
        }
        // The read after the promote: a create reads the epoch with master 0 only, and a
        // rotate reads it before the promote with master 0 kept and the new key staged.
        if self.1.contains(&"custody_epoch_after_keep")
            && self.0.master_index(scid)?.is_some_and(|kept| kept >= 1)
        {
            return Err(ad4m_identity_client::VaultError::Cancelled);
        }
        // Not a refusal: another app removes the kept key right before the epoch is read.
        if self.1.contains(&"remove_before_epoch") {
            self.0.forget_master_at(scid, self.0.custody_epoch(scid)?)?;
        }
        self.0.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        self.0.forget_master_at(scid, epoch)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.allows("store_master")?;
        self.0.store_master(scid, index, secret)
    }

    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.allows("master_index")?;
        // Not a refusal: the vault cannot vouch for the index of the key it keeps.
        if self.1.contains(&"unknown_index") {
            return Ok(None);
        }
        self.0.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.allows("keeps_master")?;
        self.0.keeps_master(scid)
    }

    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.allows("stage_master")?;
        self.0.stage_master(scid, index, secret, owner)
    }

    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.0.staged_index(scid)
    }

    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.allows("promote_master")?;
        self.0.promote_master(scid, index)
    }

    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.discard_staged(scid, index, owner)
    }

    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        self.allows("unlock")?;
        self.0.unlock(scid, why, now)
    }

    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.store_pending_incept(incept)
    }

    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.0.pending_incepts()
    }

    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.incept_published(scid)
    }

    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.allows("keep_push")?;
        self.0.keep_push(push)
    }

    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.0.pending_pushes()
    }

    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.push_done(push)
    }

    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.0.record_seen(scid)
    }

    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.mark_record_seen(scid, seen)
    }

    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.0.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.allows("vault_id")?;
        self.0.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        match note {
            None => self.allows("clear_note")?,
            Some(_) => self.allows("keep_note")?,
        }
        self.0.swap_custody_note(scid, key_id, expected, note)
    }

    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.allows("head_used")?;
        // A vault that breaks once a push is on the retry list.
        if !self.0.pending_pushes()?.is_empty() {
            self.allows("head_used_after_push")?;
        }
        self.0.head_used(scid)
    }

    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.allows("mark_head_used")?;
        // Another flow of the vault, after this flow's check, marks another branch's head
        // first: at this seq (`rival_mark`), one below it (`rival_below`), or, once this flow
        // published the event at this head, one above it (`rival_past_publish`).
        let published = self
            .0
            .pending_publish(scid)?
            .is_some_and(|kept| ad4m_identity_core::event_hash(&kept).unwrap() == head.hash);
        let rival = [
            ("rival_mark", Some(head.seq)),
            ("rival_below", head.seq.checked_sub(1)),
            ("rival_past_publish", published.then_some(head.seq + 1)),
        ];
        for (call, seq) in rival {
            if let (true, Some(seq)) = (self.1.contains(&call), seq) {
                let hash = hash_bytes(b"another branch");
                self.0
                    .mark_head_used(scid, &Head { seq, hash }, &|_| true)?;
            }
        }
        self.0.mark_head_used(scid, head, holds)
    }

    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.allows("keep_publish")?;
        // Another flow of this vault kept its event first.
        if self.1.contains(&"keep_publish_lost") {
            return Ok(false);
        }
        // Only an `add` loses: a restore's rotation is kept, its link is not.
        if self.1.contains(&"keep_publish_lost_add") && matches!(event.op, Op::Add { .. }) {
            return Ok(false);
        }
        self.0.keep_publish(event, replaces)
    }

    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.allows("pending_publish")?;
        self.0.pending_publish(scid)
    }

    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.allows("publish_done")?;
        self.0.publish_done(scid, done)
    }

    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.allows("mark_publish_refused")?;
        self.0.mark_publish_refused(scid, refused)
    }

    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.allows("publish_refused")?;
        self.0.publish_refused(scid, place)
    }
}

/// A vault that fails after the publish does not unmake the identity: `create` answers it, with
/// the failure as the record's outcome.
#[tokio::test]
async fn a_vault_that_fails_after_the_publish_leaves_the_identity_made() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = RefusingVault(MemoryVault::new(), &["vault_id"]);

    let created = confirmed(160)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .expect("the identity stands");
    assert_eq!(a.status().await.unwrap().did, Some(created.did.clone()));
    assert!(
        matches!(
            created.record,
            Some(Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Cancelled
            )))
        ),
        "{:?}",
        created.record
    );
}

#[tokio::test]
async fn create_publishes_nothing_when_the_vault_cannot_keep_the_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);

    let refused = confirmed(6)
        .finish(
            &a,
            &RefusingVault(MemoryVault::new(), &["store_master"]),
            this_computer(),
            &SystemClock,
            &OsRandom,
        )
        .await;
    assert!(
        matches!(
            refused,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Cancelled
            ))
        ),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), 0, "nothing reached the store");
    assert_eq!(a.status().await.unwrap().did, None);
    let refusing = RefusingVault(MemoryVault::new(), &["store_master"]);
    let _ = confirmed(6)
        .finish(&a, &refusing, this_computer(), &SystemClock, &OsRandom)
        .await;
    assert!(refusing.pending_incepts().unwrap().is_empty());

    // Nothing public happened, so the same words make the identity once the vault works.
    let vault = MemoryVault::new();
    let created = confirmed(6)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(a.status().await.unwrap().did, Some(created.did.clone()));
    assert!(vault.unlock(&created.scid, MasterUse::Link, 0).is_ok());
    assert_eq!(
        note_of(&refusing, &created.scid, "d1"),
        None,
        "the failed store takes its intent out"
    );
}

#[tokio::test]
async fn create_finishes_with_the_same_words_after_a_lost_publish_answer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();

    // The store takes the incept and the executor records it, but the answer never arrives.
    a.fake().lose_publish_answer.set(true);
    let lost = confirmed(8)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await;
    assert!(
        matches!(&lost, Err(ClientError::Rpc(e)) if e.code == 503),
        "{lost:?}"
    );
    let did = a
        .status()
        .await
        .unwrap()
        .did
        .expect("the publish committed");
    assert_eq!(vault.pending_incepts().unwrap().len(), 1);

    // The same words finish the same identity: no second incept, the same master key.
    let created = confirmed(8)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(created.did, did);
    assert_eq!(created.head.seq, 0);
    assert_eq!(a.events(&did).await.unwrap().len(), 1);
    assert!(vault.pending_incepts().unwrap().is_empty());
    let seed = words::seed(&words::from_entropy(&[8; 16]));
    let kept = vault.unlock(&created.scid, MasterUse::Link, 0).unwrap();
    assert_eq!(
        Signer::key(kept.signer(0).unwrap()),
        Signer::key(&words::master_key(&seed, 0).unwrap())
    );
}

#[tokio::test]
async fn resume_finishes_a_create_from_the_vault_alone() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    assert!(resume(&a, &vault).await.unwrap().is_none());

    // The publish answer is lost and the flow (with the words) is gone.
    a.fake().lose_publish_answer.set(true);
    assert!(confirmed(10)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .is_err());
    let did = a
        .status()
        .await
        .unwrap()
        .did
        .expect("the publish committed");

    // Other words are refused while the kept incept is not finished: no second identity.
    let other = confirmed(11)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await;
    assert!(
        matches!(&other, Err(ClientError::CreatePending(d)) if *d == did),
        "{other:?}"
    );

    let created = resume(&a, &vault).await.unwrap().expect("a kept incept");
    assert_eq!(
        (created.did.as_str(), created.device_key_id.as_str()),
        (did.as_str(), "d1")
    );
    assert_eq!(created.head.seq, 0);
    assert_eq!(a.events(&did).await.unwrap().len(), 1);
    assert_eq!(a.fake().publishes.get(), 2);
    assert!(vault.unlock(&created.scid, MasterUse::Link, 0).is_ok());
    // Done: nothing left to resume, and another create is refused as before.
    assert!(resume(&a, &vault).await.unwrap().is_none());
    assert!(matches!(
        confirmed(11).finish(&a, &vault, this_computer(), &SystemClock, &OsRandom).await,
        Err(ClientError::HasIdentity(d)) if d == did
    ));
}

#[tokio::test]
async fn resume_publishes_an_incept_whose_publish_never_reached_the_store() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();

    a.fake().refuse_publish.set(true);
    let failed = confirmed(12)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
        "{failed:?}"
    );
    assert_eq!(a.status().await.unwrap().did, None);
    let kept = vault.pending_incepts().unwrap();
    assert_eq!(kept.len(), 1);
    // The master key is kept already, under the identity the incept makes.
    assert!(vault.unlock(&kept[0].scid, MasterUse::Link, 0).is_ok());

    let created = resume(&a, &vault).await.unwrap().expect("a kept incept");
    assert_eq!(created.scid, kept[0].scid);
    assert_eq!(a.status().await.unwrap().did, Some(created.did));
    assert!(vault.pending_incepts().unwrap().is_empty());
}

#[tokio::test]
async fn link_adds_a_second_executor_with_one_unlock_and_one_match_code() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 5).await;

    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(flow
        .link()
        .starts_with("https://coasys.id/o#coasys:offer:1:"));
    let parsed = OfferString::parse_link(&flow.link()).unwrap();
    assert_eq!(parsed.store, STORE_URL);

    // The second executor claims the link and shows its match code.
    let claimed_b = claim(&b, &flow.link(), Some("server")).await.unwrap();
    assert_eq!(claimed_b["did"], did);
    assert_eq!(claimed_b["kind"], "node");
    assert_eq!(join(&b, &claimed_b["offerId"]).await["state"], "claimed");

    // The holder sees the claim and the same code, then confirms.
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(claimed.match_code, claimed_b["matchCode"]);
    assert_eq!(claimed.device_key, b.fake().device_key());
    assert_eq!(claimed.hint.as_deref(), Some("server"));
    assert!(!claimed.can_keep_master && !flow.may_keep(&claimed));
    // A node's claim offers no master key.
    let linked = flow
        .confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!((linked.head.seq, linked.key_id.as_str()), (1, "d2"));
    assert!(linked.master.is_none());
    assert_eq!(linked.record.unwrap(), 2);

    let joined = join(&b, &claimed_b["offerId"]).await;
    assert_eq!(
        (&joined["state"], &joined["keyId"], &joined["seq"]),
        (&json!("spent"), &json!("d2"), &json!(1))
    );
    // The record lists the new device, and both executors read it.
    for reader in [&a, &b] {
        let opened = record::read(reader, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.version, 2);
        assert_eq!(
            opened.record.devices["d2"],
            entry("node.example", DeviceKind::Server)
        );
    }
    assert_eq!(b.status().await.unwrap().did.as_deref(), Some(did.as_str()));
    // One unlock served the whole link: offer, list requests and the add.
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
}

/// A bot is linked by the same flow as a device: its key joins the log with the bot mark, and
/// it gets no master key and no copy of the private record.
#[tokio::test]
async fn a_bot_offer_adds_a_device_key_with_the_bot_mark_by_the_same_flow() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 5).await;

    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Bot,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = claim(&b, &flow.link(), Some("bot")).await.unwrap();
    assert_eq!(claimed_b["kind"], "bot");
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(claimed.match_code, claimed_b["matchCode"]);
    assert!(!flow.may_keep(&claimed));
    let linked = flow
        .confirm(&claimed, entry("helper", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!((linked.head.seq, linked.key_id.as_str()), (1, "d2"));
    assert!(linked.master.is_none());
    assert_eq!(join(&b, &claimed_b["offerId"]).await["state"], "spent");

    let log = a.log(&did, 0, true).await.unwrap();
    let events: Vec<ad4m_identity_core::Event> = serde_json::from_value(json!(log.events)).unwrap();
    let chain = ad4m_identity_core::fold(&events).unwrap();
    assert!(chain.state().is_bot("d2"));
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!opened.record.devices.is_empty());
    assert!(record::read(&b, &vault, &did).await.is_err());
}

/// An offer bound to a scanned device string: its ticket carries the offer string's fields and
/// the signed offer bound to its key, another key's claim is refused, and the bound device
/// links with a match code that covers the string's `r`, as the device computes it.
#[tokio::test]
async fn a_bound_offer_takes_only_its_device_and_gives_its_ticket() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let stranger = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 8).await;

    let device_key = b.fake().device_key();
    let r = bs58::encode([7u8; link::DEVICE_R_LEN]).into_string();
    let device = DeviceString {
        sign: device_key.clone(),
        enc: b.fake().device_enc(),
        r: r.clone(),
        exp: SystemClock.now() + 300,
        hint: None,
        store: STORE_URL.into(),
    };
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        Some(&device),
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let ticket = flow.ticket();
    assert_eq!(ticket.offer_string().encode(), flow.offer_string());
    assert_eq!(
        ticket.signed_offer.offer.device_key.as_deref(),
        Some(device_key.as_str())
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let now = SystemClock.now();
    link::verify_offer(&ticket.signed_offer, &chain, now).unwrap();

    let refused = claim(&stranger, &flow.offer_string(), None)
        .await
        .unwrap_err();
    assert_eq!(refused.code, 403, "{}", refused.message);
    // The bound device takes the ticket from its pre-join inbox, with its string's `r`.
    let claimed_b = b
        .fake()
        .claim_offer(ticket.offer_string(), None, Some(&r), None)
        .await
        .unwrap();
    // The genuine device's claim passes the holder's bound check (`verify_claim_view`).
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(claimed.device_key, device_key);
    assert_eq!(claimed.match_code, claimed_b["matchCode"]);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), false)
        .await
        .unwrap();
    assert_eq!(linked.head.seq, 1);
}

/// A device string past its `exp` opens no offer: the device no longer reads its inbox.
#[tokio::test]
async fn an_expired_device_string_opens_no_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 9).await;
    let device = DeviceString {
        sign: b.fake().device_key(),
        enc: b.fake().device_enc(),
        r: bs58::encode([7u8; link::DEVICE_R_LEN]).into_string(),
        exp: SystemClock.now() - 1,
        hint: None,
        store: STORE_URL.into(),
    };
    let refused = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        Some(&device),
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .err()
    .expect("an expired device string is refused");
    assert!(
        matches!(&refused, ClientError::Protocol(m) if m.contains("expired")),
        "{refused}"
    );
    assert_eq!(a.fake().opened.get(), 0);
}

/// A confirm whose publish fails keeps the flow: confirming again, while the claim is still
/// `claimed`, spends it under the same unlock.
#[tokio::test]
async fn a_confirm_after_a_failed_publish_succeeds() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 6).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = claim(&b, &flow.link(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();

    a.fake().refuse_publish.set(true);
    flow.confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .expect_err("the publish failed");
    assert_eq!(join(&b, &claimed_b["offerId"]).await["state"], "claimed");
    // The record is still the one `create` wrote.
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        1
    );

    let linked = flow
        .confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!(linked.head.seq, 1);
    assert_eq!(linked.record.unwrap(), 2);
    assert_eq!(join(&b, &claimed_b["offerId"]).await["state"], "spent");
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
}

/// A confirm with "keep the master key" whose publish failed pushed nothing and wrote no
/// record; its retry pushes the key once and writes the record once; a confirm after the add
/// is in is refused before a second push or record write.
#[tokio::test]
async fn a_retried_confirm_pushes_the_master_key_and_writes_the_record_once() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 14).await;
    let device = device_string(&desk, STORE_URL, SystemClock.now() + 300);
    let flow = LinkFlow::scan(
        &a,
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
    let claimed_desk = take_ticket(&desk, &device.r).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();

    a.fake().refuse_publish.set(true);
    flow.confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect_err("the publish failed");
    assert!(vault.pending_pushes().unwrap().is_empty());
    // The record is still the one `create` wrote.
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        1
    );

    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert!(matches!(&linked.master, Some(Ok(_))), "{:?}", linked.master);
    // Version 2 lists the device, version 3 marks it offered after the push.
    assert_eq!(linked.record.unwrap(), 3);

    flow.confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect_err("the offer is spent");
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        3
    );
    assert!(vault.pending_pushes().unwrap().is_empty());
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);

    // One master key waits in the desktop's inbox, not two.
    join(&desk, &claimed_desk["offerId"]).await;
    let desk_vault = MemoryVault::new();
    take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    assert!(take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());
}

/// The store took the `add` but its answer was lost: the confirm failed with the offer
/// already `spent`. Confirming again finds this claim's add in the log and, without a second
/// publish, pushes the master key once and writes the record once, under the flow's one
/// unlock. A confirm after that is refused before a second push or record write.
#[tokio::test]
async fn a_confirm_whose_publish_answer_was_lost_pushes_and_writes_on_its_retry() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 14).await;
    let device = device_string(&desk, STORE_URL, SystemClock.now() + 300);
    let flow = LinkFlow::scan(
        &a,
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
    let claimed_desk = take_ticket(&desk, &device.r).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();

    a.fake().lose_publish_answer.set(true);
    let publishes = a.fake().publishes.get();
    flow.confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect_err("the publish answer was lost");
    assert_eq!(a.fake().publishes.get(), publishes + 1);
    assert_eq!(
        join(&desk, &claimed_desk["offerId"]).await["state"],
        "spent"
    );
    assert!(vault.pending_pushes().unwrap().is_empty());
    // The record is still the one `create` wrote.
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        1
    );

    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 1, "no second publish");
    assert_eq!((linked.head.seq, linked.key_id.as_str()), (1, "d2"));
    assert!(matches!(&linked.master, Some(Ok(_))), "{:?}", linked.master);
    // Version 2 lists the device, version 3 marks it offered after the push.
    assert_eq!(linked.record.unwrap(), 3);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, 3);
    assert_eq!(opened.record.devices["d2"].name, "Desk");
    assert_eq!(
        opened.record.devices["d2"].holds_master,
        HoldsMaster::Offered
    );
    assert!(vault.pending_pushes().unwrap().is_empty());

    // After the full success a confirm is refused: no second push, the record unchanged.
    flow.confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect_err("the offer is spent");
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        3
    );
    assert!(vault.pending_pushes().unwrap().is_empty());
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);

    // One master key waits in the desktop's inbox, not two.
    join(&desk, &claimed_desk["offerId"]).await;
    let desk_vault = MemoryVault::new();
    take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    assert!(take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());
}

/// A spent offer whose add in the log is not this claim's is still refused: a claim of
/// another key on the spent offer, and the added key's claim on another offer. The claim the
/// add does spend still finishes its confirm.
#[tokio::test]
async fn a_confirm_of_a_spent_offer_whose_add_is_another_claim_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 8).await;
    let open = || {
        LinkFlow::open(
            &a,
            &vault,
            &did,
            OfferKind::Node,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
    };
    let flow_b = open().await.unwrap();
    let flow_c = open().await.unwrap();
    claim(&b, &flow_b.link(), None).await.unwrap();
    claim(&c, &flow_c.link(), None).await.unwrap();
    let claimed_b = flow_b.wait_for_claim().await.unwrap();
    let claimed_c = flow_c.wait_for_claim().await.unwrap();

    a.fake().lose_publish_answer.set(true);
    flow_b
        .confirm(&claimed_b, entry("b.example", DeviceKind::Server), false)
        .await
        .expect_err("the publish answer was lost");

    // The spent offer's add is b's key: c's claim is refused on it.
    flow_b
        .confirm(&claimed_c, entry("c.example", DeviceKind::Server), false)
        .await
        .expect_err("the offer is spent by another key");
    // b's key is in the log, but by the other offer: refused on this one.
    flow_c
        .confirm(&claimed_b, entry("b.example", DeviceKind::Server), false)
        .await
        .expect_err("the add spends another offer");
    // The record is still the one `create` wrote.
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        1
    );

    let linked = flow_b
        .confirm(&claimed_b, entry("b.example", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!((linked.head.seq, linked.key_id.as_str()), (1, "d2"));
    assert_eq!(linked.record.unwrap(), 2);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    // The creator (listed by `create`) and b.
    assert_eq!(
        opened.record.devices.keys().collect::<Vec<_>>(),
        ["d1", "d2"]
    );
    assert_eq!(opened.record.devices["d2"].name, "b.example");
}

/// The system clock moved ahead by a number of seconds: the holder's time runs on while the
/// store's stays real (the store would still take the `add`).
struct Ahead(Cell<u64>);

impl Clock for Ahead {
    fn now(&self) -> u64 {
        SystemClock.now() + self.0.get()
    }
}

/// The store takes the `add` until the offer's expiry plus `CONFIRM_GRACE_S`: a holder who
/// confirms after the offer's expiry, within the grace, still signs it with the flow's one
/// unlock.
#[tokio::test]
async fn confirm_after_the_offers_expiry_within_the_grace_signs_the_add() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 13).await;
    let clock = Ahead(Cell::new(0));
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &clock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&b, &flow.link(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();

    clock.0.set(link::OFFER_TTL_S + link::CONFIRM_GRACE_S - 60);
    let linked = flow
        .confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!(linked.head.seq, 1);
    assert_eq!(linked.record.unwrap(), 2);
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
}

/// Past the offer's expiry `wait_for_claim` answers that the offer expired, even when the
/// unlock has ended too: the offer's end is what the surface shows, not the vault's.
#[tokio::test]
async fn waiting_past_the_offers_expiry_answers_expired_not_the_vault() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 14).await;
    let clock = Ahead(Cell::new(0));
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &clock,
        &OsRandom,
    )
    .await
    .unwrap();
    clock.0.set(link::OFFER_TTL_S + link::CONFIRM_GRACE_S + 100);
    let ended = flow.wait_for_claim().await;
    assert!(
        matches!(&ended, Err(ClientError::OfferEnded(why)) if why == "expired"),
        "{ended:?}"
    );
}

#[tokio::test]
async fn revoke_ends_the_second_executors_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 6).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = claim(&b, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    flow.confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .unwrap();
    join(&b, &claimed_b["offerId"]).await;

    let d2 = key_id_of(&a, &did, &b.fake().device_key())
        .await
        .unwrap()
        .unwrap();
    assert_eq!(d2, "d2");
    // A revocation waiting for an app with the master key, written by any device.
    let pending = PendingRevocation {
        key_id: d2.clone(),
        reason: RevocationReason::LeftHost,
        at: 1,
    };
    for _ in 0..2 {
        record::write(
            &b,
            &vault,
            &did,
            &[Change::PendingRevocation(pending.clone())],
            &OsRandom,
        )
        .await
        .unwrap();
    }
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.pending_revocations,
        vec![pending],
        "one per key"
    );
    // A key the log does not list is refused before the vault opens.
    assert!(matches!(
        revoke(
            &a,
            &vault,
            &did,
            &["d9".to_string()],
            None,
            &SystemClock,
            &OsRandom
        )
        .await,
        Err(ClientError::Protocol(_))
    ));
    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(revoked.head.seq, 2);
    // The record leaves the revoked device out, and is no longer wrapped to it.
    assert_eq!(revoked.record.unwrap(), 5);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    // Only the creator (listed by `create`) is left.
    assert_eq!(opened.record.devices.keys().collect::<Vec<_>>(), ["d1"]);
    assert!(opened.record.pending_revocations.is_empty());
    let sealed = a.record().await.unwrap().unwrap();
    assert_eq!(
        sealed.record.wrapped.keys().collect::<Vec<_>>(),
        ["d1", "recovery"]
    );
    let status = b.status().await.unwrap();
    assert_eq!(status.key_id.as_deref(), Some("d2"));
    assert_eq!(status.revoked, Some(2));
    assert_eq!(a.status().await.unwrap().revoked, None);
    assert_eq!(vault.unlocks(), vec![MasterUse::Link, MasterUse::Revoke]);

    // A revoked key cannot join again: the store keeps every key it ever listed (the store's
    // one-key check).
    let again = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let refused = claim(&b, &again.link(), None).await.unwrap_err();
    assert_eq!(refused.code, 409, "{refused:?}");
}

/// Executors `a` (d1), `b` (d2) and `c` (d3) linked to one identity.
async fn three_executors() -> (Custody, Custody, Custody, MemoryVault, String) {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 6).await;
    for node in [&b, &c] {
        let flow = LinkFlow::open(
            &a,
            &vault,
            &did,
            OfferKind::Node,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        let claimed_node = claim(node, &flow.offer_string(), None).await.unwrap();
        let claimed = flow.wait_for_claim().await.unwrap();
        flow.confirm(&claimed, entry("node.example", DeviceKind::Server), false)
            .await
            .unwrap();
        join(node, &claimed_node["offerId"]).await;
    }
    (a, b, c, vault, did)
}

#[tokio::test]
async fn a_device_unlinks_itself_without_the_vault_and_the_master_unlinks_another() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let unlocks = vault.unlocks().len();

    // d2 unlinks itself with its own key: the vault stays closed, the caller gets the key to
    // destroy.
    let done = unlink_self(
        &a,
        &did,
        &"d2".to_string(),
        &SigningKey::from_bytes(&[2; 32]),
    )
    .await
    .unwrap();
    assert_eq!(done.destroy_key, "d2");
    assert_eq!(vault.unlocks().len(), unlocks);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys["d2"].unlinked, Some(done.head.seq));

    // A key that is not d3's cannot unlink d3.
    let wrong = unlink_self(
        &a,
        &did,
        &"d3".to_string(),
        &SigningKey::from_bytes(&[2; 32]),
    )
    .await;
    assert!(matches!(wrong, Err(ClientError::Build(_))), "{wrong:?}");

    // The master unlinks d3 (one unlock) and writes the record again without it; it may revoke
    // d2 after its unlink.
    let before = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(before.record.devices.contains_key("d3"));
    let unlinked = unlink_key(&a, &vault, &did, &"d3".to_string(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(unlinked.head.seq, done.head.seq + 1);
    assert_eq!(vault.unlocks().last(), Some(&MasterUse::Unlink));
    unlinked.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!opened.record.devices.contains_key("d3"));
    assert!(matches!(
        unlink_key(&a, &vault, &did, &"d9".to_string(), &SystemClock, &OsRandom).await,
        Err(ClientError::Protocol(_))
    ));
    revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert!(chain.state().keys["d2"].revoked.is_some());
}

/// A stolen device must be revocable with a broken vault: a `revoke` and an `unlink` land
/// though the vault keeps neither the event nor the mark, and though it cannot be read.
#[tokio::test]
async fn a_revoke_is_published_when_the_vault_cannot_keep_the_event() {
    for refuses in [NO_WRITES, NO_WRITES_OR_READS] {
        let (a, _b, _c, vault, did) = three_executors().await;
        let vault = RefusingVault(vault, refuses);
        let revoked = revoke(
            &a,
            &vault,
            &did,
            &["d2".to_string()],
            None,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        let unlinked = unlink_key(&a, &vault, &did, &"d3".to_string(), &SystemClock, &OsRandom)
            .await
            .unwrap();
        let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
        assert_eq!(chain.state().keys["d2"].revoked, Some(revoked.head.seq));
        assert_eq!(chain.state().keys["d3"].unlinked, Some(unlinked.head.seq));
    }
}

/// A request the person confirms is a revoke too: with a broken vault the key ends, the answer
/// says so and the request is deleted.
#[tokio::test]
async fn a_confirmed_revoke_request_is_answered_when_the_vault_cannot_keep_the_event() {
    let (a, b, _c, vault, did) = three_executors().await;
    b.post_request(
        &DeviceRequestBody::ConfirmRevoke {
            key_ids: vec!["d3".into()],
            rotate: false,
        },
        None,
    )
    .await
    .unwrap();
    let listed = a.requests(0).await.unwrap();
    let vault = RefusingVault(vault, NO_WRITES);
    let answered = answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            answered,
            Ok(Answered::Revoked {
                deleted: Ok(()),
                ..
            })
        ),
        "{answered:?}"
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert!(chain.state().keys["d3"].revoked.is_some());
    assert!(a.requests(0).await.unwrap().is_empty());
}

/// A kept revoke that another holder made first has nothing left to do: a vault that cannot
/// forget it does not block the next revoke.
#[tokio::test]
async fn a_done_event_the_vault_cannot_forget_does_not_block_a_revoke() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let ends = ["d2".to_string()];
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    // The `since` makes the kept event another one than the other holder's.
    let since = Some(SystemClock.now() * 1000);
    a.fake().refuse_publish.set(true);
    revoke(&a, &vault, &did, &ends, since, &SystemClock, &OsRandom)
        .await
        .expect_err("the publish failed");
    let holder = vault.unlock(scid, MasterUse::Revoke, 0).unwrap();
    let event =
        ad4m_identity_core::build::revoke(&chain, holder.signer(0).unwrap(), &ends, None).unwrap();
    a.publish(std::slice::from_ref(&event)).await.unwrap();

    let vault = RefusingVault(vault, &["publish_done"]);
    revoke(
        &a,
        &vault,
        &did,
        &["d3".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert!(chain.state().keys["d3"].revoked.is_some());
}

#[tokio::test]
async fn a_revoke_carries_its_since_and_the_store_refuses_one_before_the_key_was_added() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let now_ms = SystemClock.now() * 1000;
    // Before the add: refused, nothing appended.
    let seq = a.events(&did).await.unwrap().len();
    let early = revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        Some(now_ms - 3_600_000),
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(early.is_err(), "{early:?}");
    assert_eq!(a.events(&did).await.unwrap().len(), seq);
    // The refused revoke is kept: a use that does not end d2 stays shut, since the executor's
    // refusal does not prove the revoke never landed.
    let shut = unlink_key(&a, &vault, &did, &"d3".to_string(), &SystemClock, &OsRandom).await;
    assert!(
        matches!(shut, Err(ClientError::ServedLog { .. })),
        "{shut:?}"
    );
    // From now: the corrected revoke of the same key replaces it, and is kept in the log.
    revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        Some(now_ms),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let events = a.events(&did).await.unwrap();
    assert!(matches!(events.last().unwrap().op, Op::Revoke { since: Some(s), .. } if s == now_ms));
}

/// A `since` ahead of the store's clock is refused. Once that clock passed it the store would
/// take the refused `revoke` at the same seq, so the client must not send it again: the log gets
/// the `since` the person corrected it to.
#[tokio::test]
async fn a_corrected_since_is_not_overtaken_by_the_refused_one() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let ends = ["d2".to_string()];
    let now_ms = a.fake().store.hold_clock() * 1000;
    let early_ms = now_ms + 20_000;
    let refused = revoke(
        &a,
        &vault,
        &did,
        &ends,
        Some(early_ms),
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Rpc(e)) if e.code == 400),
        "{refused:?}"
    );

    a.fake().store.run_clock_ahead(30);
    revoke(
        &a,
        &vault,
        &did,
        &ends,
        Some(now_ms),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let events = a.events(&did).await.unwrap();
    assert!(
        matches!(events.last().unwrap().op, Op::Revoke { since: Some(s), .. } if s == now_ms),
        "{:?}",
        events.last().unwrap().op
    );
}

/// A kept `revoke` the vault marked refused, while the vault cannot answer that flag: a later
/// `unlink` does not send it again, though the store would take it by now, and it stays kept.
#[tokio::test]
async fn a_kept_revoke_is_not_sent_again_while_its_refusal_cannot_be_read() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let since = Some(a.fake().store.hold_clock() * 1000 + 20_000);
    let seqs = a.events(&did).await.unwrap().len();
    revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        since,
        &SystemClock,
        &OsRandom,
    )
    .await
    .expect_err("the since is ahead of the store's clock");
    let kept = vault.pending_publish(&scid).unwrap().expect("kept");
    let vault = RefusingVault(vault, &["publish_refused"]);

    a.fake().store.run_clock_ahead(30);
    let publishes = a.fake().publishes.get();
    let shut = unlink_key(&a, &vault, &did, &"d3".to_string(), &SystemClock, &OsRandom).await;
    assert_eq!(a.fake().publishes.get(), publishes, "{shut:?}");
    assert!(
        matches!(shut, Err(ClientError::ServedLog { .. })),
        "{shut:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), seqs);
    assert_eq!(vault.pending_publish(&scid).unwrap(), Some(kept));
}

/// A refused `revoke` stays kept, so it still shuts the master key on a log without it, but no
/// later use sends it again: not one the store refused when it was signed, and not one the store
/// refused when it was sent again after a failed publish.
#[tokio::test]
async fn a_refused_revoke_is_never_sent_again() {
    for first_publish_failed in [false, true] {
        let (a, _b, _c, vault, did) = three_executors().await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap();
        let since = Some(a.fake().store.hold_clock() * 1000 + 20_000);
        let seqs = a.events(&did).await.unwrap().len();
        let other = "d3".to_string();
        a.fake().refuse_publish.set(first_publish_failed);
        revoke(
            &a,
            &vault,
            &did,
            &["d2".to_string()],
            since,
            &SystemClock,
            &OsRandom,
        )
        .await
        .expect_err("refused or failed");
        let kept = vault.pending_publish(scid).unwrap().expect("kept");
        if first_publish_failed {
            // Sent again here, while the store's clock is still behind the `since`: refused,
            // and marked so.
            let publishes = a.fake().publishes.get();
            let shut = unlink_key(&a, &vault, &did, &other, &SystemClock, &OsRandom).await;
            assert!(
                matches!(shut, Err(ClientError::ServedLog { .. })),
                "{shut:?}"
            );
            assert_eq!(a.fake().publishes.get(), publishes + 1);
            let place = Head {
                seq: kept.seq,
                hash: ad4m_identity_core::event_hash(&kept).unwrap(),
            };
            assert!(vault.publish_refused(scid, &place).unwrap());
        }

        a.fake().store.run_clock_ahead(30);
        let publishes = a.fake().publishes.get();
        let shut = unlink_key(&a, &vault, &did, &other, &SystemClock, &OsRandom).await;
        assert!(
            matches!(shut, Err(ClientError::ServedLog { .. })),
            "first publish failed: {first_publish_failed}: {shut:?}"
        );
        assert_eq!(a.fake().publishes.get(), publishes);
        assert_eq!(a.events(&did).await.unwrap().len(), seqs);
        assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept));
    }
}

/// A claim view the store changed after the device signed it: the holder refuses it in
/// `wait_for_claim`, so the master signs nothing and the log stays at the incept.
async fn a_swapped_claim_view_is_refused(entropy: u8, tamper: fn(&mut Value)) {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, entropy).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&b, &flow.link(), None).await.unwrap();
    let publishes = a.fake().publishes.get();
    a.fake().tamper_claim.set(Some(tamper));

    let refused = flow.wait_for_claim().await;
    assert!(
        matches!(refused, Err(ClientError::Link(link::LinkError::CoSig))),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    let log = a.log(&did, 0, true).await.unwrap();
    assert_eq!(log.events.len(), 1);
}

#[tokio::test]
async fn a_claim_view_with_a_swapped_enc_key_is_never_signed() {
    a_swapped_claim_view_is_refused(8, |claim| {
        let other = SigningKey::from_bytes(&[9; 32])
            .verifying_key()
            .to_montgomery();
        claim["encKey"] = json!(ad4m_identity_core::encode_x25519_multikey(other.as_bytes()));
    })
    .await;
}

#[tokio::test]
async fn a_claim_view_with_a_swapped_can_keep_master_is_never_signed() {
    a_swapped_claim_view_is_refused(9, |claim| {
        claim["canKeepMaster"] = json!(true);
    })
    .await;
}

#[tokio::test]
async fn a_link_without_the_master_key_never_opens_an_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 7).await;
    let empty = MemoryVault::new();
    assert!(matches!(
        LinkFlow::open(
            &a,
            &empty,
            &did,
            OfferKind::Node,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom
        )
        .await,
        Err(ClientError::Vault(
            ad4m_identity_client::VaultError::NotFound
        ))
    ));
}

/// A device's record entry as a surface writes it at the confirm.
fn entry(name: &str, kind: DeviceKind) -> DeviceEntry {
    DeviceEntry {
        name: name.into(),
        kind,
        place: None,
        address: None,
        runs_executor: true,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    }
}

/// The creating computer's entry, as a surface names it at `create`.
fn this_computer() -> DeviceEntry {
    entry("This computer", DeviceKind::DesktopApp)
}

/// The device string `device` shows (`identity.prepareDevice`).
fn device_string(device: &Custody, store: &str, exp: u64) -> DeviceString {
    let mut r = [0u8; 16];
    OsRandom.fill(&mut r);
    DeviceString {
        sign: device.fake().device_key(),
        enc: device.fake().device_enc(),
        r: bs58::encode(r).into_string(),
        exp,
        hint: Some("Desk".into()),
        store: store.into(),
    }
}

/// `a` links `b` with an unbound `device` offer and `entry`, without the master key; `b`'s
/// claim says `can_keep_master`. Answers the new key's id.
async fn link_app(
    a: &Custody,
    vault: &MemoryVault,
    did: &str,
    b: &Custody,
    entry: DeviceEntry,
    can_keep_master: bool,
) -> String {
    let flow = LinkFlow::open(
        a,
        vault,
        did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = b
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": can_keep_master }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let linked = flow.confirm(&claimed, entry, false).await.unwrap();
    linked.record.unwrap();
    join(b, &claimed_b["offerId"]).await;
    linked.key_id
}

/// The holder scans the desktop's device string: a bound offer, its ticket in the pre-join
/// inbox, the desktop's claim, the same match code; on confirm with "keep the master key" the
/// key goes into the desktop's inbox and the record lists it as offered; the desktop's custody
/// service takes it and marks itself as holding it. One unlock on the holder's side.
#[tokio::test]
async fn a_holder_scans_a_device_string_and_gives_the_master_key_to_the_desktop() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 13).await;
    let now = SystemClock.now();

    // An expired string, or one for another store, is refused before any unlock.
    for (device, why) in [
        (device_string(&desk, STORE_URL, now - 1), "expired"),
        (
            device_string(&desk, "http://elsewhere.test", now + 300),
            "elsewhere",
        ),
    ] {
        let refused = LinkFlow::scan(
            &a,
            &vault,
            &did,
            OfferKind::Device,
            &device,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await;
        assert!(
            matches!(&refused, Err(ClientError::Protocol(m)) if m.contains(why)),
            "{why}"
        );
    }
    assert!(vault.unlocks().is_empty());

    // The same store with a trailing slash is the same store.
    let device = device_string(&desk, &format!("{STORE_URL}/"), now + 300);
    let flow = LinkFlow::scan(
        &a,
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
    let claimed_desk = take_ticket(&desk, &device.r).await.unwrap();
    let claimed: Claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(claimed.match_code, claimed_desk["matchCode"]);
    assert_eq!(claimed.device_key, desk.fake().device_key());
    assert!(claimed.can_keep_master && flow.may_keep(&claimed));

    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert_eq!(linked.key_id, "d2");
    assert!(matches!(&linked.master, Some(Ok(_))), "{:?}", linked.master);
    // Version 2 lists the desktop before the key goes, version 3 marks it offered.
    assert_eq!(linked.record.unwrap(), 3);
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
    assert!(vault.pending_pushes().unwrap().is_empty());
    join(&desk, &claimed_desk["offerId"]).await;
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d2"].holds_master,
        HoldsMaster::Offered
    );

    // The push carries its TTL: the store drops the key after 24 hours, not after the 30
    // days of a message without one.
    let waiting = desk
        .rpc()
        .call("identity.inboxSealed", json!({}))
        .await
        .unwrap();
    let waiting = waiting.as_array().unwrap();
    assert_eq!(waiting.len(), 1);
    assert_eq!(
        waiting[0]["expires"].as_u64().unwrap() - waiting[0]["storedAt"].as_u64().unwrap(),
        ad4m_identity_core::inbox::MASTER_TTL_S
    );

    // The desktop's custody service, after its own unlock.
    let desk_vault = MemoryVault::new();
    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    assert_eq!((taken.did.as_str(), taken.index), (did.as_str(), 0));
    assert_eq!(taken.record.unwrap(), 4);
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let held = vault.unlock(scid, MasterUse::Link, 0).unwrap();
    let kept = desk_vault.unlock(scid, MasterUse::Link, 0).unwrap();
    assert_eq!(
        Signer::key(kept.signer(0).unwrap()),
        Signer::key(held.signer(0).unwrap())
    );
    // Taken once: the message is acknowledged.
    assert!(take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());
    // Both devices read the same record: the desktop holds the master key now.
    for reader in [&a, &desk] {
        let opened = record::read(reader, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.version, 4);
        assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::Yes);
        assert_eq!(opened.record.devices["d2"].name, "Desk");
    }
}

thread_local! {
    /// The claim view `swap_whole_claim` puts in place of the one the store holds.
    static SWAPPED_VIEW: RefCell<Option<Value>> = const { RefCell::new(None) };
}

/// A store that answers another device's whole claim: its own key, `encKey` and a valid
/// co-signature of its own.
fn swap_whole_claim(claim: &mut Value) {
    SWAPPED_VIEW.with(|v| *claim = v.borrow().clone().expect("a swapped view is set"));
}

/// The holder scanned the desktop's string, so the offer is bound to the desktop's key. A
/// store that answers another device's claim, consistent and co-signed by that device, is
/// refused as `Bound` in `wait_for_claim`: no unlock beyond the scan's, nothing signed, the
/// log stays at the incept.
#[tokio::test]
async fn a_scanned_offer_refuses_a_claim_by_another_whole_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let other = TestExecutor::new(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 18).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let device = device_string(&desk, STORE_URL, SystemClock.now() + 300);
    let flow = LinkFlow::scan(
        &a,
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
    take_ticket(&desk, &device.r).await.unwrap();

    // Another device's claim on this offer id, signed by that device: valid on its own.
    let swapped = link::make_claim(
        &scid,
        flow.offer_id(),
        [5; link::SECRET_LEN],
        &other.device,
        other.device_enc(),
        true,
        Some("Desk".into()),
    )
    .unwrap();
    link::verify_claim(&scid, &swapped).unwrap();
    SWAPPED_VIEW
        .with(|v| *v.borrow_mut() = Some(json!(link::claim_view(&swapped, SystemClock.now()))));
    let publishes = a.fake().publishes.get();
    a.fake().tamper_claim.set(Some(swap_whole_claim));

    let refused = flow.wait_for_claim().await;
    assert!(
        matches!(refused, Err(ClientError::Link(link::LinkError::Bound))),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    assert_eq!(a.log(&did, 0, true).await.unwrap().events.len(), 1);
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
}

/// A claim that does not say it may keep the master key gets none: refused before the add.
#[tokio::test]
async fn a_claim_without_can_keep_master_gets_no_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 14).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&b, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let refused = flow
        .confirm(&claimed, entry("Phone", DeviceKind::PhoneApp), true)
        .await;
    assert!(
        matches!(refused, Err(ClientError::NotAKeeper(_))),
        "{refused:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), 1, "nothing was added");
}

/// A push the store did not take stays on the vault's retry list; the next round pushes it
/// with one unlock and marks the device offered; a push to a key the log does not hold is
/// forgotten.
#[tokio::test]
async fn a_failed_push_stays_on_the_retry_list_until_it_passes() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 15).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;

    // Nothing to retry: no unlock.
    let idle = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(idle.pushes.is_empty() && idle.record.is_none());
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);

    a.fake().refuse_inbox_put.set(true);
    let failed = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
        "{failed:?}"
    );
    let pending = PendingPush {
        scid: scid.clone(),
        key_id: d2.clone(),
    };
    assert_eq!(vault.pending_pushes().unwrap(), vec![pending]);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::No);

    vault
        .keep_push(&PendingPush {
            scid,
            key_id: "d9".into(),
        })
        .unwrap();
    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(retried.pushes.len(), 1);
    assert_eq!(retried.pushes[0].0, d2);
    assert!(retried.pushes[0].1.is_ok());
    assert!(matches!(retried.record, Some(Ok(_))));
    assert!(vault.pending_pushes().unwrap().is_empty());
    assert_eq!(
        vault.unlocks(),
        vec![
            MasterUse::Link,
            MasterUse::SendMaster,
            MasterUse::SendMaster
        ]
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
    assert!(take_master(&desk, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_some());
}

/// An executor whose record writes always meet a newer version (as the agent language
/// passes the store's `409 {version}`).
struct AlwaysStale<'a>(&'a Adapted);

#[async_trait(?Send)]
impl ExecutorRpc for AlwaysStale<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.0.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" {
            return Err(RpcError {
                code: 400,
                message: "invalid: version".into(),
            });
        }
        self.0.call(method, params).await
    }
}

/// Each write applies its change to the newest version: a rename by the device and the
/// holder's `holdsMaster` both stay, and a write that meets a stale version reads and merges
/// again, a bounded number of times.
#[tokio::test]
async fn record_writes_merge_into_the_newest_version() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 16).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;

    record::write(
        &desk,
        &vault,
        &did,
        &[Change::Rename {
            key_id: d2.clone(),
            name: "Studio Mac".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    a.fake().stale_record_put.set(true);
    let puts = a.fake().record_puts.get();
    let version = record::write(
        &a,
        &vault,
        &did,
        &[Change::HoldsMaster {
            key_id: d2.clone(),
            holds: HoldsMaster::Offered,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(version, 4);
    assert_eq!(a.fake().record_puts.get(), puts + 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].name, "Studio Mac");
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );

    let busy = ViaExecutor::new(AlwaysStale(a.rpc()));
    let refused = record::write(&busy, &vault, &did, &[], &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::RecordBusy)),
        "{refused:?}"
    );
}

/// `write_if` checks the version it builds on, and again on the version it reads after a
/// stale one: a check that fails there writes nothing and answers the check's error.
#[tokio::test]
async fn a_conditional_write_checks_every_version_it_builds_on() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 19).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let named = |name: &'static str| {
        let d2 = d2.clone();
        move |r: Option<&record_core::PrivateRecord>, _: &KelChain| match r {
            Some(r) if r.devices[&d2].name == name => Ok(()),
            _ => Err(ClientError::Step("renamed under the write")),
        }
    };
    let rename = |name: &str| Change::Rename {
        key_id: d2.clone(),
        name: name.into(),
    };
    let desk_named = named("Desk");
    assert_eq!(
        record::write_if(
            &a,
            &vault,
            &did,
            &[rename("Studio")],
            &desk_named,
            &OsRandom
        )
        .await
        .unwrap(),
        3
    );
    // The check failed on the version read: nothing is written.
    let puts = a.fake().record_puts.get();
    let refused =
        record::write_if(&a, &vault, &did, &[rename("Den")], &desk_named, &OsRandom).await;
    assert!(matches!(refused, Err(ClientError::Step(_))), "{refused:?}");
    assert_eq!(a.fake().record_puts.get(), puts);

    // It held on the version first read, the put met a newer one, and it fails there.
    struct RenamedFirst<'a> {
        inner: &'a Adapted,
        desk: &'a Custody,
        vault: &'a MemoryVault,
        did: &'a str,
        d2: &'a str,
        done: Cell<bool>,
    }
    #[async_trait(?Send)]
    impl ExecutorRpc for RenamedFirst<'_> {
        fn keys(&self) -> &dyn KeyCalls {
            self.inner.keys()
        }

        async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
            if method == "identity.recordPut" && !self.done.replace(true) {
                let rename = Change::Rename {
                    key_id: self.d2.into(),
                    name: "Den".into(),
                };
                record::write(self.desk, self.vault, self.did, &[rename], &OsRandom)
                    .await
                    .unwrap();
            }
            self.inner.call(method, params).await
        }
    }
    let raced = ViaExecutor::new(RenamedFirst {
        inner: a.rpc(),
        desk: &desk,
        vault: &vault,
        did: &did,
        d2: &d2,
        done: Cell::new(false),
    });
    let studio_named = named("Studio");
    let refused = record::write_if(
        &raced,
        &vault,
        &did,
        &[rename("Loft")],
        &studio_named,
        &OsRandom,
    )
    .await;
    assert!(matches!(refused, Err(ClientError::Step(_))), "{refused:?}");
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        (opened.version, opened.record.devices[&d2].name.as_str()),
        (4, "Den")
    );
}

/// The holder's executor, whose first record write after a master-key push the store takes
/// only once `released` says so: the device took the key and wrote `holdsMaster: true` in
/// between (the push and its `"offered"` race the device's take). `pushed` is told when the
/// store took the push, and is dropped without a word when the sender returns before that, so
/// the device's side fails and does not wait.
struct HeldAfterPush<'a> {
    inner: &'a Adapted,
    pushed: &'a RefCell<Option<oneshot::Sender<()>>>,
    released: RefCell<Option<oneshot::Receiver<()>>>,
    landed: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for HeldAfterPush<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" && self.landed.get() {
            let released = self.released.borrow_mut().take();
            if let Some(released) = released {
                released.await.expect("the device took the key");
            }
        }
        let answer = self.inner.call(method, params).await;
        if method == "identity.inboxPut" && answer.is_ok() {
            self.landed.set(true);
            if let Some(pushed) = self.pushed.borrow_mut().take() {
                // The receiver lives as long as the race.
                let _ = pushed.send(());
            }
        }
        answer
    }
}

/// The device's side of the race: once the push landed, it takes the master key (its record
/// write `holdsMaster: true` lands first), then lets the holder's write go.
async fn take_when_pushed(
    device: &Custody,
    pushed: oneshot::Receiver<()>,
    released: oneshot::Sender<()>,
    offer_id: Option<&Value>,
) -> u64 {
    pushed.await.expect("the sender returned before the push");
    if let Some(offer_id) = offer_id {
        join(device, offer_id).await;
    }
    let taken = take_master(device, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    released.send(()).expect("the holder waits for the take");
    taken.record.unwrap()
}

/// A device that took the master key before the holder's `"offered"` landed keeps
/// `holdsMaster: true`: the late `"offered"` meets the newer version, reads it again, and
/// writes nothing over the take.
#[tokio::test]
async fn a_late_offered_leaves_a_device_that_took_the_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 23).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let ((pushed, on_push), (release, released)) = (oneshot::channel(), oneshot::channel());
    let pushed = RefCell::new(Some(pushed));
    let holder = ViaExecutor::new(HeldAfterPush {
        inner: a.rpc(),
        pushed: &pushed,
        released: RefCell::new(Some(released)),
        landed: Cell::new(false),
    });
    let (sent, taken) = tokio::join!(
        async {
            let sent = send_master(&holder, &vault, &did, &d2, &SystemClock, &OsRandom).await;
            pushed.borrow_mut().take();
            sent
        },
        take_when_pushed(&desk, on_push, release, None),
    );
    let sent = sent.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.version, taken);
    assert!(
        matches!(&sent.record, Err(ClientError::HoldsMaster(k)) if *k == d2),
        "{:?}",
        sent.record
    );
}

/// On a first link the device's entry is in the record before the master key goes, so a
/// device that takes the key at once finds its entry and ends `holdsMaster: true`, and the
/// holder's `"offered"` after the push writes nothing over it.
#[tokio::test]
async fn a_device_that_takes_the_master_key_at_once_at_its_link_ends_holding_it() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 24).await;
    let ((pushed, on_push), (release, released)) = (oneshot::channel(), oneshot::channel());
    let pushed = RefCell::new(Some(pushed));
    let holder = ViaExecutor::new(HeldAfterPush {
        inner: a.rpc(),
        pushed: &pushed,
        released: RefCell::new(Some(released)),
        landed: Cell::new(false),
    });
    let flow = LinkFlow::open(
        &holder,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_desk = desk
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let (linked, taken) = tokio::join!(
        async {
            let desk_entry = entry("Desk", DeviceKind::DesktopApp);
            let linked = flow.confirm(&claimed, desk_entry, true).await;
            pushed.borrow_mut().take();
            linked
        },
        take_when_pushed(&desk, on_push, release, Some(&claimed_desk["offerId"])),
    );
    let linked = linked.unwrap();
    assert!(matches!(&linked.master, Some(Ok(_))), "{:?}", linked.master);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let listed = &opened.record.devices[&linked.key_id];
    assert_eq!(
        (listed.name.as_str(), listed.holds_master),
        ("Desk", HoldsMaster::Yes)
    );
    assert_eq!(opened.version, taken);
    assert!(
        matches!(&linked.record, Err(ClientError::HoldsMaster(k)) if *k == linked.key_id),
        "{:?}",
        linked.record
    );
}

/// The retry list pushes again to a device that took the key since and to one that did not:
/// one record write marks the second offered and leaves the first `true`.
#[tokio::test]
async fn a_retry_marks_offered_only_the_devices_that_do_not_hold_the_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let laptop = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 25).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &laptop,
        entry("Laptop", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    take_master(&desk, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");

    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    for key_id in [&d2, &d3] {
        vault
            .keep_push(&PendingPush {
                scid: scid.clone(),
                key_id: key_id.clone(),
            })
            .unwrap();
    }
    let before = record::read(&a, &vault, &did)
        .await
        .unwrap()
        .unwrap()
        .version;
    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(retried.pushes.len(), 2);
    assert!(retried.pushes.iter().all(|(_, sent)| sent.is_ok()));
    assert_eq!(retried.record.unwrap().unwrap(), before + 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);
    assert_eq!(
        opened.record.devices[&d3].holds_master,
        HoldsMaster::Offered
    );
}

/// A device asks for the master key; the holder checks the poster, sends the key, marks the
/// device offered and deletes the request. A request whose body changed after it was signed,
/// or that names another poster, is refused; one asking for a rotation is left for it.
#[tokio::test]
async fn the_holder_answers_a_devices_send_master_request() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 17).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;

    let id = desk
        .post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    assert_eq!(listed.len(), 1);
    let request = &listed[0];
    assert_eq!(
        (request.id.as_str(), request.by.as_str()),
        (id.as_str(), d2.as_str())
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    check_poster(request, &did, &chain).unwrap();
    let mut changed = request.clone();
    changed.expires += 1;
    assert!(matches!(
        check_poster(&changed, &did, &chain),
        Err(ClientError::Poster(_))
    ));
    let mut other = request.clone();
    other.by = "d1".into();
    assert!(matches!(
        check_poster(&other, &did, &chain),
        Err(ClientError::Poster(_))
    ));

    let Answered::MasterSent { sent, deleted } =
        answer(&a, &vault, &did, request, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the master key sent");
    };
    deleted.unwrap();
    assert_eq!(sent.record.unwrap(), 3);
    assert!(a.requests(0).await.unwrap().is_empty());
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
    assert!(take_master(&desk, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_some());

    desk.post_request(
        &DeviceRequestBody::ConfirmRevoke {
            key_ids: vec!["d1".into()],
            rotate: true,
        },
        None,
    )
    .await
    .unwrap();
    let listed = a.requests(0).await.unwrap();
    assert!(matches!(
        answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await,
        Err(ClientError::NeedsWords)
    ));
    assert_eq!(
        a.requests(0).await.unwrap().len(),
        1,
        "left for the rotation"
    );
}

/// The master key goes only to a device the key log lets keep it: not to a server whose claim
/// said no, neither on its request nor by the person's choice, nor to a key the log does not
/// list; and the vault is never unlocked for it.
#[tokio::test]
async fn a_server_that_asks_for_the_master_key_gets_none() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let server = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 18).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &server,
        entry("node", DeviceKind::Server),
        false,
    )
    .await;
    server
        .post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    assert!(matches!(
        answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await,
        Err(ClientError::NotAKeeper(_))
    ));
    assert!(matches!(
        send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await,
        Err(ClientError::NotAKeeper(_))
    ));
    // Nor to a device key the log does not list at all.
    assert!(matches!(
        send_master(&a, &vault, &did, "d9", &SystemClock, &OsRandom).await,
        Err(ClientError::NotAKeeper(_))
    ));
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
    assert!(vault.pending_pushes().unwrap().is_empty());
}

/// A device whose claim did not say `canKeepMaster` writes itself into the record as a desktop
/// app (any linked device can write the record) and asks for the master key: the holder
/// refuses, before any unlock, because the log decides and the record's kind grants nothing.
#[tokio::test]
async fn a_device_the_record_calls_an_app_but_the_log_does_not_let_keep_gets_no_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let device = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 21).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &device,
        entry("node", DeviceKind::Server),
        false,
    )
    .await;
    // The device rewrites its own entry: now the record says it is a desktop app.
    record::write(
        &device,
        &vault,
        &did,
        &[Change::Device {
            key_id: d2.clone(),
            entry: entry("Desk", DeviceKind::DesktopApp),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].kind, DeviceKind::DesktopApp);

    device
        .post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let refused = answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await;
    assert!(
        matches!(&refused, Err(ClientError::NotAKeeper(k)) if *k == d2),
        "{refused:?}"
    );
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(&refused, Err(ClientError::NotAKeeper(k)) if *k == d2),
        "{refused:?}"
    );
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
    assert!(vault.pending_pushes().unwrap().is_empty());
    assert!(take_master(&device, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_none());
}

/// A device whose claim said `canKeepMaster`, listed in the record as a server, asks for the
/// master key: the log lets it keep it, so the holder sends it; the record's kind refuses
/// nothing either.
#[tokio::test]
async fn a_device_the_log_lets_keep_gets_the_master_key_whatever_the_record_says() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let device = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 22).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &device,
        entry("node", DeviceKind::Server),
        true,
    )
    .await;
    device
        .post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let sent = answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            &sent,
            Ok(Answered::MasterSent {
                deleted: Ok(()),
                ..
            })
        ),
        "{sent:?}"
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].kind, DeviceKind::Server);
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
    assert!(take_master(&device, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap()
        .is_some());
}

/// A request answered after it expired is refused before the unlock, and stays in the box.
#[tokio::test]
async fn an_expired_request_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 20).await;
    link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    desk.post_request(
        &DeviceRequestBody::SendMaster {},
        Some(SystemClock.now() + 60),
    )
    .await
    .unwrap();
    let listed = a.requests(0).await.unwrap();
    let refused = answer(
        &a,
        &vault,
        &did,
        &listed[0],
        &Ahead(Cell::new(61)),
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("expired")),
        "{refused:?}"
    );
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
    assert_eq!(a.requests(0).await.unwrap().len(), 1);
}

/// A device without the master key asks to revoke another; the holder revokes it, the record
/// drops it and is no longer wrapped to it, and the request is deleted.
#[tokio::test]
async fn the_holder_answers_a_confirm_revoke_request() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let host = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 19).await;
    link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        true,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;

    phone
        .post_request(
            &DeviceRequestBody::ConfirmRevoke {
                key_ids: vec![d3.clone()],
                rotate: false,
            },
            None,
        )
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let Answered::Revoked { revoked, .. } =
        answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected a revocation");
    };
    revoked.record.unwrap();
    assert_eq!(host.status().await.unwrap().revoked, Some(revoked.head.seq));
    assert!(a.requests(0).await.unwrap().is_empty());
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!opened.record.devices.contains_key(&d3));
    let sealed = a.record().await.unwrap().unwrap();
    assert_eq!(
        sealed.record.wrapped.keys().collect::<Vec<_>>(),
        ["d1", "d2", "recovery"]
    );
    assert_eq!(
        vault.unlocks(),
        vec![MasterUse::Link, MasterUse::Link, MasterUse::Revoke]
    );
}

/// An executor that answers `cosignIncept` with another valid incept (its own master, the
/// same device key) is refused: the vault keeps nothing and nothing is published.
#[tokio::test]
async fn a_swapped_co_signed_incept_is_never_kept_or_published() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    a.fake().swap_incept.set(true);
    let vault = MemoryVault::new();
    let refused = confirmed(15)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(_))),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), 0);
    assert!(vault.pending_incepts().unwrap().is_empty());
    assert_eq!(a.status().await.unwrap().did, None);
}

/// An `openOffer` answer for another offer id is refused: the flow never hands out a link
/// whose offer the store did not take.
#[tokio::test]
async fn an_open_offer_answer_for_another_offer_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 16).await;
    a.fake().other_offer_id.set(true);
    let refused = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("another offer id")),
        "{:?}",
        refused.err()
    );
}

/// A vault whose key for the identity is not the log's current master opens no offer: the
/// flow checks before it signs.
#[tokio::test]
async fn a_vault_key_that_is_not_the_current_master_opens_no_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 17).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let wrong = MemoryVault::new();
    wrong
        .store_master(&scid, 0, ad4m_identity_client::Secret::new([42; 32]))
        .unwrap();
    let refused = LinkFlow::open(
        &a,
        &wrong,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("current master")),
        "{:?}",
        refused.err()
    );
}

/// A screen's `Debug` never shows the words: a surface that logs a screen, or a test that
/// panics with one, must not put the 12 words in a log or a crash report.
#[test]
fn a_create_screen_never_shows_the_words_in_debug_output() {
    let (_flow, screen) = CreateFlow::start(&OsRandom);
    assert!(matches!(&screen, CreateScreen::ShowWords(words) if words.expose().len() == 12));
    assert_eq!(format!("{screen:?}"), "ShowWords(<12 words>)");
}

/// Makes `b` an app that holds the master key of `did`: linked, it asks with `send-master`,
/// `a` answers, and `b`'s vault takes the key (the record marks it holding). Answers `b`'s key
/// id.
async fn holding_app(
    a: &Custody,
    vault: &MemoryVault,
    did: &str,
    b: &Custody,
    b_vault: &MemoryVault,
    entry: DeviceEntry,
) -> String {
    let key_id = link_app(a, vault, did, b, entry, true).await;
    let asked = ask_for_master(b, None).await.unwrap();
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == asked).unwrap();
    answer(a, vault, did, request, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let taken = take_master(b, b_vault, &OsRandom).await.unwrap().unwrap();
    taken.record.unwrap();
    key_id
}

/// Checks that `seed` derives every master and commitment of `events`: the incept lists master
/// #0 and commits to master #1; the rotation to master *n* reveals the words' master *n* with
/// its salt and commits to master *n*+1. Answers the last master's index.
fn assert_words_derive(events: &[Event], seed: &words::Seed) -> u32 {
    let mut n = 0u32;
    for event in events {
        match &event.op {
            Op::Incept { master, next, .. } => {
                assert_eq!(master, &Signer::key(&words::master_key(seed, 0).unwrap()));
                assert_eq!(next, &words::next_commitment(seed, 1).unwrap().0);
            }
            Op::Rotate {
                master, salt, next, ..
            } => {
                n += 1;
                let (_, expected_salt) = words::next_commitment(seed, n).unwrap();
                assert_eq!(master, &Signer::key(&words::master_key(seed, n).unwrap()));
                assert_eq!(salt, &expected_salt);
                assert_eq!(
                    next.as_ref(),
                    Some(&words::next_commitment(seed, n + 1).unwrap().0)
                );
                assert_eq!(
                    event.proof.len(),
                    1,
                    "a rotation is signed by its new master alone"
                );
            }
            _ => {}
        }
    }
    n
}

/// A rotation with the words reveals master #1 (signed by it alone), the vault keeps it in
/// place of master #0, the app that kept the master key gets it in its inbox, and the record
/// keeps the recovery key. The app's vault, still on master #0, takes master #1 from its inbox.
#[tokio::test]
async fn a_rotation_reveals_the_next_master_and_hands_it_to_the_kept_holder() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 23).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[23; 16]);
    let seed = words::seed(&words);

    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!((rotated.index, rotated.tries), (1, 1));
    assert!(rotated.unlinked.is_empty());
    assert_eq!(rotated.pushes.len(), 1);
    assert_eq!(rotated.pushes[0].0, d2);
    assert!(rotated.pushes[0].1.is_ok(), "{:?}", rotated.pushes[0].1);
    rotated.record.as_ref().unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(
        assert_words_derive(&a.events(&did).await.unwrap(), &seed),
        1
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
    assert_eq!(
        opened.recovery.map(|r| r.key),
        Some(ad4m_identity_core::x25519_multikey_of(
            &words::recovery_secret(&seed)
        ))
    );

    assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));
    let Refreshed::Taken(taken) = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap()
    else {
        panic!("expected master #1 taken from the inbox");
    };
    assert_eq!(taken.index, 1);
    taken.record.unwrap();
    assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(1));
    assert!(matches!(
        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);
    // The words alone rotated: the vault was never unlocked for it.
    assert!(!vault.unlocks().contains(&MasterUse::Revoke));
}

/// Custody moves between a rotation's install of the new master and the keep of its holder
/// fact (another app's removal reserves), so the vault keeps the key with no proven fact. The
/// record still gets the rotation's write and the holder its key, and this device claims none.
#[tokio::test]
async fn a_rotation_whose_holder_fact_the_vault_refuses_claims_no_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 23).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[23; 16]);
    let vault = RefusingVault(vault, &["reserve_before_keep"]);

    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.kept.as_ref().ok(), Some(&1));
    rotated.record.as_ref().unwrap();
    assert!(rotated.pushes[0].1.is_ok(), "{:?}", rotated.pushes[0].1);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(vault.holder_fact(&scid).unwrap(), None);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!((d1.holds_master, d1.master_index), (HoldsMaster::No, None));
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
    // The recovery key is attested by the new master all the same.
    assert!(opened.recovery.is_some());
}

/// The same at `create`: the vault refuses master #0's holder fact, so the first version of the
/// record claims no master for this device.
#[tokio::test]
async fn a_create_whose_holder_fact_the_vault_refuses_claims_no_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = RefusingVault(MemoryVault::new(), &["reserve_before_keep"]);
    let created = confirmed(25)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    created.record.unwrap().unwrap();
    assert_eq!(vault.master_index(&created.scid).unwrap(), Some(0));
    let opened = record::read(&a, &vault, &created.did)
        .await
        .unwrap()
        .unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!((d1.holds_master, d1.master_index), (HoldsMaster::No, None));
    assert!(opened.recovery.is_some());
}

/// An app whose push of the new master failed holds a rotated-out key: it forgets it and asks
/// for the current one with `send-master`, and the holder's answer gives it master #1.
#[tokio::test]
async fn a_stale_holder_gets_the_new_master_through_send_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let vault = MemoryVault::new();
    let phone_vault = MemoryVault::new();
    let did = create(&a, &vault, 24).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &phone,
        &phone_vault,
        entry("Phone", DeviceKind::PhoneApp),
    )
    .await;
    let words = words::from_entropy(&[24; 16]);

    a.fake().refuse_inbox_put.set(true);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(rotated.pushes[0].1.is_err());
    // A push that may pass later stays on the retry list, and the record says "offered".
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );

    let Refreshed::Asked(id) = refresh_master(&phone, &phone_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap()
    else {
        panic!("expected a send-master request");
    };
    assert_eq!(phone_vault.master_index(&scid).unwrap(), None);
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == id).unwrap();
    assert_eq!(
        (&request.by, &request.body),
        (&d2, &DeviceRequestBody::SendMaster {})
    );
    let Answered::MasterSent { .. } = answer(&a, &vault, &did, request, &SystemClock, &OsRandom)
        .await
        .unwrap()
    else {
        panic!("expected the master key sent");
    };
    let taken = take_master(&phone, &phone_vault, &OsRandom)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(taken.index, 1);
    assert_eq!(phone_vault.master_index(&scid).unwrap(), Some(1));
}

/// A device's word that it keeps the master key is only its own: a mark another device wrote
/// into the record gets it nothing at a rotation.
#[tokio::test]
async fn a_rotation_pushes_no_master_to_a_device_whose_holder_mark_another_key_wrote() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 160).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // The log lets the phone keep the master key, and it never took it.
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        true,
    )
    .await;
    // The desk marks the phone as holding master #0.
    record::write(
        &desk,
        &desk_vault,
        &did,
        &[Change::Holds {
            key_id: d3.clone(),
            index: 0,
            vault: vault_of(&desk_vault, &did),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d3].holds_master, HoldsMaster::Yes);

    let words = words::from_entropy(&[160; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    let pushed: Vec<&String> = rotated.pushes.iter().map(|(id, _)| id).collect();
    assert_eq!(pushed, vec![&d2]);
}

/// A device that removed its master key gets no new one, even when the record's entry says again
/// that it holds one.
#[tokio::test]
async fn a_device_that_removed_its_master_key_gets_no_new_one_although_the_entry_says_it_holds() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let phone_vault = MemoryVault::new();
    let did = create(&a, &vault, 161).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = holding_app(
        &a,
        &vault,
        &did,
        &phone,
        &phone_vault,
        entry("Phone", DeviceKind::PhoneApp),
    )
    .await;
    remove_master(&phone, &phone_vault, &did, &OsRandom)
        .await
        .unwrap();
    record::write(
        &desk,
        &desk_vault,
        &did,
        &[Change::Holds {
            key_id: d3.clone(),
            index: 0,
            vault: vault_of(&desk_vault, &did),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d3].holds_master, HoldsMaster::Yes);

    let words = words::from_entropy(&[161; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    let pushed: Vec<&String> = rotated.pushes.iter().map(|(id, _)| id).collect();
    assert_eq!(pushed, vec![&d2]);
}

/// Only the custody service has this device's holder fact signed. A holder app that is not it
/// still creates the identity and its record: its entry carries no fact, so no other device
/// counts it as a copy of the master key.
#[tokio::test]
async fn a_holder_that_is_not_custody_creates_the_record_without_a_holder_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    a.fake().not_custody.set(true);
    let created = confirmed(163)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(created.record, Some(Ok(_))),
        "{:?}",
        created.record
    );
    let did = created.did;
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!(
        (d1.holds_master, &d1.holder_fact),
        (HoldsMaster::Yes, &None)
    );
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    assert!(matches!(
        remove_master(&desk, &desk_vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
}

/// The refusal of this device's holder fact stops no rotation: the record is re-attested and
/// the holders are sent the new master key.
#[tokio::test]
async fn a_rotation_by_a_holder_that_is_not_custody_still_pushes_the_new_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 164).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    a.fake().not_custody.set(true);
    let words = words::from_entropy(&[164; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(rotated.record.is_ok(), "{:?}", rotated.record);
    let pushed: Vec<&String> = rotated.pushes.iter().map(|(id, _)| id).collect();
    assert_eq!(pushed, vec![&d2]);
}

/// A holder app that is not custody still removes its copy of the master key.
#[tokio::test]
async fn a_holder_that_is_not_custody_removes_its_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 165).await;
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    a.fake().not_custody.set(true);
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    let scid = did.rsplit(':').next().unwrap();
    assert_eq!(vault.master_index(scid).unwrap(), None);
    let opened = record::read(&desk, &desk_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
}

/// The record's kind is a label any device can write, so it ticks no device off the lock-out.
#[tokio::test]
async fn a_restore_locks_out_every_device_by_default() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let server = custody(&store, 2);
    let bot = custody(&store, 3);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 162).await;
    link_app(
        &a,
        &vault,
        &did,
        &server,
        entry("Home server", DeviceKind::Server),
        false,
    )
    .await;
    link_app(
        &a,
        &vault,
        &did,
        &bot,
        entry("Cloud", DeviceKind::CoasysCloud),
        false,
    )
    .await;
    let words = words::from_entropy(&[162; 16]);
    let flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let ticked: Vec<(&str, bool)> = flow
        .devices()
        .iter()
        .map(|d| (d.key_id.as_str(), d.lock_out))
        .collect();
    assert_eq!(ticked, vec![("d1", true), ("d2", true), ("d3", true)]);
}

/// A device removes its master key only while another app holds it, and the record says so
/// before the vault forgets it; the last holder is refused.
#[tokio::test]
async fn removing_the_master_key_is_refused_on_its_only_holder() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 28).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();

    // Before any app holds it, `a` is the only holder.
    assert!(matches!(
        remove_master(&a, &vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));

    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), None);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);

    // Now the desk is the only holder.
    assert!(matches!(
        remove_master(&desk, &desk_vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
    assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));
}

/// Yields until `reached` answers true. Panics, naming `what`, after 30 s: a participant that
/// returned early then fails its test instead of hanging it.
async fn wait_until(what: &str, reached: impl Fn() -> bool) {
    let deadline = Instant::now() + Duration::from_secs(30);
    while !reached() {
        assert!(Instant::now() < deadline, "still waiting for {what}");
        tokio::task::yield_now().await;
    }
}

/// An executor whose first `identity.recordPut` waits until every executor sharing `arrived`
/// reached its own: the writers have all read the same record version before any writes.
struct Gated<'a> {
    inner: &'a Adapted,
    arrived: &'a Cell<usize>,
    writers: usize,
    waited: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for Gated<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" && !self.waited.replace(true) {
            self.arrived.set(self.arrived.get() + 1);
            wait_until("every writer to reach identity.recordPut", || {
                self.arrived.get() >= self.writers
            })
            .await;
        }
        self.inner.call(method, params).await
    }
}

/// Two holders removing the master key at once: each saw the other in the record, but the
/// check runs again on the version each write builds on, so one removes it and the other is
/// refused with `OnlyCopy`; one copy remains.
#[tokio::test]
async fn two_holders_removing_the_master_key_at_once_leave_one_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let phone_vault = MemoryVault::new();
    let did = create(&a, &vault, 30).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &vault,
        &did,
        &phone,
        &phone_vault,
        entry("Phone", DeviceKind::PhoneApp),
    )
    .await;
    // The creator (d1, listed holding master #0) removes its copy first: the desk and the
    // phone are the two holders.
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();

    let arrived = Cell::new(0);
    let gated = |inner| {
        ViaExecutor::new(Gated {
            inner,
            arrived: &arrived,
            writers: 2,
            waited: Cell::new(false),
        })
    };
    let (desk_gated, phone_gated) = (gated(desk.rpc()), gated(phone.rpc()));
    let (by_desk, by_phone) = tokio::join!(
        remove_master(&desk_gated, &desk_vault, &did, &OsRandom),
        remove_master(&phone_gated, &phone_vault, &did, &OsRandom),
    );
    assert_eq!(arrived.get(), 2, "both read the record before either wrote");
    let refused = [&by_desk, &by_phone]
        .iter()
        .filter(|r| matches!(r, Err(ClientError::OnlyCopy)))
        .count();
    let removed = [&by_desk, &by_phone].iter().filter(|r| r.is_ok()).count();
    assert_eq!((removed, refused), (1, 1), "{by_desk:?} {by_phone:?}");
    let kept = [&desk_vault, &phone_vault]
        .iter()
        .filter(|v| v.master_index(&scid).unwrap() == Some(0))
        .count();
    assert_eq!(kept, 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let holders = opened
        .record
        .devices
        .values()
        .filter(|e| e.holds_master == HoldsMaster::Yes)
        .count();
    assert_eq!(holders, 1);
}

/// An executor that yields to the scheduler before each call, so two flows that run at once
/// interleave at every RPC boundary (as two devices on a network do).
struct Yielding<'a>(&'a Adapted);

#[async_trait(?Send)]
impl ExecutorRpc for Yielding<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.0.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        tokio::task::yield_now().await;
        self.0.call(method, params).await
    }
}

/// From the review of #1667: two holders that remove the master key while their flows
/// interleave at every call. The creator removes its copy first, so the desk and the phone are
/// the two holders; exactly one of them removes its copy and one copy is left.
#[tokio::test]
async fn two_holders_removing_at_once_leave_at_least_one_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let phone_vault = MemoryVault::new();
    let did = create(&a, &vault, 41).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = holding_app(
        &a,
        &vault,
        &did,
        &phone,
        &phone_vault,
        entry("Phone", DeviceKind::PhoneApp),
    )
    .await;
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    let opened = record::read(&desk, &desk_vault, &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.record.devices[&d3].holds_master, HoldsMaster::Yes);
    assert!(opened
        .record
        .devices
        .get("d1")
        .is_none_or(|e| e.holds_master == HoldsMaster::No));

    let yd = ViaExecutor::new(Yielding(desk.rpc()));
    let yp = ViaExecutor::new(Yielding(phone.rpc()));
    let (first, second) = tokio::join!(
        remove_master(&yd, &desk_vault, &did, &OsRandom),
        remove_master(&yp, &phone_vault, &did, &OsRandom)
    );
    let removed = [&first, &second].iter().filter(|r| r.is_ok()).count();
    let refused = [&first, &second]
        .iter()
        .filter(|r| matches!(r, Err(ClientError::OnlyCopy)))
        .count();
    assert_eq!((removed, refused), (1, 1), "{first:?} {second:?}");
    let left = [
        desk_vault.master_index(&scid).unwrap(),
        phone_vault.master_index(&scid).unwrap(),
    ];
    assert_eq!(
        left.iter().filter(|k| **k == Some(0)).count(),
        1,
        "{left:?}"
    );
    let opened = record::read(&desk, &desk_vault, &did)
        .await
        .unwrap()
        .unwrap();
    let holders = [&d2, &d3]
        .iter()
        .filter(|d| opened.record.devices[**d].holds_master == HoldsMaster::Yes)
        .count();
    assert_eq!(holders, 1);
}

/// `holdsMaster: true` counts as another copy only for the current master: a device whose
/// entry names an older master index (its vault kept the key a rotation rotated out) is not one.
#[tokio::test]
async fn a_holder_of_a_rotated_out_master_is_not_another_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 31).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].master_index, Some(0));

    let words = words::from_entropy(&[31; 16]);
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    // The desk, still on master #0, says it holds the master key.
    record::write(
        &desk,
        &desk_vault,
        &did,
        &[
            Change::Holds {
                key_id: d2.clone(),
                index: 0,
                vault: vault_of(&desk_vault, &did),
            },
            Change::HolderFact { kept: Some(0) },
        ],
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(matches!(
        remove_master(&a, &vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));

    // Once it takes master #1 it is one.
    let Refreshed::Taken(taken) = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap()
    else {
        panic!("expected master #1 taken from the inbox");
    };
    taken.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        (
            opened.record.devices[&d2].holds_master,
            opened.record.devices[&d2].master_index
        ),
        (HoldsMaster::Yes, Some(1))
    );
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), None);
}

/// A mark another device wrote is no copy either: the device keeping the only master key is not
/// talked into removing it by a record that says a second device holds it.
#[tokio::test]
async fn a_holder_mark_another_key_wrote_is_not_another_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 163).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    // The log lets the phone keep the master key, and it never took it.
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        true,
    )
    .await;
    record::write(
        &desk,
        &desk_vault,
        &did,
        &[Change::Holds {
            key_id: d3.clone(),
            index: 0,
            vault: vault_of(&desk_vault, &did),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(matches!(
        remove_master(&a, &vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
}

/// The record's device kind grants nothing: a desktop app whose claim said it does not keep the
/// master key writes `holdsMaster: true` for itself in the record. It does not count as another
/// holder for `remove_master`, and a rotation does not send it the new master.
#[tokio::test]
async fn a_device_the_log_does_not_let_keep_the_master_key_is_no_holder() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 29).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    record::write(
        &desk,
        &vault,
        &did,
        &[Change::HoldsMaster {
            key_id: d2.clone(),
            holds: HoldsMaster::Yes,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        (
            opened.record.devices[&d2].kind,
            opened.record.devices[&d2].holds_master
        ),
        (DeviceKind::DesktopApp, HoldsMaster::Yes)
    );

    assert!(matches!(
        remove_master(&a, &vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));

    let words = words::from_entropy(&[29; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
    assert!(vault.pending_pushes().unwrap().is_empty());
    rotated.record.unwrap();
    assert!(matches!(
        remove_master(&a, &vault, &did, &OsRandom).await,
        Err(ClientError::OnlyCopy)
    ));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
}

/// What [`Racing`] appends before the next publish reaches the store.
enum Race {
    /// Another app rotates with the same words.
    Rotate,
    /// Another app revokes this key with the current master.
    Revoke(String),
}

/// An executor where another app's event lands on the head just before each of the next
/// publishes, so they meet a `409`.
struct Racing<'a> {
    inner: &'a Adapted,
    seed: words::Seed,
    races: RefCell<Vec<Race>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for Racing<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let race = (method == "identity.publish" && !self.races.borrow().is_empty())
            .then(|| self.races.borrow_mut().remove(0));
        if let Some(race) = race {
            let fake = self.inner.rpc();
            let scid = fake.identity.borrow().clone().unwrap();
            let chain = fold_page(&fake.log(&scid).await?);
            let n = (chain.state().masters.len() - 1) as u32;
            let event = match race {
                Race::Rotate => {
                    let (_, salt) = words::next_commitment(&self.seed, n + 1).unwrap();
                    let (next, _) = words::next_commitment(&self.seed, n + 2).unwrap();
                    let master = words::master_key(&self.seed, n + 1).unwrap();
                    build::rotate(&chain, &master, &salt, Some(next), &[]).unwrap()
                }
                Race::Revoke(id) => {
                    let master = words::master_key(&self.seed, n).unwrap();
                    build::revoke(&chain, &master, &[id], None).unwrap()
                }
            };
            self.inner
                .call(
                    "identity.publish",
                    json!({ "events": [serde_json::to_value(&event).unwrap()] }),
                )
                .await?;
        }
        self.inner.call(method, params).await
    }
}

/// A rotation that meets a `409` is built again on the new head: it revokes only the keys
/// still valid there, and after another app's rotation with the same words it reveals the
/// master after that one. A rotation whose answer was lost is found in the log, not published
/// twice. A log that keeps moving stops it after `MAX_TRIES` builds.
#[tokio::test]
async fn a_rotation_that_meets_a_409_is_built_again_on_the_new_head() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let host = custody(&store, 2);
    let server = custody(&store, 3);
    let extra = custody(&store, 4);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 25).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &server,
        entry("server", DeviceKind::Server),
        false,
    )
    .await;
    let words = words::from_entropy(&[25; 16]);
    let racing = |races| {
        ViaExecutor::new(Racing {
            inner: a.rpc(),
            seed: words::seed(&words),
            races: RefCell::new(races),
        })
    };

    // Another app rotated to master #1 first: this one reveals master #2.
    let rotated = rotate(
        &racing(vec![Race::Rotate]),
        &vault,
        &did,
        &words,
        std::slice::from_ref(&d2),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!((rotated.index, rotated.tries), (2, 2));
    assert_eq!(rotated.unlinked, vec![d2.clone()]);
    // dropped by the rotation: unlinked at its seq, never revoked
    let (unlinked, revoked) = key_end(&a, &did, &d2).await;
    assert_eq!((unlinked, revoked), (Some(4), None));
    assert_eq!(host.status().await.unwrap().revoked, None);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(2));

    // Another app revoked d3 first: the rebuilt rotation revokes nothing.
    let rotated = rotate(
        &racing(vec![Race::Revoke(d3.clone())]),
        &vault,
        &did,
        &words,
        std::slice::from_ref(&d3),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!((rotated.index, rotated.tries), (3, 2));
    assert!(rotated.unlinked.is_empty());
    assert_eq!(server.status().await.unwrap().revoked, Some(5));

    // The rotation landed but its answer was lost: found in the log, not published again.
    a.fake().lose_publish_answer.set(true);
    let publishes = a.fake().publishes.get();
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!((rotated.index, rotated.tries), (4, 1));
    assert_eq!(a.fake().publishes.get(), publishes + 1);
    assert_eq!(rotated.head.seq, 7);

    // Another app with the same words made the very same rotation first: the store holds
    // this event, so it stands.
    let rotated = rotate(
        &racing(vec![Race::Rotate]),
        &vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!((rotated.index, rotated.tries, rotated.head.seq), (5, 1, 8));

    // Every build meets a 409.
    let d4 = link_app(
        &a,
        &vault,
        &did,
        &extra,
        entry("server 2", DeviceKind::Server),
        false,
    )
    .await;
    let publishes = a.fake().publishes.get();
    let busy = rotate(
        &racing((0..MAX_TRIES).map(|_| Race::Rotate).collect()),
        &vault,
        &did,
        &words,
        &[d4],
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(matches!(busy, Err(ClientError::LogBusy)), "{busy:?}");
    assert_eq!(a.fake().publishes.get(), publishes + 2 * MAX_TRIES);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(5), "nothing kept");

    let events = a.events(&did).await.unwrap();
    assert_eq!(
        assert_words_derive(&events, &words::seed(&words)),
        5 + MAX_TRIES as u32
    );
}

/// "Also rotate my master key": a device asks for a revocation with a rotation, which the
/// holder answers with the words; the holder revokes with a rotation by itself too. Wrong
/// words, an empty list or an unknown key are refused before anything is published.
#[tokio::test]
async fn a_revocation_with_a_rotation_needs_the_words() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let host = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 26).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        true,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let words = words::from_entropy(&[26; 16]);

    for refused in [vec![], vec!["d9".to_string()]] {
        assert!(matches!(
            ask_confirm_revoke(&phone, &did, &refused, true, None).await,
            Err(ClientError::Protocol(_))
        ));
    }
    assert!(a.requests(0).await.unwrap().is_empty());
    let id = ask_confirm_revoke(&phone, &did, std::slice::from_ref(&d3), true, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == id).unwrap();
    assert_eq!(
        request.body,
        DeviceRequestBody::ConfirmRevoke {
            key_ids: vec![d3.clone()],
            rotate: true
        }
    );
    let other = words::from_entropy(&[99; 16]);
    assert!(matches!(
        answer_with_words(
            &a,
            &vault,
            &did,
            request,
            None,
            &other,
            &SystemClock,
            &OsRandom
        )
        .await,
        Err(ClientError::NotTheseWords(_))
    ));
    assert_eq!(a.events(&did).await.unwrap().len(), 3, "nothing published");

    let Answered::Rotated { rotated, deleted } = answer_with_words(
        &a,
        &vault,
        &did,
        request,
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap() else {
        panic!("expected a rotation");
    };
    deleted.unwrap();
    rotated.kept.as_ref().unwrap();
    // rotated first (unlinking the target), then revoked by its own event: `head` is the revoke
    assert_eq!(
        (rotated.index, rotated.unlinked.clone()),
        (1, vec![d3.clone()])
    );
    let revoke_seq = rotated.head.seq;
    assert_eq!(
        key_end(&a, &did, &d3).await,
        (Some(revoke_seq - 1), Some(revoke_seq)),
        "unlinked by the rotation, revoked by the next event"
    );
    assert_eq!(host.status().await.unwrap().revoked, Some(revoke_seq));
    assert!(
        a.requests(0).await.unwrap().is_empty(),
        "deleted by master #1"
    );
    rotated.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!opened.record.devices.contains_key(&d3));

    assert!(matches!(
        revoke_and_rotate(&a, &vault, &did, &[], None, &words, &SystemClock, &OsRandom).await,
        Err(ClientError::Protocol(_))
    ));
    assert!(matches!(
        revoke_and_rotate(
            &a,
            &vault,
            &did,
            &["d1".into()],
            None,
            &words,
            &SystemClock,
            &OsRandom
        )
        .await,
        Err(ClientError::Protocol(_))
    ));
    let publishes = a.fake().publishes.get();
    let since = SystemClock.now() * 1000;
    let rotated = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(since),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    // two events: the rotation that unlinks the target, then the explicit revoke (with the
    // person's `since`) signed by the new master
    assert_eq!(a.fake().publishes.get(), publishes + 2);
    assert_eq!(
        (rotated.index, rotated.unlinked.clone()),
        (2, vec![d2.clone()])
    );
    let revoke_seq = rotated.head.seq;
    assert_eq!(phone.status().await.unwrap().revoked, Some(revoke_seq));
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let record = &chain.state().keys[&d2];
    assert_eq!(
        (record.revoked, record.revoked_since, record.unlinked),
        (Some(revoke_seq), Some(since), Some(revoke_seq - 1))
    );
    // revoking a key the log already revoked publishes only the rotation (the log's head is
    // the revoke, not a rotation: no retry)
    let again = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(again.index, 3);
    assert_eq!(a.fake().publishes.get(), publishes + 3);
    assert_eq!(
        assert_words_derive(&a.events(&did).await.unwrap(), &words::seed(&words)),
        3
    );
}

/// A confirm-revoke answered with the words takes the person's `since`: what the store accepted
/// from the revoked device at or after it is distrusted, though the store took it before the
/// revoke.
#[tokio::test]
async fn a_confirm_revoke_answer_backdates_the_revoke_to_its_since() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let host = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 100).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let since = since_after_writes();
    let rename = Change::Rename {
        key_id: "d1".into(),
        name: "Not mine".into(),
    };
    record::write(&host, &MemoryVault::new(), &did, &[rename], &OsRandom)
        .await
        .unwrap();
    ask_confirm_revoke(&host, &did, std::slice::from_ref(&d2), true, None)
        .await
        .unwrap();
    let request = a.requests(0).await.unwrap().remove(0);
    // The answer's own record writes fail, so the host's version stays the newest.
    a.fake().refuse_record_puts.set(9);

    let answered = answer_with_words(
        &a,
        &vault,
        &did,
        &request,
        Some(since),
        &words::from_entropy(&[100; 16]),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(matches!(answered, Answered::Rotated { .. }), "{answered:?}");
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys[&d2].revoked_since, Some(since));
    let read = record::read(&a, &vault, &did).await;
    assert!(
        matches!(&read, Err(ClientError::Record(record_core::RecordError::Distrusted(id))) if *id == d2),
        "{read:?}"
    );
}

/// A `since` (ms) after every record write made so far. A reader refuses a revoked writer's
/// record that the store accepted in the second `since` falls in, or later (K17), so this waits
/// for the clock's next second.
fn since_after_writes() -> u64 {
    let written = SystemClock.now();
    loop {
        let now = SystemClock.now();
        if now > written {
            return now * 1000;
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// A store serves a valid prefix of the log, ending two rotations back, to a computer that has
/// no memory of it. The key index still lists the next master, so no second rotation is signed
/// at the taken position: not by a restore, and not by a rotation from the words.
#[tokio::test]
async fn a_restore_refuses_a_log_that_ends_before_a_master_the_key_index_lists() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 66).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[66; 16]);
    for _ in 0..2 {
        rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
            .await
            .unwrap();
    }
    let log = a.events(&did).await.unwrap();
    let publishes = a.fake().publishes.get();

    new.fake().serve_log_prefix.set(Some(1));
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let lock_out = ["d1".to_string()];
    let refused = flow
        .finish(&lock_out, None, entry("New laptop", DeviceKind::DesktopApp))
        .await;
    assert!(
        matches!(refused, Err(ClientError::LogBehind { index: 1 })),
        "{refused:?}"
    );
    assert_eq!(new.fake().publishes.get(), 0, "nothing signed was sent");
    assert_eq!(new_vault.staged_index(&scid).unwrap(), None);

    a.fake().serve_log_prefix.set(Some(1));
    let refused = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::LogBehind { index: 1 })),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    a.fake().serve_log_prefix.set(None);
    assert_eq!(a.events(&did).await.unwrap(), log);

    // The same flow goes through once the whole log is served.
    new.fake().serve_log_prefix.set(None);
    let restored = flow
        .finish(&lock_out, None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert_eq!(restored.index, 3);
}

/// The lock-out's `since` covers a record the locked-out device wrote, so that version no longer
/// opens (K17): the restore's record write goes over it, takes nothing from it, and keeps the
/// words' recovery key, attested by the new master.
#[tokio::test]
async fn a_restore_writes_over_a_record_its_since_covers() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 65).await;
    let words = words::from_entropy(&[65; 16]);
    let since = SystemClock.now() * 1000;
    record::write(
        &a,
        &vault,
        &did,
        &[Change::Rename {
            key_id: "d1".into(),
            name: "Written after since".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();

    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(flow.record_error().is_none(), "{:?}", flow.record_error());
    let restored = flow
        .finish(
            &["d1".to_string()],
            Some(since),
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await
        .unwrap();
    assert_eq!(restored.revoked, ["d1"]);
    let enrolled = restored.enrolled.as_ref().unwrap();
    let written = *enrolled.record.as_ref().unwrap();
    let opened = record::read(&new, &new_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, written);
    assert_eq!(
        opened.record.devices.keys().collect::<Vec<_>>(),
        [&enrolled.key_id],
        "nothing of the refused version is kept"
    );
    assert_eq!(opened.recovery.unwrap().attestation.key_id, "m1");
}

/// The words alone restore the identity on a new device: a wrong word is named, words of no
/// identity are refused; the right ones find the identity by its master #0, list its devices
/// by name (every one ticked), rotate to master #1 revoking the ones left ticked, link this
/// device, and write the record listing it as the holder.
#[tokio::test]
async fn the_words_restore_the_identity_on_a_new_device() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let host = custody(&store, 3);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 27).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let words = words::from_entropy(&[27; 16]);

    let mut typed = words.words();
    typed[4] = "zebrra";
    match RestoreFlow::start(&new, &new_vault, &typed.join(" "), &SystemClock, &OsRandom).await {
        Err(ClientError::Words(words::WordsError::UnknownWord { position, word, .. })) => {
            assert_eq!((position, word.as_str()), (5, "zebrra"));
        }
        Err(e) => panic!("expected the word named, got {e:?}"),
        Ok(_) => panic!("expected the word named"),
    }
    let unknown = words::from_entropy(&[98; 16]);
    assert!(matches!(
        RestoreFlow::start(&new, &new_vault, unknown.phrase(), &SystemClock, &OsRandom).await,
        Err(ClientError::NotTheseWords(_))
    ));

    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(flow.did(), did);
    assert!(flow.record_error().is_none(), "{:?}", flow.record_error());
    let mut devices = flow.devices().to_vec();
    devices.sort_by(|x, y| x.key_id.cmp(&y.key_id));
    let events_before = new.events(&did).await.unwrap();
    let added = |id: &str| {
        ad4m_identity_core::fold(&events_before)
            .unwrap()
            .state()
            .keys[id]
            .added
    };
    assert_eq!(
        devices,
        vec![
            ListedDevice {
                key_id: "d1".into(),
                added: 0,
                keeper: true,
                name: Some("This computer".into()),
                kind: Some(DeviceKind::DesktopApp),
                lock_out: true
            },
            ListedDevice {
                key_id: d2.clone(),
                added: added(&d2),
                keeper: true,
                name: Some("Desk".into()),
                kind: Some(DeviceKind::DesktopApp),
                lock_out: true
            },
            ListedDevice {
                key_id: d3.clone(),
                added: added(&d3),
                keeper: false,
                name: Some("host".into()),
                kind: Some(DeviceKind::CommunityHost),
                lock_out: true
            },
        ]
    );
    assert!(added(&d2) > 0 && added(&d3) > added(&d2));
    assert!(vault.unlocks().iter().all(|u| *u != MasterUse::Revoke));

    // The person unticks the host.
    let lock_out: Vec<String> = devices
        .iter()
        .filter(|d| d.key_id != d3)
        .map(|d| d.key_id.clone())
        .collect();
    let since = since_after_writes();
    let restored = flow
        .finish(
            &lock_out,
            Some(since),
            entry("New phone", DeviceKind::PhoneApp),
        )
        .await
        .unwrap();
    assert_eq!((restored.index, restored.tries), (1, 1));
    assert_eq!(restored.revoked, lock_out);
    let enrolled = restored.enrolled.as_ref().unwrap();
    assert_eq!(enrolled.key_id, "d4");
    assert!(enrolled.pushes.is_empty(), "the kept holder was locked out");
    enrolled.record.as_ref().unwrap();
    assert_eq!(new_vault.staged_index(&scid).unwrap(), None);
    // The rotation is published: a second `finish` on the flow is refused, not rotated again.
    assert!(matches!(
        flow.finish(&[], None, entry("New phone", DeviceKind::PhoneApp))
            .await,
        Err(ClientError::Protocol(_))
    ));
    assert_eq!(new_vault.master_index(&scid).unwrap(), Some(1));

    let status = new.status().await.unwrap();
    assert_eq!(
        (status.did.as_deref(), status.key_id.as_deref()),
        (Some(did.as_str()), Some("d4"))
    );
    // locked out by an explicit revoke after the rotation, with the person's `since`: the
    // rotation unlinks each of them (the log shows them ended there), the revoke follows
    let revoke_seq = restored.head.seq;
    for id in ["d1", d2.as_str()] {
        assert_eq!(
            key_end(&new, &did, id).await,
            (Some(revoke_seq - 1), Some(revoke_seq)),
            "{id}: unlinked by the rotation, revoked by the next event"
        );
    }
    assert_eq!(key_end(&new, &did, &d3).await, (None, None));
    let chain = ad4m_identity_core::fold(&new.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys["d1"].revoked_since, Some(since));
    assert_eq!(chain.state().keys[&d2].revoked_since, Some(since));
    assert_eq!(
        chain.state().masters[1].added,
        revoke_seq - 1,
        "rotate, then revoke"
    );

    let opened = record::read(&new, &new_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d4"].name, "New phone");
    assert_eq!(opened.record.devices["d4"].holds_master, HoldsMaster::Yes);
    assert!(opened.record.devices.contains_key(&d3));
    assert!(!opened.record.devices.contains_key(&d2));
    let sealed = new.record().await.unwrap().unwrap();
    assert_eq!(
        sealed.record.wrapped.keys().collect::<Vec<_>>(),
        [d3.as_str(), "d4", "recovery"]
    );
    assert_eq!(
        assert_words_derive(&new.events(&did).await.unwrap(), &words::seed(&words)),
        1
    );

    // The restored device holds the current master: it links and rotates as any holder.
    let rotated = rotate(&new, &new_vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 2);
}

// ─── rotate first, then revoke (review of #1667) ───

/// An executor that refuses the `identity.publish` of a `revoke` while `refuse` is set (the
/// store does not answer); everything else goes through.
struct RefusingRevoke<'a> {
    inner: &'a Adapted,
    refuse: Cell<bool>,
    /// `identity.inboxPut` calls that went through.
    puts: Cell<usize>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RefusingRevoke<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" && self.refuse.get() {
            let first = Event::from_json(&params["events"][0]).unwrap();
            if matches!(first.op, Op::Revoke { .. }) {
                return Err(RpcError {
                    code: 503,
                    message: "the store did not answer".into(),
                });
            }
        }
        if method == "identity.inboxPut" {
            self.puts.set(self.puts.get() + 1);
        }
        self.inner.call(method, params).await
    }
}

/// The store freezes an identity after a rival event by the current master and then accepts
/// only a `rotate`. A revoke signed by the current master gets `forked`, so "revoke and
/// rotate" rotates first and revokes with the new master: the owner recovers with the words,
/// and the targets end revoked with the person's `since`.
#[tokio::test]
async fn revoke_and_rotate_recovers_a_frozen_identity() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 61).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[61; 16]);

    // Whoever holds master #0 signs a second event at the head's seq: a fork, which freezes.
    let events = a.events(&did).await.unwrap();
    let before = ad4m_identity_core::fold(&events[..events.len() - 1]).unwrap();
    let m0 = words::master_key(&words::seed(&words), 0).unwrap();
    let rival = build::revoke(&before, &m0, &["d1".to_string()], None).unwrap();
    let (code, body) = store
        .send(
            "POST",
            &format!("/v1/logs/{scid}/events"),
            Some(&json!({ "events": [rival] })),
            None,
        )
        .await;
    assert_eq!((code, body["error"].as_str()), (409, Some("forked")));
    // Frozen: a revoke signed by the current master is refused too.
    let refused = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Rpc(e)) if e.code == 409),
        "{refused:?}"
    );

    let since = SystemClock.now() * 1000;
    let rotated = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(since),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(rotated.index, 1);
    assert_eq!(rotated.unlinked, vec![d2.clone()]);
    rotated.record.as_ref().unwrap();
    let revoke_seq = rotated.head.seq;
    assert_eq!(
        key_end(&a, &did, &d2).await,
        (Some(revoke_seq - 1), Some(revoke_seq))
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys[&d2].revoked_since, Some(since));
    assert_eq!(
        chain.state().masters[1].added,
        revoke_seq - 1,
        "rotate, then revoke"
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!opened.record.devices.contains_key(&d2));
}

/// The keys to revoke never receive the new master: a holder that is revoked right after is
/// the device the person fears holds the old one. A holder that stays is sent it.
#[tokio::test]
async fn revoke_and_rotate_sends_the_new_master_to_no_revoked_device() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let laptop = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let laptop_vault = MemoryVault::new();
    let did = create(&a, &vault, 62).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = holding_app(
        &a,
        &vault,
        &did,
        &laptop,
        &laptop_vault,
        entry("Laptop", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[62; 16]);
    let rotated = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let sent: Vec<&str> = rotated.pushes.iter().map(|(id, _)| id.as_str()).collect();
    assert_eq!(sent, [d3.as_str()], "the revoked desk got no copy");
    assert!(rotated.pushes[0].1.is_ok());
    assert_eq!(key_end(&a, &did, &d2).await.1, Some(rotated.head.seq));
}

/// A rotation whose revoke fails stands: the error says the master key is rotated and the
/// devices are not yet revoked, and `finish_revoke` with the error's `pending` publishes only
/// the revoke (no second rotation), with the person's `since`. A `since` later than now is
/// refused before the rotation, so no rotation is left without its revoke.
#[tokio::test]
async fn a_failed_revoke_after_the_rotation_is_retried_without_a_second_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 63).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[63; 16]);
    let flaky = ViaExecutor::new(RefusingRevoke {
        inner: a.rpc(),
        refuse: Cell::new(false),
        puts: Cell::new(0),
    });
    let publishes = a.fake().publishes.get();

    let later = SystemClock.now() * 1000 + 3_600_000;
    let future = revoke_and_rotate(
        &flaky,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(later),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(future, Err(ClientError::Protocol(_))),
        "{future:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes, "nothing published");

    let since = SystemClock.now() * 1000;
    flaky.rpc().refuse.set(true);
    let failed = revoke_and_rotate(
        &flaky,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(since),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    assert_eq!(
        pending,
        PendingRevoke {
            did: did.clone(),
            index: 1,
            key_ids: vec![d2.clone()]
        }
    );
    assert_eq!(a.fake().publishes.get(), publishes + 1, "the rotation");
    let rotation_seq = a.events(&did).await.unwrap().len() as u64 - 1;
    assert_eq!(
        key_end(&a, &did, &d2).await,
        (Some(rotation_seq), None),
        "unlinked by the rotation, not revoked yet"
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert!(
        !chain.state().key_valid_at(&d2, chain.head().seq),
        "no longer valid for new links while pending"
    );

    flaky.rpc().refuse.set(false);
    let rotated = finish_revoke(
        &flaky,
        &vault,
        &did,
        &words,
        &pending,
        Some(since),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 2, "only the revoke");
    rotated.record.as_ref().unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "no second rotation");
    assert_eq!(chain.state().keys[&d2].unlinked, Some(rotation_seq));
    assert_eq!(chain.state().keys[&d2].revoked, Some(rotated.head.seq));
    assert_eq!(chain.state().keys[&d2].revoked_since, Some(since));
}

/// A target the log already unlinked ended earlier: the rotation names only the targets still
/// valid, and the revoke still takes both (a revoke wins over an unlink).
#[tokio::test]
async fn a_target_unlinked_before_the_call_is_not_in_the_rotation_but_is_revoked() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 72).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[72; 16]);

    let unlinked = unlink_key(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let unlink_seq = unlinked.head.seq;
    assert_eq!(
        key_end(&a, &did, &d2).await,
        (Some(unlink_seq), None),
        "unlinked, not revoked"
    );

    // `since` is now: after the keys' adds, before the rotation and the revoke.
    let since = SystemClock.now() * 1000;
    let rotated = revoke_and_rotate(
        &a,
        &vault,
        &did,
        &[d2.clone(), d3.clone()],
        Some(since),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(rotated.unlinked, vec![d3.clone()], "d2 ended earlier");
    let revoke_seq = rotated.head.seq;
    assert_eq!(
        key_end(&a, &did, &d2).await,
        (Some(unlink_seq), Some(revoke_seq)),
        "keeps its earlier unlink, revoked by the revoke"
    );
    assert_eq!(
        key_end(&a, &did, &d3).await,
        (Some(revoke_seq - 1), Some(revoke_seq)),
        "unlinked by the rotation, revoked by the revoke"
    );
}

/// A restore whose revoke fails after the rotation: `finish` says so, the devices are not
/// reported locked out, and `revoke_locked_out` publishes the revoke and enrols.
#[tokio::test]
async fn a_restore_whose_revoke_fails_is_retried_by_revoke_locked_out() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 64).await;
    let words = words::from_entropy(&[64; 16]);
    let new = ViaExecutor::new(RefusingRevoke {
        inner: &new_rpc,
        refuse: Cell::new(true),
        puts: Cell::new(0),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let later = SystemClock.now() * 1000 + 3_600_000;
    let future = flow
        .finish(
            &["d1".to_string()],
            Some(later),
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await;
    assert!(
        matches!(future, Err(ClientError::Protocol(_))),
        "{future:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), 1, "nothing published");

    let since = SystemClock.now() * 1000;
    let failed = flow
        .finish(
            &["d1".to_string()],
            Some(since),
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await;
    assert!(
        matches!(
            &failed,
            Err(ClientError::RotatedNotRevoked { pending, .. }) if pending.index == 1
        ),
        "{failed:?}"
    );
    let rotation_seq = a.events(&did).await.unwrap().len() as u64 - 1;
    assert_eq!(
        key_end(&a, &did, "d1").await,
        (Some(rotation_seq), None),
        "unlinked by the rotation, not revoked yet"
    );
    new.rpc().refuse.set(false);
    let restored = flow
        .revoke_locked_out(Some(since), entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert_eq!(
        (restored.index, restored.revoked.clone()),
        (1, vec!["d1".to_string()])
    );
    restored.enrolled.as_ref().unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "no second rotation");
    assert_eq!(chain.state().keys["d1"].revoked_since, Some(since));
    assert!(matches!(
        flow.revoke_locked_out(None, entry("New laptop", DeviceKind::DesktopApp))
            .await,
        Err(ClientError::Protocol(_))
    ));
}

/// A restore whose revoke is refused after the rotation leaves the lost device valid, so
/// `enrol` and a second `finish` refuse and push nothing (the lost device would be sent the new
/// master). The refusal here is a `since` before the key's add: `revoke_locked_out` takes the
/// corrected `since`, publishes only the revoke, enrols, and sends the new master to the
/// device that was not locked out only.
#[tokio::test]
async fn a_restore_enrols_only_after_the_lock_out_is_revoked() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 66).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[66; 16]);
    let new = ViaExecutor::new(RefusingRevoke {
        inner: &new_rpc,
        refuse: Cell::new(false),
        puts: Cell::new(0),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let now_ms = SystemClock.now() * 1000;
    let this = || entry("New laptop", DeviceKind::DesktopApp);
    let failed = flow
        .finish(std::slice::from_ref(&d2), Some(now_ms - 3_600_000), this())
        .await;
    assert!(
        matches!(&failed, Err(ClientError::RotatedNotRevoked { pending, .. }) if pending.index == 1),
        "{failed:?}"
    );
    let events = a.events(&did).await.unwrap().len();
    assert_eq!(
        key_end(&a, &did, &d2).await,
        (Some(events as u64 - 1), None),
        "unlinked by the rotation, not revoked"
    );

    let enrol = flow.enrol(this()).await;
    assert!(matches!(&enrol, Err(ClientError::Protocol(m)) if m.contains("revoke_locked_out")));
    let again = flow.finish(std::slice::from_ref(&d2), None, this()).await;
    assert!(matches!(&again, Err(ClientError::Protocol(m)) if m.contains("revoke_locked_out")));
    assert_eq!(new.rpc().puts.get(), 0, "the lost device was sent nothing");
    assert_eq!(
        a.events(&did).await.unwrap().len(),
        events,
        "no link, no second rotation"
    );

    // The same refused `since` again: still pending, still nothing sent.
    let still = flow
        .revoke_locked_out(Some(now_ms - 3_600_000), this())
        .await;
    assert!(
        matches!(&still, Err(ClientError::RotatedNotRevoked { .. })),
        "{still:?}"
    );
    assert_eq!(new.rpc().puts.get(), 0);

    let restored = flow.revoke_locked_out(Some(now_ms), this()).await.unwrap();
    assert_eq!(
        (restored.index, restored.revoked.clone()),
        (1, vec![d2.clone()])
    );
    let enrolled = restored.enrolled.as_ref().unwrap();
    assert!(
        enrolled.pushes.iter().all(|(id, _)| id != &d2),
        "{:?}",
        enrolled.pushes
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "no second rotation");
    assert_eq!(chain.state().keys[&d2].revoked_since, Some(now_ms));
}

/// A fresh `revoke_and_rotate` always rotates. After a plain `rotate` that kept a holder (it
/// got master #1) and that holder is stolen, the call does not take the plain rotation for its
/// own: it rotates again, so the thief does not hold the current master, then revokes.
#[tokio::test]
async fn revoke_and_rotate_after_a_plain_rotation_rotates_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 67).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[67; 16]);
    let plain = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(plain.index, 1);
    assert!(
        plain.pushes.iter().any(|(id, _)| id == &d2),
        "the desk holds #1"
    );

    let rotated = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(rotated.index, 2, "a new master the desk does not hold");
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 3);
    assert_eq!(chain.state().keys[&d2].revoked, Some(rotated.head.seq));
    assert_eq!(chain.state().masters[2].added, rotated.head.seq - 1);
}

/// A log frozen by a rival event after a rotation (its head is a rotation, as after a plain
/// `rotate`) accepts only a rotation: `revoke_and_rotate` rotates, then revokes.
#[tokio::test]
async fn revoke_and_rotate_recovers_a_log_frozen_at_a_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 68).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[68; 16]);
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    // Master #0 signs a second event where the rotation stands: a fork.
    let events = a.events(&did).await.unwrap();
    let before = ad4m_identity_core::fold(&events[..events.len() - 1]).unwrap();
    let m0 = words::master_key(&words::seed(&words), 0).unwrap();
    let rival = build::revoke(&before, &m0, &["d1".to_string()], None).unwrap();
    let (code, body) = store
        .send(
            "POST",
            &format!("/v1/logs/{scid}/events"),
            Some(&json!({ "events": [rival] })),
            None,
        )
        .await;
    assert_eq!((code, body["error"].as_str()), (409, Some("forked")));

    let rotated = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(rotated.index, 2);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 3);
    assert_eq!(chain.state().keys[&d2].revoked, Some(rotated.head.seq));
    assert_eq!(chain.state().masters[2].added, rotated.head.seq - 1);
}

/// The resume names the rotation it finishes: with the log moved on to another master, or
/// other words, it publishes nothing. A `since` the store refuses (before the key's add) is
/// corrected on the resume, which publishes only the revoke: no second rotation.
#[tokio::test]
async fn finish_revoke_resumes_one_rotation_and_takes_a_corrected_since() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 69).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[69; 16]);
    let now_ms = SystemClock.now() * 1000;
    let early = now_ms - 3_600_000;

    let failed = revoke_and_rotate(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(early),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    assert_eq!(pending.index, 1);
    let events = a.events(&did).await.unwrap().len();
    let same = || words::parse(words.phrase()).unwrap();
    let resume = |since: Option<u64>, words: words::Words| {
        let (a, vault, did, pending) = (&a, &vault, &did, &pending);
        async move {
            finish_revoke(
                a,
                vault,
                did,
                &words,
                pending,
                since,
                &SystemClock,
                &OsRandom,
            )
            .await
        }
    };

    // The same refused `since`: the same pending again, nothing appended.
    let again = resume(Some(early), same()).await;
    assert!(
        matches!(&again, Err(ClientError::RotatedNotRevoked { pending: p, .. }) if p == &pending),
        "{again:?}"
    );
    assert_eq!(
        a.events(&did).await.unwrap().len(),
        events,
        "nothing appended"
    );
    let publishes = a.fake().publishes.get();
    // A `since` later than now and other words are refused before any publish.
    assert!(matches!(
        resume(Some(now_ms + 3_600_000), same()).await,
        Err(ClientError::Protocol(_))
    ));
    let other = words::from_entropy(&[70; 16]);
    assert!(matches!(
        resume(None, other).await,
        Err(ClientError::NotTheseWords(_))
    ));
    assert_eq!(a.fake().publishes.get(), publishes);

    let revoked = resume(Some(now_ms), same()).await.unwrap();
    revoked.record.as_ref().unwrap();
    // The refused `revoke` is kept in the vault, marked refused: it is not sent again, so only
    // the corrected one goes out.
    assert_eq!(
        a.fake().publishes.get(),
        publishes + 1,
        "only the corrected revoke"
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "no second rotation");
    assert_eq!(chain.state().keys[&d2].revoked, Some(revoked.head.seq));
    assert_eq!(chain.state().keys[&d2].revoked_since, Some(now_ms));
    // The key is revoked meanwhile: the resume publishes nothing more.
    resume(None, same()).await.unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 1);

    // The log moves on to another master: a resume of the earlier rotation is refused.
    let phone = custody(&store, 3);
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let stale = PendingRevoke {
        did: did.clone(),
        index: 1,
        key_ids: vec![d3],
    };
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    let publishes = a.fake().publishes.get();
    let moved = finish_revoke(
        &a,
        &vault,
        &did,
        &words,
        &stale,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&moved, Err(ClientError::Protocol(m)) if m.contains("moved on")),
        "{moved:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
}

/// `answer_with_words` rotates (unlinking the target) and the revoke fails after it: the store
/// has dropped the target's own request with the unlink, and `finish_answer` publishes only the
/// revoke and counts the delete (a 404) as done.
#[tokio::test]
async fn finish_answer_publishes_only_the_revoke_and_deletes_the_request() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 71).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[71; 16]);
    let flaky = ViaExecutor::new(RefusingRevoke {
        inner: a.rpc(),
        refuse: Cell::new(true),
        puts: Cell::new(0),
    });
    let id = ask_confirm_revoke(&phone, &did, std::slice::from_ref(&d2), true, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == id).unwrap();
    let failed = answer_with_words(
        &flaky,
        &vault,
        &did,
        request,
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    // The poster is the target: the rotation unlinked it, and the store drops the requests of
    // a key the log no longer holds valid (`purge_ended`), so the box is empty already; the
    // resume's delete answers 404 and counts as done.
    assert!(a.requests(0).await.unwrap().is_empty());
    assert_eq!(
        key_end(&a, &did, &d2).await,
        (Some(a.events(&did).await.unwrap().len() as u64 - 1), None),
        "unlinked by the rotation, not revoked yet"
    );

    flaky.rpc().refuse.set(false);
    let publishes = a.fake().publishes.get();
    let (revoked, deleted) = finish_answer(
        &flaky,
        &vault,
        &did,
        request,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    deleted.unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 1, "only the revoke");
    assert_eq!(key_end(&a, &did, &d2).await.1, Some(revoked.head.seq));
    assert!(a.requests(0).await.unwrap().is_empty());
}

/// The resume of a words answer ends keys, so a vault that cannot read or write its marks
/// stops neither the revoke nor the deletion of the request.
#[tokio::test]
async fn finish_answer_deletes_the_request_with_a_broken_vault() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let desk = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 72).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[72; 16]);
    let flaky = ViaExecutor::new(RefusingRevoke {
        inner: a.rpc(),
        refuse: Cell::new(true),
        puts: Cell::new(0),
    });
    // The poster is not a target: its request outlives the rotation.
    let id = ask_confirm_revoke(&desk, &did, std::slice::from_ref(&d2), true, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == id).unwrap();
    let failed = answer_with_words(
        &flaky,
        &vault,
        &did,
        request,
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };

    flaky.rpc().refuse.set(false);
    let broken = RefusingVault(vault, NO_WRITES_OR_READS);
    let (_, deleted) = finish_answer(
        &flaky,
        &broken,
        &did,
        request,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    deleted.unwrap();
    assert!(a.requests(0).await.unwrap().is_empty());
}

// ─── custody before publish in a rotation; the creator listed (review of #1667) ───

/// The creating computer is in the record's first version, `holdsMaster: true` with
/// `masterIndex` 0: another holder may remove its copy, and a rotation on another device sends
/// the creator the new master.
#[tokio::test]
async fn the_creating_computer_counts_as_a_holder() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 49).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // The creator holds master #0, so the desk's copy is not the only one.
    remove_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap();
    assert_eq!(desk_vault.master_index(&scid).unwrap(), None);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));

    // A rotation on the desk (the words alone) sends master #1 to the creator.
    let words = words::from_entropy(&[49; 16]);
    let rotated = rotate(
        &desk,
        &desk_vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    rotated.kept.as_ref().unwrap();
    assert_eq!(rotated.pushes.len(), 1);
    assert_eq!(rotated.pushes[0].0, "d1");
    assert!(rotated.pushes[0].1.is_ok(), "{:?}", rotated.pushes[0].1);
    let Refreshed::Taken(taken) = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap()
    else {
        panic!("expected master #1 taken by the creator");
    };
    assert_eq!(taken.index, 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    for id in ["d1", d2.as_str()] {
        let e = &opened.record.devices[id];
        assert_eq!(
            (e.holds_master, e.master_index),
            (HoldsMaster::Yes, Some(1))
        );
    }
}

/// From the review of #1667, inverted: a rotation whose vault refuses the new key. The vault
/// stages master *n*+1 before the publish, so the refusal leaves nothing public: both devices
/// keep master #0, which stays current, and a rotation on a working vault goes through.
#[tokio::test]
async fn a_rotation_whose_vault_refuses_the_stage_publishes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 42).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[42; 16]);
    let publishes = a.fake().publishes.get();

    let refusing = RefusingVault(vault, &["store_master", "stage_master"]);
    let failed = rotate(&a, &refusing, &did, &words, &[], &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            failed,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Cancelled
            ))
        ),
        "{failed:?}"
    );
    let vault = refusing.0;
    assert_eq!(a.fake().publishes.get(), publishes, "nothing published");
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 1, "master #0 is still current");
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));
    assert!(matches!(
        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    assert!(matches!(
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);

    // A working vault rotates to #1 and the desk is sent it.
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(rotated.pushes.len(), 1);
    assert!(rotated.pushes[0].1.is_ok(), "{:?}", rotated.pushes[0].1);
    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(taken.index, 1);
}

/// An executor that refuses `identity.publish` for good (a `400`: the store will not take it).
struct RefusingPublish<'a>(&'a Adapted);

#[async_trait(?Send)]
impl ExecutorRpc for RefusingPublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.0.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" {
            return Err(RpcError {
                code: 400,
                message: "invalid: refused".into(),
            });
        }
        self.0.call(method, params).await
    }
}

/// A rotation whose publish is refused: the key staged for it is discarded, the vault keeps
/// master #0, and the device it would revoke is not revoked.
#[tokio::test]
async fn a_rotation_whose_publish_fails_discards_the_staged_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 46).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[46; 16]);

    let refusing = ViaExecutor::new(RefusingPublish(a.rpc()));
    let failed = rotate(
        &refusing,
        &vault,
        &did,
        &words,
        std::slice::from_ref(&d2),
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 400),
        "{failed:?}"
    );
    assert_eq!(vault.staged_index(&scid).unwrap(), None, "discarded");
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 1);
    assert!(chain.state().key_valid_at(&d2, chain.head().seq));
    assert!(
        desk.status().await.unwrap().revoked.is_none(),
        "nothing revoked"
    );
}

/// An executor whose `identity.publish` reaches the store, after which the flow is cut off:
/// the call never answers (the app quit, the machine slept).
struct CutOffAfterPublish<'a> {
    inner: &'a Adapted,
    published: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for CutOffAfterPublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.publish" {
            self.published.set(true);
            std::future::pending::<()>().await;
        }
        answer
    }
}

/// A rotation cut off after its publish landed, before the vault promoted master #1: the key
/// stays staged, and the next `refresh_master` promotes it and lists this device holding it.
/// A staged key the log does not name is discarded.
#[tokio::test]
async fn a_rotation_cut_off_after_its_publish_is_promoted_by_refresh() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 47).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[47; 16]);

    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "the rotation landed");
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));

    let Refreshed::Promoted { index, record } =
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the staged master #1 promoted");
    };
    assert_eq!(index, 1);
    record.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(vault.staged_index(&scid).unwrap(), None);
    let unlocked = vault.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 1);
    drop(unlocked);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!(
        (d1.holds_master, d1.master_index),
        (HoldsMaster::Yes, Some(1))
    );

    // A key staged ahead of the log (#5 is in no log yet) may belong to a rotation whose
    // publish is still on its way: refresh leaves it staged.
    vault
        .stage_master(
            &scid,
            5,
            ad4m_identity_client::Secret::new([5; 32]),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    assert!(matches!(
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(5));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));

    // One behind the log (#0: a rotation the log is past) is discarded.
    vault.discard_staged(&scid, 5, None).unwrap();
    vault
        .stage_master(
            &scid,
            0,
            ad4m_identity_client::Secret::new([0; 32]),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    assert!(matches!(
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    assert_eq!(vault.staged_index(&scid).unwrap(), None);
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
}

/// A refresh that promotes the staged key, and whose proof the vault refuses, claims no master
/// either.
#[tokio::test]
async fn a_promote_whose_holder_fact_the_vault_refuses_claims_no_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 48).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[48; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let vault = RefusingVault(vault, &["reserve_before_keep"]);

    let Refreshed::Promoted { index, record } =
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the staged master #1 promoted");
    };
    assert_eq!(index, 1);
    record.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!((d1.holds_master, d1.master_index), (HoldsMaster::No, None));
}

/// What the record says about the master key and device `key_id`: the entry's `holdsMaster` and
/// `vault`, and the `holdsMaster` of the holder fact the device itself signed.
async fn custody_claim(
    x: &Custody,
    vault: &dyn Vault,
    did: &str,
    key_id: &str,
) -> (HoldsMaster, Option<record_core::VaultId>, Option<bool>) {
    let chain = chain_of(x, did).await;
    let opened = record::read(x, vault, did).await.unwrap().unwrap();
    let entry = &opened.record.devices[key_id];
    (
        entry.holds_master,
        entry.vault,
        record_core::own_fact(&chain, key_id, entry).map(|fact| fact.holds_master),
    )
}

/// `a` (d1) and `desk` (d2) both keep the master key, each in its own vault.
async fn two_vaults(seed: u8) -> (Custody, Custody, MemoryVault, MemoryVault, String) {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, seed).await;
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    (a, desk, vault, desk_vault, did)
}

/// The vault loses its key and keeps its id, as when the item alone is deleted.
fn lose_the_key(vault: &MemoryVault, scid: &str) {
    let epoch = vault.custody_epoch(scid).unwrap();
    vault.forget_master_at(scid, epoch).unwrap();
    assert!(!vault.keeps_master(scid).unwrap());
}

/// A device that the record lists holding and whose vault lost the key (the item alone, or the
/// whole vault with its id, as after a reinstall) says at its next refresh that it keeps none,
/// in its own signed word. Another holder's removal then finds no other copy and is refused. A
/// write that fails is the answer, and the next refresh makes it.
#[tokio::test]
async fn a_refresh_unlists_a_device_whose_vault_lost_the_key() {
    for wiped in [false, true] {
        let (a, desk, vault, desk_vault, did) = two_vaults(210).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let desk_vault = if wiped {
            MemoryVault::new()
        } else {
            lose_the_key(&desk_vault, &scid);
            desk_vault
        };

        desk.fake().refuse_record_put.set(true);
        let failed = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom).await;
        assert!(failed.is_err(), "wiped: {wiped}: {failed:?}");
        desk.fake().refuse_record_put.set(false);

        let refreshed = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();

        assert!(matches!(refreshed, Refreshed::Unknown), "{refreshed:?}");
        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await,
            (HoldsMaster::No, None, Some(false)),
            "wiped: {wiped}"
        );
        let puts = desk.fake().record_puts.get();
        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(desk.fake().record_puts.get(), puts, "written once");

        let removed = remove_master(&a, &vault, &did, &OsRandom).await;
        assert!(
            matches!(removed, Err(ClientError::OnlyCopy)),
            "wiped: {wiped}: {removed:?}"
        );
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    }
}

/// A vault that cannot tell leaves the record as it is: one that keeps a key whose index it
/// cannot vouch for, and one that cannot be read. Once it can say that it keeps none, the
/// device is unlisted.
#[tokio::test]
async fn a_refresh_unlists_nothing_while_the_vault_cannot_tell() {
    let (a, desk, vault, desk_vault, did) = two_vaults(211).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let listed = custody_claim(&a, &vault, &did, "d2").await;
    assert_eq!(listed.0, HoldsMaster::Yes);
    let puts = desk.fake().record_puts.get();

    let unsure = RefusingVault(desk_vault, &["unknown_index"]);
    let refreshed = refresh_master(&desk, &unsure, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Unknown), "{refreshed:?}");

    let mut desk_vault = unsure.0;
    lose_the_key(&desk_vault, &scid);
    let refusals: [&[&str]; 2] = [&["master_index"], &["keeps_master"]];
    for refused in refusals {
        let broken = RefusingVault(desk_vault, refused);
        let refreshed = refresh_master(&desk, &broken, &did, &SystemClock, &OsRandom).await;
        assert!(
            matches!(refreshed, Err(ClientError::Vault(VaultError::Cancelled))),
            "{refused:?}: {refreshed:?}"
        );
        desk_vault = broken.0;
    }
    assert_eq!(desk.fake().record_puts.get(), puts);
    assert_eq!(custody_claim(&a, &vault, &did, "d2").await, listed);

    refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await.0,
        HoldsMaster::No
    );
}

/// An executor whose first `identity.recordPut` waits: `reached` is told when the write was
/// built and checked, and the put goes once `released` says so.
struct HeldRecordPut<'a> {
    inner: &'a Adapted,
    reached: RefCell<Option<oneshot::Sender<()>>>,
    released: RefCell<Option<oneshot::Receiver<()>>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for HeldRecordPut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" {
            let reached = self.reached.borrow_mut().take();
            if let Some(reached) = reached {
                reached.send(()).expect("the other side waits");
                let released = self.released.borrow_mut().take().unwrap();
                released.await.expect("the other side finished");
            }
        }
        self.inner.call(method, params).await
    }
}

/// A refresh that found no key has checked that and is about to write `false` when the device
/// gets the same key again, and the record still lists it from before the loss. Whoever clears
/// the receipt writes a version first, so the pending `false` is refused as stale and checked
/// again: the take itself, or, when its own write failed and its message is gone, the next
/// refresh from the receipt.
#[tokio::test]
async fn a_pending_unlisting_never_lands_over_a_key_taken_again() {
    for repaired in [false, true] {
        let (a, desk, vault, desk_vault, did) = two_vaults(216).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let listed = custody_claim(&a, &vault, &did, "d2").await;
        assert_eq!((listed.0, listed.2), (HoldsMaster::Yes, Some(true)));
        lose_the_key(&desk_vault, &scid);

        let ((reached, on_put), (release, released)) = (oneshot::channel(), oneshot::channel());
        let held = ViaExecutor::new(HeldRecordPut {
            inner: desk.rpc(),
            reached: RefCell::new(Some(reached)),
            released: RefCell::new(Some(released)),
        });
        let sweep = refresh_master(&held, &desk_vault, &did, &SystemClock, &OsRandom);
        let reacquire = async {
            on_put.await.expect("the refresh writes `false`");
            send_master(&a, &vault, &did, "d2", &SystemClock, &OsRandom)
                .await
                .unwrap();
            if repaired {
                desk.fake().refuse_record_puts.set(1);
            }
            let taken = take_master(&desk, &desk_vault, &OsRandom)
                .await
                .unwrap()
                .expect("the pushed master key waits in the inbox");
            if repaired {
                assert!(taken.record.is_err(), "{taken:?}");
                let waiting = desk.take_master().await.unwrap().unwrap();
                desk.inbox_ack(&waiting.message_id).await.unwrap();
                refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
                    .await
                    .unwrap();
            } else {
                taken.record.unwrap();
                taken.ack.unwrap().unwrap();
            }
            assert_eq!(note_of(&desk_vault, &scid, "d2"), None);
            release.send(()).unwrap();
        };
        let (swept, ()) = raced(sweep, reacquire).await;

        assert!(matches!(swept, Ok(Refreshed::Unknown)), "{swept:?}");
        assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));
        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await,
            (
                HoldsMaster::Yes,
                Some(desk_vault.vault_id(&scid).unwrap()),
                Some(true)
            ),
            "repaired: {repaired}"
        );
        let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.record.devices["d2"].master_index, Some(0));
        assert!(
            desk_vault.unlocks().is_empty(),
            "{:?}",
            desk_vault.unlocks()
        );
    }
}

/// The same pending `false`, and the take stops right after its store, so only its intent is
/// left while the record still lists the device with this key from before the loss. The refresh
/// that drops that intent writes a newer version first, so the pending `false` is refused as
/// stale.
#[tokio::test]
async fn a_pending_unlisting_never_lands_over_a_key_stored_by_a_cut_off_take() {
    let (a, desk, vault, desk_vault, did) = two_vaults(219).await;
    let desk_vault = Arc::new(desk_vault);
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    lose_the_key(&desk_vault, &scid);

    let ((reached, on_put), (release, released)) = (oneshot::channel(), oneshot::channel());
    let held = ViaExecutor::new(HeldRecordPut {
        inner: desk.rpc(),
        reached: RefCell::new(Some(reached)),
        released: RefCell::new(Some(released)),
    });
    let sweep = refresh_master(&held, &*desk_vault, &did, &SystemClock, &OsRandom);
    let reacquire = async {
        on_put.await.expect("the refresh writes `false`");
        send_master(&a, &vault, &did, "d2", &SystemClock, &OsRandom)
            .await
            .unwrap();
        let faulty = FaultVault::new(desk_vault.clone());
        faulty
            .crash_after_store
            .store(true, std::sync::atomic::Ordering::SeqCst);
        assert!(take_master(&desk, &faulty, &OsRandom).await.is_err());
        let waiting = desk.take_master().await.unwrap().unwrap();
        desk.inbox_ack(&waiting.message_id).await.unwrap();
        assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0), "stored");
        let note = note_of(&*desk_vault, &scid, "d2");
        assert!(
            matches!(
                note,
                Some(CustodyNote::MarkOwed {
                    index: 0,
                    acquired: false,
                    ..
                })
            ),
            "only the open intent is left: {note:?}"
        );
        refresh_master(&desk, &*desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(note_of(&*desk_vault, &scid, "d2"), None);
        release.send(()).unwrap();
    };
    let (swept, ()) = raced(sweep, reacquire).await;

    assert!(matches!(swept, Ok(Refreshed::Unknown)), "{swept:?}");
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await,
        (
            HoldsMaster::Yes,
            Some(desk_vault.vault_id(&scid).unwrap()),
            Some(true)
        )
    );
}

/// A refresh that found no key is about to write `false` when a rotation on this computer
/// stages and publishes the next master, and another run promotes it and fails before its
/// receipt. In the end the record claims the master for the device that keeps it, whether that
/// write goes out before the next refresh, after it, between that refresh's read and its write,
/// or after that refresh's write failed. The store refuses the write on a record with a recovery
/// pair, which the old master attested. On a record without one it takes the write unless a
/// newer version is there.
#[tokio::test]
async fn an_unlisting_pending_over_a_cut_off_promote_does_not_last() {
    #[derive(Clone, Copy, Debug, PartialEq)]
    enum Order {
        Unlisted,
        Refreshed,
        UnlistedUnderRefresh,
        UnlistedAfterFailedRefresh,
    }
    for (paired, order) in [
        (true, Order::Unlisted),
        (false, Order::Unlisted),
        (true, Order::Refreshed),
        (false, Order::Refreshed),
        (false, Order::UnlistedUnderRefresh),
        (false, Order::UnlistedAfterFailedRefresh),
    ] {
        let case = format!("paired: {paired}, order: {order:?}");
        let store = TestStore::new();
        let a = custody(&store, 1);
        let shared = Arc::new(MemoryVault::new());
        if !paired {
            a.fake().refuse_record_puts.set(1);
        }
        let did = create(&a, &shared, 217).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        if !paired {
            // The create's first write failed. The device lists itself with no recovery pair.
            hold_mark(&a, &*shared, &did, &record::Reader::Executor, &OsRandom)
                .await
                .unwrap();
            let note = shared.custody_note(&scid, "d1").unwrap();
            assert!(shared
                .swap_custody_note(&scid, "d1", note.as_ref(), None)
                .unwrap());
        }
        let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
        assert_eq!(opened.recovery.is_some(), paired, "{case}");
        lose_the_key(&shared, &scid);

        let ((reached, on_put), (release, released)) = (oneshot::channel(), oneshot::channel());
        let held = ViaExecutor::new(HeldRecordPut {
            inner: a.rpc(),
            reached: RefCell::new(Some(reached)),
            released: RefCell::new(Some(released)),
        });
        let vault = SharedVault(shared.clone());
        let (done, on_swept) = oneshot::channel();
        let sweep = async {
            let swept = refresh_master(&held, &vault, &did, &SystemClock, &OsRandom).await;
            done.send(()).expect("the other side waits");
            swept
        };
        let promote = async {
            on_put.await.expect("the refresh writes `false`");
            let words = words::from_entropy(&[217; 16]);
            let cut = ViaExecutor::new(CutOffAfterPublish {
                inner: a.rpc(),
                published: Cell::new(false),
            });
            tokio::select! {
                rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
                    panic!("the rotation was not cut off: {rotated:?}")
                }
                _ = async {
                    while !cut.rpc().published.get() {
                        tokio::task::yield_now().await;
                    }
                } => {}
            }
            let faulty = FaultVault::new(shared.clone());
            faulty
                .crash_after_promote
                .store(true, std::sync::atomic::Ordering::SeqCst);
            assert!(refresh_master(&a, &faulty, &did, &SystemClock, &OsRandom)
                .await
                .is_err());
            assert_eq!(shared.master_index(&scid).unwrap(), Some(1), "promoted");
            match order {
                Order::Unlisted => {
                    release.send(()).unwrap();
                    on_swept.await.unwrap();
                }
                Order::Refreshed => {
                    let before = record::read(&a, &*shared, &did).await.unwrap().unwrap();
                    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
                        .await
                        .unwrap();
                    let Refreshed::Repaired {
                        index: 1,
                        record: Ok(version),
                    } = refreshed
                    else {
                        panic!("{case}: {refreshed:?}")
                    };
                    assert!(version > before.version, "{case}");
                    let marked = record::read(&a, &*shared, &did).await.unwrap().unwrap();
                    let entry = &marked.record.devices["d1"];
                    assert_eq!(
                        (marked.version, entry.holds_master, entry.master_index),
                        (version, HoldsMaster::Yes, Some(1)),
                        "{case}"
                    );
                    release.send(()).unwrap();
                    on_swept.await.unwrap();
                    let after = record::read(&a, &*shared, &did).await.unwrap().unwrap();
                    assert_eq!(after.version, version, "{case}");
                }
                Order::UnlistedUnderRefresh => {
                    let ((reached, on_mark), (go, going)) =
                        (oneshot::channel(), oneshot::channel());
                    let marking = ViaExecutor::new(HeldRecordPut {
                        inner: a.rpc(),
                        reached: RefCell::new(Some(reached)),
                        released: RefCell::new(Some(going)),
                    });
                    let repair = refresh_master(&marking, &vault, &did, &SystemClock, &OsRandom);
                    let unlist = async {
                        on_mark.await.expect("the refresh writes the mark");
                        release.send(()).unwrap();
                        on_swept.await.unwrap();
                        assert_eq!(
                            custody_claim(&a, &*shared, &did, "d1").await.0,
                            HoldsMaster::No,
                            "{case}: the `false` landed under the repair"
                        );
                        go.send(()).unwrap();
                    };
                    let (repaired, ()) = raced(repair, unlist).await;
                    assert!(
                        matches!(
                            repaired,
                            Ok(Refreshed::Repaired {
                                index: 1,
                                record: Ok(_)
                            })
                        ),
                        "{case}: {repaired:?}"
                    );
                    assert_eq!(
                        custody_claim(&a, &*shared, &did, "d1").await.0,
                        HoldsMaster::Yes,
                        "{case}"
                    );
                }
                Order::UnlistedAfterFailedRefresh => {
                    a.fake().refuse_record_puts.set(1);
                    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
                        .await
                        .unwrap();
                    assert!(
                        matches!(refreshed, Refreshed::Repaired { record: Err(_), .. }),
                        "{case}: {refreshed:?}"
                    );
                    release.send(()).unwrap();
                    on_swept.await.unwrap();
                    assert_eq!(
                        custody_claim(&a, &*shared, &did, "d1").await.0,
                        HoldsMaster::No,
                        "{case}"
                    );
                }
            }
        };
        let (swept, ()) = raced(sweep, promote).await;
        assert_eq!(swept.is_err(), paired, "{case}: {swept:?}");

        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(
            custody_claim(&a, &*shared, &did, "d1").await,
            (
                HoldsMaster::Yes,
                Some(shared.vault_id(&scid).unwrap()),
                Some(true)
            ),
            "{case}"
        );
        let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
        assert_eq!(opened.record.devices["d1"].master_index, Some(1), "{case}");
        assert_eq!(note_of(&*shared, &scid, "d1"), None, "{case}");
        let puts = a.fake().record_puts.get();
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(a.fake().record_puts.get(), puts, "{case}: written once");
    }
}

/// A rotation to #1 is cut off after its publish, and the next refresh promotes the staged key
/// and stops before its receipt: device `d1` keeps #1 with an open intent, and its entry still
/// says #0.
async fn cut_off_promote(
    a: &ViaExecutor<WithEncKey<TestExecutor>>,
    shared: &Arc<MemoryVault>,
    did: &str,
    entropy: u8,
) {
    let words = words::from_entropy(&[entropy; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    let vault = SharedVault(shared.clone());
    tokio::select! {
        rotated = rotate(&cut, &vault, did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let faulty = FaultVault::new(shared.clone());
    faulty
        .crash_after_promote
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(refresh_master(a, &faulty, did, &SystemClock, &OsRandom)
        .await
        .is_err());
}

/// A refresh carries a listed holder past an open intent, and another app on the vault keeps
/// its own holder fact in place of this device's before the write reads it. The version says
/// `true` with no proof for #1, so the intent stays, and the next refresh proves it.
#[tokio::test]
async fn a_carry_whose_fact_another_app_replaces_keeps_the_intent() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = Arc::new(MemoryVault::new());
    let did = create(&a, vault.as_ref(), 225).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        vault.as_ref(),
        &did,
        &b,
        vault.as_ref(),
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    cut_off_promote(&a, &vault, &did, 225).await;
    complete_pending_mark(&b, vault.as_ref(), &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let theirs = vault.holder_fact(&scid).unwrap().unwrap();
    assert_ne!(theirs.key_id, "d1");

    let racing = FaultVault::new(vault.clone());
    *racing.fact_after_keep.lock().unwrap() = Some(theirs);
    let refreshed = refresh_master(&a, &racing, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        record: Ok(version),
        ..
    } = refreshed
    else {
        panic!("the carry wrote: {refreshed:?}");
    };
    let opened = record::read(&a, vault.as_ref(), &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(opened.version, version);
    assert_eq!(opened.record.devices["d1"].master_index, Some(1));
    assert_ne!(proven_index(&a, vault.as_ref(), &did, "d1").await, Some(1));
    let note = note_of(vault.as_ref(), &scid, "d1");
    assert!(
        matches!(
            note,
            Some(CustodyNote::MarkOwed {
                index: 1,
                acquired: false,
                ..
            })
        ),
        "the intent stays: {note:?}"
    );

    refresh_master(&a, vault.as_ref(), &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(proven_index(&a, vault.as_ref(), &did, "d1").await, Some(1));
    assert_eq!(note_of(vault.as_ref(), &scid, "d1"), None);
}

/// A carry whose proof the vault refuses, because custody moved while the master was in hand,
/// does not list the kept key as `false`: it decides again and proves at the new epoch.
#[tokio::test]
async fn a_carry_whose_proof_is_refused_does_not_unlist_the_holder() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 226).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    cut_off_promote(&a, &shared, &did, 226).await;

    let moving = FaultVault::new(shared.clone());
    moving
        .move_before_keep
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let puts = a.fake().record_puts.get();
    refresh_master(&a, &moving, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        !moving
            .move_before_keep
            .load(std::sync::atomic::Ordering::SeqCst),
        "the refused proof was met"
    );
    assert_eq!(
        a.fake().record_puts.get(),
        puts + 1,
        "one write, never an unlisting one in between"
    );
    assert_eq!(
        custody_claim(&a, &*shared, &did, "d1").await,
        (
            HoldsMaster::Yes,
            Some(shared.vault_id(&scid).unwrap()),
            Some(true)
        )
    );
    assert_eq!(proven_index(&a, &*shared, &did, "d1").await, Some(1));
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
}

/// A receipt that another app's removal owes this device lands under the carry's open intent
/// after the carry's write, before its clear. The clear takes the intent and what the mark
/// checked, not the receipt that came after the write.
#[tokio::test]
async fn a_carry_clear_leaves_a_receipt_written_after_its_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 235).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    cut_off_promote(&a, &shared, &did, 235).await;
    let intent = note_of(&*shared, &scid, "d1").expect("the open intent");
    let CustodyNote::MarkOwed { index, epoch, .. } = intent else {
        panic!("an intent: {intent:?}");
    };
    let late = CustodyNote::MarkOwed {
        index,
        epoch,
        token: CustodyNote::owed(index, epoch, &OsRandom).token(),
        acquired: true,
        recovery: None,
        restores: None,
    };
    let faulty = FaultVault::new(shared.clone());
    let (below, key, at) = (late.clone(), "d1".to_string(), scid.clone());
    let floor = shared.record_seen(&scid).unwrap().version;
    let run: VaultHook = Box::new(move |vault| {
        let now = vault.custody_note(&at, &key).unwrap();
        let mut layers = now.as_ref().unwrap().layers();
        layers.push(below);
        let stacked = CustodyNote::stacked(layers);
        assert!(vault
            .swap_custody_note(&at, &key, now.as_ref(), stacked.as_ref())
            .unwrap());
    });
    *faulty.after_record_mark.lock().unwrap() = Some((floor, run));
    refresh_master(&a, &faulty, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        note_of(&*shared, &scid, "d1"),
        Some(late),
        "only the intent the mark checked is cleared"
    );
}

/// A holder that writes the record but cannot sign holder facts carries a listed `true` past
/// an open intent with no proof for the kept index. The write meets nothing: the intent stays.
#[tokio::test]
async fn a_carry_with_no_signed_fact_keeps_the_intent() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 236).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    cut_off_promote(&a, &shared, &did, 236).await;
    a.fake().not_custody.set(true);
    refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_ne!(proven_index(&a, &*shared, &did, "d1").await, Some(1));
    let note = note_of(&*shared, &scid, "d1");
    assert!(
        matches!(
            note,
            Some(CustodyNote::MarkOwed {
                index: 1,
                acquired: false,
                ..
            })
        ),
        "the intent stays: {note:?}"
    );
}

/// A rotation's own promote lands and answers an error, and its record write fails, while a
/// `false` of a refresh that found no key is still on its way. The error proves nothing about
/// the promote, so the intent stays, and the next refresh lists the key the vault keeps.
#[tokio::test]
async fn an_unlisting_pending_over_a_failed_rotation_promote_does_not_last() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    // No recovery pair: the store takes the held `false` after the rotation.
    a.fake().refuse_record_puts.set(1);
    let did = create(&a, &shared, 227).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    hold_mark(&a, &*shared, &did, &record::Reader::Executor, &OsRandom)
        .await
        .unwrap();
    let note = shared.custody_note(&scid, "d1").unwrap();
    assert!(shared
        .swap_custody_note(&scid, "d1", note.as_ref(), None)
        .unwrap());
    lose_the_key(&shared, &scid);

    let ((reached, on_put), (release, released)) = (oneshot::channel(), oneshot::channel());
    let held = ViaExecutor::new(HeldRecordPut {
        inner: a.rpc(),
        reached: RefCell::new(Some(reached)),
        released: RefCell::new(Some(released)),
    });
    let vault = SharedVault(shared.clone());
    let sweep = refresh_master(&held, &vault, &did, &SystemClock, &OsRandom);
    let rotation = async {
        on_put.await.expect("the refresh writes `false`");
        let faulty = FaultVault::new(shared.clone());
        faulty
            .crash_after_promote
            .store(true, std::sync::atomic::Ordering::SeqCst);
        a.fake().refuse_record_puts.set(1);
        let words = words::from_entropy(&[227; 16]);
        let rotated = rotate(&a, &faulty, &did, &words, &[], &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert!(rotated.kept.is_err(), "{:?}", rotated.kept);
        assert!(rotated.record.is_err(), "{:?}", rotated.record);
        assert_eq!(shared.master_index(&scid).unwrap(), Some(1), "promoted");
        release.send(()).unwrap();
    };
    let (swept, ()) = raced(sweep, rotation).await;
    swept.unwrap();
    assert_eq!(
        custody_claim(&a, &*shared, &did, "d1").await.0,
        HoldsMaster::No,
        "the held `false` landed"
    );

    refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        custody_claim(&a, &*shared, &did, "d1").await,
        (
            HoldsMaster::Yes,
            Some(shared.vault_id(&scid).unwrap()),
            Some(true)
        )
    );
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
}

/// An open intent of a `create` carries the recovery key. A carry over it, on a record with no
/// recovery pair, still ends it: only a receipt installs the key, so an intent kept for it would
/// make every refresh write again.
#[tokio::test]
async fn a_carried_intent_with_a_recovery_key_goes_with_its_proven_write() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    a.fake().refuse_record_puts.set(1);
    let did = create(&a, &vault, 228).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    hold_mark(&a, &vault, &did, &record::Reader::Executor, &OsRandom)
        .await
        .unwrap();
    let receipt = vault.custody_note(&scid, "d1").unwrap().unwrap();
    let mut intent = receipt.clone();
    let CustodyNote::MarkOwed {
        acquired, recovery, ..
    } = &mut intent
    else {
        panic!("the create's receipt: {receipt:?}");
    };
    assert!(recovery.is_some());
    *acquired = false;
    assert!(vault
        .swap_custody_note(&scid, "d1", Some(&receipt), Some(&intent))
        .unwrap());

    let before = record::read(&a, &vault, &did)
        .await
        .unwrap()
        .unwrap()
        .version;
    refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(opened.version > before, "the carry wrote a newer version");
    assert_eq!(
        proven_index(&a, &vault, &did, "d1").await,
        Some(0),
        "with the creator's verified holder proof"
    );
    assert_eq!((opened.recovery, opened.recovery_key), (None, None));
    assert_eq!(note_of(&vault, &scid, "d1"), None);
    let puts = a.fake().record_puts.get();
    refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(a.fake().record_puts.get(), puts, "written once");
}

/// The vault keeps a key that this device's record entry denies. Only the device's own intent
/// for that key makes a refresh mark it: not the vault alone, not an intent over the device's
/// release, and not while a removal of the vault is pending.
#[tokio::test]
async fn a_cut_off_intent_marks_only_without_a_release_or_a_pending_removal() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 218).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    lose_the_key(&shared, &scid);
    refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let words = words::from_entropy(&[218; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    let vault = SharedVault(shared.clone());
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let faulty = FaultVault::new(shared.clone());
    faulty
        .crash_after_promote
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(refresh_master(&a, &faulty, &did, &SystemClock, &OsRandom)
        .await
        .is_err());
    let intent = note_of(&*shared, &scid, "d1").expect("the open intent");
    let denied = custody_claim(&a, &*shared, &did, "d1").await;
    assert_eq!(denied, (HoldsMaster::No, None, Some(false)));
    let epoch = shared.custody_epoch(&scid).unwrap();
    let put_note = |slot: &str, note: Option<CustodyNote>| {
        let now = note_of(&*shared, &scid, slot);
        assert!(shared
            .swap_custody_note(&scid, slot, now.as_ref(), note.as_ref())
            .unwrap());
    };
    let puts = a.fake().record_puts.get();
    let unlocks = shared.unlocks().len();
    let released = CustodyNote::released(epoch, &OsRandom);
    let cases = [
        ("no note", None, None),
        (
            "over a release",
            CustodyNote::stacked(vec![intent.clone(), released.clone()]),
            None,
        ),
        (
            "a removal pending",
            Some(intent.clone()),
            Some(released.clone()),
        ),
    ];
    for (case, own, of_vault) in cases {
        put_note("d1", own);
        put_note(ad4m_identity_client::VAULT_NOTE, of_vault);
        let refreshed = refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert!(
            matches!(refreshed, Refreshed::Current),
            "{case}: {refreshed:?}"
        );
        assert_eq!(a.fake().record_puts.get(), puts, "{case}");
        assert_eq!(shared.unlocks().len(), unlocks, "{case}");
    }
    assert_eq!(
        note_of(&*shared, &scid, "d1"),
        Some(intent),
        "the intent waits for the removal"
    );

    put_note(ad4m_identity_client::VAULT_NOTE, None);
    let refreshed = refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(
            refreshed,
            Refreshed::Repaired {
                index: 1,
                record: Ok(_)
            }
        ),
        "{refreshed:?}"
    );
    assert_eq!(
        custody_claim(&a, &*shared, &did, "d1").await,
        (
            HoldsMaster::Yes,
            Some(shared.vault_id(&scid).unwrap()),
            Some(true)
        )
    );
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
}

/// Nothing is unlisted while a removal of the vault is pending.
#[tokio::test]
async fn a_refresh_unlists_nothing_during_a_removal() {
    let (a, desk, vault, desk_vault, did) = two_vaults(212).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    lose_the_key(&desk_vault, &scid);
    let listed = custody_claim(&a, &vault, &did, "d2").await;
    assert_eq!(listed.0, HoldsMaster::Yes);
    let puts = desk.fake().record_puts.get();
    let epoch = desk_vault.custody_epoch(&scid).unwrap();

    let release = CustodyNote::released(epoch, &OsRandom);
    let slot = ad4m_identity_client::VAULT_NOTE;
    assert!(desk_vault
        .swap_custody_note(&scid, slot, None, Some(&release))
        .unwrap());
    let refreshed = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Unknown), "{refreshed:?}");
    assert_eq!(desk.fake().record_puts.get(), puts);
    assert_eq!(custody_claim(&a, &vault, &did, "d2").await, listed);

    assert!(desk_vault
        .swap_custody_note(&scid, slot, Some(&release), None)
        .unwrap());
    refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await.0,
        HoldsMaster::No
    );
}

/// An acquisition left open on the device's custody note (a receipt whose mark never landed, or
/// an intent whose take stopped before its store) does not keep a lost key listed: the vault
/// keeps none, so the refresh and the loss-only operation unlist the device. The layer stays for
/// the acquisition that wrote it, and a key taken again is marked.
#[tokio::test]
async fn an_open_acquisition_does_not_keep_a_lost_key_listed() {
    for (acquired, loss_only) in [(true, false), (false, false), (true, true), (false, true)] {
        let case = format!("acquired: {acquired}, loss only: {loss_only}");
        let (a, desk, vault, desk_vault, did) = two_vaults(212).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        lose_the_key(&desk_vault, &scid);
        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await.0,
            HoldsMaster::Yes
        );
        let epoch = desk_vault.custody_epoch(&scid).unwrap();
        let mut layer = CustodyNote::owed(0, epoch, &OsRandom);
        if let CustodyNote::MarkOwed { acquired: kept, .. } = &mut layer {
            *kept = acquired;
        }
        let before = note_of(&desk_vault, &scid, "d2");
        assert!(desk_vault
            .swap_custody_note(&scid, "d2", before.as_ref(), Some(&layer))
            .unwrap());

        if loss_only {
            let wrote = unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
                .await
                .unwrap();
            assert!(wrote, "{case}");
        } else {
            refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
                .await
                .unwrap();
        }

        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await,
            (HoldsMaster::No, None, Some(false)),
            "{case}"
        );
        assert_eq!(note_of(&desk_vault, &scid, "d2"), Some(layer), "{case}");

        send_master(&a, &vault, &did, "d2", &SystemClock, &OsRandom)
            .await
            .unwrap();
        let taken = take_master(&desk, &desk_vault, &OsRandom)
            .await
            .unwrap()
            .expect("the pushed master key waits in the inbox");
        taken.record.unwrap();
        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await.0,
            HoldsMaster::Yes,
            "{case}"
        );
        assert_eq!(note_of(&desk_vault, &scid, "d2"), None, "{case}");
    }
}

/// The refresh of a lost vault writes this device's entry and the entries on this vault, never
/// another vault's. A second app on the vault (d3) goes with it while the vault keeps its id.
/// A wiped vault has a new id, so d3's entry names another vault: d3's own refresh unlists it.
#[tokio::test]
async fn a_refresh_of_a_lost_vault_touches_no_other_vaults_entry() {
    for wiped in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let sibling = custody(&store, 3);
        let vault = MemoryVault::new();
        let desk_vault = MemoryVault::new();
        let did = create(&a, &vault, 213).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        for app in [&desk, &sibling] {
            holding_app(
                &a,
                &vault,
                &did,
                app,
                &desk_vault,
                entry("Desk", DeviceKind::DesktopApp),
            )
            .await;
        }
        let before = record::read(&a, &vault, &did).await.unwrap().unwrap();
        let desk_vault = if wiped {
            MemoryVault::new()
        } else {
            lose_the_key(&desk_vault, &scid);
            desk_vault
        };

        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();

        let after = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(after.record.devices["d1"], before.record.devices["d1"]);
        assert_eq!(after.record.devices["d2"].holds_master, HoldsMaster::No);
        if wiped {
            assert_eq!(after.record.devices["d3"], before.record.devices["d3"]);
            refresh_master(&sibling, &desk_vault, &did, &SystemClock, &OsRandom)
                .await
                .unwrap();
        }
        assert_eq!(
            custody_claim(&a, &vault, &did, "d3").await.0,
            HoldsMaster::No,
            "wiped: {wiped}"
        );
        let after = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(after.record.devices["d1"], before.record.devices["d1"]);
    }
}

/// The `holdsMaster` and `n` of the holder fact that device `key_id` itself signed.
async fn signed_word(x: &Custody, vault: &dyn Vault, did: &str, key_id: &str) -> (bool, u64) {
    let chain = chain_of(x, did).await;
    let opened = record::read(x, vault, did).await.unwrap().unwrap();
    let fact = record_core::own_fact(&chain, key_id, &opened.record.devices[key_id]).unwrap();
    (fact.holds_master, fact.n)
}

/// A caller that the executor signs no fact for still unlists the device whose vault lost the
/// key, and its older word that it keeps one stays. The next refresh of the custody service
/// ends that word with a newer one, so a writer that lists the old copy again makes no copy.
#[tokio::test]
async fn a_custody_refresh_ends_the_fact_that_a_refused_one_left() {
    for wiped in [false, true] {
        let (a, desk, vault, desk_vault, did) = two_vaults(214).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let (_, listed_in, _) = custody_claim(&a, &vault, &did, "d2").await;
        let (holds, proven_n) = signed_word(&a, &vault, &did, "d2").await;
        assert!(holds);
        let desk_vault = if wiped {
            MemoryVault::new()
        } else {
            lose_the_key(&desk_vault, &scid);
            desk_vault
        };

        desk.fake().not_custody.set(true);
        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await,
            (HoldsMaster::No, None, Some(true)),
            "wiped: {wiped}"
        );
        assert_eq!(signed_word(&a, &vault, &did, "d2").await, (true, proven_n));

        desk.fake().not_custody.set(false);
        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let (holds, n) = signed_word(&a, &vault, &did, "d2").await;
        assert!(!holds, "wiped: {wiped}");
        assert!(n > proven_n, "wiped: {wiped}: {n} <= {proven_n}");
        let puts = desk.fake().record_puts.get();
        refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(desk.fake().record_puts.get(), puts, "written once");

        record::write(
            &a,
            &vault,
            &did,
            &[Change::Holds {
                key_id: "d2".into(),
                index: 0,
                vault: listed_in.unwrap(),
            }],
            &OsRandom,
        )
        .await
        .unwrap();
        let removed = remove_master(&a, &vault, &did, &OsRandom).await;
        assert!(
            matches!(removed, Err(ClientError::OnlyCopy)),
            "wiped: {wiped}: {removed:?}"
        );
    }
}

/// A caller that the executor signs no fact for writes the `false` once: its later refreshes
/// find the older fact and write nothing. An entry that is offered the key again is left as it
/// is, by the custody service too.
#[tokio::test]
async fn a_refused_refresh_writes_a_lost_key_once() {
    let (a, desk, vault, desk_vault, did) = two_vaults(215).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    lose_the_key(&desk_vault, &scid);
    desk.fake().not_custody.set(true);
    refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let left = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let puts = desk.fake().record_puts.get();

    for _ in 0..2 {
        let refreshed = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert!(matches!(refreshed, Refreshed::Unknown), "{refreshed:?}");
    }
    assert_eq!(desk.fake().record_puts.get(), puts);
    let after = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(after.version, left.version);
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await,
        (HoldsMaster::No, None, Some(true))
    );

    let offered = Change::Offered {
        key_id: "d2".into(),
        index: 0,
    };
    record::write(&a, &vault, &did, &[offered], &OsRandom)
        .await
        .unwrap();
    desk.fake().not_custody.set(false);
    refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(desk.fake().record_puts.get(), puts);
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await.0,
        HoldsMaster::Offered
    );
}

/// The loss-only operation says what a refresh says of a lost key: this device is listed `false`
/// in its own signed word, once. A write that fails is the answer.
#[tokio::test]
async fn unlist_lost_master_unlists_a_device_whose_vault_lost_the_key() {
    for wiped in [false, true] {
        let (a, desk, vault, desk_vault, did) = two_vaults(217).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let desk_vault = if wiped {
            MemoryVault::new()
        } else {
            lose_the_key(&desk_vault, &scid);
            desk_vault
        };

        desk.fake().refuse_record_put.set(true);
        let failed = unlist_lost_master(&desk, &desk_vault, &did, &OsRandom).await;
        assert!(failed.is_err(), "wiped: {wiped}: {failed:?}");
        desk.fake().refuse_record_put.set(false);

        let wrote = unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
            .await
            .unwrap();

        assert!(wrote, "wiped: {wiped}");
        assert_eq!(
            custody_claim(&a, &vault, &did, "d2").await,
            (HoldsMaster::No, None, Some(false)),
            "wiped: {wiped}"
        );
        let puts = desk.fake().record_puts.get();
        let again = unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
            .await
            .unwrap();
        assert!(!again, "wiped: {wiped}");
        assert_eq!(desk.fake().record_puts.get(), puts, "written once");
        assert!(desk_vault.unlocks().is_empty());
    }
}

/// A master-key message that waits is not the loss-only operation's to take: the vault stays
/// empty and the message stays, and the refresh that follows takes it.
#[tokio::test]
async fn unlist_lost_master_leaves_a_waiting_master_key() {
    let (a, desk, vault, desk_vault, did) = two_vaults(218).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    lose_the_key(&desk_vault, &scid);
    let sent = send_master(&a, &vault, &did, "d2", &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        desk.waiting_masters().await.unwrap(),
        std::slice::from_ref(&sent.message_id)
    );
    let epoch = desk_vault.custody_epoch(&scid).unwrap();

    let wrote = unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap();

    assert!(wrote);
    assert!(!desk_vault.keeps_master(&scid).unwrap());
    assert_eq!(desk_vault.custody_epoch(&scid).unwrap(), epoch, "no store");
    assert_eq!(note_of(&desk_vault, &scid, "d2"), None);
    assert_eq!(
        desk.waiting_masters().await.unwrap(),
        std::slice::from_ref(&sent.message_id)
    );
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await,
        (HoldsMaster::No, None, Some(false))
    );

    let refreshed = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();

    assert!(matches!(refreshed, Refreshed::Taken(_)), "{refreshed:?}");
    assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));
    assert!(desk.waiting_masters().await.unwrap().is_empty());
    assert_eq!(
        custody_claim(&a, &vault, &did, "d2").await.0,
        HoldsMaster::Yes
    );
}

/// Nothing is written while the vault keeps a key (its index known or not) or a staged one,
/// while a removal is open, or once no master is current. The staged key stays: its promote
/// or discard is the refresh's.
#[tokio::test]
async fn unlist_lost_master_writes_nothing_unless_a_current_key_is_lost() {
    let (a, desk, vault, desk_vault, did) = two_vaults(219).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let listed = custody_claim(&a, &vault, &did, "d2").await;
    assert_eq!(listed.0, HoldsMaster::Yes);
    let puts = desk.fake().record_puts.get();

    assert!(!unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap());
    let unsure = RefusingVault(desk_vault, &["unknown_index"]);
    assert!(!unlist_lost_master(&desk, &unsure, &did, &OsRandom)
        .await
        .unwrap());
    let desk_vault = unsure.0;
    lose_the_key(&desk_vault, &scid);

    // At the log's current master #0 and ahead of it: each can still become the key.
    for staged in [0, 1] {
        desk_vault
            .stage_master(
                &scid,
                staged,
                ad4m_identity_client::Secret::new([8; 32]),
                &StageToken::new(&OsRandom),
            )
            .unwrap();
        assert!(!unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
            .await
            .unwrap());
        assert_eq!(desk_vault.staged_index(&scid).unwrap(), Some(staged));
        desk_vault.discard_staged(&scid, staged, None).unwrap();
    }

    let epoch = desk_vault.custody_epoch(&scid).unwrap();
    let removal = CustodyNote::released(epoch, &OsRandom);
    let slot = ad4m_identity_client::VAULT_NOTE;
    assert!(desk_vault
        .swap_custody_note(&scid, slot, None, Some(&removal))
        .unwrap());
    assert!(!unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap());
    assert!(desk_vault
        .swap_custody_note(&scid, slot, Some(&removal), None)
        .unwrap());
    assert_eq!(desk.fake().record_puts.get(), puts);
    assert_eq!(custody_claim(&a, &vault, &did, "d2").await, listed);

    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let seed = words::seed(&words::from_entropy(&[219; 16]));
    let (_, salt) = words::next_commitment(&seed, 1).unwrap();
    let master = words::master_key(&seed, 1).unwrap();
    let ending = build::rotate(&chain, &master, &salt, None, &[]).unwrap();
    a.publish(&[ending]).await.unwrap();
    assert!(!unlist_lost_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap());
    assert_eq!(desk.fake().record_puts.get(), puts);
}

/// The master index that the entry of `key_id` proves it holds, by its own holder fact.
async fn proven_index(x: &Custody, vault: &dyn Vault, did: &str, key_id: &str) -> Option<u32> {
    let chain = chain_of(x, did).await;
    let opened = record::read(x, vault, did).await.unwrap().unwrap();
    record_core::held_master(&chain, key_id, &opened.record.devices[key_id])
}

/// Two apps on one vault, which keeps one proven holder fact. A's promote kept #1 and its mark
/// failed before it proved one: A owes the mark. B then proves its own fact. B's fact proves
/// nothing for A, so A's refresh must prove A's own: else the entry says `true` with the fact
/// that names #0, and the receipt is cleared.
#[tokio::test]
async fn a_repair_proves_its_own_fact_beside_another_apps_on_the_same_vault() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 201).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &b,
        &vault,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[201; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let refusing = RefusingVault(vault, &["unlock"]);
    let Refreshed::Promoted { index: 1, record } =
        refresh_master(&a, &refusing, &did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the staged master #1 promoted");
    };
    assert!(matches!(record, Err(ClientError::Vault(_))), "{record:?}");
    let vault = refusing.0;
    complete_pending_mark(&b, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.holder_fact(&scid).unwrap().unwrap().key_id, d2);

    let repaired = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired { index: 1, record } = repaired else {
        panic!("expected the repair, got {repaired:?}");
    };
    record.unwrap();
    assert_eq!(proven_index(&a, &vault, &did, "d1").await, Some(1));
}

/// As above, with B's fact arriving late: A's repair proves its fact, and before its write
/// reads it, B keeps its own in its place. The epoch does not move, and the write carries no
/// fact of A for #1. A's receipt must stay, so a later refresh proves and writes it.
#[tokio::test]
async fn a_repair_whose_fact_another_app_replaces_keeps_its_receipt() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = Arc::new(MemoryVault::new());
    let did = create(&a, vault.as_ref(), 202).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        vault.as_ref(),
        &did,
        &b,
        vault.as_ref(),
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[202; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, vault.as_ref(), &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    // A's promote lands and its mark does not: A owes it. B then proves its own fact.
    a.fake().refuse_record_puts.set(1);
    let Refreshed::Promoted { index: 1, record } =
        refresh_master(&a, vault.as_ref(), &did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the staged master #1 promoted");
    };
    assert!(record.is_err(), "{record:?}");
    complete_pending_mark(&b, vault.as_ref(), &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let theirs = vault.holder_fact(&scid).unwrap().unwrap();
    assert_ne!(theirs.key_id, "d1");

    let racing = FaultVault::new(vault.clone());
    *racing.fact_after_keep.lock().unwrap() = Some(theirs.clone());
    refresh_master(&a, &racing, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        vault.holder_fact(&scid).unwrap(),
        Some(theirs),
        "B's fact took the place of A's before the write"
    );
    assert_ne!(proven_index(&a, vault.as_ref(), &did, "d1").await, Some(1));
    assert!(
        matches!(
            note_of(vault.as_ref(), &scid, "d1"),
            Some(CustodyNote::MarkOwed { acquired: true, .. })
        ),
        "A's receipt stays: {:?}",
        note_of(vault.as_ref(), &scid, "d1")
    );

    let repaired = refresh_master(&a, vault.as_ref(), &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(repaired, Refreshed::Repaired { record: Ok(_), .. }),
        "{repaired:?}"
    );
    assert_eq!(proven_index(&a, vault.as_ref(), &did, "d1").await, Some(1));
    assert_eq!(note_of(vault.as_ref(), &scid, "d1"), None);
}

/// As above with one master in two vaults. B holds #0 in its first vault, with its own fact
/// naming that vault, and takes #0 again into a second one, which another app uses too. Before
/// the take's write, that app's fact takes the place of B's proof there. The entry then names
/// the second vault and carries B's fact for the same master in the first one, which proves
/// nothing about the second: B's receipt must stay until the record proves the second vault.
#[tokio::test]
async fn a_fact_for_the_same_master_in_another_vault_keeps_the_receipt() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let e = custody(&store, 3);
    let vault = MemoryVault::new();
    let first = MemoryVault::new();
    let second = Arc::new(MemoryVault::new());
    let did = create(&a, &vault, 224).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let desk = entry("Desk", DeviceKind::DesktopApp);
    let d2 = holding_app(&a, &vault, &did, &b, &first, desk).await;
    let other = entry("Other app", DeviceKind::DesktopApp);
    holding_app(&a, &vault, &did, &e, &second, other).await;
    let theirs = second.holder_fact(&scid).unwrap().unwrap();
    let here = vault_of(&*second, &did);

    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let racing = FaultVault::new(second.clone());
    *racing.fact_after_keep.lock().unwrap() = Some(theirs.clone());
    let taken = take_master(&b, &racing, &OsRandom).await.unwrap().unwrap();
    taken.record.unwrap();
    assert_eq!(second.holder_fact(&scid).unwrap(), Some(theirs));
    assert_eq!(
        holding_of(&a, &vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(0), Some(here))
    );
    assert_eq!(
        fact_of(&a, &did, &d2).await.vault,
        Some(vault_of(&first, &did))
    );
    assert!(
        matches!(
            note_of(&*second, &scid, &d2),
            Some(CustodyNote::MarkOwed { acquired: true, .. })
        ),
        "B's receipt stays: {:?}",
        note_of(&*second, &scid, &d2)
    );

    let repaired = refresh_master(&b, &*second, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(repaired, Refreshed::Repaired { record: Ok(_), .. }),
        "{repaired:?}"
    );
    assert_eq!(fact_of(&a, &did, &d2).await.vault, Some(here));
    assert_eq!(proven_index(&a, &vault, &did, &d2).await, Some(0));
    assert_eq!(note_of(&*second, &scid, &d2), None);
}

/// A refresh promotes the staged key, and its own mark fails at the unlock: the promote
/// dropped the old key's proven fact and proved none for the new one. The documented repair,
/// `complete_pending_mark`, holds the master again and proves the fact itself: the record
/// then lists this device as a verified holder of #1 (a fact with the master's signature), the
/// vault keeps that fact, and a second repair carries it forward without proving again.
#[tokio::test]
async fn a_repair_after_a_failed_promote_mark_proves_the_holder_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 49).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[49; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let refusing = RefusingVault(vault, &["unlock"]);
    let Refreshed::Promoted { index, record } =
        refresh_master(&a, &refusing, &did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the staged master #1 promoted");
    };
    assert_eq!(index, 1);
    assert!(matches!(record, Err(ClientError::Vault(_))), "{record:?}");
    let vault = refusing.0;
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(
        vault.holder_fact(&scid).unwrap(),
        None,
        "nothing proved yet"
    );

    complete_pending_mark(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let proven = vault
        .holder_fact(&scid)
        .unwrap()
        .expect("the repair proved the fact");
    assert!(proven.master_index == Some(1) && proven.master_sig.is_some());
    let stored = fact_of(&a, &did, "d1").await;
    assert_eq!(stored, proven, "the record carries the proven fact");
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!(
        (d1.holds_master, d1.master_index),
        (HoldsMaster::Yes, Some(1))
    );

    // Proven once: a later repair writes the same fact.
    complete_pending_mark(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(fact_of(&a, &did, "d1").await, proven);
}

/// A refresh promotes the staged key, and its own mark fails at the unlock: the vault keeps
/// #1 with no proven fact, and the custody note says the receipt landed. The holder's next
/// refresh repairs the mark by itself ([`Refreshed::Repaired`]): it must prove the fact with
/// the master it unlocks, as `complete_pending_mark` does. Else the record keeps the old fact
/// naming #0, the receipt is cleared, and no later refresh repairs it: the device is never a
/// verified holder of #1.
#[tokio::test]
async fn the_automatic_repair_after_a_failed_promote_mark_proves_the_holder_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 50).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[50; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let refusing = RefusingVault(vault, &["unlock"]);
    let Refreshed::Promoted { index: 1, record } =
        refresh_master(&a, &refusing, &did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    else {
        panic!("expected the staged master #1 promoted");
    };
    assert!(matches!(record, Err(ClientError::Vault(_))), "{record:?}");
    let vault = refusing.0;
    assert_eq!(
        vault.holder_fact(&scid).unwrap(),
        None,
        "nothing proved yet"
    );

    let repaired = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired { index: 1, record } = repaired else {
        panic!("expected the repair, got {repaired:?}");
    };
    record.unwrap();
    let proven = vault
        .holder_fact(&scid)
        .unwrap()
        .expect("the repair proved the fact");
    assert!(proven.master_index == Some(1) && proven.master_sig.is_some());
    let chain = chain_of(&a, &did).await;
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        record_core::held_master(&chain, "d1", &opened.record.devices["d1"]),
        Some(1),
        "the record names no proven holder of #1: {:?}",
        opened.record.devices["d1"]
    );
    assert_eq!(fact_of(&a, &did, "d1").await, proven);
    // The repair is done: the receipt is gone and the next refresh owes nothing.
    let again = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(again, Refreshed::Current), "{again:?}");
}

/// An executor whose `identity.publish` is held until `release` is set: before it reaches the
/// store (`before`), or after the store took it and before the answer comes back. `held` says
/// the publish reached the hold.
struct HeldPublish<'a> {
    inner: &'a dyn ExecutorRpc,
    before: bool,
    held: Cell<bool>,
    release: Cell<bool>,
}

impl<'a> HeldPublish<'a> {
    fn new(inner: &'a dyn ExecutorRpc, before: bool) -> Self {
        HeldPublish {
            inner,
            before,
            held: Cell::new(false),
            release: Cell::new(false),
        }
    }

    async fn hold(&self) {
        self.held.set(true);
        wait_until("the held publish to be released", || self.release.get()).await;
    }

    async fn until_held(&self) {
        wait_until("a publish to reach the hold", || self.held.get()).await;
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for HeldPublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method != "identity.publish" {
            return self.inner.call(method, params).await;
        }
        if self.before {
            self.hold().await;
        }
        let answer = self.inner.call(method, params).await;
        if !self.before {
            self.hold().await;
        }
        answer
    }
}

/// From the review of #1667 (custody read mid-publish): another app on this computer reads
/// the custody status (`refresh_master` through its own handle on the same vault storage)
/// while a rotation's publish is on its way. The staged #1 is one ahead of the log, the normal
/// state then: the refresh leaves it, the publish lands, and the rotation keeps #1 here.
/// Nothing asks another device for it.
#[tokio::test]
async fn a_refresh_while_a_rotation_publishes_keeps_its_staged_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 48).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[48; 16]);
    // The other app's handle on the same storage.
    let other: &dyn Vault = &vault;

    let held = ViaExecutor::new(HeldPublish::new(a.rpc(), true));
    let (rotated, refreshed) = tokio::join!(
        rotate(&held, &vault, &did, &words, &[], &SystemClock, &OsRandom),
        async {
            held.rpc().until_held().await;
            assert_eq!(other.staged_index(&scid).unwrap(), Some(1), "staged");
            let refreshed = refresh_master(&a, other, &did, &SystemClock, &OsRandom).await;
            held.rpc().release.set(true);
            refreshed
        }
    );
    let refreshed = refreshed.unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    let rotated = rotated.unwrap();
    assert_eq!(rotated.index, 1);
    assert!(rotated.kept.is_ok(), "{:?}", rotated.kept);
    rotated.record.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(vault.staged_index(&scid).unwrap(), None);
    let unlocked = vault.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 1);
    drop(unlocked);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!(
        (d1.holds_master, d1.master_index),
        (HoldsMaster::Yes, Some(1))
    );
    assert!(matches!(
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    assert!(a.requests(0).await.unwrap().is_empty(), "nothing asked");
}

/// A refresh through another handle that runs after the rotation landed and before its answer
/// came back promotes the staged #1 first: the rotation's own promote finds nothing staged and
/// the vault keeping #1, and reports the key kept.
#[tokio::test]
async fn a_refresh_that_promotes_first_leaves_the_rotation_kept() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 49).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[49; 16]);
    let other: &dyn Vault = &vault;

    let held = ViaExecutor::new(HeldPublish::new(a.rpc(), false));
    let (rotated, refreshed) = tokio::join!(
        rotate(&held, &vault, &did, &words, &[], &SystemClock, &OsRandom),
        async {
            held.rpc().until_held().await;
            let refreshed = refresh_master(&a, other, &did, &SystemClock, &OsRandom).await;
            held.rpc().release.set(true);
            refreshed
        }
    );
    let refreshed = refreshed.unwrap();
    assert!(
        matches!(refreshed, Refreshed::Promoted { index: 1, .. }),
        "{refreshed:?}"
    );
    let rotated = rotated.unwrap();
    assert!(rotated.kept.is_ok(), "{:?}", rotated.kept);
    rotated.record.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(vault.staged_index(&scid).unwrap(), None);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!(
        (d1.holds_master, d1.master_index),
        (HoldsMaster::Yes, Some(1))
    );
    assert!(a.requests(0).await.unwrap().is_empty(), "nothing asked");
}

/// A key staged behind the log's current master (a later rotation superseded it, or its
/// publish was refused long ago) is discarded by refresh; the kept key is untouched.
#[tokio::test]
async fn a_key_staged_behind_the_log_is_discarded_by_refresh() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 50).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[50; 16]);
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(2));

    let seed = words::seed(&words);
    let one = words::master_key(&seed, 1).unwrap();
    vault
        .stage_master(
            &scid,
            1,
            ad4m_identity_client::Secret::new(one.to_bytes()),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    assert!(matches!(
        refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    assert_eq!(vault.staged_index(&scid).unwrap(), None, "discarded");
    assert_eq!(vault.master_index(&scid).unwrap(), Some(2));
    let unlocked = vault.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 2);
}

/// A vault shared with another app that promotes the staged key just before this flow does
/// (its `refresh_master` ran between this flow's read and its promote): this flow's promote
/// finds nothing staged.
struct PromotedFirst(MemoryVault);

impl Vault for PromotedFirst {
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.keep_holder_fact(fact, epoch)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.0.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.0.reserve_removal(scid)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.0.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        self.0.forget_master_at(scid, epoch)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.0.store_master(scid, index, secret)
    }
    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.0.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.keeps_master(scid)
    }
    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.stage_master(scid, index, secret, owner)
    }
    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.0.staged_index(scid)
    }
    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        // The other app's promote, then this flow's.
        self.0.promote_master(scid, index)?;
        self.0.promote_master(scid, index)
    }
    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.discard_staged(scid, index, owner)
    }
    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        self.0.unlock(scid, why, now)
    }
    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.store_pending_incept(incept)
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.0.pending_incepts()
    }
    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.incept_published(scid)
    }
    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.keep_push(push)
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.0.pending_pushes()
    }
    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.push_done(push)
    }

    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.0.record_seen(scid)
    }

    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.mark_record_seen(scid, seen)
    }

    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.0.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.0.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.swap_custody_note(scid, key_id, expected, note)
    }

    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.0.head_used(scid)
    }

    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.mark_head_used(scid, head, holds)
    }

    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.keep_publish(event, replaces)
    }

    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.0.pending_publish(scid)
    }

    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.publish_done(scid, done)
    }

    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.mark_publish_refused(scid, refused)
    }
    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.publish_refused(scid, place)
    }
}

/// A restore whose staged key another app promoted first: the enrolment still keeps #1.
#[tokio::test]
async fn a_restore_whose_staged_key_was_promoted_first_enrols() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 51).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[51; 16]);

    let new_vault = PromotedFirst(MemoryVault::new());
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let restored = flow
        .finish(&[], None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert_eq!(restored.index, 1);
    let enrolled = restored.enrolled.as_ref().unwrap();
    enrolled.record.as_ref().unwrap();
    assert_eq!(new_vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(new_vault.staged_index(&scid).unwrap(), None);
}

/// From the review of #1667, inverted: a restore whose vault refuses the new key. Staged
/// before the publish, the refusal leaves nothing public: no device is revoked, master #0
/// stays current, and the words restore on a working vault.
#[tokio::test]
async fn a_restore_whose_vault_refuses_after_the_publish_is_recovered_by_the_words() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 43).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[43; 16]);

    let refusing = RefusingVault(MemoryVault::new(), &["store_master", "stage_master"]);
    let mut flow = RestoreFlow::start(&new, &refusing, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let lock_out: Vec<String> = flow.devices().iter().map(|d| d.key_id.clone()).collect();
    assert_eq!(lock_out.len(), 2);
    let failed = flow
        .finish(&lock_out, None, entry("New laptop", DeviceKind::DesktopApp))
        .await;
    assert!(
        matches!(
            failed,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Cancelled
            ))
        ),
        "{failed:?}"
    );
    drop(flow);
    // Nothing public: master #0 current, both devices valid, the new computer not linked.
    let chain = ad4m_identity_core::fold(&new.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 1);
    let head = chain.head().seq;
    assert!(chain.state().key_valid_at("d1", head));
    assert!(chain.state().key_valid_at(&d2, head));
    assert_eq!(new.status().await.unwrap().did, None);
    assert!(a.status().await.unwrap().revoked.is_none());
    assert!(desk.status().await.unwrap().revoked.is_none());
    assert_eq!(refusing.0.master_index(&scid).unwrap(), None);
    assert_eq!(refusing.0.staged_index(&scid).unwrap(), None);

    // The words again, on a working vault: one rotation to #1, this computer linked.
    let new_vault = MemoryVault::new();
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(flow.devices().len(), 2);
    let restored = flow
        .finish(&lock_out, None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert_eq!(restored.index, 1);
    let enrolled = restored.enrolled.as_ref().unwrap();
    enrolled.record.as_ref().unwrap();
    assert_eq!(new_vault.master_index(&scid).unwrap(), Some(1));
    let status = new.status().await.unwrap();
    assert_eq!(status.did.as_deref(), Some(did.as_str()));
    assert_eq!(status.key_id.as_deref(), Some(enrolled.key_id.as_str()));
}

/// A restore on a desktop executor with no operator record: the executor holds the claim of
/// the restoring computer until `identity.acceptJoin`. A restore that answers success leaves
/// this computer speaking for the identity, on the first run and on the words typed again.
#[tokio::test]
async fn a_restore_on_a_first_run_desktop_binds_this_computer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    new.fake().first_run.set(true);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 52).await;
    let words = words::from_entropy(&[52; 16]);

    // What the executor speaks for after the restore, and after a second one.
    let mut spoken_for = Vec::new();
    for _ in 0..2 {
        let mut flow =
            RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
                .await
                .unwrap();
        let restored = flow
            .finish(&[], None, entry("New laptop", DeviceKind::DesktopApp))
            .await
            .unwrap();
        // The flow reports success: the log lists the key and the record is written.
        let enrolled = restored.enrolled.as_ref().unwrap();
        enrolled.record.as_ref().unwrap();
        let chain = ad4m_identity_core::fold(&new.events(&did).await.unwrap()).unwrap();
        assert!(chain
            .state()
            .key_valid_at(&enrolled.key_id, chain.head().seq));
        spoken_for.push(new.status().await.unwrap().did);
    }
    assert_eq!(
        spoken_for,
        vec![Some(did.clone()), Some(did)],
        "calls that reached the executor: {:?}",
        new.fake().methods()
    );
}

/// An executor that refuses `identity.claimOffer` while `refuse` is set (the link of the
/// restoring computer fails after the rotation landed).
struct RefusingClaim<'a> {
    inner: &'a Adapted,
    refuse: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RefusingClaim<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.claimOffer" && self.refuse.get() {
            return Err(RpcError {
                code: 503,
                message: "the store did not answer".into(),
            });
        }
        self.inner.call(method, params).await
    }
}

/// From the review of #1667, inverted: a restore whose link fails after the rotation landed.
/// `finish` answers the rotation (it stands) with the enrolment's error, and
/// `RestoreFlow::enrol` links this computer on the same flow: no words typed again, no second
/// rotation.
#[tokio::test]
async fn a_restore_whose_link_fails_after_the_publish_holds_a_key_it_cannot_use() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 44).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[44; 16]);

    let new = ViaExecutor::new(RefusingClaim {
        inner: &new_rpc,
        refuse: Cell::new(true),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let restored = flow
        .finish(
            &["d1".to_string()],
            None,
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await
        .unwrap();
    assert_eq!(
        (restored.index, restored.revoked.clone()),
        (1, vec!["d1".to_string()])
    );
    assert!(
        matches!(&restored.enrolled, Err(ClientError::Rpc(e)) if e.code == 503),
        "{:?}",
        restored.enrolled
    );
    assert_eq!(new_vault.master_index(&scid).unwrap(), Some(1), "kept");
    assert_eq!(
        new.status().await.unwrap().did,
        None,
        "not a device of the log yet"
    );
    assert!(key_end(&a, &did, "d1").await.1.is_some());

    // The retry enrols on the same flow.
    new.rpc().refuse.set(false);
    let enrolled = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    enrolled.record.as_ref().unwrap();
    let status = new.status().await.unwrap();
    assert_eq!(status.did.as_deref(), Some(did.as_str()));
    assert_eq!(status.key_id.as_deref(), Some(enrolled.key_id.as_str()));
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "no second rotation");
    let opened = record::read(&new, &new_vault, &did).await.unwrap().unwrap();
    let listed = &opened.record.devices[&enrolled.key_id];
    assert_eq!(
        (
            listed.name.as_str(),
            listed.holds_master,
            listed.master_index
        ),
        ("New laptop", HoldsMaster::Yes, Some(1))
    );
    // An enrolment again finds the device in the log and does not link it twice.
    let again = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert_eq!(again.key_id, enrolled.key_id);
    again.record.as_ref().unwrap();
    // It decides nothing about custody, so the confirmed holding stands.
    assert_eq!(
        mark_of(&new, &new_vault, &did, &again.key_id).await,
        (HoldsMaster::Yes, Some(1))
    );
}

/// A restore whose `add` of this computer landed with its answer lost: the retry finds the
/// device listed, and still marks it with the key its earlier install kept.
#[tokio::test]
async fn a_restore_whose_link_answer_is_lost_marks_the_device_on_the_retry() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 167).await;
    let words = words::from_entropy(&[167; 16]);

    let new = ViaExecutor::new(RefusingClaim {
        inner: &new_rpc,
        refuse: Cell::new(true),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    flow.finish(
        &["d1".to_string()],
        None,
        entry("New laptop", DeviceKind::DesktopApp),
    )
    .await
    .unwrap();

    new.rpc().refuse.set(false);
    new_rpc.rpc().lose_publish_answer.set(true);
    let lost = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await;
    assert!(lost.is_err(), "{lost:?}");
    assert!(
        new.status().await.unwrap().key_id.is_some(),
        "the add landed"
    );

    let enrolled = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    enrolled.record.as_ref().unwrap();
    assert_eq!(
        mark_of(&new, &new_vault, &did, &enrolled.key_id).await,
        (HoldsMaster::Yes, Some(1))
    );
}

/// An executor whose first `identity.publish` is preceded by a removal on the computer: the
/// custody epoch moves and the staged key at `staged` is discarded, as `remove_master` leaves
/// the vault of a log that already shows that master.
struct RemovesDuringPublish<'a> {
    inner: &'a dyn ExecutorRpc,
    vault: &'a MemoryVault,
    scid: String,
    staged: u32,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovesDuringPublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" && !self.done.replace(true) {
            self.vault.reserve_removal(&self.scid).unwrap();
            self.vault
                .discard_staged(&self.scid, self.staged, None)
                .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// A removal during the restore's publish: the enrolment of `finish` stores nothing, and
/// neither does `enrol` later, which must judge the custody against the epoch read before the
/// publish, not the one it reads itself.
#[tokio::test]
async fn a_restore_enrol_after_a_removal_during_the_publish_stores_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 45).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[45; 16]);
    let new = ViaExecutor::new(RemovesDuringPublish {
        inner: &new_rpc,
        vault: &new_vault,
        scid: scid.clone(),
        staged: 1,
        done: Cell::new(false),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let restored = flow
        .finish(&[], None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert_eq!(restored.index, 1);
    assert!(restored.enrolled.is_err(), "{:?}", restored.enrolled);
    assert_eq!(new_vault.master_index(&scid).unwrap(), None);

    let retried = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await;
    assert!(retried.is_err(), "{retried:?}");
    assert_eq!(
        new_vault.master_index(&scid).unwrap(),
        None,
        "the removed key came back"
    );
}

/// The same for the retry after `RotatedNotRevoked`: `revoke_locked_out` enrols against the
/// epoch read before the rotation was published.
#[tokio::test]
async fn a_restore_revoke_locked_out_after_a_removal_during_the_publish_stores_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 46).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[46; 16]);
    let refusing = RefusingRevoke {
        inner: &new_rpc,
        refuse: Cell::new(true),
        puts: Cell::new(0),
    };
    let new = ViaExecutor::new(RemovesDuringPublish {
        inner: &refusing,
        vault: &new_vault,
        scid: scid.clone(),
        staged: 1,
        done: Cell::new(false),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let failed = flow
        .finish(
            &["d1".to_string()],
            None,
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await;
    assert!(
        matches!(&failed, Err(ClientError::RotatedNotRevoked { .. })),
        "{failed:?}"
    );
    refusing.refuse.set(false);
    let restored = flow
        .revoke_locked_out(None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    assert!(restored.enrolled.is_err(), "{:?}", restored.enrolled);
    assert_eq!(
        new_vault.master_index(&scid).unwrap(),
        None,
        "the removed key came back"
    );
}

/// A vault that writes a promoted key's item, then fails to write what vouches for its index:
/// it reports the index as unknown (`None`) from then on, as the `Vault::master_index`
/// contract says (authenticated, from the item; `None` when unknown).
struct LaggingIndex {
    inner: MemoryVault,
    lost: std::sync::Mutex<bool>,
}

impl Vault for LaggingIndex {
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_holder_fact(fact, epoch)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.inner.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.reserve_removal(scid)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        self.inner.forget_master_at(scid, epoch)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.inner.store_master(scid, index, secret)
    }
    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        if *self.lost.lock().unwrap() {
            return Ok(None);
        }
        self.inner.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keeps_master(scid)
    }
    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.stage_master(scid, index, secret, owner)
    }
    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.inner.staged_index(scid)
    }
    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        // The item is written; what vouches for its index is not.
        self.inner.promote_master(scid, index)?;
        *self.lost.lock().unwrap() = true;
        Err(ad4m_identity_client::VaultError::Unavailable(
            "the index could not be written".into(),
        ))
    }
    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.discard_staged(scid, index, owner)
    }
    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        self.inner.unlock(scid, why, now)
    }
    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.store_pending_incept(incept)
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_incepts()
    }
    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.incept_published(scid)
    }
    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.keep_push(push)
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.inner.pending_pushes()
    }
    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.push_done(push)
    }

    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.inner.record_seen(scid)
    }

    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_record_seen(scid, seen)
    }

    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.inner.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.inner.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.swap_custody_note(scid, key_id, expected, note)
    }

    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.inner.head_used(scid)
    }

    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.mark_head_used(scid, head, holds)
    }

    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_publish(event, replaces)
    }

    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_publish(scid)
    }

    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.publish_done(scid, done)
    }

    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_publish_refused(scid, refused)
    }
    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.publish_refused(scid, place)
    }
}

/// From the review of #1667, adapted: after a rotation whose promote failed half way, the
/// vault holds the current master #1 but cannot tell its index. `rotate` reports the failed
/// promote (the rotation stands), and `refresh_master` never forgets a key on an unknown
/// index: the only copy of #1 stays.
#[tokio::test]
async fn a_refresh_that_trusts_a_stale_index_forgets_the_current_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let inner = MemoryVault::new();
    let did = create(&a, &inner, 45).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[45; 16]);
    let vault = LaggingIndex {
        inner,
        lost: std::sync::Mutex::new(false),
    };

    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert!(
        matches!(
            rotated.kept,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Unavailable(_)
            ))
        ),
        "{:?}",
        rotated.kept
    );
    let unlocked = vault.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 1);
    drop(unlocked);
    assert_eq!(vault.master_index(&scid).unwrap(), None, "unknown");

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Unknown), "{refreshed:?}");
    let unlocked = vault.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(
        unlocked.signer(0).unwrap().index(),
        1,
        "the current master #1, the only copy, is kept"
    );
    assert!(a.requests(0).await.unwrap().is_empty(), "nothing asked");
}

/// An executor that refuses `identity.deleteRequest` (the store did not answer).
struct RefusingDelete<'a>(&'a Adapted);

#[async_trait(?Send)]
impl ExecutorRpc for RefusingDelete<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.0.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.deleteRequest" {
            return Err(RpcError {
                code: 503,
                message: "the store did not answer".into(),
            });
        }
        self.0.call(method, params).await
    }
}

/// A `confirm-revoke` answered with the words whose delete fails after the rotation: the
/// answer is the rotation, with the delete's error, not an error.
#[tokio::test]
async fn answering_with_words_reports_a_failed_delete_with_the_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let host = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 48).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        true,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let words = words::from_entropy(&[48; 16]);
    let id = ask_confirm_revoke(&phone, &did, std::slice::from_ref(&d3), true, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == id).unwrap();

    let refusing = ViaExecutor::new(RefusingDelete(a.rpc()));
    let Answered::Rotated { rotated, deleted } = answer_with_words(
        &refusing,
        &vault,
        &did,
        request,
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap() else {
        panic!("expected the rotation");
    };
    assert!(
        matches!(&deleted, Err(ClientError::Rpc(e)) if e.code == 503),
        "{deleted:?}"
    );
    assert_eq!(
        (rotated.index, rotated.unlinked.clone()),
        (1, vec![d3.clone()])
    );
    rotated.kept.as_ref().unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    assert_eq!(host.status().await.unwrap().revoked, Some(rotated.head.seq));
}

/// One vault store seen through two handles: the custody folder is shared by every desktop app
/// on a computer (we `host.rs`), and each app's custody service opens it on its own.
#[derive(Clone)]
struct SharedVault(Arc<MemoryVault>);

impl Vault for SharedVault {
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.keep_holder_fact(fact, epoch)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.0.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.0.reserve_removal(scid)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.0.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        self.0.forget_master_at(scid, epoch)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.0.store_master(scid, index, secret)
    }
    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.0.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.keeps_master(scid)
    }
    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.stage_master(scid, index, secret, owner)
    }
    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.0.staged_index(scid)
    }
    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.0.promote_master(scid, index)
    }
    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.discard_staged(scid, index, owner)
    }
    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        self.0.unlock(scid, why, now)
    }
    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.store_pending_incept(incept)
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.0.pending_incepts()
    }
    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.incept_published(scid)
    }
    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.keep_push(push)
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.0.pending_pushes()
    }
    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.push_done(push)
    }

    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.0.record_seen(scid)
    }

    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.mark_record_seen(scid, seen)
    }

    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.0.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.0.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.swap_custody_note(scid, key_id, expected, note)
    }

    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.0.head_used(scid)
    }

    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.mark_head_used(scid, head, holds)
    }

    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.keep_publish(event, replaces)
    }

    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.0.pending_publish(scid)
    }

    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.publish_done(scid, done)
    }

    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.0.mark_publish_refused(scid, refused)
    }
    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.0.publish_refused(scid, place)
    }
}

/// An executor whose first `identity.publish` is preceded by another desktop app's custody
/// read on the same computer: `refresh_master` through that app's executor and its own handle
/// on the shared vault (we's `refresh_stale` calls it whenever a key is staged). Then the
/// publish goes through.
struct ReadBeforePublish<'a> {
    inner: &'a Adapted,
    other: &'a Custody,
    other_vault: SharedVault,
    did: String,
    /// What the other app's read answered, once it ran.
    read: RefCell<Option<String>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for ReadBeforePublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" && self.read.borrow().is_none() {
            let read = refresh_master(
                self.other,
                &self.other_vault,
                &self.did,
                &SystemClock,
                &OsRandom,
            )
            .await;
            *self.read.borrow_mut() = Some(format!("{read:?}"));
        }
        self.inner.call(method, params).await
    }
}

/// From Data's review of #1667 (gist 46bcb3766dd925a120f3e80b6bb61ee1). Between
/// `stage_master` and the publish, the staged index is one ahead of the log: that is the normal
/// state of a rotation in flight, not a failed one. Another desktop app on this computer
/// (linked, not a holder) shares the custody folder; its status read in that window must leave
/// the staged key alone, so the publish that lands has a key to promote and this computer still
/// holds the master key afterwards.
#[tokio::test]
async fn a_custody_read_between_the_stage_and_the_publish_leaves_the_staged_key_alone() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let other_app = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let mine = SharedVault(shared.clone());
    let theirs = SharedVault(shared.clone());
    let did = create(&a, &shared, 48).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &shared,
        &did,
        &other_app,
        entry("Other app", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[48; 16]);

    let reading = ViaExecutor::new(ReadBeforePublish {
        inner: a.rpc(),
        other: &other_app,
        other_vault: theirs,
        did: did.clone(),
        read: RefCell::new(None),
    });
    let rotated = rotate(&reading, &mine, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "the rotation landed");
    let read = reading.rpc().read.borrow().clone();
    assert!(read.is_some(), "the other app read its status mid-publish");
    let opened = record::read(&a, &mine, &did).await.unwrap().unwrap();
    let d1 = opened.record.devices.get("d1").cloned();
    assert!(
        rotated.kept.is_ok(),
        "the promote found no staged master #1: {:?}\n  the other app's read answered {read:?}\n  \
         the shared vault keeps {:?}, staged {:?}\n  the record lists d1 as {:?}, {d2} as {:?}",
        rotated.kept,
        mine.master_index(&scid),
        mine.staged_index(&scid),
        d1.as_ref().map(|e| (e.holds_master, e.master_index)),
        opened
            .record
            .devices
            .get(&d2)
            .map(|e| (e.holds_master, e.master_index)),
    );
    assert_eq!(mine.master_index(&scid).unwrap(), Some(1));
    assert_eq!(mine.staged_index(&scid).unwrap(), None);
    assert_eq!(
        d1.map(|e| (e.holds_master, e.master_index)),
        Some((HoldsMaster::Yes, Some(1)))
    );
    // Both apps' next reads find the current key kept.
    assert!(matches!(
        refresh_master(&a, &mine, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
    assert!(matches!(
        refresh_master(
            &other_app,
            &theirs_again(&shared),
            &did,
            &SystemClock,
            &OsRandom
        )
        .await
        .unwrap(),
        Refreshed::Current
    ));
}

fn theirs_again(shared: &Arc<MemoryVault>) -> SharedVault {
    SharedVault(shared.clone())
}

/// From Data's review of #1667: two apps on one computer rotate at once through the shared
/// vault. Both stage master #1; A's publish is refused for good and A discards what it staged,
/// which must not be the key B staged after it: B's publish lands and B keeps #1.
#[tokio::test]
async fn two_apps_rotating_at_once_keep_the_key_of_the_one_that_landed() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 52).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &shared,
        &did,
        &b,
        entry("Other app", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[52; 16]);
    let (vault_a, vault_b) = (SharedVault(shared.clone()), SharedVault(shared.clone()));

    let refusing = RefusingPublish(a.rpc());
    let held_a = ViaExecutor::new(HeldPublish::new(&refusing, true));
    let held_b = ViaExecutor::new(HeldPublish::new(b.rpc(), true));
    let a_done = Cell::new(false);
    let (by_a, by_b, ()) = tokio::join!(
        async {
            let rotated = rotate(
                &held_a,
                &vault_a,
                &did,
                &words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await;
            a_done.set(true);
            rotated
        },
        async {
            held_a.rpc().until_held().await;
            rotate(
                &held_b,
                &vault_b,
                &did,
                &words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await
        },
        async {
            held_a.rpc().until_held().await;
            held_b.rpc().until_held().await;
            assert_eq!(
                shared.staged_index(&scid).unwrap(),
                Some(1),
                "both staged #1"
            );
            // A's publish is refused and A discards what it staged; then B's publish goes.
            held_a.rpc().release.set(true);
            wait_until("A to finish", || a_done.get()).await;
            assert_eq!(
                shared.staged_index(&scid).unwrap(),
                Some(1),
                "A's discard left B's staged key"
            );
            held_b.rpc().release.set(true);
        }
    );
    assert!(
        matches!(&by_a, Err(ClientError::Rpc(e)) if e.code == 400),
        "{by_a:?}"
    );
    let by_b = by_b.unwrap();
    assert_eq!(by_b.index, 1);
    assert!(by_b.kept.is_ok(), "{:?}", by_b.kept);
    assert_eq!(shared.master_index(&scid).unwrap(), Some(1));
    assert_eq!(shared.staged_index(&scid).unwrap(), None);
    let unlocked = shared.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 1);
}

/// Logout removes the master key from this computer: a key staged at the log's current master
/// (a rotation cut off after its publish leaves one there) goes with the kept key, so the next
/// `refresh_master` has nothing to promote and the key does not come back.
#[tokio::test]
async fn removing_the_master_key_discards_a_key_staged_at_the_current_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 54).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let seed = words::seed(&words::from_entropy(&[54; 16]));
    let zero = words::master_key(&seed, 0).unwrap();
    vault
        .stage_master(
            &scid,
            0,
            ad4m_identity_client::Secret::new(zero.to_bytes()),
            &StageToken::new(&OsRandom),
        )
        .unwrap();

    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    assert_eq!(
        vault.master_index(&scid).unwrap(),
        None,
        "kept key forgotten"
    );
    assert_eq!(vault.staged_index(&scid).unwrap(), None, "stage discarded");

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        !matches!(refreshed, Refreshed::Promoted { .. }),
        "the removed key came back: {refreshed:?}"
    );
    assert_eq!(vault.master_index(&scid).unwrap(), None);
    assert_eq!(vault.staged_index(&scid).unwrap(), None);
    assert!(matches!(
        vault.unlock(&scid, MasterUse::Link, 0),
        Err(ad4m_identity_client::VaultError::NotFound)
    ));
}

/// Logout in one app while another app sharing the vault rotates: the other app staged #1 (one
/// ahead of the log) with its own token and its publish is on its way. Removing the master key
/// leaves that stage: the rotation lands, its owner promotes #1, and the vault holds #1.
#[tokio::test]
async fn removing_the_master_key_leaves_a_rotation_in_flight_in_another_app() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let other_app = custody(&store, 2);
    let desk = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let desk_vault = MemoryVault::new();
    let did = create(&a, &shared, 55).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &shared,
        &did,
        &other_app,
        entry("Other app", DeviceKind::DesktopApp),
        false,
    )
    .await;
    // Another holder of master #0, so this computer may remove its copy.
    holding_app(
        &a,
        &shared,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[55; 16]);
    let (mine, theirs) = (SharedVault(shared.clone()), SharedVault(shared.clone()));

    let held = ViaExecutor::new(HeldPublish::new(other_app.rpc(), true));
    let (rotated, removed) = tokio::join!(
        rotate(&held, &theirs, &did, &words, &[], &SystemClock, &OsRandom),
        async {
            held.rpc().until_held().await;
            assert_eq!(shared.staged_index(&scid).unwrap(), Some(1), "staged");
            let removed = remove_master(&a, &mine, &did, &OsRandom).await;
            assert_eq!(
                shared.master_index(&scid).unwrap(),
                None,
                "kept key forgotten"
            );
            assert_eq!(
                shared.staged_index(&scid).unwrap(),
                Some(1),
                "the rotation's stage stays"
            );
            held.rpc().release.set(true);
            removed
        }
    );
    removed.unwrap();
    let rotated = rotated.unwrap();
    assert_eq!(rotated.index, 1);
    assert!(rotated.kept.is_ok(), "{:?}", rotated.kept);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "the rotation landed");
    assert_eq!(shared.master_index(&scid).unwrap(), Some(1));
    assert_eq!(shared.staged_index(&scid).unwrap(), None);
    let unlocked = shared.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 1);
    drop(unlocked);
    assert!(matches!(
        refresh_master(&a, &mine, &did, &SystemClock, &OsRandom)
            .await
            .unwrap(),
        Refreshed::Current
    ));
}

/// An executor whose `identity.publish` calls are each held before they reach the store until
/// `opened` counts past them: the first waits for `opened >= 1`, the second for `opened >= 2`.
/// `reached` counts the publishes that reached their hold.
struct GatedPublishes<'a> {
    inner: &'a dyn ExecutorRpc,
    reached: Cell<usize>,
    opened: Cell<usize>,
}

impl<'a> GatedPublishes<'a> {
    fn new(inner: &'a dyn ExecutorRpc) -> Self {
        GatedPublishes {
            inner,
            reached: Cell::new(0),
            opened: Cell::new(0),
        }
    }

    async fn until_reached(&self, publishes: usize) {
        wait_until("the publishes to reach the gate", || {
            self.reached.get() >= publishes
        })
        .await;
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for GatedPublishes<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" {
            let nth = self.reached.get();
            self.reached.set(nth + 1);
            wait_until("the gate to open", || self.opened.get() > nth).await;
        }
        self.inner.call(method, params).await
    }
}

/// Two apps on one computer rotate at once through the shared vault and both stage #1. B's
/// publish lands; A's (it revokes a host, so it is not B's event) is answered `409`, so A
/// rebuilds on the new head and stages #2, which replaces B's staged #1 before B promotes it.
/// B's promote finds nothing staged at #1: B still keeps #1 (from the words, as a restore does)
/// and leaves A's #2 staged for A to promote.
#[tokio::test]
async fn a_rotation_whose_staged_key_another_rebuild_replaced_still_keeps_the_landed_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let host = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 53).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &shared,
        &did,
        &b,
        entry("Other app", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let d3 = link_app(
        &a,
        &shared,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let words = words::from_entropy(&[53; 16]);
    let (vault_a, vault_b) = (SharedVault(shared.clone()), SharedVault(shared.clone()));

    let gated_a = ViaExecutor::new(GatedPublishes::new(a.rpc()));
    // B's publish reaches the store and lands; its answer is held.
    let held_b = ViaExecutor::new(HeldPublish::new(b.rpc(), false));
    let b_done = Cell::new(false);
    let (by_a, by_b, ()) = tokio::join!(
        rotate(
            &gated_a,
            &vault_a,
            &did,
            &words,
            std::slice::from_ref(&d3),
            &SystemClock,
            &OsRandom,
        ),
        async {
            gated_a.rpc().until_reached(1).await;
            let rotated = rotate(
                &held_b,
                &vault_b,
                &did,
                &words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await;
            b_done.set(true);
            rotated
        },
        async {
            gated_a.rpc().until_reached(1).await;
            held_b.rpc().until_held().await;
            let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
            assert_eq!(chain.state().masters.len(), 2, "B's rotation to #1 landed");
            assert_eq!(
                shared.staged_index(&scid).unwrap(),
                Some(1),
                "both staged #1"
            );
            // A's first publish is answered 409; A rebuilds on #1 and stages #2 over B's #1.
            gated_a.rpc().opened.set(1);
            gated_a.rpc().until_reached(2).await;
            assert_eq!(
                shared.staged_index(&scid).unwrap(),
                Some(2),
                "A's rebuild re-staged the slot"
            );
            assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
            // B's answer comes back and B promotes #1, which is no longer staged.
            held_b.rpc().release.set(true);
            wait_until("B to finish", || b_done.get()).await;
            assert_eq!(
                shared.master_index(&scid).unwrap(),
                Some(1),
                "B keeps the key that landed"
            );
            assert_eq!(
                shared.staged_index(&scid).unwrap(),
                Some(2),
                "A's #2 stays staged"
            );
            // A's rotation to #2 goes and lands; A promotes it.
            gated_a.rpc().opened.set(2);
        }
    );
    let by_b = by_b.unwrap();
    assert_eq!(by_b.index, 1);
    assert!(by_b.kept.is_ok(), "{:?}", by_b.kept);
    let by_a = by_a.unwrap();
    assert_eq!((by_a.index, by_a.unlinked.clone()), (2, vec![d3]));
    assert!(by_a.kept.is_ok(), "{:?}", by_a.kept);
    assert_eq!(shared.master_index(&scid).unwrap(), Some(2));
    assert_eq!(shared.staged_index(&scid).unwrap(), None);
    let unlocked = shared.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 2);
}

/// Lal's P2-1 at 7117f0b10: the restore's enrolment claims its offer with `canKeepMaster:
/// false`, so the log never lets the restored device keep the master key, although its vault
/// holds the new master. It then counts for nothing: not sent later rotations, not a keeper for
/// `send_master`, and not "another copy" when an older holder removes its key.
#[tokio::test]
async fn a_restored_device_is_a_keeper_in_the_log() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 54).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[54; 16]);

    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let restored = flow
        .finish(&[], None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    let enrolled = restored.enrolled.unwrap();
    assert_eq!(new_vault.master_index(&scid).unwrap(), Some(1));
    let events = a.events(&did).await.unwrap();
    assert!(
        link::may_keep_master(&events, &enrolled.key_id),
        "the log lets the restored device keep the master key it holds"
    );

    // d1 kept #0 and was sent #1; it takes it, then removes its copy: the restored laptop holds
    // the other one.
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Taken(_)), "{refreshed:?}");
    remove_master(&a, &vault, &did, &OsRandom)
        .await
        .expect("the restored device holds the current master key");
    assert_eq!(vault.master_index(&scid).unwrap(), None);
}

/// Lal's P2-2 at 7117f0b10. As `a_rotation_whose_staged_key_another_rebuild_replaced_still_keeps_the_landed_key`,
/// but B's answer comes back only after A's rotation to #2 landed and A promoted #2. B's promote
/// of #1 finds nothing staged, and its fallback stores #1 from the words over the kept #2: the
/// vault goes back a generation while the log is at #2.
#[tokio::test]
async fn a_late_rotation_answer_does_not_overwrite_a_newer_kept_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let host = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 55).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &shared,
        &did,
        &b,
        entry("Other app", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let d3 = link_app(
        &a,
        &shared,
        &did,
        &host,
        entry("host", DeviceKind::CommunityHost),
        false,
    )
    .await;
    let words = words::from_entropy(&[55; 16]);
    let (vault_a, vault_b) = (SharedVault(shared.clone()), SharedVault(shared.clone()));

    let gated_a = ViaExecutor::new(GatedPublishes::new(a.rpc()));
    let held_b = ViaExecutor::new(HeldPublish::new(b.rpc(), false));
    let a_done = Cell::new(false);
    let (by_a, by_b, ()) = tokio::join!(
        async {
            let rotated = rotate(
                &gated_a,
                &vault_a,
                &did,
                &words,
                std::slice::from_ref(&d3),
                &SystemClock,
                &OsRandom,
            )
            .await;
            a_done.set(true);
            rotated
        },
        async {
            gated_a.rpc().until_reached(1).await;
            rotate(
                &held_b,
                &vault_b,
                &did,
                &words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await
        },
        async {
            gated_a.rpc().until_reached(1).await;
            held_b.rpc().until_held().await;
            // B's #1 landed; A's first publish is answered 409, A rebuilds and stages #2.
            gated_a.rpc().opened.set(1);
            gated_a.rpc().until_reached(2).await;
            assert_eq!(shared.staged_index(&scid).unwrap(), Some(2));
            // A's #2 lands and A promotes it, all before B hears back.
            gated_a.rpc().opened.set(2);
            wait_until("A to finish", || a_done.get()).await;
            assert_eq!(shared.master_index(&scid).unwrap(), Some(2), "A kept #2");
            assert_eq!(shared.staged_index(&scid).unwrap(), None);
            held_b.rpc().release.set(true);
        }
    );
    let by_a = by_a.unwrap();
    assert_eq!(by_a.index, 2);
    assert!(by_a.kept.is_ok(), "{:?}", by_a.kept);
    let by_b = by_b.unwrap();
    assert_eq!(by_b.index, 1);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 3, "the log is at #2");
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        Some(2),
        "B's late completion of #1 must not replace the kept #2 (B's kept: {:?})",
        by_b.kept
    );
    let unlocked = shared.unlock(&scid, MasterUse::Link, 0).unwrap();
    assert_eq!(unlocked.signer(0).unwrap().index(), 2);
    // B's `kept` names the index the vault keeps (#2), not its own rotation's (#1): the
    // record entry B would write would mark it holding #2 (its own write fails, master #1
    // no longer current).
    assert_eq!(by_b.kept.as_ref().ok(), Some(&2));
    assert!(matches!(&by_b.record, Err(ClientError::Protocol(m)) if m.contains("current master")));
}

/// A custody service whose `identity.takeMaster` (its adapter's: the sealed inbox, opened here)
/// is preceded by another app installing master #1 in the shared vault (its own take or promote
/// landing), as a refresh in this app awaits the call.
struct InstallDuringTake<'a> {
    inner: &'a Adapted,
    other_vault: SharedVault,
    scid: String,
    key: [u8; 32],
    installed: Cell<bool>,
}

#[async_trait(?Send)]
impl KeyCalls for InstallDuringTake<'_> {
    async fn take_master(
        &self,
    ) -> Result<Option<ad4m_identity_client::executor::TakenMaster>, RpcError> {
        if !self.installed.replace(true) {
            self.other_vault
                .store_master(&self.scid, 1, ad4m_identity_client::Secret::new(self.key))
                .unwrap();
        }
        self.inner.keys().take_master().await
    }

    async fn unwrap_record_key(
        &self,
        wrapped: &str,
    ) -> Result<ad4m_identity_client::Secret<[u8; 32]>, RpcError> {
        self.inner.keys().unwrap_record_key(wrapped).await
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for InstallDuringTake<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        self.inner.call(method, params).await
    }
}

/// Lal's P2-3 at 7117f0b10: `refresh_master` reads the kept index (#0, behind the log at #1),
/// awaits `take_master`, and then forgets the rotated-out key. Another app sharing the vault installs
/// #1 while the call is in flight: the forget is for the custody read before, so it leaves #1.
#[tokio::test]
async fn a_refresh_forgets_only_the_key_it_decided_on() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let desk_vault = MemoryVault::new();
    let did = create(&a, &shared, 56).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[56; 16]);
    // The desk rotates to #1; its push of #1 to d1 fails, so d1's inbox stays empty.
    desk.fake().refuse_inbox_put.set(true);
    let rotated = rotate(
        &desk,
        &desk_vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(rotated.index, 1);
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    let key1 = words::master_key(&words::seed(&words), 1)
        .unwrap()
        .to_bytes();

    let racing = ViaExecutor::new(InstallDuringTake {
        inner: a.rpc(),
        other_vault: SharedVault(shared.clone()),
        scid: scid.clone(),
        key: key1,
        installed: Cell::new(false),
    });
    let refreshed = refresh_master(
        &racing,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(
        racing.rpc().installed.get(),
        "the other app installed #1 mid-refresh"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        Some(1),
        "the current master installed by another app survives this refresh ({refreshed:?})"
    );
}

/// An executor whose `identity.status` — the call `take_master` makes between checking the key
/// taken against its fold and storing it — is preceded by another app installing a newer
/// master (#2) in the shared vault (its own take or promote landing while the take was in
/// flight).
struct InstallNewerInStatus<'a> {
    inner: &'a Adapted,
    other_vault: SharedVault,
    scid: String,
    secret: [u8; 32],
    installed: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for InstallNewerInStatus<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.status" && !self.installed.replace(true) {
            self.other_vault
                .store_master(
                    &self.scid,
                    2,
                    ad4m_identity_client::Secret::new(self.secret),
                )
                .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// Lal's review at 42de52d10, closed: `take_master` checks the master key it took (#0)
/// against its fold, then stores it; between the two, another app sharing the vault installs
/// #2. The older key must never replace the newer kept one, and the record must name the
/// index the vault keeps, not the taken key's.
#[tokio::test]
async fn a_take_of_an_older_master_keeps_the_newer_one() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &vault, 57).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    // The desk asks for the master key and is answered: master #0 waits in its inbox.
    let asked = ask_for_master(&desk, None).await.unwrap();
    let listed = a.requests(0).await.unwrap();
    let request = listed.iter().find(|r| r.id == asked).unwrap();
    answer(&a, &vault, &did, request, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let racing = ViaExecutor::new(InstallNewerInStatus {
        inner: desk.rpc(),
        other_vault: SharedVault(shared.clone()),
        scid: scid.clone(),
        secret: [9; 32],
        installed: Cell::new(false),
    });
    let taken = take_master(&racing, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .unwrap();
    assert!(
        racing.rpc().installed.get(),
        "the other app installed #2 mid-take"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        Some(2),
        "the newer kept key survives an older key's install"
    );
    assert_eq!(
        taken.index, 2,
        "the take reports the index the vault keeps, not the taken key's"
    );
    // #2 is the other app's acquisition, not this take's: the take's own store answered
    // `AlreadyNewer`, so it has no receipt, and its mark does not say this device holds #2.
    let opened = record::read(&desk, &SharedVault(shared.clone()), &did)
        .await
        .unwrap()
        .unwrap();
    let listed = &opened.record.devices[&d2];
    assert_ne!(
        listed.holds_master,
        HoldsMaster::Yes,
        "another app's key is not this device's"
    );
    assert_eq!(listed.master_index, None);
    assert_eq!(
        shared.custody_note(&scid, &d2).unwrap(),
        None,
        "the take's intent is gone"
    );
}

/// A vault whose `forget_master_at` runs just after another app sharing the vault installed a
/// newer master key (its take or promote landing between the removal's check and the forget):
/// the install is made first, then the forget the caller asked for is delegated.
struct InstallBeforeForget {
    inner: MemoryVault,
    scid: String,
    secret: [u8; 32],
    installed: std::sync::Mutex<bool>,
}

impl Vault for InstallBeforeForget {
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_holder_fact(fact, epoch)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.inner.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.reserve_removal(scid)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        // The other app's install lands right before the delete.
        let mut installed = self.installed.lock().unwrap();
        if !*installed {
            *installed = true;
            self.inner
                .store_master(
                    &self.scid,
                    1,
                    ad4m_identity_client::Secret::new(self.secret),
                )
                .unwrap();
        }
        drop(installed);
        self.inner.forget_master_at(scid, epoch)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.inner.store_master(scid, index, secret)
    }
    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.inner.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keeps_master(scid)
    }
    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.stage_master(scid, index, secret, owner)
    }
    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.inner.staged_index(scid)
    }
    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.inner.promote_master(scid, index)
    }
    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.discard_staged(scid, index, owner)
    }
    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        self.inner.unlock(scid, why, now)
    }
    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.store_pending_incept(incept)
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_incepts()
    }
    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.incept_published(scid)
    }
    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.keep_push(push)
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.inner.pending_pushes()
    }
    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.push_done(push)
    }

    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.inner.record_seen(scid)
    }

    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_record_seen(scid, seen)
    }

    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.inner.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.inner.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.swap_custody_note(scid, key_id, expected, note)
    }

    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.inner.head_used(scid)
    }

    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.mark_head_used(scid, head, holds)
    }

    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_publish(event, replaces)
    }

    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_publish(scid)
    }

    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.publish_done(scid, done)
    }

    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_publish_refused(scid, refused)
    }
    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.publish_refused(scid, place)
    }
}

/// Lal's review at 42de52d10, closed: `remove_master` decides to forget the kept key, and
/// another app sharing the vault installs a newer one before the forget runs. The forget is
/// for the custody checked, never for a key installed since.
#[tokio::test]
async fn a_remove_never_forgets_a_key_installed_after_the_check() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let inner = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &inner, 58).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    // The desk holds the current master #0, so this computer may remove its copy.
    holding_app(
        &a,
        &inner,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let vault = InstallBeforeForget {
        inner,
        scid: scid.clone(),
        secret: [9; 32],
        installed: std::sync::Mutex::new(false),
    };

    let removed = remove_master(&a, &vault, &did, &OsRandom).await;
    assert!(
        *vault.installed.lock().unwrap(),
        "the other app installed #1 before the forget"
    );
    assert_eq!(
        vault.inner.master_index(&scid).unwrap(),
        Some(1),
        "the key installed after the check survives the removal"
    );
    // Nothing was forgotten: the removal says so. The key kept is another app's install, with
    // no receipt of this device's own: its entry under-claims (`false`), never over-claims.
    assert!(
        matches!(removed, Err(ClientError::CustodyMoved)),
        "{removed:?}"
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::No, None)
    );
}

/// An executor that fails its first call once `vault` keeps no master key of `scid`: the one
/// call a removal makes after its forget (the mark that follows it).
struct FailsOnceAfterForget<'a> {
    inner: &'a dyn ExecutorRpc,
    vault: &'a MemoryVault,
    scid: String,
    failed: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for FailsOnceAfterForget<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if self.vault.master_index(&self.scid).unwrap().is_none() && !self.failed.replace(true) {
            return Err(RpcError {
                code: 503,
                message: "the executor is away".into(),
            });
        }
        self.inner.call(method, params).await
    }
}

/// The forget succeeded and the mark after it failed. The retry finds the vault empty, so it
/// answers `Protocol` (the index is unknown), and still discards a stage at the log and clears
/// the retry list of the identity: a refresh then promotes nothing, so the removed key does not
/// come back. A stage one ahead of the log stays, and so do the pushes of another identity.
#[tokio::test]
async fn a_remove_retried_after_a_failed_mark_clears_the_stage_and_the_pushes() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 59).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let flaky = ViaExecutor::new(FailsOnceAfterForget {
        inner: a.rpc(),
        vault: &vault,
        scid: scid.clone(),
        failed: Cell::new(false),
    });
    let first = remove_master(&flaky, &vault, &did, &OsRandom).await;
    assert!(matches!(first, Err(ClientError::Rpc(_))), "{first:?}");
    assert_eq!(vault.master_index(&scid).unwrap(), None, "forgotten");

    // A stage at the log's current master (#0) and the pushes a rotation left behind.
    vault
        .stage_master(
            &scid,
            0,
            ad4m_identity_client::Secret::new([7; 32]),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    let mine = PendingPush {
        scid: scid.clone(),
        key_id: "d9".into(),
    };
    let other = PendingPush {
        scid: "another".into(),
        key_id: "d9".into(),
    };
    vault.keep_push(&mine).unwrap();
    vault.keep_push(&other).unwrap();

    let again = remove_master(&a, &vault, &did, &OsRandom).await;
    assert!(matches!(again, Err(ClientError::Protocol(_))), "{again:?}");
    assert_eq!(vault.staged_index(&scid).unwrap(), None, "stage discarded");
    assert_eq!(vault.pending_pushes().unwrap(), vec![other]);
    refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), None, "nothing promoted");

    // A stage one ahead of the log is a rotation in flight: the cleanup leaves it.
    vault
        .stage_master(
            &scid,
            1,
            ad4m_identity_client::Secret::new([8; 32]),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    let third = remove_master(&a, &vault, &did, &OsRandom).await;
    assert!(matches!(third, Err(ClientError::Protocol(_))), "{third:?}");
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
}

/// An ended identity has no current master, and the store takes no request for it: the
/// refresh forgets the kept key and asks for none.
#[tokio::test]
async fn a_refresh_forgets_the_kept_key_of_an_ended_identity() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 60).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let seed = words::seed(&words::from_entropy(&[60; 16]));
    let (_, salt) = words::next_commitment(&seed, 1).unwrap();
    let master = words::master_key(&seed, 1).unwrap();
    let ending = build::rotate(&chain, &master, &salt, None, &[]).unwrap();
    a.publish(&[ending]).await.unwrap();

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();

    assert!(matches!(refreshed, Refreshed::Ended), "{refreshed:?}");
    assert_eq!(vault.master_index(&scid).unwrap(), None);
    // Nothing is posted, and the sealed inbox, which the store refuses an ended device key,
    // is not read.
    assert!(!a
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.postRequest" || m == "identity.inboxSealed"));
}

/// Whoever once held master #1 can sign a sibling of the rotation to it that ends the log. It
/// folds like the real one, so a refresh served it checks it against the vault's mark before it
/// forgets the kept key (#2) or discards a staged one.
#[tokio::test]
async fn a_refresh_served_a_terminal_sibling_destroys_no_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 206).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[206; 16]);
    for _ in 0..2 {
        rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
            .await
            .unwrap();
    }
    assert_eq!(vault.master_index(&scid).unwrap(), Some(2));
    assert_eq!(
        vault.head_used(&scid).unwrap().map(|head| head.seq),
        Some(2)
    );

    let seed = words::seed(&words);
    let branch = terminal_sibling(a.events(&did).await.unwrap(), &seed);
    let host = ViaExecutor::new(ForkedOff {
        inner: a.rpc(),
        branch,
    });

    let refused = refresh_master(&host, &vault, &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { served: 1, used: 2 })),
        "{refused:?}"
    );
    assert_eq!(vault.master_index(&scid).unwrap(), Some(2));

    let staged = words::master_key(&seed, 3).unwrap();
    vault
        .stage_master(
            &scid,
            3,
            ad4m_identity_client::Secret::new(staged.to_bytes()),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    let refused = refresh_master(&host, &vault, &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { served: 1, used: 2 })),
        "{refused:?}"
    );
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(3));
    assert_eq!(vault.master_index(&scid).unwrap(), Some(2));
}

/// The log of `events` up to its first rotation, then a sibling of the next one that master #1
/// signs and that ends the identity.
fn terminal_sibling(events: Vec<Event>, seed: &words::Seed) -> Vec<Event> {
    let mut branch = events[..1].to_vec();
    let chain = ad4m_identity_core::fold(&branch).unwrap();
    let (_, salt) = words::next_commitment(seed, 1).unwrap();
    let master = words::master_key(seed, 1).unwrap();
    branch.push(build::rotate(&chain, &master, &salt, None, &[]).unwrap());
    assert!(ad4m_identity_core::fold(&branch).unwrap().state().ended);
    branch
}

/// A device that took the master key and never used it still holds the head it took the key at:
/// a take notes it, so a refresh served the terminal sibling destroys nothing. A take served that
/// sibling keeps nothing and notes nothing, so the honest log still serves the next one.
#[tokio::test]
async fn a_device_that_only_took_the_key_keeps_it_against_a_terminal_sibling() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 207).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[207; 16]);
    for _ in 0..2 {
        rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
            .await
            .unwrap();
    }
    let desktop = entry("Desk", DeviceKind::DesktopApp);
    let d2 = link_app(&a, &vault, &did, &desk, desktop, true).await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap()
        .record
        .unwrap();
    let seed = words::seed(&words);
    let events = a.events(&did).await.unwrap();
    let head = ad4m_identity_core::fold(&events).unwrap().head().clone();
    let host = ViaExecutor::new(ForkedOff {
        inner: desk.rpc(),
        branch: terminal_sibling(events, &seed),
    });

    // A vault that marked a later head (another app of this computer used the key there) takes
    // nothing on this log.
    let ahead = MemoryVault::new();
    let later = Head {
        seq: head.seq + 1,
        hash: head.hash.clone(),
    };
    assert!(ahead.mark_head_used(&scid, &later, &|_| true).unwrap());
    let refused = take_master(&desk, &ahead, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(ahead.master_index(&scid).unwrap(), None);

    let desk_vault = MemoryVault::new();
    let refused = take_master(&host, &desk_vault, &OsRandom).await;
    assert!(matches!(refused, Err(ClientError::Inbox(_))), "{refused:?}");
    assert_eq!(desk_vault.master_index(&scid).unwrap(), None);
    assert_eq!(desk_vault.head_used(&scid).unwrap(), None);

    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    taken.record.unwrap();
    assert!(desk_vault.unlocks().is_empty());
    assert_eq!(desk_vault.head_used(&scid).unwrap(), Some(head.clone()));

    let staged = words::master_key(&seed, 3).unwrap();
    desk_vault
        .stage_master(
            &scid,
            3,
            ad4m_identity_client::Secret::new(staged.to_bytes()),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    let refused = refresh_master(&host, &desk_vault, &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { served: 1, used }) if used == head.seq),
        "{refused:?}"
    );
    assert_eq!(desk_vault.staged_index(&scid).unwrap(), Some(3));
    assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(2));
}

/// Lal's review at 42de52d10, closed: a refresh promotes a key staged at the log's current
/// master (#1) while the vault already keeps a newer one (#2, installed by another app's
/// later rotation while this app's log read was stale). The older staged key must never
/// replace the newer kept one, and the promoted index reported and written to the record is
/// the index the vault keeps.
#[tokio::test]
async fn a_promote_never_replaces_a_newer_kept_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 59).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[59; 16]);
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));

    // Another app sharing the vault keeps a later master's key while this app's log is still
    // at #1; this app still holds its rotation's key staged at the current index.
    let key2 = words::master_key(&words::seed(&words), 2).unwrap();
    vault
        .store_master(&scid, 2, ad4m_identity_client::Secret::new(key2.to_bytes()))
        .unwrap();
    let key1 = words::master_key(&words::seed(&words), 1).unwrap();
    vault
        .stage_master(
            &scid,
            1,
            ad4m_identity_client::Secret::new(key1.to_bytes()),
            &StageToken::new(&OsRandom),
        )
        .unwrap();

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Promoted { index, record } = refreshed else {
        panic!("expected the promotion, got {refreshed:?}")
    };
    assert_eq!(index, 2, "the index the vault keeps is reported");
    record.unwrap();
    assert_eq!(
        vault.master_index(&scid).unwrap(),
        Some(2),
        "the newer kept key survives the older key's promotion"
    );
    // #2 is the other app's acquisition: the promote kept nothing of its own, so it writes no
    // receipt and its mark leaves d1 as the record had it, never `true` for #2.
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].master_index,
        Some(1),
        "the promote does not claim another app's key"
    );
    assert_eq!(vault.custody_note(&scid, "d1").unwrap(), None);
}

/// A store can serve back an older version with a receipt that still verifies: the read keeps
/// the highest version seen per identity in the vault and refuses a lower one, until the
/// caller resets the mark.
#[tokio::test]
async fn a_store_serving_back_an_older_record_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 27).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let served_v1 = a.rpc().call("identity.record", json!({})).await.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, 2);
    record::write(
        &a,
        &vault,
        &did,
        &[Change::Rename {
            key_id: d2.clone(),
            name: "Studio".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();

    *a.fake().serve_record.borrow_mut() = Some(served_v1);
    let refused = record::read(&a, &vault, &did).await;
    assert!(
        matches!(
            refused,
            Err(ClientError::ServedRecordVersion { served: 2, seen: 3 })
        ),
        "{refused:?}"
    );
    vault.record_seen_reset(&scid).unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, 2);
}

/// The read by the recovery words holds the same high-water mark as the device's read: an
/// older version, and a record that went missing, are refused and not shown.
#[tokio::test]
async fn a_restore_refuses_a_rolled_back_record() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 28).await;
    let words = words::from_entropy(&[28; 16]);
    let served_v1 = a.rpc().call("identity.record", json!({})).await.unwrap();
    record::write(
        &a,
        &vault,
        &did,
        &[Change::Rename {
            key_id: "d1".into(),
            name: "Studio".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(flow.record_error().is_none(), "{:?}", flow.record_error());

    for (served, version) in [(served_v1, 1), (Value::Null, 0)] {
        *new.fake().serve_record.borrow_mut() = Some(served);
        let flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert!(
            matches!(
                flow.record_error(),
                Some(ClientError::ServedRecordVersion { served, seen: 2 }) if *served == version
            ),
            "{:?}",
            flow.record_error()
        );
    }
}

/// A version a device wrote before its revocation still opens for the revoke flow's own
/// write: the store's receipt names the seq the write was accepted at, where the writer was
/// valid. The write after the publish builds on it, so what the revoked device wrote last
/// survives; only its own entry and pending revocation go.
#[tokio::test]
async fn what_the_revoked_device_wrote_last_survives_the_revokes_record_write() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 28).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = claim(&b, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    flow.confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .unwrap();
    join(&b, &claimed_b["offerId"]).await;
    let d2 = key_id_of(&a, &did, &b.fake().device_key())
        .await
        .unwrap()
        .unwrap();
    let before = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let d1_fact = before.record.devices["d1"].holder_fact.clone();
    assert!(d1_fact.is_some(), "d1 said it holds the master");
    // d2's last write lists d1's executor under a new name.
    record::write(
        &b,
        &vault,
        &did,
        &[Change::Device {
            key_id: "d1".into(),
            entry: entry("Holder rig", DeviceKind::Server),
        }],
        &OsRandom,
    )
    .await
    .unwrap();

    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    revoked.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"],
        DeviceEntry {
            holder_fact: d1_fact,
            ..entry("Holder rig", DeviceKind::Server)
        },
        "d2's last write survives the record write over it, which keeps d1's own holder fact"
    );
    assert!(!opened.record.devices.contains_key(&d2));
}

/// Review coasys/ad4m#1649 at 25aecbb57 (Lal's P2): `retry_pushes` reads the listed devices
/// once, then writes a missing device's entry with a plain `record::write`, which replaces the
/// entry whole on the newest version. A device whose entry landed in between, holding the key
/// (`holdsMaster: true`), is overwritten with the generic `"no"` entry, and the push that
/// follows marks it `"offered"`. The entry write must be insert-if-absent, checked on every
/// attempt. Fails at 25aecbb57.
#[tokio::test]
async fn a_retry_does_not_overwrite_an_entry_that_landed_holding_the_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 24).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_desk = desk
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    // The entry write and its fallback both fail: no entry, the push waits on the retry list.
    a.fake().refuse_record_puts.set(2);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert!(linked.record.is_err(), "{:?}", linked.record);
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
    join(&desk, &claimed_desk["offerId"]).await;

    // Between the retry's look at the record (empty) and its entry write, the desk's entry
    // lands, holding the master key (as after another retry's push and the desk's take).
    let lands = EntryLandsBetween {
        inner: a.rpc(),
        a: &a,
        did: &did,
        key_id: &linked.key_id,
        reads: Cell::new(0),
    };
    let racing = ViaExecutor::new(lands);
    let retried = retry_pushes(&racing, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(retried.pushes.len(), 1, "{:?}", retried.pushes);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let listed = &opened.record.devices[&linked.key_id];
    assert_eq!(
        (listed.name.as_str(), listed.holds_master),
        ("Desk", HoldsMaster::Yes),
        "the retry overwrote the entry that landed holding the master key"
    );
}

/// Forwards to `inner`; on the second `identity.record` read (the entry write's own read
/// inside the retry) it first has `a` write the desk's entry as holding the master key (the
/// desk's own device cannot open the record yet: its key is not in `wrapped`).
struct EntryLandsBetween<'a> {
    inner: &'a Adapted,
    a: &'a Custody,
    did: &'a str,
    key_id: &'a str,
    reads: Cell<usize>,
}

#[async_trait(?Send)]
impl ExecutorRpc for EntryLandsBetween<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.record" {
            let n = self.reads.get() + 1;
            self.reads.set(n);
            if n == 2 {
                record::write(
                    self.a,
                    &MemoryVault::new(),
                    self.did,
                    &[Change::Device {
                        key_id: self.key_id.to_string(),
                        entry: DeviceEntry {
                            holds_master: HoldsMaster::Yes,
                            ..entry("Desk", DeviceKind::DesktopApp)
                        },
                    }],
                    &OsRandom,
                )
                .await
                .unwrap();
            }
        }
        self.inner.call(method, params).await
    }
}

/// Review coasys/ad4m#1649 at 25aecbb57 (Lal's P2): `read_at` answers `Ok(None)` for a
/// missing record before it looks at the high-water mark, so a store that answers "missing"
/// after this client read version 2 hides what it read (holders, pending revocations) instead
/// of failing as a rollback. Absence is version 0, under any version seen. Fails at 25aecbb57.
#[tokio::test]
async fn a_store_answering_no_record_after_a_version_was_read_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 27).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    record::write(
        &a,
        &vault,
        &did,
        &[Change::Rename {
            key_id: d2,
            name: "Studio".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();

    *a.fake().serve_record.borrow_mut() = Some(Value::Null);
    let refused = record::read(&a, &vault, &did).await;
    assert!(
        matches!(
            refused,
            Err(ClientError::ServedRecordVersion { served: 0, seen: 3 })
        ),
        "a missing record after version 3 was read: {refused:?}"
    );
    // A reset says the caller means it: then "no record" is an answer again.
    vault.record_seen_reset(&scid).unwrap();
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());
}

/// Review coasys/ad4m#1649 at d9b5f4a28: the entry write before the push fails (a transient
/// store error). The master key must not go: a device that took it would mark an entry that
/// does not exist (a silent no-op), and the fallback would then write the entry as
/// `"offered"`, so the holder reads "offered" with an empty inbox. The push waits on the retry
/// list instead. Fails at d9b5f4a28: the key is pushed although the entry write failed.
#[tokio::test]
async fn a_failed_entry_write_holds_the_master_key_back() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 24).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_desk = desk
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    // The entry write, the first `recordPut` of this confirm, fails before the store.
    a.fake().refuse_record_put.set(true);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert!(
        !matches!(&linked.master, Some(Ok(_))),
        "the master key was pushed although the entry write failed: {:?}",
        linked.master
    );
    join(&desk, &claimed_desk["offerId"]).await;
    let waiting = take_master(&desk, &MemoryVault::new(), &OsRandom)
        .await
        .unwrap();
    assert!(
        waiting.is_none(),
        "a master key waits in the device's inbox although the entry write failed"
    );
    if let Some(opened) = record::read(&a, &vault, &did).await.unwrap() {
        assert_ne!(
            opened
                .record
                .devices
                .get(&linked.key_id)
                .map(|e| e.holds_master),
            Some(HoldsMaster::Offered),
            "the entry says offered for a key that was never sent"
        );
    }
    // The push waits for `retry_pushes`.
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
}

/// The holder's executor, which reads the record as each `identity.inboxPut` goes out and keeps
/// in `puts` the device it goes to and whether the record listed that device.
struct ReadsAtPush<'a> {
    inner: &'a Custody,
    vault: &'a MemoryVault,
    did: &'a str,
    puts: RefCell<Vec<(String, bool)>>,
}

impl<'a> ReadsAtPush<'a> {
    fn new(inner: &'a Custody, vault: &'a MemoryVault, did: &'a str) -> Self {
        ReadsAtPush {
            inner,
            vault,
            did,
            puts: RefCell::new(Vec::new()),
        }
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for ReadsAtPush<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.inboxPut" {
            let key_id = params["address"]["keyId"].as_str().unwrap().to_string();
            let opened = record::read(self.inner, self.vault, self.did)
                .await
                .unwrap();
            let listed = opened.is_some_and(|o| o.record.devices.contains_key(&key_id));
            self.puts.borrow_mut().push((key_id, listed));
        }
        self.inner.rpc().call(method, params).await
    }
}

/// Review coasys/ad4m#1649 (Lal, P3): a double failure in one outage — the entry write before
/// the push and the confirm's fallback both fail — leaves a pending push whose device the
/// record does not list. The retry must write the entry before the key goes again: without it
/// the device takes the key, and its `holdsMaster: true` write is refused for naming
/// a device the record does not list, so the key is held with no entry. Here the retry writes
/// the entry, pushes, and the device ends `Yes`.
#[tokio::test]
async fn a_retried_push_writes_the_devices_entry_before_the_key_goes() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 25).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_desk = desk
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    // Both writes of the entry fail: the one before the push and the confirm's fallback.
    a.fake().refuse_record_puts.set(2);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert!(
        matches!(&linked.master, Some(Err(ClientError::Step(_)))),
        "{:?}",
        linked.master
    );
    assert!(linked.record.is_err());
    let key_id = linked.key_id.clone();
    let pending = PendingPush {
        scid: scid.clone(),
        key_id: key_id.clone(),
    };
    assert_eq!(vault.pending_pushes().unwrap(), vec![pending]);
    join(&desk, &claimed_desk["offerId"]).await;

    // With the store back the retry writes the entry, then pushes; the device takes the key
    // and marks the entry the retry wrote `Yes`.
    let holder = ViaExecutor::new(ReadsAtPush::new(&a, &vault, &did));
    let retried = retry_pushes(&holder, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    // The entry was there to read when the key went.
    assert_eq!(*holder.rpc().puts.borrow(), vec![(key_id.clone(), true)]);
    assert_eq!(retried.pushes.len(), 1);
    assert!(retried.pushes[0].1.is_ok(), "{:?}", retried.pushes);
    assert!(matches!(retried.record, Some(Ok(_))));
    assert!(vault.pending_pushes().unwrap().is_empty());
    let desk_vault = MemoryVault::new();
    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    taken.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&key_id].holds_master,
        HoldsMaster::Yes
    );
}

/// The same outage over two pending pushes: one device whose entry landed and one whose it
/// never did, and the retry's entry write for it fails too. The entry-less device stays on
/// the retry list; the other's push goes and is marked `"offered"`: one cannot block the rest.
#[tokio::test]
async fn a_retry_batch_with_an_entry_less_device_still_marks_the_others() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let laptop = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 26).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    // The laptop links to keep the master key, but both writes of its entry fail.
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    laptop
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    a.fake().refuse_record_puts.set(2);
    let linked = flow
        .confirm(&claimed, entry("Laptop", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    let d3 = linked.key_id.clone();
    vault
        .keep_push(&PendingPush {
            scid: scid.clone(),
            key_id: d2.clone(),
        })
        .unwrap();

    // The retry's entry write for the laptop fails too: its push is skipped and stays on the
    // retry list; the desk's push goes and is marked.
    a.fake().refuse_record_puts.set(1);
    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(retried.pushes.len(), 2, "{:?}", retried.pushes);
    assert_eq!(retried.pushes[0].0, d3);
    assert!(retried.pushes[0].1.is_err(), "{:?}", retried.pushes);
    assert_eq!(retried.pushes[1].0, d2);
    assert!(retried.pushes[1].1.is_ok(), "{:?}", retried.pushes);
    assert_eq!(
        vault.pending_pushes().unwrap(),
        vec![PendingPush {
            scid,
            key_id: d3.clone()
        }]
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
    assert!(!opened.record.devices.contains_key(&d3));
}

/// Lal's P2-1 at 8f8a46e56, end to end. A rotation lands and its flow is cut off before the
/// master-signed rewrite of the record (the record still carries master #0's attestation of
/// the recovery key). An ordinary device write is refused (`RecoveryNeedsReattest`) rather
/// than seal the record without the recovery key — which the store refuses too — and the
/// refresh that promotes the staged master makes the re-attesting write, so the words on a
/// fresh executor open the record.
#[tokio::test]
async fn a_device_write_after_a_rotation_keeps_the_words_access_to_the_record() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 57).await;
    let words = words::from_entropy(&[57; 16]);

    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "the rotation landed");

    // The next ordinary device write is refused: it would seal the record without the
    // recovery key, so the record waits for the new master to re-attest it.
    let refused = record::write(
        &a,
        &vault,
        &did,
        &[Change::Rename {
            key_id: "d1".into(),
            name: "Desk".into(),
        }],
        &OsRandom,
    )
    .await;
    assert!(
        matches!(refused, Err(ClientError::RecoveryNeedsReattest)),
        "{refused:?}"
    );

    // The next custody read finishes the rotation on this device: the promote's
    // master-signed write re-attests the recovery key with master #1.
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Promoted { index, record } = refreshed else {
        panic!("expected the staged master #1 promoted: {refreshed:?}")
    };
    assert_eq!(index, 1);
    record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let recovery = opened
        .recovery
        .as_ref()
        .expect("the record's recovery key counts again after the re-attestation");
    assert_eq!(recovery.attestation.key_id, "m1");

    // The computer is lost; the words on a fresh executor.
    let new = custody(&store, 4);
    let new_vault = MemoryVault::new();
    let flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        flow.record_error().is_none(),
        "the words cannot open the record after the device write: {:?}",
        flow.record_error()
    );
    assert!(
        !flow.devices().is_empty() && flow.devices().iter().any(|d| d.name.is_some()),
        "the restore lists the devices by their recorded names: {:?}",
        flow.devices()
    );
}

/// A desk (`b`, linked as `d2` with master #0) whose inbox holds master #1 while the record's
/// recovery pair still waits for that master: a rotation landed, its flow was cut off before
/// the re-attesting write, and the rotating device pushed the new key.
struct WaitingMaster {
    a: Custody,
    b: Custody,
    b_vault: MemoryVault,
    did: String,
    d2: String,
    words: words::Words,
}

async fn master_pushed_while_the_record_waits(store: &Arc<TestStore>) -> WaitingMaster {
    let a = custody(store, 1);
    let b = custody(store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 62).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let words = words::from_entropy(&[62; 16]);

    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "the rotation landed");

    // The vault promotes the staged master #1 (as a custody read on the lost computer
    // would), and the last thing it does is push #1 to the desk: the push lands, the
    // offered-marking write is refused.
    vault.promote_master(&scid, 1).unwrap();
    let sent = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(sent.record, Err(ClientError::RecoveryNeedsReattest)),
        "{:?}",
        sent.record
    );
    WaitingMaster {
        a,
        b,
        b_vault,
        did,
        d2,
        words,
    }
}

/// Lal's P2-1, the take's side. A rotation lands, its flow is cut off before the record's
/// re-attestation, and the rotating device is lost. Another device takes the new master its
/// pusher sent while the record was still stale: the key is stored and the message kept
/// while the take's own record write is refused, the take answers the marking owed
/// (`record_pending`), the device re-attests the recovery key with the master it now holds,
/// the next take marks again and acknowledges, and the words still open the record.
#[tokio::test]
async fn a_take_while_the_record_waits_for_reattestation_keeps_the_key() {
    let store = TestStore::new();
    let WaitingMaster {
        a: _a,
        b,
        b_vault,
        did,
        d2,
        words,
    } = master_pushed_while_the_record_waits(&store).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();

    // The desk takes the key: stored though the record write is refused, the message kept.
    let taken = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the pushed master key waits in the inbox");
    assert!(taken.record_pending, "{taken:?}");
    assert!(
        matches!(taken.record, Err(ClientError::RecoveryNeedsReattest)),
        "{:?}",
        taken.record
    );
    assert_eq!(taken.index, 1);
    assert_eq!(b_vault.master_index(&scid).unwrap(), Some(1));
    assert!(taken.ack.is_none(), "{:?}", taken.ack);
    let again = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the message stayed");
    assert!(
        again.record_pending && again.ack.is_none(),
        "the mark is still owed: {again:?}"
    );

    // The desk re-attests with the master it now holds and lands the mark; the record
    // names it holding #1.
    complete_pending_mark(&b, &b_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.recovery.as_ref().unwrap().attestation.key_id, "m1");
    let entry_b = &opened.record.devices[&d2];
    assert_eq!(
        (entry_b.holds_master, entry_b.master_index),
        (HoldsMaster::Yes, Some(1))
    );

    // The next take finds the mark landed: it writes it again and acknowledges.
    let writes = b.fake().record_puts.get();
    let last = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the message stayed");
    assert!(matches!(last.ack, Some(Ok(()))), "{:?}", last.ack);
    assert_eq!(b.fake().record_puts.get(), writes + 1);
    assert!(take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());

    // The words still open the record on a fresh executor.
    let new = custody(&store, 3);
    let new_vault = MemoryVault::new();
    let flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        flow.record_error().is_none(),
        "the words cannot open the record: {:?}",
        flow.record_error()
    );
    assert!(flow.devices().iter().any(|d| d.name.is_some()));
}

/// A device that took a master key while the record waited for re-attestation, its mark
/// still owed: `a` created the identity and rotated to master #1, cut off before the record's
/// re-attestation, then pushed #1 to `b` (the desk, `d2`), which took it with
/// `record_pending`. The message the take kept then left the inbox ([`drop_inbox`]), so only
/// the desk's custody note recalls the mark.
struct PendingTake {
    a: Custody,
    vault: MemoryVault,
    b: Custody,
    b_vault: MemoryVault,
    did: String,
    d2: String,
    scid: String,
}

async fn pending_take(seed: u8) -> PendingTake {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, seed).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let words = words::from_entropy(&[seed; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    vault.promote_master(&scid, 1).unwrap();
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let taken = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the pushed master key waits in the inbox");
    assert!(taken.record_pending, "{taken:?}");
    assert_eq!(b_vault.master_index(&scid).unwrap(), Some(1));
    drop_inbox(&b).await;
    PendingTake {
        a,
        vault,
        b,
        b_vault,
        did,
        d2,
        scid,
    }
}

impl PendingTake {
    /// Whether the record marks the desk holding master #1 and its recovery key is attested by
    /// master #1, as `b` reads it.
    async fn marked(&self) -> (Option<(HoldsMaster, Option<u32>)>, Option<String>) {
        let opened = record::read(&self.b, &self.b_vault, &self.did)
            .await
            .unwrap()
            .unwrap();
        (
            opened
                .record
                .devices
                .get(&self.d2)
                .map(|e| (e.holds_master, e.master_index)),
            opened.recovery.map(|r| r.attestation.key_id),
        )
    }
}

/// `inner`, whose `MasterUse::Record` unlocks are cancelled while `cancel` is set: the person
/// dismissed the prompt.
struct CancelRecordUnlock<'v> {
    inner: &'v MemoryVault,
    cancel: std::sync::atomic::AtomicBool,
}

impl Vault for CancelRecordUnlock<'_> {
    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.inner.head_used(scid)
    }
    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.mark_head_used(scid, head, holds)
    }
    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_publish(event, replaces)
    }
    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_publish(scid)
    }
    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.publish_done(scid, done)
    }
    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_publish_refused(scid, refused)
    }
    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.publish_refused(scid, place)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.inner.store_master(scid, index, secret)
    }
    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.inner.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keeps_master(scid)
    }
    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.stage_master(scid, index, secret, owner)
    }
    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.inner.staged_index(scid)
    }
    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        self.inner.promote_master(scid, index)
    }
    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.discard_staged(scid, index, owner)
    }
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_holder_fact(fact, epoch)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.inner.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.reserve_removal(scid)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        self.inner.forget_master_at(scid, epoch)
    }
    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        if why == MasterUse::Record && self.cancel.load(std::sync::atomic::Ordering::SeqCst) {
            return Err(ad4m_identity_client::VaultError::Cancelled);
        }
        self.inner.unlock(scid, why, now)
    }
    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.store_pending_incept(incept)
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_incepts()
    }
    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.incept_published(scid)
    }
    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.keep_push(push)
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.inner.pending_pushes()
    }
    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.push_done(push)
    }
    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.inner.record_seen(scid)
    }
    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_record_seen(scid, seen)
    }
    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.inner.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.inner.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.swap_custody_note(scid, key_id, expected, note)
    }
}

/// The take's owed mark: the completion's unlock is cancelled, so the
/// mark stays owed with nothing in memory or in the inbox to recall it — only the desk's
/// `MarkOwed` custody note, written before the store. The next `refresh_master` makes the mark
/// from that note and clears it: the record lists the desk holding #1 and its recovery key is
/// attested by master #1 again.
#[tokio::test]
async fn a_cancelled_completion_of_a_pending_take_is_repaired_by_the_next_refresh() {
    let w = pending_take(91).await;
    let cancelling = CancelRecordUnlock {
        inner: &w.b_vault,
        cancel: std::sync::atomic::AtomicBool::new(true),
    };
    let cancelled = complete_pending_mark(&w.b, &cancelling, &w.did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            cancelled,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Cancelled
            ))
        ),
        "{cancelled:?}"
    );
    assert_eq!(w.marked().await, (Some((HoldsMaster::No, None)), None));
    assert!(
        matches!(
            note_of(&w.b_vault, &w.scid, &w.d2),
            Some(CustodyNote::MarkOwed { index: 1, .. })
        ),
        "a cancelled completion keeps the note"
    );

    // The prompt is cancelled again on a refresh: the repair fails with the cancel and stays
    // owed.
    let refreshed = refresh_master(&w.b, &cancelling, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        index: 1,
        record: Err(e),
    } = refreshed
    else {
        panic!("expected the owed mark tried and cancelled: {refreshed:?}")
    };
    assert!(
        matches!(
            e,
            ClientError::Vault(ad4m_identity_client::VaultError::Cancelled)
        ),
        "{e:?}"
    );

    // The person approves this time: the mark lands, re-attesting the recovery key.
    cancelling
        .cancel
        .store(false, std::sync::atomic::Ordering::SeqCst);
    let refreshed = refresh_master(&w.b, &cancelling, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        index: 1,
        record: Ok(_),
    } = refreshed
    else {
        panic!("expected the owed mark repaired: {refreshed:?}")
    };
    assert_eq!(
        w.marked().await,
        (Some((HoldsMaster::Yes, Some(1))), Some("m1".to_string()))
    );

    assert_eq!(note_of(&w.b_vault, &w.scid, &w.d2), None, "the note is met");

    // Once repaired, the holder is current again, without another write or prompt.
    let puts = w.b.fake().record_puts.get();
    let unlocks = w.b_vault.unlocks().len();
    let refreshed = refresh_master(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(w.b.fake().record_puts.get(), puts);
    assert_eq!(w.b_vault.unlocks().len(), unlocks);
}

/// The completion's record put fails once (the store is down); the note stays. The next
/// refresh repairs the mark from it and clears it.
#[tokio::test]
async fn a_failed_put_of_a_pending_take_is_repaired_by_the_next_refresh() {
    let w = pending_take(92).await;
    w.b.fake().refuse_record_puts.set(1);
    let failed = complete_pending_mark(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(failed, Err(ClientError::Rpc(RpcError { code: 503, .. }))),
        "{failed:?}"
    );
    assert_eq!(w.marked().await, (Some((HoldsMaster::No, None)), None));

    let refreshed = refresh_master(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        index: 1,
        record: Ok(_),
    } = refreshed
    else {
        panic!("expected the owed mark repaired: {refreshed:?}")
    };
    assert_eq!(
        w.marked().await,
        (Some((HoldsMaster::Yes, Some(1))), Some("m1".to_string()))
    );
    assert_eq!(note_of(&w.b_vault, &w.scid, &w.d2), None);
}

/// The refresh's repair signs with the master too: on a log below the head the vault used the
/// key at, it is refused before the prompt, and the mark stays owed.
#[tokio::test]
async fn a_repair_on_a_log_below_the_vaults_last_seq_prompts_for_nothing() {
    let w = pending_take(94).await;
    let used = Head {
        seq: 1_000,
        hash: hash_bytes(b"a later head"),
    };
    w.b_vault.mark_head_used(&w.scid, &used, &|_| true).unwrap();
    let unlocks = w.b_vault.unlocks();

    let refreshed = refresh_master(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(
            refreshed,
            Refreshed::Repaired {
                index: 1,
                record: Err(ClientError::ServedLog { used: 1_000, .. }),
            }
        ),
        "{refreshed:?}"
    );
    assert_eq!(w.b_vault.unlocks(), unlocks);
    assert!(
        matches!(
            note_of(&w.b_vault, &w.scid, &w.d2),
            Some(CustodyNote::MarkOwed { index: 1, .. })
        ),
        "the mark stays owed"
    );
}

/// (c): the restart shape. The app stops after the take and before any completion: the
/// `Taken` is gone, the inbox message has left the inbox, and the vault keeps #1 and the desk's
/// `MarkOwed` note (the vault is what survives a restart). The first refresh after the restart
/// repairs the mark from that note and clears it.
#[tokio::test]
async fn a_restart_after_a_pending_take_is_repaired_by_the_first_refresh() {
    let w = pending_take(93).await;
    assert!(
        take_master(&w.b, &w.b_vault, &OsRandom)
            .await
            .unwrap()
            .is_none(),
        "no inbox message is left to recall the owed mark"
    );
    assert!(matches!(
        note_of(&w.b_vault, &w.scid, &w.d2),
        Some(CustodyNote::MarkOwed { index: 1, .. })
    ));
    let unlocks = w.b_vault.unlocks().len();

    let refreshed = refresh_master(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        index: 1,
        record: Ok(_),
    } = refreshed
    else {
        panic!("expected the owed mark repaired: {refreshed:?}")
    };
    assert_eq!(
        w.marked().await,
        (Some((HoldsMaster::Yes, Some(1))), Some("m1".to_string()))
    );
    assert_eq!(note_of(&w.b_vault, &w.scid, &w.d2), None);
    // The stale recovery pair needs the master: one record unlock.
    assert_eq!(&w.b_vault.unlocks()[unlocks..], &[MasterUse::Record]);
    // And the repaired holder now counts as another copy: the creator may remove its own.
    let removed = remove_master(&w.a, &w.vault, &w.did, &OsRandom).await;
    assert!(removed.is_ok(), "{removed:?}");
    assert_eq!(w.vault.master_index(&w.scid).unwrap(), None);
}

/// A take whose own `holdsMaster` write failed for a passing reason (the store down), with
/// the record's recovery pair current: no completion was ever owed by `record_pending`, but
/// the note was. With the message gone from the inbox, the next refresh lands the mark from
/// the note as the device, without a prompt.
#[tokio::test]
async fn a_take_whose_mark_failed_is_marked_by_the_next_refresh_without_a_prompt() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 94).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap()
        .record
        .unwrap();
    b.fake().refuse_record_puts.set(1);
    let taken = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the pushed master key waits in the inbox");
    assert!(taken.record.is_err() && !taken.record_pending, "{taken:?}");
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    assert!(matches!(
        note_of(&b_vault, &scid, &d2),
        Some(CustodyNote::MarkOwed { index: 0, .. })
    ));

    // The message the take kept then leaves the inbox: only the note recalls the mark.
    drop_inbox(&b).await;

    let refreshed = refresh_master(&b, &b_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        index: 0,
        record: Ok(_),
    } = refreshed
    else {
        panic!("expected the owed mark repaired: {refreshed:?}")
    };
    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    let desk = &opened.record.devices[&d2];
    assert_eq!(
        (desk.holds_master, desk.master_index),
        (HoldsMaster::Yes, Some(0))
    );
    assert!(b_vault.unlocks().is_empty(), "{:?}", b_vault.unlocks());
    assert_eq!(note_of(&b_vault, &scid, &d2), None);
}

/// A device that holds in one vault and takes the same master again into another one writes the
/// entry, so that the record and the device's holder fact name the new vault.
#[tokio::test]
async fn a_take_into_another_vault_writes_the_record_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let first = MemoryVault::new();
    let second = MemoryVault::new();
    let did = create(&a, &vault, 96).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    for b_vault in [&first, &second] {
        // The second send finds the device listed as holding already, which its own record
        // write reports; the key goes to the inbox either way.
        send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let taken = take_master(&b, b_vault, &OsRandom)
            .await
            .unwrap()
            .expect("the pushed master key waits in the inbox");
        taken.record.unwrap();
        let opened = record::read(&b, b_vault, &did).await.unwrap().unwrap();
        assert_eq!(
            opened.record.devices[&d2].vault,
            Some(b_vault.vault_id(&scid).unwrap())
        );
    }
    assert_ne!(
        first.vault_id(&scid).unwrap(),
        second.vault_id(&scid).unwrap()
    );
}

/// The public `hold_mark` meets a failed take's owed mark itself: it marks the device
/// holding from the receipt and clears the custody note, as the take would have.
#[tokio::test]
async fn a_mark_that_meets_a_receipt_clears_the_custody_note() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 95).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap()
        .record
        .unwrap();
    b.fake().refuse_record_puts.set(1);
    let taken = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the pushed master key waits in the inbox");
    assert!(taken.record.is_err(), "{taken:?}");
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    assert!(note_of(&b_vault, &scid, &d2).is_some(), "the mark is owed");

    let version = hold_mark(&b, &b_vault, &did, &record::Reader::Executor, &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, version);
    let desk = &opened.record.devices[&d2];
    assert_eq!(
        (desk.holds_master, desk.master_index),
        (HoldsMaster::Yes, Some(0))
    );
    assert_eq!(note_of(&b_vault, &scid, &d2), None);
    assert!(b_vault.unlocks().is_empty(), "{:?}", b_vault.unlocks());
}

/// (d) and (e): a holder the record already marks stays `Current` with no record write and no
/// prompt; a device that keeps no master key never writes the mark nor unlocks.
#[tokio::test]
async fn a_marked_holder_and_a_device_without_the_master_make_no_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 95).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let creator = &opened.record.devices[&a.status().await.unwrap().key_id.unwrap()];
    assert_eq!(
        (creator.holds_master, creator.master_index),
        (HoldsMaster::Yes, Some(0))
    );

    let puts = a.fake().record_puts.get();
    let unlocks = vault.unlocks();
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(a.fake().record_puts.get(), puts);
    assert_eq!(vault.unlocks(), unlocks);

    let refreshed = refresh_master(&b, &b_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Unknown), "{refreshed:?}");
    assert_eq!(b.fake().record_puts.get(), 0);
    assert!(b_vault.unlocks().is_empty());
    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::No);
}

/// Takes every message out of the device's joined inbox, as the store does when one expires:
/// no message is left to bring a take back.
async fn drop_inbox(e: &Custody) {
    let waiting = e
        .rpc()
        .call("identity.inboxSealed", json!({}))
        .await
        .unwrap();
    for message in waiting.as_array().unwrap() {
        e.rpc()
            .call("identity.inboxAck", json!({ "id": message["id"] }))
            .await
            .unwrap();
    }
}

/// This device's custody note for `scid` in `vault`.
fn note_of(vault: &dyn Vault, scid: &str, key_id: &str) -> Option<CustodyNote> {
    vault.custody_note(scid, key_id).unwrap()
}

/// B's take stores #1, but its mark is refused while the
/// recovery pair is stale, its completion never runs, and the message leaves the inbox. A then re-attests with #1:
/// the pair is current, and B's entry still says `false`, so nothing in the record says B owes
/// a mark. B's custody note does: B's next refresh enrols B as the device (no prompt) and clears
/// the note.
#[tokio::test]
async fn a_failed_take_is_enrolled_by_its_refresh_after_another_device_reattested() {
    let w = pending_take(96).await;
    assert!(
        matches!(
            note_of(&w.b_vault, &w.scid, &w.d2),
            Some(CustodyNote::MarkOwed { index: 1, .. })
        ),
        "the take noted its mark owed"
    );
    reattest_recovery(&w.a, &w.vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        w.marked().await,
        (Some((HoldsMaster::No, None)), Some("m1".to_string())),
        "the pair is current again and B's entry does not say it holds #1"
    );

    let unlocks = w.b_vault.unlocks().len();
    let refreshed = refresh_master(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired {
        index: 1,
        record: Ok(_),
    } = refreshed
    else {
        panic!("expected B enrolled from its note: {refreshed:?}")
    };
    assert_eq!(
        w.marked().await,
        (Some((HoldsMaster::Yes, Some(1))), Some("m1".to_string()))
    );
    assert_eq!(
        w.b_vault.unlocks().len(),
        unlocks,
        "a device write needs no prompt"
    );
    assert_eq!(note_of(&w.b_vault, &w.scid, &w.d2), None, "the note is met");
}

/// Two apps share one vault on a computer: A (`d1`, the
/// creator) and B (`d2`); a third app keeps #0 on a vault of its own. B took #0 and then
/// removed it (its note says released; the shared
/// vault forgot the key). A rotates to #1 with the words; its hand-over write fails, so the
/// record's recovery pair is stale and the shared vault keeps #1. B's refresh finds the vault
/// keeping the current master and the pair stale: it must not re-mark B (nor prompt). A's own
/// refresh enrols A from A's note.
#[tokio::test]
async fn a_released_app_on_a_shared_vault_is_not_marked_by_the_stale_pair() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 97).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &shared,
        &did,
        &b,
        entry("Other app", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &*shared, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let taken = take_master(&b, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("#0 waits in B's inbox");
    taken.record.as_ref().unwrap();
    // A copy on a vault of its own: the shared vault is not the only copy, so B may remove it.
    let c = custody(&store, 3);
    let c_vault = MemoryVault::new();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    remove_master(&b, &SharedVault(shared.clone()), &did, &OsRandom)
        .await
        .unwrap();
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    assert!(matches!(
        note_of(&*shared, &scid, &d2),
        Some(CustodyNote::Released { .. })
    ));

    let words = words::from_entropy(&[97; 16]);
    a.fake().refuse_record_puts.set(1);
    let rotated = rotate(
        &a,
        &SharedVault(shared.clone()),
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(rotated.record.is_err(), "{:?}", rotated.record);
    assert_eq!(shared.master_index(&scid).unwrap(), Some(1));
    let opened = record::read(&b, &*shared, &did).await.unwrap().unwrap();
    assert!(opened.recovery.is_none(), "the pair is stale");

    let unlocks = shared.unlocks().len();
    let puts = b.fake().record_puts.get();
    let refreshed = refresh_master(
        &b,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(
        shared.unlocks().len(),
        unlocks,
        "a released app was prompted"
    );
    assert_eq!(
        b.fake().record_puts.get(),
        puts,
        "a released app wrote the record"
    );
    let opened = record::read(&b, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::No,
        "the stale pair re-marked a released app"
    );

    // A's note owes A's mark: A's refresh re-attests and enrols A.
    let refreshed = refresh_master(
        &a,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let Refreshed::Repaired {
        index: 1,
        record: Ok(_),
    } = refreshed
    else {
        panic!("expected A enrolled from its note: {refreshed:?}")
    };
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::Yes, Some(1))
    );
    assert_eq!(opened.recovery.unwrap().attestation.key_id, "m1");
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::No);
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
}

/// A device the log lists but the record does not (its link's record write failed) keeps the
/// current master while the recovery pair is stale. Its refresh finds the vault keeping the
/// current master and the pair stale: it owes nothing the record could show, so it answers
/// `Current` with no prompt and no write.
#[tokio::test]
async fn an_unlisted_device_with_a_stale_pair_is_never_prompted() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 98).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let claimed_b = b
        .rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    a.fake().refuse_record_puts.set(2);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), false)
        .await
        .unwrap();
    a.fake().refuse_record_puts.set(0);
    assert!(linked.record.is_err(), "{:?}", linked.record);
    join(&b, &claimed_b["offerId"]).await;
    let d2 = linked.key_id;
    // A later write by A wraps the record key for every device of the log, the desk included:
    // the desk can open the record, which still lists no entry for it.
    record::write(
        &a,
        &vault,
        &did,
        &[Change::Rename {
            key_id: "d1".into(),
            name: "Phone".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();

    // A's rotation lands and is cut off before its re-attestation; A sends #1 to the desk.
    let words = words::from_entropy(&[98; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    vault.promote_master(&scid, 1).unwrap();
    // A sends nothing to a device the record cannot list first.
    let puts_by_a = a
        .fake()
        .methods()
        .iter()
        .filter(|m| *m == "identity.inboxPut")
        .count();
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(&refused, Err(ClientError::RecoveryNeedsReattest)),
        "{refused:?}"
    );
    assert_eq!(
        a.fake()
            .methods()
            .iter()
            .filter(|m| *m == "identity.inboxPut")
            .count(),
        puts_by_a
    );
    // The desk keeps #1 with the receipt of its own store, as a take whose mark was refused
    // leaves it.
    let mut note = CustodyNote::owed(1, b_vault.custody_epoch(&scid).unwrap(), &OsRandom);
    let master = words::master_key(&words::seed(&words), 1).unwrap();
    b_vault
        .store_master(
            &scid,
            1,
            ad4m_identity_client::Secret::new(master.to_bytes()),
        )
        .unwrap();
    if let CustodyNote::MarkOwed { acquired, .. } = &mut note {
        *acquired = true;
    }
    assert!(b_vault
        .swap_custody_note(&scid, &d2, None, Some(&note))
        .unwrap());
    assert_eq!(b_vault.master_index(&scid).unwrap(), Some(1));
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(
        !opened.record.devices.contains_key(&d2),
        "the desk is unlisted"
    );
    assert!(opened.recovery.is_none(), "the pair is stale");

    let puts = b.fake().record_puts.get();
    let refreshed = refresh_master(&b, &b_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert!(
        b_vault.unlocks().is_empty(),
        "an unlisted device was prompted: {:?}",
        b_vault.unlocks()
    );
    assert_eq!(b.fake().record_puts.get(), puts);
}

/// An executor whose first `identity.recordPut` is preceded by another app on the same shared
/// vault and device running `remove_master` to the end: its release, its `false`, its forget
/// and its mark again. The put then lands on a stale version, and the write reads again.
struct RemovalBeforeRecordPut<'a> {
    inner: &'a Adapted,
    other_vault: SharedVault,
    did: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovalBeforeRecordPut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" && !self.done.replace(true) {
            remove_master(
                &ViaExecutor::new(Yielding(self.inner)),
                &self.other_vault,
                &self.did,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// B's removal runs between a refresh's re-mark decision and its put.
/// A (`d1`) and C both hold #0; A's entry was lost and a duplicate take on A's shared vault
/// noted the mark owed (its own mark failed). A's refresh decides the repair, reads the record
/// and checks the note; another app on the same vault and device then removes the key —
/// released, `false`, forgotten, `false` again — before the repair's put. The put is stale;
/// the write reads again and finds the note released, so the repair writes nothing. The record
/// ends `false` for A, matching the empty vault, and C's removal is refused `OnlyCopy`.
#[tokio::test]
async fn a_removal_inside_a_refresh_repair_leaves_no_stale_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 99).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    record::write(
        &a,
        &*shared,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    a.fake().refuse_record_puts.set(1);
    let taken = take_master(&a, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("the duplicate waits in the inbox");
    assert!(taken.record.is_err(), "{taken:?}");
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::MarkOwed { index: 0, .. })
    ));

    // The message the take kept then leaves the inbox: the refresh repairs from the note.
    drop_inbox(&a).await;

    let racing = ViaExecutor::new(RemovalBeforeRecordPut {
        inner: a.rpc(),
        other_vault: SharedVault(shared.clone()),
        did: did.clone(),
        done: Cell::new(false),
    });
    let refreshed = refresh_master(
        &racing,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(racing.rpc().done.get(), "the removal ran inside the repair");
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::Released { .. })
    ));

    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "the repair's mark landed after the removal"
    );
    let refused = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "C removed the last copy on a stale mark: {refused:?}"
    );
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
}

/// A pending take completed right away clears its note; the next refresh answers `Current`
/// with no record write and no prompt, though nothing else changed.
#[tokio::test]
async fn a_note_cleared_after_its_mark_landed_answers_current() {
    let w = pending_take(100).await;
    complete_pending_mark(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(note_of(&w.b_vault, &w.scid, &w.d2), None);
    let puts = w.b.fake().record_puts.get();
    let unlocks = w.b_vault.unlocks().len();
    let refreshed = refresh_master(&w.b, &w.b_vault, &w.did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(w.b.fake().record_puts.get(), puts);
    assert_eq!(w.b_vault.unlocks().len(), unlocks);
}

/// A take on a shared vault whose note says another app released this device's copy before
/// the take's store outranks that release: noted, marked, cleared. A release that read the
/// store's epoch stands: no note, and the mark mirrors it (`false`).
#[tokio::test]
async fn a_take_outranks_an_older_release_and_never_a_newer_one() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 101).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    remove_master(&a, &SharedVault(shared.clone()), &did, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::Released { .. })
    ));

    // The person gives this computer the key again: the take is a new copy.
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    let taken = take_master(&a, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("#0 waits in the inbox");
    taken.record.as_ref().unwrap();
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::Yes, Some(0))
    );

    // A removal by another app on the same device, after this take's store (at the record read
    // before its mark), stands: its release replaced the take's intent, it forgot the key, and
    // the take's mark mirrors it (`false`), leaving the release in place. The vault keeps no
    // key, so the mark confirms nothing: the take answers `CustodyMoved` and the message stays.
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    let racing = ViaExecutor::new(RemovalAt {
        inner: a.rpc(),
        method: "identity.record",
        other_vault: SharedVault(shared.clone()),
        did: did.clone(),
        done: Cell::new(false),
    });
    let taken = take_master(&racing, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("#0 waits in the inbox");
    assert!(racing.rpc().done.get(), "the removal ran before the mark");
    assert!(
        matches!(taken.record, Err(ClientError::CustodyMoved)),
        "{taken:?}"
    );
    assert!(taken.ack.is_none(), "{taken:?}");
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::Released { .. })
    ));
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
}

/// An executor that, at its first record read, writes a release of device `d1` over its custody
/// note: another app's removal on the shared vault that has released the device and not yet
/// forgotten the key.
struct ReleaseAtRead<'a> {
    inner: &'a Adapted,
    vault: SharedVault,
    scid: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for ReleaseAtRead<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.record" && !self.done.replace(true) {
            let note = note_of(&*self.vault.0, &self.scid, "d1");
            let epoch = self.vault.custody_epoch(&self.scid).unwrap();
            let CustodyNote::Released { token, .. } = CustodyNote::released(epoch, &OsRandom)
            else {
                unreachable!("`released` makes a release")
            };
            let release = CustodyNote::Released {
                epoch,
                token,
                restores: note.clone().map(Box::new),
            };
            assert!(self
                .vault
                .swap_custody_note(&self.scid, "d1", note.as_ref(), Some(&release))
                .unwrap());
        }
        self.inner.call(method, params).await
    }
}

/// A release that lands between a take's store and its mark, while the vault still keeps the
/// key: the mark says `false`, so the take answers `CustodyMoved` and its message stays.
#[tokio::test]
async fn a_take_whose_mark_mirrors_a_release_acknowledges_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 206).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();

    let racing = ViaExecutor::new(ReleaseAtRead {
        inner: a.rpc(),
        vault: SharedVault(shared.clone()),
        scid: scid.clone(),
        done: Cell::new(false),
    });
    let taken = take_master(&racing, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("#0 waits in the inbox");
    assert!(
        racing.rpc().done.get(),
        "the release landed before the mark"
    );
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    assert!(
        matches!(taken.record, Err(ClientError::CustodyMoved)),
        "{taken:?}"
    );
    assert!(taken.ack.is_none(), "{taken:?}");
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
    assert!(
        take_master(&a, &SharedVault(shared.clone()), &OsRandom)
            .await
            .unwrap()
            .is_some(),
        "the message still waits"
    );
}

/// An executor that, at its first call of `method`, runs another app's `remove_master` to the
/// end on the same device and a vault sharing the caller's, then makes the call.
struct RemovalAt<'a> {
    inner: &'a Adapted,
    method: &'static str,
    other_vault: SharedVault,
    did: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovalAt<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == self.method && !self.done.replace(true) {
            remove_master(
                &ViaExecutor::new(Yielding(self.inner)),
                &self.other_vault,
                &self.did,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// The same take made by `refresh_master`: it completes the owed mark with the master just
/// taken and only then acknowledges, so no message is left for another take.
#[tokio::test]
async fn a_refresh_acknowledges_a_pending_take_once_its_mark_landed() {
    let store = TestStore::new();
    let WaitingMaster {
        a: _a,
        b,
        b_vault,
        did,
        d2,
        words: _,
    } = master_pushed_while_the_record_waits(&store).await;

    let refreshed = refresh_master(&b, &b_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Taken(taken) = refreshed else {
        panic!("expected the pushed master #1 taken: {refreshed:?}")
    };
    assert!(!taken.record_pending, "{taken:?}");
    taken.record.as_ref().unwrap();
    assert!(matches!(taken.ack, Some(Ok(()))), "{:?}", taken.ack);
    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    let entry_b = &opened.record.devices[&d2];
    assert_eq!(
        (entry_b.holds_master, entry_b.master_index),
        (HoldsMaster::Yes, Some(1))
    );
    assert!(take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());
}

/// An executor that checks, at the first `identity.inboxPut` of a rotation's hand-over,
/// that the stored record's recovery key is already attested by the new master: the
/// re-attesting write lands before any key is pushed.
struct ReattestedBeforePush<'a> {
    inner: &'a Adapted,
    checked: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for ReattestedBeforePush<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.inboxPut" && !self.checked.replace(true) {
            let fake = self.inner.rpc();
            let (scid, _, chain, _) = fake.position().await.unwrap();
            let (_, body) = fake
                .as_device("GET", &format!("/v1/private/{scid}"), None)
                .await
                .unwrap();
            let sealed: record_core::SealedRecord =
                serde_json::from_value(body["record"].clone()).unwrap();
            let recovery = record_core::recovery_of(&sealed, &chain)
                .expect("the recovery key is re-attested before any push");
            assert_eq!(recovery.attestation.key_id, "m1");
        }
        self.inner.call(method, params).await
    }
}

/// The hand-over's order: the record's master-signed re-attestation lands before the new
/// master key is pushed to any holder, so a completed rotation's record carries the new
/// master's attestation of the recovery key.
#[tokio::test]
async fn a_rotation_reattests_the_recovery_key_before_handing_over() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 63).await;
    holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[63; 16]);

    let checked = ViaExecutor::new(ReattestedBeforePush {
        inner: a.rpc(),
        checked: Cell::new(false),
    });
    let rotated = rotate(&checked, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert!(checked.rpc().checked.get(), "the rotation pushed a key");
    rotated.record.as_ref().unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.recovery.unwrap().attestation.key_id,
        "m1",
        "the record after a completed rotation carries the new master's attestation"
    );
}

/// An executor whose first `identity.record` read after `armed` is preceded by another device
/// taking the master key from its inbox and recording that it holds it.
struct TakeBeforeRecordRead<'a> {
    inner: &'a Adapted,
    taker: &'a Custody,
    taker_vault: &'a MemoryVault,
    armed: Cell<bool>,
    taken: RefCell<Option<Taken>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for TakeBeforeRecordRead<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.inboxPut" {
            self.armed.set(true);
        }
        if method == "identity.record" && self.armed.get() && self.taken.borrow().is_none() {
            let taken = take_master(self.taker, self.taker_vault, &OsRandom)
                .await
                .unwrap()
                .expect("the pushed master key waits in the inbox");
            taken.record.as_ref().unwrap();
            *self.taken.borrow_mut() = Some(taken);
        }
        self.inner.call(method, params).await
    }
}

/// Lal's P2-3 at 8f8a46e56. A rotates to #1 and pushes it to B, a holder. B takes it from its
/// inbox and records `holdsMaster: true, masterIndex: 1` before A's hand-over writes the record.
/// A's write builds on that newest version and must not put `"offered"` (and no index) over
/// B's confirmation: afterwards A could not count B as another copy, and B's next refresh,
/// finding the current key kept, would never repair it.
#[tokio::test]
async fn a_hand_over_never_overwrites_a_holder_that_already_took_the_new_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 58).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[58; 16]);

    let racing = ViaExecutor::new(TakeBeforeRecordRead {
        inner: a.rpc(),
        taker: &b,
        taker_vault: &b_vault,
        armed: Cell::new(false),
        taken: RefCell::new(None),
    });
    let rotated = rotate(&racing, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert!(
        rotated.pushes.iter().any(|(k, r)| *k == d2 && r.is_ok()),
        "{:?}",
        rotated.pushes
    );
    let taken = racing.rpc().taken.borrow().as_ref().map(|t| t.index);
    assert_eq!(taken, Some(1), "B took #1 before A's record write");
    rotated.record.as_ref().unwrap();
    assert_eq!(
        b_vault
            .master_index(ad4m_identity_core::scid_of(&did).unwrap())
            .unwrap(),
        Some(1)
    );

    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    let entry_b = &opened.record.devices[&d2];
    assert_eq!(
        (entry_b.holds_master, entry_b.master_index),
        (HoldsMaster::Yes, Some(1)),
        "A's hand-over overwrote B's confirmation"
    );
}

/// An executor whose first `identity.recordPut` (A's removal writing `holdsMaster: false`) is
/// followed, before the removal goes on to its vault, by: a duplicate delivery of master #0 to
/// this device, taken by another app sharing the vault (`holdsMaster: true, masterIndex: 0`
/// again), and B's own removal, which sees that and forgets B's copy.
struct DuplicateTakeAndOtherRemoval<'a> {
    inner: &'a Adapted,
    vault: SharedVault,
    b: &'a Custody,
    b_vault: &'a MemoryVault,
    did: String,
    own: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for DuplicateTakeAndOtherRemoval<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && !self.done.replace(true) {
            // 2. A duplicate #0 reaches this device's inbox (delivery is at least once); the
            //    other app on this computer takes it.
            send_master(
                self.b,
                self.b_vault,
                &self.did,
                &self.own,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
            let other_app = ViaExecutor::new(Yielding(self.inner));
            let taken = take_master(&other_app, &self.vault, &OsRandom)
                .await
                .unwrap()
                .expect("the duplicate waits in the inbox");
            taken.record.as_ref().unwrap();
            // 3. B logs out: the record says this device holds #0 again, so B may.
            remove_master(self.b, self.b_vault, &self.did, &OsRandom)
                .await
                .unwrap();
        }
        answer
    }
}

/// Lal's P2 at 1aa2c1813: the removal's compare-and-delete goes by the master index, which
/// names the generation, not the custody state the only-copy check saw. Same generation, no
/// rotation: A's removal passes its check (B holds #0) and writes `false`; a duplicate #0 is
/// taken by another app on A's computer (A holds #0 again, record says so); B's removal passes
/// on that and forgets B's copy; A's removal resumes and forgets A's, since the index is still
/// 0. No device vault holds the current master key.
#[tokio::test]
async fn a_removal_never_forgets_a_key_installed_after_its_check_in_the_same_generation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let b_vault = MemoryVault::new();
    let did = create(&a, &shared, 60).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let racing = ViaExecutor::new(DuplicateTakeAndOtherRemoval {
        inner: a.rpc(),
        vault: SharedVault(shared.clone()),
        b: &b,
        b_vault: &b_vault,
        did: did.clone(),
        own: "d1".to_string(),
        done: Cell::new(false),
    });
    // 1. and 4.
    let removed = remove_master(&racing, &SharedVault(shared.clone()), &did, &OsRandom).await;
    assert!(racing.rpc().done.get(), "the schedule ran");
    let left = [
        shared.master_index(&scid).unwrap(),
        b_vault.master_index(&scid).unwrap(),
    ];
    assert!(
        left.contains(&Some(0)),
        "no device holds master #0 any more (A: {:?}, B: {:?}; A's removal answered {removed:?})",
        left[0],
        left[1]
    );
}

/// An executor whose first `identity.record` (a take, after it stored the key) is preceded
/// by a later generation finishing for this same device: the holder rotates with the words
/// and sends #1, and another app takes it into the shared vault.
struct NewerGenerationBeforeRecord<'a> {
    inner: &'a Adapted,
    holder: &'a Custody,
    holder_vault: &'a MemoryVault,
    vault: SharedVault,
    did: String,
    own: String,
    entropy: u8,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for NewerGenerationBeforeRecord<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.record" && !self.done.replace(true) {
            let words = words::from_entropy(&[self.entropy; 16]);
            rotate(
                self.holder,
                self.holder_vault,
                &self.did,
                &words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
            send_master(
                self.holder,
                self.holder_vault,
                &self.did,
                &self.own,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
            let other_app = ViaExecutor::new(Yielding(self.inner));
            let newer = take_master(&other_app, &self.vault, &OsRandom)
                .await
                .unwrap()
                .expect("#1 waits in the inbox");
            assert_eq!(newer.index, 1);
            newer.record.unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// Lal's P2-3 at 1aa2c1813: a take stores #0 and is answered `Stored`, then another app on
/// this computer finishes #1 (the vault keeps #1, the record says this device holds #1) before
/// the take's own record write. That write carries the index the take captured, #0, and puts
/// it over #1: the record goes back a generation while the vault does not. `Change::Holds`
/// must be monotonic: it never lowers a `true` entry's `masterIndex`.
#[tokio::test]
async fn a_late_holds_never_lowers_a_newer_master_index() {
    let store = TestStore::new();
    let holder = custody(&store, 1);
    let a = custody(&store, 2);
    let holder_vault = MemoryVault::new();
    let shared = Arc::new(MemoryVault::new());
    let did = create(&holder, &holder_vault, 61).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &holder,
        &holder_vault,
        &did,
        &a,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    // #0 waits in this device's inbox, not taken yet.
    send_master(&holder, &holder_vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let racing = ViaExecutor::new(NewerGenerationBeforeRecord {
        inner: a.rpc(),
        holder: &holder,
        holder_vault: &holder_vault,
        vault: SharedVault(shared.clone()),
        did: did.clone(),
        own: d2.clone(),
        entropy: 61,
        done: Cell::new(false),
    });
    let taken = take_master(&racing, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .unwrap();
    assert!(
        racing.rpc().done.get(),
        "the other app finished #1 before the take's record write"
    );
    taken.record.as_ref().unwrap();
    assert_eq!(
        taken.index, 1,
        "the answer names the index the record write named"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        Some(1),
        "the vault keeps #1"
    );
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices[&d2];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::Yes, Some(1)),
        "the late take's record write lowered the index"
    );
    let fact = mine.holder_fact.as_ref().expect("a holder fact");
    assert_eq!((fact.holds_master, fact.master_index), (true, Some(1)));
}

/// A vault that keeps the key and cannot say which index it has backs no claim: the record is
/// marked `holdsMaster: false`, and the delivery is not acknowledged.
#[tokio::test]
async fn a_take_the_mark_does_not_confirm_leaves_the_message() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 208).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let unsure = RefusingVault(MemoryVault::new(), &["unknown_index"]);
    let taken = take_master(&desk, &unsure, &OsRandom)
        .await
        .unwrap()
        .expect("the master key waits");
    assert!(
        matches!(taken.record, Err(ClientError::CustodyMoved)),
        "{:?}",
        taken.record
    );
    assert!(taken.ack.is_none(), "{:?}", taken.ack);
    assert!(!taken.record_pending);
    assert_eq!(desk.waiting_masters().await.unwrap().len(), 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::No);
}

/// An executor whose first `identity.record` (the read inside a record write, after the
/// caller's vault unlock and store) is preceded by another app on the same shared vault
/// finishing `remove_master` on its own handle: it writes this device `holdsMaster: false`
/// and deletes the kept key under its unchanged custody epoch — the removal a
/// re-attestation or a take's holder mark can race (Lal's P2 at 0ca8e4d5f).
struct RemovalInsideRecordWrite<'a> {
    inner: &'a Adapted,
    other_vault: SharedVault,
    did: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovalInsideRecordWrite<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.record" && !self.done.replace(true) {
            remove_master(
                &ViaExecutor::new(Yielding(self.inner)),
                &self.other_vault,
                &self.did,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// Lal's P2 at 0ca8e4d5f. A and B both hold master #0. A begins a re-attestation of the
/// record's recovery pair and unlocks; another app on A's shared vault removes the master
/// key between the unlock and the record write — an unlocked signer outlives its kept slot.
/// The re-attestation must attest the recovery pair only: a `holdsMaster: true` it writes
/// now advertises a copy that is gone, and B's only-copy check would trust it and delete
/// the last copy. Afterwards the record still says `false` for A and B's removal is
/// refused `OnlyCopy`: B keeps the master key.
#[tokio::test]
async fn a_reattestation_marks_no_custody_a_removal_took() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let b_vault = MemoryVault::new();
    let did = create(&a, &shared, 71).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let racing = ViaExecutor::new(RemovalInsideRecordWrite {
        inner: a.rpc(),
        other_vault: SharedVault(shared.clone()),
        did: did.clone(),
        done: Cell::new(false),
    });
    reattest_recovery(
        &racing,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(
        racing.rpc().done.get(),
        "the removal ran inside the re-attestation"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        None,
        "the removal took this computer's copy"
    );

    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "the re-attestation re-marked a key the removal took"
    );
    // B's removal sees no other copy and is refused: B keeps the master key.
    let refused = remove_master(&b, &b_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "B removed the last copy on a stale mark: {refused:?}"
    );
    assert_eq!(
        b_vault.master_index(&scid).unwrap(),
        Some(0),
        "no device holds the master key any more"
    );
}

/// Runs a holder mark on the shared vault (through `complete_pending_mark`) right after a
/// removal's `holdsMaster: false` lands, before that removal forgets the key.
struct MarkAfterRemovalWrite<'a> {
    inner: &'a Adapted,
    marker: &'a Adapted,
    shared: SharedVault,
    did: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for MarkAfterRemovalWrite<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && answer.is_ok() && !self.done.replace(true) {
            // The removal's `false` is newer than the proven fact the vault still keeps.
            let marked = complete_pending_mark(
                &ViaExecutor::new(Yielding(self.marker)),
                &self.shared,
                &self.did,
                &SystemClock,
                &OsRandom,
            )
            .await;
            // The mark is refused (its proven fact is older than the removal's write) or
            // writes nothing (the vault is being emptied): either way no entry on this vault
            // says `true` afterwards.
            assert!(
                matches!(marked, Err(ClientError::HolderFactSuperseded) | Ok(_)),
                "{marked:?}"
            );
            let opened = record::read(
                &ViaExecutor::new(Yielding(self.marker)),
                &self.shared,
                &self.did,
            )
            .await
            .unwrap()
            .unwrap();
            let here = Some(vault_of(&self.shared, &self.did));
            for (key_id, listed) in &opened.record.devices {
                assert!(
                    !(listed.holds_master == HoldsMaster::Yes && listed.vault == here),
                    "{key_id} claims the copy that is being removed: {listed:?}"
                );
            }
        }
        answer
    }
}

/// A and B both hold master #0. A removal on A's shared vault writes `A = No`; before it
/// forgets the key, a holder mark on A finds the key still kept. The mark is refused: the
/// proven fact it would carry is older than the removal's. The record ends matching the vault
/// (`A = No`), so B's removal is refused `OnlyCopy` and B keeps the master key.
#[tokio::test]
async fn a_mark_between_a_removals_write_and_its_forget_does_not_outlive_the_forget() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let b_vault = MemoryVault::new();
    let did = create(&a, &shared, 73).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let racing = ViaExecutor::new(MarkAfterRemovalWrite {
        inner: a.rpc(),
        marker: a.rpc(),
        shared: SharedVault(shared.clone()),
        did: did.clone(),
        done: Cell::new(false),
    });
    remove_master(&racing, &SharedVault(shared.clone()), &did, &OsRandom)
        .await
        .unwrap();
    assert!(
        racing.rpc().done.get(),
        "the mark ran between the removal's write and its forget"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        None,
        "the removal took this computer's copy"
    );

    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "the record says A holds a key the removal forgot"
    );
    let refused = remove_master(&b, &b_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "B removed the last copy on a stale mark: {refused:?}"
    );
    assert_eq!(b_vault.master_index(&scid).unwrap(), Some(0));
}

/// A re-attestation attests the recovery pair only: it writes no `holdsMaster` mark, so a
/// caller's `false` stands — the holder mark comes only from the operation that keeps the
/// key.
#[tokio::test]
async fn a_reattestation_writes_no_holder_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 72).await;
    holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    // As a removal's record write leaves it: this device does not hold the master key.
    record::write(
        &a,
        &vault,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    reattest_recovery(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "a bare re-attestation asserted custody"
    );
    assert!(opened.recovery.is_some(), "the recovery pair still counts");
}

/// The same schedule through a take's own mark: a duplicate delivery of master #0 is taken
/// on this computer, and another app's `remove_master` on the shared vault finishes after
/// the take's store, before its mark. The mark is fenced by the custody epoch: it lands,
/// the epoch has moved, and the entry is written back to `false`, so B's removal is
/// refused and keeps the last copy. The take answers `CustodyMoved` and acknowledges nothing.
#[tokio::test]
async fn a_takes_mark_writes_back_no_when_a_removal_won() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let b_vault = MemoryVault::new();
    let did = create(&a, &shared, 73).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // A duplicate #0 reaches this device's inbox (delivery is at least once).
    send_master(&b, &b_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();

    let racing = ViaExecutor::new(RemovalInsideRecordWrite {
        inner: a.rpc(),
        other_vault: SharedVault(shared.clone()),
        did: did.clone(),
        done: Cell::new(false),
    });
    let taken = take_master(&racing, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("the duplicate waits in the inbox");
    assert!(
        matches!(taken.record, Err(ClientError::CustodyMoved)),
        "a take whose key a removal took claims no success: {:?}",
        taken.record
    );
    assert!(taken.ack.is_none(), "{:?}", taken.ack);
    assert!(
        racing.rpc().done.get(),
        "the removal ran between the take's store and its mark"
    );
    assert_eq!(shared.master_index(&scid).unwrap(), None);

    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "the take's mark stands over a removal that won"
    );
    let refused = remove_master(&b, &b_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "B removed the last copy on a stale mark: {refused:?}"
    );
    assert_eq!(
        b_vault.master_index(&scid).unwrap(),
        Some(0),
        "no device holds the master key any more"
    );
}

/// The same schedule through the repair a pending take owes (`complete_pending_mark`): the
/// master-signed mark re-attests the pair and mirrors the vault's custody — the removal won
/// — so this device ends `holdsMaster: false` and B's removal is refused `OnlyCopy`.
#[tokio::test]
async fn a_pending_marks_repair_writes_back_no_when_a_removal_won() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let b_vault = MemoryVault::new();
    let did = create(&a, &shared, 74).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let racing = ViaExecutor::new(RemovalInsideRecordWrite {
        inner: a.rpc(),
        other_vault: SharedVault(shared.clone()),
        did: did.clone(),
        done: Cell::new(false),
    });
    complete_pending_mark(
        &racing,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(racing.rpc().done.get(), "the removal ran inside the repair");
    assert_eq!(shared.master_index(&scid).unwrap(), None);

    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "the repair's mark stands over a removal that won"
    );
    let refused = remove_master(&b, &b_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "B removed the last copy on a stale mark: {refused:?}"
    );
    assert_eq!(
        b_vault.master_index(&scid).unwrap(),
        Some(0),
        "no device holds the master key any more"
    );
}

/// A shared vault handle that stops where a crash would: right after a store or a promote
/// landed (the call then fails, as when the process dies before its next step), right after
/// an owed-mark intent was written, or before a forget. It can also make another app's
/// custody change land right after a store (the same key stored again), and it keeps every
/// owed-mark note written through it.
struct FaultVault {
    inner: Arc<MemoryVault>,
    crash_after_store: std::sync::atomic::AtomicBool,
    crash_after_promote: std::sync::atomic::AtomicBool,
    crash_after_intent: std::sync::atomic::AtomicBool,
    fail_forget: std::sync::atomic::AtomicBool,
    /// The first custody-epoch read after a publish is done fails, once.
    fail_epoch_after_publish: std::sync::atomic::AtomicBool,
    published: std::sync::atomic::AtomicBool,
    /// The first master-index read after a `create`'s publish is answered fails, once.
    fail_index_after_incept: std::sync::atomic::AtomicBool,
    incepted: std::sync::atomic::AtomicBool,
    again_after_store: std::sync::atomic::AtomicBool,
    /// Master `.1` of `.0`, stored again right before the next release is written: another
    /// app on the same device completes a take of the same key (stored, its note cleared, its
    /// mark `true` already in the record) between the removal's epoch read and its release.
    store_before_release: std::sync::Mutex<Option<(String, u32, [u8; 32])>>,
    /// Kept right after the next holder fact: the vault keeps one fact, so another app on it
    /// replaces this app's with its own, and the custody epoch stays.
    fact_after_keep: std::sync::Mutex<Option<record_core::HolderFact>>,
    /// Right before the next holder fact is kept, the custody epoch moves, so the vault
    /// refuses it.
    move_before_keep: std::sync::atomic::AtomicBool,
    /// Right before the next receipt is written, another app's removal on the same device
    /// reserves and puts its release on the device's note and the vault's.
    release_before_receipt: std::sync::atomic::AtomicBool,
    /// Runs once, right after a record version above the given one is marked seen: another
    /// app's write on the same device, between a mark's record write and its final epoch check.
    after_record_mark: std::sync::Mutex<Option<(u64, VaultHook)>>,
    /// That removal also forgets the key and takes the vault's release out: it succeeds.
    forget_before_receipt: std::sync::atomic::AtomicBool,
    intents: std::sync::Mutex<Vec<CustodyNote>>,
}

/// What another app on the same device does to the vault at a chosen moment.
type VaultHook = Box<dyn FnOnce(&MemoryVault) + Send>;

impl FaultVault {
    fn new(inner: Arc<MemoryVault>) -> Self {
        FaultVault {
            inner,
            crash_after_store: false.into(),
            crash_after_promote: false.into(),
            crash_after_intent: false.into(),
            fail_forget: false.into(),
            fail_epoch_after_publish: false.into(),
            published: false.into(),
            fail_index_after_incept: false.into(),
            incepted: false.into(),
            again_after_store: false.into(),
            store_before_release: std::sync::Mutex::new(None),
            fact_after_keep: std::sync::Mutex::new(None),
            move_before_keep: false.into(),
            release_before_receipt: false.into(),
            after_record_mark: std::sync::Mutex::new(None),
            forget_before_receipt: false.into(),
            intents: std::sync::Mutex::new(Vec::new()),
        }
    }

    fn crashed() -> ad4m_identity_client::VaultError {
        ad4m_identity_client::VaultError::Unavailable("the app stopped here".into())
    }
}

impl Vault for FaultVault {
    fn head_used(&self, scid: &str) -> Result<Option<Head>, ad4m_identity_client::VaultError> {
        self.inner.head_used(scid)
    }
    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.mark_head_used(scid, head, holds)
    }
    fn keep_publish(
        &self,
        event: &Event,
        replaces: Option<&Head>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keep_publish(event, replaces)
    }
    fn pending_publish(
        &self,
        scid: &str,
    ) -> Result<Option<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_publish(scid)
    }
    fn publish_done(
        &self,
        scid: &str,
        done: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.published
            .store(true, std::sync::atomic::Ordering::SeqCst);
        self.inner.publish_done(scid, done)
    }
    fn mark_publish_refused(
        &self,
        scid: &str,
        refused: &Head,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_publish_refused(scid, refused)
    }
    fn publish_refused(
        &self,
        scid: &str,
        place: &Head,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.publish_refused(scid, place)
    }
    fn custody_epoch(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        if self.published.load(std::sync::atomic::Ordering::SeqCst)
            && self
                .fail_epoch_after_publish
                .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            return Err(Self::crashed());
        }
        self.inner.custody_epoch(scid)
    }
    fn forget_master_at(
        &self,
        scid: &str,
        epoch: u64,
    ) -> Result<ad4m_identity_client::Forgot, ad4m_identity_client::VaultError> {
        if self.fail_forget.load(std::sync::atomic::Ordering::SeqCst) {
            return Err(Self::crashed());
        }
        self.inner.forget_master_at(scid, epoch)
    }
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        let bytes = *secret.expose();
        let stored = self.inner.store_master(scid, index, secret)?;
        if self
            .again_after_store
            .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            self.inner
                .store_master(scid, index, ad4m_identity_client::Secret::new(bytes))?;
        }
        if self
            .crash_after_store
            .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            return Err(Self::crashed());
        }
        Ok(stored)
    }
    fn master_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        if self.incepted.load(std::sync::atomic::Ordering::SeqCst)
            && self
                .fail_index_after_incept
                .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            return Err(Self::crashed());
        }
        self.inner.master_index(scid)
    }
    fn keeps_master(&self, scid: &str) -> Result<bool, ad4m_identity_client::VaultError> {
        self.inner.keeps_master(scid)
    }
    fn keep_holder_fact(
        &self,
        fact: &record_core::HolderFact,
        epoch: u64,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        if self
            .move_before_keep
            .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            self.inner.reserve_removal(&fact.scid)?;
        }
        let kept = self.inner.keep_holder_fact(fact, epoch)?;
        if let Some(other) = self.fact_after_keep.lock().unwrap().take() {
            assert!(self.inner.keep_holder_fact(&other, epoch)?);
        }
        Ok(kept)
    }
    fn holder_fact(
        &self,
        scid: &str,
    ) -> Result<Option<record_core::HolderFact>, ad4m_identity_client::VaultError> {
        self.inner.holder_fact(scid)
    }
    fn reserve_removal(&self, scid: &str) -> Result<u64, ad4m_identity_client::VaultError> {
        self.inner.reserve_removal(scid)
    }
    fn stage_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
        owner: &StageToken,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.stage_master(scid, index, secret, owner)
    }
    fn staged_index(&self, scid: &str) -> Result<Option<u32>, ad4m_identity_client::VaultError> {
        self.inner.staged_index(scid)
    }
    fn promote_master(
        &self,
        scid: &str,
        index: u32,
    ) -> Result<ad4m_identity_client::Stored, ad4m_identity_client::VaultError> {
        let promoted = self.inner.promote_master(scid, index)?;
        if self
            .crash_after_promote
            .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            return Err(Self::crashed());
        }
        Ok(promoted)
    }
    fn discard_staged(
        &self,
        scid: &str,
        index: u32,
        owner: Option<&StageToken>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.discard_staged(scid, index, owner)
    }
    fn unlock(
        &self,
        scid: &str,
        why: MasterUse,
        now: u64,
    ) -> Result<ad4m_identity_client::Unlocked, ad4m_identity_client::VaultError> {
        self.inner.unlock(scid, why, now)
    }
    fn store_pending_incept(&self, incept: &Event) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.store_pending_incept(incept)
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, ad4m_identity_client::VaultError> {
        self.inner.pending_incepts()
    }
    fn incept_published(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.incepted
            .store(true, std::sync::atomic::Ordering::SeqCst);
        self.inner.incept_published(scid)
    }
    fn keep_push(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.keep_push(push)
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, ad4m_identity_client::VaultError> {
        self.inner.pending_pushes()
    }
    fn push_done(&self, push: &PendingPush) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.push_done(push)
    }
    fn record_seen(
        &self,
        scid: &str,
    ) -> Result<record_core::Seen, ad4m_identity_client::VaultError> {
        self.inner.record_seen(scid)
    }
    fn mark_record_seen(
        &self,
        scid: &str,
        seen: &record_core::Seen,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.mark_record_seen(scid, seen)?;
        let mut hook = self.after_record_mark.lock().unwrap();
        if hook
            .as_ref()
            .is_some_and(|(floor, _)| seen.version > *floor)
        {
            if let Some((_, run)) = hook.take() {
                run(&self.inner);
            }
        }
        Ok(())
    }
    fn record_seen_reset(&self, scid: &str) -> Result<(), ad4m_identity_client::VaultError> {
        self.inner.record_seen_reset(scid)
    }
    fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, ad4m_identity_client::VaultError> {
        self.inner.custody_note(scid, key_id)
    }
    fn vault_id(
        &self,
        scid: &str,
    ) -> Result<ad4m_identity_client::VaultId, ad4m_identity_client::VaultError> {
        self.inner.vault_id(scid)
    }
    fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, ad4m_identity_client::VaultError> {
        if let Some(CustodyNote::Released { .. }) = note {
            if let Some((scid, index, key)) = self.store_before_release.lock().unwrap().take() {
                self.inner
                    .store_master(&scid, index, ad4m_identity_client::Secret::new(key))?;
            }
        }
        if matches!(note, Some(CustodyNote::MarkOwed { acquired: true, .. }))
            && self
                .release_before_receipt
                .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            let epoch = self.inner.reserve_removal(scid)?;
            let released = CustodyNote::released(epoch, &OsRandom);
            for id in [key_id, ad4m_identity_client::VAULT_NOTE] {
                let below = self.inner.custody_note(scid, id)?;
                let mut over = released.clone();
                if let CustodyNote::Released { restores, .. } = &mut over {
                    *restores = below.clone().map(Box::new);
                }
                assert!(self
                    .inner
                    .swap_custody_note(scid, id, below.as_ref(), Some(&over))?);
            }
            if self
                .forget_before_receipt
                .load(std::sync::atomic::Ordering::SeqCst)
            {
                assert_eq!(
                    self.inner.forget_master_at(scid, epoch)?,
                    ad4m_identity_client::Forgot::Forgot
                );
                take_back_release(&*self.inner, scid, ad4m_identity_client::VAULT_NOTE);
            }
        }
        let swapped = self.inner.swap_custody_note(scid, key_id, expected, note)?;
        if let Some(owed @ CustodyNote::MarkOwed { .. }) = note {
            if swapped {
                self.intents.lock().unwrap().push(owed.clone());
                if self
                    .crash_after_intent
                    .swap(false, std::sync::atomic::Ordering::SeqCst)
                {
                    return Err(Self::crashed());
                }
            }
        }
        Ok(swapped)
    }
}

/// A rotation on A whose hand-over meets another app's removal on A's device and shared vault:
/// at the hand-over's first log read (after the rotation's promote), C keeps master #1 too
/// (stored, the record re-attested by it, C marked holding #1), so the removal's only-copy
/// check passes; the removal releases A's copy and writes `false`, then stops before its
/// forget (its vault handle fails there).
struct RemovalBeforeHandOver<'a> {
    inner: &'a Adapted,
    c: &'a Custody,
    c_vault: &'a MemoryVault,
    c_id: String,
    shared: Arc<MemoryVault>,
    did: String,
    seed: words::Seed,
    published: Cell<bool>,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovalBeforeHandOver<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" && self.published.get() && !self.done.replace(true) {
            let key = words::master_key(&self.seed, 1).unwrap();
            store_proven(self.c, self.c_vault, &self.did, &self.c_id, 1, &key).await;
            reattest_recovery(self.c, self.c_vault, &self.did, &SystemClock, &OsRandom)
                .await
                .unwrap();
            record::write(
                self.c,
                self.c_vault,
                &self.did,
                &[
                    Change::Holds {
                        key_id: self.c_id.clone(),
                        index: 1,
                        vault: vault_of(self.c_vault, &self.did),
                    },
                    Change::HolderFact { kept: Some(1) },
                ],
                &OsRandom,
            )
            .await
            .unwrap();
            cut_before_forget(self.inner, &*self.shared, &self.did).await;
        }
        let answer = self.inner.call(method, params).await;
        if method == "identity.publish" {
            self.published.set(true);
        }
        answer
    }
}

/// `hand_over` must not assert holding when a release won. A rotates to #1 on a vault it
/// shares with another app; at the hand-over the other app removes A's copy (C keeps #1, so
/// the check passes): released, `false` written, stopped before its forget. The hand-over's
/// mark then goes through the note gate: under the release it writes `holdsMaster: false`,
/// never `true`. The removal's forget lands afterwards, and C's removal is refused
/// `OnlyCopy`: a copy is left.
#[tokio::test]
async fn a_hand_over_under_a_release_asserts_no_holding() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 110).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let c_id = holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[110; 16]);
    let racing = ViaExecutor::new(RemovalBeforeHandOver {
        inner: a.rpc(),
        c: &c,
        c_vault: &c_vault,
        c_id,
        shared: shared.clone(),
        did: did.clone(),
        seed: words::seed(&words),
        published: Cell::new(false),
        done: Cell::new(false),
    });
    let rotated = rotate(
        &racing,
        &SharedVault(shared.clone()),
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(racing.rpc().done.get(), "the removal ran at the hand-over");
    rotated.record.as_ref().unwrap();
    let Some(CustodyNote::Released { epoch, .. }) = note_of(&*shared, &scid, "d1") else {
        panic!("the release stands");
    };
    let opened = record::read(&c, &c_vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::No,
        "the hand-over marked a copy the release gave up"
    );

    // The removal's forget lands now.
    assert_eq!(
        shared.forget_master_at(&scid, epoch).unwrap(),
        ad4m_identity_client::Forgot::Forgot
    );
    let refused = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "C removed the last copy on the hand-over's mark: {refused:?}"
    );
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(1));
}

/// Which of two removals of one device an executor plays ([`Phased`]).
#[derive(Clone, Copy)]
enum Removal {
    /// Released, then its log read waits for the other's `false` and fails.
    First,
    /// Waits for the first's release, then writes its `false` and waits before its forget.
    Second,
}

/// Two removals of one device's copy (two apps on one device and shared vault), stepped by a
/// shared phase: 1 once the first released, 2 once the second wrote `false`, 4 once the test
/// let the second go on.
struct Phased<'a> {
    inner: &'a Adapted,
    phase: &'a Cell<u8>,
    role: Removal,
    fired: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for Phased<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        match self.role {
            Removal::First if method == "identity.log" && !self.fired.replace(true) => {
                self.phase.set(1);
                until(self.phase, 2).await;
                Err(RpcError {
                    code: 503,
                    message: "the store went away".into(),
                })
            }
            Removal::Second if method == "identity.status" && !self.fired.get() => {
                until(self.phase, 1).await;
                self.inner.call(method, params).await
            }
            Removal::Second if method == "identity.recordPut" && !self.fired.get() => {
                let answer = self.inner.call(method, params).await;
                if answer.is_ok() {
                    self.fired.set(true);
                    self.phase.set(2);
                    until(self.phase, 4).await;
                }
                answer
            }
            _ => self.inner.call(method, params).await,
        }
    }
}

/// A rollback must not undo a second, identical release. A's note is an owed mark; two
/// apps on A's device remove A's copy at once and read the same custody epoch, so their
/// releases look alike but for their tokens. The first fails after the second wrote its
/// `false`: its rollback must leave the second's release in place. A refresh then owes
/// nothing (no re-mark of A), C's removal is refused `OnlyCopy`, and the second removal
/// finishes: A's copy forgotten, C's kept.
#[tokio::test]
async fn a_failed_removal_never_rolls_back_another_removals_release() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 111).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // A's mark is owed: a duplicate take whose own mark failed.
    record::write(
        &a,
        &*shared,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    a.fake().refuse_record_puts.set(1);
    let taken = take_master(&a, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("the duplicate waits in the inbox");
    assert!(taken.record.is_err(), "{taken:?}");
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::MarkOwed { index: 0, .. })
    ));

    let phase = Cell::new(0u8);
    let first = ViaExecutor::new(Phased {
        inner: a.rpc(),
        phase: &phase,
        role: Removal::First,
        fired: Cell::new(false),
    });
    let second = ViaExecutor::new(Phased {
        inner: a.rpc(),
        phase: &phase,
        role: Removal::Second,
        fired: Cell::new(false),
    });
    let vault = SharedVault(shared.clone());
    let ((failed, refreshed, by_c), removed) = tokio::join!(
        async {
            let failed = remove_master(&first, &vault, &did, &OsRandom).await;
            let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom).await;
            let by_c = remove_master(&c, &c_vault, &did, &OsRandom).await;
            phase.set(4);
            (failed, refreshed, by_c)
        },
        remove_master(&second, &vault, &did, &OsRandom),
    );
    assert!(failed.is_err(), "the first removal failed: {failed:?}");
    let refreshed = refreshed.unwrap();
    assert!(
        matches!(refreshed, Refreshed::Current),
        "the refresh re-marked a released copy: {refreshed:?}"
    );
    assert!(
        matches!(by_c, Err(ClientError::OnlyCopy)),
        "C removed the last copy: {by_c:?}"
    );
    removed.unwrap();
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::Released { .. })
    ));
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
    let opened = record::read(&c, &c_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
}

/// A device B linked with the master key waiting in its inbox, and B's vault behind a
/// [`FaultVault`]; answers the device key id of B and the identity's scid.
async fn offered_device(
    store: &Arc<TestStore>,
    seed: u8,
) -> (
    Custody,
    Custody,
    MemoryVault,
    Arc<MemoryVault>,
    String,
    String,
    String,
) {
    let a = custody(store, 1);
    let b = custody(store, 2);
    let a_vault = MemoryVault::new();
    let b_vault = Arc::new(MemoryVault::new());
    let did = create(&a, &a_vault, seed).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let b_id = link_app(
        &a,
        &a_vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &a_vault, &did, &b_id, &SystemClock, &OsRandom)
        .await
        .unwrap();
    (a, b, a_vault, b_vault, did, scid, b_id)
}

/// The restart after a take cut off: the refresh answers the take of the message that still
/// waited, B marked holding #0, the note cleared, and no message left in the inbox.
async fn assert_take_converged(
    b: &Custody,
    b_vault: &Arc<MemoryVault>,
    did: &str,
    scid: &str,
    b_id: &str,
) {
    let restarted = SharedVault(b_vault.clone());
    let refreshed = refresh_master(b, &restarted, did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Taken(taken) = refreshed else {
        panic!("the waiting message was not taken again: {refreshed:?}");
    };
    assert_eq!(taken.index, 0);
    taken.record.unwrap();
    assert_eq!(b_vault.master_index(scid).unwrap(), Some(0));
    assert_eq!(note_of(&**b_vault, scid, b_id), None);
    let opened = record::read(b, &**b_vault, did).await.unwrap().unwrap();
    let mine = &opened.record.devices[b_id];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::Yes, Some(0))
    );
    assert!(
        take_master(b, &restarted, &OsRandom)
            .await
            .unwrap()
            .is_none(),
        "the inbox message was consumed"
    );
}

/// A crash after the store, before the note. B's take stores the key and stops
/// there (no ack, no mark). The intent written before the store
/// owes the mark: the restart's refresh takes the waiting message again and marks B.
#[tokio::test]
async fn a_take_cut_off_after_its_store_is_marked_by_the_restart() {
    let store = TestStore::new();
    let (_a, b, _a_vault, b_vault, did, scid, b_id) = offered_device(&store, 112).await;
    let faulty = FaultVault::new(b_vault.clone());
    faulty
        .crash_after_store
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(take_master(&b, &faulty, &OsRandom).await.is_err());
    assert_eq!(b_vault.master_index(&scid).unwrap(), Some(0), "stored");
    assert_take_converged(&b, &b_vault, &did, &scid, &b_id).await;
}

/// A take cut off right after its intent (before its store): the restart takes the message
/// and marks B. A stale intent never marks on its own.
#[tokio::test]
async fn a_take_cut_off_after_its_intent_is_taken_by_the_restart() {
    let store = TestStore::new();
    let (_a, b, _a_vault, b_vault, did, scid, b_id) = offered_device(&store, 113).await;
    let faulty = FaultVault::new(b_vault.clone());
    faulty
        .crash_after_intent
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(take_master(&b, &faulty, &OsRandom).await.is_err());
    assert_take_converged(&b, &b_vault, &did, &scid, &b_id).await;
}

/// A stale intent (its acquisition never landed) on a vault that keeps the current master
/// another way is cleared by the refresh, which marks nothing.
#[tokio::test]
async fn a_stale_intent_marks_nothing_and_is_cleared() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 114).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    record::write(
        &a,
        &vault,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let epoch = vault.custody_epoch(&scid).unwrap();
    let stale = CustodyNote::owed(0, epoch, &OsRandom);
    assert!(vault
        .swap_custody_note(&scid, "d1", None, Some(&stale))
        .unwrap());
    let puts = a.fake().record_puts.get();
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(a.fake().record_puts.get(), puts, "nothing was marked");
    assert_eq!(note_of(&vault, &scid, "d1"), None);
}

/// A crash after the promote, before the note: an intent proves no acquisition. A rotation on A (whose entry says `false`) is cut
/// off after its publish; the refresh promotes the staged #1 and stops before its receipt. The
/// next refresh cannot tell this promote from another app's on the shared vault: it clears
/// the open intent and marks nothing. The key stays kept; A stays unmarked (an under-claim,
/// never a copy the record names without proof).
#[tokio::test]
async fn a_promote_cut_off_before_its_receipt_is_not_marked_from_its_intent() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 115).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    record::write(
        &a,
        &*shared,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let words = words::from_entropy(&[115; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    let vault = SharedVault(shared.clone());
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    assert_eq!(shared.staged_index(&scid).unwrap(), Some(1));

    let faulty = FaultVault::new(shared.clone());
    faulty
        .crash_after_promote
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(refresh_master(&a, &faulty, &did, &SystemClock, &OsRandom)
        .await
        .is_err());
    assert_eq!(shared.master_index(&scid).unwrap(), Some(1), "promoted");

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(
        note_of(&*shared, &scid, "d1"),
        None,
        "the open intent is cleared"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        Some(1),
        "the key stays"
    );
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(mine.holds_master, HoldsMaster::No, "no receipt, no mark");
}

/// An executor that, at its first call of `method`, runs a whole take on the same device and
/// shared vault (another app taking the key that waits in the device's inbox), then makes the
/// call.
struct TakeAt<'a> {
    inner: &'a Adapted,
    method: &'static str,
    vault: SharedVault,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for TakeAt<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == self.method && !self.done.replace(true) {
            let taken = take_master(
                &ViaExecutor::new(Yielding(self.inner)),
                &self.vault,
                &OsRandom,
            )
            .await
            .unwrap()
            .expect("the key waits in the inbox");
            taken.record.unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// A `Forgot::Kept` rollback must not erase a later take. A's removal releases its copy;
/// before its `false` lands, another app on A's device takes the key again (stored, marked
/// `true`, its receipt and the release below it cleared, acked). The removal finds its
/// release gone and stops ([`ClientError::CustodyNoteMoved`]): it released nothing, and the
/// record ends marking A holding #0, as its vault does.
#[tokio::test]
async fn a_removal_that_kept_a_later_take_leaves_it_marked() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 116).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    let racing = ViaExecutor::new(TakeAt {
        inner: a.rpc(),
        method: "identity.log",
        vault: SharedVault(shared.clone()),
        done: Cell::new(false),
    });
    let removed = remove_master(&racing, &SharedVault(shared.clone()), &did, &OsRandom).await;
    assert!(
        matches!(removed, Err(ClientError::CustodyNoteMoved)),
        "{removed:?}"
    );
    assert!(racing.rpc().done.get(), "the take ran inside the removal");
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
    let opened = record::read(&a, &*shared, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices["d1"];
    assert_eq!(
        (mine.holds_master, mine.master_index),
        (HoldsMaster::Yes, Some(0)),
        "the take's copy is kept but not marked"
    );
}

/// The owed mark's epoch is not one read after the store. Another app's custody change lands
/// right after B's store; the intent B noted names the epoch read before its store, never the
/// later change.
#[tokio::test]
async fn a_takes_intent_names_the_epoch_before_its_store() {
    let store = TestStore::new();
    let (_a, b, _a_vault, b_vault, _did, scid, _b_id) = offered_device(&store, 117).await;
    let before = b_vault.custody_epoch(&scid).unwrap();
    let faulty = FaultVault::new(b_vault.clone());
    faulty
        .again_after_store
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let taken = take_master(&b, &faulty, &OsRandom)
        .await
        .unwrap()
        .expect("#0 waits in the inbox");
    // Custody moved after the store and before the proof: the key is kept with no proven
    // fact, so the take stops.
    assert!(
        matches!(taken.record, Err(ClientError::CustodyMoved)),
        "{:?}",
        taken.record
    );
    assert!(b_vault.custody_epoch(&scid).unwrap() > before + 1);
    // The intent, and then its receipt: both name the epoch read before the store.
    let intents = faulty.intents.lock().unwrap().clone();
    assert!(
        matches!(
            intents.as_slice(),
            [
                CustodyNote::MarkOwed { epoch, acquired: false, token: intent, .. },
                CustodyNote::MarkOwed { epoch: receipt, acquired: true, token, .. },
            ] if *epoch == before && *receipt == before && token == intent
        ),
        "{intents:?}"
    );
}

/// The device entry `key_id` of `did`'s record, as `(holdsMaster, masterIndex)`.
async fn mark_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    key_id: &str,
) -> (HoldsMaster, Option<u32>) {
    let opened = record::read(executor, vault, did).await.unwrap().unwrap();
    let entry = &opened.record.devices[key_id];
    (entry.holds_master, entry.master_index)
}

/// An intent must not certify another app's acquisition. A's entry says `false`; a
/// rotation on A is cut off after its publish (#1 staged). A's refresh writes its intent and
/// stops before its promote. Another app on the same vault, with another device key, then
/// promotes #1. A's next refresh must not mark A holding #1 from its own intent: A never
/// acquired the key, and a `true` for A next to the other app's counts one physical copy
/// twice.
#[tokio::test]
async fn an_intent_never_certifies_another_apps_acquisition() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 120).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    record::write(
        &a,
        &*shared,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let words = words::from_entropy(&[120; 16]);
    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: a.rpc(),
        published: Cell::new(false),
    });
    let vault = SharedVault(shared.clone());
    tokio::select! {
        rotated = rotate(&cut, &vault, &did, &words, &[], &SystemClock, &OsRandom) => {
            panic!("the rotation was not cut off: {rotated:?}")
        }
        _ = async {
            while !cut.rpc().published.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    assert_eq!(shared.staged_index(&scid).unwrap(), Some(1));

    let faulty = FaultVault::new(shared.clone());
    faulty
        .crash_after_intent
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(refresh_master(&a, &faulty, &did, &SystemClock, &OsRandom)
        .await
        .is_err());
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0), "not promoted");
    // Another app on this vault, with another device key, promotes #1.
    shared.promote_master(&scid, 1).unwrap();

    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom).await;
    let (holds, _) = mark_of(&a, &*shared, &did, "d1").await;
    assert_ne!(
        holds,
        HoldsMaster::Yes,
        "A's intent certified another app's promote: {refreshed:?}"
    );
    assert_eq!(
        note_of(&*shared, &scid, "d1"),
        None,
        "the stale intent is cleared"
    );
}

/// An uncommitted intent must not open the custody gate. C holds #0, and #0
/// waits in A's inbox. R removes A's copy: released, `false` written, stopped before its
/// forget. T takes the waiting key: its intent replaces R's release, then T stops before its
/// store. H, a mark that was delayed, writes now. It must not write `true`: R's forget then
/// lands, and C's removal would delete the only copy.
#[tokio::test]
async fn a_crashed_intent_never_opens_a_release() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 121).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();

    cut_before_forget(a.rpc(), &*shared, &did).await;
    let Some(CustodyNote::Released { epoch, .. }) = note_of(&*shared, &scid, "d1") else {
        panic!("R's release stands");
    };
    let crashed = FaultVault::new(shared.clone());
    crashed
        .crash_after_intent
        .store(true, std::sync::atomic::Ordering::SeqCst);
    assert!(take_master(&a, &crashed, &OsRandom).await.is_err());
    assert_eq!(
        shared.custody_epoch(&scid).unwrap(),
        epoch,
        "T stored nothing"
    );

    // H's delayed mark.
    let marked = complete_pending_mark(
        &a,
        &SharedVault(shared.clone()),
        &did,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let (holds, _) = mark_of(&a, &*shared, &did, "d1").await;
    assert_ne!(
        holds,
        HoldsMaster::Yes,
        "an uncommitted intent let a mark assert a released copy: {marked:?}"
    );

    // R's forget lands now.
    assert_eq!(
        shared.forget_master_at(&scid, epoch).unwrap(),
        ad4m_identity_client::Forgot::Forgot
    );
    let refused = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "C removed the last copy: {refused:?}"
    );
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
}

/// A rotation on A whose acquisition finds #1 promoted already: right after A's publish lands,
/// another app on A's vault promotes #1, C keeps #1 (stored, the record re-attested, C marked
/// holding #1), and a removal of A's copy releases it, writes `false` and stops before its
/// forget.
struct RemovalAfterPublish<'a> {
    inner: &'a Adapted,
    c: &'a Custody,
    c_vault: &'a MemoryVault,
    c_id: String,
    shared: Arc<MemoryVault>,
    did: String,
    seed: words::Seed,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovalAfterPublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.publish" && answer.is_ok() && !self.done.replace(true) {
            let scid = ad4m_identity_core::scid_of(&self.did).unwrap().to_string();
            self.shared.promote_master(&scid, 1).unwrap();
            let key = words::master_key(&self.seed, 1).unwrap();
            store_proven(self.c, self.c_vault, &self.did, &self.c_id, 1, &key).await;
            reattest_recovery(self.c, self.c_vault, &self.did, &SystemClock, &OsRandom)
                .await
                .unwrap();
            record::write(
                self.c,
                self.c_vault,
                &self.did,
                &[
                    Change::Holds {
                        key_id: self.c_id.clone(),
                        index: 1,
                        vault: vault_of(self.c_vault, &self.did),
                    },
                    Change::HolderFact { kept: Some(1) },
                ],
                &OsRandom,
            )
            .await
            .unwrap();
            cut_before_forget(self.inner, &*self.shared, &self.did).await;
        }
        answer
    }
}

/// The already-promoted fallback must not replace a release. A's rotation
/// writes its intent over R's release; its acquisition finds #1 promoted by another app and
/// moves no epoch. The hand-over's mark must not write `true`: R's forget still lands, and
/// C's removal would delete the only copy.
#[tokio::test]
async fn an_already_promoted_acquisition_never_opens_a_release() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 122).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let c_id = holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[122; 16]);
    let racing = ViaExecutor::new(RemovalAfterPublish {
        inner: a.rpc(),
        c: &c,
        c_vault: &c_vault,
        c_id,
        shared: shared.clone(),
        did: did.clone(),
        seed: words::seed(&words),
        done: Cell::new(false),
    });
    let rotated = rotate(
        &racing,
        &SharedVault(shared.clone()),
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(racing.rpc().done.get(), "the removal ran after the publish");
    let (holds, _) = mark_of(&c, &c_vault, &did, "d1").await;
    assert_ne!(
        holds,
        HoldsMaster::Yes,
        "the fallback asserted a released copy: {:?}",
        rotated.record
    );

    // R's forget lands now: its epoch is the custody epoch after the other app's promote.
    let epoch = shared.custody_epoch(&scid).unwrap();
    assert_eq!(
        shared.forget_master_at(&scid, epoch).unwrap(),
        ad4m_identity_client::Forgot::Forgot
    );
    let refused = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "C removed the last copy: {refused:?}"
    );
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(1));
}

/// R reads the custody epoch and stops before its release. Another app on
/// A's device completes a take of the same key meanwhile (stored, its note cleared, its mark
/// `true` in the record already). R then releases, writes `false` and forgets at the epoch it
/// read. The record must end true to the vault: `holdsMaster: true` exactly when the vault
/// keeps a key.
#[tokio::test]
async fn a_removal_after_a_completed_take_leaves_the_record_true_to_the_vault() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 123).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let seed = words::seed(&words::from_entropy(&[123; 16]));
    let faulty = FaultVault::new(shared.clone());
    *faulty.store_before_release.lock().unwrap() = Some((
        scid.clone(),
        0,
        words::master_key(&seed, 0).unwrap().to_bytes(),
    ));
    let removed = remove_master(&a, &faulty, &did, &OsRandom).await;
    assert!(
        faulty.store_before_release.lock().unwrap().is_none(),
        "the take ran before the release"
    );
    let kept = shared.master_index(&scid).unwrap();
    let (holds, _) = mark_of(&a, &*shared, &did, "d1").await;
    assert_eq!(
        holds == HoldsMaster::Yes,
        kept.is_some(),
        "the record says {holds:?} while the vault keeps {kept:?} (note {:?}): {removed:?}",
        note_of(&*shared, &scid, "d1")
    );
}

/// Two removals of one device nested ([`Nested`]), stepped by a shared phase: 1 once the
/// outer one released, 2 once the inner one released over it, 3 once the outer one failed.
struct Nested<'a> {
    inner: &'a Adapted,
    phase: &'a Cell<u8>,
    outer: bool,
    fired: Cell<bool>,
}

impl Nested<'_> {
    fn gone() -> RpcError {
        RpcError {
            code: 503,
            message: "the store went away".into(),
        }
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for Nested<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        match method {
            "identity.log" if self.outer && !self.fired.replace(true) => {
                self.phase.set(1);
                until(self.phase, 2).await;
                Err(Self::gone())
            }
            "identity.status" if !self.outer && !self.fired.get() => {
                until(self.phase, 1).await;
                self.inner.call(method, params).await
            }
            "identity.log" if !self.outer && !self.fired.replace(true) => {
                self.phase.set(2);
                until(self.phase, 3).await;
                Err(Self::gone())
            }
            _ => self.inner.call(method, params).await,
        }
    }
}

/// Nested rollback. A owes its mark for #0 (a take whose mark failed: note O).
/// R1 releases over O; R2 releases over R1's release. R1 fails, then R2 fails. Nothing was
/// released, so O must come back, and the next refresh marks A holding #0.
#[tokio::test]
async fn nested_failed_removals_restore_the_owed_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 124).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    record::write(
        &a,
        &*shared,
        &did,
        &[Change::HoldsMaster {
            key_id: "d1".into(),
            holds: HoldsMaster::No,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    a.fake().refuse_record_puts.set(1);
    let taken = take_master(&a, &SharedVault(shared.clone()), &OsRandom)
        .await
        .unwrap()
        .expect("the duplicate waits in the inbox");
    assert!(taken.record.is_err(), "{taken:?}");
    assert!(matches!(
        note_of(&*shared, &scid, "d1"),
        Some(CustodyNote::MarkOwed { index: 0, .. })
    ));

    // The message the take kept then leaves the inbox: only the note recalls the mark.
    drop_inbox(&a).await;

    let phase = Cell::new(0u8);
    let outer = ViaExecutor::new(Nested {
        inner: a.rpc(),
        phase: &phase,
        outer: true,
        fired: Cell::new(false),
    });
    let inner = ViaExecutor::new(Nested {
        inner: a.rpc(),
        phase: &phase,
        outer: false,
        fired: Cell::new(false),
    });
    let vault = SharedVault(shared.clone());
    let (first, second) = tokio::join!(
        async {
            let failed = remove_master(&outer, &vault, &did, &OsRandom).await;
            phase.set(3);
            failed
        },
        remove_master(&inner, &vault, &did, &OsRandom),
    );
    assert!(first.is_err(), "R1 failed: {first:?}");
    assert!(second.is_err(), "R2 failed: {second:?}");
    assert!(
        matches!(
            note_of(&*shared, &scid, "d1"),
            Some(CustodyNote::MarkOwed { index: 0, .. })
        ),
        "O was not restored: {:?}",
        note_of(&*shared, &scid, "d1")
    );
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { index: 0, .. }),
        "{refreshed:?}"
    );
    assert_eq!(
        mark_of(&a, &*shared, &did, "d1").await,
        (HoldsMaster::Yes, Some(0))
    );
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
}

/// Asserts that `note` survives a serde JSON round trip unchanged (a vault keeps it as JSON).
fn assert_round_trips(note: &CustodyNote) {
    let json = serde_json::to_string(note).unwrap();
    let back: CustodyNote = serde_json::from_str(&json).unwrap_or_else(|e| {
        panic!(
            "a note of {} layers does not decode: {e}",
            note.layers().len()
        )
    });
    assert_eq!(&back, note);
}

/// Releases are retired. A removal on a vault that is already empty (a retry after
/// an uncertain answer, the person pressing remove again) passes the another-copy check, and its
/// release stays. The release of the earlier removal below it is retired, so the note stays one
/// layer deep however many times the removal runs, and its JSON stays decodable.
#[tokio::test]
async fn repeat_removals_on_an_empty_vault_keep_one_release() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 125).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), None);
    for round in 2..=200 {
        // A vault that keeps no key forgets nothing: the removal fails and takes its own
        // release out again, so the first removal's release stays alone.
        let again = remove_master(&a, &vault, &did, &OsRandom).await;
        assert!(
            matches!(&again, Err(ClientError::Protocol(m)) if m.contains("none was forgotten")),
            "removal {round}: {again:?}"
        );
        let note = note_of(&vault, &scid, "d1").expect("the release stays");
        assert_eq!(
            note.layers().len(),
            1,
            "removal {round} left {} layers",
            note.layers().len()
        );
        assert!(matches!(note, CustodyNote::Released { .. }), "{note:?}");
    }
    let note = note_of(&vault, &scid, "d1").unwrap();
    assert_round_trips(&note);
    assert_eq!(mark_of(&a, &vault, &did, "d1").await.0, HoldsMaster::No);
    let refreshed = refresh_master(&a, &vault, &did, &SystemClock, &OsRandom).await;
    assert!(
        !matches!(refreshed, Ok(Refreshed::Repaired { .. })),
        "a refresh re-marked the released copy: {refreshed:?}"
    );
    assert_eq!(mark_of(&a, &vault, &did, "d1").await.0, HoldsMaster::No);
    assert_eq!(note_of(&vault, &scid, "d1"), Some(note));
}

/// An intent cut off by a crash (its take wrote it, then stopped before its store) between
/// repeat removals. The note cannot tell such an intent from one whose take is still in
/// flight, so the removals keep every intent; only the releases below the newest one are
/// retired. Each crash adds at most one layer, and the note still decodes.
#[tokio::test]
async fn repeat_removals_keep_open_intents_and_retire_older_releases() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 126).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    let mut intents = Vec::new();
    for round in 1..=20 {
        // A removal of a vault that keeps no key forgets nothing and fails, so each round
        // puts a key in first (an app of this computer that stored one).
        vault
            .store_master(&scid, 0, ad4m_identity_client::Secret::new([42; 32]))
            .unwrap();
        let below = note_of(&vault, &scid, "d1");
        let epoch = vault.custody_epoch(&scid).unwrap();
        let intent = CustodyNote::owed(0, epoch, &OsRandom);
        let crashed = intent.clone().over(below.clone());
        assert!(vault
            .swap_custody_note(&scid, "d1", below.as_ref(), Some(&crashed))
            .unwrap());
        intents.insert(0, intent);
        remove_master(&a, &vault, &did, &OsRandom)
            .await
            .unwrap_or_else(|e| panic!("removal {round} failed: {e:?}"));
        let note = note_of(&vault, &scid, "d1").unwrap();
        let layers = note.layers();
        assert!(
            matches!(layers[0], CustodyNote::Released { .. }),
            "round {round}: {layers:?}"
        );
        assert_eq!(
            layers[1..],
            intents[..],
            "round {round}: the intents changed, or a release stayed below the newest"
        );
        assert_round_trips(&note);
    }
}

/// The vault id that `vault` gives the identity `did`.
fn vault_of(vault: &dyn Vault, did: &str) -> ad4m_identity_client::VaultId {
    vault
        .vault_id(ad4m_identity_core::scid_of(did).unwrap())
        .unwrap()
}

/// `c` stores master `index` (`key`) in `c_vault`, and proves its holder fact for it with the
/// key in hand, as a take does: the vault then keeps the fact beside the key.
async fn store_proven(
    c: &Custody,
    c_vault: &MemoryVault,
    did: &str,
    c_id: &str,
    index: u32,
    key: &SigningKey,
) {
    let scid = ad4m_identity_core::scid_of(did).unwrap().to_string();
    let ad4m_identity_client::Stored::Stored { epoch } = c_vault
        .store_master(
            &scid,
            index,
            ad4m_identity_client::Secret::new(key.to_bytes()),
        )
        .unwrap()
    else {
        panic!("C's vault keeps a newer key");
    };
    let n = fact_of(c, did, c_id).await.n + 1;
    let kept = Some((index, vault_of(c_vault, did)));
    let signed = c.sign_holder_fact(kept, n).await.unwrap().unwrap();
    let mut fact = record_core::HolderFact {
        sig: signed.sig,
        ..record_core::HolderFact::unsigned(&scid, c_id, kept, n)
    };
    fact.prove(key).unwrap();
    assert!(c_vault.keep_holder_fact(&fact, epoch).unwrap());
}

/// A device's whole entry in the record: its holding, its master index and its vault id.
async fn holding_of(
    executor: &Custody,
    vault: &dyn Vault,
    did: &str,
    key_id: &str,
) -> (
    HoldsMaster,
    Option<u32>,
    Option<ad4m_identity_client::VaultId>,
) {
    let opened = record::read(executor, vault, did).await.unwrap().unwrap();
    let entry = &opened.record.devices[key_id];
    (entry.holds_master, entry.master_index, entry.vault)
}

/// One deletable copy is not counted twice. Two apps on one computer speak
/// through two executors (two device keys) and share one vault. Both take the master key and
/// both are marked `holdsMaster: true`, each with the vault's id. They are one physical copy:
/// a removal through either app is refused as the only copy, and the vault keeps the key.
#[tokio::test]
async fn two_apps_on_one_vault_are_one_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 141).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    let through_a = remove_master(&a, &*shared, &did, &OsRandom).await;
    assert!(
        matches!(through_a, Err(ClientError::OnlyCopy)),
        "{through_a:?}"
    );
    let through_b = remove_master(&b, &theirs_again(&shared), &did, &OsRandom).await;
    assert!(
        matches!(through_b, Err(ClientError::OnlyCopy)),
        "{through_b:?}"
    );
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    let id = Some(vault_of(&*shared, &did));
    assert_eq!(
        holding_of(&a, &*shared, &did, "d1").await,
        (HoldsMaster::Yes, Some(0), id)
    );
    assert_eq!(
        holding_of(&a, &*shared, &did, &d2).await,
        (HoldsMaster::Yes, Some(0), id)
    );
}

/// A record writer can change the `vault` of another device's entry and keep that device's fact.
/// The fact names the vault too, so the entry then proves no second copy: one vault never counts
/// as two.
#[tokio::test]
async fn a_rewritten_vault_id_makes_no_second_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 145).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().vault = Some(record_core::VaultId([9; 16]));
    })
    .await;
    let removed = remove_master(&a, &*shared, &did, &OsRandom).await;
    assert!(matches!(removed, Err(ClientError::OnlyCopy)), "{removed:?}");
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
}

/// One copy on a shared vault V1 (two apps' entries) and one on another vault V2. A removal
/// through an app on V1 is allowed: V2 is another copy. It forgets V1's key, so every entry
/// that named V1 is marked `false` with it, not only the removing app's: the record stays true
/// to the vaults. V2 is then the only copy, and its removal is refused.
#[tokio::test]
async fn a_copy_on_another_vault_lets_a_shared_vault_go_with_all_its_entries() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 142).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    remove_master(&a, &*shared, &did, &OsRandom).await.unwrap();
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    assert_eq!(
        holding_of(&c, &c_vault, &did, "d1").await,
        (HoldsMaster::No, None, None)
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::No, None, None),
        "the other app on the emptied vault is still listed holding"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d3).await,
        (HoldsMaster::Yes, Some(0), Some(vault_of(&c_vault, &did)))
    );
    let last = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(matches!(last, Err(ClientError::OnlyCopy)), "{last:?}");
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
}

/// An entry that says `holdsMaster: true` with the current `masterIndex` but no vault id
/// proves no copy, as one without `masterIndex`: the creator's removal is refused, though the
/// desk's own fact still proves its key. With the vault id back, the same entry allows it.
#[tokio::test]
async fn a_holder_entry_without_a_vault_id_proves_no_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 143).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // Only the entry's field: the desk's signed fact stays as the desk wrote it.
    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().vault = None;
    })
    .await;
    assert_eq!(proven_index(&a, &vault, &did, &d2).await, Some(0));
    let removed = remove_master(&a, &vault, &did, &OsRandom).await;
    assert!(matches!(removed, Err(ClientError::OnlyCopy)), "{removed:?}");
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));

    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().vault = Some(vault_of(&b_vault, &did));
    })
    .await;
    remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), None);
}

/// The repair window of a listed `true` (`Gate::Repair(None)`). B is listed holding master #0
/// on its own vault V2. A rotates on vault V1 to #1. B's app then runs on V1 (which keeps #1,
/// A's key) with no note of its own. Its refresh must not carry B's listed `true` forward to
/// V1's #1: the entry names V2, so V1's key is no acquisition of B. B's entry stays as it was.
#[tokio::test]
async fn a_listed_holder_is_carried_forward_only_on_the_vault_it_names() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let v1 = Arc::new(MemoryVault::new());
    let v2 = MemoryVault::new();
    let did = create(&a, &v1, 144).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &v1,
        &did,
        &b,
        &v2,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[144; 16]);
    rotate(&a, &*v1, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(v1.master_index(&scid).unwrap(), Some(1));
    let listed = (HoldsMaster::Yes, Some(0), Some(vault_of(&v2, &did)));
    let mut b_entry = entry("Desk", DeviceKind::DesktopApp);
    (b_entry.holds_master, b_entry.master_index, b_entry.vault) = listed;
    record::write(
        &a,
        &*v1,
        &did,
        &[Change::Device {
            key_id: d2.clone(),
            entry: b_entry,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let refreshed = refresh_master(&b, &theirs_again(&v1), &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(holding_of(&a, &*v1, &did, &d2).await, listed);
}

/// The window of a listed `true` whose shared vault now keeps a newer key. Apps A and B share
/// vault V and both hold #0; C holds #0 on its own vault and rotates to #1, handing it over.
/// B's late mark lands `true` with #0 after the hand-over. A then takes #1 into V. V keeps #1
/// now, so B's entry, which names V, is carried to #1 with A's mark: no entry names an index
/// that its vault no longer keeps. C's copy and V's copy are two; once C's goes, V's is the
/// only one, through either app.
#[tokio::test]
async fn a_newer_key_on_a_shared_vault_carries_every_entry_on_it() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 145).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[145; 16]);
    rotate(&c, &c_vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    let id = Some(vault_of(&*shared, &did));
    let mut late = entry("Other app", DeviceKind::DesktopApp);
    (late.holds_master, late.master_index, late.vault) = (HoldsMaster::Yes, Some(0), id);
    record::write(
        &c,
        &c_vault,
        &did,
        &[Change::Device {
            key_id: d2.clone(),
            entry: late,
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let refreshed = refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Taken(_)), "{refreshed:?}");
    assert_eq!(shared.master_index(&scid).unwrap(), Some(1));
    assert_eq!(
        mark_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(1)),
        "B's entry names a key its vault no longer keeps"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, "d1").await,
        (HoldsMaster::Yes, Some(1), id)
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(1), id)
    );
    remove_master(&c, &c_vault, &did, &OsRandom).await.unwrap();
    for (app, vault) in [(&a, theirs_again(&shared)), (&b, theirs_again(&shared))] {
        let removed = remove_master(app, &vault, &did, &OsRandom).await;
        assert!(matches!(removed, Err(ClientError::OnlyCopy)), "{removed:?}");
    }
    assert_eq!(shared.master_index(&scid).unwrap(), Some(1));
}

/// A sibling's owed mark between a removal's write and its forget. Apps A and B share vault V
/// and both hold #0 on it; C holds #0 on its own vault. B's take of #0 stored before A's
/// removal read the custody epoch, and its mark has not landed yet (its receipt is in B's
/// note). A's removal writes A and every other entry on V `false`; then, before the forget,
/// B's owed mark runs. B's receipt is for the index V keeps and B has no release, but A's
/// release on V's own note is pending at the current epoch: B's mark writes no `true`, and its
/// receipt stays owed. The forget empties V. No entry claims the copy V no longer keeps, and
/// the record is true to the vaults (V's entries `false`, C's copy the only one).
#[tokio::test]
async fn a_siblings_mark_while_its_vault_is_being_emptied_writes_no_true() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 146).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // B's take: its store of #0 landed (a receipt at the epoch read before it), its mark not.
    let epoch = shared.custody_epoch(&scid).unwrap();
    let mut receipt = CustodyNote::owed(0, epoch, &OsRandom);
    if let CustodyNote::MarkOwed { acquired, .. } = &mut receipt {
        *acquired = true;
    }
    assert!(shared
        .swap_custody_note(&scid, &d2, None, Some(&receipt))
        .unwrap());

    let racing = ViaExecutor::new(MarkAfterRemovalWrite {
        inner: a.rpc(),
        marker: b.rpc(),
        shared: theirs_again(&shared),
        did: did.clone(),
        done: Cell::new(false),
    });
    remove_master(&racing, &theirs_again(&shared), &did, &OsRandom)
        .await
        .unwrap();
    assert!(
        racing.rpc().done.get(),
        "B's mark ran between the removal's write and its forget"
    );
    assert_eq!(
        note_of(&*shared, &scid, &d2),
        Some(receipt),
        "B's mark wrote `true` while A's removal of V was pending, and met its receipt"
    );
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        None,
        "the removal emptied V"
    );
    assert_eq!(
        note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE),
        None,
        "the removal took its release on V's note out"
    );

    let id = Some(vault_of(&*shared, &did));
    let opened = record::read(&c, &c_vault, &did).await.unwrap().unwrap();
    for (key_id, listed) in &opened.record.devices {
        assert!(
            !(listed.holds_master == HoldsMaster::Yes && listed.vault == id),
            "{key_id} claims the copy V no longer keeps: {listed:?}"
        );
    }
    assert_eq!(
        holding_of(&c, &c_vault, &did, "d1").await,
        (HoldsMaster::No, None, None)
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::No, None, None),
        "B's late mark outlived the forget"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d3).await,
        (HoldsMaster::Yes, Some(0), Some(vault_of(&c_vault, &did)))
    );
    // True to the vaults: C's copy is the only one, through C and through B.
    let last = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(matches!(last, Err(ClientError::OnlyCopy)), "{last:?}");
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
}

/// Runs a whole take on another app's executor (`taker`) and the shared vault, once: before
/// the first `identity.recordPut` reaches the store (`after: false`), or right after it landed
/// (`after: true`).
struct TakeAroundRecordPut<'a> {
    inner: &'a Adapted,
    taker: &'a Adapted,
    vault: SharedVault,
    after: bool,
    done: Cell<bool>,
}

impl TakeAroundRecordPut<'_> {
    async fn take(&self) {
        let taken = take_master(
            &ViaExecutor::new(Yielding(self.taker)),
            &self.vault,
            &OsRandom,
        )
        .await
        .unwrap()
        .expect("the key waits in the taker's inbox");
        taken.record.unwrap();
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for TakeAroundRecordPut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let put = method == "identity.recordPut";
        if put && !self.after && !self.done.replace(true) {
            self.take().await;
        }
        let answer = self.inner.call(method, params).await;
        if put && self.after && answer.is_ok() && !self.done.replace(true) {
            self.take().await;
        }
        answer
    }
}

/// `Forgot::Kept` on a shared vault. Apps A and B share vault V, which keeps #0; C rotates to
/// #1 on its own vault and hands it to both. A removes V's copy of #0 (C's #1 is another
/// copy); between A's release and its forget, B takes #1 into V — once before A's `false`
/// write lands, once right after it. The forget finds #1 installed since and keeps it.
///
/// What is expected either way: V keeps #1 (the newer key is never deleted); B, whose take
/// installed it, ends `true` with #1 on V once its own mark lands; C stays `true` with #1. A
/// ends `false`: V keeps a key A's app can use, but A has no receipt for it, so its entry
/// under-claims. That is accepted; an over-claim is not, so no entry says `true` for an index
/// its vault does not keep. With V and C both holding #1, C may remove its copy; then V is the
/// only one, and a removal through either app on V is refused.
#[tokio::test]
async fn a_newer_key_taken_into_a_shared_vault_during_a_removal_is_kept_and_marked() {
    for (after, entropy) in [(false, 147), (true, 148)] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let b = custody(&store, 2);
        let c = custody(&store, 3);
        let shared = Arc::new(MemoryVault::new());
        let c_vault = MemoryVault::new();
        let did = create(&a, &shared, entropy).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let d2 = holding_app(
            &a,
            &shared,
            &did,
            &b,
            &shared,
            entry("Other app", DeviceKind::DesktopApp),
        )
        .await;
        let d3 = holding_app(
            &a,
            &shared,
            &did,
            &c,
            &c_vault,
            entry("Desk", DeviceKind::DesktopApp),
        )
        .await;
        let words = words::from_entropy(&[entropy; 16]);
        rotate(&c, &c_vault, &did, &words, &[], &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert_eq!(shared.master_index(&scid).unwrap(), Some(0));

        let racing = ViaExecutor::new(TakeAroundRecordPut {
            inner: a.rpc(),
            taker: b.rpc(),
            vault: theirs_again(&shared),
            after,
            done: Cell::new(false),
        });
        // Nothing was forgotten, so the removal answers `CustodyMoved`: the person removes
        // again.
        let removed = remove_master(&racing, &theirs_again(&shared), &did, &OsRandom).await;
        assert!(
            matches!(removed, Err(ClientError::CustodyMoved)),
            "after: {after}: {removed:?}"
        );
        assert!(racing.rpc().done.get(), "after: {after}: B's take ran");
        assert_eq!(
            shared.master_index(&scid).unwrap(),
            Some(1),
            "after: {after}: the removal deleted the newer key"
        );
        assert_eq!(
            note_of(&*shared, &scid, "d1"),
            None,
            "after: {after}: the forget released nothing, so A's release is removed"
        );

        let id = Some(vault_of(&*shared, &did));
        let c_id = Some(vault_of(&c_vault, &did));
        let opened = record::read(&c, &c_vault, &did).await.unwrap().unwrap();
        for (key_id, listed) in &opened.record.devices {
            if listed.holds_master == HoldsMaster::Yes {
                assert!(
                    (listed.vault == id || listed.vault == c_id) && listed.master_index == Some(1),
                    "after: {after}: {key_id} claims a copy that is not there: {listed:?}"
                );
            }
        }
        assert_eq!(
            holding_of(&c, &c_vault, &did, &d2).await,
            (HoldsMaster::Yes, Some(1), id),
            "after: {after}: B's take of #1 is not marked"
        );
        assert_eq!(
            holding_of(&c, &c_vault, &did, &d3).await,
            (HoldsMaster::Yes, Some(1), c_id),
            "after: {after}"
        );
        assert_eq!(
            mark_of(&c, &c_vault, &did, "d1").await.0,
            HoldsMaster::No,
            "after: {after}: A has no receipt for #1, so it under-claims"
        );

        // True to the vaults: V and C's vault are two copies of #1.
        remove_master(&c, &c_vault, &did, &OsRandom)
            .await
            .unwrap_or_else(|e| panic!("after: {after}: C's removal: {e:?}"));
        assert_eq!(c_vault.master_index(&scid).unwrap(), None);
        for app in [&a, &b] {
            let removed = remove_master(app, &theirs_again(&shared), &did, &OsRandom).await;
            assert!(
                matches!(removed, Err(ClientError::OnlyCopy)),
                "after: {after}: {removed:?}"
            );
        }
        assert_eq!(shared.master_index(&scid).unwrap(), Some(1));
    }
}

/// After a removal's first record write lands: runs a holder mark of another app on the shared
/// vault (`marker`, through `complete_pending_mark`), then a removal on another vault
/// (`remover` on `remover_vault`), once. The removal's answer is kept.
struct MarkThenRemoveAfterRemovalWrite<'a> {
    inner: &'a Adapted,
    marker: &'a Adapted,
    shared: SharedVault,
    remover: &'a Adapted,
    remover_vault: &'a MemoryVault,
    did: String,
    done: Cell<bool>,
    removed: RefCell<Option<Result<u64, ClientError>>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for MarkThenRemoveAfterRemovalWrite<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && answer.is_ok() && !self.done.replace(true) {
            complete_pending_mark(
                &ViaExecutor::new(Yielding(self.marker)),
                &self.shared,
                &self.did,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
            let removed = remove_master(
                &ViaExecutor::new(Yielding(self.remover)),
                self.remover_vault,
                &self.did,
                &OsRandom,
            )
            .await;
            *self.removed.borrow_mut() = Some(removed);
        }
        answer
    }
}

/// A sibling's outstanding mark must not re-advertise a vault that a removal is about to empty. Device keys A and B are on vault V; C keeps the copy on vault W; all hold
/// master #0.
///
/// 1. B's take of #0 on V landed: its receipt is in B's note. Its mark has not landed.
/// 2. A removes: its release goes into A's note; the only-copy check accepts C; the write marks
///    A and every entry on V `false`. A has not forgotten V yet.
/// 3. B's mark runs on the new record version.
/// 4. C removes.
/// 5. A forgets V.
///
/// Both copies must never go: B's mark must not count as a copy on V while A's removal of V is
/// pending, so C is refused `OnlyCopy` and W keeps the key.
#[tokio::test]
async fn a_siblings_mark_during_a_removal_of_its_vault_is_no_copy_for_another_removal() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 149).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    // Step 1: B's store of #0 landed (a receipt at the epoch read before it); its mark did not.
    let epoch = shared.custody_epoch(&scid).unwrap();
    let mut receipt = CustodyNote::owed(0, epoch, &OsRandom);
    if let CustodyNote::MarkOwed { acquired, .. } = &mut receipt {
        *acquired = true;
    }
    assert!(shared
        .swap_custody_note(&scid, &d2, None, Some(&receipt))
        .unwrap());

    let racing = ViaExecutor::new(MarkThenRemoveAfterRemovalWrite {
        inner: a.rpc(),
        marker: b.rpc(),
        shared: theirs_again(&shared),
        remover: c.rpc(),
        remover_vault: &c_vault,
        did: did.clone(),
        done: Cell::new(false),
        removed: RefCell::new(None),
    });
    // Steps 2 and 5, with 3 and 4 between them.
    let removed = remove_master(&racing, &theirs_again(&shared), &did, &OsRandom).await;
    let c_removed = racing
        .rpc()
        .removed
        .borrow_mut()
        .take()
        .expect("B's mark and C's removal ran between A's write and A's forget");
    assert!(
        shared.master_index(&scid).unwrap().is_some()
            || c_vault.master_index(&scid).unwrap().is_some(),
        "both copies of the master key are gone (A: {removed:?}, C: {c_removed:?})"
    );
    assert!(
        matches!(c_removed, Err(ClientError::OnlyCopy)),
        "C removed the last other copy on B's mark: {c_removed:?}"
    );
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
    removed.unwrap();
    assert_eq!(shared.master_index(&scid).unwrap(), None, "A emptied V");
    // No entry claims the copy V no longer keeps; C's is the only one.
    let id = Some(vault_of(&*shared, &did));
    let opened = record::read(&c, &c_vault, &did).await.unwrap().unwrap();
    for (key_id, listed) in &opened.record.devices {
        assert!(
            !(listed.holds_master == HoldsMaster::Yes && listed.vault == id),
            "{key_id} claims the copy V no longer keeps: {listed:?}"
        );
    }
    let last = remove_master(&c, &c_vault, &did, &OsRandom).await;
    assert!(matches!(last, Err(ClientError::OnlyCopy)), "{last:?}");
}

/// Before a removal's first record write reaches the store: another app on the shared vault
/// (`storer`'s device key `storer_id`) stores master `index` again (a duplicate delivery: the
/// custody epoch moves) and keeps its receipt. Right after that write lands: its owed mark
/// (`complete_pending_mark`). Once.
struct StoreAroundRemovalWrite<'a> {
    inner: &'a Adapted,
    storer: &'a Adapted,
    storer_id: String,
    shared: SharedVault,
    did: String,
    index: u32,
    secret: [u8; 32],
    stored: Cell<bool>,
    marked: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for StoreAroundRemovalWrite<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let put = method == "identity.recordPut";
        if put && !self.stored.replace(true) {
            let scid = ad4m_identity_core::scid_of(&self.did).unwrap().to_string();
            let epoch = self.shared.custody_epoch(&scid).unwrap();
            let stored = self
                .shared
                .store_master(
                    &scid,
                    self.index,
                    ad4m_identity_client::Secret::new(self.secret),
                )
                .unwrap();
            assert!(matches!(
                stored,
                ad4m_identity_client::Stored::Stored { .. }
            ));
            let mut receipt = CustodyNote::owed(self.index, epoch, &OsRandom);
            if let CustodyNote::MarkOwed { acquired, .. } = &mut receipt {
                *acquired = true;
            }
            let before = self.shared.custody_note(&scid, &self.storer_id).unwrap();
            assert!(self
                .shared
                .swap_custody_note(
                    &scid,
                    &self.storer_id,
                    before.as_ref(),
                    Some(&receipt.over(before.clone()))
                )
                .unwrap());
        }
        let answer = self.inner.call(method, params).await;
        if put && answer.is_ok() && !self.marked.replace(true) {
            complete_pending_mark(
                &ViaExecutor::new(Yielding(self.storer)),
                &self.shared,
                &self.did,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        answer
    }
}

/// An acquisition after the removal check must not leave the other holders on the kept vault
/// `false`. Device keys A, B and D are on vault V and listed `true` with #0, their
/// receipts cleared; C keeps #0 on vault W. A's removal passes its check; then D stores #0 on V
/// again (the custody epoch moves); A's write marks every entry on V `false`; D's own mark
/// lands. A's forget finds the key installed since and keeps it.
///
/// V keeps #0, which B (and D) can use: B ends `true` with #0 on V again, as it was before A's
/// removal, which released nothing. A, the device the person removed the key from, has no
/// receipt for the key kept and stays `false` (an under-claim). No entry over-claims.
#[tokio::test]
async fn a_kept_forget_on_a_shared_vault_marks_the_siblings_it_cleared_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let d = custody(&store, 4);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let entropy = 150;
    let did = create(&a, &shared, entropy).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    let d3 = holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let d4 = holding_app(
        &a,
        &shared,
        &did,
        &d,
        &shared,
        entry("Third app", DeviceKind::DesktopApp),
    )
    .await;
    let id = Some(vault_of(&*shared, &did));
    for key_id in ["d1", &d2, &d4] {
        assert_eq!(note_of(&*shared, &scid, key_id), None, "{key_id}");
        assert_eq!(
            holding_of(&a, &*shared, &did, key_id).await,
            (HoldsMaster::Yes, Some(0), id)
        );
    }
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));
    let racing = ViaExecutor::new(StoreAroundRemovalWrite {
        inner: a.rpc(),
        storer: d.rpc(),
        storer_id: d4.clone(),
        shared: theirs_again(&shared),
        did: did.clone(),
        index: 0,
        secret: words::master_key(&seed, 0).unwrap().to_bytes(),
        stored: Cell::new(false),
        marked: Cell::new(false),
    });
    let removed = remove_master(&racing, &theirs_again(&shared), &did, &OsRandom).await;
    assert!(
        matches!(removed, Err(ClientError::CustodyMoved)),
        "a forget that kept a key answers CustodyMoved: {removed:?}"
    );
    assert!(racing.rpc().marked.get(), "D's store and mark ran");
    assert_eq!(
        shared.master_index(&scid).unwrap(),
        Some(0),
        "the removal deleted the key D stored since"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d4).await,
        (HoldsMaster::Yes, Some(0), id),
        "D's store is not marked"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(0), id),
        "B stays `false` although V keeps the key it held"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, "d1").await.0,
        HoldsMaster::No,
        "A has no receipt for the key kept"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d3).await,
        (HoldsMaster::Yes, Some(0), Some(vault_of(&c_vault, &did)))
    );
    // True to the vaults: V and W are two copies. C may remove W's; then V is the only one.
    remove_master(&c, &c_vault, &did, &OsRandom).await.unwrap();
    for app in [&a, &b, &d] {
        let refused = remove_master(app, &theirs_again(&shared), &did, &OsRandom).await;
        assert!(matches!(refused, Err(ClientError::OnlyCopy)), "{refused:?}");
    }
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    assert_eq!(
        note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE),
        None,
        "a refused removal takes its release on the vault's note out"
    );
}

/// A removal cut off after its write, before its forget: its release stays on A's note and on
/// the note of vault V, which A and B share; the record lists every entry on V `false`; V
/// keeps #0; C keeps #0 on vault W. While that release is pending at the custody epoch, B's
/// owed mark writes no `true` on V (an under-claim, never a copy that a forget can still take).
/// An acquisition on V moves the epoch past it: B's mark then lands. A's next removal retires
/// the release it left on V's note with the one on its own note.
#[tokio::test]
async fn a_vault_release_left_by_a_cut_off_removal_holds_until_the_epoch_moves() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let entropy = 151;
    let did = create(&a, &shared, entropy).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let id = vault_of(&*shared, &did);
    // A's removal, cut off: its releases, then its write; no forget.
    let epoch = shared.custody_epoch(&scid).unwrap();
    let cut_off = CustodyNote::released(epoch, &OsRandom);
    for key_id in ["d1", ad4m_identity_client::VAULT_NOTE] {
        assert!(shared
            .swap_custody_note(&scid, key_id, None, Some(&cut_off))
            .unwrap());
    }
    record::write(
        &a,
        &*shared,
        &did,
        &[
            Change::HoldsMaster {
                key_id: "d1".into(),
                holds: HoldsMaster::No,
            },
            Change::VaultEmptied { vault: id },
        ],
        &OsRandom,
    )
    .await
    .unwrap();
    // B's receipt for #0, its mark owed.
    let mut receipt = CustodyNote::owed(0, epoch, &OsRandom);
    if let CustodyNote::MarkOwed { acquired, .. } = &mut receipt {
        *acquired = true;
    }
    assert!(shared
        .swap_custody_note(&scid, &d2, None, Some(&receipt))
        .unwrap());
    complete_pending_mark(&b, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::No, None, None),
        "B marked `true` while a removal of V was pending"
    );
    assert_eq!(note_of(&*shared, &scid, &d2), Some(receipt.clone()));
    // A store on V moves the epoch past the release: it no longer holds.
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));
    shared
        .store_master(
            &scid,
            0,
            ad4m_identity_client::Secret::new(words::master_key(&seed, 0).unwrap().to_bytes()),
        )
        .unwrap();
    complete_pending_mark(&b, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(0), Some(id))
    );
    assert_eq!(
        note_of(&*shared, &scid, &d2),
        None,
        "B's mark met its receipt"
    );
    // A's next removal (C and B are copies; B is on V, so C counts) retires what the cut-off
    // one left.
    remove_master(&a, &*shared, &did, &OsRandom).await.unwrap();
    assert_eq!(
        note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE),
        None,
        "the cut-off removal's release on V's note outlived the next removal"
    );
    let left = note_of(&*shared, &scid, "d1").expect("A's release stands");
    assert_eq!(left.layers().len(), 1, "{left:?}");
    assert_eq!(shared.master_index(&scid).unwrap(), None);
}

/// A step of a [`Stepped`] executor: at the first call of `method` (before it, or after an ok
/// answer when `after`), the shared phase is raised to `set`, then the call waits until the
/// phase reaches `until`.
struct Step {
    method: &'static str,
    after: bool,
    set: u8,
    until: u8,
}

/// An executor that runs its [`Step`]s in order, each once, against a phase shared by the flows
/// a test runs at once ([`tokio::join!`]), and yields before each call.
struct Stepped<'a> {
    inner: &'a Adapted,
    phase: &'a Cell<u8>,
    steps: RefCell<std::collections::VecDeque<Step>>,
}

impl<'a> Stepped<'a> {
    fn new(inner: &'a Adapted, phase: &'a Cell<u8>, steps: Vec<Step>) -> Self {
        Stepped {
            inner,
            phase,
            steps: RefCell::new(steps.into()),
        }
    }

    async fn step(&self, method: &str, after: bool) {
        let next = {
            let mut steps = self.steps.borrow_mut();
            match steps.front() {
                Some(step) if step.method == method && step.after == after => steps.pop_front(),
                _ => None,
            }
        };
        if let Some(step) = next {
            reach(self.phase, step.set);
            until(self.phase, step.until).await;
        }
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for Stepped<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        tokio::task::yield_now().await;
        self.step(method, false).await;
        let answer = self.inner.call(method, params).await;
        if answer.is_ok() {
            self.step(method, true).await;
        }
        answer
    }
}

/// Raises `phase` to `at` (never lowers it).
fn reach(phase: &Cell<u8>, at: u8) {
    if phase.get() < at {
        phase.set(at);
    }
}

/// Waits until `phase` reaches `at`. A flow that ends early never raises it, so the wait has a
/// deadline: the schedule fails with the phase it stopped at instead of hanging.
async fn until(phase: &Cell<u8>, at: u8) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(60);
    while phase.get() < at {
        assert!(
            std::time::Instant::now() < deadline,
            "the schedule stopped at phase {}, waiting for {at}",
            phase.get()
        );
        tokio::task::yield_now().await;
    }
}

/// Device keys A and B on vault V and C on vault W, all listed `true` with #0; B's take of #0
/// on V landed (a receipt in B's note at the custody epoch now), its mark is owed. Answers the
/// did, the scid, B's key id and the epoch of B's receipt.
async fn siblings_with_an_owed_mark(
    a: &Custody,
    b: &Custody,
    c: &Custody,
    shared: &Arc<MemoryVault>,
    c_vault: &MemoryVault,
    entropy: u8,
) -> (String, String, String, u64) {
    let did = create(a, shared, entropy).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        a,
        shared,
        &did,
        b,
        shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        a,
        shared,
        &did,
        c,
        c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let epoch = shared.custody_epoch(&scid).unwrap();
    let mut receipt = CustodyNote::owed(0, epoch, &OsRandom);
    if let CustodyNote::MarkOwed { acquired, .. } = &mut receipt {
        *acquired = true;
    }
    assert!(shared
        .swap_custody_note(&scid, &d2, None, Some(&receipt))
        .unwrap());
    (did, scid, d2, epoch)
}

/// The end state of a race between a removal of V and C's removal of W: at least one copy is
/// left, C's removal was refused (W keeps #0), V is empty and no entry claims a copy on V.
async fn one_copy_left(
    c: &Custody,
    shared: &Arc<MemoryVault>,
    c_vault: &MemoryVault,
    did: &str,
    removed: &Result<u64, ClientError>,
    c_removed: &Result<u64, ClientError>,
) {
    let scid = ad4m_identity_core::scid_of(did).unwrap().to_string();
    assert!(
        shared.master_index(&scid).unwrap().is_some()
            || c_vault.master_index(&scid).unwrap().is_some(),
        "both copies of the master key are gone (V's removal: {removed:?}, C: {c_removed:?})"
    );
    assert!(
        matches!(c_removed, Err(ClientError::OnlyCopy)),
        "C removed the last other copy on a stale mark: {c_removed:?}"
    );
    assert_eq!(c_vault.master_index(&scid).unwrap(), Some(0));
    assert_eq!(shared.master_index(&scid).unwrap(), None, "V was emptied");
    let id = Some(vault_of(&**shared, did));
    let opened = record::read(c, c_vault, did).await.unwrap().unwrap();
    for (key_id, listed) in &opened.record.devices {
        assert!(
            !(listed.holds_master == HoldsMaster::Yes && listed.vault == id),
            "{key_id} claims the copy V no longer keeps: {listed:?}"
        );
    }
}

/// A whole removal inside a mark: B's mark reads the custody epoch e, its receipt for
/// #0, no removal of V pending and #0 kept; then A runs a whole removal of V (V is empty, at a
/// later epoch, and A's release is off V's note again); then B's record write; then C removes W
/// before B's check after its write.
///
/// The snapshot B decided on no longer holds on the version its write builds on: the epoch
/// moved. B writes no `true` on V, so C is refused `OnlyCopy` and W keeps the key.
#[tokio::test]
async fn a_mark_that_read_custody_before_a_whole_removal_of_its_vault_writes_no_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let (did, scid, _, epoch) =
        siblings_with_an_owed_mark(&a, &b, &c, &shared, &c_vault, 152).await;

    let phase = Cell::new(0);
    // 1: B read its snapshot; 2: A's removal is done; 3: B's write landed; 4: C's removal is
    // done.
    let by_a = ViaExecutor::new(Stepped::new(
        a.rpc(),
        &phase,
        vec![Step {
            method: "identity.status",
            after: false,
            set: 0,
            until: 1,
        }],
    ));
    let by_b = ViaExecutor::new(Stepped::new(
        b.rpc(),
        &phase,
        vec![
            Step {
                method: "identity.record",
                after: false,
                set: 1,
                until: 2,
            },
            Step {
                method: "identity.recordPut",
                after: true,
                set: 3,
                until: 4,
            },
        ],
    ));
    let by_c = ViaExecutor::new(Stepped::new(
        c.rpc(),
        &phase,
        vec![Step {
            method: "identity.status",
            after: false,
            set: 0,
            until: 3,
        }],
    ));
    let (removed, marked, c_removed) = tokio::join!(
        async {
            let removed = remove_master(&by_a, &theirs_again(&shared), &did, &OsRandom).await;
            reach(&phase, 2);
            removed
        },
        async {
            let marked =
                complete_pending_mark(&by_b, &theirs_again(&shared), &did, &SystemClock, &OsRandom)
                    .await;
            reach(&phase, 3);
            marked
        },
        async {
            let removed = remove_master(&by_c, &c_vault, &did, &OsRandom).await;
            reach(&phase, 4);
            removed
        },
    );
    assert!(
        shared.custody_epoch(&scid).unwrap() > epoch,
        "A's forget moved the epoch"
    );
    marked.unwrap();
    assert!(removed.is_ok(), "{removed:?}");
    one_copy_left(&c, &shared, &c_vault, &did, &removed, &c_removed).await;
}

/// A removal started after a new store, inside a mark: B's mark reads epoch e, its receipt for #0, no removal
/// of V pending and #0 kept; then another app stores #0 on V again (epoch e+1) and A's removal
/// of V starts at e+1 (its release on V's note reads e+1) and writes its `false`; then B's
/// record write; then C removes W before B's check after its write; then A forgets V.
///
/// A release that read e+1 is no removal pending at e, so only the moved epoch tells B that its
/// snapshot is stale. B writes no `true` on V, so C is refused `OnlyCopy` and W keeps the key.
#[tokio::test]
async fn a_mark_that_read_custody_before_a_store_and_a_removal_of_its_vault_writes_no_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let entropy = 153;
    let (did, scid, _, epoch) =
        siblings_with_an_owed_mark(&a, &b, &c, &shared, &c_vault, entropy).await;
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));

    let phase = Cell::new(0);
    // 1: B read its snapshot; 2: A's write landed; 3: B's write landed; 4: C's removal is done;
    // 5: B's mark is done (A's forget waits for it: two apps reading the record of one vault at
    // once can refuse each other's version, which is not what this test is about).
    let by_a = ViaExecutor::new(Stepped::new(
        a.rpc(),
        &phase,
        vec![Step {
            method: "identity.recordPut",
            after: true,
            set: 2,
            until: 5,
        }],
    ));
    let by_b = ViaExecutor::new(Stepped::new(
        b.rpc(),
        &phase,
        vec![
            Step {
                method: "identity.record",
                after: false,
                set: 1,
                until: 2,
            },
            Step {
                method: "identity.recordPut",
                after: true,
                set: 3,
                until: 4,
            },
        ],
    ));
    let by_c = ViaExecutor::new(Stepped::new(
        c.rpc(),
        &phase,
        vec![Step {
            method: "identity.status",
            after: false,
            set: 0,
            until: 3,
        }],
    ));
    let (removed, marked, c_removed) = tokio::join!(
        async {
            until(&phase, 1).await;
            // Another app on V stores #0 again: the epoch moves to e+1.
            shared
                .store_master(
                    &scid,
                    0,
                    ad4m_identity_client::Secret::new(
                        words::master_key(&seed, 0).unwrap().to_bytes(),
                    ),
                )
                .unwrap();
            assert_eq!(shared.custody_epoch(&scid).unwrap(), epoch + 1);
            remove_master(&by_a, &theirs_again(&shared), &did, &OsRandom).await
        },
        async {
            let marked =
                complete_pending_mark(&by_b, &theirs_again(&shared), &did, &SystemClock, &OsRandom)
                    .await;
            reach(&phase, 3);
            until(&phase, 4).await;
            reach(&phase, 5);
            marked
        },
        async {
            let removed = remove_master(&by_c, &c_vault, &did, &OsRandom).await;
            reach(&phase, 4);
            removed
        },
    );
    marked.unwrap();
    assert!(removed.is_ok(), "{removed:?}");
    one_copy_left(&c, &shared, &c_vault, &did, &removed, &c_removed).await;
}

/// A's removal of V (A, B and D on V, D listed without the key; C on W) whose forget keeps a key
/// stored on V before its write ([`ad4m_identity_client::Forgot::Kept`]). Its write marked B
/// `false`, so it marks B again. Before that mark's record read: D removes V whole (V is empty, at a later epoch).
/// After that mark's write: C removes W.
struct EmptiedUnderMarkAgain<'a> {
    inner: &'a Adapted,
    shared: SharedVault,
    did: String,
    secret: [u8; 32],
    emptier: &'a Adapted,
    remover: &'a Adapted,
    remover_vault: &'a MemoryVault,
    /// Record writes of A's removal that landed: the first is its `false`, the second its own
    /// mark after the forget kept the key.
    puts: Cell<u8>,
    emptied: RefCell<Option<Result<u64, ClientError>>>,
    removed: RefCell<Option<Result<u64, ClientError>>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for EmptiedUnderMarkAgain<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let scid = ad4m_identity_core::scid_of(&self.did).unwrap().to_string();
        let put = method == "identity.recordPut";
        if put && self.puts.get() == 0 {
            // Another app on V stores #0 again: A's forget keeps it.
            self.shared
                .store_master(&scid, 0, ad4m_identity_client::Secret::new(self.secret))
                .unwrap();
        }
        if method == "identity.record" && self.puts.get() == 2 && self.emptied.borrow().is_none() {
            let emptied = remove_master(
                &ViaExecutor::new(Yielding(self.emptier)),
                &self.shared,
                &self.did,
                &OsRandom,
            )
            .await;
            *self.emptied.borrow_mut() = Some(emptied);
        }
        let answer = self.inner.call(method, params).await;
        if put && answer.is_ok() {
            self.puts.set(self.puts.get() + 1);
            if self.puts.get() == 3 && self.removed.borrow().is_none() {
                let removed = remove_master(
                    &ViaExecutor::new(Yielding(self.remover)),
                    self.remover_vault,
                    &self.did,
                    &OsRandom,
                )
                .await;
                *self.removed.borrow_mut() = Some(removed);
            }
        }
        answer
    }
}

/// A whole removal inside the re-mark after a kept forget: the re-mark reads the custody epoch, the
/// key V keeps and no removal of V pending; then D removes V whole (V is empty, at a later
/// epoch, and D's release is off V's note again); then its record write; then C removes W before
/// its check after the write.
///
/// The snapshot no longer holds on the version the write builds on: the epoch moved. B is not
/// marked `true` on V, so C is refused `OnlyCopy` and W keeps the key.
#[tokio::test]
async fn a_re_mark_after_a_kept_forget_that_read_custody_before_a_whole_removal_writes_no_copy() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let d = custody(&store, 4);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let entropy = 154;
    let did = create(&a, &shared, entropy).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    for (app, vault, name) in [(&b, &*shared, "Other app"), (&c, &c_vault, "Desk")] {
        holding_app(
            &a,
            &shared,
            &did,
            app,
            vault,
            entry(name, DeviceKind::DesktopApp),
        )
        .await;
    }
    // D shares V, listed without the key: no entry the removal clears, so its note is none
    // that the re-mark reads.
    link_app(
        &a,
        &shared,
        &did,
        &d,
        entry("Third app", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));
    let racing = ViaExecutor::new(EmptiedUnderMarkAgain {
        inner: a.rpc(),
        shared: theirs_again(&shared),
        did: did.clone(),
        secret: words::master_key(&seed, 0).unwrap().to_bytes(),
        emptier: d.rpc(),
        remover: c.rpc(),
        remover_vault: &c_vault,
        puts: Cell::new(0),
        emptied: RefCell::new(None),
        removed: RefCell::new(None),
    });
    let kept = remove_master(&racing, &theirs_again(&shared), &did, &OsRandom).await;
    racing
        .rpc()
        .emptied
        .borrow_mut()
        .take()
        .expect("D's removal ran before the re-mark's record read")
        .unwrap();
    // C's removal ran after the re-mark's write, or, when no write came, now.
    let removed_while_racing = racing.rpc().removed.borrow_mut().take();
    let c_removed = match removed_while_racing {
        Some(removed) => removed,
        None => remove_master(&c, &c_vault, &did, &OsRandom).await,
    };
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    // The forget that kept a key answers `CustodyMoved`, though D's whole removal emptied V
    // after it.
    assert!(
        matches!(kept, Err(ClientError::CustodyMoved)),
        "a forget that kept a key answers CustodyMoved: {kept:?}"
    );
    one_copy_left(&c, &shared, &c_vault, &did, &kept, &c_removed).await;
}

/// A removal that stops for good after its record write (the app is closed): its future is
/// dropped there, with its releases on the device's note and on the vault's note.
struct CutAfterWrite<'a> {
    inner: &'a Adapted,
    cut: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for CutAfterWrite<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && answer.is_ok() {
            self.cut.set(true);
            std::future::pending::<()>().await;
        }
        answer
    }
}

/// A removal of `inner`'s copy that stops for good after its `false` write, before its forget:
/// the release stays on the device's note. The one on the vault's note is taken out, so what
/// the caller then checks rests on the device's own release.
async fn cut_before_forget(inner: &Adapted, vault: &dyn Vault, did: &str) {
    let cut = ViaExecutor::new(CutAfterWrite {
        inner,
        cut: Cell::new(false),
    });
    tokio::select! {
        removed = remove_master(&cut, vault, did, &OsRandom) => {
            panic!("the removal was not cut off: {removed:?}")
        }
        () = async {
            while !cut.rpc().cut.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let scid = ad4m_identity_core::scid_of(did).unwrap();
    let left = vault
        .custody_note(scid, ad4m_identity_client::VAULT_NOTE)
        .unwrap();
    assert!(vault
        .swap_custody_note(scid, ad4m_identity_client::VAULT_NOTE, left.as_ref(), None)
        .unwrap());
}

/// A removal whose forget fails releases nothing: its error is the answer, its releases are
/// taken out, and the entries its write marked `false` are marked from the vault again: the
/// other app's on the same vault at once, this device's by the next refresh, which proves a
/// fact newer than the removal's "keeps none". So another holder's only-copy check counts the
/// copy the vault still keeps.
#[tokio::test]
async fn a_removal_whose_forget_fails_releases_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 158).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let stopped = FaultVault::new(shared.clone());
    stopped
        .fail_forget
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let failed = remove_master(&a, &stopped, &did, &OsRandom).await;
    assert!(matches!(failed, Err(ClientError::Vault(_))), "{failed:?}");
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    assert!(
        matches!(
            note_of(&*shared, &scid, "d1"),
            Some(CustodyNote::MarkOwed { acquired: true, .. })
        ),
        "the release stayed, or no mark is owed"
    );
    assert_eq!(
        note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE),
        None
    );
    let refreshed = refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(proven_index(&a, &*shared, &did, "d1").await, Some(0));
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
    let id = Some(vault_of(&*shared, &did));
    for key_id in ["d1", &d2] {
        assert_eq!(
            holding_of(&c, &c_vault, &did, key_id).await,
            (HoldsMaster::Yes, Some(0), id),
            "{key_id}"
        );
    }
    // The kept copy counts, by the devices' own word too: C may remove its own.
    remove_master(&c, &c_vault, &did, &OsRandom).await.unwrap();
}

/// A removal's write says "keeps none" with a counter above the proven fact the vault keeps.
/// When its forget then fails, that fact can no longer be written: the mark stays owed, and the
/// next refresh proves a newer one, so another holder's only-copy check counts this copy.
#[tokio::test]
async fn a_refresh_proves_custody_again_after_a_removal_that_failed() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 3);
    let vault = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &vault, 202).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let stopped = FaultVault::new(vault.clone());
    stopped
        .fail_forget
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let failed = remove_master(&a, &stopped, &did, &OsRandom).await;
    assert!(matches!(failed, Err(ClientError::Vault(_))), "{failed:?}");

    let repaired = refresh_master(&a, &*vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Repaired { index: 0, record } = repaired else {
        panic!("expected the repair, got {repaired:?}");
    };
    record.unwrap();
    assert_eq!(proven_index(&a, &*vault, &did, "d1").await, Some(0));
    assert_eq!(note_of(&*vault, &scid, "d1"), None);
    remove_master(&c, &c_vault, &did, &OsRandom).await.unwrap();
}

/// A removal's record write can land and still answer an error (the answer lost). Nothing was
/// released, so the entries it marked `false` are marked from the vault again, as after a
/// failed forget.
#[tokio::test]
async fn a_removal_whose_write_answer_is_lost_marks_the_entries_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 204).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    a.fake().lose_record_put_answer.set(true);
    let failed = remove_master(&a, &*shared, &did, &OsRandom).await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
        "{failed:?}"
    );
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(0), Some(vault_of(&*shared, &did)))
    );
    let refreshed = refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
        "{refreshed:?}"
    );
    assert_eq!(proven_index(&a, &*shared, &did, "d1").await, Some(0));
}

/// The record store goes down at a removal's clearing write: `after` runs once that write is
/// committed, and every later record read and write fails. With `lose_answer` the committed
/// write answers the failure too. `before` runs right before that write.
struct DownAfterClearing<'a> {
    inner: &'a Adapted,
    lose_answer: bool,
    before: Option<(&'a Custody, &'a MemoryVault, String)>,
    after: &'a dyn Fn(),
    down: Cell<bool>,
}

impl<'a> DownAfterClearing<'a> {
    fn new(inner: &'a Adapted, lose_answer: bool) -> Self {
        DownAfterClearing {
            inner,
            lose_answer,
            before: None,
            after: &|| (),
            down: Cell::new(false),
        }
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for DownAfterClearing<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let down = || RpcError {
            code: 503,
            message: "unavailable: the store is down".into(),
        };
        let record = method == "identity.record" || method == "identity.recordPut";
        if record && self.down.get() {
            return Err(down());
        }
        let put = method == "identity.recordPut";
        if let (true, Some((app, vault, did))) = (put, &self.before) {
            refresh_master(*app, *vault, did, &SystemClock, &OsRandom)
                .await
                .unwrap();
        }
        let answer = self.inner.call(method, params).await;
        if put && answer.is_ok() {
            self.down.set(true);
            (self.after)();
            if self.lose_answer {
                return Err(down());
            }
        }
        answer
    }
}

/// Two apps `a` and `b` on one vault and a third holder `c` on its own, all listed holding.
struct SharedPair {
    a: Custody,
    b: Custody,
    c: Custody,
    shared: Arc<MemoryVault>,
    c_vault: MemoryVault,
    did: String,
    scid: String,
    /// `b`'s device key id.
    d2: String,
}

impl SharedPair {
    async fn new(entropy: u8) -> Self {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let b = custody(&store, 2);
        let c = custody(&store, 3);
        let shared = Arc::new(MemoryVault::new());
        let c_vault = MemoryVault::new();
        let did = create(&a, &shared, entropy).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let d2 = holding_app(
            &a,
            &shared,
            &did,
            &b,
            &shared,
            entry("Other app", DeviceKind::DesktopApp),
        )
        .await;
        holding_app(
            &a,
            &shared,
            &did,
            &c,
            &c_vault,
            entry("Desk", DeviceKind::DesktopApp),
        )
        .await;
        SharedPair {
            a,
            b,
            c,
            shared,
            c_vault,
            did,
            scid,
            d2,
        }
    }

    async fn holding(&self, key_id: &str) -> HoldsMaster {
        holding_of(&self.c, &self.c_vault, &self.did, key_id)
            .await
            .0
    }

    async fn refresh(&self, app: &Custody) -> Refreshed {
        refresh_master(app, &*self.shared, &self.did, &SystemClock, &OsRandom)
            .await
            .unwrap()
    }

    /// `b`'s own refresh lists it on the shared vault again, with its own proof, and leaves
    /// nothing owed.
    async fn sibling_repairs(&self) {
        let refreshed = self.refresh(&self.b).await;
        assert!(
            matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
            "{refreshed:?}"
        );
        assert_eq!(
            holding_of(&self.c, &self.c_vault, &self.did, &self.d2).await,
            (
                HoldsMaster::Yes,
                Some(0),
                Some(vault_of(&*self.shared, &self.did))
            )
        );
        assert_eq!(
            proven_index(&self.b, &*self.shared, &self.did, &self.d2).await,
            Some(0)
        );
        assert_eq!(note_of(&*self.shared, &self.scid, &self.d2), None);
    }
}

/// The clearing write lands, its answer is lost, and the store stays down while the removal
/// marks the entries again. The other app on the vault still gets its entry back: the removal
/// left it an owed mark, which its own refresh makes.
#[tokio::test]
async fn a_removal_that_cannot_mark_a_sibling_again_leaves_it_owed() {
    let pair = SharedPair::new(206).await;
    let down = ViaExecutor::new(DownAfterClearing::new(pair.a.rpc(), true));
    let failed = remove_master(&down, &*pair.shared, &pair.did, &OsRandom).await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
        "{failed:?}"
    );
    assert_eq!(pair.holding(&pair.d2).await, HoldsMaster::No);
    pair.sibling_repairs().await;
    let own = pair.refresh(&pair.a).await;
    assert!(
        matches!(own, Refreshed::Repaired { record: Ok(_), .. }),
        "{own:?}"
    );
    assert_eq!(pair.holding("d1").await, HoldsMaster::Yes);
}

/// The same when the forget fails and the store is down for the marks after it.
#[tokio::test]
async fn a_failed_forget_that_cannot_mark_a_sibling_again_leaves_it_owed() {
    let pair = SharedPair::new(207).await;
    let stopped = FaultVault::new(pair.shared.clone());
    stopped
        .fail_forget
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let down = ViaExecutor::new(DownAfterClearing::new(pair.a.rpc(), false));
    let failed = remove_master(&down, &stopped, &pair.did, &OsRandom).await;
    assert!(matches!(failed, Err(ClientError::Vault(_))), "{failed:?}");
    assert_eq!(pair.holding(&pair.d2).await, HoldsMaster::No);
    pair.sibling_repairs().await;
}

/// The same when the forget keeps a key installed since and the store is down for the marks.
#[tokio::test]
async fn a_kept_removal_that_cannot_mark_a_sibling_again_leaves_it_owed() {
    let pair = SharedPair::new(208).await;
    let seed = words::seed(&words::from_entropy(&[208; 16]));
    let secret = words::master_key(&seed, 0).unwrap().to_bytes();
    let again = || {
        pair.shared
            .store_master(&pair.scid, 0, ad4m_identity_client::Secret::new(secret))
            .unwrap();
    };
    let down = ViaExecutor::new(DownAfterClearing {
        after: &again,
        ..DownAfterClearing::new(pair.a.rpc(), false)
    });
    let failed = remove_master(&down, &*pair.shared, &pair.did, &OsRandom).await;
    assert!(failed.is_err(), "{failed:?}");
    assert_eq!(pair.shared.master_index(&pair.scid).unwrap(), Some(0));
    assert_eq!(pair.holding(&pair.d2).await, HoldsMaster::No);
    pair.sibling_repairs().await;
}

/// A forget that keeps a newer key: what the removal owes the other app moves to that key's
/// index, the one its refresh can then make.
#[tokio::test]
async fn a_kept_newer_key_moves_what_a_sibling_is_owed_to_it() {
    let pair = SharedPair::new(213).await;
    let seed = words::seed(&words::from_entropy(&[213; 16]));
    let secret = words::master_key(&seed, 1).unwrap().to_bytes();
    let newer = || {
        pair.shared
            .store_master(&pair.scid, 1, ad4m_identity_client::Secret::new(secret))
            .unwrap();
    };
    let down = ViaExecutor::new(DownAfterClearing {
        after: &newer,
        ..DownAfterClearing::new(pair.a.rpc(), false)
    });
    remove_master(&down, &*pair.shared, &pair.did, &OsRandom)
        .await
        .unwrap_err();
    let owed = note_of(&*pair.shared, &pair.scid, &pair.d2);
    assert!(
        matches!(
            owed,
            Some(CustodyNote::MarkOwed {
                index: 1,
                acquired: true,
                ..
            })
        ),
        "{owed:?}"
    );
}

/// Once the first record put landed, another device writes `true` for `b` with no vault.
struct StrayTrueAfterClearing<'a> {
    inner: &'a Adapted,
    pair: &'a SharedPair,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for StrayTrueAfterClearing<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && answer.is_ok() && !self.done.replace(true) {
            let stray = [Change::HoldsMaster {
                key_id: self.pair.d2.clone(),
                holds: HoldsMaster::Yes,
            }];
            record::write(
                &self.pair.c,
                &self.pair.c_vault,
                &self.pair.did,
                &stray,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        answer
    }
}

/// Any linked device can write `true` on an entry, so that is not the mark a removal owes: the
/// removal that released nothing writes its own before it takes the receipt out.
#[tokio::test]
async fn a_stray_true_does_not_drop_what_a_sibling_is_owed() {
    let pair = SharedPair::new(220).await;
    let stopped = FaultVault::new(pair.shared.clone());
    stopped
        .fail_forget
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let stray = ViaExecutor::new(StrayTrueAfterClearing {
        inner: pair.a.rpc(),
        pair: &pair,
        done: Cell::new(false),
    });
    let failed = remove_master(&stray, &stopped, &pair.did, &OsRandom).await;
    assert!(matches!(failed, Err(ClientError::Vault(_))), "{failed:?}");
    assert!(stray.rpc().done.get());
    assert_eq!(
        holding_of(&pair.c, &pair.c_vault, &pair.did, &pair.d2).await,
        (
            HoldsMaster::Yes,
            Some(0),
            Some(vault_of(&*pair.shared, &pair.did))
        )
    );
    assert_eq!(note_of(&*pair.shared, &pair.scid, &pair.d2), None);
}

/// The other app refreshes between the owed mark and the clearing write, while its entry still
/// says `true`: the removal is pending, so the refresh keeps what is owed.
#[tokio::test]
async fn a_sibling_refresh_before_the_clearing_write_keeps_what_is_owed() {
    let pair = SharedPair::new(209).await;
    let down = ViaExecutor::new(DownAfterClearing {
        before: Some((&pair.b, &*pair.shared, pair.did.clone())),
        ..DownAfterClearing::new(pair.a.rpc(), true)
    });
    let failed = remove_master(&down, &*pair.shared, &pair.did, &OsRandom).await;
    assert!(failed.is_err(), "{failed:?}");
    assert_eq!(pair.holding(&pair.d2).await, HoldsMaster::No);
    pair.sibling_repairs().await;
}

/// Between a removal's custody check and its clearing write: the other app on the vault stores
/// the key again (`again`; without it, its refresh takes a waiting delivery and stores it
/// itself) and refreshes. Then the removal stops for good after the first write the store takes.
struct StoredBeforeClearing<'a> {
    inner: &'a Adapted,
    pair: &'a SharedPair,
    again: Option<[u8; 32]>,
    fired: Cell<bool>,
    cut: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for StoredBeforeClearing<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let put = method == "identity.recordPut";
        if put && !self.fired.replace(true) {
            if let Some(secret) = self.again {
                self.pair
                    .shared
                    .store_master(
                        &self.pair.scid,
                        0,
                        ad4m_identity_client::Secret::new(secret),
                    )
                    .unwrap();
            }
            self.pair.refresh(&self.pair.b).await;
        }
        let answer = self.inner.call(method, params).await;
        if put && answer.is_ok() {
            self.cut.set(true);
            std::future::pending::<()>().await;
        }
        answer
    }
}

/// A store between a removal's custody check and its clearing write ends the removal's release
/// on the vault, so the other app's refresh runs as usual while its entry still says `true`. It
/// must not drop what the removal owes it without a record write of its own: the clearing write
/// would then commit, and a removal that stops there leaves the entry `false` for good. Both
/// ways: a repair that finds the entry met already, and a take of a waiting delivery that does.
#[tokio::test]
async fn a_store_before_the_clearing_write_does_not_lose_what_a_sibling_is_owed() {
    for (entropy, waiting) in [(214u8, false), (215u8, true)] {
        let pair = SharedPair::new(entropy).await;
        let again = if waiting {
            let asked = ask_for_master(&pair.b, None).await.unwrap();
            let listed = pair.a.requests(0).await.unwrap();
            let request = listed.iter().find(|r| r.id == asked).unwrap();
            answer(
                &pair.a,
                &*pair.shared,
                &pair.did,
                request,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
            None
        } else {
            let seed = words::seed(&words::from_entropy(&[entropy; 16]));
            Some(words::master_key(&seed, 0).unwrap().to_bytes())
        };
        let cut = ViaExecutor::new(StoredBeforeClearing {
            inner: pair.a.rpc(),
            pair: &pair,
            again,
            fired: Cell::new(false),
            cut: Cell::new(false),
        });
        tokio::select! {
            removed = remove_master(&cut, &*pair.shared, &pair.did, &OsRandom) => {
                panic!("the removal was not cut off: {removed:?}")
            }
            () = async {
                while !cut.rpc().cut.get() {
                    tokio::task::yield_now().await;
                }
            } => {}
        }
        // The next custody change ends the cut-off removal's release.
        pair.shared.reserve_removal(&pair.scid).unwrap();
        pair.refresh(&pair.b).await;
        assert_eq!(
            pair.holding(&pair.d2).await,
            HoldsMaster::Yes,
            "waiting delivery: {waiting}"
        );
        assert_eq!(
            proven_index(&pair.b, &*pair.shared, &pair.did, &pair.d2).await,
            Some(0)
        );
    }
}

/// What a removal owes another app needs that app's own signed word that it keeps the key in
/// this vault. Any linked device can write the entry's `holdsMaster` and `vault`, so an app that
/// never took the key, or took it into another vault, gets nothing from an edited entry: its
/// refresh proves no holding. An app that did take it into this vault is owed its mark.
#[tokio::test]
async fn a_removal_owes_only_a_sibling_whose_own_fact_names_this_vault() {
    #[derive(Clone, Copy, Debug, PartialEq)]
    enum Took {
        Nothing,
        Elsewhere,
        Here,
    }
    for (entropy, took) in [
        (216u8, Took::Nothing),
        (217, Took::Elsewhere),
        (218, Took::Here),
    ] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let b = custody(&store, 2);
        let c = custody(&store, 3);
        let shared = Arc::new(MemoryVault::new());
        let b_vault = MemoryVault::new();
        let c_vault = MemoryVault::new();
        let did = create(&a, &shared, entropy).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let other = entry("Other app", DeviceKind::DesktopApp);
        let d2 = match took {
            Took::Nothing => link_app(&a, &shared, &did, &b, other.clone(), true).await,
            Took::Elsewhere => holding_app(&a, &shared, &did, &b, &b_vault, other.clone()).await,
            Took::Here => holding_app(&a, &shared, &did, &b, &shared, other.clone()).await,
        };
        // The other copy that lets the removal pass its check.
        holding_app(
            &a,
            &shared,
            &did,
            &c,
            &c_vault,
            entry("Desk", DeviceKind::DesktopApp),
        )
        .await;
        let mut edited = other;
        (edited.holds_master, edited.master_index, edited.vault) =
            (HoldsMaster::Yes, Some(0), Some(vault_of(&*shared, &did)));
        record::write(
            &c,
            &c_vault,
            &did,
            &[Change::Device {
                key_id: d2.clone(),
                entry: edited,
            }],
            &OsRandom,
        )
        .await
        .unwrap();

        let down = ViaExecutor::new(DownAfterClearing::new(a.rpc(), true));
        remove_master(&down, &*shared, &did, &OsRandom)
            .await
            .unwrap_err();
        assert_eq!(mark_of(&c, &c_vault, &did, &d2).await.0, HoldsMaster::No);
        let owed = note_of(&*shared, &scid, &d2);
        assert_eq!(owed.is_some(), took == Took::Here, "{took:?}: {owed:?}");
        refresh_master(&b, &*shared, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let (holds, proven) = match took {
            Took::Here => (HoldsMaster::Yes, true),
            _ => (HoldsMaster::No, false),
        };
        assert_eq!(mark_of(&c, &c_vault, &did, &d2).await.0, holds, "{took:?}");
        let proof = proven_index(&c, &c_vault, &did, &d2).await;
        let opened = record::read(&c, &c_vault, &did).await.unwrap().unwrap();
        let named = opened.record.devices[&d2]
            .holder_fact
            .as_ref()
            .and_then(|fact| fact.vault);
        assert_eq!(
            proof.is_some() && named == Some(vault_of(&*shared, &did)),
            proven,
            "{took:?}: {proof:?} {named:?}"
        );
    }
}

/// The removing app's own mark comes back under the same rule as another app's: a removal that
/// releases nothing owes it a receipt only when its own signed word says that it keeps a key in
/// this vault. An app that never took the key, or took it into another vault, gets nothing from
/// an edited entry. One that did take it into this vault gets its mark back.
#[tokio::test]
async fn a_failed_removal_owes_its_own_device_only_on_its_own_fact() {
    #[derive(Clone, Copy, Debug, PartialEq)]
    enum Took {
        Nothing,
        Elsewhere,
        Here,
    }
    for (entropy, took) in [
        (225u8, Took::Nothing),
        (226, Took::Elsewhere),
        (227, Took::Here),
    ] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let b = custody(&store, 2);
        let c = custody(&store, 3);
        let shared = Arc::new(MemoryVault::new());
        let b_vault = MemoryVault::new();
        let c_vault = MemoryVault::new();
        let did = create(&a, &shared, entropy).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let other = entry("Other app", DeviceKind::DesktopApp);
        let d2 = match took {
            Took::Nothing => link_app(&a, &shared, &did, &b, other.clone(), true).await,
            Took::Elsewhere => holding_app(&a, &shared, &did, &b, &b_vault, other.clone()).await,
            Took::Here => holding_app(&a, &shared, &did, &b, &shared, other.clone()).await,
        };
        // The other copy that lets the removal pass its check.
        let desk = entry("Desk", DeviceKind::DesktopApp);
        holding_app(&a, &shared, &did, &c, &c_vault, desk).await;
        let mut edited = other;
        (edited.holds_master, edited.master_index, edited.vault) =
            (HoldsMaster::Yes, Some(0), Some(vault_of(&*shared, &did)));
        record::write(
            &c,
            &c_vault,
            &did,
            &[Change::Device {
                key_id: d2.clone(),
                entry: edited,
            }],
            &OsRandom,
        )
        .await
        .unwrap();

        let down = ViaExecutor::new(DownAfterClearing::new(b.rpc(), true));
        remove_master(&down, &*shared, &did, &OsRandom)
            .await
            .unwrap_err();
        assert_eq!(mark_of(&c, &c_vault, &did, &d2).await.0, HoldsMaster::No);
        let owed = note_of(&*shared, &scid, &d2);
        assert_eq!(owed.is_some(), took == Took::Here, "{took:?}: {owed:?}");
        refresh_master(&b, &*shared, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let holds = match took {
            Took::Here => HoldsMaster::Yes,
            _ => HoldsMaster::No,
        };
        assert_eq!(mark_of(&c, &c_vault, &did, &d2).await.0, holds, "{took:?}");
        let proof = proven_index(&c, &c_vault, &did, &d2).await;
        assert_eq!(proof.is_some(), took == Took::Here, "{took:?}: {proof:?}");
    }
}

/// Without a note, a listed `true` is written again only on the device's own signed word that it
/// keeps a key in this vault. Any linked device can write the entry's `holdsMaster`, `vault` and
/// `masterIndex`, so an app on the vault that never took the key, or took it into another vault,
/// proves no holding from an edited entry. An app that did take it into this vault is carried to
/// the index the vault keeps.
#[tokio::test]
async fn a_listed_true_without_a_note_needs_the_devices_own_fact() {
    #[derive(Clone, Copy, Debug, PartialEq)]
    enum Took {
        Nothing,
        Elsewhere,
        Here,
    }
    for (entropy, took, index) in [
        (219u8, Took::Nothing, None),
        (220, Took::Nothing, Some(7)),
        (221, Took::Elsewhere, None),
        (222, Took::Here, None),
    ] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let b = custody(&store, 2);
        let shared = Arc::new(MemoryVault::new());
        let b_vault = MemoryVault::new();
        let did = create(&a, &shared, entropy).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let other = entry("Other app", DeviceKind::DesktopApp);
        let d2 = match took {
            Took::Nothing => link_app(&a, &shared, &did, &b, other.clone(), true).await,
            Took::Elsewhere => holding_app(&a, &shared, &did, &b, &b_vault, other.clone()).await,
            Took::Here => holding_app(&a, &shared, &did, &b, &shared, other.clone()).await,
        };
        let here = Some(vault_of(&*shared, &did));
        let mut edited = other;
        (edited.holds_master, edited.master_index, edited.vault) = (HoldsMaster::Yes, index, here);
        record::write(
            &a,
            &*shared,
            &did,
            &[Change::Device {
                key_id: d2.clone(),
                entry: edited,
            }],
            &OsRandom,
        )
        .await
        .unwrap();
        assert_eq!(note_of(&*shared, &scid, &d2), None);
        let before = record::read(&a, &*shared, &did).await.unwrap().unwrap();

        let refreshed = refresh_master(&b, &*shared, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let after = record::read(&a, &*shared, &did).await.unwrap().unwrap();
        let case = format!("{took:?} {index:?}: {refreshed:?}");
        if took == Took::Here {
            assert!(
                matches!(refreshed, Refreshed::Repaired { record: Ok(_), .. }),
                "{case}"
            );
            assert_eq!(
                holding_of(&a, &*shared, &did, &d2).await,
                (HoldsMaster::Yes, Some(0), here),
                "{case}"
            );
            assert_eq!(
                proven_index(&a, &*shared, &did, &d2).await,
                Some(0),
                "{case}"
            );
        } else {
            assert!(matches!(refreshed, Refreshed::Current), "{case}");
            assert_eq!(after.version, before.version, "{case}");
            assert_eq!(
                after.record.devices[&d2], before.record.devices[&d2],
                "{case}"
            );
        }
    }
}

/// The legitimate no-note repair on a stale recovery pair. Apps A and B share a vault and both
/// hold #0. A rotates and its record write fails: the vault keeps #1, the pair is stale and B's
/// entry still says #0, with B's own fact for #0 on this vault. B has no note. Its refresh
/// re-attests the pair, carries its entry to #1 and proves it.
#[tokio::test]
async fn a_listed_holder_without_a_note_reattests_a_stale_pair() {
    let pair = SharedPair::new(223).await;
    let words = words::from_entropy(&[223; 16]);
    pair.a.fake().refuse_record_puts.set(1);
    let rotated = rotate(
        &pair.a,
        &*pair.shared,
        &pair.did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(rotated.record.is_err(), "{:?}", rotated.record);
    assert_eq!(note_of(&*pair.shared, &pair.scid, &pair.d2), None);
    let opened = record::read(&pair.b, &*pair.shared, &pair.did)
        .await
        .unwrap()
        .unwrap();
    assert!(opened.recovery.is_none() && opened.recovery_key.is_some());

    let refreshed = pair.refresh(&pair.b).await;
    assert!(
        matches!(
            refreshed,
            Refreshed::Repaired {
                index: 1,
                record: Ok(_)
            }
        ),
        "{refreshed:?}"
    );
    let opened = record::read(&pair.b, &*pair.shared, &pair.did)
        .await
        .unwrap()
        .unwrap();
    assert!(opened.recovery.is_some(), "the pair is attested by #1");
    assert_eq!(
        mark_of(&pair.b, &*pair.shared, &pair.did, &pair.d2).await,
        (HoldsMaster::Yes, Some(1))
    );
    assert_eq!(
        proven_index(&pair.b, &*pair.shared, &pair.did, &pair.d2).await,
        Some(1)
    );
}

/// A removal cut off right after its clearing write. Its release on the vault keeps every mark
/// from `true` until the custody epoch moves (here a later removal's reservation); then the
/// other app's refresh makes the mark the removal left it.
#[tokio::test]
async fn a_removal_cut_off_after_clearing_leaves_a_sibling_owed() {
    let pair = SharedPair::new(210).await;
    let cut = ViaExecutor::new(CutAfterWrite {
        inner: pair.a.rpc(),
        cut: Cell::new(false),
    });
    tokio::select! {
        removed = remove_master(&cut, &*pair.shared, &pair.did, &OsRandom) => {
            panic!("the removal was not cut off: {removed:?}")
        }
        () = async {
            while !cut.rpc().cut.get() {
                tokio::task::yield_now().await;
            }
        } => {}
    }
    let pending = pair.refresh(&pair.b).await;
    assert!(matches!(pending, Refreshed::Current), "{pending:?}");
    assert_eq!(pair.holding(&pair.d2).await, HoldsMaster::No);
    pair.shared.reserve_removal(&pair.scid).unwrap();
    pair.sibling_repairs().await;
}

/// A removal that finishes leaves the other app nothing owed, also what an earlier attempt that
/// failed left it: the same key kept again later is not the other app's by that.
#[tokio::test]
async fn a_finished_removal_leaves_no_sibling_owed() {
    let pair = SharedPair::new(211).await;
    let down = ViaExecutor::new(DownAfterClearing::new(pair.a.rpc(), true));
    remove_master(&down, &*pair.shared, &pair.did, &OsRandom)
        .await
        .unwrap_err();
    remove_master(&pair.a, &*pair.shared, &pair.did, &OsRandom)
        .await
        .unwrap();
    assert_eq!(note_of(&*pair.shared, &pair.scid, &pair.d2), None);
    let seed = words::seed(&words::from_entropy(&[211; 16]));
    let secret = words::master_key(&seed, 0).unwrap().to_bytes();
    pair.shared
        .store_master(&pair.scid, 0, ad4m_identity_client::Secret::new(secret))
        .unwrap();
    let refreshed = pair.refresh(&pair.b).await;
    assert!(matches!(refreshed, Refreshed::Current), "{refreshed:?}");
    assert_eq!(pair.holding(&pair.d2).await, HoldsMaster::No);
}

/// What a removal owes another app goes under that app's open intents and never over its
/// release.
#[tokio::test]
async fn a_removal_never_owes_over_a_sibling_release() {
    for released in [true, false] {
        let pair = SharedPair::new(212).await;
        let theirs = if released {
            CustodyNote::released(0, &OsRandom)
        } else {
            CustodyNote::owed(0, 0, &OsRandom)
        };
        assert!(pair
            .shared
            .swap_custody_note(&pair.scid, &pair.d2, None, Some(&theirs))
            .unwrap());
        let down = ViaExecutor::new(DownAfterClearing::new(pair.a.rpc(), true));
        remove_master(&down, &*pair.shared, &pair.did, &OsRandom)
            .await
            .unwrap_err();
        let layers = note_of(&*pair.shared, &pair.scid, &pair.d2)
            .unwrap()
            .layers();
        assert_eq!(layers[0], theirs);
        if released {
            assert_eq!(layers.len(), 1, "{layers:?}");
        } else {
            assert!(
                matches!(layers[1..], [CustodyNote::MarkOwed { acquired: true, .. }]),
                "{layers:?}"
            );
        }
    }
}

/// Right before a removal's first record write, another holder removes its own copy: the write
/// is stale, and on the newer version the removal is of the only copy.
struct LastOtherGoes<'a> {
    inner: &'a Adapted,
    other: &'a Custody,
    other_vault: &'a MemoryVault,
    did: String,
    fired: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for LastOtherGoes<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" && !self.fired.replace(true) {
            remove_master(self.other, self.other_vault, &self.did, &OsRandom)
                .await
                .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// A removal refused on a newer version wrote nothing: nothing is marked again and no mark is
/// owed, whatever the stale version it first built on listed.
#[tokio::test]
async fn a_removal_refused_after_a_stale_write_owes_no_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 205).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let sibling = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let racing = ViaExecutor::new(LastOtherGoes {
        inner: a.rpc(),
        other: &c,
        other_vault: &c_vault,
        did: did.clone(),
        fired: Cell::new(false),
    });
    let puts = a.fake().record_puts.get();
    let refused = remove_master(&racing, &*shared, &did, &OsRandom).await;
    assert!(matches!(refused, Err(ClientError::OnlyCopy)), "{refused:?}");
    assert!(
        racing.rpc().fired.get(),
        "the other holder removed its copy"
    );
    assert_eq!(
        a.fake().record_puts.get(),
        puts + 1,
        "the stale write alone: no mark is written again"
    );
    assert_eq!(note_of(&*shared, &scid, "d1"), None);
    assert_eq!(note_of(&*shared, &scid, &sibling), None);
}

/// Right after a removal's record write: the same master is stored in the vault again (another
/// app's take), so the forget keeps it, and the store refuses the next record write.
struct StoredUnderRemoval<'a> {
    inner: &'a Adapted,
    vault: Arc<MemoryVault>,
    scid: String,
    secret: [u8; 32],
    fired: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for StoredUnderRemoval<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && answer.is_ok() && !self.fired.replace(true) {
            self.vault
                .store_master(
                    &self.scid,
                    0,
                    ad4m_identity_client::Secret::new(self.secret),
                )
                .unwrap();
            self.inner.rpc().refuse_record_put.set(true);
        }
        answer
    }
}

/// A removal whose forget kept a key marks this device and then the other entries on the vault
/// again. A failure of the first does not leave the others `false`.
#[tokio::test]
async fn a_kept_removal_marks_the_other_apps_again_when_its_own_mark_fails() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 203).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let seed = words::seed(&words::from_entropy(&[203; 16]));
    let racing = ViaExecutor::new(StoredUnderRemoval {
        inner: a.rpc(),
        vault: shared.clone(),
        scid,
        secret: words::master_key(&seed, 0).unwrap().to_bytes(),
        fired: Cell::new(false),
    });
    let failed = remove_master(&racing, &*shared, &did, &OsRandom).await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
        "{failed:?}"
    );
    assert_eq!(
        holding_of(&c, &c_vault, &did, &d2).await,
        (HoldsMaster::Yes, Some(0), Some(vault_of(&*shared, &did)))
    );
}

/// A removal whose acknowledgement of a waiting master-key message fails releases nothing, as
/// a failed forget: the key stays, its releases are taken out, and the entries its write
/// marked `false` are marked from the vault again: the other app's on the same vault at once,
/// this device's by the next refresh, which takes the waiting message and proves a newer fact.
/// The retry removes the key, and no message is left to bring it back.
#[tokio::test]
async fn a_removal_whose_acknowledgement_fails_releases_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 159).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &shared,
        &did,
        &b,
        &shared,
        entry("Other app", DeviceKind::DesktopApp),
    )
    .await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(a.waiting_masters().await.unwrap().len(), 1);

    a.fake().refuse_inbox_ack.set(true);
    let failed = remove_master(&a, &*shared, &did, &OsRandom).await;
    assert!(
        matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
        "{failed:?}"
    );
    assert_eq!(shared.master_index(&scid).unwrap(), Some(0));
    assert!(
        matches!(
            note_of(&*shared, &scid, "d1"),
            Some(CustodyNote::MarkOwed { acquired: true, .. })
        ),
        "the release stayed, or no mark is owed"
    );
    assert_eq!(
        note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE),
        None
    );
    a.fake().refuse_inbox_ack.set(false);
    let Refreshed::Taken(taken) = refresh_master(&a, &*shared, &did, &SystemClock, &OsRandom)
        .await
        .unwrap()
    else {
        panic!("expected the waiting master key taken again");
    };
    taken.record.unwrap();
    assert_eq!(proven_index(&a, &*shared, &did, "d1").await, Some(0));
    let id = Some(vault_of(&*shared, &did));
    for key_id in ["d1", &d2] {
        assert_eq!(
            holding_of(&c, &c_vault, &did, key_id).await,
            (HoldsMaster::Yes, Some(0), id),
            "{key_id}"
        );
    }

    // A message waits again, for the retry to acknowledge.
    send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
        .await
        .unwrap();
    remove_master(&a, &*shared, &did, &OsRandom).await.unwrap();
    assert_eq!(shared.master_index(&scid).unwrap(), None);
    assert!(a.waiting_masters().await.unwrap().is_empty());
}

/// A removal whose epoch read after its release fails takes the release out: nothing was
/// removed, so no release may stand.
#[tokio::test]
async fn a_release_whose_epoch_cannot_be_read_again_is_taken_out() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 161).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let vault = RefusingVault(vault, &["custody_epoch_after_release"]);

    let failed = remove_master(&a, &vault, &did, &OsRandom).await;
    assert!(matches!(failed, Err(ClientError::Vault(_))), "{failed:?}");
    assert_eq!(note_of(&vault.0, &scid, "d1"), None);
    assert_eq!(vault.0.master_index(&scid).unwrap(), Some(0));
}

/// A take whose note cannot be cleared after its mark landed still answers the take (the key
/// is kept), with the failure as the record's outcome. The message stays unacknowledged and
/// the receipt stays for the next refresh.
#[tokio::test]
async fn a_take_whose_note_cannot_be_cleared_still_answers_the_take() {
    let store = TestStore::new();
    let (_a, b, _a_vault, _b_vault, did, scid, b_id) = offered_device(&store, 162).await;
    let vault = RefusingVault(MemoryVault::new(), &["clear_note"]);

    let taken = take_master(&b, &vault, &OsRandom)
        .await
        .expect("the take stands")
        .expect("the master key waits");
    assert!(
        matches!(taken.record, Err(ClientError::Vault(_))),
        "{taken:?}"
    );
    assert!(taken.ack.is_none(), "{taken:?}");
    assert_eq!(b.waiting_masters().await.unwrap().len(), 1);
    assert_eq!(mark_of(&b, &vault.0, &did, &b_id).await.0, HoldsMaster::Yes);
    assert!(note_of(&vault.0, &scid, &b_id).is_some());
    refresh_master(&b, &vault.0, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(note_of(&vault.0, &scid, &b_id), None);
}

/// A refresh that takes the waiting message again and meets a vault that cannot be used leaves
/// the owed mark's intent, so a later refresh takes the message and marks the device.
#[tokio::test]
async fn a_retake_that_meets_an_unavailable_vault_is_retried() {
    let store = TestStore::new();
    let (_a, b, _a_vault, b_vault, did, scid, b_id) = offered_device(&store, 163).await;
    let failing = || {
        let faulty = FaultVault::new(b_vault.clone());
        faulty
            .crash_after_store
            .store(true, std::sync::atomic::Ordering::SeqCst);
        faulty
    };
    assert!(take_master(&b, &failing(), &OsRandom).await.is_err());

    let refreshed = refresh_master(&b, &failing(), &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            refreshed,
            Ok(Refreshed::Repaired {
                record: Err(ClientError::Vault(_)),
                ..
            })
        ),
        "{refreshed:?}"
    );
    assert_take_converged(&b, &b_vault, &did, &scid, &b_id).await;
}

/// A rotation whose note cannot be cleared after its mark landed still sends the new master to
/// the other holders.
#[tokio::test]
async fn a_rotation_whose_note_cannot_be_cleared_still_sends_the_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let vault = MemoryVault::new();
    let c_vault = MemoryVault::new();
    let did = create(&a, &vault, 164).await;
    let c_id = holding_app(
        &a,
        &vault,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let vault = RefusingVault(vault, &["clear_note"]);
    let words = words::from_entropy(&[164; 16]);

    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(rotated.record, Err(ClientError::Vault(_))),
        "{:?}",
        rotated.record
    );
    assert!(
        matches!(&rotated.pushes[..], [(id, Ok(_))] if *id == c_id),
        "{:?}",
        rotated.pushes
    );
    assert_eq!(
        mark_of(&c, &c_vault, &did, &c_id).await.0,
        HoldsMaster::Offered
    );
}

/// Right before the rotation's hand-over reads the record, another app sharing the vault
/// promotes the staged key and marks this device.
struct SiblingPromotes<'a> {
    inner: &'a Adapted,
    shared: Arc<MemoryVault>,
    did: String,
    published: Cell<bool>,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for SiblingPromotes<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.record" && self.published.get() && !self.done.replace(true) {
            let refreshed = refresh_master(
                &ViaExecutor::new(Yielding(self.inner)),
                &SharedVault(self.shared.clone()),
                &self.did,
                &SystemClock,
                &OsRandom,
            )
            .await;
            assert!(
                matches!(&refreshed, Ok(Refreshed::Promoted { record: Ok(_), .. })),
                "{refreshed:?}"
            );
        }
        let answer = self.inner.call(method, params).await;
        if method == "identity.publish" {
            self.published.set(true);
        }
        answer
    }
}

/// A rotation that acquired nothing (its note write failed) writes no `false` over the mark of
/// another app on its vault that promoted the key meanwhile.
#[tokio::test]
async fn a_failed_acquisition_never_unmarks_a_siblings_promote() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let shared = Arc::new(MemoryVault::new());
    let did = create(&a, &shared, 165).await;
    let words = words::from_entropy(&[165; 16]);
    let faulty = FaultVault::new(shared.clone());
    faulty
        .crash_after_intent
        .store(true, std::sync::atomic::Ordering::SeqCst);
    let racing = ViaExecutor::new(SiblingPromotes {
        inner: a.rpc(),
        shared: shared.clone(),
        did: did.clone(),
        published: Cell::new(false),
        done: Cell::new(false),
    });

    let rotated = rotate(&racing, &faulty, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(racing.rpc().done.get(), "the other app promoted");
    assert!(rotated.kept.is_err(), "{:?}", rotated.kept);
    rotated.record.as_ref().unwrap();
    assert_eq!(
        mark_of(&a, &*shared, &did, "d1").await,
        (HoldsMaster::Yes, Some(1))
    );
}

/// After a removal's first record write: another app's store of the same key lands (the forget
/// keeps it), and every entry of `siblings` is marked holding it again.
struct SiblingsMarkFirst<'a> {
    inner: &'a Adapted,
    writer: &'a Custody,
    writer_vault: &'a MemoryVault,
    shared: Arc<MemoryVault>,
    did: String,
    siblings: Vec<String>,
    key: [u8; 32],
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for SiblingsMarkFirst<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && answer.is_ok() && !self.done.replace(true) {
            let scid = ad4m_identity_core::scid_of(&self.did).unwrap().to_string();
            self.shared
                .store_master(&scid, 0, ad4m_identity_client::Secret::new(self.key))
                .unwrap();
            let marks: Vec<Change> = self
                .siblings
                .iter()
                .map(|key_id| Change::Holds {
                    key_id: key_id.clone(),
                    index: 0,
                    vault: vault_of(&*self.shared, &self.did),
                })
                .collect();
            record::write(self.writer, self.writer_vault, &self.did, &marks, &OsRandom)
                .await
                .unwrap();
        }
        answer
    }
}

/// A removal whose forget kept the key finds every entry it cleared marked again already, more
/// of them than a write is tried: it finishes all the same.
#[tokio::test]
async fn a_kept_forget_skips_every_remarked_sibling_at_once() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 2);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 166).await;
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let mut siblings = Vec::new();
    for seed in 3..7 {
        let app = custody(&store, seed);
        let name = format!("App {seed}");
        siblings.push(
            holding_app(
                &a,
                &shared,
                &did,
                &app,
                &shared,
                entry(&name, DeviceKind::DesktopApp),
            )
            .await,
        );
    }
    let racing = ViaExecutor::new(SiblingsMarkFirst {
        inner: a.rpc(),
        writer: &c,
        writer_vault: &c_vault,
        shared: shared.clone(),
        did: did.clone(),
        siblings,
        key: words::master_key(&words::seed(&words::from_entropy(&[166; 16])), 0)
            .unwrap()
            .to_bytes(),
        done: Cell::new(false),
    });

    let removed = remove_master(&racing, &SharedVault(shared.clone()), &did, &OsRandom).await;
    assert!(
        matches!(removed, Err(ClientError::CustodyMoved)),
        "a forget that kept a key answers CustodyMoved: {removed:?}"
    );
    assert!(racing.rpc().done.get());
}

/// A removal cut off after its write leaves its release on A's note and
/// on the note of vault V. A's next take clears A's note, so the next removal does not find
/// that release below its own, and the release on V's note lost its last reference. Each
/// cut-off-and-take cycle must not add a layer to V's note for good: a removal's release on V's
/// note retires the releases there that read an older custody epoch.
#[tokio::test]
async fn cut_off_removals_between_takes_do_not_grow_the_vaults_note() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let c = custody(&store, 3);
    let shared = Arc::new(MemoryVault::new());
    let c_vault = MemoryVault::new();
    let did = create(&a, &shared, 155).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &shared,
        &did,
        &c,
        &c_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    for cycle in 0..3 {
        let cut = ViaExecutor::new(CutAfterWrite {
            inner: a.rpc(),
            cut: Cell::new(false),
        });
        tokio::select! {
            removed = remove_master(&cut, &*shared, &did, &OsRandom) => {
                panic!("cycle {cycle}: the removal was not cut off: {removed:?}")
            }
            () = async {
                while !cut.rpc().cut.get() {
                    tokio::task::yield_now().await;
                }
            } => {}
        }
        let layers = note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE)
            .expect("the cut-off removal's release is on V's note")
            .layers();
        assert_eq!(layers.len(), 1, "cycle {cycle}: {layers:?}");
        // A takes #0 again from C: its store moves the epoch, and its receipt, once marked,
        // clears A's note with the release in it.
        send_master(&c, &c_vault, &did, "d1", &SystemClock, &OsRandom)
            .await
            .unwrap();
        let taken = take_master(&a, &*shared, &OsRandom)
            .await
            .unwrap()
            .expect("the master key waits in A's inbox");
        taken.record.unwrap();
        assert_eq!(note_of(&*shared, &scid, "d1"), None, "cycle {cycle}");
    }
    remove_master(&a, &*shared, &did, &OsRandom).await.unwrap();
    assert_eq!(
        note_of(&*shared, &scid, ad4m_identity_client::VAULT_NOTE),
        None,
        "a finished removal leaves no release on V's note"
    );
    assert_eq!(shared.master_index(&scid).unwrap(), None);
}

/// The log of `did` as executor `x` serves it, folded.
async fn chain_of(x: &Custody, did: &str) -> KelChain {
    ad4m_identity_core::fold(&x.events(did).await.unwrap()).unwrap()
}

/// The master key goes from the holder to the desktop's custody service sealed end to end: the
/// holder seals it to the enc key the log lists for the desktop (the custody service's own),
/// the desktop's executor only passes the sealed inbox through (`identity.inboxSealed`), and
/// the custody service opens it and keeps it. No call that reaches either executor carries the
/// master key's secret, and none asks an executor to open it.
#[tokio::test]
async fn the_master_key_reaches_the_custody_service_through_executors_that_see_only_sealed_text() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 31).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let chain = chain_of(&a, &did).await;
    assert_eq!(
        chain.state().keys[&d2].enc.as_deref(),
        Some(desk.rpc().enc().as_str())
    );
    assert_ne!(desk.rpc().enc(), desk.fake().device_enc());

    let sent = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    sent.record.unwrap();
    let desk_vault = MemoryVault::new();
    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    assert_eq!((taken.did.as_str(), taken.index), (did.as_str(), 0));
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let master = words::master_key(&words::seed(&words::from_entropy(&[31; 16])), 0).unwrap();
    let kept = desk_vault.unlock(scid, MasterUse::Link, 0).unwrap();
    assert_eq!(Signer::key(kept.signer(0).unwrap()), Signer::key(&master));
    // Acknowledged: the next take finds none.
    assert!(take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());

    let secret = master.to_bytes();
    let encodings = [
        bs58::encode(secret).into_string(),
        secret
            .iter()
            .map(|b| format!("{b:02x}"))
            .collect::<String>(),
        {
            use base64::Engine;
            base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(secret)
        },
    ];
    for executor in [&a, &desk] {
        let seen = executor.fake().seen.borrow();
        for call in seen.iter() {
            for text in &encodings {
                assert!(
                    !call.contains(text.as_str()),
                    "an executor saw the secret: {call}"
                );
            }
        }
    }
    let methods = desk.fake().methods();
    assert!(methods.iter().any(|m| m == "identity.inboxSealed"));
    assert!(methods.iter().any(|m| m == "identity.inboxAck"));
    assert!(!methods.iter().any(|m| m == "identity.takeMaster"));
}

/// Forwards to `inner`, but answers for identity `asked` with identity `served`: its status
/// names `asked` where `inner`'s names `served`, and `identity.log` for `asked` serves the log
/// of `served` (valid, signed, and another identity's).
struct OtherLog<'a, R> {
    inner: &'a R,
    asked: String,
    served: String,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for OtherLog<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, mut params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" && params["did"] == json!(self.asked) {
            params["did"] = json!(self.served);
        }
        let mut answer = self.inner.call(method, params).await?;
        if method == "identity.status" && answer["did"] == json!(self.served) {
            answer["did"] = json!(self.asked);
        }
        Ok(answer)
    }
}

/// Review coasys/ad4m#1649: an executor whose status names identity A, but which serves the
/// valid log of identity B for A and holds a master key of B sealed to the custody enc key,
/// gets no master key taken: the adapter refuses the log, so nothing is kept or acknowledged.
#[tokio::test]
async fn a_log_of_another_identity_takes_no_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let other = custody(&store, 3);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 33).await;
    let asked = create(&other, &MemoryVault::new(), 34).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let lying = ViaExecutor::new(WithEncKey::new(
        OtherLog {
            inner: desk.fake(),
            asked: asked.clone(),
            served: did.clone(),
        },
        Box::new(custody_enc(2)),
        Box::new(SystemClock),
    ));
    let desk_vault = MemoryVault::new();
    let refused = take_master(&lying, &desk_vault, &OsRandom).await;
    assert!(refused.is_err(), "a master key taken: {refused:?}");
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    assert!(desk_vault.unlock(scid, MasterUse::Link, 0).is_err());
    assert!(!desk
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.inboxAck"));

    // The message still waits for an executor that serves the right log.
    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key still waits");
    assert_eq!(taken.did, did);
}

/// Review coasys/ad4m#1649: a flow that writes for the master key refuses a log of another
/// identity than the one it was asked for, before it unlocks, keeps a push or sends anything.
#[tokio::test]
async fn send_master_refuses_a_log_of_another_identity() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let other = custody(&store, 3);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 35).await;
    let served = create(&other, &vault, 36).await;
    let d2 = link_app(
        &other,
        &vault,
        &served,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;

    let lying = ViaExecutor::new(OtherLog {
        inner: a.rpc(),
        asked: did.clone(),
        served: served.clone(),
    });
    let before = a.fake().methods().len();
    let refused = send_master(&lying, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    match &refused {
        Err(ClientError::Protocol(message)) => assert!(message.contains(&served), "{message}"),
        other => panic!("expected a protocol refusal, got {other:?}"),
    }
    assert!(vault.pending_pushes().unwrap().is_empty());
    let sent = a.fake().methods()[before..].to_vec();
    assert!(
        sent.iter().all(|m| m == "identity.log"),
        "called past the log: {sent:?}"
    );
}

/// The custody adapter and the vault are one process: the master key and a record key it
/// opens leave it as `Secret`s only, never as a JSON answer.
#[tokio::test]
async fn the_custody_adapter_answers_no_json_form_of_a_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 38).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let before = desk.fake().methods().len();
    let answer = desk.rpc().call("identity.takeMaster", json!({})).await;
    assert!(answer.is_err(), "the master key was answered as JSON");
    let stored = desk
        .fake()
        .call("identity.record", json!({}))
        .await
        .unwrap();
    let wrapped = &stored["record"]["wrapped"][&d2];
    assert!(wrapped.is_string(), "{stored}");
    let answer = desk
        .rpc()
        .call("identity.unwrapRecordKey", json!({ "wrapped": wrapped }))
        .await;
    assert!(answer.is_err(), "the record key was answered as JSON");
    // The adapter refuses both itself: neither is passed on to the executor.
    let reached = desk.fake().methods()[before..].to_vec();
    assert!(
        !reached
            .iter()
            .any(|m| m == "identity.takeMaster" || m == "identity.unwrapRecordKey"),
        "{reached:?}"
    );

    // The typed calls the flows use still carry both.
    let desk_vault = MemoryVault::new();
    take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key waits");
    assert!(record::read(&desk, &desk_vault, &did)
        .await
        .unwrap()
        .is_some());
}

/// A plain executor no longer opens the master key for anyone: `identity.takeMaster` reaches
/// only the adapter.
#[tokio::test]
async fn an_executor_without_the_adapter_answers_no_take_master() {
    let store = TestStore::new();
    let plain = ViaExecutor::new(TestExecutor::new(&store, 1));
    let refused = plain.take_master().await.unwrap_err();
    assert_eq!(refused.code, 404, "{refused}");
}

/// The desktop reads the record through its custody service: its entry is wrapped to the
/// custody enc key the log lists, which the executor's wallet does not open; the adapter
/// unwraps it in the app and the executor is never asked.
#[tokio::test]
async fn the_record_opens_as_the_device_with_the_custody_enc_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 32).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;

    let opened = record::read(&desk, &MemoryVault::new(), &did)
        .await
        .unwrap()
        .expect("the link wrote the record");
    assert_eq!(opened.record.devices[&d2].name, "Desk");
    assert!(!desk
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.unwrapRecordKey"));

    // The executor's own wallet does not open this entry.
    let stored = desk
        .fake()
        .call("identity.record", json!({}))
        .await
        .unwrap();
    let wrapped = stored["record"]["wrapped"][&d2].as_str().unwrap();
    let refused = desk
        .fake()
        .call("identity.unwrapRecordKey", json!({ "wrapped": wrapped }))
        .await
        .unwrap_err();
    assert_eq!(refused.code, 400, "{refused}");
}

/// A desktop linked without keeping the master key claimed with its wallet enc key (the
/// adapter names its own only with `canKeepMaster`): the log lists the wallet's, and the
/// adapter passes the record key to the executor, whose wallet opens it.
#[tokio::test]
async fn a_desktop_linked_without_the_master_key_reads_the_record_through_its_wallet() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 33).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let chain = chain_of(&a, &did).await;
    assert_eq!(
        chain.state().keys[&d2].enc.as_deref(),
        Some(desk.fake().device_enc().as_str())
    );
    let opened = record::read(&desk, &MemoryVault::new(), &did)
        .await
        .unwrap()
        .expect("the link wrote the record");
    assert_eq!(opened.record.devices[&d2].name, "Desk");
    assert!(desk
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.unwrapRecordKey"));
}

/// `create` through the custody service lists the custody enc key for the executor's device
/// key in the incept, not the wallet's.
#[tokio::test]
async fn create_lists_the_custody_enc_key_in_the_incept() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let did = create(&a, &MemoryVault::new(), 34).await;
    let events = a.events(&did).await.unwrap();
    let Op::Incept { add, .. } = &events[0].op else {
        panic!("expected the incept");
    };
    assert_eq!(add.len(), 1);
    assert_eq!(add[0].sign, a.fake().device_key());
    assert_eq!(add[0].enc, custody_enc(1).enc());
    assert_ne!(add[0].enc, a.fake().device_enc());
}

/// A custody enc key that can be locked, as an OS keystore is.
struct Lockable {
    key: SoftEncKey,
    locked: std::rc::Rc<Cell<bool>>,
}

impl EncKey for Lockable {
    fn enc(&self) -> String {
        self.key.enc()
    }
    fn open(
        &self,
        address: &InboxAddress,
        r: Option<&str>,
        sealed: &str,
    ) -> Result<inbox::InboxPayload, ad4m_identity_client::EncOpenError<inbox::InboxError>> {
        if self.locked.get() {
            return Err(ad4m_identity_client::EncOpenError::Unavailable(
                "locked".into(),
            ));
        }
        self.key.open(address, r, sealed)
    }
    fn unwrap_record_key(
        &self,
        scid: &str,
        wrapped: &str,
    ) -> Result<
        ad4m_identity_client::Secret<[u8; record_core::RECORD_KEY_LEN]>,
        ad4m_identity_client::EncOpenError<record_core::RecordError>,
    > {
        if self.locked.get() {
            return Err(ad4m_identity_client::EncOpenError::Unavailable(
                "locked".into(),
            ));
        }
        self.key.unwrap_record_key(scid, wrapped)
    }
}

/// With the custody enc key locked the take answers `unavailable` and acknowledges nothing:
/// the master key waits in the inbox, and the take after the unlock keeps it.
#[tokio::test]
async fn a_locked_custody_enc_key_leaves_the_master_key_in_the_inbox() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let locked = std::rc::Rc::new(Cell::new(false));
    let desk = ViaExecutor::new(WithEncKey::new(
        TestExecutor::new(&store, 2),
        Box::new(Lockable {
            key: custody_enc(2),
            locked: locked.clone(),
        }),
        Box::new(SystemClock),
    ));
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 35).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();

    locked.set(true);
    let desk_vault = MemoryVault::new();
    let refused = take_master(&desk, &desk_vault, &OsRandom).await;
    assert!(
        matches!(&refused, Err(ClientError::Rpc(e)) if e.code == 503),
        "{refused:?}"
    );
    assert!(!desk
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.inboxAck"));

    locked.set(false);
    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key still waits");
    assert_eq!(taken.index, 0);
}

/// Forwards to `inner`, but `identity.log` serves the first `events` events only: an older log
/// that still folds and verifies.
struct OlderLog<'a, R> {
    inner: &'a R,
    events: usize,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for OlderLog<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let mut answer = self.inner.call(method, params).await?;
        if method == "identity.log" {
            answer["events"]
                .as_array_mut()
                .expect("a log has events")
                .truncate(self.events);
        }
        Ok(answer)
    }
}

/// An executor that is not the person's own can serve the log as it was before a revoke, where
/// the revoked desktop may still keep the master key. The vault used the key past that head, so
/// nothing is unlocked, signed or sealed on the older log.
#[tokio::test]
async fn a_master_key_is_not_used_on_a_log_below_the_vaults_last_seq() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 41).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let before_revoke = a.events(&did).await.unwrap().len();
    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let host = ViaExecutor::new(OlderLog {
        inner: a.rpc(),
        events: before_revoke,
    });
    let unlocks = vault.unlocks();
    let calls = a.fake().methods().len();
    // The head seq of the older log, and of the log the revoke made.
    let served = before_revoke as u64 - 1;
    let refused = send_master(&host, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { served: s, used }) if s == served && used == served + 1),
        "{refused:?}"
    );
    let refused = unlink_key(&host, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(vault.unlocks(), unlocks);
    assert!(vault.pending_pushes().unwrap().is_empty());
    let sent = a.fake().methods()[calls..].to_vec();
    assert!(
        sent.iter().all(|m| m == "identity.log"),
        "called past the log: {sent:?}"
    );
}

/// A device whose log copy ends before the position the master signed at cannot judge the
/// message: it stays in the inbox, unacknowledged, and the next read with the newer log takes
/// the key.
#[tokio::test]
async fn a_master_message_signed_past_the_local_head_is_kept() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let other = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 42).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let desk_has = a.events(&did).await.unwrap().len();
    link_app(
        &a,
        &vault,
        &did,
        &other,
        entry("Phone", DeviceKind::DesktopApp),
        false,
    )
    .await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let behind = ViaExecutor::new(WithEncKey::new(
        OlderLog {
            inner: desk.fake(),
            events: desk_has,
        },
        Box::new(custody_enc(2)),
        Box::new(SystemClock),
    ));
    let desk_vault = MemoryVault::new();
    let taken = take_master(&behind, &desk_vault, &OsRandom).await;
    assert!(matches!(taken, Ok(None)), "{taken:?}");
    assert!(!desk
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.inboxAck"));

    let taken = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the master key still waits");
    assert_eq!(taken.did, did);
}

/// A stolen device wrote the newest version, then was revoked with a `since` before that write:
/// no reader opens that version (K17). A later write still passes, built on nothing of it.
#[tokio::test]
async fn a_record_a_revoked_writer_left_is_written_over() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 43).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let stolen_at = SystemClock.now() * 1000;
    let theirs = record::write(
        &b,
        &vault,
        &did,
        &[Change::Rename {
            key_id: "d1".into(),
            name: "Not mine".into(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
    let recovery = record::read(&a, &vault, &did)
        .await
        .unwrap()
        .unwrap()
        .recovery;

    // The revoke's own record write fails, so the stolen device's version stays the newest.
    a.fake().refuse_record_puts.set(1);
    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(stolen_at),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(revoked.record.is_err(), "{:?}", revoked.record);
    let refused = record::read(&a, &vault, &did).await;
    assert!(
        matches!(&refused, Err(ClientError::Record(record_core::RecordError::Distrusted(id))) if *id == d2),
        "{refused:?}"
    );

    let written = record::write(&a, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
    assert_eq!(written, theirs + 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, written);
    assert_eq!(
        opened.record.devices.keys().collect::<Vec<_>>(),
        vec!["d1"],
        "the writing device alone"
    );
    assert_eq!(
        opened.record.devices["d1"].name, "d1",
        "nothing of the refused version is kept"
    );
    assert_eq!(opened.recovery, recovery);
}

/// A push to the executor's own key waits while the newest version is a distrusted writer's:
/// nothing of that version is used, so the entry is written before the key goes. While that
/// write fails, nothing is sent and the push stays listed.
#[tokio::test]
async fn a_push_to_the_executor_over_a_distrusted_record_waits_for_its_entry() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 43).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let stolen_at = SystemClock.now() * 1000;
    record::write(&b, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
    // The revoke's own record write fails, so the stolen device's version stays the newest.
    a.fake().refuse_record_puts.set(1);
    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(stolen_at),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let pending = PendingPush {
        scid: ad4m_identity_core::scid_of(&did).unwrap().to_string(),
        key_id: "d1".into(),
    };
    vault.keep_push(&pending).unwrap();
    let inbox_puts = || {
        let methods = a.fake().methods();
        methods.iter().filter(|m| *m == "identity.inboxPut").count()
    };
    let sent_before = inbox_puts();

    a.fake().refuse_record_puts.set(1);
    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(&retried.pushes[..], [(id, Err(ClientError::Rpc(e)))] if id == "d1" && e.code == 503),
        "{retried:?}"
    );
    assert_eq!(inbox_puts(), sent_before, "no key without an entry");
    assert_eq!(vault.pending_pushes().unwrap(), vec![pending]);

    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(&retried.pushes[..], [(_, Ok(_))]), "{retried:?}");
    assert!(matches!(retried.record, Some(Ok(_))), "{retried:?}");
    assert!(vault.pending_pushes().unwrap().is_empty());
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices["d1"].holds_master,
        HoldsMaster::Offered
    );
}

/// `create` whose record write failed leaves no record. The first write lists the executor's own device beside what it
/// changes: a link does not leave it out.
#[tokio::test]
async fn the_first_record_write_lists_the_executors_device() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 61).await;

    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, 1);
    assert_eq!(
        opened.record.devices.keys().cloned().collect::<Vec<_>>(),
        vec!["d1".to_string(), d2.clone()]
    );
    assert_eq!(opened.record.devices["d1"].name, "d1");
    assert_eq!(opened.record.devices[&d2].name, "Desk");
}

/// A first write that names the executor's own device keeps that entry, and one that only
/// renames or marks it finds it listed.
#[tokio::test]
async fn a_first_record_write_changes_the_executors_own_entry() {
    for (entropy, change) in [
        (
            62,
            Change::Device {
                key_id: "d1".into(),
                entry: entry("Laptop", DeviceKind::DesktopApp),
            },
        ),
        (
            63,
            Change::Rename {
                key_id: "d1".into(),
                name: "Laptop".into(),
            },
        ),
    ] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let vault = MemoryVault::new();
        let did = create_without_record(&a, &vault, entropy).await;
        record::write(&a, &vault, &did, std::slice::from_ref(&change), &OsRandom)
            .await
            .unwrap();
        let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.record.devices["d1"].name, "Laptop", "{change:?}");
    }

    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create_without_record(&a, &vault, 64).await;
    let holds = Change::HoldsMaster {
        key_id: "d1".into(),
        holds: HoldsMaster::Yes,
    };
    record::write(&a, &vault, &did, &[holds], &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::Yes);
}

/// A writer the receipt's seq does not let write is an error, not the K17 case: the record is
/// neither read nor written over.
#[tokio::test]
async fn a_record_of_a_writer_not_valid_at_the_receipts_seq_is_never_written_over() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 44).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    record::write(&b, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
    let mut served = a.fake().call("identity.record", json!({})).await.unwrap();
    // The store's receipt, signed again for a seq before d2's add.
    let sealed: record_core::SealedRecord =
        serde_json::from_value(served["record"].clone()).unwrap();
    assert_eq!(sealed.signer, d2);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let incept = Head {
        seq: 0,
        hash: chain.hash_at(0).unwrap().clone(),
    };
    let receipt = record_core::sign_receipt(
        ad4m_identity_core::scid_of(&did).unwrap(),
        &sealed,
        &incept,
        SystemClock.now(),
        &SigningKey::from_bytes(&STORE_SECRET),
    )
    .unwrap();
    served["receipt"] = serde_json::to_value(receipt).unwrap();
    *a.fake().serve_record.borrow_mut() = Some(served);

    let puts = a.fake().record_puts.get();
    for refused in [
        record::read(&a, &vault, &did).await.map(|_| ()),
        record::write(&a, &vault, &did, &[], &OsRandom)
            .await
            .map(|_| ()),
    ] {
        assert!(
            matches!(&refused, Err(ClientError::Record(record_core::RecordError::Signer(id))) if *id == d2),
            "{refused:?}"
        );
    }
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// The desktop `d2`, which may keep the master key, linked to a new identity. Answers the
/// identity, d2's id and the number of events of the log.
async fn with_a_keeper(
    a: &Custody,
    desk: &Custody,
    vault: &MemoryVault,
    entropy: u8,
) -> (String, String, usize) {
    let did = create(a, vault, entropy).await;
    let d2 = link_app(
        a,
        vault,
        &did,
        desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let events = a.events(&did).await.unwrap().len();
    (did, d2, events)
}

/// The executor serves the first `events` events only: sending the master key to `key_id` is
/// refused before an unlock, a seal or an inbox put.
async fn assert_no_master_key_on_the_prefix(
    a: &Custody,
    vault: &MemoryVault,
    did: &str,
    key_id: &str,
    events: usize,
) {
    let host = ViaExecutor::new(OlderLog {
        inner: a.rpc(),
        events,
    });
    let unlocks = vault.unlocks();
    let calls = a.fake().methods().len();
    let refused = send_master(&host, vault, did, key_id, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(vault.unlocks(), unlocks);
    assert!(vault.pending_pushes().unwrap().is_empty());
    let sent = a.fake().methods()[calls..].to_vec();
    assert!(!sent.iter().any(|m| m == "identity.inboxPut"), "{sent:?}");
}

/// The executor appends the revoke or unlink, answers an error, and then serves the log from
/// before it: the ended key gets no master key.
#[tokio::test]
async fn an_ended_key_whose_publish_answer_was_lost_gets_no_master_key_on_the_older_log() {
    for unlink in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 45).await;
        a.fake().lose_publish_answer.set(true);
        if unlink {
            unlink_key(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
                .await
                .expect_err("the answer was lost");
        } else {
            revoke(
                &a,
                &vault,
                &did,
                std::slice::from_ref(&d2),
                None,
                &SystemClock,
                &OsRandom,
            )
            .await
            .expect_err("the answer was lost");
        }
        assert_eq!(a.events(&did).await.unwrap().len(), before + 1);
        assert_no_master_key_on_the_prefix(&a, &vault, &did, &d2, before).await;
    }
}

/// Forwards to `inner`, but `identity.log` serves `branch` as the log's events: another branch
/// of the log.
struct ForkedOff<'a, R> {
    inner: &'a R,
    branch: Vec<Event>,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for ForkedOff<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let mut answer = self.inner.call(method, params).await?;
        if method == "identity.log" {
            answer["events"] = serde_json::to_value(&self.branch).expect("events serialise");
        }
        Ok(answer)
    }
}

/// The executor holds a device key, so it can serve the log from before a revoke with its own
/// self-`unlink` at the revoke's seq: long enough, and the revoked desktop still valid in it.
/// The master key signs and seals nothing on that branch, whether the revoke's answer arrived
/// (the vault's mark names the event) or was lost (the kept event does, and stays kept).
#[tokio::test]
async fn an_ended_key_gets_no_master_key_on_a_fork_with_the_executors_own_unlink() {
    for answer_lost in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 51).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap();
        let mut branch = a.events(&did).await.unwrap();
        a.fake().lose_publish_answer.set(answer_lost);
        let revoked = revoke(
            &a,
            &vault,
            &did,
            std::slice::from_ref(&d2),
            None,
            &SystemClock,
            &OsRandom,
        )
        .await;
        assert_eq!(revoked.is_err(), answer_lost);
        let kept = vault.pending_publish(scid).unwrap();
        assert_eq!(kept.is_some(), answer_lost);

        let chain = ad4m_identity_core::fold(&branch).unwrap();
        let own = ad4m_identity_core::build::unlink_self(
            &chain,
            &"d1".to_string(),
            &SigningKey::from_bytes(&[1; 32]),
        )
        .unwrap();
        branch.push(own);
        assert_eq!(branch.len(), before + 1);
        ad4m_identity_core::fold(&branch).expect("the branch is a valid log");
        let host = ViaExecutor::new(ForkedOff {
            inner: a.rpc(),
            branch,
        });

        let unlocks = vault.unlocks();
        let calls = a.fake().methods().len();
        let refused = send_master(&host, &vault, &did, &d2, &SystemClock, &OsRandom).await;
        let sent = a.fake().methods()[calls..].to_vec();
        assert!(
            sent.iter().all(|m| m == "identity.log"),
            "answer lost {answer_lost}: called past the log: {sent:?}"
        );
        assert_eq!(vault.unlocks(), unlocks);
        assert!(vault.pending_pushes().unwrap().is_empty());
        assert!(
            matches!(refused, Err(ClientError::ForkedLog { seq }) if seq == before as u64),
            "answer lost {answer_lost}: {refused:?}"
        );
        assert_eq!(vault.pending_publish(scid).unwrap(), kept);

        // Revoking the key again: where only the kept revoke named the seq, a new one is built
        // on the fork's head (the store, which has the first, refuses it); the mark never gives
        // way. The ended key gets nothing either way.
        let again = revoke(
            &host,
            &vault,
            &did,
            std::slice::from_ref(&d2),
            None,
            &SystemClock,
            &OsRandom,
        )
        .await;
        if answer_lost {
            assert!(matches!(again, Err(ClientError::Rpc(_))), "{again:?}");
            let rebuilt = vault.pending_publish(scid).unwrap().expect("kept");
            assert!(matches!(rebuilt.op, Op::Revoke { .. }));
            assert_eq!(rebuilt.seq, before as u64 + 1);
        } else {
            assert!(
                matches!(again, Err(ClientError::ForkedLog { .. })),
                "{again:?}"
            );
        }
        let refused = send_master(&host, &vault, &did, &d2, &SystemClock, &OsRandom).await;
        assert!(
            matches!(
                refused,
                Err(ClientError::ForkedLog { .. } | ClientError::ServedLog { .. })
            ),
            "answer lost {answer_lost}: {refused:?}"
        );
        assert!(vault.pending_pushes().unwrap().is_empty());
        assert!(!a.fake().methods()[calls..]
            .iter()
            .any(|m| m == "identity.inboxPut"));
    }
}

/// A revoke whose publish never reached the store is published again by the next use of the
/// master key, which then judges the log with it.
#[tokio::test]
async fn a_revoke_that_never_reached_the_store_is_published_by_the_next_master_use() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 46).await;
    a.fake().refuse_publish.set(true);
    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .expect_err("the publish failed");
    assert_eq!(a.events(&did).await.unwrap().len(), before);

    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(&refused, Err(ClientError::NotAKeeper(id)) if *id == d2),
        "{refused:?}"
    );
    let events = a.events(&did).await.unwrap();
    assert_eq!(events.len(), before + 1);
    assert!(matches!(events.last().unwrap().op, Op::Revoke { .. }));
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
}

/// Handing out trust is strict: with a vault that cannot record the mark, or cannot be read,
/// the master key is neither unlocked nor put into an inbox.
#[tokio::test]
async fn a_master_push_is_refused_when_the_vault_cannot_record_the_mark() {
    for refuses in [
        &["mark_head_used"] as &[&str],
        &["head_used"],
        &["pending_publish"],
    ] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 57).await;
        let vault = RefusingVault(vault, refuses);
        let unlocks = vault.0.unlocks();
        let calls = a.fake().methods().len();
        let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
        assert!(
            matches!(refused, Err(ClientError::Vault(_))),
            "{refuses:?}: {refused:?}"
        );
        assert_eq!(vault.0.unlocks(), unlocks);
        assert!(vault.pending_pushes().unwrap().is_empty());
        let sent = a.fake().methods()[calls..].to_vec();
        assert!(!sent.iter().any(|m| m == "identity.inboxPut"), "{sent:?}");
    }
}

/// An `add` hands out trust: a vault that cannot keep it publishes nothing.
#[tokio::test]
async fn a_link_publishes_nothing_when_the_vault_cannot_keep_the_add() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 58).await;
    let vault = RefusingVault(vault, &["keep_publish"]);
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&desk, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let events = a.events(&did).await.unwrap().len();
    let publishes = a.fake().publishes.get();
    let refused = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), false)
        .await;
    assert!(matches!(refused, Err(ClientError::Vault(_))), "{refused:?}");
    assert_eq!(a.fake().publishes.get(), publishes);
    assert_eq!(a.events(&did).await.unwrap().len(), events);
}

/// An `add` the store refuses for good (here a repeat on a spent offer) ends no key, so it does
/// not hold the master key back.
#[tokio::test]
async fn an_add_the_store_refuses_for_good_does_not_hold_the_master_key_back() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 47).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    desk.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let device = entry("Desk", DeviceKind::DesktopApp);
    let linked = flow.confirm(&claimed, device.clone(), false).await.unwrap();
    flow.confirm(&claimed, device, false)
        .await
        .expect_err("the offer is spent");
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    assert!(vault.pending_publish(scid).unwrap().is_some());

    send_master(&a, &vault, &did, &linked.key_id, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
}

/// An `add` whose publish never reached the store, and a device's self-`unlink` took its seq: the
/// log can never show it, and it ends no key, so it is forgotten and the link goes on.
#[tokio::test]
async fn an_add_that_lost_its_seq_does_not_hold_the_master_key_back() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 52).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&phone, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let device = entry("Phone", DeviceKind::PhoneApp);
    a.fake().refuse_publish.set(true);
    flow.confirm(&claimed, device.clone(), false)
        .await
        .expect_err("the publish failed");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    assert!(matches!(kept.op, Op::Add { .. }));

    let other = unlink_self(&a, &did, &d2, &SigningKey::from_bytes(&[2; 32]))
        .await
        .unwrap();
    assert_eq!(other.head.seq, kept.seq);

    let linked = flow.confirm(&claimed, device, false).await.unwrap();
    assert_eq!(linked.key_id, "d3");
    assert_eq!(a.events(&did).await.unwrap().len(), before + 2);
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
}

/// A revoke whose publish never reached the store, and the device's self-`unlink` took its seq:
/// every other use of the master key stays refused until the same key is revoked again, with a
/// new event on the served head.
#[tokio::test]
async fn a_revoke_that_lost_its_seq_is_replaced_by_revoking_the_key_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let node = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 53).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &node,
        entry("node.example", DeviceKind::Server),
        false,
    )
    .await;
    let ends = std::slice::from_ref(&d3);
    a.fake().refuse_publish.set(true);
    revoke(&a, &vault, &did, ends, None, &SystemClock, &OsRandom)
        .await
        .expect_err("the publish failed");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");

    let other = unlink_self(&a, &did, &d3, &SigningKey::from_bytes(&[3; 32]))
        .await
        .unwrap();
    assert_eq!(other.head.seq, kept.seq);

    let unlocks = vault.unlocks();
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { seq }) if seq == kept.seq),
        "{refused:?}"
    );
    assert_eq!(vault.unlocks(), unlocks);
    assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept.clone()));

    let revoked = revoke(&a, &vault, &did, ends, None, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(revoked.head.seq, kept.seq + 1);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys[&d3].revoked, Some(kept.seq + 1));
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
}

/// A revoke whose publish never reached the store, and another holder of the master key revoked
/// the same key at its seq: the log takes no second revoke of a key, so the kept one is forgotten
/// and the master key is used again.
#[tokio::test]
async fn a_revoke_another_holder_made_first_does_not_hold_the_master_key_back() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let node = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 54).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &node,
        entry("node.example", DeviceKind::Server),
        false,
    )
    .await;
    let ends = std::slice::from_ref(&d3);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    // The `since` makes this event another one than the other holder's revoke of the same key.
    let since = Some(SystemClock.now() * 1000);
    a.fake().refuse_publish.set(true);
    revoke(&a, &vault, &did, ends, since, &SystemClock, &OsRandom)
        .await
        .expect_err("the publish failed");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");

    // The other holder's revoke: signed with the same master key, outside this vault's flows.
    let holder = vault.unlock(scid, MasterUse::Revoke, 0).unwrap();
    let event =
        ad4m_identity_core::build::revoke(&chain, holder.signer(0).unwrap(), ends, None).unwrap();
    let other = a.publish(std::slice::from_ref(&event)).await.unwrap();
    assert_eq!(other.seq, kept.seq);
    assert_ne!(event, kept);

    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
}

/// An unlink whose publish never reached the store, and another holder of the master key revoked
/// the key at its seq: the key is ended, so the kept unlink is forgotten and the master key is used
/// again.
#[tokio::test]
async fn an_unlink_of_a_key_another_holder_revoked_does_not_hold_the_master_key_back() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let node = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 55).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &node,
        entry("node.example", DeviceKind::Server),
        false,
    )
    .await;
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    a.fake().refuse_publish.set(true);
    unlink_key(&a, &vault, &did, &d3, &SystemClock, &OsRandom)
        .await
        .expect_err("the publish failed");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    assert!(matches!(kept.op, Op::Unlink { .. }));

    let holder = vault.unlock(scid, MasterUse::Revoke, 0).unwrap();
    let event = ad4m_identity_core::build::revoke(
        &chain,
        holder.signer(0).unwrap(),
        std::slice::from_ref(&d3),
        None,
    )
    .unwrap();
    let other = a.publish(std::slice::from_ref(&event)).await.unwrap();
    assert_eq!(other.seq, kept.seq);

    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
}

/// A kept revoke another holder made first has nothing left to do, but it stays until the log
/// passed the check against the mark and the mark holds that log's head: until then it is all
/// that refuses the log from before the revoke.
#[tokio::test]
async fn a_done_revoke_is_kept_until_the_mark_holds_its_log() {
    for failure in ["mark", "mark while ending a key", "check"] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 61).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap();
        let ends = std::slice::from_ref(&d2);
        let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
        // The `since` makes this event another one than the other holder's revoke of the key.
        let since = Some(SystemClock.now() * 1000);
        a.fake().refuse_publish.set(true);
        revoke(&a, &vault, &did, ends, since, &SystemClock, &OsRandom)
            .await
            .expect_err("the publish failed");
        let kept = vault.pending_publish(scid).unwrap().expect("kept");

        let holder = vault.unlock(scid, MasterUse::Revoke, 0).unwrap();
        let event =
            ad4m_identity_core::build::revoke(&chain, holder.signer(0).unwrap(), ends, None)
                .unwrap();
        let other = a.publish(std::slice::from_ref(&event)).await.unwrap();
        assert_eq!(other.seq, kept.seq);

        if failure == "check" {
            // The vault used the key at a head past the served log, so the check refuses it.
            let ahead = Head {
                seq: kept.seq + 1,
                hash: ad4m_identity_core::event_hash(&kept).unwrap(),
            };
            vault.mark_head_used(scid, &ahead, &|_| true).unwrap();
            let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
            assert!(
                matches!(refused, Err(ClientError::ServedLog { .. })),
                "{refused:?}"
            );
            assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept));
            continue;
        }
        let vault = RefusingVault(vault, &["mark_head_used"]);
        if failure == "mark" {
            let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
            assert!(matches!(refused, Err(ClientError::Vault(_))), "{refused:?}");
        } else {
            // A flow that ends keys goes on without the mark. This one then stops at a key
            // the log does not list, so it keeps no event of its own.
            let unknown = ["d9".to_string()];
            let refused = revoke(&a, &vault, &did, &unknown, None, &SystemClock, &OsRandom).await;
            assert!(
                matches!(refused, Err(ClientError::Protocol(_))),
                "{refused:?}"
            );
        }
        assert_eq!(
            vault.pending_publish(scid).unwrap(),
            Some(kept),
            "{failure}"
        );
        assert_no_master_key_on_the_prefix(&a, &vault.0, &did, &d2, before).await;
    }
}

/// Forwards to the executor `a`. The answer to the first `identity.publish` is slow: before it
/// arrives, another flow of this holder revokes `key_id` and loses its own answer. From then on
/// the executor serves the first `events` events only, the log without that revoke.
struct RevokeBeforeAnswer<'a> {
    a: &'a Custody,
    vault: &'a MemoryVault,
    did: String,
    key_id: String,
    events: usize,
    revoked: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RevokeBeforeAnswer<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let mut answer = self.a.rpc().call(method, params).await?;
        if method == "identity.publish" && !self.revoked.replace(true) {
            self.a.fake().lose_publish_answer.set(true);
            revoke(
                self.a,
                self.vault,
                &self.did,
                std::slice::from_ref(&self.key_id),
                None,
                &SystemClock,
                &OsRandom,
            )
            .await
            .expect_err("the answer was lost");
        }
        if method == "identity.log" && self.revoked.get() {
            answer["events"]
                .as_array_mut()
                .expect("a log has events")
                .truncate(self.events);
        }
        Ok(answer)
    }
}

/// The answer to an `add` arrives after a newer revoke was kept: it completes the `add` only,
/// so the revoke still refuses the log from before it.
#[tokio::test]
async fn a_late_publish_answer_does_not_forget_a_newer_kept_event() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 62).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let host = ViaExecutor::new(RevokeBeforeAnswer {
        a: &a,
        vault: &vault,
        did: did.clone(),
        key_id: d2.clone(),
        events: before + 1,
        revoked: Cell::new(false),
    });
    let flow = LinkFlow::open(
        &host,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&phone, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let refused = flow
        .confirm(&claimed, entry("Phone", DeviceKind::PhoneApp), false)
        .await;

    let kept = vault.pending_publish(scid).unwrap().expect("still kept");
    assert!(matches!(kept.op, Op::Revoke { .. }));
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_no_master_key_on_the_prefix(&a, &vault, &did, &d2, before + 1).await;
}

/// A revoke of two keys that lost its seq to another holder's revoke of one of them: revoking
/// the one left replaces it, since the log takes no second revoke of the other.
#[tokio::test]
async fn a_multi_key_revoke_partly_made_by_another_holder_is_finished_by_revoking_the_rest() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let both = ["d2".to_string(), "d3".to_string()];
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    a.fake().refuse_publish.set(true);
    revoke(&a, &vault, &did, &both, None, &SystemClock, &OsRandom)
        .await
        .expect_err("the publish failed");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");

    let holder = vault.unlock(scid, MasterUse::Revoke, 0).unwrap();
    let event =
        ad4m_identity_core::build::revoke(&chain, holder.signer(0).unwrap(), &both[1..], None)
            .unwrap();
    let other = a.publish(std::slice::from_ref(&event)).await.unwrap();
    assert_eq!(other.seq, kept.seq);

    // d2 is still valid, so the kept revoke holds the master key back.
    let refused = unlink_key(&a, &vault, &did, &both[1], &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { seq }) if seq == kept.seq),
        "{refused:?}"
    );
    let revoked = revoke(&a, &vault, &did, &both[..1], None, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(revoked.head.seq, kept.seq + 1);
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys["d2"].revoked, Some(kept.seq + 1));
    assert_eq!(vault.pending_publish(scid).unwrap(), None);
}

/// Forwards to the executor `a`; right after `identity.openOffer`, another holder of the master
/// key publishes `event`.
struct PublishAfterOpen<'a> {
    a: &'a Custody,
    event: Event,
}

#[async_trait(?Send)]
impl ExecutorRpc for PublishAfterOpen<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.a.rpc().call(method, params).await?;
        if method == "identity.openOffer" {
            self.a.publish(std::slice::from_ref(&self.event)).await?;
        }
        Ok(answer)
    }
}

/// The offer is signed at one head, another holder revokes d2, and the ticket is signed at the
/// next head: that head counts too, so the log from before the revoke gets no master key.
#[tokio::test]
async fn every_head_the_master_key_signs_at_is_noted() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 48).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    // The other holder's revoke: signed with the same master key, outside this vault's flows.
    let other = vault.unlock(scid, MasterUse::Revoke, 0).unwrap();
    let event = ad4m_identity_core::build::revoke(
        &chain,
        other.signer(0).unwrap(),
        std::slice::from_ref(&d2),
        None,
    )
    .unwrap();
    let host = ViaExecutor::new(PublishAfterOpen { a: &a, event });
    let device = device_string(&phone, STORE_URL, SystemClock.now() + 300);
    LinkFlow::scan(
        &host,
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
    assert_eq!(a.events(&did).await.unwrap().len(), before + 1);
    assert_no_master_key_on_the_prefix(&a, &vault, &did, &d2, before).await;
}

/// Forwards to the executor `a`; after the first `identity.offers`, this holder revokes `key_id`
/// in another flow, and the executor serves the log from before it again.
struct RevokeDuringWait<'a> {
    a: &'a Custody,
    vault: &'a MemoryVault,
    did: String,
    key_id: String,
    events: usize,
    lists: Cell<usize>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RevokeDuringWait<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let mut answer = self.a.rpc().call(method, params).await?;
        if method == "identity.log" && self.lists.get() > 0 {
            answer["events"]
                .as_array_mut()
                .expect("a log has events")
                .truncate(self.events);
        }
        if method == "identity.offers" {
            self.lists.set(self.lists.get() + 1);
            if self.lists.get() == 1 {
                revoke(
                    self.a,
                    self.vault,
                    &self.did,
                    std::slice::from_ref(&self.key_id),
                    None,
                    &SystemClock,
                    &OsRandom,
                )
                .await
                .unwrap();
            }
        }
        Ok(answer)
    }
}

/// A wait for a claim keeps its first log across list requests: a mark raised meanwhile by
/// another flow is seen before the next request is signed.
#[tokio::test]
async fn a_wait_for_a_claim_sees_a_mark_raised_meanwhile() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 49).await;
    let host = ViaExecutor::new(RevokeDuringWait {
        a: &a,
        vault: &vault,
        did: did.clone(),
        key_id: d2,
        events: before,
        lists: Cell::new(0),
    });
    let flow = LinkFlow::open(
        &host,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let refused = flow.wait_for_claim().await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(host.rpc().lists.get(), 1);
}

/// Forwards to the executor `a`; while a push reads the store's key (`identity.log` without a
/// refresh), another flow notes a later head of `scid`.
struct MarkDuringPush<'a> {
    a: &'a Custody,
    vault: &'a MemoryVault,
    scid: String,
}

#[async_trait(?Send)]
impl ExecutorRpc for MarkDuringPush<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" && params["fresh"] == false {
            let later = Head {
                seq: 99,
                hash: hash_bytes(b"a later head"),
            };
            self.vault
                .mark_head_used(&self.scid, &later, &|_| true)
                .unwrap();
        }
        self.a.rpc().call(method, params).await
    }
}

/// A mark raised between a push's log read and its seal stops the seal; the push waits on the
/// retry list for a newer log.
#[tokio::test]
async fn a_push_sees_a_mark_raised_before_its_seal() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 50).await;
    let host = ViaExecutor::new(MarkDuringPush {
        a: &a,
        vault: &vault,
        scid: ad4m_identity_core::scid_of(&did).unwrap().to_string(),
    });
    let calls = a.fake().methods().len();
    let refused = send_master(&host, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    let sent = a.fake().methods()[calls..].to_vec();
    assert!(!sent.iter().any(|m| m == "identity.inboxPut"), "{sent:?}");
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
}

/// The vault's master key, counting what it signs.
struct CountingSigner {
    inner: KeySigner,
    signs: Arc<AtomicU64>,
}

impl Signer for CountingSigner {
    fn key(&self) -> String {
        self.inner.key()
    }
    fn sign(&self, bytes: &[u8]) -> [u8; 64] {
        self.signs.fetch_add(1, Ordering::SeqCst);
        self.inner.sign(bytes)
    }
}

impl MasterSigner for CountingSigner {
    fn index(&self) -> u32 {
        self.inner.index()
    }
    fn seal_self(
        &self,
        did: &str,
        to: &str,
        to_enc: &str,
        address: &InboxAddress,
        by: link::SignedBy,
        sent_at: u64,
        random: &dyn Random,
    ) -> Result<String, inbox::InboxError> {
        self.inner
            .seal_self(did, to, to_enc, address, by, sent_at, random)
    }
}

/// Forwards to the executor `a`; at the first call `when` picks, another flow notes a later head
/// of `scid`.
struct MarkDuringRecordWrite<'a> {
    a: &'a Custody,
    vault: &'a MemoryVault,
    scid: &'a str,
    signs: &'a AtomicU64,
    when: fn(&str, &Value, u64) -> bool,
    raised: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for MarkDuringRecordWrite<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if !self.raised.get() && (self.when)(method, &params, self.signs.load(Ordering::SeqCst)) {
            self.raised.set(true);
            let later = Head {
                seq: 99,
                hash: hash_bytes(b"a later head"),
            };
            self.vault
                .mark_head_used(self.scid, &later, &|_| true)
                .unwrap();
        }
        self.a.rpc().call(method, params).await
    }
}

/// A master-signed record write checks the log again before each signature: a mark another flow
/// raises during the write stops the signature that follows. As the master, the envelope and then
/// the store request are signed; as the recovery reader, the read's request comes first.
#[tokio::test]
async fn a_record_write_sees_a_mark_raised_before_each_master_signature() {
    type When = fn(&str, &Value, u64) -> bool;
    // The call during which the mark moves, whether the words read the record, what was signed
    // by then, and the call that must not follow.
    let cases: [(When, bool, u64, &str); 3] = [
        (
            |method, params, _| method == "identity.log" && params["fresh"] == false,
            true,
            0,
            "identity.record",
        ),
        (
            |method, _, _| method == "identity.record",
            false,
            0,
            "identity.recordPut",
        ),
        (
            |method, params, signs| {
                signs > 0 && method == "identity.log" && params["fresh"] == false
            },
            false,
            1,
            "identity.recordPut",
        ),
    ];
    for (case, (when, as_words, signed, never)) in cases.into_iter().enumerate() {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let vault = MemoryVault::new();
        let did = create(&a, &vault, 51).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let signs = Arc::new(AtomicU64::new(0));
        let counting = || CountingSigner {
            inner: KeySigner::new(&first_master(51).to_bytes(), 0),
            signs: signs.clone(),
        };
        let signer = counting();
        let unlocked = Unlocked::new(Box::new(counting()), MasterUse::Record, SystemClock.now());
        let host = ViaExecutor::new(MarkDuringRecordWrite {
            a: &a,
            vault: &vault,
            scid: &scid,
            signs: &signs,
            when,
            raised: Cell::new(false),
        });
        let secret = words::recovery_secret(&words::seed(&words::from_entropy(&[51; 16])));
        let reader = if as_words {
            record::Reader::Recovery {
                secret: &secret,
                master: &signer,
                clock: &SystemClock,
            }
        } else {
            record::Reader::Master {
                master: &unlocked,
                clock: &SystemClock,
            }
        };
        let calls = a.fake().methods().len();
        let refused = record::write_as(&host, &vault, &did, &reader, &[], None, &OsRandom).await;
        assert!(
            matches!(refused, Err(ClientError::ServedLog { .. })),
            "case {case}: {refused:?}"
        );
        assert_eq!(signs.load(Ordering::SeqCst), signed, "case {case}");
        let sent = a.fake().methods()[calls..].to_vec();
        assert!(!sent.iter().any(|m| m == never), "case {case}: {sent:?}");
    }
}

/// An executor can serve the log from before the vault's last use of the master key, while the
/// log still holds the current master, so the key index finds nothing missing. A rotation, a
/// pending revoke and the record's re-attestation sign nothing on it.
#[tokio::test]
async fn a_rotation_and_a_pending_revoke_refuse_a_log_below_the_vaults_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 44).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[44; 16]);
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let flaky = ViaExecutor::new(RefusingRevoke {
        inner: a.rpc(),
        refuse: Cell::new(true),
        puts: Cell::new(0),
    });
    let failed = revoke_and_rotate(
        &flaky,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    let before_unlink = a.events(&did).await.unwrap().len();
    unlink_key(&a, &vault, &did, &d3, &SystemClock, &OsRandom)
        .await
        .unwrap();

    let host = ViaExecutor::new(OlderLog {
        inner: a.rpc(),
        events: before_unlink,
    });
    let publishes = a.fake().publishes.get();
    let unlocks = vault.unlocks();
    let refused = rotate(&host, &vault, &did, &words, &[], &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    let refused = finish_revoke(
        &host,
        &vault,
        &did,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(
            &refused,
            Err(ClientError::RotatedNotRevoked { cause, .. })
                if cause.to_string().contains("the master key was used at")
        ),
        "{refused:?}"
    );
    let refused = reattest_recovery(&host, &vault, &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    assert_eq!(vault.unlocks(), unlocks);
    assert_eq!(vault.staged_index(&scid).unwrap(), None);
}

/// A distrusted writer's version whose recovery pair a rotation left stale: its key has only that
/// writer's word, so no write attests it. A device write is refused, and a rotation, which
/// brings the words' own recovery key, writes over the version.
#[tokio::test]
async fn a_distrusted_record_with_a_stale_recovery_pair_waits_for_the_words() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 45).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[45; 16]);
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let stolen_at = SystemClock.now() * 1000;
    record::write(&b, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();

    // No write lands after the rotation, so the stolen device's version, with master #0's
    // attestation, stays the newest.
    a.fake().refuse_record_puts.set(usize::MAX);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(rotated.record.is_err(), "{:?}", rotated.record);
    assert_eq!(
        vault.head_used(&scid).unwrap().map(|head| head.seq),
        Some(rotated.head.seq),
        "the published rotation is a use of the master key"
    );
    a.fake().refuse_record_puts.set(0);

    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(stolen_at),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(
        matches!(revoked.record, Err(ClientError::RecoveryNeedsReattest)),
        "{:?}",
        revoked.record
    );
    let refused = reattest_recovery(&a, &vault, &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::RecoveryNeedsReattest)),
        "{refused:?}"
    );

    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    let written = rotated.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, written);
    assert_eq!(
        opened.record.devices.keys().collect::<Vec<_>>(),
        vec!["d1"],
        "nothing of the refused version is kept"
    );
    assert_eq!(opened.recovery.unwrap().attestation.key_id, "m2");
}

/// Forwards to the executor `a`; right after the first record write landed, the desktop (device
/// key `key_id`, seed 2) unlinks itself: the log moves on during a rotation's hand-over, by an
/// event the vault's mark does not know.
struct EndedDuringRecordPut<'a> {
    a: &'a Custody,
    desk: &'a Custody,
    did: String,
    key_id: String,
    ended: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for EndedDuringRecordPut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.a.rpc().call(method, params).await?;
        if method == "identity.recordPut" && !self.ended.replace(true) {
            let _ = unlink_self(
                self.desk,
                &self.did,
                &self.key_id,
                &SigningKey::from_bytes(&[2; 32]),
            )
            .await
            .expect("the desktop unlinks itself");
        }
        Ok(answer)
    }
}

/// A holder ended while the rotation writes the record gets no master key and no mark: the
/// hand-over picks the holders on a log read after that write.
#[tokio::test]
async fn a_holder_ended_during_the_record_write_gets_no_new_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2) = with_a_holding_desk(&a, &desk, &vault, &MemoryVault::new(), 71).await;
    let events = a.events(&did).await.unwrap();
    let before = events.len();
    // The desktop is a holder the hand-over would send the key to, had it not ended.
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let chain = ad4m_identity_core::fold(&events).unwrap();
    assert_eq!(
        held_master(&chain, &d2, &opened.record.devices[&d2]),
        Some(0)
    );
    let host = ViaExecutor::new(EndedDuringRecordPut {
        a: &a,
        desk: &desk,
        did: did.clone(),
        key_id: d2.clone(),
        ended: Cell::new(false),
    });
    let calls = a.fake().methods().len();
    let rotated = rotate(
        &host,
        &vault,
        &did,
        &words::from_entropy(&[71; 16]),
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    assert!(host.rpc().ended.get());
    assert_eq!(a.events(&did).await.unwrap().len(), before + 2);
    let sent = a.fake().methods()[calls..].to_vec();
    assert!(!sent.iter().any(|m| m == "identity.inboxPut"), "{sent:?}");
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
    assert!(vault.pending_pushes().unwrap().is_empty());
    rotated.record.unwrap();
}

/// Forwards to `inner`, but answers the next `left` publishes with `code`; the store never sees
/// them.
struct FailingPublish<'a, R> {
    inner: &'a R,
    code: u16,
    left: Cell<usize>,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for FailingPublish<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" && self.left.get() > 0 {
            self.left.set(self.left.get() - 1);
            return Err(RpcError {
                code: self.code,
                message: "the publish did not go through".into(),
            });
        }
        self.inner.call(method, params).await
    }
}

/// A rotation of `did` whose first `times` publishes are answered `code` and reach no store.
async fn rotate_with_failing_publishes(
    a: &Custody,
    vault: &MemoryVault,
    did: &str,
    entropy: u8,
    unlink: &[String],
    code: u16,
    times: usize,
) -> ClientError {
    let host = ViaExecutor::new(FailingPublish {
        inner: a.rpc(),
        code,
        left: Cell::new(times),
    });
    let words = words::from_entropy(&[entropy; 16]);
    let failed = rotate(&host, vault, did, &words, unlink, &SystemClock, &OsRandom)
        .await
        .expect_err("no publish went through");
    assert_eq!(host.rpc().left.get(), 0);
    failed
}

fn masters(events: &[Event]) -> usize {
    ad4m_identity_core::fold(events)
        .unwrap()
        .state()
        .masters
        .len()
}

/// A `rotate` no publish of which reached the store stays kept. The next rotation builds its own
/// (here with another unlink list) and does not send the kept one first, which would rotate the
/// master twice.
#[tokio::test]
async fn a_kept_rotate_the_log_never_took_is_built_anew_by_the_next_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 72).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let failed = rotate_with_failing_publishes(&a, &vault, &did, 72, &[], 503, MAX_TRIES).await;
    assert!(matches!(failed, ClientError::LogBusy), "{failed:?}");
    assert!(matches!(
        vault.pending_publish(&scid).unwrap().map(|e| e.op),
        Some(Op::Rotate { .. })
    ));

    let publishes = a.fake().publishes.get();
    let words = words::from_entropy(&[72; 16]);
    let rotated = rotate(
        &a,
        &vault,
        &did,
        &words,
        std::slice::from_ref(&d2),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 1, "one rotation");
    assert_eq!((rotated.index, rotated.unlinked), (1, vec![d2]));
    let events = a.events(&did).await.unwrap();
    assert_eq!((events.len(), masters(&events)), (before + 1, 2));
    assert_eq!(vault.pending_publish(&scid).unwrap(), None);
    assert_eq!(
        vault.head_used(&scid).unwrap().map(|head| head.seq),
        Some(rotated.head.seq)
    );
}

/// Another event took the seq of a kept `rotate`: the next rotation builds on the log with that
/// event, and the vault's key is usable after it.
#[tokio::test]
async fn a_kept_rotate_whose_seq_was_taken_is_replaced_by_the_next_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 73).await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    rotate_with_failing_publishes(&a, &vault, &did, 73, &[], 503, MAX_TRIES).await;
    let _ = unlink_self(&phone, &did, &d3, &SigningKey::from_bytes(&[3; 32]))
        .await
        .unwrap();

    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { .. })),
        "{refused:?}"
    );

    let words = words::from_entropy(&[73; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert_eq!(vault.pending_publish(&scid).unwrap(), None);
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
}

/// An identity with two linked apps (`d2` kept the master key) and a kept `rotate` whose seq the
/// second app's `unlink` of itself took, so the rotation can never land on this log. Answers the
/// did and `d2`.
async fn with_a_taken_kept_rotate(
    a: &Custody,
    desk: &Custody,
    phone: &Custody,
    vault: &MemoryVault,
    entropy: u8,
) -> (String, String) {
    let (did, d2, _) = with_a_keeper(a, desk, vault, entropy).await;
    let d3 = link_app(
        a,
        vault,
        &did,
        phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    rotate_with_failing_publishes(a, vault, &did, entropy, &[], 503, MAX_TRIES).await;
    let _ = unlink_self(phone, &did, &d3, &SigningKey::from_bytes(&[3; 32]))
        .await
        .unwrap();
    (did, d2)
}

/// A stolen device is revoked without the words although another event holds the seq of a kept
/// `rotate`: ending a key only narrows trust. The kept rotate stays and the mark stays under it,
/// since the log may be a fork of the one the rotation is in.
#[tokio::test]
async fn a_kept_rotate_whose_seq_was_taken_does_not_block_a_plain_revoke() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2) = with_a_taken_kept_rotate(&a, &desk, &phone, &vault, 78).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    let mark = vault.head_used(scid).unwrap();

    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert!(chain.state().keys[&d2].revoked.is_some());
    assert_eq!(chain.state().masters.len(), 1, "no rotation");
    assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept));
    assert_eq!(vault.head_used(scid).unwrap(), mark);
}

/// Going past a taken kept `rotate` to end a key leaves every other use of the master key
/// refused: a plain `revoke` and an `unlink` neither forget the rotate nor move the mark.
#[tokio::test]
async fn after_a_plain_revoke_past_a_taken_kept_rotate_send_master_is_still_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let tablet = custody(&store, 4);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 80).await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let d4 = link_app(
        &a,
        &vault,
        &did,
        &tablet,
        entry("Tablet", DeviceKind::PhoneApp),
        false,
    )
    .await;
    rotate_with_failing_publishes(&a, &vault, &did, 80, &[], 503, MAX_TRIES).await;
    let _ = unlink_self(&phone, &did, &d3, &SigningKey::from_bytes(&[3; 32]))
        .await
        .unwrap();
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    let mark = vault.head_used(scid).unwrap();
    let seq = kept.seq;
    let still_refused = |refused: Result<_, ClientError>| {
        assert!(
            matches!(refused, Err(ClientError::ForkedLog { seq: at }) if at == seq),
            "{refused:?}"
        );
        assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept.clone()));
        assert_eq!(vault.head_used(scid).unwrap(), mark);
    };

    let ends = std::slice::from_ref(&d3);
    revoke(&a, &vault, &did, ends, None, &SystemClock, &OsRandom)
        .await
        .unwrap();
    still_refused(send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await);

    unlink_key(&a, &vault, &did, &d4, &SystemClock, &OsRandom)
        .await
        .unwrap();
    still_refused(send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await);
}

/// A kept `rotate` whose seq was taken is only ever replaced by a rotation, and stays until the
/// mark holds the log that rotation builds on.
#[tokio::test]
async fn a_taken_kept_rotate_is_kept_until_the_mark_holds_its_log() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let phone = custody(&store, 3);
    let vault = MemoryVault::new();
    let (did, d2) = with_a_taken_kept_rotate(&a, &desk, &phone, &vault, 79).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    let words = words::from_entropy(&[79; 16]);

    let vault = RefusingVault(vault, &["mark_head_used"]);
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { .. })),
        "{refused:?}"
    );
    let refused = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom).await;
    assert!(matches!(refused, Err(ClientError::Vault(_))), "{refused:?}");
    assert_eq!(vault.0.pending_publish(scid).unwrap(), Some(kept));

    rotate(&a, &vault.0, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.0.pending_publish(scid).unwrap(), None);
    send_master(&a, &vault.0, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
}

/// The log already rotated to the master of a kept `rotate` (another holder of the words did it,
/// with another event): the kept one is forgotten and the vault's key is usable again.
#[tokio::test]
async fn a_kept_rotate_is_forgotten_once_the_log_rotated_to_its_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 74).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let phone = custody(&store, 3);
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    rotate_with_failing_publishes(&a, &vault, &did, 74, &[d3], 503, MAX_TRIES).await;
    let other = MemoryVault::new();
    let words = words::from_entropy(&[74; 16]);
    rotate(&a, &other, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();

    // The key the failed rotation staged is the log's current one.
    refresh_master(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(vault.pending_publish(&scid).unwrap(), None);
}

/// A `rotate` refused for good discards the staged key, so the kept event is not published again:
/// the log would name a master the vault does not keep.
#[tokio::test]
async fn a_kept_rotate_whose_key_was_discarded_is_not_published_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 75).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    rotate_with_failing_publishes(&a, &vault, &did, 75, &[], 403, 1).await;
    assert_eq!(vault.staged_index(&scid).unwrap(), None);

    let publishes = a.fake().publishes.get();
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    // The seq is still free, so the rotation waits: a plain revoke is refused as well.
    let ends = std::slice::from_ref(&d2);
    let refused = revoke(&a, &vault, &did, ends, None, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    assert_eq!(a.events(&did).await.unwrap().len(), before);

    let words = words::from_entropy(&[75; 16]);
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
}

/// The words sign the `revoke` of `revoke_and_rotate` and of its resume, and the vault's mark
/// still moves to it: the vault's key is not used on the log from before it.
#[tokio::test]
async fn a_revoke_the_words_signed_raises_the_vaults_mark() {
    for resumed in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let phone = custody(&store, 3);
        let vault = MemoryVault::new();
        let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 76).await;
        let d3 = link_app(
            &a,
            &vault,
            &did,
            &phone,
            entry("Phone", DeviceKind::PhoneApp),
            false,
        )
        .await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        let words = words::from_entropy(&[76; 16]);
        let host = ViaExecutor::new(RefusingRevoke {
            inner: a.rpc(),
            refuse: Cell::new(resumed),
            puts: Cell::new(0),
        });
        let targets = std::slice::from_ref(&d3);
        let first = revoke_and_rotate(
            &host,
            &vault,
            &did,
            targets,
            None,
            &words,
            &SystemClock,
            &OsRandom,
        )
        .await;
        let head = if resumed {
            let Err(ClientError::RotatedNotRevoked { pending, .. }) = first else {
                panic!("expected RotatedNotRevoked, got {first:?}");
            };
            finish_revoke(
                &a,
                &vault,
                &did,
                &words,
                &pending,
                None,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap()
            .head
        } else {
            first.unwrap().head
        };

        let events = a.events(&did).await.unwrap().len();
        assert_eq!(head.seq as usize, events - 1);
        assert_eq!(
            vault.head_used(&scid).unwrap().map(|h| (h.seq, h.hash)),
            Some((head.seq, head.hash)),
            "resumed: {resumed}"
        );
        assert_eq!(vault.pending_publish(&scid).unwrap(), None);
        assert_no_master_key_on_the_prefix(&a, &vault, &did, &d2, events - 1).await;
    }
}

/// A record of the identity of `chain` as a store would serve it: version `version`, signed by
/// `signer`, with the store's receipt for the head of `chain`.
fn stored_record(
    chain: &KelChain,
    version: u64,
    recovery: Option<record_core::Recovery>,
    signer: &dyn Signer,
) -> Value {
    let sealed = record_core::seal_record(
        chain,
        version,
        &record_core::PrivateRecord::default(),
        recovery,
        signer,
        &mut rand_core::OsRng,
    )
    .unwrap();
    let receipt = record_core::sign_receipt(
        chain.id(),
        &sealed,
        &chain.head(),
        SystemClock.now(),
        &SigningKey::from_bytes(&STORE_SECRET),
    )
    .unwrap();
    json!({ "record": sealed, "receipt": receipt })
}

/// Master #0 of the identity [`create`] makes from `entropy`.
fn first_master(entropy: u8) -> SigningKey {
    words::master_key(&words::seed(&words::from_entropy(&[entropy; 16])), 0).unwrap()
}

/// The first two attestations `master` makes of one recovery key: `n` 1 and `n` 2.
fn two_attestations(
    chain: &KelChain,
    master: &SigningKey,
) -> (record_core::Recovery, record_core::Recovery) {
    let key = ad4m_identity_core::x25519_multikey_of(&X25519Secret::from([9; 32]));
    let mut seen = record_core::Seen::default();
    let first = record_core::attest_recovery_key(chain, key.clone(), &seen, master).unwrap();
    seen.attestations
        .insert(first.attestation.key_id.clone(), first.attestation.n);
    let second = record_core::attest_recovery_key(chain, key, &seen, master).unwrap();
    assert_eq!((first.attestation.n, second.attestation.n), (1, 2));
    (first, second)
}

fn is_stale_attestation<T>(result: &Result<T, ClientError>) -> bool {
    matches!(
        result,
        Err(ClientError::Record(
            record_core::RecordError::StaleAttestation { n: 1, min: 2 }
        ))
    )
}

/// A store picks the seq it signs. A reader that has accepted a record at the head after a
/// revoke refuses one the revoked device signed under a receipt for a seq before it, however
/// high its version; a reader with no mark has only the receipt's word.
#[tokio::test]
async fn a_record_backdated_under_a_revoked_writer_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 60).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let before = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let backdated = stored_record(&before, 100, None, &b.fake().device);

    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    revoked.record.unwrap();
    // No read since the revoke: its record write alone raised the seq mark.
    let revoked_at = before.head().seq + 1;

    *a.fake().serve_record.borrow_mut() = Some(backdated);
    let unmarked = record::read(&a, &MemoryVault::new(), &did).await.unwrap();
    assert_eq!(unmarked.unwrap().version, 100);
    let puts = a.fake().record_puts.get();
    for refused in [
        record::read(&a, &vault, &did).await.map(|_| ()),
        record::write(&a, &vault, &did, &[], &OsRandom)
            .await
            .map(|_| ()),
    ] {
        assert!(
            matches!(
                &refused,
                Err(ClientError::Record(record_core::RecordError::Backdated { signer, seq, min }))
                    if *signer == d2 && *seq == before.head().seq && *min == revoked_at
            ),
            "{refused:?}"
        );
    }
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// A reader that has seen a master's attestation `n` refuses a later version that carries
/// `n` - 1: an older recovery key put back.
#[tokio::test]
async fn a_record_with_an_older_attestation_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 61).await;
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let master = first_master(61);
    let (first, second) = two_attestations(&chain, &master);

    *a.fake().serve_record.borrow_mut() = Some(stored_record(&chain, 5, Some(second), &master));
    record::read(&a, &vault, &did).await.unwrap().unwrap();

    *a.fake().serve_record.borrow_mut() = Some(stored_record(&chain, 6, Some(first), &master));
    let read = record::read(&a, &vault, &did).await;
    assert!(is_stale_attestation(&read), "{read:?}");
    let puts = a.fake().record_puts.get();
    let written = record::write(&a, &vault, &did, &[], &OsRandom).await;
    assert!(is_stale_attestation(&written), "{written:?}");
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// The marks are the vault's, not one flow's: what a read saw holds for the record write of a
/// later revoke.
#[tokio::test]
async fn what_one_flow_saw_holds_for_the_next_flow_on_the_vault() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 62).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let master = first_master(62);
    let (first, second) = two_attestations(&chain, &master);

    *a.fake().serve_record.borrow_mut() = Some(stored_record(&chain, 5, Some(second), &master));
    record::read(&a, &vault, &did).await.unwrap().unwrap();
    let seen = vault
        .record_seen(ad4m_identity_core::scid_of(&did).unwrap())
        .unwrap();
    assert_eq!(
        (seen.version, seen.seq, seen.attestations.get("m0")),
        (5, chain.head().seq, Some(&2))
    );

    *a.fake().serve_record.borrow_mut() = Some(stored_record(&chain, 6, Some(first), &master));
    let puts = a.fake().record_puts.get();
    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(
        is_stale_attestation(&revoked.record),
        "{:?}",
        revoked.record
    );
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// A write over a distrusted writer's version keeps its recovery key, so the marks hold for
/// that version too: an older attestation there is refused, not copied into the next version.
#[tokio::test]
async fn a_distrusted_version_with_an_older_attestation_is_not_written_over() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 63).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let master = first_master(63);
    let (first, second) = two_attestations(&chain, &master);

    *a.fake().serve_record.borrow_mut() = Some(stored_record(&chain, 5, Some(second), &master));
    record::read(&a, &vault, &did).await.unwrap().unwrap();

    let stolen_at = SystemClock.now() * 1000;
    *a.fake().serve_record.borrow_mut() =
        Some(stored_record(&chain, 6, Some(first), &b.fake().device));
    let puts = a.fake().record_puts.get();
    let revoked = revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(stolen_at),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(
        is_stale_attestation(&revoked.record),
        "{:?}",
        revoked.record
    );
    let read = record::read(&a, &vault, &did).await;
    assert!(is_stale_attestation(&read), "{read:?}");
    let written = record::write(&a, &vault, &did, &[], &OsRandom).await;
    assert!(is_stale_attestation(&written), "{written:?}");
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// A receipt naming another event at its seq than the log holds is refused like any record
/// that does not hold.
#[tokio::test]
async fn a_record_with_a_receipt_for_another_log_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 64).await;
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let mut served = stored_record(&chain, 1, None, &first_master(64));
    let sealed: record_core::SealedRecord =
        serde_json::from_value(served["record"].clone()).unwrap();
    let other = Head {
        seq: 0,
        hash: hash_bytes(b"another incept"),
    };
    served["receipt"] = serde_json::to_value(
        record_core::sign_receipt(
            chain.id(),
            &sealed,
            &other,
            SystemClock.now(),
            &SigningKey::from_bytes(&STORE_SECRET),
        )
        .unwrap(),
    )
    .unwrap();
    *a.fake().serve_record.borrow_mut() = Some(served);

    let read = record::read(&a, &vault, &did).await;
    assert!(
        matches!(
            read,
            Err(ClientError::Record(record_core::RecordError::KelHash {
                seq: 0
            }))
        ),
        "{read:?}"
    );
}

// ─── the order of a device's holder facts ───

/// Writes the next version of the record of `did` as a writer that does not follow this client's
/// rules: `edit` changes the newest record, and `writer`'s device key signs it.
async fn put_edited(
    writer: &Custody,
    did: &str,
    edit: impl FnOnce(&mut record_core::PrivateRecord),
) {
    let mut opened = record::read(writer, &MemoryVault::new(), did)
        .await
        .unwrap()
        .unwrap();
    edit(&mut opened.record);
    let chain = ad4m_identity_core::fold(&writer.events(did).await.unwrap()).unwrap();
    let sealed = record_core::seal_record(
        &chain,
        opened.version + 1,
        &opened.record,
        opened.recovery,
        &writer.fake().device,
        &mut rand_core::OsRng,
    )
    .unwrap();
    writer.record_put(&sealed).await.unwrap();
}

/// The holder fact in the entry of `key_id`, as a reader with no marks sees it.
async fn fact_of(executor: &Custody, did: &str, key_id: &str) -> record_core::HolderFact {
    let opened = record::read(executor, &MemoryVault::new(), did)
        .await
        .unwrap()
        .unwrap();
    opened.record.devices[key_id].holder_fact.clone().unwrap()
}

/// `desk` takes the master key of `did` and then removes its copy, and `a` (whose vault is
/// `vault`) reads the record after each. Answers `desk`'s key id and the holder fact it signed
/// while it held the key.
async fn a_desk_that_gave_the_master_up(
    a: &Custody,
    vault: &MemoryVault,
    did: &str,
    desk: &Custody,
    desk_vault: &MemoryVault,
) -> (String, record_core::HolderFact) {
    let d2 = holding_app(
        a,
        vault,
        did,
        desk,
        desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    record::read(a, vault, did).await.unwrap().unwrap();
    let held = fact_of(a, did, &d2).await;
    assert!(held.holds_master);
    remove_master(desk, desk_vault, did, &OsRandom)
        .await
        .unwrap();
    record::read(a, vault, did).await.unwrap().unwrap();
    assert!(!fact_of(a, did, &d2).await.holds_master);
    (d2, held)
}

/// A writer sets `key_id`'s entry back to holding master #0, with its older holder fact.
async fn put_the_older_fact_back(
    writer: &Custody,
    did: &str,
    key_id: &str,
    held: record_core::HolderFact,
) {
    put_edited(writer, did, |record| {
        let entry = record.devices.get_mut(key_id).unwrap();
        entry.holds_master = HoldsMaster::Yes;
        entry.master_index = Some(0);
        entry.holder_fact = Some(held);
    })
    .await;
}

fn is_stale_fact<T>(result: &Result<T, ClientError>, of: &str) -> bool {
    matches!(
        result,
        Err(ClientError::Record(
            record_core::RecordError::StaleHolderFact { key_id, n: 1, min: 3 }
        )) if key_id == of
    )
}

/// A writer puts a device's older `holdsMaster: true` fact back after a reader saw the newer
/// `false` one: the reader refuses the record and writes nothing over it.
#[tokio::test]
async fn a_record_that_puts_an_older_holder_fact_back_is_refused() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 70).await;
    let (d2, held) = a_desk_that_gave_the_master_up(&a, &vault, &did, &desk, &desk_vault).await;
    put_the_older_fact_back(&a, &did, &d2, held).await;

    // The record holds for a reader with no marks: only the mark refuses it.
    assert!(fact_of(&a, &did, &d2).await.holds_master);
    let read = record::read(&a, &vault, &did).await;
    assert!(is_stale_fact(&read, &d2), "{read:?}");
    let puts = a.fake().record_puts.get();
    let rename = Change::Rename {
        key_id: d2.clone(),
        name: "Study".into(),
    };
    let written = record::write(&a, &vault, &did, &[rename], &OsRandom).await;
    assert!(is_stale_fact(&written, &d2), "{written:?}");
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// The same record under a rotation: the device that gave the master key up is not sent the new
/// one, though the store serves its older `true` fact.
#[tokio::test]
async fn a_rotation_sends_no_master_on_an_older_holder_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 71).await;
    let (d2, held) = a_desk_that_gave_the_master_up(&a, &vault, &did, &desk, &desk_vault).await;
    put_the_older_fact_back(&a, &did, &d2, held).await;

    let before = a.fake().methods().len();
    let rotated = rotate(
        &a,
        &vault,
        &did,
        &words::from_entropy(&[71; 16]),
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
    assert!(!a.fake().methods()[before..]
        .iter()
        .any(|method| method == "identity.inboxPut"));
    assert!(is_stale_fact(&rotated.record, &d2), "{:?}", rotated.record);
}

/// A holder fact is proven by the master only where a flow has it in hand. A write after it
/// that leaves the holder claim as it is carries the proven fact unchanged: the same `n`,
/// device signature and master signature, with nothing signed again.
#[tokio::test]
async fn a_background_write_after_a_take_keeps_the_proven_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 74).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let proven = fact_of(&a, &did, &d2).await;
    assert!(
        proven.holds_master && proven.master_sig.is_some(),
        "{proven:?}"
    );

    hold_mark(
        &desk,
        &desk_vault,
        &did,
        &record::Reader::Executor,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(fact_of(&a, &did, &d2).await, proven);
    complete_pending_mark(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(fact_of(&a, &did, &d2).await, proven);
}

/// A take whose mark is owed ([`Taken::record_pending`]) proved its holder fact with the master
/// it took. [`complete_taken`] finishes it later with that stored fact: nothing is signed about
/// custody again, and the take's message is acknowledged once the record says so.
#[tokio::test]
async fn a_pending_take_completed_later_writes_the_fact_proven_at_take_time() {
    let store = TestStore::new();
    let WaitingMaster {
        a: _a,
        b,
        b_vault,
        did,
        d2,
        words: _,
    } = master_pushed_while_the_record_waits(&store).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let mut taken = take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the pushed master key waits in the inbox");
    assert!(taken.record_pending, "{taken:?}");
    let proven = b_vault
        .holder_fact(&scid)
        .unwrap()
        .expect("the take proved its fact");
    assert!(proven.master_index == Some(1) && proven.master_sig.is_some());

    let before = b.fake().methods().len();
    complete_taken(&b, &b_vault, &mut taken, &SystemClock, &OsRandom).await;
    assert!(!taken.record_pending, "{taken:?}");
    taken.record.as_ref().unwrap();
    assert!(matches!(taken.ack, Some(Ok(()))), "{:?}", taken.ack);
    assert!(!b.fake().methods()[before..]
        .iter()
        .any(|method| method == "identity.signHolderFact"));
    assert_eq!(fact_of(&b, &did, &d2).await, proven);
    assert!(take_master(&b, &b_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());

    // A take that owes nothing is left as it is.
    let before = b.fake().methods().len();
    complete_taken(&b, &b_vault, &mut taken, &SystemClock, &OsRandom).await;
    assert_eq!(b.fake().methods().len(), before);
}

/// Stops one flow at a chosen call: before the first `method` (or, with `after`, once it
/// answered) it tells `paused` and waits for `released`. `held` is what the record says about
/// the watched device after each record write this flow got stored.
struct PausedAt<'a> {
    inner: &'a Adapted,
    method: &'static str,
    after: bool,
    paused: RefCell<Option<oneshot::Sender<()>>>,
    released: RefCell<Option<oneshot::Receiver<()>>>,
    watched: Option<(&'a Custody, String, String)>,
    held: RefCell<Vec<HoldsMaster>>,
}

impl<'a> PausedAt<'a> {
    /// The executor, the sender that tells it reached `method`, and the one that lets it go.
    fn executor(
        inner: &'a Adapted,
        method: &'static str,
        after: bool,
        paused: oneshot::Sender<()>,
        released: oneshot::Receiver<()>,
        watched: Option<(&'a Custody, String, String)>,
    ) -> ViaExecutor<Self> {
        ViaExecutor::new(Self {
            inner,
            method,
            after,
            paused: RefCell::new(Some(paused)),
            released: RefCell::new(Some(released)),
            watched,
            held: RefCell::new(Vec::new()),
        })
    }

    async fn pause(&self) {
        let Some(paused) = self.paused.borrow_mut().take() else {
            return;
        };
        // The receiver lives as long as the race.
        let _ = paused.send(());
        let released = self.released.borrow_mut().take().expect("one pause");
        released.await.expect("the other flow lets this one go");
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for PausedAt<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == self.method && !self.after {
            self.pause().await;
        }
        let answer = self.inner.call(method, params).await;
        if let ("identity.recordPut", true, Some((reader, did, key_id))) =
            (method, answer.is_ok(), &self.watched)
        {
            let opened = record::read(reader, &MemoryVault::new(), did)
                .await
                .unwrap()
                .unwrap();
            let holds = opened.record.devices[key_id].holds_master;
            self.held.borrow_mut().push(holds);
        }
        if method == self.method && self.after {
            self.pause().await;
        }
        answer
    }
}

/// Two flows that wait for each other: a lost signal fails the test, it does not hang it.
async fn raced<A, B>(a: A, b: B) -> (A::Output, B::Output)
where
    A: std::future::Future,
    B: std::future::Future,
{
    tokio::time::timeout(Duration::from_secs(60), async { tokio::join!(a, b) })
        .await
        .expect("the paused flows finish")
}

/// A `create` on `a` whose incept landed, paused before its publish answer; then `b` takes a
/// copy of master #0 and a removal on `a`'s vault reserves, writes that `a` holds none and
/// pauses before its forget. Then the create (`retry`: another one with the same words, after
/// the paused one lost its publish answer) runs to its end, `b` asks to remove its own copy,
/// and `a`'s removal finishes. Answers what the two removals said.
async fn create_across_a_reserved_removal(
    entropy: u8,
    retry: bool,
) -> (
    Result<u64, ClientError>,
    Result<u64, ClientError>,
    Option<u32>,
    Option<u32>,
) {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();

    let ((create_paused, on_create), (removal_paused, on_removal)) =
        (oneshot::channel(), oneshot::channel());
    let ((release_create, create_released), (finish, finished)) =
        (oneshot::channel(), oneshot::channel());
    let creating = PausedAt::executor(
        a.rpc(),
        "identity.publish",
        true,
        create_paused,
        create_released,
        None,
    );
    let removing = PausedAt::executor(
        a.rpc(),
        "identity.inbox",
        false,
        removal_paused,
        finished,
        None,
    );
    let ((created, refused), removed) = raced(
        async {
            a.fake().lose_publish_answer.set(retry);
            let mut created = confirmed(entropy)
                .finish(&creating, &vault, this_computer(), &SystemClock, &OsRandom)
                .await;
            if retry {
                assert!(created.is_err(), "{created:?}");
                created = confirmed(entropy)
                    .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
                    .await;
            }
            let created = created.unwrap();
            let refused = remove_master(&b, &b_vault, &created.did, &OsRandom).await;
            finish.send(()).expect("the removal waits");
            (created, refused)
        },
        async {
            on_create.await.expect("the create published its incept");
            let did = a.status().await.unwrap().did.expect("the incept landed");
            holding_app(
                &a,
                &vault,
                &did,
                &b,
                &b_vault,
                entry("Desk", DeviceKind::DesktopApp),
            )
            .await;
            let (removed, ()) =
                tokio::join!(remove_master(&removing, &vault, &did, &OsRandom), async {
                    on_removal.await.expect("the removal wrote its mark");
                    release_create.send(()).expect("the create waits");
                });
            removed
        },
    )
    .await;
    created.record.unwrap().unwrap();
    (
        refused,
        removed,
        vault.master_index(&created.scid).unwrap(),
        b_vault.master_index(&created.scid).unwrap(),
    )
}

/// The create proves only the custody it installed: a removal that reserved while its publish
/// was out gets no newer proof written over it, so the other holder is the only copy.
#[tokio::test]
async fn a_create_delayed_past_a_reserved_removal_proves_no_custody() {
    let (refused, removed, kept, b_kept) = create_across_a_reserved_removal(76, false).await;
    assert!(
        matches!(refused, Err(ClientError::OnlyCopy)),
        "B removed the last copy: {refused:?}"
    );
    removed.unwrap();
    assert_eq!((kept, b_kept), (None, Some(0)));
}

/// The same words finishing a create store master #0 again: new custody, so the removal that
/// reserved before it forgets nothing, and the copy the record then proves is really kept.
#[tokio::test]
async fn a_create_finished_again_over_a_reserved_removal_keeps_the_key_it_proves() {
    let (refused, removed, kept, b_kept) = create_across_a_reserved_removal(77, true).await;
    refused.unwrap();
    assert!(
        matches!(removed, Err(ClientError::CustodyMoved)),
        "{removed:?}"
    );
    assert_eq!((kept, b_kept), (Some(0), None));
}

/// A vault that cannot tell which key it keeps (`master_index` is `None`) may keep one: the
/// removal reports no success and forgets nothing, and clears the retry list as a forget does:
/// the record says already that this device keeps none.
#[tokio::test]
async fn a_removal_over_an_unknown_index_fails_forgets_nothing_and_clears_the_retry_list() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 78).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let push = PendingPush { scid, key_id: d2 };
    vault.keep_push(&push).unwrap();
    let unsure = RefusingVault(vault, &["unknown_index"]);

    let removed = remove_master(&a, &unsure, &did, &OsRandom).await;

    assert!(
        matches!(&removed, Err(ClientError::Protocol(why)) if why.contains("cannot tell")),
        "{removed:?}"
    );
    assert_eq!(unsure.0.master_index(&push.scid).unwrap(), Some(0));
    assert!(unsure.pending_pushes().unwrap().is_empty());
}

/// A holder mark reads "this computer keeps the key" and pauses; a removal reserves and writes
/// that it holds none, and has not forgotten the key yet. The mark writes nothing: the custody
/// epoch moved. The removing app is not the custody service, so it signs no fact: only the
/// reservation stops the mark from putting the claim back for another holder to trust.
#[tokio::test]
async fn a_paused_holder_mark_writes_no_claim_over_a_reserved_removal() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 75).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    a.fake().not_custody.set(true);

    let ((mark_paused, on_mark), (removal_paused, on_removal)) =
        (oneshot::channel(), oneshot::channel());
    let (finish, finished) = oneshot::channel();
    let marking = PausedAt::executor(
        a.rpc(),
        "identity.record",
        false,
        mark_paused,
        on_removal,
        None,
    );
    let removing = PausedAt::executor(
        a.rpc(),
        "identity.inbox",
        false,
        removal_paused,
        finished,
        None,
    );
    let (marked, removed) = raced(
        async {
            let marked =
                hold_mark(&marking, &vault, &did, &record::Reader::Executor, &OsRandom).await;
            assert_eq!(
                vault.master_index(&scid).unwrap(),
                Some(0),
                "the removal has not forgotten the key yet"
            );
            let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
            assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
            let refused = remove_master(&b, &b_vault, &did, &OsRandom).await;
            assert!(
                matches!(refused, Err(ClientError::OnlyCopy)),
                "B removed the last copy: {refused:?}"
            );
            finish.send(()).expect("the removal waits");
            marked
        },
        async {
            on_mark.await.expect("the mark reached its record read");
            remove_master(&removing, &vault, &did, &OsRandom).await
        },
    )
    .await;
    // The mark writes no claim: it answers `CustodyMoved`, or decides again at the moved
    // epoch, finds the vault being emptied and leaves the entry as the removal wrote it
    // (the entry's `false` is checked above, while the removal still waited).
    assert!(
        matches!(marked, Err(ClientError::CustodyMoved) | Ok(_)),
        "{marked:?}"
    );
    let opened = record::read(&b, &b_vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
    removed.unwrap();
    assert_eq!(vault.master_index(&scid).unwrap(), None);
}

/// A holder mark that passed its custody check holds a record read before the removal's write:
/// the store takes only one of the two on that version. The removal's lands first, so the mark's
/// is stale, it reads again, finds custody moved and gone, and writes only "holds none".
#[tokio::test]
async fn a_holder_mark_that_passed_its_check_loses_to_the_removals_write() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 76).await;
    holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;

    let ((mark_paused, on_mark), (finish, finished)) = (oneshot::channel(), oneshot::channel());
    let marking = PausedAt::executor(
        a.rpc(),
        "identity.recordPut",
        false,
        mark_paused,
        finished,
        Some((&b, did.clone(), "d1".into())),
    );
    let (marked, ()) = raced(
        hold_mark(&marking, &vault, &did, &record::Reader::Executor, &OsRandom),
        async {
            on_mark.await.expect("the mark reached its record write");
            remove_master(&a, &vault, &did, &OsRandom).await.unwrap();
            finish.send(()).expect("the mark waits");
        },
    )
    .await;
    marked.unwrap();
    let held = marking.rpc().held.borrow().clone();
    assert_eq!(held, [HoldsMaster::No], "what the mark got stored");
}

/// A take stored the key and pauses while it proves its holder fact; a removal reserves. The
/// proof is not kept: the removal's own fact must stay the newest this custody can write.
#[tokio::test]
async fn a_holder_fact_proven_after_a_removal_reserved_is_not_kept() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 77).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &vault,
        &did,
        &b,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    send_master(&a, &vault, &did, "d2", &SystemClock, &OsRandom)
        .await
        .unwrap();

    let ((take_paused, on_take), (removal_paused, on_removal)) =
        (oneshot::channel(), oneshot::channel());
    let (finish, finished) = oneshot::channel();
    let taking = PausedAt::executor(
        b.rpc(),
        "identity.signHolderFact",
        false,
        take_paused,
        on_removal,
        None,
    );
    let removing = PausedAt::executor(
        b.rpc(),
        "identity.inbox",
        false,
        removal_paused,
        finished,
        None,
    );
    let (taken, removed) = raced(
        async {
            let taken = take_master(&taking, &b_vault, &OsRandom).await;
            assert_eq!(b_vault.master_index(&scid).unwrap(), Some(0));
            assert_eq!(b_vault.holder_fact(&scid).unwrap(), None);
            finish.send(()).expect("the removal waits");
            taken
        },
        async {
            on_take.await.expect("the take reached its proof");
            remove_master(&removing, &b_vault, &did, &OsRandom).await
        },
    )
    .await;
    let taken = taken.unwrap().expect("the pushed master key waits");
    assert!(
        matches!(taken.record, Err(ClientError::CustodyMoved)) && taken.ack.is_none(),
        "{taken:?}"
    );
    removed.unwrap();
    assert_eq!(b_vault.master_index(&scid).unwrap(), None);
}

/// The device that removed the master key still has its device key and the executor's custody
/// channel, so it can sign a newer fact naming the current master. Without the master it
/// proves nothing: the next rotation sends it no key.
#[tokio::test]
async fn a_rotation_sends_no_master_on_a_fact_signed_after_the_removal() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 99).await;
    let (d2, held) = a_desk_that_gave_the_master_up(&a, &vault, &did, &desk, &desk_vault).await;
    let n = fact_of(&a, &did, &d2).await.n + 1;
    let claimed = desk
        .sign_holder_fact(held.master_index.zip(held.vault), n)
        .await
        .unwrap()
        .unwrap();
    put_the_older_fact_back(&desk, &did, &d2, claimed).await;
    // The record reads: the fact is newer than every one seen.
    record::read(&a, &vault, &did).await.unwrap().unwrap();

    let before = a.fake().methods().len();
    let rotated = rotate(
        &a,
        &vault,
        &did,
        &words::from_entropy(&[99; 16]),
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
    assert!(!a.fake().methods()[before..]
        .iter()
        .any(|method| method == "identity.inboxPut"));
    assert!(rotated.record.is_ok(), "{:?}", rotated.record);
}

/// A fact another key signed raises no mark, however high its `n`: the device's own later fact
/// is still accepted.
#[tokio::test]
async fn an_unverified_holder_fact_raises_no_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 72).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let fact = |n: u64, signer: &SigningKey| {
        let mut fact = record_core::HolderFact::unsigned(
            &scid,
            &d2,
            Some((0, record_core::VaultId([7; 16]))),
            n,
        );
        fact.sig = encode_proof_value(&Signer::sign(signer, &fact.signing_bytes().unwrap()));
        fact
    };
    // Signed by d1 about d2.
    let forged = fact(1_000_000, &a.fake().device);
    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().holder_fact = Some(forged);
    })
    .await;
    record::read(&a, &vault, &did).await.unwrap().unwrap();
    let marks = vault.record_seen(&scid).unwrap().holder_facts;
    assert_eq!(marks, [("d1".to_string(), 1)].into_iter().collect());

    let own = fact(1, &desk.fake().device);
    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().holder_fact = Some(own);
    })
    .await;
    record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        vault.record_seen(&scid).unwrap().holder_facts.get(&d2),
        Some(&1)
    );
}

/// Each fact a device signs takes a higher `n` than the one in the record and than the highest
/// its vault has seen, so either alone keeps the order.
#[tokio::test]
async fn a_devices_holder_facts_count_up() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 73).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    assert_eq!(fact_of(&a, &did, "d1").await.n, 1);

    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    assert_eq!(fact_of(&a, &did, &d2).await.n, 1);
    // A removal signs twice: with its write, and again once the vault forgot the key.
    remove_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap();
    assert_eq!(fact_of(&a, &did, &d2).await.n, 3);

    // From the record's entry: the vault has no marks. A removal over a vault that keeps no
    // key still writes its mark and fact, and answers that it forgot nothing.
    desk_vault.record_seen_reset(&scid).unwrap();
    remove_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap_err();
    assert_eq!(fact_of(&a, &did, &d2).await.n, 4);

    // From the vault's mark: a writer dropped the fact from the entry.
    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().holder_fact = None;
    })
    .await;
    remove_master(&desk, &desk_vault, &did, &OsRandom)
        .await
        .unwrap_err();
    assert_eq!(fact_of(&a, &did, &d2).await.n, 5);
}

/// The last counter a signed fact can hold is signed; the write after it is refused before the
/// executor is asked to sign, writes nothing and moves no mark.
#[tokio::test]
async fn a_holder_fact_at_the_highest_counter_has_no_successor() {
    let max = ad4m_hash_chain::MAX_SAFE_INTEGER;
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 76).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let kept = Some((0, record_core::VaultId([7; 16])));
    let mut fact = record_core::HolderFact::unsigned(&scid, "d1", kept, max - 1);
    fact.sig = encode_proof_value(&Signer::sign(
        &a.fake().device,
        &fact.signing_bytes().unwrap(),
    ));
    put_edited(&a, &did, |record| {
        record.devices.get_mut("d1").unwrap().holder_fact = Some(fact);
    })
    .await;

    // "Keeps none" is the fact a write signs: "keeps master n" carries a proven one.
    let hold = [Change::HolderFact { kept: None }];
    record::write(&a, &vault, &did, &hold, &OsRandom)
        .await
        .unwrap();
    assert_eq!(fact_of(&a, &did, "d1").await.n, max);

    let marks = vault.record_seen(&scid).unwrap();
    assert_eq!(marks.holder_facts.get("d1"), Some(&max));
    let puts = a.fake().record_puts.get();
    let before = a.fake().methods().len();
    let written = record::write(&a, &vault, &did, &hold, &OsRandom).await;
    assert!(
        matches!(
            &written,
            Err(ClientError::Record(
                record_core::RecordError::HolderFactExhausted { key_id }
            )) if key_id == "d1"
        ),
        "{written:?}"
    );
    assert!(!a.fake().methods()[before..]
        .iter()
        .any(|method| method == "identity.signHolderFact" || method == "identity.recordPut"));
    assert_eq!(a.fake().record_puts.get(), puts);
    assert_eq!(vault.record_seen(&scid).unwrap(), marks);
}

/// An entry write that carries a device's older fact leaves the newer one standing.
#[tokio::test]
async fn a_device_entry_write_never_lowers_a_holder_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 74).await;
    let (d2, held) = a_desk_that_gave_the_master_up(&a, &vault, &did, &desk, &desk_vault).await;
    let change = Change::Device {
        key_id: d2.clone(),
        entry: DeviceEntry {
            holder_fact: Some(held),
            ..entry("Desk", DeviceKind::DesktopApp)
        },
    };
    record::write(&a, &vault, &did, &[change], &OsRandom)
        .await
        .unwrap();
    let fact = fact_of(&a, &did, &d2).await;
    assert_eq!((fact.holds_master, fact.n), (false, 3));
}

/// Forwards to the executor `inner` and changes its answer to `identity.recordPut`: `rewrite`
/// gets the answer and the envelope as the store holds it.
struct RewrittenPut<'a> {
    inner: &'a Adapted,
    rewrite: &'a dyn Fn(&mut Value, &record_core::SealedRecord),
}

#[async_trait(?Send)]
impl ExecutorRpc for RewrittenPut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let mut answer = self.inner.call(method, params.clone()).await?;
        if method == "identity.recordPut" {
            let mut sealed: record_core::SealedRecord =
                serde_json::from_value(params["record"].clone()).unwrap();
            sealed.sig = answer["sig"].as_str().unwrap().to_string();
            (self.rewrite)(&mut answer, &sealed);
        }
        Ok(answer)
    }
}

/// A write raises the marks only from an answer that proves it: the version written, and a
/// receipt that holds for the envelope written, signed by the trusted store over the log.
/// Any other answer is an error and raises nothing, so later reads still pass.
#[tokio::test]
async fn a_write_answer_that_does_not_prove_the_write_raises_no_mark() {
    use record_core::RecordError;
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 65).await;
    record::write(&a, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let signed = |sealed: &record_core::SealedRecord, at: &Head, key: [u8; 32]| {
        let key = SigningKey::from_bytes(&key);
        let receipt =
            record_core::sign_receipt(chain.id(), sealed, at, SystemClock.now(), &key).unwrap();
        serde_json::to_value(receipt).unwrap()
    };

    type Rewrite<'a> = &'a dyn Fn(&mut Value, &record_core::SealedRecord);
    type Refusal = fn(&RecordError) -> bool;
    let cases: [(&str, Rewrite, Refusal); 4] = [
        (
            "another version",
            &|answer, _| answer["version"] = json!(1000),
            |e| matches!(e, RecordError::Receipt(why) if why.contains("version 1000")),
        ),
        (
            "another envelope",
            &|answer, sealed| {
                let mut other = sealed.clone();
                other.nonce.push('1');
                answer["receipt"] = signed(&other, &chain.head(), STORE_SECRET);
            },
            |e| matches!(e, RecordError::Receipt(why) if why.contains("another envelope")),
        ),
        (
            "an unknown store key",
            &|answer, sealed| answer["receipt"] = signed(sealed, &chain.head(), [99; 32]),
            |e| matches!(e, RecordError::Receipt(why) if why.contains("not a trusted store")),
        ),
        (
            "another log",
            &|answer, sealed| {
                let other = Head {
                    seq: 0,
                    hash: hash_bytes(b"another incept"),
                };
                answer["receipt"] = signed(sealed, &other, STORE_SECRET);
            },
            |e| matches!(e, RecordError::KelHash { seq: 0 }),
        ),
    ];
    for (case, rewrite, expected) in cases {
        // The marks of the record as it stands, so only the write's answer can move them.
        record::read(&a, &vault, &did).await.unwrap().unwrap();
        let before = vault.record_seen(chain.id()).unwrap();
        let host = ViaExecutor::new(RewrittenPut {
            inner: a.rpc(),
            rewrite,
        });
        let written = record::write(&host, &vault, &did, &[], &OsRandom).await;
        assert!(
            matches!(&written, Err(ClientError::WriteReceipt(e)) if expected(e)),
            "{case}: {written:?}"
        );
        assert_eq!(vault.record_seen(chain.id()).unwrap(), before, "{case}");
        record::read(&a, &vault, &did).await.unwrap().unwrap();
    }
}

/// Forwards to the executor `a`, which publishes `event` before its first record write: the
/// log grows between the writer's read of it and the store's receipt.
struct PublishBeforePut<'a> {
    a: &'a Custody,
    event: RefCell<Option<Event>>,
}

#[async_trait(?Send)]
impl ExecutorRpc for PublishBeforePut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.a.rpc().keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.recordPut" {
            let event = self.event.borrow_mut().take();
            if let Some(event) = event {
                self.a.publish(std::slice::from_ref(&event)).await?;
            }
        }
        self.a.rpc().call(method, params).await
    }
}

/// A receipt for a seq past the log the writer sealed to is checked against the log as it is
/// now, and raises the marks to that seq. A revoke of an unlinked key leaves the readers and the
/// master as they are, so the store takes the write.
#[tokio::test]
async fn a_write_the_log_grew_under_is_proven_against_the_new_log() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 66).await;
    let desk = custody(&store, 2);
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    unlink_key(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let seed = words::seed(&words::from_entropy(&[66; 16]));
    let revoked = ad4m_identity_core::build::revoke(
        &chain,
        &words::master_key(&seed, 0).unwrap(),
        &[d2],
        None,
    )
    .unwrap();
    let host = ViaExecutor::new(PublishBeforePut {
        a: &a,
        event: RefCell::new(Some(revoked)),
    });

    // The creation's fact of d1 is n = 1; this write signs n = 2.
    let fact = Change::HolderFact { kept: None };
    let version = record::write(&host, &vault, &did, &[fact], &OsRandom)
        .await
        .unwrap();
    // No read since the write: it alone raised the receipt seq and the fact mark together.
    let seen = vault.record_seen(chain.id()).unwrap();
    assert_eq!((seen.version, seen.seq), (version, chain.head().seq + 1));
    assert_eq!(seen.holder_facts.get("d1"), Some(&2));
}

/// A master-signed write goes by the same rule: only an answer that proves it raises a mark.
#[tokio::test]
async fn a_master_signed_write_raises_marks_only_from_an_answer_that_proves_it() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 67).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let unlocked = vault
        .unlock(&scid, MasterUse::Record, SystemClock.now())
        .unwrap();
    let reader = record::Reader::Master {
        master: &unlocked,
        clock: &SystemClock,
    };
    record::read(&a, &vault, &did).await.unwrap().unwrap();
    let before = vault.record_seen(&scid).unwrap();

    let host = ViaExecutor::new(RewrittenPut {
        inner: a.rpc(),
        rewrite: &|answer, _| answer["version"] = json!(1000),
    });
    let refused = record::write_as(&host, &vault, &did, &reader, &[], None, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::WriteReceipt(_))),
        "{refused:?}"
    );
    assert_eq!(vault.record_seen(&scid).unwrap(), before);

    let fact = Change::HolderFact { kept: None };
    let version = record::write_as(&a, &vault, &did, &reader, &[fact], None, &OsRandom)
        .await
        .unwrap();
    let seen = vault.record_seen(&scid).unwrap();
    assert_eq!(seen.version, version);
    assert_eq!(seen.holder_facts.get("d1"), Some(&2));
}

/// What [`Meanwhile`] runs on an answer: the method, and the answer it may change.
type OnAnswer<'a> = Box<dyn Fn(&str, &mut Value) + 'a>;

/// Forwards to `inner`: `before` runs ahead of each call and `after` on each answer that came
/// back. What happens outside a flow while one of its calls is out.
struct Meanwhile<'a, R> {
    inner: &'a R,
    before: Box<dyn Fn(&str) + 'a>,
    after: OnAnswer<'a>,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for Meanwhile<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        (self.before)(method);
        let mut answer = self.inner.call(method, params).await?;
        (self.after)(method, &mut answer);
        Ok(answer)
    }
}

/// A clock past the unlock of `why`.
fn past_unlock(clock: &Ahead, why: MasterUse) {
    clock.0.set(why.ttl_s() + 1);
}

/// The card cannot be talked into another claim: [`LinkFlow::confirm`] reads whether the device
/// may keep the master key, and which key joins, from the claim the flow checked, not from the
/// fields it shows.
#[tokio::test]
async fn a_confirm_reads_the_checked_claim_not_the_fields_shown() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 60).await;
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    desk.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": false }),
        )
        .await
        .unwrap();
    let mut claimed = flow.wait_for_claim().await.unwrap();
    claimed.can_keep_master = true;
    let refused = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await;
    assert!(
        matches!(refused, Err(ClientError::NotAKeeper(_))),
        "{refused:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), 1);

    // The key shown is swapped for the holder's own device: the claim's key still joins.
    claimed.can_keep_master = false;
    claimed.device_key = a.fake().device_key();
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), false)
        .await
        .unwrap();
    assert_eq!(linked.key_id, "d2");
}

/// The vault cannot put the push on the retry list after the entry write failed: the `add`
/// stands, the push answers the vault's error, and the confirm's fallback still writes the entry.
#[tokio::test]
async fn a_confirm_writes_the_entry_when_the_vault_cannot_keep_the_push() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let memory = MemoryVault::new();
    let did = create(&a, &memory, 61).await;
    let vault = RefusingVault(memory, &["keep_push"]);
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    desk.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    a.fake().refuse_record_put.set(true);
    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect("the add stands");
    assert!(
        matches!(linked.master, Some(Err(ClientError::Vault(_)))),
        "{:?}",
        linked.master
    );
    linked.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&linked.key_id].holds_master,
        HoldsMaster::No
    );
}

/// The store's lookup can take any time: an unlock that expired during it seals and signs
/// nothing, and the push waits on the retry list for a new unlock.
#[tokio::test]
async fn a_push_whose_unlock_expired_during_the_store_lookup_sends_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 62).await;
    let clock = Ahead(Cell::new(0));
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            if method == "identity.log" && !vault.pending_pushes().unwrap().is_empty() {
                past_unlock(&clock, MasterUse::SendMaster);
            }
        }),
        after: Box::new(|_, _| {}),
    });
    let calls = a.fake().methods().len();
    let refused = send_master(&slow, &vault, &did, &d2, &clock, &OsRandom).await;
    assert!(
        matches!(
            refused,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Expired
            ))
        ),
        "{refused:?}"
    );
    let sent = a.fake().methods()[calls..].to_vec();
    assert!(!sent.iter().any(|m| m == "identity.inboxPut"), "{sent:?}");
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
}

/// The add stands once published: an unlock that expires after it is the push's answer in
/// `Linked`, the device's entry is still written, and the push waits on the retry list.
#[tokio::test]
async fn an_unlock_that_expires_after_the_add_is_the_pushs_answer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 65).await;
    let clock = Ahead(Cell::new(0));
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, _| {
            if method == "identity.publish" {
                past_unlock(&clock, MasterUse::Link);
            }
        }),
    });
    let device = device_string(&desk, STORE_URL, SystemClock.now() + 300);
    let flow = LinkFlow::scan(
        &slow,
        &vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &clock,
        &OsRandom,
    )
    .await
    .unwrap();
    take_ticket(&desk, &device.r).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();

    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect("the add stands, so the confirm answers Linked");
    assert!(
        matches!(
            &linked.master,
            Some(Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Expired
            )))
        ),
        "{:?}",
        linked.master
    );
    // Version 1 is the record `create` wrote.
    assert_eq!(linked.record.unwrap(), 2);
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
}

/// A vault that fails while a push checks its mark has not refused the key for good: the push
/// stays on the retry list.
#[tokio::test]
async fn a_push_the_vault_could_not_check_stays_on_the_retry_list() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let memory = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &memory, 63).await;
    let vault = RefusingVault(memory, &["head_used_after_push"]);
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(matches!(refused, Err(ClientError::Vault(_))), "{refused:?}");
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
}

/// A record that a revoked writer left does not stop the retries: the retry's entry write
/// replaces it, and the key goes.
#[tokio::test]
async fn a_retry_writes_over_a_distrusted_record_and_sends() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let stolen = custody(&store, 2);
    let desk = custody(&store, 3);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 64).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &stolen,
        entry("Stolen", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let d3 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    leave_a_distrusted_record(&a, &stolen, &vault, &did, &d2).await;
    vault
        .keep_push(&PendingPush {
            scid,
            key_id: d3.clone(),
        })
        .unwrap();

    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .expect("the retry goes on");
    assert!(retried.pushes[0].1.is_ok(), "{:?}", retried.pushes);
    assert!(vault.pending_pushes().unwrap().is_empty());
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d3].holds_master,
        HoldsMaster::Offered
    );
}

/// `stolen` (device `key_id`) writes the record and is revoked with a `since` before that write,
/// the revoke's own record write failing: the newest version is a distrusted writer's.
async fn leave_a_distrusted_record(
    a: &Custody,
    stolen: &Custody,
    vault: &MemoryVault,
    did: &str,
    key_id: &str,
) {
    let stolen_at = SystemClock.now() * 1000;
    record::write(stolen, vault, did, &[], &OsRandom)
        .await
        .unwrap();
    a.fake().refuse_record_puts.set(1);
    let revoked = revoke(
        a,
        vault,
        did,
        &[key_id.to_string()],
        Some(stolen_at),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(revoked.record.is_err(), "{:?}", revoked.record);
}

/// The record the batch first read can be gone by the time a later key goes: here the newest is
/// a distrusted writer's, and the batch's first entry write builds a new record without the other
/// devices. Each key goes only after its own entry is there.
#[tokio::test]
async fn a_retry_batch_never_sends_the_key_to_a_device_the_record_no_longer_lists() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let stolen = custody(&store, 2);
    let desk = custody(&store, 3);
    let laptop = custody(&store, 4);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 65).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &stolen,
        entry("Stolen", DeviceKind::DesktopApp),
        false,
    )
    .await;
    // d3 keeps the master key but both writes of its entry fail; d4 is listed.
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    desk.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    a.fake().refuse_record_puts.set(2);
    let d3 = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap()
        .key_id;
    let d4 = link_app(
        &a,
        &vault,
        &did,
        &laptop,
        entry("Laptop", DeviceKind::DesktopApp),
        true,
    )
    .await;
    vault
        .keep_push(&PendingPush {
            scid: scid.clone(),
            key_id: d4.clone(),
        })
        .unwrap();
    let older = a.rpc().call("identity.record", json!({})).await.unwrap();
    leave_a_distrusted_record(&a, &stolen, &vault, &did, &d2).await;

    // The retry's first read of the record is the older version, which lists d4.
    vault.record_seen_reset(&scid).unwrap();
    let reads = Cell::new(0);
    let reader = ReadsAtPush::new(&a, &vault, &did);
    let stale = ViaExecutor::new(Meanwhile {
        inner: &reader,
        before: Box::new(|method| {
            if method == "identity.record" {
                reads.set(reads.get() + 1);
                *a.fake().serve_record.borrow_mut() = (reads.get() == 1).then(|| older.clone());
            }
        }),
        after: Box::new(|_, _| {}),
    });
    let retried = retry_pushes(&stale, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(retried.pushes.len(), 2, "{:?}", retried.pushes);
    // Each device was listed when its own key went, not only once the batch ended.
    assert_eq!(
        *reader.puts.borrow(),
        vec![(d3.clone(), true), (d4.clone(), true)]
    );
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    for key_id in [&d3, &d4] {
        assert_eq!(
            opened.record.devices.get(key_id).map(|e| e.holds_master),
            Some(HoldsMaster::Offered),
            "{key_id} got the master key: {:?}",
            retried.pushes
        );
    }
}

/// A pending revocation waits for the key's `revoke`: an `unlink` does not stand in for it.
#[tokio::test]
async fn a_pending_revocation_stays_until_its_key_is_revoked() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let d2 = "d2".to_string();
    let pending = PendingRevocation {
        key_id: d2.clone(),
        reason: RevocationReason::LeftHost,
        at: 1,
    };
    record::write(
        &a,
        &vault,
        &did,
        &[Change::PendingRevocation(pending.clone())],
        &OsRandom,
    )
    .await
    .unwrap();
    unlink_key(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap()
        .record
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!opened.record.devices.contains_key(&d2));
    assert_eq!(opened.record.pending_revocations, vec![pending]);

    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap()
    .record
    .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(opened.record.pending_revocations.is_empty());
}

/// A record write seals to the readers of the log it was served: a log under the vault's mark,
/// which may still list a revoked device, gets no record.
#[tokio::test]
async fn a_record_write_refuses_a_log_below_the_vaults_mark() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let before = a.events(&did).await.unwrap().len();
    a.fake().refuse_record_puts.set(1);
    revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let host = ViaExecutor::new(OlderLog {
        inner: a.rpc(),
        events: before,
    });
    let puts = a.fake().record_puts.get();
    let refused = record::write(&host, &vault, &did, &[], &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// A write reads the store's key after it seals and before it puts. Another flow of the vault
/// can revoke a device in that wait: the vault then used the key on a newer log, and the write
/// puts nothing sealed on the log it read.
#[tokio::test]
async fn a_record_write_puts_nothing_when_the_vault_moves_on_while_it_waits() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 66).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let events = a.events(&did).await.unwrap();
    let newest = events.last().unwrap();
    let ahead = Head {
        seq: newest.seq + 1,
        hash: ad4m_identity_core::event_hash(newest).unwrap(),
    };
    // The write reads the log three times before it seals; the fourth read is the store
    // lookup after the seal.
    let reads = Cell::new(0);
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            if method == "identity.log" {
                reads.set(reads.get() + 1);
                if reads.get() == 4 {
                    vault.mark_head_used(scid, &ahead, &|_| true).unwrap();
                }
            }
        }),
        after: Box::new(|_, _| {}),
    });
    let puts = a.fake().record_puts.get();
    let refused = record::write(&slow, &vault, &did, &[], &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(reads.get(), 4);
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// One read the vault fails does not hide what it does answer: the mark still refuses an older
/// log to an `unlink`.
#[tokio::test]
async fn an_unreadable_kept_event_does_not_hide_the_mark() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let before = a.events(&did).await.unwrap().len();
    revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let vault = RefusingVault(vault, &["pending_publish"]);
    let host = ViaExecutor::new(OlderLog {
        inner: a.rpc(),
        events: before,
    });
    let d3 = "d3".to_string();
    let refused = unlink_key(&host, &vault, &did, &d3, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
}

/// An `unlink` does not stand in for a `revoke` the master signed and no log showed yet: the
/// kept `revoke` stays.
#[tokio::test]
async fn an_unlink_does_not_drop_a_kept_revoke_of_the_same_key() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let d2 = "d2".to_string();
    // Refused by the store, whose clock is behind the `since`.
    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        Some(SystemClock.now() * 1000 + 20_000),
        &SystemClock,
        &OsRandom,
    )
    .await
    .expect_err("refused");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    let refused = unlink_key(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept));
}

/// The ticket is signed after the log is read again: an unlock that expired during that read
/// signs nothing.
#[tokio::test]
async fn a_ticket_is_not_signed_after_the_unlock_expired() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 66).await;
    let device = device_string(&desk, STORE_URL, SystemClock.now() + 300);
    let clock = Ahead(Cell::new(0));
    let opened = Cell::new(false);
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            opened.set(opened.get() || method == "identity.openOffer");
            if method == "identity.log" && opened.get() {
                past_unlock(&clock, MasterUse::Link);
            }
        }),
        after: Box::new(|_, _| {}),
    });
    let refused = LinkFlow::scan(
        &slow,
        &vault,
        &did,
        OfferKind::Device,
        &device,
        STORE_URL,
        &clock,
        &OsRandom,
    )
    .await
    .map(|_| ());
    assert!(
        matches!(
            refused,
            Err(ClientError::Vault(
                ad4m_identity_client::VaultError::Expired
            ))
        ),
        "{refused:?}"
    );
    let methods = a.fake().methods();
    assert!(!methods.iter().any(|m| m == "identity.inboxPut"));
}

/// Yields before every call, so that two flows on one executor interleave at each of them.
struct Interleaved<'a>(&'a Adapted);

#[async_trait(?Send)]
impl ExecutorRpc for Interleaved<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.0.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        tokio::task::yield_now().await;
        self.0.call(method, params).await
    }
}

/// Two retries of one confirm at once (a double click), both finding the `add` in the log: one
/// does the work after it.
#[tokio::test]
async fn two_confirms_at_once_write_the_entry_once() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 67).await;
    let host = ViaExecutor::new(Interleaved(a.rpc()));
    let flow = LinkFlow::open(
        &host,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&desk, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    a.fake().lose_publish_answer.set(true);
    flow.confirm(&claimed, entry("One", DeviceKind::Server), false)
        .await
        .expect_err("the publish answer was lost");
    let (first, second) = tokio::join!(
        flow.confirm(&claimed, entry("One", DeviceKind::Server), false),
        flow.confirm(&claimed, entry("Two", DeviceKind::Server), false),
    );
    let lost = match (first, second) {
        (Ok(_), Err(lost)) | (Err(lost), Ok(_)) => lost,
        both => panic!("one confirm goes on: {both:?}"),
    };
    // The other stops after the `add`, before any follow-up call of its own.
    assert!(matches!(lost, ClientError::Step(_)), "{lost:?}");
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    // `create` wrote version 1; the two confirms wrote one more.
    assert_eq!(opened.version, 2);
}

/// The request is deleted with a master signature: an unlock that expired while the answer ran
/// signs no deletion. What the answer did stands, and the request stays.
#[tokio::test]
async fn an_expired_unlock_deletes_no_request() {
    // `confirm-revoke`: the unlock expires during the revoke's record write.
    let (a, b, _c, vault, did) = three_executors().await;
    b.post_request(
        &DeviceRequestBody::ConfirmRevoke {
            key_ids: vec!["d3".into()],
            rotate: false,
        },
        None,
    )
    .await
    .unwrap();
    let listed = a.requests(0).await.unwrap();
    let clock = Ahead(Cell::new(0));
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            if method == "identity.recordPut" {
                past_unlock(&clock, MasterUse::Revoke);
            }
        }),
        after: Box::new(|_, _| {}),
    });
    let answered = answer(&slow, &vault, &did, &listed[0], &clock, &OsRandom).await;
    assert!(
        matches!(
            answered,
            Ok(Answered::Revoked {
                deleted: Err(ClientError::Vault(
                    ad4m_identity_client::VaultError::Expired
                )),
                ..
            })
        ),
        "{answered:?}"
    );
    assert!(!a
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.deleteRequest"));

    // `send-master`: the unlock expires once the push is in the inbox.
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, _, _) = with_a_keeper(&a, &desk, &vault, 68).await;
    desk.post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    let clock = Ahead(Cell::new(0));
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, _| {
            if method == "identity.inboxPut" {
                past_unlock(&clock, MasterUse::SendMaster);
            }
        }),
    });
    let answered = answer(&slow, &vault, &did, &listed[0], &clock, &OsRandom).await;
    assert!(
        matches!(
            answered,
            Ok(Answered::MasterSent {
                deleted: Err(ClientError::Vault(
                    ad4m_identity_client::VaultError::Expired
                )),
                ..
            })
        ),
        "{answered:?}"
    );
    assert!(!a
        .fake()
        .methods()
        .iter()
        .any(|m| m == "identity.deleteRequest"));
}

/// A plain executor connection whose `identity.unwrapRecordKey` answers a bare string.
struct SecretAsText<'a>(&'a TestExecutor);

impl KeyCalls for SecretAsText<'_> {}

#[async_trait(?Send)]
impl ExecutorRpc for SecretAsText<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.unwrapRecordKey" {
            return Ok(json!("not an object"));
        }
        self.0.call(method, params).await
    }
}

/// An executor that answers something else than an object where a secret belongs is a bad
/// answer, not a panic.
#[tokio::test]
async fn a_secret_answered_without_its_object_is_a_bad_answer() {
    let (_a, b, _c, vault, did) = three_executors().await;
    // A node claimed with its wallet's enc key: its executor unwraps the record key.
    record::read(&b, &vault, &did).await.unwrap().unwrap();
    let odd = ViaExecutor::new(SecretAsText(b.fake()));
    let refused = record::read(&odd, &vault, &did).await;
    assert!(
        matches!(&refused, Err(ClientError::Rpc(e)) if e.code == 502),
        "{refused:?}"
    );
}

/// The record's receipt may name a seq past the log read just before it: the log is read once
/// more before the record is judged.
#[tokio::test]
async fn a_record_newer_than_the_log_read_is_checked_against_a_newer_log() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let logs = Cell::new(0);
    let behind_once = Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, answer| {
            if method == "identity.log" {
                logs.set(logs.get() + 1);
                if logs.get() == 1 {
                    answer["events"].as_array_mut().unwrap().truncate(1);
                }
            }
        }),
    };
    let behind = ViaExecutor::new(behind_once);
    let opened = record::read(&behind, &vault, &did).await;
    assert!(matches!(opened, Ok(Some(_))), "{opened:?}");
    logs.set(0);
    record::write(&behind, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
}

/// A rival of a flow of one vault: it runs once, at the flow's first look at the clock, which
/// is after the flow's log check and before it signs.
struct Rival<'a>(RefCell<Option<Box<dyn FnOnce() + 'a>>>);

impl Clock for Rival<'_> {
    fn now(&self) -> u64 {
        if let Some(rival) = self.0.borrow_mut().take() {
            rival();
        }
        SystemClock.now()
    }
}

/// Two flows of one vault that signed on the same log: only the one that signed first
/// publishes. The rival has either kept its `revoke` of `d3`, or already published it and
/// raised the mark.
#[tokio::test]
async fn a_flow_that_signed_after_another_of_its_vault_publishes_nothing() {
    for rival_published in [false, true] {
        let (a, _b, _c, vault, did) = three_executors().await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap();
        let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
        let rival =
            ad4m_identity_core::build::revoke(&chain, &first_master(6), &["d3".to_string()], None)
                .unwrap();
        let place = Head {
            seq: rival.seq,
            hash: ad4m_identity_core::event_hash(&rival).unwrap(),
        };
        let clock = Rival(RefCell::new(Some(Box::new(|| match rival_published {
            true => assert!(vault.mark_head_used(scid, &place, &|_| true).unwrap()),
            false => assert!(vault.keep_publish(&rival, None).unwrap()),
        }))));
        let publishes = a.fake().publishes.get();

        let second = revoke(
            &a,
            &vault,
            &did,
            &["d2".to_string()],
            None,
            &clock,
            &OsRandom,
        )
        .await;
        assert!(
            matches!(second, Err(ClientError::SignedMeanwhile { seq }) if seq == rival.seq),
            "rival published: {rival_published}: {second:?}"
        );
        assert_eq!(a.fake().publishes.get(), publishes);
        let kept = vault.pending_publish(scid).unwrap();
        assert_eq!(kept.as_ref(), (!rival_published).then_some(&rival));
    }
}

/// A rotation that signed after another flow of its vault publishes nothing, and its staged key
/// stays: that flow may rotate to the same master with the same words.
#[tokio::test]
async fn a_rotation_that_signed_after_another_of_its_vault_keeps_its_staged_key() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let vault = RefusingVault(vault, &["keep_publish_lost"]);
    let words = words::from_entropy(&[6; 16]);
    let publishes = a.fake().publishes.get();

    let lost = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom).await;

    assert!(
        matches!(lost, Err(ClientError::SignedMeanwhile { .. })),
        "{lost:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
}

/// A revoke-with-rotation without `since` does not stand in for a kept `revoke` that has one: it
/// publishes nothing. One with a `since` replaces it.
#[tokio::test]
async fn a_rotation_without_since_does_not_replace_a_kept_revoke_that_has_one() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let ends = ["d2".to_string()];
    let words = words::from_entropy(&[6; 16]);
    let now_ms = SystemClock.now() * 1000;
    // Refused by the store, whose clock is behind the `since`.
    revoke(
        &a,
        &vault,
        &did,
        &ends,
        Some(now_ms + 20_000),
        &SystemClock,
        &OsRandom,
    )
    .await
    .expect_err("refused");
    let kept = vault.pending_publish(scid).unwrap().expect("kept");
    let publishes = a.fake().publishes.get();

    let weaker = revoke_and_rotate(
        &a,
        &vault,
        &did,
        &ends,
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(weaker, Err(ClientError::ServedLog { .. })),
        "{weaker:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
    assert_eq!(vault.pending_publish(scid).unwrap(), Some(kept));
    assert_eq!(vault.staged_index(scid).unwrap(), None);

    revoke_and_rotate(
        &a,
        &vault,
        &did,
        &ends,
        Some(now_ms),
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let events = a.events(&did).await.unwrap();
    assert!(matches!(events.last().unwrap().op, Op::Revoke { since: Some(s), .. } if s == now_ms));
}

/// A device write does not wait for a kept `rotate` that ends no key and is the log's next event
/// (another app of this vault rotates). One that ends a key refuses the write: nothing is sealed
/// to a key the master signed away.
#[tokio::test]
async fn a_record_write_waits_only_for_a_kept_rotate_that_ends_a_key() {
    for unlink in [vec![], vec!["d2".to_string()]] {
        let (a, _b, _c, vault, did) = three_executors().await;
        let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
        let seed = words::seed(&words::from_entropy(&[6; 16]));
        let (_, salt) = words::next_commitment(&seed, 1).unwrap();
        let (next, _) = words::next_commitment(&seed, 2).unwrap();
        let master = words::master_key(&seed, 1).unwrap();
        let rotate = build::rotate(&chain, &master, &salt, Some(next), &unlink).unwrap();
        assert!(vault.keep_publish(&rotate, None).unwrap());
        let puts = a.fake().record_puts.get();

        let written = record::write(&a, &vault, &did, &[], &OsRandom).await;

        if unlink.is_empty() {
            written.unwrap();
            assert_eq!(a.fake().record_puts.get(), puts + 1);
        } else {
            assert!(
                matches!(written, Err(ClientError::ServedLog { .. })),
                "{written:?}"
            );
            assert_eq!(a.fake().record_puts.get(), puts);
        }
    }
}

/// The words' read of the record takes a record newer than the log read before it: the log is
/// read once more.
#[tokio::test]
async fn the_words_read_a_record_newer_than_the_log_read() {
    let (a, _b, _c, _vault, did) = three_executors().await;
    let new = custody(&a.fake().store, 4);
    let events = a.events(&did).await.unwrap();
    let mut behind = ad4m_identity_core::fold(&events[..1]).unwrap();
    let secret = words::recovery_secret(&words::seed(&words::from_entropy(&[6; 16])));
    let master = KeySigner::new(&first_master(6).to_bytes(), 0);
    let reader = record::Reader::Recovery {
        secret: &secret,
        master: &master,
        clock: &SystemClock,
    };

    let opened = record::read_as(
        &new,
        &MemoryVault::new(),
        &did,
        &mut behind,
        &reader,
        &OsRandom,
    )
    .await;

    assert!(matches!(opened, Ok(Some(_))), "{opened:?}");
    assert_eq!(behind.head().seq, events.last().unwrap().seq);
}

/// Another flow of the vault marks another head at the same seq between a flow's log check and
/// its mark: the flow stops, and the master key signs no `add` on the branch the vault did not
/// record.
#[tokio::test]
async fn a_head_another_flow_marked_first_at_the_same_seq_stops_the_flow() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let laptop = custody(&store, 3);
    let memory = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &memory, 80).await;
    let vault = RefusingVault(memory, &["rival_mark"]);
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    claim(&laptop, &flow.offer_string(), None).await.unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    // The log grows to a seq the vault has no mark at yet.
    let other = unlink_self(&a, &did, &d2, &SigningKey::from_bytes(&[2; 32]))
        .await
        .unwrap();
    let publishes = a.fake().publishes.get();
    let refused = flow
        .confirm(&claimed, entry("Laptop", DeviceKind::Server), false)
        .await;
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { seq }) if seq == other.head.seq),
        "{refused:?}"
    );
    assert_eq!(a.fake().publishes.get(), publishes);
}

/// Two flows of one vault, on a runtime that runs them side by side: this one passed its check
/// on a longer branch of the log, and the other marks the honest head, one below, before this
/// one marks. This flow stops, and the honest mark stands.
#[tokio::test]
async fn a_longer_branch_does_not_replace_the_mark_another_flow_raised() {
    let (a, _b, _c, memory, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    // The log grows by two events no use of the master key has seen.
    let _ = unlink_self(
        &a,
        &did,
        &"d2".to_string(),
        &SigningKey::from_bytes(&[2; 32]),
    )
    .await
    .unwrap();
    let longer = unlink_self(
        &a,
        &did,
        &"d3".to_string(),
        &SigningKey::from_bytes(&[3; 32]),
    )
    .await
    .unwrap();
    let honest = Head {
        seq: longer.head.seq - 1,
        hash: hash_bytes(b"another branch"),
    };
    assert!(memory.head_used(&scid).unwrap().unwrap().seq < honest.seq);
    let vault = RefusingVault(memory, &["rival_below"]);

    let refused = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Node,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .map(drop);
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { seq }) if seq == honest.seq),
        "{refused:?}"
    );
    assert_eq!(vault.head_used(&scid).unwrap(), Some(honest));
}

/// Another flow marks a higher head of another branch while this one publishes: the vault keeps
/// the published event, which the mark does not hold.
#[tokio::test]
async fn a_published_event_the_mark_does_not_hold_stays_kept() {
    let (a, _b, _c, memory, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let vault = RefusingVault(memory, &["rival_past_publish"]);

    let revoked = revoke(
        &a,
        &vault,
        &did,
        &["d2".to_string()],
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    let kept = vault.pending_publish(&scid).unwrap().expect("kept");
    assert_eq!(kept.seq, revoked.head.seq);
    assert_eq!(
        vault.head_used(&scid).unwrap().unwrap().seq,
        revoked.head.seq + 1
    );
}

/// The record write fails: the message is not acknowledged, so the next `take_master` takes
/// the same key again and records it.
#[tokio::test]
async fn a_take_whose_record_write_failed_keeps_the_message() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 81).await;
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let desk_vault = MemoryVault::new();

    desk.fake().refuse_record_put.set(true);
    let first = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("a master key waits");
    assert!(first.record.is_err(), "{:?}", first.record);
    let again = take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .expect("the message stayed");
    assert!(first.ack.is_none(), "{:?}", first.ack);
    assert!(matches!(again.ack, Some(Ok(()))), "{:?}", again.ack);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, again.record.unwrap());
    assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::Yes);
    assert!(take_master(&desk, &desk_vault, &OsRandom)
        .await
        .unwrap()
        .is_none());
}

/// The acknowledgement fails after the record write: the key and the write are answered, with
/// the error beside them. A message the store still holds (also what a crash between the write
/// and the acknowledgement leaves) is marked again and acknowledged by the next take; one the
/// store deleted before its answer was lost is gone.
#[tokio::test]
async fn a_take_whose_acknowledgement_failed_has_recorded_the_key() {
    for deleted in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 82).await;
        send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let desk_vault = MemoryVault::new();

        match deleted {
            true => desk.fake().lose_inbox_ack_answer.set(true),
            false => desk.fake().refuse_inbox_ack.set(true),
        }
        let first = take_master(&desk, &desk_vault, &OsRandom).await;
        let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(
            opened.record.devices[&d2].holds_master,
            HoldsMaster::Yes,
            "deleted: {deleted}: {first:?}"
        );
        let first = first.unwrap().expect("a master key waits");
        assert_eq!(first.record.unwrap(), opened.version);
        assert!(matches!(first.ack, Some(Err(_))), "{:?}", first.ack);

        let writes = desk.fake().record_puts.get();
        let again = take_master(&desk, &desk_vault, &OsRandom).await.unwrap();
        assert_eq!(
            desk.fake().record_puts.get(),
            writes + usize::from(!deleted)
        );
        match deleted {
            true => assert!(again.is_none(), "{again:?}"),
            false => {
                let again = again.expect("the message stayed");
                assert_eq!(again.record.unwrap(), opened.version + 1);
                assert!(matches!(again.ack, Some(Ok(()))), "{:?}", again.ack);
                assert!(take_master(&desk, &desk_vault, &OsRandom)
                    .await
                    .unwrap()
                    .is_none());
            }
        }
    }
}

/// A take whose record write failed leaves its message waiting. A removal on that device then
/// deletes the message, so no later refresh or take brings the removed key back. A removal
/// whose acknowledgement fails answers the error and keeps the key, and its retry finishes.
#[tokio::test]
async fn a_removed_master_key_does_not_come_back_from_a_waiting_message() {
    for fail_ack in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 83).await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
        send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
            .await
            .unwrap();
        let desk_vault = MemoryVault::new();

        desk.fake().refuse_record_put.set(true);
        let taken = take_master(&desk, &desk_vault, &OsRandom)
            .await
            .unwrap()
            .expect("a master key waits");
        assert!(taken.record.is_err(), "{:?}", taken.record);
        assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));

        if fail_ack {
            desk.fake().refuse_inbox_ack.set(true);
            let failed = remove_master(&desk, &desk_vault, &did, &OsRandom).await;
            assert!(
                matches!(&failed, Err(ClientError::Rpc(e)) if e.code == 503),
                "{failed:?}"
            );
            assert_eq!(desk_vault.master_index(&scid).unwrap(), Some(0));
        }
        remove_master(&desk, &desk_vault, &did, &OsRandom)
            .await
            .unwrap();

        let refreshed = refresh_master(&desk, &desk_vault, &did, &SystemClock, &OsRandom)
            .await
            .unwrap();
        assert!(
            matches!(refreshed, Refreshed::Unknown),
            "fail_ack: {fail_ack}: {refreshed:?}"
        );
        let again = take_master(&desk, &desk_vault, &OsRandom).await.unwrap();
        assert!(again.is_none(), "{again:?}");
        assert_eq!(desk_vault.master_index(&scid).unwrap(), None);
        let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.record.devices[&d2].holds_master, HoldsMaster::No);
    }
}

/// The answer's action stands when the deletion of its request fails: the caller gets what was
/// done, with the deletion's error beside it.
#[tokio::test]
async fn a_failed_request_deletion_does_not_hide_the_answer() {
    let (a, b, _c, vault, did) = three_executors().await;
    b.post_request(
        &DeviceRequestBody::ConfirmRevoke {
            key_ids: vec!["d3".into()],
            rotate: false,
        },
        None,
    )
    .await
    .unwrap();
    let listed = a.requests(0).await.unwrap();
    a.fake().refuse_request_delete.set(true);
    let answered = answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            &answered,
            Ok(Answered::Revoked { revoked, deleted: Err(ClientError::Rpc(e)) })
                if e.code == 503 && revoked.record.is_ok()
        ),
        "{answered:?}"
    );
    assert_eq!(a.requests(0).await.unwrap().len(), 1);

    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, _, _) = with_a_keeper(&a, &desk, &vault, 81).await;
    desk.post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
        .unwrap();
    let listed = a.requests(0).await.unwrap();
    a.fake().refuse_request_delete.set(true);
    let answered = answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            &answered,
            Ok(Answered::MasterSent { sent, deleted: Err(ClientError::Rpc(e)) })
                if e.code == 503 && sent.record.is_ok()
        ),
        "{answered:?}"
    );
    assert_eq!(a.requests(0).await.unwrap().len(), 1);

    // Answered again, the request goes; and one the store no longer holds counts as deleted.
    for _ in 0..2 {
        let answered = answer(&a, &vault, &did, &listed[0], &SystemClock, &OsRandom).await;
        assert!(
            matches!(
                answered,
                Ok(Answered::MasterSent {
                    deleted: Ok(()),
                    ..
                })
            ),
            "{answered:?}"
        );
        assert!(a.requests(0).await.unwrap().is_empty());
    }
}

/// A push the vault cannot seal (it still holds a master key the log no longer lists as current)
/// is not the store's refusal: it waits on the retry list.
#[tokio::test]
async fn a_push_the_vault_cannot_seal_stays_on_the_retry_list() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 82).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    vault
        .store_master(scid, 0, ad4m_identity_client::Secret::new([9; 32]))
        .unwrap();
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::Protocol(_))),
        "{refused:?}"
    );
    assert_eq!(vault.pending_pushes().unwrap().len(), 1);
}

/// A confirm finished later (its publish answer was lost) does not reset an entry that already
/// says the device holds the master key, with or without a new push.
#[tokio::test]
async fn a_retried_confirm_keeps_an_entry_that_holds_the_master_key() {
    for keep_master in [false, true] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let desk = custody(&store, 2);
        let vault = MemoryVault::new();
        let did = create(&a, &vault, 83).await;
        let flow = LinkFlow::open(
            &a,
            &vault,
            &did,
            OfferKind::Device,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        desk.rpc()
            .call(
                "identity.claimOffer",
                json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
            )
            .await
            .unwrap();
        let claimed = flow.wait_for_claim().await.unwrap();
        a.fake().lose_publish_answer.set(true);
        flow.confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), keep_master)
            .await
            .expect_err("the publish answer was lost");
        // An earlier take: the entry says the device holds the key.
        let held = DeviceEntry {
            holds_master: HoldsMaster::Yes,
            ..entry("Held", DeviceKind::DesktopApp)
        };
        record::write(
            &a,
            &vault,
            &did,
            &[Change::Device {
                key_id: "d2".into(),
                entry: held,
            }],
            &OsRandom,
        )
        .await
        .unwrap();

        let linked = flow
            .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), keep_master)
            .await
            .unwrap();
        assert_eq!(
            matches!(linked.master, Some(Ok(_))),
            keep_master,
            "{:?}",
            linked.master
        );
        assert!(
            matches!(&linked.record, Err(ClientError::HoldsMaster(k)) if k == "d2"),
            "{:?}",
            linked.record
        );
        let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::Yes);
        assert!(vault.pending_pushes().unwrap().is_empty());
    }
}

/// `send_master` lists the device before the key goes; when the entry cannot be written, nothing
/// is sent.
#[tokio::test]
async fn send_master_lists_the_device_before_the_key_goes() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 84).await;
    // Both writes of the confirm's entry fail: the record does not list d2.
    a.fake().refuse_record_puts.set(2);
    let flow = LinkFlow::open(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        None,
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    desk.rpc()
        .call(
            "identity.claimOffer",
            json!({ "offer": flow.offer_string(), "canKeepMaster": true }),
        )
        .await
        .unwrap();
    let claimed = flow.wait_for_claim().await.unwrap();
    let d2 = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), false)
        .await
        .unwrap()
        .key_id;
    let unlisted = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert!(!unlisted.record.devices.contains_key(&d2));

    a.fake().refuse_record_put.set(true);
    let calls = a.fake().methods().len();
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(matches!(refused, Err(ClientError::Rpc(_))), "{refused:?}");
    let made = a.fake().methods()[calls..].to_vec();
    assert!(!made.iter().any(|m| m == "identity.inboxPut"), "{made:?}");
    assert!(vault.pending_pushes().unwrap().is_empty());

    let reader = ViaExecutor::new(ReadsAtPush::new(&a, &vault, &did));
    let sent = send_master(&reader, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(*reader.rpc().puts.borrow(), vec![(d2.clone(), true)]);
    sent.record.unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
}

/// A rotation's publish answer is lost, and another flow of the vault marked another head at the
/// rotate's seq meanwhile: the log shows the rotate, but the vault keeps it, since the mark does
/// not take it over.
#[tokio::test]
async fn a_rotation_keeps_its_kept_event_when_the_mark_holds_another_head_at_its_seq() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let words = words::from_entropy(&[6; 16]);
    let other = Head {
        seq: a.events(&did).await.unwrap().len() as u64,
        hash: hash_bytes(b"another branch"),
    };
    a.fake().lose_publish_answer.set(true);
    let raced = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            if method == "identity.publish" {
                assert!(vault.mark_head_used(scid, &other, &|_| true).unwrap());
            }
        }),
        after: Box::new(|_, _| {}),
    });

    let rotated = rotate(&raced, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .expect("the log shows the rotate");

    let kept = vault.pending_publish(scid).unwrap().expect("still kept");
    assert_eq!(kept.seq, other.seq);
    assert!(matches!(kept.op, Op::Rotate { .. }), "{kept:?}");
    assert!(
        matches!(rotated.record, Err(ClientError::ForkedLog { .. })),
        "{:?}",
        rotated.record
    );
    assert!(rotated.pushes.is_empty());
}

/// Another flow of the vault raises the mark on another branch, below this rotation's head,
/// after the log check: the rotation's log does not hold it, so nothing is staged or published.
#[tokio::test]
async fn a_rotation_stops_when_the_mark_rose_below_its_head_on_another_branch() {
    let (a, _b, _c, _vault, did) = three_executors().await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    let words = words::from_entropy(&[6; 16]);
    let before = a.events(&did).await.unwrap().len();
    // A vault with no mark yet, so the rival's lower head is the one it holds.
    let vault = RefusingVault(MemoryVault::new(), &["rival_below"]);

    let refused = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom).await;

    let at = before as u64 - 2;
    assert!(
        matches!(refused, Err(ClientError::ForkedLog { seq }) if seq == at),
        "{refused:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), before);
    assert_eq!(vault.staged_index(scid).unwrap(), None);
    assert!(vault.pending_publish(scid).unwrap().is_none());
}

/// Another flow of the vault marks a higher head of another branch while a rotation publishes:
/// the mark does not take the `rotate` over, so the vault keeps it, also when the publish's
/// answer is lost and only the log shows the rotate.
#[tokio::test]
async fn a_rotation_keeps_its_kept_event_when_the_mark_is_higher_on_another_branch() {
    for lost in [false, true] {
        let (a, _b, _c, vault, did) = three_executors().await;
        let scid = ad4m_identity_core::scid_of(&did).unwrap();
        let words = words::from_entropy(&[6; 16]);
        let rotate_seq = a.events(&did).await.unwrap().len() as u64;
        let other = Head {
            seq: rotate_seq + 1,
            hash: hash_bytes(b"another branch"),
        };
        a.fake().lose_publish_answer.set(lost);
        let raced = ViaExecutor::new(Meanwhile {
            inner: a.rpc(),
            before: Box::new(|method| {
                if method == "identity.publish" {
                    assert!(vault.mark_head_used(scid, &other, &|_| true).unwrap());
                }
            }),
            after: Box::new(|_, _| {}),
        });

        let rotated = rotate(&raced, &vault, &did, &words, &[], &SystemClock, &OsRandom)
            .await
            .expect("the log shows the rotate");

        let kept = vault.pending_publish(scid).unwrap().expect("still kept");
        assert_eq!(kept.seq, rotate_seq, "lost: {lost}");
        assert!(matches!(kept.op, Op::Rotate { .. }), "{kept:?}");
        assert_eq!(vault.head_used(scid).unwrap(), Some(other.clone()));
        assert!(
            matches!(rotated.record, Err(ClientError::ServedLog { .. })),
            "{:?}",
            rotated.record
        );
        assert!(rotated.pushes.is_empty());
    }
}

/// A rotation's push that fails before the put (here the executor serves no accepted head) stays
/// on the retry list, whatever the failure: only the store's answer to the put settles it.
#[tokio::test]
async fn a_rotation_push_that_fails_before_the_put_stays_on_the_retry_list() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 170).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[170; 16]);
    let stripped = Cell::new(false);
    let headless = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, answer| {
            // The first log read of the push, which is on the retry list by then.
            let pushing = !vault.pending_pushes().unwrap().is_empty();
            if method == "identity.log" && pushing && !stripped.replace(true) {
                answer["head"] = Value::Null;
            }
        }),
    });

    let rotated = rotate(
        &headless,
        &vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    assert!(
        matches!(&rotated.pushes[..], [(id, Err(ClientError::Protocol(_)))] if *id == d2),
        "{:?}",
        rotated.pushes
    );
    let pending = vault.pending_pushes().unwrap();
    assert_eq!(pending.len(), 1, "{pending:?}");
    assert_eq!(pending[0].key_id, d2);

    let retried = retry_pushes(&a, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(&retried.pushes[..], [(_, Ok(_))]), "{retried:?}");
    assert!(vault.pending_pushes().unwrap().is_empty());
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(
        opened.record.devices[&d2].holds_master,
        HoldsMaster::Offered
    );
}

/// What a refused `hold_mark` must leave as it was: the vault's custody and record marks, and
/// the count of record writes that reached the store through `executor`.
fn mark_state(executor: &Custody, vault: &MemoryVault, scid: &str) -> String {
    format!(
        "{:?}",
        (
            vault.custody_epoch(scid).unwrap(),
            vault.master_index(scid).unwrap(),
            vault.record_seen(scid).unwrap(),
            executor.fake().record_puts.get(),
        )
    )
}

/// `hold_mark` marks the executor's own device: one that speaks for another identity has a
/// key id of that identity's log, which in `did`'s record names some other device. Refused,
/// even with a reader that could write the record without a device of `did` (the recovery
/// entry, signed by the master).
#[tokio::test]
async fn a_mark_by_an_executor_of_another_identity_writes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 91).await;
    create(&b, &MemoryVault::new(), 92).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let before = record::read(&a, &vault, &did).await.unwrap().unwrap();
    let state = mark_state(&b, &vault, &scid);

    let unlocked = vault
        .unlock(&scid, MasterUse::Record, SystemClock.now())
        .unwrap();
    let secret = words::recovery_secret(&words::seed(&words::from_entropy(&[91; 16])));
    let reader = record::Reader::Recovery {
        secret: &secret,
        master: unlocked.signer(SystemClock.now()).unwrap(),
        clock: &SystemClock,
    };
    let refused = hold_mark(&b, &vault, &did, &reader, &OsRandom).await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("is no device of")),
        "{refused:?}"
    );
    assert_eq!(mark_state(&b, &vault, &scid), state);
    let after = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(after.version, before.version);
}

/// An executor whose `identity.status` names no key id.
struct NoKeyId<'a>(&'a Adapted);

#[async_trait(?Send)]
impl ExecutorRpc for NoKeyId<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.0.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let mut answer = self.0.call(method, params).await?;
        if method == "identity.status" {
            answer["keyId"] = Value::Null;
        }
        Ok(answer)
    }
}

#[tokio::test]
async fn a_mark_by_an_executor_with_no_key_id_writes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 93).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let state = mark_state(&a, &vault, &scid);

    let unlisted = ViaExecutor::new(NoKeyId(a.rpc()));
    let refused = hold_mark(
        &unlisted,
        &vault,
        &did,
        &record::Reader::Executor,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("is in no log")),
        "{refused:?}"
    );
    assert_eq!(mark_state(&a, &vault, &scid), state);
}

/// The identity and the id of a Desk app that holds master #0.
async fn with_a_holding_desk(
    a: &Custody,
    desk: &Custody,
    vault: &MemoryVault,
    desk_vault: &MemoryVault,
    entropy: u8,
) -> (String, String) {
    let did = create(a, vault, entropy).await;
    let d2 = holding_app(
        a,
        vault,
        &did,
        desk,
        desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    (did, d2)
}

/// The create is public once published: a vault that then fails to say its custody epoch is
/// reported on the record, not as a failed create.
#[tokio::test]
async fn a_create_whose_custody_epoch_cannot_be_read_reports_it_on_the_record() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = RefusingVault(MemoryVault::new(), &["custody_epoch"]);
    let created = confirmed(110)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(created.record, Some(Err(ClientError::Vault(_)))),
        "{:?}",
        created.record
    );
    assert_eq!(a.events(&created.did).await.unwrap().len(), 1);
    assert!(resume(&a, &vault).await.unwrap().is_none());
    assert_eq!(vault.0.master_index(&created.scid).unwrap(), Some(0));
}

#[tokio::test]
async fn a_rotation_whose_custody_epoch_cannot_be_read_still_answers_the_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 111).await;
    let refusing = RefusingVault(vault, &["custody_epoch"]);
    let words = words::from_entropy(&[111; 16]);
    let rotated = rotate(&a, &refusing, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert!(
        matches!(rotated.record, Err(ClientError::Vault(_))),
        "{:?}",
        rotated.record
    );
}

/// The custody-epoch read after the rotation's promote fails (the reads before it pass): the
/// answer is the rotation, with the record's error and no push.
#[tokio::test]
async fn a_rotation_whose_epoch_read_fails_after_the_promote_still_stands() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = RefusingVault(MemoryVault::new(), &["custody_epoch_after_keep"]);
    let did = confirmed(117)
        .finish(&a, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap()
        .did;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    // Another holder with a vault of its own: a rotation that went on would send it the key.
    let b = custody(&store, 2);
    let b_vault = MemoryVault::new();
    holding_app(
        &a,
        &vault.0,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[117; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
    assert_eq!(vault.0.master_index(&scid).unwrap(), Some(1));
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
    assert!(b.waiting_masters().await.unwrap().is_empty());
    assert!(
        matches!(rotated.record, Err(ClientError::Vault(_))),
        "{:?}",
        rotated.record
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 2);
}

/// The custody-epoch read right after the publish fails, once: the vault acquires nothing, and
/// the other holder is still sent the new master and the record is still rewritten.
#[tokio::test]
async fn a_rotation_whose_epoch_read_fails_after_the_publish_still_hands_over() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = Arc::new(MemoryVault::new());
    let b_vault = MemoryVault::new();
    let did = create(&a, &vault, 208).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &b,
        &b_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let failing = FaultVault::new(vault.clone());
    failing
        .fail_epoch_after_publish
        .store(true, std::sync::atomic::Ordering::SeqCst);

    let words = words::from_entropy(&[208; 16]);
    let rotated = rotate(&a, &failing, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        !failing
            .fail_epoch_after_publish
            .load(std::sync::atomic::Ordering::SeqCst),
        "the fault fired"
    );
    assert!(
        matches!(rotated.kept, Err(ClientError::Vault(_))),
        "{:?}",
        rotated.kept
    );
    assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
    assert!(
        matches!(&rotated.pushes[..], [(key_id, Ok(_))] if *key_id == d2),
        "{:?}",
        rotated.pushes
    );
    assert!(rotated.record.is_ok(), "{:?}", rotated.record);
}

/// The index a rotation records for this device is read after the epoch that fences it, so a
/// removal between the vault's promote and that read is not recorded as a kept key.
#[tokio::test]
async fn a_rotation_records_no_key_that_a_removal_took_before_its_fence() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 112).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let removing = RefusingVault(vault, &["remove_before_epoch"]);
    let words = words::from_entropy(&[112; 16]);
    let rotated = rotate(&a, &removing, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    rotated.record.unwrap();
    assert_eq!(removing.0.master_index(&scid).unwrap(), None);
    let opened = record::read(&a, &removing, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
}

#[tokio::test]
async fn a_restore_on_an_executor_of_another_identity_publishes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let other = custody(&store, 4);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 113).await;
    let theirs = create(&other, &MemoryVault::new(), 114).await;
    let words = words::from_entropy(&[113; 16]);
    let new_vault = MemoryVault::new();
    let mut flow = RestoreFlow::start(&other, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let refused = flow
        .finish(
            &["d1".to_string()],
            None,
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await;
    assert!(
        matches!(&refused, Err(ClientError::HasIdentity(held)) if *held == theirs),
        "{refused:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), 1);
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    assert_eq!(new_vault.staged_index(&scid).unwrap(), None);
}

/// The restore holds the words, so it enrols with the master they derive: a person who
/// declines the vault's unlock does not end up locked out and not enrolled.
#[tokio::test]
async fn a_restore_enrols_without_unlocking_the_vault() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let did = create(&a, &MemoryVault::new(), 115).await;
    let words = words::from_entropy(&[115; 16]);
    let locked = RefusingVault(MemoryVault::new(), &["unlock"]);
    let mut flow = RestoreFlow::start(&new, &locked, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let restored = flow
        .finish(&[], None, entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    restored.enrolled.unwrap().record.unwrap();
    assert_eq!(new.status().await.unwrap().did, Some(did));
}

#[tokio::test]
async fn a_restore_notes_the_log_head_it_signs_the_record_read_at() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let did = create(&a, &MemoryVault::new(), 116).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[116; 16]);
    let new_vault = MemoryVault::new();
    RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        new_vault.head_used(&scid).unwrap().map(|head| head.seq),
        Some(0)
    );
}

#[tokio::test]
async fn a_revoke_is_not_asked_through_an_executor_of_another_identity() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let other = custody(&store, 4);
    let did = create(&a, &MemoryVault::new(), 117).await;
    create(&other, &MemoryVault::new(), 118).await;
    let posts = || {
        other
            .fake()
            .methods()
            .iter()
            .filter(|method| method.as_str() == "identity.postRequest")
            .count()
    };
    let before = posts();
    let refused = ask_confirm_revoke(&other, &did, &["d1".to_string()], false, None).await;
    assert_eq!(posts(), before, "nothing posted");
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("no device of")),
        "{refused:?}"
    );
}

/// A mark the vault raised while a write was under way refuses that write: it would put an
/// older holder fact back.
#[tokio::test]
async fn a_record_write_does_not_put_back_a_holder_fact_older_than_one_seen() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2) = with_a_holding_desk(&a, &desk, &vault, &MemoryVault::new(), 119).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let before = record::read(&a, &vault, &did)
        .await
        .unwrap()
        .unwrap()
        .version;
    let seen_meanwhile = |_: Option<&record_core::PrivateRecord>, _: &KelChain| {
        let mut seen = vault.record_seen(&scid).unwrap();
        seen.holder_facts.insert(d2.clone(), 99);
        vault.mark_record_seen(&scid, &seen).unwrap();
        Ok(())
    };
    let refused = record::write_if(&a, &vault, &did, &[], &seen_meanwhile, &OsRandom).await;
    assert!(
        matches!(
            refused,
            Err(ClientError::Record(
                record_core::RecordError::StaleHolderFact { .. }
            ))
        ),
        "{refused:?}"
    );
    let after = record::read(&a, &MemoryVault::new(), &did)
        .await
        .unwrap()
        .unwrap();
    assert_eq!(after.version, before);
}

/// The words' recovery key a master-signed write names replaces another one in the record.
#[tokio::test]
async fn a_master_signed_write_replaces_the_recovery_key_it_is_given() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 120).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let secret = words::recovery_secret(&words::seed(&words::from_entropy(&[121; 16])));
    let given = ad4m_identity_core::x25519_multikey_of(&secret);
    let unlocked = vault
        .unlock(&scid, MasterUse::Record, SystemClock.now())
        .unwrap();
    let reader = record::Reader::Master {
        master: &unlocked,
        clock: &SystemClock,
    };
    record::write_as(&a, &vault, &did, &reader, &[], Some(&given), &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.recovery.unwrap().key, given);
}

/// An unlock that runs out while a master-signed write is out reading signs nothing.
#[tokio::test]
async fn a_master_signed_write_signs_nothing_once_its_unlock_expired() {
    // The read during which the unlock runs out: the record, or the write's log read.
    for during in ["identity.record", "identity.log"] {
        let store = TestStore::new();
        let a = custody(&store, 1);
        let vault = MemoryVault::new();
        let did = create(&a, &vault, 121).await;
        let clock = Ahead(Cell::new(0));
        let calls = a.fake().methods().len();
        let host = ViaExecutor::new(Meanwhile {
            inner: a.rpc(),
            before: Box::new(|_| {}),
            after: Box::new(|method, _| {
                let asked = a.fake().methods()[calls..]
                    .iter()
                    .filter(|m| *m == during)
                    .count();
                // The first log read comes before the unlock.
                if method == during && (during != "identity.log" || asked > 1) {
                    past_unlock(&clock, MasterUse::Record);
                }
            }),
        });
        let refused = reattest_recovery(&host, &vault, &did, &clock, &OsRandom).await;
        assert!(
            matches!(refused, Err(ClientError::Vault(VaultError::Expired))),
            "{during}: {refused:?}"
        );
        let sent = a.fake().methods()[calls..].to_vec();
        assert!(
            !sent.iter().any(|m| m == "identity.recordPut"),
            "{during}: {sent:?}"
        );
    }
}

/// The marks are kept by the log's identity, so a log of another identity is not read with.
#[tokio::test]
async fn a_record_read_refuses_the_log_of_another_identity() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 122).await;
    let other = create(&b, &vault, 123).await;
    let mut chain = ad4m_identity_core::fold(&b.events(&other).await.unwrap()).unwrap();
    let refused = record::read_as(
        &a,
        &vault,
        &did,
        &mut chain,
        &record::Reader::Executor,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(why)) if why.starts_with("the log passed is of")),
        "{:?}",
        refused.map(|_| ())
    );
}

/// The staged slot holds a later master than the one a kept `rotate` names: the key that
/// rotate names is gone, so it is not published again.
#[tokio::test]
async fn a_kept_rotate_is_not_published_again_when_only_a_later_key_is_staged() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, before) = with_a_keeper(&a, &desk, &vault, 122).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    rotate_with_failing_publishes(&a, &vault, &did, 122, &[], 503, MAX_TRIES).await;
    assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
    vault
        .stage_master(
            &scid,
            5,
            ad4m_identity_client::Secret::new([5; 32]),
            &StageToken::new(&OsRandom),
        )
        .unwrap();
    let refused = send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom).await;
    assert!(
        matches!(refused, Err(ClientError::ServedLog { .. })),
        "{refused:?}"
    );
    assert_eq!(a.events(&did).await.unwrap().len(), before);
}

#[tokio::test]
async fn a_revoke_whose_log_read_fails_after_the_rotation_answers_the_pending_revoke() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 123).await;
    let words = words::from_entropy(&[123; 16]);
    let down = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, answer| {
            if method == "identity.log" {
                *answer = json!(null);
            }
        }),
    });
    let pending = PendingRevoke {
        did: did.clone(),
        index: 0,
        key_ids: vec!["d1".into()],
    };
    let failed = finish_revoke(
        &down,
        &vault,
        &did,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&failed, Err(ClientError::RotatedNotRevoked { pending: kept, .. }) if *kept == pending),
        "{failed:?}"
    );
}

/// An executor whose first `identity.publish` reaches the store and is followed by the rotation
/// of another app, run on `custody`. With `lose`, it then answers 503.
struct RotatedOverLostPublish<'a> {
    inner: &'a Adapted,
    custody: &'a Custody,
    words: words::Words,
    done: Cell<bool>,
    lose: bool,
}

#[async_trait(?Send)]
impl ExecutorRpc for RotatedOverLostPublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method != "identity.publish" || self.done.replace(true) {
            return answer;
        }
        let answer = answer?;
        let did = self.custody.status().await?.did.unwrap();
        let other = MemoryVault::new();
        rotate(
            self.custody,
            &other,
            &did,
            &self.words,
            &[],
            &SystemClock,
            &OsRandom,
        )
        .await
        .unwrap();
        if !self.lose {
            return Ok(answer);
        }
        Err(RpcError {
            code: 503,
            message: "the answer was lost".into(),
        })
    }
}

#[tokio::test]
async fn a_rotation_whose_lost_publish_was_rotated_past_answers_its_own_index() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 124).await;
    let lost = ViaExecutor::new(RotatedOverLostPublish {
        inner: a.rpc(),
        custody: &a,
        words: words::from_entropy(&[124; 16]),
        done: Cell::new(false),
        lose: true,
    });
    let words = words::from_entropy(&[124; 16]);
    let rotated = rotate(&lost, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 1);
}

/// Another app rotates just before the second `identity.log` read.
struct RotatedBetweenLogReads<'a> {
    inner: &'a Adapted,
    custody: &'a Custody,
    words: words::Words,
    reads: Cell<usize>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RotatedBetweenLogReads<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" && self.reads.replace(self.reads.get() + 1) == 1 {
            let did = params["did"].as_str().unwrap().to_string();
            let other = MemoryVault::new();
            rotate(
                self.custody,
                &other,
                &did,
                &self.words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        self.inner.call(method, params).await
    }
}

/// `finish_revoke` signs with the master its rotation made or not at all, also when the log
/// moves on after its first check.
#[tokio::test]
async fn finish_revoke_signs_nothing_once_the_log_moved_on_between_its_reads() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 125).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let host = ViaExecutor::new(RotatedBetweenLogReads {
        inner: a.rpc(),
        custody: &a,
        words: words::from_entropy(&[125; 16]),
        reads: Cell::new(0),
    });
    let pending = PendingRevoke {
        did: did.clone(),
        index: 0,
        key_ids: vec![d2.clone()],
    };
    let words = words::from_entropy(&[125; 16]);
    let refused = finish_revoke(
        &host,
        &vault,
        &did,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::RotatedNotRevoked { cause, .. }) if cause.to_string().contains("moved on")),
        "{refused:?}"
    );
    assert_eq!(key_end(&a, &did, &d2).await, (None, None));
}

/// The store never answers the first `revoke` publish, and another app rotates meanwhile.
struct RotatedDuringRevokePublish<'a> {
    inner: &'a Adapted,
    custody: &'a Custody,
    words: words::Words,
    rotated: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RotatedDuringRevokePublish<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish"
            && matches!(
                Event::from_json(&params["events"][0]).unwrap().op,
                Op::Revoke { .. }
            )
            && !self.rotated.replace(true)
        {
            let did = self.custody.status().await?.did.unwrap();
            let other = MemoryVault::new();
            rotate(
                self.custody,
                &other,
                &did,
                &self.words,
                &[],
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
            return Err(RpcError {
                code: 503,
                message: "the store did not answer".into(),
            });
        }
        self.inner.call(method, params).await
    }
}

/// The retry of an unanswered revoke publish checks the master again: it signs nothing with a
/// later one.
#[tokio::test]
async fn finish_revoke_signs_nothing_once_the_log_moved_on_before_its_retry() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 207).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let host = ViaExecutor::new(RotatedDuringRevokePublish {
        inner: a.rpc(),
        custody: &a,
        words: words::from_entropy(&[207; 16]),
        rotated: Cell::new(false),
    });
    let pending = PendingRevoke {
        did: did.clone(),
        index: 0,
        key_ids: vec![d2.clone()],
    };
    let words = words::from_entropy(&[207; 16]);
    let refused = finish_revoke(
        &host,
        &vault,
        &did,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(host.rpc().rotated.get(), "the first publish was attempted");
    assert!(
        matches!(&refused, Err(ClientError::RotatedNotRevoked { cause, .. }) if cause.to_string().contains("moved on")),
        "{refused:?}"
    );
    assert_eq!(key_end(&a, &did, &d2).await, (None, None));
}

/// The record's first version marks what the vault keeps when it is written, not what `create`
/// stored: a master forgotten meanwhile leaves no holder mark.
#[tokio::test]
async fn create_marks_no_holder_once_the_vault_forgot_the_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let host = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            if method == "identity.publish" {
                let scid = vault.pending_incepts().unwrap()[0].scid.clone();
                let epoch = vault.custody_epoch(&scid).unwrap();
                vault.forget_master_at(&scid, epoch).unwrap();
            }
        }),
        after: Box::new(|_, _| {}),
    });
    let created = confirmed(126)
        .finish(&host, &vault, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    created.record.unwrap().unwrap();
    let opened = record::read(&a, &vault, &created.did)
        .await
        .unwrap()
        .unwrap();
    let d1 = &opened.record.devices["d1"];
    assert_eq!((d1.holds_master, d1.master_index), (HoldsMaster::No, None));
    assert!(!d1.holder_fact.as_ref().unwrap().holds_master);
}

/// Another holder records the device's take of master #1 while this rotation's push to it fails.
struct TakeWhilePushFails<'a> {
    inner: &'a Adapted,
    custody: &'a Custody,
    vault: &'a MemoryVault,
    key_id: String,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for TakeWhilePushFails<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.recordPut" && !self.done.replace(true) {
            let did = self.custody.status().await?.did.unwrap();
            record::write(
                self.custody,
                self.vault,
                &did,
                &[Change::Holds {
                    key_id: self.key_id.clone(),
                    index: 1,
                    vault: vault_of(self.vault, &did),
                }],
                &OsRandom,
            )
            .await
            .unwrap();
        }
        answer
    }
}

#[tokio::test]
async fn a_failed_push_leaves_a_take_of_that_master_in_the_record() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2) = with_a_holding_desk(&a, &desk, &vault, &MemoryVault::new(), 125).await;
    let words = words::from_entropy(&[125; 16]);
    let refusing = RefusingVault(vault, &["keep_push"]);
    let racing = ViaExecutor::new(TakeWhilePushFails {
        inner: a.rpc(),
        custody: &a,
        vault: &refusing.0,
        key_id: d2.clone(),
        done: Cell::new(false),
    });
    let rotated = rotate(
        &racing,
        &refusing,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(rotated.pushes[0].1.is_err());
    rotated.record.unwrap();
    let opened = record::read(&a, &refusing, &did).await.unwrap().unwrap();
    let d2 = &opened.record.devices[&d2];
    assert_eq!(
        (d2.holds_master, d2.master_index),
        (HoldsMaster::Yes, Some(1))
    );
}

/// A rotation lands, and is taken up by this vault, right after a master push.
struct RotatedAfterPush<'a> {
    inner: &'a Adapted,
    custody: &'a Custody,
    vault: &'a MemoryVault,
    words: words::Words,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RotatedAfterPush<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.inboxPut" && !self.done.replace(true) {
            let did = self.custody.status().await?.did.unwrap();
            let cut = ViaExecutor::new(CutOffAfterPublish {
                inner: self.custody.rpc(),
                published: Cell::new(false),
            });
            tokio::select! {
                rotated = rotate(&cut, self.vault, &did, &self.words, &[], &SystemClock, &OsRandom) => {
                    panic!("the rotation was not cut off: {rotated:?}")
                }
                _ = async {
                    while !cut.rpc().published.get() {
                        tokio::task::yield_now().await;
                    }
                } => {}
            }
            refresh_master(self.custody, self.vault, &did, &SystemClock, &OsRandom)
                .await
                .unwrap();
        }
        answer
    }
}

/// The offer is of the master that was pushed, not of one that became current since: a take
/// of the pushed master stands.
#[tokio::test]
async fn a_rotation_after_a_push_does_not_move_the_offer_to_the_new_master() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2) = with_a_holding_desk(&a, &desk, &vault, &MemoryVault::new(), 126).await;
    let racing = ViaExecutor::new(RotatedAfterPush {
        inner: a.rpc(),
        custody: &a,
        vault: &vault,
        words: words::from_entropy(&[126; 16]),
        done: Cell::new(false),
    });
    let sent = send_master(&racing, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(
        matches!(&sent.record, Err(ClientError::HoldsMaster(held)) if *held == d2),
        "{:?}",
        sent.record
    );
}

/// An executor that cannot post to the request box.
struct RequestPostFails<'a> {
    inner: &'a Adapted,
}

#[async_trait(?Send)]
impl ExecutorRpc for RequestPostFails<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.postRequest" {
            return Err(RpcError {
                code: 503,
                message: "store unavailable".into(),
            });
        }
        self.inner.call(method, params).await
    }
}

#[tokio::test]
async fn a_refresh_whose_send_master_post_fails_keeps_the_stale_key_and_asks_again() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let vault = MemoryVault::new();
    let phone_vault = MemoryVault::new();
    let (did, _) = with_a_holding_desk(&a, &phone, &vault, &phone_vault, 127).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[127; 16]);
    a.fake().refuse_inbox_put.set(true);
    rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();

    let offline = ViaExecutor::new(RequestPostFails { inner: phone.rpc() });
    refresh_master(&offline, &phone_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap_err();
    assert_eq!(phone_vault.master_index(&scid).unwrap(), Some(0));

    let refreshed = refresh_master(&phone, &phone_vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(refreshed, Refreshed::Asked(_)), "{refreshed:?}");
    assert_eq!(phone_vault.master_index(&scid).unwrap(), None);
}

/// A `revoke_and_rotate` whose log goes down once its rotation is committed answers
/// `RotatedNotRevoked` with the revoke it still owes: the rotation is in the log, the revoke is
/// not.
#[tokio::test]
async fn a_log_outage_after_a_rotation_keeps_the_pending_revoke() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 160).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[160; 16]);
    // The log answers nothing readable after the rotation's record write.
    let written = Cell::new(false);
    let down = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, answer| {
            if method == "identity.recordPut" {
                written.set(true);
            }
            if method == "identity.log" && written.get() {
                *answer = json!(null);
            }
        }),
    });
    let failed = revoke_and_rotate(
        &down,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    assert_eq!((pending.index, pending.key_ids), (1, vec![d2]));
    let events = desk.events(&did).await.unwrap();
    assert!(events
        .iter()
        .any(|event| matches!(event.op, Op::Rotate { .. })));
    assert!(!events
        .iter()
        .any(|event| matches!(event.op, Op::Revoke { .. })));
}

/// A write that puts a holder fact older than the vault's mark back, into a record that
/// omitted it, is refused and stores nothing.
#[tokio::test]
async fn a_write_refuses_to_seal_an_older_holder_fact() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 161).await;
    let (d2, held) = a_desk_that_gave_the_master_up(&a, &vault, &did, &desk, &desk_vault).await;
    put_edited(&a, &did, |record| {
        record.devices.get_mut(&d2).unwrap().holder_fact = None;
    })
    .await;
    record::read(&a, &vault, &did).await.unwrap().unwrap();

    let fresh = MemoryVault::new();
    let mut entry = record::read(&a, &fresh, &did)
        .await
        .unwrap()
        .unwrap()
        .record
        .devices[&d2]
        .clone();
    entry.holds_master = HoldsMaster::Yes;
    entry.master_index = Some(0);
    entry.holder_fact = Some(held);
    let puts = a.fake().record_puts.get();
    let written = record::write(
        &a,
        &vault,
        &did,
        &[Change::Device {
            key_id: d2.clone(),
            entry,
        }],
        &OsRandom,
    )
    .await;
    assert!(is_stale_fact(&written, &d2), "{written:?}");
    assert_eq!(a.fake().record_puts.get(), puts);
}

/// A "not sent" mark leaves a take of that master as it is; one of a later master clears it.
#[tokio::test]
async fn a_not_sent_mark_clears_only_an_older_take() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 162).await;
    let not_sent = |index| Change::NotSent {
        key_id: "d1".into(),
        index,
    };
    record::write(&a, &vault, &did, &[not_sent(0)], &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.record.devices["d1"].master_index, Some(0));

    record::write(&a, &vault, &did, &[not_sent(1)], &OsRandom)
        .await
        .unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
    assert_eq!(opened.record.devices["d1"].master_index, None);
}

/// Restore on an executor whose own device key the log ended could rotate and then never
/// enrol: it is refused before anything is published.
#[tokio::test]
async fn a_restore_refuses_an_executor_whose_key_ended() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 160).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let own = link_app(
        &a,
        &vault,
        &did,
        &new,
        entry("Laptop", DeviceKind::DesktopApp),
        false,
    )
    .await;
    unlink_key(&a, &vault, &did, &own, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let log = a.events(&did).await.unwrap();

    let words = words::from_entropy(&[160; 16]);
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let refused = flow
        .finish(
            &["d1".to_string()],
            None,
            entry("Laptop", DeviceKind::DesktopApp),
        )
        .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(m)) if m.contains("cannot join again")),
        "{refused:?}"
    );
    assert_eq!(a.events(&did).await.unwrap(), log);
    assert_eq!(new_vault.staged_index(&scid).unwrap(), None);
}

/// A lock-out key another holder revoked after the preview, without the person's `since`, is not
/// reported as locked out with it.
#[tokio::test]
async fn a_restore_reports_a_revoke_made_before_it_with_its_own_since() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 161).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[161; 16]);
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    revoke(
        &a,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    let restored = flow
        .finish(
            &["d1".to_string(), d2.clone()],
            Some(SystemClock.now() * 1000),
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await
        .unwrap();
    assert_eq!(restored.revoked, ["d1"]);
    assert_eq!(restored.revoked_before, [(d2, None)]);
}

/// The store took the restore's `add` and the executor's binding write failed: the retry of the
/// enrolment binds the executor from the listed add, without another offer.
#[tokio::test]
async fn a_restore_enrol_retry_binds_an_executor_its_add_did_not() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 162).await;
    let words = words::from_entropy(&[162; 16]);
    let new = ViaExecutor::new(RefusingClaim {
        inner: &new_rpc,
        refuse: Cell::new(true),
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let restored = flow
        .finish(
            &["d1".to_string()],
            None,
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await
        .unwrap();
    assert!(restored.enrolled.is_err(), "{:?}", restored.enrolled);

    new.rpc().refuse.set(false);
    new_rpc.rpc().fail_binding.set(true);
    let first = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await;
    assert_eq!(new.status().await.unwrap().did, None, "{first:?}");
    let called = new_rpc.rpc().methods();
    let claims = called
        .iter()
        .filter(|m| *m == "identity.claimOffer")
        .count();

    let enrolled = flow
        .enrol(entry("New laptop", DeviceKind::DesktopApp))
        .await
        .unwrap();
    enrolled.record.as_ref().unwrap();
    assert_eq!(
        new.status().await.unwrap().did.as_deref(),
        Some(did.as_str())
    );
    assert_eq!(
        new_rpc
            .rpc()
            .methods()
            .iter()
            .filter(|m| *m == "identity.claimOffer")
            .count(),
        claims,
        "no second claim"
    );
}

/// Another app rotates between the rotation of a revoke-and-rotate and its revoke: the answer
/// still says that the rotation is published and its revoke is not.
#[tokio::test]
async fn a_revoke_and_rotate_rotated_past_before_its_revoke_answers_the_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let phone = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 163).await;
    let d2 = link_app(
        &a,
        &vault,
        &did,
        &phone,
        entry("Phone", DeviceKind::PhoneApp),
        false,
    )
    .await;
    let host = ViaExecutor::new(RotatedOverLostPublish {
        inner: a.rpc(),
        custody: &a,
        words: words::from_entropy(&[163; 16]),
        done: Cell::new(false),
        lose: false,
    });
    let refused = revoke_and_rotate(
        &host,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words::from_entropy(&[163; 16]),
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert!(
        matches!(&refused, Err(ClientError::RotatedNotRevoked { pending, cause })
            if pending.index == 1 && cause.to_string().contains("moved on")),
        "{refused:?}"
    );
}

/// The same for a restore: the rotation it published is not lost to a bare error.
#[tokio::test]
async fn a_restore_rotated_past_before_its_revoke_answers_the_rotation() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    create(&a, &vault, 164).await;
    let words = words::from_entropy(&[164; 16]);
    let new = ViaExecutor::new(RotatedOverLostPublish {
        inner: &new_rpc,
        custody: &a,
        words: words::from_entropy(&[164; 16]),
        done: Cell::new(false),
        lose: false,
    });
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let refused = flow
        .finish(
            &["d1".to_string()],
            None,
            entry("New laptop", DeviceKind::DesktopApp),
        )
        .await;
    assert!(
        matches!(&refused, Err(ClientError::RotatedNotRevoked { pending, cause })
            if pending.index == 1 && cause.to_string().contains("moved on")),
        "{refused:?}"
    );
}

/// An executor after whose first `identity.recordPut` the holder `leaver` removes its master key.
struct RemovedAfterPut<'a> {
    inner: &'a Adapted,
    leaver: &'a Custody,
    leaver_vault: &'a MemoryVault,
    done: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RemovedAfterPut<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method != "identity.recordPut" || self.done.replace(true) {
            return answer;
        }
        let did = self.leaver.status().await?.did.unwrap();
        remove_master(self.leaver, self.leaver_vault, &did, &OsRandom)
            .await
            .unwrap();
        answer
    }
}

/// A holder that removed its key while the rotation wrote the record is not sent the new one.
#[tokio::test]
async fn a_holder_that_left_during_the_handover_write_is_sent_no_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 165).await;
    holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let host = ViaExecutor::new(RemovedAfterPut {
        inner: a.rpc(),
        leaver: &desk,
        leaver_vault: &desk_vault,
        done: Cell::new(false),
    });
    let rotated = rotate(
        &host,
        &vault,
        &did,
        &words::from_entropy(&[165; 16]),
        &[],
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert!(host.rpc().done.get(), "the holder left");
    assert!(rotated.pushes.is_empty(), "{:?}", rotated.pushes);
}

/// `events` with the rotation to master #1 of the words of `entropy` appended, unpublished.
fn rotated_past(mut events: Vec<Event>, entropy: u8) -> Vec<Event> {
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));
    let chain = ad4m_identity_core::fold(&events).unwrap();
    let salt = bs58::encode(words::salt(&seed, 1)).into_string();
    let (next, _) = words::next_commitment(&seed, 2).unwrap();
    let master = words::master_key(&seed, 1).unwrap();
    events.push(build::rotate(&chain, &master, &salt, Some(next), &[]).unwrap());
    events
}

/// The adapter opens the delivery on a log with the delivered master current, and the take's
/// own first read is that log too. The desk vault keeps an event whose publish makes the take
/// read the log again; only that final read is served a log that has rotated past the key.
/// The take checks the key against the final log, so it marks nothing and keeps nothing.
#[tokio::test]
async fn a_take_refused_on_the_log_it_would_mark_leaves_the_mark() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 79).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let rotated = rotated_past(a.events(&did).await.unwrap(), 79);

    // An event the desk vault kept and has not published: the take sends it, then reads again.
    let desk_vault = MemoryVault::new();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let kept = build::revoke(&chain, &first_master(79), &["d1".to_string()], None).unwrap();
    assert!(desk_vault.keep_publish(&kept, None).unwrap());
    let taking = Cell::new(false);
    let reads = Cell::new(0);
    let host = ViaExecutor::new(WithEncKey::new(
        Meanwhile {
            inner: desk.fake(),
            before: Box::new(|method| {
                if method == "identity.inboxSealed" {
                    taking.set(true);
                }
            }),
            after: Box::new(|method, answer| {
                if method == "identity.log" && taking.get() {
                    // Reads 0 (the adapter's) and 1 (the take's first) see the log as it is;
                    // read 2, after the kept event was sent, is the final one.
                    if reads.replace(reads.get() + 1) >= 2 {
                        answer["events"] = serde_json::to_value(&rotated).unwrap();
                    }
                }
            }),
        },
        Box::new(custody_enc(2)),
        Box::new(SystemClock),
    ));

    let refused = take_master(&host, &desk_vault, &OsRandom).await;
    assert_eq!(reads.get(), 3, "the final read happened");
    assert!(matches!(refused, Err(ClientError::Inbox(_))), "{refused:?}");
    assert_eq!(desk_vault.head_used(&scid).unwrap(), None, "the mark moved");
    assert_eq!(desk_vault.master_index(&scid).unwrap(), None);
}

/// Another flow notes a head with a later master while the take asks the executor for its
/// status: the superseded key is not installed.
#[tokio::test]
async fn a_take_overtaken_during_its_status_read_installs_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let (did, d2, _) = with_a_keeper(&a, &desk, &vault, 80).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    send_master(&a, &vault, &did, &d2, &SystemClock, &OsRandom)
        .await
        .unwrap();
    // The head another flow of the desktop notes: a rotation past the delivered master.
    let rotated = rotated_past(a.events(&did).await.unwrap(), 80);
    let rotated = ad4m_identity_core::fold(&rotated).unwrap();

    let desk_vault = MemoryVault::new();
    let taking = Cell::new(false);
    let read = Cell::new(false);
    let host = ViaExecutor::new(WithEncKey::new(
        Meanwhile {
            inner: desk.fake(),
            before: Box::new(|method| match method {
                "identity.inboxSealed" => taking.set(true),
                "identity.log" if taking.get() => read.set(true),
                // The first status read of the take after a log read of it.
                "identity.status" if read.replace(false) && taking.replace(false) => {
                    desk_vault
                        .mark_head_used(&scid, &rotated.head(), &|_| true)
                        .unwrap();
                }
                _ => {}
            }),
            after: Box::new(|_, _| {}),
        },
        Box::new(custody_enc(2)),
        Box::new(SystemClock),
    ));

    let refused = take_master(&host, &desk_vault, &OsRandom).await;
    assert_eq!(
        desk_vault.master_index(&scid).unwrap(),
        None,
        "a superseded master installed: {refused:?}"
    );
    assert!(refused.is_err(), "{refused:?}");
}

/// A refresh served a sibling log that lists the staged master promotes nothing.
#[tokio::test]
async fn a_refresh_served_a_sibling_promotes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = RefusingVault(MemoryVault::new(), &["promote_master"]);
    let did = create(&a, &vault.0, 81).await;
    let incept = a.events(&did).await.unwrap();
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    link_app(
        &a,
        &vault.0,
        &did,
        &desk,
        entry("Desk", DeviceKind::DesktopApp),
        true,
    )
    .await;
    let words = words::from_entropy(&[81; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(rotated.kept.is_err());
    assert_eq!(vault.0.staged_index(&scid).unwrap(), Some(1));

    // Another rotation to the same master, on the log before the device was added.
    let seed = words::seed(&words);
    let chain = ad4m_identity_core::fold(&incept).unwrap();
    let salt = bs58::encode(words::salt(&seed, 1)).into_string();
    let (next, _) = words::next_commitment(&seed, 2).unwrap();
    let master = words::master_key(&seed, 1).unwrap();
    let mut branch = incept.clone();
    branch.push(build::rotate(&chain, &master, &salt, Some(next), &[]).unwrap());
    let host = ViaExecutor::new(ForkedOff {
        inner: a.rpc(),
        branch,
    });

    let refused = refresh_master(&host, &vault.0, &did, &SystemClock, &OsRandom).await;
    assert!(
        matches!(
            refused,
            Err(ClientError::ServedLog { .. } | ClientError::ForkedLog { .. })
        ),
        "{refused:?}"
    );
    assert_eq!(vault.0.master_index(&scid).unwrap(), Some(0));
    assert_eq!(vault.0.staged_index(&scid).unwrap(), Some(1));
}

/// An identity finished by `resume` has a record with no recovery key, so the device may write
/// it after a rotation cut off before its promote: the refresh that promotes proves custody
/// all the same.
#[tokio::test]
async fn a_refresh_that_promotes_proves_custody() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = RefusingVault(MemoryVault::new(), &["promote_master"]);
    a.fake().lose_publish_answer.set(true);
    confirmed(82)
        .finish(&a, &vault.0, this_computer(), &SystemClock, &OsRandom)
        .await
        .unwrap_err();
    let did = resume(&a, &vault.0).await.unwrap().expect("kept").did;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[82; 16]);
    let rotated = rotate(&a, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(rotated.kept.is_err());

    let refreshed = refresh_master(&a, &vault.0, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    let Refreshed::Promoted { index: 1, record } = refreshed else {
        panic!("expected a promote, got {refreshed:?}");
    };
    record.unwrap();
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let opened = record::read(&a, &vault.0, &did).await.unwrap().unwrap();
    assert_eq!(
        record_core::held_master(&chain, "d1", &opened.record.devices["d1"]),
        Some(1),
        "no proven holder fact for {scid}: {:?}",
        opened.record.devices["d1"]
    );
}

/// Revokes `key` of `did` from the holder `a` just before the first `identity.keyOwner` read
/// once armed: after a restore's preflight and before its rotation is built.
struct RevokedBeforeBuild<'a> {
    inner: &'a Adapted,
    a: &'a Custody,
    vault: &'a MemoryVault,
    did: String,
    key: String,
    armed: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for RevokedBeforeBuild<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.keyOwner" && self.armed.replace(false) {
            revoke(
                self.a,
                self.vault,
                &self.did,
                std::slice::from_ref(&self.key),
                None,
                &SystemClock,
                &OsRandom,
            )
            .await
            .unwrap();
        }
        self.inner.call(method, params).await
    }
}

#[tokio::test]
async fn a_restore_whose_key_is_revoked_before_the_build_publishes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 83).await;
    let own = link_app(
        &a,
        &vault,
        &did,
        &new,
        entry("Laptop", DeviceKind::DesktopApp),
        false,
    )
    .await;
    let words = words::from_entropy(&[83; 16]);
    let host = ViaExecutor::new(RevokedBeforeBuild {
        inner: new.rpc(),
        a: &a,
        vault: &vault,
        did: did.clone(),
        key: own,
        armed: Cell::new(false),
    });
    let mut flow = RestoreFlow::start(&host, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    host.rpc().armed.set(true);
    let refused = flow
        .finish(&[], None, entry("Laptop", DeviceKind::DesktopApp))
        .await;
    assert!(
        matches!(&refused, Err(ClientError::Protocol(why)) if why.contains("cannot join again")),
        "{refused:?}"
    );
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().masters.len(), 1, "a rotation published");
    let scid = ad4m_identity_core::scid_of(&did).unwrap();
    assert_eq!(new_vault.staged_index(scid).unwrap(), None);
}

/// Refuses the next `down` `identity.log` reads; with `after_accept`, the first one after an
/// `identity.acceptJoin`.
struct LogOutage<'a, R> {
    inner: &'a R,
    down: Cell<usize>,
    after_accept: Cell<bool>,
}

impl<'a, R> LogOutage<'a, R> {
    fn new(inner: &'a R) -> Self {
        LogOutage {
            inner,
            down: Cell::new(0),
            after_accept: Cell::new(false),
        }
    }
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for LogOutage<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" && self.down.get() > 0 {
            self.down.set(self.down.get() - 1);
            return Err(RpcError {
                code: 503,
                message: "the store did not answer".into(),
            });
        }
        let answer = self.inner.call(method, params).await?;
        if method == "identity.acceptJoin" && self.after_accept.replace(false) {
            self.down.set(1);
        }
        Ok(answer)
    }
}

#[tokio::test]
async fn a_lock_out_retry_over_an_unread_log_still_answers_rotated_not_revoked() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new_rpc = adapted(&store, 4);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    create(&a, &vault, 84).await;
    let words = words::from_entropy(&[84; 16]);
    let refusing = RefusingRevoke {
        inner: &new_rpc,
        refuse: Cell::new(true),
        puts: Cell::new(0),
    };
    let new = ViaExecutor::new(LogOutage::new(&refusing));
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let this = || entry("New laptop", DeviceKind::DesktopApp);
    let failed = flow.finish(&["d1".to_string()], None, this()).await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    refusing.refuse.set(false);

    new.rpc().down.set(1);
    let again = flow.revoke_locked_out(None, this()).await;
    assert!(
        matches!(&again, Err(ClientError::RotatedNotRevoked { pending: kept, .. }) if *kept == pending),
        "{again:?}"
    );
    let restored = flow.revoke_locked_out(None, this()).await.unwrap();
    assert_eq!(restored.revoked, vec!["d1".to_string()]);
}

/// A first-run desktop accepted the claim of its restore, and the log did not read as the
/// holder confirmed: the next enrol finishes the accepted offer.
#[tokio::test]
async fn a_restore_enrol_retry_finishes_the_accepted_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    new.fake().first_run.set(true);
    let vault = MemoryVault::new();
    let new_vault = MemoryVault::new();
    let did = create(&a, &vault, 85).await;
    let words = words::from_entropy(&[85; 16]);
    let host = ViaExecutor::new(LogOutage::new(new.rpc()));
    host.rpc().after_accept.set(true);
    let mut flow = RestoreFlow::start(&host, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let this = || entry("New laptop", DeviceKind::DesktopApp);
    let restored = flow.finish(&[], None, this()).await.unwrap();
    assert!(restored.enrolled.is_err(), "{:?}", restored.enrolled);

    let enrolled = flow.enrol(this()).await.unwrap();
    enrolled.record.unwrap();
    // The retry keeps the key again, so it proves this computer's copy.
    let opened = record::read(&new, &new_vault, &did).await.unwrap().unwrap();
    let mine = &opened.record.devices[&enrolled.key_id];
    assert!(
        mine.holder_fact.as_ref().is_some_and(|f| f.holds_master),
        "{mine:?}"
    );
    assert_eq!(new.status().await.unwrap().did, Some(did));
}

/// An executor whose `identity.log` never answers once the claim was accepted and `hang` is
/// set: a call that waits for it is dropped by its caller.
struct HangAfterAccept<'a, R> {
    inner: &'a R,
    hang: Cell<bool>,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for HangAfterAccept<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" && self.hang.get() {
            return std::future::pending().await;
        }
        let answer = self.inner.call(method, params).await?;
        if method == "identity.acceptJoin" {
            self.hang.set(true);
        }
        Ok(answer)
    }
}

/// Polls `future` once and drops it: a caller that cancels the call while it waits.
fn poll_once_and_drop<F: std::future::Future>(future: F) {
    let mut future = Box::pin(future);
    let mut cx = std::task::Context::from_waker(std::task::Waker::noop());
    assert!(
        future.as_mut().poll(&mut cx).is_pending(),
        "the call finished"
    );
}

/// A restore cancelled while its confirmation waits for the log leaves the accepted offer in
/// the flow: the next enrol finishes it, as a first-run executor accepts no other claim.
#[tokio::test]
async fn a_restore_cancelled_while_it_confirms_keeps_the_accepted_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    new.fake().first_run.set(true);
    let did = create(&a, &MemoryVault::new(), 88).await;
    let words = words::from_entropy(&[88; 16]);
    let new_vault = MemoryVault::new();
    let host = ViaExecutor::new(HangAfterAccept {
        inner: new.rpc(),
        hang: Cell::new(false),
    });
    let mut flow = RestoreFlow::start(&host, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let this = || entry("New laptop", DeviceKind::DesktopApp);
    poll_once_and_drop(flow.finish(&[], None, this()));
    host.rpc().hang.set(false);

    let enrolled = flow.enrol(this()).await.unwrap();
    enrolled.record.unwrap();
    assert_eq!(new.status().await.unwrap().did, Some(did));
}

/// Puts `clock` back to real time when a `identity.publish` goes out: what follows the
/// publish is signed with a `ttl` the store checks against its own clock.
struct BackToRealTime<'a, R> {
    inner: &'a R,
    clock: &'a Ahead,
}

#[async_trait(?Send)]
impl<R: ExecutorRpc> ExecutorRpc for BackToRealTime<'_, R> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.publish" {
            self.clock.0.set(0);
        }
        self.inner.call(method, params).await
    }
}

/// A restore whose accepted claim waits past the offer's expiry still finds the offer: the
/// store takes the `add` until the expiry plus `CONFIRM_GRACE_S`, and until then it accepts no
/// other claim.
#[tokio::test]
async fn a_restore_enrol_retry_within_the_grace_finishes_the_accepted_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    new.fake().first_run.set(true);
    let did = create(&a, &MemoryVault::new(), 89).await;
    let words = words::from_entropy(&[89; 16]);
    let new_vault = MemoryVault::new();
    let clock = Ahead(Cell::new(0));
    let outage = LogOutage::new(new.rpc());
    outage.after_accept.set(true);
    let host = ViaExecutor::new(BackToRealTime {
        inner: &outage,
        clock: &clock,
    });
    let mut flow = RestoreFlow::start(&host, &new_vault, words.phrase(), &clock, &OsRandom)
        .await
        .unwrap();
    let this = || entry("New laptop", DeviceKind::DesktopApp);
    let restored = flow.finish(&[], None, this()).await.unwrap();
    assert!(restored.enrolled.is_err(), "{:?}", restored.enrolled);

    clock.0.set(ad4m_identity_core::link::OFFER_TTL_S + 1);
    let enrolled = flow.enrol(this()).await.unwrap();
    enrolled.record.unwrap();
    assert_eq!(new.status().await.unwrap().did, Some(did));
}

/// Another flow of the vault signed first, so the link's `add` is not published
/// (`SignedMeanwhile`): the accepted offer stays for the retry, which fails the same way
/// instead of asking a first-run executor for a second claim.
#[tokio::test]
async fn a_restore_whose_link_lost_the_signing_keeps_the_accepted_offer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let new = custody(&store, 4);
    new.fake().first_run.set(true);
    create(&a, &MemoryVault::new(), 90).await;
    let words = words::from_entropy(&[90; 16]);
    let new_vault = RefusingVault(MemoryVault::new(), &["keep_publish_lost_add"]);
    let mut flow = RestoreFlow::start(&new, &new_vault, words.phrase(), &SystemClock, &OsRandom)
        .await
        .unwrap();
    let this = || entry("New laptop", DeviceKind::DesktopApp);
    let restored = flow.finish(&[], None, this()).await.unwrap();
    assert!(
        matches!(&restored.enrolled, Err(ClientError::SignedMeanwhile { .. })),
        "{:?}",
        restored.enrolled
    );

    let again = flow.enrol(this()).await;
    assert!(
        matches!(&again, Err(ClientError::SignedMeanwhile { .. })),
        "{again:?}"
    );
}

/// The revoke a rotation left to publish names its identity: another identity's flow, with the
/// same master index and the same key ids, does not take it.
#[tokio::test]
async fn a_pending_revoke_of_another_identity_publishes_nothing() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 3);
    let desk_a = custody(&store, 2);
    let desk_b = custody(&store, 4);
    let vault = MemoryVault::new();
    let vault_b = MemoryVault::new();
    let did_a = create(&a, &vault, 86).await;
    let did_b = create(&b, &vault_b, 87).await;
    let this = || entry("Desk", DeviceKind::DesktopApp);
    let d2 = link_app(&a, &vault, &did_a, &desk_a, this(), false).await;
    assert_eq!(
        link_app(&b, &vault_b, &did_b, &desk_b, this(), false).await,
        d2
    );
    let words_b = words::from_entropy(&[87; 16]);
    rotate(&b, &vault_b, &did_b, &words_b, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();

    let refusing = ViaExecutor::new(RefusingRevoke {
        inner: a.rpc(),
        refuse: Cell::new(true),
        puts: Cell::new(0),
    });
    let failed = revoke_and_rotate(
        &refusing,
        &vault,
        &did_a,
        std::slice::from_ref(&d2),
        None,
        &words::from_entropy(&[86; 16]),
        &SystemClock,
        &OsRandom,
    )
    .await;
    let Err(ClientError::RotatedNotRevoked { pending, .. }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };

    let refused = finish_revoke(
        &b,
        &vault_b,
        &did_b,
        &words_b,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await;
    assert_eq!(key_end(&b, &did_b, &d2).await, (None, None), "{refused:?}");
    assert!(
        matches!(refused, Err(ClientError::Protocol(_))),
        "{refused:?}"
    );
}

/// While a rotation's publish answer is out, another flow on this computer promotes the staged
/// key and a removal then forgets it: the rotation does not store it again.
#[tokio::test]
async fn a_rotation_restores_no_key_a_removal_took_while_it_published() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 88).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();
    let words = words::from_entropy(&[88; 16]);
    let host = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, _| {
            if method == "identity.publish" {
                vault.promote_master(&scid, 1).unwrap();
                let epoch = vault.reserve_removal(&scid).unwrap();
                vault.forget_master_at(&scid, epoch).unwrap();
            }
        }),
    });
    let rotated = rotate(&host, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(
        vault.master_index(&scid).unwrap(),
        None,
        "the removed key is back: {:?}",
        rotated.kept
    );
    assert!(rotated.kept.is_err(), "{:?}", rotated.kept);
    // The record claims no kept key for this device either.
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices["d1"].holds_master, HoldsMaster::No);
}

/// An executor whose `identity.log` fails with `error` while it is set, and starts to fail with
/// `after_publish` once an `identity.publish` went through.
struct LogReadFails<'a> {
    inner: &'a Adapted,
    error: RefCell<Option<RpcError>>,
    after_publish: RefCell<Option<RpcError>>,
}

impl<'a> LogReadFails<'a> {
    fn new(inner: &'a Adapted) -> Self {
        LogReadFails {
            inner,
            error: RefCell::new(None),
            after_publish: RefCell::new(None),
        }
    }
}

#[async_trait(?Send)]
impl ExecutorRpc for LogReadFails<'_> {
    fn keys(&self) -> &dyn KeyCalls {
        self.inner.keys()
    }

    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.log" {
            if let Some(error) = self.error.borrow().clone() {
                return Err(error);
            }
        }
        let answer = self.inner.call(method, params).await;
        if method == "identity.publish" && answer.is_ok() {
            if let Some(error) = self.after_publish.borrow_mut().take() {
                *self.error.borrow_mut() = Some(error);
            }
        }
        answer
    }
}

/// A device key that counts its signatures.
struct CountingDeviceKey {
    key: SigningKey,
    signs: Cell<usize>,
}

impl Signer for CountingDeviceKey {
    fn key(&self) -> String {
        Signer::key(&self.key)
    }
    fn sign(&self, bytes: &[u8]) -> [u8; 64] {
        self.signs.set(self.signs.get() + 1);
        Signer::sign(&self.key, bytes)
    }
}

fn later_format() -> RpcError {
    RpcError {
        code: 409,
        message: "newer-format: event 4 of this identity uses coasys/2; install the latest Coasys on this device"
            .into(),
    }
}

/// The executor cannot read the log fresh because the store holds an event of a later format:
/// every flow that signs ends with `NewerFormat` before it signs or publishes anything. A store
/// outage on the same read is the store-unavailable error (503), not a later format.
#[tokio::test]
async fn a_later_format_ends_every_signing_flow_before_it_signs_and_an_outage_does_not() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 77).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[77; 16]);
    let flaky = ViaExecutor::new(LogReadFails::new(a.rpc()));
    let device = CountingDeviceKey {
        key: SigningKey::from_bytes(&[1; 32]),
        signs: Cell::new(0),
    };
    let publishes = a.fake().publishes.get();
    let unlocks = vault.unlocks().len();

    for (error, later) in [
        (later_format(), true),
        (
            RpcError {
                code: 503,
                message: "the store did not answer".into(),
            },
            false,
        ),
    ] {
        *flaky.rpc().error.borrow_mut() = Some(error);
        let results = [
            unlink_self(&flaky, &did, &"d1".to_string(), &device)
                .await
                .err(),
            unlink_key(&flaky, &vault, &did, &d2, &SystemClock, &OsRandom)
                .await
                .err(),
            revoke(
                &flaky,
                &vault,
                &did,
                std::slice::from_ref(&d2),
                None,
                &SystemClock,
                &OsRandom,
            )
            .await
            .err(),
            revoke_and_rotate(
                &flaky,
                &vault,
                &did,
                std::slice::from_ref(&d2),
                None,
                &words,
                &SystemClock,
                &OsRandom,
            )
            .await
            .err(),
            rotate(&flaky, &vault, &did, &words, &[], &SystemClock, &OsRandom)
                .await
                .err(),
        ];
        for result in results {
            match (result, later) {
                (Some(ClientError::NewerFormat { detail }), true) => {
                    assert!(detail.contains("coasys/2"), "{detail}");
                }
                (Some(ClientError::Rpc(e)), false) => assert_eq!(e.code, 503),
                (other, _) => panic!("later format: {later}, got {other:?}"),
            }
        }
        assert_eq!(device.signs.get(), 0, "nothing signed");
        assert_eq!(vault.unlocks().len(), unlocks, "the master key stayed shut");
        assert_eq!(a.fake().publishes.get(), publishes, "nothing published");
    }
}

/// The rotation of a revoke-and-rotate went through, then the executor cannot read the log
/// because of a later format: no revoke is signed, the pending revoke is returned with the cause
/// `NewerFormat`, and an upgraded device finishes it without a second rotation.
#[tokio::test]
async fn a_later_format_after_the_rotation_leaves_the_revoke_pending_with_its_cause() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let desk = custody(&store, 2);
    let vault = MemoryVault::new();
    let desk_vault = MemoryVault::new();
    let did = create(&a, &vault, 78).await;
    let d2 = holding_app(
        &a,
        &vault,
        &did,
        &desk,
        &desk_vault,
        entry("Desk", DeviceKind::DesktopApp),
    )
    .await;
    let words = words::from_entropy(&[78; 16]);
    let flaky = ViaExecutor::new(LogReadFails::new(a.rpc()));
    *flaky.rpc().after_publish.borrow_mut() = Some(later_format());
    let publishes = a.fake().publishes.get();

    let failed = revoke_and_rotate(
        &flaky,
        &vault,
        &did,
        std::slice::from_ref(&d2),
        None,
        &words,
        &SystemClock,
        &OsRandom,
    )
    .await;

    let Err(ClientError::RotatedNotRevoked { pending, cause }) = failed else {
        panic!("expected RotatedNotRevoked, got {failed:?}");
    };
    assert!(
        matches!(*cause, ClientError::NewerFormat { .. }),
        "{cause:?}"
    );
    assert_eq!(pending.key_ids, vec![d2.clone()]);
    assert_eq!(a.fake().publishes.get(), publishes + 1, "the rotation only");
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(
        chain.state().keys[&d2].revoked,
        None,
        "no revoke was signed"
    );

    *flaky.rpc().error.borrow_mut() = None;
    let done = finish_revoke(
        &flaky,
        &vault,
        &did,
        &words,
        &pending,
        None,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 2, "only the revoke");
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    assert_eq!(chain.state().keys[&d2].revoked, Some(done.head.seq));
}

/// A browser links with nothing but `ad4m_identity_core::device` (what the WASM package
/// exports) and a signing key it only uses to sign bytes: its device string, the pre-join read,
/// the ticket's checks against the log, the claim, the match code, then, once linked, its key
/// in the replayed log and the private record, opened with the receipt checked.
#[tokio::test]
async fn a_browser_links_through_the_device_module_alone() {
    use ad4m_identity_core::device::{self, EncKey};
    use ad4m_identity_core::inbox::Accept;

    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 14).await;
    let scid = ad4m_identity_core::scid_of(&did).unwrap().to_string();

    // The browser: a signing key that only signs bytes, and an X25519 key.
    let browser = SigningKey::from_bytes(&[9; 32]);
    let sign = Signer::key(&browser);
    let enc = EncKey::from_secret([5; 32]);
    let r = device::new_r(&mut rand_core::OsRng);
    let text = device::device_string(
        &sign,
        &enc.multikey(),
        &r,
        SystemClock.now() + 300,
        Some("Chrome on a laptop"),
        STORE_URL,
    )
    .unwrap();
    let flow = LinkFlow::scan(
        &a,
        &vault,
        &did,
        OfferKind::Device,
        &DeviceString::parse(&text).unwrap(),
        STORE_URL,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap();

    // The pre-join read.
    let address = device::pre_address(&sign, &r).unwrap();
    let path = format!("/v1/inbox/pre/{address}");
    let auth = json!({
        "address": address, "sign": sign,
        "store": StoreKey::from_secret(STORE_SECRET).did(),
        "method": "GET", "path": path,
        "nonce": device::new_r(&mut rand_core::OsRng),
        "expires": SystemClock.now() + 60,
    });
    let sig = device::proof_value(&Signer::sign(
        &browser,
        &device::pre_auth_bytes(&auth).unwrap(),
    ))
    .unwrap();
    let header = device::pre_auth_header(&auth, &sig).unwrap();
    let (code, messages) = store
        .send_with("GET", &path, None, PRE_INBOX_HEADER, header)
        .await;
    assert_eq!(code, 200, "{messages}");

    // Open, fetch the log the ticket names, check, claim.
    let payload =
        device::open_message(&enc, &address, &r, messages[0]["sealed"].as_str().unwrap()).unwrap();
    assert_eq!(device::ticket_scid(&payload), Some(scid.as_str()));
    let page = a.fake().log(&scid).await.unwrap();
    let chain = fold_page(&page);
    let Accept::ClaimOffer(ticket) =
        device::check_message(&payload, &sign, &chain, SystemClock.now()).unwrap()
    else {
        panic!("a ticket asks for a claim");
    };
    let co_sig = device::proof_value(&Signer::sign(
        &browser,
        &device::claim_bytes(&ticket, &sign, &enc.multikey(), false).unwrap(),
    ))
    .unwrap();
    let claim = device::claim(
        &ticket,
        &sign,
        &enc.multikey(),
        false,
        Some("Chrome on a laptop"),
        &co_sig,
    )
    .unwrap();
    let claim_path = format!("/v1/offers/{scid}/{}/claim", ticket.offer_id);
    let (code, answer) = store
        .send(
            "POST",
            &claim_path,
            Some(&serde_json::to_value(&claim).unwrap()),
            None,
        )
        .await;
    assert_eq!(code, 201, "{answer}");

    // Both screens show one code.
    let claimed = flow.wait_for_claim().await.unwrap();
    assert_eq!(
        claimed.match_code,
        device::match_code(&scid, &ticket.offer_id, &sign, &r)
    );
    let linked = flow
        .confirm(&claimed, entry("Chrome", DeviceKind::Browser), false)
        .await
        .unwrap();

    // The replayed log lists the browser's key; the record opens with the receipt checked.
    let page = a.fake().log(&scid).await.unwrap();
    let chain = fold_page(&page);
    let key_id = chain.state().device_key_id_of(&sign).cloned().unwrap();
    assert_eq!(key_id, linked.key_id);
    let store_key = page["head"]["store"].as_str().unwrap().to_string();
    let record_path = format!("/v1/private/{scid}");
    let req = json!({
        "did": did, "store": store_key, "keyId": key_id,
        "kelSeq": chain.head().seq, "kelHash": chain.head().hash,
        "method": "GET", "path": record_path,
        "bodyHash": device::body_hash(b""),
        "nonce": device::new_r(&mut rand_core::OsRng),
        "expires": SystemClock.now() + 60,
    });
    let sig = device::proof_value(&Signer::sign(
        &browser,
        &device::request_bytes(&req).unwrap(),
    ))
    .unwrap();
    let header = device::request_header(&req, &sig).unwrap();
    let (code, stored) = store.send("GET", &record_path, None, Some(header)).await;
    assert_eq!(code, 200, "{stored}");
    let opened = device::open_record(
        &serde_json::from_value(stored["record"].clone()).unwrap(),
        &serde_json::from_value(stored["receipt"].clone()).unwrap(),
        &chain,
        &[store_key],
        &mut ad4m_identity_core::record::Seen::default(),
        &key_id,
        &enc,
    )
    .unwrap();
    assert_eq!(opened.devices[&key_id].name, "Chrome");
    // The browser runs no executor, so the picker leaves it out.
    assert!(device::picker_devices(&opened)
        .iter()
        .all(|d| d.key_id != key_id));
}

/// "Link this browser" with both ends in a browser: the phone's page (`holder`, `browser_link`,
/// what the WASM package exports) against the store's routes, with no executor on either side.
/// The phone takes the typed code, and the right one puts the computer's key into the stored
/// log; the key reads the store as a device until the phone revokes it.
#[tokio::test]
async fn a_phone_page_links_a_browser_at_the_store_and_revokes_it() {
    let store = TestStore::new();
    let page = PhonePage::new(&store, 201).await;
    let computer = Laptop::new(202);

    let mut link = page.scan(&computer).await;
    let (_, code) = computer.claim(&store, &page.scid).await;
    let view = page.claim_view(&link).await;
    assert_eq!(
        link.check_claim(&view, SystemClock.now())
            .unwrap()
            .device_key,
        Signer::key(&computer.key)
    );
    let events = page.events().await;
    let add = link
        .approve(&page.master, &events, &view, &code, SystemClock.now())
        .unwrap();
    assert_eq!(page.publish(&add).await.0, 200);
    let chain = fold_page(&page.log().await);
    let key_id = chain
        .state()
        .device_key_id_of(&Signer::key(&computer.key))
        .cloned()
        .unwrap();
    assert_eq!(computer.reads_requests(&store, &chain, &key_id).await, 200);
    // The store spends an offer once: the same `add` again changes nothing, and the claim is gone.
    let _ = page.publish(&add).await;
    assert_eq!(fold_page(&page.log().await).head(), chain.head());

    let revoke = ad4m_identity_core::browser_link::sign_revoke(
        &page.master,
        &page.events().await,
        std::slice::from_ref(&key_id),
    )
    .unwrap();
    assert_eq!(page.publish(&revoke).await.0, 200);
    let chain = fold_page(&page.log().await);
    assert_eq!(computer.reads_requests(&store, &chain, &key_id).await, 403);
}

/// A wrong code: the phone signs nothing, cancels the offer, and the computer sees it ended. The
/// computer scans again as a new offer.
#[tokio::test]
async fn a_wrong_code_cancels_the_link_at_the_store() {
    let store = TestStore::new();
    let page = PhonePage::new(&store, 203).await;
    let computer = Laptop::new(204);
    let mut link = page.scan(&computer).await;
    let (_, code) = computer.claim(&store, &page.scid).await;
    let view = page.claim_view(&link).await;
    let events = page.events().await;
    let wrong = if code == "AAA AAA" {
        "BBB BBB"
    } else {
        "AAA AAA"
    };
    let now = SystemClock.now();
    let refused = link
        .approve(&page.master, &events, &view, wrong, now)
        .unwrap_err();
    assert_eq!(refused.reason, "WrongCode");
    let path = format!("/v1/offers/{}/{}", page.scid, link.offer_id());
    let (code_, body) = page.signed("DELETE", &path, None).await;
    assert!(code_ < 300, "{code_} {body}");
    let state = format!("{path}/state?key={}", Signer::key(&computer.key));
    let (_, state) = store.send("GET", &state, None, None).await;
    assert_eq!(state["state"], "cancelled");
    assert_eq!(page.events().await.len(), 1, "nothing entered the log");
}

/// Someone else who saw the QR code cannot claim the phone's offer with another key, and an
/// `add` for a claim nobody approved is refused by the store unless the master signed it.
#[tokio::test]
async fn another_key_cannot_take_a_scanned_browsers_offer() {
    let store = TestStore::new();
    let page = PhonePage::new(&store, 205).await;
    let computer = Laptop::new(206);
    let link = page.scan(&computer).await;
    // The onlooker has the string's `r`, and the computer's ticket is sealed to its enc key.
    let onlooker = Laptop {
        r: computer.r.clone(),
        ..Laptop::new(207)
    };
    let (address, sealed) = computer.ticket(&store).await;
    assert!(ad4m_identity_core::device::open_message(
        &onlooker.enc,
        &address,
        &onlooker.r,
        &sealed
    )
    .is_err());
    // Even with the offer's secret in hand the store holds the offer to the scanned key.
    let ticket = computer.open_ticket(&store, &page.scid).await;
    let (code, body) = onlooker.post_claim(&store, &ticket).await;
    assert_eq!((code, body["error"].as_str()), (403, Some("bound")));
    drop(link);
}

/// The coasys.id page on a phone: an identity made there, the derived master key, HTTP.
struct PhonePage {
    store: Arc<TestStore>,
    master: ad4m_identity_core::holder::MasterKey,
    scid: String,
}

impl PhonePage {
    async fn new(store: &Arc<TestStore>, seed: u8) -> PhonePage {
        let created = ad4m_identity_core::holder::create_log(&[seed; 16]).unwrap();
        let pow = ad4m_identity_core::pow::solve(&created.scid, 8);
        let body = json!({ "events": created.events, "pow": pow });
        let path = format!("/v1/logs/{}/events", created.scid);
        let (code, answer) = store.send("POST", &path, Some(&body), None).await;
        assert!(code < 300, "{code} {answer}");
        PhonePage {
            store: store.clone(),
            master: created.master,
            scid: created.scid,
        }
    }

    async fn log(&self) -> Value {
        let path = format!("/v1/logs/{}?from=0", self.scid);
        self.store.send("GET", &path, None, None).await.1
    }

    async fn events(&self) -> Vec<Value> {
        self.log().await["events"].as_array().unwrap().clone()
    }

    async fn publish(&self, event: &Event) -> (u16, Value) {
        let path = format!("/v1/logs/{}/events", self.scid);
        let body = json!({ "events": [event] });
        self.store.send("POST", &path, Some(&body), None).await
    }

    async fn signed(&self, method: &str, path: &str, body: Option<&Value>) -> (u16, Value) {
        let bytes = body.map(|b| canonical_json(b).unwrap()).unwrap_or_default();
        let header = ad4m_identity_core::holder::sign_store_request(
            &self.master,
            &self.events().await,
            &StoreKey::from_secret(STORE_SECRET).did(),
            method,
            path,
            bytes.as_bytes(),
            SystemClock.now(),
            &mut rand_core::OsRng,
        )
        .unwrap();
        self.store.send(method, path, body, Some(header)).await
    }

    /// Scans `computer`'s code: the offer, then the ticket, at the store.
    async fn scan(&self, computer: &Laptop) -> ad4m_identity_core::browser_link::BrowserLink {
        let (link, requests) = ad4m_identity_core::browser_link::BrowserLink::open(
            &self.master,
            &self.events().await,
            &computer.string(),
            STORE_URL,
            &StoreKey::from_secret(STORE_SECRET).did(),
            false,
            SystemClock.now(),
            &mut rand_core::OsRng,
        )
        .unwrap();
        let path = format!("/v1/offers/{}", self.scid);
        let offer = serde_json::to_value(&requests.signed_offer).unwrap();
        let (code, answer) = self.store.send("POST", &path, Some(&offer), None).await;
        assert!(code < 300, "{code} {answer}");
        let body: Value = serde_json::from_str(&requests.inbox_body).unwrap();
        assert_eq!(canonical_json(&body).unwrap(), requests.inbox_body);
        let (code, answer) = self
            .store
            .send(
                "PUT",
                &requests.inbox_path,
                Some(&body),
                Some(requests.inbox_header),
            )
            .await;
        assert!(code < 300, "{code} {answer}");
        link
    }

    async fn claim_view(
        &self,
        link: &ad4m_identity_core::browser_link::BrowserLink,
    ) -> link::ClaimView {
        let (code, listed) = self
            .signed("GET", &format!("/v1/offers/{}", self.scid), None)
            .await;
        assert_eq!(code, 200, "{listed}");
        let ours = listed
            .as_array()
            .unwrap()
            .iter()
            .find(|l| l["offer"]["offer"]["offerId"] == link.offer_id())
            .unwrap();
        serde_json::from_value(ours["state"]["claim"].clone()).unwrap()
    }
}

/// The coasys.id page on a computer: a key that only signs bytes.
struct Laptop {
    key: SigningKey,
    enc: ad4m_identity_core::device::EncKey,
    r: String,
}

impl Laptop {
    fn new(seed: u8) -> Laptop {
        Laptop {
            key: SigningKey::from_bytes(&[seed; 32]),
            enc: ad4m_identity_core::device::EncKey::from_secret([seed; 32]),
            r: ad4m_identity_core::device::new_r(&mut rand_core::OsRng),
        }
    }

    fn sign(&self, bytes: &[u8]) -> String {
        ad4m_identity_core::device::proof_value(&Signer::sign(&self.key, bytes)).unwrap()
    }

    fn string(&self) -> String {
        ad4m_identity_core::device::device_string(
            &Signer::key(&self.key),
            &self.enc.multikey(),
            &self.r,
            SystemClock.now() + 300,
            Some("Firefox"),
            STORE_URL,
        )
        .unwrap()
    }

    /// The pre-join read: the inbox address and the sealed ticket.
    async fn ticket(&self, store: &TestStore) -> (String, String) {
        use ad4m_identity_core::device;
        let sign = Signer::key(&self.key);
        let address = device::pre_address(&sign, &self.r).unwrap();
        let path = format!("/v1/inbox/pre/{address}");
        let auth = json!({
            "address": address, "sign": sign,
            "store": StoreKey::from_secret(STORE_SECRET).did(),
            "method": "GET", "path": path,
            "nonce": device::new_r(&mut rand_core::OsRng),
            "expires": SystemClock.now() + 60,
        });
        let sig = self.sign(&device::pre_auth_bytes(&auth).unwrap());
        let header = device::pre_auth_header(&auth, &sig).unwrap();
        let (code, messages) = store
            .send_with("GET", &path, None, PRE_INBOX_HEADER, header)
            .await;
        assert_eq!(code, 200, "{messages}");
        (address, messages[0]["sealed"].as_str().unwrap().to_string())
    }

    async fn open_ticket(&self, store: &TestStore, scid: &str) -> inbox::OfferTicket {
        use ad4m_identity_core::device;
        let (address, sealed) = self.ticket(store).await;
        let payload = device::open_message(&self.enc, &address, &self.r, &sealed).unwrap();
        assert_eq!(device::ticket_scid(&payload), Some(scid));
        let path = format!("/v1/logs/{scid}?from=0");
        let chain = fold_page(&store.send("GET", &path, None, None).await.1);
        let me = Signer::key(&self.key);
        match device::check_message(&payload, &me, &chain, SystemClock.now()).unwrap() {
            Accept::ClaimOffer(ticket) => *ticket,
            other => panic!("a ticket asks for a claim: {other:?}"),
        }
    }

    async fn post_claim(&self, store: &TestStore, ticket: &inbox::OfferTicket) -> (u16, Value) {
        use ad4m_identity_core::device;
        let (me, enc) = (Signer::key(&self.key), self.enc.multikey());
        let co_sig = self.sign(&device::claim_bytes(ticket, &me, &enc, false).unwrap());
        let claim = device::claim(ticket, &me, &enc, false, Some("Firefox"), &co_sig).unwrap();
        let path = format!("/v1/offers/{}/{}/claim", ticket.scid, ticket.offer_id);
        let claim = serde_json::to_value(&claim).unwrap();
        store.send("POST", &path, Some(&claim), None).await
    }

    /// Claims the offer of the ticket in its inbox; the ticket, and the code this screen shows.
    async fn claim(&self, store: &TestStore, scid: &str) -> (inbox::OfferTicket, String) {
        let ticket = self.open_ticket(store, scid).await;
        let (code, answer) = self.post_claim(store, &ticket).await;
        assert_eq!(code, 201, "{answer}");
        let me = Signer::key(&self.key);
        let code =
            ad4m_identity_core::device::match_code(&ticket.scid, &ticket.offer_id, &me, &self.r);
        (ticket, code)
    }

    /// The status of a signed read of the request box as `key_id`.
    async fn reads_requests(&self, store: &TestStore, chain: &KelChain, key_id: &str) -> u16 {
        use ad4m_identity_core::device;
        let path = format!("/v1/requests/{}", chain.id());
        let req = json!({
            "did": did_of(chain.id()), "store": StoreKey::from_secret(STORE_SECRET).did(),
            "keyId": key_id, "kelSeq": chain.head().seq, "kelHash": chain.head().hash,
            "method": "GET", "path": path, "bodyHash": device::body_hash(b""),
            "nonce": device::new_r(&mut rand_core::OsRng),
            "expires": SystemClock.now() + 60,
        });
        let sig = self.sign(&device::request_bytes(&req).unwrap());
        let header = device::request_header(&req, &sig).unwrap();
        store.send("GET", &path, None, Some(header)).await.0
    }
}
