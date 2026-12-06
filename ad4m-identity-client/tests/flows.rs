//! The flows against a real `identity-store` (its router, in process, on a temp SQLite file),
//! through a test executor that answers the executor's `identity.*` calls the way
//! `rust-executor/src/identity` does: it holds one device key, co-signs, claims, and passes
//! everything else to the store's routes. The real executor runs these flows in `tests/js`
//! (`identity.test.ts`).
#![cfg(not(target_arch = "wasm32"))]

use std::cell::{Cell, RefCell};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;

use ad4m_hash_chain::{canonical_json, encode_proof_value, hash_bytes};
use ad4m_identity_client::flows::create::{resume, CreateFlow, CreateScreen};
use ad4m_identity_client::flows::link::{Claimed, LinkFlow};
use ad4m_identity_client::flows::master::{retry_pushes, send_master, take_master};
use ad4m_identity_client::flows::requests::{answer, check_poster, Answered};
use ad4m_identity_client::flows::revoke::{key_id_of, revoke};
use ad4m_identity_client::flows::unlink::{unlink_key, unlink_self};
use ad4m_identity_client::record::{self, Change};
use ad4m_identity_client::{
    ClientError, Clock, EncKey, ExecutorRpc, Head, MasterUse, MemoryVault, OsRandom, PendingPush,
    Random, RpcError, SoftEncKey, SystemClock, Vault, ViaExecutor, WithEncKey,
};
use ad4m_identity_core::build::{cosign, Signer};
use ad4m_identity_core::inbox::{
    self, check_payload, pre_address, sign_pre_auth, Accept, InboxAddress, InboxBody,
};
use ad4m_identity_core::link::{self, DeviceString, OfferKind, OfferString};
use ad4m_identity_core::record::{
    self as record_core, DeviceEntry, DeviceKind, HoldsMaster, PendingRevocation, RevocationReason,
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
                // within a second; the store's bucket is not under test here.
                identity_burst: 100,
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

/// An executor with one device key on the shared store.
struct TestExecutor {
    store: Arc<TestStore>,
    device: SigningKey,
    identity: RefCell<Option<String>>,
    joins: RefCell<Vec<(String, String)>>,
    /// `identity.publish` calls that reached the store.
    publishes: Cell<usize>,
    /// The next `identity.publish` commits, then its answer is lost (a transport failure).
    lose_publish_answer: Cell<bool>,
    /// The next `identity.publish` fails before it reaches the store.
    refuse_publish: Cell<bool>,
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
    /// `identity.record` answers this stored record instead of the store's (a store that
    /// serves back an older version).
    serve_record: RefCell<Option<Value>>,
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
            publishes: Cell::new(0),
            lose_publish_answer: Cell::new(false),
            refuse_publish: Cell::new(false),
            refuse_inbox_put: Cell::new(false),
            refuse_record_put: Cell::new(false),
            refuse_request_delete: Cell::new(false),
            refuse_inbox_ack: Cell::new(false),
            lose_inbox_ack_answer: Cell::new(false),
            refuse_record_puts: Cell::new(0),
            serve_record: RefCell::new(None),
            stale_record_put: Cell::new(false),
            record_puts: Cell::new(0),
            tamper_claim: Cell::new(None),
            swap_incept: Cell::new(false),
            other_offer_id: Cell::new(false),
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
        Ok(json!({
            "did": did_of(&offer.scid),
            "offerId": offer.offer_id,
            "matchCode": link::match_code(&offer.scid, &offer.offer_id, &self.device_key(), r),
            "kind": body["kind"],
            "expires": body["expires"],
            // An executor with an operator record: its claims need no accept.
            "needsAccept": false,
        }))
    }

    /// Records the identity when its log lists this executor's key.
    async fn record_if_listed(&self, scid: &str) -> Result<Option<String>, RpcError> {
        let chain = fold_page(&self.log(scid).await?);
        let id = chain.state().key_id_of(&self.device_key()).cloned();
        if id.is_some() {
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
impl ExecutorRpc for TestExecutor {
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
                let page = self.log(scid).await?;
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
                let mut key_id = None;
                if body["state"] == "spent" {
                    key_id = self.record_if_listed(&scid).await?;
                }
                Ok(json!({
                    "state": body["state"], "did": did_of(&scid), "keyId": key_id, "seq": body["seq"],
                }))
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
            "identity.record" => {
                if let Some(served) = self.serve_record.borrow().as_ref() {
                    return Ok(served.clone());
                }
                let (scid, ..) = self.position().await?;
                let (code, body) = self
                    .as_device("GET", &format!("/v1/private/{scid}"), None)
                    .await?;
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
                let (scid, key_id, chain, _) = self.position().await?;
                // As `DevicePosition::sign_envelope`: an unsigned envelope naming this device's
                // key is signed by it.
                let mut sealed: record_core::SealedRecord =
                    serde_json::from_value(p["record"].clone()).map_err(|e| RpcError {
                        code: 400,
                        message: e.to_string(),
                    })?;
                if sealed.sig.is_empty() {
                    if sealed.signer != key_id {
                        return Err(RpcError {
                            code: 400,
                            message: format!("signer: not this device's key {key_id}"),
                        });
                    }
                    record_core::sign_envelope(&chain, &mut sealed, &self.device).unwrap();
                }
                let record = serde_json::to_value(&sealed).unwrap();
                let (_, mut body) = self
                    .as_device("PUT", &format!("/v1/private/{scid}"), Some(&record))
                    .await?;
                // As the executor: the store's answer with the envelope's signature.
                body["sig"] = json!(sealed.sig);
                Ok(body)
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

/// The desktop computer with executor `seed` on `store`.
fn custody(store: &Arc<TestStore>, seed: u8) -> Custody {
    ViaExecutor::new(WithEncKey::new(
        TestExecutor::new(store, seed),
        Box::new(custody_enc(seed)),
        Box::new(SystemClock),
    ))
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
async fn create(executor: &Custody, vault: &MemoryVault, entropy: u8) -> String {
    confirmed(entropy)
        .finish(executor, vault)
        .await
        .unwrap()
        .did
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
    let created = flow.finish(&a, &vault).await.unwrap();

    assert_eq!(created.device_key_id, "d1");
    assert_eq!(created.head.seq, 0);
    assert!(vault.pending_incepts().unwrap().is_empty());
    assert_eq!(a.fake().publishes.get(), 1);
    let status = a.status().await.unwrap();
    assert_eq!(status.did.as_deref(), Some(created.did.as_str()));
    assert_eq!(status.key_id.as_deref(), Some("d1"));
    // The typed status carries the executor's store, as `identity.status` answers it.
    assert_eq!(
        status.store,
        Some(ad4m_identity_client::executor::StoreInfo {
            url: STORE_URL.into(),
            trusted: true,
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
        again.finish(&a, &vault).await,
        Err(ClientError::HasIdentity(did)) if did == created.did
    ));
}

/// A vault that refuses the calls named (the person cancelled, no screen lock, a broken file,
/// …) and answers every other one as its [`MemoryVault`] does.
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
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: ad4m_identity_client::Secret<[u8; 32]>,
    ) -> Result<(), ad4m_identity_client::VaultError> {
        self.allows("store_master")?;
        self.0.store_master(scid, index, secret)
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

#[tokio::test]
async fn create_publishes_nothing_when_the_vault_cannot_keep_the_master_key() {
    let store = TestStore::new();
    let a = custody(&store, 1);

    let refused = confirmed(6)
        .finish(&a, &RefusingVault(MemoryVault::new(), &["store_master"]))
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
    let _ = confirmed(6).finish(&a, &refusing).await;
    assert!(refusing.pending_incepts().unwrap().is_empty());

    // Nothing public happened, so the same words make the identity once the vault works.
    let vault = MemoryVault::new();
    let created = confirmed(6).finish(&a, &vault).await.unwrap();
    assert_eq!(a.status().await.unwrap().did, Some(created.did.clone()));
    assert!(vault.unlock(&created.scid, MasterUse::Link, 0).is_ok());
}

#[tokio::test]
async fn create_finishes_with_the_same_words_after_a_lost_publish_answer() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();

    // The store takes the incept and the executor records it, but the answer never arrives.
    a.fake().lose_publish_answer.set(true);
    let lost = confirmed(8).finish(&a, &vault).await;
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
    let created = confirmed(8).finish(&a, &vault).await.unwrap();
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
    assert!(confirmed(10).finish(&a, &vault).await.is_err());
    let did = a
        .status()
        .await
        .unwrap()
        .did
        .expect("the publish committed");

    // Other words are refused while the kept incept is not finished: no second identity.
    let other = confirmed(11).finish(&a, &vault).await;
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
        confirmed(11).finish(&a, &vault).await,
        Err(ClientError::HasIdentity(d)) if d == did
    ));
}

#[tokio::test]
async fn resume_publishes_an_incept_whose_publish_never_reached_the_store() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();

    a.fake().refuse_publish.set(true);
    let failed = confirmed(12).finish(&a, &vault).await;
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
    assert_eq!(linked.record.unwrap(), 1);

    let joined = join(&b, &claimed_b["offerId"]).await;
    assert_eq!(
        (&joined["state"], &joined["keyId"], &joined["seq"]),
        (&json!("spent"), &json!("d2"), &json!(1))
    );
    // The record lists the new device, and both executors read it.
    for reader in [&a, &b] {
        let opened = record::read(reader, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.version, 1);
        assert_eq!(
            opened.record.devices["d2"],
            entry("node.example", DeviceKind::Server)
        );
    }
    assert_eq!(b.status().await.unwrap().did.as_deref(), Some(did.as_str()));
    // One unlock served the whole link: offer, list requests and the add.
    assert_eq!(vault.unlocks(), vec![MasterUse::Link]);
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
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());

    let linked = flow
        .confirm(&claimed, entry("node.example", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!(linked.head.seq, 1);
    assert_eq!(linked.record.unwrap(), 1);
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
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());

    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert!(matches!(&linked.master, Some(Ok(_))), "{:?}", linked.master);
    // Version 1 lists the device, version 2 marks it offered after the push.
    assert_eq!(linked.record.unwrap(), 2);

    flow.confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .expect_err("the offer is spent");
    assert_eq!(
        record::read(&a, &vault, &did)
            .await
            .unwrap()
            .unwrap()
            .version,
        2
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
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());

    let linked = flow
        .confirm(&claimed, entry("Desk", DeviceKind::DesktopApp), true)
        .await
        .unwrap();
    assert_eq!(a.fake().publishes.get(), publishes + 1, "no second publish");
    assert_eq!((linked.head.seq, linked.key_id.as_str()), (1, "d2"));
    assert!(matches!(&linked.master, Some(Ok(_))), "{:?}", linked.master);
    assert_eq!(linked.record.unwrap(), 2);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, 2);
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
        2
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
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());

    let linked = flow_b
        .confirm(&claimed_b, entry("b.example", DeviceKind::Server), false)
        .await
        .unwrap();
    assert_eq!((linked.head.seq, linked.key_id.as_str()), (1, "d2"));
    assert_eq!(linked.record.unwrap(), 1);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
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
    assert_eq!(linked.record.unwrap(), 1);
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
    assert_eq!(revoked.record.unwrap(), 4);
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.record.devices.keys().collect::<Vec<_>>(), ["d1"]);
    assert!(opened.record.pending_revocations.is_empty());
    let sealed = a.record().await.unwrap().unwrap();
    assert_eq!(sealed.record.wrapped.keys().collect::<Vec<_>>(), ["d1"]);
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
        operator: None,
    }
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
    // Version 1 lists the desktop before the key goes, version 2 marks it offered.
    assert_eq!(linked.record.unwrap(), 2);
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
    assert_eq!(taken.record.unwrap(), 3);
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
        assert_eq!(opened.version, 3);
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
    assert_eq!(version, 3);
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
        2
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
        (3, "Den")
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
    assert_eq!(sent.record.unwrap(), 2);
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
        ["d1", "d2"]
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
    let refused = confirmed(15).finish(&a, &vault).await;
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
/// the device takes the key, acks it, and its `holdsMaster: true` write is refused for naming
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
    assert_eq!(opened.version, 1);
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
            Err(ClientError::ServedRecordVersion { served: 1, seen: 2 })
        ),
        "{refused:?}"
    );
    vault.record_seen_reset(&scid).unwrap();
    let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
    assert_eq!(opened.version, 1);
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
        entry("Holder rig", DeviceKind::Server),
        "d2's last write survives the record write over it"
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
        desk: &desk,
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
/// inside the retry) it first writes the desk's entry as holding the master key.
struct EntryLandsBetween<'a> {
    inner: &'a Adapted,
    desk: &'a Custody,
    did: &'a str,
    key_id: &'a str,
    reads: Cell<usize>,
}

#[async_trait(?Send)]
impl ExecutorRpc for EntryLandsBetween<'_> {
    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        if method == "identity.record" {
            let n = self.reads.get() + 1;
            self.reads.set(n);
            if n == 2 {
                record::write(
                    self.desk,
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
            Err(ClientError::ServedRecordVersion { served: 0, seen: 2 })
        ),
        "a missing record after version 2 was read: {refused:?}"
    );
    // A reset says the caller means it: then "no record" is an answer again.
    vault.record_seen_reset(&scid).unwrap();
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());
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
        sealed: &str,
    ) -> Result<inbox::InboxPayload, ad4m_identity_client::EncOpenError<inbox::InboxError>> {
        if self.locked.get() {
            return Err(ad4m_identity_client::EncOpenError::Unavailable(
                "locked".into(),
            ));
        }
        self.key.open(address, sealed)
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

/// `create` writes no record. The first write lists the executor's own device beside what it
/// changes: a link does not leave it out.
#[tokio::test]
async fn the_first_record_write_lists_the_executors_device() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let b = custody(&store, 2);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 61).await;
    assert_eq!(record::read(&a, &vault, &did).await.unwrap(), None);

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
        let did = create(&a, &vault, entropy).await;
        record::write(&a, &vault, &did, std::slice::from_ref(&change), &OsRandom)
            .await
            .unwrap();
        let opened = record::read(&a, &vault, &did).await.unwrap().unwrap();
        assert_eq!(opened.record.devices["d1"].name, "Laptop", "{change:?}");
    }

    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 64).await;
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
    let written = record::write(&a, &vault, &did, &[], &OsRandom).await;
    assert!(is_stale_attestation(&written), "{written:?}");
    assert_eq!(a.fake().record_puts.get(), 0);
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

/// Forwards to the executor `inner` and changes its answer to `identity.recordPut`: `rewrite`
/// gets the answer and the envelope as the store holds it.
struct RewrittenPut<'a> {
    inner: &'a Adapted,
    rewrite: &'a dyn Fn(&mut Value, &record_core::SealedRecord),
}

#[async_trait(?Send)]
impl ExecutorRpc for RewrittenPut<'_> {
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
/// now, and raises the marks to that seq. A rotation leaves the readers as they are, so the
/// store takes the write.
#[tokio::test]
async fn a_write_the_log_grew_under_is_proven_against_the_new_log() {
    let store = TestStore::new();
    let a = custody(&store, 1);
    let vault = MemoryVault::new();
    let did = create(&a, &vault, 66).await;
    let chain = ad4m_identity_core::fold(&a.events(&did).await.unwrap()).unwrap();
    let seed = words::seed(&words::from_entropy(&[66; 16]));
    let rotate = ad4m_identity_core::build::rotate(
        &chain,
        &words::master_key(&seed, 1).unwrap(),
        &words::next_commitment(&seed, 1).unwrap().1,
        Some(words::next_commitment(&seed, 2).unwrap().0),
        &[],
    )
    .unwrap();
    let host = ViaExecutor::new(PublishBeforePut {
        a: &a,
        event: RefCell::new(Some(rotate)),
    });

    let version = record::write(&host, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
    let seen = vault.record_seen(chain.id()).unwrap();
    assert_eq!((seen.version, seen.seq), (version, chain.head().seq + 1));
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
    assert_eq!(linked.record.unwrap(), 1);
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
    // The write reads the log, then the store key from the log again after it seals.
    let reads = Cell::new(0);
    let slow = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|method| {
            if method == "identity.log" {
                reads.set(reads.get() + 1);
                if reads.get() == 2 {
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
    assert_eq!(reads.get(), 2);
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
    assert_eq!(opened.version, 1);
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

/// An executor that answers something else than an object where a secret belongs is a bad
/// answer, not a panic.
#[tokio::test]
async fn a_secret_answered_without_its_object_is_a_bad_answer() {
    let (a, _b, _c, vault, did) = three_executors().await;
    let odd = ViaExecutor::new(Meanwhile {
        inner: a.rpc(),
        before: Box::new(|_| {}),
        after: Box::new(|method, answer| {
            if method == "identity.unwrapRecordKey" {
                *answer = json!("not an object");
            }
        }),
    });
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
/// and the acknowledgement leaves) is only acknowledged by the next take, with no second write;
/// one the store deleted before its answer was lost is gone.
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
        assert_eq!(desk.fake().record_puts.get(), writes);
        match deleted {
            true => assert!(again.is_none(), "{again:?}"),
            false => {
                let again = again.expect("the message stayed");
                assert_eq!(again.record.unwrap(), opened.version);
                assert!(matches!(again.ack, Some(Ok(()))), "{:?}", again.ack);
                assert!(take_master(&desk, &desk_vault, &OsRandom)
                    .await
                    .unwrap()
                    .is_none());
            }
        }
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
    assert!(record::read(&a, &vault, &did).await.unwrap().is_none());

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
