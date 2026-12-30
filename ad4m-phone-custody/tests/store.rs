//! The phone against a real identity store, its router in process: the phone's `DeviceKeys`
//! and `PhoneIdentity` over a blocking transport, a computer (`ViaStore` with its master key in
//! a `MemoryVault`) on the other side.
//!
//! The phone's calls block, as they do on Android's background thread; the computer's flows run
//! on the test's runtime between them.

use std::cell::Cell;
use std::future::Future;
use std::sync::atomic::{AtomicBool, AtomicU16, AtomicUsize, Ordering};
use std::sync::mpsc::{self, channel, Sender};
use std::sync::{Arc, Mutex};
use std::task::Poll;

use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::flows::link::LinkFlow;
use ad4m_identity_client::flows::master::{send_master, take_master};
use ad4m_identity_client::flows::requests::{answer, ask_confirm_revoke, ask_for_master};
use ad4m_identity_client::flows::rotate::rotate;
use ad4m_identity_client::record;
use ad4m_identity_client::{
    ClientError, ExecutorRpc, HttpClient, HttpError, HttpRequest, HttpResponse, KeyCalls,
    MemoryVault, OsRandom, RpcError, SoftEncKey, StoreEndpoint, SystemClock, Vault, ViaExecutor,
    ViaStore,
};
use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::record::{own_fact, DeviceEntry, DeviceKind, HoldsMaster, Place};
use ad4m_identity_core::words;
use ad4m_phone_custody::{
    ClaimProgress, DeviceKeys, Header, IdentitySteps, LinkStep, MasterSealError, MasterSealer,
    PhoneIdentity, PhoneInput, PhoneKeyError, PhoneScreen, RestoreDeviceView, SealError, Sealer,
    StoreConfig, StoreReply, StoreRequest, StoreTransport, TransportError,
};
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request;
use axum::Router;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::{router, system_clock, Settings, Store, StoreKey};
use serde_json::{json, Value};
use tokio::runtime::Runtime;
use tower::ServiceExt;

const STORE_URL: &str = "http://store.test";
const STORE_SECRET: [u8; 32] = [7; 32];

// ─── the store ──────────────────────────────────────────────────────────────────────────

struct World {
    rt: Arc<Runtime>,
    router: Router,
    _dir: tempfile::TempDir,
}

fn world() -> World {
    let dir = tempfile::tempdir().unwrap();
    let db = Db::open(dir.path().join("store.sqlite")).unwrap();
    let store = Store::new(
        db,
        StoreKey::from_secret(STORE_SECRET),
        system_clock(),
        Settings {
            pow_bits: 8,
            identity_burst: 100,
            ..Settings::default()
        },
    );
    World {
        rt: Arc::new(
            tokio::runtime::Builder::new_multi_thread()
                .worker_threads(2)
                .enable_all()
                .build()
                .unwrap(),
        ),
        router: router(store),
        _dir: dir,
    }
}

impl World {
    /// Runs a computer's step to its end.
    fn on<F: Future>(&self, future: F) -> F::Output {
        self.rt.block_on(future)
    }
}

fn store_keys() -> Vec<String> {
    let did = StoreKey::from_secret(STORE_SECRET).did();
    vec![did.strip_prefix("did:key:").unwrap().to_string()]
}

async fn route(router: &Router, request: HttpRequest) -> Result<HttpResponse, HttpError> {
    let mut builder = Request::builder()
        .method(request.method.as_str())
        .uri(request.url.as_str());
    for (name, value) in request.headers {
        builder = builder.header(name, value);
    }
    let response = router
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

/// The computer's `HttpClient`.
struct RouterHttp(Router);

#[async_trait(?Send)]
impl HttpClient for RouterHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        route(&self.0, request).await
    }
}

/// What a held publish signals when it arrives, and what releases it.
type HeldAppend = (mpsc::Sender<()>, mpsc::Receiver<()>);

/// A pause in the phone's next read, for another device to act in: `reached` says the phone is
/// there, and it goes on once `resume` hears back.
struct Gate {
    reached: mpsc::Sender<()>,
    resume: mpsc::Receiver<()>,
}

/// The phone's transport: blocking, as the app's is. `offline` answers no request;
/// `refuse_publish` answers no publish of a log's events, as a connection lost at that moment.
/// `refuse_publish_after` answers none once that many publishes went out (the store refusing the
/// second of a rotation and its revoke). `appends` keeps the body of each publish that went out.
/// `inbox_down` answers a put into a device's inbox as a store that is busy. An armed `gate`
/// closes once, after the phone next reads its inbox or, if it does not, before it next writes
/// the private record.
struct PhoneHttp {
    rt: Arc<Runtime>,
    router: Router,
    offline: AtomicBool,
    refuse_publish: AtomicBool,
    refuse_publish_after: AtomicUsize,
    inbox_down: AtomicBool,
    /// The next publish says it arrived and waits to be released: a publish in flight.
    hold_append: Mutex<Option<HeldAppend>>,
    /// A scid whose log the store answers as busy (503); every other request is served.
    down_log: Mutex<Option<String>>,
    sent: AtomicUsize,
    appends: Mutex<Vec<Value>>,
    /// A status the store answers every publish with (0: none), as a store that refuses the log.
    refuse_with: AtomicU16,
    /// How many publishes were asked of the store, answered or not.
    append_tries: AtomicUsize,
    /// A directory made when a publish is next refused here: a disk that fails from then on.
    block_at_refusal: Mutex<Option<std::path::PathBuf>>,
    /// The next publish reaches the store, and its answer is lost on the way back.
    lose_answer: AtomicBool,
    gate: Mutex<Option<Gate>>,
}

impl PhoneHttp {
    fn pass_gate(&self) {
        let gate = self.gate.lock().unwrap().take();
        if let Some(gate) = gate {
            gate.reached.send(()).unwrap();
            gate.resume.recv().unwrap();
        }
    }
}

impl StoreTransport for PhoneHttp {
    fn send(&self, request: StoreRequest) -> Result<StoreReply, TransportError> {
        if self.offline.load(Ordering::SeqCst) {
            return Err(TransportError::Failed {
                reason: "Unable to resolve host \"store.test\"".into(),
            });
        }
        if let Some(scid) = self.down_log.lock().unwrap().as_deref() {
            if request.url.contains(scid) {
                return Ok(StoreReply {
                    status: 503,
                    headers: Vec::new(),
                    body: Vec::new(),
                });
            }
        }
        let append = request.method == "POST" && request.url.ends_with("/events");
        if append {
            self.append_tries.fetch_add(1, Ordering::SeqCst);
            let held = self.hold_append.lock().unwrap().take();
            if let Some((entered, released)) = held {
                entered.send(()).unwrap();
                let _ = released.recv();
            }
            let status = self.refuse_with.load(Ordering::SeqCst);
            if status != 0 {
                return Ok(StoreReply {
                    status,
                    headers: vec![Header {
                        name: "content-type".into(),
                        value: "application/json".into(),
                    }],
                    body: br#"{"error":"malformed events"}"#.to_vec(),
                });
            }
        }
        let refused = self.refuse_publish.load(Ordering::SeqCst)
            || self.appends.lock().unwrap().len()
                >= self.refuse_publish_after.load(Ordering::SeqCst);
        if append && refused {
            if let Some(blocker) = self.block_at_refusal.lock().unwrap().take() {
                std::fs::create_dir(blocker).unwrap();
            }
            return Err(TransportError::Failed {
                reason: "Software caused connection abort".into(),
            });
        }
        if append {
            self.appends
                .lock()
                .unwrap()
                .push(serde_json::from_slice(&request.body).unwrap_or(Value::Null));
        }
        self.sent.fetch_add(1, Ordering::SeqCst);
        if self.inbox_down.load(Ordering::SeqCst)
            && request.method == "PUT"
            && request.url.contains("/v1/inbox/")
        {
            return Ok(StoreReply {
                status: 503,
                headers: Vec::new(),
                body: Vec::new(),
            });
        }
        let reads_inbox = request.method == "GET" && request.url.contains("/v1/inbox/");
        if request.method == "PUT" && request.url.contains("/v1/private/") {
            self.pass_gate();
        }
        let request = HttpRequest {
            method: request.method,
            url: request.url,
            headers: request
                .headers
                .into_iter()
                .map(|h| (h.name, h.value))
                .collect(),
            body: request.body,
        };
        let reply = self
            .rt
            .block_on(route(&self.router, request))
            .map_err(|e| TransportError::Failed { reason: e.0 })?;
        if append && self.lose_answer.swap(false, Ordering::SeqCst) {
            return Err(TransportError::Failed {
                reason: "Software caused connection abort".into(),
            });
        }
        if reads_inbox {
            self.pass_gate();
        }
        Ok(StoreReply {
            status: reply.status,
            headers: reply
                .headers
                .into_iter()
                .map(|(name, value)| Header { name, value })
                .collect(),
            body: reply.body,
        })
    }
}

// ─── the phone's key stores ─────────────────────────────────────────────────────────────

/// The device-key sealer (no user auth): the label, then the bytes XORed. `refuse_enc` answers
/// an open of the enc seed as a Keystore that errors (the device key still opens, so the phone
/// reaches the store and the error is the inbox message's).
#[derive(Default)]
struct DeviceSealer {
    refuse_enc: AtomicBool,
    /// Told of the next open of the device key.
    sign_opened: Mutex<Option<Sender<()>>>,
}

impl Sealer for DeviceSealer {
    fn seal(&self, label: String, plaintext: Vec<u8>) -> Result<Vec<u8>, SealError> {
        let mut out = label.into_bytes();
        out.push(0);
        out.extend(plaintext.iter().map(|b| b ^ 0x5a));
        Ok(out)
    }
    fn open(&self, label: String, sealed: Vec<u8>) -> Result<Vec<u8>, SealError> {
        if label == ad4m_phone_custody::SIGN_LABEL {
            if let Some(opened) = self.sign_opened.lock().unwrap().take() {
                let _ = opened.send(());
            }
        }
        if self.refuse_enc.load(Ordering::SeqCst) && label == ad4m_phone_custody::ENC_LABEL {
            return Err(SealError::Failed {
                reason: "android.security.KeyStoreException: system error".into(),
            });
        }
        let mut prefix = label.into_bytes();
        prefix.push(0);
        let body = sealed
            .strip_prefix(prefix.as_slice())
            .ok_or_else(|| SealError::Failed {
                reason: "sealed under another label".into(),
            })?;
        Ok(body.iter().map(|b| b ^ 0x5a).collect())
    }
    fn wipe(&self) {}
}

/// What the master sealer does at its next prompt.
#[derive(Clone, Copy, PartialEq)]
enum Finger {
    Touch,
    Cancel,
    Invalidated,
}

/// The master-key sealer: a biometric prompt per use, counted with the sentence it showed.
struct MasterKeystore {
    protection: Mutex<String>,
    finger: Mutex<Finger>,
    /// Fingers for the prompts to come, in order, before `finger` answers again.
    script: Mutex<std::collections::VecDeque<Finger>>,
    prompts: Mutex<Vec<String>>,
    opened: Mutex<Vec<String>>,
}

impl MasterKeystore {
    fn new(protection: &str) -> Arc<Self> {
        Arc::new(MasterKeystore {
            protection: Mutex::new(protection.into()),
            finger: Mutex::new(Finger::Touch),
            script: Mutex::new(std::collections::VecDeque::new()),
            prompts: Mutex::new(Vec::new()),
            opened: Mutex::new(Vec::new()),
        })
    }
    fn prompts(&self) -> Vec<String> {
        self.prompts.lock().unwrap().clone()
    }
    fn next(&self, finger: Finger) {
        *self.finger.lock().unwrap() = finger;
    }
    /// The fingers of the next prompts, one each, in order.
    fn script(&self, fingers: &[Finger]) {
        self.script.lock().unwrap().extend(fingers);
    }
    fn prompt(&self, prompt: String) -> Result<(), MasterSealError> {
        self.prompts.lock().unwrap().push(prompt);
        let scripted = self.script.lock().unwrap().pop_front();
        match scripted.unwrap_or(*self.finger.lock().unwrap()) {
            Finger::Touch => Ok(()),
            Finger::Cancel => Err(MasterSealError::Cancelled),
            Finger::Invalidated => Err(MasterSealError::Invalidated),
        }
    }
}

impl MasterSealer for MasterKeystore {
    fn protection(&self) -> String {
        self.protection.lock().unwrap().clone()
    }
    fn seal(
        &self,
        label: String,
        plaintext: Vec<u8>,
        prompt: String,
    ) -> Result<Vec<u8>, MasterSealError> {
        self.prompt(prompt)?;
        let mut out = label.into_bytes();
        out.push(0);
        out.extend(plaintext.iter().map(|b| b ^ 0xa5));
        Ok(out)
    }
    fn open(
        &self,
        label: String,
        sealed: Vec<u8>,
        prompt: String,
    ) -> Result<Vec<u8>, MasterSealError> {
        self.prompt(prompt)?;
        let mut prefix = label.clone().into_bytes();
        prefix.push(0);
        let body =
            sealed
                .strip_prefix(prefix.as_slice())
                .ok_or_else(|| MasterSealError::Failed {
                    reason: "sealed under another label".into(),
                })?;
        self.opened.lock().unwrap().push(label);
        Ok(body.iter().map(|b| b ^ 0xa5).collect())
    }
    fn wipe(&self) {}
}

// ─── the phone ──────────────────────────────────────────────────────────────────────────

struct Phone {
    dir: tempfile::TempDir,
    keys: Arc<DeviceKeys>,
    sealer: Arc<DeviceSealer>,
    http: Arc<PhoneHttp>,
    master: Arc<MasterKeystore>,
    identity: Arc<PhoneIdentity>,
}

fn phone(world: &World, protection: &str) -> Phone {
    let dir = tempfile::tempdir().unwrap();
    let sealer = Arc::new(DeviceSealer::default());
    let keys = DeviceKeys::open(dir.path().to_string_lossy().into(), sealer.clone()).unwrap();
    keys.create().unwrap();
    let http = Arc::new(PhoneHttp {
        rt: world.rt.clone(),
        router: world.router.clone(),
        offline: AtomicBool::new(false),
        refuse_publish: AtomicBool::new(false),
        refuse_publish_after: AtomicUsize::new(usize::MAX),
        inbox_down: AtomicBool::new(false),
        hold_append: Mutex::new(None),
        down_log: Mutex::new(None),
        sent: AtomicUsize::new(0),
        appends: Mutex::new(Vec::new()),
        refuse_with: AtomicU16::new(0),
        append_tries: AtomicUsize::new(0),
        block_at_refusal: Mutex::new(None),
        lose_answer: AtomicBool::new(false),
        gate: Mutex::new(None),
    });
    let master = MasterKeystore::new(protection);
    let identity = open_identity(&keys, &http, &master);
    Phone {
        dir,
        keys,
        sealer,
        http,
        master,
        identity,
    }
}

fn open_identity(
    keys: &Arc<DeviceKeys>,
    http: &Arc<PhoneHttp>,
    master: &Arc<MasterKeystore>,
) -> Arc<PhoneIdentity> {
    PhoneIdentity::new(
        keys.clone(),
        http.clone(),
        master.clone(),
        StoreConfig {
            url: STORE_URL.into(),
            keys: store_keys(),
        },
    )
    .unwrap()
}

impl Phone {
    /// The phone's 2a join: the claim posted, then its state read once the holder confirmed.
    fn claim(&self, offer_link: &str) -> ad4m_phone_custody::PreparedClaim {
        let prepared = self
            .keys
            .prepare_claim(offer_link.into(), Some("Pixel 8".into()))
            .unwrap();
        let reply = self.post(&prepared.claim_url, prepared.body.as_bytes().to_vec());
        let progress = self
            .keys
            .claim_answer(
                prepared.offer_id.clone(),
                reply.status,
                String::from_utf8(reply.body).unwrap(),
            )
            .unwrap();
        assert!(
            matches!(progress, ClaimProgress::Waiting { .. }),
            "{progress:?}"
        );
        prepared
    }

    fn joined(&self, prepared: &ad4m_phone_custody::PreparedClaim) {
        let reply = self.get(&prepared.state_url);
        let progress = self
            .keys
            .claim_answer(
                prepared.offer_id.clone(),
                reply.status,
                String::from_utf8(reply.body).unwrap(),
            )
            .unwrap();
        assert!(
            matches!(progress, ClaimProgress::Joined { .. }),
            "{progress:?}"
        );
    }

    fn post(&self, url: &str, body: Vec<u8>) -> StoreReply {
        self.http
            .send(StoreRequest {
                method: "POST".into(),
                url: url.into(),
                headers: vec![Header {
                    name: "content-type".into(),
                    value: "application/json".into(),
                }],
                body,
            })
            .unwrap()
    }

    fn get(&self, url: &str) -> StoreReply {
        self.http
            .send(StoreRequest {
                method: "GET".into(),
                url: url.into(),
                headers: Vec::new(),
                body: Vec::new(),
            })
            .unwrap()
    }
}

// ─── the computer ───────────────────────────────────────────────────────────────────────

struct Computer {
    exec: ViaExecutor<ViaStore>,
    vault: MemoryVault,
}

fn computer(world: &World, seed: u8) -> Computer {
    computer_claiming(world, seed, true)
}

/// [`computer`] whose claims say `can_keep_master`.
fn computer_claiming(world: &World, seed: u8, can_keep_master: bool) -> Computer {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    Computer {
        exec: ViaExecutor::new(
            ViaStore::new(
                Box::new(RouterHttp(world.router.clone())),
                Box::new(key),
                Box::new(enc),
                Box::new(SystemClock),
                Box::new(OsRandom),
                StoreEndpoint {
                    url: STORE_URL.into(),
                    keys: store_keys(),
                },
                None,
            )
            .with_can_keep_master(can_keep_master),
        ),
        vault: MemoryVault::new(),
    }
}

fn entry(name: &str, kind: DeviceKind) -> DeviceEntry {
    DeviceEntry {
        name: name.into(),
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

/// A new identity on `computer`, its master #0 in the computer's vault.
fn create(world: &World, computer: &Computer, entropy: u8) -> String {
    let (mut flow, screen) = CreateFlow::from_words(words::from_entropy(&[entropy; 16]));
    let CreateScreen::ShowWords(secret) = screen else {
        panic!("expected the words");
    };
    let list = secret.expose().clone();
    let CreateScreen::ConfirmWords { positions } = flow.words_written(&OsRandom).unwrap() else {
        panic!("expected the confirm screen");
    };
    flow.confirm([&list[positions[0] - 1], &list[positions[1] - 1]])
        .unwrap();
    world
        .on(flow.finish(
            &computer.exec,
            &computer.vault,
            entry("Laptop", DeviceKind::DesktopApp),
            &SystemClock,
            &OsRandom,
        ))
        .unwrap()
        .did
}

fn scid(did: &str) -> String {
    ad4m_identity_core::scid_of(did).unwrap().to_string()
}

/// The phone joins `did` through the computer's offer, scanned; with `keep` the computer sends
/// it the master key.
fn join(world: &World, computer: &Computer, phone: &Phone, did: &str, keep: bool) {
    let flow = world
        .on(LinkFlow::open(
            &computer.exec,
            &computer.vault,
            did,
            OfferKind::Device,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();
    let prepared = phone.claim(&flow.link());
    let claimed = world.on(flow.wait_for_claim()).unwrap();
    assert_eq!(claimed.match_code, prepared.match_code);
    assert!(
        claimed.can_keep_master,
        "the phone's claim offers to keep the master key"
    );
    assert!(flow.may_keep(&claimed));
    world
        .on(flow.confirm(&claimed, entry("Pixel 8", DeviceKind::PhoneApp), keep))
        .unwrap();
    phone.joined(&prepared);
}

// ─── the tests ──────────────────────────────────────────────────────────────────────────

// The phone joins by the computer's offer, the computer sends it the master key, and the phone
// takes it: one prompt to seal it, kept under its identity and index, the inbox message
// acknowledged, and the record saying the phone holds master #0.
#[test]
fn the_phone_takes_the_master_key_the_computer_sent_it() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 42);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);

    let status = phone.identity.status().unwrap();
    assert_eq!(status.did, did);
    assert_eq!(status.key_id.as_deref(), Some("d2"));
    assert_eq!(status.master_index, None);
    assert_eq!(status.protection, "strongbox");
    // The phone sees the key waiting without a prompt, and seeing it leaves it there.
    assert!(phone.identity.master_waiting().unwrap());
    assert!(phone.identity.master_waiting().unwrap());
    assert!(
        !phone.identity.record_owed().unwrap(),
        "a key in the inbox is waiting, not an owed mark"
    );
    assert!(phone.master.prompts().is_empty());

    let taken = phone
        .identity
        .take_master(false)
        .unwrap()
        .expect("a master key waits");
    assert_eq!(taken.did, did);
    assert_eq!(taken.index, 0);
    assert_eq!(taken.note, None);
    assert_eq!(
        phone.master.prompts(),
        vec!["Confirm it's you to keep the master key on this phone"]
    );
    assert_eq!(phone.identity.status().unwrap().master_index, Some(0));

    // Nothing waits any more: the message was acknowledged.
    assert_eq!(phone.identity.take_master(false).unwrap(), None);
    assert!(!phone.identity.master_waiting().unwrap());
    assert!(!phone.identity.record_owed().unwrap());

    // The record, as the computer reads it, says the phone holds master #0.
    let opened = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.record.devices["d2"].master_index, Some(0));

    // The key file says where the phone joined; the vault file is beside it and holds no seed
    // in the clear.
    let file = std::fs::read_to_string(phone.dir.path().join("master-keys.json")).unwrap();
    let kept: Value = serde_json::from_str(&file).unwrap();
    assert_eq!(kept["kept"][0]["scid"], json!(scid(&did)));
    assert_eq!(kept["kept"][0]["index"], json!(0));
    let keys = std::fs::read_to_string(phone.dir.path().join("device-keys.json")).unwrap();
    assert!(keys.contains("\"store\": \"http://store.test\""), "{keys}");

    // A phone that restarts reads the vault again and names the key without a prompt.
    let reopened = open_identity(&phone.keys, &phone.http, &phone.master);
    assert_eq!(reopened.status().unwrap().master_index, Some(0));
    assert_eq!(phone.master.prompts().len(), 1);
}

// A Keystore without secure hardware (an emulator's) keeps no master key until the person
// agrees: the refusal comes before any prompt and leaves the message in the inbox.
#[test]
fn a_software_keystore_keeps_the_master_key_only_once_the_person_agrees() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 43);
    let phone = phone(&world, "software");
    join(&world, &laptop, &phone, &did, true);

    match phone.identity.take_master(false) {
        Err(PhoneKeyError::WeakProtection { protection }) => assert_eq!(protection, "software"),
        other => panic!("expected WeakProtection, got {other:?}"),
    }
    assert!(
        phone.master.prompts().is_empty(),
        "no prompt before the person agrees"
    );
    assert_eq!(phone.identity.status().unwrap().master_index, None);

    let taken = phone
        .identity
        .take_master(true)
        .unwrap()
        .expect("the message stayed");
    assert_eq!(taken.index, 0);
    assert_eq!(phone.master.prompts().len(), 1);
}

// A prompt the person closes, or a Keystore that errors, takes nothing: the master key waits in
// the inbox for the next try.
#[test]
fn a_cancelled_prompt_or_a_keystore_error_leaves_the_master_key_waiting() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 44);
    let phone = phone(&world, "tee");
    join(&world, &laptop, &phone, &did, true);

    phone.master.next(Finger::Cancel);
    assert!(matches!(
        phone.identity.take_master(false),
        Err(PhoneKeyError::Cancelled)
    ));

    // The enc key's Keystore errors: the inbox message does not open, and stays.
    phone.master.next(Finger::Touch);
    phone.sealer.refuse_enc.store(true, Ordering::SeqCst);
    let refused = phone.identity.take_master(false);
    assert!(
        matches!(refused, Err(PhoneKeyError::Unavailable { .. })),
        "{refused:?}"
    );
    phone.sealer.refuse_enc.store(false, Ordering::SeqCst);

    let taken = phone
        .identity
        .take_master(false)
        .unwrap()
        .expect("still waiting");
    assert_eq!(taken.index, 0);
}

// A phone without the master key asks for it; the computer sees the request, answers it, and
// the phone takes the key from its inbox.
#[test]
fn the_phone_asks_for_the_master_key_and_the_computer_answers() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 45);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);
    assert_eq!(phone.identity.take_master(false).unwrap(), None);

    let asked = phone.identity.ask_for_master().unwrap();
    assert_eq!(asked.key_id, "d2");
    assert_eq!(asked.code.len(), 7, "{}", asked.code);

    let requests = world.on(laptop.exec.requests(0)).unwrap();
    let request = requests.iter().find(|r| r.id == asked.request_id).unwrap();
    assert_eq!(request.by, "d2");
    world
        .on(answer(
            &laptop.exec,
            &laptop.vault,
            &did,
            request,
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();

    let taken = phone
        .identity
        .take_master(false)
        .unwrap()
        .expect("the answer");
    assert_eq!(taken.index, 0);
}

// The phone holds the master key and answers another device's `send-master` behind its prompt;
// a biometric enrolled since invalidates the key, which the phone says rather than retrying.
#[test]
fn the_phone_answers_a_request_behind_the_prompt() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 46);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();

    // The laptop forgets its key and asks for one.
    let epoch = laptop.vault.custody_epoch(&scid(&did)).unwrap();
    laptop.vault.forget_master_at(&scid(&did), epoch).unwrap();
    let id = world.on(ask_for_master(&laptop.exec, None)).unwrap();

    let listed = phone.identity.requests().unwrap();
    assert_eq!(listed.len(), 1, "{listed:?}");
    let request = &listed[0];
    assert_eq!(request.id, id);
    assert_eq!(request.kind, "send-master");
    assert_eq!(request.by, "d1");
    assert_eq!(request.device, "Laptop");
    assert_eq!(request.problem, None);
    assert!(request.targets.is_empty() && request.target_keys.is_empty());
    let laptop_sign = ad4m_identity_core::build::Signer::key(&SigningKey::from_bytes(&[1; 32]));
    assert_eq!(
        request.code,
        ad4m_identity_core::link::match_code(&scid(&did), &id, &laptop_sign, None)
    );

    phone.master.next(Finger::Invalidated);
    assert!(matches!(
        phone.identity.answer(id.clone()),
        Err(PhoneKeyError::KeyInvalidated)
    ));
    phone.master.next(Finger::Touch);

    let answered = phone.identity.answer(id).unwrap();
    assert_eq!(answered.kind, "send-master");
    assert_eq!(answered.device, "Laptop");
    assert_eq!(
        phone.master.prompts().last().map(String::as_str),
        Some("Confirm it's you to send the master key")
    );

    let taken = world
        .on(take_master(&laptop.exec, &laptop.vault, &OsRandom))
        .unwrap()
        .expect("the phone's answer");
    assert_eq!(taken.index, 0);
}

/// The computer's executor, cut off once its rotation's publish has landed: the publish answers
/// nothing, so the flow never re-attests the record's recovery key with the new master.
struct CutOffAfterPublish<'a> {
    inner: &'a ViaStore,
    published: Cell<bool>,
}

#[async_trait(?Send)]
impl ExecutorRpc for CutOffAfterPublish<'_> {
    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
        let answer = self.inner.call(method, params).await;
        if method == "identity.publish" {
            self.published.set(true);
            std::future::pending::<()>().await;
        }
        answer
    }

    // The calls that carry a key are the computer's own: no rotation makes one.
    fn keys(&self) -> &dyn KeyCalls {
        self.inner
    }
}

// A rotation lands and its flow is cut off before the record's recovery key is re-attested by the
// new master. The computer sends the phone master #1 while the record is still stale: the phone's
// own record write is refused, so the take signs the mark with the master it just took (a second
// prompt, for the record), which re-attests the recovery key and lists the phone holding #1.
#[test]
fn a_take_while_the_record_waits_for_reattestation_marks_the_phone_with_the_master() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 48);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);

    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: laptop.exec.rpc(),
        published: Cell::new(false),
    });
    let words = words::from_entropy(&[48; 16]);
    let mut rotating = std::pin::pin!(rotate(
        &cut,
        &laptop.vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom
    ));
    world.on(std::future::poll_fn(|cx| {
        match rotating.as_mut().poll(cx) {
            Poll::Ready(rotated) => panic!("the rotation was not cut off: {rotated:?}"),
            Poll::Pending if cut.rpc().published.get() => Poll::Ready(()),
            Poll::Pending => Poll::Pending,
        }
    }));
    let events = world.on(laptop.exec.events(&did)).unwrap();
    let chain = ad4m_identity_core::fold(&events).unwrap();
    assert_eq!(chain.state().masters.len(), 2, "the rotation landed");

    // The laptop keeps #1 and pushes it to the phone; its own record write is refused.
    laptop.vault.promote_master(&scid(&did), 1).unwrap();
    let sent = world
        .on(send_master(
            &laptop.exec,
            &laptop.vault,
            &did,
            "d2",
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();
    assert!(
        matches!(sent.record, Err(ClientError::RecoveryNeedsReattest)),
        "{:?}",
        sent.record
    );

    let taken = phone
        .identity
        .take_master(false)
        .unwrap()
        .expect("master #1 waits");
    assert_eq!(taken.index, 1);
    assert_eq!(taken.note, None, "the mark was completed");
    assert_eq!(
        phone.master.prompts(),
        vec![
            "Confirm it's you to keep the master key on this phone",
            "Confirm it's you to update your devices"
        ]
    );
    assert_eq!(phone.identity.take_master(false).unwrap(), None);

    // The record lists the phone holding #1, its recovery key attested by master #1.
    let opened = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.record.devices["d2"].master_index, Some(1));
    assert_eq!(opened.recovery.unwrap().attestation.key_id, "m1");
}

// The same take, with the record's prompt cancelled: the phone keeps master #1 and owes the
// record its mark. The message stays, so after a restart "Take the master key" is still offered:
// the take keeps the key again, makes the mark (its two prompts, with the person's consent) and
// only then acknowledges the message.
#[test]
fn a_mark_a_cancelled_take_still_owes_is_made_by_a_take_after_a_restart() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 49);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);

    let cut = ViaExecutor::new(CutOffAfterPublish {
        inner: laptop.exec.rpc(),
        published: Cell::new(false),
    });
    let words = words::from_entropy(&[49; 16]);
    let mut rotating = std::pin::pin!(rotate(
        &cut,
        &laptop.vault,
        &did,
        &words,
        &[],
        &SystemClock,
        &OsRandom
    ));
    world.on(std::future::poll_fn(|cx| {
        match rotating.as_mut().poll(cx) {
            Poll::Ready(rotated) => panic!("the rotation was not cut off: {rotated:?}"),
            Poll::Pending if cut.rpc().published.get() => Poll::Ready(()),
            Poll::Pending => Poll::Pending,
        }
    }));
    laptop.vault.promote_master(&scid(&did), 1).unwrap();
    world
        .on(send_master(
            &laptop.exec,
            &laptop.vault,
            &did,
            "d2",
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();

    // The seal is touched, the record's prompt is cancelled.
    phone.master.script(&[Finger::Touch, Finger::Cancel]);
    let taken = phone
        .identity
        .take_master(false)
        .unwrap()
        .expect("master #1 waits");
    assert_eq!(taken.index, 1);
    assert!(taken.note.is_some(), "the mark was not made");
    assert_eq!(phone.master.prompts().len(), 2);
    let opened = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    assert_ne!(opened.record.devices["d2"].master_index, Some(1));

    // A restart: the message waits and the mark is still owed; the take makes it.
    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);
    assert!(
        restarted.master_waiting().unwrap(),
        "the message still waits"
    );
    assert!(
        restarted.record_owed().unwrap(),
        "the kept key's mark is owed too: the two facts are apart, and an app shows the waiting key"
    );
    let repaired = restarted
        .take_master(false)
        .unwrap()
        .expect("the owed mark is made");
    assert_eq!(repaired.index, 1);
    assert_eq!(repaired.note, None, "the mark was made");
    assert_eq!(
        phone.master.prompts()[2..],
        [
            "Confirm it's you to keep the master key on this phone".to_string(),
            "Confirm it's you to update your devices".to_string()
        ]
    );
    assert!(!restarted.master_waiting().unwrap());
    assert!(!restarted.record_owed().unwrap());
    assert_eq!(restarted.take_master(false).unwrap(), None);

    let opened = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    assert_eq!(opened.record.devices["d2"].holds_master, HoldsMaster::Yes);
    assert_eq!(opened.record.devices["d2"].master_index, Some(1));
    assert_eq!(opened.recovery.unwrap().attestation.key_id, "m1");
}

// A revoke request lists the keys it names by id, beside the names the record gives them: the ids
// say which keys go.
#[test]
fn a_revoke_request_names_its_keys_by_id() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 47);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);

    let id = world
        .on(ask_confirm_revoke(
            &laptop.exec,
            &did,
            &["d1".to_string()],
            false,
            None,
        ))
        .unwrap();
    let listed = phone.identity.requests().unwrap();
    let request = listed.iter().find(|r| r.id == id).expect("the request");
    assert_eq!(request.kind, "confirm-revoke");
    assert_eq!(request.target_keys, vec!["d1".to_string()]);
    assert_eq!(request.targets, vec!["Laptop".to_string()]);
    assert!(!request.rotate);
}

// The phone scans a new computer's device code: the ticket lands in the computer's pre-join
// inbox, the computer claims it, both show the same code, and the phone adds it and sends it the
// master key.
#[test]
fn the_phone_adds_a_device_by_its_code() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 47);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();

    let desktop = computer(&world, 5);
    let prepared = world
        .on(desktop.exec.rpc().call("identity.prepareDevice", json!({})))
        .unwrap();
    let code = prepared["device"].as_str().unwrap().to_string();
    assert!(code.starts_with("coasys:device:1:"));

    let link = phone.identity.scan_device(code).unwrap();
    assert!(!link.ended());
    assert!(matches!(link.next().unwrap(), LinkStep::TicketSent { .. }));

    let inbox = world
        .on(desktop.exec.rpc().call("identity.inbox", json!({})))
        .unwrap();
    let ticket = &inbox.as_array().unwrap()[0];
    assert_eq!(ticket["kind"], json!("offer-ticket"));

    let LinkStep::Claimed {
        code,
        can_keep_master,
        ..
    } = link.next().unwrap()
    else {
        panic!("expected the claim");
    };
    assert_eq!(code, ticket["matchCode"].as_str().unwrap());
    assert!(can_keep_master);

    link.confirm(Some("Desktop".into()), true).unwrap();
    let LinkStep::Linked {
        key_id,
        master_sent,
        note,
        ..
    } = link.next().unwrap()
    else {
        panic!("expected the link");
    };
    assert_eq!(key_id, "d3");
    assert!(master_sent);
    assert_eq!(note, None);
    assert!(matches!(link.next(), Err(PhoneKeyError::Ended { .. })));
    // The link's thread is over: the app can drop the handle without polling `next` again.
    assert!(link.ended());

    // The computer binds the identity only once its person accepts the claim.
    let offer_id = ticket["offerId"].as_str().unwrap();
    let status = || {
        world
            .on(desktop
                .exec
                .rpc()
                .call("identity.joinStatus", json!({ "offerId": offer_id })))
            .unwrap()
    };
    assert_eq!(status()["state"], json!("awaiting-accept"));
    world.on(desktop.exec.accept_join(offer_id)).unwrap();
    assert_eq!(status()["state"], json!("spent"));

    let taken = world
        .on(take_master(&desktop.exec, &desktop.vault, &OsRandom))
        .unwrap()
        .expect("the phone sent the master key");
    assert_eq!(taken.did, did);

    // The devices, from the log and the record.
    let devices = phone.identity.devices().unwrap();
    let names: Vec<_> = devices
        .iter()
        .map(|d| (d.key_id.as_str(), d.name.as_str()))
        .collect();
    assert_eq!(
        names,
        vec![("d1", "Laptop"), ("d2", "Pixel 8"), ("d3", "Desktop")]
    );
    let me = devices.iter().find(|d| d.this_device).unwrap();
    assert_eq!(me.key_id, "d2");
    assert_eq!(me.holds_master, "yes");
    assert_eq!(me.master_index, Some(0));
    assert!(me.may_keep_master);
}

// A browser's device string says it is a browser's. The phone that scans it, as a link or bare,
// marks the key in the log and lists the device as a browser. It offers no master key and sends none.
#[test]
fn the_phone_adds_a_browser_from_its_string_and_lists_it_as_one() {
    for bare in [false, true] {
        add_a_browser(bare);
    }
}

fn add_a_browser(bare: bool) {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 48);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();

    let browser = computer_claiming(&world, 5, false);
    let prepared = world
        .on(browser.exec.rpc().call("identity.prepareDevice", json!({})))
        .unwrap();
    use ad4m_identity_core::link::{DeviceString, ShownBy};
    let mut string = DeviceString::parse(prepared["device"].as_str().unwrap()).unwrap();
    // An app's string is no browser's link.
    assert!(phone.identity.scan_device(string.link()).is_err());
    string.kind = ShownBy::SignIn;
    let shown = if bare { string.encode() } else { string.link() };
    let link = phone.identity.scan_device(shown).unwrap();
    assert!(matches!(link.next().unwrap(), LinkStep::TicketSent { .. }));
    // The browser reads its inbox, which sends the claim.
    world
        .on(browser.exec.rpc().call("identity.inbox", json!({})))
        .unwrap();
    let LinkStep::Claimed {
        can_keep_master,
        browser,
        ..
    } = link.next().unwrap()
    else {
        panic!("expected the claim");
    };
    assert!(!can_keep_master && browser);

    // Asked to keep the master key, it still gets none.
    link.confirm(None, true).unwrap();
    let LinkStep::Linked {
        key_id,
        master_sent,
        ..
    } = link.next().unwrap()
    else {
        panic!("expected the link");
    };
    assert_eq!(key_id, "d3");
    assert!(!master_sent);

    let devices = phone.identity.devices().unwrap();
    let added = devices.iter().find(|d| d.key_id == "d3").unwrap();
    assert_eq!(added.kind.as_deref(), Some("browser"));
    assert_eq!(added.name, "Browser");
    assert_eq!(added.holds_master, "no");

    // The record, which any device writes, calls it a phone app: the log's mark decides.
    let mut entry = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap()
        .record
        .devices["d3"]
        .clone();
    entry.kind = DeviceKind::PhoneApp;
    let change = record::Change::Describe {
        key_id: "d3".into(),
        entry,
    };
    world
        .on(record::write(
            &laptop.exec,
            &laptop.vault,
            &did,
            &[change],
            &OsRandom,
        ))
        .unwrap();
    let devices = phone.identity.devices().unwrap();
    let added = devices.iter().find(|d| d.key_id == "d3").unwrap();
    assert_eq!(added.kind.as_deref(), Some("browser"));
}

// The store takes no inbox message while the phone adds a computer, so the master key push stays
// on the retry list. The next flow the person confirms on the phone sends it, behind a prompt of
// its own; a read of the phone's screens sends nothing and asks nothing.
#[test]
fn a_master_key_push_that_failed_goes_after_the_next_confirmed_flow() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 55);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();

    let desktop = computer(&world, 5);
    let prepared = world
        .on(desktop.exec.rpc().call("identity.prepareDevice", json!({})))
        .unwrap();
    let code = prepared["device"].as_str().unwrap().to_string();
    let link = phone.identity.scan_device(code).unwrap();
    assert!(matches!(link.next().unwrap(), LinkStep::TicketSent { .. }));
    let inbox = world
        .on(desktop.exec.rpc().call("identity.inbox", json!({})))
        .unwrap();
    let offer_id = inbox[0]["offerId"].as_str().unwrap().to_string();
    assert!(matches!(link.next().unwrap(), LinkStep::Claimed { .. }));
    phone.http.inbox_down.store(true, Ordering::SeqCst);
    link.confirm(Some("Desktop".into()), true).unwrap();
    let LinkStep::Linked {
        master_sent, note, ..
    } = link.next().unwrap()
    else {
        panic!("expected the link");
    };
    assert!(!master_sent);
    assert!(note.is_some());
    phone.http.inbox_down.store(false, Ordering::SeqCst);
    world.on(desktop.exec.accept_join(&offer_id)).unwrap();

    // Reads raise no prompt and send nothing.
    let prompts = phone.master.prompts().len();
    phone.identity.devices().unwrap();
    phone.identity.requests().unwrap();
    assert!(!phone.identity.master_waiting().unwrap());
    assert_eq!(phone.identity.take_master(false).unwrap(), None);
    assert_eq!(phone.master.prompts().len(), prompts);
    assert!(world
        .on(take_master(&desktop.exec, &desktop.vault, &OsRandom))
        .unwrap()
        .is_none());

    phone.identity.revoke(vec!["d1".into()]).unwrap();
    assert_eq!(
        phone.master.prompts().last().map(String::as_str),
        Some("Confirm it's you to send the master key")
    );
    assert_eq!(phone.master.prompts().len(), prompts + 2);
    let taken = world
        .on(take_master(&desktop.exec, &desktop.vault, &OsRandom))
        .unwrap()
        .expect("the push went again");
    assert_eq!(taken.did, did);
}

// A computer that adds the phone through a node offer cannot tell it is a phone (a claim carries
// no kind) and writes it as a server, as WE's desktop does. The phone's first read of its devices
// writes its own entry as a phone app, keeping its name, and every device reads it so after.
#[test]
fn the_phone_writes_itself_as_a_phone_where_it_was_added_as_a_server() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 54);
    let phone = phone(&world, "strongbox");
    let flow = world
        .on(LinkFlow::open(
            &laptop.exec,
            &laptop.vault,
            &did,
            OfferKind::Node,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();
    let prepared = phone.claim(&flow.link());
    let claimed = world.on(flow.wait_for_claim()).unwrap();
    let as_server = DeviceEntry {
        place: Some(Place::Server),
        runs_executor: true,
        ..entry("Pixel 8", DeviceKind::Server)
    };
    world.on(flow.confirm(&claimed, as_server, false)).unwrap();
    phone.joined(&prepared);

    let devices = phone.identity.devices().unwrap();
    let me = devices.iter().find(|d| d.this_device).unwrap();
    assert_eq!(me.kind.as_deref(), Some("phone-app"));
    assert_eq!(me.name, "Pixel 8");
    let laptop_row = devices.iter().find(|d| d.key_id == "d1").unwrap();
    assert_eq!(laptop_row.kind.as_deref(), Some("desktop-app"));

    let opened = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    let written = &opened.record.devices["d2"];
    assert_eq!(written.kind, DeviceKind::PhoneApp);
    assert_eq!(written.place, None);
    assert!(!written.runs_executor);
    assert_eq!(written.name, "Pixel 8");

    // Once it says so, a read writes nothing more.
    let version = opened.version;
    phone.identity.devices().unwrap();
    let again = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    assert_eq!(again.version, version);
}

// The phone's master-key files are lost while its device key survives, with no removal: the next
// read of the devices lists this phone as keeping none, so another device no longer counts it as a
// copy. No prompt; and a tampered file, which still keeps a key, changes nothing.
#[test]
fn a_phone_that_lost_its_master_key_stops_being_listed_as_holding_it() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 55);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();
    let prompts = phone.master.prompts();
    let recorded = || {
        world
            .on(record::read(&laptop.exec, &laptop.vault, &did))
            .unwrap()
            .unwrap()
    };
    assert_eq!(
        recorded().record.devices["d2"].holds_master,
        HoldsMaster::Yes
    );

    // An entry the vault cannot vouch for: which key is unknown, but one is kept.
    let path = phone.dir.path().join("master-keys.json");
    let intact = std::fs::read(&path).unwrap();
    let mut file: serde_json::Value = serde_json::from_slice(&intact).unwrap();
    file["kept"][0]["index"] = 1.into();
    std::fs::write(&path, serde_json::to_vec(&file).unwrap()).unwrap();
    let version = recorded().version;
    phone.identity.devices().unwrap();
    assert_eq!(recorded().version, version);

    // Both of the vault's files gone, as a wiped store leaves them.
    std::fs::remove_file(&path).unwrap();
    std::fs::remove_file(phone.dir.path().join("custody-metadata.json")).unwrap();
    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);
    let devices = restarted.devices().unwrap();
    let me = devices.iter().find(|d| d.this_device).unwrap();
    assert_eq!(me.holds_master, "no");
    assert_eq!(
        recorded().record.devices["d2"].holds_master,
        HoldsMaster::No
    );
    assert_eq!(phone.master.prompts(), prompts);

    // Once it says so, a read writes nothing more.
    let version = recorded().version;
    restarted.devices().unwrap();
    assert_eq!(recorded().version, version);
}

// A master key that reaches the phone's inbox while the device list is being read, after the
// read has looked at the vault: the read un-lists the lost key and takes nothing. No prompt, and
// the key waits for the person's take.
#[test]
fn a_master_key_arriving_during_the_read_of_a_lost_one_is_not_taken() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 57);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();
    let prompts = phone.master.prompts();
    std::fs::remove_file(phone.dir.path().join("master-keys.json")).unwrap();
    std::fs::remove_file(phone.dir.path().join("custody-metadata.json")).unwrap();
    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);

    let (reached, at_gate) = mpsc::channel();
    let (go_on, resume) = mpsc::channel();
    *phone.http.gate.lock().unwrap() = Some(Gate { reached, resume });
    std::thread::scope(|threads| {
        let read = threads.spawn(|| restarted.devices().unwrap());
        at_gate
            .recv_timeout(std::time::Duration::from_secs(60))
            .expect("the read neither looked at the inbox nor wrote the record");
        world
            .on(send_master(
                &laptop.exec,
                &laptop.vault,
                &did,
                "d2",
                &SystemClock,
                &OsRandom,
            ))
            .unwrap();
        go_on.send(()).unwrap();
        read.join().unwrap();
    });

    assert_eq!(phone.master.prompts(), prompts);
    assert_eq!(restarted.status().unwrap().master_index, None);
    assert!(restarted.master_waiting().unwrap());
    assert!(!restarted.record_owed().unwrap());
    let recorded = world
        .on(record::read(&laptop.exec, &laptop.vault, &did))
        .unwrap()
        .unwrap();
    assert_ne!(recorded.record.devices["d2"].holds_master, HoldsMaster::Yes);

    restarted.take_master(false).unwrap().unwrap();
    assert_eq!(phone.master.prompts().len(), prompts.len() + 1);
    assert_eq!(restarted.status().unwrap().master_index, Some(0));
    assert!(!restarted.master_waiting().unwrap());
}

// A `false` written by another device leaves the phone's own fact that it keeps a key beside it,
// so the record still claims one: the read of a wiped phone writes the newer "keeps none" fact.
#[test]
fn a_phone_that_lost_its_master_key_ends_its_own_fact_beside_a_false_mark() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 56);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();
    let prompts = phone.master.prompts();
    world
        .on(record::write(
            &laptop.exec,
            &laptop.vault,
            &did,
            &[record::Change::HoldsMaster {
                key_id: "d2".into(),
                holds: HoldsMaster::No,
            }],
            &OsRandom,
        ))
        .unwrap();
    let recorded = || {
        world
            .on(record::read(&laptop.exec, &laptop.vault, &did))
            .unwrap()
            .unwrap()
    };
    let chain = ad4m_identity_core::fold(&world.on(laptop.exec.events(&did)).unwrap()).unwrap();
    let fact = |entry: &DeviceEntry| {
        let fact = own_fact(&chain, "d2", entry).expect("the phone's own fact");
        (fact.holds_master, fact.n)
    };
    let before = recorded().record.devices["d2"].clone();
    assert_eq!(before.holds_master, HoldsMaster::No);
    let (keeps, n) = fact(&before);
    assert!(keeps);

    std::fs::remove_file(phone.dir.path().join("master-keys.json")).unwrap();
    std::fs::remove_file(phone.dir.path().join("custody-metadata.json")).unwrap();
    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);
    restarted.devices().unwrap();
    let (keeps, newer) = fact(&recorded().record.devices["d2"]);
    assert!(!keeps);
    assert!(newer > n, "{newer} is not above {n}");
    assert_eq!(phone.master.prompts(), prompts);

    // Once it says so, a read writes nothing more.
    let version = recorded().version;
    restarted.devices().unwrap();
    assert_eq!(recorded().version, version);
}

// A link the person cancels while it waits for the claim stops at its next request.
#[test]
fn a_cancelled_link_ends() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 48);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);
    phone.identity.take_master(false).unwrap().unwrap();

    let desktop = computer(&world, 6);
    let prepared = world
        .on(desktop.exec.rpc().call("identity.prepareDevice", json!({})))
        .unwrap();
    let link = phone
        .identity
        .scan_device(prepared["device"].as_str().unwrap().into())
        .unwrap();
    assert!(matches!(link.next().unwrap(), LinkStep::TicketSent { .. }));
    link.cancel();
    assert!(matches!(link.next(), Err(PhoneKeyError::Cancelled)));
    assert!(matches!(
        link.confirm(None, false),
        Err(PhoneKeyError::Ended { .. })
    ));
}

// Devices are renamed in the record; a phone that cannot reach the store says so as
// `Unavailable`, never as a refusal.
#[test]
fn rename_and_offline() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 49);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);

    phone
        .identity
        .rename("d1".into(), "Work laptop".into())
        .unwrap();
    let devices = phone.identity.devices().unwrap();
    assert_eq!(devices[0].name, "Work laptop");
    assert_eq!(devices[1].holds_master, "no");
    assert!(matches!(
        phone.identity.rename("d1".into(), "  ".into()),
        Err(PhoneKeyError::Invalid { .. })
    ));

    phone.http.offline.store(true, Ordering::SeqCst);
    let offline = phone.identity.status();
    assert!(
        matches!(offline, Err(PhoneKeyError::Unavailable { .. })),
        "{offline:?}"
    );
    assert!(matches!(
        phone.identity.take_master(false),
        Err(PhoneKeyError::Unavailable { .. })
    ));
    assert!(phone.http.sent.load(Ordering::SeqCst) > 0);
}

// A record that is there and cannot be read is an error, not a device list with every name
// gone: here the store serves a version older than the one the phone has already read (its
// high-water mark, kept in `master-keys.json`, persists across a restart).
#[test]
fn a_record_the_phone_cannot_read_is_an_error_not_a_list_without_names() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 53);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);

    let devices = phone.identity.devices().unwrap();
    assert_eq!(devices[0].name, "Laptop");

    let path = phone.dir.path().join("master-keys.json");
    let mut kept: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
    let seen = kept["seen"]
        .as_array_mut()
        .expect("the record's mark is kept");
    let mark = seen
        .iter_mut()
        .find(|s| s["scid"] == scid(&did))
        .expect("this identity's mark");
    let version = mark["seen"]["version"].as_u64().expect("a version read");
    mark["seen"]["version"] = json!(version + 5);
    std::fs::write(&path, serde_json::to_vec(&kept).unwrap()).unwrap();

    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);
    let devices = restarted.devices();
    assert!(
        matches!(&devices, Err(e) if format!("{e:?}").contains("record")),
        "{devices:?}"
    );
    let requests = restarted.requests();
    assert!(requests.is_err(), "{requests:?}");
    // The log itself still reads: only the record is refused.
    restarted.status().unwrap();
}

// The head a log was admitted at is kept in `log-checkpoints.json` beside the key file, so a
// restarted phone still refuses a store whose log is behind it.
#[test]
fn a_restarted_phone_refuses_a_log_behind_the_one_it_admitted() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 51);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);
    phone.identity.status().unwrap();

    let path = phone.dir.path().join("log-checkpoints.json");
    let mut kept: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
    let head = kept["logs"][scid(&did)].clone();
    let seq = head["seq"].as_u64().expect("the admitted head's seq");
    assert!(seq >= 1, "{head}");
    assert!(
        head["hash"].as_str().is_some_and(|h| !h.is_empty()),
        "{head}"
    );

    // A restart over the same file reads the log the same: nothing is refused.
    let reopened = open_identity(&phone.keys, &phone.http, &phone.master);
    reopened.status().unwrap();

    // The phone had admitted a later head than the store now serves: the store is behind.
    kept["logs"][scid(&did)] = json!({ "seq": seq + 3, "hash": "a later head" });
    std::fs::write(&path, serde_json::to_vec(&kept).unwrap()).unwrap();
    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);
    let behind = restarted.status();
    assert!(
        matches!(&behind, Err(PhoneKeyError::Refused { reason }) if reason.contains("old copy of your key log") && !reason.contains("store-behind")),
        "{behind:?}"
    );
}

// A checkpoint file the phone cannot read is not "no checkpoint": the read fails closed, and the
// file is left as it was for the person to see.
#[test]
fn a_damaged_checkpoint_file_fails_the_read_closed() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 52);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, false);
    phone.identity.status().unwrap();

    let path = phone.dir.path().join("log-checkpoints.json");
    std::fs::write(&path, b"{not json").unwrap();
    let restarted = open_identity(&phone.keys, &phone.http, &phone.master);
    let closed = restarted.status();
    assert!(closed.is_err(), "{closed:?}");
    // The cause is in the log; the screen says only that the identity service is not answering.
    assert!(
        matches!(&closed, Err(PhoneKeyError::Unavailable { reason }) if !reason.contains("checkpoint")),
        "{closed:?}"
    );
    assert_eq!(std::fs::read(&path).unwrap(), b"{not json");
}

// A device code from another store, or one that expired, is refused before anything is sent.
#[test]
fn a_device_code_of_another_store_is_refused() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 50);
    let phone = phone(&world, "strongbox");
    join(&world, &laptop, &phone, &did, true);

    let other = ad4m_identity_core::link::DeviceString {
        kind: ad4m_identity_core::link::ShownBy::Device,
        sign: ad4m_identity_core::build::Signer::key(&SigningKey::from_bytes(&[9; 32])),
        enc: ad4m_identity_core::x25519_multikey_of(&ad4m_identity_core::X25519Secret::from(
            [9; 32],
        )),
        // 16 zero bytes in base58btc.
        r: "1111111111111111".into(),
        commit: ad4m_identity_core::link::CodeChain::new([9; 32]).commit(),
        exp: 4_000_000_000,
        hint: None,
        store: "https://elsewhere.example".into(),
    };
    let refused = phone.identity.scan_device(other.encode());
    assert!(
        matches!(refused, Err(PhoneKeyError::Refused { .. })),
        "{:?}",
        refused.err()
    );
    assert!(matches!(
        phone.identity.scan_device("coasys:offer:1:nope".into()),
        Err(PhoneKeyError::Invalid { .. })
    ));
}

// ─── make, restore and rotate on the phone ─────────────────────────────────────────────

/// The words a make showed, and the two asked back.
fn answers(words: &[String], positions: &[u32]) -> PhoneInput {
    PhoneInput::ConfirmWords {
        first: words[positions[0] as usize - 1].clone(),
        second: words[positions[1] as usize - 1].clone(),
    }
}

/// A make on `phone` through to its name, the words written and confirmed: the steps (the next
/// answer is the make's end) and the words it showed.
fn made_to_name(phone: &Phone) -> (Arc<IdentitySteps>, Vec<String>) {
    let steps = phone.identity.start_make(false).unwrap();
    let PhoneScreen::ShowWords { words } = steps.next().unwrap() else {
        panic!("a make starts with its words");
    };
    let PhoneScreen::ConfirmWords { positions, .. } = steps.step(PhoneInput::WordsWritten).unwrap()
    else {
        panic!("then asks two of them back");
    };
    assert_eq!(
        steps.step(answers(&words, &positions)).unwrap(),
        PhoneScreen::NameDevice
    );
    (steps, words)
}

/// A new identity made on `phone`: its did and the words.
fn made(phone: &Phone) -> (String, Vec<String>) {
    let (steps, words) = made_to_name(phone);
    let PhoneScreen::IdentityReady { did, .. } = steps
        .step(PhoneInput::NameDevice {
            name: Some("Pixel".into()),
        })
        .unwrap()
    else {
        panic!("the make ends with the identity");
    };
    (did, words)
}

fn spelled(entropy: u8) -> String {
    words::from_entropy(&[entropy; 16])
        .words()
        .iter()
        .map(|w| w.to_string())
        .collect::<Vec<_>>()
        .join(" ")
}

// The phone makes an identity with no computer: 12 new words shown once, two of them asked back
// (a wrong one asked again), the phone named, master #0 kept behind the prompt and the incept
// published straight to the store, with no proof of work. The key file records the identity,
// and the record lists the phone as a phone app holding master #0.
#[test]
fn the_phone_makes_an_identity_from_new_words() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_make(false).unwrap();
    let PhoneScreen::ShowWords { words } = steps.next().unwrap() else {
        panic!("a make starts with its words");
    };
    assert_eq!(words.len(), 12);
    // An input that does not answer the screen leaves the flow where it was.
    assert!(matches!(
        steps.step(PhoneInput::TryAgain),
        Err(PhoneKeyError::WrongInput)
    ));
    let PhoneScreen::ConfirmWords { positions, error } =
        steps.step(PhoneInput::WordsWritten).unwrap()
    else {
        panic!("two words asked back");
    };
    assert_eq!(error, None);
    assert!(positions[0] < positions[1] && positions[1] <= 12);
    let wrong = if words[positions[0] as usize - 1] == "zoo" {
        "abandon"
    } else {
        "zoo"
    };
    let again = steps
        .step(PhoneInput::ConfirmWords {
            first: wrong.into(),
            second: words[positions[1] as usize - 1].clone(),
        })
        .unwrap();
    assert_eq!(
        again,
        PhoneScreen::ConfirmWords {
            positions: positions.clone(),
            error: Some(ad4m_identity_steps::WRONG_CONFIRM.into()),
        }
    );
    // Case and the spaces around a word do not count.
    let first = format!(" {} ", words[positions[0] as usize - 1].to_uppercase());
    let named = steps
        .step(PhoneInput::ConfirmWords {
            first,
            second: words[positions[1] as usize - 1].clone(),
        })
        .unwrap();
    assert_eq!(named, PhoneScreen::NameDevice);
    assert!(
        phone.master.prompts().is_empty(),
        "no prompt before the name"
    );
    let ready = steps
        .step(PhoneInput::NameDevice {
            name: Some(" Pixel ".into()),
        })
        .unwrap();
    let PhoneScreen::IdentityReady { did, key_id, note } = ready else {
        panic!("expected the identity, got {ready:?}");
    };
    assert_eq!(key_id, "d1");
    assert_eq!(note, None);
    assert!(steps.ended(), "ended is set before the last screen is sent");
    assert!(matches!(steps.next(), Err(PhoneKeyError::Ended { .. })));
    assert!(matches!(
        steps.step(PhoneInput::TryAgain),
        Err(PhoneKeyError::Ended { .. })
    ));

    // One prompt: master #0 kept.
    assert_eq!(
        phone.master.prompts(),
        vec!["Confirm it's you to keep the master key on this phone".to_string()]
    );
    // The incept went out with a proof of work at the store's bits (no vouching token), and
    // only the incept.
    let appends = phone.http.appends.lock().unwrap().clone();
    assert_eq!(appends.len(), 1, "{appends:?}");
    assert!(appends[0]["vouch"].is_null(), "{appends:?}");
    assert_eq!(appends[0]["pow"]["bits"], 8, "{appends:?}");
    let proof = ad4m_identity_core::pow::Pow {
        nonce: appends[0]["pow"]["nonce"].as_str().unwrap().to_string(),
        bits: 8,
    };
    let scid = appends[0]["events"][0]["scid"].as_str().unwrap();
    assert!(ad4m_identity_core::pow::check(scid, &proof, 8));
    assert_eq!(appends[0]["events"][0]["seq"], 0);

    let member = phone
        .keys
        .status()
        .identity
        .expect("the key file records it");
    assert_eq!(member.did, did);
    assert_eq!(member.seq, Some(0));
    let status = phone.identity.status().unwrap();
    assert_eq!(status.master_index, Some(0));
    assert_eq!(status.key_id.as_deref(), Some("d1"));
    let devices = phone.identity.devices().unwrap();
    assert_eq!(devices.len(), 1);
    assert_eq!(devices[0].name, "Pixel");
    assert_eq!(devices[0].kind.as_deref(), Some("phone-app"));
    assert_eq!(devices[0].holds_master, "yes");
    assert!(devices[0].this_device);
    assert_eq!(phone.identity.pending_identity().unwrap(), None);

    // A phone in an identity makes no other, and restores none.
    let again = phone.identity.start_make(false).unwrap();
    assert!(matches!(
        again.next(),
        Err(PhoneKeyError::AlreadyJoined { did: d }) if d == did
    ));
    let restore = phone.identity.start_restore(false).unwrap();
    assert!(matches!(
        restore.next(),
        Err(PhoneKeyError::AlreadyJoined { .. })
    ));

    // The words the phone showed are the identity's: a computer restores from them.
    let laptop = computer(&world, 3);
    let flow = world
        .on(ad4m_identity_client::flows::restore::RestoreFlow::start(
            &laptop.exec,
            &laptop.vault,
            &words.join(" "),
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();
    assert_eq!(flow.did(), did);
}

// A key store that is not secure hardware keeps no master key until the person agrees: refused
// before any word is made. A rotation needs an identity.
#[test]
fn a_make_on_a_software_keystore_waits_for_the_person_to_agree() {
    let world = world();
    let phone = phone(&world, "software");
    assert!(matches!(
        phone.identity.start_make(false),
        Err(PhoneKeyError::WeakProtection { protection }) if protection == "software"
    ));
    assert!(matches!(
        phone.identity.start_restore(false),
        Err(PhoneKeyError::WeakProtection { .. })
    ));
    assert!(matches!(
        phone.identity.start_rotate(true),
        Err(PhoneKeyError::NoIdentity)
    ));
    let (did, _) = made_with(&phone, true);
    assert_eq!(phone.identity.status().unwrap().did, did);
}

// The person agreed to weak protection for the make that is running. Another call without that
// answer is refused and changes nothing of it: the make still keeps its master key.
#[test]
fn a_refused_call_does_not_take_back_what_a_running_make_was_allowed() {
    let world = world();
    let phone = phone(&world, "software");
    let steps = phone.identity.start_make(true).unwrap();
    let PhoneScreen::ShowWords { words } = steps.next().unwrap() else {
        panic!("a make starts with its words");
    };
    let refused = phone.identity.start_make(false).map(|_| ());
    assert!(
        matches!(refused, Err(PhoneKeyError::WeakProtection { .. })),
        "{refused:?}"
    );
    let PhoneScreen::ConfirmWords { positions, .. } = steps.step(PhoneInput::WordsWritten).unwrap()
    else {
        panic!("then asks two back");
    };
    steps.step(answers(&words, &positions)).unwrap();
    let ready = steps.step(PhoneInput::NameDevice { name: None }).unwrap();
    assert!(
        matches!(ready, PhoneScreen::IdentityReady { .. }),
        "{ready:?}"
    );
}

// The words of a make the app never read are not handed out once the flow is cancelled.
#[test]
fn words_never_read_are_not_delivered_after_a_cancel() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_make(false).unwrap();
    // Long enough for the flow to have its first screen ready.
    std::thread::sleep(std::time::Duration::from_secs(1));
    steps.cancel();
    wait_ended(&steps);
    let first = steps.next();
    assert!(matches!(first, Err(PhoneKeyError::Cancelled)), "{first:?}");
}

fn made_with(phone: &Phone, allow_weak: bool) -> (String, Vec<String>) {
    let steps = phone.identity.start_make(allow_weak).unwrap();
    let PhoneScreen::ShowWords { words } = steps.next().unwrap() else {
        panic!("a make starts with its words");
    };
    let PhoneScreen::ConfirmWords { positions, .. } = steps.step(PhoneInput::WordsWritten).unwrap()
    else {
        panic!("then asks two back");
    };
    steps.step(answers(&words, &positions)).unwrap();
    let PhoneScreen::IdentityReady { did, .. } =
        steps.step(PhoneInput::NameDevice { name: None }).unwrap()
    else {
        panic!("the make ends with the identity");
    };
    (did, words)
}

// A make whose publish does not land keeps the identity pending: the phone keeps master #0 and
// the incept, says so, and Try again publishes the same identity, not a new one.
#[test]
fn a_make_whose_publish_failed_is_published_on_try_again() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (steps, words) = made_to_name(&phone);
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    let stopped = steps
        .step(PhoneInput::NameDevice {
            name: Some("Pixel".into()),
        })
        .unwrap();
    let PhoneScreen::MakeStopped {
        did: Some(did),
        reason,
        pending: true,
    } = stopped
    else {
        panic!("expected a pending identity, got {stopped:?}");
    };
    assert!(
        reason.starts_with("Couldn't publish your identity"),
        "{reason}"
    );
    // The phrase, not one word: a single word ("phone", "again") can be part of the reason's text.
    assert!(
        !reason.contains(&words.join(" ")),
        "the reason never names the words"
    );
    assert_eq!(
        phone.identity.pending_identity().unwrap(),
        Some(did.clone())
    );
    assert_eq!(
        phone.keys.status().identity,
        None,
        "not recorded before it is published"
    );

    // Still offline: the same screen again.
    assert!(matches!(
        steps.step(PhoneInput::TryAgain).unwrap(),
        PhoneScreen::MakeStopped { pending: true, .. }
    ));
    phone.http.refuse_publish.store(false, Ordering::SeqCst);
    let ready = steps.step(PhoneInput::TryAgain).unwrap();
    assert!(
        matches!(&ready, PhoneScreen::IdentityReady { did: d, .. } if *d == did),
        "{ready:?}"
    );
    // Each try keeps master #0 again before its publish (ad4m's create, so the try that lands
    // proves a custody it installed itself): three tries, three prompts.
    assert_eq!(
        phone.master.prompts().len(),
        3,
        "{:?}",
        phone.master.prompts()
    );
    assert_eq!(phone.keys.status().identity.unwrap().did, did);
    assert_eq!(phone.identity.pending_identity().unwrap(), None);
    assert_eq!(phone.identity.status().unwrap().master_index, Some(0));
}

// A make cancelled after the publish failed leaves the identity pending, with no words held:
// `finish_pending` publishes it with no prompt once the store answers (and says Unavailable
// while it does not), and a make started meanwhile publishes it rather than make another.
#[test]
fn a_pending_identity_is_published_after_the_flow_is_gone() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (steps, _) = made_to_name(&phone);
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    let PhoneScreen::MakeStopped { did: Some(did), .. } =
        steps.step(PhoneInput::NameDevice { name: None }).unwrap()
    else {
        panic!("expected the make stopped");
    };
    steps.cancel();
    assert!(matches!(
        steps.step(PhoneInput::TryAgain),
        Err(PhoneKeyError::Ended { .. })
    ));
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    while !steps.ended() {
        assert!(
            std::time::Instant::now() < deadline,
            "the flow's thread ends"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    let prompts = phone.master.prompts().len();
    assert!(matches!(
        phone.identity.finish_pending(),
        Err(PhoneKeyError::Unavailable { .. })
    ));
    assert_eq!(
        phone.identity.pending_identity().unwrap(),
        Some(did.clone())
    );

    phone.http.refuse_publish.store(false, Ordering::SeqCst);
    // A make started now says the identity is not published before it publishes it, and that
    // screen is the way out of it. A cancel there publishes nothing and keeps the identity pending.
    let tries = phone.http.append_tries.load(Ordering::SeqCst);
    let unwanted = phone.identity.start_make(false).unwrap();
    let first = unwanted.next().unwrap();
    assert!(
        matches!(&first, PhoneScreen::MakeStopped { did: Some(d), pending: true, .. } if *d == did),
        "{first:?}"
    );
    unwanted.cancel();
    wait_ended(&unwanted);
    assert_eq!(phone.http.append_tries.load(Ordering::SeqCst), tries);
    assert_eq!(
        phone.identity.pending_identity().unwrap(),
        Some(did.clone())
    );

    // Try again publishes the identity kept, not another one.
    let again = phone.identity.start_make(false).unwrap();
    again.next().unwrap();
    let ready = again.step(PhoneInput::TryAgain).unwrap();
    assert!(
        matches!(&ready, PhoneScreen::IdentityReady { did: d, note: Some(_), .. } if *d == did),
        "{ready:?}"
    );
    assert_eq!(
        phone.master.prompts().len(),
        prompts,
        "no prompt to publish"
    );
    assert_eq!(phone.keys.status().identity.unwrap().did, did);
    assert_eq!(phone.identity.finish_pending().unwrap(), None);
    assert_eq!(phone.identity.status().unwrap().master_index, Some(0));

    // The note says the phone's mark is owed, with no master key in the inbox: `record_owed`,
    // not `master_waiting`. The take makes the mark.
    assert!(!phone.identity.master_waiting().unwrap());
    assert!(phone.identity.record_owed().unwrap());
    let taken = phone
        .identity
        .take_master(false)
        .unwrap()
        .expect("the owed mark is made");
    assert_eq!(taken.note, None, "the mark was made");
    assert!(!phone.identity.master_waiting().unwrap());
    assert!(!phone.identity.record_owed().unwrap());
}

// A make cancelled while its words are shown ends: no more input is taken, nothing was kept or
// published, and the next make shows new words.
#[test]
fn a_cancelled_make_ends_and_keeps_nothing() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_make(false).unwrap();
    let PhoneScreen::ShowWords { words } = steps.next().unwrap() else {
        panic!("a make starts with its words");
    };
    steps.cancel();
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    while !steps.ended() {
        assert!(
            std::time::Instant::now() < deadline,
            "the flow's thread ends"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    assert!(matches!(
        steps.step(PhoneInput::WordsWritten),
        Err(PhoneKeyError::Ended { .. })
    ));
    assert!(phone.master.prompts().is_empty());
    assert!(phone.http.appends.lock().unwrap().is_empty());
    assert_eq!(phone.identity.pending_identity().unwrap(), None);
    // A dropped handle ends its flow too.
    let other = phone.identity.start_make(false).unwrap();
    let PhoneScreen::ShowWords { words: next } = other.next().unwrap() else {
        panic!("new words");
    };
    assert_ne!(next, words);
    drop(other);
}

// The phone restores an identity a computer made, from its 12 words: typed words that are not
// 12, or not the identity's, are asked again; the computer is listed and ticked; one rotation
// locks it out and keeps the new master key on the phone, which joins as a device.
#[test]
fn the_phone_restores_an_identity_and_locks_out_a_lost_computer() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");

    let steps = phone.identity.start_restore(false).unwrap();
    assert_eq!(
        steps.next().unwrap(),
        PhoneScreen::EnterWords {
            purpose: "restore".into(),
            error: None,
            position: None,
        }
    );
    let short = steps
        .step(PhoneInput::TwelveWords {
            words: "abandon ability".into(),
        })
        .unwrap();
    assert!(
        matches!(&short, PhoneScreen::EnterWords { error: Some(e), .. } if e.starts_with("That's 2 words")),
        "{short:?}"
    );
    let mut typo: Vec<String> = spelled(61).split(' ').map(String::from).collect();
    typo[3] = "zzzzq".into();
    let typo = steps
        .step(PhoneInput::TwelveWords {
            words: typo.join(" "),
        })
        .unwrap();
    let PhoneScreen::EnterWords {
        error: Some(error),
        position: Some(4),
        ..
    } = typo
    else {
        panic!("a word not on the list is named by its place, got {typo:?}");
    };
    assert!(!error.contains("zzzzq"));
    let other = steps
        .step(PhoneInput::TwelveWords { words: spelled(62) })
        .unwrap();
    assert_eq!(
        other,
        PhoneScreen::EnterWords {
            purpose: "restore".into(),
            error: Some(ad4m_identity_steps::NOT_THESE_WORDS.into()),
            position: None,
        }
    );
    let listed = steps
        .step(PhoneInput::TwelveWords {
            words: format!("  {}  ", spelled(61).to_uppercase()),
        })
        .unwrap();
    let PhoneScreen::RestoreDevices {
        did: found,
        devices,
        note,
    } = listed
    else {
        panic!("expected the devices, got {listed:?}");
    };
    assert_eq!(found, did);
    assert_eq!(note, None);
    assert_eq!(
        devices,
        vec![RestoreDeviceView {
            key_id: "d1".into(),
            name: Some("Laptop".into()),
            kind: Some("desktop-app".into()),
            lock_out: true,
        }]
    );
    assert!(matches!(
        steps.step(PhoneInput::LockOut {
            key_ids: vec!["d9".into()],
            name: None,
        }),
        Err(PhoneKeyError::WrongInput)
    ));
    let restored = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap();
    let PhoneScreen::Restored {
        did: restored_did,
        name,
        key_id,
        revoked,
        note,
    } = restored
    else {
        panic!("expected restored, got {restored:?}");
    };
    assert_eq!(restored_did, did);
    assert_eq!(name, "Pixel");
    assert_eq!(revoked, vec!["d1".to_string()]);
    assert_eq!(note, None);
    assert!(steps.ended());

    assert_eq!(phone.keys.status().identity.unwrap().did, did);
    let status = phone.identity.status().unwrap();
    assert_eq!(status.master_index, Some(1));
    assert_eq!(status.key_id.as_deref(), Some(key_id.as_str()));
    let devices = phone.identity.devices().unwrap();
    let laptop_now = devices.iter().find(|d| d.key_id == "d1").unwrap();
    assert!(laptop_now.revoked_seq.is_some(), "the laptop is locked out");
    let me = devices.iter().find(|d| d.this_device).unwrap();
    assert_eq!(me.kind.as_deref(), Some("phone-app"));
    assert_eq!(me.holds_master, "yes");
    assert_eq!(me.master_index, Some(1));
}

// The store refuses the revoke after the rotation is published: the step shows the devices not
// revoked, the phone is in no log yet, and Try again publishes only the revoke (from now, with no
// words typed again), then joins the phone.
#[test]
fn a_restore_whose_revoke_is_refused_is_retried_without_the_words() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    // The rotation is the first publish; the revoke after it is refused.
    phone.http.refuse_publish_after.store(1, Ordering::SeqCst);
    let stopped = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap();
    let PhoneScreen::RotatedNotRevoked {
        index,
        key_ids,
        names,
        reason,
    } = stopped
    else {
        panic!("expected the revoke not published, got {stopped:?}");
    };
    assert_eq!(index, 1);
    assert_eq!(key_ids, vec!["d1".to_string()]);
    assert_eq!(names, vec![Some("Laptop".to_string())]);
    assert!(!reason.is_empty());
    assert!(!steps.ended(), "the flow waits for the retry");
    assert_eq!(phone.keys.status().identity, None, "not joined yet");
    assert!(matches!(
        steps.step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: None,
        }),
        Err(PhoneKeyError::WrongInput)
    ));

    // Still refused: the same screen again.
    assert!(matches!(
        steps.step(PhoneInput::TryAgain).unwrap(),
        PhoneScreen::RotatedNotRevoked { .. }
    ));
    phone
        .http
        .refuse_publish_after
        .store(usize::MAX, Ordering::SeqCst);
    let restored = steps.step(PhoneInput::TryAgain).unwrap();
    let PhoneScreen::Restored {
        did: restored_did,
        name,
        revoked,
        ..
    } = restored
    else {
        panic!("expected restored, got {restored:?}");
    };
    assert_eq!(restored_did, did);
    assert_eq!(name, "Pixel");
    assert_eq!(revoked, vec!["d1".to_string()]);
    assert!(steps.ended());
    assert_eq!(phone.keys.status().identity.unwrap().did, did);
    let devices = phone.identity.devices().unwrap();
    let laptop_now = devices.iter().find(|d| d.key_id == "d1").unwrap();
    assert!(laptop_now.revoked_seq.is_some(), "the laptop is locked out");
    assert!(devices.iter().any(|d| d.this_device));
}

// The retry of the revoke made with no connection: the log's head cannot be read. The flow keeps
// the retry screen, and the next try publishes the revoke alone: no second rotation, no words.
#[test]
fn a_retry_of_the_revoke_made_offline_keeps_the_flow() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    phone.http.refuse_publish_after.store(1, Ordering::SeqCst);
    let stopped = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap();
    assert!(
        matches!(stopped, PhoneScreen::RotatedNotRevoked { .. }),
        "{stopped:?}"
    );

    phone.http.offline.store(true, Ordering::SeqCst);
    let offline = steps.step(PhoneInput::TryAgain);
    assert!(
        matches!(
            &offline,
            Ok(PhoneScreen::RotatedNotRevoked { index: 1, key_ids, .. }) if key_ids == &["d1"]
        ),
        "{offline:?}"
    );
    assert!(!steps.ended(), "the flow waits for the next try");

    phone.http.offline.store(false, Ordering::SeqCst);
    phone
        .http
        .refuse_publish_after
        .store(usize::MAX, Ordering::SeqCst);
    let restored = steps.step(PhoneInput::TryAgain).unwrap();
    assert!(
        matches!(
            &restored,
            PhoneScreen::Restored { did: d, revoked, .. } if *d == did && revoked == &["d1"]
        ),
        "{restored:?}"
    );
    assert_eq!(phone.identity.status().unwrap().master_index, Some(1));
}

/// A phone that made an identity whose publish did not reach the store, at the device list of a
/// restore of `did`'s words.
fn at_the_device_list_with_a_make_pending(phone: &Phone) -> Arc<IdentitySteps> {
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    let (make, _) = made_to_name(phone);
    make.step(PhoneInput::NameDevice { name: None }).unwrap();
    make.cancel();
    wait_ended(&make);
    phone.http.refuse_publish.store(false, Ordering::SeqCst);

    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    let listed = steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    assert!(
        matches!(listed, PhoneScreen::RestoreDevices { .. }),
        "{listed:?}"
    );
    steps
}

// While a restore waits at its device list, the identity the phone made earlier is published (the
// app came online). The phone is in that identity now: the restore must not replace the other
// identity's master key, since the store takes this phone's key into no second log.
#[test]
fn a_restore_does_not_rotate_once_the_phone_joined_while_it_waited() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = at_the_device_list_with_a_make_pending(&phone);

    let made = phone.identity.finish_pending().unwrap().unwrap();
    let published = phone.http.appends.lock().unwrap().len();
    let locked = steps.step(PhoneInput::LockOut {
        key_ids: vec!["d1".into()],
        name: Some("Pixel".into()),
    });
    assert!(
        matches!(&locked, Err(PhoneKeyError::AlreadyJoined { did }) if *did == made),
        "{locked:?}"
    );
    assert_eq!(
        phone.http.appends.lock().unwrap().len(),
        published,
        "nothing of the restore was published"
    );
}

// A restore gives up the identity made earlier before it publishes its rotation, so an app killed
// right after that publish cannot still publish the earlier one. Here the rotation does not reach
// the store, and the earlier identity is given up all the same.
#[test]
fn a_restore_gives_up_the_identity_made_earlier_before_it_publishes_its_rotation() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = at_the_device_list_with_a_make_pending(&phone);
    let published = phone.http.appends.lock().unwrap().len();

    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    let stopped = lock_out(&steps, &["d1"]);
    assert!(stopped.is_err(), "{stopped:?}");
    phone.http.refuse_publish.store(false, Ordering::SeqCst);
    let (_, identity) = reopened(&phone);
    assert_eq!(identity.finish_pending().unwrap(), None);
    assert_eq!(phone.http.appends.lock().unwrap().len(), published);
    assert_eq!(kept_incepts(&phone), 0);
}

// The identity made earlier is not published while the restore waits to retry its revoke: that
// would take the phone's key from the identity being restored.
#[test]
fn a_published_rotation_gives_up_the_identity_made_earlier() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = at_the_device_list_with_a_make_pending(&phone);

    phone.http.refuse_publish_after.store(1, Ordering::SeqCst);
    let stopped = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap();
    assert!(
        matches!(stopped, PhoneScreen::RotatedNotRevoked { .. }),
        "{stopped:?}"
    );
    phone
        .http
        .refuse_publish_after
        .store(usize::MAX, Ordering::SeqCst);
    assert_eq!(phone.identity.pending_identity().unwrap(), None);
    assert_eq!(phone.identity.finish_pending().unwrap(), None);

    let restored = steps.step(PhoneInput::TryAgain).unwrap();
    assert!(
        matches!(&restored, PhoneScreen::Restored { did: d, .. } if *d == did),
        "{restored:?}"
    );
}

// A phone wrote `master-keys.json` (a make that was never published), and the file is gone. A
// restore with the words is the way back: it runs, counting the identity's custody epoch again
// before it writes anything, while a make still refuses the loss before it shows any word.
#[test]
fn a_restore_recovers_a_phone_whose_master_key_file_was_lost() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    let (pending, _) = made_to_name(&phone);
    pending.step(PhoneInput::NameDevice { name: None }).unwrap();
    pending.cancel();
    wait_ended(&pending);
    phone.http.refuse_publish.store(false, Ordering::SeqCst);
    std::fs::remove_file(phone.dir.path().join("master-keys.json")).unwrap();

    let make = phone.identity.start_make(false).unwrap().next();
    assert!(
        matches!(&make, Err(PhoneKeyError::Sealer { reason }) if reason.contains("master-keys.json")),
        "{make:?}"
    );

    let steps = phone.identity.start_restore(false).unwrap();
    let first = steps.next();
    assert!(
        matches!(first, Ok(PhoneScreen::EnterWords { .. })),
        "{first:?}"
    );
    steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    let restored = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap();
    assert!(
        matches!(&restored, PhoneScreen::Restored { did: d, .. } if *d == did),
        "{restored:?}"
    );
    assert_eq!(phone.identity.status().unwrap().master_index, Some(1));
}

/// Blocks every write of `phone`'s key file and nothing else: a directory where the write puts
/// its temporary file. The master-key and checkpoint files beside it are still written.
fn block_key_file(phone: &Phone) -> std::path::PathBuf {
    let blocker = phone.dir.path().join("device-keys.json.tmp");
    std::fs::create_dir(&blocker).unwrap();
    blocker
}

fn wait_ended(steps: &IdentitySteps) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    while !steps.ended() {
        assert!(
            std::time::Instant::now() < deadline,
            "the flow's thread ends"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
}

/// `phone` as the app opens it again: its key file and vault read afresh from the same folder.
fn reopened(phone: &Phone) -> (Arc<DeviceKeys>, Arc<PhoneIdentity>) {
    let keys = DeviceKeys::open(
        phone.dir.path().to_string_lossy().into(),
        phone.sealer.clone(),
    )
    .unwrap();
    let identity = open_identity(&keys, &phone.http, &phone.master);
    (keys, identity)
}

// A make whose key file is not written after the publish (the write fails, or the app is killed
// then) leaves the phone in a log its key file does not name, with no incept pending. Opened
// again on the same key and vault, the phone finds itself in the verified log of the identity
// it made and records it: its status reads, and a rotation of the master key starts.
#[test]
fn a_make_stopped_between_its_publish_and_the_key_file_is_recorded_when_opened_again() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (steps, _) = made_to_name(&phone);
    let blocker = block_key_file(&phone);
    let stopped = steps.step(PhoneInput::NameDevice {
        name: Some("Pixel".into()),
    });
    assert!(
        matches!(stopped, Err(PhoneKeyError::Io { .. })),
        "{stopped:?}"
    );
    wait_ended(&steps);
    assert_eq!(phone.http.appends.lock().unwrap().len(), 1, "published");
    assert_eq!(phone.keys.status().identity, None);
    std::fs::remove_dir(&blocker).unwrap();

    let (keys, identity) = reopened(&phone);
    assert_eq!(keys.status().identity, None, "the key file names none");
    assert_eq!(identity.pending_identity().unwrap(), None, "none pending");
    assert_eq!(identity.finish_pending().unwrap(), None);
    let status = identity.status().unwrap();
    assert_eq!(status.key_id.as_deref(), Some("d1"));
    assert_eq!(status.master_index, Some(0));
    assert_eq!(keys.status().identity.unwrap().did, status.did);
    let rotate = identity.start_rotate(false).unwrap();
    assert!(matches!(
        rotate.next().unwrap(),
        PhoneScreen::EnterWords { purpose, .. } if purpose == "rotate"
    ));
}

// The same for a restore: its rotation and this phone's enrolment are published, and the key
// file is not written. Opened again, a make or a restore records the identity the store lists
// this phone in, then refuses as for any phone in an identity; the phone rotates its master key.
#[test]
fn a_restore_stopped_between_its_enrolment_and_the_key_file_is_recorded_when_opened_again() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    let listed = steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    assert!(
        matches!(listed, PhoneScreen::RestoreDevices { .. }),
        "{listed:?}"
    );
    let blocker = block_key_file(&phone);
    let stopped = steps.step(PhoneInput::LockOut {
        key_ids: vec!["d1".into()],
        name: Some("Pixel".into()),
    });
    assert!(
        matches!(stopped, Err(PhoneKeyError::Io { .. })),
        "{stopped:?}"
    );
    wait_ended(&steps);
    assert_eq!(phone.keys.status().identity, None);
    std::fs::remove_dir(&blocker).unwrap();

    let (keys, identity) = reopened(&phone);
    assert_eq!(keys.status().identity, None, "the key file names none");
    let again = identity.start_restore(false).unwrap();
    assert!(matches!(
        again.next(),
        Err(PhoneKeyError::AlreadyJoined { did: d }) if d == did
    ));
    assert_eq!(keys.status().identity.unwrap().did, did, "recorded");
    let status = identity.status().unwrap();
    assert_eq!(status.did, did);
    assert_eq!(status.master_index, Some(1));
    assert!(status.key_id.is_some() && status.revoked.is_none());
    let rotate = identity.start_rotate(false).unwrap();
    assert!(matches!(
        rotate.next().unwrap(),
        PhoneScreen::EnterWords { purpose, .. } if purpose == "rotate"
    ));
}

// The phone chose two identities: one it made and never published, and one it restored whose
// key file was not written. A store that does not answer for the first one's log does not keep
// the phone from finding itself in the second.
#[test]
fn a_chosen_log_that_cannot_be_read_does_not_hide_the_one_that_lists_the_phone() {
    // The unpublished identity has to be the one `rejoin` reads first (the vault's order is the
    // scids'), and a scid is a hash: make a new pair until it is.
    let (phone, did, unreadable) = loop {
        let world = world();
        let laptop = computer(&world, 1);
        let did = create(&world, &laptop, 61);
        let phone = phone(&world, "strongbox");
        phone.http.refuse_publish.store(true, Ordering::SeqCst);
        let (steps, _) = made_to_name(&phone);
        steps.step(PhoneInput::NameDevice { name: None }).unwrap();
        steps.cancel();
        wait_ended(&steps);
        let unpublished = scid(&phone.identity.pending_identity().unwrap().unwrap());
        if unpublished < scid(&did) {
            phone.http.refuse_publish.store(false, Ordering::SeqCst);
            break (phone, did, unpublished);
        }
    };
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    let blocker = block_key_file(&phone);
    let stopped = steps.step(PhoneInput::LockOut {
        key_ids: vec!["d1".into()],
        name: Some("Pixel".into()),
    });
    assert!(
        matches!(stopped, Err(PhoneKeyError::Io { .. })),
        "{stopped:?}"
    );
    wait_ended(&steps);
    std::fs::remove_dir(&blocker).unwrap();
    *phone.http.down_log.lock().unwrap() = Some(unreadable);

    let (keys, identity) = reopened(&phone);
    let status = identity.status();
    assert!(status.as_ref().is_ok_and(|s| s.did == did), "{status:?}");
    assert_eq!(keys.status().identity.unwrap().did, did, "recorded");
}

// The same stopped restore, opened again with no connection: whether the phone is in the
// identity it chose is not known, and the phone does not say it is in none.
#[test]
fn an_offline_phone_that_chose_an_identity_does_not_say_it_has_none() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    let blocker = block_key_file(&phone);
    steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap_err();
    wait_ended(&steps);
    std::fs::remove_dir(&blocker).unwrap();

    let (keys, identity) = reopened(&phone);
    phone.http.offline.store(true, Ordering::SeqCst);
    let status = identity.status();
    assert!(
        matches!(status, Err(PhoneKeyError::Unavailable { .. })),
        "{status:?}"
    );
    assert_eq!(keys.status().identity, None, "nothing recorded unread");

    phone.http.offline.store(false, Ordering::SeqCst);
    assert_eq!(identity.status().unwrap().did, did);
}

// A restore stopped before its key file, as above, and then another device removes this phone:
// a second phone restores the same words and locks it out. Opened again, the phone does not
// record the identity that revoked it: its status, a make and a restore say it was removed.
#[test]
fn a_phone_revoked_before_its_key_file_was_written_is_not_recorded_when_opened_again() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap();
    let blocker = block_key_file(&phone);
    let stopped = steps.step(PhoneInput::LockOut {
        key_ids: vec!["d1".into()],
        name: Some("Pixel".into()),
    });
    assert!(
        matches!(stopped, Err(PhoneKeyError::Io { .. })),
        "{stopped:?}"
    );
    wait_ended(&steps);
    std::fs::remove_dir(&blocker).unwrap();

    let other = self::phone(&world, "strongbox");
    let steps = other.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    let PhoneScreen::RestoreDevices { devices, .. } = steps
        .step(PhoneInput::TwelveWords { words: spelled(61) })
        .unwrap()
    else {
        panic!("expected the devices");
    };
    let pixel = devices
        .iter()
        .find(|d| d.name.as_deref() == Some("Pixel"))
        .expect("the first phone is listed")
        .key_id
        .clone();
    let restored = steps
        .step(PhoneInput::LockOut {
            key_ids: vec![pixel],
            name: Some("Tablet".into()),
        })
        .unwrap();
    assert!(
        matches!(&restored, PhoneScreen::Restored { did: d, .. } if *d == did),
        "{restored:?}"
    );

    let (keys, identity) = reopened(&phone);
    let removed = |e: &PhoneKeyError| matches!(e, PhoneKeyError::Refused { reason } if reason == ad4m_phone_custody::REMOVED);
    let status = identity.status();
    assert!(status.as_ref().is_err_and(removed), "{status:?}");
    assert_eq!(keys.status().identity, None, "not recorded");
    let again = identity.start_restore(false).unwrap().next();
    assert!(again.as_ref().is_err_and(removed), "{again:?}");
    let make = identity.start_make(false).unwrap().next();
    assert!(make.as_ref().is_err_and(removed), "{make:?}");
    assert_eq!(keys.status().identity, None, "still not recorded");
}

// A computer adds this phone's key to its log, and the phone is told the offer ended, so the
// person never joined. That the log lists the key does not put the phone in that identity: its
// status says it is in none and nothing is recorded. A make and a restore are refused before any
// word, since the store takes that key into no other log.
#[test]
fn a_log_that_lists_a_phone_which_never_chose_it_is_not_recorded() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let flow = world
        .on(LinkFlow::open(
            &laptop.exec,
            &laptop.vault,
            &did,
            OfferKind::Device,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        ))
        .unwrap();
    let prepared = phone.claim(&flow.link());
    let claimed = world.on(flow.wait_for_claim()).unwrap();
    world
        .on(flow.confirm(&claimed, entry("Pixel 8", DeviceKind::PhoneApp), false))
        .unwrap();
    let ended = phone
        .keys
        .claim_answer(
            prepared.offer_id.clone(),
            410,
            r#"{"state":"expired"}"#.into(),
        )
        .unwrap();
    assert!(matches!(ended, ClaimProgress::Ended { .. }), "{ended:?}");

    let status = phone.identity.status();
    assert!(
        matches!(status, Err(PhoneKeyError::NoIdentity)),
        "{status:?}"
    );
    for steps in [
        phone.identity.start_make(false).unwrap(),
        phone.identity.start_restore(false).unwrap(),
    ] {
        let first = steps.next();
        assert!(
            matches!(&first, Err(PhoneKeyError::Refused { reason }) if reason.contains("didn't set up")),
            "{first:?}"
        );
    }
    assert_eq!(phone.keys.status().identity, None, "not recorded");
}

// A make whose publish did not reach the store leaves an identity the person chose that the
// store has no log of: the phone is in none, and a restore of another identity still starts.
#[test]
fn an_identity_chosen_and_never_published_does_not_hold_back_a_restore() {
    let world = world();
    let phone = phone(&world, "strongbox");
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    let (steps, _) = made_to_name(&phone);
    let stopped = steps.step(PhoneInput::NameDevice { name: None }).unwrap();
    assert!(
        matches!(stopped, PhoneScreen::MakeStopped { pending: true, .. }),
        "{stopped:?}"
    );
    steps.cancel();

    let restore = phone.identity.start_restore(false).unwrap();
    let first = restore.next();
    assert!(
        matches!(&first, Ok(PhoneScreen::EnterWords { purpose, .. }) if purpose == "restore"),
        "{first:?}"
    );
    restore.cancel();
}

// The phone rotates its master key with the words it showed at the make: words that are not
// the identity's change nothing and are asked again; the right ones make master #1, kept here.
#[test]
fn the_phone_rotates_its_master_key_with_the_words() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (did, words) = made(&phone);
    let prompts = phone.master.prompts().len();

    let steps = phone.identity.start_rotate(false).unwrap();
    assert_eq!(
        steps.next().unwrap(),
        PhoneScreen::EnterWords {
            purpose: "rotate".into(),
            error: None,
            position: None,
        }
    );
    let refused = steps
        .step(PhoneInput::TwelveWords { words: spelled(77) })
        .unwrap();
    assert!(
        matches!(&refused, PhoneScreen::EnterWords { error: Some(e), .. } if e == ad4m_identity_steps::NOT_THESE_WORDS),
        "{refused:?}"
    );
    assert_eq!(
        phone.master.prompts().len(),
        prompts,
        "nothing kept for wrong words"
    );
    assert_eq!(phone.identity.status().unwrap().master_index, Some(0));
    let rotated = steps
        .step(PhoneInput::TwelveWords {
            words: words.join(" "),
        })
        .unwrap();
    assert_eq!(
        rotated,
        PhoneScreen::MasterRotated {
            index: 1,
            revoked: Vec::new(),
            note: None,
        }
    );
    let status = phone.identity.status().unwrap();
    assert_eq!(status.did, did);
    assert_eq!(status.master_index, Some(1));
    assert_eq!(
        phone.identity.retry_master_pushes().unwrap(),
        None,
        "no other app keeps the master key"
    );
}

// A fingerprint declined at the rotation keeps the new master key nowhere, so nothing is published:
// the old key stays in force, the flow ends, and the log is as it was. Asking again is a new
// replace, started by the person, and it works.
#[test]
fn a_declined_fingerprint_on_a_rotation_publishes_nothing() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (did, words) = made(&phone);
    let published = phone.http.appends.lock().unwrap().len();

    let steps = phone.identity.start_rotate(false).unwrap();
    steps.next().unwrap();
    phone.master.next(Finger::Cancel);
    let declined = steps.step(PhoneInput::TwelveWords {
        words: words.join(" "),
    });
    assert!(
        matches!(declined, Err(PhoneKeyError::Cancelled)),
        "{declined:?}"
    );
    assert!(
        phone
            .master
            .prompts()
            .last()
            .is_some_and(|p| p.contains("new master key")),
        "the prompt named what it keeps: {:?}",
        phone.master.prompts()
    );
    assert_eq!(
        phone.http.appends.lock().unwrap().len(),
        published,
        "nothing was published"
    );
    wait_ended(&steps);
    let status = phone.identity.status().unwrap();
    assert_eq!(status.did, did);
    assert_eq!(
        status.master_index,
        Some(0),
        "the old key is still in force"
    );

    // The person asks again and puts a finger on it: one rotation, the next index.
    phone.master.next(Finger::Touch);
    let steps = phone.identity.start_rotate(false).unwrap();
    steps.next().unwrap();
    let rotated = steps
        .step(PhoneInput::TwelveWords {
            words: words.join(" "),
        })
        .unwrap();
    assert!(
        matches!(rotated, PhoneScreen::MasterRotated { index: 1, .. }),
        "{rotated:?}"
    );
    assert_eq!(phone.http.appends.lock().unwrap().len(), published + 1);
}

// The same for a restore: its rotation keeps the new master key before it publishes, so a declined
// fingerprint leaves the log and the first phone's key as they were, and this phone joins nothing.
#[test]
fn a_declined_fingerprint_on_a_restore_publishes_nothing() {
    let world = world();
    let first = phone(&world, "strongbox");
    let (_, words) = made(&first);
    let published = first.http.appends.lock().unwrap().len();

    let other = phone(&world, "strongbox");
    let steps = other.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    let PhoneScreen::RestoreDevices { .. } = steps
        .step(PhoneInput::TwelveWords {
            words: words.join(" "),
        })
        .unwrap()
    else {
        panic!("expected the devices");
    };
    other.master.next(Finger::Cancel);
    let declined = steps.step(PhoneInput::LockOut {
        key_ids: Vec::new(),
        name: Some("Tablet".into()),
    });
    assert!(
        matches!(declined, Err(PhoneKeyError::Cancelled)),
        "{declined:?}"
    );
    // Each phone's transport keeps what it sent: the other phone sent no publish at all.
    assert!(
        other.http.appends.lock().unwrap().is_empty(),
        "nothing was published"
    );
    assert_eq!(first.http.appends.lock().unwrap().len(), published);
    assert_eq!(
        other.keys.status().identity,
        None,
        "this phone joined nothing"
    );
    let status = other.identity.status();
    assert!(
        matches!(status, Err(PhoneKeyError::NoIdentity)),
        "{status:?}"
    );
    assert_eq!(first.identity.status().unwrap().master_index, Some(0));
}

// The restore is published and the phone's own enrolment is not: the flow waits for Try again,
// and nothing else on the phone waits with it. A publish asked meanwhile gets the gate.
#[test]
fn a_restore_waiting_to_enrol_again_does_not_hold_the_publish_gate() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = at_the_device_list(&phone, 61);
    // The rotation and the revoke are published; the enrolment after them is refused.
    phone.http.refuse_publish_after.store(2, Ordering::SeqCst);
    let stopped = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Pixel".into()),
        })
        .unwrap();
    // The rotation and the revoke stand: the screen never denies them.
    let PhoneScreen::RestoreNotLinked { reason, .. } = &stopped else {
        panic!("expected the restore not linked, got {stopped:?}");
    };
    assert!(
        !reason.contains("Nothing") && !reason.is_empty(),
        "{reason}"
    );
    assert!(!steps.ended(), "the flow waits for the next try");

    let identity = &phone.identity;
    let answered = std::thread::scope(|scope| {
        let (done, answer) = channel();
        scope.spawn(move || done.send(identity.finish_pending()));
        let answered = answer.recv_timeout(std::time::Duration::from_secs(10));
        if answered.is_err() {
            // Frees the gate, so the scope can join.
            steps.cancel();
        }
        answered
    });
    assert!(matches!(answered, Ok(Ok(None))), "{answered:?}");

    phone
        .http
        .refuse_publish_after
        .store(usize::MAX, Ordering::SeqCst);
    // The client's first retry may publish the add it kept and then refuse its own new claim
    // (`already-linked`); the retry after it finds the phone in the log.
    let mut restored = steps.step(PhoneInput::TryAgain).unwrap();
    if matches!(restored, PhoneScreen::RestoreNotLinked { .. }) {
        restored = steps.step(PhoneInput::TryAgain).unwrap();
    }
    assert!(
        matches!(restored, PhoneScreen::Restored { .. }),
        "{restored:?}"
    );
}

/// Runs `second` while the publish `first` makes is held open in the transport: until that publish
/// goes on, `second` neither answers nor gets a request to the store. It is given half a second to
/// get through, were nothing keeping it out, counted from its start; with `opens_device_key`, from
/// its open of the device key, which it does on its way to the publish gate.
fn beside_a_held_publish<A: Send, B: Send>(
    phone: &Phone,
    opens_device_key: bool,
    first: impl FnOnce() -> A + Send,
    second: impl FnOnce() -> B + Send,
) -> (A, B) {
    let limit = std::time::Duration::from_secs(10);
    let (entered, in_flight) = channel();
    let (release, released) = channel();
    *phone.http.hold_append.lock().unwrap() = Some((entered, released));
    // `release` moves into the scope: a panic in it drops the sender, which frees the held
    // publish before the scope joins its threads.
    std::thread::scope(move |scope| {
        let first = scope.spawn(first);
        in_flight
            .recv_timeout(limit)
            .expect("the first call publishes");
        let sent = phone.http.sent.load(Ordering::SeqCst);
        let opened = opens_device_key.then(|| {
            let (tell, opened) = channel();
            *phone.sealer.sign_opened.lock().unwrap() = Some(tell);
            opened
        });
        let second = scope.spawn(second);
        if let Some(opened) = opened {
            opened
                .recv_timeout(limit)
                .expect("the second call opens the device key");
        }
        std::thread::sleep(std::time::Duration::from_millis(500));
        assert!(
            !second.is_finished(),
            "the second call answered while the first was publishing"
        );
        assert_eq!(
            phone.http.sent.load(Ordering::SeqCst),
            sent,
            "the second call reached the store while the first was publishing"
        );
        release.send(()).unwrap();
        (first.join().unwrap(), second.join().unwrap())
    })
}

// A pending identity read from two places at once is published once: the publish is one at a
// time, and the one that waited finds nothing left. The first publish is held open in the
// transport while the second call runs.
#[test]
fn a_pending_identity_is_published_once_when_two_calls_finish_it_together() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (steps, _) = made_to_name(&phone);
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    steps.step(PhoneInput::NameDevice { name: None }).unwrap();
    steps.cancel();
    wait_ended(&steps);
    phone.http.refuse_publish.store(false, Ordering::SeqCst);
    let tried = phone.http.append_tries.load(Ordering::SeqCst);
    let finish = || phone.identity.finish_pending();
    let (first, second) = beside_a_held_publish(&phone, true, finish, finish);
    assert!(matches!(first, Ok(Some(_))), "{first:?}");
    assert!(matches!(second, Ok(None)), "{second:?}");
    assert_eq!(phone.http.append_tries.load(Ordering::SeqCst), tried + 1);
}

// An incept the store refuses for good is answered as refused each time it is asked, and the
// store is asked once: it would answer the same again.
#[test]
fn an_incept_the_store_refused_for_good_is_not_published_again() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (steps, _) = made_to_name(&phone);
    phone.http.refuse_publish.store(true, Ordering::SeqCst);
    steps.step(PhoneInput::NameDevice { name: None }).unwrap();
    steps.cancel();
    phone.http.refuse_publish.store(false, Ordering::SeqCst);
    phone.http.refuse_with.store(400, Ordering::SeqCst);
    let before = phone.http.append_tries.load(Ordering::SeqCst);
    for _ in 0..3 {
        let refused = phone.identity.finish_pending();
        assert!(
            matches!(refused, Err(PhoneKeyError::Refused { .. })),
            "{refused:?}"
        );
    }
    assert_eq!(
        phone.http.append_tries.load(Ordering::SeqCst) - before,
        1,
        "the store is asked once"
    );
}

/// A restore of the words of `spelled(entropy)` on `phone`, at its device list.
fn at_the_device_list(phone: &Phone, entropy: u8) -> Arc<IdentitySteps> {
    let steps = phone.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    let listed = steps
        .step(PhoneInput::TwelveWords {
            words: spelled(entropy),
        })
        .unwrap();
    assert!(
        matches!(listed, PhoneScreen::RestoreDevices { .. }),
        "{listed:?}"
    );
    steps
}

fn lock_out(steps: &IdentitySteps, key_ids: &[&str]) -> Result<PhoneScreen, PhoneKeyError> {
    steps.step(PhoneInput::LockOut {
        key_ids: key_ids.iter().map(|k| k.to_string()).collect(),
        name: Some("Pixel".into()),
    })
}

fn name_it(steps: &IdentitySteps) -> Result<PhoneScreen, PhoneKeyError> {
    steps.step(PhoneInput::NameDevice {
        name: Some("Pixel".into()),
    })
}

// A make waits at its name while a restore waits at its device list, and the make publishes
// first. Both go through one gate: the restore waits, then finds the phone in the new identity
// and publishes nothing of its own.
#[test]
fn a_restore_waits_for_a_fresh_make_that_is_publishing_and_does_not_rotate() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let (make, _) = made_to_name(&phone);
    let restore = at_the_device_list(&phone, 61);
    let (made, locked) = beside_a_held_publish(
        &phone,
        false,
        || name_it(&make),
        || lock_out(&restore, &["d1"]),
    );
    let Ok(PhoneScreen::IdentityReady { did, .. }) = made else {
        panic!("the make ends with its identity: {made:?}");
    };
    assert!(
        matches!(&locked, Err(PhoneKeyError::AlreadyJoined { did: d }) if *d == did),
        "{locked:?}"
    );
    assert_eq!(
        phone.http.appends.lock().unwrap().len(),
        1,
        "the make's alone"
    );
}

// The other order: the restore is publishing its rotation when the make is named. The make waits,
// then finds the phone restored and publishes nothing.
#[test]
fn a_fresh_make_waits_for_a_restore_that_is_publishing() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let (make, _) = made_to_name(&phone);
    let restore = at_the_device_list(&phone, 61);
    let (restored, made) = beside_a_held_publish(
        &phone,
        false,
        || lock_out(&restore, &["d1"]),
        || name_it(&make),
    );
    assert!(
        matches!(&restored, Ok(PhoneScreen::Restored { did: d, .. }) if *d == did),
        "{restored:?}"
    );
    assert!(
        matches!(&made, Err(PhoneKeyError::AlreadyJoined { did: d }) if *d == did),
        "{made:?}"
    );
}

// A restore holds a published rotation and waits to retry its revoke: the phone is in no log yet,
// and its key is promised to that restore. No make, restore or join takes it meanwhile, a make
// that was already open included.
#[test]
fn nothing_else_takes_the_phone_key_while_a_restore_waits_to_revoke() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let offer = world
        .on(LinkFlow::open(
            &laptop.exec,
            &laptop.vault,
            &did,
            OfferKind::Device,
            None,
            STORE_URL,
            &SystemClock,
            &OsRandom,
        ))
        .unwrap()
        .link();
    let (make, _) = made_to_name(&phone);
    let restore = at_the_device_list(&phone, 61);
    phone.http.refuse_publish_after.store(1, Ordering::SeqCst);
    let stopped = lock_out(&restore, &["d1"]).unwrap();
    assert!(
        matches!(stopped, PhoneScreen::RotatedNotRevoked { .. }),
        "{stopped:?}"
    );
    phone
        .http
        .refuse_publish_after
        .store(usize::MAX, Ordering::SeqCst);
    let published = phone.http.appends.lock().unwrap().len();

    let made = name_it(&make);
    assert!(
        matches!(&made, Ok(PhoneScreen::MakeStopped { pending: false, reason, .. }) if reason.contains("restore")),
        "{made:?}"
    );
    let refused = |e: &PhoneKeyError| matches!(e, PhoneKeyError::Refused { reason } if reason.contains("restore"));
    let another = phone.identity.start_make(false).err();
    assert!(another.as_ref().is_some_and(refused), "{another:?}");
    let again = phone.identity.start_restore(false).err();
    assert!(again.as_ref().is_some_and(refused), "{again:?}");
    let claim = phone.keys.prepare_claim(offer.clone(), None).err();
    assert!(claim.as_ref().is_some_and(refused), "{claim:?}");
    assert_eq!(phone.http.appends.lock().unwrap().len(), published);

    let restored = restore.step(PhoneInput::TryAgain);
    assert!(
        matches!(&restored, Ok(PhoneScreen::Restored { did: d, .. }) if *d == did),
        "{restored:?}"
    );
}

// A restore the person gives up lets go of the phone's key.
#[test]
fn a_cancelled_restore_gives_the_phone_key_back() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let restore = at_the_device_list(&phone, 61);
    phone.http.refuse_publish_after.store(1, Ordering::SeqCst);
    lock_out(&restore, &["d1"]).unwrap();
    restore.cancel();
    wait_ended(&restore);
    let first = phone.identity.start_make(false).unwrap().next();
    assert!(
        matches!(first, Ok(PhoneScreen::ShowWords { .. })),
        "{first:?}"
    );
}

/// The incepts `phone`'s master-key file keeps.
fn kept_incepts(phone: &Phone) -> usize {
    let file = std::fs::read(phone.dir.path().join("master-keys.json")).unwrap();
    let file: Value = serde_json::from_slice(&file).unwrap();
    file["incepts"].as_array().map_or(0, Vec::len)
}

/// A restore with a make pending whose revoke is refused, on a disk that fails from that moment:
/// the steps and what blocks the master-key file.
fn a_revoke_to_retry_on_a_failing_disk(phone: &Phone) -> (Arc<IdentitySteps>, std::path::PathBuf) {
    let steps = at_the_device_list_with_a_make_pending(phone);
    let blocker = phone.dir.path().join("master-keys.json.tmp");
    *phone.http.block_at_refusal.lock().unwrap() = Some(blocker.clone());
    phone.http.refuse_publish_after.store(1, Ordering::SeqCst);
    let stopped = lock_out(&steps, &["d1"]);
    assert!(
        matches!(stopped, Ok(PhoneScreen::RotatedNotRevoked { .. })),
        "{stopped:?}"
    );
    phone
        .http
        .refuse_publish_after
        .store(usize::MAX, Ordering::SeqCst);
    (steps, blocker)
}

// The disk fails once the rotation is published: the pending identity was given up before it, so
// nothing publishes it meanwhile, and the revoke retry stays and works once the disk writes again.
#[test]
fn a_disk_failing_after_the_rotation_keeps_the_revoke_retry_and_the_pending_make_unpublished() {
    let world = world();
    let laptop = computer(&world, 1);
    let did = create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let (steps, blocker) = a_revoke_to_retry_on_a_failing_disk(&phone);
    let published = phone.http.appends.lock().unwrap().len();
    assert_eq!(kept_incepts(&phone), 0);
    assert_eq!(phone.identity.pending_identity().unwrap(), None);
    assert_eq!(phone.identity.finish_pending().unwrap(), None);
    assert_eq!(phone.http.appends.lock().unwrap().len(), published);

    std::fs::remove_dir(&blocker).unwrap();
    let restored = steps.step(PhoneInput::TryAgain);
    assert!(
        matches!(&restored, Ok(PhoneScreen::Restored { did: d, revoked, .. }) if *d == did && revoked == &["d1"]),
        "{restored:?}"
    );
}

// The person gives that restore up instead and the app is killed: opened again from the same
// folder, the phone does not publish the identity the restore gave up.
#[test]
fn a_pending_make_a_restore_replaced_is_never_published_after_the_restore_is_gone() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let (steps, blocker) = a_revoke_to_retry_on_a_failing_disk(&phone);
    steps.cancel();
    wait_ended(&steps);
    std::fs::remove_dir(&blocker).unwrap();
    let published = phone.http.appends.lock().unwrap().len();

    let (_, identity) = reopened(&phone);
    let pending = identity.pending_identity().unwrap();
    let finished = identity.finish_pending().unwrap();
    assert_eq!(phone.http.appends.lock().unwrap().len(), published);
    assert_eq!((pending, finished), (None, None));
    assert_eq!(kept_incepts(&phone), 0);
}

// The pending identity cannot be retired: the restore stops before it publishes any rotation, and
// the pending identity stays as it was.
#[test]
fn a_restore_that_cannot_retire_the_pending_make_publishes_nothing() {
    let world = world();
    let laptop = computer(&world, 1);
    create(&world, &laptop, 61);
    let phone = phone(&world, "strongbox");
    let steps = at_the_device_list_with_a_make_pending(&phone);
    let pending = phone.identity.pending_identity().unwrap();
    let published = phone.http.appends.lock().unwrap().len();
    std::fs::create_dir(phone.dir.path().join("master-keys.json.tmp")).unwrap();

    let stopped = lock_out(&steps, &["d1"]);
    assert!(stopped.is_err(), "{stopped:?}");
    assert_eq!(phone.http.appends.lock().unwrap().len(), published);
    assert_eq!(phone.identity.pending_identity().unwrap(), pending);
    assert_eq!(kept_incepts(&phone), 1);
}

/// A make on `phone` whose publish reached the store and whose answer did not reach the phone,
/// then left: the store lists the phone's key, the key file names no identity, and only
/// `master-keys.json` says the person chose that log. No record was written, so no head mark.
/// Answers the identity and its words.
fn made_and_not_recorded(phone: &Phone) -> (String, String) {
    let (steps, words) = made_to_name(phone);
    phone.http.lose_answer.store(true, Ordering::SeqCst);
    let Ok(PhoneScreen::MakeStopped { did: Some(did), .. }) = name_it(&steps) else {
        panic!("the publish's answer is lost");
    };
    phone.http.lose_answer.store(false, Ordering::SeqCst);
    steps.cancel();
    wait_ended(&steps);
    (did, words.join(" "))
}

// The master-key file is lost on a phone whose key a log lists and whose key file names none:
// what the person chose here cannot be read, so the restore asks for the words, and the identity
// they name is the one that may list the key. Words of another identity are refused.
#[test]
fn a_lost_master_key_file_is_restored_by_the_words_that_name_the_log() {
    let world = world();
    let other = computer(&world, 2);
    create(&world, &other, 62);
    let phone = phone(&world, "strongbox");
    let (did, words) = made_and_not_recorded(&phone);
    std::fs::remove_file(phone.dir.path().join("master-keys.json")).unwrap();
    let (keys, identity) = reopened(&phone);
    let published = phone.http.appends.lock().unwrap().len();

    let steps = identity.start_restore(false).unwrap();
    let first = steps.next();
    assert!(
        matches!(first, Ok(PhoneScreen::EnterWords { .. })),
        "{first:?}"
    );
    let wrong = steps.step(PhoneInput::TwelveWords { words: spelled(62) });
    assert!(
        matches!(&wrong, Err(PhoneKeyError::Refused { reason }) if reason.contains("didn't set up")),
        "{wrong:?}"
    );
    assert_eq!(phone.http.appends.lock().unwrap().len(), published);
    assert_eq!(keys.status().identity, None);

    // A restore left at its device list has started the file again with nothing chosen: the
    // next one still asks for the words rather than refuse the log that lists the phone's key.
    let steps = identity.start_restore(false).unwrap();
    steps.next().unwrap();
    let listed = steps.step(PhoneInput::TwelveWords {
        words: words.clone(),
    });
    assert!(
        matches!(listed, Ok(PhoneScreen::RestoreDevices { .. })),
        "{listed:?}"
    );
    steps.cancel();
    wait_ended(&steps);

    let steps = identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps.step(PhoneInput::TwelveWords { words }).unwrap();
    let restored = lock_out(&steps, &[]);
    assert!(
        matches!(&restored, Ok(PhoneScreen::Restored { did: d, key_id, .. }) if *d == did && key_id == "d1"),
        "{restored:?}"
    );
    assert_eq!(keys.status().identity.unwrap().did, did);
    assert_eq!(identity.status().unwrap().master_index, Some(1));
}

// The same loss on a phone another device has since removed: the words name its log, which lists
// the key as revoked, and the restore stops before it rotates anything.
#[test]
fn a_lost_master_key_file_does_not_bring_back_a_removed_phone() {
    let world = world();
    let removed_phone = phone(&world, "strongbox");
    let (_, words) = made_and_not_recorded(&removed_phone);
    let tablet = phone(&world, "strongbox");
    let steps = tablet.identity.start_restore(false).unwrap();
    steps.next().unwrap();
    steps
        .step(PhoneInput::TwelveWords {
            words: words.clone(),
        })
        .unwrap();
    // The removed phone is the identity's first device.
    lock_out(&steps, &["d1"]).unwrap();

    std::fs::remove_file(removed_phone.dir.path().join("master-keys.json")).unwrap();
    let (_, identity) = reopened(&removed_phone);
    let steps = identity.start_restore(false).unwrap();
    steps.next().unwrap();
    // The tablet's restore rotated the master, so the phone's words are the old ones of the
    // same identity.
    let refused = steps.step(PhoneInput::TwelveWords { words });
    assert!(
        matches!(&refused, Err(PhoneKeyError::Refused { reason }) if reason == ad4m_phone_custody::REMOVED),
        "{refused:?}"
    );
}

// The app publishes the pending identity while the make's retry screen is open: the retry says the
// identity is ready, on the screen a make shows after a failed publish and on the one a later make
// opens with.
#[test]
fn a_retry_after_the_app_published_the_make_reports_the_identity() {
    let world = world();
    for reopened_make in [false, true] {
        let phone = phone(&world, "strongbox");
        let (mut steps, _) = made_to_name(&phone);
        phone.http.refuse_publish.store(true, Ordering::SeqCst);
        let stopped = name_it(&steps);
        assert!(
            matches!(stopped, Ok(PhoneScreen::MakeStopped { pending: true, .. })),
            "{stopped:?}"
        );
        if reopened_make {
            steps.cancel();
            wait_ended(&steps);
            steps = phone.identity.start_make(false).unwrap();
            steps.next().unwrap();
        }
        phone.http.refuse_publish.store(false, Ordering::SeqCst);
        let did = phone.identity.finish_pending().unwrap().unwrap();
        let ready = steps.step(PhoneInput::TryAgain);
        assert!(
            matches!(&ready, Ok(PhoneScreen::IdentityReady { did: d, key_id, .. }) if *d == did && key_id == "d1"),
            "{reopened_make}: {ready:?}"
        );
    }
}

// The store took the make's publish and the answer was lost: the log lists the phone's key, which
// is this make's own, and the retry finishes it.
#[test]
fn a_make_whose_publish_answer_was_lost_is_finished_on_try_again() {
    let world = world();
    let phone = phone(&world, "strongbox");
    let (steps, _) = made_to_name(&phone);
    phone.http.lose_answer.store(true, Ordering::SeqCst);
    let PhoneScreen::MakeStopped { did, .. } = name_it(&steps).unwrap() else {
        panic!("the publish was not answered");
    };
    let ready = steps.step(PhoneInput::TryAgain);
    assert!(
        matches!(&ready, Ok(PhoneScreen::IdentityReady { did: d, .. }) if Some(d) == did.as_ref()),
        "{ready:?}"
    );
}
