//! The private record on the coasys.id site (`ad4m_identity_core::{site_key, site_record}`, what
//! `@coasys/identity-wasm` exports) against a real `identity-store` router, beside the client
//! library the desktop and the phone app use (`ViaExecutor<ViaStore>`) on the same record.
#![cfg(not(target_arch = "wasm32"))]

use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::record::{self as client_record, Change, Reader};
use ad4m_identity_client::vault::KeySigner;
use ad4m_identity_client::{
    Clock, ExecutorRpc, HttpClient, HttpError, HttpRequest, HttpResponse, MemoryVault, OsRandom,
    SoftEncKey, StoreEndpoint, SystemClock, ViaExecutor, ViaStore,
};
use ad4m_identity_core::build::{self, Signer};
use ad4m_identity_core::device::{self, EncKey};
use ad4m_identity_core::device_link::sign_revoke;
use ad4m_identity_core::holder::{self, Failure, MasterKey};
use ad4m_identity_core::record::{
    held_master, DeviceEntry, DeviceKind, HoldsMaster, Place, PrivateRecord, Seen,
};
use ad4m_identity_core::site_key::OwnKeyLink;
use ad4m_identity_core::site_record::{
    moved, recovery_key, Listed, Marks, SiteChange, SiteRecord, Stored, Write,
};
use ad4m_identity_core::{did_of, words, Event, KelChain};
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request;
use axum::Router;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::request::REQUEST_HEADER;
use identity_store::{router, system_clock, Settings, Store, StoreKey};
use rand_core::OsRng;
use serde_json::{json, Value};
use tower::ServiceExt;

#[path = "site_record/rotation.rs"]
mod rotation;

const STORE_URL: &str = "http://store.test";
const STORE_SECRET: [u8; 32] = [7; 32];

fn store_did() -> String {
    StoreKey::from_secret(STORE_SECRET).did()
}

fn store() -> (Router, tempfile::TempDir) {
    let dir = tempfile::tempdir().unwrap();
    let db = Db::open(dir.path().join("store.sqlite")).unwrap();
    let settings = Settings {
        pow_bits: 8,
        identity_burst: 100,
        ..Settings::default()
    };
    let key = StoreKey::from_secret(STORE_SECRET);
    (router(Store::new(db, key, system_clock(), settings)), dir)
}

struct RouterHttp(Router);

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
            .0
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
        let body = response.into_body().collect().await;
        let body = body.map_err(|e| HttpError(e.to_string()))?;
        Ok(HttpResponse {
            status,
            headers,
            body: body.to_bytes().to_vec(),
        })
    }
}

/// One HTTP call of a page: status and JSON body.
async fn http(
    router: &Router,
    method: &str,
    path: &str,
    body: &str,
    header: Option<String>,
) -> (u16, Value) {
    let mut headers = vec![("content-type".to_string(), "application/json".to_string())];
    headers.extend(header.map(|h| (REQUEST_HEADER.to_string(), h)));
    let request = HttpRequest {
        method: method.to_string(),
        url: format!("{STORE_URL}{path}"),
        headers,
        body: body.as_bytes().to_vec(),
    };
    let reply = RouterHttp(router.clone()).send(request).await.unwrap();
    let value = serde_json::from_slice(&reply.body).unwrap_or(Value::Null);
    (reply.status, value)
}

async fn log(router: &Router, scid: &str) -> Vec<Value> {
    let path = format!("/v1/logs/{scid}?from=0");
    let (status, page) = http(router, "GET", &path, "", None).await;
    assert_eq!(status, 200, "{page}");
    page["events"].as_array().unwrap().clone()
}

fn fold(events: &[Value]) -> KelChain {
    ad4m_identity_core::fold_json(events).unwrap()
}

/// An app of today: the desktop's and the phone app's client library, on the store.
fn app(router: &Router, seed: u8, scid: Option<&str>) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(ViaStore::new(
        Box::new(RouterHttp(router.clone())),
        Box::new(key),
        Box::new(enc),
        Box::new(SystemClock),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: vec![store_did().strip_prefix("did:key:").unwrap().to_string()],
        },
        scid.map(str::to_string),
    ))
}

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

/// `create` of the client library: the app is `d1`, keeps master #0 and proves it.
async fn app_creates(router: &Router, seed: u8, vault: &MemoryVault, entropy: u8) -> String {
    let (mut flow, screen) = CreateFlow::from_words(words::from_entropy(&[entropy; 16]));
    let CreateScreen::ShowWords(list) = screen else {
        panic!("the words come first");
    };
    let CreateScreen::ConfirmWords { positions } = flow.words_written(&OsRandom).unwrap() else {
        panic!("then two of them");
    };
    let [a, b] = positions.map(|p| list.expose()[p - 1].clone());
    flow.confirm([&a, &b]).unwrap();
    let this = DeviceEntry {
        address: Some("wss://mac.example:12100".into()),
        runs_executor: true,
        ..entry("MacBook", DeviceKind::DesktopApp)
    };
    flow.finish(
        &app(router, seed, None),
        vault,
        this,
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap()
    .scid
}

/// A browser of coasys.id: its device key, which only signs bytes, and its record.
struct Browser {
    router: Router,
    scid: String,
    key: SigningKey,
    enc: [u8; 32],
    record: SiteRecord,
}

fn marks(scid: &str) -> Marks {
    Marks {
        scid: scid.to_string(),
        seen: Seen::default(),
        head: None,
    }
}

impl Browser {
    fn new(router: &Router, scid: &str, seed: u8, name: &str, recovery: Option<String>) -> Self {
        let enc = [seed; 32];
        let record = SiteRecord::with_key(
            marks(scid),
            &store_did(),
            EncKey::from_secret(enc),
            name,
            recovery,
        );
        Browser {
            router: router.clone(),
            scid: scid.to_string(),
            key: SigningKey::from_bytes(&[seed; 32]),
            enc,
            record,
        }
    }

    fn sign(&self, bytes: &[u8]) -> String {
        device::proof_value(&Signer::sign(&self.key, bytes)).unwrap()
    }

    async fn events(&self) -> Vec<Value> {
        log(&self.router, &self.scid).await
    }

    async fn key_id(&self) -> String {
        let chain = fold(&self.events().await);
        let me = Signer::key(&self.key);
        chain.state().device_key_id_of(&me).unwrap().clone()
    }

    /// The record as a linked browser reads it: a store request its device key signs.
    async fn get_as_device(&self) -> (u16, Value) {
        let chain = fold(&self.events().await);
        let path = self.record.path();
        let req = json!({
            "did": did_of(&self.scid), "store": store_did(), "keyId": self.key_id().await,
            "kelSeq": chain.head().seq, "kelHash": chain.head().hash,
            "method": "GET", "path": path, "bodyHash": device::body_hash(b""),
            "nonce": device::new_r(&mut OsRng), "expires": SystemClock.now() + 60,
        });
        let sig = self.sign(&device::request_bytes(&req).unwrap());
        let header = device::request_header(&req, &sig).unwrap();
        http(&self.router, "GET", &path, "", Some(header)).await
    }

    async fn list_as_device(&mut self) -> Result<Option<Listed>, Failure> {
        let (status, body) = self.get_as_device().await;
        assert_eq!(status, 200, "{body}");
        let stored: Stored = serde_json::from_value(body).unwrap();
        let events = self.events().await;
        self.record.read(&events, Some(&stored))
    }
}

/// The page that keeps the master key.
struct Phone {
    browser: Browser,
    master: MasterKey,
}

impl Phone {
    /// Event #0, as the site makes it: no device in it.
    async fn create(router: &Router, seed: u8, keep_recovery: bool) -> Phone {
        let entropy = [seed; 16];
        let created = holder::create_log(&entropy).unwrap();
        let pow = ad4m_identity_core::pow::solve(&created.scid, 8);
        let body = json!({ "events": created.events, "pow": pow }).to_string();
        let path = format!("/v1/logs/{}/events", created.scid);
        let (status, answer) = http(router, "POST", &path, &body, None).await;
        assert!(status < 300, "{status} {answer}");
        let recovery = keep_recovery.then(|| recovery_key(&entropy).unwrap());
        Phone {
            browser: Browser::new(router, &created.scid, seed, "Phone browser", recovery),
            master: created.master,
        }
    }

    /// The whole of the site's create: the page's own key, then version 1.
    async fn created(router: &Router, seed: u8) -> Phone {
        let mut phone = Phone::create(router, seed, true).await;
        phone.add_own_key().await;
        assert_eq!(phone.save(&[]).await, 1);
        phone
    }

    async fn events(&self) -> Vec<Value> {
        self.browser.events().await
    }

    async fn publish(&mut self, event: &Event) {
        let path = format!("/v1/logs/{}/events", self.browser.scid);
        let body = json!({ "events": [event] }).to_string();
        let (status, answer) = http(&self.browser.router, "POST", &path, &body, None).await;
        assert_eq!(status, 200, "{answer}");
        let events = self.events().await;
        self.browser.record.note_log(&events).unwrap();
    }

    async fn signed(&self, method: &str, path: &str) -> (u16, Value) {
        let header = holder::sign_store_request(
            &self.master,
            &self.events().await,
            &store_did(),
            method,
            path,
            b"",
            SystemClock.now(),
            &mut OsRng,
        )
        .unwrap();
        http(&self.browser.router, method, path, "", Some(header)).await
    }

    async fn add_own_key(&mut self) {
        let me = (self.browser.key.clone(), self.browser.enc);
        self.add_key(me.0, me.1).await;
    }

    /// `OwnKeyLink` from the offer to the published `add`.
    async fn add_key(&mut self, key: SigningKey, enc: [u8; 32]) {
        let link = OwnKeyLink::open(
            &self.master,
            &self.events().await,
            &Signer::key(&key),
            &EncKey::from_secret(enc).multikey(),
            SystemClock.now(),
            &mut OsRng,
        )
        .unwrap();
        let co_sig = Signer::sign(&key, &link.claim_bytes().unwrap());
        let co_sig = device::proof_value(&co_sig).unwrap();
        self.spend(
            &serde_json::to_value(link.signed_offer()).unwrap(),
            &serde_json::to_value(link.claim(&co_sig).unwrap()).unwrap(),
        )
        .await;
        let add = link.add(&self.master, &self.events().await, &co_sig);
        self.publish(&add.unwrap()).await;
    }

    /// Posts an offer and the claim on it.
    async fn spend(&self, offer: &Value, claim: &Value) {
        let router = &self.browser.router;
        let path = format!("/v1/offers/{}", self.browser.scid);
        let (status, answer) = http(router, "POST", &path, &offer.to_string(), None).await;
        assert!(status < 300, "{status} {answer}");
        let id = offer["offer"]["offerId"].as_str().unwrap();
        let path = format!("{path}/{id}/claim");
        let (status, answer) = http(router, "POST", &path, &claim.to_string(), None).await;
        assert_eq!(status, 201, "{answer}");
    }

    /// Another browser's key gets into the log. What "link this browser" does before that (the
    /// ticket, the typed code) is tested in `flows.rs`; the record sees only the `add`.
    async fn link(&mut self, browser: &Browser) -> String {
        self.add_key(browser.key.clone(), browser.enc).await;
        browser.key_id().await
    }

    /// `hostJoin`: the site's node offer, claimed by a host that runs the client library.
    async fn join_host(&mut self, seed: u8) -> (String, ViaExecutor<ViaStore>) {
        self.join(seed, false).await
    }

    /// [`Phone::join_host`], or with `bot` the page's bot offer, claimed the same way.
    async fn join(&mut self, seed: u8, bot: bool) -> (String, ViaExecutor<ViaStore>) {
        let router = self.browser.router.clone();
        let open = if bot {
            holder::open_bot_offer
        } else {
            holder::open_offer
        };
        let opened = open(
            &self.master,
            &self.events().await,
            STORE_URL,
            SystemClock.now(),
            &mut OsRng,
        )
        .unwrap();
        let offers = format!("/v1/offers/{}", self.browser.scid);
        let body = serde_json::to_string(&opened.signed_offer).unwrap();
        let (status, answer) = http(&router, "POST", &offers, &body, None).await;
        assert!(status < 300, "{status} {answer}");
        let host = app(&router, seed, None);
        let claim = json!({ "offer": opened.offer_string, "hint": "host", "canKeepMaster": false });
        let claimed = host.rpc().call("identity.claimOffer", claim).await.unwrap();
        host.accept_join(claimed["offerId"].as_str().unwrap())
            .await
            .unwrap();
        let (_, listed) = self.signed("GET", &offers).await;
        let ours = listed
            .as_array()
            .unwrap()
            .iter()
            .find(|l| l["offer"]["offer"]["offerId"] == claimed["offerId"])
            .unwrap();
        let view = serde_json::from_value(ours["state"]["claim"].clone()).unwrap();
        let sign = if bot {
            holder::sign_bot_add
        } else {
            holder::sign_add
        };
        let events = self.events().await;
        let add = sign(&self.master, &events, &opened.signed_offer, &view).unwrap();
        self.publish(&add).await;
        let host = app(&router, seed, Some(&self.browser.scid));
        let id = host.status().await.unwrap().key_id.unwrap();
        (id, host)
    }

    async fn revoke(&mut self, key_id: &str) {
        let revoke = sign_revoke(&self.master, &self.events().await, &[key_id.to_string()]);
        self.publish(&revoke.unwrap()).await;
    }

    /// The store's answer to the master-signed read; `None` for `404`.
    async fn stored(&self) -> Option<Stored> {
        let (status, body) = self.signed("GET", &self.browser.record.path()).await;
        match status {
            404 => None,
            200 => Some(serde_json::from_value(body).unwrap()),
            _ => panic!("{status} {body}"),
        }
    }

    async fn list(&mut self) -> Result<Option<Listed>, Failure> {
        let (events, stored) = (self.events().await, self.stored().await);
        self.browser.record.read(&events, stored.as_ref())
    }

    async fn build(&mut self, changes: &[SiteChange]) -> Result<Write, Failure> {
        let (events, stored) = (self.events().await, self.stored().await);
        self.browser.record.write(
            &self.master,
            &events,
            stored.as_ref(),
            changes,
            SystemClock.now(),
            &mut OsRng,
        )
    }

    /// Sends `write`; the store's refusal when it does not take it.
    async fn put(&mut self, write: &Write) -> Result<u64, (u16, Value)> {
        let header = Some(write.header.clone());
        let router = &self.browser.router;
        let (status, body) = http(router, "PUT", &write.path, &write.body, header).await;
        if status != 200 {
            return Err((status, body));
        }
        let answer = serde_json::from_value(body.clone()).unwrap();
        let events = self.events().await;
        self.browser
            .record
            .written(write, &events, &answer)
            .unwrap();
        Ok(body["version"].as_u64().unwrap())
    }

    /// The page's loop: read, write, and again while the store says something moved.
    async fn save(&mut self, changes: &[SiteChange]) -> u64 {
        for _ in 0..4 {
            let write = self.build(changes).await.unwrap();
            match self.put(&write).await {
                Ok(version) => return version,
                Err((status, body)) => assert!(moved(status, &body), "{status} {body}"),
            }
        }
        panic!("the record stayed busy");
    }
}

fn host_change(key_id: &str, name: &str, address: &str) -> SiteChange {
    SiteChange::Host {
        key_id: key_id.to_string(),
        name: name.to_string(),
        kind: DeviceKind::CommunityHost,
        address: address.to_string(),
        operator: None,
    }
}

fn browser_change(key_id: &str, name: &str) -> SiteChange {
    SiteChange::Browser {
        key_id: key_id.to_string(),
        name: name.to_string(),
    }
}

/// An app that a page linked is in the list by name, without an address, and no page offers it as a
/// host. A key that was already a desktop-app host keeps its address, place and operator when the
/// page names it as an app. A linked browser's key is never listed as one.
#[tokio::test]
async fn an_app_is_listed_by_name_and_is_no_host() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 61).await;
    let (id, _) = phone.join_host(62).await;
    let app = |key_id: &str| SiteChange::App {
        key_id: key_id.to_string(),
        name: "A computer".into(),
    };
    phone.save(&[app(&id)]).await;
    let listed = phone.list().await.unwrap().unwrap();
    let entry = &listed.record.devices[&id];
    assert_eq!(
        (entry.kind, entry.runs_executor),
        (DeviceKind::DesktopApp, true)
    );
    assert_eq!((entry.name.as_str(), &entry.address), ("A computer", &None));
    assert!(listed.hosts.is_empty() && !listed.unlisted.contains(&id));

    // A desktop app already listed as a host keeps the address a page signs in at, and its
    // place and operator. The rename sets the name only, on top of the kind it already has.
    let operator = did_of(&phone.browser.scid);
    phone
        .save(&[SiteChange::Host {
            key_id: id.clone(),
            name: "Home".into(),
            kind: DeviceKind::DesktopApp,
            address: "http://127.0.0.1:12000".into(),
            operator: Some(operator.clone()),
        }])
        .await;
    let before = phone.list().await.unwrap().unwrap();
    assert_eq!(before.hosts.len(), 1);
    assert_eq!(before.hosts[0].url, "http://127.0.0.1:12000");
    assert!(before.hosts[0].loopback);
    phone.save(&[app(&id)]).await;
    let listed = phone.list().await.unwrap().unwrap();
    let entry = &listed.record.devices[&id];
    assert_eq!(entry.name, "A computer");
    assert_eq!(
        (
            entry.place.clone(),
            entry.address.clone(),
            entry.operator.clone()
        ),
        (
            Some(Place::Computer),
            Some("http://127.0.0.1:12000".into()),
            Some(operator),
        )
    );
    assert_eq!(listed.hosts.len(), 1);
    assert_eq!(listed.hosts[0].url, "http://127.0.0.1:12000");

    let computer = Browser::new(&router, &phone.browser.scid, 63, "Firefox", None);
    let browser = phone.link(&computer).await;
    let refused = phone.build(&[app(&browser)]).await;
    assert_eq!(refused.err().unwrap().reason, "NotAnApp");
}

/// A bot is in the list as the desktop app lists one: by name, no host, and it reads nothing. Its
/// key takes no other entry, and no other key takes a bot's.
#[tokio::test]
async fn a_bot_is_listed_by_name_and_takes_no_other_entry() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 71).await;
    let (host, _) = phone.join_host(72).await;
    let (id, _) = phone.join(73, true).await;
    let bot = |key_id: &str| SiteChange::Bot {
        key_id: key_id.to_string(),
        name: "Data".into(),
    };
    phone.save(&[bot(&id)]).await;
    let listed = phone.list().await.unwrap().unwrap();
    let entry = &listed.record.devices[&id];
    assert_eq!((entry.kind, entry.runs_executor), (DeviceKind::Bot, false));
    assert_eq!((entry.name.as_str(), &entry.address), ("Data", &None));
    assert!(listed.hosts.is_empty() && !listed.unlisted.contains(&id));

    let reason = |refused: Result<_, Failure>| refused.err().map(|f| f.reason);
    assert_eq!(
        reason(phone.build(&[bot(&host)]).await.map(drop)).as_deref(),
        Some("NotABot")
    );
    let app = SiteChange::App {
        key_id: id,
        name: "A computer".into(),
    };
    assert_eq!(
        reason(phone.build(&[app]).await.map(drop)).as_deref(),
        Some("NotListed")
    );
}

/// A record another device wrote can say that a bot runs an executor at an address. No page offers
/// it as a host, and the page's own bot entry takes the host fields away.
#[tokio::test]
async fn a_bot_that_the_record_calls_a_host_is_none() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 74).await;
    let (host_id, host) = phone.join_host(75).await;
    let (id, _) = phone.join(76, true).await;
    phone.save(&[]).await;
    let did = did_of(&phone.browser.scid);
    let change = Change::Device {
        key_id: id.clone(),
        entry: DeviceEntry {
            place: Some(Place::Server),
            address: Some("https://bot.example".into()),
            runs_executor: true,
            operator: Some(did.clone()),
            ..entry("Bot", DeviceKind::Server)
        },
    };
    client_record::write(&host, &MemoryVault::new(), &did, &[change], &OsRandom)
        .await
        .unwrap();
    phone
        .save(&[host_change(&host_id, "Host", "https://host.example")])
        .await;
    let listed = phone.list().await.unwrap().unwrap();
    assert!(listed.record.devices[&id].runs_executor);
    let hosts: Vec<_> = listed.hosts.iter().map(|h| &h.key_id).collect();
    assert_eq!(hosts, [&host_id]);

    let bot = SiteChange::Bot {
        key_id: id.clone(),
        name: "Data".into(),
    };
    phone.save(&[bot]).await;
    let listed = phone.list().await.unwrap().unwrap();
    assert_eq!(listed.record.devices[&id], entry("Data", DeviceKind::Bot));
}

/// The record as the client library's recovery path opens it.
async fn words_open(router: &Router, scid: &str, entropy: u8, index: u32) -> PrivateRecord {
    let seed = words::seed(&words::from_entropy(&[entropy; 16]));
    let master = words::master_key(&seed, index).unwrap();
    let mut chain = fold(&log(router, scid).await);
    let reader = Reader::Recovery {
        secret: &words::recovery_secret(&seed),
        master: &KeySigner::new(&master.to_bytes(), index),
        clock: &SystemClock,
    };
    let stranger = app(router, 250, None);
    client_record::read_as(
        &stranger,
        &MemoryVault::new(),
        &did_of(scid),
        &mut chain,
        &reader,
        &OsRandom,
    )
    .await
    .unwrap()
    .unwrap()
    .record
}

/// Create, join a host, link a computer: the computer lists the host with no address typed. The
/// host's client library and the words open what the page wrote.
#[tokio::test]
async fn a_new_computer_lists_the_hosts_the_phone_page_wrote() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 11).await;
    let listed = phone.list().await.unwrap().unwrap();
    assert!(listed.recoverable && !listed.stale && listed.unlisted.is_empty());
    assert_eq!(listed.record.devices["d1"].name, "Phone browser");
    assert_eq!(listed.record.devices["d1"].kind, DeviceKind::Browser);

    let (host_id, host) = phone.join_host(12).await;
    let listed = phone.list().await.unwrap().unwrap();
    assert!(listed.stale, "the host is a reader the version lacks");
    assert_eq!(listed.unlisted, std::slice::from_ref(&host_id));
    let change = host_change(&host_id, "HoloFuel host", "https://Host.example/");
    assert_eq!(phone.save(&[change]).await, 2);

    let mut computer = Browser::new(&router, &phone.browser.scid, 13, "Firefox", None);
    let computer_id = phone.link(&computer).await;
    // Linked, but the version is from before: the page has to write it again.
    let early = computer.list_as_device().await.unwrap_err();
    assert_eq!(early.reason, "NotAReader");
    phone.save(&[browser_change(&computer_id, "Firefox")]).await;
    let listed = computer.list_as_device().await.unwrap().unwrap();
    assert_eq!(listed.hosts.len(), 1);
    assert_eq!(listed.hosts[0].name, "HoloFuel host");
    assert_eq!(listed.hosts[0].url, "https://host.example");
    assert!(!listed.hosts[0].loopback);

    let did = did_of(&phone.browser.scid);
    let read = client_record::read(&host, &MemoryVault::new(), &did).await;
    assert_eq!(read.unwrap().unwrap().record, listed.record);
    let read = words_open(&router, &phone.browser.scid, 11, 0).await;
    assert_eq!(read, listed.record);
}

/// A revoke: the next version drops the entry and is not sealed to the key; the store refuses
/// its reads, and the envelope in its hands does not open. A log from before the revoke is
/// refused, so no version is sealed to the revoked key again.
#[tokio::test]
async fn a_revoked_browser_reads_no_later_version() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 21).await;
    let mut computer = Browser::new(&router, &phone.browser.scid, 22, "Firefox", None);
    let id = phone.link(&computer).await;
    phone.save(&[browser_change(&id, "Firefox")]).await;
    assert!(computer.list_as_device().await.unwrap().is_some());

    let before = phone.events().await;
    phone.revoke(&id).await;
    assert!(phone.list().await.unwrap().unwrap().stale);
    let stored = phone.stored().await;
    let old_log = phone.browser.record.write(
        &phone.master,
        &before,
        stored.as_ref(),
        &[],
        SystemClock.now(),
        &mut OsRng,
    );
    assert_eq!(old_log.err().unwrap().reason, "OlderLog");
    let late = phone.build(&[browser_change(&id, "Firefox")]).await;
    assert_eq!(late.err().unwrap().reason, "NotListed");
    phone.save(&[]).await;

    let stored = phone.stored().await.unwrap();
    assert!(!stored.record.wrapped.contains_key(&id));
    let listed = phone.list().await.unwrap().unwrap();
    assert!(!listed.stale && !listed.record.devices.contains_key(&id));
    assert_eq!(computer.get_as_device().await.0, 403);
    let events = phone.events().await;
    let refused = computer.record.read(&events, Some(&stored)).unwrap_err();
    assert_eq!(refused.reason, "NotListed");
    for entry in stored.record.wrapped.keys() {
        let opened = device::open_record(
            &stored.record,
            &stored.receipt,
            &fold(&events),
            &[store_did()],
            &mut Seen::default(),
            entry,
            &EncKey::from_secret(computer.enc),
        );
        assert!(opened.is_err(), "{entry}");
    }
}

/// A record the app wrote, its proven holder fact in it, comes back from the page's writes entry
/// for entry; the app goes on from there.
#[tokio::test]
async fn an_app_record_survives_the_pages_writes() {
    let (router, _dir) = store();
    let vault = MemoryVault::new();
    let scid = app_creates(&router, 31, &vault, 32).await;
    let did = did_of(&scid);
    let desktop = app(&router, 31, Some(&scid));
    let before = client_record::read(&desktop, &vault, &did).await.unwrap();
    let before = before.unwrap().record.devices["d1"].clone();
    assert!(before.holder_fact.is_some());

    // The person restores on the site with the words: they open the record, and the page's new
    // key becomes a reader.
    let entropy = [32; 16];
    let events = log(&router, &scid).await;
    let mut page = Phone {
        browser: Browser::new(&router, &scid, 33, "Phone", None),
        master: holder::current_master(&entropy, &events).unwrap(),
    };
    page.add_own_key().await;
    assert_eq!(page.list().await.unwrap_err().reason, "NotAReader");
    assert_eq!(page.build(&[]).await.err().unwrap().reason, "NotAReader");
    let own = page.browser.key_id().await;
    let by_key = std::mem::replace(
        &mut page.browser.record,
        SiteRecord::with_words(marks(&scid), &store_did(), &entropy).unwrap(),
    );
    let listed = page.list().await.unwrap().unwrap();
    assert_eq!(listed.hosts[0].url, "https://mac.example:12100");
    page.save(&[browser_change(&own, "Phone")]).await;
    page.browser.record = by_key;

    let (host_id, _) = page.join_host(34).await;
    page.save(&[host_change(&host_id, "Host", "https://host.example")])
        .await;
    let listed = page.list().await.unwrap().unwrap();
    assert_eq!(listed.record.devices["d1"], before);
    assert_eq!(listed.hosts.len(), 2);
    let chain = fold(&page.events().await);
    assert_eq!(held_master(&chain, "d1", &before), Some(0));

    // The app's next write keeps the page's entries, and the page reads it.
    let rename = Change::Rename {
        key_id: "d1".into(),
        name: "Studio Mac".into(),
    };
    client_record::write(&desktop, &vault, &did, &[rename], &OsRandom)
        .await
        .unwrap();
    let listed = page.list().await.unwrap().unwrap();
    assert!(listed.recoverable);
    assert_eq!(listed.record.devices["d1"].name, "Studio Mac");
    assert_eq!(listed.record.devices["d1"].holder_fact, before.holder_fact);
    assert_eq!(listed.record.devices[&host_id].name, "Host");
}

/// Two writers build on one version: the store takes one, and the other's retry keeps both
/// changes. Once against another page, once against the client library.
#[tokio::test]
async fn two_writers_at_once_both_land() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 41).await;
    let (first, host) = phone.join_host(42).await;
    let (second, _) = phone.join_host(43).await;
    phone.save(&[]).await;
    let mut other = Phone {
        browser: Browser::new(&router, &phone.browser.scid, 41, "Phone browser", None),
        master: phone.master.clone(),
    };

    let one = host_change(&first, "One", "https://one.example");
    let two = host_change(&second, "Two", "https://two.example");
    let write_one = phone.build(std::slice::from_ref(&one)).await.unwrap();
    let write_two = other.build(std::slice::from_ref(&two)).await.unwrap();
    phone.put(&write_one).await.unwrap();
    let (status, body) = other.put(&write_two).await.unwrap_err();
    assert!(status == 409 && moved(status, &body), "{status} {body}");
    other.save(&[two]).await;
    assert_eq!(phone.list().await.unwrap().unwrap().hosts.len(), 2);

    // The host's app writes between the page's read and its write.
    let vault = MemoryVault::new();
    let did = did_of(&phone.browser.scid);
    let late = phone.build(std::slice::from_ref(&one)).await.unwrap();
    let rename = Change::Rename {
        key_id: second.clone(),
        name: "Renamed".into(),
    };
    client_record::write(&host, &vault, &did, &[rename], &OsRandom)
        .await
        .unwrap();
    assert_eq!(phone.put(&late).await.unwrap_err().0, 409);
    phone.save(&[one]).await;
    let listed = phone.list().await.unwrap().unwrap();
    assert_eq!(listed.record.devices[&first].name, "One");
    assert_eq!(listed.record.devices[&second].name, "Renamed");

    // The log moves under a write: the store names the readers, and the retry seals to them.
    let late = phone.build(&[]).await.unwrap();
    let (third, _) = phone.join_host(44).await;
    let (status, body) = phone.put(&late).await.unwrap_err();
    assert_eq!((status, body["error"].as_str()), (400, Some("wrapped")));
    assert!(moved(status, &body));
    phone.save(&[]).await;
    let stored = phone.stored().await.unwrap();
    assert!(stored.record.wrapped.contains_key(&third));
}

/// The same body again (a lost answer) is the same version, not a conflict.
#[tokio::test]
async fn a_write_whose_answer_was_lost_can_be_built_again() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 45).await;
    let write = phone.build(&[]).await.unwrap();
    let header = Some(write.header.clone());
    let (status, _) = http(&router, "PUT", &write.path, &write.body, header).await;
    assert_eq!(status, 200);
    // The page never saw the answer: it reads and writes again.
    assert_eq!(phone.save(&[]).await, 3);
}

/// An identity from before this change: a joined host in the log, no record, no words at hand.
#[tokio::test]
async fn an_identity_without_a_record_gets_one() {
    let (router, _dir) = store();
    let mut phone = Phone::create(&router, 51, false).await;
    let (host_id, _) = phone.join_host(52).await;
    phone.add_own_key().await;
    assert!(phone.list().await.unwrap().is_none());
    assert_eq!(phone.save(&[]).await, 1);
    let listed = phone.list().await.unwrap().unwrap();
    assert_eq!(listed.unlisted, std::slice::from_ref(&host_id));
    assert!(!listed.recoverable && !listed.stale);
    phone
        .save(&[host_change(&host_id, "Host", "https://host.example")])
        .await;

    // The person types the words later: their public recovery key goes in.
    phone.browser.record = SiteRecord::with_key(
        phone.browser.record.marks().clone(),
        &store_did(),
        EncKey::from_secret(phone.browser.enc),
        "Phone browser",
        Some(recovery_key(&[51; 16]).unwrap()),
    );
    assert!(phone.list().await.unwrap().unwrap().stale);
    phone.save(&[]).await;
    assert!(phone.list().await.unwrap().unwrap().recoverable);
    let opened = words_open(&router, &phone.browser.scid, 51, 0).await;
    assert_eq!(opened.devices[&host_id].name, "Host");
}

/// The store serves an older version, or none, after the page saw a newer one.
#[tokio::test]
async fn an_older_record_is_refused() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 61).await;
    let old = phone.stored().await;
    phone.save(&[]).await;
    let events = phone.events().await;
    // The marks survive a reload as JSON.
    let kept = serde_json::to_string(phone.browser.record.marks()).unwrap();
    phone.browser.record = SiteRecord::with_key(
        serde_json::from_str(&kept).unwrap(),
        &store_did(),
        EncKey::from_secret(phone.browser.enc),
        "Phone browser",
        None,
    );
    let record = &mut phone.browser.record;
    let refused = record.read(&events, old.as_ref()).unwrap_err();
    assert_eq!(refused.reason, "rollback");
    assert_eq!(record.read(&events, None).unwrap_err().reason, "rollback");
    let write = record.write(
        &phone.master,
        &events,
        None,
        &[],
        SystemClock.now(),
        &mut OsRng,
    );
    assert_eq!(write.err().unwrap().reason, "rollback");
}

/// After a rotation the page with the new master attests the recovery key again.
#[tokio::test]
async fn a_rotation_keeps_the_recovery_key() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 71).await;
    let seed = words::seed(&words::from_entropy(&[71; 16]));
    let (_, salt) = words::next_commitment(&seed, 1).unwrap();
    let (next, _) = words::next_commitment(&seed, 2).unwrap();
    let revealed = words::master_key(&seed, 1).unwrap();
    let chain = fold(&phone.events().await);
    let rotate = build::rotate(&chain, &revealed, &salt, Some(next), &[]).unwrap();
    phone.publish(&rotate).await;
    let events = phone.events().await;
    let (page, now) = (&mut phone.browser.record, SystemClock.now());
    let old_master = page.write(&phone.master, &events, None, &[], now, &mut OsRng);
    assert_eq!(old_master.err().unwrap().reason, "NotMaster");

    phone.master = holder::current_master(&[71; 16], &phone.events().await).unwrap();
    let listed = phone.list().await.unwrap().unwrap();
    assert!(listed.stale && !listed.recoverable);
    phone.save(&[]).await;
    let listed = phone.list().await.unwrap().unwrap();
    assert!(!listed.stale && listed.recoverable);
    assert_eq!(
        words_open(&router, &phone.browser.scid, 71, 1).await,
        listed.record
    );
}

/// A device wrote the newest version, and a revoke with a `since` takes its word back: nothing
/// of that version is used, and the page's next write starts over with the recovery key.
#[tokio::test]
async fn a_distrusted_writers_version_is_started_over() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 81).await;
    let (host_id, host) = phone.join_host(82).await;
    phone.save(&[]).await;
    let since = SystemClock.now() * 1000;
    let did = did_of(&phone.browser.scid);
    client_record::write(&host, &MemoryVault::new(), &did, &[], &OsRandom)
        .await
        .unwrap();
    let chain = fold(&phone.events().await);
    let master = SigningKey::from_bytes(&phone.master.secret);
    let revoke = build::revoke(&chain, &master, &[host_id], Some(since)).unwrap();
    phone.publish(&revoke).await;
    assert_eq!(phone.list().await.unwrap_err().reason, "Distrusted");
    let write = phone.build(&[]).await.unwrap();
    assert!(write.started_over);
    phone.put(&write).await.unwrap();
    let listed = phone.list().await.unwrap().unwrap();
    assert!(listed.recoverable && !listed.stale);
    assert_eq!(listed.record.devices.len(), 1);
}

/// Another writer's text is not trusted: an address a page must not open is no host, and a name
/// loses what would hide or turn it. The page's own write refuses such an address.
#[tokio::test]
async fn a_hostile_entry_is_not_offered() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 91).await;
    let (host_id, host) = phone.join_host(92).await;
    phone.save(&[]).await;
    let did = did_of(&phone.browser.scid);
    let vault = MemoryVault::new();
    for (address, offered) in [
        ("javascript://x/%0aalert(1)", 0),
        ("http://host.example", 0),
        ("https://coasys.id@evil.example", 0),
        ("http://127.0.0.1:12000", 1),
    ] {
        let entry = DeviceEntry {
            address: Some(address.into()),
            runs_executor: true,
            ..entry("Good\u{202e} host", DeviceKind::Server)
        };
        let change = Change::Device {
            key_id: host_id.clone(),
            entry,
        };
        client_record::write(&host, &vault, &did, &[change], &OsRandom)
            .await
            .unwrap();
        let listed = phone.list().await.unwrap().unwrap();
        assert_eq!(listed.hosts.len(), offered, "{address}");
        if let Some(host) = listed.hosts.first() {
            assert_eq!(host.name, "Good host");
            assert!(host.loopback);
        }
        let own = phone.build(&[host_change(&host_id, "x", address)]).await;
        assert_eq!(own.is_ok(), offered == 1, "{address}");
    }
}

/// A linked browser has no master key: the page's functions write nothing for it.
#[tokio::test]
async fn a_linked_browser_writes_nothing() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 95).await;
    let mut computer = Browser::new(&router, &phone.browser.scid, 96, "Firefox", None);
    let id = phone.link(&computer).await;
    phone.save(&[browser_change(&id, "Firefox")]).await;
    let (events, stored) = (phone.events().await, phone.stored().await);
    let own_key = MasterKey::from_parts(0, &[96; 32]).unwrap();
    let write = computer.record.write(
        &own_key,
        &events,
        stored.as_ref(),
        &[],
        SystemClock.now(),
        &mut OsRng,
    );
    assert_eq!(write.err().unwrap().reason, "NotMaster");
}
