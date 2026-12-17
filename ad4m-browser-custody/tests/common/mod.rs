//! What the native flow tests and the wasm fixture (`examples/fixture.rs`) share: a real identity
//! store (its router, a temporary database), an `HttpClient` that calls the router in process, and
//! a computer that holds the master key and makes identities.
#![allow(dead_code)]

use std::cell::{Cell, RefCell};
use std::future::Future;
use std::rc::Rc;

use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::{
    HttpClient, HttpError, HttpRequest, HttpResponse, MemoryVault, OsRandom, SoftEncKey,
    StoreEndpoint, SystemClock, ViaExecutor, ViaStore,
};
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster};
use ad4m_identity_core::words;
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request;
use axum::Router;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::{router, system_clock, Settings, Store, StoreKey};
use tokio::runtime::Runtime;
use tower::ServiceExt;

pub const STORE_URL: &str = "http://store.test";
const STORE_SECRET: [u8; 32] = [7; 32];

// ─── the store ──────────────────────────────────────────────────────────────────────────

pub struct World {
    pub rt: Runtime,
    pub router: Router,
    _dir: tempfile::TempDir,
}

/// A store with a throwaway database, a cheap proof of work, and CORS open to any origin.
pub fn world() -> World {
    let dir = tempfile::tempdir().unwrap();
    let db = Db::open(dir.path().join("store.sqlite")).unwrap();
    let store = Store::new(
        db,
        StoreKey::from_secret(STORE_SECRET),
        system_clock(),
        Settings {
            pow_bits: 8,
            identity_burst: 100,
            cors_origins: vec!["*".into()],
            ..Settings::default()
        },
    );
    World {
        rt: tokio::runtime::Builder::new_multi_thread()
            .worker_threads(2)
            .enable_all()
            .build()
            .unwrap(),
        router: router(store),
        _dir: dir,
    }
}

impl World {
    pub fn on<F: Future>(&self, future: F) -> F::Output {
        self.rt.block_on(future)
    }
}

pub fn store_keys() -> Vec<String> {
    let did = StoreKey::from_secret(STORE_SECRET).did();
    vec![did.strip_prefix("did:key:").unwrap().to_string()]
}

/// The router as an `HttpClient`.
pub struct RouterHttp {
    router: Router,
    /// Every request that went out: method and URL.
    pub sent: RefCell<Vec<(String, String)>>,
    pub offline: Cell<bool>,
    /// Lose every write of the private record, as a holder whose connection drops after it has
    /// added a device to the log.
    pub lose_record_writes: Cell<bool>,
}

impl RouterHttp {
    pub fn new(router: &Router) -> Rc<Self> {
        Rc::new(RouterHttp {
            router: router.clone(),
            sent: RefCell::default(),
            offline: Cell::new(false),
            lose_record_writes: Cell::new(false),
        })
    }
}

#[async_trait(?Send)]
impl HttpClient for RouterHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        if self.offline.get()
            || (self.lose_record_writes.get()
                && request.method == "PUT"
                && request.url.contains("/v1/private/"))
        {
            return Err(HttpError("Failed to fetch".into()));
        }
        self.sent
            .borrow_mut()
            .push((request.method.clone(), request.url.clone()));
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

// ─── the computer ───────────────────────────────────────────────────────────────────────

pub struct Computer {
    pub http: Rc<RouterHttp>,
    pub exec: ViaExecutor<ViaStore>,
    pub vault: MemoryVault,
}

struct SharedRouterHttp(Rc<RouterHttp>);

#[async_trait(?Send)]
impl HttpClient for SharedRouterHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        self.0.send(request).await
    }
}

/// A computer whose device key is `seed`'s, reaching the store at `store_url` through the router.
pub fn computer(world: &World, seed: u8, store_url: &str) -> Computer {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    let http = RouterHttp::new(&world.router);
    Computer {
        http: http.clone(),
        exec: ViaExecutor::new(ViaStore::new(
            Box::new(SharedRouterHttp(http)),
            Box::new(key),
            Box::new(enc),
            Box::new(SystemClock),
            Box::new(OsRandom),
            StoreEndpoint {
                url: store_url.into(),
                keys: store_keys(),
            },
            None,
        )),
        vault: MemoryVault::new(),
    }
}

pub fn entry(name: &str, kind: DeviceKind) -> DeviceEntry {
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
pub async fn make_identity(computer: &Computer, entropy: u8) -> String {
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
    flow.finish(
        &computer.exec,
        &computer.vault,
        entry("Laptop", DeviceKind::DesktopApp),
        &SystemClock,
        &OsRandom,
    )
    .await
    .unwrap()
    .did
}
