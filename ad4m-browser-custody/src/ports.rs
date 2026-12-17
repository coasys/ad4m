//! The ports the browser supplies, and the in-memory pieces of the rest.
//!
//! The ports are `?Send` async traits: in a page they are JavaScript promises (`crate::js`), and
//! nothing here spawns a thread or needs a runtime. The store's HTTP is
//! `ad4m_identity_client::HttpClient` itself.

use std::rc::Rc;

use ad4m_identity_client::{Clock, HttpClient, HttpError, HttpRequest, HttpResponse};
use async_trait::async_trait;

/// Where the key file lives (IndexedDB in a page): named byte strings.
#[async_trait(?Send)]
pub trait Storage {
    async fn get(&self, key: &str) -> Result<Option<Vec<u8>>, String>;
    async fn put(&self, key: &str, value: Vec<u8>) -> Result<(), String>;
}

/// What seals a seed at rest (a non-extractable WebCrypto AES-GCM key in a page). `label` is
/// bound to the sealed bytes (as AES-GCM's associated data), so a sealed signing seed never opens
/// as the enc seed.
#[async_trait(?Send)]
pub trait Sealer {
    async fn seal(&self, label: &str, plain: &[u8]) -> Result<Vec<u8>, String>;
    async fn open(&self, label: &str, sealed: &[u8]) -> Result<Vec<u8>, String>;
    /// `software`: a non-extractable key in the browser's profile is not secure hardware.
    fn protection(&self) -> &'static str {
        "software"
    }
}

/// Time: a page's `Date.now()` and `setTimeout`.
#[async_trait(?Send)]
pub trait Env {
    fn now_ms(&self) -> u64;
    async fn sleep_ms(&self, ms: u32);
}

/// An `Rc`'d `HttpClient` as the `Box` `ViaStore` takes.
pub(crate) struct SharedHttp(pub Rc<dyn HttpClient>);

#[async_trait(?Send)]
impl HttpClient for SharedHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        self.0.send(request).await
    }
}

pub(crate) struct EnvClock(pub Rc<dyn Env>);

impl Clock for EnvClock {
    fn now(&self) -> u64 {
        self.0.now_ms() / 1000
    }
}
