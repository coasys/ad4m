//! The executor's side of `did:scid:coasys:1`: which
//! identity each local agent's device key speaks for, the key logs it checked, and the
//! `identity.*` calls. See `AGENTS.md` in this directory.
//!
//! The executor holds device keys only (the wallet key `main`, one per managed user); master
//! keys and the 12 words stay with the apps (`ad4m-identity-client`). A master key sent to the
//! desktop app's computer is sealed to its custody service's own key and never opens here: the
//! custody service reads it sealed (`identity.inboxSealed`, [`inbox`]). Logs arrive only through the agent language ([`backend`]) and are
//! kept, after `fold`, in the executor database ([`cache`]).

pub mod backend;
pub mod cache;
#[cfg(not(target_arch = "wasm32"))]
pub mod claim;
#[cfg(not(target_arch = "wasm32"))]
pub mod connect;
#[cfg(not(target_arch = "wasm32"))]
pub mod custody;
// `device` is pure key work over the wallet (the device `did:key`, its X25519
// enc key, signing through `crate::agent`) — the web executor's `status` uses
// the same derivations.
pub mod device;
#[cfg(target_arch = "wasm32")]
#[path = "../web/stubs/identity_wasm.rs"]
mod wasm_stubs;
#[cfg(target_arch = "wasm32")]
pub use wasm_stubs::{custody, inbox, rekey, service};
pub mod head;
#[cfg(not(target_arch = "wasm32"))]
pub mod inbox;
#[cfg(not(target_arch = "wasm32"))]
pub mod key_login;
#[cfg(not(target_arch = "wasm32"))]
pub mod operator;
#[cfg(not(target_arch = "wasm32"))]
pub mod person;
#[cfg(not(target_arch = "wasm32"))]
pub mod record;
#[cfg(not(target_arch = "wasm32"))]
pub mod rekey;
pub mod resolver;
#[cfg(not(target_arch = "wasm32"))]
pub mod service;
#[cfg(not(target_arch = "wasm32"))]
pub mod src_fetch;
#[cfg(not(target_arch = "wasm32"))]
pub mod store_protocol;
pub mod types;
#[cfg(not(target_arch = "wasm32"))]
pub mod unlink;
pub mod verdict;

// The wasm32 stand-ins for the modules the web executor does not run
// (`web/stubs/identity_wasm.rs`, declared above): the web keeps the link path
// (resolver, cache, backend), `device` (the device key derivations `status` needs)
// and the `identity.status` read — the rest of the `identity.*` API, the device
// inbox, custody, rekey, key login and `src` resolution do not exist there.

use std::collections::BTreeSet;
use std::path::Path;
use std::sync::{Arc, OnceLock};
use std::time::Duration;

use crate::api::ws_handler::WsRpcError;
use crate::db_backend::{db_backend, DbBackend};
use crate::events::{Audience, Event, Topic};
use crate::types::{Expression, LinkExpression};
use backend::{AgentLanguageBackend, IdentityBackend, IdentityError};
use cache::{CacheError, KelCache};
pub use resolver::verify_expression;
use resolver::{CheckedLink, Resolver};
#[cfg(not(target_arch = "wasm32"))]
use service::IdentityService;
use types::{convert, ForkRecord, IdentityForkEvent, SignedHead};

#[cfg(not(target_arch = "wasm32"))]
static SERVICE: OnceLock<Arc<IdentityService>> = OnceLock::new();

/// The resolver [`init`] started, when the module is up: the share of the service the link
/// path needs, whichever target built it.
pub(crate) fn started_resolver() -> Option<Arc<Resolver>> {
    #[cfg(not(target_arch = "wasm32"))]
    {
        SERVICE.get().map(|service| service.resolver.clone())
    }
    #[cfg(target_arch = "wasm32")]
    {
        STARTED.get().map(|started| started.resolver.clone())
    }
}

/// The key-log cache [`init`] started, when the module is up.
pub(crate) fn started_cache() -> Option<Arc<KelCache>> {
    #[cfg(not(target_arch = "wasm32"))]
    {
        SERVICE.get().map(|service| service.cache.clone())
    }
    #[cfg(target_arch = "wasm32")]
    {
        STARTED.get().map(|started| started.cache.clone())
    }
}

/// The unix seconds now, on the target's wall clock (`crate::rt::time` — the
/// `std::time` clock natively, `web_time` on wasm32).
pub(crate) fn now() -> u64 {
    crate::rt::time::SystemTime::now()
        .duration_since(crate::rt::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

// ── Shared helpers ──
//
// The pieces every `identity.*` answer is built from, shared by `service.rs`
// and the sibling files (and `status` on wasm32, which has no
// `IdentityService`): the RPC error for a store or cache refusal, a database
// read, the `identity_agents` binding, and the wire shape of a head or fork.

pub(super) fn error(code: u16, message: impl Into<String>) -> WsRpcError {
    WsRpcError {
        data: None,
        code,
        message: message.into(),
    }
}

/// The RPC answer for a refusal of the identity interface: the HTTP status the store gave,
/// and a message that starts with the refusal's name.
pub fn backend_error(e: IdentityError) -> WsRpcError {
    match e {
        IdentityError::Conflict(head) => error(
            409,
            format!(
                "conflict: the store's head is seq {} ({})",
                head.seq, head.hash
            ),
        ),
        IdentityError::KeyTaken(key) => error(409, format!("key-taken: {key} sits in a log")),
        IdentityError::Forbidden(reason) => error(
            403,
            format!(
                "forbidden: {}",
                serde_json::to_string(&reason).unwrap_or_default()
            ),
        ),
        IdentityError::Invalid(reason) => error(400, format!("invalid: {reason}")),
        IdentityError::RateLimited {
            scope,
            retry_after_s,
        } => error(
            429,
            format!("rate-limited: {scope:?}, retry after {retry_after_s} s"),
        ),
        IdentityError::Unavailable(why) => error(503, format!("unavailable: {why}")),
        IdentityError::NotServed(call) => error(
            503,
            format!("unavailable: the agent language does not serve {call}"),
        ),
        IdentityError::BadHeadSignature => error(
            502,
            "bad-head-signature: the store's head is not signed by a key of identity.storeKeys",
        ),
        IdentityError::Gone(state) => error(410, format!("gone: the offer is {state}")),
        IdentityError::NotFound => WsRpcError::not_found("not-found"),
    }
}

/// The RPC answer for a cache refusal.
pub fn cache_error(e: CacheError) -> WsRpcError {
    // A later format of this identity's log: nothing can be signed on it with this build.
    if let Some((seq, format)) = e.later_format() {
        return error(409, ad4m_identity_core::newer_format_message(seq, &format));
    }
    match e {
        CacheError::Fork(fork) => error(
            409,
            format!(
                "identity-fork: two logs at seq {} (ours {}, theirs {}); the cache keeps its history",
                fork.seq, fork.ours, fork.theirs
            ),
        ),
        e @ CacheError::Conflict(_) => error(409, format!("identity-conflict: {e}")),
        e @ CacheError::Behind { .. } => error(503, format!("unavailable: {e}")),
        CacheError::Fold(e) => error(
            400,
            format!("invalid: {}", ad4m_identity_core::error_code(&e)),
        ),
        CacheError::Gap { have, first } => error(
            400,
            format!("invalid: the events start at seq {first}, the log ends at {have:?}"),
        ),
        CacheError::NotFound => WsRpcError::not_found("not-found: no log of this identity"),
        CacheError::BadHeadSignature => backend_error(IdentityError::BadHeadSignature),
        CacheError::Unavailable(why) => error(503, format!("unavailable: {why}")),
        CacheError::Storage(why) => WsRpcError::internal(format!("the key-log cache: {why}")),
    }
}

/// Runs `f` on the executor's database, a database error as a 500.
pub(super) fn db<T>(
    f: impl FnOnce(&dyn DbBackend) -> crate::db::Ad4mDbResult<T>,
) -> Result<T, WsRpcError> {
    f(db_backend()).map_err(|e| WsRpcError::internal(e.to_string()))
}

/// The SCID `identity_agents` binds `agent_did` to (`None` also without an open database).
/// Native-only callers: wasm32's `status` reads the binding through [`db`], as
/// `IdentityService::status` does.
#[cfg(not(target_arch = "wasm32"))]
pub(super) fn bound_identity(agent_did: &str) -> Option<String> {
    db_backend().agent_identity(agent_did).ok().flatten()
}

/// The wire record of the first fork in `forks`, if any.
pub(super) fn first_fork(forks: &[ad4m_identity_core::ForkEvidence]) -> Option<ForkRecord> {
    forks.first().map(|f| ForkRecord {
        seq: f.seq,
        ours: f.ours.clone(),
        theirs: f.theirs.clone(),
    })
}

/// The wire `SignedHead` of a head the cache holds.
pub(super) fn mirror_head(head: &ad4m_ldk::identity::SignedHead) -> Result<SignedHead, WsRpcError> {
    convert(head).map_err(|e| WsRpcError::internal(e.to_string()))
}

/// The log `scid` as of the store's head: refreshed through `backend` when it answers, the
/// cache's own copy when the refresh failed but a cached log exists (an outage answers the
/// cached one; a `NotFound` with nothing cached is the only quiet path).
#[cfg(not(target_arch = "wasm32"))]
pub(super) async fn refreshed_or_cached(
    cache: &KelCache,
    backend: &dyn IdentityBackend,
    scid: &str,
) -> Result<Option<ad4m_identity_core::KelChain>, WsRpcError> {
    match cache.refresh(backend, scid).await {
        Ok(chain) => Ok(Some(chain)),
        Err(e) => {
            let cached = cache.chain(scid).await.map_err(cache_error)?;
            if cached.is_none() && !matches!(e, CacheError::NotFound) {
                return Err(cache_error(e));
            }
            log::info!("identity: refresh of {scid} failed ({e}); answering from the cache");
            Ok(cached)
        }
    }
}

/// What [`init`] leaves running on wasm32, where the web executor keeps the link path but
/// no `IdentityService`: the key-log cache, the resolver over it, the backend it refreshes
/// through and the configured store URL — the pieces `status` answers from.
#[cfg(target_arch = "wasm32")]
struct Started {
    cache: Arc<KelCache>,
    resolver: Arc<Resolver>,
    backend: Arc<dyn IdentityBackend>,
    store_url: Option<String>,
}

#[cfg(target_arch = "wasm32")]
static STARTED: OnceLock<Started> = OnceLock::new();

/// The identity store's keys as the executor can use them: each a bare Ed25519 multikey (`z6Mk…`),
/// which a signed head's `store` names as `did:key:<multikey>` and `verify_head` compares
/// without the prefix. Any other form (a `did:key:` prefix, a space after the comma, an empty
/// string) never matches a head, while `KelCache::trusts_a_store` would say the executor trusts
/// one: `identity.publish` and `identity.claimOffer` would then commit at the store, the cache
/// would accept no head, and the agent's key would be taken for a log it can never bind to. So
/// the executor refuses to start with such an entry. The error names where the keys came from
/// (`source`).
pub fn check_store_keys(keys: &[String], source: StoreSource) -> Result<(), String> {
    let Some(bad) = keys
        .iter()
        .find(|key| ad4m_hash_chain::decode_ed25519_multikey(key).is_none())
    else {
        return Ok(());
    };
    Err(match source {
        StoreSource::Config => format!(
            "identity.storeKeys: {bad:?} is not an Ed25519 multikey; give the store's key as the \
             bare multikey (z6Mk…), without did:key: and without spaces"
        ),
        StoreSource::Seed => format!(
            "the universe's bootstrap seed (identityStore.keys): {bad:?} is not an Ed25519 \
             multikey; the seed must give the store's key as the bare multikey (z6Mk…). Fix the \
             seed, or set identity.storeUrl and identity.storeKeys to use another store"
        ),
    })
}

/// The identity store's URL as the executor can use it: unset (no store) or a URL. The agent
/// language reads an empty `storeUrl` as unset, so `""` would leave the language without a
/// store while the executor's resolver names one: the executor refuses to start with it. The
/// error names where the URL came from (`source`).
pub fn check_store_url(url: Option<&str>, source: StoreSource) -> Result<(), String> {
    match url {
        Some(url) if url.trim().is_empty() => Err(match source {
            StoreSource::Config => "identity.storeUrl is empty; give the store's base URL, or \
                                    leave it out for the universe's store"
                .into(),
            StoreSource::Seed => "the universe's bootstrap seed names an empty identity store URL \
                                  (identityStore.url); fix the seed, or set identity.storeUrl \
                                  and identity.storeKeys to use another store"
                .into(),
        }),
        _ => Ok(()),
    }
}

/// Where the identity store's URL or keys came from, so the errors and warnings about them name
/// what the operator can change.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum StoreSource {
    /// The config: `identity.storeUrl` / `identity.storeKeys` (config file, CLI or env). Also
    /// an unset value.
    #[default]
    Config,
    /// The bootstrap seed's `identityStore` (`runtime_service::RuntimeService::identity_store`).
    Seed,
}

/// The identity store this executor uses and the keys it trusts for it, built by
/// [`IdentitySettings::from_config`] from the config and the universe's seed (`Default` is the
/// empty value, no store and no key: for tests).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct IdentitySettings {
    /// The store's base URL; the agent language's `storeUrl` setting. `None`: no store (the
    /// universe has none), so the language answers every identity call `invalid` (`store-url`).
    pub store_url: Option<String>,
    /// The store keys (multikeys) a head must be signed by. Empty: no head is accepted.
    pub store_keys: Vec<String>,
    /// Where `store_url` came from (`Config` when it is unset).
    pub store_url_source: StoreSource,
    /// Where `store_keys` came from (`Config` when they are unset).
    pub store_keys_source: StoreSource,
    /// Whether the config set `identity.storeKeys`, even to an empty list. A production build
    /// refuses it ([`IdentitySettings::check_for`]): an empty list would replace the seed's keys.
    pub store_keys_set: bool,
    /// `identity.allowPrivateSrc`: let a DID URL's `src` reach loopback and private addresses.
    /// Off by default; for tests and local development only.
    pub allow_private_src: bool,
    /// `public_origins`: the origins clients reach this executor at, as configured. A key
    /// statement's `audience` must be one of them (`key_login::Audiences`).
    pub public_origins: Vec<String>,
    /// The API port: without `public_origins`, a key statement's `audience` must be one of the
    /// loopback origins on it.
    pub api_port: Option<u16>,
    /// Whether the API answers on a listener the network reaches
    /// (`Ad4mConfig::listens_on_network`): with it and no `public_origins`, `audiences`
    /// accepts no origin — key login is refused until `public_origins` names them.
    pub network_listener: bool,
}

impl IdentitySettings {
    /// The settings of `config` on the universe whose seed names `seed_store` (its
    /// `identityStore`; `RuntimeService::identity_store` gives a seed without one the store of
    /// the universe this executor was built for). The one place that decides the store and its
    /// keys; the config (`identity.storeUrl`, `identity.storeKeys`: config file, CLI or env) wins
    /// over the seed:
    /// - the URL: `identity.storeUrl`, else the seed's store, else none (no store);
    /// - the keys: `identity.storeKeys` set: exactly those (`[]` too, and for the seed's store
    ///   too); else `identity.storeUrl` set: none (the seed's keys never apply to a configured
    ///   URL); else the seed's keys, else none.
    ///
    /// Each value records where it came from (`store_url_source`, `store_keys_source`), so
    /// [`IdentitySettings::check`], [`missing_store_keys_warning`] and the `no-store-keys`
    /// refusal name the config key or the seed. Without keys [`missing_store_keys_warning`]
    /// warns at start and `identity.publish` / `identity.claimOffer` refuse `no-store-keys`.
    pub fn from_config(
        config: &crate::config::Ad4mConfig,
        seed_store: Option<&crate::runtime_service::IdentityStoreSeed>,
    ) -> Self {
        let (store_url, store_url_source) = match (&config.identity_store_url, seed_store) {
            (Some(url), _) => (Some(url.clone()), StoreSource::Config),
            (None, Some(seed)) => (Some(seed.url.clone()), StoreSource::Seed),
            (None, None) => (None, StoreSource::Config),
        };
        let (store_keys, store_keys_source) = match (
            &config.identity_store_keys,
            &config.identity_store_url,
            seed_store,
        ) {
            (Some(keys), _, _) => (keys.clone(), StoreSource::Config),
            (None, Some(_), _) | (None, None, None) => (vec![], StoreSource::Config),
            (None, None, Some(seed)) => (seed.keys.clone(), StoreSource::Seed),
        };
        IdentitySettings {
            store_url,
            store_keys,
            store_url_source,
            store_keys_source,
            store_keys_set: config.identity_store_keys.is_some(),
            allow_private_src: config.identity_allow_private_src.unwrap_or(false),
            public_origins: config.public_origins.clone().unwrap_or_default(),
            api_port: config.port,
            network_listener: config.listens_on_network(),
        }
    }

    /// The store keys and URL as the executor can use them ([`check_store_keys`],
    /// [`check_store_url`]), the error naming where each came from. Checked at start.
    pub fn check(&self) -> Result<(), String> {
        self.check_for(crate::runtime_service::selected_universe())
    }

    /// [`IdentitySettings::check`] for a build of `universe`. A production build takes its store
    /// from its seed only: a store URL or keys from the config, the command line or the
    /// environment would point it at another universe's store, so it refuses to start with one.
    /// A staging build keeps them for tests and local stores.
    pub fn check_for(&self, universe: ad4m_ldk::universe::Universe) -> Result<(), String> {
        if universe == ad4m_ldk::universe::Universe::Production {
            let set = [
                (self.store_url.is_some() && self.store_url_source == StoreSource::Config)
                    .then_some("storeUrl (AD4M_IDENTITY_STORE_URL)"),
                (self.store_keys_set
                    || (!self.store_keys.is_empty()
                        && self.store_keys_source == StoreSource::Config))
                    .then_some("storeKeys (AD4M_IDENTITY_STORE_KEYS)"),
            ];
            if let Some(setting) = set.into_iter().flatten().next() {
                return Err(format!(
                    "identity.{setting} is set, and this is a production build: it speaks only to \
                     the production identity store its seed names, and no setting changes that. \
                     Remove the setting."
                ));
            }
        }
        check_store_keys(&self.store_keys, self.store_keys_source)?;
        check_store_url(self.store_url.as_deref(), self.store_url_source)?;
        #[cfg(not(target_arch = "wasm32"))]
        self.audiences().map(|_| ())?;
        Ok(())
    }

    /// The origins a key statement may name here: `public_origins` normalised, else the
    /// loopback origins of the API port — and none at all on a network listener without
    /// `public_origins` (`key_login::Audiences::None`). Fails on a configured value that is
    /// no origin.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn audiences(&self) -> Result<key_login::Audiences, String> {
        key_login::Audiences::new(&self.public_origins, self.api_port, self.network_listener)
    }
}

/// The warning logged at start when the executor trusts no store key, naming why
/// ([`no_store_keys_cause`]) and what that costs; `None` with keys. With a store URL it says how
/// to give its key.
pub fn missing_store_keys_warning(settings: &IdentitySettings) -> Option<String> {
    if !settings.store_keys.is_empty() {
        return None;
    }
    let cause = no_store_keys_cause(settings.store_url.as_deref(), settings.store_keys_source);
    let consequence = "so this executor verifies no did:scid record: expressions by a did:scid \
         author are invalid, no device key speaks for a person, and identity.publish and \
         identity.claimOffer refuse with no-store-keys";
    Some(match &settings.store_url {
        None => format!("identity: {cause}, {consequence}."),
        Some(_) => format!(
            "identity: {cause}, {consequence}. Set identity.storeKeys (--identity-store-keys) to \
             the store's Ed25519 multikey."
        ),
    })
}

/// Why the executor trusts no store key, naming where the setting came from: no store at all
/// (no `identity.storeUrl` and no bootstrap seed names an `identityStore`), a store without its
/// keys in the config (`identity.storeKeys` unset or empty), or a seed that names its store
/// without keys. Used by [`missing_store_keys_warning`] and the `no-store-keys` refusal.
pub fn no_store_keys_cause(store_url: Option<&str>, keys_source: StoreSource) -> String {
    match (store_url, keys_source) {
        (None, _) => "this executor has no identity store (identity.storeUrl is unset and no \
                      bootstrap seed names an identityStore)"
            .to_string(),
        (Some(url), StoreSource::Config) => format!(
            "the identity store at {url} is configured without its keys (identity.storeKeys is \
             unset or empty)"
        ),
        (Some(url), StoreSource::Seed) => format!(
            "the universe's bootstrap seed names the identity store at {url} without its keys \
             (identityStore.keys is empty)"
        ),
    }
}

/// Opens the key-log cache in the executor database at `db_path` and starts the module. Called
/// once at startup, after the database opens (on wasm32 the path picks the database backend:
/// the OPFS database file, else `":memory:"` — `web::db`).
pub fn init(db_path: &Path, settings: &IdentitySettings) -> Result<(), CacheError> {
    let mut cache = KelCache::open(db_path, settings.store_keys.clone())?;
    cache.set_fork_listener(Box::new(publish_fork));
    #[cfg(not(target_arch = "wasm32"))]
    cache.set_change_listener(service::change_listener(|| SERVICE.get().cloned()));
    if let Some(warning) = missing_store_keys_warning(settings) {
        log::warn!("{warning}");
    }
    if settings.allow_private_src {
        log::warn!(
            "identity: identity.allowPrivateSrc is set, so a DID URL's src may reach loopback and private addresses"
        );
    }
    let backend: Arc<dyn backend::IdentityBackend> = Arc::new(AgentLanguageBackend);
    let cache = Arc::new(cache);
    let resolver = Arc::new(Resolver::new(
        cache.clone(),
        backend.clone(),
        settings.store_url.as_deref(),
        settings.allow_private_src,
    ));
    #[cfg(not(target_arch = "wasm32"))]
    {
        // `check` refused a bad origin at start; past it, none is accepted.
        let audiences = settings.audiences().unwrap_or_default();
        if audiences == key_login::Audiences::None {
            log::warn!(
                "identity: key login is off: this executor listens on the network and has no \
                 public_origins (--public-origin)"
            );
        }
        let service = IdentityService {
            backend,
            cache: cache.clone(),
            store_url: settings.store_url.clone(),
            store_keys_source: settings.store_keys_source,
            resolver: resolver.clone(),
            challenges: Default::default(),
            inbox: Default::default(),
            audiences,
            connect: connect::Connect::default(),
            main_identity: Default::default(),
        };
        let service = Arc::new(service);
        if SERVICE.set(service.clone()).is_err() {
            log::warn!("identity: the module was started twice; keeping the first");
            return Ok(());
        }
        match tokio::runtime::Handle::try_current() {
            Ok(handle) => {
                // Subscribed here, so no change the cache fires before the task runs is lost.
                let changes = service.cache.subscribe();
                handle.spawn(run_recheck(service.cache.clone(), changes));
                handle.spawn(inbox::run_pull(service.clone()));
                // The key sessions' watcher too: `load_local_identities` replays the held
                // verdicts before the spawned task may first run. It waits for the main
                // agent's DID first — its `agent_speaks` reads it and `AgentService` is not
                // yet initialised — and the subscription, made here before the spawn, holds
                // what fires meanwhile.
                let changes = service.cache.subscribe();
                handle.spawn(key_login::run_key_session_watch(
                    service,
                    changes,
                    crate::agent::agent_ready(),
                ));
            }
            Err(_) => log::error!(
                "identity: no runtime for the re-check of links, the inbox pull and key sessions"
            ),
        }
    }
    #[cfg(target_arch = "wasm32")]
    {
        if STARTED
            .set(Started {
                cache: cache.clone(),
                resolver,
                backend,
                store_url: settings.store_url.clone(),
            })
            .is_err()
        {
            log::warn!("identity: the module was started twice; keeping the first");
            return Ok(());
        }
        // Subscribed here, so no change the cache fires before the task runs is lost. The
        // re-check of links runs on the event loop; there is no inbox pull and no key
        // session watch in the web executor.
        let changes = cache.subscribe();
        crate::rt::spawn(run_recheck(cache.clone(), changes));
    }
    Ok(())
}

/// How often links whose signer's log could not be read are checked again.
pub const RECHECK_EVERY: Duration = Duration::from_secs(60);

/// The re-check of stored links: the links of each key whose verdict the cache changed (a
/// revocation, a key a log lists for the first time), and every [`RECHECK_EVERY`] the links
/// that could not be checked. When the receiver lags, the changes it missed are made up
/// for by [`lag_scopes`], which sweeps the marks the cache journaled as well as the key
/// map, so a lost change of a log the map's bound dropped is found anyway. Each re-check
/// judges a link again from the key map and rewrites it only when its verdict or person
/// changed, so it is idempotent.
async fn run_recheck(
    cache: Arc<KelCache>,
    mut changes: tokio::sync::broadcast::Receiver<verdict::VerdictChange>,
) {
    use tokio::sync::broadcast::error::{RecvError, TryRecvError};
    // The stored links are there to re-judge once the perspectives are open. Every log the
    // cache holds is read into the key map then: each key that no longer counts fires a change
    // (a log the map did not hold), so a link stored `valid` by a device revoked while this
    // executor was down is re-judged though its log may never be read again otherwise.
    crate::perspectives::opened().await;
    match cache.load_held().await {
        Ok(read) => log::debug!("identity: read {read} key logs for the re-check"),
        Err(e) => log::warn!("identity: could not list the cached key logs: {e}"),
    }
    // A key a log ended while this executor was down (or whose change was lost) is removed from
    // the wallet now.
    #[cfg(not(target_arch = "wasm32"))]
    tokio::spawn({
        let cache = cache.clone();
        async move { unlink::sweep_dead_keys(&cache).await }
    });
    let mut tick = crate::rt::time::interval(RECHECK_EVERY);
    #[cfg(not(target_arch = "wasm32"))]
    tick.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
    // The id of the last journaled mark a lag recovery already swept ([`lag_scopes`]).
    let mut marks_swept = 0;
    // Signers whose re-check failed in some perspective: asked again on the next tick.
    let mut failed: BTreeSet<String> = BTreeSet::new();
    // A lag recovery's sweep of the links stored with a person failed somewhere: run again on
    // the next tick.
    #[cfg(not(target_arch = "wasm32"))]
    let mut logged_failed = false;
    // A persisted link verdict is not final for a listed signer: its log may have moved
    // while the web executor was off, and `load_held` reads only what the cache already
    // holds. One sweep of the links stored with a person refreshes each one's log — every
    // log is past `ADMIT_FRESHNESS` at start — and re-judges their links, so a revocation
    // or expiry that landed while away is caught. Native's service refreshes the logs it
    // watches all the time; the tab refreshes them here, retried on the next tick when it
    // fails, as the lag path's sweep is.
    #[cfg(target_arch = "wasm32")]
    let mut logged_failed =
        !crate::perspectives::recheck_links(&crate::perspectives::Recheck::Logged).await;
    loop {
        tokio::select! {
            change = changes.recv() => {
                let mut signers = BTreeSet::new();
                let mut lagged = false;
                match change {
                    Ok(change) => {
                        #[cfg(not(target_arch = "wasm32"))]
                        unlink::end_sessions_of(&change);
                        signers.insert(format!("did:key:{}", change.key));
                        loop {
                            match changes.try_recv() {
                                Ok(change) => {
                                    #[cfg(not(target_arch = "wasm32"))]
                                    unlink::end_sessions_of(&change);
                                    signers.insert(format!("did:key:{}", change.key));
                                }
                                Err(TryRecvError::Lagged(_)) => lagged = true,
                                Err(TryRecvError::Empty) | Err(TryRecvError::Closed) => break,
                            }
                        }
                    }
                    Err(RecvError::Lagged(_)) => lagged = true,
                    Err(RecvError::Closed) => return,
                }
                // A change the receiver lost may have ended a local agent's key: check every
                // local agent against its own trusted log.
                #[cfg(not(target_arch = "wasm32"))]
                if lagged {
                    tokio::spawn({
                        let cache = cache.clone();
                        async move { unlink::sweep_dead_keys(&cache).await }
                    });
                }
                let scopes = if lagged {
                    let (scopes, swept) = lag_scopes(&cache, signers, marks_swept).await;
                    marks_swept = swept;
                    retire_spent_marks(&cache, marks_swept);
                    scopes
                } else {
                    vec![crate::perspectives::Recheck::Signers(signers)]
                };
                for scope in scopes {
                    if !crate::perspectives::recheck_links(&scope).await {
                        match scope {
                            crate::perspectives::Recheck::Signers(signers) => {
                                failed.extend(signers)
                            }
                            crate::perspectives::Recheck::Logged => logged_failed = true,
                            crate::perspectives::Recheck::CantCheck => {}
                        }
                    }
                }
            }
            _ = tick.tick() => {
                let signers = std::mem::take(&mut failed);
                if !signers.is_empty() {
                    let scope = crate::perspectives::Recheck::Signers(signers);
                    if !crate::perspectives::recheck_links(&scope).await {
                        if let crate::perspectives::Recheck::Signers(signers) = scope {
                            failed = signers;
                        }
                    }
                }
                if logged_failed {
                    logged_failed =
                        !crate::perspectives::recheck_links(&crate::perspectives::Recheck::Logged)
                            .await;
                }
                crate::perspectives::recheck_links(&crate::perspectives::Recheck::CantCheck).await;
            }
        }
    }
}

/// Deletes the journal rows the lag recovery swept ([`KelCache::retire_marks`]). A failure
/// only logs; the rows go with the next call.
pub(crate) fn retire_spent_marks(cache: &KelCache, marks_swept: u64) {
    if let Err(e) = cache.retire_marks(marks_swept) {
        log::warn!("identity: could not retire the spent journal marks: {e}");
    }
}

/// The re-checks after the receiver lagged (changes were missed): the links of `signers`
/// (the changes it did receive), of every key the map lists, and of every key journaled
/// past the mark `since` ([`KelCache::marked_since`]) — a lost change may belong to a log
/// the map's bound dropped (a start-up load past the bound overflows the change buffer
/// too), and the marks still name its keys, so a link stored `valid` with no person is
/// found whether or not the log is still held. The journaled logs are read back into the
/// map first, so the links are judged with them. Then every link stored with a person: a
/// stored person names the log, which the re-check reads back from the cache
/// ([`read_logs_of`]). The id answered beside the scopes is where the next sweep starts.
pub(crate) async fn lag_scopes(
    cache: &KelCache,
    mut signers: BTreeSet<String>,
    since: u64,
) -> (Vec<crate::perspectives::Recheck>, u64) {
    signers.extend(
        cache::global_key_map()
            .listed_keys()
            .into_iter()
            .map(|key| format!("did:key:{key}")),
    );
    // The head is read before the marks: a mark written while this sweep runs lies above
    // it, so the next sweep reads it and `retire_marks` never deletes it unread.
    let swept = cache.last_mark().unwrap_or_else(|e| {
        log::warn!("identity: could not read the change journal's head: {e}");
        since
    });
    match cache.marked_since(since) {
        Ok(marks) => {
            let mut logs = BTreeSet::new();
            for (key, scid) in &marks {
                signers.insert(format!("did:key:{key}"));
                logs.insert(scid.clone());
            }
            for scid in logs {
                if let Err(e) = cache.trusted(&scid).await {
                    log::warn!(
                        "identity: could not read the journaled log {scid} for the lag recovery: {e}"
                    );
                }
            }
        }
        Err(e) => log::warn!("identity: could not read the journaled key changes: {e}"),
    }
    (
        vec![
            crate::perspectives::Recheck::Signers(signers),
            crate::perspectives::Recheck::Logged,
        ],
        swept,
    )
}

/// The verdict of a signed expression (a link) and its person, from the executor's key map,
/// with no I/O ([`resolver::check_signed_with`]). No space order is known here: a link by a
/// key revoked after its anchor is `flagged` ([`check_signed_entered`] for the one order the
/// executor does know).
pub fn check_signed<T: serde::Serialize>(expr: &Expression<T>) -> CheckedLink {
    resolver::check_signed_with(expr, &cache::global_key_map(), None, now())
}

/// [`check_signed`] with what the caller knows of the order: `Some(false)` for a link this
/// executor held as `valid` before the signer's revocation reached its key map (the link store
/// at a re-judgement), `Some(true)` for one that arrived after, `None` when nothing is known.
/// `received_at`: when this executor first received the statement the link's proof signs (unix
/// ms), from the link store's receipt of that key and signature; a revoke's `since` reads it.
pub fn check_signed_entered<T: serde::Serialize>(
    expr: &Expression<T>,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
) -> CheckedLink {
    resolver::check_signed_with_provenance(
        expr,
        &cache::global_key_map(),
        entered_after_revoke,
        received_at,
        now(),
        |_| false,
    )
}

/// [`check_signed_entered`] for the bulk import ([`resolver::check_signed_import_with`]):
/// `signers` is what the import read about its file's signers before this judgement.
pub fn check_signed_import<T: serde::Serialize>(
    expr: &Expression<T>,
    signers: &resolver::ImportSigners,
    received_at: Option<u64>,
) -> CheckedLink {
    resolver::check_signed_import_with(expr, &cache::global_key_map(), signers, received_at, now())
}

/// [`check_signed_entered`] for a link this executor signs during the call that writes it —
/// the paths that create the proof (`perspective.addLink`, `perspective.addLinks`,
/// `perspective.linkMutations`, `perspective.updateLink`, a `commitBatch`, and every write
/// through them). A link one of this executor's own agents signed ([`is_local_agent`]) needs
/// no head the store confirmed within the window, since no revocation this executor has not
/// seen can be at stake for a link it signs now. A link a caller hands in already signed
/// (`perspective.addLinkExpression`, `import_perspective`, a migration) is checked as one
/// from a peer, whichever key signed it — the exemption is the write's, not the key's: the
/// same key, copied and revoked, may have signed it elsewhere.
pub fn check_signed_own<T: serde::Serialize>(
    expr: &Expression<T>,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
) -> CheckedLink {
    resolver::check_signed_with_provenance(
        expr,
        &cache::global_key_map(),
        entered_after_revoke,
        received_at,
        now(),
        is_local_agent,
    )
}

/// Whether `did` is one of this executor's agents: the main agent, or a managed user's. Reads
/// no lock that panics: before the agent service or the database opens, `false`.
pub(crate) fn is_local_agent(did: &str) -> bool {
    let main = crate::agent::AgentService::global_instance()
        .lock()
        .ok()
        .and_then(|agent| agent.as_ref().and_then(|agent| agent.did.clone()));
    main.as_deref() == Some(did)
        || crate::db_backend::db_backend()
            .get_user_by_did(did)
            .ok()
            .flatten()
            .is_some()
}

/// Puts the trusted logs of `people` (the persons stored links carry) back into the key map
/// where its bound dropped them ([`Resolver::read_logs`]), before those links are judged again.
/// `Err` when a log the cache holds could not be read: the links it names are judged without
/// it, so the caller's re-check is incomplete and runs again.
pub async fn read_logs_of(people: &[&str]) -> Result<(), String> {
    if people.is_empty() {
        return Ok(());
    }
    match current_resolver() {
        Some(resolver) => resolver.read_logs(people).await,
        None => Ok(()),
    }
}

/// Fills the key map for the signers of `links` before they are checked and stored: the key
/// index and the logs it names, through the agent language. Does nothing before [`init`].
/// A listed signer's log is also refreshed when the store last confirmed its head more than
/// [`resolver::ADMIT_FRESHNESS`] ago, which is what the receipt paths lean on before they
/// re-judge carried links under the same window a live write is admitted under.
///
/// Keep the returned hold until `links` are judged: while it lives a signer the prepare got no
/// answer for is pending ([`cache::KeyMap::hold`]), so its link is `CantCheck`, however long
/// the prepare took.
pub async fn prepare_link_signers(links: &[LinkExpression]) -> cache::PendingHold {
    prepare_signers(&signers_to_prepare(links)).await
}

/// [`prepare_link_signers`] for `(did:key, anchor)` pairs the caller already selected (the
/// signers of a telepresence signal and its links).
pub async fn prepare_signers(signers: &[(String, Option<u64>)]) -> cache::PendingHold {
    match current_resolver() {
        Some(resolver) => resolver.prepare(signers).await,
        None => cache::PendingHold::none(),
    }
}

/// The resolver that reads signers' logs: the started module's, `None` before [`init`].
pub(crate) fn current_resolver() -> Option<Arc<Resolver>> {
    #[cfg(test)]
    if let Ok(resolver) = TEST_RESOLVER.try_with(Arc::clone) {
        return Some(resolver);
    }
    started_resolver()
}

#[cfg(test)]
tokio::task_local! {
    /// Test-only: the resolver [`current_resolver`] answers inside [`with_test_resolver`],
    /// in place of the one [`init`] puts in [`SERVICE`]. Scoped to one test's task, so a test
    /// can drive an entry point through the prepare step on a fake store without setting the
    /// process-wide `SERVICE` (a `OnceLock`) under every other test in the binary.
    static TEST_RESOLVER: Arc<Resolver>;
}

/// Test-only: runs `fut` with `resolver` standing in for the started module's resolver
/// ([`current_resolver`]).
#[cfg(test)]
pub(crate) async fn with_test_resolver<F: std::future::Future>(
    resolver: Arc<Resolver>,
    fut: F,
) -> F::Output {
    TEST_RESOLVER.scope(resolver, fut).await
}

/// The `(did:key, anchor)` pairs of `links` worth asking the key index about: those whose
/// signature holds for their own `author`. A link whose signature fails is `invalid` whatever
/// any log says ([`verdict::judge`]), so a peer sending well-formed DIDs with bad signatures
/// costs no lookup; the signature check is local.
pub(crate) fn signers_to_prepare(links: &[LinkExpression]) -> Vec<(String, Option<u64>)> {
    links
        .iter()
        .filter(|l| {
            // The same bytes `LinkExpression::check` verifies: the normalised data.
            let expr = Expression::<crate::types::Link> {
                author: l.author.clone(),
                timestamp: l.timestamp.clone(),
                data: l.data.normalize(),
                proof: l.proof.clone(),
            };
            crate::agent::signatures::signature_holds(&expr)
        })
        .map(|l| (l.author.clone(), l.proof.anchor))
        .collect()
}

#[cfg(test)]
mod prepare_tests {
    use super::signers_to_prepare;
    use crate::agent::signatures::TestSigner;
    use crate::types::{Link, LinkExpression};

    /// A peer floods a diff with well-formed `did:key` authors and empty or wrong signatures:
    /// none of them reaches the key index. Only a link that verifies against its author does.
    #[test]
    fn only_a_link_whose_signature_holds_is_prepared() {
        let link = |n: u32| Link {
            source: "a".into(),
            predicate: Some("p".into()),
            target: format!("t{n}"),
        };
        let signed: LinkExpression = TestSigner::generate().sign(link(0)).into();
        let mut unsigned: LinkExpression = TestSigner::generate().sign(link(1)).into();
        unsigned.proof.signature = String::new();
        let mut forged: LinkExpression = TestSigner::generate().sign(link(2)).into();
        forged.author = TestSigner::generate().did;
        let mut re_anchored: LinkExpression = TestSigner::generate().sign(link(3)).into();
        re_anchored.proof.anchor = Some(4);
        assert_eq!(
            signers_to_prepare(&[signed.clone(), unsigned, forged, re_anchored]),
            vec![(signed.author, None)]
        );
    }
}

/// The anchor of a link that the local agent `agent_did` signs now: the trusted seq of its
/// identity's log, when the agent is bound to an identity (`identity_agents`) and that log
/// lists its key as a device key up to that seq. `None` otherwise: the link carries no anchor.
///
/// Read from the key map, with no I/O: the logs of local identities are loaded at start
/// ([`load_local_identities`]) and never leave the map, and each accepted head replaces its
/// log there, so a link signed after a newer head is accepted carries the new anchor.
pub fn anchor_for(agent_did: &str) -> Option<u64> {
    let cache = started_cache()?;
    let scid = crate::db_backend::db_backend()
        .agent_identity(agent_did)
        .ok()
        .flatten()?;
    anchor_in(cache.key_map(), agent_did, &scid)
}

/// [`anchor_for`] of `agent_did` bound to `scid`, from `key_map`.
fn anchor_in(key_map: &cache::KeyMap, agent_did: &str, scid: &str) -> Option<u64> {
    let log = key_map.log(scid)?;
    let key = resolver::multikey_of(agent_did)?;
    let id = log.state.device_key_id_of(&key.to_string())?;
    log.state
        .keys
        .get(id)
        .is_some_and(|r| r.added <= log.trusted)
        .then_some(log.trusted)
}

/// Loads the trusted log of every identity a local agent speaks for into the key map and pins
/// it there ([`KelCache::keep_local`]), so [`anchor_for`] knows it from the first link. Called
/// once at startup, after [`init`] and before the API and the perspectives start. A log that
/// cannot be read is logged and skipped: links then carry no anchor until its next accepted
/// head.
pub async fn load_local_identities() {
    let Some(cache) = started_cache() else {
        return;
    };
    let scids = match crate::db_backend::db_backend().local_identities() {
        Ok(scids) => scids,
        Err(e) => {
            log::warn!("identity: could not read the local identities: {e}");
            return;
        }
    };
    keep_local_all(&cache, &scids).await;
    // The keys whose unlink is pending stay fenced from the first signature, then the unlink is
    // finished (when the wallet is still locked, at its unlock).
    #[cfg(not(target_arch = "wasm32"))]
    {
        match crate::db_backend::db_backend().unlink_intents() {
            Ok(intents) => {
                crate::agent::fence::load(intents.into_iter().map(|(did, _)| did));
            }
            Err(e) => log::warn!("identity: could not read the pending unlinks: {e}"),
        }
        resume_pending_unlinks();
    }
}

/// Finishes the pending unlinks of this executor's agents on their own task (see
/// [`IdentityService::resume_pending`]). Called at start and when the wallet unlocks; does
/// nothing without a runtime or an identity module. The web executor has no unlinks, so there
/// it is a no-op.
#[cfg(not(target_arch = "wasm32"))]
pub fn resume_pending_unlinks() {
    let (Some(service), Ok(handle)) = (
        SERVICE.get().cloned(),
        tokio::runtime::Handle::try_current(),
    ) else {
        return;
    };
    handle.spawn(async move { service.resume_pending().await });
}

/// The web executor's no-op of [`resume_pending_unlinks`]: it has no unlinks (the `identity.*`
/// calls do not exist there).
#[cfg(target_arch = "wasm32")]
pub fn resume_pending_unlinks() {}

async fn keep_local_all(cache: &KelCache, scids: &[String]) {
    for scid in scids {
        match cache.keep_local(scid).await {
            Ok(true) => {}
            Ok(false) => log::warn!(
                "identity: no trusted log of the local identity {scid} yet; its links carry no anchor until its next accepted head"
            ),
            Err(e) => log::warn!(
                "identity: the log of the local identity {scid} is unreadable ({e}); its links carry no anchor until its next accepted head"
            ),
        }
    }
}

/// The module, once [`init`] ran.
#[cfg(not(target_arch = "wasm32"))]
pub fn service() -> Result<Arc<IdentityService>, WsRpcError> {
    SERVICE.get().cloned().ok_or_else(|| WsRpcError {
        data: None,
        code: 503,
        message: "unavailable: the identity module has not started".into(),
    })
}

/// The module, once [`init`] ran. The web executor keeps no `IdentityService` — its link
/// path runs on `STARTED` — so only `identity.status` is served (over `STARTED`,
/// [`status`]); callers reaching for the service itself get the native "not started"
/// answer, naming the web executor.
#[cfg(target_arch = "wasm32")]
pub fn service() -> Result<Arc<service::IdentityService>, WsRpcError> {
    Err(WsRpcError {
        data: None,
        code: 503,
        message: crate::web::stubs::NotAvailable("the identity service").to_string(),
    })
}

/// `identity.status` on wasm32: the same answer `IdentityService::status` builds on
/// native, over `STARTED` — the device key from the wallet, the binding from
/// `identity_agents`, the log's key record, head, forks and store position from the
/// cache. The refresh asks the agent language, so a web executor without one answers
/// from the cache alone.
#[cfg(target_arch = "wasm32")]
pub async fn status(
    agent: &crate::agent::AgentContext,
) -> Result<types::IdentityStatus, WsRpcError> {
    let started = STARTED.get().ok_or_else(|| WsRpcError {
        data: None,
        code: 503,
        message: "unavailable: the identity module has not started".into(),
    })?;
    let (agent_did, key) = device::device_key(agent).map_err(WsRpcError::internal)?;
    let enc = device::enc_key_of(&key).map_err(WsRpcError::internal)?;
    let mut status = types::IdentityStatus {
        did: None,
        device_key: key.clone(),
        device_enc: enc,
        key_id: None,
        revoked: None,
        unlinked: None,
        head: None,
        fork: None,
        store_behind: None,
        newer_format: None,
        store: started.store_url.as_ref().map(|url| types::StoreInfo {
            url: url.clone(),
            trusted: started.cache.trusts_a_store(),
            protocol: None,
            outdated: false,
        }),
    };
    let Some(scid) = db(|db| db.agent_identity(&agent_did))? else {
        return Ok(status);
    };
    status.did = Some(ad4m_identity_core::did_of(&scid));
    // One refresh: its error says whether the log holds a later format; the other fields
    // come from the cache, also when it holds no log.
    let refreshed = started.cache.refresh(started.backend.as_ref(), &scid).await;
    let chain = match refreshed {
        Ok(chain) => Some(chain),
        Err(e) => {
            if let Some((seq, format)) = e.later_format() {
                status.newer_format = Some(types::NewerFormat { seq, format });
            }
            let cached = started.cache.chain(&scid).await.map_err(cache_error)?;
            if cached.is_none()
                && status.newer_format.is_none()
                && !matches!(e, CacheError::NotFound)
            {
                return Err(cache_error(e));
            }
            log::info!("identity: refresh of {scid} failed ({e}); answering from the cache");
            cached
        }
    };
    if let Some(chain) = chain {
        let state = chain.state();
        status.key_id = state.key_id_of(&key).cloned();
        let record = status.key_id.as_ref().and_then(|id| state.keys.get(id));
        status.revoked = record.and_then(|record| record.revoked);
        status.unlinked = record.and_then(|record| record.unlinked);
    }
    if let Some(head) = started.cache.accepted_head(&scid).map_err(cache_error)? {
        status.head = Some(mirror_head(&head)?);
    }
    status.fork = first_fork(&started.cache.forks(&scid).await.map_err(cache_error)?);
    status.store_behind = started.cache.store_behind(&scid);
    Ok(status)
}

/// `identity-fork`, to the sessions of the identity's local agents, when the cache finds two
/// logs for one identity.
fn publish_fork(did: &str, fork: &ad4m_identity_core::ForkEvidence) {
    let scid = cache::scid_from(did).to_string();
    let agents = crate::db_backend::db_backend()
        .agents_of_identity(&scid)
        .unwrap_or_else(|e| {
            log::error!("identity-fork: could not read the identity's agents: {e}");
            vec![]
        });
    let payload = IdentityForkEvent {
        did: did.to_string(),
        seq: fork.seq,
        ours: fork.ours.clone(),
        theirs: fork.theirs.clone(),
    };
    let event = Event::new(Topic::IdentityFork, Audience::Dids(agents), payload);
    let publish = async move {
        crate::pubsub::get_global_pubsub()
            .await
            .publish_event(event);
    };
    #[cfg(not(target_arch = "wasm32"))]
    match tokio::runtime::Handle::try_current() {
        Ok(handle) => {
            handle.spawn(publish);
        }
        Err(_) => log::error!("identity-fork: no runtime to publish on"),
    }
    #[cfg(target_arch = "wasm32")]
    crate::rt::spawn(publish);
}

/// Writes the agent language's `storeUrl` and `storeKeys` settings from [`IdentitySettings`]
/// (the config's store, else the universe seed's) before the language loads (it reads
/// `languages/<address>/settings.json` at load). Called on every start: no store removes
/// `storeUrl` (the language has no default, so every identity call answers `invalid`
/// `store-url`), and empty `IdentitySettings::store_keys` removes `storeKeys` (the language
/// then trusts no head), so nothing an earlier run wrote stays in force. Other settings stay.
///
/// The file is replaced atomically (a temporary file in the same directory, then a rename), so
/// a failure leaves the old file as it was. An error means the settings may not be in force:
/// the caller must not load the agent language then (see
/// `LanguageController::install_agent_language`).
#[cfg(not(target_arch = "wasm32"))]
pub fn write_agent_language_settings(
    languages_dir: &Path,
    agent_language: &str,
    settings: &IdentitySettings,
) -> std::io::Result<()> {
    let dir = languages_dir.join(agent_language);
    std::fs::create_dir_all(&dir)?;
    let path = dir.join("settings.json");
    let mut fields = match std::fs::read_to_string(&path) {
        Ok(text) => serde_json::from_str::<serde_json::Map<String, serde_json::Value>>(&text)
            .unwrap_or_default(),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => serde_json::Map::new(),
        Err(e) => return Err(e),
    };
    match &settings.store_url {
        Some(url) => {
            fields.insert("storeUrl".into(), url.clone().into());
        }
        None => {
            fields.remove("storeUrl");
        }
    }
    if settings.store_keys.is_empty() {
        fields.remove("storeKeys");
    } else {
        fields.insert("storeKeys".into(), settings.store_keys.clone().into());
    }
    replace_file(&path, serde_json::to_string(&fields)?.as_bytes())
}

/// Writes `bytes` to a new file beside `path`, syncs it and renames it over `path`; on any
/// failure the new file is removed and `path` is untouched.
#[cfg(not(target_arch = "wasm32"))]
fn replace_file(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    use std::io::Write;
    let dir = path
        .parent()
        .ok_or_else(|| std::io::Error::other("the settings file has no directory"))?;
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    let temp = dir.join(format!(".settings.json.{}.{nanos}.tmp", std::process::id()));
    let written = (|| {
        let mut file = std::fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&temp)?;
        file.write_all(bytes)?;
        file.sync_all()?;
        std::fs::rename(&temp, path)
    })();
    if written.is_err() {
        let _ = std::fs::remove_file(&temp);
    }
    written
}

/// The identity settings from the executor's global config and the loaded network seed
/// ([`IdentitySettings::from_config`]). On wasm32 the boot's own seed is read instead
/// (`web::boot` calls [`IdentitySettings::from_config`] with it).
#[cfg(not(target_arch = "wasm32"))]
pub fn settings_from_config() -> IdentitySettings {
    let seed_store = crate::runtime_service::RuntimeService::seed_identity_store();
    crate::config::GLOBAL_AD4M_CONFIG
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .as_ref()
        .map(|config| IdentitySettings::from_config(config, seed_store.as_ref()))
        .unwrap_or_else(|| {
            IdentitySettings::from_config(
                &crate::config::Ad4mConfig::unprepared(),
                seed_store.as_ref(),
            )
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use ad4m_identity_core::build::Signer;
    use cache::tests::{accept_signed, on_file, store_key, trusting, TestLog};

    fn agent_of(log: &TestLog) -> String {
        format!("did:key:{}", log.device.key())
    }

    /// Adds a second device key to `log` at the next seq; the agent's d1 stays.
    fn add_device(log: &mut TestLog, seed: u8) {
        use ad4m_identity_core::build::{add_unsigned, cosign};
        use ad4m_identity_core::{DeviceKey, KeyLife};
        let added = ed25519_dalek::SigningKey::from_bytes(&[seed; 32]);
        let chain = log.chain();
        let device = DeviceKey {
            id: chain.state().next_device_id(),
            sign: added.key(),
            enc: ad4m_identity_core::encode_x25519_multikey(&[seed; 32]),
            life: KeyLife::Bot,
        };
        let mut event = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
        cosign(&mut event, "m0", &log.master).unwrap();
        log.events.push(event);
    }

    /// After the receiver lags, the journaled marks name every key whose verdict changed —
    /// including of a log the key map's bound dropped before the recovery — so the re-check
    /// finds its stored links though none carries a person ([`lag_scopes`]).
    #[tokio::test]
    async fn the_lag_recovery_sweeps_the_journaled_keys_the_map_dropped() {
        let mut log = TestLog::new(70);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        let signer = agent_of(&log);
        // The bound evicts the log before the recovery runs.
        cache.key_map().forget(&log.scid());
        let (scopes, swept) = lag_scopes(&cache, BTreeSet::new(), 0).await;
        let signers = scopes
            .iter()
            .find_map(|scope| match scope {
                crate::perspectives::Recheck::Signers(signers) => Some(signers),
                _ => None,
            })
            .unwrap();
        assert!(
            signers.contains(&signer),
            "the journaled mark names the revoked key"
        );
        // Marks at or before `swept` are not swept again.
        assert!(
            cache.marked_since(swept).unwrap().is_empty(),
            "already swept"
        );
    }

    /// A key reported changed twice (a second head, or the log evicted and read back while
    /// the key stays revoked) leaves one journal row, not one per report.
    #[tokio::test]
    async fn a_repeated_mark_of_a_key_leaves_one_row() {
        let mut log = TestLog::new(80);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        let key = log.device.key().to_string();
        let rows_of_key =
            |cache: &KelCache| cache.mark_rows().into_iter().filter(|r| r.1 == key).count();
        assert_eq!(rows_of_key(&cache), 1, "one row for the revocation");
        // Evicted and read back: the load reports the revoked key again.
        for _ in 0..2 {
            cache.key_map().forget(&log.scid());
            cache.trusted(&log.scid()).await.unwrap();
        }
        assert_eq!(
            rows_of_key(&cache),
            1,
            "the reload marks it again: no new row"
        );
    }

    /// Marks go once the lag sweep passed them, and a later change is journaled afresh.
    #[tokio::test]
    async fn spent_marks_are_retired_and_the_rest_kept() {
        let mut log = TestLog::new(81);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        let changes = cache.mark_rows().len();
        assert!(changes > 0, "the revocation is journaled");

        // No sweep ran: nothing goes.
        assert_eq!(cache.retire_marks(0).unwrap(), 0);
        assert_eq!(cache.mark_rows().len(), changes);
        // A sweep passed them: the journal is empty.
        let (_, swept) = lag_scopes(&cache, BTreeSet::new(), 0).await;
        retire_spent_marks(&cache, swept);
        assert!(cache.mark_rows().is_empty());
        // A later change is journaled afresh and found past the sweep's mark.
        cache.key_map().forget(&log.scid());
        cache.trusted(&log.scid()).await.unwrap();
        assert!(!cache.marked_since(swept).unwrap().is_empty());
    }

    /// The anchor of a bound agent is its log's trusted seq, read from the key map with no
    /// `await`; after a newer head is accepted, a link signed then carries the new seq.
    #[tokio::test]
    async fn the_anchor_is_the_trusted_seq_and_follows_a_newer_head() {
        let mut log = TestLog::new(61);
        let cache = trusting();
        let agent = agent_of(&log);
        assert_eq!(anchor_in(cache.key_map(), &agent, &log.scid()), None);
        accept_signed(&cache, &log.events).await;
        assert_eq!(anchor_in(cache.key_map(), &agent, &log.scid()), Some(0));

        add_device(&mut log, 62);
        // Events with no store head move nothing.
        cache.ingest(&log.scid(), &log.events[1..]).await.unwrap();
        assert_eq!(anchor_in(cache.key_map(), &agent, &log.scid()), Some(0));
        accept_signed(&cache, &log.events).await;
        assert_eq!(anchor_in(cache.key_map(), &agent, &log.scid()), Some(1));
    }

    /// A key the log lists only as its master, or not at all, signs with no anchor.
    #[tokio::test]
    async fn only_a_listed_device_key_gets_an_anchor() {
        let log = TestLog::new(63);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        let master = format!("did:key:{}", log.master.key());
        assert_eq!(anchor_in(cache.key_map(), &master, &log.scid()), None);
        let stranger = format!("did:key:{}", TestLog::new(64).device.key());
        assert_eq!(anchor_in(cache.key_map(), &stranger, &log.scid()), None);
    }

    /// After a restart the key map is empty; the startup load puts every local identity's
    /// trusted log there, so the anchor is known with no read by the signer. A log that cannot
    /// be loaded is skipped.
    #[tokio::test]
    async fn the_startup_load_makes_the_anchor_known() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let log = TestLog::new(65);
        {
            let cache = on_file(&path, vec![store_key().multikey()]);
            accept_signed(&cache, &log.events).await;
        }
        let cache = on_file(&path, vec![store_key().multikey()]);
        let agent = agent_of(&log);
        assert_eq!(anchor_in(cache.key_map(), &agent, &log.scid()), None);
        let unknown = TestLog::new(66).scid();
        keep_local_all(&cache, &[unknown, log.scid()]).await;
        assert_eq!(anchor_in(cache.key_map(), &agent, &log.scid()), Some(0));
    }

    #[test]
    fn the_store_url_reaches_the_agent_languages_settings_and_keeps_the_others() {
        let dir = tempfile::tempdir().unwrap();
        let settings = IdentitySettings {
            store_url: Some("http://127.0.0.1:9".into()),
            ..Default::default()
        };
        write_agent_language_settings(dir.path(), "QmAgent", &settings).unwrap();
        let path = dir.path().join("QmAgent").join("settings.json");
        let read = || -> serde_json::Value {
            serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap()
        };
        assert_eq!(read()["storeUrl"], "http://127.0.0.1:9");

        std::fs::write(&path, r#"{"storagePath": "/x", "storeUrl": "old"}"#).unwrap();
        write_agent_language_settings(dir.path(), "QmAgent", &settings).unwrap();
        assert_eq!(read()["storeUrl"], "http://127.0.0.1:9");
        assert_eq!(read()["storagePath"], "/x");

        // No store: the earlier run's URL goes, so the language has none; other settings stay.
        write_agent_language_settings(dir.path(), "QmAgent", &IdentitySettings::default()).unwrap();
        assert!(read().get("storeUrl").is_none(), "{}", read());
        assert_eq!(read()["storagePath"], "/x");
    }

    /// `identity.storeKeys` becomes the language's `storeKeys`, and goes when unset.
    #[test]
    fn the_store_keys_reach_the_agent_languages_settings_and_go_when_unset() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("QmAgent").join("settings.json");
        let read = || -> serde_json::Value {
            serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap()
        };
        let settings = IdentitySettings {
            store_url: Some("http://127.0.0.1:9".into()),
            store_keys: vec!["z6MkA".into(), "z6MkB".into()],
            ..Default::default()
        };
        write_agent_language_settings(dir.path(), "QmAgent", &settings).unwrap();
        assert_eq!(read()["storeKeys"], serde_json::json!(["z6MkA", "z6MkB"]));

        let without_keys = IdentitySettings {
            store_keys: vec![],
            ..settings
        };
        write_agent_language_settings(dir.path(), "QmAgent", &without_keys).unwrap();
        assert!(read().get("storeKeys").is_none(), "{}", read());
        assert_eq!(read()["storeUrl"], "http://127.0.0.1:9");
    }

    /// An empty store URL is refused (the language would read it as unset); unset and a URL
    /// pass. The error names where the URL came from: `identity.storeUrl`, or the seed.
    #[test]
    fn an_empty_store_url_is_refused() {
        for source in [StoreSource::Config, StoreSource::Seed] {
            assert!(check_store_url(Some(""), source).is_err());
            assert!(check_store_url(Some("  "), source).is_err());
            assert!(check_store_url(None, source).is_ok());
            assert!(check_store_url(Some("https://store.example"), source).is_ok());
        }
        let configured = check_store_url(Some(""), StoreSource::Config).unwrap_err();
        assert!(
            configured.starts_with("identity.storeUrl is empty"),
            "{configured}"
        );
        let seeded = check_store_url(Some(""), StoreSource::Seed).unwrap_err();
        assert!(seeded.contains("bootstrap seed"), "{seeded}");
        assert!(seeded.contains("identityStore.url"), "{seeded}");
        assert!(!seeded.contains("identity.storeUrl is empty"), "{seeded}");
    }

    /// Without store keys the executor warns at start: with a store URL, naming the store and
    /// `identity.storeKeys`; without a store, saying the universe has none. With keys it says
    /// nothing.
    #[test]
    fn empty_store_keys_warn_naming_the_cause_and_the_consequence() {
        let configured =
            missing_store_keys_warning(&store_url("https://store.example")).expect("a warning");
        assert!(configured.contains("https://store.example"), "{configured}");
        assert!(
            configured.contains("verifies no did:scid record"),
            "{configured}"
        );
        assert!(configured.contains("identity.storeKeys"), "{configured}");

        let none = missing_store_keys_warning(&IdentitySettings::default()).expect("a warning");
        assert!(
            none.contains("this executor has no identity store"),
            "{none}"
        );
        assert!(none.contains("verifies no did:scid record"), "{none}");
        assert!(!none.contains("Set identity.storeKeys"), "{none}");

        let keyed = IdentitySettings {
            store_keys: vec!["z6MkA".into()],
            ..store_url("https://store.example")
        };
        assert_eq!(missing_store_keys_warning(&keyed), None);
    }

    /// The seed's store with an empty key list: the warning names the seed, not a config key
    /// the operator never set, and says how to give the key.
    #[test]
    fn a_seed_store_without_keys_warns_naming_the_seed() {
        let seed = crate::runtime_service::IdentityStoreSeed {
            url: "https://seed.store".into(),
            keys: vec![],
        };
        let settings = IdentitySettings::from_config(&config(None, None), Some(&seed));
        assert_eq!(settings.store_url_source, StoreSource::Seed);
        assert_eq!(settings.store_keys_source, StoreSource::Seed);
        let warning = missing_store_keys_warning(&settings).expect("a warning");
        assert!(warning.contains("bootstrap seed"), "{warning}");
        assert!(warning.contains("https://seed.store"), "{warning}");
        assert!(warning.contains("identityStore.keys"), "{warning}");
        assert!(!warning.contains("is configured without"), "{warning}");
        assert!(warning.contains("Set identity.storeKeys"), "{warning}");
    }

    /// `IdentitySettings::check` names where a bad value came from: a bad key or an empty URL
    /// of the seed names the seed; the same in the config names the config key. A config value
    /// replaces the seed's, so a bad seed value the config overrides is not checked.
    #[test]
    fn a_bad_store_value_is_named_by_where_it_came_from() {
        let bad_seed = crate::runtime_service::IdentityStoreSeed {
            url: "https://seed.store".into(),
            keys: vec!["did:key:z6MkA".into()],
        };
        let err = IdentitySettings::from_config(&config(None, None), Some(&bad_seed))
            .check()
            .unwrap_err();
        assert!(err.contains("bootstrap seed"), "{err}");
        assert!(!err.starts_with("identity.storeKeys"), "{err}");

        let empty_seed_url = crate::runtime_service::IdentityStoreSeed {
            url: "".into(),
            keys: vec![],
        };
        let err = IdentitySettings::from_config(&config(None, None), Some(&empty_seed_url))
            .check()
            .unwrap_err();
        assert!(err.contains("identityStore.url"), "{err}");

        let err = IdentitySettings::from_config(
            &config(None, Some(&["did:key:z6MkA"])),
            Some(&seed_store()),
        )
        .check()
        .unwrap_err();
        assert!(err.starts_with("identity.storeKeys"), "{err}");

        let key = crate::identity::head::test_store_key::TestStoreKey::new(1).multikey();
        let overridden = IdentitySettings::from_config(
            &config(Some("https://configured"), Some(&[key.as_str()])),
            Some(&bad_seed),
        );
        assert_eq!(overridden.store_url_source, StoreSource::Config);
        assert_eq!(overridden.store_keys_source, StoreSource::Config);
        assert_eq!(overridden.check(), Ok(()));
    }

    /// A production build takes its store from its seed only; a staging build keeps the settings.
    #[test]
    fn a_production_build_refuses_a_configured_store_and_a_staging_build_keeps_it() {
        use ad4m_ldk::universe::Universe;
        let seed = crate::runtime_service::IdentityStoreSeed {
            url: "https://seed.store".into(),
            keys: vec!["z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj".into()],
        };
        let seeded = IdentitySettings::from_config(&config(None, None), Some(&seed));
        assert_eq!(seeded.check_for(Universe::Production), Ok(()));
        assert_eq!(seeded.check_for(Universe::Staging), Ok(()));

        let url =
            IdentitySettings::from_config(&config(Some("https://other.store"), None), Some(&seed));
        let err = url.check_for(Universe::Production).unwrap_err();
        assert!(
            err.contains("storeUrl") && err.contains("production build"),
            "{err}"
        );
        assert_eq!(url.check_for(Universe::Staging), Ok(()));

        let keys = IdentitySettings::from_config(
            &config(
                None,
                Some(&["z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj"]),
            ),
            Some(&seed),
        );
        let err = keys.check_for(Universe::Production).unwrap_err();
        assert!(err.contains("storeKeys"), "{err}");

        // An explicit empty list would replace the seed's keys with none: refused too, while a
        // staging build keeps it.
        let empty = IdentitySettings::from_config(&config(None, Some(&[])), Some(&seed));
        assert!(empty.store_keys.is_empty() && empty.store_keys_set);
        let err = empty.check_for(Universe::Production).unwrap_err();
        assert!(err.contains("storeKeys"), "{err}");
        assert_eq!(empty.check_for(Universe::Staging), Ok(()));
        // Absent, the seed's keys stay.
        assert!(!seeded.store_keys_set);
        assert_eq!(seeded.store_keys, seed.keys);
    }

    fn config(url: Option<&str>, keys: Option<&[&str]>) -> crate::config::Ad4mConfig {
        let mut config = crate::config::Ad4mConfig::unprepared();
        config.identity_store_url = url.map(String::from);
        config.identity_store_keys = keys.map(|keys| keys.iter().map(|k| k.to_string()).collect());
        config
    }

    /// A store as a seed names it.
    fn seed_store() -> crate::runtime_service::IdentityStoreSeed {
        crate::runtime_service::IdentityStoreSeed {
            url: "https://seed.store".into(),
            keys: vec!["z6MkSeed".into()],
        }
    }

    fn settings_file(dir: &Path) -> serde_json::Value {
        serde_json::from_str(
            &std::fs::read_to_string(dir.join("QmAgent").join("settings.json")).unwrap(),
        )
        .unwrap()
    }

    /// Neither `identity.storeUrl` nor `identity.storeKeys`: the seed's store and its keys.
    /// Nothing to warn of, and the agent language gets both.
    #[test]
    fn without_a_configured_store_the_seeds_store_and_keys_count() {
        let settings = IdentitySettings::from_config(&config(None, None), Some(&seed_store()));
        assert_eq!(settings.store_url.as_deref(), Some("https://seed.store"));
        assert_eq!(settings.store_keys, vec!["z6MkSeed".to_string()]);
        assert_eq!(missing_store_keys_warning(&settings), None);

        let dir = tempfile::tempdir().unwrap();
        write_agent_language_settings(dir.path(), "QmAgent", &settings).unwrap();
        let written = settings_file(dir.path());
        assert_eq!(written["storeUrl"], "https://seed.store");
        assert_eq!(written["storeKeys"], serde_json::json!(["z6MkSeed"]));
    }

    /// Neither configured nor in the seed (a universe without a store): no store. The warning says
    /// the universe has none, and the agent language gets no `storeUrl` and no `storeKeys`, even
    /// where an earlier run wrote them.
    #[test]
    fn without_a_configured_store_or_one_in_the_seed_there_is_no_store() {
        let settings = IdentitySettings::from_config(&config(None, None), None);
        assert_eq!(settings.store_url, None);
        assert!(settings.store_keys.is_empty());
        let warning = missing_store_keys_warning(&settings).expect("a warning");
        assert!(warning.contains("no identity store"), "{warning}");

        let dir = tempfile::tempdir().unwrap();
        let seeded = IdentitySettings::from_config(&config(None, None), Some(&seed_store()));
        write_agent_language_settings(dir.path(), "QmAgent", &seeded).unwrap();
        write_agent_language_settings(dir.path(), "QmAgent", &settings).unwrap();
        let written = settings_file(dir.path());
        assert!(written.get("storeUrl").is_none(), "{written}");
        assert!(written.get("storeKeys").is_none(), "{written}");
    }

    /// A configured `identity.storeUrl` without `identity.storeKeys` wins over the seed's store
    /// and gets no key (the seed's keys never apply to a configured URL, not even the seed's
    /// own URL written out), so it warns, naming the store.
    #[test]
    fn a_configured_store_url_without_keys_trusts_no_key() {
        for seed in [None, Some(seed_store())] {
            for url in ["http://127.0.0.1:8080", "https://seed.store"] {
                let settings =
                    IdentitySettings::from_config(&config(Some(url), None), seed.as_ref());
                assert_eq!(settings.store_url.as_deref(), Some(url));
                assert!(settings.store_keys.is_empty(), "{url} {seed:?}");
                let warning = missing_store_keys_warning(&settings).expect("a warning");
                assert!(warning.contains(url), "{warning}");
            }
        }
    }

    /// `identity.storeKeys` set: exactly those, over the seed's keys, an explicit empty list
    /// too. With `identity.storeUrl` they are that store's; without it, the seed's store's
    /// (no store without one).
    #[test]
    fn configured_store_keys_are_taken_as_given() {
        let keys = ["z6MkA", "z6MkB"];
        for seed in [None, Some(seed_store())] {
            let configured = IdentitySettings::from_config(
                &config(Some("http://127.0.0.1:8080"), Some(&keys)),
                seed.as_ref(),
            );
            assert_eq!(configured.store_keys, vec!["z6MkA", "z6MkB"]);
            assert_eq!(
                configured.store_url.as_deref(),
                Some("http://127.0.0.1:8080")
            );

            let keys_only =
                IdentitySettings::from_config(&config(None, Some(&keys)), seed.as_ref());
            assert_eq!(keys_only.store_keys, vec!["z6MkA", "z6MkB"]);
            assert_eq!(
                keys_only.store_url,
                seed.as_ref().map(|seed| seed.url.clone()),
            );

            let empty = IdentitySettings::from_config(&config(None, Some(&[])), seed.as_ref());
            assert!(empty.store_keys.is_empty(), "{seed:?}");
            assert!(missing_store_keys_warning(&empty).is_some());
        }
    }

    fn store_url(url: &str) -> IdentitySettings {
        IdentitySettings {
            store_url: Some(url.into()),
            ..Default::default()
        }
    }

    fn temp_files_in(dir: &Path) -> Vec<String> {
        std::fs::read_dir(dir)
            .unwrap()
            .filter_map(|e| e.ok())
            .map(|e| e.file_name().to_string_lossy().into_owned())
            .filter(|name| name.ends_with(".tmp"))
            .collect()
    }

    #[test]
    fn a_settings_file_that_cannot_be_read_is_reported_not_replaced() {
        // `settings.json` is a directory: an error, not a silent fallback.
        let dir = tempfile::tempdir().unwrap();
        let lang = dir.path().join("QmAgent");
        std::fs::create_dir_all(lang.join("settings.json")).unwrap();
        assert!(
            write_agent_language_settings(dir.path(), "QmAgent", &store_url("http://x")).is_err()
        );
        assert!(lang.join("settings.json").is_dir());
        assert!(temp_files_in(&lang).is_empty());
    }

    #[test]
    fn a_failed_replace_leaves_the_old_file_whole_and_no_temporary_file() {
        let dir = tempfile::tempdir().unwrap();
        // The rename cannot replace a non-empty directory.
        let target = dir.path().join("settings.json");
        std::fs::create_dir_all(target.join("inner")).unwrap();
        assert!(replace_file(&target, b"{}").is_err());
        assert!(target.join("inner").is_dir());
        assert!(temp_files_in(dir.path()).is_empty());

        // A good replace swaps the whole file.
        let file = dir.path().join("other.json");
        std::fs::write(&file, "old").unwrap();
        replace_file(&file, b"new").unwrap();
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "new");
        assert!(temp_files_in(dir.path()).is_empty());
    }

    #[cfg(unix)]
    #[test]
    fn a_read_only_settings_directory_keeps_the_old_store_url_and_reports_it() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let lang = dir.path().join("QmAgent");
        std::fs::create_dir_all(&lang).unwrap();
        let path = lang.join("settings.json");
        let old = r#"{"storeUrl":"http://old.store","storagePath":"/x"}"#;
        std::fs::write(&path, old).unwrap();
        std::fs::set_permissions(&lang, std::fs::Permissions::from_mode(0o555)).unwrap();
        // Root ignores the mode: the check holds only where the mode does.
        let enforced = std::fs::File::create(lang.join("probe")).is_err();
        let written =
            write_agent_language_settings(dir.path(), "QmAgent", &store_url("http://127.0.0.1:9"));
        std::fs::set_permissions(&lang, std::fs::Permissions::from_mode(0o755)).unwrap();
        if enforced {
            assert!(written.is_err());
            assert_eq!(std::fs::read_to_string(&path).unwrap(), old);
            assert!(temp_files_in(&lang).is_empty());
        }
    }

    /// With no `public_origins` on a listener the network reaches (`localhost` off, or
    /// TLS — that listener binds 0.0.0.0), `audiences` accepts no origin: key login is
    /// refused until `public_origins` names the origins clients reach the executor at.
    /// Loopback-only executors keep their own loopback origins, and a configured
    /// `public_origins` counts on a network listener too.
    #[test]
    fn on_a_network_listener_without_public_origins_key_login_accepts_no_audience() {
        let mut network = config(None, None);
        network.port = Some(12000);
        network.localhost = Some(false);
        let settings = IdentitySettings::from_config(&network, None);
        assert_eq!(settings.audiences(), Ok(key_login::Audiences::None));

        // The TLS listener binds 0.0.0.0 even when `localhost` stays on.
        network.localhost = Some(true);
        network.tls = Some(crate::config::TlsConfig {
            cert_file_path: "/cert".into(),
            key_file_path: "/key".into(),
            tls_port: 12001,
        });
        assert_eq!(
            IdentitySettings::from_config(&network, None).audiences(),
            Ok(key_login::Audiences::None)
        );

        // With `public_origins` they alone are the audiences, on a network listener too.
        network.public_origins = Some(vec!["https://a.example".into()]);
        assert_eq!(
            IdentitySettings::from_config(&network, None).audiences(),
            Ok(key_login::Audiences::Public(vec![
                "https://a.example".into()
            ]))
        );

        // A loopback-only executor keeps its own loopback origins on the API port.
        let mut local = config(None, None);
        local.port = Some(12000);
        for localhost in [None, Some(true)] {
            local.localhost = localhost;
            assert_eq!(
                IdentitySettings::from_config(&local, None).audiences(),
                Ok(key_login::Audiences::loopback(12000)),
                "{localhost:?}"
            );
        }
    }

    /// A store key the executor cannot match against a head is refused before the executor
    /// starts, named in the error: the cache must never say it trusts a store it cannot check.
    #[test]
    fn store_keys_must_be_bare_ed25519_multikeys() {
        let key = crate::identity::head::test_store_key::TestStoreKey::new(1).multikey();
        for source in [StoreSource::Config, StoreSource::Seed] {
            assert_eq!(check_store_keys(&[], source), Ok(()));
            assert_eq!(check_store_keys(std::slice::from_ref(&key), source), Ok(()));
            for bad in [
                format!(" {key}"),
                format!("did:key:{key}"),
                String::new(),
                "z6MkA".to_string(),
            ] {
                let err = check_store_keys(&[key.clone(), bad.clone()], source).unwrap_err();
                assert!(err.contains(&format!("{bad:?}")), "{err}");
            }
        }
    }
}
