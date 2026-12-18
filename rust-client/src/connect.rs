//! The `ad4m-connect` flow for Rust apps (`connect/src/core.ts`): find the
//! executor, authenticate — the capability handshake on a single-user
//! executor, email sign-in on a multi-user one — and keep the token for the
//! next run.
//!
//! ```no_run
//! # async fn demo() -> anyhow::Result<()> {
//! use ad4m_client::connect::{Ad4mConnect, AppInfo, ConnectOptions};
//! # struct NoUi;
//! # impl ad4m_client::connect::ConnectPrompts for NoUi {}
//! # let mut ui = NoUi;
//! let mut session = Ad4mConnect::new(ConnectOptions::new(AppInfo::new(
//!     "My egui app",
//!     "does things",
//!     "https://example.com",
//! )))?;
//! session.connect(&mut ui).await?;
//! # Ok(())
//! # }
//! ```

use anyhow::{anyhow, Result};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::collections::BTreeMap;
use std::future::Future;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Duration;
use tokio::sync::watch;

use crate::types::{CapabilityInput, ResourceInput, UserCreationResult, VerificationRequestResult};
use crate::ws_rpc::{RpcCallError, WsRpcClient};
use crate::Ad4mClient;

/// The port `ad4m-executor run` listens on when nothing overrides it.
pub const DEFAULT_PORT: u16 = 12000;
/// Versioned sessions. A pre-version client still reads and writes
/// [`LEGACY_STORE_FILE`]; this file is separate so that write cannot drop
/// the sessions stored here.
pub const SESSIONS_FILE: &str = "sessions.json";
/// The token file a client from before the version rule reads and writes.
pub const LEGACY_STORE_FILE: &str = "tokens.json";
/// `checkConnection`'s budget per candidate (TS `utils.ts` `checkConnection`).
const HEALTH_TIMEOUT: Duration = Duration::from_secs(10);

/// What the executor says, in words, when a call needs keys a locked wallet
/// cannot open (TS `LOCKED_WALLET`).
const LOCKED_WALLET: &str = "Cannot extractByTags from a ciphered wallet. You must unlock first.";
/// How the executor's close reason (code 1013) and 503 begin when its wallet
/// is locked (TS `EXECUTOR_LOCKED`).
const EXECUTOR_LOCKED: &str = "Executor is locked";
/// The executor's words when a token itself does not hold: a bad signature,
/// past its expiry, revoked (TS `DEAD_TOKEN`).
const DEAD_TOKEN: [&str; 3] = [
    "InvalidSignature",
    "ExpiredSignature",
    "Unauthorized access",
];

// ── Options ──

/// The app as the capability request shows it (TS `AuthInfo`).
#[derive(Debug, Clone)]
pub struct AppInfo {
    pub name: String,
    pub description: String,
    /// Sent as both `appDomain` and `appUrl` (TS `buildAppInfo`).
    pub url: String,
    pub icon_path: Option<String>,
    /// What the request asks for. The executor requires a non-empty list; the
    /// default is the wildcard the CLI asks for (`*:*` / `*`).
    pub capabilities: Vec<CapabilityInput>,
}

impl AppInfo {
    pub fn new(
        name: impl Into<String>,
        description: impl Into<String>,
        url: impl Into<String>,
    ) -> Self {
        Self {
            name: name.into(),
            description: description.into(),
            url: url.into(),
            icon_path: None,
            capabilities: vec![CapabilityInput {
                can: vec!["*".to_string()],
                with: ResourceInput {
                    domain: "*".to_string(),
                    pointers: vec!["*".to_string()],
                },
            }],
        }
    }

    /// Ask for narrower capabilities than the wildcard default.
    pub fn capabilities(mut self, capabilities: Vec<CapabilityInput>) -> Self {
        self.capabilities = capabilities;
        self
    }
}

/// `Ad4mConnect` inputs. Only `app` is required.
#[derive(Debug, Clone)]
pub struct ConnectOptions {
    pub app: AppInfo,
    /// An explicit executor URL (`http(s)://` or `ws(s)://` — the latter is
    /// normalized like TS `wsUrlToHttpBase`). When set, it is the only
    /// candidate: a failure is not replaced by a remembered URL or the
    /// local executor.
    pub url: Option<String>,
    /// An explicit port → `http://127.0.0.1:{port}`.
    pub port: Option<u16>,
    /// A multi-user sign-in email; `None` asks through `ConnectPrompts::email`.
    pub email: Option<String>,
    /// The directory holding [`SESSIONS_FILE`]; `None` = `{config}/ad4m-connect`.
    pub token_dir: Option<PathBuf>,
    /// The one port file to read; `None` = the port file of each network's data folder
    /// ([`default_executor_port_files`]). Tests point it elsewhere.
    pub executor_port_file: Option<PathBuf>,
    /// Allow a plaintext (`http://`/`ws://`) executor that is not on
    /// loopback. Off by default: the flow sends tokens (in the socket URL),
    /// passwords and codes over it. Set with
    /// [`allow_insecure_remote`](Self::allow_insecure_remote).
    pub insecure_remote: bool,
    /// Whether this app's remembered URL may propose the executor (TS
    /// `ad4m-url`). One the app or user chose (`url`/`port`) stays pinned
    /// ahead of discovery; one found by discovery only comes after the
    /// launcher's port file.
    pub use_stored_url: bool,
}

impl ConnectOptions {
    pub fn new(app: AppInfo) -> Self {
        Self {
            app,
            url: None,
            port: None,
            email: None,
            token_dir: None,
            executor_port_file: None,
            use_stored_url: true,
            insecure_remote: false,
        }
    }

    /// Opt in to a plaintext executor off loopback (a trusted LAN, a TLS
    /// proxy that terminates elsewhere): tokens, passwords and codes then
    /// travel unencrypted.
    pub fn allow_insecure_remote(mut self, allow: bool) -> Self {
        self.insecure_remote = allow;
        self
    }
}

// ── The UI seam ──

/// What a frontend must show while `connect` runs (TS's views):
/// the pending capability request, the emailed-code and password prompts, and
/// a "waiting" status line. An `Err` answer cancels the connect.
pub trait ConnectPrompts {
    /// A capability request is pending approval (`request_id`): show it and
    /// return the 6-digit code the user typed.
    fn capability_code<'a>(
        &'a mut self,
        request_id: &'a str,
        app: &'a AppInfo,
    ) -> impl Future<Output = Result<String>> + Send + 'a {
        let _ = (request_id, app);
        async { Err(anyhow!("this frontend cannot ask for a capability code")) }
    }

    /// Ask the user's email for a multi-user sign-in (never called when
    /// `ConnectOptions::email` is set).
    fn email<'a>(&'a mut self) -> impl Future<Output = Result<String>> + Send + 'a {
        async { Err(anyhow!("this frontend cannot ask for an email")) }
    }

    /// `email` was sent a sign-in code: return what the user typed.
    ///
    /// The answer `resend` (any letter case) is not sent to the executor.
    /// The flow emails a new code and asks again. A sign-in code is six
    /// digits, so this word is not a code.
    fn email_code<'a>(
        &'a mut self,
        email: &'a str,
    ) -> impl Future<Output = Result<String>> + Send + 'a {
        let _ = email;
        async { Err(anyhow!("this frontend cannot ask for an email code")) }
    }

    /// `email` needs a password: the new account's (`new_account = true`, the
    /// executor emails a sign-up code too) or an existing user's login
    /// password.
    fn password<'a>(
        &'a mut self,
        email: &'a str,
        new_account: bool,
    ) -> impl Future<Output = Result<String>> + Send + 'a {
        let _ = (email, new_account);
        async { Err(anyhow!("this frontend cannot ask for a password")) }
    }

    /// A status line the frontend may display ("waiting for approval"…).
    fn status(&mut self, _status: ConnectStatus) {}
}

/// A "waiting" state for `ConnectPrompts::status`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConnectStatus {
    /// Checking candidates and opening the socket.
    Connecting,
    /// A capability request waits for approval in the user's AD4M UI.
    WaitingForApproval { request_id: String },
    /// `email` was sent a sign-in code.
    WaitingForEmailCode { email: String },
    /// The last code was refused. The prompt shows again. The user may type
    /// another code. In the email flow they may also answer `resend`; a
    /// capability flow submits that word as another code. A code that expired
    /// by time is reported the same way: the executor deletes the challenge,
    /// so another guess cannot succeed until the user asks for a new code.
    CodeRejected,
    /// The pending request died (expired, or five wrong codes); a fresh one
    /// is requested next.
    RequestExpired,
    /// A new email code is being requested. The executor says this after
    /// five wrong codes. The user can also ask for it by answering `resend`
    /// after [`CodeRejected`](Self::CodeRejected), which covers a code that
    /// expired by time.
    EmailCodeExpired,
    /// `resend` was refused because the previous code is still inside the
    /// executor's cooldown. That code still works; the prompt shows again.
    ResendCoolingDown { message: String },
}

/// The session's auth state (TS `AuthStates`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AuthState {
    /// No working session. Re-run `connect` (the stored token, if any, was
    /// dropped when the executor refused it).
    Unauthenticated,
    /// The executor's wallet is locked: the client stays — calls that need
    /// keys fail until the operator unlocks. Re-run `connect` after.
    Locked,
    /// A working session (a token the executor accepts, or operator/anonymous
    /// access that needs none).
    Authenticated,
}

/// The failure `connect` returns inside its `anyhow::Error`
/// (`err.downcast_ref::<ConnectError>()`).
#[derive(Debug)]
pub enum ConnectError {
    /// No candidate URL answered `GET /health` as an AD4M executor.
    ExecutorNotFound { tried: Vec<String> },
    /// `user.requestVerification` or `user.create` answered `success: false`.
    Refused { message: String },
    /// The executor is plaintext (`http://`/`ws://`) and not on loopback;
    /// see `ConnectOptions::allow_insecure_remote`.
    InsecureTransport { url: String },
}

impl std::fmt::Display for ConnectError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ConnectError::ExecutorNotFound { tried } => {
                write!(f, "no AD4M executor found (tried {})", tried.join(", "))
            }
            ConnectError::Refused { message } => write!(f, "{message}"),
            ConnectError::InsecureTransport { url } => write!(
                f,
                "refusing to send credentials to {url} over plaintext: use https:// \
                 (or allow_insecure_remote to accept it)"
            ),
        }
    }
}

impl std::error::Error for ConnectError {}

// ── The wire seam (production + tests) ──

/// The RPC surface `Ad4mConnect` drives — `WsRpcClient` in production,
/// scripted fakes in tests.
pub trait Rpc {
    fn call<'a>(
        &'a self,
        method: &'a str,
        params: Value,
    ) -> impl Future<Output = Result<Value>> + Send + 'a;
    /// True once the executor has closed the socket refusing the token.
    fn auth_failed(&self) -> bool {
        false
    }
    /// `cb(reason)` runs if the executor closes the socket refusing the token
    /// mid-session (close 1008). Returns the registration's id.
    fn on_auth_failed<'a>(
        &'a self,
        cb: Arc<dyn Fn(&str) + Send + Sync>,
    ) -> impl Future<Output = u64> + Send + 'a {
        let _ = cb;
        async { 0 }
    }
    fn close<'a>(&'a self) -> impl Future<Output = ()> + Send + 'a {
        async {}
    }
}

/// Where the flow gets health checks and sockets from.
pub trait ExecutorIo {
    type Rpc: Rpc;
    /// `Ok(())` only when `base_url` answers `GET /health` `{"status":"ok"}`.
    fn healthy<'a>(&'a self, base_url: &'a str) -> impl Future<Output = Result<()>> + Send + 'a;
    /// Open an RPC socket to `base_url`; `token` may be empty.
    fn rpc<'a>(
        &'a self,
        base_url: &'a str,
        token: &'a str,
    ) -> impl Future<Output = Result<Self::Rpc>> + Send + 'a;
}

impl Rpc for WsRpcClient {
    fn call<'a>(
        &'a self,
        method: &'a str,
        params: Value,
    ) -> impl Future<Output = Result<Value>> + Send + 'a {
        self.call_value(method, params)
    }
    fn auth_failed(&self) -> bool {
        WsRpcClient::auth_failed(self)
    }
    fn on_auth_failed<'a>(
        &'a self,
        cb: Arc<dyn Fn(&str) + Send + Sync>,
    ) -> impl Future<Output = u64> + Send + 'a {
        WsRpcClient::on_auth_failed(self, move |reason| cb(reason))
    }
    fn close<'a>(&'a self) -> impl Future<Output = ()> + Send + 'a {
        WsRpcClient::close(self)
    }
}

impl<T: Rpc + ?Sized> Rpc for Arc<T> {
    fn call<'a>(
        &'a self,
        method: &'a str,
        params: Value,
    ) -> impl Future<Output = Result<Value>> + Send + 'a {
        (**self).call(method, params)
    }
    fn auth_failed(&self) -> bool {
        (**self).auth_failed()
    }
    fn on_auth_failed<'a>(
        &'a self,
        cb: Arc<dyn Fn(&str) + Send + Sync>,
    ) -> impl Future<Output = u64> + Send + 'a {
        (**self).on_auth_failed(cb)
    }
    fn close<'a>(&'a self) -> impl Future<Output = ()> + Send + 'a {
        (**self).close()
    }
}

/// The production `ExecutorIo`: `reqwest` for `/health`, `WsRpcClient` for RPC.
pub struct WsIo {
    http: reqwest::Client,
}

impl WsIo {
    pub fn new() -> Self {
        Self {
            http: reqwest::Client::builder()
                .timeout(HEALTH_TIMEOUT)
                // `localhost` is loopback by destination, not by whatever the
                // resolver says (N1); the WebSocket dial pins it the same way
                // (`ws_rpc::loopback_dial_addrs`). Ports come from the URL.
                .resolve_to_addrs(
                    "localhost",
                    &[
                        (std::net::Ipv4Addr::LOCALHOST, 0).into(),
                        (std::net::Ipv6Addr::LOCALHOST, 0).into(),
                    ],
                )
                .build()
                .expect("reqwest client"),
        }
    }
}

impl Default for WsIo {
    fn default() -> Self {
        Self::new()
    }
}

impl ExecutorIo for WsIo {
    type Rpc = Arc<WsRpcClient>;

    async fn healthy<'a>(&'a self, base_url: &'a str) -> Result<()> {
        // TS `checkConnection`: 200 + `{status:"ok"}`.
        let url = format!("{}/health", base_url.trim_end_matches('/'));
        let res = self.http.get(&url).send().await?;
        if !res.status().is_success() {
            return Err(anyhow!("Health check returned {}", res.status()));
        }
        let body: Value = res.json().await?;
        if body.get("status").and_then(Value::as_str) != Some("ok") {
            return Err(anyhow!("Not an AD4M executor"));
        }
        Ok(())
    }

    async fn rpc<'a>(&'a self, base_url: &'a str, token: &'a str) -> Result<Arc<WsRpcClient>> {
        WsRpcClient::connect(base_url, token).await.map(Arc::new)
    }
}

// ── Token store ──

/// The default token file's directory: `{config_dir}/ad4m-connect`.
pub fn default_token_dir() -> PathBuf {
    dirs::config_dir()
        .or_else(|| dirs::home_dir().map(|h| h.join(".config")))
        .unwrap_or_else(|| PathBuf::from("."))
        .join("ad4m-connect")
}

/// The data folders of the three networks under `home`, production first (the executor's
/// `ad4m_data_directory`: `.ad4m`, `.ad4m-staging`, `.ad4m-dev`), each with its `executor-port`.
/// The client is not built for a network, so discovery looks in every one.
fn executor_port_files_under(home: &Path) -> Vec<PathBuf> {
    [".ad4m", ".ad4m-staging", ".ad4m-dev"]
        .iter()
        .map(|folder| home.join(folder).join("executor-port"))
        .collect()
}

/// The `executor-port` file of each network's data folder under the home directory — the
/// cleartext API port the executor bound (`api::start_server`) into the data folder of its
/// network. The UI launcher writes `~/.ad4m/executor-port`.
pub fn default_executor_port_files() -> Vec<PathBuf> {
    executor_port_files_under(&dirs::home_dir().unwrap_or_else(|| PathBuf::from(".")))
}

/// The ports the files name, in file order; a missing or unparsable file names none.
fn read_executor_ports(files: &[PathBuf]) -> Vec<u16> {
    files
        .iter()
        .filter_map(|file| std::fs::read_to_string(file).ok()?.trim().parse().ok())
        .collect()
}

/// Tokens in [`SESSIONS_FILE`], one per executor-URL + network-seed-hash + app
/// pair, under the package version that stored them (`#1610`, TS
/// `${version}/ad4m-token`). The seed hash of the network the executor runs on
/// (`runtime.info.network.seedHash`) is part of the key: one URL that answers
/// for two networks — one folder seen by two networks — keeps two tokens, and
/// a token minted on one is never presented to the other. A key written before
/// the seed joined (`url|app`) belongs to no network: it is ignored, never
/// read and never moved.
///
/// A pre-version client shares the directory and writes [`LEGACY_STORE_FILE`].
/// That file is imported into [`SESSIONS_FILE`] and left in place, so a later
/// write by the old client cannot drop the versioned sessions.
///
/// Safe across processes (F1): every change is one transaction under an
/// advisory lock on the sibling `sessions.json.lock` (read, modify, write), and
/// the write goes to a temporary file in the same directory that atomically
/// replaces [`SESSIONS_FILE`], so a reader sees the old file or the new one. The
/// directory is forced to 0700 and the file is born 0600 (Unix). A store that
/// cannot be read or parsed is an error, never an empty store; only a missing
/// file reads as empty.
///
/// The directory must be trusted: private to the user, owned by them, with
/// parents no one else can replace (the default `{config}/ad4m-connect` is,
/// on an ordinary per-user setup). The store does not check ownership or
/// ancestry, and follows symlinks when it creates the directory, takes the
/// lock and reads the file; the 0700 chmod does not prove the directory is
/// private. On Windows the files get no ACL of their own: they are as private
/// as the directory's inherited ACL, which matters most for a custom
/// `token_dir`. The lock serves cooperating processes (this store, in any
/// process); a leftover `sessions.json.lock` is normal and must not be deleted
/// to "clear" it. Replacement is atomic (old file or new), but the directory
/// is not fsynced after the rename, so a power loss may lose the latest write.
#[derive(Clone, Debug)]
pub struct TokenStore {
    path: PathBuf,
    /// Package version whose session this store reads and writes.
    version: String,
}

#[derive(Default, Serialize, Deserialize)]
struct StoreFile {
    /// Sessions keyed by the package version that wrote them.
    #[serde(default)]
    versions: BTreeMap<String, VersionSession>,
    /// A file from before the version rule. `urls` is folded into the
    /// current version when `versions` is empty; `tokens` is dropped — its
    /// `url|app` keys predate the seed and belong to no network. Neither is
    /// written back.
    #[serde(default, skip_serializing)]
    urls: BTreeMap<String, RememberedUrl>,
    #[serde(default, skip_serializing)]
    tokens: BTreeMap<String, String>,
    /// Set when [`TokenStore::fold_legacy`] moved a pre-version file into
    /// the current version in memory, so the next write persists that move.
    #[serde(skip)]
    legacy_folded: bool,
    /// Set when this value was read from [`LEGACY_STORE_FILE`] because
    /// [`SESSIONS_FILE`] was missing. The next write persists it there and
    /// does not modify the legacy file.
    #[serde(skip)]
    imported: bool,
}

/// One package version's tokens and remembered URLs.
#[derive(Default, Clone, Serialize, Deserialize)]
struct VersionSession {
    #[serde(default)]
    urls: BTreeMap<String, RememberedUrl>,
    #[serde(default)]
    tokens: BTreeMap<String, String>,
}

/// What [`TokenStore::token`] copies out of older versions.
struct AdoptPlan {
    token: String,
    remembered: Option<RememberedUrl>,
    /// Older versions of the same minor line that held a token for this
    /// executor. Their copy is removed so a later logout stays logged out.
    drop_versions: Vec<String>,
}

/// The URL an app last connected to, and how it was found.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct RememberedUrl {
    pub url: String,
    /// The app or user chose it (`ConnectOptions::url`/`port`): it stays
    /// ahead of discovery. `false` = found by discovery (port file, default
    /// port): the current port file comes first next time.
    pub pinned: bool,
    /// The seed hash of the network `url` was on when remembered
    /// (`runtime.info.network.seedHash`): the token key is built with it, so a
    /// read of the store before any socket opens (the CLI's `stored_token`)
    /// finds it. Absent in files written before the field, and when the
    /// executor did not report it.
    #[serde(default)]
    pub seed_hash: Option<String>,
}

impl TokenStore {
    /// A store at `{dir}/sessions.json` for this package's version.
    pub fn new(dir: impl Into<PathBuf>) -> Self {
        Self::with_version(dir, env!("CARGO_PKG_VERSION"))
    }

    /// A store that reads and writes the session of `version`. Tests pass
    /// another version; apps use [`new`](Self::new).
    pub fn with_version(dir: impl Into<PathBuf>, version: impl Into<String>) -> Self {
        Self {
            path: dir.into().join(SESSIONS_FILE),
            version: version.into(),
        }
    }

    pub fn path(&self) -> &PathBuf {
        &self.path
    }

    /// The package version whose session this store reads and writes.
    pub fn version(&self) -> &str {
        &self.version
    }

    fn key(url: &str, seed: &str, app: &str) -> String {
        session_key(url, seed, app)
    }

    fn dir(&self) -> &std::path::Path {
        self.path
            .parent()
            .unwrap_or_else(|| std::path::Path::new("."))
    }

    /// The current file: missing = import [`LEGACY_STORE_FILE`] or empty.
    /// Unreadable or unparsable = error. A pre-version map is folded into
    /// this version in memory. The legacy file is never written.
    fn load(&self) -> Result<StoreFile> {
        if let Some(mut store) = read_store_file(&self.path)? {
            self.fold_legacy(&mut store);
            return Ok(store);
        }
        let legacy = self.path.with_file_name(LEGACY_STORE_FILE);
        if let Some(mut store) = read_store_file(&legacy)? {
            self.fold_legacy(&mut store);
            store.imported = true;
            return Ok(store);
        }
        Ok(StoreFile::default())
    }

    /// Move a pre-version `urls` map into this version when no versioned
    /// session is stored yet. The legacy `tokens` map is dropped, not folded:
    /// every key in it predates the seed — `url|app`, or a field with a raw
    /// `|` posing as `url|seed|app` — and no network may claim one. A file
    /// that already has `versions` drops the legacy maps in memory so a later
    /// write does not keep them.
    fn fold_legacy(&self, store: &mut StoreFile) {
        store.tokens.clear();
        if store.versions.is_empty() {
            if store.urls.is_empty() {
                return;
            }
            let session = store.versions.entry(self.version.clone()).or_default();
            session.urls.append(&mut store.urls);
            store.legacy_folded = true;
        } else {
            store.urls.clear();
        }
    }

    /// Create the directory if needed and force it private (0700 on Unix).
    fn ensure_dir(&self) -> Result<()> {
        let dir = self.dir();
        std::fs::create_dir_all(dir)?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(dir, std::fs::Permissions::from_mode(0o700)).map_err(|e| {
                anyhow!("cannot make token directory {} private: {e}", dir.display())
            })?;
        }
        Ok(())
    }

    /// One read-modify-write under the cross-process lock. `change` returns
    /// whether it changed anything; nothing changed = nothing written.
    fn transact<R>(&self, change: impl FnOnce(&mut StoreFile) -> (bool, R)) -> Result<R> {
        self.ensure_dir()?;
        let mut opts = std::fs::OpenOptions::new();
        opts.read(true).write(true).create(true).truncate(false);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            opts.mode(0o600);
        }
        let lock_path = self.path.with_extension("json.lock");
        let lock_file = opts
            .open(&lock_path)
            .map_err(|e| anyhow!("cannot open {}: {e}", lock_path.display()))?;
        let mut lock = fd_lock::RwLock::new(lock_file);
        let _guard = lock
            .write()
            .map_err(|e| anyhow!("cannot lock {}: {e}", lock_path.display()))?;
        let mut store = self.load()?;
        // An import or a legacy fold lives only in memory until it is written
        // to `sessions.json`. The legacy file stays as the old client left it.
        let carry = store.imported || store.legacy_folded;
        let (changed, out) = change(&mut store);
        if changed || carry {
            self.replace(&store)?;
        }
        Ok(out)
    }

    /// Write `store` to a temporary file beside `sessions.json` (0600 from
    /// birth), flush it to disk, then rename it over `sessions.json`.
    fn replace(&self, store: &StoreFile) -> Result<()> {
        use std::io::Write;
        let mut tmp = tempfile::Builder::new()
            .prefix(".tokens.")
            .suffix(".tmp")
            .tempfile_in(self.dir())?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            tmp.as_file()
                .set_permissions(std::fs::Permissions::from_mode(0o600))?;
        }
        serde_json::to_writer_pretty(tmp.as_file_mut(), store)?;
        tmp.as_file_mut().flush()?;
        tmp.as_file().sync_all()?;
        tmp.persist(&self.path)
            .map_err(|e| anyhow!("cannot replace {}: {}", self.path.display(), e.error))?;
        Ok(())
    }

    /// The stored token for this executor + network + app, if any.
    ///
    /// When this version has none, the newest older version of the same minor
    /// line that stored one for this executor and seed is copied here and
    /// removed from those older versions (`#1610`). `ws://` and `http://` name
    /// one executor; a seed-less `url|app` key an older client wrote belongs
    /// to no network and is ignored — never read and never moved. An empty
    /// token does not count. A read that finds nothing does not create the
    /// store.
    pub fn token(&self, url: &str, seed: &str, app: &str) -> Result<Option<String>> {
        let loaded = self.load()?;
        let canonical_key = session_key(url, seed, app);
        let canonical = loaded
            .versions
            .get(&self.version)
            .and_then(|session| session.tokens.get(&canonical_key))
            .is_some_and(|token| !token.is_empty());
        let have = token_in(&loaded, &self.version, url, seed, app);
        let will_adopt =
            have.is_none() && plan_adopt(&loaded, &self.version, url, seed, app).is_some();
        // A non-canonical spelling under this version is rewritten on read.
        let will_migrate = !canonical && (have.is_some() || will_adopt);
        if !loaded.legacy_folded && !loaded.imported && !will_adopt && !will_migrate {
            return Ok(have);
        }
        let version = self.version.clone();
        let url = url.to_string();
        let seed = seed.to_string();
        let app = app.to_string();
        self.transact(move |store| {
            let mut changed = store.legacy_folded;
            if token_in(store, &version, &url, &seed, &app).is_none() {
                if let Some(plan) = plan_adopt(store, &version, &url, &seed, &app) {
                    apply_adopt(store, &version, &url, &seed, &app, plan);
                    changed = true;
                }
            }
            changed |= migrate_key(store, &version, &url, &seed, &app);
            let tok = token_in(store, &version, &url, &seed, &app);
            (changed, tok)
        })
    }

    /// The seed hashes a token is stored under for this executor + app: the
    /// networks this executor URL has logged in as. A seed-less `url|app` key
    /// names none.
    pub fn stored_seeds(&self, url: &str, app: &str) -> Result<Vec<String>> {
        let store = self.load()?;
        let Some(session) = store.versions.get(&self.version) else {
            return Ok(vec![]);
        };
        Ok(session
            .tokens
            .keys()
            .filter_map(|key| {
                let (stored_url, seed, stored_app) = key_parts(key);
                if unescape(stored_app) == app && stored_url_is(stored_url, url) {
                    seed.map(unescape)
                } else {
                    None
                }
            })
            .collect())
    }

    pub fn set_token(&self, url: &str, seed: &str, app: &str, token: &str) -> Result<()> {
        let version = self.version.clone();
        let canonical = normalize_base_url(url);
        let seed = seed.to_string();
        let app = app.to_string();
        let token = token.to_string();
        let key = Self::key(&canonical, &seed, &app);
        self.transact(move |store| {
            let session = store.versions.entry(version).or_default();
            // Drop any other spelling of this executor + seed — one that
            // still carries a password or a query. Another network's key for
            // the same executor stays, and a seed-less `url|app` an older
            // client wrote is no network's: it is left alone, unread.
            let extras = session
                .tokens
                .keys()
                .any(|existing| existing != &key && key_matches(existing, &canonical, &seed, &app));
            let changed = extras || session.tokens.get(&key) != Some(&token);
            if extras {
                session.tokens.retain(|existing, _| {
                    existing == &key || !key_matches(existing, &canonical, &seed, &app)
                });
            }
            session.tokens.insert(key, token);
            (changed, ())
        })
    }

    /// Drop this executor's token for `app` — under `seed` when one is given,
    /// under every seed when it is `None` — on this version and on older
    /// same-minor versions. `set_token` leaves those older copies in place,
    /// and the next [`token`](Self::token) would adopt one. Newer versions
    /// stay. Remembered URLs stay.
    pub fn remove_token(&self, url: &str, seed: Option<&str>, app: &str) -> Result<()> {
        let version = self.version.clone();
        let url = url.to_string();
        let seed = seed.map(str::to_string);
        let app = app.to_string();
        self.transact(move |store| {
            let prefixes: Vec<String> = store
                .versions
                .keys()
                .filter(|prefix| {
                    prefix.as_str() == version || adoptable_from(prefix.as_str(), &version)
                })
                .cloned()
                .collect();
            let mut changed = false;
            for prefix in prefixes {
                let Some(session) = store.versions.get_mut(&prefix) else {
                    continue;
                };
                let before = session.tokens.len();
                session.tokens.retain(|key, _| match &seed {
                    Some(seed) => !key_matches(key, &url, seed, &app),
                    None => !key_matches_executor(key, &url, &app),
                });
                if session.tokens.len() != before {
                    changed = true;
                }
            }
            if changed {
                store
                    .versions
                    .retain(|_, session| !session.tokens.is_empty() || !session.urls.is_empty());
            }
            (changed, ())
        })
    }

    /// Forget this URL's token and remembered target on current/older same-minor
    /// versions, so fallback/adoption cannot resurrect a logged-out session.
    /// Other URLs, apps and newer versions are untouched. Does not revoke remotely.
    pub fn logout(&self, url: &str, app: &str) -> Result<()> {
        let version = self.version.clone();
        let url = normalize_base_url(url);
        let app = app.to_string();
        self.transact(move |store| {
            let mut changed = false;
            for (prefix, session) in &mut store.versions {
                if prefix != &version && !adoptable_from(prefix, &version) {
                    continue;
                }
                let before = session.tokens.len();
                session
                    .tokens
                    .retain(|key, _| !key_matches_executor(key, &url, &app));
                changed |= before != session.tokens.len();
                if session
                    .urls
                    .get(&app)
                    .is_some_and(|r| normalize_base_url(&r.url) == url)
                {
                    session.urls.remove(&app);
                    changed = true;
                }
            }
            (changed, ())
        })
    }

    /// Remove the token for this executor + app only while it is still
    /// `token`: a refused socket drops its own token, never a newer one
    /// another session stored meanwhile. Returns whether it removed one.
    /// Every spelling of the executor URL (`ws://` and `http://`) is removed,
    /// on this version and on older same-minor versions. An older copy of
    /// the same refused value would otherwise be adopted on the next read.
    /// A different value stays, including one a re-login stored.
    pub fn remove_token_if(&self, url: &str, app: &str, token: &str) -> Result<bool> {
        let version = self.version.clone();
        let url = url.to_string();
        let app = app.to_string();
        let token = token.to_string();
        self.transact(move |store| {
            let prefixes: Vec<String> = store
                .versions
                .keys()
                .filter(|prefix| {
                    prefix.as_str() == version || adoptable_from(prefix.as_str(), &version)
                })
                .cloned()
                .collect();
            let mut removed = false;
            for prefix in prefixes {
                let Some(session) = store.versions.get_mut(&prefix) else {
                    continue;
                };
                session.tokens.retain(|key, value| {
                    if key_matches_executor(key, &url, &app) && value == &token {
                        removed = true;
                        false
                    } else {
                        true
                    }
                });
            }
            if removed {
                store
                    .versions
                    .retain(|_, session| !session.tokens.is_empty() || !session.urls.is_empty());
            }
            (removed, removed)
        })
    }

    /// Drop `app`'s tokens whose URL is loopback (`localhost`, 127.0.0.0/8,
    /// `::1`) at `port`, on this version and older same-minor versions.
    /// Other ports, apps, and remote hosts stay.
    pub fn remove_loopback_at_port(&self, port: u16, app: &str) -> Result<()> {
        let version = self.version.clone();
        let app = app.to_string();
        self.transact(move |store| {
            let prefixes: Vec<String> = store
                .versions
                .keys()
                .filter(|prefix| {
                    prefix.as_str() == version || adoptable_from(prefix.as_str(), &version)
                })
                .cloned()
                .collect();
            let mut changed = false;
            for prefix in prefixes {
                let Some(session) = store.versions.get_mut(&prefix) else {
                    continue;
                };
                let before = session.tokens.len();
                session
                    .tokens
                    .retain(|key, _| !key_is_loopback_port(key, port, &app));
                if session.tokens.len() != before {
                    changed = true;
                }
            }
            if changed {
                store
                    .versions
                    .retain(|_, session| !session.tokens.is_empty() || !session.urls.is_empty());
            }
            (changed, ())
        })
    }

    /// The URL `app` last connected to — TS `ad4m-url`, per app.
    /// This version's own URL wins. When it has none, the newest older
    /// same-minor URL is returned, pinned flag included. Nothing is written.
    pub fn last_url(&self, app: &str) -> Result<Option<RememberedUrl>> {
        let store = self.load()?;
        if let Some(remembered) = store
            .versions
            .get(&self.version)
            .and_then(|session| session.urls.get(app))
        {
            return Ok(Some(remembered.clone()));
        }
        let mut best: Option<(&str, &RememberedUrl)> = None;
        for (prefix, session) in &store.versions {
            if !adoptable_from(prefix, &self.version) {
                continue;
            }
            let Some(remembered) = session.urls.get(app) else {
                continue;
            };
            let newer = match best {
                None => true,
                Some((best_version, _)) => {
                    compare_versions(prefix, best_version) == std::cmp::Ordering::Greater
                }
            };
            if newer {
                best = Some((prefix.as_str(), remembered));
            }
        }
        Ok(best.map(|(_, remembered)| remembered.clone()))
    }

    pub fn set_last_url(
        &self,
        app: &str,
        url: &str,
        pinned: bool,
        seed_hash: Option<&str>,
    ) -> Result<()> {
        let version = self.version.clone();
        let app = app.to_string();
        let entry = RememberedUrl {
            url: normalize_base_url(url),
            pinned,
            seed_hash: seed_hash.map(str::to_string),
        };
        self.transact(move |store| {
            let session = store.versions.entry(version).or_default();
            let changed = session.urls.get(&app) != Some(&entry);
            session.urls.insert(app, entry);
            (changed, ())
        })
    }
}

/// Package versions ordered as TS `compareVersions` orders them: a release
/// ranks above its own prereleases. Pre-release identifiers compare with
/// numeric `localeCompare` ordering, which differs from SemVer for identifiers
/// that mix digits and letters (`-10` ranks above `-2a`).
pub fn compare_versions(a: &str, b: &str) -> std::cmp::Ordering {
    fn split(v: &str) -> (&str, &str) {
        match v.split_once('-') {
            Some((core, pre)) => (core, pre),
            None => (v, ""),
        }
    }
    let (a_core, a_pre) = split(a);
    let (b_core, b_pre) = split(b);
    let by_core = compare_numeric(a_core, b_core);
    if by_core != std::cmp::Ordering::Equal || a_pre == b_pre {
        return by_core;
    }
    if a_pre.is_empty() {
        return std::cmp::Ordering::Greater;
    }
    if b_pre.is_empty() {
        return std::cmp::Ordering::Less;
    }
    compare_numeric(a_pre, b_pre)
}

/// `localeCompare` with `numeric: true`: digit runs compare as integers.
fn compare_numeric(a: &str, b: &str) -> std::cmp::Ordering {
    let (mut a, mut b) = (a.chars().peekable(), b.chars().peekable());
    loop {
        match (a.peek().copied(), b.peek().copied()) {
            (None, None) => return std::cmp::Ordering::Equal,
            (None, Some(_)) => return std::cmp::Ordering::Less,
            (Some(_), None) => return std::cmp::Ordering::Greater,
            (Some(x), Some(y)) if x.is_ascii_digit() && y.is_ascii_digit() => {
                let na = take_number(&mut a);
                let nb = take_number(&mut b);
                if na != nb {
                    return na.cmp(&nb);
                }
            }
            (Some(x), Some(y)) => {
                a.next();
                b.next();
                if x != y {
                    return x.cmp(&y);
                }
            }
        }
    }
}

fn take_number(chars: &mut std::iter::Peekable<std::str::Chars<'_>>) -> u128 {
    let mut n: u128 = 0;
    while let Some(c) = chars.peek().copied() {
        if !c.is_ascii_digit() {
            break;
        }
        chars.next();
        n = n
            .saturating_mul(10)
            .saturating_add(u128::from(c as u8 - b'0'));
    }
    n
}

/// `major.minor` of a version (`0.13` for `0.13.1-staging.5`). `None` when
/// `version` is not `major.minor.patch` with an optional `-prerelease`.
///
/// Matches TS `minorLine`: the patch must be followed by `-` or the end of
/// the string. `0.13.0.1` and `0.13.0+build` are not prefixes.
fn minor_line(version: &str) -> Option<&str> {
    let bytes = version.as_bytes();
    let mut i = 0;
    let major_len = count_digits(bytes, i);
    if major_len == 0 || bytes.get(i + major_len) != Some(&b'.') {
        return None;
    }
    i += major_len + 1;
    let minor_len = count_digits(bytes, i);
    if minor_len == 0 || bytes.get(i + minor_len) != Some(&b'.') {
        return None;
    }
    let minor_end = i + minor_len;
    i = minor_end + 1;
    let patch_len = count_digits(bytes, i);
    if patch_len == 0 {
        return None;
    }
    i += patch_len;
    match bytes.get(i) {
        None | Some(b'-') => version.get(..minor_end),
        _ => None,
    }
}

fn count_digits(bytes: &[u8], start: usize) -> usize {
    let Some(tail) = bytes.get(start..) else {
        return 0;
    };
    tail.iter().take_while(|byte| byte.is_ascii_digit()).count()
}

/// Whether `prefix` may give its session to `current`: an older version of
/// the same minor line (TS `adoptableFrom`).
fn adoptable_from(prefix: &str, current: &str) -> bool {
    match (minor_line(current), minor_line(prefix)) {
        (Some(line), Some(prefix_line)) if line == prefix_line => {
            compare_versions(prefix, current) == std::cmp::Ordering::Less
        }
        _ => false,
    }
}

/// `|` in a field is written as `%7C`, so a raw `|` is a separator. Lookup
/// and removal use this same key.
fn session_key(url: &str, seed: &str, app: &str) -> String {
    format!(
        "{}|{}|{}",
        normalize_base_url(url).replace('|', "%7C"),
        seed.replace('|', "%7C"),
        app.replace('|', "%7C")
    )
}

/// The fields of a stored key: `url|seed|app`, or `url|app` from before the
/// seed joined the key. A field may still carry a raw `|` from before
/// escaping; the url is then its leading part and the app its suffix.
fn key_parts(key: &str) -> (&str, Option<&str>, &str) {
    let Some((head, app)) = key.rsplit_once('|') else {
        return (key, None, "");
    };
    match head.rsplit_once('|') {
        Some((url, seed)) => (url, Some(seed), app),
        None => (head, None, app),
    }
}

/// The `|` content of a stored field (`%7C` on the wire) back as `|`.
fn unescape(field: &str) -> String {
    field.replace("%7C", "|")
}

/// A field of a stored key, unescaped and normalized, is this URL.
fn stored_url_is(stored_url: &str, url: &str) -> bool {
    normalize_base_url(&unescape(stored_url)) == normalize_base_url(url)
}

fn read_store_file(path: &std::path::Path) -> Result<Option<StoreFile>> {
    match std::fs::read_to_string(path) {
        Ok(text) => serde_json::from_str(&text)
            .map(Some)
            .map_err(|e| anyhow!("token store {} is corrupt: {e}", path.display())),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(e) => Err(anyhow!("cannot read token store {}: {e}", path.display())),
    }
}

/// `key` is a stored `url|seed|app` (or the older `url|app`) whose host is
/// loopback and whose port is `port`. The scheme default counts: normalization
/// omits `:80` and `:443`, and `Url::port` is then `None`.
fn key_is_loopback_port(key: &str, port: u16, app: &str) -> bool {
    let (stored_url, _seed, stored_app) = key_parts(key);
    let stored_url = if unescape(stored_app) == app {
        stored_url.to_string()
    } else {
        // A field carried a raw `|`: the app is the suffix, the url the rest.
        match key.strip_suffix(&format!("|{app}")) {
            Some(url) => url.to_string(),
            None => return false,
        }
    };
    let Ok(parsed) = reqwest::Url::parse(&normalize_base_url(&unescape(&stored_url))) else {
        return false;
    };
    parsed.port_or_known_default() == Some(port) && host_is_loopback(&parsed)
}

fn host_is_loopback(parsed: &reqwest::Url) -> bool {
    match parsed.host_str() {
        Some(host) if host.eq_ignore_ascii_case("localhost") => true,
        Some(host) => {
            let bare = host.trim_start_matches('[').trim_end_matches(']');
            bare.parse::<std::net::IpAddr>()
                .is_ok_and(|ip| ip.is_loopback())
        }
        None => false,
    }
}

/// `key` is a spelling of this executor + network + app: the seeded
/// `url|seed|app` (any escaping). A seed-less `url|app` an older client wrote
/// is no network's and never matches.
fn key_matches(key: &str, url: &str, seed: &str, app: &str) -> bool {
    if key == session_key(url, seed, app) {
        return true;
    }
    let (stored_url, stored_seed, stored_app) = key_parts(key);
    stored_seed.is_some_and(|s| unescape(s) == seed)
        && unescape(stored_app) == app
        && stored_url_is(stored_url, url)
}

/// `key` belongs to this executor + app under any seed (`url|seed|app` and
/// `url|app` alike): removal drops every network's token of the executor.
fn key_matches_executor(key: &str, url: &str, app: &str) -> bool {
    let (stored_url, _seed, stored_app) = key_parts(key);
    if unescape(stored_app) == app && stored_url_is(stored_url, url) {
        return true;
    }
    key.strip_suffix(&format!("|{app}"))
        .is_some_and(|stripped| normalize_base_url(stripped) == normalize_base_url(url))
}

/// If `version`'s session holds (url, seed, app) under a non-canonical
/// spelling — one with unescaped `|` or a `ws://` URL — move it to
/// `url|seed|app`.
fn migrate_key(store: &mut StoreFile, version: &str, url: &str, seed: &str, app: &str) -> bool {
    let canonical = session_key(url, seed, app);
    let Some(session) = store.versions.get_mut(version) else {
        return false;
    };
    // A token under the canonical key stays: an empty alias (a seed-less
    // `url|app` an older client wrote) must not overwrite it, and an empty
    // value is no session to adopt anyway.
    if session
        .tokens
        .get(&canonical)
        .is_some_and(|t| !t.is_empty())
    {
        return false;
    }
    let old = session
        .tokens
        .iter()
        .find(|(key, token)| {
            **key != canonical && !token.is_empty() && key_matches(key, url, seed, app)
        })
        .map(|(key, _)| key.clone());
    let Some(old) = old else {
        return false;
    };
    let token = session.tokens.remove(&old).unwrap();
    session.tokens.insert(canonical, token);
    true
}

fn token_in(store: &StoreFile, version: &str, url: &str, seed: &str, app: &str) -> Option<String> {
    store
        .versions
        .get(version)
        .and_then(|session| token_in_session(session, url, seed, app))
}

fn token_in_session(session: &VersionSession, url: &str, seed: &str, app: &str) -> Option<String> {
    let exact = session_key(url, seed, app);
    if let Some(token) = session.tokens.get(&exact).filter(|token| !token.is_empty()) {
        return Some(token.clone());
    }
    session.tokens.iter().find_map(|(key, token)| {
        if token.is_empty() || !key_matches(key, url, seed, app) {
            return None;
        }
        Some(token.clone())
    })
}

fn plan_adopt(
    store: &StoreFile,
    version: &str,
    url: &str,
    seed: &str,
    app: &str,
) -> Option<AdoptPlan> {
    if token_in(store, version, url, seed, app).is_some() {
        return None;
    }
    let want = normalize_base_url(url);
    let mut best_version: Option<String> = None;
    let mut best_token: Option<String> = None;
    let mut drop_versions = Vec::new();
    for (prefix, session) in &store.versions {
        if !adoptable_from(prefix, version) {
            continue;
        }
        let Some(token) = token_in_session(session, &want, seed, app) else {
            continue;
        };
        drop_versions.push(prefix.clone());
        let better = match &best_version {
            None => true,
            Some(best) => compare_versions(prefix, best) == std::cmp::Ordering::Greater,
        };
        if better {
            best_version = Some(prefix.clone());
            best_token = Some(token);
        }
    }
    let token = best_token?;
    let source = best_version?;
    let remembered = store
        .versions
        .get(&source)
        .and_then(|session| session.urls.get(app))
        .filter(|remembered| normalize_base_url(&remembered.url) == want)
        .cloned();
    Some(AdoptPlan {
        token,
        remembered,
        drop_versions,
    })
}

fn apply_adopt(
    store: &mut StoreFile,
    version: &str,
    url: &str,
    seed: &str,
    app: &str,
    plan: AdoptPlan,
) {
    let want = normalize_base_url(url);
    {
        let session = store.versions.entry(version.to_string()).or_default();
        session
            .tokens
            .insert(session_key(&want, seed, app), plan.token);
        if let Some(remembered) = plan.remembered {
            session.urls.entry(app.to_string()).or_insert(remembered);
        }
    }
    for prefix in plan.drop_versions {
        if let Some(session) = store.versions.get_mut(&prefix) {
            session
                .tokens
                .retain(|key, _| !key_matches(key, &want, seed, app));
            if session
                .urls
                .get(app)
                .is_some_and(|remembered| normalize_base_url(&remembered.url) == want)
            {
                session.urls.remove(app);
            }
        }
    }
    store
        .versions
        .retain(|_, session| !session.tokens.is_empty() || !session.urls.is_empty());
}

// ── URL resolution ──

/// One canonical executor identity (TS `wsUrlToHttpBase`, plus host case,
/// default ports, and no secrets).
///
/// Parsed once, before a connection, a token key, or an error line.
/// `ws(s)://` becomes `http(s)://`. Userinfo, query, and fragment are
/// dropped, so a password cannot reach a token key or a diagnostic. The
/// host is lower case. A default port (`:80` for `http`/`ws`, `:443` for
/// `https`/`wss`) is omitted. A trailing slash that is only the empty
/// path is omitted.
pub fn normalize_base_url(url: &str) -> String {
    let trimmed = url.trim();
    let Ok(parsed) = reqwest::Url::parse(trimmed) else {
        return redact_unparsed(trimmed);
    };
    let scheme = match parsed.scheme() {
        "ws" => "http",
        "wss" => "https",
        other => other,
    };
    let Some(host) = parsed.host_str() else {
        return redact_unparsed(trimmed);
    };
    // `host_str` already brackets an IPv6 address (`[::1]`). Wrapping again
    // turns `http://[::1]:12000` into `http://[[::1]]:12000`. Wrap only when
    // the host is not already bracketed. A colon still means an IPv6
    // literal; a domain host has none.
    let host = if host.contains(':') && !host.starts_with('[') {
        format!("[{host}]")
    } else {
        host.to_string()
    };
    let mut out = format!("{scheme}://{host}");
    // `port()` is `None` when the port is the default for the scheme, so
    // `:80` and `:443` fall out after the ws→http / wss→https rename.
    if let Some(port) = parsed.port() {
        out.push(':');
        out.push_str(&port.to_string());
    }
    let path = parsed.path().trim_end_matches('/');
    if !path.is_empty() && path != "/" {
        out.push_str(path);
    }
    out
}

/// A string that is not a URL. Still drop a userinfo, query, or fragment
/// so a password is not echoed when parsing fails.
fn redact_unparsed(raw: &str) -> String {
    let trimmed = raw.trim().trim_end_matches('/');
    let (scheme, rest) = match trimmed.split_once("://") {
        Some((scheme, rest)) => (Some(scheme), rest),
        None => (None, trimmed),
    };
    let rest = rest.split(['?', '#']).next().unwrap_or(rest);
    let rest = rest.rsplit_once('@').map(|(_, host)| host).unwrap_or(rest);
    let rest = rest.trim_end_matches('/');
    match scheme {
        Some(scheme) => format!("{scheme}://{rest}"),
        None => rest.to_string(),
    }
}

/// Refuse to send credentials to a plaintext executor that is not on
/// loopback, unless `allow_insecure_remote` is set.
///
/// `ad4m login` calls this before either path opens a socket. The admin
/// credential would otherwise ride the socket URL.
pub fn refuse_insecure_remote(base_url: &str, allow_insecure_remote: bool) -> Result<()> {
    if allow_insecure_remote || !plaintext_remote(base_url) {
        return Ok(());
    }
    Err(ConnectError::InsecureTransport {
        url: base_url.to_string(),
    }
    .into())
}

/// Whether credentials sent to `base_url` travel unencrypted off this
/// machine: plain `http` (after `normalize_base_url`) to a host that is not
/// loopback (`localhost`, 127.0.0.0/8, `::1`). `localhost` passes by name,
/// so `WsIo` never resolves it: both its dials go to 127.0.0.1 / ::1.
fn plaintext_remote(base_url: &str) -> bool {
    let Ok(url) = reqwest::Url::parse(base_url) else {
        return true; // unparsable: do not vouch for it
    };
    if url.scheme() != "http" {
        return url.scheme() != "https";
    }
    let Some(host) = url.host_str() else {
        return true;
    };
    if host.eq_ignore_ascii_case("localhost") {
        return false;
    }
    let ip = host.trim_start_matches('[').trim_end_matches(']');
    !ip.parse::<std::net::IpAddr>()
        .is_ok_and(|ip| ip.is_loopback())
}

// ── The session ──

/// The auth read — `readAuth` in TS.
enum Reading {
    Authenticated,
    Locked,
    /// `refused`: the error named a dead token (401, or 403 matching
    /// `DEAD_TOKEN`), or the socket itself closed 1008 — drop the token.
    Unauthenticated {
        refused: bool,
    },
}

/// A connection's whole state, like TS `Ad4mConnect`: the resolved URL, the
/// adopted socket, the auth state, and the stored token — re-runnable
/// (`connect` again after `Unauthenticated`).
pub struct Ad4mConnect<E: ExecutorIo = WsIo> {
    opts: ConnectOptions,
    io: E,
    store: TokenStore,
    url: Option<String>,
    /// Whether `url` was chosen (explicit option or a pinned remembered
    /// URL) rather than discovered — remembered that way.
    pinned: bool,
    rpc: Option<E::Rpc>,
    /// The seed hash of the network `url` answered on its last `runtime.info`
    /// read: the token store keys on it. `None` until a socket reported it.
    network_seed: Option<String>,
    state: watch::Sender<AuthState>,
    /// The generation of the adopted socket, bumped by every `adopt` and
    /// `disconnect`. A socket's refusal callback acts only while its own
    /// generation is current, and the lock orders its publication against
    /// `connect`'s final one (F4, TS `core.ts:255`).
    current: Arc<std::sync::Mutex<u64>>,
}

impl Ad4mConnect<WsIo> {
    /// A session over the real transport (`reqwest` + `WsRpcClient`).
    pub fn new(opts: ConnectOptions) -> Result<Self> {
        Self::with_io(opts, WsIo::new())
    }

    /// The `Ad4mClient` of the session's socket, once `connect` ran.
    pub fn client(&self) -> Option<Ad4mClient> {
        self.rpc
            .as_ref()
            .map(|rpc| Ad4mClient::from_ws(rpc.clone()))
    }
}

impl<E: ExecutorIo> Ad4mConnect<E> {
    /// A session over `io` — `WsIo` in production, fakes in tests.
    pub fn with_io(opts: ConnectOptions, io: E) -> Result<Self> {
        let dir = opts.token_dir.clone().unwrap_or_else(default_token_dir);
        let (state, _) = watch::channel(AuthState::Unauthenticated);
        Ok(Self {
            opts,
            io,
            store: TokenStore::new(dir),
            url: None,
            pinned: false,
            rpc: None,
            network_seed: None,
            state,
            current: Arc::new(std::sync::Mutex::new(0)),
        })
    }

    /// The resolved URL, once `connect` ran.
    pub fn url(&self) -> Option<&str> {
        self.url.as_deref()
    }

    /// The adopted socket.
    pub fn rpc(&self) -> Option<&E::Rpc> {
        self.rpc.as_ref()
    }

    /// The current auth state.
    pub fn state(&self) -> AuthState {
        *self.state.borrow()
    }

    /// A receiver the app can `changed().await`: a mid-session token refusal
    /// (grant revoked, token expired) flips it to `Unauthenticated` and drops
    /// the stored token, so the app re-runs `connect` (TS `watchAuth` +
    /// `discardToken`). The state changes even when the store cannot delete
    /// the token (that store error is discarded): the deletion is not
    /// guaranteed.
    pub fn watch_state(&self) -> watch::Receiver<AuthState> {
        self.state.subscribe()
    }

    /// The token store (e.g. to drop credentials on sign-out).
    pub fn store(&self) -> &TokenStore {
        &self.store
    }

    fn set_state(&self, state: AuthState) -> AuthState {
        // `send_replace`: `send` stores nothing while no receiver is alive,
        // and `state()` would keep reporting the stale value (F2).
        self.state.send_replace(state);
        state
    }

    /// Run the flow: resolve the URL, try the stored token, and when nothing
    /// stored works go through the capability handshake (single-user) or the
    /// email sign-in (multi-user). Returns the end state — `Locked` is not an
    /// error: the wallet must be unlocked, then run again.
    ///
    /// `Ok` means the flow completed, not that it authenticated: check the
    /// returned state. It can be `Ok(AuthState::Unauthenticated)` when the
    /// executor refused the new socket's token while `connect` was adopting
    /// it, or when a newer session replaced it. And any socket can be
    /// refused just after `connect` returns: follow `watch_state`.
    pub async fn connect(&mut self, prompts: &mut impl ConnectPrompts) -> Result<AuthState> {
        prompts.status(ConnectStatus::Connecting);
        let (url, pinned) = self.resolve_url().await?;
        // Before any token goes out (it rides the socket URL) or any prompt
        // is asked (F5).
        refuse_insecure_remote(&url, self.opts.insecure_remote)?;
        self.url = Some(url.clone());
        self.pinned = pinned;

        // A stored token answers `agent.status` in one call on a good session;
        // it is looked up under a seed hash: a token minted on another network
        // is never presented. `--email` still runs email sign-in. The stored
        // token stays until that sign-in stores its own, and stays if the
        // sign-in fails.
        let email_chosen = self.opts.email.is_some();

        // The remembered URL names the seed this executor last reported: a
        // token keyed under it opens a socket of its own at once, and
        // `runtime.info` verifies the network on that socket in parallel with
        // the auth read — the check rides along, so the common case has no
        // anonymous session and no serial round trip before the token is
        // tried. A mismatch means the URL moved to another network: that token
        // goes, and the flow re-authenticates.
        if let Some(seed) = self.remembered_seed(&url)? {
            if let Some(token) = self.store.token(&url, &seed, &self.opts.app.name)? {
                match self.open_read_and_seed(&url, &token).await {
                    Ok((reading, reported, rpc)) => {
                        if reported.as_deref().is_some_and(|now| now != seed) {
                            rpc.close().await;
                            // The real network, for the token lookup below.
                            self.network_seed = reported;
                            self.store
                                .remove_token_if(&url, &self.opts.app.name, &token)?;
                        } else {
                            // Same network, or one that will not say: a token
                            // the executor accepts is its own verdict.
                            self.network_seed = Some(reported.unwrap_or(seed));
                            match reading {
                                Reading::Authenticated if !email_chosen => {
                                    let _ = self.remember_url(&url);
                                    let generation = self.adopt(rpc, &token).await;
                                    return Ok(self.publish(generation, AuthState::Authenticated));
                                }
                                Reading::Locked if !email_chosen => {
                                    let generation = self.adopt(rpc, &token).await;
                                    return Ok(self.publish(generation, AuthState::Locked));
                                }
                                _ => {
                                    rpc.close().await;
                                    if let Reading::Unauthenticated { refused: true } = reading {
                                        self.store.remove_token_if(
                                            &url,
                                            &self.opts.app.name,
                                            &token,
                                        )?;
                                    }
                                }
                            }
                        }
                    }
                    Err(e) => {
                        // The socket never opened: connectivity, not auth — the
                        // token may still be good next time, so keep it.
                        eprintln!("[ad4m-connect] stored-token connect failed: {e}");
                    }
                }
            }
        }

        // The anonymous socket: reads the network (its seed hash keys the
        // token store) and the mode, and serves the auth calls. On an
        // executor without an admin credential a loopback caller is the
        // operator, so `agent.status` answers and there is nothing to mint.
        // An explicit email is an account. That session is not it, and a
        // single-user executor has no email sign-in to switch to.
        let anon = self.io.rpc(&url, "").await?;
        // The seed the verify already read is reused; the auth read is only
        // asked without `--email` — either read rides along with the other.
        let (seed, anon_auth) = match (self.network_seed.clone(), email_chosen) {
            (Some(seed), true) => (Some(seed), None),
            (Some(seed), false) => {
                let auth = self.read_auth(&anon).await;
                (Some(seed), Some(auth))
            }
            (None, true) => (self.network_seed(&anon).await, None),
            (None, false) => {
                let (seed, auth) = tokio::join!(self.network_seed(&anon), self.read_auth(&anon));
                (seed, Some(auth))
            }
        };
        self.network_seed = seed.clone();

        if let Some(seed) = seed.as_deref() {
            if let Some(token) = self.store.token(&url, seed, &self.opts.app.name)? {
                match self.open_and_read(&url, &token).await {
                    Ok((Reading::Authenticated, rpc)) if !email_chosen => {
                        anon.close().await;
                        let _ = self.remember_url(&url);
                        let generation = self.adopt(rpc, &token).await;
                        return Ok(self.publish(generation, AuthState::Authenticated));
                    }
                    Ok((Reading::Locked, rpc)) if !email_chosen => {
                        anon.close().await;
                        let generation = self.adopt(rpc, &token).await;
                        return Ok(self.publish(generation, AuthState::Locked));
                    }
                    Ok((Reading::Authenticated | Reading::Locked, rpc)) => {
                        rpc.close().await;
                    }
                    Ok((Reading::Unauthenticated { refused }, rpc)) => {
                        rpc.close().await;
                        if refused {
                            self.store
                                .remove_token_if(&url, &self.opts.app.name, &token)?;
                        }
                    }
                    Err(e) => {
                        // The socket never opened: connectivity, not auth — the
                        // token may still be good next time, so keep it.
                        eprintln!("[ad4m-connect] stored-token connect failed: {e}");
                    }
                }
            }
        }

        if let Some(anon_auth) = anon_auth {
            match anon_auth {
                Reading::Authenticated => {
                    let _ = self.remember_url(&url);
                    let generation = self.adopt(anon, "").await;
                    return Ok(self.publish(generation, AuthState::Authenticated));
                }
                Reading::Locked => {
                    let generation = self.adopt(anon, "").await;
                    return Ok(self.publish(generation, AuthState::Locked));
                }
                Reading::Unauthenticated { .. } => {}
            }
        }

        // TS `isMultiUser`: a failure means single-user.
        let multi_user = anon
            .call("user.multiUserEnabled", json!({}))
            .await
            .ok()
            .and_then(|v| v.as_bool())
            .unwrap_or(false);
        if email_chosen && !multi_user {
            anon.close().await;
            return Err(anyhow!(
                "{url} has no email sign-in, so the requested account was not used"
            ));
        }

        let jwt = if multi_user {
            self.email_login(&anon, prompts).await
        } else {
            self.capability_handshake(&anon, prompts).await
        };
        // The anonymous socket is always closed — a dropped WsRpcClient keeps
        // its reader (and reconnect task) alive.
        anon.close().await;
        let jwt = jwt?;

        // The minted token opens the real session; it must read authenticated.
        let rpc = self.io.rpc(&url, &jwt).await?;
        match self.read_auth(&rpc).await {
            r @ (Reading::Authenticated | Reading::Locked) => {
                // The anonymous socket's read may predate the agent this
                // handshake initialized: read the seed again on the session.
                let seed = self.network_seed(&rpc).await.or(seed);
                self.network_seed = seed.clone();
                // A locked wallet is a state, not a bad token: keep it (TS
                // stores the JWT before `connect()` re-checks the wallet). An
                // executor that still will not say its seed gets none stored:
                // the key would not be a network's.
                if let Some(seed) = &seed {
                    if let Err(e) = self.store.set_token(&url, seed, &self.opts.app.name, &jwt) {
                        // Nothing adopts this socket, and dropping the handle
                        // would leave its reader running (N3).
                        rpc.close().await;
                        return Err(e);
                    }
                }
                let _ = self.remember_url(&url);
                let authed = matches!(r, Reading::Authenticated);
                let generation = self.adopt(rpc, &jwt).await;
                Ok(self.publish(
                    generation,
                    if authed {
                        AuthState::Authenticated
                    } else {
                        AuthState::Locked
                    },
                ))
            }
            Reading::Unauthenticated { .. } => {
                rpc.close().await;
                Err(anyhow!(
                    "the executor still refuses the token it just minted"
                ))
            }
        }
    }

    /// Drop the session and the stored token (TS `disconnect`). The socket
    /// is closed and `Unauthenticated` published even when the store fails;
    /// the store's error is returned after.
    pub async fn disconnect(&mut self) -> Result<()> {
        // The closed socket's refusal, if one is still in flight, is stale.
        *self.current.lock().unwrap() += 1;
        if let Some(rpc) = self.rpc.take() {
            rpc.close().await;
        }
        // The socket is gone whatever the store says: publish that first,
        // then report the store's error (N3).
        self.set_state(AuthState::Unauthenticated);
        if let Some(url) = &self.url {
            // A session whose network seed was never learnt has no token key to
            // name: removing under every seed would drop another network's
            // stored login at this URL. Only the known seed's token goes.
            if let Some(seed) = self.network_seed.as_deref() {
                self.store
                    .remove_token(url, Some(seed), &self.opts.app.name)?;
            }
            self.store.set_last_url(
                &self.opts.app.name,
                url,
                self.pinned,
                self.network_seed.as_deref(),
            )?;
        }
        Ok(())
    }

    /// Install `rpc` (opened with `token`) as the session's socket under a
    /// new generation, closing the replaced one, and wire the mid-session
    /// refusal: while this socket is still the session's, drop the token it
    /// was opened with and go `Unauthenticated`. A replaced socket's late
    /// refusal changes nothing. Returns the generation for `publish`.
    async fn adopt(&mut self, rpc: E::Rpc, token: &str) -> u64 {
        let generation = {
            let mut current = self.current.lock().unwrap();
            *current += 1;
            *current
        };
        let store = self.store.clone();
        let url = self.url.clone();
        let app = self.opts.app.name.clone();
        let token = token.to_string();
        let state = self.state.clone();
        let current = self.current.clone();
        // If this socket was refused already, the callback runs right here,
        // under its own (current) generation, and `publish` sees
        // `auth_failed`.
        rpc.on_auth_failed(Arc::new(move |reason| {
            let current = current.lock().unwrap();
            if *current != generation {
                return; // a replaced socket: not the session's any more
            }
            eprintln!("[ad4m-connect] the executor refused the token: {reason}");
            if let Some(url) = &url {
                if !token.is_empty() {
                    let _ = store.remove_token_if(url, &app, &token);
                }
            }
            // `send_replace`: kept with no receiver alive (F2).
            state.send_replace(AuthState::Unauthenticated);
        }))
        .await;
        if let Some(old) = self.rpc.replace(rpc) {
            old.close().await;
        }
        generation
    }

    /// `connect`'s final publication: `state` only while the socket adopted
    /// under `generation` is still the session's and still accepted. A
    /// refusal that won the race already published `Unauthenticated` (or
    /// will, after this lock), so that is what `connect` reports.
    fn publish(&self, generation: u64, state: AuthState) -> AuthState {
        let current = self.current.lock().unwrap();
        let refused = self.rpc.as_ref().is_none_or(|rpc| rpc.auth_failed());
        if *current != generation || refused {
            return AuthState::Unauthenticated;
        }
        self.state.send_replace(state);
        state
    }

    /// The seed hash of the network `rpc` answers for (`runtime.info.network
    /// .seedHash`), `None` when the executor will not say — the call is open to
    /// any caller, agent or none. The token store keys on it: a stored token is
    /// only tried once the network is known.
    async fn network_seed(&self, rpc: &E::Rpc) -> Option<String> {
        let info = rpc.call("runtime.info", json!({})).await.ok()?;
        let info: crate::types::RuntimeInfo = serde_json::from_value(info).ok()?;
        Some(info.network.seed_hash)
    }

    fn remember_url(&self, url: &str) -> Result<()> {
        self.store.set_last_url(
            &self.opts.app.name,
            url,
            self.pinned,
            self.network_seed.as_deref(),
        )
    }

    /// Ordered candidates, each with whether it was chosen (pinned) rather
    /// than discovered. An explicit URL is the only candidate. Otherwise:
    /// explicit port → this app's pinned remembered URL →
    /// the `executor-port` file of each network's data folder (`~/.ad4m`,
    /// `~/.ad4m-staging`, `~/.ad4m-dev`) → this app's discovered remembered URL →
    /// the default port. First `/health` win.
    fn candidates(&self) -> Result<Vec<(String, bool)>> {
        if let Some(url) = &self.opts.url {
            return Ok(vec![(normalize_base_url(url), true)]);
        }
        let mut out: Vec<(String, bool)> = Vec::new();
        let mut push = |u: String, pinned: bool| {
            if !out.iter().any(|(seen, _)| *seen == u) {
                out.push((u, pinned));
            }
        };
        if let Some(port) = self.opts.port {
            push(format!("http://127.0.0.1:{port}"), true);
        }
        let remembered = if self.opts.use_stored_url {
            self.store.last_url(&self.opts.app.name)?
        } else {
            None
        };
        if let Some(r) = remembered.as_ref().filter(|r| r.pinned) {
            push(normalize_base_url(&r.url), true);
        }
        let port_files = match &self.opts.executor_port_file {
            Some(file) => vec![file.clone()],
            None => default_executor_port_files(),
        };
        for port in read_executor_ports(&port_files) {
            push(format!("http://127.0.0.1:{port}"), false);
        }
        if let Some(r) = remembered.as_ref().filter(|r| !r.pinned) {
            push(normalize_base_url(&r.url), false);
        }
        push(format!("http://127.0.0.1:{DEFAULT_PORT}"), false);
        Ok(out)
    }

    async fn resolve_url(&self) -> Result<(String, bool)> {
        let candidates = self.candidates()?;
        let mut tried = Vec::new();
        for (url, pinned) in candidates {
            tried.push(url.clone());
            match self.io.healthy(&url).await {
                Ok(()) => return Ok((url, pinned)),
                Err(e) => eprintln!("[ad4m-connect] {url} is not an AD4M executor: {e}"),
            }
        }
        Err(ConnectError::ExecutorNotFound { tried }.into())
    }

    /// Open a socket with `token` and read its auth — a helper so a socket
    /// failure is not confused with an auth one.
    async fn open_and_read(&self, url: &str, token: &str) -> Result<(Reading, E::Rpc)> {
        let rpc = self.io.rpc(url, token).await?;
        let reading = self.read_auth(&rpc).await;
        Ok((reading, rpc))
    }

    /// Open a socket with `token` and read its auth and the network's seed in
    /// parallel — two calls on one socket, so the verify rides along with the
    /// read instead of adding a round trip.
    async fn open_read_and_seed(
        &self,
        url: &str,
        token: &str,
    ) -> Result<(Reading, Option<String>, E::Rpc)> {
        let rpc = self.io.rpc(url, token).await?;
        let (reading, seed) = tokio::join!(self.read_auth(&rpc), self.network_seed(&rpc));
        Ok((reading, seed, rpc))
    }

    /// The seed hash the remembered URL recorded for `url`
    /// (`RememberedUrl.seed_hash`), `None` when the remembered URL is another
    /// executor's: the token store can then be keyed only by a live read.
    fn remembered_seed(&self, url: &str) -> Result<Option<String>> {
        Ok(self
            .store
            .last_url(&self.opts.app.name)?
            .filter(|r| stored_url_is(&r.url, url))
            .and_then(|r| r.seed_hash))
    }

    /// TS `readAuth`: `agent.status` first; `agent.isLocked` (open to
    /// anonymous callers) tells a locked wallet from a refused token.
    async fn read_auth(&self, rpc: &E::Rpc) -> Reading {
        let status_err = match rpc.call("agent.status", json!({})).await {
            Ok(v) => {
                let initialized = v
                    .get("isInitialized")
                    .and_then(Value::as_bool)
                    .unwrap_or(false);
                let unlocked = v
                    .get("isUnlocked")
                    .and_then(Value::as_bool)
                    .unwrap_or(false);
                return if initialized && unlocked {
                    Reading::Authenticated
                } else {
                    Reading::Locked
                };
            }
            Err(e) => e,
        };
        if says_locked(&status_err) {
            return Reading::Locked;
        }
        // The socket may have closed 1008 before the reply: that is a refusal
        // too, whatever the call's error says.
        let refused = refuses_token(&status_err) || rpc.auth_failed();
        match rpc.call("agent.isLocked", json!({})).await {
            Ok(v) if v.as_bool() == Some(true) => return Reading::Locked,
            Err(e) if says_locked(&e) => return Reading::Locked,
            _ => {}
        }
        Reading::Unauthenticated {
            refused: refused || rpc.auth_failed(),
        }
    }

    /// `agent.requestCapability` → the code prompt → `agent.generateJwt`,
    /// re-requesting when the request itself dies (TS `requestCapability` +
    /// `verifyLocalAd4mCode`).
    async fn capability_handshake(
        &self,
        rpc: &E::Rpc,
        prompts: &mut impl ConnectPrompts,
    ) -> Result<String> {
        let app = &self.opts.app;
        loop {
            let result = rpc
                .call(
                    "agent.requestCapability",
                    json!({
                        "authInfo": {
                            "appName": app.name,
                            "appDesc": app.description,
                            "appDomain": app.url,
                            "appUrl": app.url,
                            "appIconPath": app.icon_path,
                            "capabilities": app.capabilities,
                        }
                    }),
                )
                .await?;
            let request_id = result
                .as_str()
                .ok_or_else(|| anyhow!("agent.requestCapability did not answer a string"))?
                .to_string();
            prompts.status(ConnectStatus::WaitingForApproval {
                request_id: request_id.clone(),
            });
            loop {
                let code = prompts.capability_code(&request_id, app).await?;
                match rpc
                    .call(
                        "agent.generateJwt",
                        json!({ "requestId": request_id, "rand": code }),
                    )
                    .await
                {
                    Ok(v) => {
                        return Ok(v
                            .as_str()
                            .ok_or_else(|| anyhow!("agent.generateJwt did not answer a string"))?
                            .to_string())
                    }
                    // "…request access again" — expired or five wrong codes:
                    // the request is gone, so ask for a fresh one.
                    Err(e) if request_gone(&e) => {
                        prompts.status(ConnectStatus::RequestExpired);
                        break;
                    }
                    // "Can't find permitted request" — not approved yet or a
                    // wrong code: show the prompt again.
                    Err(e) if says_rpc(&e, CODE_NOT_PERMITTED) => {
                        prompts.status(ConnectStatus::CodeRejected)
                    }
                    // A dead socket, a policy refusal, anything else: another
                    // code will not help.
                    Err(e) => return Err(e),
                }
            }
        }
    }

    /// New accounts (`user.create` then `user.login`) and existing users when
    /// no SMTP is configured both sign in by password.
    async fn finish_with_password(
        &self,
        rpc: &E::Rpc,
        prompts: &mut impl ConnectPrompts,
        email: &str,
        res: &VerificationRequestResult,
    ) -> Result<String> {
        let password = prompts.password(email, !res.is_existing_user).await?;
        if !res.is_existing_user {
            let result = rpc
                .call(
                    "user.create",
                    json!({ "email": email, "password": password }),
                )
                .await?;
            let created: UserCreationResult = serde_json::from_value(result)
                .map_err(|e| anyhow!("bad user.create reply: {e}"))?;
            if !created.success {
                return Err(ConnectError::Refused {
                    message: created
                        .error
                        .unwrap_or_else(|| "account creation failed".to_string()),
                }
                .into());
            }
        }
        let result = rpc
            .call(
                "user.login",
                json!({
                    "email": email,
                    "password": password,
                    "appName": self.opts.app.name,
                }),
            )
            .await?;
        Ok(result
            .as_str()
            .ok_or_else(|| anyhow!("user.login did not answer a string"))?
            .to_string())
    }

    /// `user.requestVerification` → email code (`user.verifyEmail`) or the
    /// password path (`user.create` + `user.login`) — TS `submitEmail`,
    /// `verifyEmailCode`, `loginWithPassword`, `createAccount`.
    async fn email_login(&self, rpc: &E::Rpc, prompts: &mut impl ConnectPrompts) -> Result<String> {
        let app = &self.opts.app;
        let email = match &self.opts.email {
            Some(email) => email.clone(),
            None => prompts.email().await?,
        };
        let res = self.request_verification(rpc, &email).await?;

        if res.requires_password {
            return self.finish_with_password(rpc, prompts, &email, &res).await;
        }

        prompts.status(ConnectStatus::WaitingForEmailCode {
            email: email.clone(),
        });
        loop {
            let code = prompts.email_code(&email).await?;
            // `resend` is not a code. An expired challenge is reported as a
            // wrong code and then deleted, so the user must be able to ask
            // for a new email instead of typing guesses that cannot succeed.
            if code.eq_ignore_ascii_case("resend") {
                match self.request_verification(rpc, &email).await {
                    Ok(refreshed) => {
                        prompts.status(ConnectStatus::EmailCodeExpired);
                        if refreshed.requires_password {
                            return self
                                .finish_with_password(rpc, prompts, &email, &refreshed)
                                .await;
                        }
                        prompts.status(ConnectStatus::WaitingForEmailCode {
                            email: email.clone(),
                        });
                    }
                    // The executor refuses a resend inside the cooldown and
                    // leaves the original challenge in place. The code the
                    // user already has still works.
                    Err(e) if resend_is_cooling_down(&e) => {
                        prompts.status(ConnectStatus::ResendCoolingDown {
                            message: e.to_string(),
                        });
                    }
                    Err(e) => return Err(e),
                }
                continue;
            }
            match rpc
                .call(
                    "user.verifyEmail",
                    json!({
                        "email": email,
                        "code": code,
                        "verificationType": "login",
                        "appName": app.name,
                    }),
                )
                .await
            {
                Ok(v) => {
                    return Ok(v
                        .as_str()
                        .ok_or_else(|| anyhow!("user.verifyEmail did not answer a string"))?
                        .to_string())
                }
                // A wrong code, or one past its expiry (the executor says
                // the same and deletes the challenge). Ask again. The user
                // can answer `resend`.
                Err(e) if says_rpc(&e, EMAIL_CODE_INVALID) => {
                    prompts.status(ConnectStatus::CodeRejected)
                }
                // Invalidated after five wrong codes: request a new one.
                Err(e) if says_rpc(&e, EMAIL_CODE_GONE) => {
                    prompts.status(ConnectStatus::EmailCodeExpired);
                    self.request_verification(rpc, &email).await?;
                    prompts.status(ConnectStatus::WaitingForEmailCode {
                        email: email.clone(),
                    });
                }
                // A dead socket, a policy refusal, anything else: another
                // code will not help.
                Err(e) => return Err(e),
            }
        }
    }

    /// `user.requestVerification`: sends the email code (or says a password
    /// is needed); `success: false` is `ConnectError::Refused`.
    async fn request_verification(
        &self,
        rpc: &E::Rpc,
        email: &str,
    ) -> Result<VerificationRequestResult> {
        let result = rpc
            .call(
                "user.requestVerification",
                json!({ "email": email, "appInfo": { "appName": self.opts.app.name } }),
            )
            .await?;
        let res: VerificationRequestResult = serde_json::from_value(result)
            .map_err(|e| anyhow!("bad user.requestVerification reply: {e}"))?;
        if !res.success {
            return Err(ConnectError::Refused {
                message: res.message,
            }
            .into());
        }
        Ok(res)
    }
}

// ── Error classification (TS `saysLocked` / `refusesToken`) ──

fn error_text(err: &anyhow::Error) -> String {
    err.downcast_ref::<RpcCallError>()
        .map(|e| e.message.clone())
        .unwrap_or_else(|| err.to_string())
}

/// Whether `err` says the executor's wallet is locked: a state of the
/// executor, so the token stays.
fn says_locked(err: &anyhow::Error) -> bool {
    let text = error_text(err);
    text == LOCKED_WALLET || text.starts_with(EXECUTOR_LOCKED)
}

/// Whether the executor refused the token itself (TS `refusesToken`): 401
/// when it opens no session, 403 only when the reason names a dead token.
fn refuses_token(err: &anyhow::Error) -> bool {
    match err.downcast_ref::<RpcCallError>() {
        Some(e) => {
            e.code == 401 || (e.code == 403 && DEAD_TOKEN.iter().any(|s| e.message.contains(s)))
        }
        None => false,
    }
}

/// `agent.generateJwt` on a wrong code or a request not approved yet.
const CODE_NOT_PERMITTED: &str = "Can't find permitted request";
/// `user.verifyEmail` on a wrong code (and on one past its expiry: the
/// executor deletes it and answers the same).
const EMAIL_CODE_INVALID: &str = "Invalid verification code";
/// `user.verifyEmail` once five wrong codes invalidated the challenge.
const EMAIL_CODE_GONE: &str = "Please request a new code";

/// Whether `err` is an executor RPC error (not a transport failure) whose
/// message holds `text`.
/// The executor's rate-limit reply (`Please wait N seconds before
/// requesting another verification code`). The original challenge is
/// still in the store.
fn resend_is_cooling_down(err: &anyhow::Error) -> bool {
    error_text(err).contains("Please wait")
}

fn says_rpc(err: &anyhow::Error, text: &str) -> bool {
    err.downcast_ref::<RpcCallError>()
        .is_some_and(|e| e.message.contains(text))
}

/// Whether `agent.generateJwt` says the request is gone: expired, or five
/// wrong codes. "Can't find permitted request" is not here — that is a wrong
/// code (or an unapproved request), which re-asks.
fn request_gone(err: &anyhow::Error) -> bool {
    error_text(err).contains("request access again")
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::VecDeque;
    use std::path::Path;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Mutex;

    // ── Scripted socket + io ──

    /// (token, method, params) → reply — the executor, scripted.
    type Handler = Arc<dyn Fn(&str, &str, &Value) -> Result<Value> + Send + Sync>;
    /// base_url → health verdict.
    type HealthFn = Arc<dyn Fn(&str) -> Result<()> + Send + Sync>;
    type AuthCb = Arc<dyn Fn(&str) + Send + Sync>;

    struct FakeShared {
        /// The token this socket was opened with — the handler dispatches on it.
        token: String,
        calls: Mutex<Vec<(String, Value)>>,
        handler: Handler,
        auth_failed: AtomicBool,
        auth_cbs: Mutex<Vec<AuthCb>>,
        closed: AtomicBool,
        /// The executor closes this socket 1008 right after its first
        /// `agent.status` reply (a grant revoked between read and adopt).
        refuse_after_status: bool,
    }

    #[derive(Clone)]
    struct FakeRpc(Arc<FakeShared>);

    impl FakeRpc {
        /// Simulate the executor closing the socket with 1008.
        /// Like `WsRpcClient`: the flag and the list under one lock, each
        /// callback once.
        fn fail_auth(&self, reason: &str) {
            let cbs = {
                let mut cbs = self.0.auth_cbs.lock().unwrap();
                if self.0.auth_failed.swap(true, Ordering::SeqCst) {
                    return;
                }
                std::mem::take(&mut *cbs)
            };
            for cb in cbs {
                cb(reason);
            }
        }
    }

    impl Rpc for FakeRpc {
        fn call<'a>(
            &'a self,
            method: &'a str,
            params: Value,
        ) -> impl Future<Output = Result<Value>> + Send + 'a {
            self.0
                .calls
                .lock()
                .unwrap()
                .push((method.to_string(), params.clone()));
            let res = (self.0.handler)(&self.0.token, method, &params);
            if method == "agent.status" && self.0.refuse_after_status {
                self.fail_auth("Unauthorized access");
            }
            async move { res }
        }
        fn auth_failed(&self) -> bool {
            self.0.auth_failed.load(Ordering::SeqCst)
        }
        /// Replays an already-seen refusal at once, as `WsRpcClient` does.
        fn on_auth_failed<'a>(&'a self, cb: AuthCb) -> impl Future<Output = u64> + Send + 'a {
            let mut cbs = self.0.auth_cbs.lock().unwrap();
            if self.0.auth_failed.load(Ordering::SeqCst) {
                drop(cbs);
                cb("Unauthorized access");
            } else {
                cbs.push(cb);
            }
            async { 0 }
        }
        fn close<'a>(&'a self) -> impl Future<Output = ()> + Send + 'a {
            self.0.closed.store(true, Ordering::SeqCst);
            async {}
        }
    }

    struct FakeIo {
        healthy: HealthFn,
        handler: Handler,
        /// (base_url, token) of every socket the flow opened, in order.
        opened: Arc<Mutex<Vec<(String, String)>>>,
        rpcs: Arc<Mutex<Vec<FakeRpc>>>,
        /// Sockets opened with this token get `refuse_after_status`.
        refuse_after_status: Option<String>,
    }

    impl FakeIo {
        fn new(
            handler: impl Fn(&str, &str, &Value) -> Result<Value> + Send + Sync + 'static,
        ) -> Self {
            // Scripted executors report the test seed on `runtime.info`
            // unless the script answers the call itself.
            let inner: Handler = Arc::new(handler);
            let handler: Handler =
                Arc::new(
                    move |token, method, params| match inner(token, method, params) {
                        Err(_) if method == "runtime.info" => Ok(runtime_info()),
                        res => res,
                    },
                );
            Self {
                healthy: Arc::new(|_| Ok(())),
                handler,
                opened: Arc::new(Mutex::new(vec![])),
                rpcs: Arc::new(Mutex::new(vec![])),
                refuse_after_status: None,
            }
        }
        fn unhealthy() -> Self {
            let mut io = Self::new(|_, _, _| Ok(Value::Null));
            io.healthy = Arc::new(|_| Err(anyhow!("connection refused")));
            io
        }
        fn opened(&self) -> Vec<(String, String)> {
            self.opened.lock().unwrap().clone()
        }
        fn last_rpc(&self) -> FakeRpc {
            self.rpcs.lock().unwrap().last().unwrap().clone()
        }
    }

    impl ExecutorIo for FakeIo {
        type Rpc = FakeRpc;
        fn healthy<'a>(
            &'a self,
            base_url: &'a str,
        ) -> impl Future<Output = Result<()>> + Send + 'a {
            let res = (self.healthy)(base_url);
            async move { res }
        }
        fn rpc<'a>(
            &'a self,
            base_url: &'a str,
            token: &'a str,
        ) -> impl Future<Output = Result<FakeRpc>> + Send + 'a {
            self.opened
                .lock()
                .unwrap()
                .push((base_url.to_string(), token.to_string()));
            let rpc = FakeRpc(Arc::new(FakeShared {
                token: token.to_string(),
                calls: Mutex::new(vec![]),
                handler: self.handler.clone(),
                auth_failed: AtomicBool::new(false),
                auth_cbs: Mutex::new(vec![]),
                closed: AtomicBool::new(false),
                refuse_after_status: self.refuse_after_status.as_deref() == Some(token),
            }));
            self.rpcs.lock().unwrap().push(rpc.clone());
            async move { Ok(rpc) }
        }
    }

    // ── Scripted prompts ──

    #[derive(Default)]
    struct ScriptedPrompts {
        cap_codes: VecDeque<String>,
        emails: VecDeque<String>,
        email_codes: VecDeque<String>,
        passwords: VecDeque<String>,
        asked: Vec<String>,
        statuses: Vec<ConnectStatus>,
    }

    impl ConnectPrompts for ScriptedPrompts {
        fn capability_code<'a>(
            &'a mut self,
            request_id: &'a str,
            _app: &'a AppInfo,
        ) -> impl Future<Output = Result<String>> + Send + 'a {
            self.asked.push(format!("capability_code:{request_id}"));
            let next = self.cap_codes.pop_front();
            async move { next.ok_or_else(|| anyhow!("no scripted capability code")) }
        }
        fn email<'a>(&'a mut self) -> impl Future<Output = Result<String>> + Send + 'a {
            self.asked.push("email".to_string());
            let next = self.emails.pop_front();
            async move { next.ok_or_else(|| anyhow!("no scripted email")) }
        }
        fn email_code<'a>(
            &'a mut self,
            email: &'a str,
        ) -> impl Future<Output = Result<String>> + Send + 'a {
            self.asked.push(format!("email_code:{email}"));
            let next = self.email_codes.pop_front();
            async move { next.ok_or_else(|| anyhow!("no scripted email code")) }
        }
        fn password<'a>(
            &'a mut self,
            email: &'a str,
            new_account: bool,
        ) -> impl Future<Output = Result<String>> + Send + 'a {
            self.asked.push(format!("password:{email}:{new_account}"));
            let next = self.passwords.pop_front();
            async move { next.ok_or_else(|| anyhow!("no scripted password")) }
        }
        fn status(&mut self, status: ConnectStatus) {
            self.statuses.push(status);
        }
    }

    /// A prompt that must never be asked (stored-token and operator paths).
    struct NoPrompts;
    impl ConnectPrompts for NoPrompts {
        async fn capability_code<'a>(
            &'a mut self,
            _request_id: &'a str,
            _app: &'a AppInfo,
        ) -> Result<String> {
            panic!("no prompt expected")
        }
        async fn email(&mut self) -> Result<String> {
            panic!("no prompt expected")
        }
        async fn email_code<'a>(&'a mut self, _email: &'a str) -> Result<String> {
            panic!("no prompt expected")
        }
        async fn password<'a>(&'a mut self, _email: &'a str, _new_account: bool) -> Result<String> {
            panic!("no prompt expected")
        }
    }

    // ── Helpers ──

    const URL: &str = "http://127.0.0.1:14200";
    /// The seed hash the scripted executors answer on `runtime.info`.
    const SEED: &str = "sha256:test-seed";

    fn opts() -> ConnectOptions {
        let mut opts = ConnectOptions::new(AppInfo::new("test-app", "tests", "https://app"));
        opts.url = Some(URL.to_string());
        opts.use_stored_url = false;
        opts
    }

    fn session(dir: &Path, io: FakeIo, mut opts: ConnectOptions) -> Ad4mConnect<FakeIo> {
        opts.token_dir = Some(dir.to_path_buf());
        Ad4mConnect::with_io(opts, io).unwrap()
    }

    fn authed_status() -> Value {
        json!({
            "did": "did:key:main",
            "didDocument": null,
            "error": null,
            "isInitialized": true,
            "isUnlocked": true,
        })
    }

    fn rpc_err(code: i32, message: &str) -> anyhow::Error {
        anyhow::Error::new(RpcCallError {
            code,
            message: message.to_string(),
            data: None,
        })
    }

    /// The `runtime.info` every scripted executor answers: the network is a
    /// name plus the seed hash that keys the token store.
    fn runtime_info() -> Value {
        json!({
            "ad4mExecutorVersion": "test",
            "isInitialized": true,
            "isUnlocked": true,
            "installedLanguages": [],
            "network": {
                "name": "test",
                "seedHash": SEED,
                "holochainBootstrap": "https://bootstrap.test",
                "holochainRelay": "https://relay.test",
                "hostingIndex": "https://index.test",
                "identityStore": { "url": "https://store.test", "keys": [] },
                "linkServer": "https://links.test",
                "bootstrapStoreGateway": "https://gateway.test",
                "unytTrustedSigners": [],
            },
        })
    }

    /// Anonymous calls fail `agent.status` 403 (executor has an admin
    /// credential); the minted `jwt` succeeds and any other token is refused
    /// — the single-user script.
    fn single_user_handler(jwt: &'static str) -> impl Fn(&str, &str, &Value) -> Result<Value> {
        move |token, method, _params| match (token, method) {
            ("", "agent.status") => Err(rpc_err(403, "missing capability for method")),
            (t, "agent.status") if t == jwt => Ok(authed_status()),
            (_, "agent.status") => Err(rpc_err(401, "Unauthorized access")),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(false)),
            (_, "runtime.info") => Ok(runtime_info()),
            (_, "agent.requestCapability") => Ok(Value::String("req-1".to_string())),
            (_, "agent.generateJwt") => Ok(Value::String(jwt.to_string())),
            (_, other) => Err(rpc_err(404, &format!("unknown method {other}"))),
        }
    }

    // ── Tests ──

    #[test]
    fn logout_forgets_normalized_tokens_and_targets_without_resurrection() {
        let dir = tempfile::tempdir().unwrap();
        let older = TokenStore::with_version(dir.path(), "0.13.0");
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        let newer = TokenStore::with_version(dir.path(), "0.13.2");
        for s in [&older, &store, &newer] {
            s.set_token("wss://STAGING.example:443/", SEED, "cli", "jwt")
                .unwrap();
            s.set_last_url("cli", "https://staging.example", true, None)
                .unwrap();
            s.set_token("https://other.example", SEED, "cli", "other")
                .unwrap();
            s.set_token("https://staging.example", SEED, "other-app", "other-app")
                .unwrap();
        }
        assert_eq!(
            store
                .token("https://staging.example/", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("jwt")
        );
        assert_eq!(
            store
                .token("wss://STAGING.example:443", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("jwt")
        );
        store.logout("wss://STAGING.example:443/", "cli").unwrap();
        store.logout("https://staging.example", "cli").unwrap();
        for s in [&older, &store] {
            assert_eq!(
                s.token("https://staging.example", SEED, "cli").unwrap(),
                None
            );
            assert_eq!(s.last_url("cli").unwrap(), None);
            assert_eq!(
                s.token("https://other.example", SEED, "cli")
                    .unwrap()
                    .as_deref(),
                Some("other")
            );
            assert_eq!(
                s.token("https://staging.example", SEED, "other-app")
                    .unwrap()
                    .as_deref(),
                Some("other-app")
            );
        }
        assert!(newer
            .token("https://staging.example", SEED, "cli")
            .unwrap()
            .is_some());
        assert!(newer.last_url("cli").unwrap().is_some());
    }

    /// A development or staging executor writes its port into its own network's data folder;
    /// discovery without an explicit port file must find it there, production's first.
    #[test]
    fn discovery_reads_the_port_file_of_every_network_folder() {
        let home = tempfile::tempdir().unwrap();
        let files = executor_port_files_under(home.path());
        assert_eq!(
            files,
            vec![
                home.path().join(".ad4m/executor-port"),
                home.path().join(".ad4m-staging/executor-port"),
                home.path().join(".ad4m-dev/executor-port"),
            ]
        );
        // Only a development executor runs, on a non-default port; staging's file is garbage.
        std::fs::create_dir_all(home.path().join(".ad4m-dev")).unwrap();
        std::fs::write(&files[2], "14777\n").unwrap();
        std::fs::create_dir_all(home.path().join(".ad4m-staging")).unwrap();
        std::fs::write(&files[1], "not a port").unwrap();
        assert_eq!(read_executor_ports(&files), vec![14777]);
        std::fs::create_dir_all(home.path().join(".ad4m")).unwrap();
        std::fs::write(&files[0], "12001").unwrap();
        assert_eq!(read_executor_ports(&files), vec![12001, 14777]);
    }

    #[test]
    fn candidates_run_in_order() {
        let dir = tempfile::tempdir().unwrap();
        let port_file = dir.path().join("executor-port");
        std::fs::write(&port_file, "14444").unwrap();
        let store_dir = dir.path().join("tokens");
        let store = TokenStore::new(&store_dir);
        store
            .set_last_url("test-app", "ws://stored.example:9000/", true, None)
            .unwrap();
        // Another app's choice is not this app's.
        store
            .set_last_url("other-app", "http://other.example:1", true, None)
            .unwrap();

        let mut o = opts();
        o.url = Some("http://explicit:1/".to_string());
        o.port = Some(2000);
        o.use_stored_url = true;
        o.executor_port_file = Some(port_file.clone());
        o.token_dir = Some(store_dir.clone());
        let s: Ad4mConnect<FakeIo> = Ad4mConnect::with_io(o, FakeIo::unhealthy()).unwrap();
        let urls = |s: &Ad4mConnect<FakeIo>| -> Vec<(String, bool)> { s.candidates().unwrap() };
        // The named URL is the only candidate. Port, remembered URL, the
        // port file, and the default port are not fallbacks.
        assert_eq!(urls(&s), vec![("http://explicit:1".to_string(), true)]);

        // Found by discovery last time: after the port file.
        remember_discovered(&store, "http://127.0.0.1:14111");
        let mut o = opts();
        o.url = None;
        o.use_stored_url = true;
        o.executor_port_file = Some(port_file);
        o.token_dir = Some(store_dir);
        let s: Ad4mConnect<FakeIo> = Ad4mConnect::with_io(o, FakeIo::unhealthy()).unwrap();
        assert_eq!(
            urls(&s),
            vec![
                ("http://127.0.0.1:14444".to_string(), false),
                ("http://127.0.0.1:14111".to_string(), false),
                ("http://127.0.0.1:12000".to_string(), false),
            ]
        );
    }

    /// What a run that found `url` by discovery (not chosen) leaves behind.
    fn remember_discovered(store: &TokenStore, url: &str) {
        store.set_last_url("test-app", url, false, None).unwrap();
    }

    /// Q2: an automatically remembered local URL must not pin discovery.
    /// A healthy executor still answers on the remembered port, but the
    /// launcher's port file names another one: discovery picks the port file.
    #[tokio::test]
    async fn the_launcher_port_file_beats_an_auto_remembered_url() {
        let dir = tempfile::tempdir().unwrap();
        let port_file = dir.path().join("executor-port");
        std::fs::write(&port_file, "14555").unwrap();
        let store_dir = dir.path().join("tokens");
        // Remembered by an earlier run that found its executor by discovery.
        remember_discovered(&TokenStore::new(&store_dir), "http://127.0.0.1:14111");

        let mut o = opts();
        o.url = None;
        o.use_stored_url = true;
        o.executor_port_file = Some(port_file);
        // Both executors are up.
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("", "agent.status") => Ok(authed_status()),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(&store_dir, io, o);
        s.connect(&mut NoPrompts).await.unwrap();
        assert_eq!(s.url(), Some("http://127.0.0.1:14555"));
        // Remembered as discovered again, for this app only, with the seed
        // the executor reported.
        assert_eq!(
            TokenStore::new(&store_dir).last_url("test-app").unwrap(),
            Some(RememberedUrl {
                url: "http://127.0.0.1:14555".to_string(),
                pinned: false,
                seed_hash: Some(SEED.to_string()),
            })
        );

        // An explicit URL is remembered pinned.
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("", "agent.status") => Ok(authed_status()),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(&store_dir, io, opts());
        s.connect(&mut NoPrompts).await.unwrap();
        assert_eq!(
            TokenStore::new(&store_dir).last_url("test-app").unwrap(),
            Some(RememberedUrl {
                url: URL.to_string(),
                pinned: true,
                seed_hash: Some(SEED.to_string()),
            })
        );
    }

    /// F5: a plaintext (`http://`/`ws://`) executor that is not on loopback
    /// is refused before any token is sent or any prompt asked.
    #[tokio::test]
    async fn a_plaintext_remote_executor_is_refused_by_default() {
        for url in ["http://192.168.1.20:12000", "ws://executor.example.com/"] {
            let dir = tempfile::tempdir().unwrap();
            TokenStore::new(dir.path())
                .set_token(&normalize_base_url(url), SEED, "test-app", "jwt-stored")
                .unwrap();
            let mut o = opts();
            o.url = Some(url.to_string());
            let io = FakeIo::new(single_user_handler("jwt-stored"));
            let mut s = session(dir.path(), io, o);
            let err = s.connect(&mut NoPrompts).await.unwrap_err();
            assert!(
                s.io.opened().is_empty(),
                "{url}: a socket was opened (token sent) over plaintext: {:?}",
                s.io.opened()
            );
            assert!(err.to_string().contains("plaintext"), "{url}: {err}");
            assert!(matches!(
                err.downcast_ref::<ConnectError>(),
                Some(ConnectError::InsecureTransport { .. })
            ));
            // The explicit opt-in lets it through.
            let mut o = opts();
            o.url = Some(url.to_string());
            let o = o.allow_insecure_remote(true);
            let io = FakeIo::new(single_user_handler("jwt-stored"));
            let mut s = session(dir.path(), io, o);
            assert_eq!(
                s.connect(&mut NoPrompts).await.unwrap(),
                AuthState::Authenticated
            );
        }
    }

    #[test]
    fn plaintext_remote_spares_loopback_and_tls() {
        for ok in [
            "http://127.0.0.1:12000",
            "http://127.8.0.1:1",
            "http://localhost:12000",
            "http://LOCALHOST",
            "http://[::1]:12000",
            "https://executor.example.com",
            "https://10.0.0.5:443",
        ] {
            assert!(!plaintext_remote(ok), "{ok}");
        }
        for bad in [
            "http://192.168.1.20:12000",
            "http://executor.example.com",
            "http://localhost.evil.example",
            "http://[2001:db8::1]:12000",
            "ftp://x",
            "not a url",
        ] {
            assert!(plaintext_remote(bad), "{bad}");
        }
    }

    /// N1 (round 3): `WsIo`'s health check reaches `localhost` on the
    /// loopback literal it pins (an executor listening on 127.0.0.1 only).
    #[tokio::test]
    async fn the_health_check_dials_localhost_on_loopback() {
        use tokio::io::{AsyncReadExt, AsyncWriteExt};
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        tokio::spawn(async move {
            let (mut sock, _) = listener.accept().await.unwrap();
            let mut buf = [0u8; 1024];
            let n = sock.read(&mut buf).await.unwrap();
            let req = String::from_utf8_lossy(&buf[..n]).to_lowercase();
            assert!(req.contains("host: localhost"), "{req}");
            let body = r#"{"status":"ok"}"#;
            let reply = format!(
                "HTTP/1.1 200 OK\r\ncontent-type: application/json\r\ncontent-length: {}\r\nconnection: close\r\n\r\n{body}",
                body.len()
            );
            sock.write_all(reply.as_bytes()).await.unwrap();
        });
        WsIo::new()
            .healthy(&format!("http://localhost:{port}"))
            .await
            .unwrap();
    }

    #[tokio::test]
    async fn executor_not_found_reports_every_candidate() {
        let dir = tempfile::tempdir().unwrap();
        let mut s = session(dir.path(), FakeIo::unhealthy(), opts());
        let err = s.connect(&mut NoPrompts).await.unwrap_err();
        let not_found = err.downcast_ref::<ConnectError>().expect("ConnectError");
        match not_found {
            ConnectError::ExecutorNotFound { tried } => {
                assert!(tried.contains(&URL.to_string()), "{tried:?}");
            }
            other => panic!("expected ExecutorNotFound, got {other:?}"),
        }
        assert_eq!(s.state(), AuthState::Unauthenticated);
    }

    #[tokio::test]
    async fn a_stored_token_authenticates_without_prompts() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-stored")
            .unwrap();
        let io = FakeIo::new(|_token, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        let state = s.connect(&mut NoPrompts).await.unwrap();
        assert_eq!(state, AuthState::Authenticated);
        // The anonymous socket reports the network's seed first; the stored
        // token is tried under it.
        assert_eq!(
            s.io.opened(),
            vec![
                (URL.to_string(), "".to_string()),
                (URL.to_string(), "jwt-stored".to_string()),
            ]
        );
    }

    #[tokio::test]
    async fn a_refused_stored_token_falls_back_to_the_handshake() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "dead-jwt")
            .unwrap();
        let io = FakeIo::new(single_user_handler("jwt-fresh"));
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            cap_codes: ["123456".into()].into(),
            ..Default::default()
        };
        let state = s.connect(&mut prompts).await.unwrap();
        assert_eq!(state, AuthState::Authenticated);

        // The stored token is gone; the minted one is stored in its place.
        let store = TokenStore::new(dir.path());
        assert_eq!(
            store.token(URL, SEED, "test-app").unwrap().as_deref(),
            Some("jwt-fresh")
        );
        assert_eq!(
            s.io.opened(),
            vec![
                (URL.to_string(), "".to_string()),
                (URL.to_string(), "dead-jwt".to_string()),
                (URL.to_string(), "jwt-fresh".to_string()),
            ]
        );
        assert_eq!(prompts.asked, vec!["capability_code:req-1".to_string()]);
    }

    /// The seed the remembered URL recorded keys the store before any socket
    /// opens: the token is tried at once, and `runtime.info` verifies the
    /// network on the same socket — the common case opens no anonymous session
    /// and adds no serial round trip.
    #[tokio::test]
    async fn a_remembered_seed_tries_the_token_before_any_anonymous_session() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        store
            .set_token(URL, SEED, "test-app", "jwt-stored")
            .unwrap();
        store
            .set_last_url("test-app", URL, true, Some(SEED))
            .unwrap();
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("jwt-stored", "agent.status") => Ok(authed_status()),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        // One socket — the token's — and on it the auth read and the seed
        // verify in parallel.
        assert_eq!(
            s.io.opened(),
            vec![(URL.to_string(), "jwt-stored".to_string())]
        );
        let calls = s.io.last_rpc().0.calls.lock().unwrap().clone();
        assert!(calls.iter().any(|(m, _)| m == "agent.status"));
        assert!(calls.iter().any(|(m, _)| m == "runtime.info"));
    }

    /// The URL may have moved to another network since the token was stored:
    /// `runtime.info` answers a different seed than the remembered one, the
    /// token goes, and the flow re-authenticates — even though the token
    /// itself would have authenticated.
    #[tokio::test]
    async fn a_remembered_seed_the_executor_no_longer_reports_drops_the_token() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        store
            .set_token(URL, "sha256:net-a", "test-app", "jwt-a")
            .unwrap();
        store
            .set_last_url("test-app", URL, true, Some("sha256:net-a"))
            .unwrap();
        // The executor answers seed B (the fake's default `runtime.info`), and
        // it authenticates anyone — the operator on the anonymous socket.
        let io = FakeIo::new(|_, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        // The token under A was tried and dropped for the network that is
        // actually there; the remembered URL now records B.
        assert_eq!(
            store
                .token(URL, "sha256:net-a", "test-app")
                .unwrap()
                .as_deref(),
            None
        );
        assert_eq!(
            store
                .last_url("test-app")
                .unwrap()
                .and_then(|r| r.seed_hash)
                .as_deref(),
            Some(SEED)
        );
        assert_eq!(
            s.io.opened(),
            vec![
                (URL.to_string(), "jwt-a".to_string()),
                (URL.to_string(), "".to_string()),
            ]
        );
    }

    /// A session that never learnt its network's seed has no token key to
    /// name: disconnect must not drop another network's token stored at the
    /// same URL.
    #[tokio::test]
    async fn disconnect_without_a_known_seed_removes_no_token() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        store
            .set_token(URL, "sha256:net-a", "test-app", "jwt-a")
            .unwrap();
        // The remembered URL records no seed — the session's own
        // `runtime.info` answers without a network descriptor, so the seed
        // stays unknown while the operator session authenticates.
        let io = FakeIo::new(|_, method, _| match method {
            "runtime.info" => Ok(json!({
                "ad4mExecutorVersion": "test",
                "isInitialized": false,
                "isUnlocked": false,
            })),
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        s.disconnect().await.unwrap();
        assert_eq!(
            store
                .token(URL, "sha256:net-a", "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-a"),
            "the unknown-seed session dropped another network's token"
        );
    }

    /// A token minted on another network is never presented to this one: the
    /// executor's `runtime.info` names the seed the store keys on, and only
    /// that seed's tokens are tried.
    #[tokio::test]
    async fn a_stored_token_of_another_network_is_not_tried() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, "sha256:other-network", "test-app", "jwt-other")
            .unwrap();
        let io = FakeIo::new(single_user_handler("jwt-fresh"));
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            cap_codes: ["123456".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        // jwt-other was never offered; the handshake ran and its token is
        // stored under this network's seed.
        assert_eq!(
            s.io.opened(),
            vec![
                (URL.to_string(), "".to_string()),
                (URL.to_string(), "jwt-fresh".to_string()),
            ]
        );
        let store = TokenStore::new(dir.path());
        assert_eq!(
            store
                .token(URL, "sha256:other-network", "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-other")
        );
        assert_eq!(
            store.token(URL, SEED, "test-app").unwrap().as_deref(),
            Some("jwt-fresh")
        );
    }

    /// Each network's token is its own: a write under one seed is not read
    /// under another, overwriting one leaves the other, and removal under
    /// one seed leaves the other's.
    #[test]
    fn a_token_of_another_network_is_not_this_networks() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        store
            .set_token("http://node:1", "sha256:a", "cli", "tok-a")
            .unwrap();
        store
            .set_token("http://node:1", "sha256:b", "cli", "tok-b")
            .unwrap();
        assert_eq!(
            store
                .token("http://node:1", "sha256:a", "cli")
                .unwrap()
                .as_deref(),
            Some("tok-a")
        );
        assert_eq!(
            store
                .token("http://node:1", "sha256:b", "cli")
                .unwrap()
                .as_deref(),
            Some("tok-b")
        );
        assert_eq!(
            store.stored_seeds("http://node:1", "cli").unwrap(),
            vec!["sha256:a".to_string(), "sha256:b".to_string()]
        );
        store
            .set_token("http://node:1", "sha256:a", "cli", "tok-a2")
            .unwrap();
        assert_eq!(
            store
                .token("http://node:1", "sha256:b", "cli")
                .unwrap()
                .as_deref(),
            Some("tok-b")
        );
        store
            .remove_token("http://node:1", Some("sha256:a"), "cli")
            .unwrap();
        assert_eq!(
            store.token("http://node:1", "sha256:a", "cli").unwrap(),
            None
        );
        assert_eq!(
            store
                .token("http://node:1", "sha256:b", "cli")
                .unwrap()
                .as_deref(),
            Some("tok-b")
        );
    }

    /// A `url|app` key a pre-seed client wrote belongs to no network: no seed
    /// reads it, `stored_seeds` names none, and the key is never moved to a
    /// seeded spelling.
    #[test]
    fn a_seed_less_token_is_ignored() {
        let dir = tempfile::tempdir().unwrap();
        let body =
            r#"{ "versions": { "0.13.1": { "tokens": { "http://node:1|cli": "tok-legacy" } } } }"#;
        write_store(dir.path(), body);
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store.token("http://node:1", "sha256:a", "cli").unwrap(),
            None
        );
        assert_eq!(
            store.token("http://node:1", "sha256:b", "cli").unwrap(),
            None
        );
        assert!(store
            .stored_seeds("http://node:1", "cli")
            .unwrap()
            .is_empty());
        assert_eq!(
            std::fs::read_to_string(dir.path().join(SESSIONS_FILE)).unwrap(),
            body,
            "the seed-less key was moved"
        );
    }

    #[tokio::test]
    async fn a_403_naming_a_dead_token_also_falls_back() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "expired-jwt")
            .unwrap();
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("expired-jwt", "agent.status") => {
                Err(rpc_err(403, "ExpiredSignature: the token has expired"))
            }
            (_, "agent.status") if token.is_empty() => {
                Err(rpc_err(403, "missing capability for method"))
            }
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(false)),
            (_, "agent.requestCapability") => Ok(Value::String("req-9".to_string())),
            (_, "agent.generateJwt") => Ok(Value::String("jwt-2".to_string())),
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            cap_codes: ["111111".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-2")
        );
    }

    #[tokio::test]
    async fn an_anonymous_operator_needs_no_token() {
        // `--insecure-no-admin-credential`: the loopback anonymous session is
        // the operator, `agent.status` just answers.
        let dir = tempfile::tempdir().unwrap();
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("", "agent.status") => Ok(authed_status()),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(s.io.opened(), vec![(URL.to_string(), "".to_string())]);
    }

    /// `--email` names an account. A loopback executor that authenticates the
    /// anonymous socket is the operator, not that account.
    #[tokio::test]
    async fn an_explicit_email_is_not_an_anonymous_session() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let verified = Arc::new(AtomicBool::new(false));
        let verified2 = verified.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            ("", "agent.status") => Ok(authed_status()),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => Ok(json!({
                "success": true,
                "message": "sent",
                "requiresPassword": false,
                "isExistingUser": true,
            })),
            (_, "user.verifyEmail") => {
                assert_eq!(params["email"], "ada@example.com");
                assert_eq!(params["code"], "123456");
                verified2.store(true, Ordering::SeqCst);
                Ok(Value::String("jwt-ada".to_string()))
            }
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["123456".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert!(
            verified.load(Ordering::SeqCst),
            "the email was never verified"
        );
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-ada")
        );
    }

    /// A single-user executor has no email sign-in. The anonymous operator
    /// session must not be reported as the requested account.
    #[tokio::test]
    async fn an_explicit_email_on_a_single_user_executor_is_an_error() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("", "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(false)),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts::default();
        let err = s.connect(&mut prompts).await.unwrap_err();
        assert!(err.to_string().contains("email"), "{err}");
        assert!(prompts.asked.is_empty(), "asked {:?}", prompts.asked);
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap(),
            None
        );
    }

    #[tokio::test]
    async fn a_locked_executor_reports_locked() {
        let dir = tempfile::tempdir().unwrap();
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("", "agent.status") => Ok(json!({
                "did": null, "didDocument": null, "error": null,
                "isInitialized": false, "isUnlocked": false,
            })),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(s.connect(&mut NoPrompts).await.unwrap(), AuthState::Locked);
    }

    #[tokio::test]
    async fn a_wrong_code_rejects_and_reasks() {
        let dir = tempfile::tempdir().unwrap();
        let attempts = Arc::new(Mutex::new(0));
        let attempts2 = attempts.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(false)),
            (_, "agent.requestCapability") => Ok(Value::String("req-1".to_string())),
            (_, "agent.generateJwt") => {
                *attempts2.lock().unwrap() += 1;
                if params["rand"] == "123456" {
                    Ok(Value::String("jwt-ok".to_string()))
                } else {
                    Err(rpc_err(500, "Can't find permitted request"))
                }
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            cap_codes: ["000000".into(), "123456".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(*attempts.lock().unwrap(), 2);
        assert!(prompts.statuses.contains(&ConnectStatus::CodeRejected));
    }

    #[tokio::test]
    async fn a_dead_request_is_requested_again() {
        let dir = tempfile::tempdir().unwrap();
        let requests = Arc::new(Mutex::new(0));
        let requests2 = requests.clone();
        let io = FakeIo::new(move |token, method, _params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(false)),
            (_, "agent.requestCapability") => {
                let mut n = requests2.lock().unwrap();
                *n += 1;
                Ok(Value::String(format!("req-{}", *n)))
            }
            (_, "agent.generateJwt") => {
                if *requests2.lock().unwrap() == 1 {
                    Err(rpc_err(500, "This request expired; request access again"))
                } else {
                    Ok(Value::String("jwt-3".to_string()))
                }
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            cap_codes: ["111111".into(), "222222".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(*requests.lock().unwrap(), 2);
        assert_eq!(
            prompts.asked,
            vec![
                "capability_code:req-1".to_string(),
                "capability_code:req-2".to_string()
            ]
        );
        assert!(prompts.statuses.contains(&ConnectStatus::RequestExpired));
    }

    /// The code loop re-asks only for a wrong code. A transport failure or
    /// a policy refusal ends the flow with that error, after one prompt.
    #[tokio::test]
    async fn a_code_loop_ends_on_transport_and_policy_failures() {
        for (failure, policy) in [
            (anyhow!("WebSocket connection closed"), false),
            (
                rpc_err(403, "capability denied for agent.generateJwt"),
                true,
            ),
        ] {
            let failure = Arc::new(Mutex::new(Some(failure)));
            let dir = tempfile::tempdir().unwrap();
            let io = FakeIo::new(move |token, method, _| match (token, method) {
                (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
                (_, "agent.status") => Ok(authed_status()),
                (_, "agent.isLocked") => Ok(Value::Bool(false)),
                (_, "user.multiUserEnabled") => Ok(Value::Bool(false)),
                (_, "agent.requestCapability") => Ok(Value::String("req-1".to_string())),
                (_, "agent.generateJwt") => match failure.lock().unwrap().take() {
                    Some(e) => Err(e),
                    None => Ok(Value::String("jwt".to_string())),
                },
                (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
            });
            let mut s = session(dir.path(), io, opts());
            let mut prompts = ScriptedPrompts {
                cap_codes: ["111111".into(), "222222".into()].into(),
                ..Default::default()
            };
            let err = s.connect(&mut prompts).await.unwrap_err();
            assert_eq!(prompts.asked.len(), 1, "re-asked after {err}");
            assert!(!prompts.statuses.contains(&ConnectStatus::CodeRejected));
            assert_eq!(
                err.downcast_ref::<RpcCallError>().is_some(),
                policy,
                "{err}"
            );
        }
    }

    /// An email challenge the executor invalidated (five wrong codes: "…
    /// Please request a new code.") is not a wrong code: the flow requests
    /// a new one and asks for that code.
    #[tokio::test]
    async fn an_invalidated_email_challenge_is_requested_again() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let requests = Arc::new(Mutex::new(0));
        let requests2 = requests.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                *requests2.lock().unwrap() += 1;
                Ok(json!({
                    "success": true, "message": "sent",
                    "requiresPassword": false, "isExistingUser": true,
                }))
            }
            (_, "user.verifyEmail") => {
                if *requests2.lock().unwrap() == 1 {
                    Err(rpc_err(500, "Verification code has been invalidated due to too many failed attempts. Please request a new code."))
                } else {
                    assert_eq!(params["code"], "222222");
                    Ok(Value::String("jwt-mu".to_string()))
                }
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["111111".into(), "222222".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(*requests.lock().unwrap(), 2, "no new code was requested");
        assert!(!prompts.statuses.contains(&ConnectStatus::CodeRejected));
        assert!(prompts.statuses.contains(&ConnectStatus::EmailCodeExpired));
    }

    #[tokio::test]
    async fn multi_user_email_code_logs_in() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                assert_eq!(params["email"], "ada@example.com");
                Ok(json!({
                    "success": true,
                    "message": "Verification code sent.",
                    "requiresPassword": false,
                    "isExistingUser": true,
                }))
            }
            (_, "user.verifyEmail") => {
                assert_eq!(params["code"], "654321");
                assert_eq!(params["verificationType"], "login");
                Ok(Value::String("jwt-mu".to_string()))
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["654321".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-mu")
        );
        assert!(prompts
            .statuses
            .iter()
            .any(|st| matches!(st, ConnectStatus::WaitingForEmailCode { email } if email == "ada@example.com")));
    }

    #[tokio::test]
    async fn multi_user_existing_user_logs_in_by_password() {
        let dir = tempfile::tempdir().unwrap();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => Ok(json!({
                "success": true,
                "message": "Email not configured. Please log in with your password.",
                "requiresPassword": true,
                "isExistingUser": true,
            })),
            (_, "user.login") => {
                assert_eq!(params["email"], "bob@example.com");
                assert_eq!(params["password"], "hunter2");
                Ok(Value::String("jwt-pw".to_string()))
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            emails: ["bob@example.com".into()].into(),
            passwords: ["hunter2".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(
            prompts.asked,
            vec![
                "email".to_string(),
                "password:bob@example.com:false".to_string()
            ]
        );
    }

    #[tokio::test]
    async fn multi_user_new_account_creates_then_logs_in() {
        let dir = tempfile::tempdir().unwrap();
        let created = Arc::new(AtomicBool::new(false));
        let created2 = created.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => Ok(json!({
                "success": true,
                "message": "No account found yet. Provide a password to create one.",
                "requiresPassword": true,
                "isExistingUser": false,
            })),
            (_, "user.create") => {
                assert_eq!(params["email"], "new@example.com");
                assert_eq!(params["password"], "newpass");
                created2.store(true, Ordering::SeqCst);
                Ok(json!({
                    "did": "did:key:new-user", "success": true, "error": null,
                }))
            }
            (_, "user.login") => {
                assert_eq!(params["password"], "newpass");
                // No such user until `user.create` ran.
                if !created2.load(Ordering::SeqCst) {
                    return Err(rpc_err(401, "Invalid credentials"));
                }
                Ok(Value::String("jwt-new".to_string()))
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            emails: ["new@example.com".into()].into(),
            passwords: ["newpass".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert!(prompts
            .asked
            .contains(&"password:new@example.com:true".to_string()));
        assert!(created.load(Ordering::SeqCst), "user.create never ran");
        let methods: Vec<String> = s.io.rpcs.lock().unwrap()[0]
            .0
            .calls
            .lock()
            .unwrap()
            .iter()
            .map(|(m, _)| m.clone())
            .filter(|m| m.starts_with("user.create") || m.starts_with("user.login"))
            .collect();
        assert_eq!(methods, ["user.create", "user.login"]);
    }

    #[tokio::test]
    async fn a_mid_session_refusal_drops_the_token() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-stored")
            .unwrap();
        let io = FakeIo::new(|_token, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        let mut watcher = s.watch_state();

        s.io.last_rpc().fail_auth("Unauthorized access");
        watcher.changed().await.unwrap();
        assert_eq!(s.state(), AuthState::Unauthenticated);
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap(),
            None
        );
    }

    /// F2: the auth state is kept with no receiver alive. `connect` with
    /// nobody watching, then `state()` and a fresh `watch_state()` must say
    /// Authenticated; a refusal after the last receiver dropped must land too.
    #[tokio::test]
    async fn the_auth_state_is_retained_without_a_watcher() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-stored")
            .unwrap();
        let io = FakeIo::new(|_token, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        s.connect(&mut NoPrompts).await.unwrap();
        assert_eq!(s.state(), AuthState::Authenticated);
        assert_eq!(*s.watch_state().borrow(), AuthState::Authenticated);

        // Every receiver dropped (the one above is a temporary), then the
        // executor refuses the token.
        s.io.last_rpc().fail_auth("Unauthorized access");
        assert_eq!(s.state(), AuthState::Unauthenticated);
    }

    /// F4: the grant is revoked after `read_auth` answered and before the
    /// session adopted the socket. The refusal reaches the callback at
    /// registration (replayed); `connect` must not then publish or return
    /// Authenticated over it.
    #[tokio::test]
    async fn a_refusal_during_adoption_does_not_end_authenticated() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-stored")
            .unwrap();
        let mut io = FakeIo::new(|_token, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        io.refuse_after_status = Some("jwt-stored".to_string());
        let mut s = session(dir.path(), io, opts());
        let state = s.connect(&mut NoPrompts).await.unwrap();
        assert_ne!(state, AuthState::Authenticated, "connect returned success");
        assert_eq!(s.state(), AuthState::Unauthenticated);
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap(),
            None
        );
    }

    /// F4: a socket that is no longer the session's must not touch the
    /// session. (1) After a repeat `connect` replaced the socket, the old
    /// one's late refusal neither deletes the new token nor publishes
    /// Unauthenticated. (2) The current socket's refusal deletes only the
    /// token it was opened with, not a newer one another session stored
    /// under the same URL and app (TS `core.ts:255` checks the client).
    #[tokio::test]
    async fn a_stale_socket_refusal_keeps_the_newer_token_and_state() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-old")
            .unwrap();
        let io = FakeIo::new(|_token, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        let old = s.io.last_rpc();

        // A newer token arrives (a re-sign-in); the session reconnects on it.
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-new")
            .unwrap();
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert!(old.0.closed.load(Ordering::SeqCst), "old socket not closed");

        // (1) The replaced socket's refusal arrives late.
        old.fail_auth("Unauthorized access");
        assert_eq!(s.state(), AuthState::Authenticated, "stale state published");
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-new"),
            "the stale socket deleted the newer token"
        );

        // (2) Another session of the app stores a newer token; the current
        // socket (opened with jwt-new) is refused: the newer one stays.
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-newer")
            .unwrap();
        s.io.last_rpc().fail_auth("Unauthorized access");
        assert_eq!(s.state(), AuthState::Unauthenticated);
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("jwt-newer"),
            "a refusal deleted a token it was not opened with"
        );
    }

    /// Round 3 N3: the store breaks while the user authenticates; storing
    /// the minted token fails. `connect` returns the error and closes the
    /// socket it opened with that token: nothing adopts it, and a dropped
    /// handle would keep its reader running.
    #[tokio::test]
    async fn a_store_error_after_minting_closes_the_new_socket() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("tokens.json");
        let handler = single_user_handler("jwt-minted");
        let io = FakeIo::new(move |token, method, params| {
            if method == "agent.generateJwt" {
                std::fs::write(&path, "{ corrupt").unwrap();
            }
            handler(token, method, params)
        });
        let mut s = session(dir.path(), io, opts());
        let mut prompts = ScriptedPrompts {
            cap_codes: ["123456".into()].into(),
            ..Default::default()
        };
        let err = s.connect(&mut prompts).await.unwrap_err();
        assert!(format!("{err:#}").contains("tokens.json"), "{err:#}");
        let minted = s.io.last_rpc();
        assert_eq!(minted.0.token, "jwt-minted");
        assert!(
            minted.0.closed.load(Ordering::SeqCst),
            "the minted token's socket was left open"
        );
        assert_eq!(s.state(), AuthState::Unauthenticated);
    }

    /// Round 3 N3: `disconnect` with a broken store still closes the socket
    /// and publishes Unauthenticated, then returns the store error.
    #[tokio::test]
    async fn a_store_error_on_disconnect_still_publishes_unauthenticated() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "jwt-stored")
            .unwrap();
        let io = FakeIo::new(|_token, method, _| match method {
            "agent.status" => Ok(authed_status()),
            other => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut s = session(dir.path(), io, opts());
        assert_eq!(
            s.connect(&mut NoPrompts).await.unwrap(),
            AuthState::Authenticated
        );
        std::fs::write(dir.path().join(SESSIONS_FILE), "{ corrupt").unwrap();
        assert!(
            s.disconnect().await.is_err(),
            "the store error was swallowed"
        );
        assert!(s.io.last_rpc().0.closed.load(Ordering::SeqCst));
        assert_eq!(s.state(), AuthState::Unauthenticated);
    }

    #[test]
    fn token_store_keeps_tokens_per_url_and_app_with_0600() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        store
            .set_token("http://a:1", SEED, "app1", "tok-a1")
            .unwrap();
        store
            .set_token("http://a:1", SEED, "app2", "tok-a2")
            .unwrap();
        store
            .set_token("http://b:2", SEED, "app1", "tok-b1")
            .unwrap();
        store
            .set_last_url("app1", "http://b:2", true, None)
            .unwrap();

        // A second store on the same dir reads the same tokens.
        let store2 = TokenStore::new(dir.path());
        assert_eq!(
            store2.token("http://a:1", SEED, "app1").unwrap().as_deref(),
            Some("tok-a1")
        );
        assert_eq!(
            store2.token("http://a:1", SEED, "app2").unwrap().as_deref(),
            Some("tok-a2")
        );
        assert_eq!(
            store2.token("http://b:2", SEED, "app1").unwrap().as_deref(),
            Some("tok-b1")
        );
        assert_eq!(
            store2.last_url("app1").unwrap(),
            Some(RememberedUrl {
                url: "http://b:2".to_string(),
                pinned: true,
                seed_hash: None,
            })
        );
        assert_eq!(store2.last_url("app2").unwrap(), None);

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(store2.path())
                .unwrap()
                .permissions()
                .mode();
            assert_eq!(mode & 0o777, 0o600, "token file mode {mode:o}");
        }

        store2.remove_token("http://a:1", None, "app1").unwrap();
        assert_eq!(store2.token("http://a:1", SEED, "app1").unwrap(), None);
        assert_eq!(
            store2.token("http://a:1", SEED, "app2").unwrap().as_deref(),
            Some("tok-a2")
        );
    }

    /// F1: two processes writing the same store, each its own keys: no
    /// update may be lost and the file must stay parseable. Each writer is
    /// this test binary, re-run as a child (`AD4M_CONNECT_STORE_CHILD`).
    #[test]
    fn two_processes_writing_the_store_lose_nothing() {
        const N: usize = 40;
        if let Ok(dir) = std::env::var("AD4M_CONNECT_STORE_CHILD") {
            let who = std::env::var("AD4M_CONNECT_STORE_WHO").unwrap();
            let store = TokenStore::new(dir);
            for i in 0..N {
                store
                    .set_token(
                        &format!("http://{who}:{i}"),
                        SEED,
                        "app",
                        &format!("tok-{who}-{i}"),
                    )
                    .unwrap();
            }
            return;
        }
        let dir = tempfile::tempdir().unwrap();
        let exe = std::env::current_exe().unwrap();
        let spawn = |who: &str| {
            std::process::Command::new(&exe)
                .args([
                    "--exact",
                    "connect::tests::two_processes_writing_the_store_lose_nothing",
                    "--test-threads=1",
                ])
                .env("AD4M_CONNECT_STORE_CHILD", dir.path())
                .env("AD4M_CONNECT_STORE_WHO", who)
                .stdout(std::process::Stdio::null())
                .stderr(std::process::Stdio::inherit())
                .spawn()
                .unwrap()
        };
        let (mut a, mut b) = (spawn("a"), spawn("b"));
        assert!(a.wait().unwrap().success(), "writer a failed");
        assert!(b.wait().unwrap().success(), "writer b failed");

        let raw = std::fs::read_to_string(dir.path().join(SESSIONS_FILE)).unwrap();
        let parsed: Value = serde_json::from_str(&raw).expect("the store is not JSON");
        let version = env!("CARGO_PKG_VERSION");
        let tokens = parsed["versions"][version]["tokens"]
            .as_object()
            .unwrap_or_else(|| panic!("no tokens for {version} in {raw}"));
        let mut lost = Vec::new();
        for who in ["a", "b"] {
            for i in 0..N {
                let key = format!("http://{who}:{i}|{SEED}|app");
                if tokens.get(&key).and_then(Value::as_str) != Some(&format!("tok-{who}-{i}")) {
                    lost.push(key);
                }
            }
        }
        assert!(
            lost.is_empty(),
            "{} of {} updates lost: {lost:?}",
            lost.len(),
            2 * N
        );
    }

    /// F1: an unreadable store is an error, never an empty one: a write on
    /// top of it must fail and leave the file as it was (the old code read
    /// garbage as empty and the next save erased every credential).
    #[test]
    fn a_corrupt_store_is_an_error_not_an_empty_store() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("tokens.json");
        std::fs::write(&path, "{\"tokens\": {\"http://a:1|app\": \"tok").unwrap();
        let store = TokenStore::new(dir.path());
        assert!(
            store.set_token("http://b:2", SEED, "app", "tok-b").is_err(),
            "a write over a corrupt store succeeded"
        );
        assert_eq!(
            std::fs::read_to_string(&path).unwrap(),
            "{\"tokens\": {\"http://a:1|app\": \"tok"
        );
        assert!(
            !dir.path().join(SESSIONS_FILE).exists(),
            "a corrupt legacy file was replaced by an empty sessions file"
        );
    }

    /// F1: the store's directory is private (0700) even when it existed
    /// with looser bits, and the file is 0600.
    #[cfg(unix)]
    #[test]
    fn the_store_directory_is_forced_to_0700() {
        use std::os::unix::fs::PermissionsExt;
        let root = tempfile::tempdir().unwrap();
        let dir = root.path().join("ad4m-connect");
        std::fs::create_dir(&dir).unwrap();
        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o755)).unwrap();
        let store = TokenStore::new(&dir);
        store.set_token("http://a:1", SEED, "app", "tok").unwrap();
        let mode = std::fs::metadata(&dir).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o700, "directory mode {mode:o}");
        let mode = std::fs::metadata(store.path())
            .unwrap()
            .permissions()
            .mode();
        assert_eq!(mode & 0o777, 0o600, "file mode {mode:o}");
    }

    #[test]
    fn normalize_base_url_converts_ws_and_trims() {
        assert_eq!(
            normalize_base_url("ws://localhost:12000/"),
            "http://localhost:12000"
        );
        assert_eq!(
            normalize_base_url("wss://host.example/"),
            "https://host.example"
        );
        assert_eq!(normalize_base_url("http://a/"), "http://a");
    }

    #[test]
    fn compare_versions_orders_by_semver_precedence() {
        let mut versions = [
            "0.10.0",
            "0.13.1",
            "0.9.0",
            "0.13.1-staging.10",
            "0.13.1-staging.5",
            "0.13.0",
        ];
        versions.sort_by(|a, b| compare_versions(a, b));
        assert_eq!(
            versions,
            [
                "0.9.0",
                "0.10.0",
                "0.13.0",
                "0.13.1-staging.5",
                "0.13.1-staging.10",
                "0.13.1",
            ]
        );
        // Numeric localeCompare, not SemVer: a digit run outranks a mixed
        // identifier. SemVer would rank `2a` above `10`.
        assert_eq!(
            compare_versions("0.13.1-10", "0.13.1-2a"),
            std::cmp::Ordering::Greater
        );
    }

    #[test]
    fn the_default_store_uses_the_package_version() {
        let dir = tempfile::tempdir().unwrap();
        assert_eq!(
            TokenStore::new(dir.path()).version(),
            env!("CARGO_PKG_VERSION")
        );
    }

    fn write_store(dir: &Path, body: &str) {
        std::fs::write(dir.join(SESSIONS_FILE), body).unwrap();
    }

    /// A second executor's token stays when this version adopts another URL.
    #[test]
    fn token_store_keeps_each_executor_when_a_version_is_adopted() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.13.0": {
                        "tokens": { "http://node:1|sha256:test-seed|cli": "same-executor" },
                        "urls": { "cli": { "url": "http://node:1", "pinned": true } }
                    },
                    "0.13.1-staging.5": {
                        "tokens": { "http://other:1|sha256:test-seed|cli": "other-executor" },
                        "urls": { "cli": { "url": "http://other:1", "pinned": false } }
                    }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("same-executor")
        );
        assert_eq!(
            store.last_url("cli").unwrap(),
            Some(RememberedUrl {
                url: "http://node:1".to_string(),
                pinned: true,
                seed_hash: None,
            })
        );
        // Logout clears this version. The old copy is already gone, so the
        // next read does not log the user back in.
        store.remove_token("http://node:1", None, "cli").unwrap();
        assert_eq!(store.token("http://node:1", SEED, "cli").unwrap(), None);
        let staging = TokenStore::with_version(dir.path(), "0.13.1-staging.5");
        assert_eq!(
            staging
                .token("http://other:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("other-executor")
        );
    }

    #[test]
    fn token_store_adopts_ws_and_http_as_one_executor() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.13.1-staging.4": {
                        "tokens": { "ws://node:1|sha256:test-seed|cli": "from-ws" }
                    }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1-staging.5");
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("from-ws")
        );
        let old = TokenStore::with_version(dir.path(), "0.13.1-staging.4");
        assert_eq!(old.token("ws://node:1", SEED, "cli").unwrap(), None);
    }

    #[test]
    fn token_store_ranks_a_release_above_its_prerelease() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.13.1-staging.10": { "tokens": { "http://node:1|sha256:test-seed|cli": "prerelease" } },
                    "0.13.1": { "tokens": { "http://node:1|sha256:test-seed|cli": "release" } }
                }
            }"#,
        );
        // 0.13.2 adopts the release, not the older prerelease of that release.
        let store = TokenStore::with_version(dir.path(), "0.13.2");
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("release")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.13.1-staging.10")
                .token("http://node:1", SEED, "cli")
                .unwrap(),
            None
        );
    }

    #[test]
    fn token_store_leaves_another_line_a_newer_version_and_this_version() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.12.9": { "tokens": { "http://node:1|sha256:test-seed|cli": "older-minor" } },
                    "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "same-line" } },
                    "0.13.1": { "tokens": { "http://node:1|sha256:test-seed|cli": "current" } },
                    "0.13.2": { "tokens": { "http://node:1|sha256:test-seed|cli": "newer" } },
                    "1.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "other-major" } },
                    "some-app": { "tokens": { "http://node:1|sha256:test-seed|cli": "not-a-version" } }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("current")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.13.0")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("same-line")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.12.9")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("older-minor")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.13.2")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("newer")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "some-app")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("not-a-version")
        );
    }

    #[test]
    fn token_store_picks_the_newest_older_session_of_the_same_minor_line() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.12.9": { "tokens": { "http://node:1|sha256:test-seed|cli": "older-minor" } },
                    "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "same-line" } },
                    "0.13.3": { "tokens": { "http://node:1|sha256:test-seed|cli": "newer" } }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("same-line")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.13.0")
                .token("http://node:1", SEED, "cli")
                .unwrap(),
            None
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.12.9")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("older-minor")
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.13.3")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("newer")
        );
    }

    #[test]
    fn an_empty_token_is_not_adopted() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{ "versions": { "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "" } } } }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(store.token("http://node:1", SEED, "cli").unwrap(), None);
    }

    /// A pre-version `tokens.json` is imported once: its remembered URLs fold
    /// into this version, its `url|app` tokens belong to no network and are
    /// ignored — none is folded, claimed or read — and the file itself is
    /// never rewritten.
    #[test]
    fn a_pre_version_file_folds_its_urls_and_ignores_its_tokens() {
        let dir = tempfile::tempdir().unwrap();
        let legacy = r#"{
            "tokens": { "http://a:1|app": "tok-a", "http://b:2|app": "tok-b" },
            "urls": { "app": { "url": "http://b:2", "pinned": true } }
        }"#;
        let legacy_path = dir.path().join(LEGACY_STORE_FILE);
        std::fs::write(&legacy_path, legacy).unwrap();
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(store.token("http://a:1", SEED, "app").unwrap(), None);
        assert_eq!(store.token("http://b:2", SEED, "app").unwrap(), None);
        assert_eq!(
            std::fs::read_to_string(&legacy_path).unwrap(),
            legacy,
            "the legacy file was rewritten"
        );
        let raw: Value =
            serde_json::from_str(&std::fs::read_to_string(dir.path().join(SESSIONS_FILE)).unwrap())
                .unwrap();
        assert!(
            raw.get("tokens").is_none(),
            "legacy tokens were written into sessions.json: {raw}"
        );
        assert!(
            raw["versions"]["0.13.1"]["tokens"]
                .as_object()
                .map_or(true, |tokens| tokens.is_empty()),
            "a seed-less token was folded into this version: {raw}"
        );
        assert_eq!(
            store.last_url("app").unwrap(),
            Some(RememberedUrl {
                url: "http://b:2".to_string(),
                pinned: true,
                seed_hash: None,
            })
        );
        // An old client that rewrites tokens.json cannot resurrect a session:
        // the imported file — and any later one — is never read for tokens.
        std::fs::write(
            &legacy_path,
            r#"{ "tokens": { "http://b:2|app": "clobbered" } }"#,
        )
        .unwrap();
        assert_eq!(store.token("http://b:2", SEED, "app").unwrap(), None);
        assert_eq!(
            store.last_url("app").unwrap(),
            Some(RememberedUrl {
                url: "http://b:2".to_string(),
                pinned: true,
                seed_hash: None,
            })
        );
    }

    /// A versioned `tokens.json` is imported once. A later rewrite of that
    /// file is not read again.
    #[test]
    fn a_versioned_legacy_file_is_imported_once() {
        let dir = tempfile::tempdir().unwrap();
        let body = r#"{ "versions": { "0.13.1": { "tokens": { "http://a:1|sha256:test-seed|app": "kept" } } } }"#;
        let legacy_path = dir.path().join(LEGACY_STORE_FILE);
        std::fs::write(&legacy_path, body).unwrap();
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store.token("http://a:1", SEED, "app").unwrap().as_deref(),
            Some("kept")
        );
        assert_eq!(std::fs::read_to_string(&legacy_path).unwrap(), body);
        assert!(std::fs::read_to_string(dir.path().join(SESSIONS_FILE))
            .unwrap()
            .contains("kept"));
        std::fs::write(
            &legacy_path,
            r#"{ "versions": { "0.13.1": { "tokens": { "http://a:1|sha256:test-seed|app": "gone" } } } }"#,
        )
        .unwrap();
        assert_eq!(
            store.token("http://a:1", SEED, "app").unwrap().as_deref(),
            Some("kept")
        );
    }

    /// `sessions.json` present, even beside a legacy file, is the store.
    #[test]
    fn an_existing_sessions_file_is_not_replaced_by_the_legacy_file() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{ "versions": { "0.13.1": { "tokens": { "http://a:1|sha256:test-seed|app": "current" } } } }"#,
        );
        std::fs::write(
            dir.path().join(LEGACY_STORE_FILE),
            r#"{ "tokens": { "http://a:1|app": "legacy" } }"#,
        )
        .unwrap();
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store.token("http://a:1", SEED, "app").unwrap().as_deref(),
            Some("current")
        );
    }

    /// A password, query, or fragment in the login URL must not survive
    /// into a token key or a later error line. Host case and default ports
    /// name one executor.
    #[test]
    fn normalize_base_url_strips_secrets_and_canonicalizes_host_and_port() {
        assert_eq!(
            normalize_base_url("https://alice:password@NODE.example:443/api?token=secret#frag"),
            "https://node.example/api"
        );
        assert_eq!(
            normalize_base_url("HTTP://Node.Example:80/"),
            "http://node.example"
        );
        assert_eq!(
            normalize_base_url("ws://NODE.example:80/"),
            "http://node.example"
        );
        assert_eq!(
            normalize_base_url("wss://NODE.example:443"),
            "https://node.example"
        );
        let with_secret = normalize_base_url("http://alice:password@node.example/x?y=secret#z");
        assert!(
            !with_secret.contains("password") && !with_secret.contains("secret"),
            "{with_secret}"
        );
    }

    /// IPv6 loopback with an explicit port stays singly bracketed.
    /// `Url::host_str` already includes `[` `]`, so a second wrap would
    /// turn this into `http://[[::1]]:12000`.
    #[test]
    fn normalize_base_url_keeps_ipv6_loopback_with_an_explicit_port() {
        assert_eq!(
            normalize_base_url("http://[::1]:12000"),
            "http://[::1]:12000"
        );
        assert_eq!(
            normalize_base_url("http://[::1]:12000/"),
            "http://[::1]:12000"
        );
    }

    /// An IPv6 host whose port is the scheme default stays singly
    /// bracketed, and that default port is omitted.
    #[test]
    fn normalize_base_url_keeps_ipv6_with_a_default_port() {
        assert_eq!(normalize_base_url("http://[::1]:80"), "http://[::1]");
        assert_eq!(normalize_base_url("https://[::1]:443"), "https://[::1]");
        assert_eq!(normalize_base_url("ws://[::1]:80/"), "http://[::1]");
    }

    /// `set_token` keys the store on the canonical URL, so a password in the
    /// login URL is not written, and another spelling of that host finds it.
    #[test]
    fn a_url_password_does_not_become_the_token_key() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        store
            .set_token(
                "https://alice:password@NODE.example:443/?x=1",
                SEED,
                "cli",
                "jwt",
            )
            .unwrap();
        let raw = std::fs::read_to_string(store.path()).unwrap();
        assert!(!raw.contains("password"), "{raw}");
        assert!(!raw.contains("alice"), "{raw}");
        assert!(!raw.contains("x=1"), "{raw}");
        assert_eq!(
            store
                .token("https://node.example", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("jwt")
        );
        assert_eq!(
            store
                .token("HTTPS://NODE.example:443", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("jwt")
        );
    }

    /// `ad4m login <url>` names one executor. A down remote must not become
    /// a successful login to the healthy local executor.
    #[tokio::test]
    async fn an_explicit_url_does_not_fall_back_to_a_healthy_local_executor() {
        let dir = tempfile::tempdir().unwrap();
        let port_file = dir.path().join("executor-port");
        std::fs::write(&port_file, "12000").unwrap();
        let mut o = opts();
        o.url = Some("http://remote.example:12000".to_string());
        o.use_stored_url = false;
        o.executor_port_file = Some(port_file);
        o.token_dir = Some(dir.path().join("tokens"));
        let mut io = FakeIo::new(|token, method, _| match (token, method) {
            ("", "agent.status") => Ok(authed_status()),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        io.healthy = Arc::new(|url| {
            if url.contains("127.0.0.1") || url.contains("localhost") {
                Ok(())
            } else {
                Err(anyhow!("connection refused"))
            }
        });
        let mut s = Ad4mConnect::with_io(o, io).unwrap();
        match s.connect(&mut NoPrompts).await {
            Ok(state) => panic!(
                "logged in via a fallback executor: {state:?} url={:?}",
                s.url()
            ),
            Err(err) => match err.downcast_ref::<ConnectError>() {
                Some(ConnectError::ExecutorNotFound { tried }) => {
                    assert!(
                        tried.iter().any(|url| url.contains("remote.example")),
                        "{tried:?}"
                    );
                    assert!(
                        tried.iter().all(|url| !url.contains("127.0.0.1")),
                        "fell back to a local executor: {tried:?}"
                    );
                }
                other => panic!("expected ExecutorNotFound, got {other:?}: {err}"),
            },
        }
        assert!(
            s.io.opened().is_empty(),
            "opened a socket on a fallback: {:?}",
            s.io.opened()
        );
    }

    /// An expired email code is reported like a wrong one, and the challenge
    /// is gone. The user can ask for a new code instead of typing forever.
    #[tokio::test]
    async fn an_expired_email_code_can_be_resent() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let requests = Arc::new(Mutex::new(0u32));
        let requests2 = requests.clone();
        let codes = Arc::new(Mutex::new(Vec::new()));
        let codes2 = codes.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                *requests2.lock().unwrap() += 1;
                Ok(json!({
                    "success": true,
                    "message": "sent",
                    "requiresPassword": false,
                    "isExistingUser": true,
                }))
            }
            (_, "user.verifyEmail") => {
                let code = params["code"].as_str().unwrap_or("").to_string();
                codes2.lock().unwrap().push(code.clone());
                if code == "222222" {
                    Ok(Value::String("jwt-new".to_string()))
                } else {
                    Err(rpc_err(500, "Invalid verification code"))
                }
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["111111".into(), "resend".into(), "222222".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(
            *requests.lock().unwrap(),
            2,
            "typing resend must email a new code"
        );
        assert_eq!(
            codes.lock().unwrap().clone(),
            vec!["111111".to_string(), "222222".to_string()],
            "resend must not be submitted as a code"
        );
        assert!(prompts.statuses.contains(&ConnectStatus::CodeRejected));
    }

    /// The executor refuses `resend` inside the cooldown and keeps the
    /// original challenge. The code the user already has still verifies.
    #[tokio::test]
    async fn a_resend_during_cooldown_keeps_the_original_code() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let requests = Arc::new(Mutex::new(0u32));
        let requests2 = requests.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                let n = {
                    let mut guard = requests2.lock().unwrap();
                    *guard += 1;
                    *guard
                };
                if n == 1 {
                    Ok(json!({
                        "success": true,
                        "message": "sent",
                        "requiresPassword": false,
                        "isExistingUser": true,
                    }))
                } else {
                    Ok(json!({
                        "success": false,
                        "message": "Please wait 30 seconds before requesting another verification code",
                        "requiresPassword": false,
                        "isExistingUser": true,
                    }))
                }
            }
            (_, "user.verifyEmail") => {
                assert_eq!(params["code"], "654321");
                Ok(Value::String("jwt-cool".to_string()))
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["resend".into(), "654321".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert_eq!(*requests.lock().unwrap(), 2);
        assert!(prompts.statuses.iter().any(|st| {
            matches!(st, ConnectStatus::ResendCoolingDown { message } if message.contains("Please wait"))
        }));
        assert!(
            !prompts.statuses.contains(&ConnectStatus::EmailCodeExpired),
            "a cooldown was reported as an invalid code: {:?}",
            prompts.statuses
        );
    }

    /// A resend that fails for a reason other than the cooldown still ends
    /// the sign-in. Another code will not help.
    #[tokio::test]
    async fn a_resend_transport_error_ends_sign_in() {
        let dir = tempfile::tempdir().unwrap();
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let requests = Arc::new(Mutex::new(0u32));
        let requests2 = requests.clone();
        let io = FakeIo::new(move |token, method, _| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                let n = {
                    let mut guard = requests2.lock().unwrap();
                    *guard += 1;
                    *guard
                };
                if n == 1 {
                    Ok(json!({
                        "success": true,
                        "message": "sent",
                        "requiresPassword": false,
                        "isExistingUser": true,
                    }))
                } else {
                    Err(rpc_err(500, "database is down"))
                }
            }
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["resend".into(), "654321".into()].into(),
            ..Default::default()
        };
        let err = s.connect(&mut prompts).await.unwrap_err();
        assert!(err.to_string().contains("database is down"), "{err}");
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap(),
            None
        );
    }

    /// #1610's prefix is `major.minor.patch` then `-` or the end. `0.13.0.1`
    /// is not that prefix, so it is not adopted and not removed.
    #[test]
    fn a_four_component_version_is_not_a_minor_line() {
        assert_eq!(
            minor_line("0.13.0.1"),
            None,
            "0.13.0.1 is not major.minor.patch"
        );
        assert_eq!(minor_line("0.13.0.1-extra"), None);
        assert_eq!(minor_line("0.13.0+build"), None);
        assert_eq!(minor_line("0.13.0"), Some("0.13"));
        assert_eq!(minor_line("0.13.1-staging.5"), Some("0.13"));
        assert_eq!(minor_line("some-app"), None);

        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.13.0.1": { "tokens": { "http://node:1|sha256:test-seed|cli": "malformed" } },
                    "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "real-older" } }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("real-older"),
            "0.13.0.1 must not beat the real older prefix"
        );
        let raw = std::fs::read_to_string(dir.path().join(SESSIONS_FILE)).unwrap();
        assert!(
            raw.contains("\"0.13.0.1\""),
            "the malformed prefix was removed: {raw}"
        );
        assert!(
            raw.contains("malformed"),
            "the malformed token was removed: {raw}"
        );
    }

    /// Admin login writes the current session with `set_token` and leaves the
    /// older copy in place. Sign-out must not let the next read adopt it.
    /// A newer version's token, and a user who has not signed out, stay.
    #[test]
    fn sign_out_does_not_restore_an_older_token() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "old-session" } },
                    "0.13.2": { "tokens": { "http://node:1|sha256:test-seed|cli": "newer-session" } }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        store
            .set_token("http://node:1", SEED, "cli", "admin-jwt")
            .unwrap();
        store.remove_token("http://node:1", None, "cli").unwrap();
        assert_eq!(
            store.token("http://node:1", SEED, "cli").unwrap(),
            None,
            "sign-out adopted the older session"
        );
        assert_eq!(
            TokenStore::with_version(dir.path(), "0.13.2")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("newer-session")
        );

        let kept = tempfile::tempdir().unwrap();
        write_store(
            kept.path(),
            r#"{
                "versions": {
                    "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "old-session" } }
                }
            }"#,
        );
        assert_eq!(
            TokenStore::with_version(kept.path(), "0.13.1")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("old-session"),
            "a user who has not signed out must still adopt"
        );
    }

    /// A refused token is removed from this version and from older same-minor
    /// copies of that same value. A different value, and a newer version, stay.
    /// The next read must not adopt the refused value.
    #[test]
    fn a_refused_token_is_dropped_from_older_same_minor_copies() {
        let dir = tempfile::tempdir().unwrap();
        write_store(
            dir.path(),
            r#"{
                "versions": {
                    "0.13.0": {
                        "tokens": {
                            "http://node:1|sha256:test-seed|cli": "old-refused",
                            "http://other:1|sha256:test-seed|cli": "other"
                        }
                    },
                    "0.13.1": { "tokens": { "http://node:1|sha256:test-seed|cli": "fresh" } },
                    "0.13.2": { "tokens": { "http://node:1|sha256:test-seed|cli": "newer" } }
                }
            }"#,
        );
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        assert!(store
            .remove_token_if("http://node:1", "cli", "old-refused")
            .unwrap());
        assert_eq!(
            store
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("fresh")
        );
        let raw = std::fs::read_to_string(store.path()).unwrap();
        assert!(!raw.contains("old-refused"), "{raw}");
        assert!(raw.contains("fresh"), "{raw}");
        assert!(raw.contains("other"), "{raw}");
        assert!(raw.contains("newer"), "{raw}");

        let adopted = tempfile::tempdir().unwrap();
        write_store(
            adopted.path(),
            r#"{
                "versions": {
                    "0.13.0": { "tokens": { "http://node:1|sha256:test-seed|cli": "same" } },
                    "0.13.1": { "tokens": { "http://node:1|sha256:test-seed|cli": "same" } },
                    "0.13.2": { "tokens": { "http://node:1|sha256:test-seed|cli": "same" } }
                }
            }"#,
        );
        let store = TokenStore::with_version(adopted.path(), "0.13.1");
        assert!(store
            .remove_token_if("http://node:1", "cli", "same")
            .unwrap());
        assert_eq!(
            store.token("http://node:1", SEED, "cli").unwrap(),
            None,
            "the refused value was adopted from an older copy"
        );
        assert_eq!(
            TokenStore::with_version(adopted.path(), "0.13.2")
                .token("http://node:1", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("same"),
            "a newer version was removed"
        );
    }

    /// Normalization omits `:80` and `:443`, so `Url::port` is `None` on the
    /// stored key. Reset still has to drop that loopback login.
    #[test]
    fn remove_loopback_at_port_includes_scheme_default_ports() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::with_version(dir.path(), "0.13.1");
        store
            .set_token("http://127.0.0.1:80", SEED, "app", "http-default")
            .unwrap();
        store
            .set_token("http://localhost", SEED, "app", "localhost-default")
            .unwrap();
        store
            .set_token("https://[::1]:443", SEED, "app", "https-default")
            .unwrap();
        store
            .set_token("http://127.0.0.1:12000", SEED, "app", "custom")
            .unwrap();
        store
            .set_token("https://remote.example", SEED, "app", "remote-https")
            .unwrap();

        store.remove_loopback_at_port(80, "app").unwrap();
        assert_eq!(store.token("http://127.0.0.1", SEED, "app").unwrap(), None);
        assert_eq!(
            store.token("http://localhost:80", SEED, "app").unwrap(),
            None
        );
        assert_eq!(
            store
                .token("https://[::1]", SEED, "app")
                .unwrap()
                .as_deref(),
            Some("https-default")
        );
        assert_eq!(
            store
                .token("http://127.0.0.1:12000", SEED, "app")
                .unwrap()
                .as_deref(),
            Some("custom")
        );
        assert_eq!(
            store
                .token("https://remote.example:443", SEED, "app")
                .unwrap()
                .as_deref(),
            Some("remote-https")
        );

        store.remove_loopback_at_port(443, "app").unwrap();
        assert_eq!(store.token("https://[::1]", SEED, "app").unwrap(), None);
        assert_eq!(
            store
                .token("https://remote.example", SEED, "app")
                .unwrap()
                .as_deref(),
            Some("remote-https")
        );
        assert_eq!(
            store
                .token("http://127.0.0.1:12000", SEED, "app")
                .unwrap()
                .as_deref(),
            Some("custom")
        );
    }

    /// Discovery on a new patch must see a pinned URL the previous patch stored,
    /// ahead of the local executor-port file. The current version's own URL wins.
    #[test]
    fn a_pinned_url_from_the_previous_patch_is_tried_before_the_local_port() {
        let dir = tempfile::tempdir().unwrap();
        let port_file = dir.path().join("executor-port");
        std::fs::write(&port_file, "14444").unwrap();
        let store_dir = dir.path().join("tokens");
        std::fs::create_dir(&store_dir).unwrap();
        write_store(
            &store_dir,
            r#"{
                "versions": {
                    "0.13.0": {
                        "tokens": { "http://remote.example:9000|test-app": "remote-jwt" },
                        "urls": {
                            "test-app": { "url": "http://remote.example:9000", "pinned": true }
                        }
                    }
                }
            }"#,
        );
        let mut o = opts();
        o.url = None;
        o.use_stored_url = true;
        o.executor_port_file = Some(port_file);
        o.token_dir = Some(store_dir);
        let s: Ad4mConnect<FakeIo> = Ad4mConnect::with_io(o, FakeIo::unhealthy()).unwrap();
        assert_eq!(
            s.candidates().unwrap(),
            vec![
                ("http://remote.example:9000".to_string(), true),
                ("http://127.0.0.1:14444".to_string(), false),
                ("http://127.0.0.1:12000".to_string(), false),
            ]
        );

        let current = tempfile::tempdir().unwrap();
        write_store(
            current.path(),
            r#"{
                "versions": {
                    "0.13.0": {
                        "urls": { "cli": { "url": "http://old:1", "pinned": true } }
                    },
                    "0.13.1": {
                        "urls": { "cli": { "url": "http://mine:2", "pinned": false } }
                    }
                }
            }"#,
        );
        assert_eq!(
            TokenStore::with_version(current.path(), "0.13.1")
                .last_url("cli")
                .unwrap()
                .unwrap()
                .url,
            "http://mine:2"
        );
    }

    /// `http://host/team|blue` stores a key the first-`|` split does not remove.
    #[test]
    fn a_pipe_in_the_path_is_removed_with_the_token_it_stored() {
        let dir = tempfile::tempdir().unwrap();
        let store = TokenStore::new(dir.path());
        let url = "http://example.com/team|blue";
        store.set_token(url, SEED, "cli", "jwt-pipe").unwrap();
        assert_eq!(
            store.token(url, SEED, "cli").unwrap().as_deref(),
            Some("jwt-pipe")
        );
        store
            .set_token("http://example.com/other", SEED, "cli", "other")
            .unwrap();
        store.remove_token(url, None, "cli").unwrap();
        assert_eq!(store.token(url, SEED, "cli").unwrap(), None);
        assert_eq!(
            store
                .token("http://example.com/other", SEED, "cli")
                .unwrap()
                .as_deref(),
            Some("other")
        );

        let legacy = tempfile::tempdir().unwrap();
        write_store(
            legacy.path(),
            r#"{
                "versions": {
                    "0.13.1": {
                        "tokens": { "http://example.com/team|blue|cli": "legacy-pipe" }
                    }
                }
            }"#,
        );
        let legacy_store = TokenStore::with_version(legacy.path(), "0.13.1");
        // A key written before escaping is seed-less: no network reads it,
        // but a removal that drops every seed still drops it.
        assert_eq!(legacy_store.token(url, SEED, "cli").unwrap(), None);
        legacy_store.remove_token(url, None, "cli").unwrap();
        let raw = std::fs::read_to_string(legacy.path().join(SESSIONS_FILE)).unwrap();
        assert!(!raw.contains("legacy-pipe"), "{raw}");
    }

    /// `--email` selects that account. A stored token for someone else is kept
    /// until the new sign-in succeeds, and kept if the new sign-in fails.
    #[tokio::test]
    async fn a_requested_email_is_not_skipped_for_a_stored_token() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "ada-jwt")
            .unwrap();
        let io = FakeIo::new(|token, method, params| match (token, method) {
            ("ada-jwt", "agent.status") => Ok(authed_status()),
            ("", "agent.status") => Err(rpc_err(403, "missing capability")),
            ("bob-jwt", "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                assert_eq!(params["email"], "bob@example.com");
                Ok(json!({
                    "success": true,
                    "message": "smtp is off",
                    "requiresPassword": true,
                    "isExistingUser": true,
                }))
            }
            (_, "user.login") => {
                assert_eq!(params["email"], "bob@example.com");
                assert_eq!(params["password"], "bob-secret");
                Ok(Value::String("bob-jwt".to_string()))
            }
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut o = opts();
        o.email = Some("bob@example.com".to_string());
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            passwords: ["bob-secret".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert!(
            prompts
                .asked
                .iter()
                .any(|asked| asked == "password:bob@example.com:false"),
            "email sign-in was skipped: {:?}",
            prompts.asked
        );
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("bob-jwt")
        );
    }

    #[tokio::test]
    async fn a_failed_email_login_keeps_the_stored_token() {
        let dir = tempfile::tempdir().unwrap();
        TokenStore::new(dir.path())
            .set_token(URL, SEED, "test-app", "ada-jwt")
            .unwrap();
        let io = FakeIo::new(|token, method, _| match (token, method) {
            ("ada-jwt", "agent.status") => Ok(authed_status()),
            ("", "agent.status") => Err(rpc_err(403, "missing capability")),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => Ok(json!({
                "success": false,
                "message": "nope",
                "requiresPassword": false,
                "isExistingUser": true,
            })),
            (_, other) => Err(rpc_err(404, &format!("unexpected {other}"))),
        });
        let mut o = opts();
        o.email = Some("bob@example.com".to_string());
        let mut s = session(dir.path(), io, o);
        assert!(
            s.connect(&mut NoPrompts).await.is_err(),
            "the stored token was accepted instead of the requested email"
        );
        assert_eq!(
            TokenStore::new(dir.path())
                .token(URL, SEED, "test-app")
                .unwrap()
                .as_deref(),
            Some("ada-jwt")
        );
    }

    /// A resend whose verification now requires a password must take that path.
    #[tokio::test]
    async fn resend_uses_the_password_when_the_executor_stops_emailing() {
        let dir = tempfile::tempdir().unwrap();
        let calls = Arc::new(Mutex::new(0u32));
        let calls2 = calls.clone();
        let io = FakeIo::new(move |token, method, params| match (token, method) {
            (_, "agent.status") if token.is_empty() => Err(rpc_err(403, "missing capability")),
            (_, "agent.status") => Ok(authed_status()),
            (_, "agent.isLocked") => Ok(Value::Bool(false)),
            (_, "user.multiUserEnabled") => Ok(Value::Bool(true)),
            (_, "user.requestVerification") => {
                let mut n = calls2.lock().unwrap();
                *n += 1;
                if *n == 1 {
                    Ok(json!({
                        "success": true,
                        "message": "sent",
                        "requiresPassword": false,
                        "isExistingUser": true,
                    }))
                } else {
                    Ok(json!({
                        "success": true,
                        "message": "smtp is off",
                        "requiresPassword": true,
                        "isExistingUser": true,
                    }))
                }
            }
            (_, "user.login") => {
                assert_eq!(params["password"], "hunter2");
                Ok(Value::String("jwt-pw".to_string()))
            }
            (_, "user.verifyEmail") => Err(rpc_err(500, "resend was submitted as a code")),
            (_, other) => Err(rpc_err(404, &format!("unknown {other}"))),
        });
        let mut o = opts();
        o.email = Some("ada@example.com".to_string());
        let mut s = session(dir.path(), io, o);
        let mut prompts = ScriptedPrompts {
            email_codes: ["resend".into()].into(),
            passwords: ["hunter2".into()].into(),
            ..Default::default()
        };
        assert_eq!(
            s.connect(&mut prompts).await.unwrap(),
            AuthState::Authenticated
        );
        assert!(
            prompts
                .asked
                .iter()
                .any(|asked| asked == "password:ada@example.com:false"),
            "resend did not take the password path: {:?}",
            prompts.asked
        );
        assert_eq!(*calls.lock().unwrap(), 2);
    }
}
