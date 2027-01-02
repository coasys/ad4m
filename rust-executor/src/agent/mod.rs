use std::path;
use std::sync::{Arc, Mutex};

use anyhow::anyhow;
use anyhow::Error as AnyError;
use serde::{Deserialize, Serialize};

use crate::types::domain::Perspective;
use crate::types::{Agent, AgentStatus};
use crate::types::{Expression, ExpressionProof};
use crate::wallet::wallet_backend;

pub mod capabilities;
pub mod fence;
pub mod grants;
pub mod rekey;
pub mod sealed_box;
pub mod session;
pub mod signatures;

/// Validate that a user email is safe to use as a filesystem path segment.
/// Rejects path separators, "..", null bytes, and other unsafe characters.
fn validate_user_email_for_path(email: &str) -> Result<(), AnyError> {
    if email.is_empty() {
        return Err(anyhow!("User email cannot be empty"));
    }
    if email.contains('/') || email.contains('\\') || email.contains('\0') || email.contains("..") {
        return Err(anyhow!(
            "Invalid user email: contains unsafe path characters"
        ));
    }
    Ok(())
}

/// One of the executor's agents: the main agent (agent #0, owned by the operator), or the
/// managed agent of a user. An agent is its DID: a managed agent is named by nothing else.
/// An email is only the login name of the user account that owns a managed agent; it
/// resolves to the DID where a caller names an address (an RPC parameter).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum AgentContext {
    /// The main agent (agent #0). Its DID is read from `AgentService` once it exists.
    Main,
    /// A managed agent, by its DID.
    Managed { did: String },
}

impl AgentContext {
    /// Whether this is the main agent.
    pub fn is_main_agent(&self) -> bool {
        matches!(self, AgentContext::Main)
    }

    /// The DID of a managed agent; `None` for the main agent.
    pub fn managed_did(&self) -> Option<&str> {
        match self {
            AgentContext::Main => None,
            AgentContext::Managed { did } => Some(did),
        }
    }

    /// The main agent.
    pub fn main_agent() -> Self {
        AgentContext::Main
    }

    /// The managed agent whose DID is `did`. Checks nothing: callers that start from a name a
    /// caller supplied resolve it through `AgentService::managed_agent_for_email` or
    /// `AgentService::managed_agent_for_subject`, which check the agent exists.
    pub fn managed(did: String) -> Self {
        AgentContext::Managed { did }
    }

    /// The name of this agent's key in the wallet: `KEY_NAME_MAIN` for the main agent, the
    /// DID for a managed agent (see [`AgentService::wallet_key_for_did`]).
    pub fn wallet_key_name(&self) -> Result<String, AnyError> {
        match self {
            AgentContext::Main => Ok(crate::wallet::KEY_NAME_MAIN.to_string()),
            AgentContext::Managed { did } => AgentService::wallet_key_for_did(did),
        }
    }
}

/// Where each managed agent's key sits in the wallet, by DID. Filled by
/// [`AgentService::wallet_key_for_did`]; cleared when the wallet's key names change.
static MANAGED_KEY_NAMES: once_cell::sync::Lazy<
    std::sync::RwLock<std::collections::HashMap<String, String>>,
> = once_cell::sync::Lazy::new(|| std::sync::RwLock::new(std::collections::HashMap::new()));

fn forget_managed_key_names() {
    if let Ok(mut names) = MANAGED_KEY_NAMES.write() {
        names.clear();
    }
}

/// Whether `name` names one of the executor's own wallet keys: the main agent's, the shared
/// platform key or the configured signing key. Such a key never belongs to a managed agent,
/// whatever a `users` row says: a user signed up under that name before agents were keyed by
/// DID was handed the executor's own key.
pub(crate) fn is_executor_key_name(name: &str) -> bool {
    name == crate::wallet::KEY_NAME_MAIN
        || name == crate::wallet::KEY_NAME_PLATFORM
        || crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .as_ref()
            .is_some_and(|config| config.signing_key_name() == name)
}

/// The name of the key of the managed agent `did` in `wallet`: the DID itself (D16). A shared
/// wallet cannot name keys, so there the key sits under the user's email, never under one of
/// the executor's own key names, and is used only if it derives `did`. Fails if no key
/// derives `did`: the agent has no identity on this executor.
fn managed_key_name(
    wallet: &dyn crate::wallet::WalletBackend,
    did: &str,
) -> Result<String, AnyError> {
    let name = if wallet.can_rename_keys() {
        did.to_string()
    } else {
        let email = AgentService::email_for_did(did)?;
        if is_executor_key_name(&email) {
            return Err(anyhow!(
                "The user {} is named like one of the executor's own keys",
                email
            ));
        }
        email
    };
    if derived_did(wallet, &name).as_deref() != Some(did) {
        return Err(anyhow!("No key in the wallet derives the agent {}", did));
    }
    Ok(name)
}

/// Logs the users whose agent has no key in the wallet. Their logins still mint tokens, but
/// every session they open fails with `NoIdentity`; a user from a data folder written before
/// D16 is the usual cause. Runs at unlock, the first time the keys are in memory.
fn warn_users_without_an_agent_key() {
    // Unlock can run before the database is up: then there are no users to check.
    let Ok(users) = crate::db_backend::db_backend().list_users() else {
        return;
    };
    let wallet = wallet_backend();
    let without: Vec<String> = users
        .into_iter()
        .filter(|user| managed_key_name(wallet.as_ref(), &user.did).is_err())
        .map(|user| user.email.unwrap_or(user.did))
        .collect();
    if !without.is_empty() {
        log::warn!(
            "🔑 {} user(s) have no key in the wallet for their agent, so their sessions fail \
             with NoIdentity (data from before agents were keyed by DID is not supported): {}",
            without.len(),
            without.join(", ")
        );
    }
}

/// The DID of the key named `name` in `wallet`, if it holds one.
fn derived_did(wallet: &dyn crate::wallet::WalletBackend, name: &str) -> Option<String> {
    wallet.get_did_document(name).map(|doc| doc.id)
}

#[derive(Debug, Serialize, Deserialize)]
pub struct AgentStore {
    did: String,
    #[serde(rename = "didDocument")]
    did_document: String,
    #[serde(rename = "signingKeyId")]
    signing_key_id: String,
    keystore: String,
    agent: Option<Agent>,
    /// Fingerprint of the keys in `keystore`, written while `agent.json.legacy` exists; see
    /// `AgentService::unlock_from_legacy_backup`.
    #[serde(
        rename = "keystoreFingerprint",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    keystore_fingerprint: Option<String>,
}

/// The stored DID document with every `privateKey…` member removed, or `None`
/// if it carried none (or is not JSON, which `dump()` cannot serve either).
///
/// `agent.json` written before #1229 holds the main agent's document as the
/// wallet used to build it — with `privateKeyBase58` for both keys, in
/// plaintext next to the encrypted keystore. `load()` serves that string, so it
/// has to be cleaned there. The executor never reads a secret from a document;
/// it signs through the wallet.
fn did_document_without_secrets(did_document: &str) -> Option<String> {
    fn strip(value: &mut serde_json::Value) -> bool {
        match value {
            serde_json::Value::Object(map) => {
                let before = map.len();
                map.retain(|key, _| !key.starts_with("privateKey"));
                let removed = map.len() != before;
                map.values_mut().fold(removed, |acc, v| strip(v) || acc)
            }
            serde_json::Value::Array(items) => {
                let mut stripped = false;
                for v in items.iter_mut() {
                    stripped |= strip(v);
                }
                stripped
            }
            _ => false,
        }
    }

    let mut value: serde_json::Value = serde_json::from_str(did_document).ok()?;
    if strip(&mut value) {
        serde_json::to_string(&value).ok()
    } else {
        None
    }
}

/// Replace `path` with `value` serialised as JSON, so that `path` holds either
/// the old or the new contents after a crash or power loss, never a truncated
/// file:
///
/// - The temp file sits next to `path` (a rename is atomic only within one
///   filesystem) and has a name unique to this process and call, so two
///   executors on one data dir never write the same temp file.
/// - It is created 0600, then takes the mode of the file it replaces, so an
///   operator's `chmod 600` survives the rename instead of falling back to
///   the umask.
/// - Its data is synced before the rename, and the directory after it:
///   without the first, some filesystems can commit the rename before the
///   data and leave an empty file; without the second, the rename itself can
///   be lost.
/// - On any error the temp file is removed and `path` is untouched.
///
/// The only writer of the agent file and its legacy backup: `try_save` and the
/// load-time private-key strip both go through it. It started as #1163's
/// `try_save` write (0600, original mode kept, `sync_all`, rename) and adds the
/// unique temp name, the cleanup on error and the directory sync.
#[cfg(not(target_arch = "wasm32"))]
fn write_json_atomically<T: Serialize>(path: &path::Path, value: &T) -> Result<(), AnyError> {
    use std::io::Write;
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT_TMP: AtomicU64 = AtomicU64::new(0);

    let dir = match path.parent() {
        Some(dir) if !dir.as_os_str().is_empty() => dir,
        _ => path::Path::new("."),
    };
    let file_name = path
        .file_name()
        .ok_or_else(|| anyhow!("{} has no file name", path.display()))?
        .to_string_lossy();
    let tmp = dir.join(format!(
        ".{}.{}.{}.tmp",
        file_name,
        std::process::id(),
        NEXT_TMP.fetch_add(1, Ordering::Relaxed)
    ));

    let write_tmp = || -> Result<(), AnyError> {
        let mut options = std::fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
        let file = options.open(&tmp)?;
        if let Ok(meta) = std::fs::metadata(path) {
            file.set_permissions(meta.permissions())?;
        }
        let mut writer = std::io::BufWriter::new(file);
        serde_json::to_writer(&mut writer, value)?;
        writer.flush()?;
        writer.get_ref().sync_all()?;
        Ok(())
    };
    if let Err(e) = write_tmp().and_then(|()| Ok(std::fs::rename(&tmp, path)?)) {
        let _ = std::fs::remove_file(&tmp);
        return Err(e);
    }

    // The rename is done; a failed directory sync only weakens durability.
    #[cfg(unix)]
    if let Err(e) = std::fs::File::open(dir).and_then(|d| d.sync_all()) {
        log::warn!(
            "Could not sync {} after writing {}: {}",
            dir.display(),
            path.display(),
            e
        );
    }
    Ok(())
}

/// The web executor's `write_json_atomically`: the file goes to `rt::fs`'s in-memory map in
/// one step, so no reader sees half of it. No mode, no sync: nothing reaches a disk.
#[cfg(target_arch = "wasm32")]
fn write_json_atomically<T: Serialize>(path: &path::Path, value: &T) -> Result<(), AnyError> {
    crate::rt::fs::write(path, serde_json::to_vec(value)?)?;
    Ok(())
}

/// The agent profile file's bytes, from the filesystem the build writes it to: `std::fs` on
/// native, `rt::fs`'s in-memory map on wasm32 (where `write_json_atomically` puts it).
#[cfg(not(target_arch = "wasm32"))]
fn read_profile_file(path: &str) -> std::io::Result<Vec<u8>> {
    std::fs::read(path)
}

/// The web executor's [`read_profile_file`]: `rt::fs` keeps whole files in memory, so a read
/// never sees a write cut short.
#[cfg(target_arch = "wasm32")]
fn read_profile_file(path: &str) -> std::io::Result<Vec<u8>> {
    crate::rt::fs::read_to_string(path).map(String::into_bytes)
}

pub fn did_document_for_context(context: &AgentContext) -> Result<did_key::Document, AnyError> {
    let key_name = context.wallet_key_name()?;
    wallet_backend()
        .get_did_document(&key_name)
        .ok_or(anyhow!("{} key not found", key_name))
}

pub fn signing_key_id_for_context(context: &AgentContext) -> Result<String, AnyError> {
    let did_doc = did_document_for_context(context)?;
    Ok(did_doc.verification_method[0].id.clone())
}

pub fn did_for_context(context: &AgentContext) -> Result<String, AnyError> {
    match context {
        // An error, not a panic, before the AgentService exists: callers such as
        // `Session::acts_as_did` (on every RPC since metrics) treat it as "no DID yet".
        AgentContext::Main => {
            let service = AgentService::global_instance();
            let service = service
                .lock()
                .map_err(|_| anyhow!("Couldn't get lock on AgentService"))?;
            service
                .as_ref()
                .ok_or(anyhow!("DID requested but AgentService not initialized"))?
                .did
                .clone()
                .ok_or(anyhow!("DID requested but not yet set in AgentService"))
        }
        AgentContext::Managed { did } => Ok(did.clone()),
    }
}

pub fn sign_for_context(payload: &[u8], context: &AgentContext) -> Result<Vec<u8>, AnyError> {
    refuse_fenced_key(context)?;
    sign_for_context_unfenced(payload, context)
}

/// [`sign_for_context`] for each of `payloads`, in order, with one wallet call: the wallet
/// derives the key once for all of them. The fence is checked before and after that call, so
/// a key fenced while the batch signs gives no signature from it.
pub fn sign_many_for_context(
    payloads: &[&[u8]],
    context: &AgentContext,
) -> Result<Vec<Vec<u8>>, AnyError> {
    refuse_fenced_key(context)?;
    let key_name = context.wallet_key_name()?;
    let signatures = wallet_backend()
        .sign_many(&key_name, payloads)
        .ok_or(anyhow!("{} key not found", key_name))?;
    refuse_fenced_key(context)?;
    Ok(signatures)
}

/// An error when the key of `context` is fenced ([`fence`]).
fn refuse_fenced_key(context: &AgentContext) -> Result<(), AnyError> {
    if fence::any() {
        // The DID of the key that would sign, read from the wallet: `AgentService`'s lock may
        // be held by the caller (a re-key signs the profile under it).
        let key_name = context.wallet_key_name()?;
        if let Some(document) = wallet_backend().get_did_document(&key_name) {
            if fence::is_raised(&document.id) {
                return Err(anyhow!(
                    "the key of {} is being unlinked and signs nothing new",
                    document.id
                ));
            }
        }
    }
    Ok(())
}

/// [`sign_for_context`] without the signing fence: only the `unlink` event of the key that is
/// being unlinked signs this way.
pub(crate) fn sign_for_context_unfenced(
    payload: &[u8],
    context: &AgentContext,
) -> Result<Vec<u8>, AnyError> {
    let backend = wallet_backend();
    let key_name = context.wallet_key_name()?;
    let signature = backend
        .sign(&key_name, payload)
        .ok_or(anyhow!("{} key not found", key_name))?;
    Ok(signature)
}

pub fn did_document() -> did_key::Document {
    did_document_for_context(&AgentContext::main_agent())
        .expect("Failed to get did_document for main agent")
}

pub fn signing_key_id() -> String {
    signing_key_id_for_context(&AgentContext::main_agent())
        .expect("Failed to get signing_key_id for main agent")
}

pub fn did() -> String {
    did_for_context(&AgentContext::main_agent()).expect("Failed to get did for main agent")
}

pub fn sign(payload: &[u8]) -> Result<Vec<u8>, AnyError> {
    sign_for_context(payload, &AgentContext::main_agent())
}

pub fn check_keys_and_create(did: String) -> did_key::Document {
    let backend = wallet_backend();
    let name = crate::wallet::KEY_NAME_MAIN;
    if backend.get_did_document(name).is_none() {
        // In shared mode initialize_keys returns None (keys live server-side,
        // not importable from a DID string). Fall back to fetching the existing
        // DID document — the platform Worker already holds the keypair.
        match backend.initialize_keys(name, &did) {
            Some(doc) => doc,
            None => backend.get_did_document(name).unwrap_or_else(|| {
                panic!(
                    "Failed to initialise or retrieve DID document for key '{}'. \
                         In shared mode, ensure the platform Worker has generated the keypair.",
                    name
                )
            }),
        }
    } else {
        did_document()
    }
}

pub fn create_signed_expression<T: Serialize>(
    data: T,
    context: &AgentContext,
) -> Result<Expression<T>, AnyError> {
    create_signed_expression_anchored(data, context, None)
}

/// Signs `data` for `context`. With `anchor` (a seq of the log that lists the agent's key) the
/// signature covers `coasys:link` `{data, timestamp, anchor}`; without it, the old signed bytes.
pub fn create_signed_expression_anchored<T: Serialize>(
    data: T,
    context: &AgentContext,
    anchor: Option<u64>,
) -> Result<Expression<T>, AnyError> {
    create_signed_expressions_anchored(vec![data], context, anchor)?
        .pop()
        .ok_or(anyhow!("the batch of one signed nothing"))
}

/// [`create_signed_expression_anchored`] for each of `data`, in order. Each expression has its
/// own timestamp and signature. The wallet derives the key twice for the whole batch (to sign
/// and for the key id), under its process-wide lock, so concurrent batches do not queue on
/// that lock link by link.
pub fn create_signed_expressions_anchored<T: Serialize>(
    data: Vec<T>,
    context: &AgentContext,
    anchor: Option<u64>,
) -> Result<Vec<Expression<T>>, AnyError> {
    if data.is_empty() {
        return Ok(vec![]);
    }
    let stamped = data
        .into_iter()
        .map(|data| {
            let now = chrono::Utc::now();
            let timestamp = now.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
            let payload = match anchor {
                Some(anchor) => signatures::anchored_signing_bytes(&data, &timestamp, anchor)?,
                None => signatures::hash_data_and_timestamp(&data, &now),
            };
            Ok((data, timestamp, payload))
        })
        .collect::<Result<Vec<_>, AnyError>>()?;
    let payloads: Vec<&[u8]> = stamped.iter().map(|(_, _, p)| p.as_slice()).collect();
    let signatures = sign_many_for_context(&payloads, context)?;
    let author = did_for_context(context)?;
    let key = signing_key_id_for_context(context)?;

    Ok(stamped
        .into_iter()
        .zip(signatures)
        .map(|((data, timestamp, _), signature)| Expression {
            author: author.clone(),
            timestamp,
            data,
            proof: ExpressionProof {
                key: key.clone(),
                signature: hex::encode(signature),
                anchor,
            },
        })
        .collect())
}

/// Signs a link for `context`, anchored at the trusted head of the agent's identity's log when
/// the agent is bound to one ([`crate::identity::anchor_for`]); without an anchor otherwise.
/// Synchronous: the anchor comes from the key map, where the local identities' logs are loaded
/// at start and replaced by each accepted head. The link is signed in its normal form (an empty
/// predicate is none), the form it is stored and verified in.
pub fn create_signed_link(
    link: crate::types::Link,
    context: &AgentContext,
) -> Result<Expression<crate::types::Link>, AnyError> {
    let anchor = crate::identity::anchor_for(&did_for_context(context)?);
    create_signed_expression_anchored(link.normalize(), context, anchor)
}

pub fn sign_string_hex_for_context(
    data: String,
    context: &AgentContext,
) -> Result<String, AnyError> {
    let payload_bytes = signatures::hash_message(&data);
    let signature = sign_for_context(&payload_bytes, context)?;
    let sig_hex = hex::encode(signature);
    Ok(sig_hex)
}

pub fn sign_string_hex(data: String) -> Result<String, AnyError> {
    sign_string_hex_for_context(data, &AgentContext::main_agent())
}

/// Convert an Agent's decorated perspective to plain LinkExpressions for publishing.
/// Returns a JSON value with non-decorated types (no proof.valid/invalid, no status).
fn agent_to_publish_json(agent: &Agent) -> Result<serde_json::Value, AnyError> {
    use crate::types::{LinkExpression, Perspective as PlainPerspective};

    let plain_perspective = agent.perspective.as_ref().map(|p| PlainPerspective {
        links: p
            .links
            .iter()
            .cloned()
            .map(|d| {
                let mut le = LinkExpression::from(d);
                le.status = None;
                le
            })
            .collect(),
    });

    Ok(serde_json::json!({
        "did": agent.did,
        "directMessageLanguage": agent.direct_message_language,
        "perspective": plain_perspective,
    }))
}

pub struct AgentSignature {
    pub signature: String,
    pub public_key: String,
}

impl AgentSignature {
    pub fn from_message(message: String) -> Result<AgentSignature, AnyError> {
        Self::from_message_for_context(message, &AgentContext::main_agent())
    }

    /// Signs `message` with the key of `context`: the main agent, or a user's own key.
    pub fn from_message_for_context(
        message: String,
        context: &AgentContext,
    ) -> Result<AgentSignature, AnyError> {
        Ok(AgentSignature {
            signature: sign_string_hex_for_context(message, context)?,
            public_key: signing_key_id_for_context(context)?,
        })
    }
}

impl From<AgentSignature> for crate::types::AgentSignature {
    fn from(val: AgentSignature) -> Self {
        crate::types::AgentSignature {
            signature: val.signature,
            public_key: val.public_key,
        }
    }
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct AgentService {
    pub did: Option<String>,
    pub did_document: Option<String>,
    pub signing_key_id: Option<String>,
    file: String,
    file_profile: String,
    users_dir: String,
    pub agent: Option<Agent>,
    #[serde(skip)]
    pub passphrase: Option<String>,
    /// The loaded agent file holds a keystore in the legacy format; the next unlock
    /// rewrites it in the current one.
    #[serde(skip)]
    legacy_keystore: bool,
}

lazy_static! {
    static ref AGENT_SERVICE: Arc<Mutex<Option<AgentService>>> = Arc::new(Mutex::new(None));
}

/// Serializes agent publishes. Callers may publish in the background, so two
/// publishes can overlap; holding this across the read and the write means the
/// last one to finish always carries the latest stored profile, never an older
/// snapshot that happened to be slower on the network.
///
/// Process-wide rather than per-DID on purpose: every agent publishes through
/// the one agent-language runtime, which runs requests serially, so a stuck
/// publish already blocks other users there. A per-DID lock would add
/// bookkeeping without decoupling them.
static AGENT_PUBLISH_LOCK: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// How long one managed agent's profile publish after unlock may take (the did:key profile and
/// the person's, each a few agent-language calls with their own store timeouts).
const MANAGED_PROFILE_PUBLISH_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(60);

/// Set once the main agent's DID is known — `load` reads it from the agent file at start,
/// `create_new_keys` sets it on a first run. `did_for_context(&AgentContext::Main)` answers
/// from then on; before it (and before the service exists at all, where the call panics) a
/// task that needs the DID, like the key-session watcher, waits on [`agent_ready`].
static AGENT_READY: std::sync::LazyLock<tokio::sync::watch::Sender<bool>> =
    std::sync::LazyLock::new(|| tokio::sync::watch::channel(false).0);

/// A receiver of [`AGENT_READY`]: `true` once the main agent's DID is known.
pub fn agent_ready() -> tokio::sync::watch::Receiver<bool> {
    AGENT_READY.subscribe()
}

fn mark_agent_ready() {
    AGENT_READY.send_replace(true);
}

/// Back to "no main agent yet", as a fresh process starts: a test of what marks it.
#[cfg(test)]
pub(crate) fn unmark_agent_ready_for_test() {
    AGENT_READY.send_replace(false);
}

/// SHA-256 over the names and public keys in a wallet, in name order.
fn key_set_fingerprint(wallet: &dyn crate::wallet::WalletBackend) -> String {
    use sha2::{Digest, Sha256};
    let mut names = wallet.list_key_names();
    names.sort();
    let mut hasher = Sha256::new();
    for name in names {
        let public_key = wallet.get_public_key(&name).unwrap_or_default();
        hasher.update((name.len() as u64).to_le_bytes());
        hasher.update(name.as_bytes());
        hasher.update((public_key.len() as u64).to_le_bytes());
        hasher.update(&public_key);
    }
    hex::encode(hasher.finalize())
}

impl AgentService {
    pub fn init_global_instance(app_path: String) {
        let mut agent_instance = AGENT_SERVICE.lock().unwrap();
        *agent_instance = Some(AgentService::new(app_path));
    }

    pub fn init_global_test_instance() {
        // Ensure a wallet backend exists before create_new_keys() tries to
        // call wallet_backend(). Tests run in arbitrary order so the backend
        // may already be initialised by a prior test — try_init is idempotent.
        let local = Arc::new(crate::wallet::LocalWallet::new());
        let _ =
            crate::wallet::try_init_wallet_backend(local as Arc<dyn crate::wallet::WalletBackend>);

        // Ensure a global config exists (create_new_keys reads signing_key_name).
        {
            let cfg = crate::config::GLOBAL_AD4M_CONFIG
                .lock()
                .unwrap_or_else(|e| e.into_inner());
            if cfg.is_none() {
                drop(cfg);
                crate::config::set_global_config(crate::config::Ad4mConfig {
                    app_data_path: Some("test".to_string()),
                    ..Default::default()
                });
            }
        }

        let mut agent_instance = AGENT_SERVICE.lock().unwrap();

        *agent_instance = Some(AgentService {
            did: None,
            did_document: None,
            file: "test".to_string(),
            file_profile: "test".to_string(),
            users_dir: "test".to_string(),
            agent: None,
            signing_key_id: None,
            passphrase: None,
            legacy_keystore: false,
        });

        (*agent_instance).as_mut().unwrap().create_new_keys();
    }

    pub fn new(app_path: String) -> AgentService {
        let agent_path = format!("{}/ad4m/agent.json", app_path);
        let agent_profile_path = format!("{}/ad4m/agentProfile.json", app_path);
        let users_dir = format!("{}/ad4m/users", app_path);

        AgentService {
            did: None,
            did_document: None,
            file: agent_path,
            file_profile: agent_profile_path,
            users_dir,
            agent: None,
            signing_key_id: None,
            passphrase: None,
            legacy_keystore: false,
        }
    }

    pub fn global_instance() -> Arc<Mutex<Option<AgentService>>> {
        AGENT_SERVICE.clone()
    }

    pub fn with_global_instance<F, R>(func: F) -> R
    where
        F: FnOnce(&AgentService) -> R,
    {
        let global_instance_arc = AgentService::global_instance();
        let lock_result = global_instance_arc.lock();
        let agent_service_lock = lock_result.expect("Couldn't get lock on Ad4mDb");
        let agent_service_ref = agent_service_lock
            .as_ref()
            .expect("AgentService not initialized");
        func(agent_service_ref)
    }

    pub fn with_mutable_global_instance<F, R>(func: F) -> R
    where
        F: FnOnce(&mut AgentService) -> R,
    {
        let global_instance_arc = AgentService::global_instance();
        let lock_result = global_instance_arc.lock();
        let mut agent_service_lock = lock_result.expect("Couldn't get lock on Ad4mDb");
        let agent_service_mut = agent_service_lock
            .as_mut()
            .expect("AgentService not initialized");
        func(agent_service_mut)
    }

    pub fn is_initialized(&self) -> bool {
        let is_initialized = crate::rt::fs::exists(self.file.as_str()).unwrap_or(false);
        is_initialized
    }

    pub fn is_unlocked(&self) -> bool {
        let backend = wallet_backend();
        backend.is_unlocked()
    }

    fn signing_checks(&self) -> Result<(), AnyError> {
        if !self.is_initialized() {
            return Err(anyhow!("Agent not initialized"));
        }
        if !self.is_unlocked() {
            return Err(anyhow!("Agent not unlocked"));
        }
        if self.signing_key_id.is_none() {
            return Err(anyhow!("Agent signing key not found"));
        }
        Ok(())
    }

    pub fn create_signed_expression<T: Serialize>(
        &self,
        data: T,
        context: &AgentContext,
    ) -> Result<Expression<T>, AnyError> {
        self.signing_checks()?;

        create_signed_expression(data, context)
    }

    pub fn sign_string_hex(&self, data: String) -> Result<String, AnyError> {
        self.signing_checks()?;

        sign_string_hex(data)
    }

    // User management functions

    /// Creates the key of a new managed agent and returns its DID. A wallet that can name keys
    /// freely names it by the DID. A shared wallet's service creates a key under the name it
    /// is given and cannot rename it, so there it is named by the user's email, where
    /// [`AgentService::wallet_key_for_did`] finds it: a shared wallet cannot make a key for
    /// an account without an email.
    pub fn create_managed_agent_key(user_email: Option<&str>) -> Result<String, AnyError> {
        // A shared wallet's `get_or_create_keypair` would hand out the executor's own key.
        if let Some(user_email) = user_email.filter(|email| is_executor_key_name(email)) {
            return Err(anyhow!(
                "{} is the name of one of the executor's own keys",
                user_email
            ));
        }
        let backend = wallet_backend();
        if backend.can_rename_keys() {
            return backend.generate_keypair_named_by_did();
        }
        let user_email = user_email.ok_or_else(|| {
            anyhow!("This executor's wallet names keys by email: an account needs an email here")
        })?;
        backend.get_or_create_keypair(user_email)?;
        derived_did(backend.as_ref(), user_email)
            .ok_or_else(|| anyhow!("The wallet did not create a key for {}", user_email))
    }

    /// The DID of the managed agent of the user `user_email`, from the `users` table. On an
    /// executor with a shared database, a user created on another executor is imported first.
    pub fn did_for_email(user_email: &str) -> Result<String, AnyError> {
        let local = crate::db_backend::db_backend().get_user(user_email).ok();
        let did = match local {
            Some(user) => user.did,
            None => crate::user_management::import_user_from_shared_db(user_email)?
                .ok_or_else(|| anyhow!("No user {}", user_email))?,
        };
        if did.is_empty() {
            return Err(anyhow!("The user {} has no agent", user_email));
        }
        Ok(did)
    }

    /// The DID of the managed agent of the user `user_email`, writing nothing: the `users`
    /// table, else, on an executor with a shared database, the shared record read without
    /// importing the user. For lookups that anonymous callers trigger (D15), where
    /// [`Self::did_for_email`] would import, and so write, a user.
    pub fn did_for_email_read_only(user_email: &str) -> Option<String> {
        match crate::db_backend::db_backend().get_user(user_email).ok() {
            Some(user) => Some(user.did).filter(|did| !did.is_empty()),
            None => crate::user_management::shared_did_for_email(user_email),
        }
    }

    /// The email of the user who owns the managed agent `did`: the address to write to. Not an
    /// identity: everything else names the agent by its DID. Fails when no user owns the agent
    /// and when the account has no email.
    pub fn email_for_did(did: &str) -> Result<String, AnyError> {
        crate::db_backend::db_backend()
            .get_email_by_did(did)?
            .ok_or_else(|| anyhow!("No email is known for the agent {}", did))
    }

    /// The directory name of the stored profile of the managed agent `did`: the user's email
    /// when it has one, else the DID with `:` made `_` (some filesystems refuse a `:`). Fails
    /// when no user owns the agent.
    fn profile_dir_name(did: &str) -> Result<String, AnyError> {
        let user = crate::db_backend::db_backend()
            .get_user_by_did(did)?
            .ok_or_else(|| anyhow!("No user owns the agent {}", did))?;
        Ok(user.email.unwrap_or_else(|| did.replace(':', "_")))
    }

    /// The DIDs of the executor's managed agents: every user with an agent.
    pub fn managed_agent_dids() -> Result<Vec<String>, AnyError> {
        Ok(crate::db_backend::db_backend()
            .list_users()?
            .into_iter()
            .map(|user| user.did)
            .collect())
    }

    /// The managed agent of the user `user_email`: where a caller names a user by email
    /// (login, an RPC parameter), this resolves it to the agent once. Fails if the user does
    /// not exist or the wallet holds no key that derives the agent's DID.
    pub fn managed_agent_for_email(user_email: &str) -> Result<AgentContext, AnyError> {
        let did = Self::did_for_email(user_email)?;
        Self::wallet_key_for_did(&did)?;
        Ok(AgentContext::managed(did))
    }

    /// The managed agent a user token's `sub` names: its DID. `email_hint` is the token's
    /// `userEmail`, which imports a user created on another executor of a shared database.
    /// Fails if no user owns the agent or the wallet holds no key for it.
    pub fn managed_agent_for_subject(
        sub: &str,
        email_hint: Option<&str>,
    ) -> Result<AgentContext, AnyError> {
        if crate::db_backend::db_backend()
            .get_user_by_did(sub)?
            .is_none()
        {
            let imported = match email_hint {
                Some(email) => crate::user_management::import_user_from_shared_db(email)?,
                None => None,
            };
            if imported.as_deref() != Some(sub) {
                return Err(anyhow!("No user owns the agent {}", sub));
            }
        }
        Self::wallet_key_for_did(sub)?;
        Ok(AgentContext::managed(sub.to_string()))
    }

    /// The name of the wallet key of the managed agent `did` (cached); see
    /// [`managed_key_name`].
    pub fn wallet_key_for_did(did: &str) -> Result<String, AnyError> {
        if let Some(name) = MANAGED_KEY_NAMES
            .read()
            .ok()
            .and_then(|names| names.get(did).cloned())
        {
            return Ok(name);
        }
        let name = managed_key_name(wallet_backend().as_ref(), did)?;
        if let Ok(mut names) = MANAGED_KEY_NAMES.write() {
            names.insert(did.to_string(), name.clone());
        }
        Ok(name)
    }

    /// The file that holds a user's agent profile. Profiles sit in a directory named by
    /// [`Self::profile_dir_name`].
    pub fn user_profile_path(&self, user_email: &str) -> Result<path::PathBuf, AnyError> {
        validate_user_email_for_path(user_email)?;
        Ok(path::Path::new(&self.users_dir)
            .join(user_email)
            .join("profile.json"))
    }

    /// The stored profile of the managed agent `did`, if it has one.
    pub fn load_managed_agent_profile(did: &str) -> Result<Option<Agent>, AnyError> {
        // Resolved before the service lock: the lookup takes the database lock.
        let dir = Self::profile_dir_name(did)?;
        Self::with_global_instance(|svc| svc.load_user_agent_profile(&dir))
    }

    /// Stores the profile of the managed agent `did`.
    pub fn store_managed_agent_profile(did: &str, agent: &Agent) -> Result<(), AnyError> {
        let dir = Self::profile_dir_name(did)?;
        Self::with_global_instance(|svc| svc.store_user_agent_profile(&dir, agent))
    }

    /// Gives the new managed agent `did` the empty profile it starts with (kept when it has
    /// one) and publishes it to the agent language. Without a stored profile every read of the
    /// agent fails with "User profile not found", until the agent sets one.
    ///
    /// The publish runs in the background: it is best-effort (a failure is only logged) and
    /// serialized behind every other agent's publish, on an agent language that may still be
    /// installing its DNA. `publish_agent_to_language` reads the profile under its lock, so a
    /// profile update made right after still wins.
    pub fn init_managed_agent_profile(did: &str) -> Result<(), AnyError> {
        if Self::load_managed_agent_profile(did)?.is_none() {
            let agent = Agent {
                did: did.to_string(),
                direct_message_language: None,
                perspective: Some(crate::types::domain::Perspective { links: vec![] }),
            };
            Self::store_managed_agent_profile(did, &agent)?;
        }
        let ctx = AgentContext::managed(did.to_string());
        crate::rt::spawn(async move {
            if let Err(e) = Self::publish_agent_to_language(&ctx).await {
                log::warn!("Failed to publish new user to agent language: {}", e);
            }
        });
        Ok(())
    }

    /// Store agent profile for a specific user
    pub fn store_user_agent_profile(
        &self,
        user_email: &str,
        agent: &Agent,
    ) -> Result<(), AnyError> {
        let profile_path = self.user_profile_path(user_email)?;
        if let Some(user_profile_dir) = profile_path.parent() {
            crate::rt::fs::create_dir_all(user_profile_dir)?;
        }
        crate::rt::fs::write(profile_path, serde_json::to_string(agent)?)?;
        Ok(())
    }

    /// Unified method to publish an agent profile to the agent language.
    /// Works for both the main agent and managed users.
    /// Strips link decorations before publishing. When the agent speaks for a person, also
    /// publishes the person's profile under its `did:scid` (`identity::person`).
    pub async fn publish_agent_to_language(context: &AgentContext) -> Result<(), AnyError> {
        let controller = crate::languages::LanguageController::global_instance();
        let agent_lang = controller
            .get_agent_language()
            .await
            .map_err(|e| anyhow!("Agent language not available: {}", e))?;
        let identity = crate::identity::service().ok();
        let (controller, agent_lang) = (&controller, &agent_lang);
        Self::publish_profile(context, identity.as_deref(), |agent_json| async move {
            controller
                .expression_create(agent_lang.address(), agent_json, context)
                .await
                .map(|_| ())
                .map_err(|e| anyhow!("Failed to publish agent to language: {}", e))
        })
        .await
    }

    /// Publishes again the profile of every managed agent that has a stored one, through
    /// [`AgentService::publish_agent_to_language`]. Run after the main agent unlocks, so the
    /// profiles an earlier agent language held (mock.ad4m.dev) reach the configured store. A
    /// publish replaces the agent's record, so running it twice changes nothing. Returns the
    /// DIDs published; a failure is logged and the next agent is tried.
    pub async fn publish_managed_profiles() -> Vec<String> {
        Self::publish_managed_profiles_with(|context| async move {
            Self::publish_agent_to_language(&context).await
        })
        .await
    }

    /// [`AgentService::publish_managed_profiles`] with `publish` in place of the agent
    /// language, one agent after another.
    pub(crate) async fn publish_managed_profiles_with<F, Fut>(publish: F) -> Vec<String>
    where
        F: Fn(AgentContext) -> Fut,
        Fut: std::future::Future<Output = Result<(), AnyError>>,
    {
        let dids = match Self::managed_agent_dids() {
            Ok(dids) => dids,
            Err(e) => {
                log::warn!("Could not list the managed agents to publish their profiles: {e}");
                return vec![];
            }
        };
        let mut published = vec![];
        for did in dids {
            match Self::load_managed_agent_profile(&did) {
                Ok(Some(_)) => {}
                Ok(None) => continue,
                Err(e) => {
                    log::warn!("Could not read the profile of {did} to publish it: {e}");
                    continue;
                }
            }
            // A hung publish must not stop the next agents or keep the publish lock: dropping
            // it at the deadline releases the lock.
            match crate::rt::time::timeout(
                MANAGED_PROFILE_PUBLISH_TIMEOUT,
                publish(AgentContext::managed(did.clone())),
            )
            .await
            {
                Ok(Ok(())) => published.push(did),
                Ok(Err(e)) => log::warn!("Error publishing the profile of {did}: {e}"),
                Err(_) => log::warn!(
                    "The profile of {did} was not published within {} s; the next agent is tried",
                    MANAGED_PROFILE_PUBLISH_TIMEOUT.as_secs()
                ),
            }
        }
        published
    }

    /// Publishes `context`'s profile with `publish_did_key` (the did:key profile), then, through
    /// `identity`, the person's profile. A failure of the person's profile is logged and leaves
    /// the did:key publish successful; the next publish tries again.
    pub(crate) async fn publish_profile<F, Fut>(
        context: &AgentContext,
        identity: Option<&crate::identity::service::IdentityService>,
        publish_did_key: F,
    ) -> Result<(), AnyError>
    where
        F: FnOnce(serde_json::Value) -> Fut,
        Fut: std::future::Future<Output = Result<(), AnyError>>,
    {
        // Must be taken before the read below, not after: reading the profile
        // outside the lock would let a stale snapshot be published last.
        let _publish_guard = AGENT_PUBLISH_LOCK.lock().await;
        let agent = Self::get_agent_for_context(context)?;
        let context_did = did_for_context(context)?;
        if agent.did != context_did {
            return Err(anyhow!(
                "DID mismatch: stored profile has DID {} but signing context resolves to {}",
                agent.did,
                context_did
            ));
        }
        let agent_json = agent_to_publish_json(&agent)?;
        publish_did_key(agent_json.clone()).await?;
        log::info!("Published agent {} to agent language", agent.did);

        if let Some(identity) = identity {
            match identity.publish_person_profile(context, &agent_json).await {
                Ok(Some(person)) => log::info!("Published the profile of {person} from {}", agent.did),
                Ok(None) => {}
                Err(e) => log::warn!(
                    "The person's profile of {} was not published ({}); the next publish tries again",
                    agent.did,
                    e.message
                ),
            }
        }
        Ok(())
    }

    /// Publishes only the person's profile of `context` through `identity` (right after the
    /// agent is bound to a person); `None` when it speaks for no one.
    pub async fn publish_person_profile(
        context: &AgentContext,
        identity: &crate::identity::service::IdentityService,
    ) -> Result<Option<String>, AnyError> {
        let _publish_guard = AGENT_PUBLISH_LOCK.lock().await;
        let agent = Self::get_agent_for_context(context)?;
        identity
            .publish_person_profile(context, &agent_to_publish_json(&agent)?)
            .await
            .map_err(|e| anyhow!(e.message))
    }

    /// Get the Agent data for a given context (main agent or managed user).
    pub fn get_agent_for_context(context: &AgentContext) -> Result<Agent, AnyError> {
        match context {
            AgentContext::Managed { did } => Self::load_managed_agent_profile(did)?
                .ok_or_else(|| anyhow!("User profile not found for {}", did)),
            AgentContext::Main => AgentService::with_mutable_global_instance(|svc| {
                svc.ensure_main_agent_loaded();
                svc.agent
                    .clone()
                    .ok_or_else(|| anyhow!("Agent not initialized"))
            }),
        }
    }

    pub fn ensure_main_agent_loaded(&mut self) {
        if self.agent.is_none() && self.is_initialized() {
            self.load();
        }
    }

    /// Load agent profile for a specific user
    fn load_user_agent_profile(&self, user_email: &str) -> Result<Option<Agent>, AnyError> {
        let profile_path = self.user_profile_path(user_email)?;

        if !crate::rt::fs::exists(&profile_path).unwrap_or(false) {
            return Ok(None);
        }

        let profile_json = crate::rt::fs::read_to_string(profile_path)?;
        let agent: Agent = serde_json::from_str(&profile_json)?;
        Ok(Some(agent))
    }

    pub fn store_agent_profile(&self) {
        self.write_agent_profile()
            .expect("Failed to write agent profile file");

        // Note: callers who need the agent published to the agent language
        // should call publish_agent_to_language() separately (this method
        // is sync and cannot await).
    }

    /// Writes the profile file, and says when it cannot. Through `write_json_atomically`, so a
    /// crash mid-write leaves the old file, not a truncated one.
    pub(crate) fn write_agent_profile(&self) -> Result<(), AnyError> {
        let agent = self.agent.as_ref().expect("Agent profile not found");
        write_json_atomically(path::Path::new(self.file_profile.as_str()), agent)
    }

    pub fn save_agent_profile(&mut self, agent: Agent) {
        self.agent = Some(agent);
        self.store_agent_profile();
    }

    pub fn create_new_keys(&mut self) {
        let backend = wallet_backend();
        backend
            .generate_keypair(crate::wallet::KEY_NAME_MAIN)
            .expect("failed to generate main keypair");

        // In shared mode the JWT signing key name differs from "main"
        // (defaults to "platform"). Create it once if it does not exist yet,
        // so all executors sharing the wallet can sign tokens.
        //
        // Concurrency: `key_exists` + `generate_keypair` is a TOCTOU
        // window — two executors starting at the same time both see the
        // key missing and both call `generate_keypair`. This is safe
        // *because the platform Worker's key-creation endpoint is
        // idempotent*: it returns the existing key if the name is already
        // taken, so racing calls converge on the same keypair rather than
        // producing two competing signing identities. If the Worker's
        // key-creation semantics ever change from idempotent-by-name to
        // create-or-fail, this branch has to become a
        // check-then-atomically-create RPC instead. See
        // `SharedWallet::generate_keypair`.
        let signing_name = crate::config::get_global_config().signing_key_name();
        if signing_name != crate::wallet::KEY_NAME_MAIN && !backend.key_exists(&signing_name) {
            backend
                .generate_keypair(&signing_name)
                .expect("failed to generate signing keypair");
            log::info!("Created shared signing key '{}'", signing_name);
        }

        let did = backend
            .get_did_document(crate::wallet::KEY_NAME_MAIN)
            .expect("couldn't get DID document for keys that were just generated above")
            .id;

        self.did_document = Some(serde_json::to_string(&did_document()).unwrap());
        self.did = Some(did.clone());
        mark_agent_ready();
        self.agent = Some(Agent {
            did,
            perspective: Some(Perspective { links: vec![] }),
            direct_message_language: None,
        });
        self.signing_key_id = Some(signing_key_id());
    }

    /// Copy of the agent file as it was before its legacy keystore was rewritten.
    ///
    /// The legacy key only saw the first 24 bytes of the space-padded passphrase, so
    /// `pw` and `pw ` (or two passphrases that differ after byte 24) open the same legacy
    /// file. The rewrite binds the file to whichever of them was typed. Until an unlock
    /// opens the rewritten file directly, a failed unlock on a locked executor falls back to
    /// this copy (`unlock_from_legacy_backup`).
    pub(crate) fn legacy_backup_file(&self) -> String {
        format!("{}.legacy", self.file)
    }

    /// Tries `password` on the legacy backup. On success the keys are unlocked and the agent
    /// file is rewritten under `password`. Refuses, and changes nothing, unless the agent
    /// file's fingerprint shows that it holds exactly the backup's keys: the rewrite would
    /// lose any other key (a new user, a regenerated main key).
    fn unlock_from_legacy_backup(&mut self, password: &str) -> Result<(), AnyError> {
        let read_store = |path: &str| -> Result<AgentStore, AnyError> {
            Ok(serde_json::from_str(&std::fs::read_to_string(path)?)?)
        };
        let legacy = read_store(&self.legacy_backup_file())?.keystore;
        if !crate::wallet::is_legacy_keystore(&legacy) {
            return Err(anyhow!("the keystore backup is not in the legacy format"));
        }
        let current = read_store(&self.file)?;
        let scratch = crate::wallet::LocalWallet::new();
        scratch.load(&legacy);
        scratch.unlock(password)?;
        if current.keystore_fingerprint != Some(key_set_fingerprint(&scratch)) {
            // Logged, not returned: `unlock` reports its own error, so a caller that guesses
            // passphrases does not learn that this one opens the backup.
            log::warn!(
                "🔑 The passphrase opens the legacy keystore backup {}, but the agent file holds \
                 keys the backup lacks. Only the passphrase that rewrote the agent file opens it; \
                 both files stay as they are.",
                self.legacy_backup_file()
            );
            return Err(anyhow!(
                "the agent file holds keys that its legacy backup lacks"
            ));
        }

        let backend = wallet_backend();
        backend.load(&legacy);
        if let Err(e) = backend.unlock(password) {
            backend.load(&current.keystore);
            return Err(e);
        }
        match self.try_save(password) {
            Ok(()) => log::info!("🔑 Rewrote the keystore from its legacy backup."),
            Err(e) => log::warn!(
                "🔑 Could not rewrite the keystore from its legacy backup: {}",
                e
            ),
        }
        Ok(())
    }

    pub fn unlock(&mut self, password: String) -> Result<(), AnyError> {
        let backend = wallet_backend();
        // An unlocked executor never falls back: the backup's keys would replace keys in
        // memory that the executor may not have saved yet.
        let was_unlocked = backend.is_unlocked();
        let mut result = backend.unlock(&password);
        let backup_exists = std::path::Path::new(&self.legacy_backup_file()).exists();
        if result.is_ok() && !self.legacy_keystore && backup_exists {
            // The keys can open from memory that `lock` re-encrypted under another
            // passphrase, so bind the agent file to this one before the backup goes.
            match self.try_save(&password).and_then(|_| {
                std::fs::remove_file(self.legacy_backup_file()).map_err(AnyError::from)
            }) {
                Ok(()) => log::info!("🔑 Removed the legacy keystore backup."),
                Err(e) => log::warn!("🔑 Kept the legacy keystore backup: {}", e),
            }
        }
        if result.is_err()
            && !was_unlocked
            && !self.legacy_keystore
            && backup_exists
            && self.unlock_from_legacy_backup(&password).is_ok()
        {
            result = Ok(());
        }
        if result.is_ok() {
            // Best effort: an executor on a read-only or full disk still unlocks, and its keystore
            // stays in the legacy format until a later save succeeds. No rewrite without a
            // backup of the legacy file, see `legacy_backup_file`.
            if self.legacy_keystore {
                // Synced before the rewrite: after a power loss the backup must hold the
                // legacy file whenever the agent file holds the new one.
                match std::fs::copy(&self.file, self.legacy_backup_file())
                    .and_then(|_| std::fs::File::open(self.legacy_backup_file())?.sync_all())
                    .map_err(AnyError::from)
                    .and_then(|_| self.try_save(&password))
                {
                    Ok(()) => {
                        self.legacy_keystore = false;
                        log::info!("🔑 Rewrote the keystore in the current format.");
                    }
                    Err(e) => log::warn!(
                        "🔑 Could not rewrite the keystore in the current format; it stays in the \
                         legacy format until the next save: {}",
                        e
                    ),
                }
            }
            // The unlocked keystore replaces the keys in memory: resolve names afresh.
            forget_managed_key_names();
            warn_users_without_an_agent_key();
            self.passphrase = Some(password);
            let key_count = backend.list_key_names().len();
            log::debug!("🔑 Wallet unlocked. {} key(s) present.", key_count);

            // Ensure the shared signing key exists (may have been created by
            // another executor; create only if missing).
            //
            // Same TOCTOU note as `create_new_keys` above: safe because the
            // Worker's key-creation endpoint is idempotent by name and
            // racing executors converge on the same key.
            let signing_name = crate::config::get_global_config().signing_key_name();
            if signing_name != crate::wallet::KEY_NAME_MAIN && !backend.key_exists(&signing_name) {
                backend.generate_keypair(&signing_name).map_err(|e| {
                    anyhow!(
                        "Failed to create signing key '{}' during unlock: {}",
                        signing_name,
                        e
                    )
                })?;
                log::info!("Created shared signing key '{}'", signing_name);
            }
            // An unlink the executor left half done (a key still fenced, its secret still in
            // the wallet) is finished now that the wallet can sign and be saved. Runs on its
            // own task: it takes this service's lock itself.
            crate::identity::resume_pending_unlinks();
        }
        result
    }

    /// Locks the wallet: saves the agent file under the passphrase in use, then
    /// re-encrypts the in-memory keys under `password` and drops the plain keys.
    ///
    /// `password` must be the passphrase the executor was unlocked with. Any other
    /// is refused before anything changes: memory under it would open only with it
    /// while the agent file still opens under the one in use — after a typing
    /// error only the wrong passphrase would unlock this executor.
    ///
    /// A wallet that is already locked answers as before: nothing happens.
    /// An unlocked wallet the executor never saw the passphrase of (a shared
    /// wallet, or keys made outside `unlock`/`generate`) cannot verify `password`,
    /// so its lock is refused rather than re-encrypt memory under it.
    pub fn lock(&mut self, password: String) -> Result<(), AnyError> {
        let backend = wallet_backend();
        if !backend.is_unlocked() {
            return Ok(());
        }
        match self.passphrase.as_deref() {
            Some(passphrase) if crate::utils::constant_time_eq(passphrase, &password) => {}
            Some(_) => {
                return Err(anyhow!(
                    "the supplied passphrase does not match the one this executor was unlocked with"
                ));
            }
            None => {
                return Err(anyhow!(
                    "the executor holds no passphrase for this wallet to check against"
                ));
            }
        }
        // Save wallet before locking to persist any changes
        self.save(password.clone());

        backend.lock(&password);

        // Clear the stored passphrase after locking
        self.passphrase = None;
        Ok(())
    }

    pub fn save(&self, password: String) {
        self.try_save(&password)
            .expect("Failed to write agent file");
    }

    /// Writes the agent file through `write_json_atomically`, so a crash mid-write never
    /// leaves a truncated keystore behind and an operator's `chmod` survives.
    pub fn try_save(&self, password: &str) -> Result<(), AnyError> {
        let backend = wallet_backend();
        let keystore = backend.export(password);
        // Taken after the export: a key that arrives in between only stops the fallback
        // until the next save.
        let keystore_fingerprint = std::path::Path::new(&self.legacy_backup_file())
            .exists()
            .then(|| key_set_fingerprint(backend.as_ref()));

        let store = AgentStore {
            did: self.did.clone().ok_or(anyhow!("no DID to save"))?,
            did_document: self
                .did_document
                .clone()
                .ok_or(anyhow!("no DID document to save"))?,
            signing_key_id: self
                .signing_key_id
                .clone()
                .ok_or(anyhow!("no signing key id to save"))?,
            keystore,
            agent: self.agent.clone(),
            keystore_fingerprint,
        };

        write_json_atomically(path::Path::new(&self.file), &store)
    }

    /// Removes the private keys from `store`'s DID document and, if it had any, rewrites
    /// `file` with the result. Failure is logged, not returned: the caller still serves
    /// the cleaned `store`, so nothing leaks over the API.
    ///
    /// Done at load rather than at the next save(): save() runs on lock and profile
    /// changes, so an executor that is only ever unlocked would keep its private keys on disk
    /// in plaintext indefinitely. The file is re-serialised from `AgentStore`, as save()
    /// does: the keystore string and its fingerprint are kept byte for byte, but a
    /// top-level key that `AgentStore` does not model is dropped.
    fn strip_private_keys_from_stored_document(file: &str, store: &mut AgentStore) {
        let Some(public_document) = did_document_without_secrets(&store.did_document) else {
            return;
        };
        store.did_document = public_document;
        if let Err(e) = write_json_atomically(path::Path::new(file), &*store) {
            log::error!(
                "Could not remove private keys from the DID document in {}: {}",
                file,
                e
            );
        }
    }

    pub fn load(&mut self) {
        if !self.is_initialized() {
            return;
        }

        let file =
            crate::rt::fs::read_to_string(self.file.as_str()).expect("Failed to read agent file");
        let mut dump: AgentStore = serde_json::from_str(&file).unwrap();
        Self::strip_private_keys_from_stored_document(&self.file, &mut dump);

        // An executor that ran #1163 before this fix may have copied its leaking agent file to
        // the legacy backup. Only the backup's keystore is ever read back
        // (`unlock_from_legacy_backup`), so its document is cleaned the same way.
        let backup = self.legacy_backup_file();
        if path::Path::new(&backup).exists() {
            match std::fs::read_to_string(&backup)
                .map_err(AnyError::from)
                .and_then(|s| Ok(serde_json::from_str::<AgentStore>(&s)?))
            {
                Ok(mut backup_store) => {
                    Self::strip_private_keys_from_stored_document(&backup, &mut backup_store)
                }
                Err(e) => log::warn!("Could not read the keystore backup {}: {}", backup, e),
            }
        }

        self.did = Some(dump.did.clone());
        mark_agent_ready();
        self.did_document = Some(dump.did_document);
        self.signing_key_id = Some(dump.signing_key_id);

        self.legacy_keystore = crate::wallet::is_legacy_keystore(&dump.keystore);
        {
            let backend = wallet_backend();
            backend.load(&dump.keystore);
        }

        let profile_file_exists =
            crate::rt::fs::exists(self.file_profile.as_str()).unwrap_or(false);
        // A profile file that is there but cannot be read (a permission or I/O error) may hold
        // a profile newer than the agent file's: it is left alone, and the agent file's profile
        // serves in memory. Only a file that reads but does not parse is rewritten below.
        let mut profile_file_readable = false;
        let file_profile: Option<Agent> = profile_file_exists
            .then(|| {
                // Bytes, not a string: a write cut inside a multi-byte character is not UTF-8.
                let bytes = match read_profile_file(self.file_profile.as_str()) {
                    Ok(bytes) => bytes,
                    Err(e) => {
                        log::warn!("Could not read the agent profile file: {e}: using the agent file's profile");
                        return None;
                    }
                };
                profile_file_readable = true;
                match serde_json::from_slice::<Agent>(&bytes) {
                    Ok(agent) => Some(agent),
                    // A write cut short (a crash mid-write) left no profile here.
                    Err(e) => {
                        log::warn!("Could not parse the agent profile file: {e}: using the agent file's profile");
                        None
                    }
                }
            })
            .flatten();
        match (file_profile, dump.agent) {
            // A profile file with another DID than the agent file is older than it: a re-key
            // saved the agent file and stopped before the profile file. The agent file's
            // profile wins and goes back into the file.
            (Some(file), Some(saved)) if file.did != dump.did => {
                log::warn!("The agent profile file names {}, the agent file {}: using the agent file's profile", file.did, dump.did);
                self.agent = Some(saved);
                if let Err(e) = self.write_agent_profile() {
                    log::warn!("Could not rewrite the agent profile file: {e}");
                }
            }
            (Some(file), _) => self.agent = Some(file),
            // Restore agent profile from agent.json (save() embeds it there).
            // agentProfile.json may not exist if the profile was only saved via save().
            (None, Some(saved)) => {
                self.agent = Some(saved);
                if profile_file_readable {
                    if let Err(e) = self.write_agent_profile() {
                        log::warn!("Could not rewrite the agent profile file: {e}");
                    }
                }
            }
            // No profile anywhere - create a minimal placeholder with just the DID.
            // DO NOT call check_keys_and_create() here because that would initialize
            // wallet keys without a passphrase, making is_unlocked() return true
            // before the user has actually entered their password.
            (None, None) => {
                self.agent = Some(Agent {
                    did: dump.did.clone(),
                    perspective: Some(Perspective { links: vec![] }),
                    direct_message_language: None,
                });
            }
        }
    }

    pub fn dump(&self) -> AgentStatus {
        let did_document_value = self
            .did_document
            .as_ref()
            .and_then(|doc| serde_json::from_str(doc).ok());

        AgentStatus {
            did: self.did.clone(),
            did_document: did_document_value,
            is_initialized: self.is_initialized(),
            is_unlocked: self.is_unlocked(),
            error: None,
            // The identity lives in the executor database: callers that answer a status fill it
            // (`with_identity`), so this needs no database lock under the agent lock.
            identity: None,
        }
    }
}

impl AgentStatus {
    /// The status with `identity`: the `did:scid` its `did` speaks for
    /// (`identity::service::identity_of_agent`: bound, and the key valid at the trusted seq).
    pub async fn with_identity(mut self) -> AgentStatus {
        self.identity = match self.did.as_deref() {
            Some(did) => crate::identity::service::identity_of_agent(did).await,
            None => None,
        };
        self
    }
}

#[cfg(test)]
mod tests {

    use serde_json::json;

    use super::*;
    use crate::agent::signatures::verify_string_signed_by_did;
    use crate::test_utils::{setup_agent, setup_wallet};

    use once_cell::sync::OnceCell;

    static SETUP: OnceCell<()> = OnceCell::new();

    fn ensure_setup() {
        SETUP.get_or_init(|| {
            setup_wallet();
            setup_agent();
        });
    }

    /// After unlock every managed agent with a stored profile is published again: one without
    /// a profile is skipped, and a failed publish leaves the others published.
    #[tokio::test]
    async fn managed_profiles_are_published_again_and_a_failure_skips_only_that_agent() {
        ensure_setup();
        let failing = crate::test_utils::create_test_user(&format!(
            "failing-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        let with_profile = crate::test_utils::create_test_user(&format!(
            "profile-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        let without_profile = crate::test_utils::create_test_user(&format!(
            "bare-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        for did in [&failing, &with_profile] {
            let agent = Agent {
                did: did.clone(),
                direct_message_language: None,
                perspective: None,
            };
            AgentService::store_managed_agent_profile(did, &agent).unwrap();
        }

        let tried = std::sync::Mutex::new(Vec::<String>::new());
        let published = AgentService::publish_managed_profiles_with(|context| {
            let did = context.managed_did().unwrap().to_string();
            tried.lock().unwrap().push(did.clone());
            let fails = did == failing;
            async move {
                if fails {
                    Err(anyhow!("the store is down"))
                } else {
                    Ok(())
                }
            }
        })
        .await;
        let tried = tried.into_inner().unwrap();
        assert!(tried.contains(&failing), "{tried:?}");
        assert!(tried.contains(&with_profile), "{tried:?}");
        assert!(!tried.contains(&without_profile), "no profile, no publish");
        assert!(published.contains(&with_profile));
        assert!(!published.contains(&failing));
    }

    /// A publish that never answers ends at its deadline: the next agent is published, and the
    /// publish lock it held is free again.
    #[tokio::test(start_paused = true)]
    async fn a_hung_managed_profile_publish_ends_at_its_deadline() {
        ensure_setup();
        let hung = crate::test_utils::create_test_user(&format!(
            "hung-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        let next = crate::test_utils::create_test_user(&format!(
            "next-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        for did in [&hung, &next] {
            let agent = Agent {
                did: did.clone(),
                direct_message_language: None,
                perspective: None,
            };
            AgentService::store_managed_agent_profile(did, &agent).unwrap();
        }

        let started = tokio::time::Instant::now();
        let published = AgentService::publish_managed_profiles_with(|context| {
            let hangs = context.managed_did() == Some(hung.as_str());
            async move {
                // As a real publish does, under the publish lock.
                let _guard = AGENT_PUBLISH_LOCK.lock().await;
                if hangs {
                    std::future::pending::<()>().await;
                }
                Ok(())
            }
        })
        .await;
        assert!(published.contains(&next), "{published:?}");
        assert!(!published.contains(&hung));
        assert!(started.elapsed() >= MANAGED_PROFILE_PUBLISH_TIMEOUT);
        assert!(AGENT_PUBLISH_LOCK.try_lock().is_ok(), "the lock is free");
    }

    /// Serialises one map entry, then fails: a write that breaks partway.
    struct FailsPartway;
    impl Serialize for FailsPartway {
        fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
            use serde::ser::{Error, SerializeMap};
            let mut map = serializer.serialize_map(None)?;
            map.serialize_entry("keystore", "half")?;
            Err(S::Error::custom("disk full"))
        }
    }

    fn dir_entries(dir: &std::path::Path) -> Vec<String> {
        let mut names: Vec<String> = std::fs::read_dir(dir)
            .unwrap()
            .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
            .collect();
        names.sort();
        names
    }

    #[test]
    fn write_json_atomically_replaces_the_file_and_leaves_no_temp_file() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("agent.json");
        std::fs::write(&file, "old").unwrap();

        write_json_atomically(&file, &json!({"keystore": "new"})).unwrap();

        assert_eq!(
            std::fs::read_to_string(&file).unwrap(),
            r#"{"keystore":"new"}"#
        );
        assert_eq!(dir_entries(dir.path()), vec!["agent.json"]);
    }

    #[test]
    fn write_json_atomically_keeps_the_original_and_removes_the_temp_file_when_the_write_fails() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("agent.json");
        std::fs::write(&file, "the only keystore").unwrap();

        let result = write_json_atomically(&file, &FailsPartway);

        assert!(result.is_err(), "a failed write must be reported");
        assert_eq!(
            std::fs::read_to_string(&file).unwrap(),
            "the only keystore",
            "a failed write must leave the original untouched"
        );
        assert_eq!(
            dir_entries(dir.path()),
            vec!["agent.json"],
            "a failed write must not leave its temp file behind"
        );
    }

    #[cfg(unix)]
    #[test]
    fn write_json_atomically_keeps_the_mode_of_the_file_it_replaces() {
        use std::os::unix::fs::PermissionsExt;
        let mode = |p: &std::path::Path| std::fs::metadata(p).unwrap().permissions().mode() & 0o777;
        let dir = tempfile::tempdir().unwrap();

        // 0640 differs from both the 0600 the temp file starts with and the
        // umask default, so only copying the mode gets it right.
        let file = dir.path().join("agent.json");
        std::fs::write(&file, "old").unwrap();
        std::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o640)).unwrap();
        write_json_atomically(&file, &json!({})).unwrap();
        assert_eq!(mode(&file), 0o640);

        // A new file is created private, not with the umask default.
        let new_file = dir.path().join("new.json");
        write_json_atomically(&new_file, &json!({})).unwrap();
        assert_eq!(mode(&new_file), 0o600);
    }

    #[test]
    fn test_sign_and_verify_string_hex_roundtrip() {
        ensure_setup();
        let test_message = "Hello, World!".to_string();
        let signature = sign_string_hex(test_message.clone()).expect("Failed to sign message");
        let did = did();

        assert!(
            verify_string_signed_by_did(&did, &test_message, &signature)
                .expect("Verification failed"),
            "Signature verification for sign_string_hex failed"
        );
    }

    /// A link with an empty predicate is signed in its normalized form (no predicate), the
    /// form it is stored and checked in, so its signature holds there.
    #[test]
    fn a_signed_link_is_signed_normalized() {
        ensure_setup();
        let link = crate::types::Link {
            source: "ad4m://a".into(),
            predicate: Some(String::new()),
            target: "ad4m://b".into(),
        };
        let signed: crate::types::LinkExpression =
            create_signed_link(link, &AgentContext::main_agent())
                .unwrap()
                .into();
        assert_eq!(signed.data.predicate, None);
        assert!(signatures::signature_holds(&Expression::from(signed)));
    }

    /// A batch of expressions derives the agent's key pair twice, whatever its size: once to
    /// sign them all and once for the key id. Every derivation runs under the process-wide
    /// wallet lock, so a derivation per expression made concurrent batches queue on that lock.
    /// Each expression keeps its own data, timestamp and signature, and each holds.
    #[test]
    fn a_batch_derives_the_key_twice_whatever_its_size() {
        ensure_setup();
        let context = AgentContext::main_agent();
        let links: Vec<crate::types::Link> = (0..10)
            .map(|i| crate::types::Link {
                source: format!("ad4m://batch/{i}"),
                predicate: None,
                target: "ad4m://b".into(),
            })
            .collect();
        let derived = || crate::wallet::KEY_DERIVATIONS.with(|count| count.get());
        let before = derived();
        let signed = create_signed_expressions_anchored(links.clone(), &context, Some(0))
            .expect("the batch signs");
        // 2, or 4 while a test on another thread holds a fence up: then each of the two fence
        // checks reads the key's document. One derivation per link would be 20 or more.
        let derivations = derived() - before;
        assert!(
            derivations <= 4,
            "{derivations} key pair derivations for a batch of 10"
        );

        assert_eq!(signed.len(), links.len());
        for (expression, link) in signed.iter().zip(&links) {
            assert_eq!(expression.data.source, link.source);
            assert_eq!(expression.author, did_for_context(&context).unwrap());
            assert_eq!(
                expression.proof.key,
                signing_key_id_for_context(&context).unwrap()
            );
            assert_eq!(expression.proof.anchor, Some(0));
            assert!(signatures::signature_holds(&Expression::from(
                crate::types::LinkExpression::from(expression.clone())
            )));
        }
        let signatures: std::collections::HashSet<&str> =
            signed.iter().map(|e| e.proof.signature.as_str()).collect();
        assert_eq!(
            signatures.len(),
            links.len(),
            "each expression has its own signature"
        );
    }

    /// An anchored link whose timestamp is not a date does not hold, though its key signed
    /// exactly those bytes: date filters and ordering read the timestamp as a date.
    #[test]
    fn an_anchored_link_with_a_timestamp_that_is_no_date_does_not_hold() {
        ensure_setup();
        let context = AgentContext::main_agent();
        let data = crate::types::Link {
            source: "ad4m://a".into(),
            predicate: None,
            target: "ad4m://b".into(),
        };
        let sign_at = |timestamp: &str| {
            let bytes = signatures::anchored_signing_bytes(&data, timestamp, 0).unwrap();
            Expression {
                author: did_for_context(&context).unwrap(),
                timestamp: timestamp.to_string(),
                data: data.clone(),
                proof: ExpressionProof {
                    key: signing_key_id_for_context(&context).unwrap(),
                    signature: hex::encode(sign_for_context(&bytes, &context).unwrap()),
                    anchor: Some(0),
                },
            }
        };
        assert!(signatures::signature_holds(&sign_at(
            "2026-01-01T00:00:00.000Z"
        )));
        let no_date = sign_at("tomorrow");
        assert!(!signatures::signature_holds(&no_date));
        assert!(signatures::verify(&no_date).is_err());
    }

    #[test]
    fn test_create_signed_expression() {
        ensure_setup();
        let signed_expression =
            create_signed_expression(json!({"test": "data"}), &AgentContext::main_agent())
                .expect("Failed to create signed expression");
        assert!(
            signatures::verify(&signed_expression).expect("Verification failed"),
            "Signature verification for create_signed_expression failed"
        );

        let mut broken = signed_expression.clone();
        broken.proof.signature = "broken".to_string();

        assert!(
            signatures::verify(&broken).is_err(),
            "Broken signature verification should fail"
        );

        let mut changed = signed_expression.clone();
        changed.data = json!({"changed": "data"});

        assert!(
            !signatures::verify(&changed).expect("Verification failed"),
            "Signature invalidation for create_signed_expression failed"
        );
    }

    #[test]
    fn test_agent_signature_roundtrip() {
        ensure_setup();
        let test_message = "Agent signature test".to_string();
        let agent_signature = AgentSignature::from_message(test_message.clone())
            .expect("Failed to create agent signature");
        let did = did();

        assert!(
            verify_string_signed_by_did(&did, &test_message, &agent_signature.signature)
                .expect("Verification failed"),
            "Signature verification for AgentSignature failed"
        );
    }

    #[test]
    fn test_create_signed_expression_with_data_string() {
        ensure_setup();
        let json_value =
            serde_json::Value::String(r#"{"key2": "value1", "key1": "value2"}"#.to_string());
        let signed_expression = create_signed_expression(json_value, &AgentContext::main_agent())
            .expect("Failed to create signed expression");
        // Verify the expression with changed sorting
        assert!(
            signatures::verify(&signed_expression).expect("Verification failed"),
            "Signature verification for create_signed_expression with string data should succeed"
        );
    }

    // Context-aware function tests

    #[test]
    fn test_agent_context_creation() {
        ensure_setup();
        let main_context = AgentContext::main_agent();
        assert!(main_context.is_main_agent());
        assert_eq!(main_context.managed_did(), None);
        assert_eq!(main_context.wallet_key_name().unwrap(), "main");

        let user_did = crate::test_utils::create_test_user("test@example.com");
        let user_context = AgentContext::managed(user_did.clone());
        assert!(!user_context.is_main_agent());
        assert_eq!(user_context.managed_did(), Some(user_did.as_str()));
        assert_eq!(
            user_context.wallet_key_name().unwrap(),
            user_did,
            "a managed agent's key is named by its DID"
        );
    }

    #[test]
    fn test_context_aware_functions_main_agent() {
        ensure_setup();
        let context = AgentContext::main_agent();

        // Test did_for_context
        let context_did = did_for_context(&context).expect("Failed to get DID for context");
        let static_did = did();
        assert_eq!(
            context_did, static_did,
            "Context-aware DID should match static DID"
        );

        // Test signing_key_id_for_context
        let context_key_id =
            signing_key_id_for_context(&context).expect("Failed to get signing key ID for context");
        let static_key_id = signing_key_id();
        assert_eq!(
            context_key_id, static_key_id,
            "Context-aware signing key ID should match static signing key ID"
        );

        // Test did_document_for_context
        let context_doc =
            did_document_for_context(&context).expect("Failed to get DID document for context");
        let static_doc = did_document();
        assert_eq!(
            context_doc.id, static_doc.id,
            "Context-aware DID document should match static DID document"
        );
    }

    #[test]
    fn test_context_aware_sign_and_verify() {
        ensure_setup();
        let context = AgentContext::main_agent();
        let test_payload = b"test message for context signing";

        // Test sign_for_context
        let context_signature =
            sign_for_context(test_payload, &context).expect("Failed to sign with context");
        let static_signature = sign(test_payload).expect("Failed to sign with static function");

        // Both should produce valid signatures (though they may be different due to randomness in some signature schemes)
        assert!(
            !context_signature.is_empty(),
            "Context signature should not be empty"
        );
        assert!(
            !static_signature.is_empty(),
            "Static signature should not be empty"
        );
    }

    #[test]
    fn test_context_aware_create_signed_expression() {
        ensure_setup();
        let context = AgentContext::main_agent();
        let test_data = json!({"test": "context_data"});

        // Test create_signed_expression_for_context
        let context_expr = create_signed_expression(test_data.clone(), &context)
            .expect("Failed to create signed expression with context");
        let static_expr = create_signed_expression(test_data, &AgentContext::main_agent())
            .expect("Failed to create signed expression with static function");

        // Both expressions should be valid
        assert!(
            signatures::verify(&context_expr).expect("Context expression verification failed"),
            "Context-aware expression should be valid"
        );
        assert!(
            signatures::verify(&static_expr).expect("Static expression verification failed"),
            "Static expression should be valid"
        );

        // Both should have the same author (main agent DID)
        assert_eq!(
            context_expr.author, static_expr.author,
            "Both expressions should have the same author"
        );
    }

    #[test]
    fn a_managed_agent_signs_only_with_a_key_that_derives_its_did() {
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();
        // A DID no key in the wallet derives, and no user owns.
        let unknown = AgentContext::managed(
            "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK".to_string(),
        );
        assert!(did_document_for_context(&unknown).is_err());
        assert!(signing_key_id_for_context(&unknown).is_err());
        assert!(sign_for_context(b"test", &unknown).is_err());
        assert!(create_signed_expression(json!({"test": "data"}), &unknown).is_err());

        let user_did = crate::test_utils::create_test_user("test.auto@example.com");
        let user_context = AgentContext::managed(user_did.clone());
        assert_eq!(
            did_document_for_context(&user_context).unwrap().id,
            user_did
        );
        assert!(signing_key_id_for_context(&user_context).is_ok());
        assert_eq!(did_for_context(&user_context).unwrap(), user_did);
        assert!(sign_for_context(b"test", &user_context).is_ok());
        let expression = create_signed_expression(json!({"test": "data"}), &user_context)
            .expect("Creating signed expression should succeed once key exists");
        assert_eq!(expression.author, user_did);
        assert!(signatures::verify(&expression).unwrap());
    }

    // User key management tests

    #[test]
    fn a_new_managed_agent_key_is_named_by_its_did() {
        ensure_setup();
        let email = "test.keygeneration@example.com";

        let did = AgentService::create_managed_agent_key(Some(email)).expect("key created");
        let backend = wallet_backend();
        assert_eq!(
            backend.get_did_document(&did).map(|doc| doc.id),
            Some(did.clone()),
            "the key is under its own DID"
        );
        assert!(
            backend.get_did_document(email).is_none(),
            "no key is named by the email"
        );

        // Each call makes a new agent: `create_user` refuses a taken email before it.
        let other = AgentService::create_managed_agent_key(Some(email)).expect("second key");
        assert_ne!(other, did);
    }

    #[test]
    fn an_email_resolves_to_its_users_agent_and_back() {
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();
        let email = "test.agentdata@example.com";
        let did = crate::test_utils::create_test_user(email);

        assert!(did.starts_with("did:key:"));
        assert_eq!(AgentService::did_for_email(email).unwrap(), did);
        assert_eq!(AgentService::email_for_did(&did).unwrap(), email);
        assert_eq!(
            AgentService::managed_agent_for_email(email).unwrap(),
            AgentContext::managed(did.clone())
        );
        assert_eq!(AgentService::wallet_key_for_did(&did).unwrap(), did);

        assert!(AgentService::did_for_email("nobody@example.com").is_err());
        assert!(AgentService::email_for_did("did:key:nobody").is_err());
        assert!(AgentService::managed_agent_for_email("nobody@example.com").is_err());
    }

    #[test]
    fn managed_agents_are_the_users_dids() {
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();
        let initial = AgentService::managed_agent_dids().unwrap();

        let did1 = crate::test_utils::create_test_user("user1.list@example.com");
        let did2 = crate::test_utils::create_test_user("user2.list@example.com");
        // An account without an email is a managed agent too.
        let did3 = format!("did:key:no-email-{}", uuid::Uuid::new_v4());
        crate::db_backend::db_backend()
            .add_user(&did3, None, None)
            .unwrap();

        let managed = AgentService::managed_agent_dids().unwrap();
        assert_eq!(managed.len(), initial.len() + 3, "{managed:?}");
        assert!(managed.contains(&did1));
        assert!(managed.contains(&did2));
        assert!(managed.contains(&did3));
        assert!(
            !managed.contains(&did()),
            "the main agent is not a managed agent"
        );
    }

    #[test]
    fn test_did_based_agent_context() {
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();

        let alice_email = "alice@example.com";
        let bob_email = "bob@example.com";
        let alice_did = crate::test_utils::create_test_user(alice_email);
        let bob_did = crate::test_utils::create_test_user(bob_email);
        assert_ne!(alice_did, bob_did);

        let alice_context = AgentService::managed_agent_for_email(alice_email).unwrap();
        let bob_context = AgentService::managed_agent_for_email(bob_email).unwrap();
        assert!(!alice_context.is_main_agent());
        assert!(!bob_context.is_main_agent());
        assert_eq!(alice_context, AgentContext::managed(alice_did.clone()));
        assert_eq!(bob_context, AgentContext::managed(bob_did.clone()));

        // Wallet key names are DIDs
        assert_eq!(alice_context.wallet_key_name().unwrap(), alice_did);
        assert_eq!(bob_context.wallet_key_name().unwrap(), bob_did);
        assert_eq!(did_for_context(&alice_context).unwrap(), alice_did);
        assert_eq!(did_for_context(&bob_context).unwrap(), bob_did);

        let test_data = json!({"message": "DID-based context test"});
        let alice_expr = create_signed_expression(test_data.clone(), &alice_context)
            .expect("Alice expression creation failed");
        let bob_expr = create_signed_expression(test_data.clone(), &bob_context)
            .expect("Bob expression creation failed");

        assert!(signatures::verify(&alice_expr).expect("Alice expression verification failed"));
        assert!(signatures::verify(&bob_expr).expect("Bob expression verification failed"));
        assert_eq!(alice_expr.author, alice_did);
        assert_eq!(bob_expr.author, bob_did);
        assert_ne!(alice_expr.proof.signature, bob_expr.proof.signature);

        let managed = AgentService::managed_agent_dids().unwrap();
        assert!(managed.contains(&alice_did));
        assert!(managed.contains(&bob_did));
    }

    #[test]
    fn test_multi_user_agent_system_integration() {
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();

        let main_context = AgentContext::main_agent();
        let alice_did = crate::test_utils::create_test_user("alice.integration@example.com");
        let bob_did = crate::test_utils::create_test_user("bob.integration@example.com");
        let alice_context = AgentContext::managed(alice_did.clone());
        let bob_context = AgentContext::managed(bob_did.clone());

        let main_did = did_for_context(&main_context).expect("Main agent DID failed");
        assert_ne!(main_did, alice_did);
        assert_ne!(main_did, bob_did);
        assert_ne!(alice_did, bob_did);

        let test_data =
            json!({"message": "Hello from multi-user system", "timestamp": "2024-01-01"});

        let main_expr = create_signed_expression(test_data.clone(), &main_context)
            .expect("Main agent expression creation failed");
        let alice_expr = create_signed_expression(test_data.clone(), &alice_context)
            .expect("Alice expression creation failed");
        let bob_expr = create_signed_expression(test_data.clone(), &bob_context)
            .expect("Bob expression creation failed");

        assert!(signatures::verify(&main_expr).expect("Main expression verification failed"));
        assert!(signatures::verify(&alice_expr).expect("Alice expression verification failed"));
        assert!(signatures::verify(&bob_expr).expect("Bob expression verification failed"));

        assert_eq!(main_expr.author, main_did);
        assert_eq!(alice_expr.author, alice_did);
        assert_eq!(bob_expr.author, bob_did);

        assert_ne!(main_expr.proof.signature, alice_expr.proof.signature);
        assert_ne!(main_expr.proof.signature, bob_expr.proof.signature);
        assert_ne!(alice_expr.proof.signature, bob_expr.proof.signature);

        let managed = AgentService::managed_agent_dids().unwrap();
        assert!(managed.contains(&alice_did));
        assert!(managed.contains(&bob_did));
        assert!(!managed.contains(&main_did));
    }

    #[test]
    fn test_user_key_isolation() {
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();
        let user1_did = crate::test_utils::create_test_user("user1.isolation@example.com");
        let user2_did = crate::test_utils::create_test_user("user2.isolation@example.com");
        let user1_context = AgentContext::managed(user1_did.clone());
        let user2_context = AgentContext::managed(user2_did.clone());

        assert_ne!(user1_did, user2_did);

        let test_payload = b"isolation test message";
        let user1_signature =
            sign_for_context(test_payload, &user1_context).expect("User 1 signing failed");
        let user2_signature =
            sign_for_context(test_payload, &user2_context).expect("User 2 signing failed");

        assert_ne!(user1_signature, user2_signature);
        let user1_key = signing_key_id_for_context(&user1_context).unwrap();
        assert!(
            signatures::verify_string_signed_by_did(
                &user1_did,
                "isolation",
                &sign_string_hex_for_context("isolation".to_string(), &user1_context).unwrap()
            )
            .unwrap(),
            "{user1_key} signs as {user1_did}"
        );
    }

    #[test]
    fn test_user_did_persistence_across_save_load() {
        ensure_setup();
        let test_user_email = "persistence.test@example.com";
        let test_passphrase = "test_passphrase_123";

        // Create test directory for agent files
        let test_dir = "test_data/ad4m";
        std::fs::create_dir_all(test_dir).expect("Failed to create test directory");

        // Create the user and its agent
        let did_before_save = crate::test_utils::create_test_user(test_user_email);

        // Simulate unlock by storing passphrase
        AgentService::with_mutable_global_instance(|agent_service| {
            agent_service.passphrase = Some(test_passphrase.to_string());
        });

        // Save the agent service (this should persist the wallet with the user key)
        AgentService::with_global_instance(|agent_service| {
            agent_service.save(test_passphrase.to_string());
        });

        // Simulate a restart by loading the agent service
        AgentService::with_mutable_global_instance(|agent_service| {
            agent_service.load();
            agent_service
                .unlock(test_passphrase.to_string())
                .expect("Failed to unlock after load");
        });

        // The key reloads under the DID and still derives it
        let did_after_reload = AgentService::managed_agent_for_email(test_user_email)
            .and_then(|agent| did_document_for_context(&agent))
            .expect("Failed to get DID after reload")
            .id;

        // Verify DIDs are the same
        assert_eq!(
            did_before_save, did_after_reload,
            "User DID should persist across save/load cycles. Before: {}, After: {}",
            did_before_save, did_after_reload
        );
    }

    /// Regression test: generate + save to disk, then clear in-memory state and
    /// verify that `ensure_main_agent_loaded` recovers from disk.
    #[test]
    fn get_agent_recovers_from_disk_after_memory_cleared() {
        ensure_setup();
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");

        let expected_did = {
            let global = AgentService::global_instance();
            let mut lock = global.lock().unwrap();
            *lock = Some(AgentService::new(app_path.clone()));
            let svc = lock.as_mut().unwrap();

            svc.create_new_keys();
            let did = svc
                .agent
                .as_ref()
                .expect("agent must exist after create_new_keys")
                .did
                .clone();

            svc.save("test-passphrase".to_string());

            assert!(
                std::path::Path::new(&format!("{}/ad4m/agent.json", app_path)).exists(),
                "agent.json must exist on disk after save()"
            );

            svc.agent = None;
            did
        };

        AgentService::with_global_instance(|svc| {
            assert!(svc.agent.is_none(), "in-memory agent should be None");
            assert!(svc.is_initialized(), "agent.json must still be on disk");
        });

        AgentService::with_mutable_global_instance(|svc| {
            svc.ensure_main_agent_loaded();
        });

        let recovered = AgentService::with_global_instance(|svc| svc.agent.clone());
        assert!(
            recovered.is_some(),
            "agent must be recovered from disk instead of remaining None"
        );

        let agent = recovered.unwrap();
        assert_eq!(
            agent.did, expected_did,
            "recovered agent must have the same DID as the generated one"
        );
        assert!(
            agent.perspective.is_some(),
            "recovered agent must have a perspective"
        );

        // Restore the global AgentService and re-sync with the wallet's
        // current "main" key. The test above replaced the "main" key via
        // create_new_keys(); re-initialising the agent re-generates the key
        // and syncs the DID, preventing mismatches for subsequent tests.
        setup_agent();
    }

    /// D16: no managed agent gets the name of one of the executor's own keys.
    #[test]
    fn a_user_named_like_an_executor_key_never_gets_that_key() {
        ensure_setup();
        for name in [
            crate::wallet::KEY_NAME_MAIN,
            crate::wallet::KEY_NAME_PLATFORM,
        ] {
            assert!(
                AgentService::create_managed_agent_key(Some(name)).is_err(),
                "{name}"
            );
        }
    }

    /// A wallet that cannot name keys, as a shared wallet: keys sit under the user's email.
    struct EmailNamedWallet(crate::wallet::LocalWallet);
    impl crate::wallet::WalletBackend for EmailNamedWallet {
        fn generate_keypair(&self, name: &str) -> Result<(), AnyError> {
            crate::wallet::WalletBackend::generate_keypair(&self.0, name)
        }
        fn get_secret_key(&self, name: &str) -> Option<Vec<u8>> {
            crate::wallet::WalletBackend::get_secret_key(&self.0, name)
        }
        fn get_public_key(&self, name: &str) -> Option<Vec<u8>> {
            crate::wallet::WalletBackend::get_public_key(&self.0, name)
        }
        fn get_did_document(&self, name: &str) -> Option<did_key::Document> {
            crate::wallet::WalletBackend::get_did_document(&self.0, name)
        }
        fn sign(&self, name: &str, message: &[u8]) -> Option<Vec<u8>> {
            crate::wallet::WalletBackend::sign(&self.0, name, message)
        }
        fn list_key_names(&self) -> Vec<String> {
            crate::wallet::WalletBackend::list_key_names(&self.0)
        }
        fn key_exists(&self, name: &str) -> bool {
            crate::wallet::WalletBackend::key_exists(&self.0, name)
        }
        fn destroy_key(&self, name: &str) -> Result<(), AnyError> {
            crate::wallet::WalletBackend::destroy_key(&self.0, name)
        }
        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
    }

    /// On a wallet that cannot name keys, a managed agent's key is the one under its user's
    /// email, but never one of the executor's own keys: a user row named `main` whose DID is
    /// the main agent's must not resolve to the main key.
    #[test]
    fn on_a_shared_wallet_a_user_named_like_an_executor_key_gets_no_key() {
        use crate::wallet::WalletBackend;
        ensure_setup();
        let _db = crate::test_utils::MultiUserMode::on();
        let wallet = EmailNamedWallet(crate::wallet::LocalWallet::new());
        for name in [crate::wallet::KEY_NAME_MAIN, "shared.user@example.org"] {
            wallet.generate_keypair(name).unwrap();
            let did = wallet.get_did_document(name).unwrap().id;
            crate::db_backend::db_backend()
                .add_user(&did, Some(name), Some("pw"))
                .unwrap();
        }
        let did_of = |name: &str| wallet.get_did_document(name).unwrap().id;

        assert_eq!(
            managed_key_name(&wallet, &did_of("shared.user@example.org")).unwrap(),
            "shared.user@example.org"
        );
        assert!(managed_key_name(&wallet, &did_of(crate::wallet::KEY_NAME_MAIN)).is_err());
    }

    /// An agent file that an older executor wrote holds a legacy keystore. The first
    /// unlock rewrites it in the current format, and it still unlocks afterwards.
    #[test]
    fn unlock_rewrites_a_legacy_keystore_in_the_current_format() {
        ensure_setup();
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");
        let agent_file = format!("{}/ad4m/agent.json", app_path);
        let keystore_on_disk = || -> String {
            let store: serde_json::Value =
                serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
            store["keystore"].as_str().unwrap().to_string()
        };

        {
            let global = AgentService::global_instance();
            let mut lock = global.lock().unwrap();
            *lock = Some(AgentService::new(app_path.clone()));
            let svc = lock.as_mut().unwrap();
            svc.create_new_keys();
            svc.save("migration passphrase".to_string());
        }

        let mut store: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
        store["keystore"] = serde_json::Value::String(crate::wallet::reencrypt_as_legacy(
            &keystore_on_disk(),
            "migration passphrase",
        ));
        std::fs::write(&agent_file, store.to_string()).unwrap();
        assert!(crate::wallet::is_legacy_keystore(&keystore_on_disk()));
        let legacy_file = std::fs::read(&agent_file).unwrap();

        AgentService::with_mutable_global_instance(|svc| {
            svc.load();
            assert!(svc.unlock("wrong passphrase".to_string()).is_err());
            assert!(crate::wallet::is_legacy_keystore(&keystore_on_disk()));
            svc.unlock("migration passphrase".to_string())
                .expect("the legacy keystore unlocks");
        });
        assert!(!crate::wallet::is_legacy_keystore(&keystore_on_disk()));
        assert_eq!(
            std::fs::read(format!("{}.legacy", agent_file)).unwrap(),
            legacy_file,
            "the backup holds the legacy file byte for byte"
        );

        AgentService::with_mutable_global_instance(|svc| {
            svc.load();
            svc.unlock("migration passphrase".to_string())
                .expect("the rewritten keystore unlocks");
        });

        setup_agent();
    }

    /// When the rewrite cannot write (read-only or full disk), unlock still succeeds, the
    /// file keeps its legacy keystore, and the next unlock tries again.
    #[test]
    fn a_failed_keystore_rewrite_does_not_break_unlock() {
        ensure_setup();
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");
        let agent_file = format!("{}/ad4m/agent.json", app_path);

        {
            let global = AgentService::global_instance();
            let mut lock = global.lock().unwrap();
            *lock = Some(AgentService::new(app_path.clone()));
            let svc = lock.as_mut().unwrap();
            svc.create_new_keys();
            svc.save("rewrite passphrase".to_string());
        }
        let mut store: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
        let current = store["keystore"].as_str().unwrap().to_string();
        store["keystore"] = serde_json::Value::String(crate::wallet::reencrypt_as_legacy(
            &current,
            "rewrite passphrase",
        ));
        std::fs::write(&agent_file, store.to_string()).unwrap();

        // A path whose parent is a regular file: no write can succeed there, even as root.
        let blocker = format!("{}/not-a-directory", app_path);
        std::fs::write(&blocker, "").unwrap();

        AgentService::with_mutable_global_instance(|svc| {
            svc.load();
            svc.file = format!("{}/agent.json", blocker);
            svc.unlock("rewrite passphrase".to_string())
                .expect("unlock succeeds although the rewrite fails");
            assert!(svc.legacy_keystore, "the next unlock should try again");
            svc.file = agent_file.clone();
        });
        let on_disk: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
        assert!(crate::wallet::is_legacy_keystore(
            on_disk["keystore"].as_str().unwrap()
        ));

        setup_agent();
    }

    /// The legacy key ignored a trailing space, so `owner ` opens a legacy file written
    /// under `owner`. If that variant is the one that migrates the file, `owner` must still
    /// open it afterwards and yield the same keys.
    #[test]
    fn a_migration_with_a_trailing_space_does_not_lock_out_the_real_passphrase() {
        ensure_setup();
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");
        let agent_file = format!("{}/ad4m/agent.json", app_path);
        let backup_file = format!("{}.legacy", agent_file);
        let owner = "owner passphrase";
        let variant = "owner passphrase ";
        let keystore_on_disk = || -> String {
            let store: serde_json::Value =
                serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
            store["keystore"].as_str().unwrap().to_string()
        };

        {
            let global = AgentService::global_instance();
            let mut lock = global.lock().unwrap();
            *lock = Some(AgentService::new(app_path.clone()));
            let svc = lock.as_mut().unwrap();
            svc.create_new_keys();
            svc.save(owner.to_string());
        }
        let main_key = wallet_backend()
            .get_public_key(crate::wallet::KEY_NAME_MAIN)
            .expect("the main key exists");
        let mut store: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
        store["keystore"] = serde_json::Value::String(crate::wallet::reencrypt_as_legacy(
            &keystore_on_disk(),
            owner,
        ));
        std::fs::write(&agent_file, store.to_string()).unwrap();

        // Each unlock starts from a locked backend, as after a restart.
        let restart_and_unlock = |password: &str| -> Result<(), AnyError> {
            wallet_backend().lock("scratch");
            AgentService::with_mutable_global_instance(|svc| {
                svc.load();
                svc.unlock(password.to_string())
            })
        };

        restart_and_unlock(variant).expect("the legacy key ignores a trailing space");
        assert!(!crate::wallet::is_legacy_keystore(&keystore_on_disk()));

        restart_and_unlock(owner).expect("the real passphrase still opens the migrated file");
        assert_eq!(
            wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN),
            Some(main_key.clone())
        );

        // The file is now bound to the real passphrase; opening it retires the backup.
        restart_and_unlock(owner).expect("the rewritten file opens under the real passphrase");
        assert!(!std::path::Path::new(&backup_file).exists());
        assert_eq!(
            wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN),
            Some(main_key)
        );
        assert!(restart_and_unlock(variant).is_err());

        setup_agent();
    }

    /// An agent file, under a fresh app path, whose keystore an older executor wrote under
    /// `passphrase`. Keep the temp dir alive while the test runs.
    fn legacy_agent_file(passphrase: &str) -> (tempfile::TempDir, String) {
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");
        let agent_file = format!("{}/ad4m/agent.json", app_path);
        {
            let global = AgentService::global_instance();
            let mut lock = global.lock().unwrap();
            *lock = Some(AgentService::new(app_path.clone()));
            let svc = lock.as_mut().unwrap();
            svc.create_new_keys();
            svc.save(passphrase.to_string());
        }
        let mut store: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
        let current = store["keystore"].as_str().unwrap().to_string();
        store["keystore"] =
            serde_json::Value::String(crate::wallet::reencrypt_as_legacy(&current, passphrase));
        std::fs::write(&agent_file, store.to_string()).unwrap();
        (tmp, agent_file)
    }

    /// Unlocks from a locked backend and no stored passphrase, as after a restart.
    fn restart_and_unlock(password: &str) -> Result<(), AnyError> {
        wallet_backend().lock("scratch");
        AgentService::with_mutable_global_instance(|svc| {
            svc.passphrase = None;
            svc.load();
            svc.unlock(password.to_string())
        })
    }

    const OWNER: &str = "owner passphrase";
    /// Opens a legacy file written under `OWNER`: the legacy key ignored a trailing space.
    const VARIANT: &str = "owner passphrase ";

    /// Keys added after a migration under a variant passphrase exist only in the rewritten
    /// file. The real passphrase opens the legacy backup, which lacks them, so the fallback
    /// must refuse and change nothing.
    #[test]
    fn the_legacy_fallback_never_drops_keys_added_after_the_migration() {
        ensure_setup();
        let (_tmp, agent_file) = legacy_agent_file(OWNER);
        restart_and_unlock(VARIANT).expect("the variant opens the legacy file");
        // A new user's key, saved the way `create_user` saves it.
        wallet_backend().generate_keypair("added").unwrap();
        AgentService::with_global_instance(|svc| svc.save(VARIANT.to_string()));
        let migrated = std::fs::read_to_string(&agent_file).unwrap();

        assert!(restart_and_unlock(OWNER).is_err());
        assert_eq!(std::fs::read_to_string(&agent_file).unwrap(), migrated);
        assert!(std::path::Path::new(&format!("{}.legacy", agent_file)).exists());
        assert!(!wallet_backend().is_unlocked());
        assert!(AgentService::with_global_instance(|svc| svc
            .passphrase
            .is_none()));

        restart_and_unlock(VARIANT).expect("the rewritten file opens under its passphrase");
        assert!(wallet_backend().get_public_key("added").is_some());

        setup_agent();
    }

    /// `agent.generate` on a migrated executor replaces the main key under the same name. The
    /// fingerprint covers public keys, so the fallback does not bring the old identity back.
    #[test]
    fn the_legacy_fallback_never_restores_a_replaced_key() {
        ensure_setup();
        let (_tmp, _agent_file) = legacy_agent_file(OWNER);
        restart_and_unlock(VARIANT).expect("the variant opens the legacy file");
        wallet_backend()
            .generate_keypair(crate::wallet::KEY_NAME_MAIN)
            .unwrap();
        let new_main = wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN);
        AgentService::with_global_instance(|svc| svc.save(VARIANT.to_string()));

        assert!(restart_and_unlock(OWNER).is_err());
        restart_and_unlock(VARIANT).expect("the rewritten file opens under its passphrase");
        assert_eq!(
            wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN),
            new_main
        );

        setup_agent();
    }

    /// A save that adds no key, such as a profile update, keeps the fallback open.
    #[test]
    fn a_save_without_new_keys_keeps_the_legacy_fallback_open() {
        ensure_setup();
        let (_tmp, _agent_file) = legacy_agent_file(OWNER);
        restart_and_unlock(VARIANT).expect("the variant opens the legacy file");
        let main_key = wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN);
        AgentService::with_global_instance(|svc| svc.save(VARIANT.to_string()));

        restart_and_unlock(OWNER).expect("the real passphrase still opens the executor");
        assert_eq!(
            wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN),
            main_key
        );

        setup_agent();
    }

    /// A wallet `lock` under another passphrase re-encrypts memory without the agent file
    /// (`agent.lock` refuses such a passphrase, so only a direct backend call can do it),
    /// so the next unlock opens memory, not the file. The backup goes only once the agent
    /// file opens with that passphrase too.
    #[test]
    fn the_backup_goes_only_once_the_agent_file_opens_with_the_passphrase() {
        ensure_setup();
        let (_tmp, agent_file) = legacy_agent_file(OWNER);
        restart_and_unlock(VARIANT).expect("the variant opens the legacy file");
        AgentService::with_mutable_global_instance(|svc| {
            wallet_backend().lock(OWNER);
            svc.unlock(OWNER.to_string())
                .expect("memory opens under the lock passphrase");
        });
        assert!(!std::path::Path::new(&format!("{}.legacy", agent_file)).exists());

        restart_and_unlock(OWNER).expect("the agent file opens with the passphrase in use");

        setup_agent();
    }

    /// `agent.lock` takes the passphrase the executor was unlocked with: another one must
    /// be refused before it can re-encrypt the in-memory keys — after a typing error only
    /// the wrong passphrase would open this executor again. A refused lock changes
    /// nothing: the agent stays unlocked and the agent file is byte-identical.
    #[test]
    fn lock_refuses_a_passphrase_that_is_not_the_one_in_use() {
        ensure_setup();
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");
        let agent_file = format!("{}/ad4m/agent.json", app_path);
        {
            let global = AgentService::global_instance();
            let mut service = global.lock().unwrap();
            *service = Some(AgentService::new(app_path.clone()));
            let svc = service.as_mut().unwrap();
            svc.create_new_keys();
            svc.save("the passphrase".to_string());
            svc.passphrase = Some("the passphrase".to_string());
        }
        let file_before = std::fs::read(&agent_file).unwrap();
        let main_key = wallet_backend()
            .get_public_key(crate::wallet::KEY_NAME_MAIN)
            .unwrap();

        let refused =
            AgentService::with_mutable_global_instance(|svc| svc.lock("a typo of it".to_string()));
        let unlocked = wallet_backend().is_unlocked();
        let key_after = wallet_backend().get_public_key(crate::wallet::KEY_NAME_MAIN);
        let file_after = std::fs::read(&agent_file).ok();
        let passphrase_after = AgentService::with_global_instance(|svc| svc.passphrase.clone());

        // The passphrase in use still locks, and the same one opens the wallet again.
        let locked_and_unlocked = AgentService::with_mutable_global_instance(|svc| {
            svc.lock("the passphrase".to_string())
                .and_then(|_| svc.unlock("the passphrase".to_string()))
        });
        setup_agent();

        let err = refused.expect_err("a passphrase that is not the one in use is refused");
        for passphrase in ["a typo of it", "the passphrase"] {
            assert!(
                !err.to_string().contains(passphrase),
                "the error must not carry a passphrase: {err}"
            );
        }
        assert!(
            unlocked,
            "a refused lock must not re-encrypt the in-memory keys"
        );
        assert_eq!(key_after, Some(main_key));
        assert_eq!(
            file_after.as_deref(),
            Some(file_before.as_slice()),
            "a refused lock must not rewrite the agent file"
        );
        assert_eq!(passphrase_after, Some("the passphrase".to_string()));
        locked_and_unlocked.expect("the passphrase in use still locks and unlocks");
    }

    /// The wallet can be unlocked while the executor never saw its passphrase — a shared
    /// wallet (always unlocked; its `lock` locks nothing here) or keys made outside
    /// `unlock`/`generate`, as tests do. There is nothing to check the call's passphrase
    /// against, so the lock is refused rather than re-encrypting memory under a
    /// passphrase nobody recorded.
    #[test]
    fn lock_without_a_recorded_passphrase_is_refused() {
        ensure_setup();
        AgentService::with_mutable_global_instance(|svc| svc.passphrase = None);
        assert!(wallet_backend().is_unlocked());

        AgentService::with_mutable_global_instance(|svc| svc.lock("any passphrase".to_string()))
            .expect_err("an unverifiable passphrase is refused");
        let unlocked = wallet_backend().is_unlocked();
        setup_agent();

        assert!(unlocked, "an unverifiable lock must leave the keys usable");
    }

    /// A lock on an already locked wallet keeps its present result: a no-op.
    #[test]
    fn lock_on_a_locked_wallet_stays_a_no_op() {
        ensure_setup();
        AgentService::with_mutable_global_instance(|svc| svc.passphrase = None);
        wallet_backend().lock("scratch");
        assert!(!wallet_backend().is_unlocked());

        AgentService::with_mutable_global_instance(|svc| svc.lock("any passphrase".to_string()))
            .expect("locking a locked wallet changes nothing");

        assert!(!wallet_backend().is_unlocked());
        assert!(AgentService::with_global_instance(|svc| svc
            .passphrase
            .is_none()));
        setup_agent();
    }

    /// On an unlocked executor, a failed unlock never falls back: the backup's keys would
    /// replace a key in memory that the executor has not saved yet.
    #[test]
    fn an_unlocked_node_never_falls_back_to_the_legacy_backup() {
        ensure_setup();
        let (_tmp, _agent_file) = legacy_agent_file(OWNER);
        restart_and_unlock(VARIANT).expect("the variant opens the legacy file");
        wallet_backend().generate_keypair("not-saved-yet").unwrap();

        let result =
            AgentService::with_mutable_global_instance(|svc| svc.unlock(OWNER.to_string()));
        assert!(result.is_err());
        assert!(wallet_backend().get_public_key("not-saved-yet").is_some());

        setup_agent();
    }

    /// A save replaces the agent file through a temp file; the replacement keeps the mode
    /// an operator set on the original.
    #[cfg(unix)]
    #[test]
    fn save_keeps_the_agent_file_mode() {
        use std::os::unix::fs::PermissionsExt;
        ensure_setup();
        let tmp = tempfile::tempdir().expect("create temp dir");
        let app_path = tmp.path().to_str().unwrap().to_string();
        std::fs::create_dir_all(format!("{}/ad4m", app_path)).expect("create ad4m dir");
        let agent_file = format!("{}/ad4m/agent.json", app_path);

        {
            let global = AgentService::global_instance();
            let mut lock = global.lock().unwrap();
            *lock = Some(AgentService::new(app_path.clone()));
            let svc = lock.as_mut().unwrap();
            svc.create_new_keys();
            svc.save("mode passphrase".to_string());
            std::fs::set_permissions(&agent_file, std::fs::Permissions::from_mode(0o640)).unwrap();
            svc.save("mode passphrase".to_string());
        }
        let mode = std::fs::metadata(&agent_file).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o640);

        setup_agent();
    }

    /// A legacy agent file under `OWNER` whose DID document carries the main key's private
    /// keys, as every agent file written before #1229 does. Returns the temp dir, the
    /// file, the private-key values and the legacy keystore string.
    fn leaking_legacy_agent_file() -> (tempfile::TempDir, String, Vec<String>, String) {
        let (tmp, agent_file) = legacy_agent_file(OWNER);
        let backend = wallet_backend();
        let public = backend
            .get_public_key(crate::wallet::KEY_NAME_MAIN)
            .unwrap();
        let secret = backend
            .get_secret_key(crate::wallet::KEY_NAME_MAIN)
            .unwrap();
        let secrets = crate::test_utils::private_key_values(&public, &secret);
        let leaking_document = {
            use did_key::DIDCore;
            let keypair =
                did_key::from_existing_key::<did_key::Ed25519KeyPair>(&public, Some(&secret));
            serde_json::to_string(&keypair.get_did_document(did_key::CONFIG_LD_PRIVATE)).unwrap()
        };
        let mut store: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&agent_file).unwrap()).unwrap();
        store["didDocument"] = json!(leaking_document);
        std::fs::write(&agent_file, store.to_string()).unwrap();
        let legacy_keystore = store["keystore"].as_str().unwrap().to_string();
        (tmp, agent_file, secrets, legacy_keystore)
    }

    fn stored(file: &str) -> (String, serde_json::Value) {
        let raw = std::fs::read_to_string(file).unwrap();
        let value = serde_json::from_str(&raw).unwrap();
        (raw, value)
    }

    /// #1229 and #1163 in one start: a file with both a leaking document and a legacy
    /// keystore. `load()` strips the document first, keeping the legacy keystore verbatim;
    /// the unlock then backs up the already-clean file and migrates the keystore. Neither
    /// file ends up with a private key, and the migrated file still unlocks.
    #[test]
    fn a_leaking_legacy_file_is_stripped_on_load_and_then_migrated_on_unlock() {
        ensure_setup();
        let (_tmp, agent_file, secrets, legacy_keystore) = leaking_legacy_agent_file();
        let backup_file = format!("{}.legacy", agent_file);

        wallet_backend().lock("scratch");
        let after_load = AgentService::with_mutable_global_instance(|svc| {
            svc.passphrase = None;
            svc.load();
            stored(&agent_file)
        });
        restart_and_unlock(OWNER).expect("the stripped legacy file unlocks");
        let migrated = stored(&agent_file);
        let backup = stored(&backup_file);
        let reopened = restart_and_unlock(OWNER);
        setup_agent();

        crate::test_utils::assert_no_private_keys(&after_load.0, &secrets, "agent.json after load");
        assert_eq!(
            after_load.1["keystore"],
            json!(legacy_keystore),
            "the strip must keep the legacy keystore verbatim"
        );
        crate::test_utils::assert_no_private_keys(
            &migrated.0,
            &secrets,
            "agent.json after migration",
        );
        assert!(!crate::wallet::is_legacy_keystore(
            migrated.1["keystore"].as_str().unwrap()
        ));
        crate::test_utils::assert_no_private_keys(&backup.0, &secrets, "the legacy backup");
        assert_eq!(
            backup.0, after_load.0,
            "the backup holds the stripped legacy file byte for byte"
        );
        reopened.expect("the migrated file unlocks");
    }

    /// An executor that ran #1163 before #1229 copied its leaking agent file to the legacy
    /// backup. `load()` cleans the backup too, keeping its keystore verbatim.
    #[test]
    fn load_strips_private_keys_from_an_existing_legacy_backup() {
        ensure_setup();
        let (_tmp, agent_file, secrets, legacy_keystore) = leaking_legacy_agent_file();
        let backup_file = format!("{}.legacy", agent_file);
        std::fs::copy(&agent_file, &backup_file).unwrap();

        wallet_backend().lock("scratch");
        AgentService::with_mutable_global_instance(|svc| {
            svc.passphrase = None;
            svc.load();
        });
        let backup = stored(&backup_file);
        let unlocked = restart_and_unlock(OWNER);
        setup_agent();

        crate::test_utils::assert_no_private_keys(
            &backup.0,
            &secrets,
            "the legacy backup after load",
        );
        assert_eq!(
            backup.1["keystore"],
            json!(legacy_keystore),
            "the strip must keep the backup's keystore verbatim"
        );
        unlocked.expect("the executor still unlocks");
    }
}

#[cfg(test)]
mod agent_context_tests {
    use super::{capabilities, AgentContext};
    use crate::agent::session::{AuthError, Session};
    use crate::test_utils::{expired_user_token, setup_agent, setup_wallet, MultiUserMode};

    const ADMIN: &str = "the-admin-credential";

    fn setup() {
        setup_wallet();
        setup_agent();
    }

    /// The agent a caller presenting `token` acts as, on an executor with an admin credential.
    fn acts_as(token: &str) -> Result<AgentContext, AuthError> {
        let admin = Some(crate::secret::Secret::from(ADMIN));
        Session::open(token, &admin, capabilities::ListenerReach::Network).map(|s| s.acts_as())
    }

    /// A login of `email`, whose agent gets a key and a `users` row first: a login's grant
    /// names its DID.
    fn login(email: &str) -> String {
        crate::test_utils::create_test_user(email);
        crate::user_management::generate_user_jwt(email, "test").unwrap()
    }

    // A token that no longer decoded used to act as the main agent.
    #[test]
    fn an_expired_user_token_acts_as_nobody() {
        setup();
        let _multi_user = MultiUserMode::on();
        let token = expired_user_token("expired@example.org");
        assert!(acts_as(&token).is_err());
    }

    #[test]
    fn an_unreadable_token_acts_as_nobody() {
        setup();
        let _multi_user = MultiUserMode::on();
        assert!(acts_as("not-a-jwt").is_err());
    }

    #[test]
    fn a_user_token_acts_as_its_user() {
        setup();
        let _multi_user = MultiUserMode::on();
        let did = crate::test_utils::create_test_user("alice@example.org");
        let context = acts_as(&login("alice@example.org")).unwrap();
        assert!(!context.is_main_agent());
        assert_eq!(context, AgentContext::managed(did));
    }

    #[test]
    fn the_admin_credential_and_the_empty_token_act_as_the_main_agent() {
        setup();
        let _multi_user = MultiUserMode::on();
        assert!(acts_as(ADMIN).unwrap().is_main_agent());
        assert!(acts_as("").unwrap().is_main_agent());
    }

    // A user token used to act as the main agent once multi-user mode read as off
    // (switched off, or a failed read of the setting).
    #[test]
    fn a_user_token_acts_as_its_user_when_multi_user_mode_is_off() {
        setup();
        let _ = crate::db::Ad4mDb::init_global_instance(":memory:");
        let did = crate::test_utils::create_test_user("alice@example.org");
        let context = acts_as(&login("alice@example.org")).unwrap();
        assert!(!context.is_main_agent());
        assert_eq!(context, AgentContext::managed(did));
    }

    #[test]
    fn a_revoked_token_acts_as_nobody() {
        setup();
        let token = login("revoked@example.org");
        assert!(acts_as(&token).is_ok());
        let grants = super::grants::Grants::global();
        grants.revoke(&grants.find(&token)).unwrap();
        assert_eq!(acts_as(&token).unwrap_err(), AuthError::Revoked);
    }

    #[test]
    fn only_the_agent_without_a_user_is_the_main_agent() {
        let managed = AgentContext::managed("did:key:z6MkManaged".to_string());
        assert!(!managed.is_main_agent());
        assert_eq!(managed.managed_did(), Some("did:key:z6MkManaged"));
        let main = AgentContext::main_agent();
        assert!(main.is_main_agent());
        assert_eq!(main.managed_did(), None);
        assert_eq!(
            main.wallet_key_name().unwrap(),
            crate::wallet::KEY_NAME_MAIN
        );
    }
}
