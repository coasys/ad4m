use std::sync::Arc;

use crate::agent::AgentService;
use crate::config::{set_global_config, Ad4mConfig};
use crate::wallet::{try_init_wallet_backend, LocalWallet, WalletBackend};

/// The languages directory for tests that write bundles: a temp dir, set the
/// first time a test asks for it. The languages directory is process-wide and
/// can be set only once, so every such test shares this one; bundles live
/// under their own address, so they do not collide. Panics if something set
/// the directory elsewhere first, rather than writing under the home directory.
pub fn test_languages_directory() -> std::path::PathBuf {
    static DIR: std::sync::OnceLock<tempfile::TempDir> = std::sync::OnceLock::new();
    let dir = DIR.get_or_init(|| {
        let dir = tempfile::tempdir().unwrap();
        crate::utils::set_languages_directory(dir.path().to_str().unwrap());
        dir
    });
    let languages = crate::utils::languages_directory();
    assert!(
        languages.starts_with(dir.path()),
        "the languages directory was set before this test, to {:?}",
        languages
    );
    languages
}

pub fn setup_wallet() {
    let local = Arc::new(LocalWallet::new());
    local.generate_keypair("main").expect("generate main key");
    // Try to init; if already initialised (from a prior test), just ensure
    // the key exists. OnceCell prevents double-init panics.
    let _ = try_init_wallet_backend(local as Arc<dyn WalletBackend>);
}

/// The private keys of the Ed25519 keypair `public`/`secret`, in the form a DID
/// document built with secrets carries them: base58 for the signing key and
/// for the derived X25519 key-agreement key. These are the values #1229 leaked;
/// a test that finds none of them in a reply proves the reply holds no secret,
/// whatever field name it might travel under.
pub fn private_key_values(public: &[u8], secret: &[u8]) -> Vec<String> {
    use did_key::{DIDCore, Ed25519KeyPair, KeyFormat};
    let document = did_key::from_existing_key::<Ed25519KeyPair>(public, Some(secret))
        .get_did_document(did_key::CONFIG_LD_PRIVATE);
    let values: Vec<String> = document
        .verification_method
        .into_iter()
        .filter_map(|method| match method.private_key {
            Some(KeyFormat::Base58(value)) => Some(value),
            _ => None,
        })
        .collect();
    assert_eq!(
        values.len(),
        2,
        "expected the signing key and the key-agreement key; without them the check is vacuous"
    );
    values
}

/// `private_key_values` for a key held by the global wallet backend.
pub fn wallet_private_key_values(key_name: &str) -> Vec<String> {
    let backend = crate::wallet::wallet_backend();
    let public = backend.get_public_key(key_name).expect("public key");
    let secret = backend.get_secret_key(key_name).expect("secret key");
    private_key_values(&public, &secret)
}

/// Fails if `serialized` — a reply, an event payload, a file — carries a
/// private key: either a `privateKey…` member or one of the `secrets` values.
/// A document can be nested as a JSON string (multi-user status does that),
/// which is why this checks the text rather than walking the JSON.
pub fn assert_no_private_keys(serialized: &str, secrets: &[String], what: &str) {
    assert!(
        !serialized.contains("privateKey"),
        "{what} carries a privateKey member: {serialized}"
    );
    for secret in secrets {
        assert!(
            !serialized.contains(secret.as_str()),
            "{what} carries a private key value"
        );
    }
}

/// Starts the V8 platform once for the whole test process, with the flags `lib.rs` uses.
/// V8 freezes its flags when the platform starts, and setting a flag after that aborts the
/// process, so every test that runs V8 calls this before anything else can start it.
pub fn init_v8_platform() {
    static V8_PLATFORM: std::sync::Once = std::sync::Once::new();
    V8_PLATFORM.call_once(|| {
        deno_core::v8::V8::set_flags_from_string("--max-opt=0");
        deno_core::JsRuntime::init_platform(None);
    });
}

/// The app-data path `setup_agent` gives the global AgentService: one temp dir
/// per test process. The AgentService writes its agent file and user profile
/// directories under it, and nextest runs every test in its own process with
/// the crate directory as the working directory, so a fixed relative path had
/// every process racing on the same `./test_data/ad4m` files — a keystore one
/// test wrote was another's `is_initialized`/`load`. A `cargo test` run shares
/// the dir across a process's tests, as the relative path did.
fn test_data_dir() -> String {
    static DIR: std::sync::OnceLock<tempfile::TempDir> = std::sync::OnceLock::new();
    let dir = DIR.get_or_init(|| {
        let dir = tempfile::tempdir().expect("the per-process test data dir");
        std::fs::create_dir_all(dir.path().join("ad4m")).expect("the ad4m subdirectory");
        dir
    });
    dir.path().to_string_lossy().into_owned()
}

pub fn setup_agent() {
    // create_new_keys() reads the global config for signing_key_name().
    // Ensure a default config exists so it does not panic.
    set_global_config(Ad4mConfig::default());

    AgentService::init_global_instance(test_data_dir());
    AgentService::global_instance()
        .lock()
        .expect("couldn't get lock on AgentService")
        .as_mut()
        .expect("Must be some because was initalized above")
        .create_new_keys();
    // Minting a token stores its grant.
    ensure_test_db();
}

/// Turns multi-user mode on, on a fresh in-memory database, and off again when dropped,
/// even if the test panics.
pub struct MultiUserMode;

impl MultiUserMode {
    pub fn on() -> Self {
        let _ = crate::db::Ad4mDb::init_global_instance(":memory:");
        crate::db::Ad4mDb::with_global_instance(|db| db.set_multi_user_enabled(true)).unwrap();
        MultiUserMode
    }
}

impl Drop for MultiUserMode {
    fn drop(&mut self) {
        let _ = crate::db::Ad4mDb::with_global_instance(|db| db.set_multi_user_enabled(false));
    }
}

/// A new managed user with a unique email (see [`create_test_user`]). Returns the email.
/// Needs `setup_wallet()` and `setup_agent()` first.
pub fn managed_user(name: &str) -> String {
    let email = format!("{name}-{}@example.org", uuid::Uuid::new_v4().simple());
    create_test_user(&email);
    email
}

/// A user `email` with a managed agent, as a tenant that joined with a managed agent has one: a key in the global
/// wallet named by the agent's DID, and a `users` row naming that DID. Returns the DID. Opens
/// an in-memory database if none is open. Needs `setup_wallet()` first.
pub fn create_test_user(email: &str) -> String {
    if crate::db::Ad4mDb::global_instance()
        .lock()
        .expect("db lock")
        .is_none()
    {
        crate::db::Ad4mDb::init_global_instance(":memory:").expect("in-memory db");
    }
    if let Ok(user) = crate::db::Ad4mDb::with_global_instance(|db| db.get_user(email)) {
        let key = crate::wallet::wallet_backend().get_did_document(&user.did);
        if key.is_some_and(|doc| doc.id == user.did) {
            return user.did;
        }
    }
    let did = AgentService::create_managed_agent_key(Some(email)).expect("managed agent key");
    crate::db::Ad4mDb::with_global_instance(|db| {
        // `add_user_prehashed` keeps a row whose email exists: point it at the new agent.
        db.add_user_prehashed(&did, Some(email), Some("test-hash"))?;
        db.set_user_did(email, &did)
    })
    .expect("users row");
    did
}

/// A user token for `email`, whose `users` row names an agent no wallet key derives: the token
/// is valid, and no session can act as its agent. Needs `setup_wallet()` and `setup_agent()`.
pub fn keyless_user_token(email: &str) -> String {
    if crate::db::Ad4mDb::global_instance()
        .lock()
        .expect("db lock")
        .is_none()
    {
        crate::db::Ad4mDb::init_global_instance(":memory:").expect("in-memory db");
    }
    let keyless_did = format!("did:key:z6MkKeyless{}", email.replace(['@', '.'], ""));
    crate::db::Ad4mDb::with_global_instance(|db| {
        db.add_user_prehashed(&keyless_did, Some(email), Some("test-hash"))?;
        db.set_user_did(email, &keyless_did)
    })
    .expect("users row");
    crate::user_management::generate_user_jwt(email, "test").unwrap()
}

/// A user token the executor signed, with its expiry one hour in the past.
/// Needs `setup_wallet()` and `setup_agent()` first.
/// Creates the user if it does not exist.
pub fn expired_user_token(email: &str) -> String {
    create_test_user(email);
    let valid = crate::user_management::generate_user_jwt(email, "test").unwrap();
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_secs();
    resigned_token(&valid, |claims| {
        claims["exp"] = serde_json::json!(now - 3600)
    })
}

/// `token`, a JWT the executor signed, with its claims changed by `edit` and signed again
/// with the executor's key: a token of a shape the executor no longer mints, such as one
/// from before agents were keyed by DID. Needs `setup_wallet()` and `setup_agent()` first.
pub fn resigned_token(token: &str, edit: impl FnOnce(&mut serde_json::Value)) -> String {
    use base64::Engine;
    let payload = token.split('.').nth(1).unwrap();
    let mut claims: serde_json::Value = serde_json::from_slice(
        &base64::engine::general_purpose::URL_SAFE_NO_PAD
            .decode(payload)
            .unwrap(),
    )
    .unwrap();
    edit(&mut claims);
    let secret = crate::wallet::wallet_backend()
        .get_secret_key(&crate::agent::capabilities::signing_key_name())
        .expect("the test wallet holds the signing key");
    jsonwebtoken::encode(
        &jsonwebtoken::Header::default(),
        &claims,
        &jsonwebtoken::EncodingKey::from_secret(&secret),
    )
    .unwrap()
}

/// Tests that set or clear the one global operator record (or a binding of the shared
/// main agent in `identity_agents`) serialize on this, held for the whole test: another
/// test's clear cannot fail this one's login mid-flight. `identity::key_login`'s worlds
/// hold it; the pattern is `identity::rekey`'s `REKEY`.
pub static OPERATOR_RECORD: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// Opens an in-memory database for the grants when no test has opened one. Tests that mint
/// tokens call this: a token works only while the database holds its grant.
pub fn ensure_test_db() {
    let db = crate::db::Ad4mDb::global_instance();
    let mut db = db.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
    if db.is_none() {
        *db = Some(crate::db::Ad4mDb::new(":memory:").expect("an in-memory database"));
    }
}

/// Closes the global database (takes it out of its slot) and puts it back when dropped, even
/// if the test panics: every domain method then returns the "database is not open" error, as
/// it does before the database opens. Opens an in-memory database first when none is open.
pub struct DbClosed(Option<crate::db::Ad4mDb>);

impl DbClosed {
    pub fn now() -> Self {
        ensure_test_db();
        let db = crate::db::Ad4mDb::global_instance();
        let mut db = db.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        DbClosed(db.take())
    }
}

impl Drop for DbClosed {
    fn drop(&mut self) {
        let db = crate::db::Ad4mDb::global_instance();
        let mut db = db.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        if db.is_none() {
            *db = self.0.take();
        }
    }
}

/// A token for the app `auth`, with its grant: on the managed agent of `auth.user_email`, or
/// on the main agent. Valid for an hour. Needs `setup_wallet()` and `setup_agent()` first.
pub fn granted_token(auth: crate::agent::capabilities::AuthInfo) -> String {
    ensure_test_db();
    let agent = match &auth.user_email {
        Some(email) => crate::agent::AgentContext::managed(create_test_user(email)),
        None => crate::agent::AgentContext::main_agent(),
    };
    let request_id = format!("test-{}", uuid::Uuid::new_v4());
    crate::agent::grants::mint(agent, auth, Some(request_id), 3600, None)
        .expect("the test wallet signs and the test database stores the grant")
        .0
}
