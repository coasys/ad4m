//! Shared user management functions for MCP and REST auth flows.
//!
//! Extracted to avoid code duplication between MCP tools and REST handlers.

use crate::agent::capabilities::{
    get_user_default_capabilities, AuthInfo, DEFAULT_TOKEN_VALID_PERIOD,
};
use crate::agent::{AgentContext, AgentService};
use crate::db::Ad4mDb;
use crate::wallet::wallet_backend;

/// Whether the wallet holds its keys right now.
///
/// False after every restart until the admin calls `unlockAgent`. Read this when a
/// caller needs to *describe* the executor's state rather than refuse an operation —
/// `auth_status` uses it so a locked node does not present as an unauthenticated one.
pub fn executor_is_unlocked() -> bool {
    wallet_backend().is_unlocked()
}

/// Returns `Err` with an operator-facing message when the executor wallet is locked.
///
/// After a restart, in-memory keys are gone until the admin calls `unlockAgent`. Any
/// call to `AgentService::user_exists` before that point returns `false`, which would
/// otherwise surface as "User key not found" — indistinguishable from a deleted account.
/// Calling this guard first gives callers a clear, actionable message.
pub(crate) fn check_executor_unlocked() -> Result<(), String> {
    if !executor_is_unlocked() {
        return Err(
            "Executor is locked: its admin has not unlocked the agent yet (keys are held in \
             memory only, so this happens after every restart). Ask the executor operator to \
             call unlockAgent, then retry."
                .to_string(),
        );
    }
    Ok(())
}

/// Check if multi-user mode is enabled.
pub fn is_multi_user_enabled() -> bool {
    crate::db_backend::db_backend()
        .get_multi_user_enabled()
        .unwrap_or(false)
}

/// Applies `Ad4mConfig::enable_multi_user` at start: `Some` sets the mode in the database
/// (as `setMultiUserEnabled` does; users stay in it), `None` keeps what an earlier run left.
pub fn apply_multi_user_flag(enable_multi_user: Option<bool>) -> Result<(), String> {
    if let Some(enabled) = enable_multi_user {
        log::info!("Setting multi-user mode to {enabled}...");
        crate::db_backend::db_backend()
            .set_multi_user_enabled(enabled)
            .map_err(|e| format!("Failed to set multi-user mode: {}", e))?;
    }
    Ok(())
}

/// Create a verification code for the given email and type ("signup" or "login").
pub fn create_verification_code(email: &str, verification_type: &str) -> Result<String, String> {
    crate::db_backend::db_backend()
        .create_verification_code(email, verification_type)
        .map_err(|e| format!("Failed to create verification code: {}", e))
}

/// Verify a code for the given email and type.
pub fn verify_code(email: &str, code: &str, verification_type: &str) -> Result<bool, String> {
    crate::db_backend::db_backend()
        .verify_code(email, code, verification_type)
        .map_err(|e| format!("Verification failed: {}", e))
}

/// Send a verification email. Handles SMTP config and test mode.
pub async fn send_verification_email(
    email: &str,
    code: &str,
    verification_type: &str,
    app_name: Option<&str>,
) -> Result<(), String> {
    let smtp_config_opt = crate::config::SMTP_CONFIG
        .lock()
        .ok()
        .and_then(|cfg| cfg.clone())
        .filter(|config| config.enabled);
    let test_mode = crate::email_service::EMAIL_TEST_MODE
        .lock()
        .ok()
        .map(|mode| *mode)
        .unwrap_or(false);

    if test_mode || smtp_config_opt.is_some() {
        let smtp_config = if test_mode && smtp_config_opt.is_none() {
            crate::config::SmtpConfig {
                enabled: true,
                host: "test.localhost".to_string(),
                port: 587,
                username: "test".to_string(),
                password: "test".to_string(),
                from_address: "test@localhost".to_string(),
            }
        } else {
            smtp_config_opt.unwrap()
        };
        let email_service = crate::email_service::EmailService::new(smtp_config);
        email_service
            .send_verification_email(email, code, verification_type, app_name, None)
            .await
            .map_err(|e| format!("Failed to send verification email: {}", e))?;
    }

    Ok(())
}

/// Create a new user: create its managed agent's key, save the wallet, add the user to the DB.
/// Returns the agent's DID.
pub fn create_user(email: &str, password: &str) -> Result<String, String> {
    let (_, prepared) = prepare_local_user(email, password)?;
    let (did, shared) = create_local_user(prepared, &mut |_| Ok(None))?;
    publish_user(email, &did, shared);
    Ok(did)
}

/// The password hash of a user made by [`create_local_user`], for [`publish_user`].
pub struct NewUserRecord {
    password_hash: String,
}

/// What [`prepare_local_user`] made for [`create_local_user`]: the agent's key, named by its DID,
/// and the password hash.
pub struct PreparedUser {
    email: String,
    did: String,
    password_hash: String,
}

/// The slow part of a sign-up, which needs no slot: the checks that the email is free, the
/// agent's key, the saved wallet and the password hash. Answers the agent's DID and what
/// [`create_local_user`] writes.
pub fn prepare_local_user(email: &str, password: &str) -> Result<(String, PreparedUser), String> {
    check_executor_unlocked()?;

    // Check if user already exists (local DB or shared DB) before creating a key: a key made
    // for an email that is taken would be an orphan in the wallet.
    let user_exists = crate::db_backend::db_backend().get_user(email).is_ok();
    if user_exists {
        return Err("User already exists".to_string());
    }

    // Also check shared DB to prevent duplicates across executors.
    // Use a fixed namespace ("shared:platform") so all executors share one user table,
    // regardless of each executor's individual agent DID.
    let config = crate::config::get_global_config();
    if config.db_backend.as_deref() == Some("shared") {
        let backend = crate::db_backend::db_backend();
        if let Ok(Some(_)) = backend.get(SHARED_NAMESPACE, SHARED_EMAIL_INDEX, email) {
            return Err("User already exists".to_string());
        }
    }

    // The agent's key, named by its DID
    let did = AgentService::create_managed_agent_key(Some(email))
        .map_err(|e| format!("Failed to create user key: {}", e))?;
    // A wallet that names keys by email hands out the key of that name if it exists: one that
    // an account here holds (adopted from the shared database meanwhile) is not a new one.
    if crate::db_backend::db_backend()
        .get_user_by_did(&did)
        .map_err(|e| e.to_string())?
        .is_some()
    {
        return Err("User already exists".to_string());
    }

    // Save wallet
    AgentService::with_global_instance(|s| {
        if let Some(p) = &s.passphrase {
            s.save(p.clone());
        }
    });

    // Hash password once — use the same hash for both local and shared DB
    let password_hash =
        Ad4mDb::hash_password(password).map_err(|e| format!("Failed to hash password: {}", e))?;

    Ok((
        did.clone(),
        PreparedUser {
            email: email.to_string(),
            did,
            password_hash,
        },
    ))
}

/// [`create_user`] after [`prepare_local_user`], without its records in the shared database: the
/// local user row. `record` runs with the agent's DID before the user row, the login, is
/// written: a `record` that fails leaves no account anyone can
/// sign in to. A tenant record it answers is written in the same transaction as the login, so a
/// stop between the two leaves neither. The caller publishes the shared records (`publish_user`)
/// once whatever else must be written with the user is.
pub fn create_local_user(
    prepared: PreparedUser,
    record: &mut dyn FnMut(&str) -> Result<Option<crate::db::TenantRow>, String>,
) -> Result<(String, NewUserRecord), String> {
    let PreparedUser {
        email,
        did,
        password_hash,
    } = prepared;
    let tenant = record(&did)?;

    // Add user to local DB: the login, written last
    let db = crate::db_backend::db_backend();
    match tenant {
        Some(tenant) => db
            .add_user_with_tenant(&tenant, &did, &email, &password_hash)
            .map_err(|e| e.to_string())
            .and_then(|written| match written {
                crate::db::TenantInsert::Inserted => Ok(()),
                crate::db::TenantInsert::LiveExists => {
                    Err("The account already has a tenant record".to_string())
                }
            }),
        None => db
            .add_user_prehashed(&did, Some(&email), Some(&password_hash))
            .map_err(|e| e.to_string()),
    }
    .map_err(|e| format!("Failed to add user: {}", e))?;

    Ok((did, NewUserRecord { password_hash }))
}

/// Stores the user in the shared database for cross-executor access.
pub fn publish_user(email: &str, did: &str, record: NewUserRecord) {
    let config = crate::config::get_global_config();
    if config.db_backend.as_deref() == Some("shared") {
        let backend = crate::db_backend::db_backend();
        let user_data = serde_json::json!({
            "email": email,
            "did": did,
            "password_hash": &record.password_hash,
        });
        if let Err(e) = backend.upsert(SHARED_NAMESPACE, SHARED_USERS, did, user_data) {
            log::warn!("Failed to sync user to shared DB: {}", e);
        } else if let Err(e) = backend.upsert(
            SHARED_NAMESPACE,
            SHARED_EMAIL_INDEX,
            email,
            serde_json::json!({ "did": did }),
        ) {
            log::warn!("Failed to index the user's email in the shared DB: {}", e);
        }
    }
}

/// A token for the user `email` with the default user capabilities, for the app `app_name`,
/// and its grant: a login is an auto-approved grant on the user's managed agent, which the
/// user lists and revokes like any other (`agent.getApps`, `agent.revokeToken`).
pub fn generate_user_jwt(email: &str, app_name: &str) -> Result<String, String> {
    let auth_info = AuthInfo {
        app_name: app_name.to_string(),
        app_desc: format!("{} user session", app_name),
        app_domain: Some("mcp".to_string()),
        app_url: Some("https://ad4m.dev/mcp".to_string()),
        app_icon_path: None,
        capabilities: Some(get_user_default_capabilities()),
        user_email: Some(email.to_string()),
    };

    // The login names the user by email; the grant and the token's `sub` name the agent's DID.
    let did = crate::agent::AgentService::did_for_email(email)
        .map_err(|e| format!("Failed to generate token: {}", e))?;
    crate::agent::grants::mint(
        AgentContext::managed(did),
        auth_info,
        None,
        DEFAULT_TOKEN_VALID_PERIOD,
        None,
    )
    .map(|(token, _)| token)
    .map_err(|e| format!("Failed to generate token: {}", e))
}

/// Verify user credentials (email + password). Returns Ok(()) on success.
/// Falls back to shared DB when the user record only exists on another executor.
pub fn verify_credentials(email: &str, password: &str) -> Result<(), String> {
    check_executor_unlocked()?;

    // Try local DB first
    let local_result = crate::db_backend::db_backend().verify_user_password(email, password);

    match local_result {
        Ok(true) => {
            // Local verification succeeded
            if AgentService::managed_agent_for_email(email).is_err() {
                return Err("User key not found on executor".to_string());
            }
            return Ok(());
        }
        Ok(false) => {
            // Password wrong (user found locally but password doesn't match)
            return Err("Invalid credentials".to_string());
        }
        Err(_) => {
            // User not found in local DB — try shared DB fallback
        }
    }

    // Shared DB fallback: user was created on another executor
    let Some(user_data) = shared_user_record(email)? else {
        return Err("Invalid credentials".to_string());
    };

    // Extract password_hash from shared record and verify
    let stored_hash = user_data
        .get("password_hash")
        .and_then(|h| h.as_str())
        .ok_or_else(|| "Invalid credentials".to_string())?;

    let pw_ok = Ad4mDb::verify_password(password, stored_hash)
        .map_err(|e| format!("Password verification failed: {}", e))?;
    if !pw_ok {
        return Err("Invalid credentials".to_string());
    }

    // Import user to local DB for future logins, then check its agent's key is reachable.
    import_user_from_shared_db(email).map_err(|e| e.to_string())?;
    if AgentService::managed_agent_for_email(email).is_err() {
        return Err("User key not found on executor".to_string());
    }

    Ok(())
}

/// One namespace for every executor of a shared database, whatever its own agent DID.
const SHARED_NAMESPACE: &str = "shared:platform";
/// The shared account records, keyed by the managed agent's DID.
const SHARED_USERS: &str = "users";
/// The shared email index: email -> `{ "did": ... }`, for the accounts that have an email.
const SHARED_EMAIL_INDEX: &str = "user_emails";

/// The record of the user `email` in the shared database, on an executor that has one: the
/// account record the email index points to.
fn shared_user_record(email: &str) -> Result<Option<serde_json::Value>, String> {
    let config = crate::config::get_global_config();
    if config.db_backend.as_deref() != Some("shared") {
        return Ok(None);
    }
    let backend = crate::db_backend::db_backend();
    let lookup = |e: anyhow::Error| format!("Shared DB lookup failed: {}", e);
    let Some(index) = backend
        .get(SHARED_NAMESPACE, SHARED_EMAIL_INDEX, email)
        .map_err(lookup)?
    else {
        return Ok(None);
    };
    let Some(did) = index.get("did").and_then(|d| d.as_str()) else {
        return Ok(None);
    };
    backend
        .get(SHARED_NAMESPACE, SHARED_USERS, did)
        .map_err(lookup)
}

/// The DID of the user `email` in the shared database, read without adopting the user: for
/// lookups on behalf of callers who may not write, such as an anonymous capability request.
/// `None` without a shared database or a record there. The user is adopted later, on login
/// ([`import_user_from_shared_db`]).
pub fn shared_did_for_email(email: &str) -> Option<String> {
    let record = shared_user_record(email).unwrap_or_else(|e| {
        log::warn!("{e}");
        None
    });
    shared_record_did(email, record.as_ref())
}

/// The DID that the shared `record` of `email` names, if adopting it would act as that DID:
/// `None` without a record or a DID, or when a local user of another email owns the DID
/// ([`adopt_shared_user`] refuses such a record). Reads only.
fn shared_record_did(email: &str, record: Option<&serde_json::Value>) -> Option<String> {
    let did = record?.get("did")?.as_str().filter(|did| !did.is_empty())?;
    match crate::db_backend::db_backend().get_user_by_did(did) {
        Ok(Some(owner)) if owner.email.as_deref() != Some(email) => None,
        _ => Some(did.to_string()),
    }
}

/// Copies the user `email` from the shared database into the local `users` table, on an
/// executor with a shared database, and returns the DID of the user's agent. `None` when
/// there is no shared database or no such user there. A user created on another executor
/// reaches this one only this way.
pub fn import_user_from_shared_db(email: &str) -> Result<Option<String>, anyhow::Error> {
    let Some(user_data) = shared_user_record(email).map_err(anyhow::Error::msg)? else {
        return Ok(None);
    };
    let did = user_data.get("did").and_then(|d| d.as_str()).unwrap_or("");
    let stored_hash = user_data
        .get("password_hash")
        .and_then(|h| h.as_str())
        .filter(|hash| !hash.is_empty());
    if did.is_empty() {
        return Ok(None);
    }
    adopt_shared_user(email, did, stored_hash).map(Some)
}

/// Writes the shared record `(email, did)` into the local `users` table and returns the DID
/// the local row holds. The insert keeps an existing row and skips one whose DID another
/// local user owns, so the record's DID is the agent only if the row now says so: a shared
/// record that names a local user's DID under another email must not act as that user.
fn adopt_shared_user(
    email: &str,
    did: &str,
    stored_hash: Option<&str>,
) -> Result<String, anyhow::Error> {
    if let Err(e) =
        crate::db_backend::db_backend().add_user_prehashed(did, Some(email), stored_hash)
    {
        log::warn!("Failed to import user to local DB: {}", e);
    }
    let local = crate::db_backend::db_backend()
        .get_user(email)
        .map_err(|_| {
            anyhow::anyhow!(
                "The shared record of {} names the agent {}, which is not this user's here",
                email,
                did
            )
        })?;
    if local.did != did {
        return Err(anyhow::anyhow!(
            "The shared record of {} names the agent {}, but the local account holds {}",
            email,
            did,
            local.did
        ));
    }
    Ok(local.did)
}

/// Full login flow: check multi-user, verify credentials, generate JWT.
pub fn login_user(email: &str, password: &str, app_name: &str) -> Result<String, String> {
    if !is_multi_user_enabled() {
        return Err("Multi-user mode is not enabled".to_string());
    }
    verify_credentials(email, password)?;
    generate_user_jwt(email, app_name)
}

/// Stores the empty profile a new managed agent starts with and publishes it to the agent
/// language. Without a stored profile every read of the agent fails with "User profile not
/// found", the mention waker config included, until the agent sets one.
///
/// The publish runs in the background and returns the task: it is best-effort (a failure is
/// only logged) and serialized behind every other agent's publish, on an agent language that
/// may still be installing its DNA. Awaited, it made `user.create` take as long as all of
/// that (past the client's 30 s RPC timeout on a loaded node). The stored profile is what
/// reads of the agent need; `publish_agent_to_language` reads it under its lock, so a profile
/// update made right after still wins.
pub fn init_user_profile(did: &str) -> Result<crate::rt::JoinHandle<()>, String> {
    use crate::agent::{AgentContext, AgentService};
    use crate::types::domain::{Agent, Perspective as DomainPerspective};

    let agent = Agent {
        did: did.to_string(),
        direct_message_language: None,
        perspective: Some(DomainPerspective { links: vec![] }),
    };
    AgentService::store_managed_agent_profile(did, &agent)
        .map_err(|e| format!("Failed to store user agent profile: {}", e))?;

    let ctx = AgentContext::managed(did.to_string());
    Ok(crate::rt::spawn(async move {
        if let Err(e) = AgentService::publish_agent_to_language(&ctx).await {
            log::warn!("Failed to publish new user to agent language: {}", e);
        }
    }))
}

/// Full signup flow: check multi-user, create user and its profile, generate verification
/// code, send email.
pub async fn signup_user(
    email: &str,
    password: &str,
    app_name: Option<&str>,
) -> Result<String, String> {
    if !is_multi_user_enabled() {
        return Err("Multi-user mode is not enabled".to_string());
    }
    let did = create_user(email, password)?;
    // Detached: signup does not wait for the publish (see `init_user_profile`).
    let _publish = init_user_profile(&did)?;
    let code = create_verification_code(email, "signup")?;
    send_verification_email(email, &code, "signup", app_name).await?;
    Ok(did)
}

/// Full login verification flow: check multi-user, create code, send email.
pub async fn request_login_code(email: &str, app_name: Option<&str>) -> Result<(), String> {
    if !is_multi_user_enabled() {
        return Err("Multi-user mode is not enabled".to_string());
    }
    user_exists(email)?;

    crate::db_backend::db_backend()
        .check_and_update_rate_limit(email)
        .map_err(|e| e.to_string())?;

    let code = create_verification_code(email, "login")?;
    send_verification_email(email, &code, "login", app_name).await?;
    Ok(())
}

/// Full email verification flow: verify code, generate JWT.
pub fn verify_and_login(
    email: &str,
    code: &str,
    verification_type: &str,
    app_name: &str,
) -> Result<String, String> {
    if !is_multi_user_enabled() {
        return Err("Multi-user mode is not enabled".to_string());
    }
    check_executor_unlocked()?;
    let verified = verify_code(email, code, verification_type)?;
    if !verified {
        return Err("Invalid verification code".to_string());
    }
    if AgentService::managed_agent_for_email(email).is_err() {
        return Err("User key not found on executor".to_string());
    }
    generate_user_jwt(email, app_name)
}

/// Check if a user exists in both DB and AgentService.
pub fn user_exists(email: &str) -> Result<(), String> {
    check_executor_unlocked()?;
    let db_exists = crate::db_backend::db_backend().get_user(email).is_ok();
    if !db_exists {
        return Err("User not found".to_string());
    }
    if AgentService::managed_agent_for_email(email).is_err() {
        return Err("User key not found on executor".to_string());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::{set_global_config, Ad4mConfig};
    use crate::wallet::{try_init_wallet_backend, LocalWallet, WalletBackend};
    use std::sync::Arc;

    /// Initialise the in-process globals that create_user touches.
    ///
    /// `AgentService` is initialised deliberately, even though the guard returns
    /// long before `create_user` reaches it. Without it the *negative* direction —
    /// the run with the guard deleted, which is what proves the guard is
    /// load-bearing — panics on "AgentService not initialized" inside
    /// `create_managed_agent_key` and never reaches the row assertion. It would
    /// still go red, but for the wrong reason, and a test that goes red for the
    /// wrong reason does not defend the claim in #982.
    fn setup() {
        set_global_config(Ad4mConfig::default());
        Ad4mDb::init_global_instance(":memory:").expect("init in-memory DB");
        // A fresh LocalWallet has no keys → is_unlocked() returns false.
        // try_init is idempotent: if another test already set the backend it is a no-op.
        let _ = try_init_wallet_backend(Arc::new(LocalWallet::new()) as Arc<dyn WalletBackend>);
        crate::test_utils::setup_agent();
    }

    /// D16: a shared record's DID is the agent only if the local row says so. A record that
    /// names a local user's DID under another email is skipped by the insert (`users.did` is
    /// unique) and must not act as that user; a record for a local email with another DID
    /// keeps the local agent.
    #[test]
    fn a_shared_record_acts_only_as_the_agent_its_local_row_holds() {
        setup();
        let victim = "did:key:z6MkSharedVictim";
        crate::db_backend::db_backend()
            .add_user(victim, Some("victim@example.org"), Some("pw"))
            .unwrap();

        assert!(adopt_shared_user("other@example.org", victim, Some("hash")).is_err());
        assert!(crate::db_backend::db_backend()
            .get_user("other@example.org")
            .is_err());
        assert!(adopt_shared_user(
            "victim@example.org",
            "did:key:z6MkSomeoneElse",
            Some("hash")
        )
        .is_err());

        assert_eq!(
            adopt_shared_user("new@example.org", "did:key:z6MkSharedNew", Some("hash")).unwrap(),
            "did:key:z6MkSharedNew"
        );
    }

    /// `--enable-multi-user false` turns multi-user off at start, `true` turns it on, and no
    /// flag leaves the database as it was. Turning it off keeps the people in the database.
    #[test]
    fn the_start_flag_sets_multi_user_both_ways_and_none_keeps_it() {
        Ad4mDb::init_global_instance(":memory:").expect("init in-memory DB");
        Ad4mDb::with_global_instance(|db| {
            db.add_user("did:key:z6MkDana", Some("dana@example.org"), Some("pw"))
        })
        .unwrap();

        apply_multi_user_flag(Some(true)).unwrap();
        assert!(is_multi_user_enabled());
        apply_multi_user_flag(None).unwrap();
        assert!(is_multi_user_enabled(), "no flag keeps it on");

        apply_multi_user_flag(Some(false)).unwrap();
        assert!(!is_multi_user_enabled(), "false turns it off");
        apply_multi_user_flag(None).unwrap();
        assert!(!is_multi_user_enabled(), "no flag keeps it off");
        assert!(Ad4mDb::with_global_instance(|db| db.get_user("dana@example.org")).is_ok());
    }

    /// D15: a capability request may come from anyone, so resolving the email it names reads
    /// the shared record without adopting it: the local `users` table gets no row.
    #[test]
    fn reading_a_shared_record_adds_no_local_user() {
        setup();
        let victim = "did:key:z6MkPeekVictim";
        crate::db_backend::db_backend()
            .add_user(victim, Some("peek-victim@example.org"), Some("pw"))
            .unwrap();
        let users = || crate::db_backend::db_backend().list_users().unwrap().len();
        let before = users();

        let record = serde_json::json!({ "did": "did:key:z6MkPeekNew", "password_hash": "h" });
        assert_eq!(
            shared_record_did("peek-new@example.org", Some(&record)).as_deref(),
            Some("did:key:z6MkPeekNew")
        );
        assert!(crate::db_backend::db_backend()
            .get_user("peek-new@example.org")
            .is_err());
        assert_eq!(users(), before, "reading a shared record wrote a user");

        // A record naming a local user's DID under another email names no agent.
        let stolen = serde_json::json!({ "did": victim });
        assert_eq!(
            shared_record_did("peek-other@example.org", Some(&stolen)),
            None
        );
        assert_eq!(
            shared_record_did("peek-victim@example.org", Some(&stolen)).as_deref(),
            Some(victim)
        );
        assert_eq!(shared_record_did("peek-new@example.org", None), None);
        assert_eq!(
            shared_record_did(
                "peek-new@example.org",
                Some(&serde_json::json!({ "did": "" }))
            ),
            None
        );
        // Without a shared database there is no record to read.
        assert_eq!(shared_did_for_email("peek-new@example.org"), None);
        assert_eq!(users(), before);
    }

    /// Invariant: create_user on a locked executor must return Err before writing any DB row.
    ///
    /// Without the check_executor_unlocked() guard, the wallet-save is silently
    /// skipped (passphrase is None while locked), but the user row is still written.
    /// The account is then permanently unusable and the email cannot be re-registered
    /// (issue #982, found by Lal during #973 round-4 testing).
    #[test]
    fn create_user_on_locked_executor_errors_and_leaves_no_row() {
        setup();

        let backend = wallet_backend();

        // If a prior test left the wallet unlocked, lock it now so the guard
        // sees the locked-executor state.  lock() is a no-op when keys are None,
        // but is_unlocked() is already false in that case, so the assert below holds.
        let was_unlocked = backend.is_unlocked();
        let test_pass = "test-982-lock-passphrase";
        if was_unlocked {
            backend.lock(test_pass);
        }
        assert!(
            !backend.is_unlocked(),
            "wallet must be locked at the start of this test"
        );

        let email = "create-user-locked-982@example.com";

        // Act: call create_user while the executor is locked.
        let result = create_user(email, "any-password");

        // The row is checked FIRST, before the return value, on purpose. The row
        // is the damage #982 describes; the Err is only how the caller learns of
        // it. Asserting the return value first would panic before this line in a
        // run where the guard is missing, so the test would report a wrong return
        // value and never observe the row that actually bricks the account. In
        // that order it also stays a real guard if a future refactor moves the
        // check somewhere that still returns Err but writes the row anyway.
        let row_written = crate::db_backend::db_backend().get_user(email).is_ok();
        assert!(
            !row_written,
            "create_user must not write a user row when the executor is locked — \
             a row here bricks the account: the wallet was never saved, and the \
             email can never be registered again"
        );

        // And the caller must be told, with the operator-facing locked message.
        assert!(
            result.is_err(),
            "create_user must return Err when the executor is locked"
        );
        let err = result.unwrap_err();
        assert!(
            err.contains("Executor is locked"),
            "error must mention 'Executor is locked'; got: {err}"
        );

        // Restore wallet state so subsequent tests are not affected.
        if was_unlocked {
            backend.unlock(test_pass).expect("restore wallet unlock");
        }
    }

    /// A host's email sign-up writes its tenant record through `record`: when that fails, the
    /// account must have no login, even if taking its key back out fails as well.
    #[test]
    fn a_failed_record_writes_no_login() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let email = "record-fails@example.org";
        let mut seen = None;
        let (_, prepared) = prepare_local_user(email, "a-password").expect("prepared");
        let result = create_local_user(prepared, &mut |did| {
            seen = Some(did.to_string());
            Err("the tenant record failed".into())
        });
        assert!(seen.is_some(), "record runs once the key is made");
        assert!(crate::db_backend::db_backend().get_user(email).is_err());
        assert_eq!(result.err().as_deref(), Some("the tenant record failed"));
    }

    /// An agent that signed up through MCP had no stored profile, unlike one made by
    /// `user.create`, so the mention waker config failed with "User profile not found"
    /// until the agent set a profile (found in the waker live test on ba49d15).
    #[tokio::test]
    async fn signup_stores_the_new_agents_profile() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let _multi_user = crate::test_utils::MultiUserMode::on();

        let did = signup_user("signup-profile@example.org", "a-password", None)
            .await
            .expect("signup");

        let profile = crate::agent::AgentService::load_managed_agent_profile(&did)
            .expect("profile lookup")
            .expect("signup leaves a profile");
        assert_eq!(profile.did, did);
        let context = crate::agent::AgentContext::managed(did.clone());
        assert!(crate::agent::AgentService::get_agent_for_context(&context).is_ok());
    }

    /// `user.create` timed out after the client's 30 s on a loaded CI node (multi-user-simple,
    /// node 2's setup): it awaited the new user's agent-language publish, which waits behind
    /// every other publish and on an agent language still installing its DNA. With the agent
    /// language answering nothing, `user.create` still replies with the stored profile, and the
    /// publish reaches the agent language on its own and ends once it answers.
    #[tokio::test]
    async fn user_create_replies_while_the_agent_language_does_not_answer() {
        use crate::languages::language_runtime_handle::LanguageRuntimeHandle;
        use crate::languages::LanguageController;
        use std::time::Duration;

        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let _multi_user = crate::test_utils::MultiUserMode::on();

        let controller = LanguageController::global_instance();
        let address = format!(
            "QmUnansweringAgentLanguage{}",
            uuid::Uuid::new_v4().simple()
        );
        let (tx, mut requests) = tokio::sync::mpsc::unbounded_channel();
        controller
            .set_runtime_for_test(
                &address,
                Some(LanguageRuntimeHandle::from_channel(address.clone(), tx)),
            )
            .await;
        let previous = controller
            .system_addresses
            .lock()
            .await
            .agent_language
            .replace(address.clone());

        let email = format!("slow-publish-{}@example.org", uuid::Uuid::new_v4().simple());
        let created = tokio::time::timeout(
            Duration::from_secs(10),
            crate::api::ws_handler::build_handler_map().dispatch(
                "user.create",
                serde_json::json!({ "email": email, "password": "a-password" }),
                std::sync::Arc::new(crate::types::RequestContext::operator_for_test()),
            ),
        )
        .await;
        // The publish asks the agent language, which holds the request unanswered.
        let publish = tokio::time::timeout(Duration::from_secs(10), requests.recv()).await;

        controller.system_addresses.lock().await.agent_language = previous;
        controller.set_runtime_for_test(&address, None).await;

        let created = created
            .expect("user.create waited for the agent language")
            .expect("user.create");
        assert_eq!(created["success"], serde_json::json!(true), "{created}");
        let did = created["did"].as_str().expect("a DID").to_string();
        let profile = crate::agent::AgentService::load_managed_agent_profile(&did)
            .expect("profile lookup")
            .expect("user.create stores the profile before replying");
        assert_eq!(profile.did, did);

        let publish = publish
            .expect("the publish never reached the agent language")
            .expect("the agent language's channel closed");
        assert!(
            publish
                .response_tx
                .send(Ok(serde_json::to_string(&did).unwrap()))
                .is_ok(),
            "the publish stopped waiting for the agent language"
        );
    }
}
