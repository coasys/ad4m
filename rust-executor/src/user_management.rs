//! The executor's lock state and multi-user switch, and the accounts a shared database holds.
//! No call here makes an email account or signs one in: a person signs in with a key from
//! their key log (`user.loginWithKey`, `host.join`).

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
/// Calling this guard first gives callers a clear, actionable message. Its one caller is
/// hosting, which the wasm build leaves out.
#[cfg(not(target_arch = "wasm32"))]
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

/// A token for the user `email` with the default user capabilities, for the app `app_name`,
/// and its grant: a login is an auto-approved grant on the user's managed agent, which the
/// user lists and revokes like any other (`agent.getApps`, `agent.revokeToken`). Tests only:
/// nothing signs an email account in any more.
#[cfg(test)]
pub fn generate_user_jwt(email: &str, app_name: &str) -> Result<String, String> {
    use crate::agent::capabilities::{
        get_user_default_capabilities, AuthInfo, DEFAULT_TOKEN_VALID_PERIOD,
    };
    use crate::agent::AgentContext;

    let auth_info = AuthInfo {
        app_name: app_name.to_string(),
        app_desc: format!("{} user session", app_name),
        app_domain: Some("mcp".to_string()),
        app_url: Some("https://ad4m.dev/mcp".to_string()),
        app_icon_path: None,
        capabilities: Some(get_user_default_capabilities()),
        user_email: Some(email.to_string()),
        app_id: None,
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::{set_global_config, Ad4mConfig};
    use crate::db::Ad4mDb;
    use crate::wallet::{try_init_wallet_backend, LocalWallet, WalletBackend};
    use std::sync::Arc;

    /// Initialise the in-process globals the shared-record tests touch.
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
}
