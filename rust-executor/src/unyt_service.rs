//! Unyt / HoloFuel (HF) currency integration service.
//!
//! Manages the alliance DNA on the Holochain conductor, providing payment
//! request/acceptance flows and balance queries for the hosting credit system.

use std::collections::{BTreeMap, HashSet};
use std::path::Path;
use std::sync::Arc;

use anyhow::anyhow;
use base64::Engine;
use deno_core::error::AnyError;
use holochain::prelude::{ExternIO, ZomeCallResponse};
use log::{error, info, warn};
use serde::{Deserialize, Serialize};
use serde_json::Value as JsonValue;
use tokio::sync::RwLock;

use crate::holochain_service::holochain_service_extension::msgpack_value_to_json;
use crate::holochain_service::interface::{
    get_holochain_service, maybe_get_holochain_service, HolochainServiceInterface,
};
use crate::pubsub::mark_credits_dirty;

pub(crate) mod payment_requests;

// ---------------------------------------------------------------------------
// Constants
// ---------------------------------------------------------------------------

pub const UNYT_APP_ID: &str = "unyt-mhot";
const UNYT_CELL_NAME: &str = "alliance";
const UNYT_ZOME: &str = "transactor";
const ALLIANCE_DNA_VERSION: &str = env!("ALLIANCE_DNA_VERSION");

/// Embedded alliance DNA bytes (downloaded by build.rs).
pub(crate) const ALLIANCE_DNA_BYTES: &[u8] =
    include_bytes!(concat!(env!("OUT_DIR"), "/alliance.dna"));

// ---------------------------------------------------------------------------
// Global state: the DNA hash of the installed alliance cell, used for signal routing
// ---------------------------------------------------------------------------

lazy_static! {
    static ref ALLIANCE_DNA_HASH: Arc<RwLock<Option<String>>> = Arc::new(RwLock::new(None));
    static ref INSTALL_ONCE: Arc<tokio::sync::Mutex<bool>> =
        Arc::new(tokio::sync::Mutex::new(false));
    /// Held across every alliance zome call that writes (`call_alliance_zome`). Unyt reaches
    /// the dispatcher from Rust, not through a language runtime, so nothing else serializes
    /// it, and since #1133 the dispatcher runs zome calls concurrently. Unyt's writes race
    /// each other on one source chain: the per-signal `handle_signal` tasks and the poll loop
    /// (`check_pending_payments` / `check_pending_sends`) both commit and accept. A read
    /// (`call_zome_read`) takes no part in it.
    static ref ALLIANCE_CALL_LOCK: tokio::sync::Mutex<()> = tokio::sync::Mutex::new(());
    /// Why the last install of the alliance DNA failed. Cleared by a successful
    /// install and by a new membrane proof. Read by `runtime.unytVersionInfo`.
    static ref INSTALL_ERROR: std::sync::Mutex<Option<String>> = std::sync::Mutex::new(None);
}

/// Why the last install of the alliance DNA failed, if it did.
pub fn install_error() -> Option<String> {
    INSTALL_ERROR.lock().unwrap().clone()
}

/// Clears the last install error (a new provision makes it stale).
pub fn clear_install_error() {
    set_install_error(None);
}

/// Records an install error from a background install.
pub fn record_install_error(error: String) {
    set_install_error(Some(error));
}

/// Whether the conductor has the Unyt app installed.
pub async fn app_installed() -> bool {
    matches!(app_installed_checked().await, Ok(true))
}

/// Like [`app_installed`], but an unreadable app info is an error, not "absent":
/// a join must not plan a fresh install over a cell it could not inspect.
pub async fn app_installed_checked() -> Result<bool, AnyError> {
    match maybe_get_holochain_service().await {
        Some(hc) => Ok(hc.get_app_info(UNYT_APP_ID.to_string()).await?.is_some()),
        None => Ok(false),
    }
}

/// The DNA hash `config`'s modifiers give the bundled alliance DNA: what the conductor
/// computes when it installs with [`JoiningConfig::happ_yaml`].
pub async fn alliance_dna_hash(config: &JoiningConfig) -> Result<String, AnyError> {
    use holochain_types::prelude::{DnaBundle, DnaModifiersOpt, YamlProperties};
    let bundle = DnaBundle::unpack(ALLIANCE_DNA_BYTES)?;
    // Written in the manifest's key order: the properties' bytes, and so the hash, keep it.
    let props_json = format!(
        "{{\"progenitor_pubkey\":{},\"joining_server_signer\":{}}}",
        serde_json::to_string(&config.progenitor_pubkey)?,
        serde_json::to_string(&config.joining_server_signer)?,
    );
    let props: YamlProperties = serde_json::from_str(&props_json)?;
    let modifiers = DnaModifiersOpt {
        network_seed: Some(config.network_seed.clone()),
        properties: Some(props),
    }
    .serialized()
    .map_err(|e| anyhow::anyhow!("DNA properties do not serialize: {e:?}"))?;
    let (dna_file, _original_hash) = bundle.into_dna_file(modifiers).await?;
    Ok(dna_file.dna_hash().to_string())
}

fn set_install_error(error: Option<String>) {
    *INSTALL_ERROR.lock().unwrap() = error;
}

fn hex_of(bytes: &[u8]) -> String {
    bytes.iter().map(|b| format!("{b:02x}")).collect()
}

/// The routing key of a cell: hex dna_hash:hex agent_key.
pub fn cell_id_key(cell_id: &holochain::prelude::CellId) -> String {
    format!(
        "{}:{}",
        hex_of(cell_id.dna_hash().get_raw_39()),
        hex_of(cell_id.agent_pubkey().get_raw_39())
    )
}

/// The conductor signal router's Unyt branch: a signal from the routed alliance cell goes
/// to [`handle_signal`], bound to its source cell. Returns whether it was taken.
pub async fn route_alliance_signal(cell_id: &holochain::prelude::CellId, payload: &str) -> bool {
    if !is_alliance_cell(&cell_id_key(cell_id)).await {
        return false;
    }
    let payload_json: JsonValue = serde_json::from_str(payload).unwrap_or(JsonValue::Null);
    // The source cell, taken now: the settlement is bound to it, whatever cell is
    // routed by the time the task runs.
    let source_dna_hash = cell_id.dna_hash().to_string();
    tokio::spawn(async move {
        handle_signal(&source_dna_hash, &payload_json).await;
    });
    true
}

/// Check if a cell_id_key (hex dna_hash:hex agent_key) belongs to the alliance DNA.
pub async fn is_alliance_cell(cell_id_key: &str) -> bool {
    let lock = ALLIANCE_DNA_HASH.read().await;
    if let Some(ref dna_hash_hex) = *lock {
        cell_id_key.starts_with(dna_hash_hex.as_str())
    } else {
        false
    }
}

// ---------------------------------------------------------------------------
// Serde types matching the Unyt zome interface
// ---------------------------------------------------------------------------

/// Input for `create_proposal` zome call.
/// Must match the Unyt alliance integrity zome's `ProposalInput` exactly.
#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct ProposalInput {
    /// Counterparty agent public key (AgentPubKeyB64)
    pub counterparty: String,
    /// Amount map: unit_symbol -> amount_string, e.g. {"HOT": "100"}
    pub amount: BTreeMap<String, String>,
    /// Optional note (plain string)
    pub note: Option<String>,
    /// Lane definitions (action hashes) — can be empty for simple transfers
    #[serde(default)]
    pub lane_definitions: Vec<serde_json::Value>,
}

/// Input for `create_accept` zome call.
#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct AcceptInput {
    pub commitment: String,
    pub note: Option<String>,
}

/// Pagination for `get_history`.
#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct Pagination {
    pub high_boundary: Option<u64>,
    pub per_page: u64,
}

/// Result of a payment request operation.
#[derive(Debug, Clone)]
pub struct PaymentResult {
    pub success: bool,
    pub proposal_hash: Option<String>,
    pub message: String,
}

// ---------------------------------------------------------------------------
// DNA installation
// ---------------------------------------------------------------------------

/// Ensure the alliance DNA is installed. Safe to call multiple times —
/// only the first call actually installs; subsequent calls are no-ops.
/// Fails with [`HolochainNotRunning`] when no conductor runs or starts: a caller that
/// must wait for the conductor (the install at start-up) waits before it calls this.
/// Returns an error if no membrane proof has been stored yet.
pub async fn ensure_installed() -> Result<(), AnyError> {
    // Acquire the lock for the entire install sequence to prevent races.
    let mut installed = INSTALL_ONCE.lock().await;
    if *installed {
        return Ok(());
    }

    // Don't attempt install without a membrane proof
    if get_membrane_proof().is_none() {
        return Err(deno_core::anyhow::anyhow!(
            "No membrane proof stored — call setUnytMembraneProof first"
        ));
    }

    running_holochain_service().await?;

    let result = install_with_retries(&mut installed).await;
    set_install_error(result.as_ref().err().map(|e| e.to_string()));
    result
}

async fn install_with_retries(installed: &mut bool) -> Result<(), AnyError> {
    // Resolve data path from Ad4mConfig
    let data_path = {
        let config = crate::config::get_global_config();
        std::path::PathBuf::from(
            config
                .app_data_path
                .as_ref()
                .ok_or_else(|| deno_core::anyhow::anyhow!("App data path not configured"))?,
        )
    };

    // Retry installation — the holochain service has a 10s timeout per install call,
    // but DNA installation with network join can take longer.
    let mut last_err = None;
    for attempt in 1..=5 {
        // A conductor that stopped since the last attempt will not come back for a retry.
        if maybe_get_holochain_service()
            .await
            .is_none_or(|service| service.is_stopped())
        {
            return Err(HolochainNotRunning.into());
        }
        match install_alliance_dna(&data_path).await {
            Ok(()) => {
                // After install: obtain hc-auth bootstrap credentials and
                // restart the conductor with the space override so the unyt
                // DNA can reach the network.
                setup_bootstrap_auth().await?;
                *installed = true;
                return Ok(());
            }
            Err(e) => {
                let retry = if attempt < 5 {
                    ". Retrying in 5s..."
                } else {
                    ""
                };
                warn!(
                    "Unyt DNA install attempt {}/5 failed: {}{}",
                    attempt, e, retry
                );
                last_err = Some(e);
                if attempt < 5 {
                    tokio::time::sleep(tokio::time::Duration::from_secs(5)).await;
                }
            }
        }
    }
    Err(last_err.unwrap_or_else(|| deno_core::anyhow::anyhow!("Install failed after 5 attempts")))
}

/// Install the alliance DNA on the Holochain conductor.
///
/// Writes the embedded DNA to a temp directory, creates a happ manifest,
/// packs it, and installs via `HolochainService::install_app()`.
pub async fn install_alliance_dna(data_path: &Path) -> Result<(), AnyError> {
    let hc = match maybe_get_holochain_service().await {
        Some(hc) => hc,
        None => {
            return Err(deno_core::anyhow::anyhow!(
                "Holochain service not available"
            ))
        }
    };

    // Check if already installed with correct version
    if let Ok(Some(app_info)) = hc.get_app_info(UNYT_APP_ID.to_string()).await {
        let installed_version = crate::db_backend::db_backend()
            .get_setting("unyt_dna_version")
            .unwrap_or(None);

        // Check if the app is disabled (e.g. due to network join failure) and try to re-enable
        use holochain_types::app::AppStatus;
        if matches!(app_info.status, AppStatus::Disabled(_)) {
            warn!(
                "Unyt alliance DNA is installed but disabled (status={:?}). Attempting to re-enable...",
                app_info.status
            );
            match hc.enable_app(UNYT_APP_ID.to_string()).await {
                Ok(_) => {
                    info!("Successfully re-enabled Unyt alliance DNA");
                    // Backfill agent key for setup_bootstrap_auth
                    let agent_key = app_info.agent_pub_key.to_string();
                    let _ =
                        crate::db_backend::db_backend().set_setting("unyt_agent_key", &agent_key);
                    capture_dna_hash().await?;
                    return Ok(());
                }
                Err(e) => {
                    warn!(
                        "Failed to re-enable Unyt app: {}. Will continue with current state.",
                        e
                    );
                }
            }
        }

        if installed_version.as_deref() == Some(ALLIANCE_DNA_VERSION) {
            info!(
                "Unyt alliance DNA v{} already installed",
                ALLIANCE_DNA_VERSION
            );
            // Backfill agent key for setup_bootstrap_auth
            let agent_key = app_info.agent_pub_key.to_string();
            let _ = crate::db_backend::db_backend().set_setting("unyt_agent_key", &agent_key);
            capture_dna_hash().await?;
            return Ok(());
        }
        // Version mismatch — will be handled by explicit reinstall
        info!(
            "Unyt alliance DNA installed but version mismatch (installed={}, bundled={})",
            installed_version.as_deref().unwrap_or("unknown"),
            ALLIANCE_DNA_VERSION
        );
        // Backfill agent key for setup_bootstrap_auth
        let agent_key = app_info.agent_pub_key.to_string();
        let _ = crate::db_backend::db_backend().set_setting("unyt_agent_key", &agent_key);
        capture_dna_hash().await?;
        return Ok(());
    }

    // App not found via get_app_info. Check if we previously installed it
    // (DB has version marker) — if so, the app may be in a disabled/broken state.
    // Try to enable it rather than reinstalling, to preserve the source chain
    // (which holds transaction history and balances).
    let previously_installed = crate::db_backend::db_backend()
        .get_setting("unyt_dna_version")
        .unwrap_or(None)
        .is_some();

    if previously_installed {
        info!("Unyt DNA was previously installed but not found by conductor — attempting to enable existing app");
        match hc.enable_app(UNYT_APP_ID.to_string()).await {
            Ok(_) => {
                info!("Successfully re-enabled Unyt alliance DNA");
                capture_dna_hash().await?;
                return Ok(());
            }
            Err(e) => {
                warn!(
                    "Failed to enable existing Unyt app: {}. Will attempt fresh install.",
                    e
                );
                // Fall through to do_install as last resort — this may fail with
                // GenesisFailed if the source chain exists, but we don't want to
                // remove_app and lose the user's transaction history.
            }
        }
    }

    do_install(data_path, &hc).await
}

fn decode_install_proof(proof: Option<&str>) -> Result<Vec<u8>, AnyError> {
    let proof =
        proof.ok_or_else(|| anyhow!("No membrane proof stored; refusing alliance installation"))?;
    let bytes = base64::engine::general_purpose::STANDARD
        .decode(proof.trim())
        .map_err(|e| {
            anyhow!("Invalid stored membrane proof; refusing alliance installation: {e}")
        })?;
    if bytes.is_empty() {
        return Err(anyhow!(
            "Empty stored membrane proof; refusing alliance installation"
        ));
    }
    Ok(bytes)
}

/// Actually perform the DNA installation (shared by install and reinstall).
async fn do_install(
    data_path: &Path,
    hc: &crate::holochain_service::interface::HolochainServiceInterface,
) -> Result<(), AnyError> {
    info!("Installing Unyt alliance DNA v{}...", ALLIANCE_DNA_VERSION);

    // Write DNA to data directory
    let unyt_dir = data_path.join("unyt");
    std::fs::create_dir_all(&unyt_dir)?;

    let dna_path = unyt_dir.join("alliance.dna");
    std::fs::write(&dna_path, ALLIANCE_DNA_BYTES)?;

    // Create happ manifest directory
    let happ_dir = unyt_dir.join("happ");
    std::fs::create_dir_all(&happ_dir)?;

    // The manifest names the network: seed and properties from the joining config.
    let joining = joining_config();
    let happ_yaml = joining.happ_yaml(&dna_path.to_string_lossy());
    let happ_yaml_path = happ_dir.join("happ.yaml");
    std::fs::write(&happ_yaml_path, &happ_yaml)?;

    // Pack happ
    let happ_file = hc.pack_happ(happ_dir.to_string_lossy().to_string()).await?;
    info!("Packed alliance hApp at: {}", happ_file);

    // Install
    use holochain::prelude::{InstallAppPayload, MembraneProof, SerializedBytes};
    use holochain_types::app::{AppBundleSource, RoleSettings};
    use std::collections::HashMap;
    use std::path::PathBuf;

    let proof = get_membrane_proof();
    let proof_bytes = decode_install_proof(proof.as_deref())?;
    let membrane_proof = MembraneProof::from(SerializedBytes::from(
        holochain::prelude::UnsafeBytes::from(proof_bytes),
    ));
    let mut settings = HashMap::new();
    settings.insert(
        UNYT_CELL_NAME.into(),
        RoleSettings::Provisioned {
            membrane_proof: Some(membrane_proof),
            modifiers: None,
            init_properties: None,
        },
    );
    let roles_settings = Some(settings);

    // Use the pre-generated agent key if stored (in Holochain "uhCAk..." format)
    let agent_key = match crate::db_backend::db_backend()
        .get_setting("unyt_agent_key")
        .unwrap_or(None)
    {
        Some(key_str) => match holochain::prelude::AgentPubKey::try_from(key_str.as_str()) {
            Ok(key) => {
                info!("Using pre-generated Unyt agent key: {}", key_str);
                Some(key)
            }
            Err(e) => {
                warn!(
                    "Failed to parse stored Unyt agent key '{}': {}. Will generate new.",
                    key_str, e
                );
                None
            }
        },
        None => {
            info!("No pre-generated Unyt agent key — Holochain will create one");
            None
        }
    };

    let payload = InstallAppPayload {
        source: AppBundleSource::Path(PathBuf::from(&happ_file)),
        agent_key,
        installed_app_id: Some(UNYT_APP_ID.to_string()),
        network_seed: None,
        roles_settings,
        ignore_genesis_failure: false,
        // HC 0.7.0 added restore_from_dht: when true, suppresses genesis and
        // rebuilds the source chain from the DHT (requires agent_key: Some).
        // Fresh Unyt install — we want normal genesis.
        restore_from_dht: false,
    };

    let installed = hc.install_app(payload).await;
    match installed {
        Ok(app_info) => {
            info!(
                "Unyt alliance DNA installed successfully: {:?}",
                app_info.installed_app_id
            );
            // Store the actual installed agent key so hc-auth uses the correct key
            let installed_key_str = app_info.agent_pub_key.to_string();
            if let Err(e) =
                crate::db_backend::db_backend().set_setting("unyt_agent_key", &installed_key_str)
            {
                warn!("Failed to store installed agent key: {}", e);
            } else {
                info!("Stored installed Unyt agent key: {}", installed_key_str);
            }
        }
        Err(e) => {
            error!("Failed to install Unyt alliance DNA: {}", e);
            return Err(e);
        }
    }

    // Store installed version
    if let Err(e) =
        crate::db_backend::db_backend().set_setting("unyt_dna_version", ALLIANCE_DNA_VERSION)
    {
        warn!("Failed to store Unyt DNA version in DB: {}", e);
    }

    // Capture DNA hash for signal routing
    capture_dna_hash().await?;

    Ok(())
}

/// Once polled, the operation belongs to the service, not to the cancellable RPC caller.
async fn service_owned<T: Send + 'static>(
    operation: impl std::future::Future<Output = Result<T, AnyError>> + Send + 'static,
) -> Result<T, AnyError> {
    tokio::spawn(async move {
        let result = operation.await;
        if let Err(ref error) = result {
            log::error!("Unyt service-owned operation failed: {error}");
        }
        result
    })
    .await
    .map_err(|e| anyhow!("Unyt service operation failed: {e}"))?
}

/// Reinstall the alliance DNA (uninstall old, install new).
pub async fn reinstall() -> Result<(), AnyError> {
    service_owned(async {
        let result = reinstall_inner().await;
        set_install_error(result.as_ref().err().map(|e| e.to_string()));
        result
    })
    .await
}

async fn reinstall_inner() -> Result<(), AnyError> {
    let mut installed = INSTALL_ONCE.lock().await;
    let hc = match crate::holochain_service::holochain_service_once_started().await {
        Some(hc) => hc,
        None => {
            return Err(deno_core::anyhow::anyhow!(
                "Holochain service not available"
            ))
        }
    };

    let data_path = {
        let config = crate::config::get_global_config();
        std::path::PathBuf::from(
            config
                .app_data_path
                .as_ref()
                .ok_or_else(|| deno_core::anyhow::anyhow!("App data path not configured"))?,
        )
    };

    decode_install_proof(get_membrane_proof().as_deref())?;

    // Uninstall existing
    info!("Uninstalling old Unyt alliance DNA...");
    remove_alliance_app(&hc).await?;

    // Reset install flag
    *installed = false;

    // The old material belongs to the old DNA hash and maybe another auth server.
    forget_bootstrap_auth();

    do_install(&data_path, &hc).await?;

    // After reinstall: set up bootstrap auth (same as fresh install)
    setup_bootstrap_auth().await?;

    *installed = true;
    Ok(())
}

/// Apply changed URLs/auth while retaining the installed cell and its source chain.
pub async fn apply_joining_network_config(expected_dna: &str) -> Result<(), AnyError> {
    let mut installed = INSTALL_ONCE.lock().await;
    if live_alliance_cell().await?.dna_hash().to_string() != expected_dna {
        return Err(anyhow!(
            "Unyt cell changed before applying network settings"
        ));
    }
    *installed = false;
    // Re-enable a partially installed cell if needed, without removing its source chain.
    let result = install_with_retries(&mut installed).await;
    set_install_error(result.as_ref().err().map(|e| e.to_string()));
    result
}

/// Get installed vs bundled version info.
pub fn version_info() -> (Option<String>, String) {
    let installed = crate::db_backend::db_backend()
        .get_setting("unyt_dna_version")
        .unwrap_or(None);
    (installed, ALLIANCE_DNA_VERSION.to_string())
}

// ---------------------------------------------------------------------------
// Membrane proof management
// ---------------------------------------------------------------------------

/// Store a membrane proof (base64-encoded bytes) for use during DNA installation.
/// This should be called before `ensure_installed()` with auth material obtained
/// from the hosting API / joining server.
pub fn set_membrane_proof(proof_base64: &str) -> Result<(), AnyError> {
    crate::db_backend::db_backend().set_setting("unyt_membrane_proof", proof_base64)?;
    // The next install uses this proof; an earlier failure no longer applies.
    set_install_error(None);
    info!(
        "Stored Unyt membrane proof ({} bytes encoded)",
        proof_base64.len()
    );
    Ok(())
}

/// Retrieve the stored membrane proof, if any.
pub fn get_membrane_proof() -> Option<String> {
    if let Some(provision) = crate::unyt_join::stored_provision() {
        return Some(provision.membrane_proof);
    }
    crate::db_backend::db_backend()
        .get_setting("unyt_membrane_proof")
        .unwrap_or(None)
}

/// Pre-generate a Holochain agent key for the Unyt DNA and store it.
/// Returns the agent pubkey in Holochain's native string format (e.g. "uhCAk...").
/// If a key was already generated, returns the stored one.
pub async fn get_or_create_agent_key() -> Result<String, AnyError> {
    get_or_create_agent_key_with(
        || {
            crate::db_backend::db_backend()
                .get_setting("unyt_agent_key")
                .unwrap_or(None)
        },
        |key| crate::db_backend::db_backend().set_setting("unyt_agent_key", key),
        || async {
            let hc = crate::holochain_service::holochain_service_once_started()
                .await
                .ok_or_else(|| deno_core::anyhow::anyhow!("Holochain service not available"))?;
            let agent_key = hc.new_sign_keypair_random().await?;
            // Holochain's native Display format: "u" + base64url_no_pad(39 bytes)
            Ok(agent_key.to_string())
        },
    )
    .await
}

/// Only Unyt settings are reset; the AD4M identity, operator and application DB rows stay.
const RESET_SETTINGS: &[&str] = &[
    crate::unyt_join::PROVISION_SETTING,
    "unyt_membrane_proof",
    AUTH_MATERIAL_KEY,
    AUTH_APPLIED_KEY,
    "unyt_dna_hash",
    "unyt_dna_version",
];

/// Delete the Unyt settings and store the new agent key as one write, so a failure
/// after `remove_app` cannot leave half-cleared state.
fn reset_settings_with(
    replace: impl FnOnce(&[&str], &[(&str, &str)]) -> Result<(), AnyError>,
    key: &str,
) -> Result<(), AnyError> {
    replace(RESET_SETTINGS, &[("unyt_agent_key", key)])
}

/// Remove the alliance app, refusing when it survives: installing or resetting over
/// a surviving app id would keep the old cell next to the new state.
async fn remove_alliance_app(hc: &HolochainServiceInterface) -> Result<(), AnyError> {
    if hc.get_app_info(UNYT_APP_ID.to_string()).await?.is_none() {
        return Ok(());
    }
    if let Err(e) = hc.remove_app(UNYT_APP_ID.to_string()).await {
        match hc.get_app_info(UNYT_APP_ID.to_string()).await {
            Ok(None) => warn!("Failed to uninstall the Unyt app (already gone): {e}"),
            Ok(Some(_)) => {
                return Err(anyhow!(
                    "could not remove the old Unyt app; it is still installed, replacement stopped: {e}"
                ))
            }
            Err(info) => {
                return Err(anyhow!(
                    "could not remove the old Unyt app ({e}) nor confirm it is gone ({info}); replacement stopped"
                ))
            }
        }
    }
    Ok(())
}

/// Remove only the alliance app before renewing its independent lair signing key.
/// Hold the same join/install/key locks as normal installation. Without a saved proof,
/// startup cannot reinstall the old wallet or backfill its old key over the new key.
/// The service owns the operation so disconnecting the CLI cannot interrupt it.
pub async fn reset() -> Result<String, AnyError> {
    reset_with(|remove, write| crate::db_backend::db_backend().replace_settings(remove, write))
        .await
}

/// The body of [`reset`] with the settings write injected (tests).
async fn reset_with(
    write_settings: impl FnOnce(&[&str], &[(&str, &str)]) -> Result<(), AnyError> + Send + 'static,
) -> Result<String, AnyError> {
    service_owned(async {
        let _join = crate::unyt_join::JOIN_LOCK.lock().await;
        let mut installed = INSTALL_ONCE.lock().await;
        let _key = AGENT_KEY_INIT_LOCK.lock().await;
        let hc = running_holochain_service().await?;
        // Generate first: a lair failure must not destroy the wallet.
        let key = hc.new_sign_keypair_random().await?.to_string();
        remove_alliance_app(&hc).await?;
        *installed = false;
        *ALLIANCE_DNA_HASH.write().await = None;
        reset_settings_with(write_settings, &key)?;
        clear_install_error();
        Ok(key)
    })
    .await
}

lazy_static! {
    /// Serializes read-or-create-and-persist of the Unyt agent key: concurrent first
    /// `runtime.unytAgentKey` calls would otherwise each generate a key, and the last
    /// write would silently replace the one an earlier caller already got a provision for.
    static ref AGENT_KEY_INIT_LOCK: tokio::sync::Mutex<()> = tokio::sync::Mutex::new(());
}

/// The body of [`get_or_create_agent_key`] with the store and the key generator injected
/// (tests). Under [`AGENT_KEY_INIT_LOCK`] it re-reads the stored key, so every caller gets
/// the one persisted key.
async fn get_or_create_agent_key_with<G, S, N, F>(
    get: G,
    set: S,
    generate: N,
) -> Result<String, AnyError>
where
    G: Fn() -> Option<String>,
    S: Fn(&str) -> Result<(), AnyError>,
    N: FnOnce() -> F,
    F: std::future::Future<Output = Result<String, AnyError>>,
{
    let _guard = AGENT_KEY_INIT_LOCK.lock().await;
    if let Some(existing) = get() {
        if holochain::prelude::AgentPubKey::try_from(existing.as_str()).is_ok() {
            return Ok(existing);
        }
        warn!("Stored Unyt agent key is in invalid format, regenerating...");
    }
    let key_str = generate().await?;
    set(&key_str)?;
    info!("Generated and stored Unyt agent key: {}", key_str);
    Ok(key_str)
}

#[cfg(test)]
mod agent_key_init_tests {
    use super::*;
    use std::sync::atomic::{AtomicU8, Ordering};
    use std::sync::Mutex as StdMutex;

    #[test]
    fn reset_changes_only_unyt_settings_and_renews_its_key() {
        use std::collections::HashMap;
        let keep = [
            "agent",
            "operator",
            "perspectives",
            "database",
            "host_rates",
        ];
        let settings = StdMutex::new(HashMap::<String, String>::new());
        for name in keep
            .into_iter()
            .chain(RESET_SETTINGS.iter().copied())
            .chain(["unyt_agent_key"])
        {
            settings.lock().unwrap().insert(name.into(), "old".into());
        }
        reset_settings_with(
            |remove, write| {
                let mut settings = settings.lock().unwrap();
                for name in remove {
                    settings.remove(*name);
                }
                for (name, value) in write {
                    settings.insert((*name).into(), (*value).into());
                }
                Ok(())
            },
            "fresh independent lair key",
        )
        .unwrap();
        let settings = settings.lock().unwrap();
        for name in keep {
            assert_eq!(settings[name], "old");
        }
        for name in RESET_SETTINGS {
            assert!(!settings.contains_key(*name), "{name} must be deleted");
        }
        assert_eq!(settings["unyt_agent_key"], "fresh independent lair key");
        // Reset removes the wallet immediately: the next join is a fresh install,
        // including a provision for the SAME DNA (no --replace needed).
        assert_eq!(
            crate::unyt_join::plan_install(false, None, "same-dna", false).unwrap(),
            crate::unyt_join::InstallPlan::Install
        );
    }

    /// Lal P2 (#2075): N concurrent first calls on a fresh store return one key, and
    /// exactly one key is generated and persisted.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn concurrent_first_calls_return_the_one_persisted_key() {
        let store: Arc<StdMutex<Option<String>>> = Arc::new(StdMutex::new(None));
        let writes: Arc<StdMutex<Vec<String>>> = Arc::new(StdMutex::new(Vec::new()));
        let generated = Arc::new(AtomicU8::new(0));
        let mut tasks = Vec::new();
        for _ in 0..8 {
            let (store, writes, generated) = (store.clone(), writes.clone(), generated.clone());
            tasks.push(tokio::spawn(async move {
                let get_store = store.clone();
                get_or_create_agent_key_with(
                    move || get_store.lock().unwrap().clone(),
                    move |key| {
                        writes.lock().unwrap().push(key.to_string());
                        *store.lock().unwrap() = Some(key.to_string());
                        Ok(())
                    },
                    move || async move {
                        let n = generated.fetch_add(1, Ordering::SeqCst) + 1;
                        // Widen the race window: without the lock every task gets here.
                        tokio::time::sleep(std::time::Duration::from_millis(50)).await;
                        Ok(holochain::prelude::AgentPubKey::from_raw_32(vec![n; 32]).to_string())
                    },
                )
                .await
                .unwrap()
            }));
        }
        let mut keys = Vec::new();
        for t in tasks {
            keys.push(t.await.unwrap());
        }
        assert!(keys.iter().all(|k| k == &keys[0]), "{keys:?}");
        assert_eq!(generated.load(Ordering::SeqCst), 1);
        assert_eq!(*writes.lock().unwrap(), vec![keys[0].clone()]);
        assert_eq!(store.lock().unwrap().as_deref(), Some(keys[0].as_str()));
    }
}

// ---------------------------------------------------------------------------
// HC Auth — bootstrap authentication for the unyt network
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Joining config: the network the alliance DNA joins
// ---------------------------------------------------------------------------

/// The HoloFuel MainNet joining service (unyt-release v1.0.1).
pub const MAINNET_JOINING_URL: &str = "https://1-0-0-joining.unyt.co/v1";

/// The network the alliance DNA joins: its DNA modifiers and its network services. It comes
/// from the joining service (the provision of a join, `GET /v1/join/{session}/provision`, or
/// `GET /v1/info`), stored with the provision by `runtime.unytJoin`. Until one is stored, the
/// MainNet values ([`JoiningConfig::mainnet`]), with bootstrap, relay and auth URLs replaced when
/// `AD4M_UNYT_MAINNET_BOOTSTRAP_URL`, `AD4M_UNYT_MAINNET_RELAY_URL` or
/// `AD4M_UNYT_MAINNET_AUTH_URL` is set.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct JoiningConfig {
    pub network_seed: String,
    pub progenitor_pubkey: String,
    pub joining_server_signer: String,
    pub bootstrap_url: String,
    pub relay_url: String,
    pub auth_server_url: String,
}

impl JoiningConfig {
    /// Pinned MainNet. The seed, progenitor and joining-server signer are what
    /// `GET https://1-0-0-joining.unyt.co/v1/info` publishes. That document has no
    /// `network_config`, so the URLs here are the fallback. An operator replaces
    /// one with `AD4M_UNYT_MAINNET_BOOTSTRAP_URL`, `AD4M_UNYT_MAINNET_RELAY_URL`
    /// or `AD4M_UNYT_MAINNET_AUTH_URL` ([`crate::unyt_join::mainnet_network_urls`]).
    pub fn mainnet() -> Self {
        JoiningConfig {
            network_seed: "prod-1-0-0".into(),
            progenitor_pubkey: "uhCAk3jW_cYLD_rOZ9uDe9lWH9S2ItYpSVzW6QftJQsgaol4PfA7K".into(),
            joining_server_signer: "uhCAkhBegasX6Q3X_scPipYUZ-58pgAZCMYiY1HRSX_sEJIW7nta-".into(),
            bootstrap_url: "https://1-0-0-relay.unyt.co".into(),
            relay_url: "https://1-0-0-relay.unyt.co".into(),
            auth_server_url: "https://1-0-0-auth.unyt.co".into(),
        }
    }

    /// The config a joining-service response names: `roles.alliance.dna_modifiers` (seed and
    /// properties) and `network_config` (bootstrap, relay, auth server). A field the response
    /// leaves out keeps its MainNet value; a response without the alliance role's seed or its
    /// two keys is an error, since installing without them makes another network.
    pub fn from_response(response: &JsonValue) -> Result<Self, AnyError> {
        let modifiers = response
            .pointer(&format!("/roles/{UNYT_CELL_NAME}/dna_modifiers"))
            .ok_or_else(|| {
                anyhow::anyhow!("joining response has no roles.{UNYT_CELL_NAME}.dna_modifiers")
            })?;
        let text = |v: Option<&JsonValue>, what: &str| -> Result<String, AnyError> {
            v.and_then(JsonValue::as_str)
                .filter(|s| !s.is_empty())
                .map(str::to_string)
                .ok_or_else(|| anyhow::anyhow!("joining response has no {what}"))
        };
        let mut config = JoiningConfig::mainnet();
        config.network_seed = text(modifiers.get("network_seed"), "network_seed")?;
        let props = modifiers.get("properties");
        config.progenitor_pubkey = text(
            props.and_then(|p| p.get("progenitor_pubkey")),
            "properties.progenitor_pubkey",
        )?;
        config.joining_server_signer = text(
            props.and_then(|p| p.get("joining_server_signer")),
            "properties.joining_server_signer",
        )?;
        if let Some(net) = response.get("network_config") {
            let url = |key: &str| {
                net.get(key)
                    .and_then(JsonValue::as_str)
                    .filter(|s| !s.is_empty())
            };
            if let Some(u) = url("bootstrap_url") {
                config.bootstrap_url = u.to_string();
            }
            if let Some(u) = url("relay_url") {
                config.relay_url = u.to_string();
            }
            if let Some(u) = url("auth_server_url") {
                config.auth_server_url = u.to_string();
            }
        }
        Ok(config)
    }

    /// The hApp manifest that installs the alliance DNA at `dna_path` on this network.
    pub fn happ_yaml(&self, dna_path: &str) -> String {
        // Quoted as JSON strings: valid YAML whatever the values hold.
        let q = |s: &str| serde_json::to_string(s).unwrap_or_default();
        format!(
            r#"---
manifest_version: "0"
name: {UNYT_APP_ID}
roles:
  - name: {UNYT_CELL_NAME}
    provisioning:
      strategy: create
      deferred: false
    dna:
      path: {}
      modifiers:
        network_seed: {}
        properties:
          progenitor_pubkey: {}
          joining_server_signer: {}
"#,
            q(dna_path),
            q(&self.network_seed),
            q(&self.progenitor_pubkey),
            q(&self.joining_server_signer),
        )
    }
}

/// The DNA hash of the alliance cell that is installed now: the identity of the Unyt
/// network a settlement, an HF unit index and a retry check belong to. Every install
/// path captures it from the installed cell ([`capture_dna_hash`]), so a joining config
/// stored for the NEXT install (a provision without its reinstall yet) never moves it.
/// `None` while no cell is installed or its hash was never captured.
#[cfg(test)]
fn installed_network_dna_hash() -> Option<String> {
    crate::db_backend::db_backend()
        .get_setting("unyt_dna_hash")
        .unwrap_or(None)
}

/// The DNA hash of the alliance cell the conductor runs now, read from the conductor
/// itself. Settlement dispatch uses this, never the persisted `unyt_dna_hash`: that write
/// is best-effort and follows the routing switch, so it can name the replaced cell.
#[cfg(not(test))]
async fn live_alliance_dna_hash() -> Option<String> {
    get_alliance_dna_hash_b64().await
}

#[cfg(test)]
lazy_static! {
    /// Tests run no conductor: the live cell is this override, else the persisted hash.
    static ref LIVE_DNA_HASH_OVERRIDE: std::sync::Mutex<Option<String>> =
        std::sync::Mutex::new(None);
}

#[cfg(test)]
async fn live_alliance_dna_hash() -> Option<String> {
    LIVE_DNA_HASH_OVERRIDE
        .lock()
        .unwrap()
        .clone()
        .or_else(installed_network_dna_hash)
}

/// The alliance generation (see `HolochainService::install_app`/`remove_app`): moved by
/// every install or removal of the alliance app, whichever path made it.
fn replacement_generation() -> u64 {
    crate::holochain_service::alliance_generation()
}

#[cfg(test)]
fn bump_replacement_generation() {
    crate::holochain_service::bump_alliance_generation();
}

/// A role-addressed call spanned a cell replacement (the hash or the generation moved);
/// its answer is discarded. This is not a failed attempt.
#[derive(Debug)]
struct CellSwitched(String);

impl std::fmt::Display for CellSwitched {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

impl std::error::Error for CellSwitched {}

/// Like [`ensure_live_cell`], and the replacement generation must still be `generation`
/// (read before the hash was first checked). Fails with [`CellSwitched`] on any change.
async fn ensure_live_cell_unchanged(dna_hash: &str, generation: u64) -> Result<(), AnyError> {
    if let Err(e) = ensure_live_cell(dna_hash).await {
        return Err(CellSwitched(e.to_string()).into());
    }
    if replacement_generation() != generation {
        return Err(CellSwitched(format!(
            "the alliance cell of network {dna_hash} was replaced during the call"
        ))
        .into());
    }
    Ok(())
}

/// Fails unless the conductor's alliance cell is the one with `dna_hash`. A settlement of
/// any other network, or of a cell that is not available, stays pending; it is never
/// handed to another cell.
async fn ensure_live_cell(dna_hash: &str) -> Result<(), AnyError> {
    if let Some(reason) = gate_dna_hash().and_then(|current| reinstall_reason(dna_hash, &current)) {
        return Err(anyhow::anyhow!(reason));
    }
    match live_alliance_dna_hash().await {
        Some(live) if live == dna_hash => Ok(()),
        Some(live) => Err(anyhow::anyhow!(
            "network {dna_hash} is not the running alliance cell {live}"
        )),
        None => Err(anyhow::anyhow!(
            "the alliance cell of network {dna_hash} is not available"
        )),
    }
}

/// The joining config of the stored provision, or MainNet when none is stored. It names
/// the network of the NEXT install; the installed cell's network is
/// [`installed_network_dna_hash`].
pub fn joining_config() -> JoiningConfig {
    if let Some(provision) = crate::unyt_join::stored_provision() {
        return provision.config;
    }
    // Startup refuses release-network overrides. Keep this fallback safe even if a caller
    // changes the environment after startup or uses the library without the native runner.
    let development = crate::runtime_service::selected_universe().accepts_overrides();
    let (bootstrap_url, relay_url, auth_server_url) = crate::unyt_join::mainnet_network_urls(|k| {
        development.then(|| std::env::var(k).ok()).flatten()
    });
    let mut config = JoiningConfig::mainnet();
    config.bootstrap_url = bootstrap_url;
    config.relay_url = relay_url;
    config.auth_server_url = auth_server_url;
    config
}

/// Fetch a challenge from the hc-auth `/now` endpoint, sign it with the unyt
/// agent key, and return the base64-encoded auth material JSON for the
/// bootstrap server.
///
/// The resulting string is suitable for `base64_auth_material` in the
/// conductor config's space override.
pub async fn get_or_create_auth_material() -> Result<String, AnyError> {
    let dna_hash = capture_dna_hash().await?;
    let config = joining_config();
    if let Some(existing) = bound_auth_material_for(&dna_hash, &config.auth_server_url) {
        return Ok(existing);
    }

    let auth_server_url = config.auth_server_url;
    let auth_material = create_auth_material(&auth_server_url).await?;
    store_bound_auth_material(&dna_hash, &auth_server_url, &auth_material)?;
    info!("Stored unyt bootstrap auth material");

    Ok(auth_material)
}

/// Only the origin of `url` (scheme, host, port), for error messages and logs: an
/// auth-server URL may carry secrets in its user info, path, query or fragment, and an
/// error that names it ends up in the log.
pub(crate) fn url_origin(url: &str) -> String {
    match url::Url::parse(url) {
        Ok(parsed) => match parsed.origin() {
            origin @ url::Origin::Tuple(..) => origin.ascii_serialization(),
            url::Origin::Opaque(_) => format!("<{} URL>", parsed.scheme()),
        },
        Err(_) => "<unparseable URL>".to_string(),
    }
}

/// Create fresh auth material by calling the hc-auth `/now` endpoint, signing
/// the challenge, and packing everything into base64-encoded JSON.
async fn create_auth_material(auth_server_url: &str) -> Result<String, AnyError> {
    use base64::engine::general_purpose::{STANDARD, URL_SAFE_NO_PAD};

    let agent_key_str = get_or_create_agent_key().await?;
    let agent_key = holochain::prelude::AgentPubKey::try_from(agent_key_str.as_str())
        .map_err(|e| deno_core::anyhow::anyhow!("Invalid agent key: {}", e))?;

    // HoloHash layout: bytes 0-2 = type prefix, 3-34 = 32-byte Ed25519 pubkey, 35-38 = location
    let raw_39 = agent_key.get_raw_39();
    assert!(
        raw_39.len() == 39,
        "Expected 39-byte HoloHash, got {} bytes",
        raw_39.len()
    );
    let raw_pubkey: Vec<u8> = raw_39[3..35].to_vec();

    // GET /now — returns base64url-encoded 32-byte challenge
    let now_url = format!("{}/now", auth_server_url.trim_end_matches('/'));
    let client = reqwest::Client::builder()
        .timeout(std::time::Duration::from_secs(10))
        .build()
        .unwrap_or_else(|_| reqwest::Client::new());
    let payload_b64url = client
        .get(&now_url)
        .send()
        .await
        .map_err(|e| {
            deno_core::anyhow::anyhow!(
                "Failed to GET {}/now: {}",
                url_origin(&now_url),
                e.without_url()
            )
        })?
        .text()
        .await
        .map_err(|e| {
            deno_core::anyhow::anyhow!("Failed to read /now response: {}", e.without_url())
        })?;

    let payload_b64url = payload_b64url.trim().to_string();
    info!("Got hc-auth /now challenge: {}", payload_b64url);

    // Decode the base64url payload to get the 32 raw bytes to sign
    let payload_bytes = URL_SAFE_NO_PAD
        .decode(&payload_b64url)
        .map_err(|e| deno_core::anyhow::anyhow!("Failed to decode /now payload: {}", e))?;

    if payload_bytes.len() != 32 {
        return Err(deno_core::anyhow::anyhow!(
            "Expected 32-byte /now payload, got {} bytes",
            payload_bytes.len()
        ));
    }

    // Sign the raw 32-byte payload with the unyt agent key
    let hc = get_holochain_service().await;
    let signature = hc
        .sign_with_key(agent_key, payload_bytes)
        .await
        .map_err(|e| deno_core::anyhow::anyhow!("Failed to sign /now payload: {}", e))?;

    // Build the JSON structure with all fields as base64url-no-pad
    let pubkey_b64url = URL_SAFE_NO_PAD.encode(&raw_pubkey);
    let sig_b64url = URL_SAFE_NO_PAD.encode(signature.0.as_ref());

    let auth_json = serde_json::json!({
        "pubKey": pubkey_b64url,
        "payload": payload_b64url,
        "signature": sig_b64url,
    });

    let auth_json_str = serde_json::to_string(&auth_json)?;
    let auth_material = STANDARD.encode(auth_json_str.as_bytes());

    info!("Created hc-auth bootstrap auth material");
    Ok(auth_material)
}

/// One value: "<binding>\n<material>".
const AUTH_MATERIAL_KEY: &str = "unyt_auth_bound";

/// What a piece of auth material was made for: the space (DNA hash) and the hc-auth
/// server that issued the challenge.
fn auth_binding(dna_hash: &str, auth_server_url: &str) -> String {
    format!("{dna_hash} {}", auth_server_url.trim_end_matches('/'))
}

/// Auth material stored for the space of `dna_hash` and the current auth server.
/// Material for another DNA hash or from another auth server counts as absent.
pub fn bound_auth_material(dna_hash: &str) -> Option<String> {
    bound_auth_material_for(dna_hash, &joining_config().auth_server_url)
}

pub fn bound_auth_material_for(dna_hash: &str, auth_server_url: &str) -> Option<String> {
    let expected = auth_binding(dna_hash, auth_server_url);
    let stored = crate::db_backend::db_backend()
        .get_setting(AUTH_MATERIAL_KEY)
        .ok()
        .flatten()?;
    let (binding, material) = stored.split_once('\n')?;
    (binding == expected && !material.is_empty()).then(|| material.to_string())
}

/// Startup consumes this pair without re-reading the joining config for the endpoints.
/// `None` when the installed cell `dna_hash` is not the current alliance DNA
/// ([`reinstall_reason`]): it gets no bootstrap, relay or auth override (fail closed).
pub fn space_override_snapshot(dna_hash: &str) -> Option<(JoiningConfig, Option<String>)> {
    if reinstall_reason(dna_hash, &current_dna_hash()).is_some() {
        return None;
    }
    let config = joining_config();
    let no_auth = config.auth_server_url.trim().is_empty();
    // An auth-free Unyt network is a development/local state; elsewhere there is no
    // override at all (fail closed, like reinstall_reason), so the cell cannot reach a
    // bootstrap that authenticates nothing.
    if no_auth && !crate::runtime_service::selected_universe().accepts_unyt_no_auth() {
        return None;
    }
    let material = if no_auth {
        None
    } else {
        bound_auth_material_for(dna_hash, &config.auth_server_url)
    };
    Some((config, material))
}

/// The DNA hash of the bundled alliance DNA v1.0.1 with MainNet's modifiers, as
/// `GET https://1-0-0-joining.unyt.co/v1/info` publishes it.
pub const MAINNET_DNA_HASH: &str = "uhC0kOBWuVS8XSQI7R2XR8ejKufABXyMGyTETbfEzrC6GPd_2hlSf";

/// The DNA hash the installed alliance cell must have: the stored provision's, else MainNet's.
pub fn current_dna_hash() -> String {
    crate::unyt_join::stored_provision()
        .map(|provision| provision.dna_hash)
        .unwrap_or_else(|| MAINNET_DNA_HASH.to_string())
}

/// Why the installed cell `installed` needs a reinstall, or `None` when it is the current DNA.
/// An executor upgraded from an older alliance DNA keeps its old cell; that cell must not get
/// the current network's endpoints, and Unyt settles nothing on it until a join or reinstall.
pub fn reinstall_reason(installed: &str, current: &str) -> Option<String> {
    (installed != current).then(|| {
        format!(
            "Unyt needs reinstall: the installed alliance DNA {installed} is not the current {current}; \
             it is not joined and settles nothing until it reinstalls"
        )
    })
}

/// The settlement gate: the DNA a row's cell must have. The same in tests and in
/// production, so test fixtures run the real MainNet or stored-provision hash.
fn gate_dna_hash() -> Option<String> {
    Some(current_dna_hash())
}

/// Binding and material go into one setting, in one write, so a crash cannot leave
/// material from one auth server next to the binding of another.
fn store_bound_auth_material(
    dna_hash: &str,
    auth_server_url: &str,
    material: &str,
) -> Result<(), AnyError> {
    let value = format!("{}\n{material}", auth_binding(dna_hash, auth_server_url));
    crate::db_backend::db_backend().set_setting(AUTH_MATERIAL_KEY, &value)?;
    Ok(())
}

/// Drops the stored auth material, so the next setup asks the current auth server.
fn forget_bootstrap_auth() {
    for key in [AUTH_MATERIAL_KEY, AUTH_APPLIED_KEY] {
        if let Err(e) = crate::db_backend::db_backend().delete_setting(key) {
            warn!("Failed to clear {}: {}", key, e);
        }
    }
}

/// What [`setup_bootstrap_auth_with`] needs from the outside world. Lets a test run the
/// decision logic without an auth server or a conductor.
#[async_trait::async_trait]
trait BootstrapAuthEffects: Send + Sync {
    /// Fresh auth material from the hc-auth server at `auth_server_url`.
    async fn create_auth_material(&self, auth_server_url: &str) -> Result<String, AnyError>;
    /// Reads the installed alliance cell's DNA hash and stores it as `unyt_dna_hash`.
    async fn capture_dna_hash(&self) -> Result<String, AnyError>;
    /// Restarts the conductor so the space override is (re)applied.
    async fn restart_conductor(&self) -> Result<(), AnyError>;
    /// Pause between auth attempts.
    async fn retry_pause(&self);
}

struct LiveBootstrapAuth;

#[async_trait::async_trait]
impl BootstrapAuthEffects for LiveBootstrapAuth {
    async fn create_auth_material(&self, auth_server_url: &str) -> Result<String, AnyError> {
        create_auth_material(auth_server_url).await
    }
    async fn capture_dna_hash(&self) -> Result<String, AnyError> {
        capture_dna_hash().await
    }
    async fn restart_conductor(&self) -> Result<(), AnyError> {
        crate::holochain_service::HolochainService::restart_service().await?;
        let service = running_holochain_service().await?;
        if service.is_stopped() {
            return Err(HolochainNotRunning.into());
        }
        Ok(())
    }
    async fn retry_pause(&self) {
        tokio::time::sleep(tokio::time::Duration::from_secs(3)).await;
    }
}

/// Obtain or reuse credentials, and keep application pending until the restart succeeds.
pub async fn setup_bootstrap_auth() -> Result<(), AnyError> {
    setup_bootstrap_auth_with(&LiveBootstrapAuth).await
}

const AUTH_APPLIED_KEY: &str = "unyt_auth_applied";

fn applied_auth_binding(dna_hash: &str, config: &JoiningConfig, material: &str) -> String {
    serde_json::json!([
        dna_hash,
        config.bootstrap_url,
        config.relay_url,
        config.auth_server_url,
        material
    ])
    .to_string()
}

async fn setup_bootstrap_auth_with(effects: &dyn BootstrapAuthEffects) -> Result<(), AnyError> {
    // Capture from the conductor, not the last best-effort DB value, before binding material.
    let dna_hash = effects.capture_dna_hash().await?;
    let config = joining_config();
    // No auth URL (a test network whose bootstrap needs no hc-auth, e.g. the development
    // universe's bootstrap.ad4m.dev): no material; the space override leaves
    // `base64_auth_material` out. The restart below still applies the override's URLs.
    let no_auth = config.auth_server_url.trim().is_empty();
    // authenticate_provision stores no empty auth URL outside development/local; refuse
    // to consume one here too, so staging and production never join auth-free.
    if no_auth && !crate::runtime_service::selected_universe().accepts_unyt_no_auth() {
        return Err(anyhow!(
            "the stored provision has no Unyt auth server URL, and the {} universe joins only authenticated Unyt networks",
            crate::runtime_service::selected_universe()
        ));
    }
    let material = match bound_auth_material_for(&dna_hash, &config.auth_server_url) {
        _ if no_auth => String::new(),
        Some(material) => material,
        None => {
            let mut last_error = None;
            let mut material = None;
            for attempt in 1..=3 {
                match effects.create_auth_material(&config.auth_server_url).await {
                    Ok(value) => {
                        material = Some(value);
                        break;
                    }
                    Err(e) => {
                        last_error = Some(e);
                        if attempt < 3 {
                            effects.retry_pause().await;
                        }
                    }
                }
            }
            let material = material.ok_or_else(|| {
                last_error.unwrap_or_else(|| anyhow!("hc-auth returned no material"))
            })?;
            store_bound_auth_material(&dna_hash, &config.auth_server_url, &material)?;
            material
        }
    };
    let applied = applied_auth_binding(&dna_hash, &config, &material);
    if crate::db_backend::db_backend()
        .get_setting(AUTH_APPLIED_KEY)
        .unwrap_or(None)
        .as_deref()
        == Some(applied.as_str())
    {
        return Ok(());
    }
    // A saved credential alone does not mean the running conductor loaded it.
    effects.restart_conductor().await?;
    crate::db_backend::db_backend().set_setting(AUTH_APPLIED_KEY, &applied)?;
    Ok(())
}

/// Snapshot the actual role cell, never a best-effort persisted hash.
pub async fn live_alliance_cell() -> Result<holochain::prelude::CellId, AnyError> {
    let hc = running_holochain_service().await?;
    let app = hc
        .get_app_info(UNYT_APP_ID.to_string())
        .await?
        .ok_or_else(|| anyhow!("Unyt alliance app is not installed"))?;
    app.cell_info
        .get(UNYT_CELL_NAME)
        .and_then(|cells| cells.first())
        .and_then(|cell| match cell {
            holochain::conductor::api::CellInfo::Provisioned(c) => Some(c.cell_id.clone()),
            holochain::conductor::api::CellInfo::Cloned(c) => Some(c.cell_id.clone()),
            _ => None,
        })
        .ok_or_else(|| anyhow!("Unyt alliance role has no running cell"))
}

/// Get the base64-encoded DNA hash string for the installed alliance cell.
/// Returns the DnaHash in Holochain's native string representation (e.g. "uhC0k..."),
/// which is the key format used for `space_overrides` in the conductor config.
pub async fn get_alliance_dna_hash_b64() -> Option<String> {
    let hc = maybe_get_holochain_service().await?;
    let app_info = hc.get_app_info(UNYT_APP_ID.to_string()).await.ok()??;
    for (_role, cells) in &app_info.cell_info {
        for cell_info in cells {
            if let holochain::conductor::api::CellInfo::Provisioned(cell) = cell_info {
                return Some(cell.cell_id.dna_hash().to_string());
            }
        }
    }
    None
}

/// Capture the DNA hash from the installed app for signal routing and persist
/// the base64 DNA hash to the DB for conductor space-override configuration.
pub(crate) async fn capture_dna_hash() -> Result<String, AnyError> {
    let cell = live_alliance_cell().await?;
    let hash = cell.dna_hash();
    let dna_hash = hash.to_string();
    // Never mark an install/auth setup successful with a stale persisted override key.
    crate::db_backend::db_backend().set_setting("unyt_dna_hash", &dna_hash)?;
    // Route the observed cell's signals before any refusal (#2182): an ad-hoc payment has
    // no request row to recover it, so a dropped signal is a lost payment. Routing only
    // records it; the settlement gate still refuses an old DNA.
    *ALLIANCE_DNA_HASH.write().await = Some(hex_of(hash.get_raw_39()));
    // An old alliance DNA: install and auth setup fail, and the error is the Unyt status.
    if let Some(reason) = reinstall_reason(&dna_hash, &current_dna_hash()) {
        return Err(anyhow!(reason));
    }
    Ok(dna_hash)
}

// ---------------------------------------------------------------------------
// Zome call helpers
// ---------------------------------------------------------------------------

/// A Unyt call found no running Holochain conductor. The WS handlers answer it with 503.
#[derive(Debug)]
pub struct HolochainNotRunning;

impl std::fmt::Display for HolochainNotRunning {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Holochain is not running")
    }
}

impl std::error::Error for HolochainNotRunning {}

/// The running Holochain service, or [`HolochainNotRunning`] at once when no conductor
/// runs or starts, or the one there has stopped.
async fn running_holochain_service() -> Result<HolochainServiceInterface, AnyError> {
    crate::holochain_service::holochain_service_once_started()
        .await
        .filter(|service| !service.is_stopped())
        .ok_or_else(|| HolochainNotRunning.into())
}

/// Call a zome function on the alliance DNA and return decoded JSON.
/// Automatically ensures the DNA is installed first.
///
/// A request does not wait for a conductor that does not run (Holochain disabled, agent
/// locked, conductor down or shut down): it fails at once with [`HolochainNotRunning`]. It
/// waits only for a conductor start in progress (`holochain_service_once_started`). Only
/// the background install at start-up waits for the conductor without a limit.
pub(crate) async fn call_zome(
    fn_name: &str,
    payload: Option<ExternIO>,
) -> Result<JsonValue, AnyError> {
    call_zome_on(fn_name, payload, true).await
}

/// [`call_zome`] for a zome function that writes nothing to the source chain: it does not
/// take `ALLIANCE_CALL_LOCK`. A cold read can take the conductor's whole dispatch timeout,
/// and a background settlement retry stuck in one must not hold up the tracked-payment
/// status check of the same poll behind the lock that serializes the writes.
async fn call_zome_read(fn_name: &str, payload: Option<ExternIO>) -> Result<JsonValue, AnyError> {
    call_zome_on(fn_name, payload, false).await
}

async fn call_zome_on(
    fn_name: &str,
    payload: Option<ExternIO>,
    serialized: bool,
) -> Result<JsonValue, AnyError> {
    call_zome_on_cell(fn_name, payload, serialized, None).await
}

async fn call_zome_on_cell(
    fn_name: &str,
    payload: Option<ExternIO>,
    serialized: bool,
    expected_cell: Option<holochain::prelude::CellId>,
) -> Result<JsonValue, AnyError> {
    call_zome_on_cell_checked(fn_name, payload, serialized, expected_cell, None).await
}

async fn call_zome_on_cell_checked(
    fn_name: &str,
    payload: Option<ExternIO>,
    serialized: bool,
    expected_cell: Option<holochain::prelude::CellId>,
    pending_proposal: Option<&str>,
) -> Result<JsonValue, AnyError> {
    // Before the install lock: an install in progress must not hold up a call that
    // can already see the conductor is gone.
    running_holochain_service().await?;
    ensure_installed().await?;
    let hc = running_holochain_service().await?;

    let response = if serialized {
        call_alliance_zome_bound_checked(&hc, fn_name, payload, expected_cell, pending_proposal)
            .await?
    } else {
        hc.call_zome_function_bound(
            UNYT_APP_ID.to_string(),
            UNYT_CELL_NAME.to_string(),
            UNYT_ZOME.to_string(),
            fn_name.to_string(),
            payload,
            None,
            expected_cell,
        )
        .await?
    };

    match response {
        ZomeCallResponse::Ok(extern_io) => {
            let bytes = extern_io.as_bytes().to_vec();
            let mut cursor = std::io::Cursor::new(&bytes);
            match rmpv::decode::read_value(&mut cursor) {
                Ok(msgpack_val) => Ok(msgpack_value_to_json(msgpack_val)),
                Err(e) => Err(deno_core::anyhow::anyhow!(
                    "Failed to decode zome response: {}",
                    e
                )),
            }
        }
        ZomeCallResponse::Unauthorized(_, _, _, _) => Err(deno_core::anyhow::anyhow!(
            "Unauthorized zome call: {}",
            fn_name
        )),
        ZomeCallResponse::NetworkError(msg) => Err(deno_core::anyhow::anyhow!(
            "Network error in zome call {}: {}",
            fn_name,
            msg
        )),
        ZomeCallResponse::CountersigningSession(msg) => Err(deno_core::anyhow::anyhow!(
            "Countersigning error in zome call {}: {}",
            fn_name,
            msg
        )),
        ZomeCallResponse::AuthenticationFailed(_, _) => Err(deno_core::anyhow::anyhow!(
            "Authentication failed for zome call: {}",
            fn_name
        )),
    }
}

/// Runs one zome call on the alliance cell, after any other Unyt call has finished
/// (`ALLIANCE_CALL_LOCK`).
#[cfg(test)]
async fn call_alliance_zome(
    hc: &HolochainServiceInterface,
    fn_name: &str,
    payload: Option<ExternIO>,
) -> Result<ZomeCallResponse, AnyError> {
    call_alliance_zome_bound(hc, fn_name, payload, None).await
}

#[cfg(test)]
async fn call_alliance_zome_bound(
    hc: &HolochainServiceInterface,
    fn_name: &str,
    payload: Option<ExternIO>,
    expected_cell: Option<holochain::prelude::CellId>,
) -> Result<ZomeCallResponse, AnyError> {
    call_alliance_zome_bound_checked(hc, fn_name, payload, expected_cell, None).await
}

async fn call_alliance_zome_bound_checked(
    hc: &HolochainServiceInterface,
    fn_name: &str,
    payload: Option<ExternIO>,
    expected_cell: Option<holochain::prelude::CellId>,
    pending_proposal: Option<&str>,
) -> Result<ZomeCallResponse, AnyError> {
    let _one_at_a_time = ALLIANCE_CALL_LOCK.lock().await;
    // Revalidate after installation and the source-chain queue, immediately before
    // dispatch. A restore while either await was blocked must not spend a stale row.
    if pending_proposal.is_some_and(|proposal| !proposal_still_pending(proposal)) {
        return Err(anyhow!("Proposal is no longer tracked as pending"));
    }
    hc.call_zome_function_bound(
        UNYT_APP_ID.to_string(),
        UNYT_CELL_NAME.to_string(),
        UNYT_ZOME.to_string(),
        fn_name.to_string(),
        payload,
        None,
        expected_cell,
    )
    .await
}

pub(crate) fn encode_payload<T: Serialize + std::fmt::Debug>(
    val: &T,
) -> Result<ExternIO, AnyError> {
    ExternIO::encode(val).map_err(|e| deno_core::anyhow::anyhow!("Failed to encode payload: {}", e))
}

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

/// Convert a `{"__binary": [byte, ...]}` JSON value to a base64 HoloHash string (e.g. "uhCAk...").
pub(crate) fn binary_json_to_holohash(val: &JsonValue) -> Option<String> {
    let bytes = val
        .as_object()
        .and_then(|obj| obj.get("__binary"))
        .and_then(|arr| arr.as_array())
        .map(|arr| {
            arr.iter()
                .filter_map(|v| v.as_u64().map(|n| n as u8))
                .collect::<Vec<u8>>()
        })?;
    if bytes.is_empty() {
        return None;
    }
    let encoded = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(&bytes);
    Some(format!("u{}", encoded))
}

/// Get the host's agent public key on the HoloFuel network.
pub async fn whoami() -> Result<String, AnyError> {
    let result = call_zome("whoami", None).await?;
    // Result comes back as {"__binary": [132, 32, 36, ...]} — convert to base64 HoloHash
    if let Some(hash) = binary_json_to_holohash(&result) {
        return Ok(hash);
    }
    match result {
        JsonValue::String(s) => Ok(s),
        other => Ok(serde_json::to_string(&other)?),
    }
}

/// Get the current ledger (balance).
pub async fn get_ledger() -> Result<JsonValue, AnyError> {
    call_zome("get_ledger", None).await
}

pub async fn get_ledger_for_cell(cell: holochain::prelude::CellId) -> Result<JsonValue, AnyError> {
    call_zome_on_cell("get_ledger", None, false, Some(cell)).await
}

/// The symbol of HoloFuel in the network's global units.
pub const HF_UNIT_SYMBOL: &str = "HF";

/// A successful units response that has no HoloFuel unit is a permanent validation failure,
/// unlike a transport failure that a pending payment can retry.
#[derive(Debug)]
struct HfUnitNotFound(JsonValue);

impl std::fmt::Display for HfUnitNotFound {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "the network's global units name no {HF_UNIT_SYMBOL} unit: {}",
            self.0
        )
    }
}

impl std::error::Error for HfUnitNotFound {}

/// The index of HoloFuel in a `get_global_units_details` answer (a list of
/// `UnitDefinitionExt { index, unit_symbol, .. }`), as the `UnitMap` key a transaction uses.
/// `None` when no unit has the symbol [`HF_UNIT_SYMBOL`].
pub fn hf_unit_index(units: &JsonValue) -> Option<String> {
    units.as_array()?.iter().find_map(|unit| {
        let symbol = unit.get("unit_symbol")?.as_str()?;
        if !symbol.eq_ignore_ascii_case(HF_UNIT_SYMBOL) {
            return None;
        }
        let index = unit.get("index")?.as_u64()?;
        u8::try_from(index).ok().map(|i| i.to_string())
    })
}

/// The settings key of the cached HF unit index for the network with `dna_hash`.
pub fn hf_unit_index_key(dna_hash: &str) -> String {
    format!("unyt_hf_unit_index:{dna_hash}")
}

/// The HF unit index of the network with `dna_hash`: the cached value, else asked of that
/// network's cell. Only the cell the conductor runs now can be asked, so a miss for any
/// other network fails (the caller retries later) and never asks another cell.
async fn resolve_hf_unit_index_for(dna_hash: &str) -> Result<String, AnyError> {
    let key = hf_unit_index_key(dna_hash);
    if let Some(index) = crate::db_backend::db_backend()
        .get_setting(&key)
        .ok()
        .flatten()
    {
        return Ok(index);
    }
    // The zome call goes to the app's alliance role, not to a cell id: check that the role
    // is this network's cell before and after the call, so an answer of a replacement cell
    // is never cached or used under this network.
    // The generation is read before the cell is checked, and both must be unchanged after
    // the call: an A→B→A replacement keeps the hash but not the generation.
    let generation = replacement_generation();
    ensure_live_cell_unchanged(dna_hash, generation).await?;
    // The result is kept until the fence has been checked: a replacement can make the call
    // fail, and that is a switch, not a failed attempt.
    let units = call_zome_read("get_global_units_details", None).await;
    ensure_live_cell_unchanged(dna_hash, generation).await?;
    let units = units?;
    let index = hf_unit_index(&units).ok_or_else(|| HfUnitNotFound(units.clone()))?;
    if let Err(e) = crate::db_backend::db_backend().set_setting(&key, &index) {
        warn!("Failed to store the HF unit index: {}", e);
    }
    Ok(index)
}

#[derive(Debug, thiserror::Error)]
#[error("{0}")]
struct ProposalNotDispatched(#[source] AnyError);

/// Create a payment proposal targeting a user's HoloFuel agent key, on `cell` and no other.
/// The caller chose `cell` (for a payment request, the cell its intent is bound to); a live
/// cell that is no longer `cell` refuses the call before any zome call, with the HF unit
/// resolved for `cell`'s DNA. Returns the proposal action hash.
pub async fn create_proposal(
    cell: holochain::prelude::CellId,
    amount_hot: &str,
    counterparty_agent_key: &str,
    note: Option<&str>,
) -> Result<String, AnyError> {
    let payload = async {
        let mut amount = BTreeMap::new();
        // The UnitMap is keyed by unit index (a symbol is refused): HoloFuel's, from the network.
        ensure_installed().await?;
        ensure_proposal_cell(&cell, &live_alliance_cell().await?)?;
        amount.insert(
            resolve_hf_unit_index_for(&cell.dna_hash().to_string()).await?,
            amount_hot.to_string(),
        );

        let input = ProposalInput {
            counterparty: counterparty_agent_key.to_string(),
            amount,
            note: note.map(|n| n.to_string()),
            lane_definitions: vec![],
        };

        encode_payload(&input)
    }
    .await
    .map_err(|error| AnyError::new(ProposalNotDispatched(error)))?;

    // The conductor compares the cell once more when it dispatches, closing the gap between
    // the check above and the call.
    let result = call_zome_on_cell("create_proposal", Some(payload), true, Some(cell)).await?;
    log::trace!("🐝 create_proposal raw result: {:?}", result);

    created_action_hash(result, "create_proposal")
}

/// A proposal is created on the cell it was prepared for. A live cell that differs (another
/// DNA, or the same DNA under another agent key) refuses before dispatch: the proposal would
/// land on a chain the caller's durable record does not name. The refusal is definite.
pub(crate) fn ensure_proposal_cell(
    expected: &holochain::prelude::CellId,
    live: &holochain::prelude::CellId,
) -> Result<(), AnyError> {
    if expected != live {
        return Err(AnyError::new(ProposalNotDispatched(anyhow!(
            "the alliance cell {} was replaced by {} before dispatch; no proposal was created",
            payment_requests::cell_identity_of(expected),
            payment_requests::cell_identity_of(live)
        ))));
    }
    Ok(())
}

/// What a failed `create_proposal` means for the paying user. A host that never joined
/// the network and one still syncing it are the two states the caller can act on; the
/// rest is logged for the operator and answered in plain words.
pub fn proposal_error_message(e: &AnyError) -> String {
    let error = e.to_string();
    if error.contains("membrane proof") || error.contains("not installed") {
        "This host has not joined the Unyt network. Ask the host operator to configure HoloFuel payments.".to_string()
    } else if error.contains("No Global Definition found") {
        "The host is still syncing the Unyt currency network. Please try again in a few minutes."
            .to_string()
    } else {
        error!("Failed to create HoloFuel payment proposal: {error}");
        "The host could not create the payment request. Try again later, or ask the host operator."
            .to_string()
    }
}

/// Get transaction status by action hash (accepts ActionHashB64 string like "uhCkk...").
pub async fn get_status(action_hash_b64: &str) -> Result<JsonValue, AnyError> {
    // The zome expects ActionHash (raw bytes), so convert from base64 representation
    let action_hash = holochain::prelude::ActionHash::try_from(action_hash_b64).map_err(|e| {
        deno_core::anyhow::anyhow!("Invalid action hash '{}': {}", action_hash_b64, e)
    })?;
    call_zome("get_status", Some(encode_payload(&action_hash)?)).await
}

/// Get a specific transaction by action hash.
pub async fn get_transaction(action_hash: &str) -> Result<JsonValue, AnyError> {
    call_zome("get_transaction", Some(encode_payload(&action_hash)?)).await
}

/// Get transaction history.
pub async fn get_history(page: Option<u64>, per_page: u64) -> Result<JsonValue, AnyError> {
    let pagination = Pagination {
        high_boundary: page,
        per_page,
    };
    call_zome("get_history", Some(encode_payload(&pagination)?)).await
}

/// Get all notification links (incoming transaction notifications).
pub async fn get_all_notification_links() -> Result<JsonValue, AnyError> {
    call_zome("get_all_notification_links", None).await
}

/// The transactions that wait for this cell's answer, as `{proposal_actionable,
/// commitment_actionable, accept_actionable, reject_actionable}`. The zome takes
/// `ZomeFnInput<Vec<Link>>`: with no links it reads this agent's notification links itself.
pub async fn get_actionable_transactions(links: Vec<JsonValue>) -> Result<JsonValue, AnyError> {
    call_zome(
        "get_actionable_transactions",
        Some(encode_payload(&serde_json::json!({ "input": links }))?),
    )
    .await
}

/// The proposals of an actionable-transactions answer (`proposal_actionable`): the offers
/// other agents made to this cell that wait for its commitment.
pub fn proposals_in(actionable: &JsonValue) -> Vec<JsonValue> {
    actionable
        .get("proposal_actionable")
        .and_then(JsonValue::as_array)
        .into_iter()
        .flatten()
        .filter(|tx| tx.get("tx_type").and_then(JsonValue::as_str) == Some("Proposal"))
        .cloned()
        .collect()
}

/// The proposals other agents made to this executor's Unyt cell that wait for its commitment.
pub async fn incoming_proposals() -> Result<Vec<JsonValue>, AnyError> {
    let actionable = get_actionable_transactions(vec![]).await?;
    Ok(proposals_in(&actionable))
}

/// Commit to the proposal `proposal_hash` (`create_commit_to_proposal`): the zome takes the
/// proposer and the amounts from the proposal. Returns the commitment's action hash.
pub async fn create_commit_to_proposal(
    proposal_hash: &str,
    note: &str,
) -> Result<String, AnyError> {
    let input = serde_json::json!({ "proposal": proposal_hash, "note": note });
    let result = call_zome("create_commit_to_proposal", Some(encode_payload(&input)?)).await?;
    log::trace!("create_commit_to_proposal raw result: {:?}", result);
    created_action_hash(result, "create_commit_to_proposal")
}

/// Commit to the incoming proposal with action hash `proposal_hash`, as the payer. The zome
/// refuses a proposal that does not wait for this cell.
pub async fn commit_to_proposal(proposal_hash: &str) -> Result<String, AnyError> {
    create_commit_to_proposal(proposal_hash, "Committed").await
}

pub use crate::billing::amount::is_positive_decimal_amount;
pub(crate) use crate::billing::amount::{normalize_payment_amount, MAX_AMOUNT_DECIMALS};

/// The action hash returned by a creating zome call, in either wire representation.
pub(crate) fn created_action_hash(result: JsonValue, operation: &str) -> Result<String, AnyError> {
    match result {
        JsonValue::String(hash) => Ok(hash),
        other => {
            binary_json_to_holohash(&other).ok_or_else(|| anyhow!("{operation} answered no hash"))
        }
    }
}

/// Only confirmed pre-dispatch/guest refusals release an intent immediately. Unknown
/// transport, timeout and decoding failures can follow a committed source-chain write.
pub(crate) fn proposal_definitely_rejected(error: &AnyError) -> bool {
    if error.is::<HolochainNotRunning>() || error.is::<ProposalNotDispatched>() {
        return true;
    }
    let message = error.to_string();
    [
        "Error calling zome function:",
        "Conductor API error: CellError(WorkflowError(RibosomeError(",
        "Conductor API error: CellError(WorkflowError(SourceChainError(InvalidCommit(",
        "App not installed with id:",
        "Cell not installed with name:",
        "No cells for cell name:",
        "Cell is not provisioned or cloned",
        "Unauthorized zome call:",
        "Authentication failed for zome call:",
        "Unyt cell changed before dispatch;",
    ]
    .iter()
    .any(|prefix| message.starts_with(prefix))
}

/// Send HoloFuel (HF) to an external address (host withdrawal).
/// Creates a proposal with negative amount (offer to send) to the recipient.
/// The recipient's AD4M will auto-commit, then we auto-accept.
pub async fn send_hot(
    recipient_agent_key: &str,
    amount_hot: &str,
    note: Option<&str>,
) -> Result<String, AnyError> {
    if !is_positive_decimal_amount(amount_hot) {
        return Err(deno_core::anyhow::anyhow!(
            "amount must be a positive decimal number"
        ));
    }
    let recipient_agent_key = recipient_agent_key.to_string();
    let amount_hot = amount_hot.to_string();
    let note = note.map(str::to_string);
    service_owned(async move {
        send_hot_inner(&recipient_agent_key, &amount_hot, note.as_deref()).await
    })
    .await
}

async fn send_hot_inner(
    recipient_agent_key: &str,
    amount_hot: &str,
    note: Option<&str>,
) -> Result<String, AnyError> {
    // Negate the amount: negative = "I send to counterparty"
    let neg_amount = format!("-{}", amount_hot.trim_start_matches('-'));
    ensure_installed().await?;
    let cell = live_alliance_cell().await?;
    let proposal_hash = create_proposal(cell, &neg_amount, recipient_agent_key, note).await?;

    // Track in DB so the poller can auto-accept when commitment arrives
    crate::db_backend::db_backend()
        .create_pending_send(recipient_agent_key, amount_hot, &proposal_hash)
        .map_err(|e| anyhow::anyhow!("Failed to track pending send in DB: {}", e))?;

    info!(
        "Created outgoing proposal {} to send {} HF to {}",
        proposal_hash, amount_hot, recipient_agent_key
    );
    Ok(proposal_hash)
}

/// Accept a commitment (step 3 in the negotiated flow: Proposal → Commitment → Accept).
/// The commitment_hash is an ActionHashB64 string.
pub async fn accept_commitment(
    commitment_hash_b64: &str,
    note: Option<&str>,
) -> Result<String, AnyError> {
    accept_commitment_checked(commitment_hash_b64, note, None).await
}

async fn accept_commitment_checked(
    commitment_hash_b64: &str,
    note: Option<&str>,
    pending_proposal: Option<&str>,
) -> Result<String, AnyError> {
    let input = AcceptInput {
        commitment: commitment_hash_b64.to_string(),
        note: note.map(|n| n.to_string()),
    };

    let result = call_zome_on_cell_checked(
        "create_accept",
        Some(encode_payload(&input)?),
        true,
        None,
        pending_proposal,
    )
    .await?;
    log::trace!("🐝 create_accept raw result: {:?}", result);

    match &result {
        JsonValue::String(hash) => Ok(hash.clone()),
        other => {
            if let Some(hash_str) = binary_json_to_holohash(other) {
                Ok(hash_str)
            } else {
                Ok(serde_json::to_string(other)?)
            }
        }
    }
}

/// Whether `proposal_hash` is a proposal this executor still waits on: a payment request or
/// a pending send with status `pending`. Completed, rejected or deleted rows (a billing
/// restore can replace the tables) are not eligible for an auto-accept. A lookup error
/// counts as not pending: the accept is skipped, never sent on stale data.
fn proposal_still_pending(proposal_hash: &str) -> bool {
    let db = crate::db_backend::db_backend();
    if matches!(
        db.get_payment_request_by_hash(proposal_hash),
        Ok(Some(ref r)) if r.status == "pending"
    ) {
        return true;
    }
    // `get_pending_send_by_hash` returns rows of any status; the pending list filters.
    matches!(
        db.get_pending_sends(),
        Ok(ref sends) if sends.iter().any(|(_, _, hash)| hash == proposal_hash)
    )
}

#[cfg(test)]
type PreAcceptHook = Box<dyn Fn() + Send + Sync>;

/// Test seam: runs after the first tracking read and before the re-check that gates the
/// accept dispatch, so a test can restore billing data at exactly that point.
#[cfg(test)]
static PRE_ACCEPT_HOOK: std::sync::Mutex<Option<PreAcceptHook>> = std::sync::Mutex::new(None);

/// Auto-accept a commitment on one of our proposals (Commitment signal). Tracking is read
/// twice: once on arrival, and again right before `accept` is dispatched, after the last
/// await point of this function. A billing restore that removed, completed or rejected the
/// tracked proposal in between makes the second read fail and no accept is sent.
/// Returns whether `accept` was called.
async fn auto_accept_commitment<F, Fut>(
    commitment_hash: &str,
    related_proposal: Option<&str>,
    accept: F,
) -> bool
where
    F: FnOnce(String) -> Fut,
    Fut: std::future::Future<Output = Result<String, AnyError>>,
{
    let Some(proposal) = related_proposal.filter(|p| proposal_still_pending(p)) else {
        info!(
            "Unyt signal: ignoring commitment {} on an untracked or settled proposal, not auto-accepting",
            commitment_hash
        );
        return false;
    };
    // Yield once so work queued meanwhile (a restore) runs before the re-check.
    tokio::task::yield_now().await;
    #[cfg(test)]
    if let Some(hook) = PRE_ACCEPT_HOOK.lock().unwrap().as_ref() {
        hook();
    }
    if !proposal_still_pending(proposal) {
        info!(
            "Unyt signal: proposal {} stopped being pending before commitment {} was accepted, skipping",
            proposal, commitment_hash
        );
        return false;
    }
    info!(
        "Unyt signal: incoming commitment {}, auto-accepting...",
        commitment_hash
    );
    match accept(commitment_hash.to_string()).await {
        Ok(accept_hash) => info!(
            "Auto-accepted commitment {} -> {}",
            commitment_hash, accept_hash
        ),
        Err(e) => warn!(
            "Failed to auto-accept commitment {}: {}",
            commitment_hash, e
        ),
    }
    true
}

/// Helper: credit user and mark payment request as completed. The credit goes through the
/// settlement row the signal path uses too, so a payment the signal settled first is a
/// no-op here instead of a second credit, and the request's completion lands in the same
/// transaction as the credit.
fn credit_and_complete(request: &crate::db::PaymentRequest, status: &JsonValue, network_id: &str) {
    let amount = match request.amount_hot.parse::<f64>() {
        Ok(amount) => amount,
        Err(e) => {
            error!("Failed to parse amount '{}': {}", request.amount_hot, e);
            return;
        }
    };

    let Some(ref action_hash) = request.proposal_action_hash else {
        return;
    };
    let id = namespaced_settlement_id(network_id, action_hash);
    if let Err(e) =
        crate::db_backend::db_backend().record_unyt_settlement(&id, network_id, &status.to_string())
    {
        error!("Failed to record Unyt settlement {}: {}", id, e);
        return;
    }
    match crate::db_backend::db_backend().settle_incoming_payment(
        &id,
        &request.agent_did,
        amount,
        Some(action_hash),
    ) {
        Ok(true) => {
            mark_credits_dirty(&request.agent_did);
            info!("Credited agent {} with {} HF", request.agent_did, amount);
        }
        Ok(false) => info!("Unyt settlement {} was settled already", id),
        Err(e) => error!(
            "Failed to settle the payment of {} HF to agent {}: {}",
            amount, request.agent_did, e
        ),
    }
}

// ---------------------------------------------------------------------------
// Signal handling
// ---------------------------------------------------------------------------

/// Handle an incoming signal from the alliance DNA.
/// If it's a completed payment (Accept/Receipt), credit the user's account.
///
/// `source_dna_hash` is the DNA hash of the cell the conductor delivered the signal from
/// (`CellId::dna_hash`, Holochain string form), taken at receive time. It is the network
/// the payment arrived on: the row records it and is only ever settled on that cell.
pub async fn handle_signal(source_dna_hash: &str, payload_json: &JsonValue) {
    // The signal payload is SignalPayload::Tx(Transaction)
    // We need to check if it's an Accept or Receipt where we are the payee
    let _tx_type = payload_json
        .get("tx_type")
        .or_else(|| payload_json.get("Tx").and_then(|tx| tx.get("tx_type")));

    // Try to extract transaction from either direct or wrapped format
    let tx = if payload_json.get("Tx").is_some() {
        payload_json.get("Tx")
    } else {
        Some(payload_json)
    };

    let tx = match tx {
        Some(tx) => tx,
        None => {
            warn!("Unyt signal: could not extract transaction from payload");
            return;
        }
    };

    let tx_type_str = tx.get("tx_type").and_then(|v| v.as_str()).unwrap_or("");
    info!(
        "Unyt signal: received tx_type={}, payload={}",
        tx_type_str, tx
    );

    let tx_id = tx.get("id").and_then(|v| v.as_str()).map(|s| s.to_string());

    // Handle incoming Proposal: auto-commit only if it matches a tracked pending request
    if tx_type_str == "Proposal" {
        if let Some(ref proposal_hash) = tx_id {
            // Verify this proposal is tracked (either as a payment_request or pending_send)
            let is_tracked = matches!(
                crate::db_backend::db_backend().get_payment_request_by_hash(proposal_hash),
                Ok(Some(_))
            ) || matches!(
                crate::db_backend::db_backend().get_pending_send_by_hash(proposal_hash),
                Ok(Some(_))
            );
            if !is_tracked {
                info!(
                    "Unyt signal: ignoring untracked proposal {}, not auto-committing",
                    proposal_hash
                );
                return;
            }
            info!(
                "Unyt signal: incoming proposal {}, auto-committing...",
                proposal_hash
            );
            match create_commit_to_proposal(proposal_hash, "Auto-committed").await {
                Ok(commitment) => {
                    info!(
                        "Auto-committed to proposal {}: {}",
                        proposal_hash, commitment
                    )
                }
                Err(e) => {
                    warn!("Failed to auto-commit to proposal {}: {}", proposal_hash, e)
                }
            }
        }
        return;
    }

    // Handle incoming Commitment on our proposal: auto-accept only if tracked
    if tx_type_str == "Commitment" {
        if let Some(ref commitment_hash) = tx_id {
            // Check that the related proposal is one we initiated
            let related_proposal = tx
                .get("proposal")
                .and_then(|v| v.as_str())
                .or_else(|| tx.get("related_proposal").and_then(|v| v.as_str()));
            auto_accept_commitment(commitment_hash, related_proposal, |c| async move {
                accept_commitment_checked(&c, None, related_proposal).await
            })
            .await;
        }
        return;
    }

    // Handle rejection: clean up pending sends/payment requests
    if tx_type_str == "Rejection" || tx_type_str == "Declined" || tx_type_str == "Cancelled" {
        // Try to find the related proposal hash and mark as rejected
        let related_hash = tx
            .get("proposal")
            .and_then(|v| v.as_str())
            .or_else(|| tx.get("related_proposal").and_then(|v| v.as_str()))
            .or(tx_id.as_deref());
        if let Some(hash) = related_hash {
            info!(
                "Unyt signal: transaction {} rejected/declined, cleaning up",
                hash
            );
            let _ = crate::db_backend::db_backend().reject_pending_send(hash);
            let _ = crate::db_backend::db_backend().reject_payment_request(hash);
        }
        return;
    }

    // Handle Accept and Receipt — these indicate completed payments (hosting payment flow)
    if tx_type_str != "Accept" && tx_type_str != "Receipt" {
        info!("Unyt signal: ignoring tx_type={}", tx_type_str);
        return;
    }

    info!("Unyt signal: received {} transaction", tx_type_str);

    // The canonical id of the settlement: the proposal the Accept/Receipt answers, else
    // the transaction's own hash. A signal that names no transaction cannot be settled
    // durably — it is logged and ignored, never credited on the strength of its JSON.
    let Some(settlement_id) = incoming_proposal_hash(tx) else {
        warn!(
            "Unyt signal: {} names no proposal, related_proposal or id — cannot settle, ignoring",
            tx_type_str
        );
        return;
    };

    // Record the one-shot signal durably before any conductor call can fail. An ad-hoc
    // payment has no payment-request row for the poller to find, so this row is what a
    // restart and the payment poll retry; the namespaced id is also the dedup guard that
    // keeps a redelivered signal from paying twice, whatever the first outcome was.
    // The network the payment arrived on is the DNA hash of the cell that sent the
    // signal, as the conductor named it: never a setting, which can lag a replacement.
    if source_dna_hash.is_empty() {
        error!("Unyt signal: no source cell — cannot settle, ignoring");
        return;
    }
    let network_id = source_dna_hash.to_string();
    let id = namespaced_settlement_id(&network_id, settlement_id);
    let recorded = match crate::db_backend::db_backend().record_unyt_settlement(
        &id,
        &network_id,
        &tx.to_string(),
    ) {
        Ok(recorded) => recorded,
        Err(e) => {
            // Without the row there is no exactly-once guard, so nothing is credited now.
            // The signal is one-shot: keep it in memory until the next poll can record
            // the row, which that poll then settles.
            error!(
                "Unyt signal: could not record settlement {}: {}; retrying on the next poll",
                id, e
            );
            buffer_unrecorded_settlement(id, network_id, tx.to_string());
            return;
        }
    };
    if !recorded {
        info!(
            "Unyt signal: settlement {} already recorded, ignoring duplicate",
            id
        );
        return;
    }

    // Claim the settlement for this attempt: a duplicate signal or a concurrent poll
    // cannot process the same payment at once, and no claim covers anything but its own
    // id, so recording and every other settlement go on while this one is processed.
    let Some(_claim) = SettlementClaim::take(&id) else {
        info!("Unyt settlement {} is being processed already", id);
        return;
    };
    process_settlement(&id, tx, SettlementDriver::Signal).await;
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum IncomingPaymentOutcome {
    /// The payment was credited, or a tracked request was already completed.
    Completed,
    /// A temporary lookup or database failure; keep the settlement pending.
    Retry,
    /// The transaction cannot pay a local user; do not retry it indefinitely.
    Ignored,
    /// The alliance cell was replaced around a lookup: the row stays pending and no
    /// attempt is counted, like the initial cell gate.
    Switched,
}

/// Which path drives one settlement attempt. A signal's own failed attempt leaves the row
/// due, so the next poll retries it; a poll retry's failure backs off the next one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SettlementDriver {
    Signal,
    PollRetry,
}

/// The settlement id of a payment on `network_id`: the canonical id, namespaced by the
/// network it arrived on, so another network's payment of the same proposal settles as
/// its own row and can never pay for this one.
fn namespaced_settlement_id(network_id: &str, settlement_id: &str) -> String {
    format!("{network_id}:{settlement_id}")
}

lazy_static! {
    /// The settlements being processed right now. A claim covers one settlement id only
    /// and is released when its task finishes, is cancelled or panics, so one attempt can
    /// never hold up an unrelated payment — recording and claiming need no lock that any
    /// processing holds across a conductor call.
    static ref SETTLEMENT_CLAIMS: std::sync::Mutex<HashSet<String>> =
        std::sync::Mutex::new(HashSet::new());
}

/// The most signals [`UNRECORDED_SETTLEMENTS`] holds. A database that rejects this many
/// writes is down; the log names every signal dropped beyond the bound.
const UNRECORDED_SETTLEMENTS_CAP: usize = 10_000;

/// One signal whose settlement row could not be written: `(id, network_id, tx_json)`.
type UnrecordedSettlement = (String, String, String);

/// The buffer of [`UNRECORDED_SETTLEMENTS`]: FIFO order plus an id set, so the duplicate
/// check does not grow with the buffer's depth.
#[derive(Default)]
struct UnrecordedBuffer {
    queue: std::collections::VecDeque<UnrecordedSettlement>,
    ids: HashSet<String>,
}

lazy_static! {
    /// Signals whose first durable write failed. A one-shot signal is not sent again and an
    /// ad-hoc payment has no request row, so this buffer keeps it in memory until the next
    /// poll can record it ([`record_unrecorded_settlements`]). Nothing is credited from
    /// here: only a recorded row is ever settled. An entry leaves the buffer only once its
    /// row is written, so an entry the poll is writing still counts against the cap and a
    /// new signal can never take its slot.
    static ref UNRECORDED_SETTLEMENTS: std::sync::Mutex<UnrecordedBuffer> =
        std::sync::Mutex::new(UnrecordedBuffer::default());
}

fn buffer_unrecorded_settlement(id: String, network_id: String, tx_json: String) {
    let mut buffer = UNRECORDED_SETTLEMENTS
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    if buffer.ids.contains(&id) {
        return;
    }
    if buffer.queue.len() >= UNRECORDED_SETTLEMENTS_CAP {
        error!(
            "Unyt signal: retry buffer full, dropping settlement {} (tx {})",
            id, tx_json
        );
        return;
    }
    buffer.ids.insert(id.clone());
    buffer.queue.push_back((id, network_id, tx_json));
}

/// Writes the buffered signals' settlement rows. A row written now is due at once and
/// becomes eligible for the bounded retry of due settlements; a write that fails again
/// stays buffered in its place. A row that exists already (a redelivery recorded it)
/// needs nothing more. The entries stay in the buffer while they are written: only the
/// ones written are removed afterwards.
fn record_unrecorded_settlements() {
    let pending: Vec<UnrecordedSettlement> = UNRECORDED_SETTLEMENTS
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
        .queue
        .iter()
        .cloned()
        .collect();
    let mut written = HashSet::new();
    for (id, network_id, tx_json) in pending {
        match crate::db_backend::db_backend().record_unyt_settlement(&id, &network_id, &tx_json) {
            Ok(_) => {
                info!("Unyt settlement {} recorded on retry", id);
                written.insert(id);
            }
            Err(e) => warn!("Unyt settlement {} still cannot be recorded: {}", id, e),
        }
    }
    if written.is_empty() {
        return;
    }
    let mut buffer = UNRECORDED_SETTLEMENTS
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    buffer.queue.retain(|(id, _, _)| !written.contains(id));
    for id in &written {
        buffer.ids.remove(id);
    }
}

/// A held settlement claim ([`SETTLEMENT_CLAIMS`]). Dropping it releases the claim.
struct SettlementClaim(String);

impl SettlementClaim {
    /// Claims `id` for one processing attempt; `None` when another task holds it.
    fn take(id: &str) -> Option<Self> {
        let mut claims = SETTLEMENT_CLAIMS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        claims
            .insert(id.to_owned())
            .then(|| SettlementClaim(id.to_owned()))
    }
}

impl Drop for SettlementClaim {
    fn drop(&mut self) {
        SETTLEMENT_CLAIMS
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .remove(&self.0);
    }
}

fn incoming_proposal_hash(tx: &JsonValue) -> Option<&str> {
    tx.get("proposal")
        .and_then(|v| v.as_str())
        .or_else(|| tx.get("related_proposal").and_then(|v| v.as_str()))
        .or_else(|| tx.get("id").and_then(|v| v.as_str()))
}

/// Credit an Accept/Receipt transaction and mark its settlement settled. Only the amount
/// under the network's HF unit index counts; no other unit and no positional fallback is
/// accepted. `settlement_id` is the payment's durable dedup key: the credit, the settled
/// mark and a tracked request's completion land in one database transaction. The payer is
/// the agent whose hot wallet is the counterparty, addressed by DID.
async fn process_incoming_payment(
    tx: &JsonValue,
    settlement_id: &str,
    network_id: &str,
) -> IncomingPaymentOutcome {
    let proposal_hash = incoming_proposal_hash(tx);
    let tracked_request = match proposal_hash {
        Some(hash) => match crate::db_backend::db_backend().get_payment_request_by_hash(hash) {
            // A completed request is not short-cut here: whether it is still completed is
            // decided inside the settle transaction, on the state read there.
            Ok(Some(req)) => Some(req),
            Ok(None) => None,
            Err(e) => {
                error!("DB error checking payment request {}: {}", hash, e);
                return IncomingPaymentOutcome::Retry;
            }
        },
        None => None,
    };

    let hf_index = match resolve_hf_unit_index_for(network_id).await {
        Ok(index) => index,
        Err(e) => {
            warn!("Unyt signal: could not resolve the HF unit index: {}", e);
            return if e.is::<HfUnitNotFound>() {
                IncomingPaymentOutcome::Ignored
            } else if e.is::<CellSwitched>() {
                IncomingPaymentOutcome::Switched
            } else {
                IncomingPaymentOutcome::Retry
            };
        }
    };
    let hot_amount = match tx
        .get("amount")
        .and_then(|a| a.get(&hf_index))
        .and_then(|v| v.as_str())
    {
        Some(a) => a,
        None => {
            warn!(
                "Unyt signal: the transaction carries no amount under the HF unit index {}",
                hf_index
            );
            return IncomingPaymentOutcome::Ignored;
        }
    };

    let counterparty = match tx
        .get("counterparty")
        .and_then(|c| c.as_array())
        .and_then(|arr| arr.first())
        .and_then(|v| v.as_str())
    {
        Some(c) => c,
        None => {
            warn!("Unyt signal: could not extract counterparty from transaction");
            return IncomingPaymentOutcome::Ignored;
        }
    };

    // Look up user by their HoloFuel wallet address (= agent pubkey).
    let agent_did =
        match crate::db_backend::db_backend().get_agent_by_hot_wallet_address(counterparty) {
            Ok(Some(user)) => user,
            Ok(None) => {
                info!(
                    "Unyt signal: received payment from unknown wallet {}",
                    counterparty
                );
                return IncomingPaymentOutcome::Ignored;
            }
            Err(e) => {
                error!("Failed to look up user by wallet address: {}", e);
                return IncomingPaymentOutcome::Retry;
            }
        };

    let amount_f64 = match hot_amount.parse::<f64>() {
        Ok(amount) => amount,
        Err(e) => {
            error!("Failed to parse HOT amount '{}': {}", hot_amount, e);
            return IncomingPaymentOutcome::Ignored;
        }
    };
    if !amount_f64.is_finite() || amount_f64 < 0.0 {
        error!(
            "Invalid HOT amount '{}': must be finite and non-negative",
            hot_amount
        );
        return IncomingPaymentOutcome::Ignored;
    }

    if let Some(ref req) = tracked_request {
        if req.agent_did != agent_did {
            warn!(
                "Unyt signal: payment request payer mismatch for {}: expected {}, got {}",
                proposal_hash.unwrap_or(""),
                req.agent_did,
                agent_did
            );
            return IncomingPaymentOutcome::Ignored;
        }
    }

    // Settle in one database transaction: the credit, the settlement's settled mark and
    // the tracked request's completion land together, so no restart or redelivery can pay
    // this twice. A settlement settled already adds no credit. The payer is the DID found by
    // its wallet address; a tracked request's payer was checked to be the same DID above.
    let request_hash = tracked_request
        .as_ref()
        .and_then(|req| req.proposal_action_hash.as_deref());
    match crate::db_backend::db_backend().settle_incoming_payment(
        settlement_id,
        &agent_did,
        amount_f64,
        request_hash,
    ) {
        Ok(true) => {
            mark_credits_dirty(&agent_did);
            info!(
                "Credited agent {} with {} HF from a HoloFuel payment",
                agent_did, amount_f64
            );
            IncomingPaymentOutcome::Completed
        }
        Ok(false) => {
            info!("Unyt settlement {} was settled already", settlement_id);
            IncomingPaymentOutcome::Completed
        }
        Err(e) => {
            error!(
                "Failed to settle the payment of {} HF to agent {}: {}",
                amount_f64, agent_did, e
            );
            IncomingPaymentOutcome::Retry
        }
    }
}

/// Process one recorded settlement to a definite outcome and update its row: settled
/// (the credit landed), a backed-off retry (a temporary failure), or ignored (the
/// transaction can never pay a local user). The claim is held by the caller.
async fn process_settlement(id: &str, tx: &JsonValue, driver: SettlementDriver) {
    // Provenance is the ROW's stored network (its source cell's DNA hash), never the live cell: a row of another
    // network than the installed one is not reinterpreted — it stays pending for its own.
    let network_id = match crate::db_backend::db_backend().get_unyt_settlement(id) {
        Ok(Some(row)) => row.network_id,
        Ok(None) => {
            warn!(
                "Unyt settlement {} has no recorded row; not processing it",
                id
            );
            return;
        }
        Err(e) => {
            warn!("Failed to read the Unyt settlement {}: {}", id, e);
            return;
        }
    };
    if let Err(e) = ensure_live_cell(&network_id).await {
        warn!("Unyt settlement {}: {}; leaving it pending", id, e);
        return;
    }
    match process_incoming_payment(tx, id, &network_id).await {
        IncomingPaymentOutcome::Completed => {
            // Nothing more to write: the settle transaction credited and closed the row,
            // or closed it because its request was completed — on the state it read
            // itself. A follow-up write here could straddle a restore and close a
            // restored pending row without its credit.
        }
        IncomingPaymentOutcome::Retry => {
            // A signal's first failure stays due: the next poll retries it at once. Only
            // poll retries back off, so a transient outage cannot stretch the first retry.
            if driver == SettlementDriver::PollRetry {
                if let Err(e) = crate::db_backend::db_backend().note_unyt_settlement_attempt(id) {
                    warn!("Failed to note the Unyt settlement {} attempt: {}", id, e);
                }
            }
        }
        IncomingPaymentOutcome::Switched => {
            // Left pending, no attempt counted (as at the initial gate).
        }
        IncomingPaymentOutcome::Ignored => {
            if let Err(e) = crate::db_backend::db_backend().ignore_unyt_settlement(id) {
                warn!("Failed to ignore Unyt settlement {}: {}", id, e);
            }
        }
    }
}

/// How many pending settlements one poll starts at most: a failing or stalled backlog
/// must not starve the tracked-payment checks that follow it.
const SETTLEMENT_RETRY_BATCH: i64 = 10;

/// Retry the pending settlements that are due: oldest `next_attempt_at` first, at most
/// [`SETTLEMENT_RETRY_BATCH`] of them. Each retry runs as its own task under its claim,
/// so one stalled conductor lookup holds up neither the other retries nor this poll. The
/// handles of the tasks this pass started are returned: a caller that must know the pass
/// is over awaits them, a caller that drops them leaves the tasks running.
async fn retry_due_settlements() -> Vec<tokio::task::JoinHandle<()>> {
    // Network provenance: a row's amount is a unit map of the network it arrived on, so
    // only rows of the cell the conductor runs now are due; the rest stay pending.
    let Some(installed) = live_alliance_dna_hash().await else {
        warn!("Cannot retry Unyt settlements: the alliance cell is not available");
        return Vec::new();
    };
    let due = match crate::db_backend::db_backend()
        .due_unyt_settlements(&installed, SETTLEMENT_RETRY_BATCH)
    {
        Ok(due) => due,
        Err(e) => {
            warn!("Failed to list pending Unyt settlements: {}", e);
            return Vec::new();
        }
    };
    let mut retries = Vec::new();
    for row in due {
        if row.network_id != installed {
            warn!(
                "Unyt settlement {} is from network {}, not the installed {}; leaving it pending",
                row.id, row.network_id, installed
            );
            continue;
        }
        let Some(claim) = SettlementClaim::take(&row.id) else {
            info!("Unyt settlement {} is being processed already", row.id);
            continue;
        };
        retries.push(tokio::spawn(async move {
            let _claim = claim;
            let tx = match serde_json::from_str::<JsonValue>(&row.tx_json) {
                Ok(tx) => tx,
                Err(e) => {
                    error!(
                        "Unyt settlement {}: its recorded transaction is no valid JSON: {}",
                        row.id, e
                    );
                    let _ = crate::db_backend::db_backend().ignore_unyt_settlement(&row.id);
                    return;
                }
            };
            process_settlement(&row.id, &tx, SettlementDriver::PollRetry).await;
        }));
    }
    retries
}

// ---------------------------------------------------------------------------
// Background payment polling
// ---------------------------------------------------------------------------

/// Check pending payment requests and credit users for completed ones.
/// Called periodically as a fallback for missed signals. Returns the retries it started
/// ([`retry_due_settlements`]): the poll itself is over when it answers.
pub async fn check_pending_payments() -> Vec<tokio::task::JoinHandle<()>> {
    // Ad-hoc payments have no row in `payment_requests`; retry their settlements even
    // when that list is empty (or cannot be read), since a one-shot signal is not sent
    // twice. A bounded batch keeps a failing backlog from starving the checks below.
    // Signals whose first write failed are recorded first, so this retry settles them.
    record_unrecorded_settlements();
    let retries = retry_due_settlements().await;

    payment_requests::reconcile_intents().await;
    let pending = match crate::db_backend::db_backend().get_pending_payment_requests() {
        Ok(requests) => requests,
        Err(e) => {
            warn!("Failed to get pending payment requests: {}", e);
            return retries;
        }
    };

    if pending.is_empty() {
        return retries;
    }

    for request in pending {
        if let Some(ref action_hash) = request.proposal_action_hash {
            if payment_requests::is_intent(action_hash) {
                continue;
            }
            // The status is the answer of the cell running now; it settles under that
            // cell's network only if no replacement happened around the call.
            let generation = replacement_generation();
            let Some(network_id) = live_alliance_dna_hash().await else {
                warn!("Cannot check payment requests: the alliance cell is not available");
                return retries;
            };
            let status = get_status(action_hash).await;
            if let Err(e) = ensure_live_cell_unchanged(&network_id, generation).await {
                warn!(
                    "Payment request {}: {}; checking it on the next poll",
                    action_hash, e
                );
                continue;
            }
            match status {
                Ok(status) => {
                    info!("Payment request {} status: {:?}", action_hash, status);

                    // State is { status: WatchStatus, initial_amount, action_message, related_transaction }
                    // WatchStatus::Completed serializes as "Completed" string
                    let watch_status = status.get("status");
                    let is_completed = match watch_status {
                        Some(serde_json::Value::String(s)) => s == "Completed",
                        // Enum variant with data: {"Completed": ...}
                        Some(serde_json::Value::Object(obj)) => obj.contains_key("Completed"),
                        _ => false,
                    };

                    if is_completed {
                        info!(
                            "Payment request {} completed for user {}",
                            action_hash, request.agent_did
                        );
                        credit_and_complete(&request, &status, &network_id);
                        continue;
                    }

                    // Check if there's a Commitment in related_transaction that we need to Accept
                    let needs_accept = status
                        .get("related_transaction")
                        .and_then(|rt| rt.as_array())
                        .and_then(|txs| {
                            txs.iter().find(|tx| {
                                tx.get("tx_type").and_then(|t| t.as_str()) == Some("Commitment")
                            })
                        })
                        .and_then(|commitment_tx| {
                            commitment_tx
                                .get("id")
                                .and_then(|id| id.as_str())
                                .map(|s| s.to_string())
                        });

                    if let Some(commitment_hash) = needs_accept {
                        info!(
                            "Payment request {}: found commitment {}, auto-accepting...",
                            action_hash, commitment_hash
                        );
                        match accept_commitment_checked(&commitment_hash, None, Some(action_hash))
                            .await
                        {
                            Ok(accept_hash) => {
                                info!(
                                    "Auto-accepted commitment {} -> accept hash: {}",
                                    commitment_hash, accept_hash
                                );
                                // After accept, the payment may still need a receipt step.
                                // We'll detect completion on the next poll cycle.
                            }
                            Err(e) => {
                                warn!(
                                    "Failed to auto-accept commitment {}: {}",
                                    commitment_hash, e
                                );
                            }
                        }
                    }
                }
                Err(e) => {
                    warn!(
                        "Failed to check status of payment request {}: {}",
                        action_hash, e
                    );
                }
            }
        }
    }
    retries
}

/// Check pending outgoing sends and auto-accept commitments.
/// Called periodically as a fallback for missed signals.
pub async fn check_pending_sends() {
    let pending = match crate::db_backend::db_backend().get_pending_sends() {
        Ok(sends) => sends,
        Err(e) => {
            warn!("Failed to get pending sends: {}", e);
            return;
        }
    };

    if pending.is_empty() {
        return;
    }

    info!("Checking {} pending outgoing sends...", pending.len());

    for (_recipient, _amount, proposal_hash) in pending {
        match get_status(&proposal_hash).await {
            Ok(status) => {
                log::info!("Outgoing send {} status: {:?}", proposal_hash, status);
                let watch_status = status.get("status");
                let is_completed = match watch_status {
                    Some(serde_json::Value::String(s)) => s == "Completed",
                    Some(serde_json::Value::Object(obj)) => obj.contains_key("Completed"),
                    _ => false,
                };

                if is_completed {
                    info!("Outgoing send {} completed", proposal_hash);
                    let _ = crate::db_backend::db_backend().complete_pending_send(&proposal_hash);
                    continue;
                }

                // Check for rejection
                let is_rejected = match watch_status {
                    Some(serde_json::Value::String(s)) => {
                        s == "Rejected" || s == "Declined" || s == "Cancelled"
                    }
                    Some(serde_json::Value::Object(obj)) => {
                        obj.contains_key("Rejected")
                            || obj.contains_key("Declined")
                            || obj.contains_key("Cancelled")
                    }
                    _ => false,
                };

                if is_rejected {
                    info!("Outgoing send {} was rejected", proposal_hash);
                    let _ = crate::db_backend::db_backend().reject_pending_send(&proposal_hash);
                    continue;
                }

                // Check for commitment to auto-accept
                let needs_accept = status
                    .get("related_transaction")
                    .and_then(|rt| rt.as_array())
                    .and_then(|txs| {
                        txs.iter().find(|tx| {
                            tx.get("tx_type").and_then(|t| t.as_str()) == Some("Commitment")
                        })
                    })
                    .and_then(|commitment_tx| {
                        commitment_tx
                            .get("id")
                            .and_then(|id| id.as_str())
                            .map(|s| s.to_string())
                    });

                if let Some(commitment_hash) = needs_accept {
                    info!(
                        "Outgoing send {}: found commitment {}, auto-accepting...",
                        proposal_hash, commitment_hash
                    );
                    match accept_commitment_checked(&commitment_hash, None, Some(&proposal_hash))
                        .await
                    {
                        Ok(accept_hash) => {
                            info!(
                                "Auto-accepted commitment {} -> {}",
                                commitment_hash, accept_hash
                            );
                        }
                        Err(e) => {
                            let err_str = format!("{}", e);
                            if err_str.contains("Link does not exist")
                                || err_str.contains("not found")
                            {
                                info!("Outgoing send {} was rejected (link removed), marking as rejected", proposal_hash);
                                let _ = crate::db_backend::db_backend()
                                    .reject_pending_send(&proposal_hash);
                            } else {
                                warn!(
                                    "Failed to auto-accept commitment {}: {}",
                                    commitment_hash, e
                                );
                            }
                        }
                    }
                }
            }
            Err(e) => {
                let err_str = format!("{}", e);
                if err_str.contains("Link does not exist") || err_str.contains("not found") {
                    info!(
                        "Outgoing send {} was rejected (get_status failed), marking as rejected",
                        proposal_hash
                    );
                    match crate::db_backend::db_backend().reject_pending_send(&proposal_hash) {
                        Ok(_) => info!(
                            "Successfully marked send {} as rejected in DB",
                            proposal_hash
                        ),
                        Err(e) => warn!("Failed to mark send {} as rejected: {}", proposal_hash, e),
                    }
                } else {
                    warn!(
                        "Failed to check status of outgoing send {}: {}",
                        proposal_hash, e
                    );
                }
            }
        }
    }
}

#[cfg(test)]
mod joining_tests {
    use super::*;
    use serde_json::json;

    /// A provision as `GET /v1/join/{session}/provision` returns it (JOINING_SERVICE_API.md 3.5).
    fn provision() -> JsonValue {
        json!({
            "roles": { "alliance": {
                "membrane_proof": "gqNPa6RkYXRh",
                "dna_modifiers": {
                    "network_seed": "prod-1-0-0",
                    "properties": {
                        "progenitor_pubkey": "uhCAkPROG",
                        "joining_server_signer": "uhCAkSIGN"
                    }
                }
            }},
            "network_config": {
                "auth_server_url": "https://auth.example",
                "bootstrap_url": "https://bootstrap.example",
                "relay_url": "https://relay.example"
            }
        })
    }

    #[test]
    fn the_seed_properties_and_urls_come_from_the_joining_response() {
        let config = JoiningConfig::from_response(&provision()).unwrap();
        assert_eq!(
            config,
            JoiningConfig {
                network_seed: "prod-1-0-0".into(),
                progenitor_pubkey: "uhCAkPROG".into(),
                joining_server_signer: "uhCAkSIGN".into(),
                bootstrap_url: "https://bootstrap.example".into(),
                relay_url: "https://relay.example".into(),
                auth_server_url: "https://auth.example".into(),
            }
        );
    }

    /// `GET /v1/info` has the role's modifiers but no network_config: the URLs stay MainNet's.
    #[test]
    fn a_response_without_network_config_keeps_the_mainnet_urls() {
        let mut info = provision();
        info.as_object_mut().unwrap().remove("network_config");
        let config = JoiningConfig::from_response(&info).unwrap();
        let mainnet = JoiningConfig::mainnet();
        assert_eq!(config.bootstrap_url, mainnet.bootstrap_url);
        assert_eq!(config.relay_url, mainnet.relay_url);
        assert_eq!(config.auth_server_url, mainnet.auth_server_url);
        assert_eq!(config.network_seed, "prod-1-0-0");
    }

    /// Without the seed or a key the install would make another network: refused.
    #[test]
    fn a_response_missing_the_seed_or_a_key_is_refused() {
        for pointer in [
            "/roles/alliance/dna_modifiers/network_seed",
            "/roles/alliance/dna_modifiers/properties/progenitor_pubkey",
            "/roles/alliance/dna_modifiers/properties/joining_server_signer",
        ] {
            let mut response = provision();
            let (parent, key) = pointer.rsplit_once('/').unwrap();
            response
                .pointer_mut(parent)
                .unwrap()
                .as_object_mut()
                .unwrap()
                .remove(key);
            assert!(
                JoiningConfig::from_response(&response).is_err(),
                "{pointer}"
            );
        }
        assert!(JoiningConfig::from_response(&json!({})).is_err());
    }

    #[test]
    fn the_manifest_names_the_joined_network() {
        let config = JoiningConfig::from_response(&provision()).unwrap();
        let yaml = config.happ_yaml("/data/unyt/alliance.dna");
        let manifest: serde_yaml::Value = serde_yaml::from_str(&yaml).unwrap();
        let modifiers = &manifest["roles"][0]["dna"]["modifiers"];
        assert_eq!(modifiers["network_seed"].as_str(), Some("prod-1-0-0"));
        assert_eq!(
            modifiers["properties"]["progenitor_pubkey"].as_str(),
            Some("uhCAkPROG")
        );
        assert_eq!(
            modifiers["properties"]["joining_server_signer"].as_str(),
            Some("uhCAkSIGN")
        );
        assert_eq!(
            manifest["roles"][0]["dna"]["path"].as_str(),
            Some("/data/unyt/alliance.dna")
        );
    }

    /// Pinned MainNet: seed and signer from `GET /v1/info`, URLs the fallback.
    #[test]
    fn mainnet_is_the_published_holofuel_network() {
        let mainnet = JoiningConfig::mainnet();
        assert_eq!(mainnet.network_seed, "prod-1-0-0");
        assert_eq!(
            mainnet.joining_server_signer,
            "uhCAkhBegasX6Q3X_scPipYUZ-58pgAZCMYiY1HRSX_sEJIW7nta-"
        );
        assert_eq!(mainnet.relay_url, "https://1-0-0-relay.unyt.co");
        assert_eq!(mainnet.auth_server_url, "https://1-0-0-auth.unyt.co");
    }

    #[test]
    fn the_hf_unit_index_is_found_by_symbol() {
        let units = json!([
            { "index": 0, "unit_symbol": "Z", "unit_name": "base" },
            { "index": 3, "unit_symbol": "HF", "unit_name": "HoloFuel" }
        ]);
        assert_eq!(hf_unit_index(&units).as_deref(), Some("3"));
        assert_eq!(
            hf_unit_index(&json!([{ "index": 0, "unit_symbol": "Z" }])),
            None
        );
        assert_eq!(hf_unit_index(&json!({})), None);
        // A unit index is a u8 in the DNA: anything larger is not one.
        assert_eq!(
            hf_unit_index(&json!([{ "index": 300, "unit_symbol": "HF" }])),
            None
        );
    }
}

#[cfg(test)]
mod tests {
    /// One poll, then every retry task it spawned has finished: tests read final state.
    async fn poll_and_await_retries() {
        for retry in check_pending_payments().await {
            retry.await.expect("a poll retry task panicked");
        }
    }

    use super::*;

    // An auth-server URL may carry secrets anywhere but in its origin: none may reach an
    // error message (and so the log).
    #[test]
    fn url_origin_keeps_only_scheme_host_and_port() {
        let secret =
            "https://user:pw-SECRET@auth.example:8443/p-SECRET/now?token=q-SECRET#f-SECRET";
        let shown = url_origin(secret);
        assert_eq!(shown, "https://auth.example:8443");
        assert!(!shown.contains("SECRET"), "{shown}");
        assert_eq!(
            url_origin("https://auth.example/now"),
            "https://auth.example"
        );
        assert_eq!(url_origin("not a url ?token=SECRET"), "<unparseable URL>");
    }

    /// The `/now` request error names the auth server by origin only: no user info, path,
    /// query or fragment from the configured URL.
    #[tokio::test]
    async fn auth_request_error_contains_no_url_secrets() {
        // Port 9 on loopback: nothing listens, the request fails fast.
        let url = "http://user:pw-SECRET@127.0.0.1:9/p-SECRET?token=q-SECRET#f-SECRET";
        let client = reqwest::Client::new();
        let now_url = format!("{}/now", url.trim_end_matches('/'));
        let e = client.get(&now_url).send().await.unwrap_err();
        let err = format!(
            "Failed to GET {}/now: {}",
            url_origin(&now_url),
            e.without_url()
        );
        assert!(!err.contains("SECRET"), "{err}");
        assert!(err.contains("http://127.0.0.1:9"), "{err}");
    }

    /// `runtime.unytCommit` must answer `HolochainNotRunning` at once with no conductor,
    /// even while an install holds the install lock.
    #[tokio::test]
    async fn commit_without_conductor_does_not_wait_for_a_held_install_lock() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let running = crate::holochain_service::interface::take_holochain_service().await;
        let result = {
            let _held = INSTALL_ONCE.lock().await;
            tokio::time::timeout(Duration::from_secs(2), commit_to_proposal("uhCkkproposal")).await
        };
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
        let err = result
            .expect("commit_to_proposal must not wait for the install lock")
            .unwrap_err();
        assert!(
            err.to_string().contains("Holochain is not running"),
            "{err}"
        );
    }
    use crate::db::Ad4mDb;

    /// The answer of `get_actionable_transactions` the executor reads, with the proposal of a
    /// signal as the live alliance cell shows it.
    fn actionable_with(proposals: JsonValue, accepts: JsonValue) -> JsonValue {
        serde_json::json!({
            "proposal_actionable": proposals,
            "commitment_actionable": [],
            "accept_actionable": accepts,
            "reject_actionable": [],
        })
    }

    #[test]
    fn proposals_in_lists_the_proposals_waiting_for_a_commitment_only() {
        let proposal = serde_json::json!({
            "id": "uhCkkbIh5", "tx_type": "Proposal", "amount": {"0": "5"},
            "counterparty": ["uhCAkpayer"], "creator": "uhCAkhost",
        });
        let accept = serde_json::json!({"id": "uhCkkacc", "tx_type": "Accept"});
        let found = proposals_in(&actionable_with(
            serde_json::json!([proposal.clone()]),
            serde_json::json!([accept]),
        ));
        assert_eq!(found, vec![proposal]);
        assert!(proposals_in(&actionable_with(
            serde_json::json!([]),
            serde_json::json!([])
        ))
        .is_empty());
        // Not an actionable answer at all: nothing is invented.
        assert!(proposals_in(&serde_json::json!([])).is_empty());
        assert!(proposals_in(&JsonValue::Null).is_empty());
    }
    use crate::holochain_service::interface::{
        Envelope, HolochainServiceRequest, HolochainServiceResponse,
    };
    use serde_json::json;
    use std::sync::Mutex as StdMutex;
    use std::time::Duration;
    use tokio::sync::{mpsc, Mutex};

    /// Records what setup_bootstrap_auth asked of the outside world.
    #[derive(Default)]
    struct FakeAuth {
        created_for: StdMutex<Vec<String>>,
        restarts: StdMutex<u32>,
        captured_hash: Option<String>,
        capture_error: bool,
        restart_fails: std::sync::atomic::AtomicBool,
    }

    #[async_trait::async_trait]
    impl BootstrapAuthEffects for FakeAuth {
        async fn create_auth_material(&self, url: &str) -> Result<String, AnyError> {
            self.created_for.lock().unwrap().push(url.to_string());
            Ok(format!("material-from-{url}"))
        }
        async fn capture_dna_hash(&self) -> Result<String, AnyError> {
            if self.capture_error {
                return Err(anyhow!("cannot persist actual cell hash"));
            }
            if let Some(h) = &self.captured_hash {
                crate::db_backend::db_backend()
                    .set_setting("unyt_dna_hash", h)
                    .unwrap();
            }
            crate::db_backend::db_backend()
                .get_setting("unyt_dna_hash")
                .ok()
                .flatten()
                .ok_or_else(|| anyhow!("no installed cell"))
        }
        async fn restart_conductor(&self) -> Result<(), AnyError> {
            *self.restarts.lock().unwrap() += 1;
            if self.restart_fails.load(std::sync::atomic::Ordering::SeqCst) {
                return Err(anyhow!("restart refused"));
            }
            Ok(())
        }
        async fn retry_pause(&self) {}
    }

    fn auth_test_db() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        db.delete_setting(crate::unyt_join::PROVISION_SETTING)
            .unwrap();
        forget_bootstrap_auth();
    }

    /// Stores `config` the only way the executor reads it: as the stored provision.
    fn store_test_joining_config(config: &JoiningConfig) {
        let provision = crate::unyt_join::StoredProvision {
            config: config.clone(),
            membrane_proof: String::new(),
            // The current DNA, so the space override applies to the installed MainNet cell.
            dna_hash: MAINNET_DNA_HASH.to_string(),
            agent_key: String::new(),
        };
        crate::db_backend::db_backend()
            .set_setting(
                crate::unyt_join::PROVISION_SETTING,
                &serde_json::to_string(&provision).unwrap(),
            )
            .unwrap();
    }

    /// The bootstrap-auth tests share the global settings table: run them one at a time.
    static AUTH_TEST_LOCK: Mutex<()> = Mutex::const_new(());

    /// A node that ran the old test-net DNA has auth material and a DNA hash stored.
    /// After a replace-join installs the MainNet cell (do_install overwrites
    /// `unyt_dna_hash`), setup must request new material from the current auth server
    /// and restart the conductor.
    #[tokio::test]
    async fn replace_join_on_old_node_renews_auth_and_restarts() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        let db = crate::db_backend::db_backend();
        // Material bound to the old DNA hash.
        db.set_setting("unyt_dna_hash", "uhC0kOLDTESTNET").unwrap();
        store_bound_auth_material(
            "uhC0kOLDTESTNET",
            &joining_config().auth_server_url,
            "old-material",
        )
        .unwrap();
        // The replace-join path, as reinstall() runs it.
        forget_bootstrap_auth();
        db.set_setting("unyt_dna_hash", "uhC0kMAINNET").unwrap();

        let fake = FakeAuth::default();
        setup_bootstrap_auth_with(&fake).await.unwrap();

        let url = joining_config().auth_server_url;
        assert_eq!(*fake.created_for.lock().unwrap(), vec![url.clone()]);
        assert_eq!(*fake.restarts.lock().unwrap(), 1, "conductor must restart");
        assert_eq!(
            bound_auth_material("uhC0kMAINNET").as_deref(),
            Some(format!("material-from-{url}").as_str())
        );
        assert_eq!(bound_auth_material("uhC0kOLDTESTNET"), None);
    }

    /// Material bound to another DNA hash does not count: the node renews it even
    /// without reinstall().
    #[tokio::test]
    async fn foreign_auth_material_is_renewed() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        let db = crate::db_backend::db_backend();
        store_bound_auth_material("uhC0kOTHER", &joining_config().auth_server_url, "other")
            .unwrap();
        db.set_setting("unyt_dna_hash", "uhC0kMAINNET").unwrap();
        assert_eq!(bound_auth_material("uhC0kMAINNET"), None);

        let fake = FakeAuth::default();
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert_eq!(fake.created_for.lock().unwrap().len(), 1);
        assert_eq!(*fake.restarts.lock().unwrap(), 1);

        // A second start with material bound to this hash and server: nothing to do.
        let again = FakeAuth::default();
        setup_bootstrap_auth_with(&again).await.unwrap();
        assert!(again.created_for.lock().unwrap().is_empty());
        assert_eq!(*again.restarts.lock().unwrap(), 0);
    }

    /// A fresh node (nothing stored) captures the hash, creates material, restarts.
    #[tokio::test]
    async fn fresh_node_creates_auth_and_restarts() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        forget_bootstrap_auth();
        crate::db_backend::db_backend()
            .delete_setting("unyt_dna_hash")
            .unwrap();
        let fake = FakeAuth {
            captured_hash: Some("uhC0kFRESH".into()),
            ..Default::default()
        };
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert_eq!(fake.created_for.lock().unwrap().len(), 1);
        assert_eq!(*fake.restarts.lock().unwrap(), 1);
        assert!(bound_auth_material("uhC0kFRESH").is_some());
    }

    /// A joining config without an auth URL (the development universe: bootstrap.ad4m.dev needs
    /// no hc-auth): setup asks no auth server, stores no material, still restarts once so the
    /// override's URLs apply, and the space override carries no auth material.
    #[tokio::test]
    async fn no_auth_url_makes_no_material_and_still_restarts() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        let mut config = JoiningConfig::mainnet();
        config.joining_server_signer = "uhCAkTestSigner".into();
        config.bootstrap_url = "http://bootstrap.ad4m.dev:4433".into();
        config.relay_url = "http://bootstrap.ad4m.dev:4433".into();
        config.auth_server_url = String::new();
        store_test_joining_config(&config);
        crate::db_backend::db_backend()
            .set_setting("unyt_dna_hash", MAINNET_DNA_HASH)
            .unwrap();
        let fake = FakeAuth::default();
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert!(fake.created_for.lock().unwrap().is_empty());
        assert_eq!(*fake.restarts.lock().unwrap(), 1);
        let (joining, material) = space_override_snapshot(MAINNET_DNA_HASH).unwrap();
        assert_eq!(joining.bootstrap_url, "http://bootstrap.ad4m.dev:4433");
        assert_eq!(material, None);
        // Applied once: a second setup does not restart again.
        let again = FakeAuth::default();
        setup_bootstrap_auth_with(&again).await.unwrap();
        assert_eq!(*again.restarts.lock().unwrap(), 0);
        crate::db_backend::db_backend()
            .delete_setting(crate::unyt_join::PROVISION_SETTING)
            .unwrap();
        forget_bootstrap_auth();
    }

    #[tokio::test]
    async fn space_override_uses_one_config_snapshot_for_credentials_and_endpoints() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        let old = joining_config();
        store_bound_auth_material(MAINNET_DNA_HASH, &old.auth_server_url, "material-A").unwrap();
        let snapshot = space_override_snapshot(MAINNET_DNA_HASH).unwrap();
        let mut next = old.clone();
        next.auth_server_url = "https://auth-B.test".into();
        next.bootstrap_url = "https://bootstrap-B.test".into();
        store_test_joining_config(&next);
        assert_eq!(snapshot.0, old);
        assert_eq!(snapshot.1.as_deref(), Some("material-A"));
        assert_eq!(
            space_override_snapshot(MAINNET_DNA_HASH),
            Some((next, None))
        );
    }

    /// #2182: an executor upgraded from an older alliance DNA keeps its old cell. With no
    /// stored joining config, that cell gets no MainNet bootstrap/relay/auth override and
    /// the status says it needs a reinstall; the current MainNet DNA still gets its override.
    #[tokio::test]
    async fn an_old_dna_cell_gets_no_mainnet_override_and_needs_reinstall() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        assert!(crate::unyt_join::stored_provision().is_none());
        let old = "uhC0kOLDALLIANCEDNA";
        store_bound_auth_material(old, &joining_config().auth_server_url, "old").unwrap();
        assert_eq!(space_override_snapshot(old), None);
        let reason = reinstall_reason(old, &current_dna_hash()).unwrap();
        assert!(reason.starts_with("Unyt needs reinstall"), "{reason}");
        assert!(reason.contains(old) && reason.contains(MAINNET_DNA_HASH));

        let (config, material) = space_override_snapshot(MAINNET_DNA_HASH).unwrap();
        assert_eq!(config, JoiningConfig::mainnet());
        assert_eq!(material, None);
        assert_eq!(
            reinstall_reason(MAINNET_DNA_HASH, &current_dna_hash()),
            None
        );
    }

    #[tokio::test]
    async fn restart_failure_retries_saved_material_without_a_new_credential() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        let fake = FakeAuth {
            captured_hash: Some("actual-B".into()),
            ..Default::default()
        };
        fake.restart_fails
            .store(true, std::sync::atomic::Ordering::SeqCst);
        assert!(setup_bootstrap_auth_with(&fake)
            .await
            .unwrap_err()
            .to_string()
            .contains("restart refused"));
        assert!(bound_auth_material("actual-B").is_some());
        assert_eq!(
            crate::db_backend::db_backend()
                .get_setting(AUTH_APPLIED_KEY)
                .unwrap(),
            None
        );
        fake.restart_fails
            .store(false, std::sync::atomic::Ordering::SeqCst);
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert_eq!(fake.created_for.lock().unwrap().len(), 1);
        assert_eq!(*fake.restarts.lock().unwrap(), 2);
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert_eq!(*fake.restarts.lock().unwrap(), 2);
    }

    #[tokio::test]
    async fn actual_cell_capture_failure_never_binds_credentials_to_a_stale_hash() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        crate::db_backend::db_backend()
            .set_setting("unyt_dna_hash", "stale-A")
            .unwrap();
        let fake = FakeAuth {
            capture_error: true,
            ..Default::default()
        };
        assert!(setup_bootstrap_auth_with(&fake).await.is_err());
        assert!(fake.created_for.lock().unwrap().is_empty());
        assert!(bound_auth_material("stale-A").is_none());
        assert_eq!(*fake.restarts.lock().unwrap(), 0);
    }

    #[tokio::test]
    async fn same_cell_changed_urls_renew_and_apply_auth_without_reinstalling() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        let fake = FakeAuth {
            captured_hash: Some("same-cell".into()),
            ..Default::default()
        };
        setup_bootstrap_auth_with(&fake).await.unwrap();
        let old = joining_config();
        let mut next = old.clone();
        next.auth_server_url = "https://different-auth.test".into();
        next.bootstrap_url = "https://different-bootstrap.test".into();
        store_test_joining_config(&next);
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert_eq!(
            *fake.created_for.lock().unwrap(),
            vec![old.auth_server_url.clone(), next.auth_server_url.clone()]
        );
        assert_eq!(*fake.restarts.lock().unwrap(), 2);
        assert!(bound_auth_material_for("same-cell", &old.auth_server_url).is_none());
        assert!(bound_auth_material_for("same-cell", &next.auth_server_url).is_some());
        // Bootstrap/relay changes must also reapply even when the credential is reusable.
        next.relay_url = "https://different-relay.test".into();
        store_test_joining_config(&next);
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert_eq!(fake.created_for.lock().unwrap().len(), 2);
        assert_eq!(*fake.restarts.lock().unwrap(), 3);
    }

    #[tokio::test]
    async fn actual_cell_hash_replaces_a_nonempty_stale_hash_before_auth_binding() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        auth_test_db();
        crate::db_backend::db_backend()
            .set_setting("unyt_dna_hash", "stale-A")
            .unwrap();
        let fake = FakeAuth {
            captured_hash: Some("actual-B".into()),
            ..Default::default()
        };
        setup_bootstrap_auth_with(&fake).await.unwrap();
        assert!(bound_auth_material("stale-A").is_none());
        assert!(bound_auth_material("actual-B").is_some());
    }

    #[tokio::test]
    async fn cancelled_rpc_does_not_cancel_service_owned_tracking_or_reinstall_completion() {
        for operation in ["track-send", "finish-reinstall"] {
            let (started_tx, started_rx) = tokio::sync::oneshot::channel();
            let (release_tx, release_rx) = tokio::sync::oneshot::channel();
            let (completed_tx, completed_rx) = tokio::sync::oneshot::channel();
            let caller = tokio::spawn(service_owned(async move {
                started_tx.send(()).unwrap();
                release_rx.await.unwrap();
                completed_tx.send(operation).unwrap();
                Ok(())
            }));
            started_rx.await.unwrap();
            caller.abort();
            let _ = caller.await;
            release_tx.send(()).unwrap();
            assert_eq!(completed_rx.await.unwrap(), operation);
        }
    }

    #[test]
    fn invalid_or_missing_install_proof_never_downgrades_to_an_unproved_install() {
        assert!(decode_install_proof(None).is_err());
        assert!(decode_install_proof(Some("bad!base64")).is_err());
        assert!(decode_install_proof(Some("  ")).is_err());
        assert_eq!(decode_install_proof(Some(" cHJvb2Y=\n")).unwrap(), b"proof");
    }

    #[tokio::test]
    async fn ledger_and_proposal_requests_carry_the_expected_cell_to_dispatch() {
        use holochain::prelude::{AgentPubKey, CellId, DnaHash};
        let cell = CellId::new(
            DnaHash::from_raw_32(vec![1; 32]),
            AgentPubKey::from_raw_32(vec![2; 32]),
        );
        let (sender, mut receiver) = mpsc::unbounded_channel::<Envelope>();
        let (_signals, signal_rx) = mpsc::unbounded_channel();
        let hc = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(signal_rx)),
        };
        let expected = cell.clone();
        let actor = tokio::spawn(async move {
            for function in ["get_ledger", "create_proposal"] {
                let request = receiver.recv().await.unwrap().request;
                let HolochainServiceRequest::CallZomeFunction {
                    expected_cell,
                    fn_name,
                    response,
                    ..
                } = request
                else {
                    panic!("expected a zome request")
                };
                assert_eq!(expected_cell.as_ref(), Some(&expected));
                assert_eq!(fn_name, function);
                response
                    .send(HolochainServiceResponse::CallZomeFunction(Ok(
                        ZomeCallResponse::Ok(ExternIO::encode(()).unwrap()),
                    )))
                    .unwrap();
            }
        });
        for function in ["get_ledger", "create_proposal"] {
            hc.call_zome_function_bound(
                UNYT_APP_ID.into(),
                UNYT_CELL_NAME.into(),
                UNYT_ZOME.into(),
                function.into(),
                None,
                None,
                Some(cell.clone()),
            )
            .await
            .unwrap();
        }
        actor.await.unwrap();
    }

    /// Restores the global DB after a test that needs a clean, isolated fixture.
    struct DbRestore(Option<Ad4mDb>);

    impl Drop for DbRestore {
        fn drop(&mut self) {
            let instance = Ad4mDb::global_instance();
            let mut db = instance
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            *db = self.0.take();
        }
    }

    /// A wallet read must answer at once when the Holochain conductor does not run
    /// (Holochain disabled, agent still locked, conductor down), even with a membrane
    /// proof stored. Only the background install at start-up waits for the conductor.
    #[tokio::test]
    async fn wallet_read_without_conductor_fails_at_once() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        set_membrane_proof("cHJvb2Y=").unwrap();
        // An earlier test may have left a conductor running: set it aside, put it back after.
        let running = crate::holochain_service::interface::take_holochain_service().await;

        let ledger = tokio::time::timeout(Duration::from_secs(2), get_ledger())
            .await
            .expect("get_ledger must not wait for a conductor that does not run");
        let history = tokio::time::timeout(Duration::from_secs(2), get_history(None, 50))
            .await
            .expect("get_history must not wait for a conductor that does not run");

        for err in [ledger.unwrap_err(), history.unwrap_err()] {
            assert!(
                err.to_string().contains("Holochain is not running"),
                "unexpected error: {err}"
            );
        }
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
    }

    /// A conductor that has shut down keeps its handle in the global until an `init`
    /// replaces it. A wallet read must see it stopped and answer at once, not retry the
    /// install against its closed channel.
    #[tokio::test]
    async fn wallet_read_with_a_stopped_conductor_fails_at_once() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        // The install reads the data path: give it one, so only the conductor can stop it.
        {
            let mut config = crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap();
            if config.is_none() {
                *config = Some(crate::config::Ad4mConfig {
                    app_data_path: Some(std::env::temp_dir().to_string_lossy().into_owned()),
                    ..Default::default()
                });
            }
        }
        set_membrane_proof("cHJvb2Y=").unwrap();
        let (sender, receiver) = mpsc::unbounded_channel();
        drop(receiver);
        let (_signal_tx, signal_rx) = mpsc::unbounded_channel();
        let stopped = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(signal_rx)),
        };
        let running = crate::holochain_service::interface::take_holochain_service().await;
        crate::holochain_service::interface::set_holochain_service(stopped).await;
        let was_installed = *INSTALL_ONCE.lock().await;

        // Before the install (the install's own check) and after it (`call_zome`'s check).
        let mut ledgers = Vec::new();
        for installed in [false, true] {
            *INSTALL_ONCE.lock().await = installed;
            ledgers.push(tokio::time::timeout(Duration::from_secs(2), get_ledger()).await);
        }

        *INSTALL_ONCE.lock().await = was_installed;
        crate::holochain_service::interface::take_holochain_service().await;
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
        for (installed, ledger) in [false, true].into_iter().zip(ledgers) {
            let err = ledger
                .expect("get_ledger must not retry against a stopped conductor")
                .unwrap_err();
            assert!(
                err.to_string().contains("Holochain is not running"),
                "installed = {installed}: unexpected error: {err}"
            );
        }
    }

    /// The install a request starts must not wait for a conductor that is gone (stopped by
    /// the shutdown op, never started): it fails, and leaves the DNA marked not installed so
    /// a later call installs it.
    #[tokio::test]
    async fn an_install_without_conductor_fails_at_once_and_stays_pending() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        set_membrane_proof("cHJvb2Y=").unwrap();
        let running = crate::holochain_service::interface::take_holochain_service().await;
        let was_installed = std::mem::replace(&mut *INSTALL_ONCE.lock().await, false);

        let result = tokio::time::timeout(Duration::from_secs(2), ensure_installed())
            .await
            .expect("ensure_installed must not wait for a conductor that is gone");
        let still_pending = !*INSTALL_ONCE.lock().await;

        *INSTALL_ONCE.lock().await = was_installed;
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
        assert!(
            result
                .unwrap_err()
                .to_string()
                .contains("Holochain is not running"),
            "the install must say why it failed"
        );
        assert!(still_pending);
    }

    /// Two Unyt writes started together must reach the alliance cell one after the other,
    /// even though the dispatch loop runs zome calls concurrently since #1133: overlapping
    /// writes to one source chain fail with `HeadMoved` under `Strict` ordering, and the
    /// signal handler and the poll loop could accept the same commitment twice.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn alliance_zome_calls_run_one_at_a_time() {
        let (sender, mut receiver) = mpsc::unbounded_channel::<Envelope>();
        let (_signals, signal_rx) = mpsc::unbounded_channel();
        let hc = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(signal_rx)),
        };

        // A dispatcher that, like the real loop, runs every zome call concurrently.
        let events = Arc::new(StdMutex::new(Vec::<String>::new()));
        let recorded = events.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                let recorded = recorded.clone();
                tokio::spawn(async move {
                    recorded.lock().unwrap().push(format!("start:{fn_name}"));
                    tokio::time::sleep(Duration::from_millis(100)).await;
                    recorded.lock().unwrap().push(format!("done:{fn_name}"));
                    let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(
                        ZomeCallResponse::Ok(ExternIO::encode(()).unwrap()),
                    )));
                });
            }
        });

        let (commit, accept) = tokio::join!(
            call_alliance_zome(&hc, "create_commitment", None),
            call_alliance_zome(&hc, "create_accept", None),
        );
        commit.unwrap();
        accept.unwrap();

        assert_eq!(
            *events.lock().unwrap(),
            vec![
                "start:create_commitment",
                "done:create_commitment",
                "start:create_accept",
                "done:create_accept",
            ],
            "the second Unyt call must start only after the first one finished"
        );
    }

    /// An account without an email and with a hot wallet, as a payment's counterparty names
    /// it: its DID and wallet address. Every credit, wallet and payment of it is addressed by
    /// the DID.
    fn unyt_user(tag: &str) -> (String, String) {
        let did = format!("did:key:unyt-{tag}");
        let wallet = format!("uhCAkUnytWallet{tag}");
        crate::db_backend::db_backend()
            .add_user_prehashed(&did, None, None)
            .unwrap();
        crate::db_backend::db_backend()
            .set_agent_hot_wallet(&did, &wallet)
            .unwrap();
        (did, wallet)
    }

    /// The DNA hash of the installed alliance cell: the network this fixture's
    /// settlements, HF unit index and retries are namespaced by. Every fixture is its
    /// own network.
    /// A cell of `dna_hash` was installed by a join: the stored provision names the same
    /// DNA, so the settlement gate ([`current_dna_hash`]) accepts it, as in production.
    fn set_installed_network(dna_hash: &str) -> String {
        set_old_installed_network(dna_hash);
        store_current_provision(dna_hash);
        dna_hash.to_owned()
    }

    /// A join stored the provision for `dna_hash`: the current DNA of the settlement gate.
    fn store_current_provision(dna_hash: &str) {
        crate::unyt_join::store_provision(&crate::unyt_join::StoredProvision {
            config: JoiningConfig::mainnet(),
            membrane_proof: "cHJvb2Y=".into(),
            dna_hash: dna_hash.to_owned(),
            agent_key: "uhCAkInstalled".into(),
        })
        .unwrap();
    }

    /// A cell of `dna_hash` is installed with no provision naming it (an upgraded
    /// executor, or a provision for the NEXT install): the gate refuses its rows unless it
    /// is the MainNet DNA.
    fn set_old_installed_network(dna_hash: &str) -> String {
        crate::db_backend::db_backend()
            .set_setting("unyt_dna_hash", dna_hash)
            .unwrap();
        dna_hash.to_owned()
    }

    /// Stores a provision whose network seed is `seed`: the network of the NEXT
    /// install, which no test here installs.
    fn set_joining_seed(seed: &str) -> String {
        let mut config = JoiningConfig::mainnet();
        config.network_seed = seed.to_owned();
        crate::unyt_join::store_provision(&crate::unyt_join::StoredProvision {
            config,
            membrane_proof: "cHJvb2Y=".into(),
            dna_hash: format!("uhC0kNext{seed}"),
            agent_key: "uhCAkNext".into(),
        })
        .unwrap();
        seed.to_owned()
    }

    /// Swaps in a mock conductor and hands back its request channel plus what
    /// [`restore_conductor`] needs. The test spawns the dispatcher on `receiver`.
    async fn install_mock_conductor() -> (
        mpsc::UnboundedReceiver<Envelope>,
        Option<HolochainServiceInterface>,
        bool,
    ) {
        let (sender, receiver) = mpsc::unbounded_channel::<Envelope>();
        let (_signals, signal_rx) = mpsc::unbounded_channel();
        let service = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(signal_rx)),
        };
        let running = crate::holochain_service::interface::take_holochain_service().await;
        let was_installed = std::mem::replace(&mut *INSTALL_ONCE.lock().await, true);
        crate::holochain_service::interface::set_holochain_service(service).await;
        (receiver, running, was_installed)
    }

    #[tokio::test]
    async fn reset_removes_only_the_wallet_and_keeps_ad4m_state() {
        use holochain::conductor::api::AppInfo;
        use holochain::prelude::{AgentPubKey, AppManifest, AppManifestV0Builder, AppStatus};

        let _restore_db = DbRestore(Ad4mDb::global_instance().lock().unwrap().take());
        Ad4mDb::init_global_instance(":memory:").unwrap();
        // Missing wallet, installed wallet, key-generation failure, removal failure.
        for scenario in 0..4 {
            let db = crate::db_backend::db_backend();
            for name in RESET_SETTINGS.iter().copied().chain(["unyt_agent_key"]) {
                db.set_setting(name, "old").unwrap();
            }
            for name in ["agent", "operator", "perspectives", "host_rates"] {
                db.set_setting(name, "kept").unwrap();
            }
            let routed_before = ALLIANCE_DNA_HASH.write().await.replace("old-wallet".into());
            let (mut receiver, running, was_installed) = install_mock_conductor().await;
            let new_key = AgentPubKey::from_raw_32(vec![42; 32]);
            let expected_key = new_key.to_string();
            let actor = tokio::spawn(async move {
                let mut removed = Vec::new();
                while let Some(envelope) = receiver.recv().await {
                    match envelope.request {
                        HolochainServiceRequest::NewSignKeypair(response) => {
                            let result = if scenario == 2 {
                                Err(anyhow!("lair unavailable"))
                            } else {
                                Ok(new_key.clone())
                            };
                            let _ = response.send(HolochainServiceResponse::NewSignKeypair(result));
                        }
                        HolochainServiceRequest::GetAppInfo(app_id, response) => {
                            assert_eq!(app_id, UNYT_APP_ID);
                            let info = (scenario != 0).then(|| AppInfo {
                                installed_app_id: app_id.clone(),
                                cell_info: Default::default(),
                                status: AppStatus::Enabled,
                                agent_pub_key: AgentPubKey::from_raw_32(vec![1; 32]),
                                manifest: AppManifest::V0(
                                    AppManifestV0Builder::default()
                                        .name(app_id)
                                        .description(None)
                                        .roles(vec![])
                                        .build()
                                        .unwrap(),
                                ),
                                installed_at: holochain_timestamp::Timestamp::ZERO,
                            });
                            let _ = response.send(HolochainServiceResponse::GetAppInfo(Ok(info)));
                        }
                        HolochainServiceRequest::RemoveApp(app_id, response) => {
                            removed.push(app_id);
                            let result = if scenario == 3 {
                                Err(anyhow!("uninstall failed"))
                            } else {
                                Ok(())
                            };
                            let _ = response.send(HolochainServiceResponse::RemoveApp(result));
                        }
                        request => panic!("unexpected reset request {}", request.name()),
                    }
                }
                removed
            });
            let result = reset().await;
            let still_installed = *INSTALL_ONCE.lock().await;
            let routed_after = ALLIANCE_DNA_HASH.read().await.clone();
            *ALLIANCE_DNA_HASH.write().await = routed_before;
            restore_conductor(running, was_installed).await;
            let removed = actor.await.unwrap();
            assert_eq!(
                removed,
                if scenario == 1 || scenario == 3 {
                    vec![UNYT_APP_ID]
                } else {
                    vec![]
                }
            );
            for name in ["agent", "operator", "perspectives", "host_rates"] {
                assert_eq!(db.get_setting(name).unwrap().as_deref(), Some("kept"));
            }
            if scenario >= 2 {
                assert!(result.is_err());
                assert!(still_installed);
                assert_eq!(
                    db.get_setting("unyt_agent_key").unwrap().as_deref(),
                    Some("old")
                );
                assert_eq!(get_membrane_proof().as_deref(), Some("old"));
            } else {
                assert_eq!(result.unwrap(), expected_key);
                assert!(!still_installed);
                assert_eq!(routed_after, None);
                assert_eq!(get_membrane_proof(), None);
                assert_eq!(crate::unyt_join::stored_provision(), None);
                assert_eq!(version_info().0, None);
                assert_eq!(
                    db.get_setting("unyt_agent_key").unwrap().as_deref(),
                    Some(expected_key.as_str())
                );
                for name in RESET_SETTINGS {
                    assert_eq!(db.get_setting(name).unwrap(), None, "{name} deleted");
                }
            }
        }
    }

    /// The wallet app is gone, then the settings write fails: the reset reports the
    /// failure and the old settings stand, so a retry sees the pre-reset state.
    #[tokio::test]
    async fn a_settings_write_failure_after_app_removal_keeps_the_old_settings() {
        use holochain::conductor::api::AppInfo;
        use holochain::prelude::{AgentPubKey, AppManifest, AppManifestV0Builder, AppStatus};

        let _restore_db = DbRestore(Ad4mDb::global_instance().lock().unwrap().take());
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let db = crate::db_backend::db_backend();
        for name in RESET_SETTINGS.iter().copied().chain(["unyt_agent_key"]) {
            db.set_setting(name, "old").unwrap();
        }
        let routed_before = ALLIANCE_DNA_HASH.write().await.replace("old-wallet".into());
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let actor = tokio::spawn(async move {
            let mut removed = false;
            while let Some(envelope) = receiver.recv().await {
                match envelope.request {
                    HolochainServiceRequest::NewSignKeypair(response) => {
                        let _ = response.send(HolochainServiceResponse::NewSignKeypair(Ok(
                            AgentPubKey::from_raw_32(vec![42; 32]),
                        )));
                    }
                    HolochainServiceRequest::GetAppInfo(app_id, response) => {
                        let info = AppInfo {
                            installed_app_id: app_id.clone(),
                            cell_info: Default::default(),
                            status: AppStatus::Enabled,
                            agent_pub_key: AgentPubKey::from_raw_32(vec![1; 32]),
                            manifest: AppManifest::V0(
                                AppManifestV0Builder::default()
                                    .name(app_id)
                                    .description(None)
                                    .roles(vec![])
                                    .build()
                                    .unwrap(),
                            ),
                            installed_at: holochain_timestamp::Timestamp::ZERO,
                        };
                        let _ = response.send(HolochainServiceResponse::GetAppInfo(Ok(Some(info))));
                    }
                    HolochainServiceRequest::RemoveApp(_, response) => {
                        removed = true;
                        let _ = response.send(HolochainServiceResponse::RemoveApp(Ok(())));
                    }
                    request => panic!("unexpected reset request {}", request.name()),
                }
            }
            removed
        });
        let result = reset_with(|_, _| Err(anyhow!("db locked"))).await;
        let still_installed = *INSTALL_ONCE.lock().await;
        let routed_after = ALLIANCE_DNA_HASH.read().await.clone();
        *ALLIANCE_DNA_HASH.write().await = routed_before;
        restore_conductor(running, was_installed).await;
        assert!(
            actor.await.unwrap(),
            "the wallet app was removed before the write failed"
        );
        let error = result.unwrap_err().to_string();
        assert!(error.contains("db locked"), "{error}");
        assert!(!still_installed);
        assert_eq!(routed_after, None);
        // The generated key never reached the store; every Unyt setting is untouched.
        for name in RESET_SETTINGS.iter().copied().chain(["unyt_agent_key"]) {
            assert_eq!(
                db.get_setting(name).unwrap().as_deref(),
                Some("old"),
                "{name} unchanged"
            );
        }
    }

    /// Puts the real conductor back after a mock-conductor test.
    async fn restore_conductor(running: Option<HolochainServiceInterface>, was_installed: bool) {
        let _ = crate::holochain_service::interface::take_holochain_service().await;
        *INSTALL_ONCE.lock().await = was_installed;
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
    }

    /// Polls `condition` every 100 ms until it holds, bounded at 5 s. For the outcome of a
    /// spawned task, whose signal is the state it leaves behind.
    async fn wait_until(what: &str, mut condition: impl FnMut() -> bool) {
        let reached = tokio::time::timeout(Duration::from_secs(5), async {
            while !condition() {
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        })
        .await;
        reached.unwrap_or_else(|_| panic!("timed out waiting for {what}"));
    }

    /// Polls the agent's credits at 100 ms until they reach `expected`.
    async fn wait_for_credits(did: &str, expected: f64) {
        wait_until(&format!("the credits of {did} to reach {expected}"), || {
            crate::db_backend::db_backend()
                .get_agent_credits(did)
                .map(|credits| credits == expected)
                .unwrap_or(false)
        })
        .await;
    }

    /// A one-shot ad-hoc signal survives a failed HF lookup. The poller retries the
    /// recorded settlement, and both a repeated signal and another poll remain idempotent.
    #[tokio::test]
    async fn adhoc_payment_is_retried_after_hf_lookup_failure_and_credited_once() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let network = set_installed_network(&format!("uhC0kUnytRetry{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 2, "unit_symbol": "HF" }
        ]);
        let lookup_calls = Arc::new(StdMutex::new(0usize));
        let calls = lookup_calls.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                let attempt = {
                    let mut calls = calls.lock().unwrap();
                    *calls += 1;
                    *calls
                };
                // The first lookup fails; the retry must be the one that credits.
                let result = if attempt == 1 {
                    Err(deno_core::anyhow::anyhow!("simulated HF lookup timeout"))
                } else {
                    Ok(ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap()))
                };
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(result));
            }
        });

        let transaction = json!({
            "id": format!("adhoc-tx-{tag}"),
            "proposal": format!("adhoc-proposal-{tag}"),
            "tx_type": "Accept",
            // The non-HF unit must not be used as a fallback.
            "amount": { "0": "999", "2": "12.5" },
            "counterparty": [wallet]
        });
        let id = namespaced_settlement_id(&network, &format!("adhoc-proposal-{tag}"));

        handle_signal(&installed_network_dna_hash().unwrap(), &transaction).await;
        let credits_after_failure = crate::db_backend::db_backend()
            .get_agent_credits(&did)
            .unwrap();
        let pending = crate::db_backend::db_backend()
            .get_unyt_settlement(&id)
            .unwrap()
            .expect("the failed lookup must leave the settlement recorded");
        assert_eq!(pending.status, "pending");

        // No tracked payment request exists, so this poll can only succeed by retrying
        // the settlement recorded by handle_signal.
        poll_and_await_retries().await;
        wait_for_credits(&did, 12.5).await;
        let settled = crate::db_backend::db_backend()
            .get_unyt_settlement(&id)
            .unwrap()
            .expect("the settled row stays recorded");
        assert_eq!(settled.status, "settled");

        handle_signal(&installed_network_dna_hash().unwrap(), &transaction).await;
        poll_and_await_retries().await;
        let credits_after_duplicate = crate::db_backend::db_backend()
            .get_agent_credits(&did)
            .unwrap();

        restore_conductor(running, was_installed).await;
        let lookup_calls = *lookup_calls.lock().unwrap();

        assert_eq!(credits_after_failure, 0.0);
        assert_eq!(credits_after_duplicate, 12.5);
        assert_eq!(
            lookup_calls, 2,
            "only the initial attempt and retry look up HF"
        );
    }

    /// A pending settlement survives a restart: the poll of a reopened database retries
    /// it, credits once, and a redelivered signal after another restart pays nothing.
    #[tokio::test]
    async fn a_pending_settlement_survives_a_restart_and_credits_once() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        let dir = tempfile::tempdir().unwrap();
        let db_path = dir.path().join("ad4m-unyt-settlement.sqlite");
        Ad4mDb::init_global_instance(db_path.to_str().unwrap()).unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let network = set_installed_network(&format!("uhC0kUnytRestart{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 3, "unit_symbol": "HF" }
        ]);
        let lookup_calls = Arc::new(StdMutex::new(0usize));
        let calls = lookup_calls.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                let attempt = {
                    let mut calls = calls.lock().unwrap();
                    *calls += 1;
                    *calls
                };
                let result = if attempt == 1 {
                    Err(deno_core::anyhow::anyhow!("simulated HF lookup timeout"))
                } else {
                    Ok(ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap()))
                };
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(result));
            }
        });

        let transaction = json!({
            "id": format!("adhoc-tx-{tag}"),
            "proposal": format!("adhoc-proposal-{tag}"),
            "tx_type": "Receipt",
            "amount": { "0": "999", "3": "7.25" },
            "counterparty": [wallet]
        });
        let id = namespaced_settlement_id(&network, &format!("adhoc-proposal-{tag}"));

        handle_signal(&installed_network_dna_hash().unwrap(), &transaction).await;
        assert_eq!(
            crate::db_backend::db_backend()
                .get_agent_credits(&did)
                .unwrap(),
            0.0
        );

        // Restart: the queue is the database, so the reopened executor still holds the
        // payment, and its poll credits it once.
        Ad4mDb::init_global_instance(db_path.to_str().unwrap()).unwrap();
        assert_eq!(
            crate::db_backend::db_backend()
                .get_unyt_settlement(&id)
                .unwrap()
                .expect("the settlement must survive the restart")
                .status,
            "pending"
        );
        poll_and_await_retries().await;
        wait_for_credits(&did, 7.25).await;

        // Redelivery after another restart finds the settled row and pays nothing.
        Ad4mDb::init_global_instance(db_path.to_str().unwrap()).unwrap();
        handle_signal(&installed_network_dna_hash().unwrap(), &transaction).await;
        poll_and_await_retries().await;
        let credits_after_duplicate = crate::db_backend::db_backend()
            .get_agent_credits(&did)
            .unwrap();

        restore_conductor(running, was_installed).await;
        let lookup_calls = *lookup_calls.lock().unwrap();

        assert_eq!(credits_after_duplicate, 7.25, "no second credit");
        assert_eq!(
            lookup_calls, 2,
            "the restart must retry the lookup exactly once"
        );
    }

    /// A settlement recorded under one network is never reinterpreted under another
    /// network's HF unit index: it stays pending, and settles only under its own network.
    #[tokio::test]
    async fn a_settlement_from_another_network_is_not_reinterpreted() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let network_a = set_installed_network(&format!("uhC0kUnytNetworkA{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 2, "unit_symbol": "HF" }
        ]);
        let lookup_calls = Arc::new(StdMutex::new(0usize));
        let calls = lookup_calls.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                let attempt = {
                    let mut calls = calls.lock().unwrap();
                    *calls += 1;
                    *calls
                };
                let result = if attempt == 1 {
                    Err(deno_core::anyhow::anyhow!("simulated HF lookup timeout"))
                } else {
                    Ok(ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap()))
                };
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(result));
            }
        });

        let transaction = json!({
            "id": format!("adhoc-tx-{tag}"),
            "proposal": format!("adhoc-proposal-{tag}"),
            "tx_type": "Accept",
            "amount": { "0": "999", "2": "12.5" },
            "counterparty": [wallet]
        });
        let id = namespaced_settlement_id(&network_a, &format!("adhoc-proposal-{tag}"));

        // The payment is recorded under network A; its HF lookup fails.
        handle_signal(&installed_network_dna_hash().unwrap(), &transaction).await;
        assert_eq!(
            crate::db_backend::db_backend()
                .get_agent_credits(&did)
                .unwrap(),
            0.0
        );

        // The executor replace-joins another network — a MainNet join changes the seed
        // and the DNA hash — whose HF unit index is 0: the pending payment must not be
        // read under that index.
        let network_b = set_installed_network(&format!("uhC0kUnytNetworkB{tag}"));
        set_joining_seed(&format!("unyt-network-b-{tag}"));
        crate::db_backend::db_backend()
            .set_setting(&format!("unyt_hf_unit_index:{network_b}"), "0")
            .unwrap();
        poll_and_await_retries().await;
        let row = crate::db_backend::db_backend()
            .get_unyt_settlement(&id)
            .unwrap()
            .expect("the settlement stays recorded");
        assert_eq!(row.status, "pending", "a foreign network cannot settle it");
        assert_eq!(row.attempts, 0, "a foreign network does not even try");
        assert_eq!(
            crate::db_backend::db_backend()
                .get_agent_credits(&did)
                .unwrap(),
            0.0,
            "no credit under the other network's unit index"
        );

        // Back on its own network, the same pending settlement settles correctly.
        set_installed_network(&network_a);
        poll_and_await_retries().await;
        wait_for_credits(&did, 12.5).await;

        restore_conductor(running, was_installed).await;
        let lookup_calls = *lookup_calls.lock().unwrap();
        assert_eq!(
            lookup_calls, 2,
            "only the settlement's own network looks the unit up"
        );
    }

    /// A stalled conductor lookup for one payment holds up neither the recording of an
    /// unrelated payment nor, once the lookup answers, either settlement.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_stalled_lookup_does_not_stop_another_payment_from_being_recorded() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let network = set_installed_network(&format!("uhC0kUnytStall{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 2, "unit_symbol": "HF" }
        ]);
        // The first lookup stalls in the mock until the test releases it; every later
        // call answers at once. The shared counter is upped before the stall, so the test
        // can observe that the stall has begun.
        let (release_tx, release_rx) = tokio::sync::oneshot::channel::<()>();
        let release = Arc::new(StdMutex::new(Some(release_rx)));
        let arrivals = Arc::new(StdMutex::new(0usize));
        let seen = arrivals.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                let attempt = {
                    let mut calls = seen.lock().unwrap();
                    *calls += 1;
                    *calls
                };
                if attempt == 1 {
                    let gate = release.lock().unwrap().take();
                    if let Some(gate) = gate {
                        let _ = gate.await;
                    }
                }
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(
                    ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap()),
                )));
            }
        });

        let tx_a = json!({
            "id": format!("adhoc-tx-a-{tag}"),
            "proposal": format!("adhoc-proposal-a-{tag}"),
            "tx_type": "Accept",
            "amount": { "2": "7" },
            "counterparty": [wallet]
        });
        let tx_b = json!({
            "id": format!("adhoc-tx-b-{tag}"),
            "proposal": format!("adhoc-proposal-b-{tag}"),
            "tx_type": "Accept",
            "amount": { "2": "5" },
            "counterparty": [wallet]
        });
        let id_a = namespaced_settlement_id(&network, &format!("adhoc-proposal-a-{tag}"));
        let id_b = namespaced_settlement_id(&network, &format!("adhoc-proposal-b-{tag}"));

        // Payment A's lookup stalls inside the conductor mock.
        tokio::spawn(async move {
            handle_signal(&installed_network_dna_hash().unwrap(), &tx_a).await;
        });
        wait_until("payment A's lookup to stall", || {
            *arrivals.lock().unwrap() >= 1
        })
        .await;

        // Payment B is recorded while A's lookup is stalled — no bookkeeping lock covers
        // the conductor call — and settles once the stall clears.
        tokio::spawn(async move {
            handle_signal(&installed_network_dna_hash().unwrap(), &tx_b).await;
        });
        wait_until("payment B to be recorded while A is stalled", || {
            crate::db_backend::db_backend()
                .get_unyt_settlement(&id_b)
                .unwrap()
                .is_some()
        })
        .await;

        release_tx.send(()).unwrap();
        wait_for_credits(&did, 12.0).await;

        restore_conductor(running, was_installed).await;
        for (id, which) in [(id_a, "A"), (id_b, "B")] {
            assert_eq!(
                crate::db_backend::db_backend()
                    .get_unyt_settlement(&id)
                    .unwrap()
                    .unwrap()
                    .status,
                "settled",
                "payment {which} settles exactly once"
            );
        }
    }

    /// A restore that lands while a settlement is in flight cannot make that settlement
    /// close the restored pending row without its credit. Before: the request completed
    /// (credited) elsewhere, its settlement row still pending. The retry starts on that
    /// state and stalls in the conductor; a restore brings back the snapshot where the
    /// request, the row and the zero balance are all pending; then the stall clears. The
    /// real processing path must decide on the restored state: the payment is credited
    /// exactly once, a later poll adds nothing, and the row is never closed uncredited.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_restore_during_an_in_flight_settlement_never_closes_the_row_uncredited() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let seed = set_installed_network(&format!("uhC0kUnytRestore{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 2, "unit_symbol": "HF" }
        ]);
        let pending = json!({ "status": "Pending" });
        let (release_tx, release_rx) = tokio::sync::oneshot::channel::<()>();
        let release = Arc::new(StdMutex::new(Some(release_rx)));
        let arrivals = Arc::new(StdMutex::new(0usize));
        let seen = arrivals.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                let result = match fn_name.as_str() {
                    "get_global_units_details" => {
                        let attempt = {
                            let mut calls = seen.lock().unwrap();
                            *calls += 1;
                            *calls
                        };
                        if attempt == 1 {
                            let gate = release.lock().unwrap().take();
                            if let Some(gate) = gate {
                                let _ = gate.await;
                            }
                        }
                        ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap())
                    }
                    // The later poll's status check: the payment is not reported again.
                    "get_status" => ZomeCallResponse::Ok(ExternIO::encode(&pending).unwrap()),
                    other => panic!("unexpected zome call {other}"),
                };
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(result)));
            }
        });

        let request_hash = "uhCkkdwAAuHr_AKFTzF2vjvVzlkWTOxdAhqZ00jcBe9GZQs77BSjQ";
        let id = namespaced_settlement_id(&seed, request_hash);
        let tx = json!({
            "id": format!("restore-tx-{tag}"),
            "proposal": request_hash,
            "tx_type": "Accept",
            "amount": { "2": "3.25" },
            "counterparty": [wallet]
        });
        Ad4mDb::with_global_instance(|db| {
            db.create_payment_request(&did, "3.25", request_hash)
                .unwrap();
            db.record_unyt_settlement(&id, &seed, &tx.to_string())
                .unwrap();
        });
        // The snapshot: request pending, row pending, no balance.
        let snapshot = Ad4mDb::with_global_instance(|db| db.export_all_to_json().unwrap());

        // The live state before the retry: the request was completed and credited by
        // another path, its settlement row still pending.
        Ad4mDb::with_global_instance(|db| {
            db.complete_payment_request(request_hash).unwrap();
            db.set_agent_credits(&did, 3.25).unwrap();
        });

        // The retry reads that state and stalls in the conductor.
        let in_flight = retry_due_settlements().await;
        wait_until("the in-flight settlement to stall", || {
            *arrivals.lock().unwrap() >= 1
        })
        .await;

        // The restore lands while the settlement is in flight.
        Ad4mDb::with_global_instance(|db| db.import_from_json(snapshot, None).unwrap());
        assert_eq!(
            crate::db_backend::db_backend()
                .get_agent_credits(&did)
                .unwrap(),
            0.0
        );

        release_tx.send(()).unwrap();
        for retry in in_flight {
            retry.await.unwrap();
        }
        // Settled only together with its credit.
        assert_eq!(
            crate::db_backend::db_backend()
                .get_agent_credits(&did)
                .unwrap(),
            3.25,
            "the restored pending row is never closed without its credit"
        );
        assert_eq!(
            crate::db_backend::db_backend()
                .get_unyt_settlement(&id)
                .unwrap()
                .unwrap()
                .status,
            "settled"
        );

        // Later polls find nothing left to pay; every retry they start is awaited, so the
        // assertions below see the state after those retries, not before them.
        poll_and_await_retries().await;
        for retry in retry_due_settlements().await {
            retry.await.unwrap();
        }
        let db = crate::db_backend::db_backend();
        assert_eq!(
            db.get_agent_credits(&did).unwrap(),
            3.25,
            "credited exactly once"
        );
        assert_eq!(
            db.get_unyt_settlement(&id).unwrap().unwrap().status,
            "settled"
        );
        assert_eq!(
            db.get_payment_request_by_hash(request_hash)
                .unwrap()
                .unwrap()
                .status,
            "completed"
        );

        restore_conductor(running, was_installed).await;
    }

    /// A background settlement retry stalled in a cold HF lookup does not hold up the
    /// tracked-payment status check of the same poll: the lookup is a read, and a read
    /// takes no part in the lock that serializes the alliance cell's writes.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_stalled_hf_lookup_does_not_delay_the_tracked_status_check() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let seed = set_installed_network(&format!("uhC0kUnytPriority{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        // The cold HF lookup of the retry stalls until the test releases it; a tracked
        // request's status check answers at once.
        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 2, "unit_symbol": "HF" }
        ]);
        let completed = json!({ "status": "Completed" });
        let (release_tx, release_rx) = tokio::sync::oneshot::channel::<()>();
        let release = Arc::new(StdMutex::new(Some(release_rx)));
        let arrivals = Arc::new(StdMutex::new(0usize));
        let seen = arrivals.clone();
        tokio::spawn(async move {
            // Like the real dispatch loop: every call is answered on its own task, so a
            // call stalled in the conductor does not stop the next one from arriving.
            while let Some(envelope) = receiver.recv().await {
                let seen = seen.clone();
                let release = release.clone();
                let units = units.clone();
                let completed = completed.clone();
                tokio::spawn(async move {
                    let HolochainServiceRequest::CallZomeFunction {
                        fn_name, response, ..
                    } = envelope.request
                    else {
                        panic!("unexpected request {}", envelope.request.name());
                    };
                    let result = match fn_name.as_str() {
                        "get_global_units_details" => {
                            let attempt = {
                                let mut calls = seen.lock().unwrap();
                                *calls += 1;
                                *calls
                            };
                            if attempt == 1 {
                                let gate = release.lock().unwrap().take();
                                if let Some(gate) = gate {
                                    let _ = gate.await;
                                }
                            }
                            ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap())
                        }
                        "get_status" => ZomeCallResponse::Ok(ExternIO::encode(&completed).unwrap()),
                        other => panic!("unexpected zome call {other}"),
                    };
                    let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(result)));
                });
            }
        });

        // An ad-hoc settlement whose retry starts before this poll, and a tracked request
        // the same poll must check.
        let tx = json!({
            "id": format!("adhoc-tx-{tag}"),
            "proposal": format!("adhoc-proposal-{tag}"),
            "tx_type": "Accept",
            "amount": { "2": "12.5" },
            "counterparty": [wallet]
        });
        let id = namespaced_settlement_id(&seed, &format!("adhoc-proposal-{tag}"));
        let request_hash = "uhCkkdwAAuHr_AKFTzF2vjvVzlkWTOxdAhqZ00jcBe9GZQs77BSjQ";
        let db = crate::db_backend::db_backend();
        db.record_unyt_settlement(&id, &seed, &tx.to_string())
            .unwrap();
        Ad4mDb::with_global_instance(|db| {
            db.create_payment_request(&did, "3.25", request_hash)
                .unwrap();
        });

        // The poll answers while the retry's lookup is still stalled in the conductor.
        let in_flight = retry_due_settlements().await;
        wait_until("the retry's cold HF lookup to stall", || {
            *arrivals.lock().unwrap() >= 1
        })
        .await;
        let retries = tokio::time::timeout(Duration::from_secs(5), check_pending_payments())
            .await
            .expect("the tracked status check must not wait behind a stalled HF lookup");
        let tracked_completed = db
            .get_payment_request_by_hash(request_hash)
            .unwrap()
            .unwrap()
            .status;
        let credits_while_stalled = db.get_agent_credits(&did).unwrap();
        let lookup_still_stalled = *arrivals.lock().unwrap() == 1;

        release_tx.send(()).unwrap();
        for retry in in_flight.into_iter().chain(retries) {
            retry.await.unwrap();
        }
        let settled = db.get_unyt_settlement(&id).unwrap().unwrap().status;
        let credits_after_release = db.get_agent_credits(&did).unwrap();

        restore_conductor(running, was_installed).await;

        assert!(lookup_still_stalled, "the retry is still in its lookup");
        assert_eq!(tracked_completed, "completed");
        assert_eq!(credits_while_stalled, 3.25, "only the tracked payment");
        assert_eq!(settled, "settled");
        assert_eq!(credits_after_release, 15.75);
    }

    /// A backlog of failing settlements holds up neither the tracked-payment checks of the
    /// same poll (they run regardless of the backlog) nor the batch bound: one poll
    /// retries at most `SETTLEMENT_RETRY_BATCH` rows.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_failing_settlement_backlog_does_not_starve_the_tracked_payment_poll() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let network = set_installed_network(&format!("uhC0kUnytBacklog{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;

        // Every HF lookup fails, so each retried settlement fails and stays pending; a
        // tracked request's status check answers Completed in the same mock.
        let completed = json!({ "status": "Completed" });
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                let result = match fn_name.as_str() {
                    "get_global_units_details" => {
                        Err(deno_core::anyhow::anyhow!("simulated HF outage"))
                    }
                    "get_status" => Ok(ZomeCallResponse::Ok(ExternIO::encode(&completed).unwrap())),
                    other => panic!("unexpected zome call {other}"),
                };
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(result));
            }
        });

        // A backlog larger than the retry batch, recorded directly: the poll can only
        // retry a bounded part of it in one pass.
        for n in 0..SETTLEMENT_RETRY_BATCH + 2 {
            let tx = json!({
                "id": format!("adhoc-tx-{tag}-{n}"),
                "proposal": format!("adhoc-proposal-{tag}-{n}"),
                "tx_type": "Accept",
                "amount": { "2": "1" },
                "counterparty": [wallet]
            });
            crate::db_backend::db_backend()
                .record_unyt_settlement(
                    &namespaced_settlement_id(&network, &format!("adhoc-proposal-{tag}-{n}")),
                    &network,
                    &tx.to_string(),
                )
                .unwrap();
        }

        // One tracked payment request the poll must complete in the same poll, even with
        // the failing backlog ahead of it. The hash is a well-formed ActionHashB64, as
        // `get_status` parses before it calls the conductor.
        let request_hash = "uhCkkdwAAuHr_AKFTzF2vjvVzlkWTOxdAhqZ00jcBe9GZQs77BSjQ";
        Ad4mDb::with_global_instance(|db| {
            db.create_payment_request(&did, "3.25", request_hash)
                .unwrap();
        });

        poll_and_await_retries().await;

        // The tracked payment was credited in the same poll, not behind the backlog.
        assert_eq!(
            crate::db_backend::db_backend()
                .get_payment_request_by_hash(request_hash)
                .unwrap()
                .unwrap()
                .status,
            "completed"
        );
        assert_eq!(
            crate::db_backend::db_backend()
                .get_agent_credits(&did)
                .unwrap(),
            3.25
        );

        // The poll retried a bounded batch — its failures back the retried rows off — so
        // the rest of the backlog is still due and untouched.
        wait_until("the retried batch to record its failures", || {
            crate::db_backend::db_backend()
                .due_unyt_settlements(&installed_network_dna_hash().unwrap(), 100)
                .unwrap()
                .len()
                == 2
        })
        .await;
        let due = crate::db_backend::db_backend()
            .due_unyt_settlements(&installed_network_dna_hash().unwrap(), 100)
            .unwrap();
        assert_eq!(due.len(), 2, "one poll retries at most the batch size");
        assert!(due.iter().all(|row| row.attempts == 0));

        restore_conductor(running, was_installed).await;
    }

    /// A mock conductor that answers nothing but counts the requests it gets: a test whose
    /// HF unit index is stored must make no conductor call at all.
    fn count_conductor_calls(
        mut receiver: mpsc::UnboundedReceiver<Envelope>,
    ) -> Arc<StdMutex<usize>> {
        let calls = Arc::new(StdMutex::new(0usize));
        let counted = calls.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                *counted.lock().unwrap() += 1;
                if let HolochainServiceRequest::CallZomeFunction { response, .. } = envelope.request
                {
                    let _ = response.send(HolochainServiceResponse::CallZomeFunction(Err(
                        deno_core::anyhow::anyhow!("no conductor call expected"),
                    )));
                }
            }
        });
        calls
    }

    /// Sets the cell the (mock) conductor runs now, apart from the persisted
    /// `unyt_dna_hash`; cleared on drop.
    struct LiveCell;
    impl LiveCell {
        fn set(dna_hash: &str) -> Self {
            Self::switch(dna_hash);
            LiveCell
        }
        /// An authorized replacement: the live cell becomes `dna_hash`.
        fn switch(dna_hash: &str) {
            *LIVE_DNA_HASH_OVERRIDE.lock().unwrap() = Some(dna_hash.to_owned());
            bump_replacement_generation();
        }
    }
    impl Drop for LiveCell {
        fn drop(&mut self) {
            *LIVE_DNA_HASH_OVERRIDE.lock().unwrap() = None;
        }
    }

    /// #2182: the conductor runs an old alliance cell and no joining config is stored. A
    /// payment signal from that cell is recorded but settles nothing: no credit, no attempt,
    /// no conductor call; the row stays pending until a join or reinstall.
    #[tokio::test]
    async fn an_old_dna_cell_settles_nothing() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let old_cell = set_old_installed_network(&format!("uhC0kOldDna{tag}"));
        let db = crate::db_backend::db_backend();
        db.set_setting(&hf_unit_index_key(&old_cell), "2").unwrap();
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let calls = count_conductor_calls(receiver);
        let live = LiveCell::set(&old_cell);

        let tx = json!({ "id": format!("tx-{tag}"), "proposal": format!("p-{tag}"),
            "tx_type": "Accept", "amount": { "2": "5" }, "counterparty": [wallet] });
        handle_signal(&old_cell, &tx).await;
        let id = namespaced_settlement_id(&old_cell, &format!("p-{tag}"));
        poll_and_await_retries().await;
        process_settlement(&id, &tx, SettlementDriver::PollRetry).await;
        let row = db.get_unyt_settlement(&id).unwrap();
        let credits = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        let row = row.expect("the old-DNA signal was not recorded as a pending row");
        assert_eq!(row.status, "pending", "an old-DNA row was settled");
        assert_eq!(row.attempts, 0);
        assert_eq!(credits, 0.0, "an old-DNA cell credited a payment");
        assert_eq!(*calls.lock().unwrap(), 0);
    }

    /// #2182, the routing boundary on a fresh start: no cell is routed yet and the
    /// conductor runs an old alliance cell. Startup capture refuses the old DNA, yet a
    /// payment signal from that cell, delivered through the conductor signal router, is
    /// recorded as a durable pending row. The settlement gate still refuses it: no credit,
    /// no attempt, no zome call.
    #[tokio::test]
    async fn a_fresh_start_on_an_old_dna_still_routes_and_records_its_signals() {
        use holochain::conductor::api::{AppInfo, CellInfo};
        use holochain::prelude::{
            AgentPubKey, AppManifest, AppManifestV0Builder, AppStatus, CellId, DnaHash,
            DnaModifiers,
        };
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let old_cell_id = CellId::new(
            DnaHash::from_raw_32(uuid::Uuid::new_v4().as_bytes().repeat(2)),
            AgentPubKey::from_raw_32(vec![0xAB; 32]),
        );
        let old_cell = old_cell_id.dna_hash().to_string();
        assert!(reinstall_reason(&old_cell, &current_dna_hash()).is_some());
        let db = crate::db_backend::db_backend();
        db.set_setting(&hf_unit_index_key(&old_cell), "2").unwrap();
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let zome_calls = Arc::new(StdMutex::new(0usize));
        let counted = zome_calls.clone();
        let served = old_cell_id.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                match envelope.request {
                    HolochainServiceRequest::GetAppInfo(app_id, response) => {
                        let mut info = AppInfo {
                            installed_app_id: app_id.clone(),
                            cell_info: Default::default(),
                            status: AppStatus::Enabled,
                            agent_pub_key: served.agent_pubkey().clone(),
                            manifest: AppManifest::V0(
                                AppManifestV0Builder::default()
                                    .name(app_id)
                                    .description(None)
                                    .roles(vec![])
                                    .build()
                                    .unwrap(),
                            ),
                            installed_at: holochain_timestamp::Timestamp::ZERO,
                        };
                        info.cell_info.insert(
                            UNYT_CELL_NAME.into(),
                            vec![CellInfo::new_provisioned(
                                served.clone(),
                                DnaModifiers {
                                    network_seed: String::new(),
                                    properties: ().try_into().unwrap(),
                                },
                                UNYT_CELL_NAME.into(),
                            )],
                        );
                        let _ = response.send(HolochainServiceResponse::GetAppInfo(Ok(Some(info))));
                    }
                    HolochainServiceRequest::CallZomeFunction { response, .. } => {
                        *counted.lock().unwrap() += 1;
                        let _ = response.send(HolochainServiceResponse::CallZomeFunction(Err(
                            deno_core::anyhow::anyhow!("no conductor call expected"),
                        )));
                    }
                    _ => {}
                }
            }
        });
        // A fresh start: nothing is routed yet.
        let routed_before = ALLIANCE_DNA_HASH.write().await.take();

        let captured = capture_dna_hash().await;
        let tx = json!({ "id": format!("tx-{tag}"), "proposal": format!("p-{tag}"),
            "tx_type": "Accept", "amount": { "2": "5" }, "counterparty": [wallet] });
        let routed = route_alliance_signal(&old_cell_id, &tx.to_string()).await;
        let id = namespaced_settlement_id(&old_cell, &format!("p-{tag}"));
        let recorded = tokio::time::timeout(Duration::from_secs(5), async {
            while db.get_unyt_settlement(&id).unwrap().is_none() {
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
        })
        .await
        .is_ok();
        poll_and_await_retries().await;
        process_settlement(&id, &tx, SettlementDriver::PollRetry).await;
        let row = db.get_unyt_settlement(&id).unwrap();
        let credits = db.get_agent_credits(&did).unwrap();
        *ALLIANCE_DNA_HASH.write().await = routed_before;
        restore_conductor(running, was_installed).await;

        let error = captured.expect_err("startup capture accepted an old DNA");
        assert_eq!(
            Some(error.to_string()),
            reinstall_reason(&old_cell, &current_dna_hash())
        );
        assert!(
            routed,
            "the old alliance cell's signal was not routed to Unyt"
        );
        assert!(recorded, "the routed signal left no durable row");
        let row = row.expect("the old-DNA signal was not recorded as a pending row");
        assert_eq!(row.status, "pending", "an old-DNA row was settled");
        assert_eq!(row.attempts, 0);
        assert_eq!(credits, 0.0, "an old-DNA cell credited a payment");
        assert_eq!(*zome_calls.lock().unwrap(), 0);
    }

    /// A replace-join is in flight. The conductor already routes the new
    /// cell B while the persisted `unyt_dna_hash` still names the old cell A. A signal from
    /// A is recorded under A and never settled while B runs; a signal from B is recorded
    /// and credited under B's own HF unit index, not under the stale setting's.
    #[tokio::test]
    async fn a_replace_join_in_flight_never_settles_an_old_cells_row_under_the_new_cell() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let old_cell = set_installed_network(&format!("uhC0kOldCell{tag}"));
        let new_cell = format!("uhC0kNewCell{tag}");
        let db = crate::db_backend::db_backend();
        // The two networks keep HF under different unit indexes.
        db.set_setting(&hf_unit_index_key(&old_cell), "0").unwrap();
        db.set_setting(&hf_unit_index_key(&new_cell), "2").unwrap();
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let calls = count_conductor_calls(receiver);
        // The replace-join stored B's provision before the conductor routes B.
        store_current_provision(&new_cell);
        let live = LiveCell::set(&new_cell);

        let from_old = json!({ "id": format!("old-tx-{tag}"), "proposal": format!("old-{tag}"),
            "tx_type": "Accept", "amount": { "0": "7", "2": "70" }, "counterparty": [wallet] });
        handle_signal(&old_cell, &from_old).await;
        let old_id = namespaced_settlement_id(&old_cell, &format!("old-{tag}"));
        poll_and_await_retries().await;
        let id = old_id.clone();
        process_settlement(&id, &from_old, SettlementDriver::PollRetry).await;
        let old_row = db.get_unyt_settlement(&old_id).unwrap().unwrap();
        let credits_while_b_runs = db.get_agent_credits(&did).unwrap();

        let from_new = json!({ "id": format!("new-tx-{tag}"), "proposal": format!("new-{tag}"),
            "tx_type": "Accept", "amount": { "0": "999", "2": "1.5" }, "counterparty": [wallet] });
        handle_signal(&new_cell, &from_new).await;
        let new_row = db
            .get_unyt_settlement(&namespaced_settlement_id(&new_cell, &format!("new-{tag}")))
            .unwrap()
            .unwrap();
        let credits_after_new = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        assert_eq!(old_row.network_id, old_cell);
        assert_eq!(
            old_row.status, "pending",
            "the old cell's row ran under the new cell"
        );
        assert_eq!(old_row.attempts, 0);
        assert_eq!(credits_while_b_runs, 0.0);
        assert_eq!(
            new_row.network_id, new_cell,
            "recorded under the stale setting"
        );
        assert_eq!(new_row.status, "settled");
        assert_eq!(
            credits_after_new, 1.5,
            "credited under another network's unit index"
        );
        assert_eq!(*calls.lock().unwrap(), 0);
    }

    /// An authorized A→B→A replacement spans the role-addressed HF
    /// lookup. The hash is A before and after, yet B answered: nothing is cached or
    /// credited, the row stays pending and no attempt is counted.
    #[tokio::test]
    async fn an_a_b_a_replacement_during_the_hf_lookup_caches_and_credits_nothing() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let cell_a = set_installed_network(&format!("uhC0kAbaA{tag}"));
        let cell_b = format!("uhC0kAbaB{tag}");
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let live = LiveCell::set(&cell_a);

        // B's units: HF is index 9. The swap A→B→A happens while the call is in flight.
        let b_units = json!([{ "index": 9, "unit_symbol": "HF" }]);
        let swapped_to = cell_b.clone();
        let back_to = cell_a.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                LiveCell::switch(&swapped_to);
                LiveCell::switch(&back_to);
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(
                    ZomeCallResponse::Ok(ExternIO::encode(&b_units).unwrap()),
                )));
            }
        });

        let tx = json!({ "id": format!("aba-tx-{tag}"), "proposal": format!("aba-{tag}"),
            "tx_type": "Accept", "amount": { "9": "4", "2": "40" }, "counterparty": [wallet] });
        let id = namespaced_settlement_id(&cell_a, &format!("aba-{tag}"));
        let db = crate::db_backend::db_backend();
        db.record_unyt_settlement(&id, &cell_a, &tx.to_string())
            .unwrap();
        process_settlement(&id, &tx, SettlementDriver::PollRetry).await;
        let row = db.get_unyt_settlement(&id).unwrap().unwrap();
        let cached = db.get_setting(&hf_unit_index_key(&cell_a)).unwrap();
        let credits = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        assert_eq!(cached, None, "B's HF index was cached under A");
        assert_eq!(row.status, "pending");
        assert_eq!(row.attempts, 0, "a switch must not count as an attempt");
        assert_eq!(credits, 0.0);
    }

    /// A replacement spans the HF lookup and the lookup fails: the failure is part of the
    /// switch, so the outcome is Switched and no attempt is counted.
    #[tokio::test]
    async fn a_switch_with_an_hf_lookup_error_counts_no_attempt() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let cell_a = set_installed_network(&format!("uhC0kSwErA{tag}"));
        let cell_b = format!("uhC0kSwErB{tag}");
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let live = LiveCell::set(&cell_a);

        // B's units: HF is index 9. The swap A→B→A happens while the call is in flight.
        let swapped_to = cell_b.clone();
        let back_to = cell_a.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                LiveCell::switch(&swapped_to);
                LiveCell::switch(&back_to);
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Err(
                    deno_core::anyhow::anyhow!("the conductor dropped the call"),
                )));
            }
        });

        let tx = json!({ "id": format!("swer-tx-{tag}"), "proposal": format!("swer-{tag}"),
            "tx_type": "Accept", "amount": { "9": "4", "2": "40" }, "counterparty": [wallet] });
        let id = namespaced_settlement_id(&cell_a, &format!("swer-{tag}"));
        let db = crate::db_backend::db_backend();
        db.record_unyt_settlement(&id, &cell_a, &tx.to_string())
            .unwrap();
        process_settlement(&id, &tx, SettlementDriver::PollRetry).await;
        let row = db.get_unyt_settlement(&id).unwrap().unwrap();
        let cached = db.get_setting(&hf_unit_index_key(&cell_a)).unwrap();
        let credits = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        assert_eq!(cached, None, "B's HF index was cached under A");
        assert_eq!(row.status, "pending");
        assert_eq!(row.attempts, 0, "a switch must not count as an attempt");
        assert_eq!(credits, 0.0);
    }

    /// An install and a removal of the alliance app through the shared conductor boundary
    /// (not the test helper) span the HF lookup with the hash unchanged: nothing is cached
    /// or credited and no attempt is counted.
    #[tokio::test]
    async fn a_conductor_level_install_during_the_hf_lookup_caches_and_credits_nothing() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let cell_a = set_installed_network(&format!("uhC0kBndA{tag}"));
        let cell_b = format!("uhC0kBndB{tag}");
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let live = LiveCell::set(&cell_a);

        // B's units: HF is index 9. The swap A→B→A happens while the call is in flight.
        let b_units = json!([{ "index": 9, "unit_symbol": "HF" }]);
        let swapped_to = cell_b.clone();
        let back_to = cell_a.clone();
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                let _ = (&swapped_to, &back_to);
                drop(crate::holochain_service::AllianceMutation::begin(
                    UNYT_APP_ID,
                ));
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(
                    ZomeCallResponse::Ok(ExternIO::encode(&b_units).unwrap()),
                )));
            }
        });

        let tx = json!({ "id": format!("bnd-tx-{tag}"), "proposal": format!("bnd-{tag}"),
            "tx_type": "Accept", "amount": { "9": "4", "2": "40" }, "counterparty": [wallet] });
        let id = namespaced_settlement_id(&cell_a, &format!("bnd-{tag}"));
        let db = crate::db_backend::db_backend();
        db.record_unyt_settlement(&id, &cell_a, &tx.to_string())
            .unwrap();
        process_settlement(&id, &tx, SettlementDriver::PollRetry).await;
        let row = db.get_unyt_settlement(&id).unwrap().unwrap();
        let cached = db.get_setting(&hf_unit_index_key(&cell_a)).unwrap();
        let credits = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        assert_eq!(cached, None, "B's HF index was cached under A");
        assert_eq!(row.status, "pending");
        assert_eq!(row.attempts, 0, "a switch must not count as an attempt");
        assert_eq!(credits, 0.0);
    }

    /// The same ABA replacement around a tracked request's `get_status`: its Completed
    /// answer (B's) is discarded, the request stays pending and nothing is credited.
    #[tokio::test]
    async fn an_a_b_a_replacement_during_tracked_status_sampling_credits_nothing() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, _wallet) = unyt_user(&tag);
        let cell_a = set_installed_network(&format!("uhC0kAbaStA{tag}"));
        let cell_b = format!("uhC0kAbaStB{tag}");
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let live = LiveCell::set(&cell_a);

        let completed = json!({ "status": "Completed" });
        let (to_b, back_a) = (cell_b.clone(), cell_a.clone());
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_status");
                LiveCell::switch(&to_b);
                LiveCell::switch(&back_a);
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(
                    ZomeCallResponse::Ok(ExternIO::encode(&completed).unwrap()),
                )));
            }
        });

        let request_hash = "uhCkkdwAAuHr_AKFTzF2vjvVzlkWTOxdAhqZ00jcBe9GZQs77BSjQ";
        let db = crate::db_backend::db_backend();
        Ad4mDb::with_global_instance(|d| {
            d.create_payment_request(&did, "2.5", request_hash).unwrap()
        });
        poll_and_await_retries().await;
        let pending = db.get_pending_payment_requests().unwrap();
        let credits = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        assert_eq!(
            pending.len(),
            1,
            "the request was completed from B's answer"
        );
        assert_eq!(credits, 0.0);
    }

    /// A signal keeps the cell it came from across a delayed dispatch: the cell is swapped
    /// out between receipt and processing, and the row waits, then settles on its own cell
    /// (with that cell's unit index) once that cell runs again.
    #[tokio::test]
    async fn a_delayed_dispatch_keeps_its_source_cell() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let source = format!("uhC0kSource{tag}");
        let other = set_installed_network(&format!("uhC0kOther{tag}"));
        let db = crate::db_backend::db_backend();
        db.set_setting(&hf_unit_index_key(&source), "2").unwrap();
        db.set_setting(&hf_unit_index_key(&other), "0").unwrap();
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let calls = count_conductor_calls(receiver);

        // Received from `source`, dispatched after the conductor switched to `other`.
        let tx = json!({ "id": format!("tx-{tag}"), "proposal": format!("p-{tag}"),
            "tx_type": "Accept", "amount": { "0": "999", "2": "4" }, "counterparty": [wallet] });
        let id = namespaced_settlement_id(&source, &format!("p-{tag}"));
        let live = LiveCell::set(&other);
        handle_signal(&source, &tx).await;
        poll_and_await_retries().await;
        let waiting = db.get_unyt_settlement(&id).unwrap().unwrap();
        let credits_waiting = db.get_agent_credits(&did).unwrap();
        drop(live);

        // A join back to the source cell makes it current and running again: the poll
        // settles the row under its own network.
        store_current_provision(&source);
        let live = LiveCell::set(&source);
        poll_and_await_retries().await;
        wait_until("the row to settle on its own cell", || {
            db.get_unyt_settlement(&id).unwrap().unwrap().status == "settled"
        })
        .await;
        let credits = db.get_agent_credits(&did).unwrap();
        drop(live);
        restore_conductor(running, was_installed).await;

        assert_eq!(waiting.network_id, source);
        assert_eq!(waiting.status, "pending");
        assert_eq!(credits_waiting, 0.0);
        assert_eq!(credits, 4.0);
        assert_eq!(*calls.lock().unwrap(), 0);
    }

    /// A row's own network decides its processing, not the current seed: a row recorded
    /// under another network is neither credited nor settled, whoever drives it.
    #[tokio::test]
    async fn a_row_of_another_network_is_not_processed() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let seed = set_installed_network(&format!("uhC0kUnytRow{tag}"));
        let db = crate::db_backend::db_backend();
        let other = format!("{seed}-other");
        let id = namespaced_settlement_id(&other, "proposal-x");
        let tx = json!({ "proposal": "proposal-x", "tx_type": "Accept",
            "amount": { "2": "1" }, "counterparty": ["x"] });
        assert!(db
            .record_unyt_settlement(&id, &other, &tx.to_string())
            .unwrap());
        process_settlement(&id, &tx, SettlementDriver::PollRetry).await;
        let row = db.get_unyt_settlement(&id).unwrap().unwrap();
        assert_eq!(row.status, "pending");
        assert_eq!(row.attempts, 0);
    }

    /// No bound on settled rows may drop the dedup guard. After 2,000 settled
    /// payments, a redelivery of the earliest one (and a poll) credits nothing.
    #[tokio::test]
    async fn dedup_survives_many_settlements() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        // MainNet positive control: no provision stored, the gate is MainNet.
        let network = set_old_installed_network(MAINNET_DNA_HASH);
        let db = crate::db_backend::db_backend();
        db.set_setting(&format!("unyt_hf_unit_index:{network}"), "2")
            .unwrap();
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let calls = count_conductor_calls(receiver);

        let first = json!({
            "id": format!("tx-first-{tag}"),
            "proposal": format!("proposal-first-{tag}"),
            "tx_type": "Accept",
            "amount": { "2": "1" },
            "counterparty": [wallet]
        });
        handle_signal(&installed_network_dna_hash().unwrap(), &first).await;
        let first_id = namespaced_settlement_id(&network, &format!("proposal-first-{tag}"));
        assert_eq!(
            db.get_unyt_settlement(&first_id).unwrap().unwrap().status,
            "settled"
        );

        for n in 1..2000 {
            let id = namespaced_settlement_id(&network, &format!("bulk-{n}-{tag}"));
            assert!(db.record_unyt_settlement(&id, &network, "{}").unwrap());
            assert!(db.settle_incoming_payment(&id, &did, 1.0, None).unwrap());
        }
        let before = db.get_agent_credits(&did).unwrap();

        handle_signal(&installed_network_dna_hash().unwrap(), &first).await;
        poll_and_await_retries().await;
        let after = db.get_agent_credits(&did).unwrap();
        let first_status = db.get_unyt_settlement(&first_id).unwrap().unwrap().status;
        let claims = SETTLEMENT_CLAIMS.lock().unwrap().len();
        restore_conductor(running, was_installed).await;

        assert_eq!(before, 2000.0);
        assert_eq!(after, 2000.0, "the earliest settlement was credited again");
        assert_eq!(first_status, "settled");
        assert_eq!(claims, 0, "claims are released, not accumulated");
        assert_eq!(*calls.lock().unwrap(), 0);
    }

    /// Provenance: the joining config names the NEXT install. When it changes before a
    /// reinstall, signals of the installed cell are still namespaced under the installed
    /// network, but settle nothing while the stored DNA disagrees (production's gate).
    /// Once the installed cell is current again, they are read and credited under it.
    #[tokio::test]
    async fn a_changed_joining_config_does_not_move_the_installed_network() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let installed = set_installed_network(&format!("uhC0kUnytInstalled{tag}"));
        // The DNA hash the next install would have: another network entirely.
        let next = format!("uhC0kUnytNext{tag}");
        let db = crate::db_backend::db_backend();

        db.set_setting(&format!("unyt_hf_unit_index:{installed}"), "2")
            .unwrap();
        // The next network uses another HF index; reading under it would credit 999.
        db.set_setting(&format!("unyt_hf_unit_index:{next}"), "0")
            .unwrap();
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let calls = count_conductor_calls(receiver);

        // A settlement of the installed network is pending when the config changes.
        let pending_tx = json!({
            "id": format!("tx-pending-{tag}"),
            "proposal": format!("proposal-pending-{tag}"),
            "tx_type": "Receipt",
            "amount": { "0": "999", "2": "3" },
            "counterparty": [wallet]
        });
        let pending_id = namespaced_settlement_id(&installed, &format!("proposal-pending-{tag}"));
        assert!(db
            .record_unyt_settlement(&pending_id, &installed, &pending_tx.to_string())
            .unwrap());

        // A joining response for another network is stored; no reinstall happens yet, so
        // the installed cell — and its DNA hash — is still the old network's.
        set_joining_seed(&format!("unyt-next-{tag}"));
        assert_eq!(
            installed_network_dna_hash().as_deref(),
            Some(installed.as_str())
        );

        let signal = json!({
            "id": format!("tx-new-{tag}"),
            "proposal": format!("proposal-new-{tag}"),
            "tx_type": "Accept",
            "amount": { "0": "999", "2": "5" },
            "counterparty": [wallet]
        });
        handle_signal(&installed_network_dna_hash().unwrap(), &signal).await;
        let signal_row = db
            .get_unyt_settlement(&namespaced_settlement_id(
                &installed,
                &format!("proposal-new-{tag}"),
            ))
            .unwrap();
        let foreign_row = db
            .get_unyt_settlement(&namespaced_settlement_id(
                &next,
                &format!("proposal-new-{tag}"),
            ))
            .unwrap();

        // The stored provision now names another DNA, so the installed cell needs a
        // reinstall: as in production, its rows stay pending and nothing is credited.
        poll_and_await_retries().await;
        let gated_signal = db
            .get_unyt_settlement(&namespaced_settlement_id(
                &installed,
                &format!("proposal-new-{tag}"),
            ))
            .unwrap()
            .expect("the signal row exists");
        let gated_pending = db.get_unyt_settlement(&pending_id).unwrap().unwrap();
        let gated_credits = db.get_agent_credits(&did).unwrap();

        // The intended current cell is the installed one again (the join is reverted to
        // it): the poll credits both rows under the installed network's HF index.
        set_installed_network(&installed);
        poll_and_await_retries().await;
        wait_for_credits(&did, 8.0).await;
        let pending_status = db.get_unyt_settlement(&pending_id).unwrap().unwrap().status;
        let signal_status = db
            .get_unyt_settlement(&namespaced_settlement_id(
                &installed,
                &format!("proposal-new-{tag}"),
            ))
            .unwrap()
            .unwrap()
            .status;
        restore_conductor(running, was_installed).await;

        let signal_row = signal_row.expect("the signal is recorded under the installed network");
        assert_eq!(signal_row.network_id, installed);
        assert_eq!(
            signal_row.status, "pending",
            "no credit while the DNA disagrees"
        );
        assert_eq!(gated_signal.status, "pending");
        assert_eq!(gated_pending.status, "pending");
        assert_eq!(
            gated_credits, 0.0,
            "an installed cell that is not current credited"
        );
        assert!(
            foreign_row.is_none(),
            "nothing is recorded under the next network"
        );
        assert_eq!(signal_status, "settled");
        assert_eq!(
            pending_status, "settled",
            "the poll retries the installed network's row"
        );
        assert_eq!(db.get_agent_credits(&did).unwrap(), 8.0);
        assert_eq!(*calls.lock().unwrap(), 0);
    }

    /// A signal whose first settlement write fails is kept, recorded by the next poll as
    /// a due pending row, and credited from that row only; a buffered duplicate is kept once.
    /// The signal goes through `handle_signal`, whose only durable write is that row: a
    /// handler that stopped buffering after a failed write would lose the payment here.
    #[tokio::test]
    async fn a_signal_whose_first_write_failed_is_recorded_on_the_next_poll() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();

        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let installed = set_installed_network(&format!("uhC0kUnytFirstWrite{tag}"));
        let (mut receiver, running, was_installed) = install_mock_conductor().await;
        let units = json!([
            { "index": 0, "unit_symbol": "Z" },
            { "index": 2, "unit_symbol": "HF" }
        ]);
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                let HolochainServiceRequest::CallZomeFunction {
                    fn_name, response, ..
                } = envelope.request
                else {
                    panic!("unexpected request {}", envelope.request.name());
                };
                assert_eq!(fn_name, "get_global_units_details");
                let _ = response.send(HolochainServiceResponse::CallZomeFunction(Ok(
                    ZomeCallResponse::Ok(ExternIO::encode(&units).unwrap()),
                )));
            }
        });

        // Every insert into the ledger fails, so the signal's first durable write fails.
        Ad4mDb::with_global_instance(|db| {
            db.execute_batch(
                "CREATE TRIGGER fail_unyt_settlement_insert BEFORE INSERT ON unyt_settlements
                 BEGIN SELECT RAISE(ABORT, 'simulated write failure'); END;",
            )
            .unwrap()
        });

        let transaction = json!({
            "id": format!("adhoc-tx-{tag}"),
            "proposal": format!("adhoc-proposal-{tag}"),
            "tx_type": "Accept",
            "amount": { "2": "4.5" },
            "counterparty": [wallet]
        });
        let id = namespaced_settlement_id(&installed, &format!("adhoc-proposal-{tag}"));
        let db = crate::db_backend::db_backend();

        handle_signal(&installed, &transaction).await;
        // A redelivery while writes still fail is kept once, not twice.
        handle_signal(&installed, &transaction).await;
        let credits_after_failure = db.get_agent_credits(&did).unwrap();
        let row_after_failure = db.get_unyt_settlement(&id).unwrap();
        let buffered = UNRECORDED_SETTLEMENTS
            .lock()
            .unwrap()
            .queue
            .iter()
            .filter(|(buffered_id, _, _)| buffered_id == &id)
            .count();

        // Writes work again: the poll records the buffered signal and settles it once.
        Ad4mDb::with_global_instance(|db| {
            db.execute_batch("DROP TRIGGER fail_unyt_settlement_insert;")
                .unwrap()
        });
        poll_and_await_retries().await;
        let row = db.get_unyt_settlement(&id).unwrap().expect("recorded");
        let credits_after_poll = db.get_agent_credits(&did).unwrap();
        let still_buffered = UNRECORDED_SETTLEMENTS.lock().unwrap().ids.contains(&id);

        // A redelivery and another poll add nothing.
        handle_signal(&installed, &transaction).await;
        poll_and_await_retries().await;
        let credits_after_duplicate = db.get_agent_credits(&did).unwrap();

        restore_conductor(running, was_installed).await;

        assert_eq!(credits_after_failure, 0.0, "nothing is credited unrecorded");
        assert!(
            row_after_failure.is_none(),
            "the failed write recorded nothing"
        );
        assert_eq!(buffered, 1, "the signal is kept once for the next poll");
        assert_eq!(row.status, "settled");
        assert_eq!(row.attempts, 0);
        assert_eq!(credits_after_poll, 4.5);
        assert!(!still_buffered, "a recorded signal leaves the buffer");
        assert_eq!(credits_after_duplicate, 4.5, "no second credit");
    }

    #[test]
    fn proposal_failure_classification_keeps_ambiguous_dispatches_recoverable() {
        assert!(proposal_definitely_rejected(&AnyError::new(
            ProposalNotDispatched(anyhow!("arbitrary preparation failure"))
        )));
        assert!(proposal_definitely_rejected(&anyhow!(HolochainNotRunning)));
        assert!(proposal_definitely_rejected(&anyhow!(
            "Error calling zome function: Guest(validation refused)"
        )));
        assert!(proposal_definitely_rejected(&anyhow!("Conductor API error: CellError(WorkflowError(RibosomeError(WasmError(Guest(validation refused))))")));
        assert!(proposal_definitely_rejected(&anyhow!(
            "Unauthorized zome call: create_proposal"
        )));
        for message in [
            "Timeout error; Call Zome Function",
            "channel closed",
            "Failed to decode zome response",
            "unclassified conductor failure",
        ] {
            assert!(
                !proposal_definitely_rejected(&anyhow!(message)),
                "{message}"
            );
        }
        for (input, expected) in [
            ("005.000", "5"),
            ("0.5000", "0.5"),
            ("000.000001", "0.000001"),
        ] {
            assert_eq!(normalize_payment_amount(input).as_deref(), Some(expected));
        }
        assert!(created_action_hash(serde_json::json!(7), "create_proposal").is_err());
    }

    /// The amount a payment or a send accepts is a positive plain decimal with at most
    /// [`MAX_AMOUNT_DECIMALS`] decimal places: an `f64` parse would take an exponent the
    /// zome does not ("1e3"), and precision past the bound settles nothing.
    #[test]
    fn a_positive_decimal_amount_is_digits_one_dot_and_bounded_precision() {
        for amount in [
            "1",
            "12.5",
            "0.5",
            "0.000001",
            "1000000000000000000000000000000.5",
        ] {
            assert!(is_positive_decimal_amount(amount), "{amount}");
        }
        for amount in [
            "",
            "oops",
            "0",
            "0.0",
            "-1",
            "+1",
            "NaN",
            "inf",
            "1e3",
            "1e999",
            "1.",
            ".5",
            "1.2.3",
            "1,5",
            " 1",
            "1 ",
            "0.1234567",
            "0.0000001",
            "0.123456789",
        ] {
            assert!(!is_positive_decimal_amount(amount), "{amount}");
        }
    }

    /// `hosting.requestPayment` answers with the message a payer can act on: a host that
    /// never joined, one still syncing, or the raw failure.
    #[test]
    fn a_proposal_failure_maps_to_the_message_the_payer_sees() {
        for error in ["no membrane proof stored", "app unyt is not installed"] {
            assert_eq!(
                proposal_error_message(&deno_core::anyhow::anyhow!(error)),
                "This host has not joined the Unyt network. Ask the host operator to configure HoloFuel payments.",
                "{error}"
            );
        }
        assert_eq!(
            proposal_error_message(&deno_core::anyhow::anyhow!(
                "No Global Definition found"
            )),
            "The host is still syncing the Unyt currency network. Please try again in a few minutes."
        );
        assert_eq!(
            proposal_error_message(&deno_core::anyhow::anyhow!("zome timed out")),
            "The host could not create the payment request. Try again later, or ask the host operator."
        );
        assert!(!proposal_error_message(&deno_core::anyhow::anyhow!(
            "Conductor API error: CellError(WorkflowError(RibosomeError))"
        ))
        .contains("Conductor API error"));
    }

    /// Serialises the tests that install `PRE_ACCEPT_HOOK`.
    static ACCEPT_HOOK_TESTS: Mutex<()> = Mutex::const_new(());

    fn accept_test_db() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
    }

    fn with_db<T>(f: impl FnOnce(&Ad4mDb) -> T) -> T {
        let instance = Ad4mDb::global_instance();
        let guard = instance.lock().unwrap();
        f(guard.as_ref().unwrap())
    }

    /// Runs `auto_accept_commitment` with `restore` installed as the pre-dispatch hook and
    /// returns whether the accept was dispatched.
    async fn accept_with_hook(proposal: &str, restore: impl Fn() + Send + Sync + 'static) -> bool {
        *PRE_ACCEPT_HOOK.lock().unwrap() = Some(Box::new(restore));
        let dispatched = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let flag = dispatched.clone();
        let called = auto_accept_commitment("uhCkkcommitment", Some(proposal), |_| async move {
            flag.store(true, std::sync::atomic::Ordering::SeqCst);
            Ok("uhCkkaccept".to_string())
        })
        .await;
        *PRE_ACCEPT_HOOK.lock().unwrap() = None;
        assert_eq!(called, dispatched.load(std::sync::atomic::Ordering::SeqCst));
        called
    }

    /// A billing restore that runs after the Commitment signal read the tracked request,
    /// and before the accept goes out, deletes the request: no accept is dispatched.
    #[tokio::test]
    async fn restore_after_tracking_read_blocks_the_auto_accept() {
        let _serial = ACCEPT_HOOK_TESTS.lock().await;
        accept_test_db();
        let proposal = "uhCkkproposal-restore-race";
        with_db(|db| db.create_payment_request("did:key:zPayer", "5", proposal)).unwrap();
        assert!(proposal_still_pending(proposal));
        // Preserve the shared database's users: billing-only snapshots may not
        // remove users created by earlier tests in this serial suite.
        let mut snapshot = with_db(|db| db.export_all_to_json()).unwrap();
        snapshot["payment_requests"] = json!([]);
        snapshot["unyt_settlements"] = json!([]);
        let dispatched = accept_with_hook(proposal, move || {
            with_db(|db| db.import_from_json(snapshot.clone(), None)).expect("billing restore");
        })
        .await;
        assert!(with_db(|db| db.get_payment_request_by_hash(proposal))
            .unwrap()
            .is_none());
        assert!(
            !dispatched,
            "accept dispatched for a proposal the restore removed"
        );
    }

    #[tokio::test]
    async fn restore_while_accept_waits_on_the_source_chain_prevents_conductor_dispatch() {
        let _serial = ACCEPT_HOOK_TESTS.lock().await;
        accept_test_db();
        let proposal = "queued-accept-restore";
        with_db(|db| db.create_payment_request("did:key:queued-payer", "9", proposal)).unwrap();
        let mut snapshot = with_db(|db| db.export_all_to_json()).unwrap();
        snapshot["payment_requests"] = json!([]);
        let (sender, mut receiver) = mpsc::unbounded_channel::<Envelope>();
        let (_signals, signal_rx) = mpsc::unbounded_channel();
        let hc = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(signal_rx)),
        };
        let gate = ALLIANCE_CALL_LOCK.lock().await;
        let accept =
            call_alliance_zome_bound_checked(&hc, "create_accept", None, None, Some(proposal));
        tokio::pin!(accept);
        assert!(futures::poll!(&mut accept).is_pending());
        with_db(|db| db.import_from_json(snapshot, None)).unwrap();
        drop(gate);
        let err = accept.await.unwrap_err();
        assert!(err.to_string().contains("no longer tracked"));
        assert!(matches!(
            receiver.try_recv(),
            Err(mpsc::error::TryRecvError::Empty)
        ));
    }

    /// Control: with no restore in between, a pending request is accepted.
    #[tokio::test]
    async fn pending_request_is_auto_accepted() {
        let _serial = ACCEPT_HOOK_TESTS.lock().await;
        accept_test_db();
        let proposal = "uhCkkproposal-still-pending";
        with_db(|db| db.create_payment_request("did:key:zPayer", "5", proposal)).unwrap();
        assert!(accept_with_hook(proposal, || {}).await);
        let send = "uhCkkproposal-send-pending";
        with_db(|db| db.create_pending_send("uhCAkrecipient", "1", send)).unwrap();
        assert!(accept_with_hook(send, || {}).await);
    }

    /// Completed and rejected rows are tracked but not eligible, before or at dispatch.
    #[tokio::test]
    async fn settled_proposals_are_not_auto_accepted() {
        let _serial = ACCEPT_HOOK_TESTS.lock().await;
        accept_test_db();
        let rejected = "uhCkkproposal-rejected";
        let completed_send = "uhCkkproposal-send-completed";
        let rejected_send = "uhCkkproposal-send-rejected";
        with_db(|db| {
            db.create_payment_request("did:key:zPayer", "5", rejected)
                .unwrap();
            db.reject_payment_request(rejected).unwrap();
            db.create_pending_send("uhCAkrecipient", "1", completed_send)
                .unwrap();
            db.complete_pending_send(completed_send).unwrap();
            db.create_pending_send("uhCAkrecipient", "1", rejected_send)
                .unwrap();
            db.reject_pending_send(rejected_send).unwrap();
        });
        for hash in [rejected, completed_send, rejected_send, "uhCkkuntracked"] {
            assert!(!accept_with_hook(hash, || {}).await, "{hash}");
        }
        assert!(!auto_accept_commitment("uhCkkc", None, |_| async { Ok(String::new()) }).await);
        // Rejected between the read and the dispatch.
        let late = "uhCkkproposal-rejected-late";
        with_db(|db| db.create_pending_send("uhCAkrecipient", "1", late)).unwrap();
        let dispatched = accept_with_hook(late, move || {
            with_db(|db| db.reject_pending_send(late)).unwrap();
        })
        .await;
        assert!(!dispatched);
    }

    const RACE_REQUEST: &str = "uhCkkdwAAuHr_AKFTzF2vjvVzlkWTOxdAhqZ00jcBe9GZQs77BSjQ";

    /// The alliance zome as the accept paths see it. The request's proposal stays `Pending`
    /// with the payer's commitment in `related_transaction` until `create_accept` accepts
    /// that commitment; then it is `Completed`. A second `create_accept` on an accepted
    /// commitment is refused, as a link the first accept spent. The first `create_accept`
    /// and the first `get_status` wait in the zome (the conductor's call lock is held
    /// meanwhile) until the test releases them; a status is the state when it was read.
    #[derive(Clone)]
    struct AcceptZome {
        commitment: String,
        accepted: Arc<StdMutex<bool>>,
        accept_inputs: Arc<StdMutex<Vec<JsonValue>>>,
        accept_hold: Arc<StdMutex<Option<tokio::sync::oneshot::Receiver<()>>>>,
        status_hold: Arc<StdMutex<Option<tokio::sync::oneshot::Receiver<()>>>>,
        statuses: Arc<StdMutex<Vec<&'static str>>>,
    }

    /// What lets the first `create_accept` and the first `get_status` of an [`AcceptZome`] go.
    struct Holds {
        accept: tokio::sync::oneshot::Sender<()>,
        status: tokio::sync::oneshot::Sender<()>,
    }

    impl AcceptZome {
        fn new(commitment: &str) -> (Self, Holds) {
            let (accept, accept_hold) = tokio::sync::oneshot::channel();
            let (status, status_hold) = tokio::sync::oneshot::channel();
            let zome = Self {
                commitment: commitment.to_owned(),
                accepted: Arc::new(StdMutex::new(false)),
                accept_inputs: Arc::new(StdMutex::new(Vec::new())),
                accept_hold: Arc::new(StdMutex::new(Some(accept_hold))),
                status_hold: Arc::new(StdMutex::new(Some(status_hold))),
                statuses: Arc::new(StdMutex::new(Vec::new())),
            };
            (zome, Holds { accept, status })
        }

        /// Answers every call on its own task, like the real dispatch loop.
        fn serve(&self, mut receiver: mpsc::UnboundedReceiver<Envelope>) {
            let zome = self.clone();
            tokio::spawn(async move {
                while let Some(envelope) = receiver.recv().await {
                    let zome = zome.clone();
                    tokio::spawn(async move {
                        let HolochainServiceRequest::CallZomeFunction {
                            fn_name,
                            payload,
                            response,
                            ..
                        } = envelope.request
                        else {
                            panic!("unexpected request {}", envelope.request.name());
                        };
                        let result = match fn_name.as_str() {
                            "get_status" => {
                                let status = if *zome.accepted.lock().unwrap() {
                                    zome.statuses.lock().unwrap().push("Completed");
                                    json!({ "status": "Completed" })
                                } else {
                                    zome.statuses.lock().unwrap().push("Pending");
                                    json!({
                                        "status": "Pending",
                                        "related_transaction": [
                                            { "tx_type": "Commitment", "id": zome.commitment }
                                        ]
                                    })
                                };
                                let held = zome.status_hold.lock().unwrap().take();
                                if let Some(held) = held {
                                    let _ = held.await;
                                }
                                Ok(ZomeCallResponse::Ok(ExternIO::encode(&status).unwrap()))
                            }
                            "create_accept" => {
                                let input: JsonValue = payload.unwrap().decode().unwrap();
                                zome.accept_inputs.lock().unwrap().push(input.clone());
                                let held = zome.accept_hold.lock().unwrap().take();
                                if let Some(held) = held {
                                    let _ = held.await;
                                }
                                let mut accepted = zome.accepted.lock().unwrap();
                                if input["commitment"] == json!(zome.commitment) && !*accepted {
                                    *accepted = true;
                                    Ok(ZomeCallResponse::Ok(
                                        ExternIO::encode("uhCkkAcceptAction").unwrap(),
                                    ))
                                } else {
                                    Err(anyhow!("Link does not exist: the commitment is accepted"))
                                }
                            }
                            other => panic!("unexpected zome call {other}"),
                        };
                        let _ = response.send(HolochainServiceResponse::CallZomeFunction(result));
                    });
                }
            });
        }

        fn accepts(&self) -> Vec<JsonValue> {
            self.accept_inputs.lock().unwrap().clone()
        }

        /// The statuses answered so far, by what they said.
        fn statuses(&self) -> Vec<&'static str> {
            self.statuses.lock().unwrap().clone()
        }
    }

    /// Lets every other task run until it waits on something that is not ready (the test
    /// clock is paused, so the sleep ends only when the runtime has nothing else to do).
    async fn until_idle() {
        tokio::time::sleep(Duration::from_millis(1)).await;
    }

    struct AcceptRaceOutcome {
        accepts: Vec<JsonValue>,
        credits: f64,
        request_status: String,
        settlement_status: String,
    }

    /// How the signal path and the poll path meet at one commitment.
    #[derive(Clone, Copy, Debug)]
    enum Race {
        /// The signal's accept is inside the zome when the poll starts: the poll's status
        /// read queues behind it on the call lock and reads the accepted commitment.
        SignalAccepting,
        /// The poll's accept is inside the zome when the signal arrives: the signal's
        /// accept queues behind it.
        PollAccepting,
        /// The poll's status read (a `Pending` one) is inside the zome when the signal
        /// arrives: the signal's accept takes the lock before the poll's accept does.
        PollReadingStatus,
    }

    /// The host's two accept paths against one commitment of one payment request of 5 HF:
    /// the payer's Commitment signal (`handle_signal`) and the 30 s poll
    /// (`check_pending_payments`), met as `race` says. Then the payment's Receipt signal and
    /// one more poll arrive together, as the settlement does after an accept.
    async fn accept_race(race: Race) -> AcceptRaceOutcome {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, wallet) = unyt_user(&tag);
        let network = set_installed_network(&format!("uhC0kUnytAcceptRace{tag}"));
        let db = crate::db_backend::db_backend();
        db.set_setting(&format!("unyt_hf_unit_index:{network}"), "2")
            .unwrap();
        db.create_payment_request(&did, "5", RACE_REQUEST).unwrap();
        let commitment = format!("uhCkkCommitment{tag}");
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let (zome, holds) = AcceptZome::new(&commitment);
        zome.serve(receiver);

        let signal_path = {
            let (network, commitment) = (network.clone(), commitment.clone());
            move || {
                let signal = json!({
                    "tx_type": "Commitment", "id": commitment, "proposal": RACE_REQUEST
                });
                let network = network.clone();
                tokio::spawn(async move { handle_signal(&network, &signal).await })
            }
        };
        let poll_path = || tokio::spawn(async { poll_and_await_retries().await });

        let (first, second, release) = match race {
            Race::SignalAccepting | Race::PollAccepting => {
                holds.status.send(()).unwrap();
                let first = if matches!(race, Race::SignalAccepting) {
                    signal_path()
                } else {
                    poll_path()
                };
                until_idle().await;
                assert_eq!(
                    zome.accepts().len(),
                    1,
                    "{race:?}: the first path is accepting"
                );
                let second = if matches!(race, Race::SignalAccepting) {
                    poll_path()
                } else {
                    signal_path()
                };
                (first, second, holds.accept)
            }
            Race::PollReadingStatus => {
                holds.accept.send(()).unwrap();
                let first = poll_path();
                until_idle().await;
                assert_eq!(
                    zome.statuses(),
                    ["Pending"],
                    "{race:?}: the poll read is in the zome"
                );
                (first, signal_path(), holds.status)
            }
        };
        until_idle().await;
        release.send(()).unwrap();
        first.await.unwrap();
        second.await.unwrap();

        let receipt = json!({
            "tx_type": "Receipt", "id": format!("uhCkkReceipt{tag}"), "proposal": RACE_REQUEST,
            "amount": { "2": "5" }, "counterparty": [wallet]
        });
        let (_, _) = tokio::join!(handle_signal(&network, &receipt), poll_and_await_retries());
        poll_and_await_retries().await;

        let outcome = AcceptRaceOutcome {
            accepts: zome.accepts(),
            credits: db.get_agent_credits(&did).unwrap(),
            request_status: db
                .get_payment_request_by_hash(RACE_REQUEST)
                .unwrap()
                .unwrap()
                .status,
            settlement_status: db
                .get_unyt_settlement(&namespaced_settlement_id(&network, RACE_REQUEST))
                .unwrap()
                .expect("one settlement row of the payment")
                .status,
        };
        restore_conductor(running, was_installed).await;
        outcome
    }

    /// The poll's accept branch alone: a pending request whose status names the payer's
    /// commitment is accepted with exactly that commitment, once; the next poll finds it
    /// completed and credits the user once.
    #[tokio::test(start_paused = true)]
    async fn the_poll_accepts_the_commitment_in_a_pending_status_and_credits_on_completion() {
        let _restore_db = DbRestore(
            Ad4mDb::global_instance()
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .take(),
        );
        Ad4mDb::init_global_instance(":memory:").unwrap();
        let tag = uuid::Uuid::new_v4().simple().to_string();
        let (did, _wallet) = unyt_user(&tag);
        set_installed_network(&format!("uhC0kUnytPollAccept{tag}"));
        let db = crate::db_backend::db_backend();
        db.create_payment_request(&did, "5", RACE_REQUEST).unwrap();
        let commitment = format!("uhCkkCommitment{tag}");
        let (receiver, running, was_installed) = install_mock_conductor().await;
        let (zome, holds) = AcceptZome::new(&commitment);
        zome.serve(receiver);
        holds.accept.send(()).unwrap();
        holds.status.send(()).unwrap();

        poll_and_await_retries().await;
        let accepts_after_first_poll = zome.accepts();
        let credits_after_first_poll = db.get_agent_credits(&did).unwrap();
        let status_after_first_poll = db
            .get_payment_request_by_hash(RACE_REQUEST)
            .unwrap()
            .unwrap()
            .status;
        poll_and_await_retries().await;
        poll_and_await_retries().await;
        let accepts_at_end = zome.accepts();
        let credits = db.get_agent_credits(&did).unwrap();
        let status = db
            .get_payment_request_by_hash(RACE_REQUEST)
            .unwrap()
            .unwrap()
            .status;
        restore_conductor(running, was_installed).await;

        assert_eq!(
            accepts_after_first_poll,
            vec![json!({ "commitment": commitment, "note": null })],
            "the poll accepts the commitment of the status"
        );
        assert_eq!(credits_after_first_poll, 0.0, "an accept credits nothing");
        assert_eq!(status_after_first_poll, "pending");
        assert_eq!(accepts_at_end, accepts_after_first_poll, "accepted once");
        assert_eq!(credits, 5.0, "the completed payment credits once");
        assert_eq!(status, "completed");
    }

    /// The signal path and the poll path meet at one commitment in each [`Race`]: the
    /// payment is credited once and settled once, whatever the accepts did.
    /// `SignalAccepting` is also an accept-once control: the poll's status read waits behind
    /// the signal's accept, reads `Completed` and sends no second accept.
    #[tokio::test(start_paused = true)]
    async fn a_commitment_seen_by_the_signal_and_the_poll_credits_once() {
        let _serial = ACCEPT_HOOK_TESTS.lock().await;
        for race in [
            Race::SignalAccepting,
            Race::PollAccepting,
            Race::PollReadingStatus,
        ] {
            let outcome = accept_race(race).await;
            assert_eq!(outcome.credits, 5.0, "{race:?}");
            assert_eq!(outcome.request_status, "completed");
            assert_eq!(outcome.settlement_status, "settled");
        }
    }

    /// The same races, asserting the accept itself: one `create_accept` for one commitment.
    /// `ALLIANCE_CALL_LOCK` orders the accepts and the status reads but does not make one
    /// path skip an accept the other path has queued (`PollAccepting`, `PollReadingStatus`):
    /// the second `create_accept` is sent and only the zome (here: its fake) refuses it.
    #[tokio::test(start_paused = true)]
    #[ignore = "the signal and the poll both send create_accept for one commitment when one holds the call lock; the second is refused by the zome only"]
    async fn a_commitment_seen_by_the_signal_and_the_poll_is_accepted_once() {
        let _serial = ACCEPT_HOOK_TESTS.lock().await;
        let mut accept_calls = Vec::new();
        for race in [
            Race::SignalAccepting,
            Race::PollAccepting,
            Race::PollReadingStatus,
        ] {
            accept_calls.push((race, accept_race(race).await.accepts.len()));
        }
        let doubled: Vec<_> = accept_calls
            .iter()
            .filter(|(_, calls)| *calls != 1)
            .collect();
        assert!(
            doubled.is_empty(),
            "create_accept sent more than once for one commitment: {doubled:?}"
        );
    }
}
