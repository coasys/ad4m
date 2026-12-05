//! Unyt/mHOT currency integration service.
//!
//! Manages the alliance DNA on the Holochain conductor, providing payment
//! request/acceptance flows and balance queries for the hosting credit system.

use std::collections::BTreeMap;
use std::path::Path;
use std::sync::Arc;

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
    /// Held across every alliance zome call (`call_alliance_zome`). Unyt reaches the
    /// dispatcher from Rust, not through a language runtime, so nothing else serializes it,
    /// and since #1133 the dispatcher runs zome calls concurrently. Unyt's writes race each
    /// other on one source chain: the per-signal `handle_signal` tasks and the poll loop
    /// (`check_pending_payments` / `check_pending_sends`) both commit and accept.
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
    match maybe_get_holochain_service().await {
        Some(hc) => matches!(hc.get_app_info(UNYT_APP_ID.to_string()).await, Ok(Some(_))),
        None => false,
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

/// Input for `create_commitment` zome call.
#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct CommitmentInput {
    pub counterparty: String,
    pub amount: BTreeMap<String, String>,
    pub note: Option<String>,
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
        if !maybe_get_holochain_service()
            .await
            .is_some_and(|service| !service.is_stopped())
        {
            return Err(HolochainNotRunning.into());
        }
        match install_alliance_dna(&data_path).await {
            Ok(()) => {
                *installed = true;

                // After install: obtain hc-auth bootstrap credentials and
                // restart the conductor with the space override so the unyt
                // DNA can reach the network.
                setup_bootstrap_auth().await;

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
                    capture_dna_hash().await;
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
            capture_dna_hash().await;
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
        capture_dna_hash().await;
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
                capture_dna_hash().await;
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
    let happ_yaml = joining_config().happ_yaml(&dna_path.to_string_lossy());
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

    // Build roles_settings with membrane proof if available
    let roles_settings = match get_membrane_proof() {
        Some(proof_b64) => match base64::engine::general_purpose::STANDARD.decode(&proof_b64) {
            Ok(proof_bytes) => {
                info!(
                    "Using stored membrane proof ({} bytes) for DNA installation",
                    proof_bytes.len()
                );
                let membrane_proof = MembraneProof::from(SerializedBytes::from(
                    holochain::prelude::UnsafeBytes::from(proof_bytes),
                ));
                let mut settings = HashMap::new();
                settings.insert(
                    UNYT_CELL_NAME.into(),
                    RoleSettings::Provisioned {
                        membrane_proof: Some(membrane_proof),
                        modifiers: None,
                        // HC 0.7.0 added init_properties: opaque app-defined
                        // bytes made available to the cell during init().
                        // Unyt doesn't use this facility — None means "no
                        // extra bytes at init".
                        init_properties: None,
                    },
                );
                Some(settings)
            }
            Err(e) => {
                warn!(
                    "Failed to decode membrane proof base64: {}. Installing without proof.",
                    e
                );
                None
            }
        },
        None => {
            warn!("No membrane proof stored — DNA installation may fail if membrane proof is required");
            None
        }
    };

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

    match hc.install_app(payload).await {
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
    capture_dna_hash().await;

    Ok(())
}

/// Reinstall the alliance DNA (uninstall old, install new).
pub async fn reinstall() -> Result<(), AnyError> {
    let hc = match crate::holochain_service::holochain_service_once_started().await {
        Some(hc) => hc,
        None => {
            return Err(deno_core::anyhow::anyhow!(
                "Holochain service not available"
            ))
        }
    };

    // Uninstall existing
    info!("Uninstalling old Unyt alliance DNA...");
    if let Err(e) = hc.remove_app(UNYT_APP_ID.to_string()).await {
        warn!("Failed to uninstall old Unyt DNA (may not exist): {}", e);
    }

    // Reset install flag
    {
        let mut installed = INSTALL_ONCE.lock().await;
        *installed = false;
    }

    let data_path = {
        let config = crate::config::get_global_config();
        std::path::PathBuf::from(
            config
                .app_data_path
                .as_ref()
                .ok_or_else(|| deno_core::anyhow::anyhow!("App data path not configured"))?,
        )
    };

    // The old material belongs to the old DNA hash and maybe another auth server.
    forget_bootstrap_auth();

    do_install(&data_path, &hc).await?;

    // After reinstall: set up bootstrap auth (same as fresh install)
    setup_bootstrap_auth().await;

    let mut installed = INSTALL_ONCE.lock().await;
    *installed = true;
    Ok(())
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
    // Check if we already have one stored (and it's valid)
    if let Some(existing) = crate::db_backend::db_backend()
        .get_setting("unyt_agent_key")
        .unwrap_or(None)
    {
        // Validate it's in the correct format
        if holochain::prelude::AgentPubKey::try_from(existing.as_str()).is_ok() {
            return Ok(existing);
        }
        warn!("Stored Unyt agent key is in invalid format, regenerating...");
    }

    let hc = match crate::holochain_service::holochain_service_once_started().await {
        Some(hc) => hc,
        None => {
            return Err(deno_core::anyhow::anyhow!(
                "Holochain service not available"
            ))
        }
    };

    let agent_key = hc.new_sign_keypair_random().await?;
    // Use Holochain's native Display format: "u" + base64url_no_pad(39 bytes)
    let key_str = agent_key.to_string();

    crate::db_backend::db_backend().set_setting("unyt_agent_key", &key_str)?;

    info!("Generated and stored Unyt agent key: {}", key_str);
    Ok(key_str)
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
/// `GET /v1/info`), stored by [`set_joining_response`]. Until one is stored, the pinned MainNet
/// values ([`JoiningConfig::mainnet`]), with bootstrap, relay and auth URLs replaced when
/// `AD4M_UNYT_MAINNET_BOOTSTRAP_URL`, `AD4M_UNYT_MAINNET_RELAY_URL` or
/// `AD4M_UNYT_MAINNET_AUTH_URL` is set. `GET /v1/info` publishes the seed and the keys, not
/// those URLs.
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

/// The stored joining config, or MainNet when none is stored.
pub fn joining_config() -> JoiningConfig {
    if let Some(provision) = crate::unyt_join::stored_provision() {
        return provision.config;
    }
    crate::db_backend::db_backend()
        .get_setting("unyt_joining_config")
        .ok()
        .flatten()
        .and_then(|json| serde_json::from_str::<JoiningConfig>(&json).ok())
        .unwrap_or_else(|| {
            let (bootstrap_url, relay_url, auth_server_url) =
                crate::unyt_join::mainnet_network_urls(|k| std::env::var(k).ok());
            let mut config = JoiningConfig::mainnet();
            config.bootstrap_url = bootstrap_url;
            config.relay_url = relay_url;
            config.auth_server_url = auth_server_url;
            config
        })
}

/// Stores the network a joining-service response names ([`JoiningConfig::from_response`]),
/// and the alliance role's membrane proof when it carries one. The next install uses both.
pub fn set_joining_response(response: &JsonValue) -> Result<JoiningConfig, AnyError> {
    let config = JoiningConfig::from_response(response)?;
    crate::db_backend::db_backend()
        .set_setting("unyt_joining_config", &serde_json::to_string(&config)?)?;
    if let Some(proof) = response
        .pointer(&format!("/roles/{UNYT_CELL_NAME}/membrane_proof"))
        .and_then(JsonValue::as_str)
    {
        set_membrane_proof(proof)?;
    }
    set_install_error(None);
    info!(
        "Stored Unyt joining config: seed {}, bootstrap {}",
        config.network_seed, config.bootstrap_url
    );
    Ok(config)
}

/// Fetch a challenge from the hc-auth `/now` endpoint, sign it with the unyt
/// agent key, and return the base64-encoded auth material JSON for the
/// bootstrap server.
///
/// The resulting string is suitable for `base64_auth_material` in the
/// conductor config's space override.
pub async fn get_or_create_auth_material() -> Result<String, AnyError> {
    let dna_hash = non_empty_setting("unyt_dna_hash")
        .ok_or_else(|| deno_core::anyhow::anyhow!("the Unyt DNA hash is not known yet"))?;
    if let Some(existing) = bound_auth_material(&dna_hash) {
        return Ok(existing);
    }

    let auth_server_url = joining_config().auth_server_url;
    let auth_material = create_auth_material(&auth_server_url).await?;
    store_bound_auth_material(&dna_hash, &auth_server_url, &auth_material)?;
    info!("Stored unyt bootstrap auth material");

    Ok(auth_material)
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
        .map_err(|e| deno_core::anyhow::anyhow!("Failed to GET {}: {}", now_url, e))?
        .text()
        .await
        .map_err(|e| deno_core::anyhow::anyhow!("Failed to read /now response: {}", e))?;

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

/// One value: "<binding>\n<material>". The older keys `unyt_auth_material` (plain) and
/// `unyt_auth_material_for` are ignored, so material from before counts as absent.
const AUTH_MATERIAL_KEY: &str = "unyt_auth_bound";

/// A settings value, with an empty string read as absent (there is no delete).
fn non_empty_setting(key: &str) -> Option<String> {
    crate::db_backend::db_backend()
        .get_setting(key)
        .unwrap_or(None)
        .filter(|v| !v.is_empty())
}

/// What a piece of auth material was made for: the space (DNA hash) and the hc-auth
/// server that issued the challenge.
fn auth_binding(dna_hash: &str, auth_server_url: &str) -> String {
    format!("{dna_hash} {}", auth_server_url.trim_end_matches('/'))
}

/// Auth material stored for the space of `dna_hash` and the current auth server.
/// Material without a binding (stored before it existed), for another DNA hash or from
/// another auth server counts as absent.
pub fn bound_auth_material(dna_hash: &str) -> Option<String> {
    let expected = auth_binding(dna_hash, &joining_config().auth_server_url);
    let stored = non_empty_setting(AUTH_MATERIAL_KEY)?;
    let (binding, material) = stored.split_once('\n')?;
    (binding == expected && !material.is_empty()).then(|| material.to_string())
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
    if let Err(e) = crate::db_backend::db_backend().set_setting(AUTH_MATERIAL_KEY, "") {
        warn!("Failed to clear {}: {}", AUTH_MATERIAL_KEY, e);
    }
}

/// What [`setup_bootstrap_auth_with`] needs from the outside world. Lets a test run the
/// decision logic without an auth server or a conductor.
#[async_trait::async_trait]
trait BootstrapAuthEffects: Send + Sync {
    /// Fresh auth material from the hc-auth server at `auth_server_url`.
    async fn create_auth_material(&self, auth_server_url: &str) -> Result<String, AnyError>;
    /// Reads the installed alliance cell's DNA hash and stores it as `unyt_dna_hash`.
    async fn capture_dna_hash(&self);
    /// Restarts the conductor so the space override is (re)applied.
    async fn restart_conductor(&self);
    /// Pause between auth attempts.
    async fn retry_pause(&self);
}

struct LiveBootstrapAuth;

#[async_trait::async_trait]
impl BootstrapAuthEffects for LiveBootstrapAuth {
    async fn create_auth_material(&self, auth_server_url: &str) -> Result<String, AnyError> {
        create_auth_material(auth_server_url).await
    }
    async fn capture_dna_hash(&self) {
        capture_dna_hash().await
    }
    async fn restart_conductor(&self) {
        info!("Restarting Holochain conductor to apply unyt space override...");
        match crate::holochain_service::HolochainService::restart_service().await {
            Ok(()) => {
                info!("Holochain conductor restarted with unyt space override");
                let mut waited = 0;
                while maybe_get_holochain_service().await.is_none() {
                    tokio::time::sleep(tokio::time::Duration::from_secs(2)).await;
                    waited += 2;
                    if waited > 60 {
                        error!("Holochain service did not come back up within 60s after restart");
                        return;
                    }
                }
                info!("Holochain service is back up after restart");
            }
            Err(e) => error!("Failed to restart conductor after auth setup: {}", e),
        }
    }
    async fn retry_pause(&self) {
        tokio::time::sleep(tokio::time::Duration::from_secs(3)).await;
    }
}

/// Obtain hc-auth bootstrap credentials and restart the conductor so the
/// unyt DNA space has its own bootstrap/signal with auth material.
///
/// This is a best-effort operation — if any step fails the DNA is still
/// installed and will simply not have network access until the next restart
/// (at which point the auth material will be retried).
async fn setup_bootstrap_auth() {
    setup_bootstrap_auth_with(&LiveBootstrapAuth).await
}

async fn setup_bootstrap_auth_with(effects: &dyn BootstrapAuthEffects) {
    // The DNA hash of the cell installed now (do_install captured it; capture again if not).
    let dna_hash = match non_empty_setting("unyt_dna_hash") {
        Some(h) => h,
        None => {
            effects.capture_dna_hash().await;
            match non_empty_setting("unyt_dna_hash") {
                Some(h) => h,
                None => {
                    error!(
                        "Failed to capture DNA hash after install — cannot set up space override"
                    );
                    return;
                }
            }
        }
    };

    // Material made for this DNA hash and this auth server: the conductor already
    // started with this override, nothing to do.
    if bound_auth_material(&dna_hash).is_some() {
        info!(
            "Bootstrap auth material for DNA {} already exists, skipping setup",
            dna_hash
        );
        return;
    }

    info!(
        "Setting up hc-auth bootstrap credentials for unyt DNA {}...",
        dna_hash
    );
    let auth_server_url = joining_config().auth_server_url;
    let mut auth_ok = false;
    for attempt in 1..=3 {
        match effects.create_auth_material(&auth_server_url).await {
            Ok(auth_material) => {
                if let Err(e) =
                    store_bound_auth_material(&dna_hash, &auth_server_url, &auth_material)
                {
                    error!("Failed to store auth material: {}", e);
                    return;
                }
                info!(
                    "Stored unyt bootstrap auth material for {}",
                    auth_server_url
                );
                auth_ok = true;
                break;
            }
            Err(e) => {
                warn!(
                    "Failed to create hc-auth material (attempt {}/3): {}",
                    attempt, e
                );
                if attempt < 3 {
                    effects.retry_pause().await;
                }
            }
        }
    }
    if !auth_ok {
        error!("Failed to create hc-auth material after 3 attempts. The unyt DNA will not have network access until this is resolved.");
        return;
    }

    // New material (and, after a reinstall, a new DNA hash): the running conductor's
    // space override is stale, restart it.
    effects.restart_conductor().await;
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
async fn capture_dna_hash() {
    let hc = match maybe_get_holochain_service().await {
        Some(hc) => hc,
        None => return,
    };

    if let Ok(Some(app_info)) = hc.get_app_info(UNYT_APP_ID.to_string()).await {
        for (_role, cells) in &app_info.cell_info {
            for cell_info in cells {
                if let holochain::conductor::api::CellInfo::Provisioned(cell) = cell_info {
                    let dna_hash_hex = cell
                        .cell_id
                        .dna_hash()
                        .get_raw_39()
                        .iter()
                        .map(|b| format!("{:02x}", b))
                        .collect::<String>();
                    let mut lock = ALLIANCE_DNA_HASH.write().await;
                    *lock = Some(dna_hash_hex.clone());
                    info!(
                        "Captured alliance DNA hash for signal routing: {}",
                        dna_hash_hex
                    );

                    // Persist the DNA hash in Holochain string format for the
                    // conductor config space_overrides key.
                    let dna_hash_str = cell.cell_id.dna_hash().to_string();
                    if let Err(e) =
                        crate::db_backend::db_backend().set_setting("unyt_dna_hash", &dna_hash_str)
                    {
                        warn!("Failed to persist unyt DNA hash: {}", e);
                    } else {
                        info!(
                            "Persisted unyt DNA hash for space override: {}",
                            dna_hash_str
                        );
                    }

                    return;
                }
            }
        }
    }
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
async fn call_zome(fn_name: &str, payload: Option<ExternIO>) -> Result<JsonValue, AnyError> {
    // Before the install lock: an install in progress must not hold up a call that
    // can already see the conductor is gone.
    running_holochain_service().await?;
    ensure_installed().await?;
    let hc = running_holochain_service().await?;

    let response = call_alliance_zome(&hc, fn_name, payload).await?;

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
async fn call_alliance_zome(
    hc: &HolochainServiceInterface,
    fn_name: &str,
    payload: Option<ExternIO>,
) -> Result<ZomeCallResponse, AnyError> {
    let _one_at_a_time = ALLIANCE_CALL_LOCK.lock().await;
    hc.call_zome_function(
        UNYT_APP_ID.to_string(),
        UNYT_CELL_NAME.to_string(),
        UNYT_ZOME.to_string(),
        fn_name.to_string(),
        payload,
        None,
    )
    .await
}

fn encode_payload<T: Serialize + std::fmt::Debug>(val: &T) -> Result<ExternIO, AnyError> {
    ExternIO::encode(val).map_err(|e| deno_core::anyhow::anyhow!("Failed to encode payload: {}", e))
}

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

/// Convert a `{"__binary": [byte, ...]}` JSON value to a base64 HoloHash string (e.g. "uhCAk...").
fn binary_json_to_holohash(val: &JsonValue) -> Option<String> {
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

/// Get the host's agent public key on the mHOT DHT.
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

/// The symbol of HoloFuel in the network's global units.
pub const HF_UNIT_SYMBOL: &str = "HF";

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

/// The HoloFuel unit index of this network: asked of the DNA once
/// (`get_global_units_details`), then kept with the joining config it belongs to.
async fn resolve_hf_unit_index() -> Result<String, AnyError> {
    // Keyed by the DNA hash: the network a unit index belongs to (seed and properties).
    let dna_hash = crate::db_backend::db_backend()
        .get_setting("unyt_dna_hash")
        .ok()
        .flatten()
        .ok_or_else(|| anyhow::anyhow!("the Unyt DNA hash is not known yet"))?;
    let key = hf_unit_index_key(&dna_hash);
    if let Some(index) = crate::db_backend::db_backend()
        .get_setting(&key)
        .ok()
        .flatten()
    {
        return Ok(index);
    }
    let units = call_zome("get_global_units_details", None).await?;
    let index = hf_unit_index(&units).ok_or_else(|| {
        anyhow::anyhow!("the network's global units name no {HF_UNIT_SYMBOL} unit: {units}")
    })?;
    if let Err(e) = crate::db_backend::db_backend().set_setting(&key, &index) {
        warn!("Failed to store the HF unit index: {}", e);
    }
    Ok(index)
}

/// Create a payment proposal targeting a user's mHOT agent key.
/// Returns the proposal action hash.
pub async fn create_proposal(
    amount_hot: &str,
    counterparty_agent_key: &str,
    note: Option<&str>,
) -> Result<String, AnyError> {
    let mut amount = BTreeMap::new();
    // The UnitMap is keyed by unit index (a symbol is refused): HoloFuel's, from the network.
    amount.insert(resolve_hf_unit_index().await?, amount_hot.to_string());

    let input = ProposalInput {
        counterparty: counterparty_agent_key.to_string(),
        amount,
        note: note.map(|n| n.to_string()),
        lane_definitions: vec![],
    };

    let result = call_zome("create_proposal", Some(encode_payload(&input)?)).await?;
    log::trace!("🐝 create_proposal raw result: {:?}", result);

    // ActionHashB64 comes back as a string like "uhCkk..."
    match &result {
        JsonValue::String(hash) => Ok(hash.clone()),
        // If it comes as binary, convert to HoloHash string
        other => {
            if let Some(hash_str) = binary_json_to_holohash(other) {
                Ok(hash_str)
            } else {
                Ok(serde_json::to_string(other)?)
            }
        }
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

/// Get actionable transactions from notification links.
pub async fn get_actionable_transactions(links: JsonValue) -> Result<JsonValue, AnyError> {
    call_zome("get_actionable_transactions", Some(encode_payload(&links)?)).await
}

/// Send mHOT to an external address (host withdrawal).
/// Creates a proposal with negative amount (offer to send) to the recipient.
/// The recipient's AD4M will auto-commit, then we auto-accept.
/// A positive plain decimal: digits, optionally one `.` and more digits, not zero. No sign,
/// exponent, spaces or separators. At most 40 characters.
pub fn is_positive_decimal_amount(amount: &str) -> bool {
    if amount.is_empty() || amount.len() > 40 {
        return false;
    }
    let (int, frac) = match amount.split_once('.') {
        Some((i, f)) => (i, Some(f)),
        None => (amount, None),
    };
    let digits = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
    if !digits(int) || frac.is_some_and(|f| !digits(f)) {
        return false;
    }
    amount.bytes().any(|b| (b'1'..=b'9').contains(&b))
}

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
    // Negate the amount: negative = "I send to counterparty"
    let neg_amount = format!("-{}", amount_hot.trim_start_matches('-'));
    let proposal_hash = create_proposal(&neg_amount, recipient_agent_key, note).await?;

    // Track in DB so the poller can auto-accept when commitment arrives
    crate::db_backend::db_backend()
        .create_pending_send(recipient_agent_key, amount_hot, &proposal_hash)
        .map_err(|e| anyhow::anyhow!("Failed to track pending send in DB: {}", e))?;

    info!(
        "Created outgoing proposal {} to send {} HOT to {}",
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
    let input = AcceptInput {
        commitment: commitment_hash_b64.to_string(),
        note: note.map(|n| n.to_string()),
    };

    let result = call_zome("create_accept", Some(encode_payload(&input)?)).await?;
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

/// Helper: credit user and mark payment request as completed.
fn credit_and_complete(request: &crate::db::PaymentRequest) {
    let amount = match request.amount_hot.parse::<f64>() {
        Ok(amount) => amount,
        Err(e) => {
            error!("Failed to parse amount '{}': {}", request.amount_hot, e);
            return;
        }
    };

    let email = match crate::db_backend::db_backend().add_agent_credits(&request.agent_did, amount)
    {
        Ok(email) => email,
        Err(e) => {
            error!("Failed to credit agent {}: {}", request.agent_did, e);
            return;
        }
    };

    mark_credits_dirty(&email);
    info!("Credited user {} with {} HOT", email, amount);

    if let Some(ref action_hash) = request.proposal_action_hash {
        let _ = crate::db_backend::db_backend().complete_payment_request(action_hash);
    }
}

// ---------------------------------------------------------------------------
// Signal handling
// ---------------------------------------------------------------------------

/// Handle an incoming signal from the alliance DNA.
/// If it's a completed payment (Accept/Receipt), credit the user's account.
pub async fn handle_signal(payload_json: &JsonValue) {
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
            // Build commitment input from the proposal
            let counterparty = tx
                .get("counterparty")
                .and_then(|c| c.as_array())
                .and_then(|arr| arr.first())
                .and_then(|v| v.as_str());
            let amount_obj = tx.get("amount").and_then(|a| a.as_object());

            if let (Some(cp), Some(amt)) = (counterparty, amount_obj) {
                let mut amount = BTreeMap::new();
                for (k, v) in amt {
                    if let Some(val) = v.as_str() {
                        amount.insert(k.clone(), val.to_string());
                    }
                }
                let input = CommitmentInput {
                    counterparty: cp.to_string(),
                    amount,
                    note: Some("Auto-committed".to_string()),
                    lane_definitions: vec![],
                };
                match encode_payload(&input) {
                    Ok(payload) => match call_zome("create_commitment", Some(payload)).await {
                        Ok(result) => {
                            info!("Auto-committed to proposal {}: {:?}", proposal_hash, result)
                        }
                        Err(e) => {
                            warn!("Failed to auto-commit to proposal {}: {}", proposal_hash, e)
                        }
                    },
                    Err(e) => warn!(
                        "Failed to encode commitment payload for proposal {}: {}",
                        proposal_hash, e
                    ),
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
            let is_tracked = related_proposal.map_or(false, |hash| {
                matches!(
                    crate::db_backend::db_backend().get_pending_send_by_hash(hash),
                    Ok(Some(_))
                ) || matches!(
                    crate::db_backend::db_backend().get_payment_request_by_hash(hash),
                    Ok(Some(_))
                )
            });
            if !is_tracked {
                info!(
                    "Unyt signal: ignoring untracked commitment {}, not auto-accepting",
                    commitment_hash
                );
                return;
            }
            info!(
                "Unyt signal: incoming commitment {}, auto-accepting...",
                commitment_hash
            );
            match accept_commitment(commitment_hash, None).await {
                Ok(accept_hash) => info!(
                    "Auto-accepted commitment {} -> {}",
                    commitment_hash, accept_hash
                ),
                Err(e) => warn!(
                    "Failed to auto-accept commitment {}: {}",
                    commitment_hash, e
                ),
            }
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
            .or_else(|| tx_id.as_deref());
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

    // Extract the proposal hash so we can check idempotency against payment_requests
    let proposal_hash = tx
        .get("proposal")
        .and_then(|v| v.as_str())
        .or_else(|| tx.get("related_proposal").and_then(|v| v.as_str()))
        .or_else(|| tx_id.as_deref());

    // Idempotency: if we have a proposal hash, check whether this payment was already completed
    if let Some(hash) = proposal_hash {
        match crate::db_backend::db_backend().get_payment_request_by_hash(hash) {
            Ok(Some(ref req)) if req.status == "completed" => {
                info!(
                    "Unyt signal: payment for proposal {} already completed, ignoring duplicate",
                    hash
                );
                return;
            }
            _ => {}
        }
    }

    // Extract amount from the transaction
    // Only the HoloFuel unit pays: the amount under its index, never another unit's.
    let hf_index = match resolve_hf_unit_index().await {
        Ok(index) => index,
        Err(e) => {
            warn!("Unyt signal: could not resolve the HF unit index: {}", e);
            return;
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
            return;
        }
    };

    // Extract counterparty (the payer)
    let counterparty = tx
        .get("counterparty")
        .and_then(|c| c.as_array())
        .and_then(|arr| arr.first())
        .and_then(|v| v.as_str());

    let counterparty = match counterparty {
        Some(c) => c,
        None => {
            warn!("Unyt signal: could not extract counterparty from transaction");
            return;
        }
    };

    // Look up user by their mHOT wallet address (= agent pubkey)
    let user = crate::db_backend::db_backend().get_user_by_hot_wallet_address(counterparty);

    match user {
        Ok(Some((email, agent_did))) => match hot_amount.parse::<f64>() {
            Ok(amount_f64) => {
                // Verify pending request matches if we have a proposal hash
                if let Some(hash) = proposal_hash {
                    match crate::db_backend::db_backend().get_payment_request_by_hash(hash) {
                        Ok(Some(ref req)) => {
                            if req.agent_did != agent_did {
                                warn!(
                                    "Unyt signal: payment request payer mismatch for {}: expected {}, got {}",
                                    hash, req.agent_did, agent_did
                                );
                                return;
                            }
                        }
                        Ok(None) => {
                            // No tracked request — could be an ad-hoc payment, proceed
                        }
                        Err(e) => {
                            error!("DB error checking payment request {}: {}", hash, e);
                            return;
                        }
                    }
                }

                // Credit user first, then mark completed only on success
                if let Err(e) = crate::db_backend::db_backend().add_user_credits(&email, amount_f64)
                {
                    error!(
                        "Failed to credit user {} with {} HOT: {}",
                        email, amount_f64, e
                    );
                } else {
                    mark_credits_dirty(&email);
                    info!(
                        "Credited user {} with {} HOT from mHOT payment",
                        email, amount_f64
                    );
                    if let Some(hash) = proposal_hash {
                        let _ = crate::db_backend::db_backend().complete_payment_request(hash);
                    }
                }
            }
            Err(e) => {
                error!("Failed to parse HOT amount '{}': {}", hot_amount, e);
            }
        },
        Ok(None) => {
            info!(
                "Unyt signal: received payment from unknown wallet {}",
                counterparty
            );
        }
        Err(e) => {
            error!("Failed to look up user by wallet address: {}", e);
        }
    }
}

// ---------------------------------------------------------------------------
// Background payment polling
// ---------------------------------------------------------------------------

/// Check pending payment requests and credit users for completed ones.
/// Called periodically as a fallback for missed signals.
pub async fn check_pending_payments() {
    let pending = match crate::db_backend::db_backend().get_pending_payment_requests() {
        Ok(requests) => requests,
        Err(e) => {
            warn!("Failed to get pending payment requests: {}", e);
            return;
        }
    };

    if pending.is_empty() {
        return;
    }

    for request in pending {
        if let Some(ref action_hash) = request.proposal_action_hash {
            match get_status(action_hash).await {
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
                        credit_and_complete(&request);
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
                        match accept_commitment(&commitment_hash, None).await {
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
                    match accept_commitment(&commitment_hash, None).await {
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
    use super::*;
    use crate::db::Ad4mDb;
    use crate::holochain_service::interface::{
        Envelope, HolochainServiceRequest, HolochainServiceResponse,
    };
    use std::sync::Mutex as StdMutex;
    use std::time::Duration;
    use tokio::sync::{mpsc, Mutex};

    /// Records what setup_bootstrap_auth asked of the outside world.
    #[derive(Default)]
    struct FakeAuth {
        created_for: StdMutex<Vec<String>>,
        restarts: StdMutex<u32>,
        captured_hash: Option<String>,
    }

    #[async_trait::async_trait]
    impl BootstrapAuthEffects for FakeAuth {
        async fn create_auth_material(&self, url: &str) -> Result<String, AnyError> {
            self.created_for.lock().unwrap().push(url.to_string());
            Ok(format!("material-from-{url}"))
        }
        async fn capture_dna_hash(&self) {
            if let Some(h) = &self.captured_hash {
                crate::db_backend::db_backend()
                    .set_setting("unyt_dna_hash", h)
                    .unwrap();
            }
        }
        async fn restart_conductor(&self) {
            *self.restarts.lock().unwrap() += 1;
        }
        async fn retry_pause(&self) {}
    }

    /// The bootstrap-auth tests share the global settings table: run them one at a time.
    static AUTH_TEST_LOCK: Mutex<()> = Mutex::const_new(());

    /// A node that ran the old test-net DNA has auth material and a DNA hash stored.
    /// After a replace-join installs the MainNet cell (do_install overwrites
    /// `unyt_dna_hash`), setup must request new material from the current auth server
    /// and restart the conductor. Review P1-1 on #2075.
    #[tokio::test]
    async fn replace_join_on_old_node_renews_auth_and_restarts() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        // Old node: material from the old test-net auth server, old DNA hash.
        db.set_setting("unyt_auth_material", "old-testnet-material")
            .unwrap();
        db.set_setting("unyt_dna_hash", "uhC0kOLDTESTNET").unwrap();
        // The replace-join path, as reinstall() runs it.
        forget_bootstrap_auth();
        db.set_setting("unyt_dna_hash", "uhC0kMAINNET").unwrap();

        let fake = FakeAuth::default();
        setup_bootstrap_auth_with(&fake).await;

        let url = joining_config().auth_server_url;
        assert_eq!(*fake.created_for.lock().unwrap(), vec![url.clone()]);
        assert_eq!(*fake.restarts.lock().unwrap(), 1, "conductor must restart");
        assert_eq!(
            bound_auth_material("uhC0kMAINNET").as_deref(),
            Some(format!("material-from-{url}").as_str())
        );
        assert_eq!(bound_auth_material("uhC0kOLDTESTNET"), None);
    }

    /// Material stored without a binding (before this fix), or bound to another DNA
    /// hash, does not count: an upgraded node renews it even without reinstall().
    #[tokio::test]
    async fn unbound_or_foreign_auth_material_is_renewed() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        db.set_setting("unyt_auth_material", "old-testnet-material")
            .unwrap();
        db.set_setting(AUTH_MATERIAL_KEY, "").unwrap();
        db.set_setting("unyt_dna_hash", "uhC0kMAINNET").unwrap();
        assert_eq!(bound_auth_material("uhC0kMAINNET"), None);

        let fake = FakeAuth::default();
        setup_bootstrap_auth_with(&fake).await;
        assert_eq!(fake.created_for.lock().unwrap().len(), 1);
        assert_eq!(*fake.restarts.lock().unwrap(), 1);

        // A second start with material bound to this hash and server: nothing to do.
        let again = FakeAuth::default();
        setup_bootstrap_auth_with(&again).await;
        assert!(again.created_for.lock().unwrap().is_empty());
        assert_eq!(*again.restarts.lock().unwrap(), 0);
    }

    /// A fresh node (nothing stored) captures the hash, creates material, restarts.
    #[tokio::test]
    async fn fresh_node_creates_auth_and_restarts() {
        let _guard = AUTH_TEST_LOCK.lock().await;
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        forget_bootstrap_auth();
        crate::db_backend::db_backend()
            .set_setting("unyt_dna_hash", "")
            .unwrap();
        let fake = FakeAuth {
            captured_hash: Some("uhC0kFRESH".into()),
            ..Default::default()
        };
        setup_bootstrap_auth_with(&fake).await;
        assert_eq!(fake.created_for.lock().unwrap().len(), 1);
        assert_eq!(*fake.restarts.lock().unwrap(), 1);
        assert!(bound_auth_material("uhC0kFRESH").is_some());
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
}
