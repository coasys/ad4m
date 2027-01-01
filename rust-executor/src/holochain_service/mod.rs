use chrono::Duration;
use crypto_box::rand_core::OsRng;
use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use lazy_static::lazy_static;
use std::path::PathBuf;
use std::sync::Arc;
use tokio::sync::RwLock;

use holochain::conductor::api::{AppInfo, AppStatusFilter, CellInfo};
use holochain::conductor::config::{ConductorConfig, NetworkConfig, SpaceNetworkOverride};
use holochain::conductor::error::ConductorError;
use holochain::conductor::paths::DataRootPath;
use holochain::conductor::{ConductorBuilder, ConductorHandle};
use holochain::prelude::hash_type::Agent;
use holochain::prelude::{
    AppManifest, ExternIO, HoloHash, InstallAppPayload, Kitsune2NetworkMetricsRequest, Signal,
    Timestamp, ZomeCallParams, ZomeCallResponse,
};
use holochain::test_utils::itertools::Either;

use crate::logging::span;
use holochain_types::dna::ValidatedDnaManifest;
use holochain_types::websocket::AllowedOrigins;
use log::{error, info};
use rand::Rng;
use serde::{Deserialize, Serialize};
use tokio::select;
use tokio::sync::{mpsc, oneshot, Mutex};
use url2::Url2;

use tokio_stream::StreamExt;

#[cfg(test)]
mod caller_cells_tests;
pub mod conductor_startup;
pub(crate) mod dispatch;
pub mod holochain_service_extension;
pub(crate) mod interface;
#[cfg(test)]
mod same_dna_tests;
pub(crate) mod user_cells;

pub(crate) use interface::{
    get_holochain_service, holochain_service_once_started, maybe_get_holochain_service,
    ConductorStarting, Envelope, HolochainServiceInterface, HolochainServiceResponse, SERVICE_WAIT,
};

use self::dispatch::{run_dispatch_loop, ConductorDispatch};
use self::interface::set_holochain_service;

// Store the config globally so we can restart with the same configuration
lazy_static! {
    static ref HOLOCHAIN_CONFIG: Arc<RwLock<Option<LocalConductorConfig>>> =
        Arc::new(RwLock::new(None));
}

// Held for the whole of `restart_service`. Two restarts at once would both shut the
// same conductor down and each start a new one on the same data path and ports.
static RESTART_IN_FLIGHT: Mutex<()> = Mutex::const_new(());

//const COASYS_BOOTSTRAP_AGENT_INFO: &str = r#" ["g6VhZ2VudMQkeWyy+u7ziOZEejqRGCHVSjWuNDGCkHSFWpkp/DsXJFVDyWYdqXNpZ25hdHVyZcRAlYaUoegA0DB+U8F2cONLcoORjqz7WqW4dBSfvWyQ4AixLLB3h0jsvqGUo0UfowjUP1ntBhMjA8xo/oQateooDaphZ2VudF9pbmZvxPuGpXNwYWNlxCReuo1fprVD9jjsQWRglwEzVlWFiYB+4BEA7BQIwOpYgUgezPGlYWdlbnTEJHlssvru84jmRHo6kRgh1Uo1rjQxgpB0hVqZKfw7FyRVQ8lmHaR1cmxzkdlJd3NzOi8vc2lnbmFsLmhvbG8uaG9zdC90eDUtd3MvNEFNaGNWNHhpdFdPMHI2YUR1NjFwcW5jMW5LNjBmdkRfYTRyZUJmUFdTMKxzaWduZWRfYXRfbXPPAAABk/NOnPewZXhwaXJlc19hZnRlcl9tc84AEk+AqW1ldGFfaW5mb8QZgahhcnFfc2l6ZYKlcG93ZXIRpWNvdW50CA=="]"#;
#[derive(Clone)]
pub struct HolochainService {
    pub conductor: ConductorHandle,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct LocalConductorConfig {
    pub passphrase: String,
    pub conductor_path: String,
    pub data_path: String,
    pub use_bootstrap: bool,
    pub use_proxy: bool,
    pub use_local_proxy: bool,
    pub use_mdns: bool,
    /// Whether the conductor publishes the ops its cells write to the DHT. Read once, when the
    /// conductor starts. See `Ad4mConfig::hc_publish`.
    #[serde(default = "default_publish")]
    pub publish: bool,
    pub proxy_url: String,
    pub bootstrap_url: String,
    pub relay_url: Option<String>,
    pub app_port: u16,
}

fn default_publish() -> bool {
    true
}

impl LocalConductorConfig {
    /// Create a LocalConductorConfig from the global Ad4mConfig and a passphrase.
    pub fn from_ad4m_config(config: &crate::config::Ad4mConfig, passphrase: String) -> Self {
        let app_data_path = config
            .app_data_path
            .as_ref()
            .expect("app_data_path not set");
        let base = std::path::Path::new(app_data_path).join("ad4m");
        Self {
            passphrase,
            conductor_path: base.join("h").join("c").to_string_lossy().into_owned(),
            data_path: base.join("h").join("d").to_string_lossy().into_owned(),
            use_bootstrap: config.hc_use_bootstrap.unwrap_or(true),
            use_proxy: config.hc_use_proxy.unwrap_or(true),
            use_local_proxy: config.hc_use_local_proxy.unwrap_or(false),
            use_mdns: config.hc_use_mdns.unwrap_or(false),
            publish: config.hc_publish.unwrap_or(true),
            proxy_url: config.hc_proxy_url.clone().unwrap_or_default(),
            bootstrap_url: config.hc_bootstrap_url.clone().unwrap_or_default(),
            relay_url: config.hc_relay_url.clone(),
            app_port: config.hc_app_port.unwrap_or(1337),
        }
    }
}

/// A role may select a new cell while a request waits in the dispatch queue.
fn check_selected_cell(
    selected: &holochain::prelude::CellId,
    expected: Option<&holochain::prelude::CellId>,
) -> Result<(), AnyError> {
    if expected.is_some_and(|expected| expected != selected) {
        return Err(anyhow!(
            "Unyt cell changed before dispatch; no zome call was sent, retry on the current cell"
        ));
    }
    Ok(())
}

impl HolochainService {
    /// Formats an error with proper stacktrace formatting for readability
    fn format_error_with_stacktrace(err: &dyn std::fmt::Debug) -> String {
        let err_str = format!("{:?}", err);

        // Check if the error contains a stacktrace pattern
        if err_str.contains("RuntimeError:") && err_str.contains("\\n    at ") {
            // Replace escaped newlines with actual newlines throughout the error string
            // This will make the stacktrace readable line by line
            return err_str.replace("\\n", "\n");
        }

        err_str
    }

    pub async fn init(local_config: LocalConductorConfig) -> Result<(), AnyError> {
        // Store the config for potential restarts
        {
            let mut config_lock = HOLOCHAIN_CONFIG.write().await;
            *config_lock = Some(local_config.clone());
        }

        let (sender, receiver) = mpsc::unbounded_channel::<Envelope>();
        let (stream_sender, stream_receiver) = mpsc::unbounded_channel::<Signal>();
        let (new_app_ids_sender, mut new_app_ids_receiver) = mpsc::unbounded_channel::<AppInfo>();

        let inteface = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(stream_receiver)),
        };

        let (response_sender, response_receiver) = oneshot::channel();

        std::thread::spawn(move || {
            let rt = tokio::runtime::Builder::new_multi_thread()
                .thread_name(String::from("holochain_service"))
                .enable_all()
                .build()
                .expect("Failed to create Tokio runtime");
            let _guard = rt.enter();

            tokio::task::block_in_place(|| {
                rt.block_on(async move {
                    let service = HolochainService::new(local_config).await.unwrap();
                    let conductor_clone = service.conductor.clone();

                    // Spawn a new task to forward items from the stream to the receiver
                    let spawned_sig = tokio::spawn(async move {

                        let mut streams: tokio_stream::StreamMap<String, tokio_stream::wrappers::BroadcastStream<Signal>> = tokio_stream::StreamMap::new();
                        conductor_clone.list_apps(Some(AppStatusFilter::Enabled)).await.unwrap().into_iter().for_each(|app| {
                            let sig_broadcasters = conductor_clone.subscribe_to_app_signals(app.installed_app_id.clone());
                            streams.insert(app.installed_app_id.clone(), tokio_stream::wrappers::BroadcastStream::new(sig_broadcasters));
                        });

                        response_sender
                            .send(HolochainServiceResponse::InitComplete(Ok(())))
                            .unwrap();

                        loop {
                            tokio::select! {
                                Some((_, maybe_signal)) = streams.next() => {
                                    if let Ok(signal) = maybe_signal {
                                        let _ = stream_sender.send(signal);
                                    } else {
                                        log::error!("Got error from Holochain through app signal stream: {:?}", maybe_signal.expect_err("to be error since we're in else case"))
                                    }
                                }
                                Some(new_app_id) = new_app_ids_receiver.recv() => {
                                    let sig_broadcasters = conductor_clone.subscribe_to_app_signals(new_app_id.installed_app_id.clone());
                                    streams.insert(new_app_id.installed_app_id.clone(), tokio_stream::wrappers::BroadcastStream::new(sig_broadcasters));
                                }
                                // Backoff when no signals arrive and the StreamMap
                                // is empty — prevents select! from busy-spinning.
                                // Real signals arrive via the branches above.
                                _ = tokio::time::sleep(tokio::time::Duration::from_millis(100)) => {}
                                else => break,
                            }
                        }
                    });

                    // Requests are answered by the dispatch loop (see `dispatch`); `init`
                    // only owns the runtime, the signal fan-in above, and the wiring.
                    let dispatcher = Arc::new(ConductorDispatch {
                        service,
                        new_app_ids: new_app_ids_sender,
                    });
                    let spawned_receiver = tokio::spawn(run_dispatch_loop(receiver, dispatcher));

                    select! {
                        _ = spawned_sig => {},
                        _ = spawned_receiver => {},
                    }

                    error!("Holochain service exited")
                });
            })
        });

        match response_receiver.await? {
            HolochainServiceResponse::InitComplete(result) => result?,
            _ => unreachable!(),
        };

        //let agent_infos: Vec<String> = serde_json::from_str(COASYS_BOOTSTRAP_AGENT_INFO)?;
        //info!("Adding agent infos: {:?}", agent_infos);
        //if let Err(e) = inteface.add_agent_infos(agent_infos).await {
        //    error!("Error adding agent infos: {:?}", e);
        //}

        set_holochain_service(inteface).await;

        Ok(())
    }

    pub async fn restart_service() -> Result<(), AnyError> {
        let _restart_guard = RESTART_IN_FLIGHT.lock().await;
        log::info!("Restarting Holochain service...");

        // Get the stored config
        let config = {
            let config_lock = HOLOCHAIN_CONFIG.read().await;
            config_lock
                .clone()
                .ok_or_else(|| anyhow!("No Holochain config stored for restart"))?
        };

        // Shut down the old conductor first so it releases the port
        if let Some(hc) = maybe_get_holochain_service().await {
            log::info!("Shutting down old Holochain conductor...");
            if let Err(e) = hc.shutdown().await {
                log::warn!(
                    "Error shutting down old conductor (continuing anyway): {}",
                    e
                );
            }
            // Give the OS time to release the port
            tokio::time::sleep(std::time::Duration::from_secs(2)).await;
        }

        // Restart the service with the stored config
        Self::init(config).await
    }

    pub async fn get_stored_config() -> Option<LocalConductorConfig> {
        let config_lock = HOLOCHAIN_CONFIG.read().await;
        config_lock.clone()
    }

    pub async fn new(local_config: LocalConductorConfig) -> Result<HolochainService, AnyError> {
        // The conductor config is always constructed in code from
        // LocalConductorConfig. Nothing in AD4M has ever written a
        // conductor_config.yaml into conductor_path, so the old
        // "load_yaml if the file exists" branch (added 2023) only ever
        // served hand-authored files — and silently overrode the launcher/
        // CLI flags when one was present. Dropped on PR #907 (per Nico's
        // review question) together with the HC 0.6→0.7 yaml migration
        // shim that existed only to keep that branch loadable.
        let mut config = ConductorConfig::default();
        let data_root_path: DataRootPath =
            PathBuf::from(local_config.conductor_path.clone()).into();
        config.data_root_path = Some(data_root_path);
        config.admin_interfaces = None;

        config.network = conductor_network_config(&local_config);

        // Apply unyt space override: the unyt DNA gets its own bootstrap,
        // relay, and auth material. All other DNAs use the AD4M defaults above.
        //
        // The relay credential is the same hc-auth material as the bootstrap
        // credential, on `base64_relay_auth_material` next to this override's
        // relay URL. The conductor applies it only when the effective relay URL
        // is that URL and is not the conductor-wide relay. It is not copied
        // onto the conductor-wide relay, so other DNAs do not present it.
        // The URLs come from the Unyt joining config (MainNet until a joining
        // response is stored).
        let dna_hash_opt = crate::db_backend::db_backend()
            .get_setting("unyt_dna_hash")
            .ok()
            .flatten()
            .filter(|h| !h.is_empty());
        if let Some(dna_hash) = dna_hash_opt {
            // Grab the auth material stashed by setup_bootstrap_auth().
            // Without this the authenticated Unyt bootstrap will refuse the
            // connection. CodeRabbit review PR #907 finding #5.
            // Only material made for this DNA hash and the current auth server.
            // Fail closed: an old alliance DNA gets no override (no bootstrap, relay or auth).
            if let Some((joining, auth_material)) =
                crate::unyt_service::space_override_snapshot(&dna_hash)
            {
                if auth_material.is_none() {
                    info!(
                        "Applying unyt space override for DNA {} (no auth material \
                     stashed yet — first-run bootstrap; setup_bootstrap_auth \
                     will populate it)",
                        dna_hash
                    );
                } else {
                    info!(
                        "Applying unyt space override for DNA {} with base64 auth material",
                        dna_hash
                    );
                }
                apply_unyt_space_override(&mut config, &dna_hash, &joining, auth_material);
            } else {
                log::warn!(
                    "Unyt DNA {} is not the current alliance DNA: no space override (needs reinstall)",
                    dna_hash
                );
            }
        }

        info!(
            "Starting holochain conductor with config: {}",
            redacted_config_for_log(&config)
        );
        let passphrase_locked_array =
            sodoken::LockedArray::from(local_config.passphrase.as_bytes().to_vec());
        let passphrase = Arc::new(std::sync::Mutex::new(passphrase_locked_array));
        let conductor = ConductorBuilder::new()
            .config(config)
            .passphrase(Some(passphrase))
            .build()
            .await;

        if let Err(e) = conductor {
            info!("Could not start holochain conductor: {:#?}", e);
            panic!("Could not start holochain conductor: {:#?}", e);
        }

        info!("Started holochain conductor");

        let conductor = conductor.unwrap();

        let interface = conductor
            .clone()
            .add_app_interface(
                Either::Left(local_config.app_port),
                None,
                AllowedOrigins::Any,
                None,
            )
            .await;

        info!("Added app interface: {:?}", interface);

        let service = Self { conductor };

        Ok(service)
    }

    pub async fn install_app(
        &self,
        install_app_payload: InstallAppPayload,
    ) -> Result<AppInfo, AnyError> {
        if install_app_payload.installed_app_id.is_none() {
            return Err(anyhow!("App id is required"));
        }
        // Held for the whole install: every caller (Unyt service, conductor extension,
        // native paths) passes here, so none can skip the alliance generation.
        let _alliance_mutation = AllianceMutation::begin(
            install_app_payload
                .installed_app_id
                .as_deref()
                .unwrap_or_default(),
        );

        let mut app_id = install_app_payload.installed_app_id.clone().unwrap();

        //Check if app_id already exists
        let app_info = self.conductor.get_app_info(&app_id).await?;

        match app_info {
            None => {
                let _installing = span(format!("holochain.installApp {}", app_id));
                if let Err(e) = self
                    .conductor
                    .clone()
                    .install_app_bundle(install_app_payload)
                    .await
                {
                    // Same DNA hash + same agent key = the same cell. The conductor
                    // refuses to create a cell that an already-installed app owns
                    // (CellAlreadyExists), which happens when a language is published
                    // or templated without changing the network seed: the new language
                    // address yields a new app_id, but its cell is identical to the one
                    // backing the original language. The "new" app would be backed by
                    // exactly that cell anyway, so reuse the owning app instead of
                    // failing. All other install errors stay hard failures.
                    let ConductorError::CellAlreadyExists(cell_id) = &e else {
                        return Err(anyhow!("Could not install app: {:?}", e));
                    };
                    let owns_cell = |app: &AppInfo| {
                        app.cell_info.values().flatten().any(|ci| match ci {
                            CellInfo::Provisioned(c) => &c.cell_id == cell_id,
                            CellInfo::Cloned(c) => &c.cell_id == cell_id,
                            CellInfo::Stem(_) => false,
                        })
                    };
                    let owner = self
                        .conductor
                        .list_apps(None)
                        .await?
                        .into_iter()
                        .find(owns_cell);
                    match owner {
                        Some(owner) => {
                            info!(
                                "Could not install app '{}': cell {:?} already installed under app '{}'; reusing that app",
                                app_id, cell_id, owner.installed_app_id
                            );
                            app_id = owner.installed_app_id;
                        }
                        None => {
                            // The conductor's duplicate check compares against cells of
                            // installed apps, so this should be unreachable — but if the
                            // cell really has no owning app, there is nothing usable to
                            // recover to.
                            return Err(anyhow!(
                                "Could not install app '{}': cell {:?} already exists but no installed app owns it: {:?}",
                                app_id,
                                cell_id,
                                e
                            ));
                        }
                    }
                }
            }
            Some(_) => {
                info!("App already installed with id: {:?}", app_id);
            }
        }

        // Always ensure the app is enabled, even if already installed.
        // This is necessary because enable_app creates the K2 network space
        // via the join operation. If we don't call enable_app for already-installed
        // apps, their K2 spaces won't exist and p2p calls will fail with
        // "The K2 Space does not exist" error.
        let enabling = span(format!("holochain.enableApp {}", app_id));
        self.conductor
            .clone()
            .enable_app(app_id.clone())
            .await
            .map_err(|e| anyhow!("Could not enable app: {:?}", e))?;
        drop(enabling);

        // Get app info to extract cell IDs
        let app_info = self.conductor.get_app_info(&app_id).await?;
        let app_info =
            app_info.ok_or_else(|| anyhow!("App not found after enabling: {}", app_id))?;

        // Extract all cell IDs from the app
        let mut app_cell_ids = Vec::new();
        for (_role_name, cell_infos) in &app_info.cell_info {
            for cell_info in cell_infos {
                match cell_info {
                    CellInfo::Provisioned(cell) => app_cell_ids.push(cell.cell_id.clone()),
                    CellInfo::Cloned(cell) => {
                        if cell.enabled {
                            app_cell_ids.push(cell.cell_id.clone())
                        }
                    }
                    CellInfo::Stem(_) => {} // Stem cells are not yet instantiated
                }
            }
        }

        // Wait per-cell for the fork's `JoinComplete` event via its built-in
        // event-driven method. Fast (~ms) once the k2 space join returns Ok.
        // The fork's own enum doc says JoinComplete means "the agent has
        // successfully joined the k2 space, but peers may not yet be
        // discovered via bootstrap" — so an immediately-following
        // `add_agent_infos` may still hit K2SpaceNotFound. Handling that
        // was previously done here via a second sync per-DNA peer-store
        // wait, but that punished the common solo-node startup with ~11s
        // per DNA (Nico's PR #907 review). Fire-and-forget instead:
        // `add_agent_infos` already has bounded per-space retries plus a
        // fingerprint cache to short-circuit truly-unavailable spaces, so
        // the empty-store case is handled at the correct layer and
        // install_app returns as soon as the k2 join completes.
        for cell_id in &app_cell_ids {
            let _joining = span(format!("holochain.networkJoin {} {:?}", app_id, cell_id));
            if let Err(e) = self
                .conductor
                .await_cell_network_join_complete(cell_id, std::time::Duration::from_secs(10))
                .await
            {
                error!(
                    "Cell {:?} in app {} failed to join network: {:?}",
                    cell_id, app_id, e
                );
            }
        }

        let app_info = self.conductor.get_app_info(&app_id).await?;
        let app_info = app_info.ok_or_else(|| anyhow!("App not found: {}", app_id))?;
        Ok(app_info)
    }

    // Note: `await_initial_peer_discovery` (a synchronous per-DNA wait for the
    // first peer to appear in the peer store, gated on
    // `ConductorNetworkState::is_bootstrap_complete`) was removed in response
    // to Nico's PR #907 review. It made solo-node startup pay up to ~11s per
    // DNA of dead time before the first zome call, and the empty-peer-store
    // case it was defending against is now handled entirely by
    // `add_agent_infos` below via bounded per-space retries + a fingerprint
    // cache. If a future flow again needs a peer-arrival gate, the correct
    // shape is a `Conductor` wrapper method on the fork that subscribes to
    // `NetworkEvent::BootstrapComplete` (see
    // `crates/holochain/src/conductor/conductor.rs` next to
    // `await_cell_network_join_complete`), not an AD4M-side poll loop.
    // Historical shape preserved in git via commit that removed it.

    #[cfg(any())]
    async fn _removed_await_initial_peer_discovery(
        &self,
        dna_hash: &DnaHash,
        timeout: std::time::Duration,
    ) {
        const POLL_INTERVAL: std::time::Duration = std::time::Duration::from_millis(200);

        let start = std::time::Instant::now();
        loop {
            let discovered = {
                let state = self.conductor.network_state.read().await;
                state.is_bootstrap_complete(dna_hash)
            };
            if discovered {
                info!(
                    "await_initial_peer_discovery: first peer observed for DNA {:?} after {:?}",
                    dna_hash,
                    start.elapsed()
                );
                return;
            }
            if start.elapsed() >= timeout {
                // Not fatal — the fork's peer monitor also emits
                // BootstrapComplete after its internal cap even with zero
                // peers (which flips the state field we're polling), so
                // this branch normally shouldn't trip. If it does, we
                // surface it and continue: subsequent gossip rounds may
                // still recover.
                error!(
                    "await_initial_peer_discovery: no peer observed within {:?} for DNA {:?} \
                     (peer store may still be empty; add_agent_infos rounds may skip this space)",
                    timeout, dna_hash
                );
                return;
            }
            tokio::time::sleep(POLL_INTERVAL).await;
        }
    }

    pub async fn call_zome_function(
        &self,
        app_id: String,
        cell_name: String,
        zome_name: String,
        fn_name: String,
        payload: Option<ExternIO>,
    ) -> Result<ZomeCallResponse, AnyError> {
        self.call_zome_function_bound(app_id, cell_name, zome_name, fn_name, payload, None)
            .await
    }

    pub async fn call_zome_function_bound(
        &self,
        app_id: String,
        cell_name: String,
        zome_name: String,
        fn_name: String,
        payload: Option<ExternIO>,
        expected_cell: Option<holochain::prelude::CellId>,
    ) -> Result<ZomeCallResponse, AnyError> {
        // info!(
        //     "Calling zome function: {:?} {:?} {:?} {:?}",
        //     app_id, cell_name, zome_name, fn_name
        // );
        let app_info = self.conductor.get_app_info(&app_id).await?;

        if app_info.is_none() {
            error!("App not installed with id: {:?}", app_id);
            return Err(anyhow!("App not installed with id: {:?}", app_id));
        }

        let app_info = app_info.unwrap();

        let cell_entry = app_info.cell_info.get(&cell_name);

        if cell_entry.is_none() {
            error!(
                "Cell not installed with name: {:?} in app: {:?}",
                cell_name, app_id
            );
            return Err(anyhow!(
                "Cell not installed with name: {:?} in app: {:?}",
                cell_name,
                app_id
            ));
        }

        if cell_entry.unwrap().is_empty() {
            error!(
                "No cells for cell name: {:?} in app: {:?}",
                cell_name, app_id
            );
            return Err(anyhow!(
                "No cells for cell name: {:?} in app: {:?}",
                cell_name,
                app_id
            ));
        }

        let cell_info = cell_entry.unwrap().first().unwrap().clone();
        let cell_id = match cell_info {
            CellInfo::Provisioned(cell) => cell.cell_id,
            CellInfo::Cloned(cell) => cell.cell_id,
            CellInfo::Stem(_cell) => {
                error!("Cell is not provisioned or cloned");
                return Err(anyhow!("Cell is not provisioned or cloned"));
            }
        };

        check_selected_cell(&cell_id, expected_cell.as_ref())?;
        let agent_pub_key = app_info.agent_pub_key;

        //Get the agents pub key from the conductor

        fn generate_nonce() -> [u8; 32] {
            let mut rng = OsRng;
            let mut nonce = [0u8; 32];
            rng.fill(&mut nonce);
            nonce
        }

        let payload = match payload {
            Some(payload) => payload,
            None => ExternIO::encode(()).unwrap(),
        };

        let zome_call_params = ZomeCallParams {
            cell_id,
            zome_name: zome_name.into(),
            fn_name: fn_name.into(),
            payload,
            cap_secret: None,
            provenance: agent_pub_key,
            nonce: generate_nonce().into(),
            expires_at: Timestamp::now()
                .checked_add_signed(&Duration::seconds(300))
                .unwrap(),
        };

        //let keystore = self.conductor.keystore();
        //let signed_zome_call = ZomeCall::try_from_unsigned_zome_call(keystore, zome_call_unsigned)
        //    .await
        //    .map_err(|err| anyhow!("Could not sign zome call: {:?}", err))?;

        let conductor_api_result = self.conductor.call_zome(zome_call_params).await;
        match conductor_api_result {
            Ok(result) => match result {
                Ok(result) => Ok(result),
                Err(err) => {
                    let formatted_err = Self::format_error_with_stacktrace(&err);
                    error!("Error calling zome function:\n{}", formatted_err);
                    Err(anyhow!("Error calling zome function: {:?}", err))
                }
            },
            Err(err) => {
                let formatted_err = Self::format_error_with_stacktrace(&err);
                error!("Conductor API error:\n{}", formatted_err);
                Err(anyhow!("Conductor API error: {:?}", err))
            }
        }
    }

    pub async fn remove_app(&self, app_id: String) -> Result<(), AnyError> {
        let _alliance_mutation = AllianceMutation::begin(&app_id);
        //Check that the app exists on the conductor
        let app_info = self.conductor.get_app_info(&app_id).await?;

        if app_info.is_none() {
            return Err(anyhow!("App not installed with id: {:?}", app_id));
        }

        self.conductor
            .clone()
            .uninstall_app(&app_id, true)
            .await
            .map_err(|e| anyhow!("Could not remove app: {:?}", e))?;

        info!("Removed app with id: {:?}", app_id);
        Ok(())
    }

    pub async fn agent_infos(&self) -> Result<Vec<String>, AnyError> {
        // Get agent infos for running cells.
        // K2 spaces should already be available since install_app awaits
        // cell network join completion before returning.
        let running_cell_ids = self.conductor.running_cell_ids();
        let running_dna_hashes: std::collections::HashSet<_> = running_cell_ids
            .iter()
            .map(|cell_id| cell_id.dna_hash().clone())
            .collect();

        if running_dna_hashes.is_empty() {
            return Ok(Vec::new());
        }

        let mut all_agent_infos = Vec::new();
        let mut failed_dnas = Vec::new();

        for dna_hash in running_dna_hashes {
            match self
                .conductor
                .get_agent_infos(Some(vec![dna_hash.clone()]))
                .await
            {
                Ok(infos) => {
                    for info in infos {
                        if let Ok(encoded) = (*info).encode() {
                            all_agent_infos.push(encoded);
                        }
                    }
                }
                Err(e) => {
                    error!("Failed to get agent infos for DNA {:?}: {:?}", dna_hash, e);
                    failed_dnas.push(dna_hash.clone());
                }
            }
        }

        if !failed_dnas.is_empty() {
            info!(
                "Got agent infos for {} DNAs, {} DNAs failed",
                all_agent_infos.len(),
                failed_dnas.len()
            );
        }

        Ok(all_agent_infos)
    }

    pub async fn add_agent_infos(&self, agent_infos: Vec<String>) -> Result<(), AnyError> {
        // Add agent infos individually. K2 spaces should already be available
        // since install_app awaits cell network join completion — but under HC
        // 0.7's cell-init races, the space is occasionally still spinning up
        // when the first burst of agent-info gossip arrives.
        //
        // CodeRabbit review PR #907 finding #2: earlier version swallowed
        // every error into the `skipped` bucket, hiding real problems. New
        // shape:
        //   - transient K2SpaceNotFound  → short retry with backoff, then skip
        //     if it still doesn't come up (space genuinely isn't ours to join)
        //   - other errors               → keep going but log at ERROR and
        //     surface via failure_count in the summary line, so a real
        //     conductor bug doesn't fall off silently
        //
        // CodeRabbit round-2 finding @949: the dispatcher wraps this whole
        // fn in a 30s timeout. Per-item retries of 200+400+800ms = 1.4s
        // each; ~21 items for an unavailable K2 space burn the full budget
        // and the caller gets a Timeout instead of the skip summary. Fix:
        // once we've exhausted retries for a given K2SpaceNotFound error
        // fingerprint, cache it and short-circuit further items whose error
        // matches — no sleep, straight to `skipped`. The K2SpaceNotFound
        // error string embeds the space id/hash, so distinct spaces have
        // distinct fingerprints.
        const K2_SPACE_RETRIES: usize = 3;
        const K2_SPACE_RETRY_BASE_MS: u64 = 200;

        let mut success_count = 0usize;
        let mut skipped_count = 0usize;
        let mut failure_count = 0usize;
        let mut exhausted_spaces: std::collections::HashSet<String> =
            std::collections::HashSet::new();

        /// Extract a stable per-space fingerprint from the K2SpaceNotFound
        /// error string. The error typically formats as
        /// `K2SpaceNotFound(<hex-space-id>)` — slicing the whole `{:?}` is
        /// good enough as a set key: distinct spaces give distinct debug
        /// strings; identical errors give identical strings.
        fn space_fingerprint(err_str: &str) -> String {
            // Trim to the substring starting at K2SpaceNotFound (or K2 Space)
            // so trailing context that varies per-call doesn't defeat the cache.
            if let Some(idx) = err_str.find("K2SpaceNotFound") {
                err_str[idx..]
                    .split(&[',', ')', '\n'][..])
                    .next()
                    .unwrap_or(err_str)
                    .to_string()
            } else if let Some(idx) = err_str.find("K2 Space") {
                err_str[idx..]
                    .split(&['\n'][..])
                    .next()
                    .unwrap_or(err_str)
                    .to_string()
            } else {
                err_str.to_string()
            }
        }

        for agent_info in agent_infos {
            let mut attempt = 0usize;
            loop {
                match self
                    .conductor
                    .add_agent_infos(vec![agent_info.clone()])
                    .await
                {
                    Ok(()) => {
                        success_count += 1;
                        break;
                    }
                    Err(e) => {
                        let error_str = format!("{:?}", e);
                        let is_space_not_found = error_str.contains("K2SpaceNotFound")
                            || (error_str.contains("K2 Space")
                                && error_str.contains("does not exist"));

                        if is_space_not_found {
                            let fp = space_fingerprint(&error_str);
                            if exhausted_spaces.contains(&fp) {
                                // Same space we already gave up on — skip
                                // immediately, no sleep. This keeps the whole
                                // batch within the 30s dispatcher budget even
                                // if hundreds of agent infos target the same
                                // never-going-to-arrive space.
                                skipped_count += 1;
                                break;
                            }
                            if attempt < K2_SPACE_RETRIES {
                                // First-in-space — try backoff. Space may
                                // still be initialising.
                                let delay_ms = K2_SPACE_RETRY_BASE_MS * (1u64 << attempt as u32);
                                tokio::time::sleep(std::time::Duration::from_millis(delay_ms))
                                    .await;
                                attempt += 1;
                                continue;
                            }
                            // Retries exhausted for THIS space — cache the
                            // fingerprint so subsequent items with the same
                            // failure short-circuit.
                            exhausted_spaces.insert(fp);
                            skipped_count += 1;
                            break;
                        }

                        // Not a K2 space error — real problem, surface it.
                        error!("Failed to add agent info: {:?}", e);
                        failure_count += 1;
                        break;
                    }
                }
            }
        }

        if skipped_count > 0 || failure_count > 0 {
            info!(
                "Added {} agent infos, skipped {} (K2 space unavailable across {} distinct \
                 space(s)), failed {} (other errors)",
                success_count,
                skipped_count,
                exhausted_spaces.len(),
                failure_count
            );
        }

        Ok(())
    }

    pub async fn shutdown(&self) -> Result<(), AnyError> {
        self.conductor.clone().shutdown().await??;
        Ok(())
    }

    /// Returns `list_public_keys().first()` — "the node's key" only back when lair held one
    /// Holochain agent key for the whole node. Since #1099, lair holds one key per language;
    /// this is just whichever key was created earliest, not the calling language's own. See
    /// `HolochainServiceInterface::get_agent_key`: no in-tree caller, kept because it is
    /// exposed to language JS as `getAgentKey()` and a third-party language may call it.
    pub async fn get_agent_key(&self) -> Result<HoloHash<Agent>, AnyError> {
        let keystore = self.conductor.keystore();
        let pub_keys = keystore.list_public_keys().await?;
        if pub_keys.is_empty() {
            return Err(anyhow!("No public keys found"));
        }
        let agent = pub_keys.first().unwrap();
        Ok(agent.to_owned())
    }

    pub async fn get_app_info(&self, app_id: String) -> Result<Option<AppInfo>, AnyError> {
        Ok(self.conductor.get_app_info(&app_id).await?)
    }

    pub async fn log_network_metrics(&self) -> Result<(), AnyError> {
        let metrics = self
            .conductor
            .dump_network_metrics(Kitsune2NetworkMetricsRequest {
                dna_hash: None,
                include_dht_summary: true,
            })
            .await?;
        log::debug!("🐝 network metrics: {:?}", metrics);

        let stats = self.conductor.dump_network_stats().await?;
        log::debug!("🐝 network stats: {:?}", stats);

        Ok(())
    }

    pub async fn get_network_metrics(&self) -> Result<String, AnyError> {
        let metrics = self
            .conductor
            .dump_network_metrics(Kitsune2NetworkMetricsRequest {
                dna_hash: None,
                include_dht_summary: true,
            })
            .await?;

        let stats = self.conductor.dump_network_stats().await?;

        // Convert HoloHash<Dna> keys to strings for JSON serialization
        let metrics_with_string_keys: std::collections::HashMap<String, _> = metrics
            .into_iter()
            .map(|(k, v)| (k.to_string(), v))
            .collect();

        // Convert stats to JSON-safe structure. The blocked_message_counts field
        // has HashMap<Url, HashMap<SpaceId, _>> where SpaceId doesn't serialize
        // as a JSON string key, so we convert all map keys to strings.
        let blocked_counts_safe: std::collections::HashMap<
            String,
            std::collections::HashMap<String, _>,
        > = stats
            .blocked_message_counts
            .into_iter()
            .map(|(url, inner)| {
                let inner_safe: std::collections::HashMap<String, _> = inner
                    .into_iter()
                    .map(|(space_id, count)| (format!("{:?}", space_id), count))
                    .collect();
                (url.to_string(), inner_safe)
            })
            .collect();

        let combined_metrics = serde_json::json!({
            "metrics": metrics_with_string_keys,
            "stats": {
                "transport_stats": stats.transport_stats,
                "blocked_message_counts": blocked_counts_safe
            }
        });

        Ok(serde_json::to_string(&combined_metrics)?)
    }

    pub async fn pack_happ(path: String) -> Result<String, AnyError> {
        let path = PathBuf::from(path);
        let name = holochain_cli_bundle::get_app_name(&path).await?;
        info!("Got hApp name: {:?}", name);
        let pack = holochain_cli_bundle::pack::<AppManifest>(&path, None, name).await?;
        info!("Packed hApp at path: {:#?}", pack);
        Ok(pack.to_str().unwrap().to_string())
    }

    pub async fn unpack_happ(path: String) -> Result<String, AnyError> {
        let path = PathBuf::from(path);
        let pack = holochain_cli_bundle::expand_bundle::<AppManifest>(&path, None, true).await?;
        info!("UnPacked hApp at path: {:#?}", pack);
        Ok(pack.to_str().unwrap().to_string())
    }

    pub async fn pack_dna(path: String) -> Result<String, AnyError> {
        let path = PathBuf::from(path);
        let name = holochain_cli_bundle::get_dna_name(&path).await?;
        info!("Got dna name: {:?}", name);
        let pack = holochain_cli_bundle::pack::<ValidatedDnaManifest>(&path, None, name).await?;
        info!("Packed dna at path: {:#?}", pack);
        Ok(pack.to_str().unwrap().to_string())
    }

    pub async fn unpack_dna(path: String) -> Result<String, AnyError> {
        let path = PathBuf::from(path);
        let pack =
            holochain_cli_bundle::expand_bundle::<ValidatedDnaManifest>(&path, None, true).await?;
        info!("UnPacked dna at path: {:#?}", pack);
        Ok(pack.to_str().unwrap().to_string())
    }
}

/// The conductor-wide network config of `local_config`: bootstrap, relay and publishing.
fn conductor_network_config(local_config: &LocalConductorConfig) -> NetworkConfig {
    let mut network_config = NetworkConfig {
        bootstrap_url: Url2::parse(crate::runtime_service::effective_bootstrap_url(
            local_config.use_bootstrap,
            Some(local_config.bootstrap_url.as_str()),
            &crate::runtime_service::active_seed(),
        )),
        // `disable_publish` skips Holochain's publish workflow, whose queue grows with every op
        // while no peer holds it. Gossip still moves the ops to any peer that joins. The field
        // exists because `holochain` is built with `test_utils`.
        disable_publish: !local_config.publish,
        ..NetworkConfig::default()
    };

    // HC 0.7.0 dropped NetworkConfig.signal_url: the signal-server concept was folded into
    // bootstrap+relay. Under 0.7 direct peer signalling is the iroh relay (relay_url).
    // Precedence: use_proxy → explicit relay_url → default (CodeRabbit review PR #907 finding #4).
    network_config.relay_url = Url2::parse(resolve_relay_url(local_config).as_str());
    network_config
}

/// Resolve the relay_url that HC 0.7's NetworkConfig requires.
///
/// Precedence (matches pre-0.7 AD4M semantics):
///   1. `use_proxy=true` + non-empty `proxy_url` → use `proxy_url` as relay
///   2. explicit `relay_url` (from launcher config)          → use it
///   3. hard-coded default (public AD4M bootstrap relay)     → fallback
///
/// # Base URL, no `/relay` suffix
///
/// `kitsune2-bootstrap-srv` serves the iroh relay at `/relay` and the
/// relay probe at `/ping`, both at the root of the bootstrap port
/// (`kitsune2_bootstrap_srv-0.5.4/src/http.rs:525-527`).
///
/// The URL we hand to `NetworkConfig.relay_url` is iroh's relay BASE URL.
/// iroh 1.5 (HC 0.7.2) adds a trailing slash, then joins `relay` (dial) and
/// `ping` (net_report HTTPS probe) onto it as relative paths. A `/relay`
/// suffix therefore gives `/relay/relay` and `/relay/ping`: both 404, iroh
/// gets no home relay, kitsune2 never publishes agent infos, and nodes never
/// meet (multi-node-holochain red on #2072). iroh 1.0.x set the dial path to
/// `/relay` itself, so the old suffix did no harm there.
///
/// Configs and the old default still carry `.../relay`, so we strip it.
/// (History: PR #907 appended `/relay`; this reverses that for iroh 1.5.)
///
/// CodeRabbit review PR #907 finding #4.
pub(crate) fn resolve_relay_url(local_config: &LocalConductorConfig) -> String {
    let url = if local_config.use_proxy && !local_config.proxy_url.is_empty() {
        local_config.proxy_url.clone()
    } else if let Some(ref relay_url) = local_config.relay_url {
        relay_url.clone()
    } else {
        crate::runtime_service::active_seed().holochain_relay
    };
    let url = normalize_relay_scheme(&url);
    relay_base_url(&url)
}

/// Turn a configured relay URL into the base URL iroh 1.5 expects: strip a
/// trailing `/relay` path segment, end with exactly one `/`. See
/// `resolve_relay_url` for why.
///
/// Only the path is normalized: a host named `relay` (`http://relay`) stays.
/// An unparseable URL falls back to plain string trimming.
fn relay_base_url(url: &str) -> String {
    let Ok(mut parsed) = url::Url::parse(url) else {
        let trimmed = url.trim_end_matches('/');
        return format!("{trimmed}/");
    };
    let path = parsed.path().trim_end_matches('/');
    let path = path.strip_suffix("/relay").unwrap_or(path);
    let path = format!("{}/", path.trim_end_matches('/'));
    parsed.set_path(&path);
    parsed.to_string()
}

/// Normalize a relay URL to the scheme iroh expects.
///
/// HC 0.7's `relay_url` is the iroh relay's BASE URL: `https://` for TLS
/// relays, `http://` for plain-text ones (the iroh client performs the
/// websocket upgrade itself). Pre-0.7 AD4M configs carry websocket-scheme
/// proxy URLs (`wss://` / `ws://`), and `resolve_relay_url` reuses
/// `proxy_url` as the relay — so those legacy schemes still reach us here.
/// iroh happens to dial TLS for `wss` too, but kitsune2's plain-text guard
/// only recognises `http`, so a plain-text `ws://` URL would slip past it
/// and then fail the TLS handshake. Map ws→http and wss→https so both the
/// guard and the dialer see the canonical scheme.
/// CodeRabbit review PR #907, relay_url-scheme thread.
fn normalize_relay_scheme(url: &str) -> String {
    if let Some(rest) = url.strip_prefix("wss://") {
        format!("https://{}", rest)
    } else if let Some(rest) = url.strip_prefix("ws://") {
        format!("http://{}", rest)
    } else {
        url.to_string()
    }
}

/// Space override for the Unyt DNA only.
///
/// `base64_relay_auth_material` is the same hc-auth material as
/// `base64_auth_material`, stored next to `relay_url`. The conductor
/// (`SpaceNetworkOverride::fill_cell_overrides`) copies that credential onto
/// the space only when the effective relay URL equals this `relay_url` and
/// that URL is not the conductor-wide relay. A different relay does not
/// inherit it. Other DNA hashes are left untouched, and the conductor-wide
/// relay credential is not set here.
fn apply_unyt_space_override(
    config: &mut ConductorConfig,
    dna_hash: &str,
    joining: &crate::unyt_service::JoiningConfig,
    auth_material: Option<String>,
) {
    config.network.space_overrides.insert(
        dna_hash.to_string(),
        SpaceNetworkOverride {
            bootstrap_url: Some(Url2::parse(&joining.bootstrap_url)),
            relay_url: Some(Url2::parse(&joining.relay_url)),
            base64_auth_material: auth_material.clone(),
            base64_relay_auth_material: auth_material,
        },
    );
}

/// The conductor config as logged: every space override's auth material (the signed hc-auth
/// credential of the wallet agent, bootstrap and relay) is replaced by `<set>`; the rest is shown as is.
fn redacted_config_for_log(config: &ConductorConfig) -> String {
    let mut shown = config.clone();
    for o in shown.network.space_overrides.values_mut() {
        if o.base64_auth_material.is_some() {
            o.base64_auth_material = Some("<set>".to_string());
        }
        if o.base64_relay_auth_material.is_some() {
            o.base64_relay_auth_material = Some("<set>".to_string());
        }
    }
    format!("{shown:#?}")
}

#[cfg(test)]
mod tests {
    use super::{conductor_network_config, LocalConductorConfig};

    fn local_config_from(hc_publish: Option<bool>) -> LocalConductorConfig {
        let mut ad4m = crate::config::Ad4mConfig::unprepared();
        ad4m.app_data_path = Some("/tmp/ad4m-publish-test".to_string());
        ad4m.hc_publish = hc_publish;
        LocalConductorConfig::from_ad4m_config(&ad4m, "pw".to_string())
    }

    /// Publishing is on unless `hc_publish` says false, so a node with peers is unchanged.
    #[test]
    fn publish_is_on_unless_the_config_turns_it_off() {
        assert!(local_config_from(None).publish);
        assert!(local_config_from(Some(true)).publish);
        assert!(!local_config_from(Some(false)).publish);
    }

    /// The setting reaches the conductor's network config: `disable_publish` is the inverse of
    /// `publish`, and nothing else in the network config moves.
    #[test]
    fn the_conductor_network_config_disables_publish_only_when_asked() {
        let on = conductor_network_config(&local_config_from(None));
        let off = conductor_network_config(&local_config_from(Some(false)));
        assert!(!on.disable_publish);
        assert!(off.disable_publish);
        assert_eq!(on.bootstrap_url, off.bootstrap_url);
        assert_eq!(on.relay_url, off.relay_url);
        assert!(!off.disable_gossip && !off.disable_bootstrap);
    }

    /// A3: the hc-auth credential in a space override never reaches the log line.
    #[test]
    fn the_logged_conductor_config_has_no_auth_material() {
        use holochain::conductor::config::{ConductorConfig, SpaceNetworkOverride};
        let sentinel = "SENTINEL-AUTH-MATERIAL-a1b2c3";
        let relay_sentinel = "SENTINEL-RELAY-AUTH-MATERIAL-d4e5f6";
        let mut config = ConductorConfig::default();
        config.network.space_overrides.insert(
            "uhC0kSpace".to_string(),
            SpaceNetworkOverride {
                bootstrap_url: None,
                relay_url: None,
                base64_auth_material: Some(sentinel.to_string()),
                base64_relay_auth_material: Some(relay_sentinel.to_string()),
            },
        );
        let logged = super::redacted_config_for_log(&config);
        assert!(!logged.contains(sentinel), "{logged}");
        assert!(!logged.contains(relay_sentinel), "{logged}");
        // The config used to start the conductor is unchanged.
        assert_eq!(
            config.network.space_overrides["uhC0kSpace"]
                .base64_auth_material
                .as_deref(),
            Some(sentinel)
        );
        assert_eq!(
            config.network.space_overrides["uhC0kSpace"]
                .base64_relay_auth_material
                .as_deref(),
            Some(relay_sentinel)
        );
    }

    /// The Unyt DNA's override carries the bootstrap credential as its relay
    /// credential, next to that DNA's relay URL. Another DNA is not given it,
    /// and the conductor-wide relay credential stays unset.
    #[test]
    fn unyt_relay_auth_reaches_only_the_unyt_space_override() {
        use super::apply_unyt_space_override;
        use crate::unyt_service::JoiningConfig;
        use holochain::conductor::config::{ConductorConfig, SpaceNetworkOverride};
        use url2::Url2;

        let mut joining = JoiningConfig::mainnet();
        joining.bootstrap_url = "https://boot.unyt.test".into();
        joining.relay_url = "https://relay.unyt.test".into();
        let auth = "dGVzdC1yZWxheS1hdXRo".to_string();

        let mut config = ConductorConfig::default();
        config.network.space_overrides.insert(
            "uhC0kOtherDna".to_string(),
            SpaceNetworkOverride {
                bootstrap_url: None,
                relay_url: Some(Url2::parse("https://other.example")),
                base64_auth_material: None,
                base64_relay_auth_material: None,
            },
        );
        apply_unyt_space_override(&mut config, "uhC0kUnytDna", &joining, Some(auth.clone()));

        let unyt = &config.network.space_overrides["uhC0kUnytDna"];
        assert_eq!(unyt.base64_auth_material.as_deref(), Some(auth.as_str()));
        assert_eq!(
            unyt.base64_relay_auth_material.as_deref(),
            Some(auth.as_str())
        );
        assert_eq!(
            unyt.bootstrap_url,
            Some(Url2::parse(&joining.bootstrap_url))
        );
        assert_eq!(unyt.relay_url, Some(Url2::parse(&joining.relay_url)));

        let other = &config.network.space_overrides["uhC0kOtherDna"];
        assert!(other.base64_auth_material.is_none());
        assert!(other.base64_relay_auth_material.is_none());
        assert_eq!(config.network.space_overrides.len(), 2);
        assert!(config.network.base64_auth_material_relay.is_none());
        assert!(config.network.base64_auth_material_bootstrap.is_none());

        let mut without_auth = ConductorConfig::default();
        apply_unyt_space_override(&mut without_auth, "uhC0kUnytDna", &joining, None);
        let bare = &without_auth.network.space_overrides["uhC0kUnytDna"];
        assert!(bare.base64_auth_material.is_none());
        assert!(bare.base64_relay_auth_material.is_none());
        assert!(!without_auth
            .network
            .space_overrides
            .contains_key("uhC0kOtherDna"));
    }

    /// iroh >= 1.5 joins `relay` (dial) and `ping` (net_report probe) onto
    /// the relay URL as relative paths, so the URL must be the server's base
    /// with a trailing slash. A `/relay` suffix makes the probe hit
    /// `/relay/ping` (404 on kitsune2-bootstrap-srv), iroh gets no home relay,
    /// kitsune2 never publishes agent infos, and nodes never meet.
    #[test]
    fn test_relay_base_url_strips_relay_suffix() {
        for (input, want) in [
            (
                "http://bootstrap.ad4m.dev:4433/relay",
                "http://bootstrap.ad4m.dev:4433/",
            ),
            ("http://127.0.0.1:39549/relay/", "http://127.0.0.1:39549/"),
            ("http://127.0.0.1:39549", "http://127.0.0.1:39549/"),
            ("http://127.0.0.1:39549/", "http://127.0.0.1:39549/"),
            ("https://relay.example/sub", "https://relay.example/sub/"),
            ("http://relay", "http://relay/"),
            ("http://relay/", "http://relay/"),
            ("http://relay:4433/relay", "http://relay:4433/"),
            (
                "https://use1-1.relay.n0.iroh-canary.iroh.link./",
                "https://use1-1.relay.n0.iroh-canary.iroh.link./",
            ),
        ] {
            assert_eq!(super::relay_base_url(input), want, "input {input}");
        }
    }

    /// The URLs iroh 1.5 derives from the base must hit the routes
    /// kitsune2-bootstrap-srv serves: `/relay` and `/ping` at the root.
    /// iroh's `RelayUrl` adds a trailing slash to the path before it joins
    /// (the executor log shows `relay_url=http://127.0.0.1:39549/relay/`), so
    /// model that step too.
    #[test]
    fn test_relay_base_url_joins_to_server_routes() {
        for input in ["http://127.0.0.1:39549/relay", "http://127.0.0.1:39549"] {
            let mut base = url::Url::parse(&super::relay_base_url(input)).unwrap();
            if !base.path().ends_with('/') {
                let path = format!("{}/", base.path());
                base.set_path(&path);
            }
            assert_eq!(
                base.join("relay").unwrap().path(),
                "/relay",
                "input {input}"
            );
            assert_eq!(base.join("ping").unwrap().path(), "/ping", "input {input}");
        }
    }

    #[test]
    fn test_normalize_relay_scheme() {
        // Legacy websocket schemes from pre-0.7 proxy_url configs map to
        // the base-URL schemes iroh expects.
        assert_eq!(
            super::normalize_relay_scheme("wss://proxy.ad4m.dev:443/relay"),
            "https://proxy.ad4m.dev:443/relay"
        );
        assert_eq!(
            super::normalize_relay_scheme("ws://127.0.0.1:4433"),
            "http://127.0.0.1:4433"
        );
        // Canonical schemes pass through untouched.
        assert_eq!(
            super::normalize_relay_scheme("https://relay.example/"),
            "https://relay.example/"
        );
        assert_eq!(
            super::normalize_relay_scheme("http://bootstrap.ad4m.dev:4433/relay"),
            "http://bootstrap.ad4m.dev:4433/relay"
        );
    }

    /// Integration test: start a real Holochain conductor and generate signing keypairs.
    #[tokio::test(flavor = "multi_thread")]
    async fn test_new_sign_keypair_random() {
        use super::*;

        // Init V8 / Deno platform (once) — required by Holochain
        crate::test_utils::init_v8_platform();

        let _ = rustls::crypto::aws_lc_rs::default_provider().install_default();

        let tmp = std::env::temp_dir().join(format!("ad4m_test_keypair_{}", std::process::id()));
        let conductor_path = tmp.join("conductor");
        std::fs::create_dir_all(&conductor_path).unwrap();

        // Cleanup on drop
        struct CleanupDir(std::path::PathBuf);
        impl Drop for CleanupDir {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }
        let _cleanup = CleanupDir(tmp.clone());

        let config = LocalConductorConfig {
            passphrase: "test-passphrase".into(),
            conductor_path: conductor_path.to_string_lossy().into(),
            data_path: tmp.to_string_lossy().into(),
            use_bootstrap: false,
            use_proxy: false,
            use_local_proxy: false,
            use_mdns: false,
            publish: true,
            proxy_url: "ws://localhost:4444".into(),
            bootstrap_url: "http://localhost:4445".into(),
            relay_url: None,
            app_port: 0,
        };

        let service = HolochainService::new(config)
            .await
            .expect("Failed to start conductor");

        // Generate first keypair
        let key1 = service
            .conductor
            .keystore()
            .new_sign_keypair_random()
            .await
            .expect("Failed to generate first keypair");
        let raw1 = key1.get_raw_39();
        assert_eq!(raw1.len(), 39, "Agent key should be 39 bytes");

        // Generate second keypair — must be different
        let key2 = service
            .conductor
            .keystore()
            .new_sign_keypair_random()
            .await
            .expect("Failed to generate second keypair");
        let raw2 = key2.get_raw_39();
        assert_eq!(raw2.len(), 39);
        assert_ne!(raw1, raw2, "Two generated keys must be distinct");

        // Both keys should be in the keystore now
        let all_keys = service
            .conductor
            .keystore()
            .list_public_keys()
            .await
            .expect("Failed to list keys");
        assert!(
            all_keys.len() >= 2,
            "Keystore should have at least 2 keys, got {}",
            all_keys.len()
        );
        assert!(all_keys.contains(&key1), "Key1 should be in keystore");
        assert!(all_keys.contains(&key2), "Key2 should be in keystore");

        // Verify round-trip: base64 encode then decode back
        use base64::Engine;
        let b64 = base64::engine::general_purpose::STANDARD.encode(raw1);
        let decoded = base64::engine::general_purpose::STANDARD
            .decode(&b64)
            .expect("base64 decode failed");
        let reconstructed = holochain::prelude::AgentPubKey::from_raw_39(decoded);
        assert_eq!(
            key1, reconstructed,
            "Round-trip base64 encode/decode should produce the same key"
        );

        service.shutdown().await.expect("Failed to shut down");
    }

    /// Integration test: generate keypairs via the HolochainServiceInterface message-passing path.
    #[tokio::test(flavor = "multi_thread")]
    async fn test_new_sign_keypair_via_interface() {
        use super::*;

        {
            use std::sync::Once;
            static V8_INIT2: Once = Once::new();
            V8_INIT2.call_once(|| {
                // V8 may already be initialized by the other test
            });
        }

        let _ = rustls::crypto::aws_lc_rs::default_provider().install_default();

        let tmp =
            std::env::temp_dir().join(format!("ad4m_test_keypair_iface_{}", std::process::id()));
        let conductor_path = tmp.join("conductor");
        std::fs::create_dir_all(&conductor_path).unwrap();

        struct CleanupDir(std::path::PathBuf);
        impl Drop for CleanupDir {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }
        let _cleanup = CleanupDir(tmp.clone());

        let config = LocalConductorConfig {
            passphrase: "test-passphrase-iface".into(),
            conductor_path: conductor_path.to_string_lossy().into(),
            data_path: tmp.to_string_lossy().into(),
            use_bootstrap: false,
            use_proxy: false,
            use_local_proxy: false,
            use_mdns: false,
            publish: true,
            proxy_url: "ws://localhost:4444".into(),
            bootstrap_url: "http://localhost:4445".into(),
            relay_url: None,
            app_port: 0,
        };

        // Use HolochainService::init which sets up the full message-passing loop
        HolochainService::init(config)
            .await
            .expect("Failed to init holochain service");

        // Get the interface
        let iface = get_holochain_service().await;

        // Generate keypair via interface
        let key1 = iface
            .new_sign_keypair_random()
            .await
            .expect("Failed to generate keypair via interface");
        assert_eq!(key1.get_raw_39().len(), 39);

        let key2 = iface
            .new_sign_keypair_random()
            .await
            .expect("Failed to generate second keypair via interface");
        assert_ne!(
            key1, key2,
            "Two generated keys via interface must be distinct"
        );

        // Also verify get_agent_key still works
        let existing_key = iface
            .get_agent_key()
            .await
            .expect("Failed to get existing agent key");
        assert_eq!(existing_key.get_raw_39().len(), 39);

        iface.shutdown().await.expect("Failed to shutdown");
    }

    /// Integration test for issue #1099: per-language agent keys. Two
    /// languages must resolve to two distinct, stable agent keys so that
    /// the same DNA + network seed yields two distinct cells.
    ///
    /// The adoption path (an app already installed under the language's own app id keeps
    /// its key) needs no real hApp install: `holochain_service::dispatch::tests` covers it,
    /// against a `MockDispatch` answering `GetAppInfo`, in
    /// `language_key_adoption_reuses_existing_app_key_without_minting` (and the fresh-key
    /// and persistence paths next to it).
    #[tokio::test(flavor = "multi_thread")]
    async fn test_agent_key_for_language() {
        use super::*;

        let _ = rustls::crypto::aws_lc_rs::default_provider().install_default();

        crate::db::Ad4mDb::init_global_instance(":memory:").expect("Ad4mDb to initialize");

        let tmp = std::env::temp_dir().join(format!("ad4m_test_lang_key_{}", std::process::id()));
        let conductor_path = tmp.join("conductor");
        std::fs::create_dir_all(&conductor_path).unwrap();

        struct CleanupDir(std::path::PathBuf);
        impl Drop for CleanupDir {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }
        let _cleanup = CleanupDir(tmp.clone());

        let config = LocalConductorConfig {
            passphrase: "test-passphrase-lang-key".into(),
            conductor_path: conductor_path.to_string_lossy().into(),
            data_path: tmp.to_string_lossy().into(),
            use_bootstrap: false,
            use_proxy: false,
            use_local_proxy: false,
            use_mdns: false,
            publish: true,
            proxy_url: "ws://localhost:4444".into(),
            bootstrap_url: "http://localhost:4445".into(),
            relay_url: None,
            app_port: 0,
        };

        HolochainService::init(config)
            .await
            .expect("Failed to init holochain service");

        let iface = get_holochain_service().await;

        // Fresh resolution generates a key
        let key_a = iface
            .agent_key_for_language("langA", "langA-main")
            .await
            .expect("Failed to resolve key for langA");
        assert_eq!(key_a.get_raw_39().len(), 39);

        // Stable across calls: the stored mapping is returned, not a new key
        let key_a2 = iface
            .agent_key_for_language("langA", "langA-main")
            .await
            .expect("Failed to re-resolve key for langA");
        assert_eq!(key_a, key_a2, "Language key must be stable across calls");

        // A different language gets a different key — the same DNA + seed
        // therefore yields a different cell id
        let key_b = iface
            .agent_key_for_language("langB", "langB-main")
            .await
            .expect("Failed to resolve key for langB");
        assert_ne!(key_a, key_b, "Two languages must get distinct agent keys");

        // Concurrent first resolutions of the same language must agree:
        // the per-language lock makes the loser adopt the winner's
        // persisted key instead of generating and persisting its own.
        let (key_c1, key_c2) = tokio::join!(
            iface.agent_key_for_language("langC", "langC-main"),
            iface.agent_key_for_language("langC", "langC-main"),
        );
        let key_c1 = key_c1.expect("Failed concurrent resolve 1 for langC");
        let key_c2 = key_c2.expect("Failed concurrent resolve 2 for langC");
        assert_eq!(
            key_c1, key_c2,
            "Concurrent first resolutions of one language must yield one key"
        );

        // A corrupt stored mapping is re-resolved instead of wedging the language
        crate::db::Ad4mDb::with_global_instance(|db| {
            db.set_setting("language_agent_key:langA", "not-a-valid-agent-key")
        })
        .expect("Failed to corrupt stored key");
        let key_a3 = iface
            .agent_key_for_language("langA", "langA-main")
            .await
            .expect("Failed to recover from corrupt stored key");
        assert_eq!(key_a3.get_raw_39().len(), 39);

        iface.shutdown().await.expect("Failed to shutdown");
    }
}

/// Counts every install or removal of the alliance app (in memory). A before/after
/// comparison of the DNA hash cannot see an A→B→A replacement spanning a role-addressed
/// call; a changed generation can.
static ALLIANCE_GENERATION: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// The alliance generation: read it before a role-addressed call, compare after.
pub fn alliance_generation() -> u64 {
    ALLIANCE_GENERATION.load(std::sync::atomic::Ordering::SeqCst)
}

/// Advances the generation. Called by [`AllianceMutation`]; tests use it to simulate a switch.
pub(crate) fn bump_alliance_generation() {
    ALLIANCE_GENERATION.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
}

/// Brackets one install or removal of the alliance app: the generation moves when it
/// starts and again when it ends (also on failure or cancellation), so a call overlapping
/// any part of the mutation sees a changed generation.
pub(crate) struct AllianceMutation(bool);

impl AllianceMutation {
    pub(crate) fn begin(app_id: &str) -> Self {
        let alliance = app_id == crate::unyt_service::UNYT_APP_ID;
        if alliance {
            bump_alliance_generation();
        }
        AllianceMutation(alliance)
    }
}

impl Drop for AllianceMutation {
    fn drop(&mut self) {
        if self.0 {
            bump_alliance_generation();
        }
    }
}

#[cfg(test)]
mod alliance_generation_tests {
    use super::*;

    #[test]
    fn an_alliance_install_or_removal_moves_the_generation_at_start_and_end() {
        let before = alliance_generation();
        {
            let _m = AllianceMutation::begin(crate::unyt_service::UNYT_APP_ID);
            assert_eq!(alliance_generation(), before + 1);
        }
        assert_eq!(alliance_generation(), before + 2);
    }

    #[test]
    fn another_app_leaves_the_generation_alone() {
        let before = alliance_generation();
        drop(AllianceMutation::begin("some-other-app"));
        assert_eq!(alliance_generation(), before);
    }
    #[test]
    fn bound_calls_reject_a_changed_dna_or_agent_before_any_zome_write() {
        use holochain::prelude::{AgentPubKey, CellId, DnaHash};
        let a = CellId::new(
            DnaHash::from_raw_32(vec![1; 32]),
            AgentPubKey::from_raw_32(vec![2; 32]),
        );
        let b = CellId::new(
            DnaHash::from_raw_32(vec![3; 32]),
            AgentPubKey::from_raw_32(vec![2; 32]),
        );
        let another_agent = CellId::new(
            DnaHash::from_raw_32(vec![1; 32]),
            AgentPubKey::from_raw_32(vec![4; 32]),
        );
        assert!(check_selected_cell(&a, Some(&a)).is_ok());
        assert!(check_selected_cell(&b, Some(&a)).is_err());
        assert!(check_selected_cell(&another_agent, Some(&a)).is_err());
        assert!(
            check_selected_cell(&b, None).is_ok(),
            "ordinary unbound language calls are unchanged"
        );
    }
}
