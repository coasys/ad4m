mod agent_profile_cache;
#[cfg(test)]
mod agent_profile_cache_tests;
mod byte_array;
#[cfg(test)]
mod call_deadline_tests;
pub mod capability;
mod conductor_languages;
pub mod error;
#[cfg(test)]
mod file_storage_alias_tests;
#[cfg(test)]
mod heap_limit_tests;
#[cfg(test)]
mod install_tests;
#[cfg(test)]
mod seed_language_language_tests;
/// How long one request to the language language may take before an install
/// gives up on it. Its store is consistent, so this bounds a request that
/// hangs, not a wait for a value to appear.
const LANGUAGE_FETCH_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(30);
pub mod language;
pub mod language_context;
pub mod language_log;
pub mod language_runtime;
pub mod language_runtime_handle;
pub mod literal;
mod metas;
mod metrics;
pub(crate) mod mount_init;
pub(crate) mod mount_routing;
#[cfg(test)]
pub(crate) mod mount_tests;
pub mod mount_types;
pub mod queue_report;
pub mod report;
#[cfg(test)]
mod runtime_status_tests;
#[cfg(test)]
mod signing_reach_tests;
#[cfg(test)]
mod template_local_tests;
pub mod wasm_delegate;

pub use literal::{literal_create_signed_expression, literal_decode, literal_encode};

use deno_core::error::AnyError;
use std::collections::HashSet;
use std::sync::{Arc, Mutex};

use crate::content_hash::{content_hash, legacy_content_hash, verify_content_address};
use crate::events::Event;
use crate::logging::span;
use crate::pubsub::get_global_pubsub;
use crate::runtime_service::RuntimeService;
use crate::types::Address;
use crate::types::{
    DecoratedNeighbourhoodExpression, ExceptionInfo, ExceptionType, InteractionCall,
    InteractionMeta, LanguageLanguageInput, LanguageMeta, LanguageRef, Neighbourhood,
};
use crate::{
    agent::{did, did_for_context, signing_key_id_for_context, AgentContext},
    utils::{language_storage_directory, languages_directory},
};
use base64::prelude::*;
use error::LanguageError;
use language::Language;
use language_context::LanguageContext;
use language_runtime::CallKind;
use language_runtime_handle::LanguageRuntimeHandle;
use log::{error, info, warn};
use mount_types::{MountShapes, MountSnapshot};
use regex::Regex;
use serde_json::Value as JsonValue;
use std::collections::BTreeMap;
use std::collections::HashMap;
use std::fs;
use std::path::PathBuf;
use tokio::sync::Mutex as TokioMutex;
use tokio::time::Instant;

/// Produce a JSON string with keys sorted alphabetically (matches json-stable-stringify)
fn sorted_json_string(val: &JsonValue) -> String {
    match val {
        JsonValue::Object(map) => {
            let sorted: BTreeMap<&String, &JsonValue> = map.iter().collect();
            let sorted_val: serde_json::Map<String, JsonValue> = sorted
                .into_iter()
                .map(|(k, v)| {
                    let v_sorted: JsonValue =
                        serde_json::from_str(&sorted_json_string(v)).unwrap_or_else(|_| v.clone());
                    (k.clone(), v_sorted)
                })
                .collect();
            serde_json::to_string(&JsonValue::Object(sorted_val)).unwrap_or_default()
        }
        JsonValue::Array(arr) => {
            let sorted_items: Vec<JsonValue> = arr
                .iter()
                .map(|v| serde_json::from_str(&sorted_json_string(v)).unwrap_or_else(|_| v.clone()))
                .collect();
            serde_json::to_string(&sorted_items).unwrap_or_default()
        }
        other => serde_json::to_string(other).unwrap_or_default(),
    }
}

/// The system alias of the seed's file storage language. Clients name the language by it
/// (profile pictures, file blocks), because its address differs per universe.
pub const FILE_STORAGE_ALIAS: &str = "file-storage";

/// Removes a directory tree when dropped: a temp dir that must go on every exit path.
struct RemoveDirOnDrop(PathBuf);

impl Drop for RemoveDirOnDrop {
    fn drop(&mut self) {
        if let Err(e) = fs::remove_dir_all(&self.0) {
            if e.kind() != std::io::ErrorKind::NotFound {
                warn!("Could not remove temp dir {}: {}", self.0.display(), e);
            }
        }
    }
}

/// Tracks addresses of system languages (language language, agent, neighbourhood, perspective,
/// file storage)
#[derive(Debug, Clone, Default)]
pub struct SystemLanguageAddresses {
    pub language_language: Option<String>,
    pub agent_language: Option<String>,
    pub neighbourhood_language: Option<String>,
    pub perspective_language: Option<String>,
    pub file_storage_language: Option<String>,
    pub system_language_set: HashSet<String>,
    /// Set once [`LanguageController::load_core_system_languages`] has run, whatever it
    /// loaded: a system language still missing then (language-language only, or a failed
    /// load) stays missing until the next load, not "not loaded yet".
    pub settled: bool,
}

lazy_static! {
    static ref LANGUAGE_CONTROLLER_INSTANCE: Arc<Mutex<Option<LanguageController>>> =
        Arc::new(Mutex::new(None));
}

#[derive(Clone)]
pub struct LanguageController {
    // Per-language runtime handles (isolated Deno instances per language)
    runtimes: Arc<TokioMutex<HashMap<String, LanguageRuntimeHandle>>>,

    // System language address tracking
    pub system_addresses: Arc<TokioMutex<SystemLanguageAddresses>>,

    // Language address aliases (e.g. "lang" -> actual address)
    language_aliases: Arc<TokioMutex<HashMap<String, String>>>,

    // Cached language names (address -> name)
    language_names: Arc<TokioMutex<HashMap<String, String>>>,

    // One lock per address `install_language` has seen: one install of a language at a time
    installs: Arc<TokioMutex<HashMap<String, Arc<TokioMutex<()>>>>>,

    // Profiles read from the agent language (see `agent_profile_cache`). A std mutex: never
    // held across an await.
    agent_profiles: Arc<Mutex<agent_profile_cache::AgentProfileCache>>,

    // Mount reads and installs in flight, one per language (`mount_init`).
    mount_flights: mount_init::MountFlights,

    // The perspectives holding a mount of each language (`mount_routing`).
    mount_routing: mount_routing::MountRouting,
}

/// The `(did:key author, proof.anchor)` of an expression in JSON whose signature holds
/// under that author: the signer the key map is filled for before the expression is checked.
/// `None` for a `did:scid` author (checked through its record), for an expression that does
/// not parse, and for one whose signature does not hold: that one is `invalid` whatever any
/// log says, so it must not cost the key index a lookup on every read (a fresh `did:key` in
/// an unsigned expression would otherwise be looked up each time it is read).
fn did_key_signer(expr_json: &JsonValue) -> Option<(String, Option<u64>)> {
    let author = expr_json.get("author")?.as_str()?;
    if !author.starts_with("did:key:") {
        return None;
    }
    let mut expr: crate::types::Expression<JsonValue> =
        serde_json::from_value(expr_json.clone()).ok()?;
    // The same bytes the check verifies: the data in its canonical key order.
    expr.data = crate::js_core::utils::sort_json_value(&expr.data);
    if !crate::agent::signatures::signature_holds(&expr) {
        return None;
    }
    Some((expr.author, expr.proof.anchor))
}

impl LanguageController {
    pub fn init_global_instance() {
        let mut instance = LANGUAGE_CONTROLLER_INSTANCE.lock().unwrap();
        *instance = Some(LanguageController::new());
    }

    pub fn global_instance() -> LanguageController {
        let mut instance = LANGUAGE_CONTROLLER_INSTANCE.lock().unwrap();
        if instance.is_none() {
            *instance = Some(LanguageController::new());
        }
        instance
            .as_ref()
            .expect("LanguageController initialization failed")
            .clone()
    }

    fn new() -> Self {
        Self {
            runtimes: Arc::new(TokioMutex::new(HashMap::new())),
            system_addresses: Arc::new(TokioMutex::new(SystemLanguageAddresses::default())),
            language_aliases: Arc::new(TokioMutex::new(HashMap::new())),
            language_names: Arc::new(TokioMutex::new(HashMap::new())),
            installs: Arc::new(TokioMutex::new(HashMap::new())),
            agent_profiles: Arc::new(Mutex::new(agent_profile_cache::AgentProfileCache::new())),
            mount_flights: mount_init::MountFlights::default(),
            mount_routing: mount_routing::MountRouting::default(),
        }
    }

    /// Return a human-readable label for a language: "name (address)" or just "address".
    async fn language_label(&self, address: &str) -> String {
        let names = self.language_names.lock().await;
        match names.get(address) {
            Some(name) => format!("{} ({})", name, address),
            None => address.to_string(),
        }
    }

    /// Load a language from a bundle path
    ///
    /// Creates a dedicated per-language runtime with isolated Deno worker.
    /// System/bootstrap languages get wider filesystem access (CWD + storage dir).
    pub async fn load_language(
        &self,
        bundle_path: PathBuf,
        is_system_language: bool,
    ) -> Result<String, LanguageError> {
        info!("Loading language from bundle: {:?}", bundle_path);

        // Read bundle once and reuse both for the hash and for the
        // module source we hand to the runtime. The previous code read
        // the same file twice (once here, once again below before
        // `load_module`), which doubled the syscall cost and — more
        // importantly — opened a TOCTOU window where the on-disk bytes
        // could change between the two reads and produce a
        // hash/address mismatch against the loaded module content.
        let bundle_source =
            fs::read_to_string(&bundle_path).map_err(|e| LanguageError::LoadError {
                address: format!("{:?}", bundle_path),
                message: format!("Failed to read language bundle {:?}: {}", bundle_path, e),
            })?;
        // The address of an installed language is the name of the directory
        // its bundle sits in — the name it was saved under. Recomputing the
        // content hash here would silently re-address a bundle saved under
        // the legacy `Qmz` format to a `bafk` address nothing looks up.
        let language_address = bundle_path
            .parent()
            .and_then(|dir| dir.file_name())
            .and_then(|name| name.to_str())
            .map(str::to_string)
            .filter(|name| !name.is_empty())
            .ok_or_else(|| LanguageError::LoadError {
                address: format!("{:?}", bundle_path),
                message: format!(
                    "language bundle {:?} does not sit under an address directory",
                    bundle_path
                ),
            })?;

        if !verify_content_address(&language_address, &bundle_source) {
            return Err(LanguageError::LoadError {
                address: language_address.clone(),
                message: format!(
                    "bundle {:?} does not hash to its address {}",
                    bundle_path, language_address
                ),
            });
        }

        info!("Language address: {}", language_address);

        // If a runtime already exists for this address, tear it down first.
        // Without this, a second load_language for the same address would
        // spawn a new thread + isolate and silently replace the map entry,
        // leaving the previous language instance's teardown() hook
        // uninvoked — leaking holochain cells, timers, FS watchers and
        // any other per-runtime resources the old instance held. The
        // thread itself does eventually exit when all handle clones drop
        // (the channel closes, `process_requests` breaks out of its loop),
        // but the JS-side teardown never runs.
        {
            let existing = {
                let runtimes = self.runtimes.lock().await;
                runtimes.get(&language_address).cloned()
            };
            if let Some(old) = existing {
                warn!(
                    "Language {} already loaded — tearing down previous runtime before reload",
                    language_address
                );
                if let Err(e) = old.teardown().await {
                    warn!(
                        "Failed to teardown previous runtime for {}: {} (continuing with reload)",
                        language_address, e
                    );
                }
                let mut runtimes = self.runtimes.lock().await;
                runtimes.remove(&language_address);
            }
        }

        // Get language settings if they exist
        let custom_settings = self.get_settings(&language_address).ok();

        // Get storage directory for this language
        let storage_directory = language_storage_directory(&language_address);

        // Create storage directory if it doesn't exist
        fs::create_dir_all(&storage_directory)?;

        // Get agent information for language context
        let agent_context = AgentContext::main_agent();
        let agent_did = did_for_context(&agent_context).map_err(|e| LanguageError::LoadError {
            address: language_address.clone(),
            message: format!("Failed to get agent DID: {}", e),
        })?;
        let agent_signing_key_id =
            signing_key_id_for_context(&agent_context).map_err(|e| LanguageError::LoadError {
                address: language_address.clone(),
                message: format!("Failed to get signing key ID: {}", e),
            })?;

        // Create language context
        let language_context = LanguageContext::new(
            agent_did,
            agent_signing_key_id,
            custom_settings.clone(),
            storage_directory.clone(),
            language_address.clone(),
        );

        if is_system_language {
            // Its Holochain calls stay on the main agent's cells whoever makes them (#1775).
            crate::holochain_service::user_cells::UserCells::global()
                .mark_system_language(&language_address);
        }

        // Spawn dedicated runtime in its own thread (sandboxed to storage_directory)
        let starting = span(format!("loadLanguage.runtimeStart {}", language_address));
        let runtime_handle = LanguageRuntimeHandle::spawn(
            language_address.clone(),
            storage_directory.clone(),
            is_system_language,
        )
        .map_err(|e| LanguageError::LoadError {
            address: language_address.clone(),
            message: e,
        })?;

        info!("Loading module for language {}", language_address);
        // Get JSON representation BEFORE moving language_context
        let language_context_json = language_context.to_json();

        runtime_handle
            .load_module(bundle_source, language_context)
            .await
            .map_err(|e| LanguageError::LoadError {
                address: language_address.clone(),
                message: format!("Failed to load language module: {}", e),
            })?;
        drop(starting);
        info!("Module loaded for language {}", language_address);

        // Initialize the language with context
        info!("Initializing language {}", language_address);
        let initializing = span(format!("loadLanguage.init {}", language_address));
        runtime_handle
            .load_language(language_context_json)
            .await
            .map_err(|e| LanguageError::LoadError {
                address: language_address.clone(),
                message: format!("Failed to initialize language: {}", e),
            })?;
        drop(initializing);

        // Query the language name now that the constructor has run
        let mut runtime_handle = runtime_handle;
        runtime_handle.query_language_name().await;
        let label = runtime_handle.label();

        info!("Language initialized: {}", label);

        // Register callbacks for adapters and cache the language's capability set.
        info!("Registering callbacks for {}", label);
        let capabilities =
            runtime_handle
                .register_callbacks()
                .await
                .map_err(|e| LanguageError::LoadError {
                    address: language_address.clone(),
                    message: format!("Failed to register callbacks: {}", e),
                })?;
        capability::register_capabilities(&language_address, capabilities);
        info!("Callbacks registered for {}", label);

        // Cache the language name for use by other log sites, unless one was
        // set for it already (`set_language_name`, e.g. a templated name)
        if let Some(name) = &runtime_handle.language_name {
            let mut names = self.language_names.lock().await;
            names
                .entry(language_address.clone())
                .or_insert_with(|| name.clone());
        }

        // Store the runtime handle
        let mut runtimes = self.runtimes.lock().await;
        runtimes.insert(language_address.clone(), runtime_handle);
        drop(runtimes);

        info!("Successfully loaded language: {}", label);
        Ok(language_address)
    }

    /// Test-only: serve `address` from `handle` (see
    /// `LanguageRuntimeHandle::from_channel`), or stop serving it with `None`.
    /// No load, no teardown.
    #[cfg(test)]
    pub(crate) async fn set_runtime_for_test(
        &self,
        address: &str,
        handle: Option<LanguageRuntimeHandle>,
    ) {
        let mut runtimes = self.runtimes.lock().await;
        match handle {
            Some(handle) => runtimes.insert(address.to_string(), handle),
            None => runtimes.remove(address),
        };
    }

    /// Unload a language and clean up
    pub async fn unload_language(&self, language_address: &str) -> Result<(), LanguageError> {
        // Resolve system aliases up front — the runtimes map is keyed
        // by the real content hash, so a caller passing "did" would
        // otherwise silently no-op.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(language_address)
                .cloned()
                .unwrap_or_else(|| language_address.to_string())
        };
        let language_address = resolved.as_str();

        let label = self.language_label(language_address).await;
        info!("Unloading language: {}", label);

        // Remove from the runtimes map first and drop the guard before
        // awaiting teardown — teardown tears down the worker thread and
        // can take arbitrarily long, and holding the runtimes lock across
        // that await would block every other languages operation.
        let removed = {
            let mut runtimes = self.runtimes.lock().await;
            runtimes.remove(language_address)
        };
        if let Some(runtime) = removed {
            runtime
                .teardown()
                .await
                .map_err(|e| LanguageError::RuntimeError {
                    address: language_address.to_string(),
                    message: format!("Failed to teardown runtime: {}", e),
                })?;
        }

        // Remove cached name
        let mut names = self.language_names.lock().await;
        names.remove(language_address);

        // Drop the cached capability set so a later reload re-detects it.
        capability::remove_capabilities(language_address);

        info!("Successfully unloaded language: {}", label);
        Ok(())
    }

    /// Check if a language is loaded
    pub async fn is_language_loaded(&self, language_address: &str) -> bool {
        // Resolve alias forward (e.g. "did" → actual hash)
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(language_address)
                .cloned()
                .unwrap_or_else(|| language_address.to_string())
        };
        let runtimes = self.runtimes.lock().await;
        runtimes.contains_key(&resolved)
    }

    /// Run a script on a language's runtime as the main agent, in order with the language's
    /// other ordered calls (`CallKind::Ordered`).
    pub async fn execute_on_language(
        &self,
        language_address: &str,
        script: &str,
    ) -> Result<String, LanguageError> {
        self.call_language(
            language_address,
            script,
            AgentContext::main_agent(),
            CallKind::Ordered,
        )
        .await
    }

    /// Run a script on a language's runtime as `agent_context`, scheduled as `kind`:
    /// `CallKind::Ordered` runs it one at a time with the language's other ordered calls, in
    /// send order; `CallKind::Concurrent` starts it at once beside the other calls — only
    /// for a call that changes no state a later call depends on and needs no position in the
    /// send order (a read, an emit whose order the protocol tolerates).
    pub(crate) async fn call_language(
        &self,
        language_address: &str,
        script: &str,
        agent_context: AgentContext,
        kind: CallKind,
    ) -> Result<String, LanguageError> {
        // Resolve system aliases ("did", "lang", "neighbourhood",
        // "perspective", "file-storage") once at the bottom so every caller — including
        // helpers like get_language_icons that were written to accept
        // whatever the REST handler passed in — works with the real
        // content hash that the runtimes map is keyed by.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(language_address)
                .cloned()
                .unwrap_or_else(|| language_address.to_string())
        };
        let language_address = resolved.as_str();

        let handle = {
            let runtimes = self.runtimes.lock().await;
            runtimes.get(language_address).cloned()
        };

        if let Some(handle) = handle {
            let script = script.to_string();
            let result = handle.call(script, agent_context, kind).await;
            return result.map_err(|e| LanguageError::RuntimeError {
                address: language_address.to_string(),
                message: e,
            });
        }

        Err(LanguageError::NotFound {
            address: language_address.to_string(),
        })
    }

    /// Run a script on a language's runtime as `agent_context`, in order with the
    /// language's other ordered calls. The agent travels with the call: the agent ops the
    /// script reaches, also after an await, act as it.
    pub async fn execute_on_language_with_context(
        &self,
        language_address: &str,
        script: &str,
        agent_context: &AgentContext,
    ) -> Result<String, LanguageError> {
        self.call_language(
            language_address,
            script,
            agent_context.clone(),
            CallKind::Ordered,
        )
        .await
    }

    /// Get language settings from storage
    fn get_settings(&self, language_address: &str) -> Result<JsonValue, LanguageError> {
        let settings_path = languages_directory()
            .join(language_address)
            .join("settings.json");

        if !settings_path.exists() {
            return Ok(JsonValue::Null);
        }

        let content = fs::read_to_string(&settings_path)?;
        serde_json::from_str(&content).map_err(|e| e.into())
    }

    /// Write language settings to storage
    pub async fn write_settings(
        &self,
        language_address: &str,
        settings: JsonValue,
    ) -> Result<(), LanguageError> {
        // Resolve system aliases ("did", "lang", "neighbourhood",
        // "perspective", "file-storage") to their real content hash before touching
        // the filesystem. Otherwise settings would get written to
        // e.g. `languages/did/settings.json`, a directory that has
        // no bundle.js and is never read by the runtime, so the
        // write silently no-ops from the caller's perspective.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(language_address)
                .cloned()
                .unwrap_or_else(|| language_address.to_string())
        };
        let language_dir = languages_directory().join(&resolved);
        fs::create_dir_all(&language_dir)?;

        let settings_path = language_dir.join("settings.json");
        let content = serde_json::to_string_pretty(&settings)?;
        fs::write(&settings_path, content)?;

        Ok(())
    }

    /// Shutdown all language runtimes
    pub async fn shutdown(&self) -> Result<(), LanguageError> {
        info!("Shutting down language controller");

        let mut runtimes = self.runtimes.lock().await;

        // Teardown all language runtimes
        for (address, runtime) in runtimes.drain() {
            info!("Shutting down language runtime: {}", address);
            if let Err(e) = runtime.teardown().await {
                error!("Error shutting down language {}: {}", address, e);
            }
        }

        info!("Language controller shut down");
        Ok(())
    }

    /// Save a language bundle to disk under `address` and return its bundle
    /// path. The address is the directory name: the caller picks the
    /// content-address format (a new publish uses [`content_hash`]; a fetched
    /// bundle keeps the requested address it was verified against).
    pub fn save_language_bundle(
        &self,
        address: &str,
        bundle: &str,
        meta: Option<&JsonValue>,
    ) -> Result<PathBuf, LanguageError> {
        let language_dir = languages_directory().join(address);
        fs::create_dir_all(&language_dir)?;

        let bundle_path = language_dir.join("bundle.js");
        fs::write(&bundle_path, bundle)?;

        if let Some(meta_value) = meta {
            let meta_path = language_dir.join("meta.json");
            let meta_content = serde_json::to_string_pretty(meta_value)?;
            fs::write(&meta_path, meta_content)?;
        }

        Ok(bundle_path)
    }

    /// Ensure a language bundle is saved on disk (fetching from the language language if needed)
    /// and then load it into a per-language runtime.
    async fn install_language_from_address(
        &self,
        address: &str,
        is_system_language: bool,
    ) -> Result<(), LanguageError> {
        let bundle_path = languages_directory().join(address).join("bundle.js");

        if bundle_path.exists() {
            log::debug!("Language bundle already on disk: {}", address);
            // Still need to load into runtime if not already loaded
            if !self.is_language_loaded(address).await {
                self.load_language(bundle_path, is_system_language).await?;
            }
            return Ok(());
        }

        log::debug!(
            "install_language_from_address: fetching {} from language-language",
            address
        );

        // Fetch from the language language
        let language_language_address = {
            let sys = self.system_addresses.lock().await;
            sys.language_language
                .clone()
                .ok_or_else(|| LanguageError::LoadError {
                    address: address.to_string(),
                    message: "Language language not loaded yet".to_string(),
                })?
        };

        // Get meta from expressionGet() — JSON-encode the address so it
        // embeds as a well-formed JS string literal regardless of any
        // quote/backslash/newline in the input.
        let addr_lit = serde_json::to_string(&address).unwrap_or_else(|_| "\"\"".to_string());
        let meta_script = format!(
            r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet({})) ?? null)"#,
            addr_lit
        );

        let meta_result = self
            .call_language(
                &language_language_address,
                &meta_script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;

        let meta_expression: JsonValue =
            serde_json::from_str(&meta_result).map_err(|e| LanguageError::LoadError {
                address: address.to_string(),
                message: format!("Failed to parse language expression: {}", e),
            })?;

        let meta = meta_expression.get("data");

        // Get bundle source from languageGetSource()
        let source_script = format!(
            r#"await globalThis.__ad4m_language_instance__.languageGetSource({})"#,
            addr_lit
        );

        let bundle_source = self
            .call_language(
                &language_language_address,
                &source_script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await
            .map_err(|e| LanguageError::LoadError {
                address: address.to_string(),
                message: format!("Failed to get language source: {}", e),
            })?;

        // `execute_on_language` returns whatever v8 stringifies the
        // expression result to. A language-language whose
        // `getLanguageSource({addr})` returns null/undefined (e.g.
        // address unknown to the language language) produces the literal
        // strings "null" / "undefined" here, which would otherwise be
        // written to disk as bundle.js and then fail much later with an
        // opaque hash mismatch. Reject the common nullish shapes up
        // front with a useful error.
        let trimmed_source = bundle_source.trim();
        if trimmed_source.is_empty() || trimmed_source == "null" || trimmed_source == "undefined" {
            return Err(LanguageError::LoadError {
                address: address.to_string(),
                message: format!(
                    "Language language returned no source for address {} (got {:?}) — the address may be unknown to the language language or the language-language bundle is stale",
                    address, trimmed_source
                ),
            });
        }

        // The bundle's hash must be the requested address, whatever format
        // the address uses (`Qmz` legacy or `bafk` CIDv1): verify before
        // saving so a bad bundle never lands under a good name.
        if !verify_content_address(address, &bundle_source) {
            error!(
                "install_language_from_address: hash mismatch for {}",
                address
            );
            return Err(LanguageError::LoadError {
                address: address.to_string(),
                message: format!(
                    "Bundle hash mismatch: the source does not hash to {}",
                    address
                ),
            });
        }

        let saved_bundle_path = self.save_language_bundle(address, &bundle_source, meta)?;

        info!("Saved language bundle for: {}", address);

        // Load into a per-language runtime
        self.load_language(saved_bundle_path, is_system_language)
            .await?;
        info!(
            "Loaded language runtime for: {}",
            self.language_label(address).await
        );

        Ok(())
    }

    /// Writes the identity store's URL and keys (the config's, else the network seed's) into
    /// the agent language's settings, then installs and loads it. The language sends agent
    /// profiles and every identity call to its `storeUrl`; when the settings cannot be written,
    /// the language is not loaded at all, so profile and identity calls fail (the identity
    /// calls as `unavailable`) instead of reaching an older store.
    pub(crate) async fn install_agent_language(
        &self,
        languages_dir: &std::path::Path,
        agent_language: &str,
        settings: &crate::identity::IdentitySettings,
    ) -> Result<(), LanguageError> {
        crate::identity::write_agent_language_settings(languages_dir, agent_language, settings)
            .map_err(|e| LanguageError::LoadError {
                address: agent_language.to_string(),
                message: format!(
                    "identity.storeUrl and identity.storeKeys could not be written to the agent language's settings \
                     ({e}); the agent language is not loaded, so no profile or identity call \
                     reaches a store other than the configured one"
                ),
            })?;
        self.install_language_from_address(agent_language, true)
            .await
    }

    /// Load the language language and, unless `language_language_only`, the agent,
    /// neighbourhood and perspective languages. With the default seed none of these touch
    /// Holochain, so this returns without waiting for the conductor; a seed whose system
    /// languages do (the integration-test agent language) waits for it, so start the
    /// conductor before calling this. The link and installed languages, which always need
    /// it, are `load_link_and_installed_languages` (`conductor_languages.rs`).
    pub async fn load_core_system_languages(
        &self,
        language_language_only: bool,
    ) -> Result<(), LanguageError> {
        let loaded = self.load_system_languages(language_language_only).await;
        self.note_settled(&loaded).await;
        loaded
    }

    /// Records whether the system languages have settled: only a load that succeeded. A failed
    /// load (the bundle unsaved, the language language not loading) leaves them unsettled, so a
    /// missing agent language stays `Unavailable` (try later) rather than `NotServed` (no key
    /// index), which would let an unknown `did:key`'s unanchored links count; a retry that
    /// succeeds settles them then.
    async fn note_settled(&self, loaded: &Result<(), LanguageError>) {
        self.system_addresses.lock().await.settled = loaded.is_ok();
    }

    async fn load_system_languages(
        &self,
        language_language_only: bool,
    ) -> Result<(), LanguageError> {
        // Step 1: Load the language language from the bootstrap seed bundle
        let language_language_bundle =
            RuntimeService::with_global_instance(|rs| rs.get_language_language_bundle());

        // The embedded language-language bundle keeps its published
        // `ad4m-legacy-hash-v0` address: that is the address the seed and the
        // language-language's own store know it by.
        let hash = legacy_content_hash(&language_language_bundle);
        let bundle_path = self.save_language_bundle(&hash, &language_language_bundle, None)?;
        info!("Saved language-language bundle, hash={}, loading...", hash);
        self.load_language(bundle_path, true).await?;

        // Store as system language
        {
            let mut sys = self.system_addresses.lock().await;
            sys.language_language = Some(hash.clone());
            sys.system_language_set.insert(hash.clone());
        }

        info!(
            "Language-language loaded: {}",
            self.language_label(&hash).await
        );

        if !language_language_only {
            // Step 2: Load other system languages
            let agent_language = RuntimeService::with_global_instance(|rs| rs.get_agent_language());
            let identity_settings = crate::identity::settings_from_config();
            let languages_dir = languages_directory();
            let neighbourhood_language =
                RuntimeService::with_global_instance(|rs| rs.get_neighbourhood_language());
            let perspective_language =
                RuntimeService::with_global_instance(|rs| rs.get_perspective_language());
            let file_storage_language =
                RuntimeService::with_global_instance(|rs| rs.get_file_storage_language());

            // Install agent, neighbourhood, perspective and file storage languages in parallel
            info!(
                "Installing system languages in parallel: agent={}, neighbourhood={}, perspective={}, file storage={}",
                agent_language, neighbourhood_language, perspective_language, file_storage_language
            );
            let (agent_result, neighbourhood_result, perspective_result, file_storage_result) = tokio::join!(
                self.install_agent_language(&languages_dir, &agent_language, &identity_settings),
                self.install_language_from_address(&neighbourhood_language, true),
                self.install_language_from_address(&perspective_language, true),
                self.install_language_from_address(&file_storage_language, true),
            );
            if let Err(e) = agent_result {
                error!(
                    "Failed to install agent language {}: {}",
                    &agent_language, e
                );
            }
            if let Err(e) = neighbourhood_result {
                error!(
                    "Failed to install neighbourhood language {}: {}",
                    &neighbourhood_language, e
                );
            }
            if let Err(e) = perspective_result {
                error!(
                    "Failed to install perspective language {}: {}",
                    &perspective_language, e
                );
            }
            if let Err(e) = file_storage_result {
                error!(
                    "Failed to install file storage language {}: {}",
                    &file_storage_language, e
                );
            }

            // Store system addresses
            {
                let mut sys = self.system_addresses.lock().await;
                sys.agent_language = Some(agent_language.clone());
                sys.neighbourhood_language = Some(neighbourhood_language.clone());
                sys.perspective_language = Some(perspective_language.clone());
                sys.file_storage_language = Some(file_storage_language.clone());
                sys.system_language_set.insert(agent_language.clone());
                sys.system_language_set
                    .insert(neighbourhood_language.clone());
                sys.system_language_set.insert(perspective_language.clone());
                sys.system_language_set
                    .insert(file_storage_language.clone());
            }

            self.register_system_aliases(&SystemLanguageAddresses {
                language_language: Some(hash.clone()),
                agent_language: Some(agent_language),
                neighbourhood_language: Some(neighbourhood_language),
                perspective_language: Some(perspective_language),
                file_storage_language: Some(file_storage_language),
                ..Default::default()
            })
            .await;
        }

        Ok(())
    }

    /// Registers the system language aliases of `languages`: the old JS executor's `did`
    /// (agent), `lang` (language language), `neighbourhood` and `perspective`, and
    /// [`FILE_STORAGE_ALIAS`] (file storage). An alias is the URL scheme of an expression
    /// created through it (`file-storage://<address>`), so it holds only URL scheme characters. A
    /// language the set lacks gets no alias.
    pub(crate) async fn register_system_aliases(&self, languages: &SystemLanguageAddresses) {
        let mut aliases = self.language_aliases.lock().await;
        for (alias, address) in [
            ("did", &languages.agent_language),
            ("lang", &languages.language_language),
            ("neighbourhood", &languages.neighbourhood_language),
            ("perspective", &languages.perspective_language),
            (FILE_STORAGE_ALIAS, &languages.file_storage_language),
        ] {
            if let Some(address) = address {
                aliases.insert(alias.to_string(), address.clone());
            }
        }
        info!("Registered language aliases: {:?}", *aliases);
    }

    /// Scan previously installed languages from the languages directory and load them into runtimes.
    async fn load_installed_languages(&self) -> Result<(), LanguageError> {
        let langs_dir = languages_directory();
        let system_set = {
            let sys = self.system_addresses.lock().await;
            sys.system_language_set.clone()
        };

        let entries = match fs::read_dir(&langs_dir) {
            Ok(entries) => entries,
            Err(e) => {
                warn!("Could not read languages directory: {}", e);
                return Ok(());
            }
        };

        for entry in entries {
            let entry = match entry {
                Ok(e) => e,
                Err(_) => continue,
            };

            let path = entry.path();
            if !path.is_dir() {
                continue;
            }

            let dir_name = match path.file_name().and_then(|n| n.to_str()) {
                Some(name) => name.to_string(),
                None => continue,
            };

            // Skip system languages (already loaded)
            if system_set.contains(&dir_name) {
                continue;
            }

            // Skip temp directory
            if dir_name == "temp" {
                continue;
            }

            let bundle_path = path.join("bundle.js");
            if bundle_path.exists() {
                if self.is_language_loaded(&dir_name).await {
                    continue;
                }
                info!("Loading installed language from disk: {}", dir_name);
                match self.load_language(bundle_path, false).await {
                    Ok(_) => {
                        info!(
                            "Successfully loaded installed language: {}",
                            self.language_label(&dir_name).await
                        );
                    }
                    Err(e) => {
                        warn!("Failed to load language {}: {}", dir_name, e);
                    }
                }
            }
        }

        Ok(())
    }

    /// Load `language`, fetching its bundle first if it is not on disk. One
    /// install per address runs at a time: a caller that arrives during one
    /// waits for it and then finds the language loaded.
    pub async fn install_language(language: Address) -> Result<(), AnyError> {
        log::debug!("install_language called for: {}", language);
        let controller = Self::global_instance();
        let lock = controller
            .installs
            .lock()
            .await
            .entry(language.clone())
            .or_default()
            .clone();
        let _installing = lock.lock().await;

        // Check if the language is already loaded in Rust runtimes
        if controller.is_language_loaded(&language).await {
            log::debug!("install_language: {} already loaded", language);
            return Ok(());
        }

        let bundle_path = controller.fetch_language(&language).await?;

        // Load into a per-language Deno runtime
        let _loading = span(format!("installLanguage.load {}", language));
        controller
            .load_language(bundle_path, false)
            .await
            .map_err(|e| {
                anyhow::anyhow!(
                    "install_language: failed to load language runtime for {}: {}",
                    language,
                    e
                )
            })?;
        info!("install_language: loaded language runtime for {}", language);
        Ok(())
    }

    /// Make sure `language`'s bundle is on disk and hashes to its address,
    /// fetching it from the language language if it is not there; returns its
    /// path. Does not load it.
    async fn fetch_language(&self, language: &str) -> Result<PathBuf, AnyError> {
        let language_dir = languages_directory().join(language);
        let meta_path = language_dir.join("meta.json");
        let bundle_path = language_dir.join("bundle.js");

        // A bundle whose hash is not its address must not be installed: a
        // neighbourhood published with it would name a link language that no
        // executor can use. `verify_content_address` accepts both address
        // formats (`Qmz` legacy, `bafk` CIDv1).
        let verify = |source: &str| {
            if verify_content_address(language, source) {
                return Ok(());
            }
            error!(
                "install_language: hash mismatch for {}, not installing",
                language
            );
            Err(anyhow::anyhow!(
                "install_language: hash mismatch for {}. \
                 The language language returned source that does not match \
                 the requested content address; refusing to install.",
                language
            ))
        };

        if bundle_path.exists() {
            verify(&fs::read_to_string(&bundle_path)?)?;
            return Ok(bundle_path);
        }

        let language_language_address = {
            let sys = self.system_addresses.lock().await;
            sys.language_language.clone()
        };
        let Some(ll_addr) = language_language_address.as_ref() else {
            return Err(anyhow::anyhow!(
                "install_language: no source available for {}",
                language
            ));
        };
        let language_lit = serde_json::to_string(&language).unwrap_or_else(|_| "\"\"".to_string());

        // The language language's store is consistent, so one request decides:
        // a miss means the language was never published. The timeout only ends
        // a request that hangs; `ensure_link_language` tries a failed install
        // again later.
        let ask = |script: String| async move {
            tokio::time::timeout(
                LANGUAGE_FETCH_TIMEOUT,
                self.call_language(
                    ll_addr,
                    &script,
                    AgentContext::main_agent(),
                    CallKind::Concurrent,
                ),
            )
            .await
            .map_err(|_| {
                anyhow::anyhow!(
                    "install_language: the language language timed out after {:?}",
                    LANGUAGE_FETCH_TIMEOUT
                )
            })?
            .map_err(anyhow::Error::from)
        };

        let fetching = span(format!("installLanguage.fetchSource {}", language));
        let source = ask(format!(
            r#"await globalThis.__ad4m_language_instance__.languageGetSource({})"#,
            language_lit
        ))
        .await?;
        drop(fetching);
        // An unknown address comes back as null/undefined, stringified.
        let trimmed = source.trim();
        if trimmed.is_empty() || trimmed == "null" || trimmed == "undefined" {
            return Err(anyhow::anyhow!(
                "install_language: no source available for {}",
                language
            ));
        }
        verify(&source)?;

        // Meta is optional: it is only stored beside the bundle, so a failed
        // read does not stop the install.
        let meta: Option<JsonValue> = if meta_path.exists() {
            Some(serde_json::from_str(&fs::read_to_string(&meta_path)?)?)
        } else {
            let _fetching = span(format!("installLanguage.fetchMeta {}", language));
            match ask(format!(
                r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet({})) ?? null)"#,
                language_lit
            ))
            .await
            {
                Ok(result) => serde_json::from_str::<JsonValue>(&result)
                    .ok()
                    .and_then(|expression| expression.get("data").cloned()),
                Err(e) => {
                    warn!("install_language: no meta for {}: {}", language, e);
                    None
                }
            }
        };

        let saved_bundle_path = self.save_language_bundle(language, &source, meta.as_ref())?;
        info!("install_language: saved language bundle for {}", language);
        Ok(saved_bundle_path)
    }

    pub async fn create_neighbourhood(neighbourhood: Neighbourhood) -> Result<Address, AnyError> {
        Self::create_neighbourhood_with_context(
            neighbourhood,
            &crate::agent::AgentContext::main_agent(),
        )
        .await
    }

    pub async fn create_neighbourhood_with_context(
        neighbourhood: Neighbourhood,
        context: &crate::agent::AgentContext,
    ) -> Result<Address, AnyError> {
        let controller = Self::global_instance();
        let neighbourhood_address = {
            let sys = controller.system_addresses.lock().await;
            sys.neighbourhood_language
                .clone()
                .ok_or_else(|| deno_core::anyhow::anyhow!("Neighbourhood language not loaded"))?
        };

        let neighbourhood_json = serde_json::to_string(&neighbourhood)?;
        let content: JsonValue = serde_json::from_str(&neighbourhood_json)?;

        let result = controller
            .expression_create(&neighbourhood_address, content, context)
            .await
            .map_err(|e| deno_core::anyhow::anyhow!("Failed to create neighbourhood: {}", e))?;

        // expression_create returns a full URL like "langAddr://exprAddr"
        // We need to return just the expression address part
        let expr_addr = if let Some(idx) = result.find("://") {
            result[idx + 3..].to_string()
        } else {
            result
        };

        Ok(expr_addr)
    }

    pub async fn get_neighbourhood(
        address: Address,
    ) -> Result<Option<DecoratedNeighbourhoodExpression>, AnyError> {
        let controller = Self::global_instance();
        let neighbourhood_address = {
            let sys = controller.system_addresses.lock().await;
            sys.neighbourhood_language
                .clone()
                .ok_or_else(|| deno_core::anyhow::anyhow!("Neighbourhood language not loaded"))?
        };

        match controller
            .get_expression(&neighbourhood_address, &address)
            .await
        {
            Ok(Some(expr_json)) => {
                let neighbourhood: Option<DecoratedNeighbourhoodExpression> =
                    serde_json::from_value(expr_json)?;
                Ok(neighbourhood)
            }
            Ok(None) => Ok(None),
            Err(e) => Err(deno_core::anyhow::anyhow!(
                "Failed to get neighbourhood: {}",
                e
            )),
        }
    }

    pub async fn language_by_address(address: Address) -> Result<Option<Language>, AnyError> {
        let controller = Self::global_instance();

        // Resolve system aliases ("did", "lang", "neighbourhood",
        // "perspective", "file-storage") up front. Otherwise the Language we return
        // carries the alias as its address, and every subsequent
        // execute_on_language call (Language::sync, Language::commit,
        // ...) misses the runtimes map — which is keyed by the real
        // content hash — and fails with NotFound.
        let resolved = {
            let aliases = controller.language_aliases.lock().await;
            aliases
                .get(&address)
                .cloned()
                .unwrap_or_else(|| address.clone())
        };

        // Only return a Language if the runtime is actually loaded and can execute.
        // On the old JS-executor branch, a single JsCore worker could load languages on-demand,
        // so checking for the bundle on disk was sufficient. With per-language isolated runtimes,
        // the runtime must be explicitly started before the language can be used.
        if controller.is_language_loaded(&resolved).await {
            return Ok(Some(Language::new(resolved)));
        }

        Ok(None)
    }

    /// Resolve a language for an expression reference, resolving aliases first
    pub async fn language_for_expression(&self, address: &str) -> Result<Language, LanguageError> {
        // Resolve alias if present
        let resolved_address = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(address)
                .cloned()
                .unwrap_or_else(|| address.to_string())
        };

        // Look up in runtimes
        let runtimes = self.runtimes.lock().await;
        if runtimes.contains_key(&resolved_address) {
            return Ok(Language::new(resolved_address));
        }

        Err(LanguageError::NotFound {
            address: resolved_address,
        })
    }

    /// The value a bundle gives a template variable that must be filled before
    /// the language can work (the server link language's `UID`).
    const UNFILLED_TEMPLATE_VALUE: &'static str = "<to-be-filled>";

    /// The marked template variables (`//!@ad4m-template-variable`) still at
    /// [`Self::UNFILLED_TEMPLATE_VALUE`] after templating, in source order.
    pub(crate) fn unfilled_template_variables(source_lines: &[String]) -> Vec<String> {
        let declaration = Regex::new(r#"(?:var|const|let) ([a-zA-Z0-9_-]+)\s*=\s*"(.*)""#).unwrap();
        source_lines
            .windows(2)
            .filter(|pair| pair[0].contains("//!@ad4m-template-variable"))
            .filter_map(|pair| declaration.captures(&pair[1]))
            .filter(|c| &c[2] == Self::UNFILLED_TEMPLATE_VALUE)
            .map(|c| c[1].to_string())
            .collect()
    }

    /// Apply template data to source language lines.
    /// Port of JS applyTemplateData method.
    pub(crate) fn apply_template_data(
        source_lines: &mut [String],
        template_data: &serde_json::Map<String, JsonValue>,
    ) {
        let ad4m_template_pattern = "//!@ad4m-template-variable";

        // Find all indexes where the template marker appears
        let indexes: Vec<usize> = source_lines
            .iter()
            .enumerate()
            .filter(|(_, line)| line.contains(ad4m_template_pattern))
            .map(|(i, _)| i)
            .collect();

        // Variable declaration patterns
        let patterns = [
            Regex::new(r"var ([a-zA-Z0-9_-]+)").unwrap(),
            Regex::new(r"const ([a-zA-Z0-9_-]+)").unwrap(),
            Regex::new(r"let ([a-zA-Z0-9_-]+)").unwrap(),
        ];

        // Process each template marker
        for &marker_index in &indexes {
            let variable_index = marker_index + 1;
            if variable_index >= source_lines.len() {
                continue;
            }

            let variable_line = source_lines[variable_index].clone();

            for pattern in &patterns {
                if let Some(captures) = pattern.captures(&variable_line) {
                    let full_match = captures.get(0).unwrap().as_str();
                    let parts: Vec<&str> = full_match.splitn(2, ' ').collect();
                    if parts.len() != 2 {
                        continue;
                    }
                    let variable_type = parts[0];
                    let variable_name = parts[1];

                    if let Some(value) = template_data.get(variable_name) {
                        // Always route through serde_json::to_string so the
                        // templated value is a valid JS *expression*. Plain
                        // string interpolation via `"{}"` broke the moment a
                        // template value contained a quote, backslash, or
                        // newline — the resulting bundle would no longer parse
                        // and the failure surfaced deep in Deno's module loader
                        // with no link back to the template site. JSON is a
                        // strict subset of JS expressions, so any serde_json
                        // value round-trips safely.
                        let literal =
                            serde_json::to_string(value).unwrap_or_else(|_| match value {
                                JsonValue::String(s) => format!("\"{}\"", s),
                                other => other.to_string(),
                            });
                        source_lines[variable_index] =
                            format!("{} {} = {}", variable_type, variable_name, literal);
                    }
                }
            }
        }

        // Handle special case for `var happ = "..."`
        if let Some(happ_value) = template_data.get("happ") {
            info!("applying happ template data...");
            let happ_pattern = Regex::new(r"var (happ+)").unwrap();
            let mut happ_index: Option<usize> = None;
            for (i, line) in source_lines.iter().enumerate() {
                if happ_pattern.is_match(line) {
                    happ_index = Some(i);
                }
            }
            if let (Some(idx), JsonValue::String(happ_str)) = (happ_index, happ_value) {
                info!("happIndex: {}", idx);
                // Same JS-literal escaping concern as the variable loop
                // above — the happ blob is typically base64 and safe in
                // practice, but a bundle that ever ships non-base64 data
                // here (or a crafted template input) would otherwise break
                // JS parsing.
                let literal =
                    serde_json::to_string(happ_str).unwrap_or_else(|_| format!("\"{}\"", happ_str));
                source_lines[idx] = format!("var happ = {}", literal);
            }
        }
    }

    /// Read and template a Holochain DNA from language source lines.
    /// Port of JS readAndTemplateHolochainDNA method.
    async fn read_and_template_holochain_dna(
        &self,
        source_lines: &[String],
        template_data: &serde_json::Map<String, JsonValue>,
        source_language_hash: &str,
    ) -> Result<Option<String>, LanguageError> {
        // Look for `var happ = ` in source lines
        let happ_index = source_lines
            .iter()
            .position(|line| line.contains("var happ = "));

        let happ_index = match happ_index {
            Some(idx) => idx,
            None => return Ok(None),
        };

        // Create a unique temp directory for this templating call.
        //
        // Earlier this function used `temp_dir().join(source_language_hash)`,
        // which meant every concurrent template-and-publish of the same
        // source language hit the same `/tmp/<hash>/` path. Two integration
        // tests in `tests/js/tests/neighbourhood.ts` ("can be created by
        // Alice and joined by Bob" and "shared link created by Alice
        // received by Bob") each call `applyTemplateAndPublish` against the
        // shared `perspective-diff-sync` hash, and CI workers run them back-
        // to-back. When a second call started while the first was still in
        // the unpack→edit→pack pipeline, the second call's
        // `fs::remove_dir_all` at the top wiped the first's working
        // directory mid-process, and the first's eventual `pack_happ` blew
        // up with `'/tmp/<hash>/happ/happ.yaml': No such file or directory`.
        // That failure has been a long-standing flake on the
        // `integration-tests-js` job.
        //
        // A per-call UUID suffix keeps each invocation on its own dir, so
        // concurrent templates can't race on the same path. The guard removes
        // the per-call dir on every way out of this function, failures
        // included.
        let temp_templating_path =
            std::env::temp_dir().join(format!("{}-{}", source_language_hash, uuid::Uuid::new_v4()));
        fs::create_dir_all(&temp_templating_path)?;
        let _remove_temp_dir = RemoveDirOnDrop(temp_templating_path.clone());

        let temp_happ_path = temp_templating_path.join("happ.happ");

        // Extract base64-encoded happ from the line
        let happ_line = &source_lines[happ_index];
        let happ_code = happ_line.split("var happ = ").nth(1).unwrap_or("");

        // Strip leading `"` and trailing `";`
        let happ_code = happ_code.trim();
        let happ_code = if happ_code.starts_with('"') && happ_code.ends_with("\";") {
            &happ_code[1..happ_code.len() - 2]
        } else if happ_code.starts_with('"') && happ_code.ends_with('"') {
            &happ_code[1..happ_code.len() - 1]
        } else {
            happ_code
        };

        // Decode base64 and write to temp file
        let happ_bytes =
            BASE64_STANDARD
                .decode(happ_code)
                .map_err(|e| LanguageError::InvalidBundle {
                    message: format!("Failed to decode happ base64: {}", e),
                })?;
        fs::write(&temp_happ_path, &happ_bytes)?;

        // Unpack hApp bundle
        info!("readAndTemplateHolochainDna: unpacking hApp bundle");
        let holochain_service = crate::holochain_service::holochain_service_once_started()
            .await
            .ok_or_else(|| LanguageError::RuntimeError {
                address: source_language_hash.to_string(),
                message: "Holochain service not available".to_string(),
            })?;

        let unpack_happ_path = holochain_service
            .unpack_happ(temp_happ_path.to_string_lossy().to_string())
            .await
            .map_err(|e| LanguageError::RuntimeError {
                address: source_language_hash.to_string(),
                message: format!("Failed to unpack hApp: {}", e),
            })?;
        let unpack_happ_path = unpack_happ_path.trim().to_string();

        // Delete the .happ file after unpacking
        let _ = fs::remove_file(&temp_happ_path);

        // Read happ.yaml
        let happ_yaml_path = PathBuf::from(&unpack_happ_path).join("happ.yaml");
        if !happ_yaml_path.exists() {
            return Err(LanguageError::InvalidBundle {
                message: format!(
                    "Expected to find happ.yaml at {} after unpacking but could not find it",
                    happ_yaml_path.display()
                ),
            });
        }

        let happ_yaml_content = fs::read_to_string(&happ_yaml_path)?;
        let happ_yaml: JsonValue = serde_yaml::from_str(&happ_yaml_content).map_err(|e| {
            LanguageError::SerializationError {
                message: format!("Failed to parse happ.yaml: {}", e),
            }
        })?;

        // Extract roles[0].dna.path
        let dna_rel_path = happ_yaml
            .get("roles")
            .and_then(|r| r.get(0))
            .and_then(|r| r.get("dna"))
            .and_then(|d| d.get("path"))
            .and_then(|p| p.as_str())
            .ok_or_else(|| LanguageError::InvalidBundle {
                message: "Could not find roles[0].dna.path in happ.yaml".to_string(),
            })?;

        let dna_bundle_path = PathBuf::from(&unpack_happ_path).join(dna_rel_path);

        // Unpack DNA
        info!("readAndTemplateHolochainDna: unpacking DNA");
        let unpack_dna_path = holochain_service
            .unpack_dna(dna_bundle_path.to_string_lossy().to_string())
            .await
            .map_err(|e| LanguageError::RuntimeError {
                address: source_language_hash.to_string(),
                message: format!("Failed to unpack DNA: {}", e),
            })?;
        let unpack_dna_path = unpack_dna_path.trim().to_string();

        // Read dna.yaml
        let dna_yaml_path = PathBuf::from(&unpack_dna_path).join("dna.yaml");
        if !dna_yaml_path.exists() {
            return Err(LanguageError::InvalidBundle {
                message: format!(
                    "Expected to find dna.yaml at {} after unpacking but could not find it",
                    dna_yaml_path.display()
                ),
            });
        }

        let dna_yaml_content = fs::read_to_string(&dna_yaml_path)?;
        let mut dna_yaml: JsonValue = serde_yaml::from_str(&dna_yaml_content).map_err(|e| {
            LanguageError::SerializationError {
                message: format!("Failed to parse dna.yaml: {}", e),
            }
        })?;

        // Apply template data to DNA yaml
        if let Some(uid) = template_data.get("uid") {
            if let Some(integrity) = dna_yaml.get_mut("integrity") {
                integrity["network_seed"] = uid.clone();
            }
        }

        // Set properties for all template keys
        for (key, value) in template_data {
            if let Some(integrity) = dna_yaml.get_mut("integrity") {
                if integrity.get("properties").is_none() {
                    integrity["properties"] = JsonValue::Object(serde_json::Map::new());
                }
                if let Some(props) = integrity.get_mut("properties") {
                    props[key] = value.clone();
                }
            }
        }

        // Write modified dna.yaml back
        let dna_yaml_dump =
            serde_yaml::to_string(&dna_yaml).map_err(|e| LanguageError::SerializationError {
                message: format!("Failed to serialize dna.yaml: {}", e),
            })?;
        fs::write(&dna_yaml_path, &dna_yaml_dump)?;

        // Pack DNA
        info!("readAndTemplateHolochainDna: packing DNA");
        let pack_dna_path = holochain_service
            .pack_dna(unpack_dna_path.clone())
            .await
            .map_err(|e| LanguageError::RuntimeError {
                address: source_language_hash.to_string(),
                message: format!("Failed to pack DNA: {}", e),
            })?;
        let pack_dna_path = pack_dna_path.trim().to_string();

        // Copy packed DNA back into happ directory
        let pack_dna_filename = PathBuf::from(&pack_dna_path)
            .file_name()
            .unwrap_or_default()
            .to_string_lossy()
            .to_string();
        let target = PathBuf::from(&unpack_happ_path).join(&pack_dna_filename);
        info!(
            "readAndTemplateHolochainDna: copying packed dna back to happ directory: {}",
            target.display()
        );
        fs::copy(&pack_dna_path, &target)?;

        // Pack hApp bundle
        info!("readAndTemplateHolochainDna: packing hApp bundle");
        let pack_happ_path = holochain_service
            .pack_happ(unpack_happ_path.clone())
            .await
            .map_err(|e| LanguageError::RuntimeError {
                address: source_language_hash.to_string(),
                message: format!("Failed to pack hApp: {}", e),
            })?;
        let pack_happ_path = pack_happ_path.trim().to_string();

        // Read packed happ as base64
        let happ_bytes = fs::read(&pack_happ_path)?;
        let base64_string = BASE64_STANDARD.encode(&happ_bytes);

        Ok(Some(base64_string))
    }

    /// Apply template on source language and return the resulting LanguageLanguageInput.
    /// Port of JS languageApplyTemplateOnSource method.
    pub async fn language_apply_template_on_source(
        &self,
        source_language_hash: &str,
        mut template_data: serde_json::Map<String, JsonValue>,
    ) -> Result<LanguageLanguageInput, LanguageError> {
        let language_language_address = {
            let sys = self.system_addresses.lock().await;
            sys.language_language
                .clone()
                .ok_or_else(|| LanguageError::LoadError {
                    address: source_language_hash.to_string(),
                    message: "Language language not loaded".to_string(),
                })?
        };

        // Get the language expression (meta)
        let source_language_hash_lit =
            serde_json::to_string(&source_language_hash).unwrap_or_else(|_| "\"\"".to_string());
        let meta_script = format!(
            r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet({})) ?? null)"#,
            source_language_hash_lit
        );
        let reading = span("applyTemplate.templateMeta");
        let meta_result = self
            .call_language(
                &language_language_address,
                &meta_script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;
        drop(reading);

        let meta_expression: JsonValue =
            serde_json::from_str(&meta_result).map_err(|e| LanguageError::SerializationError {
                message: format!("Failed to parse language expression: {}", e),
            })?;

        if meta_expression.is_null() {
            return Err(LanguageError::NotFound {
                address: source_language_hash.to_string(),
            });
        }

        // Get the language source
        let source_script = format!(
            r#"await globalThis.__ad4m_language_instance__.languageGetSource({})"#,
            source_language_hash_lit
        );
        let reading = span("applyTemplate.templateSource");
        let source_language = self
            .call_language(
                &language_language_address,
                &source_script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;
        drop(reading);

        // Same nullish-stringification guard as install_language_from_address:
        // a language language returning null/undefined for an unknown hash
        // surfaces here as the literal "null" / "undefined" string and
        // would otherwise be spliced into the templated source.
        let trimmed_source = source_language.trim();
        if trimmed_source.is_empty() || trimmed_source == "null" || trimmed_source == "undefined" {
            return Err(LanguageError::LoadError {
                address: source_language_hash.to_string(),
                message: format!(
                    "Could not get source language for {} (got {:?})",
                    source_language_hash, trimmed_source
                ),
            });
        }

        let mut source_lines: Vec<String> = source_language.split('\n').map(String::from).collect();

        // Sort template_data keys (equivalent to JS orderObject)
        let sorted_data: serde_json::Map<String, JsonValue> = {
            let mut keys: Vec<String> = template_data.keys().cloned().collect();
            keys.sort();
            let mut sorted = serde_json::Map::new();
            for key in keys {
                if let Some(val) = template_data.remove(&key) {
                    sorted.insert(key, val);
                }
            }
            sorted
        };
        template_data = sorted_data;

        // Read and template Holochain DNA
        let templating = span("applyTemplate.dna");
        let happ_code = self
            .read_and_template_holochain_dna(&source_lines, &template_data, source_language_hash)
            .await?;
        drop(templating);

        if let Some(happ_code) = happ_code {
            info!("setting happCode in templateData");
            template_data.insert("happ".to_string(), JsonValue::String(happ_code));
        }

        // Re-sort after potentially adding "happ"
        let sorted_data: serde_json::Map<String, JsonValue> = {
            let mut keys: Vec<String> = template_data.keys().cloned().collect();
            keys.sort();
            let mut sorted = serde_json::Map::new();
            for key in keys {
                if let Some(val) = template_data.remove(&key) {
                    sorted.insert(key, val);
                }
            }
            sorted
        };
        template_data = sorted_data;

        // Apply template data to source lines
        Self::apply_template_data(&mut source_lines, &template_data);

        // A variable the bundle marks as required but the caller did not fill
        // would publish a language that runs inert (no room, every commit
        // failing). Refuse instead, naming what was sent.
        let unfilled = Self::unfilled_template_variables(&source_lines);
        if !unfilled.is_empty() {
            return Err(LanguageError::InvalidBundle {
                message: format!(
                    "template variable(s) {} left unfilled; the template data has {:?}",
                    unfilled.join(", "),
                    template_data
                        .keys()
                        .filter(|k| *k != "happ")
                        .collect::<Vec<_>>()
                ),
            });
        }

        // Remove happ from template_data before storing in meta.
        // Use shift_remove (not remove/swap_remove) to preserve sorted key order.
        template_data.shift_remove("happ");

        // Build the updated LanguageMeta
        let meta_data = meta_expression
            .get("data")
            .cloned()
            .unwrap_or(JsonValue::Object(serde_json::Map::new()));

        // If data is a string, parse it as JSON first
        let meta_data = if let JsonValue::String(s) = &meta_data {
            serde_json::from_str::<JsonValue>(s).unwrap_or(meta_data)
        } else {
            meta_data
        };

        let mut meta: LanguageMeta = match serde_json::from_value(meta_data.clone()) {
            Ok(m) => m,
            Err(e) => {
                warn!(
                    "Failed to deserialize LanguageMeta from expression data: {}. Data: {:?}",
                    e,
                    &meta_data.to_string()[..meta_data.to_string().len().min(500)]
                );
                LanguageMeta::default()
            }
        };

        // Override name and description if present in template_data
        if let Some(JsonValue::String(name)) = template_data.get("name") {
            meta.name = name.clone();
        }
        if let Some(JsonValue::String(desc)) = template_data.get("description") {
            meta.description = Some(desc.clone());
        }

        meta.template_applied_params =
            Some(serde_json::to_string(&JsonValue::Object(template_data)).unwrap_or_default());
        meta.template_source_language_address = Some(source_language_hash.to_string());

        // Address of the templated bundle, in the CIDv1 format new
        // languages publish under.
        let language_data = source_lines.join("\n");
        let language_hash = content_hash(&language_data);
        meta.address = language_hash;

        Ok(LanguageLanguageInput {
            bundle: language_data,
            meta,
        })
    }

    /// Template `source_language_hash` with `template_data` from the bundle on this
    /// machine, save it and load it. Publishes nothing and reads nothing from the
    /// language language. Template data is public metadata. Language settings
    /// are one settings.json per language address, shared by every user, and
    /// language.all and language.get return them unredacted. Refuses a `var happ = ` source because it
    /// writes the template data into the DNA properties (`read_and_template_holochain_dna`).
    pub async fn apply_template_local(
        &self,
        source_language_hash: &str,
        mut template_data: serde_json::Map<String, JsonValue>,
    ) -> Result<String, LanguageError> {
        // The address names a directory under the languages directory. Only a plain
        // alphanumeric address may be joined: `..`, a separator or an absolute path
        // would load a bundle.js from elsewhere on this machine.
        if source_language_hash.is_empty()
            || !source_language_hash
                .chars()
                .all(|c| c.is_ascii_alphanumeric())
        {
            return Err(LanguageError::InvalidBundle {
                message: format!(
                    "applyTemplateLocal: {source_language_hash:?} is not a plain language address"
                ),
            });
        }
        let bundle_path = languages_directory()
            .join(source_language_hash)
            .join("bundle.js");
        let source = fs::read_to_string(&bundle_path).map_err(|e| {
            if e.kind() == std::io::ErrorKind::NotFound {
                LanguageError::NotFound {
                    address: source_language_hash.to_string(),
                }
            } else {
                e.into()
            }
        })?;

        let mut source_lines: Vec<String> = source.split('\n').map(String::from).collect();

        if source_lines.iter().any(|line| line.contains("var happ = ")) {
            return Err(LanguageError::InvalidBundle {
                message: "applyTemplateLocal: source has a `var happ = ` line; ship the happ under another name".to_string(),
            });
        }

        // Sort template_data keys (equivalent to JS orderObject)
        let sorted_data: serde_json::Map<String, JsonValue> = {
            let mut keys: Vec<String> = template_data.keys().cloned().collect();
            keys.sort();
            let mut sorted = serde_json::Map::new();
            for key in keys {
                if let Some(val) = template_data.remove(&key) {
                    sorted.insert(key, val);
                }
            }
            sorted
        };
        template_data = sorted_data;

        Self::apply_template_data(&mut source_lines, &template_data);

        let unfilled = Self::unfilled_template_variables(&source_lines);
        if !unfilled.is_empty() {
            return Err(LanguageError::InvalidBundle {
                message: format!(
                    "template variable(s) {} left unfilled; the template data has {:?}",
                    unfilled.join(", "),
                    template_data
                        .keys()
                        .filter(|k| *k != "happ")
                        .collect::<Vec<_>>()
                ),
            });
        }

        let bundle = source_lines.join("\n");
        let address = content_hash(&bundle);
        self.save_language_bundle(&address, &bundle, None)?;
        // The same template data gives the same address. `install_language` keeps a
        // runtime that is already loaded; `load_language` would tear it down.
        Self::install_language(address.clone())
            .await
            .map_err(|e| LanguageError::LoadError {
                address: address.clone(),
                message: e.to_string(),
            })?;
        Ok(address)
    }

    /// Remove a language: unload runtime, remove Holochain app, delete files.
    /// Port of JS languageRemove method.
    pub async fn language_remove(&mut self, address: &str) -> Result<(), LanguageError> {
        // Resolve system aliases so "did" / "perspective" / ... end up
        // operating on the real content hash — otherwise the Holochain
        // app removal and the on-disk cleanup would target bogus
        // directories/app-ids while the real language stayed on disk.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(address)
                .cloned()
                .unwrap_or_else(|| address.to_string())
        };
        let address = resolved.as_str();

        // Drop Holochain signal handler entries BEFORE unloading the
        // runtime. The central signal loop in lib.rs reads
        // HOLOCHAIN_SIGNAL_HANDLERS to decide where to route, then spawns
        // a task that calls `execute_on_language(lang_addr, …)`. If we
        // unload the runtime first and drop the handler entries only at
        // the end, every signal arriving in the gap gets routed onto the
        // torn-down runtime and surfaces as a NotFound warning. Dropping
        // the handlers up front means in-flight signals take the "no
        // per-language runtime registered" debug branch instead — quieter
        // and honest about the state of the system.
        crate::js_core::languages_extension::drop_holochain_signal_handlers_for_language(address);
        crate::holochain_service::user_cells::UserCells::global().forget_language(address);

        // Teardown the per-language Rust runtime (if loaded there).
        // Errors here (e.g. runtime not loaded, teardown failure) must not abort
        // the rest of the removal – the JS version always continued to remove the
        // Holochain app and delete the language directory regardless.
        if let Err(e) = self.unload_language(address).await {
            warn!(
                "language_remove: unload_language failed for {}: {} – continuing with cleanup",
                address, e
            );
        }

        // Remove Holochain DNA for this language
        if let Some(holochain_service) =
            crate::holochain_service::holochain_service_once_started().await
        {
            match holochain_service.remove_app(address.to_string()).await {
                Ok(()) => {
                    info!("Removed Holochain app for language {}", address);
                }
                Err(e) => {
                    warn!("No DNA found for language {}: {}", address, e);
                }
            }
        }

        // Remove language files from disk
        let language_path = languages_directory().join(address);
        if let Err(e) = fs::remove_dir_all(&language_path) {
            warn!(
                "Failed to remove language directory {}: {}",
                language_path.display(),
                e
            );
        }

        // Drop any alias entries that pointed at this hash. Leaving
        // a stale "did" → <removed-hash> mapping behind would cause
        // subsequent lookups through the alias to keep resolving to
        // a removed language and fail with NotFound rather than
        // letting a fresh install register a new alias target.
        {
            let mut aliases = self.language_aliases.lock().await;
            aliases.retain(|_alias, target| target != address);
        }

        Ok(())
    }

    /// Get a language by reference, installing it if necessary.
    /// Implements trust verification for untrusted authors.
    /// Port of JS languageByRef method.
    pub async fn language_by_ref(&self, address: &str) -> Result<Language, LanguageError> {
        // Resolve alias if present
        let resolved_address = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(address)
                .cloned()
                .unwrap_or_else(|| address.to_string())
        };

        // Check if already loaded
        if self.is_language_loaded(&resolved_address).await {
            return Ok(Language::new(resolved_address));
        }

        // Get the language language address
        let language_language_address = {
            let sys = self.system_addresses.lock().await;
            sys.language_language
                .clone()
                .ok_or_else(|| LanguageError::LoadError {
                    address: resolved_address.clone(),
                    message: "Language language not loaded".to_string(),
                })?
        };

        // Fetch language expression (meta) from language language
        let resolved_address_lit =
            serde_json::to_string(&resolved_address).unwrap_or_else(|_| "\"\"".to_string());
        let meta_script = format!(
            r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet({})) ?? null)"#,
            resolved_address_lit
        );
        let meta_result = self
            .call_language(
                &language_language_address,
                &meta_script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;

        let mut language_meta: JsonValue =
            serde_json::from_str(&meta_result).map_err(|e| LanguageError::SerializationError {
                message: format!("Failed to parse language meta: {}", e),
            })?;

        if language_meta.is_null() {
            return Err(LanguageError::NotFound {
                address: resolved_address,
            });
        }

        // Verify the expression proof (sets proof.valid / proof.invalid)
        Self::verify_expression_proof(&mut language_meta, false).await;

        // Validate proof
        let proof_valid = language_meta
            .get("proof")
            .and_then(|p| p.get("valid"))
            .and_then(|v| v.as_bool())
            .unwrap_or(false);

        if !proof_valid {
            return Err(LanguageError::LoadError {
                address: resolved_address,
                message: "Language to be installed does not have valid proof".to_string(),
            });
        }

        let language_author = language_meta
            .get("author")
            .and_then(|a| a.as_str())
            .unwrap_or("")
            .to_string();

        let language_meta_data = language_meta
            .get("data")
            .cloned()
            .unwrap_or(JsonValue::Object(serde_json::Map::new()));

        // If data is a string, parse it as JSON
        let language_meta_data = if let JsonValue::String(s) = &language_meta_data {
            serde_json::from_str::<JsonValue>(s).unwrap_or(language_meta_data)
        } else {
            language_meta_data
        };

        // Get trusted agents
        let trusted_agents = RuntimeService::trusted_agents();
        let agent_did = did();

        // Check if author is trusted
        if trusted_agents.contains(&language_author) || agent_did == language_author {
            // Trusted author path: fetch source, verify hash, install
            let source_script = format!(
                r#"await globalThis.__ad4m_language_instance__.languageGetSource({})"#,
                resolved_address_lit
            );
            let language_source = self
                .call_language(
                    &language_language_address,
                    &source_script,
                    AgentContext::main_agent(),
                    CallKind::Concurrent,
                )
                .await?;

            let trimmed = language_source.trim();
            if trimmed.is_empty() || trimmed == "null" || trimmed == "undefined" {
                return Err(LanguageError::LoadError {
                    address: resolved_address,
                    message: format!("Could not get language source (got {:?})", trimmed),
                });
            }

            let meta_address = language_meta_data
                .get("address")
                .and_then(|a| a.as_str())
                .unwrap_or("")
                .to_string();

            if meta_address.is_empty() {
                return Err(LanguageError::LoadError {
                    address: resolved_address.clone(),
                    message: format!(
                        "Could not find 'address' value inside languageMetaData: {:?}",
                        language_meta_data
                    ),
                });
            }

            // The meta's address selects the format: a legacy `Qmz` language
            // verifies against `ad4m-legacy-hash-v0`, a `bafk` one against
            // the CIDv1 hash.
            if !verify_content_address(&meta_address, &language_source) {
                return Err(LanguageError::LoadError {
                    address: resolved_address,
                    message: "Calculated language hash did not match address in meta".to_string(),
                });
            }

            Self::install_language(resolved_address.clone())
                .await
                .map_err(|e| LanguageError::LoadError {
                    address: resolved_address.clone(),
                    message: format!("Failed to install language: {}", e),
                })?;

            // Override cached name with meta name (the source code export
            // may differ from the templated/published meta name).
            if let Some(meta_name) = language_meta_data.get("name").and_then(|n| n.as_str()) {
                if !meta_name.is_empty() {
                    self.set_language_name(&resolved_address, meta_name).await;
                }
            }

            Ok(Language::new(resolved_address))
        } else {
            // Untrusted author path: verify template params
            let template_applied_params = language_meta_data
                .get("templateAppliedParams")
                .or_else(|| language_meta_data.get("template_applied_params"))
                .and_then(|v| v.as_str())
                .unwrap_or("");

            let template_source_language_address = language_meta_data
                .get("templateSourceLanguageAddress")
                .or_else(|| language_meta_data.get("template_source_language_address"))
                .and_then(|v| v.as_str())
                .unwrap_or("");

            if template_applied_params.is_empty() || template_source_language_address.is_empty() {
                // Ensure sourceCodeLink is present (as null) to match json-stable-stringify output
                let mut meta_for_error = language_meta_data.clone();
                if let Some(obj) = meta_for_error.as_object_mut() {
                    obj.entry("sourceCodeLink").or_insert(JsonValue::Null);
                }
                let meta_json = sorted_json_string(&meta_for_error);
                let err_msg = format!(
                    "Language not created by trusted agent: {} and is not templated... aborting language install. Language metadata: {}",
                    language_author, meta_json
                );
                error!("{}", err_msg);

                let exception = ExceptionInfo {
                    title: "Failed to install language".to_string(),
                    message: err_msg.clone(),
                    r#type: ExceptionType::AgentIsUntrusted,
                    addon: Some(language_author),
                };
                get_global_pubsub()
                    .await
                    .publish_event(Event::exception(&exception));

                return Err(LanguageError::LoadError {
                    address: resolved_address,
                    message: err_msg,
                });
            }

            // Get source language meta and verify its author is trusted
            let template_source_language_address_lit =
                serde_json::to_string(&template_source_language_address)
                    .unwrap_or_else(|_| "\"\"".to_string());
            let source_meta_script = format!(
                r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet({})) ?? null)"#,
                template_source_language_address_lit
            );
            let source_meta_result = self
                .call_language(
                    &language_language_address,
                    &source_meta_script,
                    AgentContext::main_agent(),
                    CallKind::Concurrent,
                )
                .await?;

            let source_language_meta: JsonValue = serde_json::from_str(&source_meta_result)
                .map_err(|e| LanguageError::SerializationError {
                    message: format!("Failed to parse source language meta: {}", e),
                })?;

            let source_author = source_language_meta
                .get("author")
                .and_then(|a| a.as_str())
                .unwrap_or("")
                .to_string();

            if !trusted_agents.contains(&source_author) {
                let err_msg = "Agent which created source language for language trying to be installed is not a trustedAgent... aborting language install".to_string();

                let exception = ExceptionInfo {
                    title: "Failed to install language".to_string(),
                    message: err_msg.clone(),
                    r#type: ExceptionType::AgentIsUntrusted,
                    addon: Some(source_author),
                };
                get_global_pubsub()
                    .await
                    .publish_event(Event::exception(&exception));

                return Err(LanguageError::LoadError {
                    address: resolved_address,
                    message: err_msg,
                });
            }

            // Apply template on source and verify hash
            let template_params: serde_json::Map<String, JsonValue> =
                serde_json::from_str(template_applied_params).map_err(|e| {
                    LanguageError::SerializationError {
                        message: format!("Failed to parse template params: {}", e),
                    }
                })?;

            let templated_input = self
                .language_apply_template_on_source(
                    template_source_language_address,
                    template_params,
                )
                .await?;

            // Fetch actual source of the language to install
            let source_script = format!(
                r#"await globalThis.__ad4m_language_instance__.languageGetSource({})"#,
                resolved_address_lit
            );
            let language_source = self
                .call_language(
                    &language_language_address,
                    &source_script,
                    AgentContext::main_agent(),
                    CallKind::Concurrent,
                )
                .await?;

            let trimmed = language_source.trim();
            if trimmed.is_empty() || trimmed == "null" || trimmed == "undefined" {
                return Err(LanguageError::LoadError {
                    address: resolved_address,
                    message: format!("Could not get language source (got {:?})", trimmed),
                });
            }

            // `templated_input.meta.address` is the CIDv1 address of the
            // re-templated bundle; the fetched source must hash to it,
            // whatever format `resolved_address` itself uses.
            if !verify_content_address(&templated_input.meta.address, &language_source) {
                return Err(LanguageError::LoadError {
                    address: resolved_address.clone(),
                    message: format!(
                        "Templating of original source language did not result in the language at {}. Re-templated address: {}",
                        resolved_address, templated_input.meta.address
                    ),
                });
            }

            Self::install_language(resolved_address.clone())
                .await
                .map_err(|e| LanguageError::LoadError {
                    address: resolved_address.clone(),
                    message: format!("Failed to install language: {}", e),
                })?;

            // Override cached name with meta name from the template
            if let Some(meta_name) = language_meta_data.get("name").and_then(|n| n.as_str()) {
                if !meta_name.is_empty() {
                    self.set_language_name(&resolved_address, meta_name).await;
                }
            }

            Ok(Language::new(resolved_address))
        }
    }

    // ─── Parse expression URL utility ───────────────────────────────────

    /// Parse an expression URL of the form `<scheme>://<path>` into (scheme, path).
    /// The scheme is the language address; the path is the expression address.
    /// Handles the `literal://` case where the path may contain `://` itself.
    pub fn parse_expr_url(url: &str) -> Result<(String, String), LanguageError> {
        if let Some(rest) = url.strip_prefix("literal://") {
            return Ok(("literal".to_string(), rest.to_string()));
        }
        if let Some(rest) = url.strip_prefix("literal:") {
            return Ok(("literal".to_string(), rest.to_string()));
        }

        // DID URLs: "did:key:z6Mk..." -> language alias "did", expression address is the full DID
        if url.starts_with("did:") {
            return Ok(("did".to_string(), url.to_string()));
        }

        match url.find("://") {
            Some(idx) => {
                let scheme = &url[..idx];
                let path = &url[idx + 3..];
                Ok((scheme.to_string(), path.to_string()))
            }
            None => Err(LanguageError::InvalidBundle {
                message: format!("Invalid expression URL (missing ://): {}", url),
            }),
        }
    }

    // ─── Query/getter methods ───────────────────────────────────────────

    /// Get installed languages, optionally filtered by a property name.
    pub async fn get_installed_languages(&self, filter: Option<&str>) -> Vec<LanguageRef> {
        // Snapshot (address, handle) pairs and the name map under the
        // respective locks, then DROP the locks before iterating.
        // Previously both `runtimes` and `language_names` were held
        // across `handle.execute(check_script).await` inside the loop,
        // which serialized every other language operation in the
        // process for the full duration of the filter pass and risked
        // a self-deadlock if any filter path ever needed to re-enter
        // the controller. Snapshot-then-iterate keeps the semantics
        // identical without holding global locks across the channel
        // round-trip.
        let snapshot: Vec<(String, LanguageRuntimeHandle)> = {
            let runtimes = self.runtimes.lock().await;
            runtimes
                .iter()
                .map(|(addr, handle)| (addr.clone(), handle.clone()))
                .collect()
        };
        let names: std::collections::HashMap<String, String> = {
            let guard = self.language_names.lock().await;
            guard.clone()
        };
        let mut result = Vec::new();

        for (address, handle) in snapshot.iter() {
            // Check filter if provided
            if let Some(prop) = filter {
                // Escape the filter name as a proper JS string literal. A
                // naked `"{}"` interpolation let any quote/backslash/newline
                // in `prop` break out of the JS string — either syntax
                // erroring the isolate or (worse) allowing injection from a
                // API caller. `serde_json::to_string` produces a valid
                // JS string literal for any Unicode input.
                let prop_literal =
                    serde_json::to_string(prop).unwrap_or_else(|_| "\"\"".to_string());
                let check_script = format!(
                    r#"JSON.stringify(Object.keys(language).includes({}))"#,
                    prop_literal
                );
                match handle.execute(check_script).await {
                    Ok(res) => {
                        // `JSON.stringify(bool)` yields "true" or "false"
                        // with no surrounding quotes; parse as JSON rather
                        // than string-matching so any whitespace or v8
                        // lossy-conversion quirks still produce the right
                        // boolean.
                        if !matches!(serde_json::from_str::<bool>(res.trim()), Ok(true)) {
                            continue;
                        }
                    }
                    Err(e) => {
                        warn!(
                            "Failed to check filter '{}' on language {}: {}",
                            prop, address, e
                        );
                        continue;
                    }
                }
            }

            let name = names.get(address).cloned().unwrap_or_default();

            result.push(LanguageRef {
                address: address.clone(),
                name,
            });
        }

        result
    }

    /// Get language expression (meta) from the language language.
    pub async fn get_language_expression(
        &self,
        address: &str,
    ) -> Result<LanguageMeta, LanguageError> {
        let language_language_address = {
            let sys = self.system_addresses.lock().await;
            sys.language_language
                .clone()
                .ok_or_else(|| LanguageError::LoadError {
                    address: address.to_string(),
                    message: "Language language not loaded".to_string(),
                })?
        };

        let addr_lit = serde_json::to_string(&address).unwrap_or_else(|_| "\"\"".to_string());
        let meta_script = format!(
            r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet({})) ?? null)"#,
            addr_lit
        );

        let meta_result = self
            .call_language(
                &language_language_address,
                &meta_script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;

        let meta_expression: JsonValue =
            serde_json::from_str(&meta_result).map_err(|e| LanguageError::SerializationError {
                message: format!("Failed to parse language expression: {}", e),
            })?;

        if meta_expression.is_null() {
            return Err(LanguageError::NotFound {
                address: address.to_string(),
            });
        }

        // Extract author from the expression envelope (not from data)
        let author = meta_expression
            .get("author")
            .and_then(|v| v.as_str())
            .unwrap_or("")
            .to_string();

        let data = meta_expression
            .get("data")
            .cloned()
            .unwrap_or(JsonValue::Object(serde_json::Map::new()));

        // If data is a string, parse it as JSON first
        let data = if let JsonValue::String(s) = &data {
            serde_json::from_str::<JsonValue>(s).unwrap_or(data)
        } else {
            data
        };

        let mut meta: LanguageMeta = serde_json::from_value(data).unwrap_or_default();
        // Override author from the expression envelope
        meta.author = author;
        // Set the address from the query parameter
        meta.address = address.to_string();
        // Default templated to false if not present in the data
        if meta.templated.is_none() {
            meta.templated = Some(false);
        }
        Ok(meta)
    }

    /// Get language source from the language language.
    pub async fn get_language_source(&self, address: &str) -> Result<String, LanguageError> {
        let language_language_address = {
            let sys = self.system_addresses.lock().await;
            sys.language_language
                .clone()
                .ok_or_else(|| LanguageError::LoadError {
                    address: address.to_string(),
                    message: "Language language not loaded".to_string(),
                })?
        };

        let addr_lit = serde_json::to_string(&address).unwrap_or_else(|_| "\"\"".to_string());
        let source_script = format!(
            r#"await globalThis.__ad4m_language_instance__.languageGetSource({})"#,
            addr_lit
        );

        self.call_language(
            &language_language_address,
            &source_script,
            AgentContext::main_agent(),
            CallKind::Concurrent,
        )
        .await
    }

    /// Get the agent language
    pub async fn get_agent_language(&self) -> Result<Language, LanguageError> {
        let sys = self.system_addresses.lock().await;
        let address = sys
            .agent_language
            .clone()
            .ok_or_else(|| LanguageError::NotFound {
                address: "agent_language".to_string(),
            })?;
        Ok(Language::new(address))
    }

    /// The language to call `cap` on, for a caller that names `address`.
    /// Identity and token capabilities resolve only to the language at
    /// `system_addresses.agent_language`; for any other
    /// address they answer `NotAgentLanguage`. Other capabilities resolve to
    /// `address` itself.
    pub async fn language_for_capability(
        &self,
        address: &str,
        cap: capability::Capability,
    ) -> Result<Language, LanguageError> {
        let agent_language = self.system_addresses.lock().await.agent_language.clone();
        capability::check_capability_target(cap, address, agent_language.as_deref())?;
        Ok(Language::new(address.to_string()))
    }

    /// The agent language, for an identity or token capability.
    pub async fn agent_language_for(
        &self,
        cap: capability::Capability,
    ) -> Result<Language, LanguageError> {
        let agent = self.get_agent_language().await?;
        self.language_for_capability(agent.address(), cap).await
    }

    /// Get the language language
    pub async fn get_language_language(&self) -> Result<Language, LanguageError> {
        let sys = self.system_addresses.lock().await;
        let address = sys
            .language_language
            .clone()
            .ok_or_else(|| LanguageError::NotFound {
                address: "language_language".to_string(),
            })?;
        Ok(Language::new(address))
    }

    /// Get the neighbourhood language
    pub async fn get_neighbourhood_language(&self) -> Result<Language, LanguageError> {
        let sys = self.system_addresses.lock().await;
        let address =
            sys.neighbourhood_language
                .clone()
                .ok_or_else(|| LanguageError::NotFound {
                    address: "neighbourhood_language".to_string(),
                })?;
        Ok(Language::new(address))
    }

    /// Get the perspective language
    pub async fn get_perspective_language(&self) -> Result<Language, LanguageError> {
        let sys = self.system_addresses.lock().await;
        let address = sys
            .perspective_language
            .clone()
            .ok_or_else(|| LanguageError::NotFound {
                address: "perspective_language".to_string(),
            })?;
        Ok(Language::new(address))
    }

    /// Get settings for a language (public accessor)
    pub async fn get_settings_public(&self, language_address: &str) -> JsonValue {
        // Resolve system aliases so "did" reads from the real hash's
        // settings.json, not a non-existent `languages/did/settings.json`.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(language_address)
                .cloned()
                .unwrap_or_else(|| language_address.to_string())
        };
        self.get_settings(&resolved).unwrap_or(JsonValue::Null)
    }

    /// Get cached language name for an address
    pub async fn get_language_name(&self, address: &str) -> String {
        // Resolve system aliases so REST callers asking for "did"
        // get the same result as callers asking for the real hash.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(address)
                .cloned()
                .unwrap_or_else(|| address.to_string())
        };
        let names = self.language_names.lock().await;
        names.get(&resolved).cloned().unwrap_or_default()
    }

    /// Override the cached language name (e.g. after templating).
    pub async fn set_language_name(&self, address: &str, name: &str) {
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(address)
                .cloned()
                .unwrap_or_else(|| address.to_string())
        };
        let mut names = self.language_names.lock().await;
        names.insert(resolved, name.to_string());
    }

    /// Get icon code from a language's expressionIcon / expressionConstructorIcon
    /// / settingsIcon exports.
    /// Returns (constructorIcon, icon, settingsIcon) as Option<String>.
    pub async fn get_language_icons(
        &self,
        address: &str,
    ) -> (Option<String>, Option<String>, Option<String>) {
        // execute_on_language resolves aliases internally now, but
        // keep this note so future refactors don't "helpfully"
        // pre-resolve and double-lock.
        let constructor_icon = match self
            .call_language(
                address,
                r#"(function() {
                    const lang = globalThis.__ad4m_language_instance__;
                    if (lang && typeof lang.expressionConstructorIcon === "function") {
                        const code = lang.expressionConstructorIcon();
                        return code ? JSON.stringify({code: code}) : JSON.stringify({code: ""});
                    }
                    return "null";
                })()"#,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await
        {
            Ok(result) => {
                // The inner IIFE returns either the JS string "null"
                // (literal, not the JSON value) or `JSON.stringify({code})`.
                // `to_rust_string_lossy` captures JS string contents
                // verbatim, with no enclosing quotes, so a direct trim +
                // literal "null" compare is correct — the trim_matches
                // used to live here was dead code operating on a value
                // that never has outer quotes.
                let trimmed = result.trim();
                if trimmed == "null" {
                    None
                } else {
                    Some(trimmed.to_string())
                }
            }
            Err(_) => None,
        };

        let icon = match self
            .call_language(
                address,
                r#"(function() {
                    const lang = globalThis.__ad4m_language_instance__;
                    if (lang && typeof lang.expressionIcon === "function") {
                        const code = lang.expressionIcon();
                        return code ? JSON.stringify({code: code}) : JSON.stringify({code: ""});
                    }
                    return "null";
                })()"#,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await
        {
            Ok(result) => {
                // The inner IIFE returns either the JS string "null"
                // (literal, not the JSON value) or `JSON.stringify({code})`.
                // `to_rust_string_lossy` captures JS string contents
                // verbatim, with no enclosing quotes, so a direct trim +
                // literal "null" compare is correct — the trim_matches
                // used to live here was dead code operating on a value
                // that never has outer quotes.
                let trimmed = result.trim();
                if trimmed == "null" {
                    None
                } else {
                    Some(trimmed.to_string())
                }
            }
            Err(_) => None,
        };

        let settings_icon = match self
            .call_language(
                address,
                r#"(function() {
                    const lang = globalThis.__ad4m_language_instance__;
                    if (lang && typeof lang.settingsIcon === "function") {
                        const code = lang.settingsIcon();
                        return code ? JSON.stringify({code: code}) : JSON.stringify({code: ""});
                    }
                    return "null";
                })()"#,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await
        {
            Ok(result) => {
                // The inner IIFE returns either the JS string "null"
                // (literal, not the JSON value) or `JSON.stringify({code})`.
                // `to_rust_string_lossy` captures JS string contents
                // verbatim, with no enclosing quotes, so a direct trim +
                // literal "null" compare is correct — the trim_matches
                // used to live here was dead code operating on a value
                // that never has outer quotes.
                let trimmed = result.trim();
                if trimmed == "null" {
                    None
                } else {
                    Some(trimmed.to_string())
                }
            }
            Err(_) => None,
        };

        (constructor_icon, icon, settings_icon)
    }

    // ─── Expression handling methods ────────────────────────────────────

    /// Check if an expression is immutable (cacheable).
    pub async fn is_immutable_expression(
        &self,
        lang_address: &str,
        expression_address: &str,
    ) -> Result<bool, LanguageError> {
        if lang_address == "literal" {
            return Ok(true);
        }

        let escaped_addr =
            serde_json::to_string(expression_address).unwrap_or_else(|_| "\"\"".to_string());
        // Three hardening fixes in one script:
        //   1. `typeof === "function"` guard instead of a truthy check —
        //      a language that exports `isImmutableExpression` as a
        //      non-function truthy value (stub, object, constant) would
        //      otherwise TypeError deep in v8 on the call site.
        //   2. Wrap the awaited result in `JSON.stringify(...)` and parse
        //      it Rust-side as a bool. A bare `true`/`false` does
        //      round-trip through `to_rust_string_lossy`, but a language
        //      that returns a truthy non-bool (e.g. the string "yes")
        //      would silently be treated as false by a `== "true"`
        //      compare — the JSON parse rejects it loudly instead.
        //   3. Coerce any non-bool result to `false` in JS via `!!` so
        //      `JSON.stringify` always yields a valid boolean literal.
        let script = format!(
            r#"JSON.stringify(
                (typeof language.isImmutableExpression === "function")
                    ? !!(await language.isImmutableExpression({}))
                    : false
            )"#,
            escaped_addr
        );

        let result = self
            .call_language(
                lang_address,
                &script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;
        Ok(matches!(
            serde_json::from_str::<bool>(result.trim()),
            Ok(true)
        ))
    }

    /// Get an expression from a language. What the agent language returns for a DID is cached
    /// (`agent_profile_cache`: a profile 5 minutes, "none" 60 s, never an error); every other
    /// language is asked each time, save the immutable expressions it keeps in the database.
    pub async fn get_expression(
        &self,
        lang_address: &str,
        expression_address: &str,
    ) -> Result<Option<JsonValue>, LanguageError> {
        // Resolve alias forward (e.g. "did" → actual hash)
        let lang_address = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(lang_address)
                .cloned()
                .unwrap_or_else(|| lang_address.to_string())
        };
        let lang_address = lang_address.as_str();

        let expression = if !self.is_agent_language(lang_address).await {
            self.fetch_expression(lang_address, expression_address)
                .await?
        } else {
            let cached = self.agent_profiles.lock().unwrap().get(
                lang_address,
                expression_address,
                Instant::now(),
            );
            match cached {
                Some(expression) => expression,
                None => {
                    let generation = self.agent_profiles.lock().unwrap().generation();
                    let expression = self
                        .fetch_expression(lang_address, expression_address)
                        .await?;
                    self.agent_profiles.lock().unwrap().put(
                        lang_address,
                        expression_address,
                        expression.clone(),
                        Instant::now(),
                        generation,
                    );
                    expression
                }
            }
        };
        // Verified on every read, a cache hit too: the verdict depends on the time and on the
        // identity module, so the cache keeps none.
        let Some(mut expression) = expression else {
            return Ok(None);
        };
        let record_admitted = self.honours_record(lang_address).await;
        Self::verify_expression_proof(&mut expression, record_admitted).await;
        Ok(Some(expression))
    }

    /// Forgets the cached profile of `did` in the current agent language: a write that did not
    /// go through `expression_create` (an identity record put) changed it.
    pub(crate) async fn forget_agent_profile(&self, did: &str) {
        let agent_language = self.system_addresses.lock().await.agent_language.clone();
        if let Some(address) = agent_language {
            self.agent_profiles
                .lock()
                .unwrap()
                .invalidate(&address, did);
        }
    }

    /// The expression `lang_address` (resolved) holds at `expression_address`, as the language
    /// or the database returns it: no agent profile cache, no proof check.
    async fn fetch_expression(
        &self,
        lang_address: &str,
        expression_address: &str,
    ) -> Result<Option<JsonValue>, LanguageError> {
        // Handle literal language
        if lang_address == "literal" {
            return Ok(Some(literal_decode(expression_address)?));
        }

        // Check immutability for caching
        let immutable = self
            .is_immutable_expression(lang_address, expression_address)
            .await
            .unwrap_or(false);

        // Check cache for immutable expressions
        if immutable {
            let cached = crate::db_backend::db_backend()._get_expression(expression_address);
            if let Ok(Some(expr)) = cached {
                return Ok(Some(serde_json::to_value(&expr).unwrap_or(JsonValue::Null)));
            }
        }

        // Fetch from the language runtime
        let escaped_addr =
            serde_json::to_string(expression_address).unwrap_or_else(|_| "\"\"".to_string());
        // Guard the expressionGet existence — a pure link/telepresence
        // language (no expression-get export) would TypeError if we called
        // it unconditionally. Return null so the caller treats it as
        // "expression not available".
        let script = format!(
            r#"JSON.stringify(
                (typeof language.expressionGet === "function")
                    ? (await language.expressionGet({})) ?? null
                    : null
            )"#,
            escaped_addr
        );

        let result = self
            .call_language(
                lang_address,
                &script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;

        if result.trim() == "null" || result.trim() == "undefined" || result.is_empty() {
            return Ok(None);
        }

        let expr_json: JsonValue =
            serde_json::from_str(&result).map_err(|e| LanguageError::SerializationError {
                message: format!("Failed to parse expression: {}", e),
            })?;

        if expr_json.is_null() {
            return Ok(None);
        }

        // Cache immutable expressions
        if immutable {
            if let Ok(expr) =
                serde_json::from_value::<crate::types::Expression<JsonValue>>(expr_json.clone())
            {
                let _ = crate::db_backend::db_backend()._add_expression(expression_address, &expr);
            }
        }

        Ok(Some(expr_json))
    }

    /// Verify an expression's proof and set the `valid` field. A `did:scid` author counts only
    /// on a profile the agent language served with its `proof.record`: the record's key is
    /// checked at its anchor against the identity module's key-log cache. `record_admitted`:
    /// the expression came from the agent language, whose store admitted its `proof.record`
    /// (see [`Self::honours_record`]); otherwise a `did:scid` author is not valid.
    async fn verify_expression_proof(expr_json: &mut JsonValue, record_admitted: bool) {
        let service = crate::identity::service().ok();
        // A `did:key` signer a log lists is checked from the key map, which admits it only on
        // a recently confirmed head: refresh it first, as a link's signers are before a write.
        // The hold keeps the signer pending until the check below has judged it.
        let _signer = match (&service, did_key_signer(expr_json)) {
            (Some(service), Some(signer)) => Some(service.resolver.prepare(&[signer]).await),
            _ => None,
        };
        Self::verify_expression_proof_with(
            expr_json,
            service.as_deref().map(|s| s.cache.as_ref()),
            service.as_deref().map(|s| s.backend.as_ref()),
            record_admitted,
        )
        .await
    }

    /// Whether a `proof.record` counts on an expression `lang_address` (a resolved address)
    /// served: only the agent language's. The store refuses an agent record anchored before a
    /// revocation of its key, so a record the agent language serves was admitted; anyone else
    /// can wrap a fresh signature by a revoked key in a record naming an earlier anchor.
    async fn honours_record(&self, lang_address: &str) -> bool {
        self.is_agent_language(lang_address).await
    }

    /// Whether `lang_address` (a resolved address) is the current agent language.
    async fn is_agent_language(&self, lang_address: &str) -> bool {
        self.system_addresses.lock().await.agent_language.as_deref() == Some(lang_address)
    }

    /// [`Self::verify_expression_proof`] with the key-log cache `cache` (`None`: no identity
    /// module, so no `did:scid` author verifies).
    async fn verify_expression_proof_with(
        expr_json: &mut JsonValue,
        cache: Option<&crate::identity::cache::KelCache>,
        backend: Option<&dyn crate::identity::backend::IdentityBackend>,
        record_admitted: bool,
    ) {
        match serde_json::from_value::<crate::types::Expression<JsonValue>>(expr_json.clone()) {
            Ok(mut expr) => {
                // Sort the data keys to match the canonical order used during signing.
                // This is necessary because `preserve_order` is enabled for serde_json,
                // so deserialized key order depends on source (e.g. Holochain struct field order)
                // while signing always uses alphabetically sorted keys.
                expr.data = crate::js_core::utils::sort_json_value(&expr.data);
                let verdict = if expr.author.starts_with(ad4m_identity_core::DID_PREFIX) {
                    // A did:scid author is the person, never a signer: only the agent
                    // language's profile names one, with the agent record it came in (the
                    // language adds it as `proof.record`; the typed expression does not carry
                    // it). Any other did:scid-authored expression is not valid.
                    let record = expr_json
                        .get("proof")
                        .and_then(|proof| proof.get("record"))
                        .filter(|record| record_admitted && !record.is_null());
                    match (cache, record) {
                        (Some(cache), Some(record)) => {
                            crate::identity::verify_expression(cache, backend, &expr, record).await
                        }
                        _ => Ok(false),
                    }
                } else {
                    crate::agent::signatures::verify(&expr)
                };
                match verdict {
                    Ok(valid) => {
                        // Happy-path verification runs on every get_expression
                        // call, so logging at WARN flooded production logs with
                        // one entry per expression read. Route success through
                        // debug and only escalate on actual invalid signatures.
                        if valid {
                            log::debug!(
                                "verify_expression_proof: author={}, valid=true",
                                expr.author
                            );
                        } else {
                            log::warn!(
                                "verify_expression_proof: INVALID signature for author={}, sig={}",
                                expr.author,
                                expr.proof.signature.chars().take(20).collect::<String>()
                            );
                        }
                        if let Some(proof) = expr_json.get_mut("proof") {
                            proof["valid"] = JsonValue::Bool(valid);
                            proof["invalid"] = JsonValue::Bool(!valid);
                        }
                    }
                    Err(e) => {
                        log::warn!(
                            "verify_expression_proof: verification error for author={}: {}",
                            expr.author,
                            e
                        );
                        if let Some(proof) = expr_json.get_mut("proof") {
                            proof["valid"] = JsonValue::Bool(false);
                            proof["invalid"] = JsonValue::Bool(true);
                        }
                    }
                }
            }
            Err(e) => {
                log::warn!(
                    "verify_expression_proof: failed to parse expression: {}. Keys: {:?}",
                    e,
                    expr_json.as_object().map(|o| o.keys().collect::<Vec<_>>())
                );
                // If we can't parse the expression, still try to set valid based on existing proof
                if let Some(proof) = expr_json.get_mut("proof") {
                    proof["valid"] = JsonValue::Bool(false);
                    proof["invalid"] = JsonValue::Bool(true);
                }
            }
        }
    }

    /// Create an expression in a language.
    pub async fn expression_create(
        &self,
        lang_address: &str,
        content: JsonValue,
        agent_context: &AgentContext,
    ) -> Result<String, LanguageError> {
        // Handle literal language — create a signed expression envelope so
        // provenance (author, timestamp, proof) is embedded in the URL.
        if lang_address == "literal" {
            return literal_create_signed_expression(content, agent_context);
        }

        // Resolve aliases in both directions:
        // 1. Forward: if lang_address is an alias name (e.g. "did"), resolve to hash
        // 2. Reverse: if lang_address is a hash, find the alias name for URL scheme
        let (resolved_address, alias_name) = {
            let aliases = self.language_aliases.lock().await;
            // Forward: alias → hash
            if let Some(target) = aliases.get(lang_address) {
                (target.clone(), Some(lang_address.to_string()))
            } else {
                // Reverse: hash → alias
                let mut alias = None;
                for (a, t) in aliases.iter() {
                    if t == lang_address {
                        alias = Some(a.clone());
                        break;
                    }
                }
                (lang_address.to_string(), alias)
            }
        };
        let effective_lang_address = alias_name.unwrap_or_else(|| resolved_address.clone());

        let content_json =
            serde_json::to_string(&content).map_err(|e| LanguageError::SerializationError {
                message: format!("Failed to serialize content: {}", e),
            })?;

        // Spec §5 makes every expression sub-capability optional, so a
        // language can legitimately expose `expressionGet` (read) without
        // `expressionCreate` / `expressionAddressOf` (write). Without the
        // guard, any expression_create against a read-only language
        // would TypeError on `undefined is not a function` instead of
        // surfacing a catchable "language is read-only" error.
        let script = format!(
            r#"JSON.stringify(await (async () => {{
                let addr;
                if (typeof language.expressionCreate === "function") {{
                    addr = await language.expressionCreate({});
                }} else if (typeof language.expressionAddressOf === "function") {{
                    addr = await language.expressionAddressOf({});
                }} else {{
                    throw new Error("Language does not implement expression writes (no expressionCreate / expressionAddressOf)");
                }}
                if (addr === undefined || addr === null || typeof addr !== "string") {{
                    throw new Error(
                        "expressionCreate returned a non-string address: " +
                        (addr === undefined ? "undefined" : JSON.stringify(addr))
                    );
                }}
                return addr;
            }})())"#,
            content_json, content_json
        );

        let result = self
            .execute_on_language_with_context(&resolved_address, &script, agent_context)
            .await;

        // A write to the agent language changes what its readers get for the author: forget the
        // author's cached profile (the agent's DID and the DID the content names, which differ
        // when an agent publishes the profile of the person it speaks for), whether or not the
        // call reported success: a call that timed out may have been applied.
        if self.is_agent_language(&resolved_address).await {
            let mut dids: Vec<String> = did_for_context(agent_context).ok().into_iter().collect();
            dids.extend(
                content
                    .get("did")
                    .and_then(JsonValue::as_str)
                    .map(str::to_string),
            );
            let mut cache = self.agent_profiles.lock().unwrap();
            for did in &dids {
                cache.invalidate(&resolved_address, did);
            }
        }
        let result = result?;

        // The dispatcher returns `JSON.stringify(<string>)`, which is the
        // quoted string literal. Parse it as a JSON string so we get the
        // unquoted value back — trim_matches('"') used to work for simple
        // ASCII addresses but would mangle any address containing
        // embedded quotes, backslashes, or non-ASCII, all of which the
        // "did:…" scheme happily allows.
        let expression_address: String =
            serde_json::from_str(result.trim()).map_err(|e| LanguageError::SerializationError {
                message: format!(
                    "expressionCreate dispatcher returned a non-string result: {} ({:?})",
                    e, result
                ),
            })?;

        // Special case: for the "did" scheme, the expression address IS the full URL
        // (e.g. "did:key:z6Mk..."), so don't prefix with "did://"
        if effective_lang_address == "did" {
            Ok(expression_address)
        } else {
            Ok(format!(
                "{}://{}",
                effective_lang_address, expression_address
            ))
        }
    }

    /// Get expression interactions for a URL.
    pub async fn expression_interactions(
        &self,
        url: &str,
    ) -> Result<Vec<InteractionMeta>, LanguageError> {
        let (lang_address, expression_address) = Self::parse_expr_url(url)?;

        // Resolve alias forward (e.g. "did" → actual hash)
        let lang_address = {
            let aliases = self.language_aliases.lock().await;
            aliases.get(&lang_address).cloned().unwrap_or(lang_address)
        };

        let escaped_addr =
            serde_json::to_string(&expression_address).unwrap_or_else(|_| "\"\"".to_string());
        // `interactions` is optional in the flat Language interface
        // (spec §5.7) — both JS and Rust ALDK languages may omit it. The
        // dispatcher must not crash when it is absent; return an empty
        // list instead so API callers see "no interactions" rather
        // than an opaque TypeError from deep inside the v8 isolate.
        // Tolerate three degenerate but realistic interactions() shapes:
        //   * absent (handled by the typeof guard)
        //   * returns null/undefined — a buggy author ships a stub that
        //     forgets to return [], and we'd crash the whole isolate on
        //     `null.map`
        //   * returns a Promise — the spec is sync, but JS authors who
        //     reflexively mark everything `async` would produce a Promise
        //     here; `Promise.prototype.map` is undefined → TypeError.
        // Normalize all three into an empty array before mapping.
        let script = format!(
            r#"JSON.stringify(
                await (async () => {{
                    const raw = typeof language.interactions === "function"
                        ? language.interactions({})
                        : [];
                    const list = await Promise.resolve(raw);
                    if (!Array.isArray(list)) return [];
                    return list.map(ic => ({{
                        label: ic.label, name: ic.name, parameters: ic.parameters
                    }}));
                }})()
            )"#,
            escaped_addr
        );

        let result = self
            .call_language(
                &lang_address,
                &script,
                AgentContext::main_agent(),
                CallKind::Concurrent,
            )
            .await?;

        serde_json::from_str(&result).map_err(|e| LanguageError::SerializationError {
            message: format!("Failed to parse interactions: {}", e),
        })
    }

    /// Execute an interaction on an expression, as `agent` (the caller): the language runs it
    /// for that agent, so its `agentDid()` and its Holochain calls are the caller's (#1775).
    pub async fn expression_interact(
        &self,
        url: &str,
        call: &InteractionCall,
        agent: &AgentContext,
    ) -> Result<Option<String>, LanguageError> {
        let (lang_address, expression_address) = Self::parse_expr_url(url)?;

        // Resolve alias forward (e.g. "did" → actual hash)
        let lang_address = {
            let aliases = self.language_aliases.lock().await;
            aliases.get(&lang_address).cloned().unwrap_or(lang_address)
        };

        let escaped_addr =
            serde_json::to_string(&expression_address).unwrap_or_else(|_| "\"\"".to_string());
        let escaped_name = serde_json::to_string(&call.name).unwrap_or_else(|_| "\"\"".to_string());

        // `parameters_stringified` crosses the REST boundary as a raw
        // string and is interpolated into a JS script below. Previously
        // the field was trusted as "a JS argument expression" and spliced
        // in unchecked, which was a script-injection vector: a caller
        // could submit `"); await evil(); ("` to break out of the call
        // context and run arbitrary JS inside the language isolate.
        //
        // Restrict the accepted shape to "valid JSON value" before
        // interpolation. JSON is a strict subset of JS expressions, so
        // any string that parses cleanly as JSON is safe to splice into
        // a JS expression position, and a rejection error here gives the
        // REST caller a clear signal that the shape is wrong.
        //
        // The canonical shape is a single JSON object/array that the
        // language's execute/expressionInteract receives as its sole
        // argument — matching how JS/Rust ALDK authors already build
        // the field today.
        let validated_params: String = {
            let trimmed = call.parameters_stringified.trim();
            if trimmed.is_empty() {
                // Empty string → pass `undefined` so the callee still
                // receives an explicit single argument slot.
                "undefined".to_string()
            } else {
                match serde_json::from_str::<JsonValue>(trimmed) {
                    Ok(v) => serde_json::to_string(&v).unwrap_or_else(|_| "null".to_string()),
                    Err(e) => {
                        return Err(LanguageError::SerializationError {
                            message: format!(
                                "interaction parameters_stringified must be a JSON value: {}",
                                e
                            ),
                        });
                    }
                }
            }
        };
        // Two execution paths, in priority order:
        //   1. JS-authored languages may attach a callable `execute`
        //      directly on the interaction object returned from
        //      interactions() — invoke it.
        //   2. Rust ALDK languages cannot do that (interactions cross
        //      the wasm-bindgen boundary as plain JSON). They expose a
        //      top-level `expressionInteract(addr, name, params)`
        //      export instead — fall back to it.
        // The runtime first verifies the interaction *name* exists in
        // the descriptor list either way, so unknown names still error.
        let script = format!(
            r#"JSON.stringify(
                (await (async () => {{
                    const raw = typeof language.interactions === "function"
                        ? language.interactions({})
                        : [];
                    const list = Array.isArray(await Promise.resolve(raw))
                        ? await Promise.resolve(raw)
                        : [];
                    const interaction = list.find(i => i.name === {});
                    if (!interaction) throw new Error("No interaction named " + {});
                    if (typeof interaction.execute === "function") {{
                        return await interaction.execute({});
                    }}
                    if (typeof language.expressionInteract === "function") {{
                        return await language.expressionInteract({}, {}, {});
                    }}
                    throw new Error(
                        "Interaction " + {} + " is not executable: " +
                        "the language exposes neither interaction.execute() nor a top-level expressionInteract() export"
                    );
                }})()) ?? null
            )"#,
            escaped_addr,
            escaped_name,
            escaped_name,
            validated_params,
            escaped_addr,
            escaped_name,
            validated_params,
            escaped_name,
        );

        let result = self
            .call_language(&lang_address, &script, agent.clone(), CallKind::Ordered)
            .await?;

        let trimmed = result.trim();
        if trimmed == "null" || trimmed == "undefined" {
            Ok(None)
        } else {
            // The result is JSON-encoded (via JSON.stringify). If it's a JSON string,
            // unwrap the outer quotes so the REST layer returns the raw value.
            if let Ok(serde_json::Value::String(s)) =
                serde_json::from_str::<serde_json::Value>(trimmed)
            {
                Ok(Some(s))
            } else {
                Ok(Some(trimmed.to_string()))
            }
        }
    }

    // ─── Mount ──────────────────────────────────────────────────────────

    /// Run one of the mount exports on a language after checking it can be
    /// mounted at all: a mountable language exports `mountShapes` and
    /// `mountSnapshot` together, so the guard tests for both whichever one is
    /// being called. Returns the export's JSON-serialised result.
    async fn call_mount_export(
        &self,
        lang_address: &str,
        export: &str,
        agent: &AgentContext,
    ) -> Result<String, LanguageError> {
        // Resolve alias forward (e.g. "did" → actual hash), like
        // expression_interactions does.
        let lang_address = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(lang_address)
                .cloned()
                .unwrap_or_else(|| lang_address.to_string())
        };

        let script = format!(
            r#"JSON.stringify(await (async () => {{
                if (typeof language.mountShapes !== "function" || typeof language.mountSnapshot !== "function")
                    throw new Error("language cannot be mounted: it must export mountShapes and mountSnapshot");
                return await Promise.resolve(language.{export}());
            }})())"#
        );

        self.call_language(&lang_address, &script, agent.clone(), CallKind::Ordered)
            .await
    }

    /// The SHACL shapes a mountable language wants installed into the
    /// perspective (`mountShapes()`), with the language's format version.
    /// Runs as `agent`: a mount reads the language as its perspective's owner.
    pub async fn mount_shapes(
        &self,
        lang_address: &str,
        agent: &AgentContext,
    ) -> Result<MountShapes, LanguageError> {
        let result = self
            .call_mount_export(lang_address, "mountShapes", agent)
            .await?;
        serde_json::from_str(&result).map_err(|e| LanguageError::SerializationError {
            message: format!("mountShapes returned an invalid value: {e}"),
        })
    }

    /// Every record a mountable language wants shown in the perspective
    /// (`mountSnapshot()`): class name, address and data per record.
    /// Runs as `agent`: a mount reads the language as its perspective's owner, so
    /// each owner mirrors the records its own cell sees.
    pub async fn mount_snapshot(
        &self,
        lang_address: &str,
        agent: &AgentContext,
    ) -> Result<MountSnapshot, LanguageError> {
        #[cfg(test)]
        crate::perspectives::perspective_instance::mount_gates::pause(
            lang_address,
            crate::perspectives::perspective_instance::mount_gates::MountPoint::SnapshotReading,
        )
        .await;
        let result = self
            .call_mount_export(lang_address, "mountSnapshot", agent)
            .await?;
        serde_json::from_str(&result).map_err(|e| LanguageError::SerializationError {
            message: format!("mountSnapshot returned an invalid value: {e}"),
        })
    }

    // ─── Reload language ────────────────────────────────────────────────

    /// Reload a language: unload and re-load from disk.
    pub async fn reload_language(&self, address: &str) -> Result<(), LanguageError> {
        // Resolve system aliases so reload works whether the caller
        // passes the real hash or an alias like "did" / "perspective".
        // unload_language / load_language both key by raw address,
        // so an unresolved alias would silently no-op the unload and
        // then fail to find bundle.js on the load side.
        let resolved = {
            let aliases = self.language_aliases.lock().await;
            aliases
                .get(address)
                .cloned()
                .unwrap_or_else(|| address.to_string())
        };
        let is_system = {
            let sys = self.system_addresses.lock().await;
            sys.system_language_set.contains(&resolved)
        };
        self.unload_language(&resolved).await?;

        let bundle_path = languages_directory().join(&resolved).join("bundle.js");
        if bundle_path.exists() {
            self.load_language(bundle_path, is_system).await?;
        }

        Ok(())
    }
}

#[cfg(test)]
mod template_tests {
    use super::*;
    use serde_json::json;

    /// The temp dir a DNA templating call works in goes on every exit, not only on
    /// success: here the happ does not decode, before the conductor is needed.
    #[tokio::test]
    async fn a_failed_dna_template_leaves_no_temp_dir() {
        let source_hash = format!("QmTemplateCleanup{}", uuid::Uuid::new_v4().simple());
        let lines = make_source(&[r#"var happ = "not base64!";"#]);

        let result = LanguageController::new()
            .read_and_template_holochain_dna(&lines, &serde_json::Map::new(), &source_hash)
            .await;

        assert!(
            matches!(result, Err(LanguageError::InvalidBundle { .. })),
            "{:?}",
            result
        );
        let left: Vec<_> = fs::read_dir(std::env::temp_dir())
            .unwrap()
            .filter_map(|entry| entry.ok())
            .filter(|entry| {
                entry
                    .file_name()
                    .to_string_lossy()
                    .starts_with(&source_hash)
            })
            .map(|entry| entry.path())
            .collect();
        assert!(left.is_empty(), "left behind: {:?}", left);
    }

    fn make_source(lines: &[&str]) -> Vec<String> {
        lines.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn replaces_marked_const_variable() {
        let mut lines = make_source(&[
            "// preamble",
            "//!@ad4m-template-variable",
            r#"const SERVER_URL = "placeholder";"#,
            "// rest of code",
        ]);
        let mut data = serde_json::Map::new();
        data.insert("SERVER_URL".into(), json!("https://link.ad4m.dev"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(lines[2], r#"const SERVER_URL = "https://link.ad4m.dev""#);
    }

    #[test]
    fn a_marked_variable_left_at_its_placeholder_is_reported() {
        // A client that names the room ROOM_ID (WE builds before the language
        // renamed it UID) leaves UID at its placeholder: the language would
        // publish, run inert and never create a room.
        let mut lines = make_source(&[
            "//!@ad4m-template-variable",
            r#"const SERVER_URL = "https://link.ad4m.dev";"#,
            "//!@ad4m-template-variable",
            r#"const UID = "<to-be-filled>";"#,
        ]);
        let mut data = serde_json::Map::new();
        data.insert("ROOM_ID".into(), json!("abc-123"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(
            LanguageController::unfilled_template_variables(&lines),
            vec!["UID".to_string()]
        );

        let mut filled = make_source(&[
            "//!@ad4m-template-variable",
            r#"const UID = "<to-be-filled>";"#,
        ]);
        let mut data = serde_json::Map::new();
        data.insert("UID".into(), json!("abc-123"));
        LanguageController::apply_template_data(&mut filled, &data);
        assert!(LanguageController::unfilled_template_variables(&filled).is_empty());
    }

    #[test]
    fn preserves_variable_when_key_absent_from_map() {
        let mut lines = make_source(&[
            "//!@ad4m-template-variable",
            r#"const SERVER_URL = "https://link.ad4m.dev";"#,
            "//!@ad4m-template-variable",
            r#"const UID = "<to-be-filled>";"#,
        ]);
        let mut data = serde_json::Map::new();
        data.insert("UID".into(), json!("abc-123"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(
            lines[1], r#"const SERVER_URL = "https://link.ad4m.dev";"#,
            "SERVER_URL must stay at its bundle default when not in the template map"
        );
        assert_eq!(lines[3], r#"const UID = "abc-123""#);
    }

    #[test]
    fn handles_let_declaration() {
        let mut lines = make_source(&["//!@ad4m-template-variable", r#"let uid = "";"#]);
        let mut data = serde_json::Map::new();
        data.insert("uid".into(), json!("some-uid"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(lines[1], r#"let uid = "some-uid""#);
    }

    #[test]
    fn handles_var_declaration() {
        let mut lines = make_source(&["//!@ad4m-template-variable", r#"var uid = "";"#]);
        let mut data = serde_json::Map::new();
        data.insert("uid".into(), json!("some-uid"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(lines[1], r#"var uid = "some-uid""#);
    }

    #[test]
    fn multiple_variables_selective_replacement() {
        let mut lines = make_source(&[
            "//!@ad4m-template-variable",
            r#"const SERVER_URL = "https://default.example";"#,
            "//!@ad4m-template-variable",
            r#"const UID = "<to-be-filled>";"#,
            "//!@ad4m-template-variable",
            r#"const DESCRIPTION = "default desc";"#,
        ]);
        let mut data = serde_json::Map::new();
        data.insert("UID".into(), json!("my-uid"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(
            lines[1], r#"const SERVER_URL = "https://default.example";"#,
            "SERVER_URL untouched"
        );
        assert_eq!(lines[3], r#"const UID = "my-uid""#, "UID replaced");
        assert_eq!(
            lines[5], r#"const DESCRIPTION = "default desc";"#,
            "DESCRIPTION untouched"
        );
    }

    #[test]
    fn no_marker_means_no_replacement() {
        let mut lines = make_source(&[
            r#"const SERVER_URL = "https://default.example";"#,
            r#"const UID = "<to-be-filled>";"#,
        ]);
        let mut data = serde_json::Map::new();
        data.insert("SERVER_URL".into(), json!("https://override.example"));
        data.insert("UID".into(), json!("override-uid"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(
            lines[0], r#"const SERVER_URL = "https://default.example";"#,
            "without marker, even a matching key must not replace"
        );
        assert_eq!(lines[1], r#"const UID = "<to-be-filled>";"#);
    }

    #[test]
    fn empty_template_map_changes_nothing() {
        let original = vec![
            "//!@ad4m-template-variable".to_string(),
            r#"const UID = "<to-be-filled>";"#.to_string(),
        ];
        let mut lines = original.clone();
        let data = serde_json::Map::new();
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(lines, original);
    }

    #[test]
    fn json_escapes_special_characters() {
        let mut lines = make_source(&["//!@ad4m-template-variable", r#"const NAME = "";"#]);
        let mut data = serde_json::Map::new();
        data.insert(
            "NAME".into(),
            json!("value with \"quotes\" and \\backslash"),
        );
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(
            lines[1], r#"const NAME = "value with \"quotes\" and \\backslash""#,
            "special chars must get JSON-escaped so the bundle parses as valid JS"
        );
    }

    #[test]
    fn sll_fallback_scenario() {
        let mut lines = make_source(&[
            "//!@ad4m-template-variable",
            r#"const SERVER_URL = "https://link.ad4m.dev";"#,
            "//!@ad4m-template-variable",
            r#"const UID = "<to-be-filled>";"#,
        ]);
        let mut data = serde_json::Map::new();
        data.insert("UID".into(), json!("unique-id-123"));
        data.insert("name".into(), json!("My Neighbourhood"));
        LanguageController::apply_template_data(&mut lines, &data);
        assert_eq!(
            lines[1], r#"const SERVER_URL = "https://link.ad4m.dev";"#,
            "SERVER_URL stays at default when MCP clone only provides uid+name"
        );
        assert_eq!(
            lines[3], r#"const UID = "unique-id-123""#,
            "UID gets replaced"
        );
    }
}

#[cfg(test)]
mod capability_routing_tests {
    use super::capability::Capability;
    use super::*;

    async fn controller_with_agent_language(agent: Option<&str>) -> LanguageController {
        let controller = LanguageController::new();
        controller.system_addresses.lock().await.agent_language = agent.map(str::to_string);
        controller
    }

    #[tokio::test]
    async fn identity_and_token_calls_resolve_only_to_the_agent_language() {
        let controller = controller_with_agent_language(Some("QmAgent")).await;
        for cap in [
            Capability::IdentityLog,
            Capability::IdentityClaimOffer,
            Capability::TokenSend,
        ] {
            let language = controller
                .language_for_capability("QmAgent", cap)
                .await
                .unwrap();
            assert_eq!(language.address(), "QmAgent");
            assert_eq!(
                controller.agent_language_for(cap).await.unwrap().address(),
                "QmAgent"
            );
            match controller
                .language_for_capability("QmLinkLanguage", cap)
                .await
            {
                Err(LanguageError::NotAgentLanguage {
                    address,
                    capability,
                }) => {
                    assert_eq!(address, "QmLinkLanguage");
                    assert_eq!(capability, cap.wire_name());
                }
                Err(other) => panic!("unexpected error {other}"),
                Ok(_) => panic!("{} resolved to a link language", cap.wire_name()),
            }
        }
        let link = controller
            .language_for_capability("QmLinkLanguage", Capability::PerspectiveCommit)
            .await
            .unwrap();
        assert_eq!(link.address(), "QmLinkLanguage");
    }

    #[tokio::test]
    async fn identity_calls_fail_before_the_agent_language_is_known() {
        let controller = controller_with_agent_language(None).await;
        assert!(matches!(
            controller
                .agent_language_for(Capability::IdentityHead)
                .await,
            Err(LanguageError::NotFound { .. })
        ));
        assert!(matches!(
            controller
                .language_for_capability("QmAgent", Capability::IdentityHead)
                .await,
            Err(LanguageError::NotAgentLanguage { .. })
        ));
    }
}

/// The agent language's profile expressions on the executor's read path: every expression a
/// language answers goes through `verify_expression_proof`, so the profile `expressionGet`
/// answers has to carry the agent's own AD4M signature of that expression: for a `did:scid`
/// person, a device key's signature, checked against the person's log in the key-log cache.
#[cfg(test)]
mod agent_language_profile_tests {
    use super::*;
    use crate::identity::cache::tests::{accept_signed, in_memory, trusting, TestLog};
    use crate::identity::cache::KelCache;
    use ad4m_identity_core::build::{add_unsigned, cosign, Signer};
    use ad4m_identity_core::{DeviceKey, KeyLife};
    use ed25519_dalek::SigningKey;

    const VALID: (JsonValue, JsonValue) = (JsonValue::Bool(true), JsonValue::Bool(false));
    const INVALID: (JsonValue, JsonValue) = (JsonValue::Bool(false), JsonValue::Bool(true));

    /// A `did:key`-signed expression whose signature holds names its signer (with its anchor)
    /// for the key map to be filled before the check. One whose signature does not hold, one
    /// that does not parse, and a `did:scid` one (checked through its record) name none.
    #[test]
    fn a_did_key_expression_names_its_signer_for_a_refresh_only_when_signed() {
        let signed: JsonValue = serde_json::from_str(PROFILE_FIXTURE).unwrap();
        assert_eq!(
            did_key_signer(&signed),
            Some((signed["author"].as_str().unwrap().to_string(), None))
        );
        let mut forged = signed.clone();
        forged["proof"]["signature"] = JsonValue::from(hex::encode([7u8; 64]));
        assert_eq!(did_key_signer(&forged), None);
        let by_key = serde_json::json!({
            "author": "did:key:z6MkA",
            "proof": { "signature": "00", "key": "did:key:z6MkA", "anchor": 3 }
        });
        assert_eq!(
            did_key_signer(&by_key),
            None,
            "no timestamp, no data: no expression"
        );
        let person = serde_json::json!({ "author": "did:scid:coasys:1:Qm", "proof": {} });
        assert_eq!(did_key_signer(&person), None);
    }

    /// Reading an expression must not cost the key index a lookup unless the expression's
    /// signature holds: an unsigned or badly signed expression by a fresh `did:key` author is
    /// `invalid` whatever any log says, and every read of it (literal, cache, language) would
    /// otherwise ask the index about a key nobody vouched for.
    #[tokio::test]
    async fn an_unsigned_expression_costs_the_key_index_nothing() {
        use crate::identity::cache::tests::{trusting, FakeStore};
        use crate::identity::resolver::Resolver;
        use std::sync::atomic::Ordering;
        use std::sync::Arc;
        let store = Arc::new(FakeStore::new(vec![]));
        let backend: Arc<dyn crate::identity::backend::IdentityBackend> = store.clone();
        let resolver = Resolver::new(Arc::new(trusting()), backend, None, false);
        let resolver = &resolver;
        let prepare = |expr: &JsonValue| {
            let signers: Vec<(String, Option<u64>)> = did_key_signer(expr).into_iter().collect();
            async move {
                let _signers = resolver.prepare(&signers).await;
            }
        };

        let fresh = crate::agent::signatures::TestSigner::generate();
        let unsigned = serde_json::json!({
            "author": fresh.did,
            "timestamp": "2027-01-15T08:00:00.000Z",
            "data": { "note": "hi" },
            "proof": { "key": format!("{}#k", fresh.did), "signature": "" }
        });
        prepare(&unsigned).await;
        let mut garbage = unsigned.clone();
        garbage["proof"]["signature"] = JsonValue::from(hex::encode([7u8; 64]));
        prepare(&garbage).await;
        let mut anchored = garbage.clone();
        anchored["proof"]["anchor"] = JsonValue::from(0);
        prepare(&anchored).await;
        assert_eq!(
            store.key_owner_calls.load(Ordering::SeqCst),
            0,
            "no signature held, so the key index was not asked"
        );

        // A signed one is prepared: one lookup for its author.
        let signed: JsonValue = serde_json::from_str(PROFILE_FIXTURE).unwrap();
        prepare(&signed).await;
        assert_eq!(store.key_owner_calls.load(Ordering::SeqCst), 1);
    }

    /// A failed load of the system languages does not settle them: the identity backend then
    /// answers `Unavailable` for a missing agent language, not `NotServed`, so no unknown
    /// `did:key` gets a "no log" answer from an executor whose bootstrap failed. A retry that
    /// succeeds settles them.
    #[tokio::test]
    async fn a_failed_system_language_load_does_not_settle() {
        let controller = LanguageController::new();
        controller
            .note_settled(&Err(LanguageError::NotFound {
                address: "language_language".into(),
            }))
            .await;
        assert!(!controller.system_addresses.lock().await.settled);
        controller.note_settled(&Ok(())).await;
        assert!(controller.system_addresses.lock().await.settled);
    }

    /// A `did:scid` person's profile as its agent record stores it: the Agent as an AD4M
    /// expression authored by `author`, signed by the device key `signer` the way
    /// `create_signed_expression` signs, `proof.key` the signer's `did:key`.
    fn scid_profile(author: &str, signer: &SigningKey) -> JsonValue {
        crate::identity::resolver::test_profiles::signed_profile(author, signer)
    }

    /// A profile authored by `author`, signed by `signer`, as the agent language answers it:
    /// with its agent record as `proof.record`, anchored at the head of `log`.
    fn answered(log: &TestLog, author: &str, signer: &SigningKey) -> JsonValue {
        let anchor = log.events.len() as u64 - 1;
        let profile = scid_profile(author, signer);
        crate::identity::resolver::test_profiles::with_record(&profile, signer, 1, anchor)
    }

    /// Adds a bot key to `log`, signed by its master; its secret.
    fn add_bot(log: &mut TestLog, seed: u8) -> SigningKey {
        let bot = SigningKey::from_bytes(&[seed; 32]);
        let chain = log.chain();
        let device = DeviceKey {
            id: chain.state().next_device_id(),
            sign: bot.key(),
            enc: ad4m_identity_core::encode_x25519_multikey(&[seed; 32]),
            life: KeyLife::Bot,
        };
        let mut event = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
        cosign(&mut event, "m0", &log.master).unwrap();
        log.events.push(event);
        bot
    }

    /// A cache holding `logs`, each under a head the configured store signed.
    async fn cache_of(logs: &[&TestLog]) -> KelCache {
        let cache = trusting();
        for log in logs {
            accept_signed(&cache, &log.events).await;
        }
        cache
    }

    fn did_of(log: &TestLog) -> String {
        ad4m_identity_core::did_of(&log.scid())
    }

    #[tokio::test]
    async fn a_did_scid_profile_signed_by_a_valid_device_key_of_its_log_verifies() {
        use crate::identity::resolver::test_profiles::with_record;
        let log = TestLog::new(31);
        let cache = cache_of(&[&log]).await;
        let profile = scid_profile(&did_of(&log), &log.device);
        let answered = with_record(&profile, &log.device, 1, 0);
        assert_eq!(verdict_with(answered.clone(), Some(&cache)).await, VALID);

        // The same profile without its record: a did:scid author counts only through one.
        assert_eq!(verdict_with(profile.clone(), Some(&cache)).await, INVALID);

        let mut changed = answered.clone();
        changed["data"]["directMessageLanguage"] = JsonValue::from("lang://other");
        assert_eq!(verdict_with(changed, Some(&cache)).await, INVALID);

        // proof.key must name the bare did:key of the listed key (the record covers it).
        let mut fragment = profile.clone();
        let key = profile["proof"]["key"].as_str().unwrap();
        fragment["proof"]["key"] = JsonValue::from(format!("{key}#{}", &key["did:key:".len()..]));
        let fragment = with_record(&fragment, &log.device, 1, 0);
        assert_eq!(verdict_with(fragment, Some(&cache)).await, INVALID);

        // Without the identity module no did:scid author verifies.
        assert_eq!(verdict(answered).await, INVALID);
    }

    /// The warning for an invalid signature shows a prefix of `proof.signature`. A `did:scid`
    /// author reaches it before the signature is hex-decoded (no identity module, a `proof.key`
    /// that is no device key), so the prefix is cut by characters, not bytes: a peer's
    /// non-ASCII signature reads invalid instead of panicking the read.
    #[tokio::test]
    async fn a_did_scid_expression_with_a_non_ascii_signature_reads_invalid_without_a_panic() {
        // A running executor logs warnings; with no logger, `log::warn!` never builds its
        // arguments, and the prefix is cut only when they are.
        let level = log::max_level();
        log::set_max_level(log::LevelFilter::Warn);
        let log = TestLog::new(38);
        let mut profile = scid_profile(&did_of(&log), &log.device);
        profile["proof"]["signature"] =
            JsonValue::from(format!("{}\u{e9}\u{2026}", "a".repeat(19)));
        let without_module = verdict(profile.clone()).await;
        let cache = cache_of(&[&log]).await;
        let with_module = verdict_with(profile, Some(&cache)).await;
        log::set_max_level(level);
        assert_eq!(without_module, INVALID);
        assert_eq!(with_module, INVALID);
    }

    #[tokio::test]
    async fn a_did_scid_profile_verifies_once_its_log_is_fetched_from_the_store() {
        let log = TestLog::new(36);
        let store = crate::identity::cache::tests::FakeStore::new(log.events.clone());
        let cache = in_memory(vec![store.key.multikey()]);
        let profile = answered(&log, &did_of(&log), &log.device);

        // The cache alone does not know the author.
        assert_eq!(verdict_with(profile.clone(), Some(&cache)).await, INVALID);

        // With the store behind it, a miss fetches the author's log once, then verifies.
        let mut expression = profile;
        LanguageController::verify_expression_proof_with(
            &mut expression,
            Some(&cache),
            Some(&store),
            true,
        )
        .await;
        assert_eq!(
            (
                expression["proof"]["valid"].clone(),
                expression["proof"]["invalid"].clone()
            ),
            VALID
        );
        assert_eq!(store.log_calls.load(std::sync::atomic::Ordering::SeqCst), 1);
    }

    #[tokio::test]
    async fn revoked_bot_or_foreign_keys_and_unknown_logs_do_not_verify_a_did_scid_profile() {
        let mut revoked = TestLog::new(32);
        revoked.revoke_d1();
        let mut with_bot = TestLog::new(33);
        let bot = add_bot(&mut with_bot, 77);
        let other = TestLog::new(34);
        let unknown = TestLog::new(35);
        let cache = cache_of(&[&revoked, &with_bot, &other]).await;

        // Each record is anchored at its log's head.
        let by_revoked = answered(&revoked, &did_of(&revoked), &revoked.device);
        assert_eq!(verdict_with(by_revoked, Some(&cache)).await, INVALID);

        // The log's standing device key still verifies; its bot key does not.
        let by_device = answered(&with_bot, &did_of(&with_bot), &with_bot.device);
        assert_eq!(verdict_with(by_device, Some(&cache)).await, VALID);
        let by_bot = answered(&with_bot, &did_of(&with_bot), &bot);
        assert_eq!(verdict_with(by_bot, Some(&cache)).await, INVALID);

        // A valid key of another log, signing as this person.
        let by_foreign = answered(&with_bot, &did_of(&with_bot), &other.device);
        assert_eq!(verdict_with(by_foreign, Some(&cache)).await, INVALID);

        // An author whose log the cache does not hold.
        let by_unknown = answered(&unknown, &did_of(&unknown), &unknown.device);
        assert_eq!(verdict_with(by_unknown, Some(&cache)).await, INVALID);
    }

    /// The agent language answers a `did:scid` profile with its agent record as `proof.record`
    /// (built here from a real `AgentRecord`): the controller checks the key at the record's
    /// anchor, so a profile signed before a revocation reads valid after it.
    #[tokio::test]
    async fn a_did_scid_profile_with_its_record_verifies_at_the_records_anchor() {
        use crate::identity::resolver::test_profiles::with_record;
        let mut log = TestLog::new(37);
        let cache = cache_of(&[&log]).await;
        let profile = scid_profile(&did_of(&log), &log.device);
        let answered = with_record(&profile, &log.device, 1, 0);
        assert_eq!(verdict_with(answered.clone(), Some(&cache)).await, VALID);

        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        assert_eq!(
            verdict_with(answered.clone(), Some(&cache)).await,
            VALID,
            "anchored at seq 0, before the revoke"
        );
        // An expression a verification already flagged reads the same.
        let mut flagged = answered.clone();
        LanguageController::verify_expression_proof_with(&mut flagged, Some(&cache), None, true)
            .await;
        assert_eq!(verdict_with(flagged, Some(&cache)).await, VALID);

        // The same profile without its record: not valid.
        assert_eq!(verdict_with(profile.clone(), Some(&cache)).await, INVALID);
        // An anchor moved without the record signature.
        let mut tampered = answered.clone();
        tampered["proof"]["record"]["anchor"] = JsonValue::from(1);
        assert_eq!(verdict_with(tampered, Some(&cache)).await, INVALID);
        // A record signed anchored at the revoke.
        let at_revoke = with_record(&profile, &log.device, 2, 1);
        assert_eq!(verdict_with(at_revoke, Some(&cache)).await, INVALID);
        // `proof.record: null` is no record.
        let mut null_record = profile.clone();
        null_record["proof"]["record"] = JsonValue::Null;
        assert_eq!(verdict_with(null_record, Some(&cache)).await, INVALID);
    }

    /// A `did:scid` author counts only on what the agent language served (its store admitted the
    /// record). The same profile with its record and a valid device key, served by another
    /// language, is not valid.
    #[tokio::test]
    async fn a_record_counts_only_from_the_agent_language() {
        let controller = LanguageController::new();
        controller.system_addresses.lock().await.agent_language = Some("QmAgent".into());
        let log = TestLog::new(38);
        let cache = cache_of(&[&log]).await;
        let answered = answered(&log, &did_of(&log), &log.device);

        let through = |address: &'static str| {
            let controller = &controller;
            let (answered, cache) = (answered.clone(), &cache);
            async move {
                let admitted = controller.honours_record(address).await;
                served_verdict(answered, Some(cache), admitted).await
            }
        };
        assert_eq!(
            through("QmAgent").await,
            VALID,
            "the agent language's record"
        );
        assert_eq!(
            through("QmOtherLanguage").await,
            INVALID,
            "another language's did:scid expression"
        );
    }

    /// Only the agent language's profile names a `did:scid` author: any other expression
    /// claiming the person, signed by a valid device key of the person's log, is not valid.
    #[tokio::test]
    async fn a_did_scid_expression_another_language_served_is_invalid_with_a_valid_device_key() {
        let log = TestLog::new(39);
        let cache = cache_of(&[&log]).await;
        let data = crate::js_core::utils::sort_json_value(&serde_json::json!({ "note": "hi" }));
        let timestamp = chrono::Utc::now();
        let signature = ed25519_dalek::Signer::sign(
            &log.device,
            &crate::agent::signatures::hash_data_and_timestamp(&data, &timestamp),
        );
        let expression = serde_json::json!({
            "author": did_of(&log),
            "timestamp": timestamp.to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
            "data": data,
            "proof": {
                "key": format!("did:key:{}", log.device.key()),
                "signature": hex::encode(signature.to_bytes()),
            },
        });
        // The device's signature over the expression holds.
        let typed: crate::types::Expression<JsonValue> =
            serde_json::from_value(expression.clone()).unwrap();
        assert!(crate::agent::signatures::verify_by(&typed, &typed.proof.key).unwrap());

        assert_eq!(
            served_verdict(expression.clone(), Some(&cache), false).await,
            INVALID
        );
        // Nor from the agent language without a record.
        assert_eq!(
            served_verdict(expression, Some(&cache), true).await,
            INVALID
        );
    }

    /// What the centralized agent language's `expressionGet` answers for a did:key agent's
    /// profile; `bootstrap-languages/centralized-agent-language/rust-impl/tests/language.rs`
    /// (`PROFILE_FIXTURE`) pins the same text as the language's output: change both together.
    const PROFILE_FIXTURE: &str = r#"{"author":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","timestamp":"2027-01-15T08:00:00.123Z","data":{"did":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","directMessageLanguage":"lang://dm","perspective":{"links":[{"author":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","data":{"predicate":"sioc://likes","source":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA","target":"literal://string:hi"},"proof":{"key":"k","signature":"ab"},"timestamp":"2027-01-15T08:00:00.000Z"}]}},"proof":{"signature":"01458e67b883f12668acf6a8bd17f12f1229f7526c48ff60ce3cda50719ec4fa559cca32a959eca1d0e9e15808ad92df1ab2115dded42138c4339f7f2645340d","key":"did:key:z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA#z6MkmCaBGuSHkLjurVa3zQKf8shzTuETxwycjjASL8Pd2DPA"}}"#;

    async fn verdict(expression: JsonValue) -> (JsonValue, JsonValue) {
        verdict_with(expression, None).await
    }

    /// The verdict on `expression` as the agent language served it (its `proof.record` counts).
    async fn verdict_with(
        expression: JsonValue,
        cache: Option<&KelCache>,
    ) -> (JsonValue, JsonValue) {
        served_verdict(expression, cache, true).await
    }

    async fn served_verdict(
        mut expression: JsonValue,
        cache: Option<&KelCache>,
        record_admitted: bool,
    ) -> (JsonValue, JsonValue) {
        LanguageController::verify_expression_proof_with(
            &mut expression,
            cache,
            None,
            record_admitted,
        )
        .await;
        (
            expression["proof"]["valid"].clone(),
            expression["proof"]["invalid"].clone(),
        )
    }

    #[tokio::test]
    async fn the_agent_languages_profile_expression_verifies() {
        let expression: JsonValue = serde_json::from_str(PROFILE_FIXTURE).unwrap();
        assert_eq!(
            verdict(expression).await,
            (JsonValue::Bool(true), JsonValue::Bool(false))
        );
    }

    #[tokio::test]
    async fn a_changed_profile_or_a_record_signature_in_its_place_does_not_verify() {
        let expression: JsonValue = serde_json::from_str(PROFILE_FIXTURE).unwrap();

        let mut changed = expression.clone();
        changed["data"]["directMessageLanguage"] = JsonValue::from("lang://other");
        assert_eq!(
            verdict(changed).await,
            (JsonValue::Bool(false), JsonValue::Bool(true))
        );

        // A store record's multibase `coasys:agent-record` signature is not an AD4M
        // expression proof.
        let mut record_sig = expression;
        record_sig["proof"]["signature"] = JsonValue::from("z3Jx6Yb4rD9aQnL2");
        assert_eq!(
            verdict(record_sig).await,
            (JsonValue::Bool(false), JsonValue::Bool(true))
        );
    }
}
