use std::io::Read;
use std::{fs::File, sync::Mutex};
pub(crate) mod notification_access;
pub mod runtime_service_extension;
use std::sync::Arc;

/// A universe's bootstrap seed (`mainnet_seed.seed` in the data folder, written by `init`): its
/// system languages, the agents whose languages it installs, and its identity store.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct BootstrapSeed {
    #[serde(rename = "trustedAgents")]
    pub trusted_agents: Vec<String>,
    #[serde(rename = "knownLinkLanguages")]
    pub known_link_languages: Vec<String>,
    #[serde(rename = "directMessageLanguage")]
    pub direct_message_language: String,
    #[serde(rename = "agentLanguage")]
    pub agent_language: String,
    #[serde(rename = "perspectiveLanguage")]
    pub perspective_language: String,
    #[serde(rename = "neighbourhoodLanguage")]
    pub neighbourhood_language: String,
    /// The centralized file-storage language (`file-storage` system alias). Required in every
    /// seed: the language holds profile pictures and file blocks, and its address differs per
    /// universe because each universe builds it with its own gateway.
    #[serde(rename = "fileStorageLanguage")]
    pub file_storage_language: String,
    #[serde(rename = "languageLanguageBundle")]
    pub language_language_bundle: String,
    /// The universe's identity store (`did:scid:coasys:1` key logs), used when the config names
    /// none (`identity::IdentitySettings::from_config`). Required in every seed.
    #[serde(rename = "identityStore")]
    pub identity_store: IdentityStoreSeed,
    /// The universe this seed belongs to. Required: a process accepts only its explicitly
    /// selected universe (or the build default), so an unnamed seed is refused. Every universe's
    /// seed is embedded, with languages of its own; production keeps its compiled identity store.
    /// The JSON key stays `network`: the copy of the seed in every existing data folder
    /// (`mainnet_seed.seed`) names it so.
    #[serde(rename = "network")]
    pub universe: Universe,
    #[serde(rename = "holochainBootstrap")]
    pub holochain_bootstrap: String,
    #[serde(rename = "holochainRelay")]
    pub holochain_relay: String,
    #[serde(rename = "linkServer")]
    pub link_server: String,
    #[serde(rename = "bootstrapStoreGateway")]
    pub bootstrap_store_gateway: String,
    /// The base URL (no path) of the universe's identity services: `{url}/api/vouch` checks the
    /// email address a new identity needs, and `{url}/api/unyt/join` gives the Unyt joining
    /// provision (`unyt_join::request_provision`).
    #[serde(
        rename = "identityServices",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub identity_services: Option<String>,
    /// The base URL (no path) of the universe's relay-login service: `{url}/v1/login` gives a
    /// vouched identity a TURN login (`sfu::turn_grant`). None: the universe has no relay.
    #[serde(
        rename = "relayLogin",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub relay_login: Option<String>,
    #[serde(rename = "unytTrustedSigners")]
    pub unyt_trusted_signers: Vec<String>,
    /// Unyt transport URLs for a trusted signer that is not the MainNet signer (optional; only
    /// the development seed sets them). A provision's `network_config` comes first, then (in a
    /// universe that accepts overrides) `AD4M_UNYT_*_URL`, then these
    /// (`unyt_join::network_urls_for_signer`).
    #[serde(
        rename = "unytBootstrapUrl",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub unyt_bootstrap_url: Option<String>,
    #[serde(
        rename = "unytRelayUrl",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub unyt_relay_url: Option<String>,
    #[serde(
        rename = "unytAuthUrl",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub unyt_auth_url: Option<String>,
}

impl BootstrapSeed {
    /// The URLs of the universe's own services that a language may write to: the bootstrap store
    /// gateway, the link server, the identity store, and the identity-services and relay-login
    /// services when the seed names them. A write to one of them carries the
    /// membrane (`identity::membrane`). A new service URL of the seed goes into this list. The
    /// Holochain and Unyt URLs name network infrastructure, not services of the universe.
    pub fn service_urls(&self) -> impl Iterator<Item = &str> {
        [
            Some(self.bootstrap_store_gateway.as_str()),
            Some(self.link_server.as_str()),
            Some(self.identity_store.url.as_str()),
            self.identity_services.as_deref(),
            self.relay_login.as_deref(),
        ]
        .into_iter()
        .flatten()
    }

    /// The seed's Unyt transport URLs, per field: each one fills only the field a
    /// provision's `network_config` leaves out, so a seed may set only `unytAuthUrl`.
    /// Bootstrap and relay stay required for a join (`unyt_join::authenticate_provision`
    /// refuses without both); no auth URL resolves to an empty one, a network that needs
    /// no hc-auth material (`unyt_service::setup_bootstrap_auth` then makes none) — which
    /// only a development or local universe joins.
    pub fn unyt_network_urls(&self) -> crate::unyt_join::NetworkUrls {
        let get = |v: &Option<String>| {
            v.as_deref()
                .map(str::trim)
                .filter(|s| !s.is_empty())
                .map(str::to_string)
        };
        crate::unyt_join::NetworkUrls {
            bootstrap: get(&self.unyt_bootstrap_url),
            relay: get(&self.unyt_relay_url),
            auth: get(&self.unyt_auth_url),
        }
    }
}

/// Shared universe names and folder suffixes. The build supplies a default; an explicit
/// selection changes the process universe before any folder or service is opened.
use ad4m_ldk::universe::Universe;

/// The universe this executor was built for.
pub fn built_for() -> Universe {
    // Observable reference keeps the default marker through linker garbage collection.
    std::hint::black_box(crate::globals::DEFAULT_UNIVERSE_MARKER);
    *BUILT_FOR
}

/// All universe seeds ship in every binary. Only this small marker selects the build default.
pub fn embedded_seed(universe: Universe) -> &'static str {
    match universe {
        Universe::Development => include_str!("../../../seeds/development.json"),
        Universe::Staging => include_str!("../../../seeds/staging.json"),
        Universe::Production => include_str!("../../../seeds/production.json"),
        Universe::Local => include_str!("../../../seeds/local.json"),
    }
}

static SELECTED_UNIVERSE: std::sync::OnceLock<Universe> = std::sync::OnceLock::new();

/// The explicitly selected universe, otherwise the release's default. Never inferred from a seed.
pub fn selected_universe() -> Universe {
    SELECTED_UNIVERSE.get().copied().unwrap_or_else(built_for)
}

/// Explicit opt-in before opening data or starting services. Selection is immutable per process.
pub fn select_universe(universe: Universe) -> Result<(), String> {
    if let Some(selected) = SELECTED_UNIVERSE.get() {
        if *selected == universe {
            return Ok(());
        }
        return Err(format!(
            "universe already selected as {selected}; cannot change to {universe}"
        ));
    }
    SELECTED_UNIVERSE
        .set(universe)
        .map_err(|_| "universe selection raced".to_string())?;
    if universe != built_for() {
        log::warn!("EXPLICIT UNIVERSE SELECTION: {}-default build using {}; separate data, custody and payment universe apply", built_for(), universe);
    }
    Ok(())
}

/// Refuse URL/trust environment overrides before opening universe services.
pub fn check_environment_for(
    universe: Universe,
    lookup: impl Fn(&str) -> Option<String>,
) -> Result<(), String> {
    let mut keys = crate::unyt_join::set_env_overrides(&lookup);
    for key in [
        "AD4M_HC_BOOTSTRAP_URL",
        "AD4M_HC_RELAY_URL",
        "AD4M_HC_PROXY_URL",
    ] {
        if lookup(key).is_some_and(|v| !v.trim().is_empty()) {
            keys.push(key);
        }
    }
    if universe.accepts_overrides() && !keys.is_empty() {
        // Startup calls this before the logger is installed. Never print override values.
        eprintln!(
            "WARNING: development universe environment overrides: {}",
            keys.join(", ")
        );
    }
    crate::unyt_join::check_env_overrides(universe, &keys)
}

/// Loaded seed, or the selected embedded seed before the runtime is initialized.
pub fn active_seed() -> BootstrapSeed {
    RUNTIME_INSTANCE
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .as_ref()
        .map(|service| service.seed.clone())
        .unwrap_or_else(|| {
            serde_json::from_str(embedded_seed(selected_universe())).expect("embedded seed parses")
        })
}

/// Canonicalization v1: recursively sort JSON object keys by UTF-8 bytes, preserve array order,
/// serialize compact JSON with serde_json string escaping and no trailing newline. Numbers are
/// forbidden: universe seeds contain only objects, arrays, strings, booleans and null. This avoids
/// language-dependent floating point formatting; it is deliberately not general RFC 8785.
pub fn canonical_seed_json(text: &str) -> Result<String, String> {
    fn canonical(value: serde_json::Value) -> Result<serde_json::Value, String> {
        Ok(match value {
            serde_json::Value::Number(_) => {
                return Err("universe seed canonicalization v1 forbids numbers".into())
            }
            serde_json::Value::Object(map) => {
                let mut entries: Vec<_> = map.into_iter().collect();
                entries.sort_by(|a, b| a.0.as_bytes().cmp(b.0.as_bytes()));
                let mut sorted = serde_json::Map::new();
                for (key, value) in entries {
                    sorted.insert(key, canonical(value)?);
                }
                serde_json::Value::Object(sorted)
            }
            serde_json::Value::Array(values) => serde_json::Value::Array(
                values
                    .into_iter()
                    .map(canonical)
                    .collect::<Result<_, _>>()?,
            ),
            other => other,
        })
    }
    let value = serde_json::from_str(text).map_err(|e| format!("invalid seed JSON: {e}"))?;
    serde_json::to_string(&canonical(value)?).map_err(|e| e.to_string())
}

pub fn seed_hash(text: &str) -> Result<String, String> {
    use sha2::{Digest, Sha256};
    Ok(format!(
        "sha256:{:x}",
        Sha256::digest(canonical_seed_json(text)?.as_bytes())
    ))
}

/// Public universe descriptor. URL overrides are reflected by the caller when configured.
pub fn universe_info() -> crate::types::UniverseDescriptor {
    let (seed, hash) = {
        let lock = RUNTIME_INSTANCE.lock().unwrap_or_else(|e| e.into_inner());
        match lock.as_ref() {
            Some(service) => (service.seed.clone(), service.seed_hash.clone()),
            None => {
                let text = embedded_seed(selected_universe());
                (
                    serde_json::from_str(text).expect("embedded seed parses"),
                    seed_hash(text).expect("embedded seed canonicalizes"),
                )
            }
        }
    };
    let config = crate::config::GLOBAL_AD4M_CONFIG
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .clone();
    let bootstrap = effective_bootstrap_url(
        config
            .as_ref()
            .map(|c| c.hc_use_bootstrap.unwrap_or(true))
            .unwrap_or(true),
        config.as_ref().and_then(|c| c.hc_bootstrap_url.as_deref()),
        &seed,
    );
    let relay = config
        .as_ref()
        .and_then(|config| {
            config.app_data_path.as_ref()?;
            let local = crate::holochain_service::LocalConductorConfig::from_ad4m_config(
                config,
                String::new(),
            );
            Some(crate::holochain_service::resolve_relay_url(&local))
        })
        .unwrap_or_else(|| seed.holochain_relay.clone());
    let embedded: BootstrapSeed =
        serde_json::from_str(embedded_seed(selected_universe())).expect("embedded seed parses");
    let seed_store = store_for(
        selected_universe(),
        &seed.identity_store,
        &embedded.identity_store,
    );
    let identity_store = config
        .as_ref()
        .map(|config| crate::identity::IdentitySettings::from_config(config, Some(seed_store)))
        .map(|settings| crate::types::UniverseIdentityStore {
            url: settings.store_url,
            keys: settings.store_keys,
        })
        .unwrap_or_else(|| crate::types::UniverseIdentityStore {
            url: Some(seed_store.url.clone()),
            keys: seed_store.keys.clone(),
        });
    crate::types::UniverseDescriptor {
        name: seed.universe.to_string(),
        seed_hash: hash,
        holochain_bootstrap: public_url(&bootstrap),
        holochain_relay: public_url(&relay),
        identity_store: Some(crate::types::UniverseIdentityStore {
            url: identity_store.url.as_deref().map(public_url),
            keys: identity_store.keys,
        }),
        link_server: public_url(&seed.link_server),
        bootstrap_store_gateway: public_url(&seed.bootstrap_store_gateway),
        identity_services: seed.identity_services.as_deref().map(public_url),
        relay_login: seed.relay_login.as_deref().map(public_url),
        unyt_trusted_signers: seed.unyt_trusted_signers.clone(),
        unyt_bootstrap_url: seed.unyt_bootstrap_url.as_deref().map(public_url),
        unyt_relay_url: seed.unyt_relay_url.as_deref().map(public_url),
        unyt_auth_url: seed.unyt_auth_url.as_deref().map(public_url),
    }
}

/// The Holochain bootstrap URL the conductor uses: the configured `hcBootstrapUrl` while
/// `hcUseBootstrap` is on (and an override is set), else the active seed's. The conductor
/// (`HolochainService::new`) and the public descriptor (`universe_info`) both call this, so
/// `runtime.info` reports the URL actually in use.
pub fn effective_bootstrap_url(
    use_bootstrap: bool,
    configured: Option<&str>,
    seed: &BootstrapSeed,
) -> String {
    match configured {
        Some(url) if use_bootstrap && !url.is_empty() => url.to_string(),
        _ => seed.holochain_bootstrap.clone(),
    }
}

/// `url` without the parts that can carry credentials: user name, password, query and
/// fragment. `runtime.info` is open to every caller, so every URL it publishes goes through
/// this. A string that does not parse as a URL is published as `<redacted>`.
pub fn public_url(url: &str) -> String {
    match url::Url::parse(url) {
        Ok(mut parsed) => {
            let _ = parsed.set_username("");
            let _ = parsed.set_password(None);
            parsed.set_query(None);
            parsed.set_fragment(None);
            let text = parsed.to_string();
            // `Url` adds a `/` path to a bare origin; keep what the operator wrote.
            if !url.ends_with('/') && text.ends_with('/') && parsed.path() == "/" {
                text.trim_end_matches('/').to_string()
            } else {
                text
            }
        }
        Err(_) => "<redacted>".to_string(),
    }
}

pub use crate::config::refuse_credential_url;

/// Why `seed` may not run on this build: it belongs to another universe, or it is labelled
/// production but differs from the compiled-in production seed.
pub fn check_seed(seed: &BootstrapSeed, source: &str) -> Result<(), String> {
    check_universe_stamp(seed.universe, source)?;
    if seed.universe == Universe::Production {
        let embedded: BootstrapSeed = serde_json::from_str(embedded_seed(Universe::Production))
            .expect("embedded seed parses");
        // A seed labelled production cannot redirect the production profile: its service
        // URLs and Unyt signers are the compiled-in production seed's, exactly.
        for (name, loaded, pinned) in [
            (
                "holochainBootstrap",
                &seed.holochain_bootstrap,
                &embedded.holochain_bootstrap,
            ),
            (
                "holochainRelay",
                &seed.holochain_relay,
                &embedded.holochain_relay,
            ),
            ("linkServer", &seed.link_server, &embedded.link_server),
            (
                "bootstrapStoreGateway",
                &seed.bootstrap_store_gateway,
                &embedded.bootstrap_store_gateway,
            ),
        ] {
            if loaded != pinned {
                return Err(format!(
                    "{source}: production {name} differs from its compiled seed"
                ));
            }
        }
        if seed.unyt_trusted_signers != embedded.unyt_trusted_signers {
            return Err(format!(
                "{source}: production unytTrustedSigners differ from its compiled seed"
            ));
        }
    }
    Ok(())
}

/// Why a seed or data folder stamped `universe` may not run on this build: it belongs to another
/// universe. A seed file in a data folder that another universe's build wrote is such a seed.
pub fn check_universe_stamp(universe: Universe, source: &str) -> Result<(), String> {
    let built_for = selected_universe();
    if universe == built_for {
        return Ok(());
    }
    Err(format!(
        "{source} is a {universe} universe seed, but this executor selected {built_for}. Refusing \
         to mix universe data. Explicitly pass --universe {universe} to both init and run, or \
         choose this universe's own data folder.",
    ))
}

/// A seed's `identityStore`: the store's base URL and the keys (bare Ed25519 multikeys, `z6Mk…`)
/// its signed heads must carry. A list, so the store's key can rotate. Both are required; a
/// field this build does not know (one a newer seed adds) is ignored, so a newer seed stays
/// readable to an older executor.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityStoreSeed {
    pub url: String,
    pub keys: Vec<String>,
}

/// The store a build of `universe` uses: production's is the compiled-in one, never the loaded
/// seed's (a seed labelled production may still name another store); development and staging
/// builds take the loaded seed's, so a test seed can name a test store.
fn store_for<'a>(
    universe: Universe,
    seed: &'a IdentityStoreSeed,
    embedded: &'a IdentityStoreSeed,
) -> &'a IdentityStoreSeed {
    match universe {
        Universe::Production => embedded,
        Universe::Staging | Universe::Development | Universe::Local => seed,
    }
}

use serde::{Deserialize, Serialize};

use crate::agent::{did_for_context, AgentContext};
use crate::events::Event;
use crate::pubsub::get_global_pubsub;
use crate::types::SentMessage;
use crate::types::{ExceptionInfo, ExceptionType, NotificationInput};

lazy_static! {
    static ref RUNTIME_INSTANCE: Arc<Mutex<Option<RuntimeService>>> = Arc::new(Mutex::new(None));
    /// The build default, selected by release sealing. All three seeds remain embedded.
    static ref BUILT_FOR: Universe =
        Universe::parse(include_str!("../../../seeds/default-universe.txt").trim())
            .expect("the compiled-in default universe is valid");

}

pub struct RuntimeService {
    seed: BootstrapSeed,
    seed_hash: String,
}

impl RuntimeService {
    /// Loads the seed file into the global instance. A seed that cannot be loaded is an error:
    /// the caller refuses the start.
    pub fn init_global_instance(
        mainnet_seed_file_path: String,
    ) -> Result<(), deno_core::anyhow::Error> {
        let service = RuntimeService::new(&mainnet_seed_file_path)?;
        *RUNTIME_INSTANCE.lock().unwrap() = Some(service);
        Ok(())
    }

    fn new(mainnet_seed_file_path: &str) -> Result<RuntimeService, deno_core::anyhow::Error> {
        let mut file = File::open(mainnet_seed_file_path).map_err(|e| {
            deno_core::anyhow::anyhow!("Cannot open seed file '{}': {}", mainnet_seed_file_path, e)
        })?;
        let mut contents = String::new();
        file.read_to_string(&mut contents)
            .map_err(|e| deno_core::anyhow::anyhow!("Cannot read seed file: {}", e))?;
        let seed: BootstrapSeed = serde_json::from_str(&contents)
            .map_err(|e| deno_core::anyhow::anyhow!("Cannot parse seed file: {}", e))?;
        let seed_hash = seed_hash(&contents).map_err(deno_core::anyhow::Error::msg)?;
        Ok(RuntimeService { seed, seed_hash })
    }

    pub fn global_instance() -> Arc<Mutex<Option<RuntimeService>>> {
        RUNTIME_INSTANCE.clone()
    }

    pub fn with_global_instance<F, R>(func: F) -> R
    where
        F: FnOnce(&RuntimeService) -> R,
    {
        let global_instance_arc = RuntimeService::global_instance();
        let lock_result = global_instance_arc.lock();
        let runtime_lock = lock_result.expect("Couldn't get lock on Ad4mDb");
        let runtime_ref = runtime_lock.as_ref().expect("Ad4mDb not initialized");
        func(runtime_ref)
    }

    /// The seed's identity store: the loaded seed's for development and staging, the
    /// compiled-in production seed's for production (a seed labelled production may still
    /// name another store).
    pub fn identity_store(&self) -> IdentityStoreSeed {
        store_for(
            selected_universe(),
            &self.seed.identity_store,
            &serde_json::from_str::<BootstrapSeed>(embedded_seed(selected_universe()))
                .expect("embedded seed parses")
                .identity_store,
        )
        .clone()
    }

    /// The loaded seed's identity store ([`RuntimeService::identity_store`]); `None` only when
    /// no seed is loaded (the service did not start).
    pub fn seed_identity_store() -> Option<IdentityStoreSeed> {
        RUNTIME_INSTANCE
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .as_ref()
            .map(|service| service.identity_store())
    }

    pub fn get_language_language_bundle(&self) -> String {
        self.seed.language_language_bundle.clone()
    }

    pub fn get_agent_language(&self) -> String {
        self.seed.agent_language.clone()
    }

    pub fn get_neighbourhood_language(&self) -> String {
        self.seed.neighbourhood_language.clone()
    }

    pub fn get_perspective_language(&self) -> String {
        self.seed.perspective_language.clone()
    }

    pub fn get_file_storage_language(&self) -> String {
        self.seed.file_storage_language.clone()
    }

    pub fn get_direct_message_language(&self) -> String {
        self.seed.direct_message_language.clone()
    }

    /// The agents whose languages this executor installs: the seed's, the stored ones and the
    /// main agent (left out while there is none).
    ///
    /// Not a method on the instance, so that no caller can hold the runtime lock here: reading
    /// the main agent's DID takes the `AgentService` lock, and `agent.generate` takes the
    /// runtime lock while it holds that one. Taking them the other way round deadlocks the
    /// executor. The runtime lock is always the inner one.
    pub fn trusted_agents() -> Vec<String> {
        let main_did = did_for_context(&AgentContext::main_agent()).ok();
        let mut trusted_agents =
            Self::with_global_instance(|runtime| runtime.seed.trusted_agents.clone());
        let mut stored_agents = crate::db_backend::db_backend()
            .get_all_trusted_agents()
            .map_err(|e| e.to_string())
            .unwrap_or_default();
        trusted_agents.extend(main_did);
        trusted_agents.append(&mut stored_agents);
        trusted_agents.sort();
        trusted_agents.dedup();
        trusted_agents
    }

    pub fn add_trusted_agent(&self, new_agents: Vec<String>) {
        let _ = crate::db_backend::db_backend()
            .add_trusted_agents(new_agents)
            .map_err(|e| e.to_string());
    }

    pub fn remove_trusted_agent(&self, agents_to_remove: Vec<String>) {
        let _ = crate::db_backend::db_backend()
            .remove_trusted_agents(agents_to_remove)
            .map_err(|e| e.to_string());
    }

    pub fn get_know_link_languages(&self) -> Vec<String> {
        let mut languages: Vec<String> = self.seed.known_link_languages.clone();
        let mut stored_languages = crate::db_backend::db_backend()
            .get_all_known_link_languages()
            .map_err(|e| e.to_string())
            .unwrap_or_default();
        languages.append(&mut stored_languages);
        languages.sort();
        languages.dedup();
        languages
    }

    pub fn add_know_link_language(&self, language: Vec<String>) {
        let _ = crate::db_backend::db_backend()
            .add_known_link_languages(language)
            .map_err(|e| e.to_string());
    }

    pub fn remove_know_link_language(&self, language_to_remove: Vec<String>) {
        let _ = crate::db_backend::db_backend()
            .remove_known_link_languages(language_to_remove)
            .map_err(|e| e.to_string());
    }

    pub fn get_friends(&self) -> Vec<String> {
        crate::db_backend::db_backend()
            .get_all_friends()
            .map_err(|e| e.to_string())
            .unwrap_or_default()
    }

    pub fn add_friend(&self, friends: Vec<String>) {
        let _ = crate::db_backend::db_backend()
            .add_friends(friends)
            .map_err(|e| e.to_string());
    }

    pub fn remove_friend(&self, friend_to_remove: Vec<String>) {
        let _ = crate::db_backend::db_backend()
            .remove_friends(friend_to_remove)
            .map_err(|e| e.to_string());
    }

    pub fn get_outbox(&self) -> Vec<SentMessage> {
        crate::db_backend::db_backend()
            .get_all_from_outbox()
            .map_err(|e| e.to_string())
            .unwrap_or_default()
    }

    pub fn add_message_to_outbox(&self, message: SentMessage) {
        let _ = crate::db_backend::db_backend()
            .add_to_outbox(&message.message, message.recipient)
            .map_err(|e| e.to_string());
    }

    pub async fn request_install_notification(
        notification_input: NotificationInput,
        owner_did: String,
        managed_user: bool,
    ) -> Result<String, String> {
        // A managed user's notification is granted now: the caller has refused
        // every perspective the user does not own (see `notification_access`).
        // The main agent's notification waits for operator approval.
        let notification_id = crate::db_backend::db_backend()
            .add_notification(notification_input, &owner_did, managed_user)
            .map_err(|e| e.to_string())?;

        if !managed_user {
            // Main agent needs manual approval via ADAM Launcher
            let notification = crate::db_backend::db_backend()
                .get_notification(notification_id.clone())
                .map_err(|e| e.to_string())?
                .ok_or("Notification with given id not found")?;

            let exception_info = ExceptionInfo {
                title: "Request to install notifications for the app".to_string(),
                message: format!(
                    "{} is waiting for notifications to be authenticated, open the ADAM Launcher for more information.",
                    notification.app_name
                ),
                r#type: ExceptionType::InstallNotificationRequest,
                // The redacted view: the request goes to every approver's session.
                addon: Some(serde_json::to_string(&notification.view()).unwrap()),
            };

            // The main agent's sessions that may approve apps answer it.
            let target = crate::agent::AgentContext::main_agent();
            get_global_pubsub()
                .await
                .publish_event(Event::approval_request(&exception_info, &target));
        }

        Ok(notification_id)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::AgentService;

    /// Held by each test that replaces `RUNTIME_INSTANCE` or `GLOBAL_AD4M_CONFIG`, so tests
    /// that read them do not see another test's values.
    static GLOBALS: std::sync::Mutex<()> = std::sync::Mutex::new(());

    /// `trusted_agents` waits for the agent lock without holding the runtime lock, which
    /// `agent.generate` takes inside the agent lock. Held the other way round, the two calls
    /// waited for each other for good, and every later call with them: `agent.unlock` at the
    /// login screen got no answer (`runtime.info`, sent on every connect, nested them as well).
    #[test]
    fn trusted_agents_waits_for_the_agent_without_the_runtime_lock() {
        let _globals = GLOBALS.lock().unwrap_or_else(|e| e.into_inner());
        crate::test_utils::ensure_test_db();
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let previous = RUNTIME_INSTANCE.lock().unwrap().replace(RuntimeService {
            seed: BootstrapSeed::default(),
            seed_hash: "sha256:test".into(),
        });

        let agent = AgentService::global_instance();
        let agent_lock = agent.lock().unwrap_or_else(|e| e.into_inner());
        let main_did = agent_lock.as_ref().and_then(|a| a.did.clone());
        let (running, started) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            running.send(()).unwrap();
            RuntimeService::trusted_agents()
        });
        // The reader runs; then time for the few steps to the agent lock, which this test holds.
        started.recv().unwrap();
        std::thread::sleep(std::time::Duration::from_millis(300));
        let waiting = !reader.is_finished();
        let runtime_is_free = RUNTIME_INSTANCE.try_lock().is_ok();
        drop(agent_lock);
        let trusted = reader.join().unwrap();
        *RUNTIME_INSTANCE.lock().unwrap() = previous;

        assert!(waiting, "the reader never needed the agent lock");
        assert!(
            runtime_is_free,
            "the reader holds the runtime lock while it waits"
        );
        assert!(trusted.contains(&main_did.expect("the test agent has a DID")));
    }

    #[test]
    fn a_seed_file_that_fails_to_load_is_an_error() {
        let dir = tempfile::tempdir().unwrap();
        let seed = dir.path().join("seed.json");
        std::fs::write(&seed, "not json").unwrap();
        let err =
            RuntimeService::init_global_instance(seed.to_string_lossy().into_owned()).unwrap_err();
        assert!(err.to_string().contains("Cannot parse seed file"), "{err}");
        let missing = dir.path().join("missing.json");
        assert!(
            RuntimeService::init_global_instance(missing.to_string_lossy().into_owned()).is_err()
        );
    }

    #[test]
    fn production_and_staging_refuse_transport_and_trust_environment() {
        for key in [
            "AD4M_HC_BOOTSTRAP_URL",
            "AD4M_HC_RELAY_URL",
            "AD4M_HC_PROXY_URL",
            "AD4M_UNYT_TRUSTED_SIGNERS",
        ] {
            for universe in [Universe::Production, Universe::Staging] {
                let result =
                    check_environment_for(universe, |k| (k == key).then(|| "override".to_string()));
                assert!(result.unwrap_err().contains(key));
            }
            assert!(check_environment_for(Universe::Development, |k| (k == key)
                .then(|| "override".to_string()))
            .is_ok());
        }
        assert!(check_environment_for(Universe::Production, |_| None).is_ok());
    }

    #[test]
    fn canonical_seed_hash_vectors() {
        let vectors: Vec<serde_json::Value> = serde_json::from_str(include_str!(
            "../../../seeds/test-vectors/canonical-v1.json"
        ))
        .unwrap();
        for vector in vectors {
            let input = vector["input"].as_str().unwrap();
            assert_eq!(
                canonical_seed_json(input).unwrap(),
                vector["canonical"].as_str().unwrap()
            );
            assert_eq!(
                seed_hash(input).unwrap(),
                vector["sha256"].as_str().unwrap()
            );
        }
        assert_eq!(
            seed_hash(r#"{ "z": [true, null, "é"], "a": {"b": "x", "a": "y"} }"#).unwrap(),
            "sha256:09ea54d09353b9dae6684a9bcce791869111333889721bd7544e92d5c429716d"
        );
        assert_eq!(
            canonical_seed_json(r#"{ "z": [true, null, "é"], "a": {"b": "x", "a": "y"} }"#)
                .unwrap(),
            r#"{"a":{"a":"y","b":"x"},"z":[true,null,"é"]}"#
        );
        assert_eq!(
            seed_hash("{}").unwrap(),
            "sha256:44136fa355b3678a1146ad16f7e8649e94fb4fc21fe77e8310c060f61caaff8a"
        );
        assert_eq!(
            seed_hash(r#"{"b":"2","a":"1"}"#).unwrap(),
            seed_hash(r#"{ "a": "1", "b": "2" }"#).unwrap()
        );
        assert_ne!(
            seed_hash(r#"["a","b"]"#).unwrap(),
            seed_hash(r#"["b","a"]"#).unwrap()
        );
        assert!(seed_hash(r#"{"n":1}"#).is_err());
    }

    #[test]
    fn runtime_descriptor_reports_universe_hash_and_services() {
        let info = universe_info();
        assert_eq!(info.name, selected_universe().as_str());
        assert!(info.seed_hash.starts_with("sha256:"));
        for url in [
            info.holochain_bootstrap,
            info.holochain_relay,
            info.link_server,
            info.bootstrap_store_gateway,
        ] {
            assert!(!url.is_empty());
        }
        assert!(info.identity_store.is_some());
        assert!(!info.unyt_trusted_signers.is_empty());
    }

    /// Each deployed universe's seed names its own identity services (the email check a new
    /// identity needs), the local universe the loopback ones, and `runtime.info` reports the seed's.
    #[test]
    fn the_seed_names_the_identity_services_and_the_descriptor_reports_them() {
        let services = |universe| {
            let seed: BootstrapSeed = serde_json::from_str(embedded_seed(universe)).unwrap();
            seed.identity_services
        };
        assert_eq!(
            services(Universe::Development).as_deref(),
            Some("https://dev.coasys.id")
        );
        assert_eq!(
            services(Universe::Staging).as_deref(),
            Some("https://staging.coasys.id")
        );
        assert_eq!(
            services(Universe::Production).as_deref(),
            Some("https://coasys.id")
        );
        assert_eq!(
            services(Universe::Local).as_deref(),
            Some("http://127.0.0.1:8082")
        );
        let _globals = GLOBALS.lock().unwrap_or_else(|e| e.into_inner());
        let previous = std::mem::replace(
            &mut *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap(),
            None,
        );
        let reported = universe_info().identity_services;
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = previous;
        assert_eq!(reported, services(selected_universe()));
        assert!(reported.is_some());
    }

    /// The development and staging seeds name their relay-login service (the TURN logins of
    /// vouched identities), production and local name none, and `runtime.info` reports the seed's.
    #[test]
    fn the_seed_names_the_relay_login_and_the_descriptor_reports_it() {
        let relay_login = |universe| {
            let seed: BootstrapSeed = serde_json::from_str(embedded_seed(universe)).unwrap();
            seed.relay_login
        };
        assert_eq!(
            relay_login(Universe::Development).as_deref(),
            Some("https://relay-dev.coasys.app")
        );
        assert_eq!(
            relay_login(Universe::Staging).as_deref(),
            Some("https://relay-staging.coasys.app")
        );
        assert_eq!(relay_login(Universe::Production), None);
        assert_eq!(relay_login(Universe::Local), None);
        let _globals = GLOBALS.lock().unwrap_or_else(|e| e.into_inner());
        let previous = std::mem::replace(
            &mut *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap(),
            None,
        );
        let reported = universe_info().relay_login;
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = previous;
        assert_eq!(reported, relay_login(selected_universe()));
        // A seed's relay-login URL is public, so it is stripped like every other URL.
        let mut seed: BootstrapSeed =
            serde_json::from_str(embedded_seed(Universe::Development)).unwrap();
        seed.relay_login = Some("https://user:SECRETPW@relay.seed/p?token=SECRETQ#SECRETF".into());
        let previous_service = RUNTIME_INSTANCE.lock().unwrap().take();
        *RUNTIME_INSTANCE.lock().unwrap() = Some(RuntimeService {
            seed,
            seed_hash: "sha256:test".into(),
        });
        let json = serde_json::to_string(&universe_info()).unwrap();
        *RUNTIME_INSTANCE.lock().unwrap() = previous_service;
        assert!(
            json.contains("\"relayLogin\":\"https://relay.seed/p\""),
            "{json}"
        );
        for secret in ["user", "SECRET", "token"] {
            assert!(!json.contains(secret), "{secret} leaked: {json}");
        }
    }

    /// `runtime.info` is open to anonymous callers: no URL it publishes may carry the user
    /// name, password, query or fragment of a configured or seeded URL.
    #[test]
    fn anonymous_runtime_info_carries_no_url_credentials() {
        let _globals = GLOBALS.lock().unwrap_or_else(|e| e.into_inner());
        let mark = |base: &str, n: &str| {
            format!("https://user{n}:SECRETPW{n}@{base}/p?token=SECRETQ{n}#SECRETF{n}")
        };
        let mut seed: BootstrapSeed =
            serde_json::from_str(embedded_seed(selected_universe())).unwrap();
        seed.holochain_bootstrap = mark("boot.seed", "1");
        seed.holochain_relay = mark("relay.seed", "2");
        seed.identity_services = Some(mark("services.seed", "3"));
        seed.link_server = mark("links.seed", "4");
        seed.bootstrap_store_gateway = mark("gateway.seed", "5");
        seed.identity_store.url = mark("store.seed", "6");
        let previous_service = RUNTIME_INSTANCE.lock().unwrap().take();
        let previous_config = crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap().clone();
        *RUNTIME_INSTANCE.lock().unwrap() = Some(RuntimeService {
            seed,
            seed_hash: "sha256:test".into(),
        });
        let data = tempfile::tempdir().unwrap();
        let mut config = crate::config::Ad4mConfig::unprepared();
        config.app_data_path = Some(data.path().to_string_lossy().into_owned());
        config.hc_use_bootstrap = Some(true);
        config.hc_bootstrap_url = Some(mark("boot.config", "7"));
        config.hc_relay_url = Some(mark("relay.config", "8"));
        config.identity_store_url = Some(mark("store.config", "9"));
        for use_proxy in [false, true] {
            config.hc_use_proxy = Some(use_proxy);
            config.hc_proxy_url = Some(mark("proxy.config", "0"));
            *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = Some(config.clone());
            let json = serde_json::to_string(&universe_info()).unwrap();
            for secret in ["user", "SECRET", "token", "?", "#"] {
                assert!(!json.contains(secret), "{secret} leaked: {json}");
            }
            assert!(
                json.contains("boot.config") && json.contains("store.config"),
                "{json}"
            );
            assert!(
                json.contains("services.seed") && json.contains("links.seed"),
                "{json}"
            );
            assert!(json.contains("gateway.seed"), "{json}");
            let relay = if use_proxy {
                "proxy.config"
            } else {
                "relay.config"
            };
            assert!(json.contains(relay), "{json}");
        }
        // Without configured overrides the seed's store and relay are published, stripped too.
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = None;
        let json = serde_json::to_string(&universe_info()).unwrap();
        assert!(!json.contains("SECRET") && !json.contains("user"), "{json}");
        assert!(
            json.contains("store.seed") && json.contains("relay.seed"),
            "{json}"
        );
        *RUNTIME_INSTANCE.lock().unwrap() = previous_service;
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = previous_config;
    }

    #[test]
    fn a_service_url_with_credentials_is_refused_at_config_load() {
        let mut config = crate::config::Ad4mConfig::unprepared();
        assert!(config.check_public_service_urls().is_ok());
        for (name, set) in [
            ("hcBootstrapUrl", 0),
            ("hcRelayUrl", 1),
            ("hcProxyUrl", 2),
            ("identity.storeUrl", 3),
        ] {
            for bad in [
                "https://u:p@host.example/",
                "https://u@host.example/",
                "https://host.example/?token=x",
                "https://host.example/#x",
            ] {
                let mut c = crate::config::Ad4mConfig::unprepared();
                let field = match set {
                    0 => &mut c.hc_bootstrap_url,
                    1 => &mut c.hc_relay_url,
                    2 => &mut c.hc_proxy_url,
                    _ => &mut c.identity_store_url,
                };
                *field = Some(bad.into());
                let err = c.check_public_service_urls().unwrap_err();
                assert!(err.starts_with(name), "{err}");
            }
        }
        config.hc_bootstrap_url = Some("https://bootstrap.example:8443/path".into());
        assert!(config.check_public_service_urls().is_ok());
        assert_eq!(
            public_url("https://a:b@host.example:8443/x?y=1#z"),
            "https://host.example:8443/x"
        );
        assert_eq!(public_url("https://host.example"), "https://host.example");
        assert_eq!(public_url("not a url"), "<redacted>");
    }

    /// The conductor and `runtime.info` read the bootstrap through one resolver: with
    /// `hcUseBootstrap` off, an override that differs from the seed is not reported.
    #[test]
    fn effective_bootstrap_follows_the_flag() {
        let _globals = GLOBALS.lock().unwrap_or_else(|e| e.into_inner());
        let seed: BootstrapSeed = serde_json::from_str(embedded_seed(selected_universe())).unwrap();
        let other = "https://bootstrap.override.example";
        assert_ne!(seed.holochain_bootstrap, other);
        assert_eq!(effective_bootstrap_url(true, Some(other), &seed), other);
        assert_eq!(
            effective_bootstrap_url(false, Some(other), &seed),
            seed.holochain_bootstrap
        );
        assert_eq!(
            effective_bootstrap_url(true, None, &seed),
            seed.holochain_bootstrap
        );

        let previous = crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap().clone();
        let mut config = crate::config::Ad4mConfig::unprepared();
        config.hc_bootstrap_url = Some(other.into());
        config.hc_use_bootstrap = Some(false);
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = Some(config.clone());
        let off = universe_info().holochain_bootstrap;
        config.hc_use_bootstrap = Some(true);
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = Some(config);
        let on = universe_info().holochain_bootstrap;
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = previous;
        assert_eq!(on, other);
        assert_eq!(off, active_seed().holochain_bootstrap);
    }

    #[test]
    fn every_embedded_seed_is_complete_and_distinct() {
        let mut hashes = std::collections::HashSet::new();
        for universe in Universe::ALL {
            let text = embedded_seed(universe);
            let seed: BootstrapSeed = serde_json::from_str(text).unwrap();
            assert_eq!(seed.universe, universe);
            assert!(!seed.holochain_bootstrap.is_empty());
            assert!(!seed.holochain_relay.is_empty());
            assert!(!seed.unyt_trusted_signers.is_empty());
            assert!(hashes.insert(seed_hash(text).unwrap()));
        }
    }

    /// Every universe has bootstrap languages of its own: no language address and no
    /// language-language bundle is in two seeds, so no universe's seed resolves another's.
    #[test]
    fn no_two_embedded_seeds_share_a_language() {
        let mut owner: std::collections::HashMap<String, Universe> = Default::default();
        for universe in Universe::ALL {
            let seed: BootstrapSeed = serde_json::from_str(embedded_seed(universe)).unwrap();
            let mut languages = seed.known_link_languages.clone();
            languages.push(seed.agent_language.clone());
            languages.push(seed.perspective_language.clone());
            languages.push(seed.file_storage_language.clone());
            languages.push(seed.neighbourhood_language.clone());
            languages.push(seed.language_language_bundle.clone());
            for language in languages {
                assert!(!language.is_empty(), "{universe:?} has an empty language");
                if let Some(other) = owner.insert(language, universe) {
                    panic!("{universe:?} and {other:?} share a language");
                }
            }
        }
    }

    /// Every universe's language-language bundle carries that universe's own store gateway and
    /// no other universe's (the local universe's names the loopback gateway of its seed).
    #[test]
    fn each_language_language_bundle_carries_its_own_universes_gateway() {
        let seeds: Vec<BootstrapSeed> = Universe::ALL
            .iter()
            .map(|n| serde_json::from_str(embedded_seed(*n)).unwrap())
            .collect();
        let host = |url: &str| {
            url.split("://")
                .nth(1)
                .unwrap()
                .trim_end_matches('/')
                .to_string()
        };
        for seed in &seeds {
            let bundle = &seed.language_language_bundle;
            assert!(
                bundle.starts_with(&format!("// ad4m-universe: {}\n", seed.universe.as_str())),
                "{:?} bundle has no universe banner",
                seed.universe
            );
            assert!(bundle.contains(host(&seed.bootstrap_store_gateway).as_str()));
            for other in seeds.iter().filter(|o| o.universe != seed.universe) {
                assert!(
                    !bundle.contains(host(&other.bootstrap_store_gateway).as_str()),
                    "{:?} bundle names {:?}'s gateway",
                    seed.universe,
                    other.universe
                );
            }
        }
    }

    /// The local universe names only this computer: every service is on a loopback address.
    #[test]
    fn the_local_seed_resolves_only_local_services() {
        let seed: BootstrapSeed = serde_json::from_str(embedded_seed(Universe::Local)).unwrap();
        for url in [
            &seed.identity_store.url,
            &seed.holochain_bootstrap,
            &seed.holochain_relay,
            seed.identity_services
                .as_ref()
                .expect("the local seed names identity services"),
            &seed.link_server,
            &seed.bootstrap_store_gateway,
        ] {
            let rest = url
                .strip_prefix("http://")
                .unwrap_or_else(|| panic!("{url} is not http"));
            assert!(
                rest.starts_with("127.0.0.1:") || rest.starts_with("localhost:"),
                "{url}"
            );
        }
        assert!(seed.trusted_agents.is_empty());
    }

    /// A seed without `universe` does not parse; every universe survives a round trip, and the
    /// committed seed is development's.
    #[test]
    fn the_universe_of_a_seed_is_required_and_round_trips() {
        let committed: BootstrapSeed = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
        assert_eq!(committed.universe, Universe::Development);
        let mut value: serde_json::Value = serde_json::to_value(&committed).unwrap();
        assert_eq!(value["network"], "development");
        for universe in Universe::ALL {
            value["network"] = universe.as_str().into();
            let seed: BootstrapSeed = serde_json::from_value(value.clone()).unwrap();
            assert_eq!(seed.universe, universe);
            assert_eq!(
                serde_json::to_value(&seed).unwrap()["network"],
                universe.as_str()
            );
        }
        value.as_object_mut().unwrap().remove("network");
        assert!(serde_json::from_value::<BootstrapSeed>(value).is_err());
    }

    #[test]
    fn a_seed_of_another_universe_than_the_build_is_refused() {
        let built_for = built_for();
        let mut seed: BootstrapSeed = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
        assert_eq!(check_seed(&seed, "seed"), Ok(()));
        for other in Universe::ALL {
            if other == built_for {
                continue;
            }
            seed.universe = other;
            let err = check_seed(&seed, "seed").unwrap_err();
            assert!(
                err.contains(other.as_str()) && err.contains(built_for.as_str()),
                "{err}"
            );
        }
    }

    /// A seed labelled production that names another store does not move a production build off
    /// its compiled-in store; a development or staging build takes the seed's, for test stores.
    #[test]
    fn a_production_build_uses_the_compiled_in_store_whatever_the_seed_names() {
        let store = |url: &str| IdentityStoreSeed {
            url: url.into(),
            keys: vec!["z6MkKey".into()],
        };
        let embedded = store("https://store.coasys.id");
        let other = store("https://elsewhere.example");
        assert_eq!(
            *store_for(Universe::Production, &other, &embedded),
            embedded.clone()
        );
        assert_eq!(
            *store_for(Universe::Staging, &other, &embedded),
            other.clone()
        );
        assert_eq!(*store_for(Universe::Development, &other, &embedded), other);
        assert_eq!(*store_for(Universe::Local, &other, &embedded), other);
    }

    /// The seed this build writes at `init` names its universe's identity store
    /// (`https://store-dev.coasys.app`) with a key the executor can match against a signed head.
    #[test]
    fn the_embedded_seed_names_the_universes_identity_store() {
        let seed: BootstrapSeed =
            serde_json::from_str(include_str!("../../../seeds/development.json")).unwrap();
        let store = &seed.identity_store;
        assert_eq!(
            *store,
            IdentityStoreSeed {
                url: "https://store-dev.coasys.app".into(),
                keys: vec!["z6Mkgy6ktQoSb5o5gmCs2Z9Pbd5nADKiAb2iQnjg1SV1e166".into()],
            }
        );
        let seed_source = crate::identity::StoreSource::Seed;
        assert_eq!(
            crate::identity::check_store_keys(&store.keys, seed_source),
            Ok(())
        );
        assert_eq!(
            crate::identity::check_store_url(Some(&store.url), seed_source),
            Ok(())
        );
    }

    /// A seed without `fileStorageLanguage` does not parse: every seed names its file storage
    /// language, which the `file-storage` alias resolves to.
    #[test]
    fn a_seed_without_a_file_storage_language_does_not_parse() {
        let mut json: serde_json::Value =
            serde_json::from_str(embedded_seed(Universe::Local)).expect("the local seed is JSON");
        assert!(serde_json::from_value::<BootstrapSeed>(json.clone()).is_ok());
        json.as_object_mut().unwrap().remove("fileStorageLanguage");
        assert!(serde_json::from_value::<BootstrapSeed>(json).is_err());
    }

    /// A seed without `identityStore` does not parse: every seed names its store.
    #[test]
    fn a_seed_without_an_identity_store_does_not_parse() {
        let json = serde_json::json!({
            "trustedAgents": [], "knownLinkLanguages": [], "directMessageLanguage": "",
            "agentLanguage": "", "perspectiveLanguage": "", "neighbourhoodLanguage": "",
            "fileStorageLanguage": "",
            "languageLanguageBundle": "", "network": "development",
        });
        assert!(serde_json::from_value::<BootstrapSeed>(json).is_err());
    }

    /// An `identityStore` without its URL or its keys is refused: a seed must name the keys of
    /// the store it names. A field this build does not know (a newer seed's) is ignored.
    #[test]
    fn an_identity_store_needs_its_url_and_keys() {
        let seed = |store: serde_json::Value| {
            serde_json::from_value::<BootstrapSeed>(serde_json::json!({
                "trustedAgents": [], "knownLinkLanguages": [], "directMessageLanguage": "",
                "agentLanguage": "", "perspectiveLanguage": "", "neighbourhoodLanguage": "",
                "fileStorageLanguage": "",
                "languageLanguageBundle": "", "network": "development",
                "holochainBootstrap": "https://b", "holochainRelay": "https://r",
                "linkServer": "https://l",
                "bootstrapStoreGateway": "https://g", "unytTrustedSigners": ["s"],
                "identityStore": store,
            }))
        };
        // A seed written before the hosting index was retired still names one: it parses, and
        // the field is dropped.
        let mut old = serde_json::to_value(
            seed(serde_json::json!({ "url": "https://s", "keys": ["z6MkA"] })).unwrap(),
        )
        .unwrap();
        old["hostingIndex"] = serde_json::json!("https://i");
        let parsed: BootstrapSeed = serde_json::from_value(old).expect("an older seed parses");
        assert!(serde_json::to_value(&parsed)
            .unwrap()
            .get("hostingIndex")
            .is_none());
        assert!(seed(serde_json::json!({ "url": "https://s" })).is_err());
        assert!(seed(serde_json::json!({ "keys": [] })).is_err());
        assert_eq!(
            seed(serde_json::json!({ "url": "https://s", "keys": ["z6MkA"], "since": 3 }))
                .expect("a newer seed's identityStore parses")
                .identity_store,
            IdentityStoreSeed {
                url: "https://s".into(),
                keys: vec!["z6MkA".into()],
            }
        );
        assert_eq!(
            seed(serde_json::json!({ "url": "https://s", "keys": ["z6MkA"] }))
                .unwrap()
                .identity_store,
            IdentityStoreSeed {
                url: "https://s".into(),
                keys: vec!["z6MkA".into()],
            }
        );
    }

    /// A seed file without `identityStore` is refused; a seed that names its own store keeps
    /// it (development and staging take the loaded seed's store, for test stores).
    #[test]
    fn a_seed_file_keeps_its_own_store_and_refuses_to_lack_one() {
        let dir = tempfile::tempdir().unwrap();
        let load = |name: &str, seed: serde_json::Value| {
            let path = dir.path().join(name);
            std::fs::write(&path, seed.to_string()).unwrap();
            RuntimeService::new(path.to_str().unwrap())
        };
        let mut seed = serde_json::to_value(BootstrapSeed {
            universe: Universe::Development,
            identity_store: IdentityStoreSeed {
                url: "https://other".into(),
                keys: vec!["z6MkO".into()],
            },
            ..Default::default()
        })
        .unwrap();
        assert_eq!(
            load("other.seed", seed.clone()).unwrap().identity_store(),
            IdentityStoreSeed {
                url: "https://other".into(),
                keys: vec!["z6MkO".into()],
            }
        );

        seed.as_object_mut().unwrap().remove("identityStore");
        assert!(load("old.seed", seed).is_err());
    }
}
