use std::io::Read;
use std::{fs::File, sync::Mutex};
pub(crate) mod notification_access;
pub mod runtime_service_extension;
use std::sync::Arc;

/// A network's bootstrap seed (`mainnet_seed.seed` in the data folder, written by `init`): its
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
    #[serde(rename = "languageLanguageBundle")]
    pub language_language_bundle: String,
    /// The network's identity store (`did:scid:coasys:1` key logs), used when the config names
    /// none (`identity::IdentitySettings::from_config`). Absent: the store of the network this
    /// executor was built for, the compiled-in seed's (`RuntimeService::identity_store`), so a
    /// seed file written before the field existed keeps its store on upgrade without `init`.
    #[serde(
        rename = "identityStore",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub identity_store: Option<IdentityStoreSeed>,
    /// The network this seed belongs to. Absent means staging for historical seed files.
    /// A process accepts only its explicitly selected network (or the build default). All
    /// three embedded seeds are available; production keeps its compiled identity store.
    #[serde(default, skip_serializing_if = "is_staging")]
    pub network: Network,
    #[serde(
        rename = "holochainBootstrap",
        default,
        skip_serializing_if = "String::is_empty"
    )]
    pub holochain_bootstrap: String,
    #[serde(
        rename = "holochainRelay",
        default,
        skip_serializing_if = "String::is_empty"
    )]
    pub holochain_relay: String,
    #[serde(
        rename = "hostingIndex",
        default,
        skip_serializing_if = "String::is_empty"
    )]
    pub hosting_index: String,
    #[serde(
        rename = "linkServer",
        default,
        skip_serializing_if = "String::is_empty"
    )]
    pub link_server: String,
    #[serde(
        rename = "bootstrapStoreGateway",
        default,
        skip_serializing_if = "String::is_empty"
    )]
    pub bootstrap_store_gateway: String,
    #[serde(
        rename = "unytTrustedSigners",
        default,
        skip_serializing_if = "Vec::is_empty"
    )]
    pub unyt_trusted_signers: Vec<String>,
}

/// Shared network names and folder suffixes. The build supplies a default; an explicit
/// selection changes the process network before any folder or service is opened.
use ad4m_ldk::network::Network;

fn is_staging(network: &Network) -> bool {
    *network == Network::Staging
}

/// The network this executor was built for.
pub fn built_for() -> Network {
    // Observable reference keeps the default marker through linker garbage collection.
    std::hint::black_box(crate::globals::DEFAULT_NETWORK_MARKER);
    *BUILT_FOR
}

/// All network seeds ship in every binary. Only this small marker selects the build default.
pub fn embedded_seed(network: Network) -> &'static str {
    match network {
        Network::Development => include_str!("../../../seeds/development.json"),
        Network::Staging => include_str!("../../../seeds/staging.json"),
        Network::Production => include_str!("../../../seeds/production.json"),
    }
}

static SELECTED_NETWORK: std::sync::OnceLock<Network> = std::sync::OnceLock::new();

/// The explicitly selected network, otherwise the release's default. Never inferred from a seed.
pub fn selected_network() -> Network {
    SELECTED_NETWORK.get().copied().unwrap_or_else(built_for)
}

/// Explicit opt-in before opening data or starting services. Selection is immutable per process.
pub fn select_network(network: Network) -> Result<(), String> {
    if let Some(selected) = SELECTED_NETWORK.get() {
        if *selected == network {
            return Ok(());
        }
        return Err(format!(
            "network already selected as {selected}; cannot change to {network}"
        ));
    }
    SELECTED_NETWORK
        .set(network)
        .map_err(|_| "network selection raced".to_string())?;
    if network != built_for() {
        log::warn!("EXPLICIT NETWORK SELECTION: {}-default build using {}; separate data, custody and payment network apply", built_for(), network);
    }
    Ok(())
}

/// Refuse URL/trust environment overrides before opening network services.
pub fn check_environment_for(
    network: Network,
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
    if network == Network::Development && !keys.is_empty() {
        // Startup calls this before the logger is installed. Never print override values.
        eprintln!(
            "WARNING: development network environment overrides: {}",
            keys.join(", ")
        );
    }
    crate::unyt_join::check_env_overrides(network, &keys)
}

/// Loaded seed, or the selected embedded seed before the runtime is initialized.
pub fn active_seed() -> BootstrapSeed {
    RUNTIME_INSTANCE
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .as_ref()
        .map(|service| service.seed.clone())
        .unwrap_or_else(|| {
            serde_json::from_str(embedded_seed(selected_network())).expect("embedded seed parses")
        })
}

/// Canonicalization v1: recursively sort JSON object keys by UTF-8 bytes, preserve array order,
/// serialize compact JSON with serde_json string escaping and no trailing newline. Numbers are
/// forbidden: network seeds contain only objects, arrays, strings, booleans and null. This avoids
/// language-dependent floating point formatting; it is deliberately not general RFC 8785.
pub fn canonical_seed_json(text: &str) -> Result<String, String> {
    fn canonical(value: serde_json::Value) -> Result<serde_json::Value, String> {
        Ok(match value {
            serde_json::Value::Number(_) => {
                return Err("network seed canonicalization v1 forbids numbers".into())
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

/// Public network descriptor. URL overrides are reflected by the caller when configured.
pub fn network_info() -> serde_json::Value {
    let (seed, hash) = {
        let lock = RUNTIME_INSTANCE.lock().unwrap_or_else(|e| e.into_inner());
        match lock.as_ref() {
            Some(service) => (service.seed.clone(), service.seed_hash.clone()),
            None => {
                let text = embedded_seed(selected_network());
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
    let bootstrap = config
        .as_ref()
        .and_then(|c| c.hc_bootstrap_url.clone())
        .unwrap_or_else(|| seed.holochain_bootstrap.clone());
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
        serde_json::from_str(embedded_seed(selected_network())).expect("embedded seed parses");
    let seed_store = store_for(
        selected_network(),
        seed.identity_store.as_ref(),
        embedded.identity_store.as_ref(),
    );
    let identity_store = config
        .as_ref()
        .map(|config| crate::identity::IdentitySettings::from_config(config, seed_store.as_ref()));
    let identity_store = identity_store
        .map(|settings| serde_json::json!({"url": settings.store_url, "keys": settings.store_keys}))
        .unwrap_or_else(|| serde_json::json!(seed_store));
    serde_json::json!({
        "network": seed.network, "seedHash": hash,
        "holochainBootstrap": bootstrap,
        "holochainRelay": relay,
        "hostingIndex": seed.hosting_index,
        "identityStore": identity_store,
        "linkServer": seed.link_server,
        "bootstrapStoreGateway": seed.bootstrap_store_gateway,
        "unytTrustedSigners": seed.unyt_trusted_signers,
    })
}

/// Why `seed` may not run on this build: it belongs to another network. A seed file in a data
/// folder that another network's build wrote is such a seed.
pub fn check_seed(seed: &BootstrapSeed, source: &str) -> Result<(), String> {
    let built_for = selected_network();
    if seed.network == built_for {
        if seed.network == Network::Production {
            let embedded: BootstrapSeed = serde_json::from_str(embedded_seed(Network::Production))
                .expect("embedded seed parses");
            // Legacy files may omit the new fields, but cannot redirect a production profile.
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
                ("hostingIndex", &seed.hosting_index, &embedded.hosting_index),
                ("linkServer", &seed.link_server, &embedded.link_server),
                (
                    "bootstrapStoreGateway",
                    &seed.bootstrap_store_gateway,
                    &embedded.bootstrap_store_gateway,
                ),
            ] {
                if !loaded.is_empty() && loaded != pinned {
                    return Err(format!(
                        "{source}: production {name} differs from its compiled seed"
                    ));
                }
            }
            if !seed.unyt_trusted_signers.is_empty()
                && seed.unyt_trusted_signers != embedded.unyt_trusted_signers
            {
                return Err(format!(
                    "{source}: production unytTrustedSigners differ from its compiled seed"
                ));
            }
        }
        return Ok(());
    }
    Err(format!(
        "{source} is a {} network seed, but this executor selected {}. Refusing to mix network \
         data. Explicitly pass --network {} to both init and run, or choose this network's \
         own data folder.",
        seed.network, built_for, seed.network,
    ))
}

/// A seed's `identityStore`: the store's base URL and the keys (bare Ed25519 multikeys, `z6Mk…`)
/// its signed heads must carry. A list, so the store's key can rotate. Both are required; a
/// field this build does not know (one a newer seed adds) is ignored, so a newer seed stays
/// readable to an older executor.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityStoreSeed {
    pub url: String,
    pub keys: Vec<String>,
}

/// The store a build of `network` uses: production's is the compiled-in one, never the loaded
/// seed's (a seed labelled production may still name another store); development and staging
/// builds take the loaded seed's, so a test seed can name a test store.
fn store_for(
    network: Network,
    seed: Option<&IdentityStoreSeed>,
    embedded: Option<&IdentityStoreSeed>,
) -> Option<IdentityStoreSeed> {
    match network {
        Network::Production => embedded.cloned(),
        Network::Staging | Network::Development => seed.or(embedded).cloned(),
    }
}

use serde::{Deserialize, Serialize};

use crate::events::Event;
use crate::pubsub::get_global_pubsub;
use crate::types::{ExceptionInfo, ExceptionType, NotificationInput};
use crate::{agent::did, types::SentMessage};

lazy_static! {
    static ref RUNTIME_INSTANCE: Arc<Mutex<Option<RuntimeService>>> = Arc::new(Mutex::new(None));
    /// The build default, selected by release sealing. All three seeds remain embedded.
    static ref BUILT_FOR: Network =
        Network::parse(include_str!("../../../seeds/default-network.txt").trim())
            .expect("the compiled-in default network is valid");

}

pub struct RuntimeService {
    seed: BootstrapSeed,
    seed_hash: String,
}

impl RuntimeService {
    pub fn init_global_instance(mainnet_seed_file_path: String) {
        let mut instance = RUNTIME_INSTANCE.lock().unwrap();
        match RuntimeService::new(&mainnet_seed_file_path) {
            Ok(service) => *instance = Some(service),
            Err(e) => {
                log::warn!(
                    "Failed to load mainnet seed from '{}': {}. RuntimeService will not be available.",
                    mainnet_seed_file_path, e
                );
            }
        }
    }

    fn new(mainnet_seed_file_path: &str) -> Result<RuntimeService, deno_core::anyhow::Error> {
        let mut file = File::open(mainnet_seed_file_path).map_err(|e| {
            deno_core::anyhow::anyhow!("Cannot open seed file '{}': {}", mainnet_seed_file_path, e)
        })?;
        let mut contents = String::new();
        file.read_to_string(&mut contents)
            .map_err(|e| deno_core::anyhow::anyhow!("Cannot read seed file: {}", e))?;
        let mut seed: BootstrapSeed = serde_json::from_str(&contents)
            .map_err(|e| deno_core::anyhow::anyhow!("Cannot parse seed file: {}", e))?;

        let embedded: BootstrapSeed = serde_json::from_str(embedded_seed(selected_network()))?;
        // One-release compatibility for older seed files: new fields inherit the selected
        // network, never another network. The hash still identifies the actual file's JSON.
        if seed.holochain_bootstrap.is_empty() {
            seed.holochain_bootstrap = embedded.holochain_bootstrap;
        }
        if seed.holochain_relay.is_empty() {
            seed.holochain_relay = embedded.holochain_relay;
        }
        if seed.hosting_index.is_empty() {
            seed.hosting_index = embedded.hosting_index;
        }
        if seed.link_server.is_empty() {
            seed.link_server = embedded.link_server;
        }
        if seed.bootstrap_store_gateway.is_empty() {
            seed.bootstrap_store_gateway = embedded.bootstrap_store_gateway;
        }
        if seed.unyt_trusted_signers.is_empty() {
            seed.unyt_trusted_signers = embedded.unyt_trusted_signers;
        }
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

    /// The seed's identity store. A seed without `identityStore` (a seed file written before the
    /// field existed, which an upgrade without `init` keeps) means the store of the network this
    /// process selected: that network's compiled-in seed. Production always uses its
    /// compiled-in store, whatever the loaded seed names. `None` only when neither names one.
    pub fn identity_store(&self) -> Option<IdentityStoreSeed> {
        store_for(
            selected_network(),
            self.seed.identity_store.as_ref(),
            serde_json::from_str::<BootstrapSeed>(embedded_seed(selected_network()))
                .expect("embedded seed parses")
                .identity_store
                .as_ref(),
        )
    }

    /// The loaded seed's identity store ([`RuntimeService::identity_store`]); `None` when no
    /// seed names one or no seed is loaded (the service did not start).
    pub fn seed_identity_store() -> Option<IdentityStoreSeed> {
        RUNTIME_INSTANCE
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .as_ref()
            .and_then(|service| service.identity_store())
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

    pub fn get_direct_message_language(&self) -> String {
        self.seed.direct_message_language.clone()
    }

    pub fn get_trusted_agents(&self) -> Vec<String> {
        let mut trusted_agents: Vec<String> = self.seed.trusted_agents.clone();
        let mut stored_agents = crate::db_backend::db_backend()
            .get_all_trusted_agents()
            .map_err(|e| e.to_string())
            .unwrap_or_default();
        trusted_agents.push(did());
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

    #[test]
    fn production_and_staging_refuse_transport_and_trust_environment() {
        for key in [
            "AD4M_HC_BOOTSTRAP_URL",
            "AD4M_HC_RELAY_URL",
            "AD4M_HC_PROXY_URL",
            "AD4M_UNYT_TRUSTED_SIGNERS",
        ] {
            for network in [Network::Production, Network::Staging] {
                let result =
                    check_environment_for(network, |k| (k == key).then(|| "override".to_string()));
                assert!(result.unwrap_err().contains(key));
            }
            assert!(check_environment_for(Network::Development, |k| (k == key)
                .then(|| "override".to_string()))
            .is_ok());
        }
        assert!(check_environment_for(Network::Production, |_| None).is_ok());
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
    fn runtime_descriptor_reports_network_hash_and_services() {
        let info = network_info();
        assert_eq!(info["network"], selected_network().as_str());
        assert!(info["seedHash"].as_str().unwrap().starts_with("sha256:"));
        for field in [
            "holochainBootstrap",
            "holochainRelay",
            "hostingIndex",
            "linkServer",
            "bootstrapStoreGateway",
        ] {
            assert!(
                info[field].as_str().is_some_and(|url| !url.is_empty()),
                "{field}"
            );
        }
        assert!(info["unytTrustedSigners"].is_array());
    }

    #[test]
    fn all_three_embedded_seeds_are_complete_and_distinct() {
        let mut hashes = std::collections::HashSet::new();
        for network in [Network::Development, Network::Staging, Network::Production] {
            let text = embedded_seed(network);
            let seed: BootstrapSeed = serde_json::from_str(text).unwrap();
            assert_eq!(seed.network, network);
            assert!(!seed.holochain_bootstrap.is_empty());
            assert!(!seed.holochain_relay.is_empty());
            assert!(!seed.hosting_index.is_empty());
            assert!(!seed.unyt_trusted_signers.is_empty());
            assert!(hashes.insert(seed_hash(text).unwrap()));
        }
    }

    /// A seed without `network` is staging's; every network survives a round trip, and the
    /// committed seed is development's.
    #[test]
    fn the_network_of_a_seed_defaults_to_staging_and_round_trips() {
        let committed: BootstrapSeed = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
        assert_eq!(committed.network, Network::Development);
        let mut value: serde_json::Value = serde_json::to_value(&committed).unwrap();
        assert_eq!(value["network"], "development");
        for network in [Network::Development, Network::Production] {
            value["network"] = network.as_str().into();
            let seed: BootstrapSeed = serde_json::from_value(value.clone()).unwrap();
            assert_eq!(seed.network, network);
            assert_eq!(
                serde_json::to_value(&seed).unwrap()["network"],
                network.as_str()
            );
        }
        value.as_object_mut().unwrap().remove("network");
        let old: BootstrapSeed = serde_json::from_value(value).unwrap();
        assert_eq!(old.network, Network::Staging);
        assert!(
            serde_json::to_value(&old).unwrap().get("network").is_none(),
            "staging is the absent field"
        );
    }

    #[test]
    fn a_seed_of_another_network_than_the_build_is_refused() {
        let built_for = built_for();
        let mut seed: BootstrapSeed = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
        assert_eq!(check_seed(&seed, "seed"), Ok(()));
        for other in [Network::Development, Network::Staging, Network::Production] {
            if other == built_for {
                continue;
            }
            seed.network = other;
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
            store_for(Network::Production, Some(&other), Some(&embedded)),
            Some(embedded.clone())
        );
        assert_eq!(
            store_for(Network::Production, None, Some(&embedded)),
            Some(embedded.clone())
        );
        assert_eq!(
            store_for(Network::Staging, Some(&other), Some(&embedded)),
            Some(other.clone())
        );
        assert_eq!(
            store_for(Network::Staging, None, Some(&embedded)),
            Some(embedded.clone())
        );
        assert_eq!(
            store_for(Network::Development, Some(&other), Some(&embedded)),
            Some(other)
        );
        assert_eq!(
            store_for(Network::Development, None, Some(&embedded)),
            Some(embedded)
        );
    }

    /// The seed this build writes at `init` names its network's identity store
    /// (`https://store.ad4m.dev`) with a key the executor can match against a signed head.
    #[test]
    fn the_embedded_seed_names_the_networks_identity_store() {
        let seed: BootstrapSeed = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
        let store = seed
            .identity_store
            .expect("the seed names an identity store");
        assert_eq!(
            store,
            IdentityStoreSeed {
                url: "https://store-dev.coasys.app".into(),
                keys: vec!["z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj".into()],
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

    /// A seed without `identityStore` (every seed written before the field) parses, names no
    /// store itself, and writes no `identityStore` back.
    #[test]
    fn a_seed_without_an_identity_store_parses_and_round_trips() {
        let json = serde_json::json!({
            "trustedAgents": [], "knownLinkLanguages": [], "directMessageLanguage": "",
            "agentLanguage": "", "perspectiveLanguage": "", "neighbourhoodLanguage": "",
            "languageLanguageBundle": "",
        });
        let parsed: BootstrapSeed = serde_json::from_value(json.clone()).unwrap();
        assert_eq!(parsed.identity_store, None);
        assert_eq!(serde_json::to_value(&parsed).unwrap(), json);
    }

    /// An `identityStore` without its URL or its keys is refused: a seed must name the keys of
    /// the store it names. A field this build does not know (a newer seed's) is ignored.
    #[test]
    fn an_identity_store_needs_its_url_and_keys() {
        let seed = |store: serde_json::Value| {
            serde_json::from_value::<BootstrapSeed>(serde_json::json!({
                "trustedAgents": [], "knownLinkLanguages": [], "directMessageLanguage": "",
                "agentLanguage": "", "perspectiveLanguage": "", "neighbourhoodLanguage": "",
                "languageLanguageBundle": "", "identityStore": store,
            }))
        };
        assert!(seed(serde_json::json!({ "url": "https://s" })).is_err());
        assert!(seed(serde_json::json!({ "keys": [] })).is_err());
        assert_eq!(
            seed(serde_json::json!({ "url": "https://s", "keys": ["z6MkA"], "since": 3 }))
                .expect("a newer seed's identityStore parses")
                .identity_store,
            Some(IdentityStoreSeed {
                url: "https://s".into(),
                keys: vec!["z6MkA".into()],
            })
        );
        assert_eq!(
            seed(serde_json::json!({ "url": "https://s", "keys": ["z6MkA"] }))
                .unwrap()
                .identity_store,
            Some(IdentityStoreSeed {
                url: "https://s".into(),
                keys: vec!["z6MkA".into()],
            })
        );
    }

    /// A seed file without `identityStore` (written by an `init` before the field existed and
    /// kept on upgrade) gets the store of the network this executor was built for, the
    /// compiled-in seed's; a seed that names its own store keeps it.
    #[test]
    fn a_seed_file_without_an_identity_store_gets_the_compiled_in_seeds() {
        let embedded: BootstrapSeed = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
        let embedded = embedded
            .identity_store
            .expect("the compiled-in seed names a store");
        let dir = tempfile::tempdir().unwrap();
        let load = |name: &str, seed: serde_json::Value| {
            let path = dir.path().join(name);
            std::fs::write(&path, seed.to_string()).unwrap();
            RuntimeService::new(path.to_str().unwrap()).unwrap()
        };
        let mut seed = serde_json::json!({
            "trustedAgents": [], "knownLinkLanguages": [], "directMessageLanguage": "",
            "agentLanguage": "", "perspectiveLanguage": "", "neighbourhoodLanguage": "",
            "languageLanguageBundle": "",
        });
        assert_eq!(
            load("old.seed", seed.clone()).identity_store(),
            Some(embedded)
        );

        seed["identityStore"] = serde_json::json!({ "url": "https://other", "keys": ["z6MkO"] });
        assert_eq!(
            load("other.seed", seed).identity_store(),
            Some(IdentityStoreSeed {
                url: "https://other".into(),
                keys: vec!["z6MkO".into()],
            })
        );
    }
}
