use std::io::Read;
use std::{fs::File, sync::Mutex};
pub(crate) mod notification_access;
pub mod runtime_service_extension;
use std::sync::Arc;

/// A network's bootstrap seed (`mainnet_seed.seed` in the data folder, written by `init`): its
/// system languages, the agents whose languages it installs, and its identity store.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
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
    /// The network this seed belongs to. Absent means staging: every seed written before the
    /// field existed. The committed seed names `development`, a staging release seals it as
    /// `staging`, and a production release writes `production` (and the production store) into
    /// the seed it compiles in. The executor refuses any other network's seed, and a production
    /// build any identity store setting ([`Network`]).
    #[serde(default, skip_serializing_if = "is_staging")]
    pub network: Network,
}

/// The network a build belongs to, fixed when it is built: the `network` of the seed compiled
/// in. There is no setting that changes it. A development or staging artifact never talks to the
/// production identity store, and a production artifact never to staging's, because the store
/// comes from the seed and a production build refuses any other source of one. Each network has
/// its own default data folder ([`Network::folder_suffix`]).
use ad4m_ldk::network::Network;

fn is_staging(network: &Network) -> bool {
    *network == Network::Staging
}

/// The network this executor was built for.
pub fn built_for() -> Network {
    *BUILT_FOR
}

/// Why `seed` may not run on this build: it belongs to another network. A seed file in a data
/// folder that another network's build wrote is such a seed.
pub fn check_seed(seed: &BootstrapSeed, source: &str) -> Result<(), String> {
    let built_for = built_for();
    if seed.network == built_for {
        return Ok(());
    }
    Err(format!(
        "{source} is a {} network seed, and this executor is a {} build: a build belongs to \
         one network and cannot run another's. Use the {} build for this data folder, or a \
         data folder of this network.",
        seed.network, built_for, seed.network,
    ))
}

/// What `init` and the language-language load say when `languageLanguageBundle`
/// has no source. An empty field would be saved as a 0-byte `bundle.js`, which
/// does not export `init()`.
pub(crate) const EMPTY_LANGUAGE_LANGUAGE_BUNDLE: &str = concat!(
    "seed field languageLanguageBundle is empty; ",
    "refusing to write a 0-byte bundle.js (the bundle does not export init())"
);

/// `languageLanguageBundle` was empty or only whitespace.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct EmptyLanguageLanguageBundle;

impl std::fmt::Display for EmptyLanguageLanguageBundle {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(EMPTY_LANGUAGE_LANGUAGE_BUNDLE)
    }
}

impl std::error::Error for EmptyLanguageLanguageBundle {}

/// `Ok` when `bundle` has source beyond whitespace.
pub(crate) fn require_language_language_bundle(
    bundle: &str,
) -> Result<(), EmptyLanguageLanguageBundle> {
    if bundle.trim().is_empty() {
        Err(EmptyLanguageLanguageBundle)
    } else {
        Ok(())
    }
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
    /// The network of the seed compiled in (`mainnet_seed.json`): the network this executor was
    /// built for. Parsed once; the seed is tested to parse.
    static ref BUILT_FOR: Network =
        serde_json::from_str::<BootstrapSeed>(crate::globals::MAINNET_JSON)
            .expect("the compiled-in mainnet_seed.json parses")
            .network;
    /// The identity store of the seed compiled in (`mainnet_seed.json`): the network this
    /// executor was built for. Parsed once; the seed is tested to parse.
    static ref EMBEDDED_IDENTITY_STORE: Option<IdentityStoreSeed> =
        serde_json::from_str::<BootstrapSeed>(crate::globals::MAINNET_JSON)
            .expect("the compiled-in mainnet_seed.json parses")
            .identity_store;
}

pub struct RuntimeService {
    seed: BootstrapSeed,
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
        let seed: BootstrapSeed = serde_json::from_str(&contents)
            .map_err(|e| deno_core::anyhow::anyhow!("Cannot parse seed file: {}", e))?;

        Ok(RuntimeService { seed })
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
    /// executor was built for: the compiled-in seed's. A production build always uses the
    /// compiled-in store, whatever the loaded seed names. `None` only when neither names one.
    pub fn identity_store(&self) -> Option<IdentityStoreSeed> {
        store_for(
            built_for(),
            self.seed.identity_store.as_ref(),
            EMBEDDED_IDENTITY_STORE.as_ref(),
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
                url: "https://store.ad4m.dev".into(),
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
