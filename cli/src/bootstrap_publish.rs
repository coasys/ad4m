use ad4m_client::Ad4mClient;
use colour::green_ln;
use serde::{Deserialize, Serialize};
use std::fs;
use std::process::exit;

/// The seed type the executor reads, so a written seed always parses there.
pub use rust_executor::runtime_service::BootstrapSeed;

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct SeedProto {
    #[serde(rename = "languageLanguageRef")]
    pub language_language_ref: String,
    #[serde(rename = "linkLanguages")]
    pub link_languages: Vec<LanguageInstance>,
    #[serde(rename = "agentLanguage")]
    pub agent_language: LanguageInstance,
    #[serde(rename = "directMessageLanguage")]
    pub direct_message_language: LanguageInstance,
    #[serde(rename = "neighbourhoodLanguage")]
    pub neighbourhood_language: LanguageInstance,
    #[serde(rename = "perspectiveLanguage")]
    pub perspective_language: LanguageInstance,
    #[serde(rename = "fileStorageLanguage")]
    pub file_storage_language: LanguageInstance,
    #[serde(rename = "alsoPublish")]
    pub also_publish: Vec<LanguageInstance>,
}

/// The file a publish on `universe` writes its seed to, relative to the working directory
/// (`cli/`): that universe's own seed. The `local` universe has none: its languages are the
/// plain-JS ones of `bootstrap-languages/local`, and `scripts/build-universe-seeds.mjs`
/// writes its seed from them.
pub fn seed_output_path(universe: ad4m_ldk::universe::Universe) -> Result<String, String> {
    if universe == ad4m_ldk::universe::Universe::Local {
        return Err(
            "the local universe's seed is written by scripts/build-universe-seeds.mjs from \
             bootstrap-languages/local, not by a publish"
                .to_string(),
        );
    }
    Ok(format!("../seeds/{}.json", universe.as_str()))
}

/// The text of the seed a publish writes: the `published` languages and trusted agents, and
/// the universe of this build. The services and the identity store come from the compiled-in
/// seed of the selected universe — `seeds/` is the one source of them, never the proto.
pub fn seed_text(published: &BootstrapSeed) -> String {
    // The universe's services (bootstrap, relay, hosting index, link server, gateway, Unyt
    // signers, identity store) come from the compiled-in seed of the selected universe: a
    // publish replaces the languages and agents, never where the universe lives.
    let universe = rust_executor::runtime_service::selected_universe();
    let base = serde_json::from_str::<BootstrapSeed>(
        rust_executor::runtime_service::embedded_seed(universe),
    )
    .expect("the compiled-in seed parses");
    let seed = BootstrapSeed {
        trusted_agents: published.trusted_agents.clone(),
        known_link_languages: published.known_link_languages.clone(),
        direct_message_language: published.direct_message_language.clone(),
        agent_language: published.agent_language.clone(),
        perspective_language: published.perspective_language.clone(),
        neighbourhood_language: published.neighbourhood_language.clone(),
        file_storage_language: published.file_storage_language.clone(),
        language_language_bundle: published.language_language_bundle.clone(),
        universe,
        ..base
    };
    serde_json::to_string_pretty(&seed).expect("a seed serialises")
}

/// The seed's `trustedAgents` for a publish signed by `publisher` on a universe whose seed
/// trusts `universe_agents` (`universes.json`). Every language in the seed is signed by the
/// publisher, and an executor installs only languages signed by a trusted agent, so a list
/// without the publisher is an error. A universe that names no agent yet trusts the
/// publisher.
pub fn seed_trusted_agents(
    universe_agents: &[String],
    publisher: &str,
) -> Result<Vec<String>, String> {
    if universe_agents.is_empty() {
        return Ok(vec![publisher.to_string()]);
    }
    if !universe_agents.iter().any(|did| did == publisher) {
        return Err(format!(
            "the publishing agent {publisher} is not in the universe's trustedAgents \
             {universe_agents:?}: executors would refuse every language it publishes"
        ));
    }
    Ok(universe_agents.to_vec())
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct ProtoMeta {
    pub name: String,
    pub description: String,
    #[serde(rename = "sourceCodeLink")]
    pub source_code_link: String,
    #[serde(rename = "possibleTemplateParams")]
    pub possible_template_params: Vec<String>,
}

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct LanguageInstance {
    meta: ProtoMeta,
    resource: String,
}

//Generates an ad4m client, unlocks the agent and then publishes the languages found in the seed proto.
//After that it will generate a new bootstrap seed and save to the current directory
pub async fn start_publishing(
    admin_credential: String,
    passphrase: String,
    seed_proto: SeedProto,
    language_language_bundle: String,
) {
    let ad4m_client = Ad4mClient::connect("http://localhost:12000".to_string(), admin_credential)
        .await
        .expect("could not connect to executor");

    let agent = ad4m_client
        .agent
        .unlock(passphrase, true)
        .await
        .expect("could not unlock agent");

    if let Some(error) = agent.error {
        println!("Error unlocking agent: {}", error);
        exit(1);
    }

    green_ln!("Unlocked agent\n");

    // Checked before anything is published: a published language can't be
    // taken back. The universe is the selected one (`--universe`, `AD4M_UNIVERSE`); its seed is
    // where the languages go and its `trustedAgents` are who may sign them.
    let universe = rust_executor::runtime_service::selected_universe();
    let seed_output = match seed_output_path(universe) {
        Ok(path) => path,
        Err(error) => {
            colour::red_ln!("Not publishing: {}", error);
            exit(1);
        }
    };
    let universe_agents = serde_json::from_str::<BootstrapSeed>(
        rust_executor::runtime_service::embedded_seed(universe),
    )
    .expect("the compiled-in seed parses")
    .trusted_agents;
    let trusted_agents = match seed_trusted_agents(
        &universe_agents,
        &agent.did.expect("an unlocked agent has a DID"),
    ) {
        Ok(trusted_agents) => trusted_agents,
        Err(error) => {
            colour::red_ln!("Not publishing: {}", error);
            exit(1);
        }
    };

    let languages = vec![
        seed_proto.agent_language.clone(),
        seed_proto.direct_message_language.clone(),
        seed_proto.perspective_language.clone(),
        seed_proto.neighbourhood_language.clone(),
        seed_proto.file_storage_language.clone(),
    ];

    let mut bootstrap_seed = BootstrapSeed {
        trusted_agents,
        known_link_languages: vec![],
        language_language_bundle,
        direct_message_language: String::from(""),
        agent_language: String::from(""),
        perspective_language: String::from(""),
        neighbourhood_language: String::from(""),
        file_storage_language: String::from(""),
        ..Default::default()
    };

    //Publish the core bootstrap languages
    for (i, language) in languages.into_iter().enumerate() {
        let publish_result = ad4m_client
            .languages
            .publish(
                language.resource,
                Some(language.meta.name.clone()),
                Some(language.meta.description),
                Some(language.meta.possible_template_params),
                Some(language.meta.source_code_link),
            )
            .await
            .expect("Could not publish language");

        match i {
            0 => bootstrap_seed
                .agent_language
                .clone_from(&publish_result.address),
            1 => bootstrap_seed
                .direct_message_language
                .clone_from(&publish_result.address),
            2 => bootstrap_seed
                .perspective_language
                .clone_from(&publish_result.address),
            3 => bootstrap_seed
                .neighbourhood_language
                .clone_from(&publish_result.address),
            4 => bootstrap_seed
                .file_storage_language
                .clone_from(&publish_result.address),
            _ => (),
        }
        green_ln!(
            "Published core bootstrap language: {} at address: {}\n",
            language.meta.name,
            publish_result.address
        );
    }

    //Publish the link languages
    for language in seed_proto.link_languages.clone() {
        let publish_result = ad4m_client
            .languages
            .publish(
                language.resource,
                Some(language.meta.name.clone()),
                Some(language.meta.description),
                Some(language.meta.possible_template_params),
                Some(language.meta.source_code_link),
            )
            .await
            .expect("Could not publish language");
        bootstrap_seed
            .known_link_languages
            .push(publish_result.address.clone());
        green_ln!(
            "Published link language: {} at address: {}",
            language.meta.name,
            publish_result.address
        );
    }

    //Publish other supplied languages
    for language in seed_proto.also_publish.clone() {
        let publish_result = ad4m_client
            .languages
            .publish(
                language.resource,
                Some(language.meta.name.clone()),
                Some(language.meta.description),
                Some(language.meta.possible_template_params),
                Some(language.meta.source_code_link),
            )
            .await
            .expect("Could not publish language");
        green_ln!(
            "Also published language: {} at address: {}",
            language.meta.name,
            publish_result.address
        );
    }

    //Save the bootstrap seed
    let bootstrap_seed_json = seed_text(&bootstrap_seed);
    fs::write(&seed_output, &bootstrap_seed_json).unwrap();
    green_ln!("Bootstrap seed saved to {}", seed_output);
    green_ln!("\n\nBootstrap seed generated. Finishing...");
    exit(0);
}

#[cfg(test)]
mod tests {
    use super::*;

    const PUBLISHER: &str = "did:key:publisher";

    fn repo_proto() -> SeedProto {
        serde_json::from_str(include_str!("../seed_proto.json")).unwrap()
    }

    #[test]
    fn every_universe_publishes_into_its_own_seed_but_local() {
        use ad4m_ldk::universe::Universe;
        for universe in [
            Universe::Development,
            Universe::Staging,
            Universe::Production,
        ] {
            assert_eq!(
                seed_output_path(universe).unwrap(),
                format!("../seeds/{}.json", universe.as_str())
            );
        }
        let error = seed_output_path(Universe::Local).unwrap_err();
        assert!(error.contains("build-universe-seeds"), "{error}");
    }

    #[test]
    fn a_proto_without_trusted_agents_trusts_the_publisher() {
        assert_eq!(
            seed_trusted_agents(&[], PUBLISHER).unwrap(),
            vec![PUBLISHER]
        );
    }

    #[test]
    fn the_proto_list_is_kept_whole_when_it_holds_the_publisher() {
        let proto = vec!["did:key:other".to_string(), PUBLISHER.to_string()];
        assert_eq!(seed_trusted_agents(&proto, PUBLISHER).unwrap(), proto);
    }

    #[test]
    fn a_publisher_outside_the_proto_list_is_refused() {
        let proto = vec!["did:key:other".to_string()];
        let error = seed_trusted_agents(&proto, PUBLISHER).unwrap_err();
        assert!(error.contains(PUBLISHER), "{error}");
    }

    /// The repo's seed proto names languages only: the agents that sign them and the seed they
    /// land in come from the universe a publish runs on, never from the proto.
    #[test]
    fn the_repo_seed_proto_names_no_universe_values() {
        let value: serde_json::Value =
            serde_json::from_str(include_str!("../seed_proto.json")).unwrap();
        for field in ["trustedAgents", "seedOutputs"] {
            assert!(value.get(field).is_none(), "the proto has {field}");
        }
        assert!(!repo_proto().link_languages.is_empty());
    }

    /// The seed's file storage language is the centralized one, and it is published once, as a
    /// system language: the proto's `alsoPublish` does not list it again.
    #[test]
    fn the_repo_seed_proto_names_the_centralized_file_storage_as_a_system_language() {
        let proto = repo_proto();
        assert!(proto
            .file_storage_language
            .resource
            .ends_with("/centralized-file-storage/build/bundle.js"));
        assert_eq!(proto.file_storage_language.meta.name, "fileStorageLanguage");
        assert!(proto.also_publish.iter().all(|language| language.resource
            != proto.file_storage_language.resource
            && language.meta.name != "fileStorageLanguage"));
    }

    /// Publishing preserves language material and the universe, but adds the selected
    /// universe's services and identity store — the proto names none.
    #[test]
    fn a_publish_preserves_languages_and_selected_universe_services() {
        let published: BootstrapSeed =
            serde_json::from_str(rust_executor::runtime_service::embedded_seed(
                ad4m_ldk::universe::Universe::Development,
            ))
            .unwrap();
        let written: BootstrapSeed = serde_json::from_str(&seed_text(&published)).unwrap();
        let universe = rust_executor::runtime_service::selected_universe();
        let profile: BootstrapSeed =
            serde_json::from_str(rust_executor::runtime_service::embedded_seed(universe)).unwrap();
        assert_eq!(written.universe, universe);
        assert_eq!(written.identity_store, profile.identity_store);
        assert_eq!(written.trusted_agents, published.trusted_agents);
        assert_eq!(written.known_link_languages, published.known_link_languages);
        assert_eq!(written.agent_language, published.agent_language);
        assert_eq!(
            written.file_storage_language,
            published.file_storage_language
        );
        assert!(!written.file_storage_language.is_empty());
        assert_eq!(
            written.language_language_bundle,
            published.language_language_bundle
        );
        assert_eq!(written.holochain_bootstrap, profile.holochain_bootstrap);
        assert_eq!(written.holochain_relay, profile.holochain_relay);
        assert_eq!(written.hosting_index, profile.hosting_index);
        assert_eq!(written.unyt_trusted_signers, profile.unyt_trusted_signers);
    }
}
