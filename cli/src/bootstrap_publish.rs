use ad4m_client::Ad4mClient;
use colour::green_ln;
use serde::{Deserialize, Serialize};
use std::fs;
use std::process::exit;

/// The seed type the executor reads, so a written seed always parses there.
pub use rust_executor::runtime_service::{BootstrapSeed, IdentityStoreSeed};

#[derive(Debug, Serialize, Deserialize, Clone)]
pub struct SeedProto {
    #[serde(rename = "languageLanguageRef")]
    pub language_language_ref: String,
    #[serde(rename = "linkLanguages")]
    pub link_languages: Vec<LanguageInstance>,
    #[serde(rename = "agentLanguage")]
    pub agent_language: LanguageInstance,
    #[serde(rename = "neighbourhoodLanguage")]
    pub neighbourhood_language: LanguageInstance,
    #[serde(rename = "perspectiveLanguage")]
    pub perspective_language: LanguageInstance,
    #[serde(rename = "alsoPublish")]
    pub also_publish: Vec<LanguageInstance>,
    /// The seed's `trustedAgents`. The publishing agent must be one of them.
    /// Without the field the seed trusts only the publishing agent.
    #[serde(rename = "trustedAgents", default)]
    pub trusted_agents: Vec<String>,
    /// The files the seed is written to, relative to the working directory.
    #[serde(rename = "seedOutputs", default = "default_seed_outputs")]
    pub seed_outputs: Vec<String>,
    /// The seed's `identityStore`: the network's identity store, copied into the seed as
    /// given. Absent: the network has no store.
    #[serde(
        rename = "identityStore",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub identity_store: Option<IdentityStoreSeed>,
}

fn default_seed_outputs() -> Vec<String> {
    vec!["mainnet_seed.json".to_string()]
}

/// A publish has to write the seed somewhere: the languages it publishes can't
/// be taken back, so a proto with an empty `seedOutputs` is an error.
pub fn check_seed_outputs(outputs: &[String]) -> Result<(), String> {
    if outputs.is_empty() {
        return Err(
            "the seed proto's seedOutputs is empty: the published languages would be in no seed"
                .to_string(),
        );
    }
    Ok(())
}

/// The text of the seed a publish writes: the `published` languages and trusted agents, with
/// the proto's `identityStore` and the network of this build (a seed with no `network` reads as
/// staging, so a development build's publish would otherwise turn the committed seed into
/// staging's).
pub fn seed_text(proto: &SeedProto, published: &BootstrapSeed) -> String {
    // The network's services (bootstrap, relay, hosting index, link server, gateway, Unyt
    // signers) come from the compiled-in seed of the selected network: a publish replaces the
    // languages and agents, never where the network lives.
    let network = rust_executor::runtime_service::selected_network();
    let base = serde_json::from_str::<BootstrapSeed>(
        rust_executor::runtime_service::embedded_seed(network),
    )
    .expect("the compiled-in seed parses");
    let seed = BootstrapSeed {
        trusted_agents: published.trusted_agents.clone(),
        known_link_languages: published.known_link_languages.clone(),
        direct_message_language: published.direct_message_language.clone(),
        agent_language: published.agent_language.clone(),
        perspective_language: published.perspective_language.clone(),
        neighbourhood_language: published.neighbourhood_language.clone(),
        language_language_bundle: published.language_language_bundle.clone(),
        identity_store: proto.identity_store.clone(),
        network,
        ..base
    };
    serde_json::to_string_pretty(&seed).expect("a seed serialises")
}

/// The seed's `trustedAgents` for a publish signed by `publisher`. Every
/// language in the seed is signed by the publisher, and a node installs only
/// languages signed by a trusted agent, so a list without the publisher is an
/// error.
pub fn seed_trusted_agents(proto: &[String], publisher: &str) -> Result<Vec<String>, String> {
    if proto.is_empty() {
        return Ok(vec![publisher.to_string()]);
    }
    if !proto.iter().any(|did| did == publisher) {
        return Err(format!(
            "the publishing agent {publisher} is not in the seed proto's trustedAgents {proto:?}: \
             nodes would refuse every language it publishes"
        ));
    }
    Ok(proto.to_vec())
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
    // taken back.
    if let Err(error) = check_seed_outputs(&seed_proto.seed_outputs) {
        colour::red_ln!("Not publishing: {}", error);
        exit(1);
    }
    let trusted_agents = match seed_trusted_agents(
        &seed_proto.trusted_agents,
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
        seed_proto.perspective_language.clone(),
        seed_proto.neighbourhood_language.clone(),
    ];

    let mut bootstrap_seed = BootstrapSeed {
        trusted_agents,
        known_link_languages: vec![],
        language_language_bundle,
        direct_message_language: String::from(""),
        agent_language: String::from(""),
        perspective_language: String::from(""),
        neighbourhood_language: String::from(""),
        identity_store: None,
        network: Default::default(),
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
                .perspective_language
                .clone_from(&publish_result.address),
            2 => bootstrap_seed
                .neighbourhood_language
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
    let bootstrap_seed_json = seed_text(&seed_proto, &bootstrap_seed);
    for output in &seed_proto.seed_outputs {
        fs::write(output, &bootstrap_seed_json).unwrap();
        green_ln!("Bootstrap seed saved to {}", output);
    }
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
    fn an_empty_seed_outputs_list_is_refused() {
        assert!(check_seed_outputs(&[]).is_err());
        assert!(check_seed_outputs(&["mainnet_seed.json".to_string()]).is_ok());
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

    /// The repo's seed proto writes both seed copies with the trusted agents
    /// and the identity store of the committed seed, so a publish keeps them.
    /// `globals.rs` compiles the `rust-executor/src` copy into the binary.
    #[test]
    fn the_repo_seed_proto_matches_the_committed_seed() {
        let proto = repo_proto();
        let seed: BootstrapSeed =
            serde_json::from_str(include_str!("../../rust-executor/src/mainnet_seed.json"))
                .unwrap();
        assert_eq!(proto.trusted_agents, seed.trusted_agents);
        assert_eq!(proto.identity_store, seed.identity_store);
        assert_eq!(
            proto.identity_store,
            Some(IdentityStoreSeed {
                url: "https://store.ad4m.dev".into(),
                keys: vec!["z6MkhPbF9K34GSKpCo9n7XVdAoCctP2Kw7SNJeRWLx7bu9Fj".into()],
            })
        );
        assert_eq!(
            proto.seed_outputs,
            vec![
                "mainnet_seed.json",
                "../rust-executor/src/mainnet_seed.json"
            ]
        );
    }

    /// Publishing preserves language material and the proto's explicit identity store, but
    /// adds the selected network's services instead of reproducing the legacy JSON bytes.
    #[test]
    fn a_publish_preserves_languages_and_selected_network_services() {
        let published: BootstrapSeed =
            serde_json::from_str(include_str!("../../rust-executor/src/mainnet_seed.json"))
                .unwrap();
        let written: BootstrapSeed =
            serde_json::from_str(&seed_text(&repo_proto(), &published)).unwrap();
        let network = rust_executor::runtime_service::selected_network();
        let profile: BootstrapSeed =
            serde_json::from_str(rust_executor::runtime_service::embedded_seed(network)).unwrap();
        assert_eq!(written.network, network);
        assert_eq!(written.identity_store, repo_proto().identity_store);
        assert_eq!(written.trusted_agents, published.trusted_agents);
        assert_eq!(written.known_link_languages, published.known_link_languages);
        assert_eq!(written.agent_language, published.agent_language);
        assert_eq!(
            written.language_language_bundle,
            published.language_language_bundle
        );
        assert_eq!(written.holochain_bootstrap, profile.holochain_bootstrap);
        assert_eq!(written.holochain_relay, profile.holochain_relay);
        assert_eq!(written.hosting_index, profile.hosting_index);
        assert_eq!(written.unyt_trusted_signers, profile.unyt_trusted_signers);
    }

    #[test]
    fn both_seed_copies_are_the_same() {
        assert_eq!(
            include_str!("../mainnet_seed.json"),
            include_str!("../../rust-executor/src/mainnet_seed.json")
        );
    }
}
