//! Join the HoloFuel network with a provision from the universe's identity services.
//!
//! Identity services (the seed's `identityServices`) hold the partner API key. `runtime.unytJoin
//! {email}` sends `POST {identityServices}/api/unyt/join {agentKey, email, did, audience,
//! issuedAt}` ([`JoinBody`]: `did` is the identity of the main agent's membrane pass, `audience`
//! the seed's `identityServices`, `issuedAt` unix seconds) with the main agent's membrane and
//! [`AGENT_SIGNATURE_HEADER`], the Unyt agent key's Ed25519 signature (made in lair) of the exact
//! body bytes sent ([`request_provision`]). A membrane shows only that a vouched identity stands
//! behind a request, and any language can get one; the signature shows that the sender holds the
//! agent key, so nobody joins a key they do not hold. Identity services check the signature
//! (`agent-signature-invalid`) and that the Coasys ID was vouched with that email, ask the Unyt
//! joining service for this executor's Unyt agent key and answer the
//! provision: `roles.alliance.{membrane_proof, dna_modifiers}` and `network_config`. The executor
//! never talks to the joining service itself, so it does not trust the answer blindly:
//!
//! 1. The proof's signer must be a joining-service signer this executor trusts (the MainNet
//!    signer, plus `AD4M_UNYT_TRUSTED_SIGNERS` for test networks), and the same key the DNA
//!    properties name. A provision cannot move us onto a network of identity services' choice.
//! 2. The ed25519 signature over the proof data must verify.
//! 3. The proof must be for our Unyt agent key and for the DNA hash the provision's modifiers
//!    give the bundled alliance DNA.
//!
//! Only then is the provision stored, in one setting ([`PROVISION_SETTING`]), so config and
//! proof can never disagree.
//!
//! Process boundaries (identity services are not the executor):
//! ```text
//! CLIENT (CLI / UI)        EXECUTOR                    IDENTITY SERVICES        UNYT JOINING SERVICE
//!                                                      seed identityServices    1-0-0-joining.unyt.co
//! runtime.unytJoin ------> Unyt agent key +
//!   {email, replace}       main agent's membrane ----> membrane, agent
//!                          POST /api/unyt/join          signature + vouched
//!                            {agentKey, email, did,     email checked
//!                             audience, issuedAt}       partner key held here -> delegated_verification
//!                            X-Unyt-Agent-Signature
//!                          provision <---------------- provision <------------ signed membrane proof
//!                            roles.alliance.{membrane_proof,dna_modifiers} + network_config
//!
//!                          EXECUTOR                    CONDUCTOR
//!                          verify pinned signer,
//!                          signature, agent key, DNA
//!                          store unyt_joining_provision
//!                          background install ------> alliance app
//!                          conductor start ----------> per-space override:
//!                                                      bootstrap/relay + hc-auth
//!                                                      for this Unyt DNA only
//! ```
//! Identity services alone talk to the joining service using their partner credential; the
//! client and executor never receive that credential. An executor whose main agent has no
//! Coasys ID (no membrane) is refused before any request. The executor independently
//! authenticates the proof. Network URLs are taken from the joining service's `network_config`;
//! the proof does not sign them yet, so a host outside `unyt.co` gets a loud warning (still
//! used), and a URL the provision leaves out comes from the pinned set.
//!
//! Joining starts the alliance install in the background, not a transfer of funds. Once
//! ready, the service automatically handles payment signals and polls tracked payments and
//! pending settlements. The atomic credit-and-complete transaction deduplicates settlement
//! retries; joining alone does not send a payment or enable paid hosting.

use base64::Engine;
use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use ed25519_dalek::{Signer, SigningKey};
use holochain::prelude::{AgentPubKey, DnaHash};
use serde::{Deserialize, Serialize};
use serde_json::Value as JsonValue;

use crate::unyt_service::JoiningConfig;
use ad4m_ldk::universe::Universe;

/// The DB setting that holds the joining config and the membrane proof together.
pub const PROVISION_SETTING: &str = "unyt_joining_provision";

/// Extra trusted joining-service signers, comma-separated (test networks only).
pub const TRUSTED_SIGNERS_ENV: &str = "AD4M_UNYT_TRUSTED_SIGNERS";
/// The fallback network URLs of a test network (a signer from [`TRUSTED_SIGNERS_ENV`]), set by
/// the operator. They fill only a URL the provision's `network_config` leaves out.
pub const TEST_BOOTSTRAP_URL_ENV: &str = "AD4M_UNYT_BOOTSTRAP_URL";
pub const TEST_RELAY_URL_ENV: &str = "AD4M_UNYT_RELAY_URL";
pub const TEST_AUTH_URL_ENV: &str = "AD4M_UNYT_AUTH_URL";

/// Operator override for one pinned MainNet URL. Unset, or blank, keeps the pinned value.
/// `GET /v1/info` publishes the seed and the keys, not `network_config`. The provision
/// route that does publish the URLs requires the partner key.
pub const MAINNET_BOOTSTRAP_URL_ENV: &str = "AD4M_UNYT_MAINNET_BOOTSTRAP_URL";
pub const MAINNET_RELAY_URL_ENV: &str = "AD4M_UNYT_MAINNET_RELAY_URL";
pub const MAINNET_AUTH_URL_ENV: &str = "AD4M_UNYT_MAINNET_AUTH_URL";

fn nonempty(value: Option<String>) -> Option<String> {
    value
        .map(|v| v.trim().to_string())
        .filter(|v| !v.is_empty())
}

/// MainNet bootstrap, relay and auth URLs. `lookup` reads one variable; production
/// passes `|k| std::env::var(k).ok()`. A missing or blank value keeps the pinned URL.
pub fn mainnet_network_urls(lookup: impl Fn(&str) -> Option<String>) -> (String, String, String) {
    let pinned = JoiningConfig::mainnet();
    (
        nonempty(lookup(MAINNET_BOOTSTRAP_URL_ENV)).unwrap_or(pinned.bootstrap_url),
        nonempty(lookup(MAINNET_RELAY_URL_ENV)).unwrap_or(pinned.relay_url),
        nonempty(lookup(MAINNET_AUTH_URL_ENV)).unwrap_or(pinned.auth_server_url),
    )
}

/// The Unyt network URLs a signer's provisions fall back to, per field. `bootstrap` and
/// `relay` are required for a join: the provision's `network_config` or this set must
/// supply them. `auth` may stay `None`: it resolves to an empty auth URL, a network with
/// no hc-auth server, which only a development or local universe joins.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct NetworkUrls {
    pub bootstrap: Option<String>,
    pub relay: Option<String>,
    pub auth: Option<String>,
}

/// The fallback network URLs for proofs of `signer`. `lookup` reads one variable;
/// production passes `|k| std::env::var(k).ok()`. The MainNet signer gets
/// [`mainnet_network_urls`] (pinned, unless that variable is set and non-blank). A test
/// signer gets the operator's three URLs when all are set (`lookup` is already checked:
/// [`checked_env_lookup`] refuses them outside development/local), else each URL the
/// universe seed sets (`seed_urls`; a seed may set only some, e.g. just `unytAuthUrl`).
/// These fill only a field the provision leaves out (its `network_config` comes first).
pub fn network_urls_for_signer(
    signer: &str,
    lookup: impl Fn(&str) -> Option<String>,
    seed_urls: NetworkUrls,
) -> NetworkUrls {
    let mainnet = JoiningConfig::mainnet();
    if signer == mainnet.joining_server_signer {
        let (bootstrap, relay, auth) = mainnet_network_urls(lookup);
        return NetworkUrls {
            bootstrap: Some(bootstrap),
            relay: Some(relay),
            auth: Some(auth),
        };
    }
    // The environment's three are all-or-nothing: a half-set override cannot half-fill a
    // provision. Unset, each seed field applies on its own.
    let env = || {
        Some(NetworkUrls {
            bootstrap: Some(nonempty(lookup(TEST_BOOTSTRAP_URL_ENV))?),
            relay: Some(nonempty(lookup(TEST_RELAY_URL_ENV))?),
            auth: Some(nonempty(lookup(TEST_AUTH_URL_ENV))?),
        })
    };
    env().unwrap_or(seed_urls)
}

/// A provision that passed [`authenticate_provision`]: what the install needs, written as one value.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct StoredProvision {
    pub config: JoiningConfig,
    /// Base64 (standard) msgpack `MembraneProofEnvelope`.
    pub membrane_proof: String,
    /// The DNA hash the proof is for, equal to the hash the config gives the bundled DNA.
    pub dna_hash: String,
    /// The Unyt agent key the proof is for.
    pub agent_key: String,
}

/// Every environment variable that overrides Unyt trust or network URLs.
pub const ENV_OVERRIDES: [&str; 7] = [
    TRUSTED_SIGNERS_ENV,
    TEST_BOOTSTRAP_URL_ENV,
    TEST_RELAY_URL_ENV,
    TEST_AUTH_URL_ENV,
    MAINNET_BOOTSTRAP_URL_ENV,
    MAINNET_RELAY_URL_ENV,
    MAINNET_AUTH_URL_ENV,
];

/// The Unyt override variables `lookup` sees set (non-blank).
pub fn set_env_overrides(lookup: &impl Fn(&str) -> Option<String>) -> Vec<&'static str> {
    ENV_OVERRIDES
        .iter()
        .copied()
        .filter(|k| nonempty(lookup(k)).is_some())
        .collect()
}

/// Whether a build of this universe may take Unyt overrides from the environment. Only a development
/// build may (with a warning); staging and production refuse to join with any set, so a
/// released artifact trusts exactly the signers and URLs its seed names.
pub fn check_env_overrides(universe: Universe, set: &[&str]) -> Result<(), String> {
    if set.is_empty() {
        return Ok(());
    }
    if universe.accepts_overrides() {
        log::warn!(
            "Unyt environment overrides active on a development build: {}",
            set.join(", ")
        );
        return Ok(());
    }
    Err(format!(
        "{} set, and this is a {universe} universe: Unyt environment overrides are accepted only \
         by a development build. Unset them; trust and URLs come from the universe's seed.",
        set.join(", ")
    ))
}

/// The environment as a lookup for this executor's universe: the process environment after
/// [`check_env_overrides`] passed.
pub fn checked_env_lookup(universe: Universe) -> Result<impl Fn(&str) -> Option<String>, AnyError> {
    let lookup = |k: &str| std::env::var(k).ok();
    check_env_overrides(universe, &set_env_overrides(&lookup)).map_err(|e| anyhow!(e))?;
    Ok(lookup)
}

/// A seed entry that is not a real signer: blank, or the development seed's placeholder.
fn is_placeholder_signer(signer: &str) -> bool {
    let s = signer.trim();
    s.is_empty() || s.to_ascii_lowercase().contains("placeholder") || s.starts_with("TODO-")
}

/// The joining-service signers a build of this universe accepts proofs from: the seed's
/// `unytTrustedSigners`, replacing the old pinned MainNet signer. Placeholders are dropped, so a
/// seed naming none (the development seed) trusts no signer and every join fails closed; there
/// is no fallback to a pinned key. A development build adds [`TRUSTED_SIGNERS_ENV`] signers.
pub fn trusted_signers_for(
    universe: Universe,
    seed_signers: &[String],
    lookup: impl Fn(&str) -> Option<String>,
) -> Vec<String> {
    let mut signers: Vec<String> = seed_signers
        .iter()
        .filter(|s| !is_placeholder_signer(s))
        .map(|s| s.trim().to_string())
        .collect();
    if universe.accepts_overrides() {
        if let Some(extra) = nonempty(lookup(TRUSTED_SIGNERS_ENV)) {
            signers.extend(
                extra
                    .split(',')
                    .filter(|s| !is_placeholder_signer(s))
                    .map(|s| s.trim().to_string()),
            );
        }
    }
    signers
}

/// The joining-service signers this executor accepts proofs from ([`trusted_signers_for`] with
/// the active seed and the selected universe).
pub fn trusted_signers() -> Vec<String> {
    trusted_signers_for(
        crate::runtime_service::selected_universe(),
        &crate::runtime_service::active_seed().unyt_trusted_signers,
        |k| std::env::var(k).ok(),
    )
}

/// The decoded parts of a joining-service membrane proof
/// (`MembraneProofEnvelope { signature, data: MembraneProofData, signer }`, msgpack, named).
#[derive(Debug)]
pub struct ProofEnvelope {
    pub signature: Vec<u8>,
    pub signer: Vec<u8>,
    pub for_agent: Vec<u8>,
    pub dna_hash: Vec<u8>,
    /// The msgpack bytes of `data`, as signed.
    pub signed_bytes: Vec<u8>,
}

fn map_get<'a>(map: &'a rmpv::Value, key: &str) -> Option<&'a rmpv::Value> {
    map.as_map()?
        .iter()
        .find(|(k, _)| k.as_str() == Some(key))
        .map(|(_, v)| v)
}

fn bytes_of(v: Option<&rmpv::Value>, what: &str) -> Result<Vec<u8>, AnyError> {
    match v {
        Some(rmpv::Value::Binary(b)) => Ok(b.clone()),
        // A serializer that writes byte arrays as int arrays.
        Some(rmpv::Value::Array(items)) => items
            .iter()
            .map(|i| {
                i.as_u64()
                    .and_then(|n| u8::try_from(n).ok())
                    .ok_or_else(|| anyhow!("membrane proof field {what} is not bytes"))
            })
            .collect(),
        _ => Err(anyhow!("membrane proof has no {what}")),
    }
}

/// Decode a base64 membrane proof.
pub fn decode_proof(proof_b64: &str) -> Result<ProofEnvelope, AnyError> {
    let raw = base64::engine::general_purpose::STANDARD
        .decode(proof_b64.trim())
        .map_err(|e| anyhow!("membrane proof is not base64: {e}"))?;
    let envelope = rmpv::decode::read_value(&mut raw.as_slice())
        .map_err(|e| anyhow!("membrane proof is not msgpack: {e}"))?;
    let data = map_get(&envelope, "data").ok_or_else(|| anyhow!("membrane proof has no data"))?;
    let mut signed_bytes = Vec::new();
    rmpv::encode::write_value(&mut signed_bytes, data)?;
    Ok(ProofEnvelope {
        signature: bytes_of(map_get(&envelope, "signature"), "signature")?,
        signer: bytes_of(map_get(&envelope, "signer"), "signer")?,
        for_agent: bytes_of(map_get(data, "for_agent"), "data.for_agent")?,
        dna_hash: bytes_of(map_get(data, "dna_hash"), "data.dna_hash")?,
        signed_bytes,
    })
}

/// Checks the proof's signature and binding: signed by `signer`, for `agent_key` and `dna_hash`.
pub fn verify_proof(
    proof_b64: &str,
    signer: &str,
    agent_key: &str,
    dna_hash: &str,
) -> Result<(), AnyError> {
    let env = decode_proof(proof_b64)?;
    let signer_key = AgentPubKey::try_from(signer)
        .map_err(|e| anyhow!("joining_server_signer {signer} is not an agent key: {e:?}"))?;
    if env.signer != signer_key.get_raw_39() {
        return Err(anyhow!(
            "membrane proof is signed by another key than the joining server signer {signer}"
        ));
    }
    let raw32: [u8; 32] = signer_key
        .get_raw_32()
        .try_into()
        .map_err(|_| anyhow!("signer key has no 32-byte core"))?;
    let verifying = ed25519_dalek::VerifyingKey::from_bytes(&raw32)
        .map_err(|e| anyhow!("signer key is not ed25519: {e}"))?;
    let sig_bytes: [u8; 64] = env
        .signature
        .as_slice()
        .try_into()
        .map_err(|_| anyhow!("membrane proof signature is not 64 bytes"))?;
    verifying
        .verify_strict(
            &env.signed_bytes,
            &ed25519_dalek::Signature::from_bytes(&sig_bytes),
        )
        .map_err(|_| anyhow!("membrane proof signature does not verify"))?;

    let agent = AgentPubKey::try_from(agent_key)
        .map_err(|e| anyhow!("agent key {agent_key} is invalid: {e:?}"))?;
    if env.for_agent != agent.get_raw_39() {
        return Err(anyhow!(
            "membrane proof is for another agent than this executor's Unyt key {agent_key}"
        ));
    }
    let dna =
        DnaHash::try_from(dna_hash).map_err(|e| anyhow!("DNA hash {dna_hash} invalid: {e:?}"))?;
    if env.dna_hash != dna.get_raw_39() {
        return Err(anyhow!(
            "membrane proof is for another DNA than {dna_hash} (the hash the provision's modifiers give)"
        ));
    }
    Ok(())
}

/// The domain the Unyt network services live under. A provision URL outside it still works,
/// with a loud warning: the proof does not sign `network_config` (yet), so such a URL can
/// only be told apart from a tampered one by the operator.
pub const UNYT_DOMAIN: &str = "unyt.co";

/// A network URL from a provision must parse and use https (http only for loopback). A host
/// outside [`UNYT_DOMAIN`] is logged as a warning, not refused.
fn check_network_url(key: &str, url: &str) -> Result<(), AnyError> {
    let parsed = url::Url::parse(url)
        .map_err(|e| anyhow!("the provision's network_config.{key} is not a URL: {e}"))?;
    let shown = crate::unyt_service::url_origin(url);
    let host = parsed.host_str().unwrap_or_default().to_ascii_lowercase();
    let loopback = host == "localhost" || host == "127.0.0.1" || host == "[::1]" || host == "::1";
    match parsed.scheme() {
        "https" => {}
        "http" if loopback => {}
        other => {
            return Err(anyhow!(
                "the provision's network_config.{key} {shown} uses {other}; only https is accepted"
            ))
        }
    }
    let trimmed = host.trim_end_matches('.');
    if !(trimmed == UNYT_DOMAIN || trimmed.ends_with(&format!(".{UNYT_DOMAIN}"))) {
        log::warn!("{}", outside_domain_warning(key, &shown));
    }
    Ok(())
}

/// The loud warning for a network URL outside [`UNYT_DOMAIN`]. `shown` is the URL's origin
/// only ([`crate::unyt_service::url_origin`]): user info, path and query may carry secrets.
fn outside_domain_warning(key: &str, shown: &str) -> String {
    format!(
        "!!! UNYT NETWORK URL OUTSIDE {UNYT_DOMAIN}: network_config.{key} = {shown}. It is used as the joining service sent it, but the membrane proof does not sign network URLs, so this cannot be told apart from a tampered provision. Check it. !!!"
    )
}

/// Authenticates a provision (the answer of identity services' `/api/unyt/join`, or a raw
/// joining-service provision). `dna_hash_for` computes the DNA hash a config gives the
/// bundled DNA ([`crate::unyt_service::alliance_dna_hash`] in production).
///
/// The proof signs agent and DNA, not `network_config`. The bootstrap, relay and auth URLs
/// are still taken from `network_config` (the joining service's answer, relayed by identity
/// services). A URL whose host is not under [`UNYT_DOMAIN`] is used too, with a loud warning.
/// `urls_for_signer` (see [`network_urls_for_signer`]) fills a URL the provision leaves out.
pub async fn authenticate_provision<F, Fut, U>(
    universe: Universe,
    response: &JsonValue,
    agent_key: &str,
    trusted: &[String],
    urls_for_signer: U,
    dna_hash_for: F,
) -> Result<StoredProvision, AnyError>
where
    F: FnOnce(JoiningConfig) -> Fut,
    Fut: std::future::Future<Output = Result<String, AnyError>>,
    U: FnOnce(&str) -> NetworkUrls,
{
    let mut config = JoiningConfig::from_response(response)?;
    if !trusted.iter().any(|t| t == &config.joining_server_signer) {
        return Err(anyhow!(
            "the provision names joining_server_signer {}, which this executor does not trust (trusted: {})",
            config.joining_server_signer,
            trusted.join(", ")
        ));
    }
    // URLs: the joining service's `network_config` wins (Nico 2026-12-10: trust what Unyt
    // sends). Per field, the signer's URLs (env or seed) fill only a field it leaves out.
    let fallback = urls_for_signer(&config.joining_server_signer);
    let given = |key: &str| {
        response
            .get("network_config")
            .and_then(|n| n.get(key))
            .and_then(JsonValue::as_str)
            .map(str::trim)
            .filter(|v| !v.is_empty())
            .map(str::to_string)
    };
    // (url, given by the provision): a provision URL is checked now; a fallback URL is used
    // as the seed or the operator wrote it — checked below only where it carries credentials.
    let pick = |key: &str, fallback: Option<&String>| -> Result<(String, bool), AnyError> {
        if let Some(url) = given(key) {
            check_network_url(key, &url)?;
            return Ok((url, true));
        }
        fallback.cloned().map(|url| (url, false)).ok_or_else(|| {
            anyhow!(
                "the provision has no network_config.{key} and no {key} is configured for signer {} (the universe seed sets no unytBootstrapUrl/unytRelayUrl; in development set {TEST_BOOTSTRAP_URL_ENV}, {TEST_RELAY_URL_ENV}, {TEST_AUTH_URL_ENV})",
                config.joining_server_signer
            )
        })
    };
    let (bootstrap, bootstrap_given) = pick("bootstrap_url", fallback.bootstrap.as_ref())?;
    let (relay, relay_given) = pick("relay_url", fallback.relay.as_ref())?;
    // Auth is optional: with no auth URL in the provision nor in the signer's set, the
    // config keeps an empty auth URL and no auth material is made. The MainNet signer's
    // fallback always names its pinned auth URL, so it never resolves to one.
    let auth = match given("auth_server_url") {
        Some(url) => {
            check_network_url("auth_server_url", &url)?;
            url
        }
        None => fallback.auth.clone().unwrap_or_default(),
    };
    // No auth (no hc-auth material) only in a development/local universe, whichever signer
    // or seed supplied the empty value (the development seed sets none:
    // bootstrap.ad4m.dev needs no hc-auth). A custom staging or production seed trusting
    // a non-MainNet signer must not join without auth.
    if auth.is_empty() && !universe.accepts_unyt_no_auth() {
        return Err(anyhow!(
            "the provision resolves to no Unyt auth server URL (neither network_config.auth_server_url nor the seed's unytAuthUrl names one), and the {universe} universe joins only authenticated Unyt networks; an empty auth URL is accepted only in a development or local universe",
        ));
    }
    // With an auth URL the transport is credential-bearing: a bootstrap or relay URL that
    // came from the seed or the environment must satisfy the provision URL's own scheme
    // rule (https, or http to loopback). The auth-free path keeps plain http.
    if !auth.is_empty() {
        if !bootstrap_given {
            check_network_url("bootstrap_url", &bootstrap)?;
        }
        if !relay_given {
            check_network_url("relay_url", &relay)?;
        }
    }
    config.bootstrap_url = bootstrap;
    config.relay_url = relay;
    config.auth_server_url = auth;
    let proof = response
        .pointer("/roles/alliance/membrane_proof")
        .and_then(JsonValue::as_str)
        .filter(|s| !s.is_empty())
        .ok_or_else(|| anyhow!("the provision has no roles.alliance.membrane_proof"))?
        .trim()
        .to_string();
    let dna_hash = dna_hash_for(config.clone()).await?;
    verify_proof(&proof, &config.joining_server_signer, agent_key, &dna_hash)?;
    Ok(StoredProvision {
        config,
        membrane_proof: proof,
        dna_hash,
        agent_key: agent_key.to_string(),
    })
}

/// Writes config and proof as one setting.
pub fn store_provision(provision: &StoredProvision) -> Result<(), AnyError> {
    crate::db_backend::db_backend()
        .set_setting(PROVISION_SETTING, &serde_json::to_string(provision)?)?;
    Ok(())
}

/// The stored provision, if a join stored one.
pub fn stored_provision() -> Option<StoredProvision> {
    crate::db_backend::db_backend()
        .get_setting(PROVISION_SETTING)
        .ok()
        .flatten()
        .and_then(|json| serde_json::from_str(&json).ok())
}

/// What `runtime.unytJoin` answers.
#[derive(Debug, Clone, Serialize, Deserialize, ts_rs::TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct UnytJoinResult {
    pub agent_key: String,
    pub network_seed: String,
    pub dna_hash: String,
    /// True when the installed DNA had another hash and is installed again.
    pub reinstalling: bool,
}

/// What a join does with the alliance cell.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InstallPlan {
    /// No cell is installed: install one.
    Install,
    /// The installed cell has the provision's DNA hash: keep it (and its source chain).
    Keep,
    /// The caller asked to remove the installed cell and install the new DNA.
    Replace,
}

/// A join that would remove the installed wallet cell, without `replace`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReplaceNeeded {
    pub installed: Option<String>,
    pub new: String,
}

impl std::fmt::Display for ReplaceNeeded {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "an alliance cell for DNA {} is installed and this provision is for {}: joining \
             removes it and its local source chain. Pass replace: true to do that",
            self.installed.as_deref().unwrap_or("<unknown>"),
            self.new
        )
    }
}

impl std::error::Error for ReplaceNeeded {}

/// Decides what a join does. An installed cell whose hash is unknown counts as another DNA:
/// it is never removed without `replace`.
pub fn plan_install(
    app_present: bool,
    installed_hash: Option<&str>,
    new_hash: &str,
    replace: bool,
) -> Result<InstallPlan, ReplaceNeeded> {
    if !app_present {
        return Ok(InstallPlan::Install);
    }
    if installed_hash == Some(new_hash) {
        return Ok(InstallPlan::Keep);
    }
    if replace {
        return Ok(InstallPlan::Replace);
    }
    Err(ReplaceNeeded {
        installed: installed_hash.map(str::to_string),
        new: new_hash.to_string(),
    })
}

/// Run install, then reconcile failure against the live conductor before choosing settings.
/// Reconciliation errors are part of status: restoring a setting does not restore a wallet.
pub async fn install_or_roll_back<P, F, R, RF>(
    previous: Option<P>,
    install: F,
    restore: R,
) -> Result<(), AnyError>
where
    F: std::future::Future<Output = Result<(), AnyError>>,
    R: FnOnce(Option<P>) -> RF,
    RF: std::future::Future<Output = Result<(), AnyError>>,
{
    match install.await {
        Ok(()) => Ok(()),
        Err(e) => match restore(previous).await {
            Ok(()) => Err(e),
            Err(r) => Err(anyhow!("{e}; reconciliation: {r}")),
        },
    }
}

/// Puts back the provision a join replaced; with none, clears the setting.
fn restore_provision(previous: Option<String>) -> Result<(), AnyError> {
    crate::db_backend::db_backend()
        .set_setting(PROVISION_SETTING, previous.as_deref().unwrap_or(""))?;
    Ok(())
}

/// Configuration follows the cell that actually survived a failed install, not the plan.
#[derive(Debug, PartialEq, Eq)]
enum FailedInstallState {
    /// The previous provision's DNA is the new one: the cell was kept, only network setup failed.
    Kept,
    Previous,
    New,
    Missing,
}

fn failed_install_state(
    previous: Option<&StoredProvision>,
    new_hash: &str,
    live: Option<&str>,
) -> Result<FailedInstallState, AnyError> {
    match live {
        Some(hash) if hash == new_hash && previous.is_some_and(|p| p.dna_hash == new_hash) => {
            Ok(FailedInstallState::Kept)
        }
        Some(hash) if hash == new_hash => Ok(FailedInstallState::New),
        Some(hash) if previous.is_some_and(|p| p.dna_hash == hash) => {
            Ok(FailedInstallState::Previous)
        }
        None => Ok(FailedInstallState::Missing),
        Some(_) => Err(anyhow!(
            "failed install left an unknown alliance cell; refusing to restore mismatched settings"
        )),
    }
}

async fn reconcile_failed_install(
    previous: Option<String>,
    new_hash: &str,
) -> Result<(), AnyError> {
    let hc = crate::holochain_service::holochain_service_once_started().await
        .ok_or_else(|| anyhow!("cannot inspect conductor after failed install; previous wallet has not been restored"))?;
    let app = hc
        .get_app_info(crate::unyt_service::UNYT_APP_ID.to_string())
        .await?;
    let live = if app.is_some() {
        Some(
            crate::unyt_service::live_alliance_cell()
                .await?
                .dna_hash()
                .to_string(),
        )
    } else {
        None
    };
    let previous_provision = previous
        .as_deref()
        .map(serde_json::from_str::<StoredProvision>)
        .transpose()?;
    match failed_install_state(previous_provision.as_ref(), new_hash, live.as_deref())? {
        FailedInstallState::Previous => restore_provision(previous),
        state => {
            // Do not remove a kept or partially enabled wallet: it may have a source chain.
            // Keep its authenticated provision and capture its actual override key for retry.
            if state != FailedInstallState::Missing {
                crate::unyt_service::capture_dna_hash().await?;
            }
            Err(anyhow!(failed_install_error(&state)))
        }
    }
}

/// The error a failed install reports for a state that does not restore the previous provision.
fn failed_install_error(state: &FailedInstallState) -> &'static str {
    match state {
        FailedInstallState::Kept => "network configuration of the kept wallet cell failed; its source chain is intact and the new provision is retained. Retry join/status to finish network setup",
        FailedInstallState::New => "replacement cell remains installed; retained its matching provision. Previous wallet was not restored; retry join/status to finish network setup",
        FailedInstallState::Missing => "no alliance cell remains installed; retained requested provision for retry. Previous wallet was not restored",
        FailedInstallState::Previous => "previous wallet cell is installed; its provision was restored",
    }
}

pub(crate) static JOIN_LOCK: std::sync::LazyLock<std::sync::Arc<tokio::sync::Mutex<()>>> =
    std::sync::LazyLock::new(|| std::sync::Arc::new(tokio::sync::Mutex::new(())));

/// The route of identity services that answers a joining provision, and the path the
/// request's membrane is signed for.
pub const JOIN_PATH: &str = "/api/unyt/join";
/// The header of a request that carries a membrane.
const MEMBRANE_HEADER: &str = "x-coasys-membrane";

/// The header of the join request that carries the Unyt agent key's signature of the body:
/// base64url (no padding) of the 64-byte Ed25519 signature. The membrane shows a vouched
/// identity stands behind the request, and any language can get one; only the holder of the
/// agent key can sign for it, so nobody joins a key they do not hold.
pub const AGENT_SIGNATURE_HEADER: &str = "x-unyt-agent-signature";

/// The body of the join request, as identity services check it.
#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct JoinBody<'a> {
    /// The Unyt agent key that joins (`uhCAk...`), the key that signs the body.
    pub agent_key: &'a str,
    /// The email the Coasys ID was vouched with.
    pub email: &'a str,
    /// The identity whose membrane pass the request carries.
    pub did: &'a str,
    /// The identity services the request is for: the seed's `identityServices`, no trailing
    /// slash. A signed body cannot be replayed to other identity services.
    pub audience: &'a str,
    /// When the body was signed, in unix seconds.
    pub issued_at: u64,
}

/// How long identity services may take: they ask the joining service before they answer.
const JOIN_REQUEST_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(60);

/// Why identity services gave no provision. `runtime.unytJoin` answers with [`Self::status`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum JoinRequestError {
    /// The universe seed names no `identityServices`.
    NoIdentityServices,
    /// The main agent has no membrane: no Coasys ID, or the identity store gives it no pass
    /// (the reason it gave, `None` when the agent has no identity at all).
    NoCoasysId(Option<String>),
    /// The identity store did not answer, so there is no pass to send yet.
    StoreUnreachable,
    /// Identity services answered with an error (`{error: {code, message}, correlationId}`).
    Refused {
        status: u16,
        code: String,
        message: String,
        correlation_id: Option<String>,
    },
    /// The request did not reach identity services, or their answer is not JSON.
    Unreachable(String),
    /// The Unyt agent key could not sign the request (lair gave no signature).
    AgentSignature(String),
    /// The main agent's identity could not be read (a cache or database failure): no answer
    /// about whether it has a Coasys ID, so nothing is requested.
    IdentityUnread(String),
}

impl JoinRequestError {
    /// The status `runtime.unytJoin` answers with: identity services' own for a refusal, but 403
    /// for their 401: an RPC's 401 means the client's executor session ended, and the client
    /// closes the socket.
    pub fn status(&self) -> u16 {
        match self {
            JoinRequestError::NoIdentityServices => 400,
            JoinRequestError::NoCoasysId(_) => 403,
            JoinRequestError::StoreUnreachable => 503,
            JoinRequestError::AgentSignature(_) | JoinRequestError::IdentityUnread(_) => 500,
            JoinRequestError::Refused { status: 401, .. } => 403,
            JoinRequestError::Refused { status, .. } if (400..600).contains(status) => *status,
            JoinRequestError::Refused { .. } | JoinRequestError::Unreachable(_) => 502,
        }
    }

    /// The error code of identity services, when they refused.
    pub fn code(&self) -> Option<&str> {
        match self {
            JoinRequestError::Refused { code, .. } => Some(code),
            _ => None,
        }
    }

    /// The correlation id identity services gave the refusal, for their logs.
    pub fn correlation_id(&self) -> Option<&str> {
        match self {
            JoinRequestError::Refused { correlation_id, .. } => correlation_id.as_deref(),
            _ => None,
        }
    }
}

const JOIN_A_COASYS_ID: &str =
    "this executor must join a Coasys ID first (`ad4m-executor claim` or `ad4m-executor link-code`)";

impl std::fmt::Display for JoinRequestError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            JoinRequestError::NoIdentityServices => write!(
                f,
                "the universe seed names no identityServices, which give the Unyt joining provision"
            ),
            JoinRequestError::NoCoasysId(None) => write!(
                f,
                "{JOIN_A_COASYS_ID}: its main agent has no identity whose membrane identity services accept"
            ),
            JoinRequestError::NoCoasysId(Some(reason)) => write!(
                f,
                "{JOIN_A_COASYS_ID}: the identity store gives its main agent no membrane pass ({reason})"
            ),
            JoinRequestError::StoreUnreachable => write!(
                f,
                "the identity store did not answer, so the main agent has no membrane pass for identity services; try again"
            ),
            JoinRequestError::Unreachable(cause) => {
                write!(f, "identity services gave no Unyt provision: {cause}")
            }
            JoinRequestError::AgentSignature(cause) => {
                write!(f, "the Unyt agent key could not sign the join request: {cause}")
            }
            JoinRequestError::IdentityUnread(cause) => {
                write!(f, "this executor's Coasys ID could not be read, so nothing was sent: {cause}")
            }
            JoinRequestError::Refused {
                status,
                code,
                message,
                correlation_id,
            } => {
                let sentence = match code.as_str() {
                    "membrane-required" => format!(
                        "identity services want a membrane the request did not carry: {JOIN_A_COASYS_ID}"
                    ),
                    "membrane-invalid" => format!(
                        "identity services refused the main agent's membrane: {JOIN_A_COASYS_ID}, or check its device key"
                    ),
                    "agent-signature-invalid" => "identity services did not accept the Unyt agent key's signature of the join request: check this executor's clock, and that the seed's identityServices is the URL they serve".to_string(),
                    "email-not-vouched" => "that email is not the one this Coasys ID was vouched with: join with the email address you vouched with".to_string(),
                    "agent-limit" => "this Coasys ID has joined the most Unyt agents it may".to_string(),
                    "agent-already-joined" => "another Coasys ID already holds this executor's Unyt agent key".to_string(),
                    "RATE_LIMITED" => "identity services got too many join requests: try again later".to_string(),
                    "joining-failed" => "the Unyt joining service did not issue a membrane proof: try again later".to_string(),
                    "joining-unconfigured" => "the identity services of this universe do not offer Unyt joining".to_string(),
                    _ => format!("identity services refused the join ({status} {code})"),
                };
                write!(f, "{sentence}")?;
                if !message.is_empty() {
                    write!(f, " (identity services: {message})")?;
                }
                if let Some(id) = correlation_id {
                    write!(f, " [correlation id {id}]")?;
                }
                Ok(())
            }
        }
    }
}

impl std::error::Error for JoinRequestError {}

/// The email a join is for: trimmed, and refused when it is no address.
fn checked_email(email: &str) -> Result<String, AnyError> {
    let email = email.trim();
    match email.split_once('@') {
        Some((local, domain)) if !local.is_empty() && !domain.is_empty() => Ok(email.to_string()),
        _ => Err(anyhow!(
            "'{email}' is not an email address: join with the email your Coasys ID was vouched with"
        )),
    }
}

/// Asks identity services at `base` for the provision of `agent_key`, for the Coasys ID `did`
/// vouched with `email`: `POST {base}/api/unyt/join` with the JSON body [`JoinBody`]. The body is
/// serialized once; `sign` gives the membrane for that URL and those bytes, `sign_agent` the
/// Unyt agent key's signature of the same bytes ([`AGENT_SIGNATURE_HEADER`]), and the same bytes
/// are sent. A main agent with no identity (`did` is `None`) or no membrane is refused here: the
/// request is not sent.
pub async fn request_provision<S, F, A, AF>(
    client: &reqwest::Client,
    base: Option<&str>,
    agent_key: &str,
    email: &str,
    did: Option<&str>,
    sign_agent: A,
    sign: S,
) -> Result<JsonValue, JoinRequestError>
where
    S: FnOnce(String, Vec<u8>) -> F,
    F: std::future::Future<Output = crate::identity::membrane::Membrane>,
    A: FnOnce(Vec<u8>) -> AF,
    AF: std::future::Future<Output = Result<[u8; 64], AnyError>>,
{
    use crate::identity::membrane::{Membrane, STORE_UNREACHABLE};
    let base = base
        .map(str::trim)
        .filter(|b| !b.is_empty())
        .ok_or(JoinRequestError::NoIdentityServices)?;
    let audience = base.trim_end_matches('/');
    let url = format!("{audience}{JOIN_PATH}");
    let did = did.ok_or(JoinRequestError::NoCoasysId(None))?;
    let issued_at = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs();
    // The bytes both signatures cover and the request carries: serialized once, never again.
    let body = serde_json::to_vec(&JoinBody {
        agent_key,
        email,
        did,
        audience,
        issued_at,
    })
    .map_err(|e| JoinRequestError::Unreachable(e.to_string()))?;
    let header = match sign(url.clone(), body.clone()).await {
        Membrane::Header(header) => header,
        Membrane::Bare(reason) if reason == STORE_UNREACHABLE => {
            return Err(JoinRequestError::StoreUnreachable)
        }
        Membrane::Bare(reason) => return Err(JoinRequestError::NoCoasysId(Some(reason))),
        Membrane::Unsigned | Membrane::Authorization(_) => {
            return Err(JoinRequestError::NoCoasysId(None))
        }
    };
    let agent_signature = sign_agent(body.clone())
        .await
        .map_err(|e| JoinRequestError::AgentSignature(e.to_string()))?;
    let reply = client
        .post(&url)
        .header(MEMBRANE_HEADER, header)
        .header(
            AGENT_SIGNATURE_HEADER,
            base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(agent_signature),
        )
        .header(reqwest::header::CONTENT_TYPE, "application/json")
        .body(body)
        .send()
        .await
        // No URL in the error: a configured service URL may hold credentials.
        .map_err(|e| JoinRequestError::Unreachable(e.without_url().to_string()))?;
    let status = reply.status();
    let text = reply
        .text()
        .await
        .map_err(|e| JoinRequestError::Unreachable(e.without_url().to_string()))?;
    if !status.is_success() {
        let answer: JsonValue = serde_json::from_str(&text).unwrap_or(JsonValue::Null);
        let field = |pointer: &str| {
            answer
                .pointer(pointer)
                .and_then(JsonValue::as_str)
                .map(str::to_string)
        };
        return Err(JoinRequestError::Refused {
            status: status.as_u16(),
            code: field("/error/code").unwrap_or_default(),
            message: field("/error/message").unwrap_or_default(),
            correlation_id: field("/correlationId"),
        });
    }
    serde_json::from_str(&text).map_err(|e| {
        JoinRequestError::Unreachable(format!("their answer ({status}) is not JSON: {e}"))
    })
}

/// The client of [`request_provision`]: no redirect (the membrane is for this URL only).
fn join_client() -> reqwest::Client {
    reqwest::Client::builder()
        .timeout(JOIN_REQUEST_TIMEOUT)
        .redirect(reqwest::redirect::Policy::none())
        .build()
        .unwrap_or_default()
}

/// Refuses a provision that is not one before the conductor is needed for it.
fn check_provision_shape(response: &JsonValue) -> Result<(), AnyError> {
    JoiningConfig::from_response(response)?;
    if response
        .pointer("/roles/alliance/membrane_proof")
        .and_then(JsonValue::as_str)
        .is_none_or(str::is_empty)
    {
        return Err(anyhow!(
            "the provision has no roles.alliance.membrane_proof"
        ));
    }
    Ok(())
}

/// Asks identity services for this executor's provision ([`request_provision`], for the Coasys
/// ID vouched with `email`), authenticates it and decides what to do with the installed cell
/// ([`plan_install`]: a cell for another or an unknown DNA is only removed with `replace`).
/// Stores the provision and applies it in the background. Failed installs are reconciled
/// against the actual remaining cell before restoring any settings. Status reports failure;
/// restoring settings never claims to restore a removed wallet source chain.
pub async fn join(email: &str, replace: bool) -> Result<UnytJoinResult, AnyError> {
    let email = checked_email(email)?;
    let universe = crate::runtime_service::selected_universe();
    let lookup = checked_env_lookup(universe)?;
    let seed = crate::runtime_service::active_seed();
    let seed_urls = seed.unyt_network_urls();
    // One join at a time from the request to the end of its install and rollback: the install
    // reads the stored provision, so an overlapping join would swap it underneath.
    let join_guard = JOIN_LOCK.clone().lock_owned().await;
    let agent_key = crate::unyt_service::get_or_create_agent_key().await?;
    let main = crate::agent::AgentContext::main_agent();
    let did = crate::identity::membrane::identity_for(&main)
        .await
        .map_err(JoinRequestError::IdentityUnread)?;
    let signing_key = AgentPubKey::try_from(agent_key.as_str())
        .map_err(|e| anyhow!("the stored Unyt agent key is not one: {e}"))?;
    let response = request_provision(
        &join_client(),
        seed.identity_services.as_deref(),
        &agent_key,
        &email,
        did.as_deref(),
        |body| crate::unyt_service::sign_with_agent_key(signing_key, body),
        |url, body| async move {
            crate::identity::membrane::header_for(&main, "POST", &url, &body).await
        },
    )
    .await?;
    check_provision_shape(&response)?;
    let provision = authenticate_provision(
        universe,
        &response,
        &agent_key,
        &trusted_signers(),
        |signer| network_urls_for_signer(signer, &lookup, seed_urls),
        |c| async move { crate::unyt_service::alliance_dna_hash(&c).await },
    )
    .await?;

    // The installed hash from the conductor, not from the setting (that one is best-effort).
    // An unreadable app info fails the join: treating it as absent could store B over A.
    let app_present = crate::unyt_service::app_installed_checked().await?;
    let installed_hash = if app_present {
        crate::unyt_service::get_alliance_dna_hash_b64().await
    } else {
        None
    };
    let plan = plan_install(
        app_present,
        installed_hash.as_deref(),
        &provision.dna_hash,
        replace,
    )?;

    // The install reads the stored provision, so it is stored first and rolled back on failure.
    let previous = crate::db_backend::db_backend()
        .get_setting(PROVISION_SETTING)
        .ok()
        .flatten()
        .filter(|p| !p.is_empty());
    store_provision(&provision)?;
    crate::unyt_service::clear_install_error();

    let new_hash = provision.dna_hash.clone();
    tokio::spawn(async move {
        let _join_guard = join_guard;
        let install = async {
            match plan {
                InstallPlan::Replace => crate::unyt_service::reinstall().await,
                InstallPlan::Keep => {
                    crate::unyt_service::apply_joining_network_config(&new_hash).await
                }
                InstallPlan::Install => crate::unyt_service::ensure_installed().await,
            }
        };
        let reconcile_hash = new_hash.clone();
        match install_or_roll_back(previous, install, |previous| async move {
            reconcile_failed_install(previous, &reconcile_hash).await
        })
        .await
        {
            Ok(()) => log::info!("Unyt alliance DNA and network configuration ready after join"),
            Err(e) => {
                log::error!("Unyt install after join failed: {e}");
                crate::unyt_service::record_install_error(e.to_string());
            }
        }
    });
    Ok(UnytJoinResult {
        agent_key,
        network_seed: provision.config.network_seed,
        dna_hash: provision.dna_hash,
        reinstalling: plan == InstallPlan::Replace,
    })
}

// ---------------------------------------------------------------------------
// A private test network's own joining signer
// ---------------------------------------------------------------------------

/// The Holochain agent key (`uhCAk...`) of an ed25519 public key.
pub fn agent_from_core(core: [u8; 32]) -> AgentPubKey {
    AgentPubKey::from_raw_32(core.to_vec())
}

/// A membrane proof in the joining service's format, signed by `signing` for `for_agent` on
/// `dna`: base64 of the msgpack envelope `{signature, data{for_agent, dna_hash, timestamp,
/// nonce}, signer}`, the signature over the msgpack of `data`. [`verify_proof`] checks exactly
/// this. Only the signer of a private test network calls it: the MainNet signer's key is the
/// joining service's.
pub fn make_proof(signing: &SigningKey, for_agent: &AgentPubKey, dna: &DnaHash) -> String {
    let nonce: [u8; 16] = rand::random();
    let data = rmpv::Value::Map(vec![
        (
            "for_agent".into(),
            rmpv::Value::Binary(for_agent.get_raw_39().to_vec()),
        ),
        (
            "dna_hash".into(),
            rmpv::Value::Binary(dna.get_raw_39().to_vec()),
        ),
        (
            "timestamp".into(),
            chrono::Utc::now()
                .to_rfc3339_opts(chrono::SecondsFormat::Millis, true)
                .into(),
        ),
        ("nonce".into(), hex::encode(nonce).into()),
    ]);
    let mut data_bytes = Vec::new();
    rmpv::encode::write_value(&mut data_bytes, &data).expect("msgpack to a Vec cannot fail");
    let sig = signing.sign(&data_bytes);
    let signer = agent_from_core(signing.verifying_key().to_bytes());
    let env = rmpv::Value::Map(vec![
        (
            "signature".into(),
            rmpv::Value::Binary(sig.to_bytes().to_vec()),
        ),
        ("data".into(), data),
        (
            "signer".into(),
            rmpv::Value::Binary(signer.get_raw_39().to_vec()),
        ),
    ]);
    let mut out = Vec::new();
    rmpv::encode::write_value(&mut out, &env).expect("msgpack to a Vec cannot fail");
    base64::engine::general_purpose::STANDARD.encode(out)
}

/// The joining signer of a private test network: the ed25519 secret (64 hex characters) in
/// `path`, created with a random key when the file is missing. Returns the key and its agent
/// key string, the value for `AD4M_UNYT_TRUSTED_SIGNERS` and a provision's
/// `joining_server_signer`.
pub fn load_or_create_testnet_signer(
    path: &std::path::Path,
) -> Result<(SigningKey, String), AnyError> {
    let secret = match std::fs::read_to_string(path) {
        Ok(text) => {
            let bytes = hex::decode(text.trim())
                .map_err(|e| anyhow!("{} is not a hex secret: {e}", path.display()))?;
            <[u8; 32]>::try_from(bytes.as_slice())
                .map_err(|_| anyhow!("{} does not hold a 32-byte secret", path.display()))?
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            let secret: [u8; 32] = rand::random();
            write_private(path, &hex::encode(secret))?;
            secret
        }
        Err(e) => return Err(anyhow!("cannot read {}: {e}", path.display())),
    };
    let signing = SigningKey::from_bytes(&secret);
    let signer = agent_from_core(signing.verifying_key().to_bytes()).to_string();
    Ok((signing, signer))
}

/// Writes `text` to a new file `path` readable by its owner only.
fn write_private(path: &std::path::Path, text: &str) -> Result<(), AnyError> {
    use std::io::Write;
    let mut options = std::fs::OpenOptions::new();
    options.write(true).create_new(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let mut file = options
        .open(path)
        .map_err(|e| anyhow!("cannot create {}: {e}", path.display()))?;
    file.write_all(text.as_bytes())?;
    Ok(())
}

/// The provision a private test network's signer issues to the executor with `agent_key`:
/// the document identity services answer to `runtime.unytJoin`'s request (a test stand-in for
/// identity services serves it), and the alliance DNA hash the proof is for (the
/// bundled DNA with `network_seed`, `progenitor` and the signer as modifiers). It has no
/// `network_config`: the executor takes the URLs from `AD4M_UNYT_BOOTSTRAP_URL`,
/// `AD4M_UNYT_RELAY_URL` and `AD4M_UNYT_AUTH_URL`.
pub async fn testnet_provision(
    signing: &SigningKey,
    network_seed: &str,
    progenitor: &str,
    agent_key: &str,
) -> Result<(String, JsonValue), AnyError> {
    let signer = agent_from_core(signing.verifying_key().to_bytes()).to_string();
    let for_agent = AgentPubKey::try_from(agent_key)
        .map_err(|e| anyhow!("agent key {agent_key} is invalid: {e:?}"))?;
    AgentPubKey::try_from(progenitor)
        .map_err(|e| anyhow!("progenitor {progenitor} is not an agent key: {e:?}"))?;
    if network_seed.is_empty() {
        return Err(anyhow!("the network seed is empty"));
    }
    let config = JoiningConfig {
        network_seed: network_seed.to_string(),
        progenitor_pubkey: progenitor.to_string(),
        joining_server_signer: signer.clone(),
        ..JoiningConfig::mainnet()
    };
    let dna_hash = crate::unyt_service::alliance_dna_hash(&config).await?;
    let dna = DnaHash::try_from(dna_hash.as_str())
        .map_err(|e| anyhow!("DNA hash {dna_hash} invalid: {e:?}"))?;
    let provision = serde_json::json!({
        "roles": { "alliance": {
            "membrane_proof": make_proof(signing, &for_agent, &dna),
            "dna_modifiers": {
                "network_seed": network_seed,
                "properties": {
                    "progenitor_pubkey": progenitor,
                    "joining_server_signer": signer,
                },
            },
        } },
    });
    Ok((dna_hash, provision))
}

#[cfg(test)]
mod tests {
    /// Neither the outside-unyt.co warning nor a refusal echoes user info, path, query or
    /// fragment of the provision's URL.
    #[test]
    fn network_url_diagnostics_contain_no_url_secrets() {
        let secret = "u-SECRET:pw-SECRET@evil.example/p-SECRET?token=q-SECRET#f-SECRET";
        let ok = format!("https://{secret}");
        assert!(check_network_url("auth_server_url", &ok).is_ok());
        let warning =
            outside_domain_warning("auth_server_url", &crate::unyt_service::url_origin(&ok));
        assert!(!warning.contains("SECRET"), "{warning}");
        assert!(warning.contains("https://evil.example"), "{warning}");
        for bad in [
            format!("ftp://{secret}"),
            format!("http://{secret}"),
            format!("::{secret}"),
        ] {
            let err = check_network_url("auth_server_url", &bad)
                .unwrap_err()
                .to_string();
            assert!(!err.contains("SECRET"), "{bad}: {err}");
        }
    }

    use super::*;
    use serde_json::json;

    fn dna_from_core(core: [u8; 32]) -> DnaHash {
        DnaHash::from_raw_32(core.to_vec())
    }

    struct Fixture {
        signing: SigningKey,
        signer: String,
        agent: AgentPubKey,
        dna: DnaHash,
    }

    fn fixture() -> Fixture {
        let signing = SigningKey::from_bytes(&[7u8; 32]);
        let signer = agent_from_core(signing.verifying_key().to_bytes()).to_string();
        Fixture {
            signing,
            signer,
            agent: agent_from_core([9u8; 32]),
            dna: dna_from_core([5u8; 32]),
        }
    }

    fn provision_response(f: &Fixture, proof: &str, signer: &str) -> JsonValue {
        json!({
            "membrane_proofs": { "alliance": proof },
            "roles": { "alliance": {
                "membrane_proof": proof,
                "dna_modifiers": {
                    "network_seed": "prod-1-0-0",
                    "properties": {
                        "progenitor_pubkey": f.agent.to_string(),
                        "joining_server_signer": signer,
                    }
                }
            }},
            "network_config": { "bootstrap_url": "https://bs.test", "relay_url": "https://relay.test", "auth_server_url": "https://auth.test/" },
            "linker_urls": []
        })
    }

    async fn auth(
        f: &Fixture,
        resp: &JsonValue,
        trusted: &[String],
    ) -> Result<StoredProvision, AnyError> {
        let dna = f.dna.to_string();
        authenticate_provision(
            Universe::Development,
            resp,
            &f.agent.to_string(),
            trusted,
            test_urls,
            |_c| async move { Ok(dna) },
        )
        .await
    }

    fn test_urls(_signer: &str) -> NetworkUrls {
        NetworkUrls {
            bootstrap: Some("https://bs.test".into()),
            relay: Some("https://relay.test".into()),
            auth: Some("https://auth.test".into()),
        }
    }

    /// The provision's network URLs are used, also outside unyt.co (with a warning); a URL it
    /// leaves out comes from the signer's pinned set; a non-https URL is refused.
    #[tokio::test]
    async fn network_urls_come_from_the_provision() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let mut resp = provision_response(&f, &proof, &f.signer);
        resp["network_config"] = json!({
            "bootstrap_url": "https://1-0-0-bootstrap.unyt.co",
            "relay_url": "https://elsewhere.example/relay",
            "auth_server_url": "https://1-0-0-auth.unyt.co"
        });
        let p = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap();
        assert_eq!(p.config.bootstrap_url, "https://1-0-0-bootstrap.unyt.co");
        assert_eq!(p.config.relay_url, "https://elsewhere.example/relay");
        assert_eq!(p.config.auth_server_url, "https://1-0-0-auth.unyt.co");

        // Left out: the signer's URLs fill the gap.
        let mut resp = provision_response(&f, &proof, &f.signer);
        resp.as_object_mut().unwrap().remove("network_config");
        let p = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap();
        assert_eq!(p.config.auth_server_url, "https://auth.test");

        // Plain http to a public host is refused.
        let mut resp = provision_response(&f, &proof, &f.signer);
        resp["network_config"]["relay_url"] = json!("http://relay.unyt.co");
        let err = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap_err();
        assert!(err.to_string().contains("relay_url"), "{err}");
    }

    /// MainNet's signer gets the pinned URLs when the lookup is empty, and the operator's
    /// overrides when it returns them. A blank override keeps the pinned URL. A test signer
    /// gets URLs only when the lookup has all three. The lookup stands in for the
    /// environment, so this test does not mutate it.
    #[test]
    fn mainnet_urls_are_pinned_and_a_test_signer_needs_operator_urls() {
        let m = JoiningConfig::mainnet();
        let unset = |_: &str| None;
        assert_eq!(
            network_urls_for_signer(&m.joining_server_signer, unset, NetworkUrls::default()),
            NetworkUrls {
                bootstrap: Some(m.bootstrap_url.clone()),
                relay: Some(m.relay_url.clone()),
                auth: Some(m.auth_server_url.clone()),
            }
        );
        assert_eq!(
            network_urls_for_signer("uhCAkSomeTestSigner", unset, NetworkUrls::default()),
            NetworkUrls::default()
        );

        let urls = network_urls_for_signer(
            &m.joining_server_signer,
            |key| match key {
                MAINNET_RELAY_URL_ENV => Some("  https://relay.override  ".to_string()),
                MAINNET_AUTH_URL_ENV => Some("   ".to_string()),
                _ => None,
            },
            NetworkUrls::default(),
        );
        assert_eq!(
            urls,
            NetworkUrls {
                bootstrap: Some(m.bootstrap_url.clone()),
                relay: Some("https://relay.override".to_string()),
                auth: Some(m.auth_server_url.clone()),
            }
        );

        // One missing operator URL is the same as none: the provision cannot be half-filled.
        assert_eq!(
            network_urls_for_signer(
                "uhCAkSomeTestSigner",
                |key| match key {
                    TEST_BOOTSTRAP_URL_ENV => Some("https://bs.test".to_string()),
                    TEST_RELAY_URL_ENV => Some("https://relay.test".to_string()),
                    _ => None,
                },
                NetworkUrls::default()
            ),
            NetworkUrls::default()
        );
        assert_eq!(
            network_urls_for_signer(
                "uhCAkSomeTestSigner",
                |key| match key {
                    TEST_BOOTSTRAP_URL_ENV => Some("https://bs.test".to_string()),
                    TEST_RELAY_URL_ENV => Some(" https://relay.test ".to_string()),
                    TEST_AUTH_URL_ENV => Some("https://auth.test".to_string()),
                    _ => None,
                },
                NetworkUrls::default()
            ),
            NetworkUrls {
                bootstrap: Some("https://bs.test".to_string()),
                relay: Some("https://relay.test".to_string()),
                auth: Some("https://auth.test".to_string()),
            }
        );
    }

    /// A test signer with no env URLs takes the universe seed's URLs (the development seed sets
    /// them); env URLs, where the universe accepts them, win over the seed; a provision's own
    /// `network_config` wins over both; the MainNet signer ignores the seed.
    #[test]
    fn a_test_signer_takes_the_seed_urls_and_env_overrides_them() {
        let seed: crate::runtime_service::BootstrapSeed =
            serde_json::from_str(crate::runtime_service::embedded_seed(Universe::Development))
                .unwrap();
        let dev = seed.unyt_network_urls();
        assert_eq!(
            dev,
            NetworkUrls {
                bootstrap: Some("http://bootstrap.ad4m.dev:4433".to_string()),
                relay: Some("http://bootstrap.ad4m.dev:4433".to_string()),
                auth: None,
            }
        );
        let signer = &seed.unyt_trusted_signers[0];
        let unset = |_: &str| None;
        assert_eq!(
            network_urls_for_signer(signer, unset, dev.clone()),
            dev.clone()
        );
        let env = |key: &str| match key {
            TEST_BOOTSTRAP_URL_ENV => Some("https://bs.test".to_string()),
            TEST_RELAY_URL_ENV => Some("https://relay.test".to_string()),
            TEST_AUTH_URL_ENV => Some("https://auth.test".to_string()),
            _ => None,
        };
        assert_eq!(
            network_urls_for_signer(signer, env, dev.clone()),
            NetworkUrls {
                bootstrap: Some("https://bs.test".to_string()),
                relay: Some("https://relay.test".to_string()),
                auth: Some("https://auth.test".to_string()),
            }
        );
        let m = JoiningConfig::mainnet();
        assert_eq!(
            network_urls_for_signer(&m.joining_server_signer, unset, dev).auth,
            Some(m.auth_server_url)
        );
        // Staging, production and local seeds set no Unyt URLs, and refuse env overrides.
        for universe in [Universe::Staging, Universe::Production, Universe::Local] {
            let other: crate::runtime_service::BootstrapSeed =
                serde_json::from_str(crate::runtime_service::embedded_seed(universe)).unwrap();
            assert_eq!(
                other.unyt_network_urls(),
                NetworkUrls::default(),
                "{universe}"
            );
        }
        assert!(check_env_overrides(Universe::Staging, &[TEST_BOOTSTRAP_URL_ENV]).is_err());
        assert!(check_env_overrides(Universe::Development, &[TEST_BOOTSTRAP_URL_ENV]).is_ok());
    }

    /// End to end through `authenticate_provision`: a provision without `network_config` from the
    /// development signer joins with the seed URLs.
    #[tokio::test]
    async fn a_development_provision_without_network_config_takes_the_seed_urls() {
        let seed: crate::runtime_service::BootstrapSeed =
            serde_json::from_str(crate::runtime_service::embedded_seed(Universe::Development))
                .unwrap();
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let mut resp = provision_response(&f, &proof, &f.signer);
        resp.as_object_mut().unwrap().remove("network_config");
        let dna = f.dna.to_string();
        let urls = seed.unyt_network_urls();
        let p = authenticate_provision(
            Universe::Development,
            &resp,
            &f.agent.to_string(),
            std::slice::from_ref(&f.signer),
            |signer| network_urls_for_signer(signer, |_| None, urls),
            |_c| async move { Ok(dna) },
        )
        .await
        .unwrap();
        assert_eq!(p.config.bootstrap_url, "http://bootstrap.ad4m.dev:4433");
        assert_eq!(p.config.relay_url, "http://bootstrap.ad4m.dev:4433");
        assert_eq!(p.config.auth_server_url, "");

        // A provision's own auth URL still wins over "no auth" — but auth material never
        // binds to a plain-http transport, so the seed's http bootstrap is refused once
        // the provision names an https auth URL.
        let mut with_auth = resp.clone();
        with_auth["network_config"] = json!({ "auth_server_url": "https://auth.unyt.co" });
        let dna = f.dna.to_string();
        let urls = seed.unyt_network_urls();
        let err = authenticate_provision(
            Universe::Development,
            &with_auth,
            &f.agent.to_string(),
            std::slice::from_ref(&f.signer),
            |signer| network_urls_for_signer(signer, |_| None, urls),
            |_c| async move { Ok(dna) },
        )
        .await
        .unwrap_err();
        assert!(err.to_string().contains("bootstrap_url"), "{err}");
        // With the provision's own https transport, its auth URL applies.
        with_auth["network_config"] = json!({
            "bootstrap_url": "https://bs.unyt.co",
            "relay_url": "https://relay.unyt.co",
            "auth_server_url": "https://auth.unyt.co"
        });
        let dna = f.dna.to_string();
        let urls = seed.unyt_network_urls();
        let p = authenticate_provision(
            Universe::Development,
            &with_auth,
            &f.agent.to_string(),
            std::slice::from_ref(&f.signer),
            |signer| network_urls_for_signer(signer, |_| None, urls),
            |_c| async move { Ok(dna) },
        )
        .await
        .unwrap();
        assert_eq!(p.config.auth_server_url, "https://auth.unyt.co");
        assert_eq!(p.config.bootstrap_url, "https://bs.unyt.co");

        // Without seed URLs and env (staging/production for a test signer): refused.
        let dna = f.dna.to_string();
        let err = authenticate_provision(
            Universe::Development,
            &resp,
            &f.agent.to_string(),
            std::slice::from_ref(&f.signer),
            |signer| network_urls_for_signer(signer, |_| None, NetworkUrls::default()),
            |_c| async move { Ok(dna) },
        )
        .await
        .unwrap_err();
        assert!(err.to_string().contains("no bootstrap_url"), "{err}");
    }

    /// A custom staging/production seed that trusts a non-MainNet signer must not join
    /// without auth. Empty auth is refused there for both URL sources: the provision's
    /// network_config and the seed's URLs. Development and local still accept it.
    #[tokio::test]
    async fn no_auth_is_refused_outside_development() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let seed_no_auth = NetworkUrls {
            bootstrap: Some("https://bs.test".to_string()),
            relay: Some("https://relay.test".to_string()),
            auth: None,
        };
        // Source 1: seed URLs, provision without network_config.
        let mut from_seed = provision_response(&f, &proof, &f.signer);
        from_seed.as_object_mut().unwrap().remove("network_config");
        // Source 2: provision network_config with bootstrap/relay, no auth, no seed URLs.
        let mut from_provision = provision_response(&f, &proof, &f.signer);
        from_provision["network_config"] =
            json!({ "bootstrap_url": "https://bs.test", "relay_url": "https://relay.test" });
        for (resp, seed) in [
            (&from_seed, seed_no_auth.clone()),
            (&from_provision, NetworkUrls::default()),
        ] {
            let seeded = seed.bootstrap.is_some();
            for universe in [Universe::Staging, Universe::Production] {
                let dna = f.dna.to_string();
                let seed = seed.clone();
                let err = authenticate_provision(
                    universe,
                    resp,
                    &f.agent.to_string(),
                    std::slice::from_ref(&f.signer),
                    |signer| network_urls_for_signer(signer, |_| None, seed),
                    |_c| async move { Ok(dna) },
                )
                .await
                .unwrap_err();
                assert!(
                    err.to_string()
                        .contains("joins only authenticated Unyt networks"),
                    "{universe} seeded={seeded}: {err}"
                );
                assert!(err.to_string().contains(&universe.to_string()), "{err}");
            }
            for universe in [Universe::Development, Universe::Local] {
                let dna = f.dna.to_string();
                let seed = seed.clone();
                let p = authenticate_provision(
                    universe,
                    resp,
                    &f.agent.to_string(),
                    std::slice::from_ref(&f.signer),
                    |signer| network_urls_for_signer(signer, |_| None, seed),
                    |_c| async move { Ok(dna) },
                )
                .await
                .unwrap();
                assert_eq!(p.config.auth_server_url, "", "{universe} seeded={seeded}");
            }
        }
    }

    /// A seed that sets only `unytAuthUrl` still supplies it: provision bootstrap and relay
    /// merge with the seed's auth — each seed field fills independently.
    #[tokio::test]
    async fn a_seed_auth_url_applies_without_seed_transport() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let mut resp = provision_response(&f, &proof, &f.signer);
        resp["network_config"] = json!({ "bootstrap_url": "https://bs.provision", "relay_url": "https://relay.provision" });
        let seed = crate::runtime_service::BootstrapSeed {
            unyt_auth_url: Some("https://auth.seed".to_string()),
            ..Default::default()
        }
        .unyt_network_urls();
        let dna = f.dna.to_string();
        let p = authenticate_provision(
            Universe::Staging,
            &resp,
            &f.agent.to_string(),
            std::slice::from_ref(&f.signer),
            |signer| network_urls_for_signer(signer, |_| None, seed),
            |_c| async move { Ok(dna) },
        )
        .await
        .unwrap();
        assert_eq!(p.config.bootstrap_url, "https://bs.provision");
        assert_eq!(p.config.relay_url, "https://relay.provision");
        assert_eq!(p.config.auth_server_url, "https://auth.seed");
    }

    /// Each MainNet URL can be replaced. A blank value keeps the pinned one.
    /// The lookup stands in for the environment, so this test does not mutate it.
    #[test]
    fn mainnet_urls_follow_operator_overrides_and_fall_back_when_unset() {
        let pinned = JoiningConfig::mainnet();
        let urls = mainnet_network_urls(|key| match key {
            MAINNET_RELAY_URL_ENV => Some("  https://relay.override  ".to_string()),
            MAINNET_AUTH_URL_ENV => Some("   ".to_string()),
            _ => None,
        });
        assert_eq!(urls.0, pinned.bootstrap_url);
        assert_eq!(urls.1, "https://relay.override");
        assert_eq!(urls.2, pinned.auth_server_url);
    }

    #[tokio::test]
    async fn a_valid_provision_authenticates() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let resp = provision_response(&f, &proof, &f.signer);
        let p = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap();
        assert_eq!(p.membrane_proof, proof);
        assert_eq!(p.dna_hash, f.dna.to_string());
        assert_eq!(p.config.network_seed, "prod-1-0-0");
        assert_eq!(p.config.bootstrap_url, "https://bs.test");
    }

    #[tokio::test]
    async fn an_untrusted_signer_is_refused() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let resp = provision_response(&f, &proof, &f.signer);
        let err = auth(&f, &resp, &[JoiningConfig::mainnet().joining_server_signer])
            .await
            .unwrap_err();
        assert!(err.to_string().contains("does not trust"), "{err}");
    }

    #[tokio::test]
    async fn a_proof_by_another_key_is_refused() {
        let f = fixture();
        let other = SigningKey::from_bytes(&[8u8; 32]);
        let proof = make_proof(&other, &f.agent, &f.dna);
        let resp = provision_response(&f, &proof, &f.signer);
        let err = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap_err();
        assert!(err.to_string().contains("another key"), "{err}");
    }

    #[tokio::test]
    async fn a_tampered_proof_is_refused() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        // Same signer field, data changed after signing: re-encode with another nonce.
        let raw = base64::engine::general_purpose::STANDARD
            .decode(&proof)
            .unwrap();
        let mut env = rmpv::decode::read_value(&mut raw.as_slice()).unwrap();
        if let rmpv::Value::Map(ref mut m) = env {
            for (k, v) in m.iter_mut() {
                if k.as_str() == Some("data") {
                    if let rmpv::Value::Map(ref mut d) = v {
                        for (dk, dv) in d.iter_mut() {
                            if dk.as_str() == Some("nonce") {
                                *dv = "ffff".into();
                            }
                        }
                    }
                }
            }
        }
        let mut out = Vec::new();
        rmpv::encode::write_value(&mut out, &env).unwrap();
        let tampered = base64::engine::general_purpose::STANDARD.encode(out);
        let resp = provision_response(&f, &tampered, &f.signer);
        let err = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap_err();
        assert!(err.to_string().contains("does not verify"), "{err}");
    }

    #[tokio::test]
    async fn a_proof_for_another_agent_is_refused() {
        let f = fixture();
        let proof = make_proof(&f.signing, &agent_from_core([1u8; 32]), &f.dna);
        let resp = provision_response(&f, &proof, &f.signer);
        let err = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap_err();
        assert!(err.to_string().contains("another agent"), "{err}");
    }

    #[tokio::test]
    async fn a_proof_for_another_dna_is_refused() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &dna_from_core([6u8; 32]));
        let resp = provision_response(&f, &proof, &f.signer);
        let err = auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .unwrap_err();
        assert!(err.to_string().contains("another DNA"), "{err}");
    }

    #[tokio::test]
    async fn a_provision_without_roles_is_refused() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let resp = json!({ "membrane_proofs": { f.dna.to_string(): proof } });
        assert!(auth(&f, &resp, std::slice::from_ref(&f.signer))
            .await
            .is_err());
    }

    #[tokio::test]
    async fn config_and_proof_are_stored_as_one_value() {
        use crate::db::Ad4mDb;
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let p = auth(
            &f,
            &provision_response(&f, &proof, &f.signer),
            std::slice::from_ref(&f.signer),
        )
        .await
        .unwrap();
        store_provision(&p).unwrap();
        assert_eq!(stored_provision(), Some(p.clone()));
        // The install reads both halves from the same stored value.
        assert_eq!(crate::unyt_service::joining_config(), p.config);
        assert_eq!(crate::unyt_service::get_membrane_proof(), Some(proof));
    }

    /// The bundled v1.0.1 alliance DNA with MainNet's modifiers has the DNA hash the live
    /// joining service publishes in `GET https://1-0-0-joining.unyt.co/v1/info`.
    #[tokio::test]
    async fn mainnet_modifiers_give_the_published_dna_hash() {
        let hash = crate::unyt_service::alliance_dna_hash(&JoiningConfig::mainnet())
            .await
            .unwrap();
        assert_eq!(
            hash,
            "uhC0kOBWuVS8XSQI7R2XR8ejKufABXyMGyTETbfEzrC6GPd_2hlSf"
        );
        assert_eq!(hash, crate::unyt_service::MAINNET_DNA_HASH);
    }

    /// A2: an installed wallet cell is never removed without an explicit replace, and an
    /// unknown installed hash counts as "different".
    #[test]
    fn the_install_plan_keeps_an_installed_cell_unless_told_to_replace_it() {
        let a = "uhC0kA";
        let b = "uhC0kB";
        assert_eq!(
            plan_install(false, None, a, false),
            Ok(InstallPlan::Install)
        );
        assert_eq!(plan_install(true, Some(a), a, false), Ok(InstallPlan::Keep));
        assert_eq!(plan_install(true, Some(a), a, true), Ok(InstallPlan::Keep));
        assert!(plan_install(true, Some(b), a, false).is_err());
        assert!(plan_install(true, None, a, false).is_err());
        assert_eq!(
            plan_install(true, Some(b), a, true),
            Ok(InstallPlan::Replace)
        );
        assert_eq!(plan_install(true, None, a, true), Ok(InstallPlan::Replace));
        let err = plan_install(true, Some(b), a, false).unwrap_err();
        assert!(err.to_string().contains("replace"), "{err}");
    }

    /// A2: a failed install puts the previous provision back; a good one keeps the new one.
    #[tokio::test]
    async fn a_failed_install_restores_the_previous_provision() {
        use std::sync::Mutex;
        let restored: Mutex<Vec<Option<String>>> = Mutex::new(vec![]);
        let previous = Some("old".to_string());
        let r = install_or_roll_back(
            previous.clone(),
            async { Err(anyhow!("genesis failed")) },
            |p| {
                restored.lock().unwrap().push(p);
                std::future::ready(Ok(()))
            },
        )
        .await;
        assert!(r.is_err());
        assert_eq!(*restored.lock().unwrap(), vec![Some("old".to_string())]);

        restored.lock().unwrap().clear();
        let r = install_or_roll_back(previous, async { Ok(()) }, |p| {
            restored.lock().unwrap().push(p);
            std::future::ready(Ok(()))
        })
        .await;
        assert!(r.is_ok());
        assert!(restored.lock().unwrap().is_empty());
    }
    #[tokio::test]
    async fn authenticated_whitespace_proof_is_stored_in_the_decoded_representation() {
        let f = fixture();
        let proof = make_proof(&f.signing, &f.agent, &f.dna);
        let response = provision_response(&f, &format!(" {proof}\n"), &f.signer);
        let stored = auth(&f, &response, std::slice::from_ref(&f.signer))
            .await
            .unwrap();
        assert_eq!(stored.membrane_proof, proof);
        assert!(base64::engine::general_purpose::STANDARD
            .decode(&stored.membrane_proof)
            .is_ok());
    }

    #[test]
    fn partial_enable_failure_retains_the_provision_of_the_actual_cell() {
        let previous = StoredProvision {
            config: JoiningConfig::mainnet(),
            membrane_proof: "proof".into(),
            dna_hash: "A".into(),
            agent_key: "agent".into(),
        };
        assert_eq!(
            failed_install_state(Some(&previous), "B", Some("B")).unwrap(),
            FailedInstallState::New
        );
        assert_eq!(
            failed_install_state(Some(&previous), "B", Some("A")).unwrap(),
            FailedInstallState::Previous
        );
        assert_eq!(
            failed_install_state(Some(&previous), "B", None).unwrap(),
            FailedInstallState::Missing
        );
        assert!(failed_install_state(Some(&previous), "B", Some("unknown")).is_err());
    }

    /// Network setup failing on a kept same-DNA cell reports that the wallet is intact.
    #[test]
    fn network_failure_on_a_kept_same_dna_cell_reports_an_intact_wallet() {
        let previous = StoredProvision {
            config: JoiningConfig::mainnet(),
            membrane_proof: "proof".into(),
            dna_hash: "A".into(),
            agent_key: "agent".into(),
        };
        let state = failed_install_state(Some(&previous), "A", Some("A")).unwrap();
        assert_eq!(state, FailedInstallState::Kept);
        let error = failed_install_error(&state);
        assert!(error.starts_with("network configuration of the kept wallet cell failed"));
        assert!(error.contains("source chain is intact"));
        assert!(!error.contains("Previous wallet was not restored"));
        // A replacement with another DNA still reports the replacement error.
        let state = failed_install_state(Some(&previous), "B", Some("B")).unwrap();
        assert!(failed_install_error(&state).starts_with("replacement cell remains installed"));
    }

    /// The signer file is created once (0600) and read back as the same key.
    #[test]
    fn testnet_signer_is_created_once_and_read_back() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("signer.key");
        let (key, signer) = load_or_create_testnet_signer(&path).unwrap();
        let (again, signer_again) = load_or_create_testnet_signer(&path).unwrap();
        assert_eq!(key.to_bytes(), again.to_bytes());
        assert_eq!(signer, signer_again);
        assert!(signer.starts_with("uhCAk"), "{signer}");
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
            assert_eq!(mode, 0o600);
        }
        std::fs::write(&path, "not hex").unwrap();
        assert!(load_or_create_testnet_signer(&path).is_err());
    }

    /// A provision the test-network tool writes passes the executor's own checks: the signer
    /// is trusted by env, the proof is for the agent and the DNA hash the bundled DNA gives
    /// the seed, progenitor and signer. Another seed gives another hash.
    #[tokio::test]
    async fn testnet_provision_passes_authenticate_provision() {
        let signing = SigningKey::from_bytes(&[3u8; 32]);
        let signer = agent_from_core(signing.verifying_key().to_bytes()).to_string();
        let agent = agent_from_core([11u8; 32]).to_string();
        let progenitor = agent_from_core([12u8; 32]).to_string();
        let (hash, provision) = testnet_provision(&signing, "seed-a", &progenitor, &agent)
            .await
            .unwrap();
        let stored = authenticate_provision(
            Universe::Development,
            &provision,
            &agent,
            std::slice::from_ref(&signer),
            |_| NetworkUrls {
                bootstrap: Some("http://127.0.0.1:1".to_string()),
                relay: Some("http://127.0.0.1:1".to_string()),
                auth: Some("http://127.0.0.1:2".to_string()),
            },
            |c| async move { crate::unyt_service::alliance_dna_hash(&c).await },
        )
        .await
        .unwrap();
        assert_eq!(stored.dna_hash, hash);
        assert_eq!(stored.config.network_seed, "seed-a");
        assert_eq!(stored.config.progenitor_pubkey, progenitor);
        assert_eq!(stored.config.joining_server_signer, signer);

        let (other, _) = testnet_provision(&signing, "seed-b", &progenitor, &agent)
            .await
            .unwrap();
        assert_ne!(other, hash);
        // A proof for another executor key does not authenticate for this one.
        let stranger = agent_from_core([13u8; 32]).to_string();
        let (_, for_other) = testnet_provision(&signing, "seed-a", &progenitor, &stranger)
            .await
            .unwrap();
        let err = authenticate_provision(
            Universe::Development,
            &for_other,
            &agent,
            std::slice::from_ref(&signer),
            |_| NetworkUrls {
                bootstrap: Some("http://127.0.0.1:1".into()),
                relay: Some("http://127.0.0.1:1".into()),
                auth: Some("http://127.0.0.1:2".into()),
            },
            |c| async move { crate::unyt_service::alliance_dna_hash(&c).await },
        )
        .await
        .unwrap_err();
        assert!(err.to_string().contains("another agent"), "{err}");
    }

    /// Bad inputs are refused before anything is signed.
    #[tokio::test]
    async fn testnet_provision_refuses_bad_keys_and_an_empty_seed() {
        let signing = SigningKey::from_bytes(&[3u8; 32]);
        let agent = agent_from_core([11u8; 32]).to_string();
        assert!(testnet_provision(&signing, "s", "not-a-key", &agent)
            .await
            .is_err());
        assert!(testnet_provision(&signing, "s", &agent, "not-a-key")
            .await
            .is_err());
        assert!(testnet_provision(&signing, "", &agent, &agent)
            .await
            .is_err());
    }

    #[test]
    fn env_overrides_only_on_development_and_local() {
        let set = [TRUSTED_SIGNERS_ENV];
        assert!(check_env_overrides(Universe::Development, &set).is_ok());
        assert!(check_env_overrides(Universe::Local, &set).is_ok());
        assert!(check_env_overrides(Universe::Staging, &set).is_err());
        let err = check_env_overrides(Universe::Production, &set).unwrap_err();
        assert!(err.contains(TRUSTED_SIGNERS_ENV));
        for n in Universe::ALL {
            assert!(check_env_overrides(n, &[]).is_ok());
        }
    }

    #[test]
    fn set_env_overrides_ignores_blank() {
        let lookup = |k: &str| match k {
            MAINNET_RELAY_URL_ENV => Some("https://r".to_string()),
            TEST_AUTH_URL_ENV => Some("   ".to_string()),
            _ => None,
        };
        assert_eq!(set_env_overrides(&lookup), vec![MAINNET_RELAY_URL_ENV]);
    }

    #[test]
    fn trusted_signers_replace_pinned_and_fail_closed() {
        let env = |k: &str| (k == TRUSTED_SIGNERS_ENV).then(|| "uhCAkExtra, ,".to_string());
        let pinned = JoiningConfig::mainnet().joining_server_signer;
        let seed = vec!["uhCAkSeed".to_string()];
        assert_eq!(
            trusted_signers_for(Universe::Production, &seed, env),
            vec!["uhCAkSeed".to_string()]
        );
        assert!(!trusted_signers_for(Universe::Production, &seed, env).contains(&pinned));
        // Development placeholder: trusts nothing, no pinned fallback.
        let placeholder = vec![
            "PLACEHOLDER-unyt-signer".to_string(),
            "TODO-development-unyt-signer".to_string(),
            "".to_string(),
        ];
        assert!(trusted_signers_for(Universe::Staging, &placeholder, |_| None).is_empty());
        assert!(trusted_signers_for(Universe::Development, &placeholder, |_| None).is_empty());
        // Only development takes env signers.
        assert_eq!(
            trusted_signers_for(Universe::Development, &placeholder, env),
            vec!["uhCAkExtra".to_string()]
        );
        assert!(trusted_signers_for(Universe::Staging, &placeholder, env).is_empty());
    }
}

/// The request to identity services ([`request_provision`]) against a local mock of them.
#[cfg(test)]
mod request_tests {
    use super::*;
    use crate::identity::membrane::{Membrane, STORE_UNREACHABLE};
    use mockito::Matcher;
    use serde_json::json;
    use std::sync::{Arc, Mutex};

    const AGENT: &str = "uhCAkAgentKey";
    const EMAIL: &str = "person@example.com";
    const DID: &str = "did:scid:coasys:1:EKYperson";

    fn client() -> reqwest::Client {
        join_client()
    }

    /// A signature for the tests whose identity services do not check it.
    async fn any_signature(_body: Vec<u8>) -> Result<[u8; 64], AnyError> {
        Ok([0; 64])
    }

    /// The executor POSTs the join body as JSON to `/api/unyt/join`: the agent key, the email, the
    /// identity of the membrane, the identity services it is for and the time. The membrane is
    /// signed for that URL and those exact body bytes, the agent signature header is the agent
    /// key's Ed25519 signature of the bytes identity services received, and the answer comes back.
    #[tokio::test]
    async fn the_request_carries_the_membrane_and_the_agent_signature_of_the_body() {
        let mut server = mockito::Server::new_async().await;
        let answer = json!({
            "membrane_proofs": { "alliance": "cHJvb2Y=" },
            "roles": { "alliance": { "membrane_proof": "cHJvb2Y=" } },
            "network_config": {},
            "linker_urls": []
        });
        let agent_signing = SigningKey::from_bytes(&[42; 32]);
        let agent_key = agent_from_core(agent_signing.verifying_key().to_bytes()).to_string();
        // What identity services received: the body bytes and every agent signature header.
        let received: Arc<Mutex<Option<(Vec<u8>, Vec<String>)>>> = Arc::default();
        let recorder = received.clone();
        let reply = answer.to_string();
        let mock = server
            .mock("POST", JOIN_PATH)
            .match_header(MEMBRANE_HEADER, "membrane-value")
            .match_header("content-type", "application/json")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body_from_request(move |request| {
                let headers = request
                    .header(AGENT_SIGNATURE_HEADER)
                    .iter()
                    .map(|value| value.to_str().unwrap().to_string())
                    .collect();
                *recorder.lock().unwrap() = Some((request.body().unwrap().clone(), headers));
                reply.clone().into_bytes()
            })
            .expect(1)
            .create_async()
            .await;
        let signed = Arc::new(Mutex::new(None));
        let seen = signed.clone();
        // A trailing slash on the seed's URL makes no double slash, and is no part of the audience.
        let base = format!("{}/", server.url());
        let before = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_secs();
        let got = request_provision(
            &client(),
            Some(&base),
            &agent_key,
            EMAIL,
            Some(DID),
            |body| async move { Ok(agent_signing.sign(&body).to_bytes()) },
            |url, body| async move {
                *seen.lock().unwrap() = Some((url, body));
                Membrane::Header("membrane-value".into())
            },
        )
        .await
        .unwrap();
        let after = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_secs();
        mock.assert_async().await;
        assert_eq!(got, answer);

        let (posted, headers) = received.lock().unwrap().take().unwrap();
        let body: JsonValue = serde_json::from_slice(&posted).unwrap();
        let issued_at = body["issuedAt"].as_u64().expect("issuedAt is unix seconds");
        assert!((before..=after).contains(&issued_at), "{issued_at}");
        assert_eq!(
            body,
            json!({
                "agentKey": agent_key,
                "email": EMAIL,
                "did": DID,
                "audience": server.url(),
                "issuedAt": issued_at,
            })
        );

        // One header: the agent key's signature of the exact bytes posted.
        assert_eq!(headers.len(), 1, "{headers:?}");
        let signature = base64::engine::general_purpose::URL_SAFE_NO_PAD
            .decode(&headers[0])
            .expect("base64url without padding");
        let signature = ed25519_dalek::Signature::from_slice(&signature).expect("64 bytes");
        let public = AgentPubKey::try_from(agent_key.as_str()).unwrap();
        let public =
            ed25519_dalek::VerifyingKey::from_bytes(public.get_raw_32().try_into().unwrap())
                .unwrap();
        public
            .verify_strict(&posted, &signature)
            .expect("the agent key signed the posted body");

        // The membrane is for the same URL and the same bytes.
        let (url, membrane_body) = signed.lock().unwrap().take().unwrap();
        assert_eq!(url, format!("{}{JOIN_PATH}", server.url()));
        assert_eq!(membrane_body, posted);
    }

    /// Each error code of identity services gives its own sentence, keeps its status, and keeps
    /// the code and the correlation id.
    #[tokio::test]
    async fn each_error_code_of_identity_services_maps_to_a_clear_error() {
        let cases = [
            (401, "membrane-required", "must join a Coasys ID first"),
            (401, "membrane-invalid", "refused the main agent's membrane"),
            (
                403,
                "email-not-vouched",
                "not the one this Coasys ID was vouched with",
            ),
            (409, "agent-limit", "joined the most Unyt agents it may"),
            (
                403,
                "agent-signature-invalid",
                "did not accept the Unyt agent key's signature of the join request",
            ),
            (
                409,
                "agent-already-joined",
                "another Coasys ID already holds this executor's Unyt agent key",
            ),
            (429, "RATE_LIMITED", "too many join requests"),
            (502, "joining-failed", "joining service did not issue"),
            (503, "joining-unconfigured", "do not offer Unyt joining"),
            (418, "something-new", "refused the join (418 something-new)"),
        ];
        for (status, code, sentence) in cases {
            let mut server = mockito::Server::new_async().await;
            server
                .mock("POST", JOIN_PATH)
                .with_status(status)
                .with_header("content-type", "application/json")
                .with_body(
                    json!({
                        "error": { "code": code, "message": format!("msg of {code}") },
                        "correlationId": "corr-7"
                    })
                    .to_string(),
                )
                .create_async()
                .await;
            let err = request_provision(
                &client(),
                Some(&server.url()),
                AGENT,
                EMAIL,
                Some(DID),
                any_signature,
                |_, _| async { Membrane::Header("m".into()) },
            )
            .await
            .unwrap_err();
            assert_eq!(
                err,
                JoinRequestError::Refused {
                    status: status as u16,
                    code: code.into(),
                    message: format!("msg of {code}"),
                    correlation_id: Some("corr-7".into()),
                }
            );
            // A 401 would end the client's session: membrane refusals answer 403.
            let answered = if status == 401 { 403 } else { status as u16 };
            assert_eq!(err.status(), answered, "{code}");
            assert_eq!(err.code(), Some(code));
            let text = err.to_string();
            assert!(text.contains(sentence), "{code}: {text}");
            assert!(text.contains(&format!("msg of {code}")), "{code}: {text}");
            assert!(text.contains("corr-7"), "{code}: {text}");
        }
    }

    /// An answer that is no error document still refuses, with its status.
    #[tokio::test]
    async fn a_refusal_without_an_error_document_keeps_its_status() {
        let mut server = mockito::Server::new_async().await;
        server
            .mock("POST", JOIN_PATH)
            .with_status(500)
            .with_body("oops")
            .create_async()
            .await;
        let err = request_provision(
            &client(),
            Some(&server.url()),
            AGENT,
            EMAIL,
            Some(DID),
            any_signature,
            |_, _| async { Membrane::Header("m".into()) },
        )
        .await
        .unwrap_err();
        assert_eq!(err.status(), 500);
        assert_eq!(err.code(), Some(""));
        assert_eq!(err.correlation_id(), None);
    }

    /// A main agent with no membrane is refused with a clear error, and no request is sent: a
    /// store refusal (Bare) and no identity at all (Unsigned) say the executor must join a
    /// Coasys ID first; an unreachable store says to try again.
    #[tokio::test]
    async fn no_membrane_refuses_before_any_request() {
        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("POST", Matcher::Any)
            .expect(0)
            .create_async()
            .await;
        for (membrane, expected) in [
            (
                Membrane::Bare("not-vouched".into()),
                JoinRequestError::NoCoasysId(Some("not-vouched".into())),
            ),
            (Membrane::Unsigned, JoinRequestError::NoCoasysId(None)),
            (
                Membrane::Authorization("Bearer x".into()),
                JoinRequestError::NoCoasysId(None),
            ),
            (
                Membrane::Bare(STORE_UNREACHABLE.into()),
                JoinRequestError::StoreUnreachable,
            ),
        ] {
            let err = request_provision(
                &client(),
                Some(&server.url()),
                AGENT,
                EMAIL,
                Some(DID),
                any_signature,
                |_, _| {
                    let membrane = membrane.clone();
                    async move { membrane }
                },
            )
            .await
            .unwrap_err();
            assert_eq!(err, expected);
            if let JoinRequestError::NoCoasysId(_) = err {
                assert_eq!(err.status(), 403);
                assert!(
                    err.to_string().contains("must join a Coasys ID first"),
                    "{err}"
                );
            } else {
                assert_eq!(err.status(), 503);
            }
        }
        mock.assert_async().await;
    }

    /// A main agent that speaks for no identity, or a Unyt agent key that cannot sign, sends no
    /// request.
    #[tokio::test]
    async fn no_identity_or_no_agent_signature_sends_no_request() {
        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("POST", Matcher::Any)
            .expect(0)
            .create_async()
            .await;
        let err = request_provision(
            &client(),
            Some(&server.url()),
            AGENT,
            EMAIL,
            None,
            any_signature,
            |_, _| async { Membrane::Header("m".into()) },
        )
        .await
        .unwrap_err();
        assert_eq!(err, JoinRequestError::NoCoasysId(None));
        assert_eq!(err.status(), 403);

        let err = request_provision(
            &client(),
            Some(&server.url()),
            AGENT,
            EMAIL,
            Some(DID),
            |_| async { Err(anyhow!("lair is locked")) },
            |_, _| async { Membrane::Header("m".into()) },
        )
        .await
        .unwrap_err();
        assert_eq!(
            err,
            JoinRequestError::AgentSignature("lair is locked".into())
        );
        assert_eq!(err.status(), 500);
        assert!(err.to_string().contains("lair is locked"), "{err}");
        mock.assert_async().await;

        // An identity that could not be read is no answer about a Coasys ID: 500, not 403.
        let err = JoinRequestError::IdentityUnread("database is locked".into());
        assert_eq!(err.status(), 500);
        assert!(err.to_string().contains("could not be read"), "{err}");
    }

    /// A seed with no identity services cannot join.
    #[tokio::test]
    async fn a_seed_without_identity_services_cannot_join() {
        for base in [None, Some(""), Some("  ")] {
            let err = request_provision(
                &client(),
                base,
                AGENT,
                EMAIL,
                Some(DID),
                any_signature,
                |_, _| async { Membrane::Header("m".into()) },
            )
            .await
            .unwrap_err();
            assert_eq!(err, JoinRequestError::NoIdentityServices);
        }
    }

    /// An answer that is not a provision is refused before the conductor is needed.
    #[test]
    fn an_answer_without_the_alliance_role_or_its_proof_is_refused() {
        for answer in [
            json!({}),
            json!({ "membrane_proofs": { "uhC0k": "cHJvb2Y=" } }),
            json!({ "roles": { "alliance": { "dna_modifiers": {
                "network_seed": "prod-1-0-0",
                "properties": { "progenitor_pubkey": "uhCAkA", "joining_server_signer": "uhCAkB" }
            } } } }),
        ] {
            assert!(check_provision_shape(&answer).is_err(), "{answer}");
        }
    }

    /// The email is trimmed; one that is no address is refused.
    #[test]
    fn the_email_must_be_an_address() {
        assert_eq!(checked_email("  a@b.example ").unwrap(), "a@b.example");
        for bad in ["", " ", "a", "@b", "a@"] {
            assert!(checked_email(bad).is_err(), "{bad}");
        }
    }
}
