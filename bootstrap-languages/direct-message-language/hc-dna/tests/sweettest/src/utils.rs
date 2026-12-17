//! Test utilities for the direct-message DNA.

use std::future::Future;
use std::path::PathBuf;
use std::time::Duration;

use direct_message_integrity::{Properties, SealedBox};
use ed25519_dalek::{Signer, SigningKey};
use futures::future;
use holochain::conductor::api::error::ConductorApiError;
use holochain::sweettest::{
    SweetAgents, SweetCell, SweetConductor, SweetConductorBatch, SweetDnaFile,
};
use holochain_types::prelude::*;
use serde::{de::DeserializeOwned, Serialize};

/// An agent's DID key: what the recipient's executor signs registrations with.
pub struct DidKey {
    pub key: SigningKey,
    pub did: String,
}

impl DidKey {
    pub fn random() -> Self {
        let key = SigningKey::generate(&mut rand::rngs::OsRng);
        let mut multicodec = vec![0xed, 0x01];
        multicodec.extend_from_slice(key.verifying_key().as_bytes());
        let did = format!("did:key:z{}", bs58::encode(multicodec).into_string());
        DidKey { key, did }
    }

    pub fn sign(&self, payload: &[u8]) -> Vec<u8> {
        self.key.sign(payload).to_bytes().to_vec()
    }
}

/// Path to the compiled DNA file
pub fn dna_path() -> PathBuf {
    let manifest_dir = std::env::var("CARGO_MANIFEST_DIR").unwrap();
    PathBuf::from(manifest_dir).join("../../workdir/direct-message-language.dna")
}

/// The DNA templated for `recipient_did`, as the executor templates it.
pub async fn load_dna(recipient_did: &str) -> DnaFile {
    let dna = SweetDnaFile::from_bundle(&dna_path())
        .await
        .expect("Failed to load DNA bundle");
    let properties = SerializedBytes::try_from(Properties {
        recipient_did: recipient_did.to_string(),
    })
    .unwrap();
    dna.update_modifiers(DnaModifiersOpt::none().with_properties(properties))
}

/// `n` networked conductors, one agent each, all in the network of `recipient_did`.
pub async fn setup_conductors(
    n: usize,
    recipient_did: &str,
) -> (SweetConductorBatch, Vec<SweetCell>) {
    holochain_trace::test_run();
    let dna = load_dna(recipient_did).await;
    let mut conductors = SweetConductorBatch::standard(n).await;
    let agents: Vec<AgentPubKey> = future::join_all(
        conductors
            .iter()
            .map(|c| async { SweetAgents::one(c.keystore()).await }),
    )
    .await;
    let apps = conductors
        .setup_app_for_zipped_agents("direct-message-test", &agents, &[dna.clone()])
        .await
        .expect("Failed to setup apps");
    conductors.exchange_peer_info().await;
    let cells = apps.iter().map(|app| app.cells()[0].clone()).collect();
    (conductors, cells)
}

pub async fn call_zome<I, O>(
    conductor: &SweetConductor,
    cell: &SweetCell,
    fn_name: &str,
    payload: I,
) -> O
where
    I: Serialize + std::fmt::Debug,
    O: DeserializeOwned + std::fmt::Debug,
{
    conductor
        .call(&cell.zome("direct-message"), fn_name, payload)
        .await
}

pub async fn call_zome_fallible<I, O>(
    conductor: &SweetConductor,
    cell: &SweetCell,
    fn_name: &str,
    payload: I,
) -> Result<O, ConductorApiError>
where
    I: Serialize + std::fmt::Debug,
    O: DeserializeOwned + std::fmt::Debug,
{
    conductor
        .call_fallible(&cell.zome("direct-message"), fn_name, payload)
        .await
}

/// Registers `cell`'s agent as the recipient's, signed with `did_key`.
pub async fn register(
    conductor: &SweetConductor,
    cell: &SweetCell,
    did_key: &DidKey,
) -> Result<(), ConductorApiError> {
    let payload: Vec<u8> =
        call_zome(conductor, cell, "recipient_agent_registration_payload", ()).await;
    call_zome_fallible(
        conductor,
        cell,
        "register_recipient_agent",
        did_key.sign(&payload),
    )
    .await
}

/// A well-formed box. The DNA never opens one, so its bytes need not decrypt.
pub fn sealed(marker: u8) -> SealedBox {
    SealedBox {
        ephemeral_public_key: "ab".repeat(32),
        nonce: "cd".repeat(12),
        ciphertext: format!("{marker:02x}").repeat(32),
    }
}

/// Polls `check` every 100 ms until it answers `Some`, for at most 60 s.
pub async fn eventually<T, F, Fut>(what: &str, mut check: F) -> T
where
    F: FnMut() -> Fut,
    Fut: Future<Output = Option<T>>,
{
    for _ in 0..600 {
        if let Some(value) = check().await {
            return value;
        }
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
    panic!("timed out waiting for {what}");
}
