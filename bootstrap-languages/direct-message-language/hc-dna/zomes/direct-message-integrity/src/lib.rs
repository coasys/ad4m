//! Entries, links and validation of one agent's direct-message network.
//!
//! The DNA is templated per recipient: its `recipient_did` property names the agent whose
//! inbox it is. Everything a sender writes for the recipient is a [`SealedBox`], sealed to
//! that DID's key before it reaches the DNA, so the network holds only ciphertext. The
//! recipient's Holochain agent cannot be templated in (its key is chosen per language and per
//! local user after the language exists), so the recipient registers it at run time with a
//! [`RecipientAgent`] entry the DID's key signs; validation checks that signature, so no other
//! agent can receive the recipient's live messages or answer for its status.

use hdi::prelude::*;

/// The most hex characters a sealed message's ciphertext may hold: 256 KiB of ciphertext.
pub const MAX_CIPHERTEXT_HEX: usize = 512 * 1024;

/// The prefix of the bytes a recipient's DID key signs to register a Holochain agent: the
/// prefix, then the agent's 39 raw key bytes.
pub const RECIPIENT_AGENT_TAG: &[u8] = b"ad4m:direct-message:recipient-agent:v1:";

/// A box sealed to the recipient's DID (`rust-executor/src/agent/sealed_box.rs` opens it):
/// an ephemeral X25519 key, a 12-byte nonce and the AES-256-GCM ciphertext, all hex.
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes, PartialEq, Eq)]
#[serde(rename_all = "camelCase")]
pub struct SealedBox {
    pub ephemeral_public_key: String,
    pub nonce: String,
    pub ciphertext: String,
}

impl SealedBox {
    /// Why this is not a well-formed box, if it is not. Says nothing about who can open it.
    pub fn malformed(&self) -> Option<String> {
        fn hex_of_len(value: &str, len: usize) -> bool {
            value.len() == len && value.bytes().all(|b| b.is_ascii_hexdigit())
        }
        if !hex_of_len(&self.ephemeral_public_key, 64) {
            return Some("ephemeralPublicKey is not 32 bytes of hex".into());
        }
        if !hex_of_len(&self.nonce, 24) {
            return Some("nonce is not 12 bytes of hex".into());
        }
        let ciphertext = &self.ciphertext;
        // At least the 16-byte GCM tag.
        if ciphertext.len() < 32
            || ciphertext.len() > MAX_CIPHERTEXT_HEX
            || ciphertext.len() % 2 != 0
            || !ciphertext.bytes().all(|b| b.is_ascii_hexdigit())
        {
            return Some(format!(
                "ciphertext is not hex of 16 to {} bytes",
                MAX_CIPHERTEXT_HEX / 2
            ));
        }
        None
    }
}

/// A message a sender left in the recipient's inbox: public, so it waits on the network
/// while the recipient is offline, and sealed, so only the recipient reads it.
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct InboxMessage(pub SealedBox);

app_entry!(InboxMessage);

/// The recipient's own copy of a message, on its private source chain: one per inbox message
/// it fetched (`origin` = the inbox link) and one per message that reached it live (`origin`
/// = none). Still sealed: the recipient's executor opens it when it reads the inbox.
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct StoredMessage {
    pub sealed: SealedBox,
    pub origin: Option<ActionHash>,
}

app_entry!(StoredMessage);

/// The recipient's latest status, on its private source chain, as the JSON of the
/// `PerspectiveExpression` its DID signed. Answered to anyone who asks the recipient's agent.
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct StatusUpdate(pub String);

app_entry!(StatusUpdate);

/// A Holochain agent of the recipient, with the recipient DID's Ed25519 signature over
/// [`RECIPIENT_AGENT_TAG`] and the agent's raw key. Only its own agent may write it.
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct RecipientAgent {
    pub agent: AgentPubKey,
    pub signature: Vec<u8>,
}

app_entry!(RecipientAgent);

/// The anchor the recipient's inbox and agents hang from. Only hashed, never written.
#[derive(Clone, Debug, Serialize, Deserialize, SerializedBytes)]
pub struct Recipient(pub String);

app_entry!(Recipient);

#[hdk_entry_types]
#[unit_enum(UnitEntryTypes)]
pub enum EntryTypes {
    #[entry_type(visibility = "public")]
    InboxMessage(InboxMessage),
    #[entry_type(visibility = "private")]
    StoredMessage(StoredMessage),
    #[entry_type(visibility = "private")]
    StatusUpdate(StatusUpdate),
    #[entry_type(visibility = "public")]
    RecipientAgent(RecipientAgent),
    #[entry_type(visibility = "public")]
    Recipient(Recipient),
}

#[hdk_link_types]
pub enum LinkTypes {
    /// Recipient anchor -> `InboxMessage`.
    Message,
    /// Recipient anchor -> `RecipientAgent`.
    RecipientAgent,
}

#[derive(Serialize, Deserialize, Debug, SerializedBytes)]
pub struct Properties {
    pub recipient_did: String,
}

/// The `recipient_did` this DNA was templated with.
pub fn recipient_did() -> ExternResult<String> {
    let properties = Properties::try_from(dna_info()?.modifiers.properties).map_err(|e| {
        wasm_error!(WasmErrorInner::Guest(format!(
            "the DNA has no recipient_did property: {e}"
        )))
    })?;
    Ok(properties.recipient_did)
}

/// The hash the recipient's inbox and agents hang from.
pub fn recipient_anchor() -> ExternResult<EntryHash> {
    hash_entry(Recipient(recipient_did()?))
}

/// The bytes the recipient's DID key signs to register `agent`.
pub fn recipient_agent_payload(agent: &AgentPubKey) -> Vec<u8> {
    let mut payload = RECIPIENT_AGENT_TAG.to_vec();
    payload.extend_from_slice(agent.get_raw_39());
    payload
}

/// The Ed25519 key of an Ed25519 `did:key` (multicodec `0xed01`, base58btc), as an
/// `AgentPubKey` so the host can verify a signature with it.
fn did_key_ed25519(did: &str) -> Result<AgentPubKey, String> {
    let did = did.split('#').next().unwrap_or(did);
    let encoded = did
        .strip_prefix("did:key:z")
        .ok_or_else(|| format!("{did} is not a base58btc did:key"))?;
    let bytes = bs58::decode(encoded)
        .into_vec()
        .map_err(|e| format!("{did} is not base58btc: {e}"))?;
    match bytes.as_slice() {
        [0xed, 0x01, key @ ..] if key.len() == 32 => Ok(AgentPubKey::from_raw_32(key.to_vec())),
        _ => Err(format!("{did} is not an Ed25519 did:key")),
    }
}

/// Whether the recipient's DID key signed `registration`.
fn signed_by_recipient(registration: &RecipientAgent) -> ExternResult<bool> {
    let did = recipient_did()?;
    let key = match did_key_ed25519(&did) {
        Ok(key) => key,
        Err(_) => return Ok(false),
    };
    let signature: [u8; 64] = match registration.signature.as_slice().try_into() {
        Ok(signature) => signature,
        Err(_) => return Ok(false),
    };
    verify_signature_raw(
        key,
        Signature::from(signature),
        recipient_agent_payload(&registration.agent),
    )
}

fn invalid(reason: impl Into<String>) -> ExternResult<ValidateCallbackResult> {
    Ok(ValidateCallbackResult::Invalid(reason.into()))
}

fn validate_entry(entry: EntryTypes, author: &AgentPubKey) -> ExternResult<ValidateCallbackResult> {
    match entry {
        EntryTypes::InboxMessage(InboxMessage(sealed)) => match sealed.malformed() {
            Some(reason) => invalid(format!("inbox message: {reason}")),
            None => Ok(ValidateCallbackResult::Valid),
        },
        EntryTypes::StoredMessage(stored) => match stored.sealed.malformed() {
            Some(reason) => invalid(format!("stored message: {reason}")),
            None => Ok(ValidateCallbackResult::Valid),
        },
        EntryTypes::StatusUpdate(_) => Ok(ValidateCallbackResult::Valid),
        EntryTypes::RecipientAgent(registration) => {
            if &registration.agent != author {
                return invalid("an agent registers only itself as the recipient's agent");
            }
            if !signed_by_recipient(&registration)? {
                return invalid("the recipient's DID key did not sign this registration");
            }
            Ok(ValidateCallbackResult::Valid)
        }
        // The anchor is only hashed; writing it adds nothing.
        EntryTypes::Recipient(_) => invalid("the recipient anchor is never written"),
    }
}

fn validate_create_link(
    link_type: LinkTypes,
    base: AnyLinkableHash,
    target: AnyLinkableHash,
    author: &AgentPubKey,
) -> ExternResult<ValidateCallbackResult> {
    if base != AnyLinkableHash::from(recipient_anchor()?) {
        return invalid("links hang only from the recipient's anchor");
    }
    let Some(target) = target.into_entry_hash() else {
        return invalid("a link targets an entry");
    };
    let entry = must_get_entry(target)?;
    match link_type {
        LinkTypes::Message => match InboxMessage::try_from(entry.content) {
            Ok(_) => Ok(ValidateCallbackResult::Valid),
            Err(_) => invalid("a message link targets an inbox message"),
        },
        LinkTypes::RecipientAgent => match RecipientAgent::try_from(entry.content) {
            Ok(registration) if &registration.agent == author => Ok(ValidateCallbackResult::Valid),
            Ok(_) => invalid("an agent links only its own registration"),
            Err(_) => invalid("a recipient-agent link targets a registration"),
        },
    }
}

#[hdk_extern]
pub fn validate(op: Op) -> ExternResult<ValidateCallbackResult> {
    match op.flattened::<EntryTypes, LinkTypes>()? {
        FlatOp::CreateEntry(OpEntry::CreateEntry { app_entry, action })
        | FlatOp::CreateRecord(OpRecord::CreateEntry { app_entry, action }) => {
            validate_entry(app_entry, action.author())
        }
        // Nothing is ever changed or taken back: a message stays on the network, so no one
        // can delete what was sent to the recipient.
        FlatOp::CreateEntry(OpEntry::UpdateEntry { .. })
        | FlatOp::CreateRecord(OpRecord::UpdateEntry { .. })
        | FlatOp::CreateRecord(OpRecord::UpdatePrivateEntry { .. })
        | FlatOp::CreateRecord(OpRecord::DeleteEntry { .. })
        | FlatOp::Update(_)
        | FlatOp::Delete(_) => invalid("direct-message entries are never updated or deleted"),
        FlatOp::Link(OpLink::CreateLink { link_type, action })
        | FlatOp::CreateRecord(OpRecord::CreateLink { link_type, action }) => validate_create_link(
            link_type,
            action.base_address.clone(),
            action.target_address.clone(),
            action.author(),
        ),
        FlatOp::Link(OpLink::DeleteLink { .. })
        | FlatOp::CreateRecord(OpRecord::DeleteLink { .. }) => {
            invalid("direct-message links are never deleted")
        }
        _ => Ok(ValidateCallbackResult::Valid),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sealed(ciphertext: &str) -> SealedBox {
        SealedBox {
            ephemeral_public_key: "ab".repeat(32),
            nonce: "cd".repeat(12),
            ciphertext: ciphertext.into(),
        }
    }

    #[test]
    fn a_box_needs_hex_of_the_right_lengths() {
        assert_eq!(sealed(&"ef".repeat(16)).malformed(), None);
        assert!(sealed("ef").malformed().is_some(), "shorter than a GCM tag");
        assert!(sealed(&"zz".repeat(16)).malformed().is_some(), "not hex");
        assert!(sealed(&"e".repeat(33)).malformed().is_some(), "odd length");
        assert!(sealed(&"ef".repeat(MAX_CIPHERTEXT_HEX / 2 + 1))
            .malformed()
            .is_some());
        let mut short_key = sealed(&"ef".repeat(16));
        short_key.ephemeral_public_key = "ab".into();
        assert!(short_key.malformed().is_some());
    }

    #[test]
    fn an_ed25519_did_key_gives_its_key() {
        // Seed 0x01 * 32, as `rust-executor/src/agent/sealed_box.rs` pins it.
        let key =
            did_key_ed25519("did:key:z6Mkon3Necd6NkkyfoGoHxid2znGc59LU3K7mubaRcFbLfLX").unwrap();
        assert_eq!(
            hex_encode(key.get_raw_32()),
            "8a88e3dd7409f195fd52db2d3cba5d72ca6709bf1d94121bf3748801b40f6f5c"
        );
        assert!(
            did_key_ed25519("did:key:zQ3shokFTS3brHcDQrn82RUDfCZESWL1ZdCEJwekUDPQiYBme").is_err()
        );
        assert!(did_key_ed25519("did:web:example.com").is_err());
    }

    fn hex_encode(bytes: &[u8]) -> String {
        bytes.iter().map(|b| format!("{b:02x}")).collect()
    }
}
