//! Signed joins: the statement an agent signs so that an executor can join or
//! resume its call session on an SFU service.
//!
//! The executor signs as the agent it acts for, with the agent's key. The
//! service checks the statement against the agent's `did:key` alone: it
//! needs no executor state and trusts no executor. A session's agent is the
//! agent of the statement that the service verified.
//!
//! The signed bytes are `signing_bytes("coasys:sfu-join:v1", statement)`
//! (`JCS(statement + {"domain": ...})`, section 16 of
//! `docs-src/identity/did-scid-coasys-1.md`). The statement names:
//! - `action`: `join` or `resume`;
//! - `agentDid`: the agent;
//! - `audience`: the service, by its public URL, or [`LOCAL_AUDIENCE`] for a
//!   service that has none (it takes only its own executor's requests);
//! - `neighbourhoodUrl` and `roomName`: the room;
//! - `session`: the client's session key for a join, the participant id for
//!   a resume;
//! - `expiresAtMs`: when the statement stops holding, [`STATEMENT_LIFETIME`]
//!   after the executor signs it.

use std::sync::Arc;
use std::time::Duration;

use serde::{Deserialize, Serialize};

use super::contract::{SfuError, SfuRoomRef};

/// The signing domain of the statement.
pub const SFU_JOIN_DOMAIN: &str = "coasys:sfu-join:v1";

/// The audience of a service that has no public URL.
pub const LOCAL_AUDIENCE: &str = "ad4m:sfu-local";

/// How long a statement holds after the executor signs it.
pub const STATEMENT_LIFETIME: Duration = Duration::from_secs(60);

/// The most that the clocks of the executor and the service may differ: a
/// statement that expires later than the lifetime plus this is refused.
const CLOCK_SKEW: Duration = Duration::from_secs(60);

/// Signs the statement bytes with the key of the agent the executor acts
/// for, and returns the Ed25519 signature.
pub type SfuSigner = Arc<dyn Fn(&[u8]) -> Result<Vec<u8>, String> + Send + Sync>;

/// What a statement lets the executor do.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum SfuAction {
    Join,
    Resume,
}

/// The expiry and the signature of a statement. The service builds the
/// rest of the statement from the request it comes with.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuProof {
    pub expires_at_ms: u64,
    /// The hex Ed25519 signature of the statement bytes.
    pub signature: String,
}

/// The statement an agent signs for one join or one resume.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuStatement {
    pub action: SfuAction,
    pub agent_did: String,
    pub audience: String,
    pub neighbourhood_url: String,
    pub room_name: String,
    pub session: String,
    pub expires_at_ms: u64,
}

/// Milliseconds since the Unix epoch.
pub fn now_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

impl SfuStatement {
    /// The statement for `action` on `session` in `room`, with no expiry
    /// yet. [`SfuStatement::sign`] sets it; [`SfuStatement::verify`] takes
    /// it from the proof.
    pub fn new(
        action: SfuAction,
        room: &SfuRoomRef,
        agent_did: &str,
        session: &str,
        audience: &str,
    ) -> Self {
        SfuStatement {
            action,
            agent_did: agent_did.to_string(),
            audience: audience.to_string(),
            neighbourhood_url: room.neighbourhood_url.clone(),
            room_name: room.room_name.clone(),
            session: session.to_string(),
            expires_at_ms: 0,
        }
    }

    fn bytes(&self) -> Result<Vec<u8>, SfuError> {
        ad4m_identity_core::signing_bytes(SFU_JOIN_DOMAIN, self)
            .map_err(|e| SfuError::Failed(format!("No statement bytes: {e}")))
    }

    /// Sign the statement with `signer`, to expire [`STATEMENT_LIFETIME`]
    /// after `now_ms`.
    pub fn sign(mut self, signer: &SfuSigner, now_ms: u64) -> Result<SfuProof, SfuError> {
        self.expires_at_ms = now_ms + STATEMENT_LIFETIME.as_millis() as u64;
        let signature = signer(&self.bytes()?)
            .map_err(|e| SfuError::Failed(format!("Could not sign the join statement: {e}")))?;
        Ok(SfuProof {
            expires_at_ms: self.expires_at_ms,
            signature: hex::encode(signature),
        })
    }

    /// Check `proof` at `now_ms`: the agent is a `did:key`, the statement has
    /// not expired and does not expire too far ahead, and the agent's key
    /// signed it. Every refusal is [`SfuError::Unauthorized`].
    pub fn verify(mut self, proof: &SfuProof, now_ms: u64) -> Result<(), SfuError> {
        let refuse = |why: &str| {
            Err(SfuError::Unauthorized(format!(
                "The {} statement of {} does not hold: {why}",
                match self.action {
                    SfuAction::Join => "join",
                    SfuAction::Resume => "resume",
                },
                self.agent_did
            )))
        };
        let Some(key) = self.agent_did.strip_prefix("did:key:") else {
            return refuse("the agent is not a did:key");
        };
        if proof.expires_at_ms <= now_ms {
            return refuse("it has expired");
        }
        let longest = (STATEMENT_LIFETIME + CLOCK_SKEW).as_millis() as u64;
        if proof.expires_at_ms > now_ms.saturating_add(longest) {
            return refuse("it expires too far ahead");
        }
        let Ok(signature) = hex::decode(&proof.signature) else {
            return refuse("the signature is not hex");
        };
        let key = key.to_string();
        self.expires_at_ms = proof.expires_at_ms;
        if ad4m_identity_core::verify_signed(SFU_JOIN_DOMAIN, &self, &key, &signature) {
            Ok(())
        } else {
            refuse("the signature is not the agent's")
        }
    }
}

/// A signer with the wallet key of the agent `context` names, as the RPC
/// handlers sign for their caller.
pub fn agent_signer(context: crate::agent::AgentContext) -> SfuSigner {
    Arc::new(move |bytes: &[u8]| {
        crate::agent::sign_for_context(bytes, &context).map_err(|e| e.to_string())
    })
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;

    /// A signer with the key of `agent`.
    pub(crate) fn signer_of(agent: &Arc<TestSigner>) -> SfuSigner {
        let agent = agent.clone();
        Arc::new(move |bytes: &[u8]| Ok(agent.sign_bytes(bytes)))
    }

    /// The proof of `agent`'s statement for `action` on `session` in `room`,
    /// for `audience`, signed now.
    pub(crate) fn proof_for(
        agent: &Arc<TestSigner>,
        action: SfuAction,
        room: &SfuRoomRef,
        session: &str,
        audience: &str,
    ) -> SfuProof {
        SfuStatement::new(action, room, &agent.did, session, audience)
            .sign(&signer_of(agent), now_ms())
            .expect("a test signer signs")
    }

    fn room() -> SfuRoomRef {
        SfuRoomRef {
            neighbourhood_url: "neighbourhood://statement".into(),
            room_name: "r".into(),
        }
    }

    fn statement(agent: &str) -> SfuStatement {
        SfuStatement::new(
            SfuAction::Join,
            &room(),
            agent,
            "key-1",
            "wss://sfu.example",
        )
    }

    fn refused(result: Result<(), SfuError>) -> String {
        match result {
            Err(SfuError::Unauthorized(why)) => why,
            other => panic!("expected a refusal, got {other:?}"),
        }
    }

    #[test]
    fn a_statement_holds_only_as_its_agent_signed_it() {
        let alice = Arc::new(TestSigner::generate());
        let bob = Arc::new(TestSigner::generate());
        let now = now_ms();
        let proof = statement(&alice.did).sign(&signer_of(&alice), now).unwrap();
        assert_eq!(
            proof.expires_at_ms,
            now + STATEMENT_LIFETIME.as_millis() as u64
        );
        statement(&alice.did).verify(&proof, now).unwrap();

        // A bad signature.
        let mut bad = proof.clone();
        bad.signature = hex::encode([7u8; 64]);
        assert!(refused(statement(&alice.did).verify(&bad, now)).contains("not the agent's"));
        let mut not_hex = proof.clone();
        not_hex.signature = "zz".into();
        assert!(refused(statement(&alice.did).verify(&not_hex, now)).contains("not hex"));

        // Another audience.
        let mut other_audience = statement(&alice.did);
        other_audience.audience = LOCAL_AUDIENCE.into();
        refused(other_audience.verify(&proof, now));

        // Another room.
        let other_room = SfuStatement::new(
            SfuAction::Join,
            &SfuRoomRef {
                neighbourhood_url: "neighbourhood://statement".into(),
                room_name: "other".into(),
            },
            &alice.did,
            "key-1",
            "wss://sfu.example",
        );
        refused(other_room.verify(&proof, now));

        // A join statement is no resume statement.
        let mut resume = statement(&alice.did);
        resume.action = SfuAction::Resume;
        refused(resume.verify(&proof, now));

        // Expired, and too far ahead.
        let lifetime = STATEMENT_LIFETIME.as_millis() as u64;
        assert!(refused(statement(&alice.did).verify(&proof, now + lifetime)).contains("expired"));
        let ahead = statement(&alice.did)
            .sign(&signer_of(&alice), now + 10 * lifetime)
            .unwrap();
        assert!(refused(statement(&alice.did).verify(&ahead, now)).contains("too far ahead"));

        // The session key of another agent: bob's key cannot sign for alice,
        // and alice's statement does not hold for bob.
        let forged = statement(&alice.did).sign(&signer_of(&bob), now).unwrap();
        refused(statement(&alice.did).verify(&forged, now));
        refused(statement(&bob.did).verify(&proof, now));

        // Only a did:key is checked.
        assert!(refused(statement("did:web:alice").verify(&proof, now)).contains("not a did:key"));
    }

    /// The bytes carry the domain, so the signature serves no other purpose.
    #[test]
    fn the_signed_bytes_name_the_domain() {
        let bytes = statement("did:key:z6Mk").bytes().unwrap();
        let text = String::from_utf8(bytes).unwrap();
        assert!(text.contains("\"domain\":\"coasys:sfu-join:v1\""), "{text}");
        assert!(text.contains("\"action\":\"join\""), "{text}");
    }
}
