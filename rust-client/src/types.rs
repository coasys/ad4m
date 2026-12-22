use serde::{Deserialize, Serialize};

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct Link {
    pub predicate: Option<String>,
    pub source: String,
    pub target: String,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct ExpressionProof {
    pub invalid: Option<bool>,
    pub key: Option<String>,
    pub signature: Option<String>,
    pub valid: Option<bool>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct LinkExpression {
    pub author: String,
    pub data: Link,
    pub proof: ExpressionProof,
    pub timestamp: String,
    pub status: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct PerspectiveExpression {
    pub author: String,
    pub data: Perspective,
    pub proof: ExpressionProof,
    pub timestamp: String,
}

#[derive(Debug)]
pub struct Capability {
    pub can: Vec<String>,
    pub with: Resource,
}

#[derive(Debug)]
pub struct Resource {
    pub domain: String,
    pub pointers: Vec<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct Perspective {
    pub links: Vec<LinkExpression>,
}

pub struct SentPerspectiveMessage {
    pub recipient: String,
    pub message: PerspectiveExpression,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct Agent {
    pub did: String,
    pub direct_message_language: Option<String>,
    pub perspective: Option<Perspective>,
    /// The `did:scid` this agent speaks for (`agent.get`, so `me()`); `None` elsewhere.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub identity: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct AgentStatus {
    pub did: Option<String>,
    pub did_document: Option<serde_json::Value>,
    pub error: Option<String>,
    pub is_initialized: bool,
    pub is_unlocked: bool,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct AgentSignature {
    pub public_key: Option<String>,
    pub signature: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct Apps {
    pub auth: serde_json::Value,
    pub request_id: String,
    pub revoked: Option<bool>,
    /// Always empty: the executor does not keep app tokens. Defaults, so a list without the
    /// field still reads.
    #[serde(default)]
    pub token: String,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct EntanglementProof {
    pub device_key: String,
    pub device_key_type: String,
    pub device_key_signed_by_did: Option<String>,
    pub did: Option<String>,
    pub did_signed_by_device_key: Option<String>,
    pub did_signing_key_id: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct Neighbourhood {
    pub link_language: String,
    pub meta: Perspective,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct NeighbourhoodExpression {
    pub author: String,
    pub data: Neighbourhood,
    pub proof: ExpressionProof,
    pub timestamp: String,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveHandle {
    pub name: Option<String>,
    pub neighbourhood: Option<NeighbourhoodExpression>,
    pub shared_url: Option<String>,
    pub uuid: String,
    pub state: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct RuntimeInfo {
    pub ad4m_executor_version: String,
    /// Absent from executors built before it was reported.
    #[serde(default)]
    pub ad4m_executor_commit: Option<String>,
    pub is_initialized: bool,
    pub is_unlocked: bool,
    /// Public universe descriptor (name, seedHash, service URLs).
    pub universe: UniverseDescriptor,
}

/// The universe an executor runs on, as `runtime.info` reports it.
#[derive(Serialize, Deserialize, Debug, Clone, Default)]
#[serde(rename_all = "camelCase")]
pub struct UniverseDescriptor {
    /// `development`, `staging`, `production` or `local`.
    pub name: String,
    /// The canonical hash of the bootstrap seed (`sha256:` of its canonical JSON).
    pub seed_hash: String,
    pub holochain_bootstrap: String,
    pub holochain_relay: String,
    pub hosting_index: String,
    /// The identity store the executor uses, when the universe names one.
    pub identity_store: Option<UniverseIdentityStore>,
    pub link_server: String,
    pub bootstrap_store_gateway: String,
    /// The base URL (no path) of the universe's identity services, when it has them.
    #[serde(default)]
    pub identity_services: Option<String>,
    pub unyt_trusted_signers: Vec<String>,
    #[serde(default)]
    pub unyt_bootstrap_url: Option<String>,
    #[serde(default)]
    pub unyt_relay_url: Option<String>,
    #[serde(default)]
    pub unyt_auth_url: Option<String>,
}

/// An identity store the universe descriptor reports: the store's base URL and the keys its
/// signed heads must carry.
#[derive(Serialize, Deserialize, Debug, Clone, Default)]
#[serde(rename_all = "camelCase")]
pub struct UniverseIdentityStore {
    pub url: Option<String>,
    pub keys: Vec<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct LanguageMeta {
    pub address: String,
    pub author: Option<String>,
    pub description: Option<String>,
    pub name: String,
    pub possible_template_params: Option<Vec<String>>,
    pub template_applied_params: Option<String>,
    pub template_source_language_address: Option<String>,
    pub source_code_link: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct LanguageHandle {
    pub address: String,
    pub icon: Option<serde_json::Value>,
    pub name: String,
    pub settings: Option<String>,
    pub settings_icon: Option<serde_json::Value>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct LanguageRef {
    pub address: String,
    pub name: String,
}

// Input types for REST requests

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct LinkInput {
    pub predicate: Option<String>,
    pub source: String,
    pub target: String,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct PerspectiveInput {
    pub links: Vec<LinkInput>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct LinkExpressionInput {
    pub author: String,
    pub data: LinkInput,
    pub proof: ExpressionProofInput,
    pub timestamp: String,
    pub status: Option<String>,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct ExpressionProofInput {
    pub invalid: Option<bool>,
    pub key: Option<String>,
    pub signature: Option<String>,
    pub valid: Option<bool>,
}

impl From<LinkExpression> for LinkExpressionInput {
    fn from(link: LinkExpression) -> Self {
        Self {
            author: link.author,
            timestamp: link.timestamp,
            data: LinkInput {
                predicate: link.data.predicate,
                source: link.data.source,
                target: link.data.target,
            },
            proof: ExpressionProofInput {
                key: link.proof.key,
                signature: link.proof.signature,
                invalid: link.proof.invalid,
                valid: link.proof.valid,
            },
            status: link.status,
        }
    }
}

impl From<Perspective> for PerspectiveInput {
    fn from(perspective: Perspective) -> Self {
        Self {
            links: perspective
                .links
                .into_iter()
                .map(|l| LinkInput {
                    predicate: l.data.predicate,
                    source: l.data.source,
                    target: l.data.target,
                })
                .collect(),
        }
    }
}

// Capability input types for REST requests

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct CapabilityInput {
    pub can: Vec<String>,
    pub with: ResourceInput,
}

#[derive(Serialize, Deserialize, Debug, Clone)]
pub struct ResourceInput {
    pub domain: String,
    pub pointers: Vec<String>,
}

impl From<Capability> for CapabilityInput {
    fn from(cap: Capability) -> Self {
        Self {
            can: cap.can,
            with: cap.with.into(),
        }
    }
}

impl From<Resource> for ResourceInput {
    fn from(res: Resource) -> Self {
        Self {
            domain: res.domain,
            pointers: res.pointers,
        }
    }
}

#[derive(Serialize, Deserialize, Debug, Clone)]
#[serde(rename_all = "camelCase")]
pub struct OnlineAgent {
    pub did: String,
    pub status: Option<serde_json::Value>,
}

/// `user.requestVerification`'s reply: where the sign-in goes next
/// (`VerificationRequestResult` executor-side).
#[derive(Serialize, Deserialize, Debug, Clone, Default)]
#[serde(rename_all = "camelCase")]
pub struct VerificationRequestResult {
    pub success: bool,
    pub message: String,
    pub requires_password: bool,
    pub is_existing_user: bool,
}

/// `user.create`'s reply (`UserCreationResult` executor-side).
#[derive(Serialize, Deserialize, Debug, Clone, Default)]
#[serde(rename_all = "camelCase")]
pub struct UserCreationResult {
    pub did: String,
    pub success: bool,
    pub error: Option<String>,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `agent.get` (so `me()`) carries `identity`; an agent without it reads as `None` and
    /// serialises without it.
    #[test]
    fn an_agent_carries_its_identity() {
        let me: Agent = serde_json::from_value(serde_json::json!({
            "did": "did:key:z6Mk", "directMessageLanguage": null, "perspective": null,
            "identity": "did:scid:coasys:1:QmTest",
        }))
        .unwrap();
        assert_eq!(me.identity.as_deref(), Some("did:scid:coasys:1:QmTest"));
        let other: Agent = serde_json::from_value(serde_json::json!({
            "did": "did:key:z6Mk", "directMessageLanguage": null, "perspective": null,
        }))
        .unwrap();
        assert_eq!(other.identity, None);
        assert!(serde_json::to_value(&other)
            .unwrap()
            .get("identity")
            .is_none());
    }
}
