use hdk::prelude::*;
use perspective_diff_sync_integrity::PerspectiveExpression;

use crate::Hash;

#[derive(Serialize, Deserialize, Clone, SerializedBytes, Debug, PartialEq, Eq, Hash)]
pub struct ExpressionProof {
    pub signature: String,
    pub key: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub anchor: Option<u64>,
}

#[derive(Serialize, Deserialize, Clone, SerializedBytes, Debug, PartialEq, Eq, Hash)]
pub struct Triple {
    pub source: Option<String>,
    pub target: Option<String>,
    pub predicate: Option<String>,
}

#[derive(Serialize, Deserialize, Clone, SerializedBytes, Debug)]
pub struct SignalData {
    pub remote_agent_did: String,
    pub payload: PerspectiveExpression,
}

#[derive(Serialize, Deserialize, Clone, SerializedBytes, Debug)]
pub struct PullArguments {
    pub hash: Hash,
    pub is_scribe: bool,
}

/// What `pull` returns: the links not stored yet, the revision reached once they
/// are stored, and the revision the pull started from. Pass `base_revision` and
/// `current_revision` to `confirm_revision` after storing `diff`.
#[derive(Serialize, Deserialize, Clone, SerializedBytes, Debug)]
pub struct PullOutput {
    pub diff: perspective_diff_sync_integrity::PerspectiveDiff,
    pub current_revision: Option<Hash>,
    pub base_revision: Option<Hash>,
}

#[derive(Serialize, Deserialize, Clone, SerializedBytes, Debug)]
pub struct ConfirmRevisionInput {
    pub base: Option<Hash>,
    pub revision: Hash,
}
