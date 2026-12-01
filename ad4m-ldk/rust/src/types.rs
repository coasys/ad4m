//! Types mirroring the canonical AD4M Language data shapes. Spec §4.

use serde::{Deserialize, Serialize};

// The identity and token wire types live in their own
// modules and are part of the language data shapes.
pub use crate::identity::*;
pub use crate::token::*;

pub type Did = String;
pub type Address = String;

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
#[serde(rename_all = "camelCase")]
pub struct ExpressionProof {
    pub signature: String,
    pub key: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub valid: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub invalid: Option<bool>,
    /// `proof.record`: the agent record a `did:scid` profile came in. The agent language's
    /// `expressionGet` answers a `did:scid` agent's profile as the record stores it, plus this
    /// field and nothing else, so a reader can check the record itself at its anchor: removing
    /// `proof.record` gives back the record's `profile` exactly, and `sig` is the record
    /// signature over `{profile, version, anchor}` (`coasys:agent-record`) by `proof.key`, the record's
    /// `signedBy`. Absent on every other expression. See
    /// [`AgentRecordProof`](crate::identity::AgentRecordProof).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub record: Option<crate::identity::AgentRecordProof>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Expression<T = serde_json::Value> {
    pub author: Did,
    pub timestamp: String,
    pub data: T,
    pub proof: ExpressionProof,
}

/// Mirrors `rust-executor/src/types.rs::Link`. The executor models
/// `source` and `target` as required `String`s — not `Option<String>` —
/// and validates that they parse as URIs (`did:`, `expression://`, …)
/// before accepting a diff. The LDK type used to expose them as
/// `Option<String>`, which let authors construct a `LinkData` with
/// missing endpoints that serialized to `{}`; the executor would then
/// see empty strings (via `null_as_empty_string`) and reject the diff
/// downstream with a confusing "must not be empty" error originating
/// far from the call site.
///
/// Match the executor's contract: `source` and `target` are required;
/// `predicate` stays optional. Authors get a compile error at the
/// construction site if they forget either endpoint.
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct LinkData {
    #[serde(default)]
    pub source: String,
    #[serde(default)]
    pub target: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub predicate: Option<String>,
}

pub type Link = LinkData;
pub type LinkExpression = Expression<LinkData>;

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct PerspectiveDiff {
    #[serde(default)]
    pub additions: Vec<LinkExpression>,
    #[serde(default)]
    pub removals: Vec<LinkExpression>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct Perspective {
    #[serde(default)]
    pub links: Vec<LinkExpression>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct QueryRequest {
    pub kind: String,
    #[serde(default)]
    pub params: serde_json::Value,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct QueryResponse {
    #[serde(default)]
    pub results: serde_json::Value,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct DnaSpec {
    pub nick: String,
    pub bundle: Vec<u8>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Interaction {
    pub label: String,
    pub name: String,
    #[serde(default)]
    pub parameters: Vec<InteractionParameter>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct InteractionParameter {
    pub name: String,
    #[serde(rename = "type")]
    pub param_type: String,
}

// ----- Mount capability -----

/// One `{ name, shape }` pair of the `mountShapes()` answer — `shape` is
/// the class's SHACL JSON (the mount contract's wire form).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MountShapeEntry {
    pub name: String,
    pub shape: serde_json::Value,
}

/// The `mountShapes()` answer — the classes this language exposes in a
/// mounted perspective, plus their format version. A mismatch reports
/// `shapesBehind`; an owner adopts it by mounting again.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MountShapes {
    pub version: String,
    pub shapes: Vec<MountShapeEntry>,
    /// True only when every owner reads the same dataset. Omission is per-user.
    #[serde(
        default,
        rename = "sharedDataset",
        skip_serializing_if = "std::ops::Not::not"
    )]
    pub shared_dataset: bool,
}

/// One record shown in the mounted perspective — `class` names the
/// mounted class, `address` the record's expression address without the
/// `<lang>://` prefix (as in `mount_types.rs`), `data` its fields.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MountEntry {
    pub class: String,
    pub address: Address,
    pub data: serde_json::Value,
}

/// The `mountSnapshot()` answer — the current records of every mounted
/// class.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MountSnapshot {
    pub entries: Vec<MountEntry>,
}
