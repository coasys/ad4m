//! Types for the language mount capability: what a language's `mountShapes()`
//! and `mountSnapshot()` exports return. The mount engine consumes them when a
//! perspective mounts the language (design §2.1, overview Correction 14).
//! The delta type joins them here with the resync work.

use serde::{Deserialize, Serialize};
use ts_rs::TS;

/// What `mountShapes()` returns.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq)]
pub struct MountShapes {
    /// True only when every owner reads the same dataset. Omission is per-user.
    #[serde(default, rename = "sharedDataset")]
    pub shared_dataset: bool,
    pub version: String,
    pub shapes: Vec<MountShape>,
}

/// One named SHACL shape in the `mountShapes` envelope: `name` is the mounted
/// class's name, carried beside the shape because the SHACL JSON has no slot for it.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq)]
pub struct MountShape {
    pub name: String,
    pub shape: serde_json::Value,
}

/// One record of `mountSnapshot()`, and of a delta's `changed` list.
/// `address` is the expression address without the `<lang>://` prefix.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq)]
pub struct MountEntry {
    pub r#class: String,
    pub address: String,
    pub data: serde_json::Value,
    /// Who wrote the record, in the language's terms: a DID, a key
    /// (`<lang>://key/<pubkey>`) or an account (`<lang>://user/<name>`).
    /// Absent or empty: the language address (mount design §6.3).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub author: Option<String>,
    /// When, by the language's clock (ISO 8601). Absent or empty: the mirror write.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub timestamp: Option<String>,
}

/// What `mountSnapshot()` returns.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Default)]
pub struct MountSnapshot {
    pub entries: Vec<MountEntry>,
}

/// What a mount sync reports back: how many links the expansion added to
/// and removed from the perspective's store (one link per changed property
/// value — a title edit is `{added: 1, removed: 1}`).
#[derive(Debug, Clone, Default, Deserialize, Serialize, PartialEq, Eq, TS)]
#[ts(export)]
pub struct MountSyncReport {
    pub added: usize,
    pub removed: usize,
    /// Records the sync did not write (mount review finding 2): each keeps
    /// its last mirrored version.
    #[serde(default)]
    pub skipped: Vec<SkippedRecord>,
}

/// One record a sync or delta skipped, and why.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq, TS)]
#[ts(export)]
pub struct SkippedRecord {
    pub address: String,
    pub class: String,
    pub reason: String,
}

/// What a `call` action's interaction returns: the address of the primary
/// expression it touched (required of a `create`), plus the records that
/// changed or were removed — the same `changed`/`removed` delta a signal
/// push carries (design §3.4). Addresses carry no `<lang>://` prefix.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Default)]
pub struct MountDelta {
    #[serde(default)]
    pub address: Option<String>,
    #[serde(default)]
    pub changed: Vec<MountEntry>,
    #[serde(default)]
    pub removed: Vec<String>,
}

/// Where a purpose's mount is on this node (`perspective.mounts`).
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq, TS)]
#[serde(rename_all = "camelCase", tag = "kind")]
#[ts(export)]
pub enum MountState {
    /// The mount is reading its first snapshot.
    Mounting,
    /// The mirror is live.
    Active,
    /// Not active yet; retried every tick (language not loaded yet, shapes
    /// not arrived yet, a read timed out).
    Waiting { reason: String },
    /// The language is not trusted on this node: it waits for the user's
    /// answer to the install prompt. Not retried until then.
    #[serde(rename_all = "camelCase")]
    PendingApproval { language: String, author: String },
    /// A retry does not fix it without a new fact (template mismatch, class
    /// conflict, declined install).
    Refused { reason: String },
}

/// One purpose of a perspective and its mount (`perspective.mounts`).
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq, Eq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct MountInfo {
    /// What the language is for (`file-storage`, `acorn`).
    pub purpose: String,
    /// The language the entry names.
    pub language: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub shapes_version: Option<String>,
    /// The observed language version differs from the entry's shapesVersion.
    pub shapes_behind: bool,
    /// Target class IRIs the purpose holds.
    pub classes: Vec<String>,
    pub phase: MountState,
    /// The member who wrote the entry.
    pub author: String,
    /// When the entry was written.
    pub timestamp: String,
}
