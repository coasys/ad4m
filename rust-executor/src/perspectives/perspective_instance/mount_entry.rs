//! The shared mount entry and the log rule (design 2026-11-27, §2.2-2.3).
//!
//! A mount is one Shared link, signed by the member who makes the change:
//!
//! ```text
//! ad4m://dna -[ad4m://mount]-> literal:json:<SharedMount>
//! ```
//!
//! Entries are never removed; a change is a new entry. Every node computes
//! the mounts in force from the same links with [`mounts_in_force`]:
//!
//! 1. take every entry that counts (hook H2, `mount_authority`);
//! 2. drop entries dated more than [`future_slack`] after the local clock
//!    (looked at again on the next tick);
//! 3. per purpose, the newest entry is in force; a tie goes to the greater
//!    link hash;
//! 4. an entry in force with `language: null` empties the purpose;
//! 5. a class two purposes list stays with the purpose that took it first
//!    in the log; the newer entry is refused (class conflict) and its
//!    purpose keeps its previous entry, or stays empty. Until governance
//!    checks DNA changes this is the whole rule: deterministic, not
//!    protected against a hostile member.

use std::collections::{BTreeMap, BTreeSet};

use ad4m_literal::{Literal, LiteralValue};
#[cfg(any(test, not(target_arch = "wasm32")))]
use anyhow::anyhow;
#[cfg(any(test, not(target_arch = "wasm32")))]
use anyhow::Error as AnyError;
use chrono::{DateTime, Duration, Utc};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use ts_rs::TS;

use crate::types::{DecoratedLinkExpression, Link};

/// The source of every mount entry: the DNA scope of governance draft 4.
pub(crate) const MOUNT_ENTRY_SOURCE: &str = "ad4m://dna";
/// The predicate of every mount entry.
pub(crate) const MOUNT_ENTRY_PREDICATE: &str = "ad4m://mount";
/// `resolveLanguage: "purpose:<name>"` names the language a purpose holds.
pub(crate) const PURPOSE_PREFIX: &str = "purpose:";
/// The entry format this build reads and writes.
pub(crate) const MOUNT_ENTRY_VERSION: u32 = 1;

/// How far ahead of the local clock an entry may be dated and still count.
pub(crate) fn future_slack() -> Duration {
    Duration::minutes(5)
}

/// How a member makes the language on their own node without the language
/// language: a template source and public metadata. Per-user secrets belong
/// in local language settings, never in an entry.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct MountTemplate {
    pub source: String,
    #[ts(type = "Record<string, unknown>")]
    pub data: serde_json::Value,
}

/// One mount entry: the JSON in the entry link's literal.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SharedMount {
    /// Format version. A reader ignores an entry with a `v` it does not know.
    pub v: u32,
    /// What the language is for; one purpose holds at most one language.
    pub purpose: String,
    /// The language's address; `None` empties the purpose (unmount).
    pub language: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub template: Option<MountTemplate>,
    /// The `version` `mountShapes()` returned; absent when the language
    /// brings no shapes.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub shapes_version: Option<String>,
    /// Target class IRIs of the shapes this change brought: the purpose's
    /// class claims.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub classes: Vec<String>,
}

impl SharedMount {
    /// An entry that mounts `language` in `purpose`.
    #[cfg(any(test, not(target_arch = "wasm32")))]
    pub fn mount(
        purpose: impl Into<String>,
        language: impl Into<String>,
        shapes_version: Option<String>,
        classes: Vec<String>,
    ) -> Self {
        SharedMount {
            v: MOUNT_ENTRY_VERSION,
            purpose: purpose.into(),
            language: Some(language.into()),
            template: None,
            shapes_version,
            classes,
        }
    }

    /// An entry that empties `purpose`.
    #[cfg(any(test, not(target_arch = "wasm32")))]
    pub fn empty(purpose: impl Into<String>) -> Self {
        SharedMount {
            v: MOUNT_ENTRY_VERSION,
            purpose: purpose.into(),
            language: None,
            template: None,
            shapes_version: None,
            classes: Vec::new(),
        }
    }

    /// The entry link.
    #[cfg(any(test, not(target_arch = "wasm32")))]
    pub fn to_link(&self) -> Result<Link, AnyError> {
        let json = serde_json::to_value(self)?;
        Ok(Link {
            source: MOUNT_ENTRY_SOURCE.to_string(),
            predicate: Some(MOUNT_ENTRY_PREDICATE.to_string()),
            target: Literal::from_json(json)
                .to_url()
                .map_err(|e| anyhow!("encoding a mount entry: {e}"))?,
        })
    }

    /// The entry a link holds: `None` for another link, a target that is
    /// not JSON, or an entry format this build does not know.
    pub fn from_link(link: &Link) -> Option<Self> {
        if link.source != MOUNT_ENTRY_SOURCE
            || link.predicate.as_deref() != Some(MOUNT_ENTRY_PREDICATE)
        {
            return None;
        }
        let json = match Literal::from_url(link.target.clone()).ok()?.get().ok()? {
            LiteralValue::Json(json) => json,
            _ => return None,
        };
        if json.get("v").and_then(|v| v.as_u64()) != Some(MOUNT_ENTRY_VERSION as u64) {
            return None;
        }
        serde_json::from_value(json).ok()
    }
}

/// An entry with the facts of its link the log rule reads.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EntryLink {
    pub entry: SharedMount,
    pub author: String,
    pub timestamp: DateTime<Utc>,
    /// Ties at one timestamp go to the greater hash.
    pub hash: String,
}

impl EntryLink {
    /// The entry in `link`, if it holds one with a readable timestamp.
    pub fn from_link(link: &DecoratedLinkExpression) -> Option<Self> {
        let entry = SharedMount::from_link(&link.data)?;
        let timestamp = DateTime::parse_from_rfc3339(&link.timestamp)
            .ok()?
            .with_timezone(&Utc);
        Some(EntryLink {
            entry,
            author: link.author.clone(),
            timestamp,
            hash: entry_hash(
                &link.author,
                &link.timestamp,
                &link.data,
                &link.proof.signature,
            ),
        })
    }
}

/// Whether a diff touches a mount entry: the node then reconciles its
/// mounts (`persist_remote_diff`).
pub(crate) fn touches_mount<'a>(links: impl IntoIterator<Item = &'a Link>) -> bool {
    links.into_iter().any(|l| {
        l.source == MOUNT_ENTRY_SOURCE && l.predicate.as_deref() == Some(MOUNT_ENTRY_PREDICATE)
    })
}

/// The SHA-256 (hex) of an entry link's author, timestamp, link and
/// signature: the same on every node that holds the link.
pub(crate) fn entry_hash(author: &str, timestamp: &str, link: &Link, signature: &str) -> String {
    let mut hasher = Sha256::new();
    for part in [
        author,
        timestamp,
        &link.source,
        link.predicate.as_deref().unwrap_or(""),
        &link.target,
        signature,
    ] {
        hasher.update(part.as_bytes());
        hasher.update([0u8]);
    }
    hex::encode(hasher.finalize())
}

/// Why an entry is not in force.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", tag = "kind")]
#[ts(export)]
pub enum EntryRefusal {
    /// It lists a class an older purpose's entry holds.
    ClassConflict { class: String, held_by: String },
}

impl std::fmt::Display for EntryRefusal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            EntryRefusal::ClassConflict { class, held_by } => {
                write!(f, "class conflict: {class} is held by purpose {held_by}")
            }
        }
    }
}

/// One purpose and the entry in force for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PurposeInForce {
    pub purpose: String,
    /// `None`: the purpose is empty.
    pub entry: Option<EntryLink>,
    /// Entries of this purpose newer than the one in force that were
    /// refused, newest first.
    pub refused: Vec<(EntryLink, EntryRefusal)>,
}

impl PurposeInForce {
    /// The language this purpose mounts now, if any.
    pub fn language(&self) -> Option<&str> {
        self.entry.as_ref()?.entry.language.as_deref()
    }

    /// The classes this purpose holds now.
    pub fn classes(&self) -> &[String] {
        match &self.entry {
            Some(e) if e.entry.language.is_some() => &e.entry.classes,
            _ => &[],
        }
    }
}

/// The single decision point for which mount entry is in force. Governance will
/// replace this body with a chain-head read. `entries` are the
/// entries that count (H2); `now` is the local clock.
///
/// The log is replayed oldest first (timestamp, then link hash), so the
/// order in which a node received the entries does not matter. An entry
/// with a language takes over its purpose unless it lists a class another
/// purpose holds at that point of the log: then it is refused and its
/// purpose keeps what it had (rule 5: the older claim wins, until its
/// purpose releases the class with a newer entry of its own or an empty
/// entry). An entry with `language: null` empties its purpose and releases
/// its classes (rule 4).
pub fn mounts_in_force(
    entries: Vec<EntryLink>,
    now: DateTime<Utc>,
) -> BTreeMap<String, PurposeInForce> {
    let horizon = now + future_slack();
    // Rule 2, then the log in order (rule 3: newest wins, ties by hash).
    let mut log: Vec<EntryLink> = entries
        .into_iter()
        .filter(|e| e.timestamp <= horizon)
        .collect();
    log.sort_by(|a, b| (a.timestamp, &a.hash).cmp(&(b.timestamp, &b.hash)));
    log.dedup_by(|a, b| a.hash == b.hash);

    let mut result: BTreeMap<String, PurposeInForce> = BTreeMap::new();
    // class IRI -> the purpose that holds it now
    let mut held: BTreeMap<String, String> = BTreeMap::new();
    for e in log {
        let purpose = e.entry.purpose.clone();
        let conflict = if e.entry.language.is_some() {
            e.entry.classes.iter().find_map(|c| {
                held.get(c)
                    .filter(|holder| **holder != purpose)
                    .map(|holder| (c.clone(), holder.clone()))
            })
        } else {
            None
        };
        let slot = result
            .entry(purpose.clone())
            .or_insert_with(|| PurposeInForce {
                purpose: purpose.clone(),
                entry: None,
                refused: Vec::new(),
            });
        match conflict {
            Some((class, held_by)) => {
                slot.refused
                    .insert(0, (e, EntryRefusal::ClassConflict { class, held_by }));
            }
            None => {
                held.retain(|_, holder| *holder != purpose);
                if e.entry.language.is_some() {
                    for c in &e.entry.classes {
                        held.insert(c.clone(), purpose.clone());
                    }
                }
                // A refusal older than the entry now in force is history.
                slot.refused.clear();
                slot.entry = Some(e);
            }
        }
    }
    result
}

/// The languages the purposes in force mount, sorted, each once.
pub fn languages_in_force(purposes: &BTreeMap<String, PurposeInForce>) -> BTreeSet<String> {
    purposes
        .values()
        .filter_map(|r| r.language().map(str::to_string))
        .collect()
}

#[cfg(test)]
#[path = "mount_entry_tests.rs"]
mod tests;
