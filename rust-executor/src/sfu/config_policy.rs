//! The read half of a neighbourhood's call policy (see `config_store`): the policy type, the
//! config link's shape, and `stored_policy`. Pure over the perspective store, so the web
//! executor's `sfu` stub includes this file by `#[path]` and answers `sfu.getConfig` with the
//! same reader native uses; `config_store` re-exports it and adds the write path and the
//! membership cache (native only). `super` is `sfu`, which supplies `types` and
//! `MAX_MESH_PARTICIPANTS` on both targets.

use serde::{Deserialize, Serialize};

use crate::perspectives::all_perspectives;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::types::{DecoratedLinkExpression, LinkQuery};

use super::types::SfuConfig;
use super::MAX_MESH_PARTICIPANTS;

/// What the config link holds.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct CallPolicy {
    pub mode: String,
    pub max_mesh_participants: u32,
}

impl Default for CallPolicy {
    fn default() -> Self {
        let defaults = SfuConfig::default();
        CallPolicy {
            mode: defaults.mode,
            max_mesh_participants: defaults.max_mesh_participants,
        }
    }
}

impl CallPolicy {
    /// The policy as a config with every executor-side field unset.
    pub fn into_config(self) -> SfuConfig {
        SfuConfig {
            mode: self.mode,
            max_mesh_participants: self.max_mesh_participants,
            ..Default::default()
        }
    }
}

/// Predicate of the config link. Its source is the neighbourhood URL.
pub const SFU_CONFIG_PREDICATE: &str = "ad4m://sfu_config";

/// This node's perspective for `neighbourhood_url`, if it has joined it.
pub(crate) async fn neighbourhood_perspective(
    neighbourhood_url: &str,
) -> Option<PerspectiveInstance> {
    for perspective in all_perspectives() {
        if perspective.persisted.load().shared_url.as_deref() == Some(neighbourhood_url) {
            return Some(perspective);
        }
    }
    None
}

/// The DID that created the neighbourhood, from its neighbourhood expression.
/// `None` for a perspective that carries no expression (a synthetic test
/// neighbourhood): such a neighbourhood has no config author.
pub async fn neighbourhood_creator(neighbourhood_url: &str) -> Option<String> {
    let perspective = neighbourhood_perspective(neighbourhood_url).await?;
    let handle = perspective.persisted.snapshot();
    handle.neighbourhood.as_ref().map(|n| n.author.clone())
}

/// The policy in a config link. Any other field is ignored; a missing one
/// takes its default.
pub(super) fn from_literal(target: &str) -> Option<CallPolicy> {
    let encoded = target.strip_prefix("literal:json:")?;
    let config: SfuConfig = serde_json::from_str(&urlencoding::decode(encoded).ok()?).ok()?;
    Some(CallPolicy {
        mode: config.mode,
        max_mesh_participants: config.max_mesh_participants,
    })
}

/// The policy that counts among `links`: the newest validly signed one by
/// `creator` that parses. Timestamps are RFC 3339 in UTC, so they order as
/// strings. `maxMeshParticipants` is clamped to the range `setConfig`
/// accepts: a link written past that check (by hand, or by another build)
/// must not set a room's capacity.
pub(super) fn creators_latest(
    links: &[DecoratedLinkExpression],
    creator: &str,
) -> Option<CallPolicy> {
    links
        .iter()
        .filter(|l| l.author == creator && l.proof.valid == Some(true))
        .filter_map(|l| Some((l.timestamp.as_str(), from_literal(&l.data.target)?)))
        .max_by(|a, b| a.0.cmp(b.0))
        .map(|(_, mut policy)| {
            policy.max_mesh_participants =
                policy.max_mesh_participants.clamp(2, MAX_MESH_PARTICIPANTS);
            policy
        })
}

pub(super) fn config_links_query(neighbourhood_url: &str) -> LinkQuery {
    LinkQuery {
        source: Some(neighbourhood_url.to_string()),
        predicate: Some(SFU_CONFIG_PREDICATE.to_string()),
        ..Default::default()
    }
}

/// The neighbourhood's call policy, or `None` when it has none (not joined
/// here, no creator, or no config link from the creator yet).
pub async fn stored_policy(neighbourhood_url: &str) -> Option<CallPolicy> {
    let perspective = neighbourhood_perspective(neighbourhood_url).await?;
    let creator = {
        let handle = perspective.persisted.snapshot();
        handle.neighbourhood.as_ref()?.author.clone()
    };
    match perspective
        .get_links(&config_links_query(neighbourhood_url))
        .await
    {
        Ok(links) => creators_latest(&links, &creator),
        Err(e) => {
            log::warn!("SFU config: reading {} failed: {}", neighbourhood_url, e);
            None
        }
    }
}
