//! `crate::sfu` on wasm32: no call hosting (str0m) in the web executor. The event
//! payload types and the config types (`IceServer`, `SfuConfig`, `IceServerSetting`)
//! are the native `sfu/types.rs`/`sfu/ice_servers.rs` by path, so the event list
//! keeps its topics and the config file parses as on native. `config_store` reads
//! a neighbourhood's stored call policy for real (`sfu.getConfig` answers with
//! its `maxMeshParticipants`); the caching side stays stubbed: no member is ever
//! local and nothing is recorded.

// The native file carries the whole payload/config surface; the stub re-exports
// only what ring 2 names.
#[allow(dead_code)]
#[path = "../../sfu/types.rs"]
mod types;

/// The configured ICE server entry (`sfu_ice_servers`), the native file by path, so the config
/// file parses as on native and `sfu.getConfig` can mint a member's TURN credentials.
#[path = "../../sfu/ice_servers.rs"]
mod ice_servers;

pub use ice_servers::IceServerSetting;

pub use types::{
    IceServer, SfuCallRenegotiationOffer, SfuConfig, SfuDataMessage, SfuMigrateEvent,
    SfuRoomRoster, SfuRosterParticipant, SfuSessionReplaced,
};

/// The mesh cap native `sfu/mod.rs` pins (`MAX_MESH_PARTICIPANTS`): the range
/// `creators_latest` clamps a stored policy's `maxMeshParticipants` to. Kept
/// the same as the native constant.
const MAX_MESH_PARTICIPANTS: u32 = 32;

/// The call-policy read of native `sfu/config_store.rs`: `stored_policy` and
/// the helpers it copies are real — a config link syncs into this executor's
/// perspective like any other link, and `sfu.getConfig` answers with the
/// policy's `maxMeshParticipants` (its `mode` cannot apply: this node hosts no
/// SFU). The membership cache (`saw_member`, `every_member_local`) stays
/// stubbed: the web executor hosts no calls, so no member is ever local.
pub mod config_store {
    use serde::{Deserialize, Serialize};

    use crate::perspectives::all_perspectives;
    use crate::types::{DecoratedLinkExpression, LinkQuery};

    use super::types::SfuConfig;
    use super::MAX_MESH_PARTICIPANTS;

    /// What the config link holds. Copies native `config_store.rs::CallPolicy`.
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
        /// Copies native `config_store.rs::CallPolicy::into_config`.
        pub fn into_config(self) -> SfuConfig {
            SfuConfig {
                mode: self.mode,
                max_mesh_participants: self.max_mesh_participants,
                ..Default::default()
            }
        }
    }

    /// Predicate of the config link. Its source is the neighbourhood URL.
    /// Copies native `config_store.rs::SFU_CONFIG_PREDICATE`.
    pub const SFU_CONFIG_PREDICATE: &str = "ad4m://sfu_config";

    /// This node's perspective for `neighbourhood_url`, if it has joined it.
    /// Copies native `config_store.rs::neighbourhood_perspective`.
    async fn neighbourhood_perspective(
        neighbourhood_url: &str,
    ) -> Option<crate::perspectives::perspective_instance::PerspectiveInstance> {
        for perspective in all_perspectives() {
            if perspective.persisted.load().shared_url.as_deref() == Some(neighbourhood_url) {
                return Some(perspective);
            }
        }
        None
    }

    /// The policy in a config link. Any other field is ignored; a missing one
    /// takes its default. Copies native `config_store.rs::from_literal`.
    fn from_literal(target: &str) -> Option<CallPolicy> {
        let encoded = target.strip_prefix("literal:json:")?;
        let config: SfuConfig = serde_json::from_str(&urlencoding::decode(encoded).ok()?).ok()?;
        Some(CallPolicy {
            mode: config.mode,
            max_mesh_participants: config.max_mesh_participants,
        })
    }

    /// The policy that counts among `links`: the newest validly signed one by
    /// `creator` that parses. Copies native `config_store.rs::creators_latest`.
    fn creators_latest(links: &[DecoratedLinkExpression], creator: &str) -> Option<CallPolicy> {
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

    /// Copies native `config_store.rs::config_links_query`.
    fn config_links_query(neighbourhood_url: &str) -> LinkQuery {
        LinkQuery {
            source: Some(neighbourhood_url.to_string()),
            predicate: Some(SFU_CONFIG_PREDICATE.to_string()),
            ..Default::default()
        }
    }

    /// The neighbourhood's call policy, or `None` when it has none (not joined
    /// here, no creator, or no config link from the creator yet). Copies native
    /// `config_store.rs::stored_policy`.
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

    /// Nothing to record: no call policy is cached in the web executor.
    pub fn saw_member(_neighbourhood_url: &str, _did: &str) {}

    /// Always false: no member is hosted here, so broadcasts go through the language.
    pub fn every_member_local(_neighbourhood_url: &str) -> bool {
        false
    }
}
