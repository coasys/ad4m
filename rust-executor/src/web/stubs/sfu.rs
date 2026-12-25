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

/// The shared reader of a neighbourhood's stored call policy (native `config_store` re-exports
/// the same file).
#[path = "../../sfu/config_policy.rs"]
mod config_policy;

/// The mesh cap native `sfu/mod.rs` pins (`MAX_MESH_PARTICIPANTS`): the range
/// `creators_latest` clamps a stored policy's `maxMeshParticipants` to. Kept
/// the same as the native constant.
const MAX_MESH_PARTICIPANTS: u32 = 32;

/// The call-policy read of native `sfu/config_store.rs`: `stored_policy` and
/// the helpers are the native file `sfu/config_policy.rs` by path — a config link syncs into
/// this executor's perspective like any other link, and `sfu.getConfig` answers with the
/// policy's `maxMeshParticipants` (its `mode` cannot apply: this node hosts no
/// SFU). The membership cache (`saw_member`, `every_member_local`) stays
/// stubbed: the web executor hosts no calls, so no member is ever local.
pub mod config_store {
    pub use super::config_policy::{
        neighbourhood_creator, stored_policy, CallPolicy, SFU_CONFIG_PREDICATE,
    };

    /// Nothing to record: no call policy is cached in the web executor.
    pub fn saw_member(_neighbourhood_url: &str, _did: &str) {}

    /// Always false: no member is hosted here, so broadcasts go through the language.
    pub fn every_member_local(_neighbourhood_url: &str) -> bool {
        false
    }
}
