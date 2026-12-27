//! `crate::sfu` on wasm32: no call hosting (str0m) in the web executor. Only the event
//! payload types and the config types (`IceServer`, `IceServerSetting`), the native `sfu/types.rs` by path, so the
//! event list keeps its topics and the config file parses as on native.

// The native file carries the whole payload/config surface; the stub re-exports
// only what ring 2 names.
#[allow(dead_code)]
#[path = "../../sfu/types.rs"]
mod types;

/// The configured ICE server entry (`sfu_ice_servers`), the native file by path, so the config
/// file parses as on native. Nothing mints TURN credentials here: no call is hosted.
#[path = "../../sfu/ice_servers.rs"]
mod ice_servers;

pub use ice_servers::IceServerSetting;

pub use types::{
    IceServer, SfuCallRenegotiationOffer, SfuDataMessage, SfuMigrateEvent, SfuRoomRoster,
    SfuRosterParticipant, SfuSessionReplaced,
};

/// The call-policy cache of native `sfu/config_store.rs`, without calls: the web executor hosts
/// none, so no member is ever local and nothing is recorded.
pub mod config_store {
    /// Nothing to record: no call policy is cached in the web executor.
    pub fn saw_member(_neighbourhood_url: &str, _did: &str) {}

    /// Always false: no member is hosted here, so broadcasts go through the language.
    pub fn every_member_local(_neighbourhood_url: &str) -> bool {
        false
    }
}
