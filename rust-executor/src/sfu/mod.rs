//! SFU (Selective Forwarding Unit) service for the AD4M executor.
//!
//! Embeds a str0m-based WebRTC SFU as a built-in executor service,
//! following the same pattern as the Holochain conductor, Prolog, and SurrealDB services.
//!
//! The SFU receives each participant's media stream once and selectively forwards
//! it to all other participants in the room, reducing per-peer upload from O(N) to O(1).
//!
//! Cascaded multi-node SFU is supported via [`cascade`]: SFU nodes form a
//! cluster and announce their capacity, and inter-node media flows over
//! str0m-to-str0m pipe transports. A caller that can reach other nodes
//! (`acceptRedirect`) may be redirected to the least-loaded peer; an SDK
//! client reaches only its own executor and is always served there.
//!
//! Two sides meet at one contract, [`contract`]:
//! - The SFU service ([`SfuService`], [`server`], [`room`], [`cascade`]) owns
//!   rooms, sessions, capacity, rosters and their revisions, the media loop,
//!   simulcast and the cascade. It reads no executor state.
//! - The executor side ([`client`], [`config_store`], [`ice_servers`] and the
//!   RPC handlers in `api::sfu_ws`) owns RPC authorization, the call policy,
//!   ICE credentials and the publishing of events to clients.
//!
//! The executor sends each [`contract::SfuRequest`] through [`SfuClient`].
//! The service takes each request through its [`hub`], which checks it and
//! sends each [`contract::SfuEvent`] to the connections it is for. The
//! service runs in the executor's process, with `--sfu-process` in a child
//! process of its own ([`process`]), or on another executor that listens
//! for executors ([`listener`], [`remote`]). The contract is the same on
//! each; the child and the remote service share one link ([`link`]). A join or a resume carries a statement its agent signed
//! ([`statement`]).

pub mod cascade;
pub mod client;
pub mod config_store;
pub mod contract;
pub mod gossip;
pub mod hosts;
pub mod hub;
pub mod ice_servers;
pub mod link;
pub mod listener;
pub(crate) mod pipe_bus;
pub mod process;
pub mod reachability;
pub mod relay;
pub mod remote;
pub mod room;
pub mod server;
pub mod statement;
pub mod types;

mod service;
mod service_requests;
mod simulcast;

pub use client::{get_sfu_client, SfuCaller, SfuClient, SfuTransport};
pub use config_store::MAX_MESH_PARTICIPANTS;
pub use contract::{SfuError, SfuEvent, SfuReply, SfuRequest};
pub use listener::{SfuListenConfig, SfuListenTls};
// `SignalGossip` is not constructed yet: see `gossip::signal`.
pub use gossip::{
    signal::{SignalGossip, SignalSender},
    tcp::GossipPeer,
    tcp::TcpGossip,
    CascadeGossip, GossipTarget, NoopGossip, SfuGossipConfig,
};
pub use ice_servers::IceServerSetting;
pub use reachability::{is_private_ip, SfuReachability};
pub use service::{SfuService, SfuServiceConfig, MAX_ROOM_CAPACITY};
pub use types::{
    CallSessionInfo, IceServer, SfuAnswerRefusal, SfuAnswerResult, SfuCallRenegotiationOffer,
    SfuConfig, SfuDataMessage, SfuMigrateEvent, SfuParticipantInfo, SfuPipeRenegotiationAnswer,
    SfuPipeRenegotiationOffer, SfuRefusal, SfuRefusalData, SfuResumeResult, SfuResumeRoster,
    SfuRoomInfo, SfuRoomKey, SfuRoomRoster, SfuRoomTarget, SfuRosterParticipant,
    SfuSessionReplaced, TrackMapEntry,
};

/// Detect this machine's LAN address: the IPv4 address of the interface its
/// default route leaves from.
///
/// Creates a UDP socket and connects it to a public address (8.8.8.8:80).
/// The OS routing table selects the appropriate interface — no packet
/// leaves the machine.  Returns the local IP the OS chose, which on a
/// single-NIC server equals the publicly reachable address.
///
/// Fails, saying why, when there is none: no network, no default route, a
/// containerised environment with no outbound, or a route that leaves from
/// loopback.
pub fn detect_outbound_ip() -> Result<std::net::IpAddr, String> {
    let socket = std::net::UdpSocket::bind("0.0.0.0:0")
        .map_err(|e| format!("no IPv4 socket for the route lookup: {}", e))?;
    // connect() on a UDP socket sets the default destination without
    // sending anything.  The kernel selects the outbound interface.
    socket
        .connect("8.8.8.8:80")
        .map_err(|e| format!("no default route: {}", e))?;
    let ip = socket
        .local_addr()
        .map_err(|e| format!("the route lookup gave no address: {}", e))?
        .ip();
    if ip.is_unspecified() || ip.is_loopback() {
        return Err(format!("the default route leaves from {}", ip));
    }
    Ok(ip)
}
