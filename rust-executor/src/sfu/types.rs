//! Public, serde-only types exposed by the SFU service.
//!
//! These previously lived as juniper GraphQL types in `graphql_types.rs`.
//! After the GraphQL → WS RPC migration on dev they are plain serde
//! structs serialised straight to the WebSocket reply. The `#[ts(export)]`
//! ones are part of the SDK contract (`core/src/generated/api/`).

use crate::sfu::room::RoomId;
use serde::{Deserialize, Serialize};
use ts_rs::TS;

/// A neighbourhood's call configuration. Only `mode`,
/// `maxMeshParticipants` and `service` are stored in the neighbourhood (see
/// `sfu::config_store`); `sfu.getConfig` fills the node fields,
/// `executorService` and `iceServers` from the executor, and `sfu.setConfig`
/// refuses them.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuConfig {
    /// `"mesh"` | `"designated"` | `"gateway"` | `"cascaded"`
    #[serde(default = "default_mode")]
    #[ts(type = r#""mesh" | "designated" | "gateway" | "cascaded""#)]
    pub mode: String,
    /// Not stored, and `sfu.setConfig` refuses it: `service` names where
    /// the rooms live.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub designated_peer: Option<String>,
    /// Fallback mode when SFU is unavailable.
    #[serde(default = "default_fallback")]
    #[ts(type = r#""mesh" | "designated" | "gateway" | "cascaded""#)]
    pub fallback: String,
    /// Maximum participants before mesh is degraded.
    #[serde(default = "default_max_mesh")]
    pub max_mesh_participants: u32,
    /// The SFU service that the space's rooms live on, a `ws://` or
    /// `wss://` URL: the public URL of an executor that serves its SFU, a
    /// member's or not. A join without a room target goes there. Without it
    /// such a join goes to the joiner's executor's service. Stored in the
    /// neighbourhood.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub service: Option<String>,
    /// The URL of the SFU service this executor uses, when other executors
    /// can reach it (`sfu_service_public_url`, or `sfu_service_url`), as
    /// `sfu.getConfig` reports it. Not stored in the neighbourhood.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub executor_service: Option<String>,
    /// This node's cascade peers (`--sfu-cascade-peers`), as
    /// `sfu.getConfig` reports them. Not stored in the neighbourhood.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    #[ts(as = "Option<Vec<String>>", optional)]
    pub sfu_peers: Vec<String>,
    /// This node's capacity in a cascade (`--sfu-max-participants-per-node`),
    /// as `sfu.getConfig` reports it. Not stored in the neighbourhood.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub max_participants_per_node: Option<u32>,
    /// The cascade node that takes redirected joins first
    /// (`--sfu-preferred-node`); overflow spills to other nodes only when
    /// it reaches capacity. Useful when a powerful hosted multi-user node
    /// serves most participants and lighter personal executors act as
    /// fallbacks. As `sfu.getConfig` reports it; not stored in the
    /// neighbourhood.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub preferred_sfu_did: Option<String>,
    /// ICE servers (STUN + TURN) for calls, mesh and SFU: the executor's
    /// `sfu_ice_servers`, as `sfu.getConfig` reports them to the caller.
    /// Empty: the SDK uses public STUN. Never stored in the neighbourhood,
    /// where every member would sync every credential: `sfu.setConfig`
    /// refuses it.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    #[ts(as = "Option<Vec<IceServer>>", optional)]
    pub ice_servers: Vec<IceServer>,
}

/// One ICE server entry as understood by browser `RTCConfiguration` —
/// mirrors the WebIDL shape so clients can pass it through unchanged.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct IceServer {
    /// One or more URLs (`stun:`, `turn:`, `turns:`).
    pub urls: Vec<String>,
    /// TURN username, when applicable.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub username: Option<String>,
    /// TURN credential, when applicable: a relay's fixed password, or one the
    /// executor minted for this caller that expires at the time `username`
    /// starts with.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub credential: Option<String>,
}

fn default_mode() -> String {
    "mesh".to_string()
}
fn default_fallback() -> String {
    "mesh".to_string()
}
fn default_max_mesh() -> u32 {
    4
}

impl Default for SfuConfig {
    fn default() -> Self {
        Self {
            mode: default_mode(),
            designated_peer: None,
            fallback: default_fallback(),
            max_mesh_participants: default_max_mesh(),
            service: None,
            executor_service: None,
            sfu_peers: Vec::new(),
            max_participants_per_node: None,
            preferred_sfu_did: None,
            ice_servers: Vec::new(),
        }
    }
}

/// Snapshot of an SFU room, exposed over the WS RPC API.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRoomInfo {
    pub neighbourhood_url: String,
    pub room_name: String,
    #[ts(type = "number")]
    pub participant_count: usize,
    pub participants: Vec<SfuParticipantInfo>,
    #[ts(type = "number")]
    pub created_at_ms: u64,
}

/// One participant of an [`SfuRoomInfo`]. The SDK names it
/// `SfuRoomParticipantInfo`: its `SfuParticipantInfo` carries a live
/// `MediaStream`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename = "SfuRoomParticipantInfo")]
pub struct SfuParticipantInfo {
    /// The session: an agent in the call from two devices is two participants.
    pub participant_id: String,
    pub agent_did: String,
    pub has_audio: bool,
    pub has_video: bool,
    pub is_active_speaker: bool,
}

/// Maps one outbound SDP m-line to the originating participant.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct TrackMapEntry {
    /// The SDP mid (media-line identifier) in the offer.
    pub mid: String,
    /// The session whose media this m-line carries: one agent on two
    /// devices sends two.
    pub participant_id: String,
    /// DID of the participant whose media this m-line carries.
    pub agent_did: String,
    /// `"audio"` or `"video"`.
    pub media_kind: String,
}

/// Server-pushed SDP offer delivered to one specific participant when
/// the SFU needs them to renegotiate — typically because a new peer
/// joined the same room and the relay now has additional outbound
/// tracks to forward.  The client applies this as a remote offer,
/// generates an answer, and posts the answer via
/// `sfu.callAnswerServerOffer`.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuCallRenegotiationOffer {
    /// DID of the participant this offer is addressed to.  Used by the
    /// events_ws fanout to filter per-user.
    pub target_did: String,
    /// The session the offer is for. Every session of `target_did` gets
    /// it; only this one applies it.
    pub participant_id: String,
    /// The id of this offer. A resend and `sfu.callResume` repeat it.
    /// The answer names it (`sfu.callAnswerServerOffer`); an answer that
    /// names another id is refused.
    pub offer_id: String,
    pub neighbourhood_url: String,
    pub room_name: String,
    /// JSON-encoded `RTCSessionDescriptionInit` for the new offer.
    pub sdp_offer: String,
    /// Mid-to-DID attribution for newly added outbound m-lines in this
    /// offer.  The client uses these to correlate incoming tracks to
    /// participant DIDs (arrival order alone cannot guarantee this —
    /// HashMap iteration order on the server makes both stream_mapping
    /// and m-line ordering non-deterministic).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    #[ts(as = "Option<Vec<TrackMapEntry>>", optional)]
    pub track_mapping: Vec<TrackMapEntry>,
}

/// Internal payload: the SFU event loop emits a fresh SDP offer for a
/// *pipe-bound* renegotiation (its local end of an inter-SFU pipe
/// gained outbound tracks).  The cascade router translates the topic
/// publish into a `CascadeSignal::PipeOffer` and ships it via gossip
/// to `remote_did`.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuPipeRenegotiationOffer {
    /// DID of the remote SFU node to send this offer to.
    pub remote_did: String,
    /// String form of the [`crate::sfu::room::RoomId`].
    pub room_id: String,
    /// JSON-encoded `RTCSessionDescriptionInit`.
    pub sdp_offer: String,
    /// The session each new m-line carries, by this node's ids.
    pub track_mapping: Vec<TrackMapEntry>,
}

/// Internal payload: the SFU event loop emits an SDP answer for a
/// pipe-renegotiation offer it received and applied.  The cascade
/// router translates the publish into a `CascadeSignal::PipeAnswer`
/// and ships it via gossip back to `remote_did`.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuPipeRenegotiationAnswer {
    /// DID of the remote SFU node to send this answer to.
    pub remote_did: String,
    /// String form of the [`crate::sfu::room::RoomId`].
    pub room_id: String,
    /// JSON-encoded `RTCSessionDescriptionInit`.
    pub sdp_answer: String,
}

/// Server-pushed event telling a participant to leave their current
/// SFU node and rejoin on `target_did`.  The cascade rebalancer
/// publishes this when it detects a significant load imbalance across
/// the cluster.  The client should call `leave()`, set the connected
/// node DID to `target_did`, then call `join()` — the same flow as
/// cascade failover.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuMigrateEvent {
    /// DID of the participant being migrated.  Used by the events_ws
    /// fanout to filter per-user.
    pub target_did: String,
    pub neighbourhood_url: String,
    pub room_name: String,
    /// DID of the SFU node the participant should reconnect to.
    pub migrate_to_did: String,
}

/// What `sfu.callAnswerServerOffer` answers. A refusal is this value, not
/// an RPC error. The event loop sends it after it has applied the answer.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuAnswerResult {
    pub accepted: bool,
    /// Set only when `accepted` is false.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub reason: Option<SfuAnswerRefusal>,
}

impl SfuAnswerResult {
    pub fn accepted() -> Self {
        Self {
            accepted: true,
            reason: None,
        }
    }

    pub fn refused(reason: SfuAnswerRefusal) -> Self {
        Self {
            accepted: false,
            reason: Some(reason),
        }
    }
}

/// Why an answer was not applied.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "kebab-case")]
#[ts(export)]
pub enum SfuAnswerRefusal {
    /// The id is not the pending offer's, and it is not the offer accepted
    /// last for this session. Also an answer under the pending offer's own
    /// id that does not parse, or whose m-lines are not that offer's. The
    /// pending offer stays pending in every case.
    Stale,
    /// This session has no offer waiting.
    NoPending,
    /// The event loop has no such session.
    UnknownSession,
}

/// What `sfu.callResume` answers. `listed: false` is the room or the
/// session gone. A session of another agent is an RPC error, not this.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuResumeResult {
    pub listed: bool,
    /// The pending server offer, when the session is listed and one waits.
    /// The same value the offer event carries, including its `offerId`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub offer: Option<SfuCallRenegotiationOffer>,
    /// The room's sessions, when the session is listed. The same list and
    /// the same `revision` the roster event carries.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub roster: Option<SfuResumeRoster>,
    /// [`CallSessionInfo::room_instance`] of the listed session.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub room_instance: Option<String>,
}

impl SfuResumeResult {
    pub fn unlisted() -> Self {
        Self {
            listed: false,
            offer: None,
            roster: None,
            room_instance: None,
        }
    }

    pub fn listed(
        offer: Option<SfuCallRenegotiationOffer>,
        roster: SfuResumeRoster,
        room_instance: Option<String>,
    ) -> Self {
        Self {
            listed: true,
            offer,
            roster: Some(roster),
            room_instance,
        }
    }
}

/// The sessions in a [`SfuResumeResult`], at one roster revision.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuResumeRoster {
    /// The same `revision` the `sfu-room-roster` event for this publish
    /// carries. A client drops a reply whose revision is older than a
    /// roster event it already has.
    #[ts(type = "number")]
    pub revision: u64,
    pub participants: Vec<SfuRosterParticipant>,
}

/// Who is in a call room now. Published whenever the room's participants
/// change, and delivered to each of them, so a client knows who joined and
/// who left without waiting on media.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRoomRoster {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// Which instance of the room name this is
    /// ([`CallSessionInfo::room_instance`]): a client in another one drops
    /// the roster.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub room_instance: Option<String>,
    /// One sequence for every roster this process publishes: 1 the first
    /// time, then one more on every publish, a resume included. A later
    /// room, and a room created again, continues it, so a roster from an
    /// earlier life of the room is older. A client drops a roster older
    /// than one it already applied.
    #[ts(type = "number")]
    pub revision: u64,
    /// The room's sessions, sorted by DID, then participant id: this node's,
    /// and those the other cascade nodes in the room announced, whose ids
    /// name their node (`P3@did:key:...`). An agent in the call from two
    /// devices is listed twice.
    pub participants: Vec<SfuRosterParticipant>,
}

/// One session in an [`SfuRoomRoster`].
#[derive(Debug, Clone, Serialize, Deserialize, TS, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRosterParticipant {
    pub agent_did: String,
    pub participant_id: String,
}

/// A later join from the same device (another tab) replaced one of this
/// agent's call sessions: the executor has dropped it. Delivered to the
/// agent (`targetDid`); the session whose participant id it names stops and
/// does not rejoin.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuSessionReplaced {
    pub target_did: String,
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The replaced session.
    pub participant_id: String,
}

/// Data channel message relayed through the SFU, published on the
/// `sfu-data` event to the room's members.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuDataMessage {
    /// DID of the participant who sent the data.
    pub sender_did: String,
    /// The session that sent it. A message reaches the sender's agent when
    /// it is in the call on another device too; the sending session itself
    /// drops it by this id.
    pub sender_participant_id: String,
    pub neighbourhood_url: String,
    pub room_name: String,
    /// [`SfuRoomRoster::room_instance`] of the sender's room.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub room_instance: Option<String>,
    /// Label of the data channel.
    pub channel_label: String,
    /// True when the payload is binary (base64-encoded in `data`).
    pub binary: bool,
    /// The payload — UTF-8 text or base64-encoded binary.
    pub data: String,
}

impl SfuDataMessage {
    /// Encode `data` as the wire form: base64 when `binary`, else UTF-8
    /// text (lossy).
    pub fn new(
        sender_did: String,
        sender_participant_id: String,
        room: RoomId,
        channel_label: String,
        binary: bool,
        data: &[u8],
    ) -> Self {
        let data = if binary {
            base64::Engine::encode(&base64::engine::general_purpose::STANDARD, data)
        } else {
            String::from_utf8_lossy(data).into_owned()
        };
        Self {
            sender_did,
            sender_participant_id,
            neighbourhood_url: room.neighbourhood_url,
            room_name: room.room_name,
            room_instance: room.instance,
            channel_label,
            binary,
            data,
        }
    }
}

/// Result of a `call_join` — SDP answer + optional cascade redirect +
/// stream mapping for the joining peer.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct CallSessionInfo {
    pub room_name: String,
    pub neighbourhood_url: String,
    pub participant_id: String,
    /// Which room of this name the session is in. One name can hold several
    /// rooms at once, opened by joins that named none; each roster and data
    /// message carries the same value. Not a secret. Absent for the first
    /// room of the name.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub room_instance: Option<String>,
    pub sdp_answer: String,
    /// When set, the join was not served here: the caller should join this
    /// DID's SFU node instead (cascade load redirect). Only a `callJoin` with
    /// `acceptRedirect` gets one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub redirect_to: Option<String>,
    /// Roster of existing participants at join time, format:
    /// `"participantId:did"`.
    /// For track-to-DID attribution, use the `track_mapping` field on
    /// each renegotiation offer — the SDP mids are assigned there.
    pub stream_mapping: Vec<String>,
    /// Where the joined room is, with its key: give it to the agents on
    /// other executors, and they join the same room with it. The executor
    /// sets it; the service does not. Absent for a redirect.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub room: Option<SfuRoomTarget>,
}

/// The key of an open room. The SFU service makes a random key when a room
/// opens, and every later join to the room must present it. It is a secret:
/// its `Debug` form does not show it, so a log line never holds it.
#[derive(Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct SfuRoomKey(String);

impl SfuRoomKey {
    /// A new random key: 32 random bytes as hex.
    pub fn random() -> Self {
        SfuRoomKey(hex::encode(rand::random::<[u8; 32]>()))
    }

    /// Whether `other` is this key. The time it takes does not depend on
    /// where the two keys differ.
    pub fn matches(&self, other: &SfuRoomKey) -> bool {
        let (a, b) = (self.0.as_bytes(), other.0.as_bytes());
        a.len() == b.len() && a.iter().zip(b).fold(0u8, |diff, (x, y)| diff | (x ^ y)) == 0
    }
}

impl From<String> for SfuRoomKey {
    fn from(key: String) -> Self {
        SfuRoomKey(key)
    }
}

impl std::fmt::Debug for SfuRoomKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("SfuRoomKey(..)")
    }
}

/// Where a call room is: the SFU service that holds it and the room's key.
/// A `sfu.callJoin` with a target joins that room. Every successful join
/// returns the target of its room (`CallSessionInfo.room`).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRoomTarget {
    /// The URL at which other executors reach the service. Absent when the
    /// service is local only: then only the executor `executor` can join.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub url: Option<String>,
    /// The DID of the executor whose agent opened the target: the executor
    /// that runs the service when `url` is absent.
    pub executor: String,
    /// The room's key.
    #[ts(type = "string")]
    pub room_key: SfuRoomKey,
}

/// Why an executor refused a join or a resume to a room. The `code` of the
/// RPC error's `data` ([`SfuRefusalData`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "kebab-case")]
#[ts(export)]
pub enum SfuRefusal {
    /// The target's service is local only, and it is on another executor.
    SfuUnreachable,
}

/// The `data` of an RPC error that refused a join or a resume.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRefusalData {
    pub code: SfuRefusal,
}
