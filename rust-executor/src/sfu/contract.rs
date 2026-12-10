//! The contract between an executor and the SFU service.
//!
//! The service owns rooms, call sessions, room capacity, rosters and their
//! revisions, the media loop, simulcast and the cascade. The executor owns
//! RPC auth (membership and ownership of a neighbourhood), the call policy,
//! ICE server credentials, and the delivery of events to its clients.
//!
//! The executor sends an [`SfuRequest`] and gets an [`SfuResult`]. The
//! service sends an [`SfuEvent`] to the executor that owns the session the
//! event is about. Every message is a serde type, so a transport (a child
//! process, a network connection) can carry it. The executor holds the
//! service through [`super::client::SfuClient`].
//!
//! Every request names the agent it acts for. The service checks that a
//! session belongs to that agent; it does not check membership of the
//! neighbourhood. A join or a resume carries a statement the agent signed
//! ([`super::statement`]), so the service needs to trust no executor. The executor checks membership before it sends a request.

use std::sync::Arc;

use serde::{Deserialize, Serialize};

use super::statement::SfuProof;
use super::types::{
    CallSessionInfo, SfuAnswerResult, SfuCallRenegotiationOffer, SfuDataMessage, SfuMigrateEvent,
    SfuRefusal, SfuResumeResult, SfuRoomInfo, SfuRoomKey, SfuRoomRoster, SfuSessionReplaced,
};

/// A call room: a neighbourhood and a room name in it.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuRoomRef {
    pub neighbourhood_url: String,
    pub room_name: String,
}

/// One call session of an agent in a room, as its join returned it.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuSessionRef {
    #[serde(flatten)]
    pub room: SfuRoomRef,
    /// The agent the executor acts for. A request about a session of another
    /// agent is refused.
    pub agent_did: String,
    pub participant_id: String,
}

/// Open a room before anybody joins it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuStartRoom {
    #[serde(flatten)]
    pub room: SfuRoomRef,
    /// The most sessions the room holds. The executor gets it from the
    /// neighbourhood's call policy.
    pub capacity: usize,
}

/// Add a call session for `agent_did` to a room.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuJoin {
    #[serde(flatten)]
    pub room: SfuRoomRef,
    pub agent_did: String,
    /// The device the agent joins from. A later join from the same device
    /// replaces the session.
    pub device_id: String,
    /// The client's key for this session. A join with the key of a replaced
    /// session is refused with [`SfuError::Replaced`].
    pub session_key: String,
    /// JSON-encoded `RTCSessionDescriptionInit`.
    pub sdp_offer: String,
    /// The client can reach other cascade nodes, so a busy room may send it
    /// to another node.
    pub accept_redirect: bool,
    /// The most sessions the room holds when this join opens it. The
    /// executor gets it from the neighbourhood's call policy.
    pub capacity: usize,
    /// The agent's signed statement for this join ([`super::statement`]),
    /// with the session key as its session.
    pub proof: SfuProof,
    /// The key of the room. A join without a key opens the room, and is
    /// refused when the room is open: [`SfuError::BadRoomKey`]. A join with
    /// a key is refused when the room is not open: [`SfuError::UnknownRoom`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub room_key: Option<SfuRoomKey>,
}

/// Send the pending offer and the roster of a session again, and take the
/// session over to the connection that sends it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuResume {
    #[serde(flatten)]
    pub session: SfuSessionRef,
    /// The agent's signed statement for this resume ([`super::statement`]),
    /// with the participant id as its session.
    pub proof: SfuProof,
}

/// The client's answer to a renegotiation offer of the service.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuAnswerOffer {
    #[serde(flatten)]
    pub session: SfuSessionRef,
    /// The `offerId` of the renegotiation event that this answers.
    pub offer_id: String,
    /// JSON-encoded `RTCSessionDescriptionInit`.
    pub sdp_answer: String,
}

/// A trickle ICE candidate of the client.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuIceCandidate {
    #[serde(flatten)]
    pub session: SfuSessionRef,
    /// The candidate's SDP attribute line.
    pub candidate: String,
}

/// The simulcast layer the session wants to receive.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuQualityPreference {
    #[serde(flatten)]
    pub session: SfuSessionRef,
    /// `low`, `medium`, `high` or `auto`.
    pub preference: String,
}

/// A data message from the session to the other sessions in its room.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuSendData {
    #[serde(flatten)]
    pub session: SfuSessionRef,
    pub channel_label: String,
    pub data: Vec<u8>,
    pub binary: bool,
}

/// A request from an executor to the SFU service.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "request", content = "params", rename_all = "camelCase")]
pub enum SfuRequest {
    /// Open a room, or get the room that is open. Reply: [`SfuReply::Room`],
    /// with the room's key when this request opened the room.
    StartRoom(SfuStartRoom),
    /// Close a room and end its sessions. Reply: [`SfuReply::Done`].
    StopRoom(SfuRoomRef),
    /// Every room of the service. Reply: [`SfuReply::Rooms`].
    ListRooms,
    /// Add a session. Reply: [`SfuReply::Session`].
    Join(SfuJoin),
    /// End a session. Reply: [`SfuReply::Done`], false when the session is
    /// not in the room.
    Leave(SfuSessionRef),
    /// Apply the client's answer. Reply: [`SfuReply::Answer`].
    AnswerServerOffer(SfuAnswerOffer),
    /// Add a trickle ICE candidate. Reply: [`SfuReply::Done`].
    AddIceCandidate(SfuIceCandidate),
    /// Restart ICE on the session; the offer comes as a renegotiation event.
    /// Reply: [`SfuReply::Done`].
    RestartIce(SfuSessionRef),
    /// Send the pending offer and the roster again, and move the session to
    /// the connection that sends it. Reply: [`SfuReply::Resume`].
    Resume(SfuResume),
    /// Reply: [`SfuReply::Done`].
    SetQualityPreference(SfuQualityPreference),
    /// Reply: [`SfuReply::Done`].
    SendData(SfuSendData),
    /// Reply: [`SfuReply::Status`].
    Status,
    /// The established cascade pipes. Reply: [`SfuReply::CascadePipes`].
    CascadeStatus,
    /// The quality preference the media loop holds for each session.
    /// Reply: [`SfuReply::QualityPreferences`].
    QualityPreferences,
}

/// What the SFU service tells about itself.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuNodeStatus {
    /// The DID of this SFU node in the cascade.
    pub node_did: String,
    /// `public`, `nat` or `unknown`.
    pub reachability: String,
    pub is_public: bool,
    /// Human-readable reachability detail.
    pub detail: String,
    /// The bound UDP address (`ip:port`).
    pub bind_address: String,
    /// The public address offered next to the bind address behind NAT.
    pub advertised_address: Option<String>,
    pub loop_iterations: u64,
    pub datagrams_sent: u64,
    /// The cascade nodes this node was configured with.
    pub cascade_peers: Vec<String>,
    /// The cascade node that takes redirected joins first.
    pub preferred_node: Option<String>,
    /// The capacity this node announces to the cascade.
    pub max_participants_per_node: u32,
}

/// One established SFU-to-SFU pipe.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuPipeInfo {
    /// The room key (`neighbourhood_url:room_name`).
    pub room_id: String,
    /// The room's neighbourhood, when the room is open on this node.
    pub neighbourhood_url: Option<String>,
    pub remote_did: String,
}

/// The quality preference of one session.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuSessionPreference {
    pub participant_id: String,
    /// The neighbourhood of the session's room, when the session is in a
    /// room on this node.
    pub neighbourhood_url: Option<String>,
    pub preference: String,
}

/// The service's reply to one [`SfuRequest`].
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "reply", content = "value", rename_all = "camelCase")]
pub enum SfuReply {
    Room(SfuStartedRoom),
    Rooms(Vec<SfuRoomInfo>),
    Done(bool),
    Session(SfuJoined),
    Answer(SfuAnswerResult),
    Resume(SfuResumeResult),
    Status(SfuNodeStatus),
    CascadePipes(Vec<SfuPipeInfo>),
    QualityPreferences(Vec<SfuSessionPreference>),
}

/// The reply to [`SfuRequest::StartRoom`].
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuStartedRoom {
    #[serde(flatten)]
    pub room: SfuRoomInfo,
    /// The room's key, only when this request opened the room.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub room_key: Option<SfuRoomKey>,
}

/// The reply to [`SfuRequest::Join`].
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuJoined {
    #[serde(flatten)]
    pub session: CallSessionInfo,
    /// The key of the joined room. Absent for a redirect.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub room_key: Option<SfuRoomKey>,
}

/// Why the service refused or failed a request.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", content = "message", rename_all = "camelCase")]
pub enum SfuError {
    /// A later join from the same device replaced the session of this join's
    /// key: the session must stop, not rebuild.
    Replaced(String),
    /// The caller's token stopped holding before the join completed, or the
    /// join's statement does not hold.
    Unauthorized(String),
    /// The session belongs to another agent or another connection, or the
    /// connection may not send the request.
    Forbidden(String),
    /// The media loop did not answer in time.
    Timeout(String),
    /// A join with a key to a room that is not open.
    UnknownRoom(String),
    /// A join to an open room without its key, or with another key.
    BadRoomKey(String),
    /// The executor cannot reach the service of the join's target: the
    /// service is local only and on another executor, or its link does not
    /// open.
    Unreachable(String),
    /// Any other refusal or failure.
    Failed(String),
}

impl SfuError {
    /// The join's caller lost its token before the join completed.
    pub fn caller_revoked() -> Self {
        SfuError::Unauthorized(
            "The caller's token was revoked or expired before the join completed".to_string(),
        )
    }

    /// The RPC status code of this error.
    pub fn status_code(&self) -> u16 {
        match self {
            SfuError::Replaced(_) => 409,
            SfuError::Unauthorized(_) => 401,
            SfuError::Forbidden(_) => 403,
            SfuError::Timeout(_) => 408,
            SfuError::UnknownRoom(_) => 404,
            SfuError::BadRoomKey(_) => 403,
            SfuError::Unreachable(_) => 502,
            SfuError::Failed(_) => 500,
        }
    }

    /// The refusal this error is, when it refused a join or a resume to a
    /// room. The RPC error carries it as its `data.code`.
    pub fn refusal(&self) -> Option<SfuRefusal> {
        match self {
            SfuError::UnknownRoom(_) => Some(SfuRefusal::UnknownRoom),
            SfuError::BadRoomKey(_) => Some(SfuRefusal::BadRoomKey),
            SfuError::Unreachable(_) => Some(SfuRefusal::SfuUnreachable),
            _ => None,
        }
    }

    pub fn message(&self) -> &str {
        match self {
            SfuError::Replaced(m)
            | SfuError::Unauthorized(m)
            | SfuError::Forbidden(m)
            | SfuError::Timeout(m)
            | SfuError::UnknownRoom(m)
            | SfuError::BadRoomKey(m)
            | SfuError::Unreachable(m)
            | SfuError::Failed(m) => m,
        }
    }
}

impl std::fmt::Display for SfuError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.message())
    }
}

impl std::error::Error for SfuError {}

impl From<String> for SfuError {
    fn from(message: String) -> Self {
        SfuError::Failed(message)
    }
}

/// The reply or the error for one request.
pub type SfuResult = Result<SfuReply, SfuError>;

/// An event from the service to the executor that owns the session it is
/// about. [`SfuEvent::recipients`] names the agents that get it.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "event", content = "body", rename_all = "camelCase")]
pub enum SfuEvent {
    /// A new offer for one session (new tracks, or an ICE restart). The
    /// client answers with [`SfuRequest::AnswerServerOffer`] and its
    /// `offerId`. To `target_did`.
    Renegotiation(SfuCallRenegotiationOffer),
    /// A data message from one session, to the other agents in its room.
    Data {
        message: SfuDataMessage,
        recipients: Vec<String>,
    },
    /// Who is in a room now, with the room's roster revision. Sent after
    /// every join and departure (a leave, a dead peer, a replaced session)
    /// and on a resume.
    Roster {
        roster: SfuRoomRoster,
        recipients: Vec<String>,
    },
    /// A later join from the same device took the session over. To
    /// `target_did`.
    SessionReplaced(SfuSessionReplaced),
    /// The cascade asks one session to join on another node. To `target_did`.
    Migrate(SfuMigrateEvent),
}

impl SfuRequest {
    /// The session a request about one session names.
    pub fn session(&self) -> Option<&SfuSessionRef> {
        // No `_` arm: the hub checks the owner of the session named here, so
        // each new request has to say which it names.
        match self {
            SfuRequest::Leave(session) | SfuRequest::RestartIce(session) => Some(session),
            SfuRequest::AnswerServerOffer(r) => Some(&r.session),
            SfuRequest::AddIceCandidate(r) => Some(&r.session),
            SfuRequest::SetQualityPreference(r) => Some(&r.session),
            SfuRequest::SendData(r) => Some(&r.session),
            SfuRequest::Resume(r) => Some(&r.session),
            SfuRequest::Join(_)
            | SfuRequest::StartRoom(_)
            | SfuRequest::StopRoom(_)
            | SfuRequest::ListRooms
            | SfuRequest::Status
            | SfuRequest::CascadeStatus
            | SfuRequest::QualityPreferences => None,
        }
    }
}

impl SfuEvent {
    /// The agents that get this event.
    pub fn recipients(&self) -> Vec<String> {
        match self {
            SfuEvent::Renegotiation(offer) => vec![offer.target_did.clone()],
            SfuEvent::Data { recipients, .. } | SfuEvent::Roster { recipients, .. } => {
                recipients.clone()
            }
            SfuEvent::SessionReplaced(replaced) => vec![replaced.target_did.clone()],
            SfuEvent::Migrate(migrate) => vec![migrate.target_did.clone()],
        }
    }
}

/// Where the service sends its events. It is called in the order the service
/// makes the events, and it must not block: the media loop calls it.
pub type SfuEventSink = Arc<dyn Fn(SfuEvent) + Send + Sync>;

/// Tells whether the caller of a join is still authorised. It is not part of
/// the wire contract. [`super::client::SfuClient`] asks it before it sends
/// the join and again when the reply comes, and leaves the new session when
/// it no longer holds, over every transport. The in-process service also
/// asks it under the room lock, before the join changes the room.
pub type SfuJoinGate = Arc<dyn Fn() -> bool + Send + Sync>;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::sfu::types::{
        SfuAnswerRefusal, SfuResumeRoster, SfuRosterParticipant, TrackMapEntry,
    };
    use serde::de::DeserializeOwned;

    /// `value` gives the same JSON after a trip through JSON text.
    fn round_trip<T: Serialize + DeserializeOwned>(value: &T) -> serde_json::Value {
        let json = serde_json::to_value(value).unwrap();
        let text = serde_json::to_string(value).unwrap();
        let back: T = serde_json::from_str(&text).unwrap();
        assert_eq!(serde_json::to_value(&back).unwrap(), json, "{text}");
        json
    }

    fn room() -> SfuRoomRef {
        SfuRoomRef {
            neighbourhood_url: "neighbourhood://n".into(),
            room_name: "r".into(),
        }
    }

    fn session() -> SfuSessionRef {
        SfuSessionRef {
            room: room(),
            agent_did: "did:a".into(),
            participant_id: "P1".into(),
        }
    }

    fn proof() -> SfuProof {
        SfuProof {
            expires_at_ms: 60_000,
            signature: "ab".into(),
        }
    }

    #[test]
    fn every_request_round_trips() {
        let requests = vec![
            SfuRequest::StartRoom(SfuStartRoom {
                room: room(),
                capacity: 16,
            }),
            SfuRequest::StopRoom(room()),
            SfuRequest::ListRooms,
            SfuRequest::Join(SfuJoin {
                room: room(),
                agent_did: "did:a".into(),
                device_id: "laptop".into(),
                session_key: "k".into(),
                sdp_offer: "{\"type\":\"offer\",\"sdp\":\"v=0\"}".into(),
                accept_redirect: true,
                capacity: 16,
                proof: proof(),
                room_key: Some(SfuRoomKey::from("rk".to_string())),
            }),
            SfuRequest::Leave(session()),
            SfuRequest::AnswerServerOffer(SfuAnswerOffer {
                session: session(),
                offer_id: "o1".into(),
                sdp_answer: "{}".into(),
            }),
            SfuRequest::AddIceCandidate(SfuIceCandidate {
                session: session(),
                candidate: "candidate:1 1 udp 1 10.0.0.1 9 typ host".into(),
            }),
            SfuRequest::RestartIce(session()),
            SfuRequest::Resume(SfuResume {
                session: session(),
                proof: proof(),
            }),
            SfuRequest::SetQualityPreference(SfuQualityPreference {
                session: session(),
                preference: "low".into(),
            }),
            SfuRequest::SendData(SfuSendData {
                session: session(),
                channel_label: "chat".into(),
                data: vec![0, 1, 255],
                binary: true,
            }),
            SfuRequest::Status,
            SfuRequest::CascadeStatus,
            SfuRequest::QualityPreferences,
        ];
        for request in &requests {
            let json = round_trip(request);
            let back: SfuRequest = serde_json::from_value(json.clone()).unwrap();
            assert_eq!(&back, request, "{json}");
        }
        // The wire form names the request and flattens the session into it.
        assert_eq!(
            serde_json::to_value(SfuRequest::Leave(session())).unwrap(),
            serde_json::json!({
                "request": "leave",
                "params": {
                    "neighbourhoodUrl": "neighbourhood://n",
                    "roomName": "r",
                    "agentDid": "did:a",
                    "participantId": "P1",
                },
            })
        );
    }

    #[test]
    fn every_reply_and_error_round_trips() {
        let room_info = SfuRoomInfo {
            neighbourhood_url: "neighbourhood://n".into(),
            room_name: "r".into(),
            participant_count: 0,
            participants: vec![],
            created_at_ms: 1,
        };
        let replies: Vec<SfuResult> = vec![
            Ok(SfuReply::Room(SfuStartedRoom {
                room: room_info.clone(),
                room_key: Some(SfuRoomKey::from("rk".to_string())),
            })),
            Ok(SfuReply::Room(SfuStartedRoom {
                room: room_info.clone(),
                room_key: None,
            })),
            Ok(SfuReply::Rooms(vec![room_info])),
            Ok(SfuReply::Done(true)),
            Ok(SfuReply::Session(SfuJoined {
                session: CallSessionInfo {
                    room_name: "r".into(),
                    neighbourhood_url: "neighbourhood://n".into(),
                    participant_id: "P1".into(),
                    sdp_answer: "{}".into(),
                    redirect_to: None,
                    stream_mapping: vec!["P0:did:b".into()],
                    room: None,
                },
                room_key: Some(SfuRoomKey::from("rk".to_string())),
            })),
            Ok(SfuReply::Answer(SfuAnswerResult::refused(
                SfuAnswerRefusal::UnknownSession,
            ))),
            Ok(SfuReply::Resume(SfuResumeResult::listed(
                None,
                SfuResumeRoster {
                    revision: 3,
                    participants: vec![],
                },
            ))),
            Ok(SfuReply::Status(SfuNodeStatus {
                node_did: "did:node".into(),
                reachability: "nat".into(),
                is_public: false,
                detail: "nat".into(),
                bind_address: "10.0.0.1:9000".into(),
                advertised_address: None,
                loop_iterations: 1,
                datagrams_sent: 2,
                cascade_peers: vec!["did:peer".into()],
                preferred_node: None,
                max_participants_per_node: 8,
            })),
            Ok(SfuReply::CascadePipes(vec![SfuPipeInfo {
                room_id: "neighbourhood://n:r".into(),
                neighbourhood_url: Some("neighbourhood://n".into()),
                remote_did: "did:peer".into(),
            }])),
            Ok(SfuReply::QualityPreferences(vec![SfuSessionPreference {
                participant_id: "P1".into(),
                neighbourhood_url: None,
                preference: "low".into(),
            }])),
            Err(SfuError::Replaced("replaced".into())),
            Err(SfuError::Unauthorized("revoked".into())),
            Err(SfuError::Forbidden("another agent".into())),
            Err(SfuError::Timeout("late".into())),
            Err(SfuError::UnknownRoom("closed".into())),
            Err(SfuError::BadRoomKey("no key".into())),
            Err(SfuError::Unreachable("local only".into())),
            Err(SfuError::Failed("full".into())),
        ];
        for reply in &replies {
            round_trip(reply);
        }
        let codes: Vec<u16> = replies
            .iter()
            .filter_map(|r| r.as_ref().err())
            .map(SfuError::status_code)
            .collect();
        assert_eq!(codes, [409, 401, 403, 408, 404, 403, 502, 500]);
        let refusals: Vec<Option<SfuRefusal>> = replies
            .iter()
            .filter_map(|r| r.as_ref().err())
            .map(SfuError::refusal)
            .collect();
        assert_eq!(
            refusals,
            [
                None,
                None,
                None,
                None,
                Some(SfuRefusal::UnknownRoom),
                Some(SfuRefusal::BadRoomKey),
                Some(SfuRefusal::SfuUnreachable),
                None
            ]
        );
        // The refusal codes the SDK reads.
        assert_eq!(
            serde_json::to_value([
                SfuRefusal::UnknownRoom,
                SfuRefusal::BadRoomKey,
                SfuRefusal::SfuUnreachable
            ])
            .unwrap(),
            serde_json::json!(["unknown-room", "bad-room-key", "sfu-unreachable"])
        );
        // A key never shows in a debug form, so a log line cannot hold it.
        let join = SfuJoin {
            room: room(),
            agent_did: "did:a".into(),
            device_id: "laptop".into(),
            session_key: "k".into(),
            sdp_offer: "{}".into(),
            accept_redirect: false,
            capacity: 16,
            proof: proof(),
            room_key: Some(SfuRoomKey::from("secret-room-key".to_string())),
        };
        assert!(!format!("{join:?}").contains("secret-room-key"));
    }

    #[test]
    fn every_event_round_trips_and_names_its_recipients() {
        let events = vec![
            SfuEvent::Renegotiation(SfuCallRenegotiationOffer {
                target_did: "did:a".into(),
                participant_id: "P1".into(),
                offer_id: "o1".into(),
                neighbourhood_url: "neighbourhood://n".into(),
                room_name: "r".into(),
                sdp_offer: "{}".into(),
                track_mapping: vec![TrackMapEntry {
                    mid: "0".into(),
                    participant_id: "P2".into(),
                    agent_did: "did:b".into(),
                    media_kind: "audio".into(),
                }],
            }),
            SfuEvent::Data {
                message: SfuDataMessage::new(
                    "did:b".into(),
                    "P2".into(),
                    "neighbourhood://n".into(),
                    "r".into(),
                    "chat".into(),
                    false,
                    b"hi",
                ),
                recipients: vec!["did:a".into(), "did:c".into()],
            },
            SfuEvent::Roster {
                roster: SfuRoomRoster {
                    neighbourhood_url: "neighbourhood://n".into(),
                    room_name: "r".into(),
                    revision: 4,
                    participants: vec![SfuRosterParticipant {
                        agent_did: "did:a".into(),
                        participant_id: "P1".into(),
                    }],
                },
                recipients: vec!["did:a".into()],
            },
            SfuEvent::SessionReplaced(SfuSessionReplaced {
                target_did: "did:a".into(),
                neighbourhood_url: "neighbourhood://n".into(),
                room_name: "r".into(),
                participant_id: "P1".into(),
            }),
            SfuEvent::Migrate(SfuMigrateEvent {
                target_did: "did:a".into(),
                neighbourhood_url: "neighbourhood://n".into(),
                room_name: "r".into(),
                migrate_to_did: "did:node2".into(),
            }),
        ];
        let recipients: Vec<Vec<String>> = events
            .iter()
            .map(|event| {
                let json = round_trip(event);
                let back: SfuEvent = serde_json::from_value(json).unwrap();
                back.recipients()
            })
            .collect();
        let dids = |list: &[&str]| list.iter().map(|d| d.to_string()).collect::<Vec<_>>();
        assert_eq!(
            recipients,
            vec![
                dids(&["did:a"]),
                dids(&["did:a", "did:c"]),
                dids(&["did:a"]),
                dids(&["did:a"]),
                dids(&["did:a"]),
            ]
        );
    }
}
