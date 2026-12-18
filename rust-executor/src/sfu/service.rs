//! The SFU service: rooms, call sessions, capacity, rosters, the media loop
//! and the cascade.
//!
//! The executor reaches it only through the contract in
//! [`super::contract`]: [`SfuService::handle`] answers each request, and the
//! service sends its events to the sink it was started with. The service
//! reads no executor state: the executor checks membership, reads the call
//! policy and sends the room capacity with the request.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::future::Future;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};

use log::{debug, info, warn};
use str0m::change::SdpOffer;
use tokio::sync::RwLock;

use super::cascade::{CascadeManager, CascadeSignal};
use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuJoin, SfuJoined, SfuNodeStatus, SfuSessionGate,
};
use super::gossip::{CascadeGossip, GossipTarget, SfuGossipConfig};
use super::reachability::SfuReachability;
use super::room::{ParticipantId, RoomError, RoomId, RoomManager, SessionAccess, SfuRoom};
use super::server::{SfuCommand, SfuPeer, SfuServer, SfuServerConfig};
use super::types::{
    SfuAnswerRefusal, SfuAnswerResult, SfuMigrateEvent, SfuResumeResult, TrackMapEntry,
};

/// Most rooms one node holds at once. A join or `startRoom` that would open
/// another is refused.
pub const MAX_ROOMS_PER_NODE: usize = 256;
/// Most rooms one neighbourhood holds on this node, so one neighbourhood's
/// owner cannot use up the node's allowance.
pub const MAX_ROOMS_PER_NEIGHBOURHOOD: usize = 16;
/// An empty room — one `startRoom` opened that nobody joined — closes after
/// this long. A room whose last participant leaves closes at once.
pub const EMPTY_ROOM_TTL: Duration = Duration::from_secs(600);
/// How long `call_answer_server_offer` and `call_resume` wait, from the
/// start of the call. The wait covers the rooms lock (a join holds it
/// while it enqueues), the bounded command queue, the event loop's reply,
/// and, for a resume, the roster publish after that reply. Past it, or if
/// the loop closes the reply, the RPC is 408.
const SFU_LOOP_REPLY_TIMEOUT: Duration = Duration::from_secs(5);
/// Most calls one DID is in at once on this node. Within one call, each
/// device is a session of its own, up to `room::MAX_DEVICES_PER_DID`.
pub const MAX_CALLS_PER_DID: usize = 4;
/// Longest device id a join may name: an opaque id, not a description.
const MAX_DEVICE_ID_LEN: usize = 128;
/// The most sessions one room may hold. A request that names more, or none,
/// is refused.
pub const MAX_ROOM_CAPACITY: usize = 128;

use super::types::{CallSessionInfo, SfuParticipantInfo, SfuRoomInfo};

/// Compute the max quality preference across a set of values.
///
/// Quality ordering: high/auto > medium > low.
/// Returns "high" when the iterator yields no values.
fn max_quality_preference<'a>(values: impl Iterator<Item = &'a String>) -> String {
    fn rank(pref: &str) -> u8 {
        match pref {
            "low" => 0,
            "medium" => 1,
            _ => 2, // "high", "auto", unknown → highest tier
        }
    }
    let max_rank = values.map(|v| rank(v)).max().unwrap_or(2);
    match max_rank {
        0 => "low",
        1 => "medium",
        _ => "high",
    }
    .to_string()
}

/// A join that the room refused: a replaced session key is
/// [`SfuError::Replaced`], the session key of another agent
/// [`SfuError::Forbidden`], any other refusal [`SfuError::Failed`].
impl From<RoomError> for SfuError {
    fn from(e: RoomError) -> Self {
        match e {
            RoomError::Replaced => SfuError::Replaced(e.to_string()),
            e => SfuError::Failed(e.to_string()),
        }
    }
}

/// Enqueue `send` and wait for `rx` under one deadline. The deadline covers
/// the enqueue: a full command queue waits inside `send`, and that wait is
/// the RPC's time. A dropped reply, a closed queue, or the deadline is 408.
async fn send_and_await<T, F>(
    timeout: Duration,
    send: F,
    rx: tokio::sync::oneshot::Receiver<T>,
) -> Result<T, SfuError>
where
    F: Future<Output = Result<(), tokio::sync::mpsc::error::SendError<SfuCommand>>>,
{
    let queued = async move {
        send.await.map_err(|_| ())?;
        rx.await.map_err(|_| ())
    };
    match tokio::time::timeout(timeout, queued).await {
        Ok(Ok(value)) => Ok(value),
        Ok(Err(())) | Err(_) => Err(SfuError::Timeout(
            "the event loop did not answer in time".into(),
        )),
    }
}

/// The event loop's reply, or 408 when it does not answer. A receiver whose
/// sender was dropped fails at once: the suite does not wait out the timeout.
/// Production waits go through [`send_and_await`], which also covers the enqueue.
#[cfg(test)]
async fn loop_reply<T>(rx: tokio::sync::oneshot::Receiver<T>) -> Result<T, SfuError> {
    send_and_await(
        SFU_LOOP_REPLY_TIMEOUT,
        async { Ok::<(), tokio::sync::mpsc::error::SendError<SfuCommand>>(()) },
        rx,
    )
    .await
}

/// What one roster publish says, read at once: the instance of the room it
/// is of, its local sessions, the full list (local plus announced remote
/// sessions, sorted), the agents that left the instance since its last
/// roster ([`RoomManager::note_departed`]) and its revision.
struct RosterSnapshot {
    instance: String,
    local: Vec<super::SfuRosterParticipant>,
    participants: Vec<super::SfuRosterParticipant>,
    departed: BTreeSet<String>,
    revision: u64,
}

/// How `agent_did` stands toward the named session, without holding the
/// rooms lock across a later wait on the event loop.
enum SessionGate {
    Own(ParticipantId),
    /// The room is gone, or the session is not in it.
    Unknown,
    /// The session is in the room and is another agent's.
    Forbidden,
}

/// Everything the SFU service needs to start, in the process it runs in:
/// the media server's addresses, the cascade settings, and where it listens
/// for other executors.
#[derive(Debug, Clone, PartialEq, Eq, Default, serde::Serialize, serde::Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct SfuServiceConfig {
    pub server: SfuServerConfig,
    pub gossip: SfuGossipConfig,
    /// Listen for other executors ([`super::listener`]); `None` serves this
    /// executor only.
    pub listen: Option<super::listener::SfuListenConfig>,
}

impl SfuServiceConfig {
    /// The audience of the service's join statements: its public URL, or
    /// [`LOCAL_AUDIENCE`] for a service no other executor reaches.
    pub fn audience(&self) -> String {
        self.listen
            .as_ref()
            .map(|listen| listen.public_url.clone())
            .unwrap_or_else(|| super::statement::LOCAL_AUDIENCE.to_string())
    }
}

/// The SFU service. The executor holds it through
/// [`super::client::SfuClient`].
pub struct SfuService {
    server: SfuServer,
    rooms: Arc<RwLock<RoomManager>>,
    /// Cascade manager for multi-node SFU deployments.
    cascade_manager: Arc<RwLock<CascadeManager>>,
    /// Pluggable cluster-gossip transport.  Always present — single-node
    /// deployments pass a `NoopGossip` so the cascade plumbing stays
    /// uniform and the redirect logic falls through to "no peers".
    gossip: Arc<dyn CascadeGossip>,
    /// Local subscriber quality preferences tracked for cascade
    /// aggregation.  Maps `room_id_str → (participant_id → preference)`:
    /// one per session, so two devices of one agent each count.
    /// When any subscriber changes preference, the aggregate (max) gets
    /// gossiped to pipe peers so the sender node forwards the correct
    /// simulcast layer.
    local_quality_preferences: RwLock<HashMap<String, HashMap<String, String>>>,
    /// Result of the startup reachability probe.  `sfu.status` reports it;
    /// a call's `auto` topology uses this SFU only when it is public.
    reachability: SfuReachability,
    /// DID of the cascade node that takes redirected joins first
    /// (`--sfu-preferred-node`).
    preferred_node: Option<String>,
    /// DIDs of the cascade peers this node was configured with
    /// (`--sfu-cascade-peers`).
    cascade_peer_dids: Vec<String>,
    /// Where the service sends its events.
    events: SfuEventSink,
    /// Serialises [`Self::publish_roster`]: a roster read before another
    /// join must not be published after that join's roster. Held across
    /// the rooms lock that takes the next revision.
    roster_order: tokio::sync::Mutex<()>,
    /// Milliseconds an answer or a resume waits, from the start of the call.
    /// Tests shorten it; production stays at [`SFU_LOOP_REPLY_TIMEOUT`].
    loop_reply_timeout_ms: AtomicU64,
}

/// Record one roster republish. The first reason for a room wins.
fn note_roster(changed: &mut Vec<(String, &'static str)>, room_id: String, reason: &'static str) {
    if changed.iter().any(|(id, _)| id == &room_id) {
        return;
    }
    changed.push((room_id, reason));
}

/// Send the roster of `snapshot` to `recipients` and to the agents that left
/// its instance.
fn emit_roster(
    events: &SfuEventSink,
    room_id: &RoomId,
    snapshot: RosterSnapshot,
    mut recipients: Vec<String>,
    reason: &'static str,
) {
    let roster = super::SfuRoomRoster {
        neighbourhood_url: room_id.neighbourhood_url.clone(),
        room_name: room_id.room_name.clone(),
        room_instance: snapshot.instance,
        revision: snapshot.revision,
        participants: snapshot.participants,
    };
    debug!(
        "SFU roster: {reason} room {room_id} revision {} sessions {}",
        roster.revision,
        roster.participants.len()
    );
    recipients.extend(snapshot.departed);
    recipients.sort();
    recipients.dedup();
    events(SfuEvent::Roster { roster, recipients });
}

impl SfuService {
    /// Build the gossip transport `config` asks for, then [`Self::start`].
    pub async fn launch(
        config: SfuServiceConfig,
        events: SfuEventSink,
    ) -> Result<Arc<Self>, String> {
        let gossip = config.gossip.build().await;
        Self::start(config.server, gossip, events).await
    }

    /// Start the SFU service. It sends its events to `events`.
    ///
    /// `gossip` is the cluster transport — a [`NoopGossip`] for
    /// single-node executors, a [`TcpGossip`] (or future
    /// `HolochainGossip` / etc.) for cascade-enabled deployments.
    /// On startup the service spawns an inbound loop that pumps
    /// incoming [`CascadeSignal`]s into the local
    /// [`CascadeManager`], so production discovery and
    /// announce-driven load updates happen entirely through the
    /// transport layer with no admin RPC needed.
    pub async fn start(
        config: SfuServerConfig,
        gossip: Arc<dyn CascadeGossip>,
        events: SfuEventSink,
    ) -> Result<Arc<Self>, String> {
        let preferred_node = config.preferred_node.clone();
        let cascade_peer_dids = config.cascade_peer_dids.clone();
        let server = SfuServer::start(config, events.clone())
            .await
            .map_err(|e| format!("Failed to start SFU server: {}", e))?;

        let reachability = server.reachability.clone();

        // Pre-create the CascadeManager so the service has a single
        // consistent view; cascade is effectively no-op when the
        // gossip is a NoopGossip (Send/Receive go nowhere).
        let cascade_manager = CascadeManager::new(
            gossip.local_did().to_string(),
            server.sockets.clone(),
            gossip.max_participants_per_node(),
        );

        let service = Arc::new(Self {
            server,
            rooms: Arc::new(RwLock::new(RoomManager::new())),
            cascade_manager: Arc::new(RwLock::new(cascade_manager)),
            gossip: Arc::clone(&gossip),
            local_quality_preferences: RwLock::new(HashMap::new()),
            reachability,
            preferred_node,
            cascade_peer_dids,
            events,
            roster_order: tokio::sync::Mutex::new(()),
            loop_reply_timeout_ms: AtomicU64::new(SFU_LOOP_REPLY_TIMEOUT.as_millis() as u64),
        });

        if let Some(rx) = gossip.take_inbound() {
            let svc = Arc::clone(&service);
            tokio::spawn(async move {
                svc.run_gossip_inbound(rx).await;
            });
        }

        // Pump the pipe-renegotiation bus → gossip.  Phase F
        // routes media negotiation across the cluster: when the SFU
        // event loop wants to add an outbound track to a pipe-bound
        // peer it publishes the offer to a dedicated topic and waits
        // for the answer to come back on its counterpart.  We bridge
        // both directions to the cascade gossip transport here so the
        // event loop doesn't need to know about CascadeGossip.
        {
            let svc = Arc::clone(&service);
            tokio::spawn(async move {
                svc.run_pipe_renegotiation_offer_bridge().await;
            });
        }
        {
            let svc = Arc::clone(&service);
            tokio::spawn(async move {
                svc.run_pipe_renegotiation_answer_bridge().await;
            });
        }

        // Cleanup: process dead peer notifications from the server event
        // loop and run periodic stale-node eviction.
        {
            let dead_peer_rx = service
                .server
                .dead_peer_rx
                .lock()
                .expect("dead_peer_rx mutex poisoned")
                .take();
            if let Some(rx) = dead_peer_rx {
                let svc = Arc::clone(&service);
                tokio::spawn(async move {
                    svc.run_cascade_cleanup(rx).await;
                });
            }
        }

        // Periodic heartbeat: re-announce all active rooms every 10s so
        // that cascade peers maintain a fresh view.  Without this,
        // rooms announced during startup get evicted by the 30s stale
        // timeout if no peers join within that window.
        {
            let svc = Arc::clone(&service);
            tokio::spawn(async move {
                svc.run_cascade_heartbeat().await;
            });
        }

        Ok(service)
    }

    /// Subscribe to the pipe bus's offers and translate
    /// each publish into a `CascadeSignal::PipeOffer` directed at the
    /// remote SFU.  Runs for the lifetime of the executor.
    async fn run_pipe_renegotiation_offer_bridge(self: Arc<Self>) {
        let mut rx = super::pipe_bus::subscribe_offers();
        loop {
            let payload = match rx.recv().await {
                Ok(m) => m,
                Err(tokio::sync::broadcast::error::RecvError::Closed) => break,
                Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
            };
            let signal = CascadeSignal::PipeOffer {
                from_did: self.gossip.local_did().to_string(),
                to_did: payload.remote_did.clone(),
                room_id: payload.room_id,
                sdp_offer: payload.sdp_offer,
                track_mapping: payload.track_mapping,
            };
            if let Err(e) = self
                .gossip
                .send(GossipTarget::PeerDid(payload.remote_did), signal)
                .await
            {
                debug!("SFU pipe-reneg offer bridge: gossip send failed: {}", e);
            }
        }
    }

    /// Subscribe to the pipe bus's answers and translate
    /// each publish into a `CascadeSignal::PipeAnswer` directed at the
    /// remote SFU.  Runs for the lifetime of the executor.
    async fn run_pipe_renegotiation_answer_bridge(self: Arc<Self>) {
        let mut rx = super::pipe_bus::subscribe_answers();
        loop {
            let payload = match rx.recv().await {
                Ok(m) => m,
                Err(tokio::sync::broadcast::error::RecvError::Closed) => break,
                Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
            };
            let signal = CascadeSignal::PipeAnswer {
                from_did: self.gossip.local_did().to_string(),
                to_did: payload.remote_did.clone(),
                room_id: payload.room_id,
                sdp_answer: payload.sdp_answer,
            };
            if let Err(e) = self
                .gossip
                .send(GossipTarget::PeerDid(payload.remote_did), signal)
                .await
            {
                debug!("SFU pipe-reneg answer bridge: gossip send failed: {}", e);
            }
        }
    }

    /// Pump inbound signals from the gossip transport into the
    /// CascadeManager.  Runs for the lifetime of the executor.
    async fn run_gossip_inbound(
        self: Arc<Self>,
        mut rx: tokio::sync::mpsc::Receiver<CascadeSignal>,
    ) {
        while let Some(signal) = rx.recv().await {
            // Outbound signals produced as a side-effect of processing
            // the inbound one — drained outside the cascade lock so we
            // don't deadlock against the gossip transport.
            let mut outbound: Vec<(GossipTarget, CascadeSignal)> = Vec::new();
            // Pipe-side SFU peers produced when we either initiate or
            // accept a pipe handshake; we hand each one off to the SFU
            // server's event loop via `SfuCommand::AddPeer` once the
            // cascade lock is released.
            let mut new_pipe_peers: Vec<SfuPeer> = Vec::new();
            // Pipes this node dials: (remote DID, pipe peer, offer).
            let mut dials: Vec<(String, SfuPeer, CascadeSignal)> = Vec::new();
            // Pipes whose remote answered our offer.  Once we know the
            // ParticipantId of the dialer-side pipe peer we route the
            // SDP answer into the SFU event loop the same way client
            // peers' answers flow (`SfuCommand::ApplyServerAnswer`).
            let mut pipe_answers: Vec<(ParticipantId, String)> = Vec::new();
            // Pipes to tear down because the remote sent a Leave.
            let mut pipes_to_drop: Vec<ParticipantId> = Vec::new();
            // Pipe-side renegotiation offers — when a remote SFU
            // resends a PipeOffer for an existing pipe (e.g. it added
            // outbound tracks for a freshly-joined peer), the event
            // loop applies the offer and publishes the answer back
            // through the pipe bus's answer bridge.
            // Tuple: (local pipe participant_id, sdp_offer_json,
            //         remote_did, room_id_str, track_mapping).
            let mut pipe_renegotiation_offers: Vec<(
                ParticipantId,
                String,
                String,
                String,
                Vec<TrackMapEntry>,
            )> = Vec::new();
            // Rooms whose remote sessions changed (a node announced
            // other sessions, left or went stale): their local roster
            // is republished once the cascade lock is released.
            let mut rosters_changed: Vec<(String, &'static str)> = Vec::new();
            // Quality preferences to set on pipe peers — collected from
            // QualityPreference gossip messages.
            let mut pipe_quality_prefs: Vec<(ParticipantId, String)> = Vec::new();

            // Resolve local-room state up front for the Announce branch
            // so we never hold the cascade lock + rooms lock at the same
            // time.  Cheap: a single HashMap read.
            let pre_has_room = if let CascadeSignal::Announce { ref room_id, .. } = signal {
                self.local_has_room(room_id).await
            } else {
                false
            };

            {
                let mut mgr = self.cascade_manager.write().await;
                match signal {
                    CascadeSignal::Announce {
                        did,
                        room_id,
                        participant_count,
                        capacity_hint,
                        sessions,
                    } => {
                        let remote_did = did.clone();
                        if mgr.handle_sfu_announce(
                            did,
                            room_id.clone(),
                            participant_count,
                            capacity_hint,
                            sessions,
                        ) {
                            note_roster(&mut rosters_changed, room_id.clone(), "announce");
                        }

                        // Evict nodes that stopped announcing (>30s stale).
                        // Cheap: one HashMap scan per Announce.
                        let evicted = mgr.evict_stale_nodes(Duration::from_secs(30));
                        for (evicted_room, evicted_did) in evicted {
                            note_roster(&mut rosters_changed, evicted_room.clone(), "timeout");
                            if let Some(pid) =
                                mgr.remove_node_from_room(&evicted_room, &evicted_did)
                            {
                                pipes_to_drop.push(pid);
                            }
                        }

                        // Auto-establish pipe if we have local participants
                        // in this room and don't yet have a pipe to the
                        // announcer.  Tie-break by DID order so only ONE
                        // side initiates: the lexically-higher DID is the
                        // dialer; the other waits for the offer.
                        if pre_has_room && mgr.should_dial(&room_id, &remote_did) {
                            let room = RoomId::parse(&room_id);
                            match mgr.establish_pipe(&remote_did, &room) {
                                Ok((pipe_peer, offer_signal)) => {
                                    info!(
                                        "SFU cascade: initiating pipe to {} for room {}",
                                        remote_did, room_id
                                    );
                                    dials.push((remote_did, pipe_peer, offer_signal));
                                }
                                Err(e) => {
                                    debug!(
                                        "SFU cascade: establish_pipe to {} skipped: {}",
                                        remote_did, e
                                    );
                                }
                            }
                        }
                    }
                    CascadeSignal::Leave { did, room_id } => {
                        // Targeted: remove only this (room, did) pair so
                        // other rooms the remote serves stay intact.  If
                        // we had a pipe SfuPeer for that pair, the
                        // returned ParticipantId tells the event loop
                        // which entry to drop.
                        note_roster(&mut rosters_changed, room_id.clone(), "leave");
                        if let Some(pid) = mgr.remove_node_from_room(&room_id, &did) {
                            pipes_to_drop.push(pid);
                        }
                    }
                    CascadeSignal::PipeOffer {
                        from_did,
                        to_did,
                        room_id,
                        sdp_offer,
                        track_mapping,
                    } => {
                        if to_did != mgr.local_did() {
                            debug!(
                                "SFU cascade: PipeOffer not addressed to us (to={}), ignoring",
                                to_did
                            );
                        } else if let Some(meta) = mgr.pipe_meta(&room_id, &from_did) {
                            // Renegotiation against an existing pipe —
                            // dispatch the offer into the event loop so
                            // it can apply it against the live pipe RTC
                            // and emit the answer via the pubsub bridge.
                            pipe_renegotiation_offers.push((
                                meta.participant_id.clone(),
                                sdp_offer,
                                from_did,
                                room_id,
                                track_mapping,
                            ));
                        } else {
                            match mgr.handle_pipe_offer(&from_did, &room_id, &sdp_offer) {
                                Ok((pipe_peer, answer_signal)) => {
                                    info!(
                                        "SFU cascade: pipe answer ready for {} (room {})",
                                        from_did, room_id
                                    );
                                    new_pipe_peers.push(pipe_peer);
                                    outbound.push((GossipTarget::PeerDid(from_did), answer_signal));
                                }
                                Err(e) => {
                                    warn!(
                                        "SFU cascade: handle_pipe_offer failed for {}: {}",
                                        from_did, e
                                    );
                                }
                            }
                        }
                    }
                    CascadeSignal::PipeAnswer {
                        from_did,
                        to_did,
                        room_id,
                        sdp_answer,
                    } => {
                        if to_did != mgr.local_did() {
                            debug!(
                                "SFU cascade: PipeAnswer not addressed to us (to={}), ignoring",
                                to_did
                            );
                        } else {
                            match mgr.handle_pipe_answer(&from_did, &room_id, &sdp_answer) {
                                Ok((pid, answer_json)) => {
                                    pipe_answers.push((pid, answer_json));
                                }
                                Err(e) => {
                                    warn!(
                                        "SFU cascade: handle_pipe_answer failed for {}: {}",
                                        from_did, e
                                    );
                                }
                            }
                        }
                    }
                    CascadeSignal::QualityPreference {
                        from_did,
                        room_id,
                        preference,
                    } => {
                        // A remote node's subscribers want this quality
                        // level for simulcast media we forward through
                        // the pipe.  Look up the pipe peer for that
                        // remote node and set its quality preference so
                        // should_forward_rid() selects the right layer.
                        if let Some(meta) = mgr.pipe_meta(&room_id, &from_did) {
                            let pid = meta.participant_id.clone();
                            info!(
                                "SFU cascade: quality preference '{}' from {} for room {} → pipe peer {}",
                                preference, from_did, room_id, pid
                            );
                            pipe_quality_prefs.push((pid, preference));
                        } else {
                            debug!(
                                "SFU cascade: QualityPreference from {} for room {} but no pipe found",
                                from_did, room_id
                            );
                        }
                    }
                }
            }

            // Dispatch the pipe-side SFU peers we just minted into the
            // event loop so its tick can drive the str0m state machine
            // forward (ICE, SDP, media).
            for peer in new_pipe_peers {
                if let Err(e) = self
                    .server
                    .command_tx
                    .send(SfuCommand::AddPeer(Box::new(peer)))
                    .await
                {
                    warn!("SFU cascade: failed to enqueue pipe peer: {}", e);
                }
            }
            for (remote_did, peer, offer) in dials {
                self.dial_pipe(remote_did, peer, offer).await;
            }
            // For dialer-side answer application — the pipe peer is
            // already in the event loop's peers map; the answer goes
            // through the same ApplyServerAnswer code path client peers
            // use.
            for (pid, sdp_answer_json) in pipe_answers {
                if let Err(e) = self
                    .server
                    .command_tx
                    .send(SfuCommand::ApplyServerAnswer {
                        participant_id: pid,
                        offer_id: None,
                        sdp_answer_json,
                        reply: None,
                    })
                    .await
                {
                    warn!("SFU cascade: failed to enqueue pipe answer: {}", e);
                }
            }
            for pid in pipes_to_drop {
                if let Err(e) = self
                    .server
                    .command_tx
                    .send(SfuCommand::RemovePeer(pid))
                    .await
                {
                    warn!("SFU cascade: failed to enqueue pipe removal: {}", e);
                }
            }
            for (participant_id, sdp_offer_json, remote_did, room_id, track_mapping) in
                pipe_renegotiation_offers
            {
                if let Err(e) = self
                    .server
                    .command_tx
                    .send(SfuCommand::ApplyPipeRenegotiationOffer {
                        participant_id,
                        sdp_offer_json,
                        remote_did,
                        room_id,
                        track_mapping,
                    })
                    .await
                {
                    warn!(
                        "SFU cascade: failed to enqueue pipe renegotiation offer: {}",
                        e
                    );
                }
            }

            // Apply quality preferences received from remote cascade
            // nodes — each one sets the pipe peer's preference so
            // should_forward_rid() selects the correct simulcast layer.
            for (pid, preference) in pipe_quality_prefs {
                if let Err(e) = self
                    .server
                    .command_tx
                    .send(SfuCommand::SetQualityPreference {
                        participant_id: pid,
                        preference,
                    })
                    .await
                {
                    warn!(
                        "SFU cascade: failed to enqueue pipe quality preference: {}",
                        e
                    );
                }
            }

            rosters_changed.sort_by(|a, b| a.0.cmp(&b.0));
            for (room_key, reason) in rosters_changed {
                self.republish_roster(&room_key, reason).await;
            }

            for (target, signal) in outbound {
                if let Err(e) = self.gossip.send(target, signal).await {
                    debug!("SFU cascade: gossip send failed: {}", e);
                }
            }
        }
    }

    /// Re-announces every local room every 10 s so cascade peers keep a
    /// fresh view.
    async fn run_cascade_heartbeat(self: Arc<Self>) {
        let mut interval = tokio::time::interval(Duration::from_secs(10));
        interval.tick().await; // skip immediate first tick
        loop {
            interval.tick().await;
            let room_ids: Vec<RoomId> = {
                let rooms = self.rooms.read().await;
                rooms.list_rooms().iter().map(|r| r.id.clone()).collect()
            };
            for room_id in room_ids {
                self.announce_room(&room_id).await;
            }
        }
    }

    /// Cleanup loop: two duties.
    ///
    /// 1. **Dead peers** — the server event loop drops peers whose
    ///    `Rtc::is_alive()` turned false and reports them here. A client's
    ///    room slot is freed as a leave would free it; a pipe's `PipeMeta`
    ///    entry is removed so `cascade_established_pipes` reflects reality.
    ///
    /// 2. **Periodic stale-node sweep** — every 5 seconds, run
    ///    `evict_stale_nodes(30s)` regardless of whether an Announce
    ///    arrived.  Without this, a crashed node that stops announcing
    ///    never gets evicted because the sweep only ran inside the
    ///    Announce handler.
    async fn run_cascade_cleanup(
        self: Arc<Self>,
        mut dead_peer_rx: tokio::sync::mpsc::UnboundedReceiver<super::server::DeadPeer>,
    ) {
        let mut sweep_interval = tokio::time::interval(Duration::from_secs(5));
        // The first tick fires immediately; skip it so the sweep starts
        // 5 seconds after boot (everything is healthy at startup).
        sweep_interval.tick().await;

        loop {
            tokio::select! {
                dead = dead_peer_rx.recv() => {
                    let Some(dead) = dead else { return; };
                    if dead.is_pipe {
                        info!(
                            "SFU cascade cleanup: pipe peer {} (room {} ↔ {}) died ({}); removing",
                            dead.participant_id, dead.room_id, dead.agent_did, dead.reason
                        );
                        let room_key = dead.room_id.to_string();
                        // An ended offer counts a failure before the next dial,
                        // and so does an ICE drop on the end that dials. The
                        // first consecutive one still dials at once. A
                        // timeout only removes the entry. A connected stretch
                        // that reached the healthy interval, recorded when
                        // ICE went Disconnected, starts that count again.
                        // The guard ends before the roster publish. That
                        // publish reads `cascade_manager` on this same task,
                        // and a tokio `RwLock` does not reenter.
                        {
                            let mut mgr = self.cascade_manager.write().await;
                            mgr.apply_pipe_death(
                                &dead.participant_id,
                                &room_key,
                                &dead.agent_did,
                                dead.reason,
                                Instant::now(),
                                dead.healthy_stretch,
                            );
                        }
                        self.republish_roster(&room_key, "drop").await;
                    } else {
                        self.remove_dead_participant(dead).await;
                    }
                }
                _ = sweep_interval.tick() => {
                    self.reap_empty_rooms().await;
                    let mut pipes_to_drop: Vec<ParticipantId> = Vec::new();
                    let mut rosters_changed: Vec<(String, &'static str)> = Vec::new();
                    {
                        let mut mgr = self.cascade_manager.write().await;
                        mgr.prune_redials(Instant::now());
                        let evicted = mgr.evict_stale_nodes(Duration::from_secs(30));
                        for (room_id, did) in evicted {
                            info!(
                                "SFU cascade sweep: evicting stale node {} from room {}",
                                did, room_id
                            );
                            note_roster(&mut rosters_changed, room_id.clone(), "timeout");
                            if let Some(pid) = mgr.remove_node_from_room(&room_id, &did) {
                                pipes_to_drop.push(pid);
                            }
                        }
                    }
                    for pid in pipes_to_drop {
                        let _ = self
                            .server
                            .command_tx
                            .send(SfuCommand::RemovePeer(pid))
                            .await;
                    }
                    rosters_changed.sort_by(|a, b| a.0.cmp(&b.0));
                    for (room_key, reason) in rosters_changed {
                        self.republish_roster(&room_key, reason).await;
                    }

                    // ── Rebalance check ──
                    // Walk local rooms, ask the cascade manager if any
                    // room exceeds the 90% threshold with a viable
                    // target node.  suggest_rebalance() enforces its
                    // own 30-second per-room cooldown, so running this
                    // on every 5s tick adds no extra migration chatter.
                    let migrate_events = {
                        // Acquire cascade_manager before rooms — matches
                        // the lock order in call_join to prevent deadlock.
                        let mut mgr = self.cascade_manager.write().await;
                        let rooms = self.rooms.read().await;
                        let mut events: Vec<SfuMigrateEvent> = Vec::new();
                        for room in rooms.list_rooms() {
                            let local_count = room.participant_count() as u32;
                            let Some(room_id_str) = room.id.cascade_key() else {
                                continue;
                            };
                            if let Some(target_did) =
                                mgr.suggest_rebalance(&room_id_str, local_count)
                            {
                                // Pick the most-recently-joined participant
                                // that can reach another node — least
                                // disruption to established sessions. A
                                // client that reaches only this node is
                                // never asked to move.
                                if let Some(victim) = room
                                    .participants
                                    .values()
                                    .filter(|p| p.accepts_redirect)
                                    .max_by_key(|p| p.joined_at)
                                {
                                    events.push(SfuMigrateEvent {
                                        target_did: victim.agent_did.clone(),
                                        neighbourhood_url: room.id.neighbourhood_url.clone(),
                                        room_name: room.id.room_name.clone(),
                                        participant_id: victim.id.to_string(),
                                        room_instance: room.public_instance.clone(),
                                        migrate_to_did: target_did,
                                    });
                                    mgr.record_rebalance(&room_id_str);
                                }
                            }
                        }
                        events
                    };
                    // Publish outside the lock
                    if !migrate_events.is_empty() {
                        for evt in migrate_events {
                            info!(
                                "SFU rebalance: migrating {} from {}:{} → {}",
                                evt.target_did,
                                evt.neighbourhood_url,
                                evt.room_name,
                                evt.migrate_to_did
                            );
                            (self.events)(SfuEvent::Migrate(evt));
                        }
                    }
                }
            }
        }
    }

    /// Returns true if this node has at least one participant in `room_id`.
    /// Used by the cascade auto-establish logic so we only build pipes for
    /// rooms we're actively serving.
    async fn local_has_room(&self, room_id_str: &str) -> bool {
        let room_id = RoomId::parse(room_id_str);
        let rooms = self.rooms.read().await;
        rooms.get_room(&room_id).is_some()
    }

    /// Republishes the roster of a room this node serves after its
    /// remote sessions changed (a cascade node announced other
    /// sessions, left, died or went stale). A room this node does not
    /// serve has no local listeners, so nothing is sent.
    async fn republish_roster(&self, room_key: &str, reason: &'static str) {
        if self.local_has_room(room_key).await {
            self.publish_roster(&RoomId::parse(room_key), None, reason)
                .await;
        }
    }

    /// Dial the pipes to nodes that announced `room_id` before this node
    /// had the room. Without this, the dialer waits for the next Announce
    /// of the remote node, which is the 10 s heartbeat (t21, nightly 13973).
    async fn dial_known_nodes(&self, room_id: &RoomId) {
        if room_id.cascade_key().is_none() {
            return;
        }
        let dials = self.cascade_manager.write().await.dial_known_nodes(room_id);
        for (remote_did, peer, offer) in dials {
            info!(
                "SFU cascade: initiating pipe to {} for room {} on local join",
                remote_did, room_id
            );
            self.dial_pipe(remote_did, peer, offer).await;
        }
    }

    /// Start a pipe this node dials: hand the pipe peer to the event loop,
    /// then send the offer to `remote_did`. Both dial paths (an Announce
    /// and [`Self::dial_known_nodes`]) go through here.
    async fn dial_pipe(&self, remote_did: String, peer: SfuPeer, offer: CascadeSignal) {
        if let Err(e) = self
            .server
            .command_tx
            .send(SfuCommand::AddPeer(Box::new(peer)))
            .await
        {
            warn!("SFU cascade: failed to enqueue pipe peer: {}", e);
            return;
        }
        if let Err(e) = self
            .gossip
            .send(GossipTarget::PeerDid(remote_did), offer)
            .await
        {
            warn!("SFU cascade: pipe offer send failed: {}", e);
        }
    }

    /// Broadcast our local room-state update.  Called from the
    /// participant add/remove path and the heartbeat; pushes an Announce
    /// through the gossip transport so peers can keep cross-node counts
    /// fresh and list this node's sessions in their rosters.
    async fn announce_room(&self, room_id: &RoomId) {
        let Some(key) = room_id.cascade_key() else {
            return;
        };
        let sessions = self.local_sessions(room_id).await;
        let capacity_hint = self.gossip.max_participants_per_node();
        let signal = CascadeSignal::Announce {
            did: self.gossip.local_did().to_string(),
            room_id: key,
            participant_count: sessions.len() as u32,
            capacity_hint,
            sessions,
        };
        if let Err(e) = self.gossip.send(GossipTarget::Broadcast, signal).await {
            warn!("SFU announce_room failed: {}", e);
        }
    }

    /// The sessions this node serves in `room_id`.
    async fn local_sessions(&self, room_id: &RoomId) -> Vec<super::SfuRosterParticipant> {
        self.rooms
            .read()
            .await
            .get_room(room_id)
            .map(SfuRoom::sessions)
            .unwrap_or_default()
    }

    /// `capacity` when a room may hold that many sessions: 1 to
    /// [`MAX_ROOM_CAPACITY`]. The executor sends it from the call policy.
    fn checked_capacity(capacity: usize) -> Result<usize, String> {
        if (1..=MAX_ROOM_CAPACITY).contains(&capacity) {
            Ok(capacity)
        } else {
            Err(format!(
                "A room holds 1 to {} sessions, not {}",
                MAX_ROOM_CAPACITY, capacity
            ))
        }
    }

    /// Tell everyone in `room_id` who is in it now: this node's sessions
    /// and, in a cascade, the sessions other nodes announced for the room
    /// (ids qualified by node, `P3@did:key:...`). Called after every join
    /// and every departure, and when a cascade node's sessions change, so
    /// clients follow membership without inferring it from media.
    ///
    /// The roster of a departure is of the instance that was left (`left`),
    /// also when that room closed and another one has its name now; it lists
    /// only the current sessions of that instance. Every roster also reaches
    /// the agents that left its instance since the last one, so the roster
    /// that first leaves a session out always names its agent.
    ///
    /// `reason` is the one word on the roster log line (`join`, `leave`,
    /// `drop`, `timeout`, `announce`, `resume`, `stop`).
    async fn publish_roster(&self, room_id: &RoomId, left: Option<&str>, reason: &'static str) {
        let _order = self.roster_order.lock().await;
        // No room: nobody is in it to tell.
        let Some(snapshot) = self.roster_snapshot(room_id, left).await else {
            return;
        };
        let recipients = snapshot.local.iter().map(|p| p.agent_did.clone()).collect();
        emit_roster(&self.events, room_id, snapshot, recipients, reason);
    }

    /// Hold every roster publication back until the guard is dropped.
    #[cfg(test)]
    pub(crate) async fn hold_rosters(&self) -> tokio::sync::MutexGuard<'_, ()> {
        self.roster_order.lock().await
    }

    fn loop_reply_timeout(&self) -> Duration {
        Duration::from_millis(self.loop_reply_timeout_ms.load(Ordering::Relaxed))
    }

    /// Hand `command` to the event loop and wait for `rx`, under `timeout`.
    /// The caller starts that budget before it waits on the rooms lock, and
    /// passes what is left.
    async fn enqueue_and_wait<T>(
        &self,
        timeout: Duration,
        command: SfuCommand,
        rx: tokio::sync::oneshot::Receiver<T>,
    ) -> Result<T, SfuError> {
        let send = self.server.command_tx.send(command);
        send_and_await(timeout, send, rx).await
    }

    #[cfg(test)]
    fn set_loop_reply_timeout(&self, timeout: Duration) {
        self.loop_reply_timeout_ms
            .store(timeout.as_millis() as u64, Ordering::Relaxed);
    }

    /// The roster of the instance `left`, or of the open room `room_id`;
    /// `None` when neither names one. Caller holds `roster_order`, so the
    /// revision and what is published with it are one publish. Cascade is
    /// taken first, then rooms: a join takes them in that order too.
    async fn roster_snapshot(
        &self,
        room_id: &RoomId,
        left: Option<&str>,
    ) -> Option<RosterSnapshot> {
        let cascade = self.cascade_manager.read().await;
        let mut rooms = self.rooms.write().await;
        let open = rooms.get_room(room_id).map(|room| &room.public_instance);
        let instance = left.map(str::to_string).or_else(|| open.cloned())?;
        Some(Self::snapshot_of(&mut rooms, &cascade, room_id, instance))
    }

    /// One snapshot of `instance`: the two reads used to be separate, so a
    /// session could join between them and the published list matched
    /// neither moment.
    fn snapshot_of(
        rooms: &mut RoomManager,
        cascade: &CascadeManager,
        room_id: &RoomId,
        instance: String,
    ) -> RosterSnapshot {
        let room = rooms
            .get_room(room_id)
            .filter(|room| room.public_instance == instance);
        let local = room.map(SfuRoom::sessions).unwrap_or_default();
        let mut participants = local.clone();
        if let Some(key) = room.and(room_id.cascade_key()) {
            participants.extend(cascade.remote_sessions(&key));
        }
        participants.sort();
        RosterSnapshot {
            departed: rooms.take_departed(room_id, &instance),
            revision: rooms.next_roster_revision(),
            instance,
            local,
            participants,
        }
    }

    /// The snapshot of the room's instance when `pid` is still `agent_did`'s,
    /// as [`Self::roster_snapshot`] takes it. `None` when the session is
    /// gone, so a resume does not publish a roster for it.
    async fn roster_if_own(
        &self,
        room_id: &RoomId,
        pid: &ParticipantId,
        agent_did: &str,
    ) -> Option<RosterSnapshot> {
        let cascade = self.cascade_manager.read().await;
        let mut rooms = self.rooms.write().await;
        let room = rooms.get_room(room_id)?;
        match room.session_access(&pid.to_string(), agent_did) {
            SessionAccess::Own(_) => {}
            SessionAccess::Absent | SessionAccess::OtherAgent => return None,
        }
        let instance = room.public_instance.clone();
        Some(Self::snapshot_of(&mut rooms, &cascade, room_id, instance))
    }

    /// This node's addresses, reachability, media loop counters and cascade
    /// settings.
    pub fn node_status(&self) -> SfuNodeStatus {
        let counters = &self.server.counters;
        SfuNodeStatus {
            node_did: self.gossip.local_did().to_string(),
            reachability: self.reachability.label().to_string(),
            is_public: self.reachability.is_public(),
            detail: self.reachability.to_string(),
            bind_address: self.server.local_addr.to_string(),
            advertised_address: self.server.advertised.map(|a| a.addr.to_string()),
            loop_iterations: counters.loop_iterations.load(Ordering::Relaxed),
            datagrams_sent: counters.datagrams_sent.load(Ordering::Relaxed),
            cascade_peers: self.cascade_peer_dids.clone(),
            preferred_node: self.preferred_node.clone(),
            max_participants_per_node: self.gossip.max_participants_per_node(),
        }
    }

    // ---- Room management ----

    /// Whether `room_id` may be opened: refused once the node holds its
    /// maximum of rooms, or the neighbourhood its maximum of room names. A
    /// further room of a name that is open takes no new name, so joins at the
    /// same moment are not refused for each other.
    fn check_new_room(rooms: &RoomManager, room_id: &RoomId) -> Result<(), String> {
        let all = rooms.list_rooms();
        if all.len() >= MAX_ROOMS_PER_NODE {
            return Err(format!(
                "This node already holds {} rooms",
                MAX_ROOMS_PER_NODE
            ));
        }
        let names: HashSet<&str> = all
            .iter()
            .filter(|r| r.id.neighbourhood_url == room_id.neighbourhood_url)
            .map(|r| r.id.room_name.as_str())
            .collect();
        if names.len() >= MAX_ROOMS_PER_NEIGHBOURHOOD && !names.contains(room_id.room_name.as_str())
        {
            return Err(format!(
                "This neighbourhood already has {} rooms on this node",
                MAX_ROOMS_PER_NEIGHBOURHOOD
            ));
        }
        Ok(())
    }

    /// Close rooms that have stayed empty for [`EMPTY_ROOM_TTL`].
    async fn reap_empty_rooms(&self) {
        let now_ms = std::time::SystemTime::now()
            .duration_since(std::time::SystemTime::UNIX_EPOCH)
            .unwrap_or_default()
            .as_millis() as u64;
        let ttl_ms = EMPTY_ROOM_TTL.as_millis() as u64;
        let mut rooms = self.rooms.write().await;
        let stale: Vec<RoomId> = rooms
            .list_rooms()
            .iter()
            .filter(|r| r.is_empty() && now_ms.saturating_sub(r.created_at) >= ttl_ms)
            .map(|r| r.id.clone())
            .collect();
        for id in stale {
            info!("SFU: closing room {}, empty for {:?}", id, EMPTY_ROOM_TTL);
            rooms.destroy_room(&id).ok();
        }
    }

    /// Open the first room of a name, or get it when it is open. A room this
    /// creates holds at most `capacity` sessions. The first join without a key
    /// takes it.
    pub async fn start_room(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        capacity: usize,
    ) -> Result<SfuRoomInfo, String> {
        let room_id = RoomId::new(neighbourhood_url, room_name);
        let max = Self::checked_capacity(capacity)?;
        let mut rooms = self.rooms.write().await;
        if rooms.get_room(&room_id).is_none() {
            Self::check_new_room(&rooms, &room_id)?;
        }

        rooms
            .create_room(room_id.clone(), Some(max))
            .map_err(|e| e.to_string())?;

        let info = self.room_to_info(rooms.get_room(&room_id).unwrap());
        // Drop the write lock before awaiting the async announce.
        drop(rooms);
        // Broadcast the new room so cascade peers learn our capacity
        // BEFORE any clients join.  Without this, pick_redirect_node
        // sees an empty known_nodes map and accepts all joins locally.
        self.announce_room(&room_id).await;
        self.dial_known_nodes(&room_id).await;
        Ok(info)
    }

    /// Stop every room of a name, disconnecting all participants. Each agent
    /// of an ended session gets the roster of its room without it. Returns the
    /// participant ids of the sessions this ended.
    ///
    /// Cancel safe like [`Self::call_join`]: once the rooms have let the
    /// sessions go, their peers are removed and their departures published.
    pub async fn stop_room(
        self: &Arc<Self>,
        neighbourhood_url: &str,
        room_name: &str,
    ) -> Result<Vec<String>, String> {
        let this = self.clone();
        let (url, room) = (neighbourhood_url.to_string(), room_name.to_string());
        tokio::spawn(async move { this.stop_rooms(&url, &room).await })
            .await
            .map_err(|e| format!("SFU stop failed: {}", e))?
    }

    async fn stop_rooms(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
    ) -> Result<Vec<String>, String> {
        let mut rooms = self.rooms.write().await;
        let ids: Vec<RoomId> = rooms
            .instances(neighbourhood_url, room_name)
            .map(|room| room.id.clone())
            .collect();
        if ids.is_empty() {
            return Err(RoomError::NotFound.to_string());
        }

        let mut ended = Vec::new();
        let mut departures = Vec::new();
        for id in ids {
            let stopped = rooms.stop(&id).map_err(|e| e.to_string())?;
            // Send remove commands for all participants
            for pid in stopped.sessions {
                ended.push(pid.to_string());
                let _ = self
                    .server
                    .command_tx
                    .send(SfuCommand::RemovePeer(pid))
                    .await;
            }
            departures.push((id, stopped.instance));
        }
        // A publish takes the rooms.
        drop(rooms);

        for (id, instance) in departures {
            self.publish_roster(&id, Some(&instance), "stop").await;
        }

        Ok(ended)
    }

    /// Whether a room holds the session `participant_id`. A join whose
    /// session ended before its reply settled (a stop, a leave, a
    /// replacement) has none.
    pub(crate) async fn has_session(&self, participant_id: &str) -> bool {
        self.rooms.read().await.has_session(participant_id)
    }

    /// List all active rooms.
    pub async fn list_rooms(&self) -> Vec<SfuRoomInfo> {
        let rooms = self.rooms.read().await;
        rooms
            .list_rooms()
            .iter()
            .map(|r| self.room_to_info(r))
            .collect()
    }

    // ---- Call join/leave ----

    /// Join a call.  Membership checking happens in the WS handler
    /// layer (sfu_ws.rs) via `get_neighbourhood_owners` — this method
    /// trusts that the caller already passed the gate.
    ///
    /// `accept_redirect`: the caller can reach other cascade nodes (a test
    /// harness, a gateway), so a busy room may send it elsewhere. An SDK
    /// client reaches only its own executor and never sets it: it is served
    /// here or refused with `RoomFull`.
    ///
    /// One session per device: `device_id` names the device the caller joins
    /// from. A session of the same DID from the same device (another browser
    /// tab) is replaced — the newest join wins: its peer is dropped and it is
    /// told so (`sfu-session-replaced`). A session from another device stays,
    /// as another participant. A reconnecting client joins from its own
    /// device with its `session_key`, so it replaces its dead session rather
    /// than being refused. A join whose key a join with another key replaced
    /// on this device (an older tab that missed its notice) is refused with
    /// [`SfuError::Replaced`]: it must stop, not take the call back.
    ///
    /// Cancel safe: the join runs to its end in a task of its own, so a
    /// caller that stops waiting (`request.cancel`, a closed socket) never
    /// leaves the room holding a session whose peer the media loop never
    /// got, or a replaced session that was never removed or told.
    ///
    /// `authorised` tells whether the caller's session still holds. The
    /// task asks once more when it holds the room, before changing it, with
    /// the id of the session the join makes: a join whose token was revoked
    /// (or expired) meanwhile ends with [`SfuError::Unauthorized`] and
    /// changes nothing. A caller that only stopped waiting still holds, so
    /// its join completes. The hub names the join's session when it is
    /// asked, so it knows the session before anything can replace it.
    ///
    /// The room key: a join with a key goes to the room of this name that
    /// the key opens, and opens a room with that key when none does. A join
    /// without a key opens a room of its own, so two members who join at the
    /// same moment are both served ([`RoomManager::join_target`]). Every
    /// join that is served gets its room's key back.
    pub async fn call_join(
        self: &Arc<Self>,
        join: SfuJoin,
        authorised: SfuSessionGate,
    ) -> Result<SfuJoined, SfuError> {
        let this = self.clone();
        tokio::spawn(async move { this.join_call(&join, authorised.as_ref()).await })
            .await
            .map_err(|e| SfuError::Failed(format!("SFU join failed: {}", e)))?
    }

    async fn join_call(
        &self,
        join: &SfuJoin,
        authorised: &(dyn Fn(&str) -> bool + Send + Sync),
    ) -> Result<SfuJoined, SfuError> {
        let SfuJoin {
            room:
                super::contract::SfuRoomRef {
                    neighbourhood_url,
                    room_name,
                },
            agent_did,
            device_id,
            session_key,
            sdp_offer: sdp_offer_json,
            accept_redirect,
            capacity,
            // The hub checked the statement before the join came here.
            proof: _,
            room_key,
        } = join;
        let (neighbourhood_url, room_name, agent_did, device_id, session_key, sdp_offer_json) = (
            neighbourhood_url.as_str(),
            room_name.as_str(),
            agent_did.as_str(),
            device_id.as_str(),
            session_key.as_str(),
            sdp_offer_json.as_str(),
        );
        let accept_redirect = *accept_redirect;
        let max_per_room = Self::checked_capacity(*capacity)?;
        for (name, value) in [("deviceId", device_id), ("sessionKey", session_key)] {
            if value.is_empty() || value.chars().count() > MAX_DEVICE_ID_LEN {
                return Err(SfuError::Failed(format!(
                    "{} must be 1 to {} characters",
                    name, MAX_DEVICE_ID_LEN
                )));
            }
        }
        // The room a keyless join takes when it is free, and the one the
        // cascade pipes.
        let primary = RoomId::new(neighbourhood_url, room_name);
        let pid = ParticipantId::next();

        // Cascade redirect check — read-only lock, no room creation yet.
        // Room creation defers until after SDP parsing succeeds so a
        // malformed offer never leaves an empty room.
        let preferred = if accept_redirect {
            self.preferred_node.clone()
        } else {
            None
        };
        // A cascade's per-node capacity decides only where a redirectable
        // joiner goes, never whether a room is full.
        if accept_redirect {
            let mgr = self.cascade_manager.read().await;
            let rooms = self.rooms.read().await;
            let local_count = rooms
                .get_room(&primary)
                .map(|r| r.participant_count() as u32)
                .unwrap_or(0);
            if let Some(node) =
                mgr.pick_redirect_node(&primary.to_string(), local_count, preferred.as_deref())
            {
                return Ok(SfuJoined {
                    session: CallSessionInfo {
                        room_name: room_name.to_string(),
                        neighbourhood_url: neighbourhood_url.to_string(),
                        participant_id: String::new(),
                        sdp_answer: String::new(),
                        redirect_to: Some(node.did.clone()),
                        stream_mapping: Vec::new(),
                        room: None,
                        // Not in a room of this node.
                        room_instance: String::new(),
                    },
                    room_key: None,
                });
            }
        }

        // Parse SDP offer and create Rtc instance — do this BEFORE
        // creating the room or registering the participant so failures
        // never leave stale state.
        let offer: SdpOffer = serde_json::from_str(sdp_offer_json)
            .map_err(|e| format!("Invalid SDP offer: {}", e))?;

        let (rtc, sdp_answer) = SfuServer::create_rtc_for_offer(
            offer,
            &self.server.sockets.host_addrs(),
            self.server
                .advertised
                .map(|a| (a.addr, self.server.sockets.primary())),
        )?;

        // SDP and RTC succeeded — create the room if needed, register the
        // participant and hand its peer to the event loop in a single
        // write-lock scope. The capacity and cap checks hold against
        // concurrent joins, and the event loop gets each room change in the
        // order the room made it: a session's peer is always added before
        // the removal of a later replacement, so the media loop holds the
        // sessions the room holds.
        let (room_id, replaced, key, instance) = {
            let mut rooms = self.rooms.write().await;
            // The caller may have lost its token while the join waited (the
            // join outlives its request). Asked under the lock, so a
            // revocation that came before the room changes stops the join.
            if !authorised(&pid.to_string()) {
                return Err(SfuError::caller_revoked());
            }
            // Chosen under the same lock that opens the room: of two joins
            // without a key, the second sees the first one's session.
            let room_id = rooms.join_target(neighbourhood_url, room_name, room_key.as_ref());
            let created = rooms.get_room(&room_id).is_none();
            if created {
                Self::check_new_room(&rooms, &room_id)?;
            }
            let other_calls = rooms
                .list_rooms()
                .iter()
                .filter(|r| r.has_did(agent_did))
                .map(|r| (&r.id.neighbourhood_url, &r.id.room_name))
                .filter(|call| *call != (&room_id.neighbourhood_url, &room_id.room_name))
                .collect::<HashSet<_>>()
                .len();
            if other_calls >= MAX_CALLS_PER_DID {
                return Err(SfuError::Failed(format!(
                    "Already in {} calls on this node",
                    MAX_CALLS_PER_DID
                )));
            }
            rooms
                .create_room(room_id.clone(), Some(max_per_room))
                .map_err(|e| e.to_string())?;
            let takes_empty = rooms.get_room(&room_id).is_some_and(SfuRoom::is_empty);
            // The instances of the name, to name the one a replaced session
            // left: it may close.
            let instances: HashMap<RoomId, String> = rooms
                .instances(neighbourhood_url, room_name)
                .map(|room| (room.id.clone(), room.public_instance.clone()))
                .collect();
            // Each replaced session, the room it left and who is still there.
            let admitted =
                rooms.add_session(&room_id, pid.clone(), agent_did, device_id, session_key);
            if admitted.is_err() && created {
                // A refused join leaves no room behind: it would hold a slot.
                let _ = rooms.destroy_room(&room_id);
            }
            let replaced: Vec<(RoomId, ParticipantId, u32, String)> = admitted?
                .into_iter()
                .map(|(left, old)| {
                    let count = rooms
                        .get_room(&left)
                        .map_or(0, |room| room.participant_count() as u32);
                    let instance = instances[&left].clone();
                    (left, old, count, instance)
                })
                .collect();
            let instance = rooms
                .get_room(&room_id)
                .map(|room| room.public_instance.clone())
                .expect("the room that admitted the session");
            if accept_redirect {
                if let Some(room) = rooms.get_room_mut(&room_id) {
                    room.mark_redirectable(&pid);
                }
            }

            // The replaced sessions are out of their rooms: drop their peers.
            for (_, old, _, _) in &replaced {
                let _ = self
                    .server
                    .command_tx
                    .send(SfuCommand::RemovePeer(old.clone()))
                    .await;
            }
            // Told under the lock that took each session out of its room,
            // so whoever finds a session gone has had the notice: the sink
            // takes no lock of the service and does not wait. Told before
            // the new peer is queued: a failed AddPeer leaves the replaced
            // sessions out of their rooms all the same.
            for (_, old, _, _) in &replaced {
                (self.events)(SfuEvent::SessionReplaced(super::SfuSessionReplaced {
                    target_did: agent_did.to_string(),
                    neighbourhood_url: neighbourhood_url.to_string(),
                    room_name: room_name.to_string(),
                    participant_id: old.to_string(),
                }));
            }
            let mut peer = SfuPeer::new(
                pid.clone(),
                room_id.clone(),
                agent_did.to_string(),
                rtc,
                false,
            );
            peer.room_instance = Some(instance.clone());
            if let Err(e) = self
                .server
                .command_tx
                .send(SfuCommand::AddPeer(Box::new(peer)))
                .await
            {
                // AddPeer failed — roll back the participant, and the room
                // only if this join created it and it is empty again. A room
                // `start_room` opened stays.
                if let Some(room) = rooms.get_room_mut(&room_id) {
                    room.remove_participant(&pid);
                    if created && room.participant_count() == 0 {
                        let _ = rooms.destroy_room(&room_id);
                    }
                }
                return Err(SfuError::Failed(format!(
                    "Failed to add peer to SFU: {}",
                    e
                )));
            }
            // The join that takes an empty room gives it its key, once the
            // room admitted it and the peer is queued: a failed join leaves
            // the key as it was.
            if let (true, Some(given), Some(room)) =
                (takes_empty, &room_key, rooms.get_room_mut(&room_id))
            {
                room.key = given.clone();
            }
            let key = rooms.get_room(&room_id).map(|room| room.key.clone());
            (room_id, replaced, key, instance)
        };

        // Settle the room each replaced session left.
        for (left, old, count, left_instance) in &replaced {
            info!(
                "SFU: {} joined {} again from the same device; replaced {} with {}",
                agent_did, room_id, old, pid
            );
            if *left == room_id {
                self.forget_quality_preference(&room_id, old).await;
            } else {
                self.after_participant_left(left, left_instance, old, *count, "leave")
                    .await;
            }
        }

        // Build stream mapping from existing participants in the room.
        let stream_mapping: Vec<String> = {
            let rooms = self.rooms.read().await;
            rooms
                .get_room(&room_id)
                .map(|room| {
                    room.participants
                        .values()
                        .filter(|p| p.id != pid)
                        .map(|p| format!("{}:{}", p.id, p.agent_did))
                        .collect()
                })
                .unwrap_or_default()
        };

        self.announce_room(&room_id).await;
        self.dial_known_nodes(&room_id).await;
        self.publish_roster(&room_id, None, "join").await;

        Ok(SfuJoined {
            session: CallSessionInfo {
                room_name: room_name.to_string(),
                neighbourhood_url: neighbourhood_url.to_string(),
                participant_id: pid.to_string(),
                sdp_answer,
                redirect_to: None,
                stream_mapping,
                room: None,
                room_instance: instance,
            },
            room_key: key,
        })
    }

    /// Leave the call session `participant_id`. `false` when it is not in
    /// the call (any more) or is not `agent_did`'s: a leave never ends
    /// another session, not even another of the same agent.
    ///
    /// Cancel safe like [`Self::call_join`]: once the room has let the
    /// session go, its peer is removed and its departure published.
    pub async fn call_leave(
        self: &Arc<Self>,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
    ) -> Result<bool, String> {
        let this = self.clone();
        let (url, room, did, participant) = (
            neighbourhood_url.to_string(),
            room_name.to_string(),
            agent_did.to_string(),
            participant_id.to_string(),
        );
        tokio::spawn(async move { this.leave_call(&url, &room, &did, &participant).await })
            .await
            .map_err(|e| format!("SFU leave failed: {}", e))?
    }

    async fn leave_call(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
    ) -> Result<bool, String> {
        let (room_id, pid, local_count, instance) = {
            let mut rooms = self.rooms.write().await;
            // Already gone — the server dropped the connection first, the
            // room ended with it, or a later join replaced it: there is
            // nothing to leave.
            let Some((room_id, pid)) = rooms
                .room_of_session(neighbourhood_url, room_name, participant_id)
                .and_then(|room| {
                    let pid = room.session_of(participant_id, agent_did)?;
                    Some((room.id.clone(), pid))
                })
            else {
                return Ok(false);
            };
            let (local_count, instance) = Self::remove_from_room(&mut rooms, &room_id, &pid);
            (room_id, pid, local_count, instance)
        };

        // Notify event loop
        let _ = self
            .server
            .command_tx
            .send(SfuCommand::RemovePeer(pid.clone()))
            .await;

        self.after_participant_left(&room_id, &instance, &pid, local_count, "leave")
            .await;
        Ok(true)
    }

    /// Free the room slot of a client whose RTC died. The event loop has
    /// already dropped the peer. Matched by participant id, so a late
    /// notice for an old session never evicts the same DID's rejoin.
    async fn remove_dead_participant(&self, dead: super::server::DeadPeer) {
        let (local_count, instance) = {
            let mut rooms = self.rooms.write().await;
            let in_room = rooms
                .get_room(&dead.room_id)
                .is_some_and(|room| room.participants.contains_key(&dead.participant_id));
            if !in_room {
                return; // already left
            }
            Self::remove_from_room(&mut rooms, &dead.room_id, &dead.participant_id)
        };
        info!(
            "SFU: participant {} ({}) in {} died, freeing its slot",
            dead.participant_id, dead.agent_did, dead.room_id
        );
        self.after_participant_left(
            &dead.room_id,
            &instance,
            &dead.participant_id,
            local_count,
            dead.reason,
        )
        .await;
    }

    /// Remove `pid` from its room, destroying the room once empty. Returns
    /// the room's remaining local participant count and its instance.
    fn remove_from_room(
        rooms: &mut RoomManager,
        room_id: &RoomId,
        pid: &ParticipantId,
    ) -> (u32, String) {
        let Some(room) = rooms.get_room_mut(room_id) else {
            return (0, String::new());
        };
        let instance = room.public_instance.clone();
        let agent_did = room.participants.get(pid).map(|p| p.agent_did.clone());
        let (empty, count) = (
            room.remove_participant(pid),
            room.participant_count() as u32,
        );
        if let Some(agent_did) = agent_did {
            rooms.note_departed(room_id, &instance, &agent_did);
        }
        if empty {
            rooms.destroy_room(room_id).ok();
        }
        (count, instance)
    }

    /// Gossip, roster and preference bookkeeping after the session `pid` left
    /// the instance `instance`, by leaving or by dying.
    async fn after_participant_left(
        &self,
        room_id: &RoomId,
        instance: &str,
        pid: &ParticipantId,
        local_count: u32,
        reason: &'static str,
    ) {
        // Always re-announce the fresh local count (lets healthy peers
        // refresh their view).  If the room is now empty on this node,
        // also send a directed Leave so peers prune their
        // `known_nodes` entry for this (room, did) tuple — without
        // Leave, the lifetime of a known_nodes entry is bounded only
        // by the next non-zero Announce from us, which for a vacated
        // room will never come.
        self.announce_room(room_id).await;
        self.publish_roster(room_id, Some(instance), reason).await;
        if let Some(key) = room_id.cascade_key().filter(|_| local_count == 0) {
            let signal = CascadeSignal::Leave {
                did: self.gossip.local_did().to_string(),
                room_id: key,
            };
            if let Err(e) = self.gossip.send(GossipTarget::Broadcast, signal).await {
                warn!("SFU: gossip Leave broadcast failed: {}", e);
            }
        }

        // Clean up the session's quality preference and re-propagate the
        // aggregate to pipe peers (the max may have changed).
        self.forget_quality_preference(room_id, pid).await;
    }

    /// Drop the quality preference of a session that left `room_id`, and
    /// re-propagate the room's aggregate.
    async fn forget_quality_preference(&self, room_id: &RoomId, pid: &ParticipantId) {
        let Some(room_key) = room_id.cascade_key() else {
            return;
        };
        let room_key = room_key.as_str();
        {
            let mut prefs = self.local_quality_preferences.write().await;
            if let Some(room_prefs) = prefs.get_mut(room_key) {
                room_prefs.remove(&pid.to_string());
                if room_prefs.is_empty() {
                    prefs.remove(room_key);
                }
            }
        }
        self.propagate_quality_preference(room_key).await;
    }

    /// Consume an SDP answer that the client produced in response to a
    /// server-pushed renegotiation offer. The event loop applies it and
    /// answers. A refusal (`stale`, `no-pending`, `unknown-session`) is
    /// that answer, not an error. An error is only another agent's session,
    /// or the loop not answering (408).
    pub async fn call_answer_server_offer(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
        offer_id: &str,
        sdp_answer_json: &str,
    ) -> Result<SfuAnswerResult, SfuError> {
        let deadline = tokio::time::Instant::now() + self.loop_reply_timeout();
        let pid = match self
            .session_gate_within(
                deadline,
                neighbourhood_url,
                room_name,
                agent_did,
                participant_id,
            )
            .await?
        {
            SessionGate::Own(pid) => pid,
            SessionGate::Unknown => {
                return Ok(SfuAnswerResult::refused(SfuAnswerRefusal::UnknownSession));
            }
            SessionGate::Forbidden => {
                return Err(SfuError::Forbidden(format!(
                    "Session {participant_id} belongs to another agent"
                )));
            }
        };
        let (tx, rx) = tokio::sync::oneshot::channel();
        self.enqueue_and_wait(
            deadline.saturating_duration_since(tokio::time::Instant::now()),
            SfuCommand::ApplyServerAnswer {
                participant_id: pid,
                offer_id: Some(offer_id.to_string()),
                sdp_answer_json: sdp_answer_json.to_string(),
                reply: Some(tx),
            },
            rx,
        )
        .await
    }

    /// The client asks for an ICE restart of its own session `participant_id`,
    /// e.g. after its network changed. The SFU offers new ICE credentials
    /// over the server-offer path (`sfu-call-renegotiation-offer`); the client
    /// answers with `call_answer_server_offer`. The same connection, DTLS
    /// session and tracks carry on. Refused when the session is not
    /// `agent_did`'s: a restart never touches another session, not even
    /// another device of the same agent.
    pub async fn call_restart_ice(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
    ) -> Result<bool, String> {
        let (_, pid) = self
            .own_session(neighbourhood_url, room_name, agent_did, participant_id)
            .await?;
        self.server
            .command_tx
            .send(SfuCommand::RestartIce {
                participant_id: pid,
            })
            .await
            .map_err(|e| format!("Failed to send RestartIce command: {}", e))?;
        Ok(true)
    }

    /// The client of session `participant_id` lost its socket and has it
    /// back (`sfu.callResume`). Offers and roster events published while it
    /// was gone did not reach it: the event loop publishes the pending
    /// server offer, if any, again at once, and this publishes the room's
    /// roster to `agent_did`. The reply carries the same offer, the same
    /// sessions, and that publish's `revision`. The session itself never
    /// depended on the socket.
    /// `{ listed: false }` when the room or the session is not there:
    /// nothing is sent. An error when the session belongs to another agent
    /// (403), or when the loop does not answer (408). The check is by DID
    /// ([`SfuRoom::session_access`]): another device of the same agent may
    /// resume this session, and the roster reaches every device of it.
    pub async fn call_resume(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
    ) -> Result<SfuResumeResult, SfuError> {
        let deadline = tokio::time::Instant::now() + self.loop_reply_timeout();
        let pid = match self
            .session_gate_within(
                deadline,
                neighbourhood_url,
                room_name,
                agent_did,
                participant_id,
            )
            .await?
        {
            SessionGate::Own(pid) => pid,
            SessionGate::Unknown => return Ok(SfuResumeResult::unlisted()),
            SessionGate::Forbidden => {
                return Err(SfuError::Forbidden(format!(
                    "Session {participant_id} belongs to another agent"
                )));
            }
        };
        let (tx, rx) = tokio::sync::oneshot::channel();
        let report = self
            .enqueue_and_wait(
                deadline.saturating_duration_since(tokio::time::Instant::now()),
                SfuCommand::Resume {
                    participant_id: pid.clone(),
                    reply: tx,
                },
                rx,
            )
            .await?;
        if !report.listed {
            return Ok(SfuResumeResult::unlisted());
        }
        // Same deadline. The roster locks are part of the wait: a publish
        // that cannot take them before it elapses is 408, not a hang.
        let published = async {
            let _order = self.roster_order.lock().await;
            let room_id = self
                .rooms
                .read()
                .await
                .room_of_session(neighbourhood_url, room_name, participant_id)
                .map(|room| room.id.clone());
            let Some(room_id) = room_id else {
                return SfuResumeResult::unlisted();
            };
            let Some(snapshot) = self.roster_if_own(&room_id, &pid, agent_did).await else {
                return SfuResumeResult::unlisted();
            };
            let instance = snapshot.instance.clone();
            let roster = super::SfuResumeRoster {
                revision: snapshot.revision,
                participants: snapshot.participants.clone(),
            };
            emit_roster(
                &self.events,
                &room_id,
                snapshot,
                vec![agent_did.to_string()],
                "resume",
            );
            SfuResumeResult::listed(report.offer, roster, instance)
        };
        match tokio::time::timeout_at(deadline, published).await {
            Ok(result) => Ok(result),
            Err(_) => Err(SfuError::Timeout(
                "the event loop did not answer in time".into(),
            )),
        }
    }

    /// Trickle ICE: add a remote ICE candidate to a participant's
    /// WebRTC connection.  The candidate arrives as the raw SDP
    /// candidate-attribute string (the `candidate:` line extracted from
    /// an `RTCIceCandidateInit`).
    pub async fn add_ice_candidate(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
        candidate_sdp: &str,
    ) -> Result<bool, String> {
        let (_, pid) = self
            .own_session(neighbourhood_url, room_name, agent_did, participant_id)
            .await?;
        self.server
            .command_tx
            .send(SfuCommand::AddIceCandidate {
                participant_id: pid,
                candidate_sdp: candidate_sdp.to_string(),
            })
            .await
            .map_err(|e| format!("Failed to send AddIceCandidate command: {}", e))?;
        Ok(true)
    }

    /// Relay data through the SFU to all other participants in a room.
    /// The data is written to their matching data channel (by label) if
    /// one exists, and always published to the `sfu-data` events_ws
    /// topic so non-WebRTC subscribers can receive it.
    #[allow(clippy::too_many_arguments)]
    pub async fn send_data(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
        channel_label: &str,
        data: Vec<u8>,
        binary: bool,
    ) -> Result<bool, String> {
        let (_, pid) = self
            .own_session(neighbourhood_url, room_name, agent_did, participant_id)
            .await?;
        self.server
            .command_tx
            .send(SfuCommand::RelayData {
                participant_id: pid,
                channel_label: channel_label.to_string(),
                data,
                binary,
            })
            .await
            .map_err(|e| format!("Failed to send RelayData command: {}", e))?;
        Ok(true)
    }

    /// Detailed list of established pipes as `(room_id, remote_did)`
    /// tuples.  Lets scenarios verify which specific node-pairs are
    /// connected.
    pub async fn cascade_established_pipes(&self) -> Vec<(String, String)> {
        let mgr = self.cascade_manager.read().await;
        mgr.established_pipes()
    }

    /// Query the quality preferences map from the SFU event loop.
    /// Returns `(participant_id_string, preference)` pairs.  Used by
    /// wind tunnel tests to verify cascade quality preference propagation.
    pub async fn get_quality_preferences(&self) -> Vec<(String, String)> {
        let (tx, rx) = tokio::sync::oneshot::channel();
        if self
            .server
            .command_tx
            .send(SfuCommand::GetQualityPreferences { reply: tx })
            .await
            .is_err()
        {
            return Vec::new();
        }
        match rx.await {
            Ok(map) => map
                .into_iter()
                .map(|(pid, pref)| (pid.to_string(), pref))
                .collect(),
            Err(_) => Vec::new(),
        }
    }

    /// Who `agent_did` is toward the named session. The rooms lock is part
    /// of `deadline`. The deadline elapsing while the lock is held is 408.
    /// A lock taken in time still answers unknown or forbidden at once.
    async fn session_gate_within(
        &self,
        deadline: tokio::time::Instant,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
    ) -> Result<SessionGate, SfuError> {
        let rooms = match tokio::time::timeout_at(deadline, self.rooms.read()).await {
            Ok(rooms) => rooms,
            Err(_) => {
                return Err(SfuError::Timeout(
                    "the event loop did not answer in time".into(),
                ));
            }
        };
        let Some(room) = rooms.room_of_session(neighbourhood_url, room_name, participant_id) else {
            return Ok(SessionGate::Unknown);
        };
        Ok(match room.session_access(participant_id, agent_did) {
            SessionAccess::Own(pid) => SessionGate::Own(pid),
            SessionAccess::Absent => SessionGate::Unknown,
            SessionAccess::OtherAgent => SessionGate::Forbidden,
        })
    }

    /// The session `participant_id` of `agent_did` in the call and the room
    /// it is in, or why there is none: the call is gone, or the session is
    /// not in it (any more) or is another agent's. A call about a session
    /// never falls back to another session of the same agent.
    async fn own_session(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
    ) -> Result<(RoomId, ParticipantId), String> {
        let rooms = self.rooms.read().await;
        if rooms
            .instances(neighbourhood_url, room_name)
            .next()
            .is_none()
        {
            return Err(RoomError::NotFound.to_string());
        }
        rooms
            .room_of_session(neighbourhood_url, room_name, participant_id)
            .and_then(|room| {
                let pid = room.session_of(participant_id, agent_did)?;
                Some((room.id.clone(), pid))
            })
            .ok_or_else(|| format!("Session {} is not in this call", participant_id))
    }

    /// The neighbourhood each local participant's room belongs to, keyed by
    /// participant id. Lets the RPC layer show a caller only its own
    /// neighbourhoods' entries.
    pub async fn participant_neighbourhoods(&self) -> HashMap<String, String> {
        let rooms = self.rooms.read().await;
        rooms
            .list_rooms()
            .into_iter()
            .flat_map(|room| {
                room.participants
                    .keys()
                    .map(|pid| (pid.to_string(), room.id.neighbourhood_url.clone()))
            })
            .collect()
    }

    /// The neighbourhood of each local room a cascade can pipe, keyed by its
    /// [`RoomId::cascade_key`] (`url:room`, which cannot be split back
    /// reliably: URLs contain `:`).
    pub async fn room_neighbourhoods(&self) -> HashMap<String, String> {
        let rooms = self.rooms.read().await;
        rooms
            .list_rooms()
            .into_iter()
            .filter_map(|room| Some((room.id.cascade_key()?, room.id.neighbourhood_url.clone())))
            .collect()
    }

    /// Set the quality preference for a participant's received video streams.
    ///
    /// In cascade deployments, this also propagates the aggregate
    /// preference (max across all local non-pipe subscribers) to each
    /// connected pipe node so the sender's SFU forwards the correct
    /// simulcast layer through the pipe.
    pub async fn call_set_quality_preference(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        agent_did: &str,
        participant_id: &str,
        preference: &str,
    ) -> Result<bool, String> {
        // Validate preference
        match preference {
            "high" | "medium" | "low" | "auto" => {}
            other => {
                return Err(format!(
                    "Invalid quality preference: '{}'. Must be 'high', 'medium', 'low', or 'auto'",
                    other
                ))
            }
        }

        let (room_id, pid) = self
            .own_session(neighbourhood_url, room_name, agent_did, participant_id)
            .await?;

        self.server
            .command_tx
            .send(SfuCommand::SetQualityPreference {
                participant_id: pid.clone(),
                preference: preference.to_string(),
            })
            .await
            .map_err(|e| format!("Failed to send quality preference command: {}", e))?;

        // Track this preference for cascade aggregation and propagate: only
        // for a room a cascade can pipe, and only
        // while the session is still in the room, checked under the
        // preference lock: a departure leaves the room before it forgets the
        // session's preference, so a session that left during the send above
        // is either seen gone here or has its entry forgotten after this.
        let Some(room_key) = room_id.cascade_key() else {
            return Ok(true);
        };
        {
            let mut prefs = self.local_quality_preferences.write().await;
            let in_room = self
                .rooms
                .read()
                .await
                .get_room(&room_id)
                .is_some_and(|room| room.participants.contains_key(&pid));
            if !in_room {
                return Ok(true);
            }
            prefs
                .entry(room_key.clone())
                .or_default()
                .insert(pid.to_string(), preference.to_string());
        }

        self.propagate_quality_preference(&room_key).await;

        Ok(true)
    }

    /// Compute the max quality preference across all local subscribers
    /// in a room and gossip it to each pipe peer so the sender node
    /// forwards the correct simulcast layer.
    ///
    /// Quality ordering: high/auto > medium > low.
    async fn propagate_quality_preference(&self, room_key: &str) {
        let mgr = self.cascade_manager.read().await;
        let pipe_peers = mgr.pipe_peers_for_room(room_key);
        if pipe_peers.is_empty() {
            return; // single-node room — nothing to propagate
        }
        let local_did = mgr.local_did().to_string();
        drop(mgr);

        // Compute aggregate (max across local subscribers).
        let aggregate = {
            let prefs = self.local_quality_preferences.read().await;
            match prefs.get(room_key) {
                Some(room_prefs) => max_quality_preference(room_prefs.values()),
                None => "high".to_string(), // default when no preferences set
            }
        };

        info!(
            "SFU cascade: propagating quality preference '{}' to {} pipe peer(s) for room {}",
            aggregate,
            pipe_peers.len(),
            room_key
        );

        // Send to each connected pipe node.
        for (remote_did, _pid) in &pipe_peers {
            let signal = CascadeSignal::QualityPreference {
                from_did: local_did.clone(),
                room_id: room_key.to_string(),
                preference: aggregate.clone(),
            };
            if let Err(e) = self
                .gossip
                .send(GossipTarget::PeerDid(remote_did.clone()), signal)
                .await
            {
                warn!(
                    "SFU cascade: failed to send quality preference to {}: {}",
                    remote_did, e
                );
            } else {
                info!(
                    "SFU cascade: quality preference '{}' sent to {} for room {}",
                    aggregate, remote_did, room_key
                );
            }
        }
    }

    /// Shut down the SFU service.
    pub async fn shutdown(&self) {
        let _ = self.server.command_tx.send(SfuCommand::Shutdown).await;
        info!("SFU service shut down");
    }

    // ---- Internal helpers ----

    fn room_to_info(&self, room: &SfuRoom) -> SfuRoomInfo {
        SfuRoomInfo {
            neighbourhood_url: room.id.neighbourhood_url.clone(),
            room_name: room.id.room_name.clone(),
            participant_count: room.participant_count(),
            participants: room
                .participants
                .values()
                .map(|p| SfuParticipantInfo {
                    participant_id: p.id.to_string(),
                    agent_did: p.agent_did.clone(),
                    has_audio: p.has_audio,
                    has_video: p.has_video,
                    is_active_speaker: p.is_active_speaker,
                })
                .collect(),
            created_at_ms: room.created_at,
        }
    }
}

#[cfg(test)]
impl SfuService {
    /// The key of `room` while it is open, as an executor that holds the key
    /// sends it.
    pub(crate) async fn room_key_of(
        &self,
        room: &super::contract::SfuRoomRef,
    ) -> Option<super::types::SfuRoomKey> {
        self.rooms
            .read()
            .await
            .get_room(&RoomId::new(&room.neighbourhood_url, &room.room_name))
            .map(|room| room.key.clone())
    }
}

/// A service of one test's own. Not installed in the global slot: a dead
/// runtime there would answer every later RPC.
#[cfg(test)]
pub(crate) async fn fresh_test_service() -> Arc<SfuService> {
    fresh_test_service_with(Arc::new(super::NoopGossip::new("did:node".into(), 8))).await
}

/// [`fresh_test_service`] on the given gossip transport.
#[cfg(test)]
async fn fresh_test_service_with(gossip: Arc<dyn CascadeGossip>) -> Arc<SfuService> {
    // The executor's sink: tests read the events from the executor pubsub.
    let events: SfuEventSink = Arc::new(super::client::publish_to_clients);
    let server = SfuServer::start(SfuServerConfig::default(), events.clone())
        .await
        .unwrap();
    Arc::new(SfuService {
        cascade_manager: Arc::new(RwLock::new(CascadeManager::new(
            "did:node".into(),
            server.sockets.clone(),
            8,
        ))),
        reachability: server.reachability.clone(),
        server,
        rooms: Arc::new(RwLock::new(RoomManager::new())),
        gossip,
        local_quality_preferences: RwLock::new(HashMap::new()),
        preferred_node: None,
        cascade_peer_dids: vec![],
        events,
        roster_order: tokio::sync::Mutex::new(()),
        loop_reply_timeout_ms: AtomicU64::new(SFU_LOOP_REPLY_TIMEOUT.as_millis() as u64),
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::events::Topic;
    use crate::sfu::{SfuAnswerRefusal, SfuAnswerResult};

    /// A service of the test's own. Registering the global one would leave
    /// later tests a server whose runtime has ended.
    async fn test_service() -> Arc<SfuService> {
        fresh_test_service().await
    }

    /// A browser's offer: one audio section, as a caller sends to join.
    fn offer() -> String {
        let mut caller = str0m::Rtc::builder().build(std::time::Instant::now());
        let mut change = caller.sdp_api();
        change.add_media(
            str0m::media::MediaKind::Audio,
            str0m::media::Direction::SendRecv,
            None,
            None,
            None,
        );
        serde_json::to_string(&change.apply().unwrap().0).unwrap()
    }

    /// A join to room `r` of `url` with a fresh offer, no redirect and the
    /// largest capacity.
    fn join_request(url: &str, did: &str, device: &str, key: &str) -> SfuJoin {
        SfuJoin {
            room: super::super::contract::SfuRoomRef {
                neighbourhood_url: url.into(),
                room_name: "r".into(),
            },
            agent_did: did.into(),
            device_id: device.into(),
            session_key: key.into(),
            sdp_offer: offer(),
            accept_redirect: false,
            capacity: MAX_ROOM_CAPACITY,
            // The service does not read the statement: the hub checks it.
            proof: crate::sfu::statement::SfuProof {
                expires_at_ms: 0,
                signature: String::new(),
            },
            room_key: None,
        }
    }

    /// The key of room `r` of `url`, while it is open.
    async fn room_key(svc: &SfuService, url: &str) -> Option<crate::sfu::SfuRoomKey> {
        svc.rooms
            .read()
            .await
            .get_room(&RoomId::new(url, "r"))
            .map(|room| room.key.clone())
    }

    /// [`join_request`] with the key of room `r` while it is open, as an
    /// executor that holds the key sends it.
    async fn keyed_request(
        svc: &SfuService,
        url: &str,
        did: &str,
        device: &str,
        key: &str,
    ) -> SfuJoin {
        SfuJoin {
            room_key: room_key(svc, url).await,
            ..join_request(url, did, device, key)
        }
    }

    /// A gate whose caller always holds.
    fn held() -> SfuSessionGate {
        Arc::new(|_| true)
    }

    async fn join(svc: &Arc<SfuService>, url: &str, did: &str, device: &str) -> String {
        // A new tab: a session key of its own.
        let key = format!("key-{}", ParticipantId::next());
        svc.call_join(keyed_request(svc, url, did, device, &key).await, held())
            .await
            .unwrap()
            .session
            .participant_id
    }

    /// The sessions in room `r` of `url`, as `(participant id, DID)`, sorted.
    async fn sessions(svc: &SfuService, url: &str) -> Vec<(String, String)> {
        let mut sessions: Vec<(String, String)> = svc
            .list_rooms()
            .await
            .into_iter()
            .filter(|r| r.neighbourhood_url == url)
            .flat_map(|r| r.participants)
            .map(|p| (p.participant_id, p.agent_did))
            .collect();
        sessions.sort();
        sessions
    }

    /// The participant ids the SFU event loop holds a quality preference for.
    async fn peers_with_preferences(svc: &SfuService) -> Vec<String> {
        let mut pids: Vec<String> = svc
            .get_quality_preferences()
            .await
            .into_iter()
            .map(|(pid, _)| pid)
            .collect();
        pids.sort();
        pids
    }

    /// Every event published so far on `events`.
    fn drain(
        events: &mut tokio::sync::broadcast::Receiver<Arc<crate::events::Event>>,
    ) -> Vec<Arc<crate::events::Event>> {
        std::iter::from_fn(|| events.try_recv().ok()).collect()
    }

    /// The payloads of the events of `topic` about `url` among `events`.
    fn published(
        events: &[Arc<crate::events::Event>],
        topic: Topic,
        url: &str,
    ) -> Vec<serde_json::Value> {
        events
            .iter()
            .filter(|e| e.topic == topic && e.payload["neighbourhoodUrl"] == url)
            .map(|e| e.payload.clone())
            .collect()
    }

    /// Another tab on the same device joins: the newest join wins. The old
    /// session leaves the room, its peer leaves the SFU, and it is told.
    #[tokio::test]
    async fn a_join_from_the_same_device_replaces_the_session_and_tells_it() {
        let svc = test_service().await;
        let url = "neighbourhood://same-device";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let first = join(&svc, url, "did:a", "laptop").await;
        svc.call_set_quality_preference(url, "r", "did:a", &first, "low")
            .await
            .unwrap();
        assert_eq!(peers_with_preferences(&svc).await, vec![first.clone()]);

        let second = join(&svc, url, "did:a", "laptop").await;

        assert_ne!(first, second);
        assert_eq!(
            sessions(&svc, url).await,
            vec![(second.clone(), "did:a".to_string())]
        );
        assert!(
            peers_with_preferences(&svc).await.is_empty(),
            "the replaced peer left the SFU"
        );
        assert!(
            svc.local_quality_preferences.read().await.is_empty(),
            "the replaced session's preference no longer counts towards the cascade's"
        );
        let seen = drain(&mut events);
        let replaced = published(&seen, Topic::SfuSessionReplaced, url);
        assert_eq!(replaced.len(), 1, "{replaced:?}");
        assert_eq!(replaced[0]["participantId"], first.as_str());
        assert_eq!(replaced[0]["targetDid"], "did:a");
        let rosters = published(&seen, Topic::SfuRoomRoster, url);
        assert_eq!(
            rosters.last().unwrap()["participants"],
            serde_json::json!([{ "agentDid": "did:a", "participantId": second }])
        );
        // The old id acts on nothing any more: a late leave from the old tab
        // cannot end the new one.
        assert!(!svc.call_leave(url, "r", "did:a", &first).await.unwrap());
        assert_eq!(sessions(&svc, url).await.len(), 1);
    }

    /// The participants of the next roster published about `url`.
    async fn next_roster(
        events: &mut tokio::sync::broadcast::Receiver<Arc<crate::events::Event>>,
        url: &str,
    ) -> serde_json::Value {
        next_roster_event(events, url).await.payload["participants"].clone()
    }

    async fn next_roster_event(
        events: &mut tokio::sync::broadcast::Receiver<Arc<crate::events::Event>>,
        url: &str,
    ) -> Arc<crate::events::Event> {
        tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                let event = events.recv().await.unwrap();
                if event.topic == Topic::SfuRoomRoster && event.payload["neighbourhoodUrl"] == url {
                    return event;
                }
            }
        })
        .await
        .expect("no roster in time")
    }

    /// In a cascade the roster lists everyone in the call: the sessions
    /// another node announces for the room come in under ids qualified by
    /// that node (both nodes number theirs from P1), and the roster is
    /// published again when they change or the node leaves.
    #[tokio::test]
    async fn the_roster_lists_the_sessions_of_other_nodes() {
        let svc = test_service().await;
        let url = "neighbourhood://cascade-roster";
        let room_key = RoomId::new(url, "r").to_string();
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let local = join(&svc, url, "did:a", "laptop").await;
        assert_eq!(
            next_roster(&mut events, url).await,
            serde_json::json!([{ "agentDid": "did:a", "participantId": local }])
        );

        let (tx, rx) = tokio::sync::mpsc::channel(8);
        tokio::spawn(svc.clone().run_gossip_inbound(rx));
        // "did:other" sorts above this node's DID, so it would dial the
        // pipe: this node only listens.
        tx.send(CascadeSignal::Announce {
            did: "did:other".into(),
            room_id: room_key.clone(),
            participant_count: 1,
            capacity_hint: 8,
            sessions: vec![crate::sfu::SfuRosterParticipant {
                agent_did: "did:b".into(),
                participant_id: "P1".into(),
            }],
        })
        .await
        .unwrap();
        let roster = next_roster_event(&mut events, url).await;
        assert_eq!(
            roster.payload["participants"],
            serde_json::json!([
                { "agentDid": "did:a", "participantId": local },
                { "agentDid": "did:b", "participantId": "P1@did:other" },
            ])
        );
        // Only this node's sessions get it from here: did:b hears from its own
        // node, and an announce naming any DID must not send it this room.
        assert_eq!(
            roster.audience,
            crate::events::Audience::Dids(vec!["did:a".into()])
        );

        tx.send(CascadeSignal::Leave {
            did: "did:other".into(),
            room_id: room_key,
        })
        .await
        .unwrap();
        assert_eq!(
            next_roster(&mut events, url).await,
            serde_json::json!([{ "agentDid": "did:a", "participantId": local }])
        );
    }

    /// A pipe death in a room this node serves republishes the roster, and
    /// a later roster read returns. The cleanup takes the cascade write
    /// lock to record the death; the publish reads that lock. Both have to
    /// finish.
    #[tokio::test]
    async fn a_pipe_death_in_a_served_room_republishes_the_roster() {
        let svc = test_service().await;
        let url = "neighbourhood://pipe-death-roster";
        let local = join(&svc, url, "did:a", "laptop").await;
        assert_eq!(
            sessions(&svc, url).await.len(),
            1,
            "the room is served on this node"
        );
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let (tx, rx) = tokio::sync::mpsc::unbounded_channel();
        tokio::spawn(svc.clone().run_cascade_cleanup(rx));
        let room_id = RoomId::new(url, "r");
        tx.send(super::super::server::DeadPeer {
            room_id: room_id.clone(),
            agent_did: "did:remote-node".into(),
            participant_id: ParticipantId::next(),
            is_pipe: true,
            reason: "drop",
            healthy_stretch: false,
        })
        .expect("the cleanup is still receiving");

        let republished = tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                let event = events.recv().await.expect("the roster stream closed");
                if event.topic == Topic::SfuRoomRoster && event.payload["neighbourhoodUrl"] == url {
                    return event;
                }
            }
        })
        .await;
        let event = republished
            .expect("timeout: a pipe death in a served room did not republish the roster");
        assert_eq!(
            event.payload["participants"],
            serde_json::json!([{ "agentDid": "did:a", "participantId": local }])
        );

        let snapshot =
            tokio::time::timeout(Duration::from_secs(3), svc.roster_snapshot(&room_id, None))
                .await
                .expect("timeout: a roster read after the pipe death did not return")
                .expect("the room is open");
        assert_eq!(snapshot.local.len(), 1);
    }

    /// Two joins from the same device overlap: the second replaces the
    /// first's session before the first join has returned. The media loop
    /// must end up holding the sessions the room holds, so each session's
    /// peer reaches it before the removal that ends it.
    #[tokio::test]
    async fn overlapping_replacements_keep_the_media_loop_in_step_with_the_room() {
        let svc = test_service().await;
        let url = "neighbourhood://overlapping-replacements";
        let first = join(&svc, url, "did:a", "laptop").await;

        // A replacing join pauses on the preference bookkeeping while this
        // guard is held, after the room has taken its session.
        let barrier = svc.local_quality_preferences.write().await;
        let a = tokio::spawn({
            let svc = svc.clone();
            async move { join(&svc, url, "did:a", "laptop").await }
        });
        let second = only_session_other_than(&svc, url, &first).await;
        // The media loop keeps a preference per session until it removes
        // that session's peer, so a preference left over means a removal
        // came before the peer it was meant for.
        let preference = tokio::spawn({
            let (svc, second) = (svc.clone(), second.clone());
            async move {
                svc.call_set_quality_preference(url, "r", "did:a", &second, "low")
                    .await
            }
        });
        eventually(|| async { peers_with_preferences(&svc).await == vec![second.clone()] }).await;
        let b = tokio::spawn({
            let svc = svc.clone();
            async move { join(&svc, url, "did:a", "laptop").await }
        });
        let third = only_session_other_than(&svc, url, &second).await;
        // A round trip: the media loop has handled every command sent so far.
        svc.get_quality_preferences().await;
        drop(barrier);

        assert_eq!(a.await.unwrap(), second);
        assert_eq!(b.await.unwrap(), third);
        assert!(preference.await.unwrap().unwrap());
        assert_eq!(
            sessions(&svc, url).await,
            vec![(third, "did:a".to_string())]
        );
        assert!(
            peers_with_preferences(&svc).await.is_empty(),
            "the media loop still holds the replaced session {second}"
        );
    }

    /// The one session in room `r` of `url` once it is no longer `old`.
    async fn only_session_other_than(svc: &SfuService, url: &str, old: &str) -> String {
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            loop {
                if let [(pid, _)] = sessions(svc, url).await.as_slice() {
                    if pid != old {
                        return pid.clone();
                    }
                }
                tokio::time::sleep(std::time::Duration::from_millis(5)).await;
            }
        })
        .await
        .expect("no new session in time")
    }

    /// Wait until `check` holds, failing the test after five seconds.
    async fn eventually<F, Fut>(mut check: F)
    where
        F: FnMut() -> Fut,
        Fut: std::future::Future<Output = bool>,
    {
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            while !check().await {
                tokio::time::sleep(std::time::Duration::from_millis(5)).await;
            }
        })
        .await
        .expect("condition not reached in time");
    }

    /// A session leaves while its quality preference waits to reach the
    /// media loop. The departure has already forgotten the session's
    /// preferences, so the late write must not store one: nothing would
    /// remove it, and it would count towards the cascade's aggregate.
    #[tokio::test]
    async fn a_preference_for_a_session_that_left_meanwhile_is_not_kept() {
        let mut svc = test_service().await;
        let url = "neighbourhood://late-preference";
        let p1 = join(&svc, url, "did:a", "laptop").await;

        // A full command channel of one: the preference waits on its send.
        let (tx, mut rx) = tokio::sync::mpsc::channel(1);
        Arc::get_mut(&mut svc).unwrap().server.command_tx = tx.clone();
        tx.send(SfuCommand::RemovePeer(ParticipantId::next()))
            .await
            .unwrap();
        let preference = tokio::spawn({
            let (svc, p1) = (svc.clone(), p1.clone());
            async move {
                svc.call_set_quality_preference(url, "r", "did:a", &p1, "high")
                    .await
            }
        });
        for _ in 0..20 {
            tokio::task::yield_now().await;
        }
        assert!(
            !preference.is_finished(),
            "the preference waits on its send"
        );

        svc.remove_dead_participant(super::super::server::DeadPeer {
            room_id: RoomId::new(url, "r"),
            agent_did: "did:a".to_string(),
            participant_id: ParticipantId::parse(&p1).unwrap(),
            is_pipe: false,
            reason: "drop",
            healthy_stretch: false,
        })
        .await;
        assert!(sessions(&svc, url).await.is_empty());

        // Drain the filler, then the preference's command.
        while !matches!(
            rx.recv().await,
            Some(SfuCommand::SetQualityPreference { .. })
        ) {}
        preference.await.unwrap().unwrap();

        let prefs = svc.local_quality_preferences.read().await;
        assert!(
            prefs.values().all(|room| !room.contains_key(&p1)),
            "stale preference for {p1}: {prefs:?}"
        );
    }

    /// Every command a test's channel received within `wait`.
    async fn commands_within(
        rx: &mut tokio::sync::mpsc::Receiver<SfuCommand>,
        wait: std::time::Duration,
    ) -> Vec<SfuCommand> {
        let mut commands = Vec::new();
        while let Ok(Some(command)) = tokio::time::timeout(wait, rx.recv()).await {
            commands.push(command);
        }
        commands
    }

    /// A replacing join is cancelled while it waits to hand the media loop
    /// its commands. The join still finishes: the new session's peer is
    /// added, the replaced one's removed, and the replaced tab is told.
    #[tokio::test]
    async fn a_join_cancelled_while_it_sends_its_peer_still_completes() {
        let mut svc = test_service().await;
        let url = "neighbourhood://cancelled-join-send";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let p1 = join(&svc, url, "did:a", "laptop").await;

        // A full command channel of one: the join waits on its sends.
        let (tx, mut rx) = tokio::sync::mpsc::channel(1);
        Arc::get_mut(&mut svc).unwrap().server.command_tx = tx.clone();
        tx.send(SfuCommand::RemovePeer(ParticipantId::next()))
            .await
            .unwrap();
        let second = tokio::spawn({
            let svc = svc.clone();
            async move { join(&svc, url, "did:a", "laptop").await }
        });
        for _ in 0..20 {
            tokio::task::yield_now().await;
        }
        assert!(!second.is_finished(), "the join waits on its send");
        second.abort();
        assert!(second.await.unwrap_err().is_cancelled());

        let commands = commands_within(&mut rx, std::time::Duration::from_millis(500)).await;
        let listed = sessions(&svc, url).await;
        assert_eq!(listed.len(), 1, "{listed:?}");
        let p2 = listed[0].0.clone();
        assert_ne!(p2, p1, "the room holds the new session");
        assert!(
            commands
                .iter()
                .any(|c| matches!(c, SfuCommand::RemovePeer(pid) if pid.to_string() == p1)),
            "the replaced peer was never removed"
        );
        assert!(
            commands
                .iter()
                .any(|c| matches!(c, SfuCommand::AddPeer(peer) if peer.id.to_string() == p2)),
            "the media loop never got the new session's peer"
        );
        let replaced = published(&drain(&mut events), Topic::SfuSessionReplaced, url);
        assert_eq!(replaced.len(), 1, "{replaced:?}");
        assert_eq!(replaced[0]["participantId"], p1.as_str());
    }

    /// A replacing join is cancelled after the room took its session, while
    /// it waits on the preference bookkeeping: the replaced tab is still told.
    #[tokio::test]
    async fn a_join_cancelled_after_it_replaced_a_session_still_tells_it() {
        let svc = test_service().await;
        let url = "neighbourhood://cancelled-join-notice";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let p1 = join(&svc, url, "did:a", "laptop").await;

        let barrier = svc.local_quality_preferences.write().await;
        let second = tokio::spawn({
            let svc = svc.clone();
            async move { join(&svc, url, "did:a", "laptop").await }
        });
        only_session_other_than(&svc, url, &p1).await;
        second.abort();
        assert!(second.await.unwrap_err().is_cancelled());
        drop(barrier);

        let mut replaced = Vec::new();
        eventually(|| {
            replaced.extend(published(
                &drain(&mut events),
                Topic::SfuSessionReplaced,
                url,
            ));
            let told = !replaced.is_empty();
            async move { told }
        })
        .await;
        assert_eq!(replaced.len(), 1, "{replaced:?}");
        assert_eq!(replaced[0]["participantId"], p1.as_str());
    }

    /// A replacing join whose peer cannot be queued (the media loop is gone)
    /// fails, and the session it took out of its room is still told.
    #[tokio::test]
    async fn a_join_whose_peer_cannot_be_queued_still_tells_the_replaced_session() {
        let mut svc = test_service().await;
        let url = "neighbourhood://failed-add-peer";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let p1 = join(&svc, url, "did:a", "laptop").await;

        // The media loop's end of the channel is gone.
        let (tx, rx) = tokio::sync::mpsc::channel(1);
        drop(rx);
        Arc::get_mut(&mut svc).unwrap().server.command_tx = tx;
        let key = format!("key-{}", ParticipantId::next());
        let result = svc
            .call_join(
                keyed_request(&svc, url, "did:a", "laptop", &key).await,
                held(),
            )
            .await;
        assert!(matches!(result, Err(SfuError::Failed(_))), "{result:?}");
        assert!(sessions(&svc, url).await.is_empty());

        let mut replaced = Vec::new();
        eventually(|| {
            replaced.extend(published(
                &drain(&mut events),
                Topic::SfuSessionReplaced,
                url,
            ));
            let told = !replaced.is_empty();
            async move { told }
        })
        .await;
        assert_eq!(replaced.len(), 1, "{replaced:?}");
        assert_eq!(replaced[0]["participantId"], p1.as_str());
    }

    /// A join into a started room whose peer cannot be queued leaves the
    /// key of the room as it was.
    #[tokio::test]
    async fn a_join_whose_peer_cannot_be_queued_leaves_the_key_of_a_started_room() {
        let mut svc = test_service().await;
        let url = "neighbourhood://failed-add-peer-key";
        svc.start_room(url, "r", MAX_ROOM_CAPACITY).await.unwrap();
        let started = room_key(&svc, url).await.expect("the started room");

        let (tx, rx) = tokio::sync::mpsc::channel(1);
        drop(rx);
        Arc::get_mut(&mut svc).unwrap().server.command_tx = tx;
        let given = crate::sfu::SfuRoomKey::random();
        let result = svc
            .call_join(
                with_key(join_request(url, "did:a", "laptop", "k"), &given),
                held(),
            )
            .await;

        assert!(matches!(result, Err(SfuError::Failed(_))), "{result:?}");
        let after = room_key(&svc, url).await.expect("the started room stays");
        assert!(after.matches(&started), "the failed join left its key");
    }

    /// The caller's token is revoked while its join waits for the room: the
    /// join ends without touching the room. No session is added, the tab it
    /// would have replaced stays in the call and is not told, and the media
    /// loop gets no peer. A join the client merely stopped waiting for still
    /// completes (the tests above).
    #[tokio::test]
    async fn a_join_whose_token_is_revoked_while_it_waits_changes_nothing() {
        let mut svc = test_service().await;
        let url = "neighbourhood://revoked-join";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let p1 = join(&svc, url, "did:a", "laptop").await;
        drain(&mut events);

        let (tx, mut rx) = tokio::sync::mpsc::channel(8);
        Arc::get_mut(&mut svc).unwrap().server.command_tx = tx;
        let held = Arc::new(std::sync::atomic::AtomicBool::new(true));
        let request = keyed_request(&svc, url, "did:a", "laptop", "key-revoked").await;
        let barrier = svc.rooms.write().await;
        let second = tokio::spawn({
            let (svc, held) = (svc.clone(), held.clone());
            async move {
                svc.call_join(
                    request,
                    Arc::new(move |_| held.load(std::sync::atomic::Ordering::SeqCst)),
                )
                .await
            }
        });
        for _ in 0..20 {
            tokio::task::yield_now().await;
        }
        assert!(!second.is_finished(), "the join waits for the room");
        held.store(false, std::sync::atomic::Ordering::SeqCst);
        drop(barrier);

        let refused = second.await.unwrap().unwrap_err();
        assert!(matches!(refused, SfuError::Unauthorized(_)), "{refused:?}");
        assert_eq!(sessions(&svc, url).await, vec![(p1, "did:a".to_string())]);
        let commands = commands_within(&mut rx, std::time::Duration::from_millis(200)).await;
        assert!(commands.is_empty(), "the media loop got {commands:?}");
        let seen = drain(&mut events);
        assert!(published(&seen, Topic::SfuSessionReplaced, url).is_empty());
        assert!(published(&seen, Topic::SfuRoomRoster, url).is_empty());
    }

    /// A phone and a laptop: two participants, listed apart in the roster,
    /// and leaving on one leaves the other in the call.
    #[tokio::test]
    async fn the_same_did_on_another_device_joins_beside_it() {
        let svc = test_service().await;
        let url = "neighbourhood://two-devices";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let phone = join(&svc, url, "did:a", "phone").await;

        let mut both = vec![
            (laptop.clone(), "did:a".to_string()),
            (phone.clone(), "did:a".to_string()),
        ];
        both.sort();
        assert_eq!(sessions(&svc, url).await, both);
        let seen = drain(&mut events);
        assert!(published(&seen, Topic::SfuSessionReplaced, url).is_empty());
        let rosters = published(&seen, Topic::SfuRoomRoster, url);
        let listed: Vec<&str> = rosters.last().unwrap()["participants"]
            .as_array()
            .unwrap()
            .iter()
            .map(|p| p["participantId"].as_str().unwrap())
            .collect();
        assert_eq!(listed.len(), 2, "{rosters:?}");
        assert!(listed.contains(&laptop.as_str()) && listed.contains(&phone.as_str()));

        assert!(svc.call_leave(url, "r", "did:a", &phone).await.unwrap());
        assert_eq!(
            sessions(&svc, url).await,
            vec![(laptop, "did:a".to_string())]
        );
    }

    /// A call about a session acts on that session only: never on another
    /// session of the same DID, never on another DID's.
    #[tokio::test]
    async fn per_session_calls_touch_only_the_session_they_name() {
        let svc = test_service().await;
        let url = "neighbourhood://per-session";
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let phone = join(&svc, url, "did:a", "phone").await;
        let bobs = join(&svc, url, "did:b", "laptop").await;
        let everyone = sessions(&svc, url).await;

        // Someone else's session, or one that does not exist.
        for (did, pid) in [
            ("did:a", bobs.as_str()),
            ("did:b", laptop.as_str()),
            ("did:a", "P0"),
            ("did:a", ""),
        ] {
            assert!(
                !svc.call_leave(url, "r", did, pid).await.unwrap(),
                "{did} {pid}"
            );
            let answered = svc
                .call_answer_server_offer(url, "r", did, pid, "o1", "{}")
                .await;
            if pid == "P0" || pid.is_empty() {
                let refused = answered.unwrap_or_else(|_| panic!("{did} {pid}"));
                assert!(!refused.accepted, "{did} {pid}");
                assert_eq!(
                    refused.reason,
                    Some(SfuAnswerRefusal::UnknownSession),
                    "{did} {pid}"
                );
            } else {
                let err = answered.expect_err(&format!("{did} {pid}"));
                assert_eq!(err.status_code(), 403, "{did} {pid}: {err}");
                assert!(err.to_string().contains("another agent"), "{err}");
            }
            assert!(svc.call_restart_ice(url, "r", did, pid).await.is_err());
            // A session of another agent is an error. One that is not in
            // the room is not listed.
            let resumed = svc.call_resume(url, "r", did, pid).await;
            if pid == "P0" || pid.is_empty() {
                assert!(!resumed.unwrap().listed, "{did} {pid}");
            } else {
                let err = resumed.expect_err(&format!("{did} {pid}"));
                assert_eq!(err.status_code(), 403, "{did} {pid}: {err}");
                assert!(err.to_string().contains("another agent"), "{err}");
            }
            assert!(svc
                .add_ice_candidate(
                    url,
                    "r",
                    did,
                    pid,
                    "candidate:1 1 UDP 1 127.0.0.1 9 typ host"
                )
                .await
                .is_err());
            assert!(svc
                .call_set_quality_preference(url, "r", did, pid, "low")
                .await
                .is_err());
            assert!(svc
                .send_data(url, "r", did, pid, "chat", b"hi".to_vec(), false)
                .await
                .is_err());
        }
        assert_eq!(sessions(&svc, url).await, everyone);
        assert!(peers_with_preferences(&svc).await.is_empty());

        // The phone's own call reaches the phone, not the laptop.
        svc.call_set_quality_preference(url, "r", "did:a", &phone, "low")
            .await
            .unwrap();
        assert_eq!(peers_with_preferences(&svc).await, vec![phone.clone()]);
        assert!(svc.call_leave(url, "r", "did:a", &phone).await.unwrap());
        let mut rest = vec![(laptop, "did:a".to_string()), (bobs, "did:b".to_string())];
        rest.sort();
        assert_eq!(sessions(&svc, url).await, rest);
    }

    /// An ICE restart is offered to the session that asked for it only: not
    /// to the same agent's other device, and never for a session the caller
    /// does not own.
    #[tokio::test]
    async fn an_ice_restart_reaches_only_the_session_that_asked() {
        let svc = test_service().await;
        let url = "neighbourhood://restart-ice";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let replaced = join(&svc, url, "did:a", "phone").await;
        let phone = join(&svc, url, "did:a", "phone").await;
        let bobs = join(&svc, url, "did:b", "laptop").await;

        // The phone's replaced session is gone: its id restarts nothing.
        let refused = svc
            .call_restart_ice(url, "r", "did:a", &replaced)
            .await
            .unwrap_err();
        assert!(refused.contains("not in this call"), "{refused}");

        // Bob cannot restart Alice's laptop, nor Alice Bob's session.
        let refused = svc
            .call_restart_ice(url, "r", "did:b", &laptop)
            .await
            .unwrap_err();
        assert!(refused.contains("not in this call"), "{refused}");
        assert!(svc
            .call_restart_ice(url, "r", "did:a", &bobs)
            .await
            .is_err());
        assert!(svc
            .call_restart_ice("neighbourhood://no-such-room", "r", "did:a", &laptop)
            .await
            .is_err());

        assert!(svc
            .call_restart_ice(url, "r", "did:a", &phone)
            .await
            .unwrap());

        let mut offered = Vec::new();
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            loop {
                let seen = drain(&mut events);
                offered.extend(
                    published(&seen, Topic::SfuCallRenegotiationOffer, url)
                        .into_iter()
                        .map(|o| (o["participantId"].clone(), o["targetDid"].clone())),
                );
                if !offered.is_empty() {
                    return;
                }
                tokio::time::sleep(std::time::Duration::from_millis(5)).await;
            }
        })
        .await
        .expect("no restart offer in time");
        // A round trip: the media loop has handled every command sent so far,
        // so a stray offer to another session would have been published.
        svc.get_quality_preferences().await;
        tokio::time::sleep(std::time::Duration::from_millis(100)).await;
        offered.extend(
            published(&drain(&mut events), Topic::SfuCallRenegotiationOffer, url)
                .into_iter()
                .map(|o| (o["participantId"].clone(), o["targetDid"].clone())),
        );
        assert_eq!(
            offered,
            vec![(serde_json::json!(phone), serde_json::json!("did:a"))]
        );
    }

    /// `sfu.callResume` from the session's own agent sends its pending
    /// offer again at once (long before the 10 s resend) and the roster to
    /// that agent only. Another agent's resume of that session is refused,
    /// and so is a resume of a session that was replaced.
    #[tokio::test]
    async fn a_resume_sends_the_pending_offer_and_the_roster_to_its_session_only() {
        let svc = test_service().await;
        let url = "neighbourhood://resume";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let replaced = join(&svc, url, "did:a", "phone").await;
        let phone = join(&svc, url, "did:a", "phone").await;
        let bobs = join(&svc, url, "did:b", "laptop").await;

        let offers_to = |seen: &[Arc<crate::events::Event>]| -> Vec<(String, String, String)> {
            published(seen, Topic::SfuCallRenegotiationOffer, url)
                .into_iter()
                .map(|o| {
                    (
                        o["participantId"].as_str().unwrap().to_string(),
                        o["offerId"].as_str().unwrap().to_string(),
                        o["sdpOffer"].as_str().unwrap().to_string(),
                    )
                })
                .collect()
        };
        async fn settle(
            svc: &SfuService,
            events: &mut tokio::sync::broadcast::Receiver<Arc<crate::events::Event>>,
        ) -> Vec<Arc<crate::events::Event>> {
            // A round trip: the media loop has handled every command sent so far.
            svc.get_quality_preferences().await;
            tokio::time::sleep(std::time::Duration::from_millis(100)).await;
            drain(events)
        }

        // An ICE restart gives the laptop a pending offer.
        svc.call_restart_ice(url, "r", "did:a", &laptop)
            .await
            .unwrap();
        let mut pending = Vec::new();
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            while pending.is_empty() {
                pending = offers_to(&drain(&mut events));
                tokio::time::sleep(std::time::Duration::from_millis(5)).await;
            }
        })
        .await
        .expect("no restart offer in time");
        assert_eq!(pending.len(), 1);
        assert_eq!(pending[0].0, laptop);
        settle(&svc, &mut events).await;

        // Another agent's session is an error. A replaced session, and a
        // room that does not exist, return false. None of them sends.
        for (did, pid, room_url, missing) in [
            ("did:b", laptop.as_str(), url, false),
            ("did:a", replaced.as_str(), url, true),
            ("did:a", bobs.as_str(), url, false),
            (
                "did:a",
                laptop.as_str(),
                "neighbourhood://no-such-room",
                true,
            ),
        ] {
            let resumed = svc.call_resume(room_url, "r", did, pid).await;
            if missing {
                assert!(!resumed.unwrap().listed, "{did} {pid} {room_url}");
            } else {
                let err = resumed.expect_err(&format!("{did} {pid} {room_url}"));
                assert_eq!(err.status_code(), 403, "{err}");
                assert!(err.to_string().contains("another agent"), "{err}");
            }
        }
        let seen = settle(&svc, &mut events).await;
        assert!(
            offers_to(&seen).is_empty(),
            "a refused resume sends nothing"
        );
        assert!(published(&seen, Topic::SfuRoomRoster, url).is_empty());

        // The laptop's own resume: the same offer at once, and the roster.
        let asked = std::time::Instant::now();
        let reply = svc.call_resume(url, "r", "did:a", &laptop).await.unwrap();
        assert!(reply.listed);
        assert_eq!(
            reply.offer.as_ref().map(|offer| offer.offer_id.as_str()),
            Some(pending[0].1.as_str())
        );
        let seen = settle(&svc, &mut events).await;
        assert!(asked.elapsed() < std::time::Duration::from_secs(5));
        assert_eq!(offers_to(&seen), pending);
        let rosters: Vec<_> = seen
            .iter()
            .filter(|e| e.topic == Topic::SfuRoomRoster && e.payload["neighbourhoodUrl"] == url)
            .collect();
        assert_eq!(rosters.len(), 1);
        assert!(matches!(
            &rosters[0].audience,
            crate::events::Audience::Dids(dids) if dids == &vec!["did:a".to_string()]
        ));
        let mut listed: Vec<String> = rosters[0].payload["participants"]
            .as_array()
            .unwrap()
            .iter()
            .map(|p| p["participantId"].as_str().unwrap().to_string())
            .collect();
        listed.sort();
        let mut everyone = vec![laptop.clone(), phone.clone(), bobs.clone()];
        everyone.sort();
        assert_eq!(listed, everyone);

        // The phone has no pending offer: its resume sends the roster only.
        let reply = svc.call_resume(url, "r", "did:a", &phone).await.unwrap();
        assert!(reply.listed);
        assert!(reply.offer.is_none());
        let seen = settle(&svc, &mut events).await;
        assert!(offers_to(&seen).is_empty());
        assert_eq!(published(&seen, Topic::SfuRoomRoster, url).len(), 1);
    }

    /// A room that is not there, or a session that is not in it, is not an
    /// error: `call_resume` is not listed and sends nothing. A session of
    /// another agent is an error. A session that is still joined is listed.
    #[tokio::test]
    async fn call_resume_is_false_when_the_room_or_the_session_is_gone() {
        let svc = test_service().await;
        let url = "neighbourhood://resume-missing";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let replaced = join(&svc, url, "did:a", "phone").await;
        let _phone = join(&svc, url, "did:a", "phone").await;
        let bobs = join(&svc, url, "did:b", "laptop").await;
        let _ = drain(&mut events);

        assert!(
            !svc.call_resume("neighbourhood://no-such-room", "r", "did:a", &laptop)
                .await
                .unwrap()
                .listed
        );
        assert!(
            !svc.call_resume(url, "r", "did:a", &replaced)
                .await
                .unwrap()
                .listed
        );
        assert!(
            !svc.call_resume(url, "r", "did:a", "P0")
                .await
                .unwrap()
                .listed
        );

        let err = svc.call_resume(url, "r", "did:a", &bobs).await.unwrap_err();
        assert_eq!(err.status_code(), 403, "{err}");
        assert!(err.to_string().contains("another agent"), "{err}");
        let err = svc
            .call_resume(url, "r", "did:b", &laptop)
            .await
            .unwrap_err();
        assert_eq!(err.status_code(), 403, "{err}");
        assert!(err.to_string().contains("another agent"), "{err}");

        let seen = drain(&mut events);
        assert!(
            published(&seen, Topic::SfuRoomRoster, url).is_empty(),
            "a resume that is not the caller's session sends no roster"
        );
        assert!(published(&seen, Topic::SfuCallRenegotiationOffer, url).is_empty());

        assert!(
            svc.call_resume(url, "r", "did:a", &laptop)
                .await
                .unwrap()
                .listed
        );
    }

    /// A restarted process must not give a new device the id an old client
    /// still holds. That client's resume is not listed: the id names no
    /// session of this process. `call_join` mints the id; the session key
    /// stays fixed so the helper's extra `ParticipantId::next` cannot move it.
    #[tokio::test]
    async fn an_old_clients_resume_after_a_restart_is_not_listed() {
        crate::sfu::room::restart_process_ids();
        let first = test_service().await;
        let url = "neighbourhood://id-restart";
        let old = first
            .call_join(join_request(url, "did:a", "laptop", "session-kept"), held())
            .await
            .unwrap()
            .session
            .participant_id;
        crate::sfu::room::restart_process_ids();
        let second = test_service().await;
        let fresh = second
            .call_join(join_request(url, "did:a", "phone", "session-kept"), held())
            .await
            .unwrap()
            .session
            .participant_id;
        let resumed = second.call_resume(url, "r", "did:a", &old).await.unwrap();
        assert!(
            !resumed.listed,
            "an old client's resume after a restart was listed (old {old}, new {fresh})"
        );
    }

    /// A roster published while one session still has an unanswered offer
    /// lists every session that is still joined, including that one.
    #[tokio::test]
    async fn a_published_roster_lists_every_session_still_joined() {
        let svc = test_service().await;
        let url = "neighbourhood://roster-complete";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let phone = join(&svc, url, "did:a", "phone").await;

        svc.call_restart_ice(url, "r", "did:a", &laptop)
            .await
            .unwrap();
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            loop {
                let seen = drain(&mut events);
                if published(&seen, Topic::SfuCallRenegotiationOffer, url)
                    .iter()
                    .any(|offer| offer["participantId"] == laptop)
                {
                    return;
                }
                tokio::time::sleep(std::time::Duration::from_millis(5)).await;
            }
        })
        .await
        .expect("the laptop's offer was not published");

        let bob = join(&svc, url, "did:b", "phone").await;
        let seen = drain(&mut events);
        let rosters = published(&seen, Topic::SfuRoomRoster, url);
        let mut listed = roster_ids(rosters.last().expect("bob's join publishes a roster"));
        let mut everyone = vec![laptop.clone(), phone.clone(), bob.clone()];
        everyone.sort();
        listed.sort();
        assert_eq!(
            listed, everyone,
            "a roster published while an offer is unanswered lists every joined session"
        );

        assert!(
            svc.call_resume(url, "r", "did:a", &laptop)
                .await
                .unwrap()
                .listed
        );
        svc.get_quality_preferences().await;
        tokio::time::sleep(std::time::Duration::from_millis(100)).await;
        let seen = drain(&mut events);
        let rosters = published(&seen, Topic::SfuRoomRoster, url);
        assert_eq!(rosters.len(), 1);
        let mut listed = roster_ids(&rosters[0]);
        listed.sort();
        assert_eq!(listed, everyone);

        assert!(svc.call_leave(url, "r", "did:b", &bob).await.unwrap());
        let seen = drain(&mut events);
        let rosters = published(&seen, Topic::SfuRoomRoster, url);
        let mut listed = roster_ids(rosters.last().expect("bob's leave publishes a roster"));
        listed.sort();
        let mut staying = vec![laptop, phone];
        staying.sort();
        assert_eq!(listed, staying);
    }

    fn roster_ids(roster: &serde_json::Value) -> Vec<String> {
        roster["participants"]
            .as_array()
            .unwrap()
            .iter()
            .map(|participant| participant["participantId"].as_str().unwrap().to_string())
            .collect()
    }

    /// The answer's value is the event loop's, after it has applied it. A
    /// wrong id is `stale`. A session that is not in the room is
    /// `unknown-session`. Neither is an error. Another agent's session is 403.
    #[tokio::test]
    async fn an_answer_reply_comes_from_the_event_loop() {
        let svc = test_service().await;
        let url = "neighbourhood://answer-reply";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;

        let missing = svc
            .call_answer_server_offer(url, "r", "did:a", "P0", "o1", "{}")
            .await
            .unwrap();
        assert_eq!(
            missing,
            SfuAnswerResult::refused(SfuAnswerRefusal::UnknownSession)
        );

        let forbidden = svc
            .call_answer_server_offer(url, "r", "did:b", &laptop, "o1", "{}")
            .await
            .unwrap_err();
        assert_eq!(forbidden.status_code(), 403, "{forbidden}");
        assert!(
            forbidden.to_string().contains("another agent"),
            "{forbidden}"
        );

        svc.call_restart_ice(url, "r", "did:a", &laptop)
            .await
            .unwrap();
        let mut offer_id = String::new();
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            while offer_id.is_empty() {
                for offer in published(&drain(&mut events), Topic::SfuCallRenegotiationOffer, url) {
                    if offer["participantId"] == laptop {
                        offer_id = offer["offerId"].as_str().unwrap().to_string();
                    }
                }
                if offer_id.is_empty() {
                    tokio::time::sleep(std::time::Duration::from_millis(5)).await;
                }
            }
        })
        .await
        .expect("no restart offer in time");

        let stale = svc
            .call_answer_server_offer(url, "r", "did:a", &laptop, "o-not-this", "{}")
            .await
            .unwrap();
        assert_eq!(stale, SfuAnswerResult::refused(SfuAnswerRefusal::Stale));

        // The id matches and the SDP does not parse: still a reply, and the
        // offer stays pending for a real answer.
        let garbage = svc
            .call_answer_server_offer(url, "r", "did:a", &laptop, &offer_id, "not-json")
            .await
            .unwrap();
        assert_eq!(garbage, SfuAnswerResult::refused(SfuAnswerRefusal::Stale));
        assert!(sessions(&svc, url)
            .await
            .iter()
            .any(|(id, _)| id == &laptop));
    }

    /// `call_resume` answers with the pending offer and the room's sessions,
    /// and still publishes both. A room that is gone, and a peer the loop
    /// has dropped, are `{ listed: false }` and publish nothing.
    #[tokio::test]
    async fn a_resume_reply_lists_the_pending_offer_and_the_roster() {
        let svc = test_service().await;
        let url = "neighbourhood://resume-reply";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let phone = join(&svc, url, "did:a", "phone").await;

        svc.call_restart_ice(url, "r", "did:a", &laptop)
            .await
            .unwrap();
        let mut pending_id = String::new();
        let mut pending_sdp = String::new();
        tokio::time::timeout(std::time::Duration::from_secs(5), async {
            while pending_id.is_empty() {
                for offer in published(&drain(&mut events), Topic::SfuCallRenegotiationOffer, url) {
                    if offer["participantId"] == laptop {
                        pending_id = offer["offerId"].as_str().unwrap().to_string();
                        pending_sdp = offer["sdpOffer"].as_str().unwrap().to_string();
                    }
                }
                if pending_id.is_empty() {
                    tokio::time::sleep(std::time::Duration::from_millis(5)).await;
                }
            }
        })
        .await
        .expect("no restart offer in time");
        let _ = drain(&mut events);

        let reply = svc.call_resume(url, "r", "did:a", &laptop).await.unwrap();
        assert!(reply.listed);
        let offer = reply.offer.expect("the pending offer is in the reply");
        assert_eq!(offer.offer_id, pending_id);
        assert_eq!(offer.sdp_offer, pending_sdp);
        assert_eq!(offer.participant_id, laptop);
        let mut replied: Vec<String> = reply
            .roster
            .expect("a listed resume names the sessions")
            .participants
            .iter()
            .map(|p| p.participant_id.clone())
            .collect();
        replied.sort();
        let mut everyone = vec![laptop.clone(), phone.clone()];
        everyone.sort();
        assert_eq!(replied, everyone);

        svc.get_quality_preferences().await;
        tokio::time::sleep(std::time::Duration::from_millis(100)).await;
        let seen = drain(&mut events);
        let offers = published(&seen, Topic::SfuCallRenegotiationOffer, url);
        assert_eq!(offers.len(), 1);
        assert_eq!(offers[0]["offerId"], pending_id);
        let rosters = published(&seen, Topic::SfuRoomRoster, url);
        assert_eq!(rosters.len(), 1);
        let mut listed = roster_ids(&rosters[0]);
        listed.sort();
        assert_eq!(listed, everyone);

        let gone = svc
            .call_resume("neighbourhood://no-such-room", "r", "did:a", &laptop)
            .await
            .unwrap();
        assert!(!gone.listed);
        assert!(gone.offer.is_none());
        assert!(gone.roster.is_none());

        svc.server
            .command_tx
            .send(SfuCommand::RemovePeer(
                ParticipantId::parse(&laptop).unwrap(),
            ))
            .await
            .unwrap();
        svc.get_quality_preferences().await;
        let _ = drain(&mut events);
        let dropped = svc.call_resume(url, "r", "did:a", &laptop).await.unwrap();
        assert!(!dropped.listed);
        assert!(dropped.roster.is_none());
        svc.get_quality_preferences().await;
        tokio::time::sleep(std::time::Duration::from_millis(100)).await;
        let seen = drain(&mut events);
        assert!(
            published(&seen, Topic::SfuRoomRoster, url).is_empty(),
            "a session the loop has dropped publishes no roster"
        );
    }

    fn revision_of(roster: &serde_json::Value) -> u64 {
        roster["revision"]
            .as_u64()
            .unwrap_or_else(|| panic!("roster has no revision: {roster}"))
    }

    /// Two publishes of one room carry increasing revisions. The first
    /// publish of a room is revision 1.
    #[tokio::test]
    async fn two_roster_publishes_carry_increasing_revisions() {
        let svc = test_service().await;
        let url = "neighbourhood://roster-revision";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        join(&svc, url, "did:a", "laptop").await;
        let first = revision_of(&next_roster_event(&mut events, url).await.payload);
        join(&svc, url, "did:b", "phone").await;
        let second = revision_of(&next_roster_event(&mut events, url).await.payload);
        assert_eq!(first, 1, "the first publish of a room is revision 1");
        assert!(
            second > first,
            "two publishes: revision {first} then {second}"
        );
    }

    /// A resume reply carries the revision of the roster event it just
    /// published. A later publish is newer, so a client that already has
    /// that event drops the reply.
    #[tokio::test]
    async fn a_resume_reply_carries_the_rooms_current_roster_revision() {
        let svc = test_service().await;
        let url = "neighbourhood://resume-revision";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let _ = next_roster_event(&mut events, url).await;
        join(&svc, url, "did:b", "phone").await;
        let before = revision_of(&next_roster_event(&mut events, url).await.payload);

        let reply = svc.call_resume(url, "r", "did:a", &laptop).await.unwrap();
        let reply_revision = reply
            .roster
            .expect("a listed resume names the sessions")
            .revision;
        let published = revision_of(&next_roster_event(&mut events, url).await.payload);
        assert_eq!(
            reply_revision, published,
            "the resume reply is older than the roster event a client may already have"
        );
        assert!(
            reply_revision > before,
            "resume published revision {reply_revision}, the room was already at {before}"
        );

        join(&svc, url, "did:c", "laptop").await;
        let later = revision_of(&next_roster_event(&mut events, url).await.payload);
        assert!(
            later > reply_revision,
            "a client that already has revision {later} drops the resume reply at {reply_revision}"
        );
    }

    /// The deadline covers the enqueue. A full command queue, which nobody
    /// drains, is 408 inside that deadline for both RPCs that wait on the loop.
    #[tokio::test]
    async fn a_full_command_queue_is_408_within_the_deadline() {
        let mut svc = test_service().await;
        let url = "neighbourhood://full-queue";
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let deadline = Duration::from_millis(200);
        svc.set_loop_reply_timeout(deadline);

        // Capacity one, already full, and held open so the send waits
        // instead of failing because the channel closed.
        let (tx, _held) = tokio::sync::mpsc::channel(1);
        tx.send(SfuCommand::RemovePeer(ParticipantId::next()))
            .await
            .unwrap();
        Arc::get_mut(&mut svc).unwrap().server.command_tx = tx;

        let answer = svc.call_answer_server_offer(url, "r", "did:a", &laptop, "o1", "{}");
        assert_408_within_deadline("callAnswerServerOffer", deadline, answer).await;
        let resume = svc.call_resume(url, "r", "did:a", &laptop);
        assert_408_within_deadline("callResume", deadline, resume).await;
    }

    /// A join holds the rooms write lock while its `AddPeer` waits on a full
    /// command queue. Answer and resume used to wait on that lock before
    /// their deadline started, so they hung past it. Both are 408 inside the
    /// deadline, and the join is the one holding the lock.
    #[tokio::test]
    async fn a_join_holding_the_room_lock_is_408_within_the_deadline() {
        let mut svc = test_service().await;
        let url = "neighbourhood://room-lock";
        let laptop = join(&svc, url, "did:a", "laptop").await;
        let deadline = Duration::from_millis(200);
        svc.set_loop_reply_timeout(deadline);

        let (tx, _held) = tokio::sync::mpsc::channel(1);
        tx.send(SfuCommand::RemovePeer(ParticipantId::next()))
            .await
            .unwrap();
        Arc::get_mut(&mut svc)
            .expect("the test service is not shared yet")
            .server
            .command_tx = tx;

        // The join queues behind this guard, then takes the write lock and
        // blocks on the full send. The RPCs start only once that has happened,
        // so a 408 from the full queue alone cannot pass the test.
        let request = keyed_request(&svc, url, "did:b", "phone", "key-room-lock").await;
        let gate = svc.rooms.write().await;
        let svc_join = Arc::clone(&svc);
        let join_task = tokio::spawn(async move { svc_join.call_join(request, held()).await });
        tokio::task::yield_now().await;
        assert!(
            !join_task.is_finished(),
            "the join ran before the lock was free"
        );
        drop(gate);

        // Wait until the join is the one holding the write lock. A free lock
        // returns at once, so a fixed number of tries can end before SDP
        // setup reaches it. Two misses in a row: one slow poll on a loaded
        // host is not the join.
        let probe_until = tokio::time::Instant::now() + Duration::from_secs(2);
        let mut join_holds_write = false;
        let mut misses = 0;
        while tokio::time::Instant::now() < probe_until {
            if join_task.is_finished() {
                panic!("join finished before blocking: {:?}", join_task.await);
            }
            match tokio::time::timeout(Duration::from_millis(30), svc.rooms.write()).await {
                Ok(guard) => {
                    misses = 0;
                    drop(guard);
                    tokio::task::yield_now().await;
                }
                Err(_) => {
                    misses += 1;
                    if misses == 2 {
                        join_holds_write = true;
                        break;
                    }
                }
            }
        }
        assert!(join_holds_write, "the join never held the room lock");

        let answer = svc.call_answer_server_offer(url, "r", "did:a", &laptop, "o1", "{}");
        assert_408_within_deadline("callAnswerServerOffer", deadline, answer).await;
        let resume = svc.call_resume(url, "r", "did:a", &laptop);
        assert_408_within_deadline("callResume", deadline, resume).await;
        join_task.abort();
    }

    async fn assert_408_within_deadline<T: std::fmt::Debug>(
        label: &str,
        deadline: Duration,
        call: impl std::future::Future<Output = Result<T, SfuError>>,
    ) {
        let started = std::time::Instant::now();
        let returned = tokio::time::timeout(Duration::from_secs(2), call).await;
        let result = returned
            .unwrap_or_else(|_| panic!("{label}: the RPC did not return within the deadline"));
        let err = result.unwrap_err();
        assert_eq!(err.status_code(), 408, "{label}: {err}");
        assert!(err.to_string().contains("did not answer"), "{label}: {err}");
        let elapsed = started.elapsed();
        assert!(elapsed < Duration::from_secs(2), "{label} took {elapsed:?}");
        assert!(
            elapsed + Duration::from_millis(50) >= deadline,
            "{label} returned in {elapsed:?}, before the {deadline:?} deadline"
        );
    }

    /// The deadline elapses when the loop keeps the reply and never sends it.
    /// A dropped sender is the other 408, and it does not wait.
    #[tokio::test]
    async fn a_loop_that_holds_the_reply_is_408_when_the_deadline_elapses() {
        let (cmd_tx, _cmd_rx) = tokio::sync::mpsc::channel(1);
        let (reply_tx, reply_rx) = tokio::sync::oneshot::channel::<SfuAnswerResult>();
        let deadline = Duration::from_millis(200);
        let started = std::time::Instant::now();
        let err = send_and_await(deadline, cmd_tx.send(SfuCommand::Shutdown), reply_rx)
            .await
            .unwrap_err();
        let elapsed = started.elapsed();
        assert_eq!(err.status_code(), 408, "{err}");
        assert!(err.to_string().contains("did not answer"), "{err}");
        assert!(
            elapsed + Duration::from_millis(50) >= deadline,
            "returned in {elapsed:?}, before the deadline"
        );
        assert!(elapsed < Duration::from_secs(2), "took {elapsed:?}");
        drop(reply_tx);
    }

    /// A reply channel the loop closed is 408, without waiting out the timeout.
    #[tokio::test]
    async fn a_loop_that_does_not_answer_is_408() {
        let (tx, rx) = tokio::sync::oneshot::channel::<SfuAnswerResult>();
        drop(tx);
        let err = loop_reply(rx).await.unwrap_err();
        assert_eq!(err.status_code(), 408, "{err}");
        assert!(err.to_string().contains("did not answer"), "{err}");
    }

    #[tokio::test]
    async fn a_join_names_its_device_and_its_session_key() {
        let svc = test_service().await;
        let url = "neighbourhood://device";
        for bad in [String::new(), "d".repeat(MAX_DEVICE_ID_LEN + 1)] {
            let cases = [
                (bad.as_str(), "k", "deviceId"),
                ("d", bad.as_str(), "sessionKey"),
            ];
            for (device, key, field) in cases {
                let refused = svc
                    .call_join(join_request(url, "did:a", device, key), held())
                    .await
                    .unwrap_err();
                assert!(
                    matches!(&refused, SfuError::Failed(m) if m.contains(field)),
                    "{refused:?}"
                );
            }
        }
        assert!(sessions(&svc, url).await.is_empty());
        // The limit counts characters: 128 four-byte characters are 512 bytes and allowed.
        let long = "🎧".repeat(MAX_DEVICE_ID_LEN);
        svc.call_join(join_request(url, "did:a", &long, &long), held())
            .await
            .unwrap();
    }

    /// Tab A (key K1) is replaced by tab B (K2) and misses the notice. Its
    /// rebuild joins with K1 again: refused as replaced, and tab B keeps the
    /// call, untold. Tab B's own rebuild (K2) still replaces its session.
    #[tokio::test]
    async fn a_replaced_tab_cannot_take_the_call_back() {
        let svc = test_service().await;
        let url = "neighbourhood://take-back";
        let join_keyed = |key: &'static str| {
            let svc = svc.clone();
            async move {
                let request = keyed_request(&svc, url, "did:a", "phone", key).await;
                svc.call_join(request, held())
                    .await
                    .map(|s| s.session.participant_id)
            }
        };
        let a = join_keyed("K1").await.unwrap();
        let b = join_keyed("K2").await.unwrap();
        assert_ne!(a, b);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let refused = join_keyed("K1").await.unwrap_err();
        assert!(matches!(refused, SfuError::Replaced(_)), "{refused:?}");
        assert_eq!(
            sessions(&svc, url).await,
            vec![(b.clone(), "did:a".to_string())]
        );
        let seen = drain(&mut events);
        assert!(
            published(&seen, Topic::SfuSessionReplaced, url).is_empty(),
            "tab B was told it was replaced"
        );

        let b2 = join_keyed("K2").await.unwrap();
        assert_eq!(sessions(&svc, url).await, vec![(b2, "did:a".to_string())]);
        let replaced = published(&drain(&mut events), Topic::SfuSessionReplaced, url);
        assert_eq!(replaced.len(), 1, "{replaced:?}");
        assert_eq!(replaced[0]["participantId"], b.as_str());
    }

    /// The DIDs in each open room of `url`, sorted.
    async fn dids_by_room(svc: &SfuService, url: &str) -> Vec<Vec<String>> {
        let mut rooms: Vec<Vec<String>> = svc
            .list_rooms()
            .await
            .into_iter()
            .filter(|r| r.neighbourhood_url == url)
            .map(|r| {
                let mut dids: Vec<String> =
                    r.participants.into_iter().map(|p| p.agent_did).collect();
                dids.sort();
                dids
            })
            .collect();
        rooms.sort();
        rooms
    }

    fn with_key(join: SfuJoin, key: &crate::sfu::SfuRoomKey) -> SfuJoin {
        SfuJoin {
            room_key: Some(key.clone()),
            ..join
        }
    }

    /// A key reaches its room and no other one: a join without a key, or
    /// with a key no room has, gets a room of its own.
    #[tokio::test]
    async fn a_join_reaches_a_room_only_with_its_key() {
        let svc = test_service().await;
        let url = "neighbourhood://room-key";
        let a = svc
            .call_join(join_request(url, "did:a", "laptop", "ka"), held())
            .await
            .unwrap();
        let a_instance = a.session.room_instance.clone();
        let a_key = a.room_key.unwrap();

        let b = svc
            .call_join(join_request(url, "did:b", "phone", "kb"), held())
            .await
            .unwrap();
        assert_ne!(b.session.room_instance, a_instance);
        assert!(b.session.stream_mapping.is_empty(), "b reached a's room");
        let b_key = b.room_key.unwrap();
        assert!(!a_key.matches(&b_key), "two rooms share a key");

        let other = crate::sfu::SfuRoomKey::from("0".repeat(64));
        let c = svc
            .call_join(
                with_key(join_request(url, "did:c", "tab", "kc"), &other),
                held(),
            )
            .await
            .unwrap();
        assert!(c.session.stream_mapping.is_empty(), "c reached a room");
        assert!(c.room_key.unwrap().matches(&other));

        for (did, key, instance) in [
            ("did:d", &a_key, a_instance),
            ("did:e", &b_key, b.session.room_instance.clone()),
            ("did:f", &other, c.session.room_instance.clone()),
        ] {
            let joined = svc
                .call_join(with_key(join_request(url, did, "tab", did), key), held())
                .await
                .unwrap();
            assert_eq!(joined.session.room_instance, instance);
            assert!(joined.room_key.unwrap().matches(key));
        }
        assert_eq!(
            dids_by_room(&svc, url).await,
            vec![
                vec!["did:a", "did:d"],
                vec!["did:b", "did:e"],
                vec!["did:c", "did:f"]
            ]
        );
    }

    /// The key outlives its room: the agents that hold it meet again after
    /// the room closed, or the service started again, with no executor that
    /// kept it.
    #[tokio::test]
    async fn the_holders_of_a_key_meet_again_after_the_service_restarted() {
        let first = test_service().await;
        let url = "neighbourhood://room-key-restart";
        let key = first
            .call_join(join_request(url, "did:a", "laptop", "ka"), held())
            .await
            .unwrap()
            .room_key
            .unwrap();
        let restarted = test_service().await;
        for (did, session) in [("did:b", "kb"), ("did:a", "ka")] {
            let joined = restarted
                .call_join(
                    with_key(join_request(url, did, "phone", session), &key),
                    held(),
                )
                .await
                .unwrap();
            assert!(joined.room_key.unwrap().matches(&key));
        }
        assert_eq!(
            dids_by_room(&restarted, url).await,
            vec![vec!["did:a", "did:b"]]
        );
    }

    /// A room that `start_room` opened is taken by the first join without a
    /// key; the next one gets a room of its own.
    #[tokio::test]
    async fn the_first_join_without_a_key_takes_a_started_room() {
        let svc = test_service().await;
        let url = "neighbourhood://room-key-start";
        svc.start_room(url, "r", MAX_ROOM_CAPACITY).await.unwrap();
        svc.start_room(url, "r", MAX_ROOM_CAPACITY).await.unwrap();
        let a = svc
            .call_join(join_request(url, "did:a", "laptop", "ka"), held())
            .await
            .unwrap();
        assert_eq!(dids_by_room(&svc, url).await, vec![vec!["did:a"]]);
        let b = svc
            .call_join(join_request(url, "did:b", "phone", "kb"), held())
            .await
            .unwrap();
        assert_ne!(b.session.room_instance, a.session.room_instance);
    }

    /// A join that the room rules refuse opens no room.
    #[tokio::test]
    async fn a_refused_join_leaves_no_room() {
        let svc = test_service().await;
        let url = "neighbourhood://room-key-refused";
        for device in 0..crate::sfu::room::MAX_DEVICES_PER_DID {
            let device = format!("device-{device}");
            svc.call_join(join_request(url, "did:a", &device, &device), held())
                .await
                .unwrap();
        }
        let open = svc.rooms.read().await.list_rooms().len();

        let refused = svc
            .call_join(join_request(url, "did:a", "one-more", "k"), held())
            .await;
        assert!(refused.is_err(), "{:?}", refused.map(|r| r.session));
        assert_eq!(svc.rooms.read().await.list_rooms().len(), open);
    }

    /// A join that is refused does not leave its key on a room that was
    /// started ahead of its first join.
    #[tokio::test]
    async fn a_refused_join_leaves_no_key_on_a_started_room() {
        let svc = test_service().await;
        let url = "neighbourhood://started-key";
        let join = |did: &str, device: &str, key: &str| join_request(url, did, device, key);
        // Two rooms of the name; alice's devices fill her limit in the
        // second, and the first goes with its last session.
        let first = svc
            .call_join(join("did:b", "laptop", "kb"), held())
            .await
            .unwrap();
        let second = svc
            .call_join(join("did:a", "device-0", "k0"), held())
            .await
            .unwrap();
        let second_key = second
            .room_key
            .clone()
            .expect("a join names its room's key");
        for device in 1..crate::sfu::room::MAX_DEVICES_PER_DID {
            svc.call_join(
                with_key(
                    join("did:a", &format!("device-{device}"), &format!("k{device}")),
                    &second_key,
                ),
                held(),
            )
            .await
            .unwrap();
        }
        svc.call_leave(url, "r", "did:b", &first.session.participant_id)
            .await
            .unwrap();
        svc.start_room(url, "r", crate::sfu::MAX_ROOM_CAPACITY)
            .await
            .unwrap();

        let refused_key = crate::sfu::SfuRoomKey::from("0".repeat(64));
        let refused = svc
            .call_join(
                with_key(join("did:a", "one-more", "k"), &refused_key),
                held(),
            )
            .await;
        assert!(refused.is_err(), "a device over the limit is refused");

        let next = svc
            .call_join(join("did:d", "laptop", "kd"), held())
            .await
            .unwrap();
        assert!(
            next.room_key != Some(refused_key),
            "the refused join's key opens the room"
        );
    }

    /// Every room has a public instance of its own for its lifetime: two rooms
    /// of one service differ, a name opened again is another room, and the
    /// roster that tells the last session it left names the room it left.
    #[tokio::test]
    async fn every_room_has_an_instance_of_its_own_for_its_lifetime() {
        let svc = test_service().await;
        let url = "neighbourhood://room-instance";
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let join_room = |name: &str| {
            let mut join = join_request(url, "did:a", "laptop", "ka");
            join.room.room_name = name.into();
            svc.call_join(join, held())
        };
        let first = join_room("r").await.unwrap().session;
        let other = join_room("other").await.unwrap().session;
        assert_ne!(first.room_instance, other.room_instance);

        drain(&mut events);
        assert!(svc
            .call_leave(url, "r", "did:a", &first.participant_id)
            .await
            .unwrap());
        let departure = published(&drain(&mut events), Topic::SfuRoomRoster, url);
        assert_eq!(departure[0]["roomInstance"], first.room_instance.as_str());

        let again = join_room("r").await.unwrap().session;
        assert_ne!(again.room_instance, first.room_instance);
    }

    /// Two joins without a key at the same moment are both served, each in a
    /// room of its own with its own key.
    #[tokio::test]
    async fn two_joins_without_a_key_at_once_are_both_served() {
        let svc = test_service().await;
        let url = "neighbourhood://room-key-race";
        let (a, b) = tokio::join!(
            svc.call_join(join_request(url, "did:a", "laptop", "ka"), held()),
            svc.call_join(join_request(url, "did:b", "phone", "kb"), held()),
        );
        let (a, b) = (a.unwrap(), b.unwrap());
        assert!(!a.room_key.unwrap().matches(&b.room_key.unwrap()));
        assert_eq!(
            dids_by_room(&svc, url).await,
            vec![vec!["did:a"], vec!["did:b"]]
        );
    }

    /// A neighbourhood at its limit of room names still opens a further room of
    /// a name it has, so joins at the same moment are never refused for it.
    #[tokio::test]
    async fn a_further_room_of_a_name_does_not_count_against_the_room_limit() {
        let svc = test_service().await;
        let url = "neighbourhood://room-limit";
        for n in 1..MAX_ROOMS_PER_NEIGHBOURHOOD {
            svc.start_room(url, &format!("other-{n}"), 4).await.unwrap();
        }
        for (did, device) in [("did:a", "laptop"), ("did:b", "phone")] {
            svc.call_join(join_request(url, did, device, did), held())
                .await
                .unwrap();
        }
        let refused = svc.start_room(url, "one-more", 4).await.unwrap_err();
        assert!(refused.contains("already has"), "{refused}");
    }

    /// The requests about a session in a further room act on that room.
    #[tokio::test]
    async fn a_session_in_a_further_room_is_resumed_and_left_there() {
        let svc = test_service().await;
        let url = "neighbourhood://further-room";
        svc.call_join(join_request(url, "did:a", "laptop", "ka"), held())
            .await
            .unwrap();
        let b = svc
            .call_join(join_request(url, "did:b", "phone", "kb"), held())
            .await
            .unwrap()
            .session;
        let pid = b.participant_id.as_str();

        let resumed = svc.call_resume(url, "r", "did:b", pid).await.unwrap();
        assert!(resumed.listed);
        assert_eq!(resumed.room_instance, Some(b.room_instance));
        let listed: Vec<String> = resumed
            .roster
            .unwrap()
            .participants
            .into_iter()
            .map(|p| p.participant_id)
            .collect();
        assert_eq!(listed, vec![b.participant_id.clone()]);

        assert!(svc.call_leave(url, "r", "did:b", pid).await.unwrap());
        assert_eq!(dids_by_room(&svc, url).await, vec![vec!["did:a"]]);
    }

    /// Cascade nodes match rooms by neighbourhood and name, so a further room
    /// of a name is not announced: its sessions are not the first room's.
    #[tokio::test]
    async fn only_the_first_room_of_a_name_is_announced_to_the_cascade() {
        use super::super::gossip::signal::SignalGossip;

        let sent = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
        let record = sent.clone();
        let sender = Arc::new(move |_: Option<&str>, payload: &str| {
            record.lock().unwrap().push(payload.to_string());
            Ok::<(), String>(())
        });
        let svc = fresh_test_service_with(SignalGossip::new("did:node".into(), 8, sender)).await;
        let url = "neighbourhood://further-room-cascade";
        join(&svc, url, "did:a", "laptop").await;
        let first = sent.lock().unwrap().len();
        assert!(first > 0, "the first room is announced");

        let bob = svc
            .call_join(join_request(url, "did:b", "laptop", "kb"), held())
            .await
            .unwrap()
            .session
            .participant_id;
        assert_eq!(dids_by_room(&svc, url).await.len(), 2);
        assert!(svc.call_leave(url, "r", "did:b", &bob).await.unwrap());
        // One guard: a second lock in the message would deadlock a failure.
        let sent = sent.lock().unwrap().clone();
        assert_eq!(sent.len(), first, "{sent:?}");
        svc.shutdown().await;
    }

    /// One session per device holds across the rooms of a name: a join of the
    /// same device with another room's key moves it there, and it is told that
    /// the old session was replaced.
    #[tokio::test]
    async fn a_device_has_one_session_across_the_rooms_of_a_name() {
        let svc = test_service().await;
        let url = "neighbourhood://one-per-device";
        let first = svc
            .call_join(join_request(url, "did:a", "laptop", "tab-1"), held())
            .await
            .unwrap();
        let b = svc
            .call_join(join_request(url, "did:b", "phone", "kb"), held())
            .await
            .unwrap();
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let join = join_request(url, "did:a", "laptop", "tab-2");
        svc.call_join(with_key(join, &b.room_key.unwrap()), held())
            .await
            .unwrap();
        assert_eq!(dids_by_room(&svc, url).await, vec![vec!["did:a", "did:b"]]);
        let replaced = published(&drain(&mut events), Topic::SfuSessionReplaced, url);
        assert_eq!(replaced.len(), 1, "{replaced:?}");
        assert_eq!(
            replaced[0]["participantId"],
            first.session.participant_id.as_str()
        );
    }

    /// The production departure path publishes through the real event stream,
    /// not a fake SDK API that bypasses audience filtering. The departed
    /// session's DID receives the roster that no longer lists that session:
    /// when it was the agent's only session, when the room became empty, and
    /// when another device of the same agent stays in the room.
    #[tokio::test]
    async fn departed_session_receives_the_roster_without_itself() {
        use crate::agent::capabilities::NEIGHBOURHOOD_READ_CAPABILITY;
        use crate::agent::session::{Principal, Session};
        use crate::agent::AgentContext;
        use futures::StreamExt;

        let session = |did: &str, read: bool| {
            Arc::new(
                Session::for_test(Principal::Agent(AgentContext::managed(did.to_string())))
                    .with_did(did)
                    .with_caps(if read {
                        vec![NEIGHBOURHOOD_READ_CAPABILITY.clone()]
                    } else {
                        vec![]
                    }),
            )
        };
        let service = test_service().await;
        // Who stays in the room after P1 of did:departed goes.
        let stays: [Option<(&str, &str)>; 3] = [
            None,
            Some(("did:remaining", "device-r")),
            Some(("did:departed", "device-b")),
        ];
        for dead in [false, true] {
            for (case, stayer) in stays.iter().enumerate() {
                let room_id = RoomId::new("departure-delivery", format!("{dead}-{case}"));
                {
                    let mut rooms = service.rooms.write().await;
                    rooms.create_room(room_id.clone(), None).unwrap();
                    assert!(rooms
                        .add_session(
                            &room_id,
                            ParticipantId(1),
                            "did:departed",
                            "device-a",
                            "key-a"
                        )
                        .unwrap()
                        .is_empty());
                    if let Some((did, device)) = stayer {
                        assert!(rooms
                            .add_session(&room_id, ParticipantId(2), did, device, "key-r")
                            .unwrap()
                            .is_empty());
                    }
                }
                let departed = session("did:departed", true);
                let mut stream = crate::api::events_ws::build_event_stream(
                    departed.clone(),
                    crate::api::event_interest::watching_all(),
                    None,
                )
                .await;
                let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
                if dead {
                    service
                        .remove_dead_participant(super::super::server::DeadPeer {
                            room_id: room_id.clone(),
                            agent_did: "did:departed".into(),
                            participant_id: ParticipantId(1),
                            is_pipe: false,
                            reason: "drop",
                            healthy_stretch: false,
                        })
                        .await;
                } else {
                    assert!(service
                        .call_leave(
                            &room_id.neighbourhood_url,
                            &room_id.room_name,
                            "did:departed",
                            "P1"
                        )
                        .await
                        .unwrap());
                }
                // Tests in other threads publish on the same global pubsub and
                // stream: look for this room's roster, not the first event.
                let ours = |payload: &serde_json::Value| {
                    payload["neighbourhoodUrl"] == room_id.neighbourhood_url.as_str()
                        && payload["roomName"] == room_id.room_name.as_str()
                };
                let event = drain(&mut events)
                    .into_iter()
                    .find(|e| e.topic == Topic::SfuRoomRoster && ours(&e.payload))
                    .expect("the departure publishes the room's roster");
                assert!(
                    departed.may_receive(&event),
                    "departure must reach the removed DID"
                );
                assert!(!session("did:outsider", true).may_receive(&event));
                assert!(!session("did:departed", false).may_receive(&event));
                assert_eq!(
                    session("did:remaining", true).may_receive(&event),
                    matches!(stayer, Some(("did:remaining", _)))
                );
                let message = tokio::time::timeout(Duration::from_secs(1), async {
                    loop {
                        let message: serde_json::Value =
                            serde_json::from_str(&stream.next().await.unwrap()).unwrap();
                        if message["type"] == "sfu-room-roster" && ours(&message) {
                            break message;
                        }
                    }
                })
                .await
                .expect("departed session receives the real stream event");
                assert_eq!(
                    message["participants"],
                    match stayer {
                        None => serde_json::json!([]),
                        Some((did, _)) =>
                            serde_json::json!([{ "agentDid": did, "participantId": "P2" }]),
                    }
                );
            }
        }
        service.shutdown().await;
    }

    /// T6 race: a pipe renegotiation offer (the one that adds the sessions'
    /// tracks) sent before the gossip connection to the remote node exists
    /// used to be dropped, leaving a connected pipe with no media. It must
    /// reach the other node once that node listens.
    #[tokio::test]
    async fn a_pipe_offer_sent_before_the_gossip_connection_reaches_the_peer() {
        use super::super::gossip::tcp::{GossipPeer, TcpGossip};
        let free = || {
            std::net::TcpListener::bind("127.0.0.1:0")
                .unwrap()
                .local_addr()
                .unwrap()
        };
        let (addr_a, addr_b) = (free(), free());
        let gossip_a = TcpGossip::start(
            "did:a".into(),
            8,
            addr_a,
            vec![GossipPeer {
                did: "did:b".into(),
                addr: addr_b,
            }],
        )
        .await
        .unwrap();
        let svc = fresh_test_service_with(gossip_a).await;
        tokio::spawn(svc.clone().run_pipe_renegotiation_offer_bridge());
        // Let the bridge subscribe to the pipe bus.
        tokio::time::sleep(Duration::from_millis(100)).await;

        let room = "n:t6-offer-before-connect";
        super::super::pipe_bus::publish_offer(crate::sfu::types::SfuPipeRenegotiationOffer {
            remote_did: "did:b".into(),
            room_id: room.into(),
            sdp_offer: "{}".into(),
            track_mapping: vec![],
        });
        // The offer goes out while did:b does not listen yet.
        tokio::time::sleep(Duration::from_millis(700)).await;

        let gossip_b = TcpGossip::start(
            "did:b".into(),
            8,
            addr_b,
            vec![GossipPeer {
                did: "did:a".into(),
                addr: addr_a,
            }],
        )
        .await
        .unwrap();
        let mut rx = gossip_b.take_inbound().unwrap();
        let got = tokio::time::timeout(Duration::from_secs(3), async {
            loop {
                match rx.recv().await {
                    Some(CascadeSignal::PipeOffer {
                        from_did, room_id, ..
                    }) if room_id == room => break from_did,
                    Some(_) => continue,
                    None => panic!("inbound closed"),
                }
            }
        })
        .await
        .expect("the pipe offer must arrive once the peer listens");
        assert_eq!(got, "did:a");
    }
}
