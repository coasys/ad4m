//! WS RPC handlers for the SFU (Selective Forwarding Unit) service.
//!
//! Mirrors the surface that used to live as juniper resolvers under
//! `graphql/mutation_resolvers.rs` and `graphql/query_resolvers.rs`,
//! now routed through the per-domain handler pattern.
//!
//! Two gates, in this order:
//! - a capability, in each method's guard: reads (`getConfig`, `getIceServers`, `listRooms`, `sfuPeer*`, `status`,
//!   `cascadeStatus`, `qualityPreferences`) need
//!   `NEIGHBOURHOOD_READ`, writes
//!   (`startRoom`, `stopRoom`, `setConfig`, `call*`, `addIceCandidate`,
//!   `sendData`) need `NEIGHBOURHOOD_UPDATE`;
//! - the neighbourhood. Every multi-user token holds both capabilities on
//!   `*`, so the capability alone says nothing about *which* neighbourhood.
//!   A handler that names one requires the caller to be its member on this
//!   node ([`member_did`]); room writes require its owner on this node
//!   ([`require_owner`]); the call config, stored as a link every member
//!   reads, only its creator may write; listings show only the caller's
//!   neighbourhoods.
//!
//! The operator passes both, except for the call config: it is
//! signed as the caller, and a non-creator's config would be ignored.
//! `ensureMembership` requires the operator.
//!
//! The handlers reach the SFU service only through its contract
//! ([`crate::sfu::contract`]) and the executor's [`SfuClient`]. They send
//! the room capacity from the call policy ([`config_store::room_capacity`]).
//! A join names the room to join as an [`SfuRoomTarget`], which can be on
//! the service of another executor. The client sends each later request
//! about the session to the service that the session lives on.
//! The SFU service is *always* available — there's no feature gate.
//! When `get_sfu_client()` returns None it means the service hasn't
//! finished booting yet, which surfaces as a 503.

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::{NEIGHBOURHOOD_READ_CAPABILITY, NEIGHBOURHOOD_UPDATE_CAPABILITY};
use crate::sfu::client::SfuCallJoin;
use crate::sfu::config_store;
use crate::sfu::contract::{
    SfuAnswerOffer, SfuIceCandidate, SfuQualityPreference, SfuRoomRef, SfuSendData, SfuSessionRef,
    SfuStartRoom,
};
use crate::sfu::statement::agent_signer;
use crate::sfu::{
    get_sfu_client, CallSessionInfo, IceServer, SfuAnswerResult, SfuCaller, SfuClient, SfuConfig,
    SfuError, SfuRefusalData, SfuReply, SfuRequest, SfuResumeResult, SfuRoomInfo, SfuRoomTarget,
};
use crate::types::RequestContext;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};

// ── Helpers ─────────────────────────────────────────────────────────────────

/// Return the executor's SFU client or 503.  The client is registered as
/// part of executor boot; callers should never see this in practice
/// unless they raced the boot sequence.
fn client() -> Result<Arc<SfuClient>, WsRpcError> {
    get_sfu_client().ok_or_else(|| WsRpcError {
        data: None,
        code: 503,
        message: "SFU service not yet available".to_string(),
    })
}

/// The executor's config errors (the call policy) are 500.
fn map_config_err(e: impl ToString) -> WsRpcError {
    WsRpcError::internal(e.to_string())
}

/// A service error as its RPC status ([`SfuError::status_code`]): 409 for a
/// replaced session, 401 for a token that stopped holding, 403 for another
/// agent's session, 404 when no open room has the key,
/// 408 when the service does not answer, 502 for a service this executor
/// cannot reach, 500 otherwise. A refusal of a room target carries its code
/// ([`SfuRefusalData`]) in `data`.
fn map_sfu_err(e: SfuError) -> WsRpcError {
    let data = e
        .refusal()
        .and_then(|code| serde_json::to_value(SfuRefusalData { code }).ok());
    WsRpcError {
        code: e.status_code(),
        message: e.message().to_string(),
        data,
    }
}

/// Send a request to the service that holds the session it names, else to the
/// executor's own service.
async fn send(request: SfuRequest) -> Result<SfuReply, WsRpcError> {
    client()?.send(request).await.map_err(map_sfu_err)
}

/// The DID of this executor, which a room target of its own service names.
fn executor_did() -> Result<String, WsRpcError> {
    crate::identity::key_login::executor_did()
        .map_err(|e| WsRpcError::internal(format!("No executor DID: {e:?}")))
}

/// The reply's value as the RPC result.
fn reply_value(reply: SfuReply) -> Result<Value, WsRpcError> {
    Ok(match reply {
        SfuReply::Rooms(rooms) => serde_json::to_value(rooms)?,
        SfuReply::Done(done) => Value::Bool(done),
        // `sfu.stopRoom` answers that it stopped; which sessions that
        // ended is for the hub and the executor's placements.
        SfuReply::Stopped(_) => Value::Bool(true),
        SfuReply::Answer(answer) => serde_json::to_value(answer)?,
        SfuReply::Resume(resume) => serde_json::to_value(resume)?,
        other => return Err(unexpected_reply(&other)),
    })
}

/// A reply of a kind the request does not have: the service broke the
/// contract.
fn unexpected_reply(reply: &SfuReply) -> WsRpcError {
    WsRpcError::internal(format!(
        "The SFU service gave an unexpected reply: {:?}",
        reply
    ))
}

fn room_ref(neighbourhood_url: String, room_name: String) -> SfuRoomRef {
    SfuRoomRef {
        neighbourhood_url,
        room_name,
    }
}

/// The caller's session `participant_id` in a room, for `agent_did`.
fn session_ref(
    neighbourhood_url: String,
    room_name: String,
    agent_did: String,
    participant_id: String,
) -> SfuSessionRef {
    SfuSessionRef {
        room: room_ref(neighbourhood_url, room_name),
        agent_did,
        participant_id,
    }
}

/// Read the params into their contract type. Dispatch has already
/// checked them against it, so this fails only for a direct call.
fn parse<P: DeserializeOwned>(params: Value) -> Result<P, WsRpcError> {
    serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))
}

/// The caller of a join or a resume: the gate asks the session whether its
/// token still holds (a revocation stops the join, a client that stops
/// waiting does not), and the signer signs as the agent the caller acts as.
fn sfu_caller(ctx: &RequestContext) -> SfuCaller {
    let session = ctx.session.clone();
    SfuCaller {
        authorised: Arc::new(move || session.check().is_ok()),
        signer: agent_signer(ctx.acts_as()),
    }
}

/// The DID the caller acts as, from its session: a user's own DID; the main agent's for the
/// operator and for a grant on the main agent (the app tokens ad4m-connect hands out on a
/// single-user executor). A session whose DID does not resolve is refused, never promoted to
/// the main agent. Handlers check a capability first, so an anonymous caller never reaches
/// this.
fn caller_did(ctx: &RequestContext) -> Result<String, WsRpcError> {
    ctx.session
        .acts_as_did()
        .ok_or_else(|| WsRpcError::unauthorized("Caller DID not resolved"))
}

/// This node's members of `neighbourhood_url`, first member first.
fn neighbourhood_members(neighbourhood_url: &str) -> Vec<String> {
    crate::db_backend::db_backend()
        .get_neighbourhood_owners(neighbourhood_url)
        .unwrap_or_default()
}

/// The caller's DID, once it is a member of `neighbourhood_url` on this
/// node. The operator passes.
fn member_did(ctx: &RequestContext, neighbourhood_url: &str) -> Result<String, WsRpcError> {
    let did = caller_did(ctx)?;
    if ctx.is_operator() || neighbourhood_members(neighbourhood_url).contains(&did) {
        Ok(did)
    } else {
        Err(WsRpcError::forbidden(
            "Not a member of this neighbourhood".to_string(),
        ))
    }
}

/// Room and config writes: the operator, or the neighbourhood's
/// owner on this node — its first member, which is its creator here or,
/// for one created elsewhere, the first local user to join it. Rooms and
/// config are this node's state, so this node's owner governs them.
fn require_owner(ctx: &RequestContext, neighbourhood_url: &str) -> Result<(), WsRpcError> {
    if ctx.is_operator() {
        return Ok(());
    }
    let did = caller_did(ctx)?;
    match neighbourhood_members(neighbourhood_url).first() {
        Some(owner) if *owner == did => Ok(()),
        _ => Err(WsRpcError::forbidden(
            "Only the neighbourhood's owner can change its rooms or call config".to_string(),
        )),
    }
}

/// Keeps the entries of neighbourhoods the caller belongs to. The operator
/// sees everything. Membership is looked up once per neighbourhood.
fn visible_to<T>(
    ctx: &RequestContext,
    items: Vec<T>,
    neighbourhood_of: impl Fn(&T) -> Option<String>,
) -> Result<Vec<T>, WsRpcError> {
    if ctx.is_operator() {
        return Ok(items);
    }
    let did = caller_did(ctx)?;
    let mut seen: std::collections::HashMap<String, bool> = std::collections::HashMap::new();
    Ok(items
        .into_iter()
        .filter(|item| match neighbourhood_of(item) {
            Some(url) => *seen
                .entry(url.clone())
                .or_insert_with(|| neighbourhood_members(&url).contains(&did)),
            None => false,
        })
        .collect())
}

// ── Room management ────────────────────────────────────────────────────────

async fn start_room(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuRoomParams = parse(params)?;
    require_owner(&ctx, &p.neighbourhood_url)?;
    let capacity = config_store::room_capacity(&p.neighbourhood_url).await;
    let room = client()?
        .start_room(SfuStartRoom {
            room: room_ref(p.neighbourhood_url, p.room_name),
            capacity,
        })
        .await
        .map_err(map_sfu_err)?;
    Ok(serde_json::to_value(room)?)
}

async fn stop_room(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuRoomParams = parse(params)?;
    require_owner(&ctx, &p.neighbourhood_url)?;
    reply_value(
        send(SfuRequest::StopRoom(room_ref(
            p.neighbourhood_url,
            p.room_name,
        )))
        .await?,
    )
}

async fn list_rooms(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let rooms = match send(SfuRequest::ListRooms).await? {
        SfuReply::Rooms(rooms) => rooms,
        other => return Err(unexpected_reply(&other)),
    };
    let rooms = visible_to(&ctx, rooms, |room| Some(room.neighbourhood_url.clone()))?;
    Ok(serde_json::to_value(rooms)?)
}

// ── Call control (per-participant) ──────────────────────────────────────────

async fn call_join(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuCallJoinParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    let client = client()?;
    let executor = executor_did()?;
    let capacity = config_store::room_capacity(&p.neighbourhood_url).await;
    // The join outlives this future (cancel safe), so it asks the session
    // itself whether the token still holds.
    let caller = sfu_caller(&ctx);
    let session = client
        .join(
            SfuCallJoin {
                room: room_ref(p.neighbourhood_url, p.room_name),
                agent_did,
                device_id: p.device_id,
                session_key: p.session_key,
                sdp_offer: p.sdp_offer,
                accept_redirect: p.accept_redirect.unwrap_or(false),
                capacity,
            },
            p.target.as_ref(),
            &executor,
            &caller,
        )
        .await
        .map_err(map_sfu_err)?;
    Ok(serde_json::to_value(session)?)
}

async fn call_leave(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuCallLeaveParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    reply_value(
        send(SfuRequest::Leave(session_ref(
            p.neighbourhood_url,
            p.room_name,
            agent_did,
            p.participant_id,
        )))
        .await?,
    )
}

async fn call_set_quality_preference(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuQualityPreferenceParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    reply_value(
        send(SfuRequest::SetQualityPreference(SfuQualityPreference {
            session: session_ref(
                p.neighbourhood_url,
                p.room_name,
                agent_did,
                p.participant_id,
            ),
            preference: p.preference,
        }))
        .await?,
    )
}

// ── Config (per-neighbourhood) ──────────────────────────────────────────────

async fn get_config(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    let did = member_did(&ctx, &p.neighbourhood_url)?;
    let cfg = client()?
        .get_config(&p.neighbourhood_url, &did)
        .await
        .map_err(map_config_err)?;
    Ok(serde_json::to_value(cfg)?)
}

/// The ICE part of `sfu.getConfig` alone, which does not wait for the SFU
/// service.
async fn get_ice_servers(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    let did = member_did(&ctx, &p.neighbourhood_url)?;
    Ok(serde_json::to_value(client()?.ice_servers(&did))?)
}

async fn set_config(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuSetConfigParams = parse(params)?;
    // The config is a link every member's node reads, and they read only
    // the creator's — so only the creator may write it, admin or not.
    let did = caller_did(&ctx)?;
    if crate::sfu::config_store::neighbourhood_creator(&p.neighbourhood_url).await != Some(did) {
        return Err(WsRpcError::forbidden(
            "Only the neighbourhood's creator can change its call config".to_string(),
        ));
    }
    let context = ctx.acts_as();
    client()?
        .set_config(&p.neighbourhood_url, p.config, &context)
        .await
        .map_err(map_config_err)?;
    Ok(Value::Bool(true))
}

async fn sfu_peer_for_neighbourhood(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    member_did(&ctx, &p.neighbourhood_url)?;
    let peer = client()?
        .sfu_peer_for_neighbourhood(&p.neighbourhood_url)
        .await
        .map_err(map_config_err)?;
    Ok(serde_json::to_value(peer)?)
}

async fn sfu_peers_for_neighbourhood(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    member_did(&ctx, &p.neighbourhood_url)?;
    let peers = client()?
        .sfu_peers_for_neighbourhood(&p.neighbourhood_url)
        .await
        .map_err(map_config_err)?;
    Ok(serde_json::to_value(peers)?)
}

// ── Server-initiated renegotiation answer ───────────────────────────────────
//
// The SFU pushes an `sfu-call-renegotiation-offer` event over the existing
// event channel when new peers join; the client replies via this RPC.  The
// event itself is fanned out by the same per-connection subscription pipe as
// every other server-push event (see `events_ws`).

async fn call_answer_server_offer(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuAnswerServerOfferParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    reply_value(
        send(SfuRequest::AnswerServerOffer(SfuAnswerOffer {
            session: session_ref(
                p.neighbourhood_url,
                p.room_name,
                agent_did,
                p.participant_id,
            ),
            offer_id: p.offer_id,
            sdp_answer: p.sdp_answer,
        }))
        .await?,
    )
}

// ── ICE restart ───────────────────────────────────────────────────────────────
//
// After a network change the client asks the SFU to restart ICE on the
// caller's own connection. The offer comes back as an
// `sfu-call-renegotiation-offer` event and is answered with
// `sfu.callAnswerServerOffer`: the SFU stays the only offerer.

async fn call_restart_ice(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuRestartIceParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    reply_value(
        send(SfuRequest::RestartIce(session_ref(
            p.neighbourhood_url,
            p.room_name,
            agent_did,
            p.participant_id,
        )))
        .await?,
    )
}

// ── Resume ───────────────────────────────────────────────────────────────────
//
// The client's socket dropped and came back while its call went on (the
// peer does not depend on the socket). Offers and rosters sent meanwhile
// were lost: the SFU sends the pending offer and the roster again at once,
// and answers with that same state. `{ listed: false }` when the room or
// the session is gone. Another agent's session is 403.

async fn call_resume(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuResumeParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    let client = client()?;
    let executor = executor_did()?;
    let caller = sfu_caller(&ctx);
    let session = session_ref(
        p.neighbourhood_url,
        p.room_name,
        agent_did,
        p.participant_id,
    );
    reply_value(
        client
            .resume(session, p.target.as_ref(), &executor, &caller)
            .await
            .map_err(map_sfu_err)?,
    )
}

// ── Trickle ICE ───────────────────────────────────────────────────────────────
//
// Companion to `callJoin`: when the client gathers ICE candidates
// incrementally (trickle) instead of waiting for gathering to complete,
// each candidate arrives here.  The SFU adds it to the peer's str0m
// Rtc instance via `Rtc::add_remote_candidate`.

async fn add_ice_candidate(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuAddIceCandidateParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    reply_value(
        send(SfuRequest::AddIceCandidate(SfuIceCandidate {
            session: session_ref(
                p.neighbourhood_url,
                p.room_name,
                agent_did,
                p.participant_id,
            ),
            candidate: p.candidate,
        }))
        .await?,
    )
}

// ── Data channel relay ────────────────────────────────────────────────────────
//
// Applications that use WebRTC data channels in mesh mode (chat,
// cursor sync, file transfer) need those messages to flow through
// the SFU too.  This RPC lets them push data; the SFU relays it to
// all other participants' matching data channels and publishes it
// on the `sfu-data` event.

async fn send_data(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuSendDataParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    let binary = p.binary.unwrap_or(false);
    let data: Vec<u8> = if binary {
        // Binary data arrives base64-encoded.
        base64::Engine::decode(&base64::engine::general_purpose::STANDARD, &p.data)
            .map_err(|e| WsRpcError::bad_request(format!("Invalid base64: {}", e)))?
    } else {
        p.data.into_bytes()
    };
    reply_value(
        send(SfuRequest::SendData(SfuSendData {
            session: session_ref(
                p.neighbourhood_url,
                p.room_name,
                agent_did,
                p.participant_id,
            ),
            channel_label: p.channel_label,
            data,
            binary,
        }))
        .await?,
    )
}

/// Read-only query: SFU service status including public reachability.
/// Clients use this to determine whether this executor can serve as an
/// SFU relay for remote participants.
async fn sfu_status(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let status = client()?.status().await.map_err(map_sfu_err)?;
    Ok(serde_json::to_value(SfuStatus {
        reachability: status.reachability,
        is_public: status.is_public,
        bind_address: status.bind_address,
        advertised_address: status.advertised_address,
        detail: status.detail,
        loop_iterations: status.loop_iterations,
        datagrams_sent: status.datagrams_sent,
    })?)
}

/// Read-only query: how many SFU↔SFU pipe transports are fully
/// established right now.  The cascade scenarios poll this to assert
/// the gossip-driven offer/answer round-trip lit up.
async fn cascade_status(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let pipes = match send(SfuRequest::CascadeStatus).await? {
        SfuReply::CascadePipes(pipes) => pipes,
        other => return Err(unexpected_reply(&other)),
    };
    let pipes: Vec<SfuCascadePipe> =
        visible_to(&ctx, pipes, |pipe| pipe.neighbourhood_url.clone())?
            .into_iter()
            .map(|pipe| SfuCascadePipe {
                room_id: pipe.room_id,
                remote_did: pipe.remote_did,
            })
            .collect();
    let established_count = pipes.len();
    Ok(serde_json::to_value(SfuCascadeStatus {
        established_count,
        pipes,
    })?)
}

// ── Neighbourhood membership registration ─────────────────────────────────
//
// Integration hook for registering DIDs as neighbourhood members on
// this executor.  In production the neighbourhood join flow handles
// this automatically; this RPC exists so test harnesses and bridge
// deployments can set up membership for synthetic neighbourhood URLs.
//
// Writes directly to the perspective_handle owners list — the same
// data that callJoin queries via get_neighbourhood_owners.  No
// separate whitelist, no backdoor.

async fn ensure_membership(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    // Operator-only (`Guard::Operator`): arbitrary DID registration for test harnesses
    // and bridge deployments.  Regular users get membership through the neighbourhood
    // join flow, not this RPC.
    let p: SfuEnsureMembershipParams = parse(params)?;
    crate::db_backend::db_backend()
        .ensure_neighbourhood_member(&p.neighbourhood_url, &p.did)
        .map_err(|e| WsRpcError::internal(format!("Failed to register membership: {}", e)))?;
    Ok(Value::Bool(true))
}

/// Query the quality preferences the SFU event loop holds for each
/// participant.  Wind tunnel uses this to verify cascade propagation
/// reached the sender's node.
async fn quality_preferences(
    _params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let preferences = match send(SfuRequest::QualityPreferences).await? {
        SfuReply::QualityPreferences(preferences) => preferences,
        other => return Err(unexpected_reply(&other)),
    };
    let prefs: Vec<SfuParticipantQualityPreference> =
        visible_to(&ctx, preferences, |p| p.neighbourhood_url.clone())?
            .into_iter()
            .map(|p| SfuParticipantQualityPreference {
                participant_id: p.participant_id,
                preference: p.preference,
            })
            .collect();
    Ok(serde_json::to_value(prefs)?)
}

// ── Registration ────────────────────────────────────────────────────────────

/// Every method checks its capability in its guard. A neighbourhood is named by URL, which
/// no `Owner` reads, so the handlers that name one check membership on this executor
/// themselves ([`member_did`], [`require_owner`], the config creator).
pub fn register_ws_handlers(map: &mut HandlerMap) {
    let read = || Guard::Cap(NEIGHBOURHOOD_READ_CAPABILITY.clone());
    let update = || Guard::Cap(NEIGHBOURHOOD_UPDATE_CAPABILITY.clone());
    map.method::<SfuRoomParams, SfuRoomInfo>("sfu.startRoom", start_room)
        .guard(update());
    map.method::<SfuRoomParams, bool>("sfu.stopRoom", stop_room)
        .guard(update());
    map.method::<NoParams, Vec<SfuRoomInfo>>("sfu.listRooms", list_rooms)
        .read()
        .guard(read());
    map.method::<SfuCallJoinParams, CallSessionInfo>("sfu.callJoin", call_join)
        .guard(update());
    map.method::<SfuCallLeaveParams, bool>("sfu.callLeave", call_leave)
        .guard(update());
    map.method::<SfuQualityPreferenceParams, bool>(
        "sfu.callSetQualityPreference",
        call_set_quality_preference,
    )
    .guard(update());
    map.method::<SfuAnswerServerOfferParams, SfuAnswerResult>(
        "sfu.callAnswerServerOffer",
        call_answer_server_offer,
    )
    .guard(update());
    map.method::<SfuRestartIceParams, bool>("sfu.callRestartIce", call_restart_ice)
        .guard(update());
    map.method::<SfuResumeParams, SfuResumeResult>("sfu.callResume", call_resume)
        .guard(update());
    map.method::<SfuNeighbourhoodParams, SfuConfig>("sfu.getConfig", get_config)
        .read()
        .guard(read());
    map.method::<SfuNeighbourhoodParams, Vec<IceServer>>("sfu.getIceServers", get_ice_servers)
        .read()
        .guard(read());
    map.method::<SfuSetConfigParams, bool>("sfu.setConfig", set_config)
        .guard(update());
    map.method::<SfuNeighbourhoodParams, Option<String>>(
        "sfu.sfuPeerForNeighbourhood",
        sfu_peer_for_neighbourhood,
    )
    .read()
    .guard(read());
    map.method::<SfuNeighbourhoodParams, Vec<String>>(
        "sfu.sfuPeersForNeighbourhood",
        sfu_peers_for_neighbourhood,
    )
    .read()
    .guard(read());
    map.method::<SfuAddIceCandidateParams, bool>("sfu.addIceCandidate", add_ice_candidate)
        .guard(update());
    map.method::<SfuSendDataParams, bool>("sfu.sendData", send_data)
        .guard(update());
    map.method::<NoParams, SfuStatus>("sfu.status", sfu_status)
        .read()
        .guard(read());
    map.method::<NoParams, SfuCascadeStatus>("sfu.cascadeStatus", cascade_status)
        .read()
        .guard(read());
    map.method::<NoParams, Vec<SfuParticipantQualityPreference>>(
        "sfu.qualityPreferences",
        quality_preferences,
    )
    .read()
    .guard(read());
    map.method::<SfuEnsureMembershipParams, bool>("sfu.ensureMembership", ensure_membership)
        .guard(Guard::Operator);
}

// ── Contracts ──

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuNeighbourhoodParams {
    pub neighbourhood_url: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRoomParams {
    pub neighbourhood_url: String,
    pub room_name: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuCallJoinParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// JSON-encoded `RTCSessionDescriptionInit`.
    pub sdp_offer: String,
    /// The device the caller joins from (an opaque id, 1 to 128 characters).
    /// The caller's session from the same device is replaced; one from
    /// another device stays beside it.
    pub device_id: String,
    /// The client's random key for this call session (1 to 128 characters,
    /// never published). A rebuild of the session sends it again and
    /// replaces its own dead session; a join whose key a later join from the
    /// same device replaced is refused with 409: that session must stop.
    pub session_key: String,
    /// The caller can reach other cascade nodes, so a busy room may answer
    /// with `redirectTo` instead of a session. Off by default: an SDK client
    /// reaches only this executor.
    #[ts(optional)]
    pub accept_redirect: Option<bool>,
    /// The room to join, as the `room` of another member's session gives
    /// it: on its service, with its key; the service opens a room with that
    /// key when none has it. Without a target the join opens a room on the
    /// service the call policy names, else on this executor's. A refusal
    /// carries its code in the error data ([`SfuRefusalData`]):
    /// `sfu-unreachable` for a service this executor cannot reach.
    #[ts(optional)]
    pub target: Option<SfuRoomTarget>,
}

/// `sfu.callLeave`: the session to leave, as its join returned it.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuCallLeaveParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The `participantId` the join returned. Only the caller's own session
    /// is left; any other id leaves nothing (`false`).
    pub participant_id: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuQualityPreferenceParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The caller's session, as its join returned it.
    pub participant_id: String,
    /// The service rejects any other value.
    #[ts(type = r#""high" | "medium" | "low" | "auto""#)]
    pub preference: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuAnswerServerOfferParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The caller's session, as its join returned it.
    pub participant_id: String,
    /// The `offerId` of the `sfu-call-renegotiation-offer` this answers.
    pub offer_id: String,
    /// JSON-encoded `RTCSessionDescriptionInit`.
    pub sdp_answer: String,
}

/// `sfu.callRestartIce`: the session whose ICE to restart.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuRestartIceParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The caller's session, as its join returned it. Any other id, even
    /// another device of the same agent, is refused.
    pub participant_id: String,
}

/// `sfu.callResume`: the session whose pending offer and roster to send again.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuResumeParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// A session of the caller's agent in this room, as its join returned
    /// it. A session that is not in the room, or a room that is not there,
    /// answers `{ listed: false }`. A session of another agent is 403. The
    /// check is by DID: another device of the same agent may resume this
    /// session.
    pub participant_id: String,
    /// The room of the session, as its join returned it. The executor sends
    /// the resume to the service that the session lives on: the one its
    /// join went to, else the service of this target. A refusal carries
    /// its code as for `sfu.callJoin`.
    #[ts(optional)]
    pub target: Option<SfuRoomTarget>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuSetConfigParams {
    pub neighbourhood_url: String,
    pub config: SfuConfig,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuAddIceCandidateParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The caller's session, as its join returned it.
    pub participant_id: String,
    /// The candidate's SDP attribute line.
    pub candidate: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuSendDataParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The caller's session, as its join returned it.
    pub participant_id: String,
    pub channel_label: String,
    /// UTF-8 text, or base64 when `binary` is true.
    pub data: String,
    #[ts(optional)]
    pub binary: Option<bool>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuEnsureMembershipParams {
    pub neighbourhood_url: String,
    pub did: String,
}

/// `sfu.status`: whether this executor can relay media to remote
/// participants.
#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuStatus {
    #[ts(type = r#""public" | "nat" | "unknown""#)]
    pub reachability: String,
    /// True when the SFU accepts inbound connections from the internet.
    pub is_public: bool,
    /// The SFU server's bound UDP address (`ip:port`).
    pub bind_address: String,
    /// The public address (`ip:port`) offered next to the bind address
    /// behind NAT, when there is one.
    #[serde(skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub advertised_address: Option<String>,
    /// Human-readable reachability detail.
    pub detail: String,
    /// Passes of the SFU's media event loop since it started. Two readings
    /// and the time between them give passes per second.
    #[ts(type = "number")]
    pub loop_iterations: u64,
    /// UDP datagrams the SFU sent (RTP, RTCP and ICE) since it started.
    #[ts(type = "number")]
    pub datagrams_sent: u64,
}

/// `sfu.cascadeStatus`: the SFU↔SFU pipes that are fully established.
#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuCascadeStatus {
    #[ts(type = "number")]
    pub established_count: usize,
    pub pipes: Vec<SfuCascadePipe>,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuCascadePipe {
    pub room_id: String,
    pub remote_did: String,
}

/// One entry of `sfu.qualityPreferences`.
#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SfuParticipantQualityPreference {
    pub participant_id: String,
    pub preference: String,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::api::tests::support::admin_ctx;
    use crate::api::ws_handler::build_handler_map;
    use serde_json::json;

    /// A refusal of a room target carries its code in the error's `data`,
    /// which the SDK reads. Other errors carry no data.
    #[test]
    fn a_refused_room_target_names_its_code_in_the_error_data() {
        let mapped = map_sfu_err(SfuError::Unreachable("x".into()));
        assert_eq!(mapped.code, 502);
        assert_eq!(mapped.data, Some(json!({ "code": "sfu-unreachable" })));
        let mapped = map_sfu_err(SfuError::Failed("x".into()));
        assert_eq!(mapped.code, 500);
        assert_eq!(mapped.data, None);
    }

    /// Dispatch rejects params outside an `sfu.*` contract before the
    /// handler runs, so no SFU service is needed.
    #[tokio::test]
    async fn sfu_params_outside_the_contract_are_rejected() {
        let map = build_handler_map();
        let room = json!({ "neighbourhoodUrl": "neighbourhood://n", "roomName": "r" });
        let cases = [
            (
                "sfu.startRoom",
                json!({ "neighbourhoodUrl": "neighbourhood://n" }),
            ),
            (
                "sfu.sendData",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "participantId": "P1", "channelLabel": "c", "data": 1 }),
            ),
            (
                "sfu.sendData",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "participantId": "P1", "channelLabel": "c", "data": "x", "binary": "yes" }),
            ),
            // A call about a session names it: one that does not is refused, never
            // applied to whichever session of the caller's DID comes first.
            ("sfu.callLeave", room.clone()),
            (
                "sfu.callAnswerServerOffer",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "sdpAnswer": "{}" }),
            ),
            (
                "sfu.addIceCandidate",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "candidate": "c" }),
            ),
            (
                "sfu.callSetQualityPreference",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "preference": "low" }),
            ),
            (
                "sfu.sendData",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "channelLabel": "c", "data": "x" }),
            ),
            // A join names its device and its session key.
            (
                "sfu.callJoin",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "sdpOffer": "{}", "sessionKey": "k" }),
            ),
            (
                "sfu.callJoin",
                json!({ "neighbourhoodUrl": "n", "roomName": "r", "sdpOffer": "{}", "deviceId": "d" }),
            ),
            ("sfu.setConfig", json!({ "neighbourhoodUrl": "n" })),
            (
                "sfu.setConfig",
                json!({ "neighbourhoodUrl": "n", "config": { "maxMeshParticipants": "four" } }),
            ),
            ("sfu.callJoin", room.clone()),
            ("sfu.ensureMembership", json!({ "neighbourhoodUrl": "n" })),
        ];
        for (method, params) in cases {
            let err = map
                .dispatch(method, params.clone(), admin_ctx())
                .await
                .expect_err(&format!("{method} {params}"));
            assert_eq!(err.code, 400, "{method} {params}: {}", err.message);
            assert!(
                err.message
                    .starts_with(&format!("Invalid params for {method}")),
                "{}",
                err.message
            );
        }
    }

    /// `setConfig` takes a partial config: absent fields get their defaults.
    #[test]
    fn set_config_params_fill_config_defaults() {
        let p: SfuSetConfigParams = serde_json::from_value(
            json!({ "neighbourhoodUrl": "n", "config": { "mode": "cascaded" } }),
        )
        .unwrap();
        assert_eq!(p.config.mode, "cascaded");
        assert_eq!(p.config.fallback, "mesh");
        assert_eq!(p.config.max_mesh_participants, 4);
        assert!(p.config.sfu_peers.is_empty());
    }

    #[test]
    fn diagnostic_results_keep_their_wire_fields() {
        let status = serde_json::to_value(SfuStatus {
            reachability: "nat".into(),
            is_public: false,
            bind_address: "10.0.0.1:9000".into(),
            advertised_address: None,
            detail: "nat".into(),
            loop_iterations: 7,
            datagrams_sent: 5,
        })
        .unwrap();
        assert_eq!(
            status,
            json!({ "reachability": "nat", "isPublic": false, "bindAddress": "10.0.0.1:9000", "detail": "nat", "loopIterations": 7, "datagramsSent": 5 })
        );
        let behind_nat = serde_json::to_value(SfuStatus {
            reachability: "public".into(),
            is_public: true,
            bind_address: "10.0.0.1:40000".into(),
            advertised_address: Some("198.51.100.7:40000".into()),
            detail: "public".into(),
            loop_iterations: 0,
            datagrams_sent: 0,
        })
        .unwrap();
        assert_eq!(behind_nat["advertisedAddress"], "198.51.100.7:40000");
        let cascade = serde_json::to_value(SfuCascadeStatus {
            established_count: 1,
            pipes: vec![SfuCascadePipe {
                room_id: "room".into(),
                remote_did: "did:x".into(),
            }],
        })
        .unwrap();
        assert_eq!(
            cascade,
            json!({ "establishedCount": 1, "pipes": [{ "roomId": "room", "remoteDid": "did:x" }] })
        );
        let pref = serde_json::to_value(SfuParticipantQualityPreference {
            participant_id: "p".into(),
            preference: "low".into(),
        })
        .unwrap();
        assert_eq!(pref, json!({ "participantId": "p", "preference": "low" }));
    }

    #[test]
    fn sfu_reads_are_marked_read() {
        let map = build_handler_map();
        let reads: Vec<&str> = map
            .specs()
            .into_iter()
            .filter(|s| s.name.starts_with("sfu.") && s.read)
            .map(|s| s.name.as_str())
            .collect();
        assert_eq!(
            reads,
            [
                "sfu.cascadeStatus",
                "sfu.getConfig",
                "sfu.getIceServers",
                "sfu.listRooms",
                "sfu.qualityPreferences",
                "sfu.sfuPeerForNeighbourhood",
                "sfu.sfuPeersForNeighbourhood",
                "sfu.status",
            ]
        );
    }

    /// A user's session stays that user, and a session that acts as no agent is refused
    /// rather than run as the main agent.
    #[test]
    fn a_user_token_never_acts_as_the_main_agent() {
        let all = || vec![crate::agent::capabilities::ALL_CAPABILITY.clone()];
        let anonymous = RequestContext::for_test(crate::agent::session::Principal::Anonymous);
        assert_eq!(caller_did(&anonymous).unwrap_err().code, 401);
        assert_eq!(
            member_did(&anonymous, "neighbourhood://n")
                .unwrap_err()
                .code,
            401
        );
        let alice = RequestContext::user_for_test("did:alice", all());
        assert_eq!(caller_did(&alice).unwrap(), "did:alice");
    }

    /// A browser ends trickle with an empty candidate and null line index.
    /// The RPC keeps `candidate` a string. The classifier drops that string.
    #[test]
    fn an_empty_end_of_candidates_trickle_is_accepted() {
        let params: SfuAddIceCandidateParams = serde_json::from_value(json!({
            "neighbourhoodUrl": "n",
            "roomName": "r",
            "participantId": "P1",
            "candidate": "",
            "sdpMid": null,
            "sdpMLineIndex": null
        }))
        .unwrap();
        assert_eq!(params.candidate, "");
        assert!(
            crate::sfu::server::parse_trickle_candidate(&params.candidate)
                .unwrap()
                .is_none()
        );
    }

    /// The handler signs the resume statement as the agent the caller acts
    /// as: its own session resumes, another agent's session is 403. A
    /// missing room, and an answer for a session that is not in the room,
    /// are ordinary replies.
    #[tokio::test]
    async fn call_resume_for_another_agents_session_is_403() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let client = SfuClient::install_for_rpc_tests().await;
        let url = "neighbourhood://rpc-resume-403";
        let room = room_ref(url.into(), "r".into());
        let alice = Arc::new(crate::agent::signatures::TestSigner::generate());
        let executor = executor_did().unwrap();
        let join = |agent: &str, key: &str| SfuCallJoin {
            room: room.clone(),
            agent_did: agent.into(),
            device_id: "laptop".into(),
            session_key: key.into(),
            sdp_offer: crate::sfu::client::tests::offer(),
            accept_redirect: false,
            capacity: crate::sfu::MAX_ROOM_CAPACITY,
        };
        let session = client
            .join(
                join(&alice.did, "key-rpc-403"),
                None,
                &executor,
                &crate::sfu::client::tests::caller_of(&alice),
            )
            .await
            .unwrap();

        let map = build_handler_map();
        // The operator acts as the main agent, and passes the neighbourhood
        // check.
        let bob = Arc::new(RequestContext::for_session(
            crate::agent::session::Session::for_test(crate::agent::session::Principal::Operator),
        ));
        let bob_did = caller_did(&bob).unwrap();
        // The second join presents the target that the first one got.
        let own = client
            .join(
                join(&bob_did, "key-rpc-own"),
                session.room.as_ref(),
                &executor,
                &sfu_caller(&bob),
            )
            .await
            .unwrap();
        assert_eq!(own.room, session.room);
        let resumed = map
            .dispatch(
                "sfu.callResume",
                json!({
                    "neighbourhoodUrl": url,
                    "roomName": "r",
                    "participantId": own.participant_id,
                }),
                bob.clone(),
            )
            .await
            .expect("the caller's own session resumes");
        assert_eq!(resumed["listed"], json!(true), "{resumed}");
        let err = map
            .dispatch(
                "sfu.callResume",
                json!({
                    "neighbourhoodUrl": url,
                    "roomName": "r",
                    "participantId": session.participant_id,
                }),
                bob.clone(),
            )
            .await
            .expect_err("another agent's session");
        assert_eq!(err.code, 403, "{}", err.message);
        assert!(err.message.contains("another agent"), "{}", err.message);

        let gone = map
            .dispatch(
                "sfu.callResume",
                json!({
                    "neighbourhoodUrl": "neighbourhood://rpc-no-such-room",
                    "roomName": "r",
                    "participantId": session.participant_id,
                }),
                bob.clone(),
            )
            .await
            .expect("a missing room is a reply");
        assert_eq!(gone, json!({ "listed": false }));

        let refused = map
            .dispatch(
                "sfu.callAnswerServerOffer",
                json!({
                    "neighbourhoodUrl": url,
                    "roomName": "r",
                    "participantId": "P0",
                    "offerId": "o1",
                    "sdpAnswer": "{}",
                }),
                bob,
            )
            .await
            .expect("a missing session is a reply");
        assert_eq!(
            refused,
            json!({ "accepted": false, "reason": "unknown-session" })
        );
    }
}
