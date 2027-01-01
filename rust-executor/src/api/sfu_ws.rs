//! WS RPC handlers for the SFU (Selective Forwarding Unit) service.
//!
//! Mirrors the surface that used to live as juniper resolvers under
//! `graphql/mutation_resolvers.rs` and `graphql/query_resolvers.rs`,
//! now routed through the per-domain handler pattern.
//!
//! Two gates, in this order:
//! - a capability, in each method's guard: reads (`getConfig`, `listRooms`, `sfuPeer*`, `status`,
//!   `servesAllMembers`, `servesAgents`, `cascadeStatus`, `qualityPreferences`) need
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
//! The SFU service is *always* available — there's no feature gate.
//! When `get_sfu_service()` returns None it means the service hasn't
//! finished booting yet, which surfaces as a 503.

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::sync::atomic::Ordering;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::{NEIGHBOURHOOD_READ_CAPABILITY, NEIGHBOURHOOD_UPDATE_CAPABILITY};
use crate::sfu::{
    get_sfu_service, CallJoinError, CallSessionInfo, SfuAnswerResult, SfuCallError, SfuConfig,
    SfuResumeResult, SfuRoomInfo,
};
use crate::types::RequestContext;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};

// ── Helpers ─────────────────────────────────────────────────────────────────

/// Return the active SFU service or 503.  The service is registered as
/// part of executor boot; callers should never see this in practice
/// unless they raced the boot sequence.
fn service() -> Result<Arc<crate::sfu::SfuService>, WsRpcError> {
    get_sfu_service().ok_or_else(|| WsRpcError {
        data: None,
        code: 503,
        message: "SFU service not yet available".to_string(),
    })
}

fn map_room_err(e: impl ToString) -> WsRpcError {
    WsRpcError::internal(e.to_string())
}

/// `call_answer_server_offer` and `call_resume`: 403 for another agent's
/// session, 408 when the event loop does not answer, 500 otherwise.
fn map_call_err(e: SfuCallError) -> WsRpcError {
    let message = e.to_string();
    match e.status_code() {
        403 => WsRpcError::forbidden(message),
        408 => WsRpcError {
            code: 408,
            message,
            data: None,
        },
        _ => WsRpcError::internal(message),
    }
}

/// Read the params into their contract type. Dispatch has already
/// checked them against it, so this fails only for a direct call.
fn parse<P: DeserializeOwned>(params: Value) -> Result<P, WsRpcError> {
    serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))
}

/// The DID the caller acts as, from its session: a user's own DID; the main agent's for the
/// operator and for a grant on the main agent (the app tokens the capability flow hands out on a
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
    let room = service()?
        .start_room(&p.neighbourhood_url, &p.room_name)
        .await
        .map_err(map_room_err)?;
    Ok(serde_json::to_value(room)?)
}

async fn stop_room(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuRoomParams = parse(params)?;
    require_owner(&ctx, &p.neighbourhood_url)?;
    let ok = service()?
        .stop_room(&p.neighbourhood_url, &p.room_name)
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(ok))
}

async fn list_rooms(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let rooms = visible_to(&ctx, service()?.list_rooms().await, |room| {
        Some(room.neighbourhood_url.clone())
    })?;
    Ok(serde_json::to_value(rooms)?)
}

// ── Call control (per-participant) ──────────────────────────────────────────

async fn call_join(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuCallJoinParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    // The join outlives this future (cancel safe), so it asks the session
    // itself, before it changes the room, whether the token still holds: a
    // revocation stops it, a client that stops waiting does not.
    let caller = ctx.session.clone();
    let session = service()?
        .call_join(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.device_id,
            &p.session_key,
            &p.sdp_offer,
            p.accept_redirect.unwrap_or(false),
            move || caller.check().is_ok(),
        )
        .await
        .map_err(|e| match e {
            CallJoinError::Replaced(m) => WsRpcError::conflict(m),
            CallJoinError::Unauthorized(m) => WsRpcError::unauthorized(m),
            CallJoinError::Failed(m) => WsRpcError::internal(m),
        })?;
    Ok(serde_json::to_value(session)?)
}

async fn call_leave(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuCallLeaveParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    let ok = service()?
        .call_leave(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
        )
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(ok))
}

async fn call_set_quality_preference(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuQualityPreferenceParams = parse(params)?;
    let agent_did = member_did(&ctx, &p.neighbourhood_url)?;
    let ok = service()?
        .call_set_quality_preference(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
            &p.preference,
        )
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(ok))
}

// ── Config (per-neighbourhood) ──────────────────────────────────────────────

async fn get_config(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    let did = member_did(&ctx, &p.neighbourhood_url)?;
    let cfg = service()?
        .get_config(&p.neighbourhood_url, &did, &ctx.session.acts_as())
        .await
        .map_err(map_room_err)?;
    Ok(serde_json::to_value(cfg)?)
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
    service()?
        .set_config(&p.neighbourhood_url, p.config, &context)
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(true))
}

async fn sfu_peer_for_neighbourhood(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    member_did(&ctx, &p.neighbourhood_url)?;
    let peer = service()?
        .sfu_peer_for_neighbourhood(&p.neighbourhood_url)
        .await
        .map_err(map_room_err)?;
    Ok(serde_json::to_value(peer)?)
}

async fn sfu_peers_for_neighbourhood(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = parse(params)?;
    member_did(&ctx, &p.neighbourhood_url)?;
    let peers = service()?
        .sfu_peers_for_neighbourhood(&p.neighbourhood_url)
        .await
        .map_err(map_room_err)?;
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
    let result = service()?
        .call_answer_server_offer(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
            &p.offer_id,
            &p.sdp_answer,
        )
        .await
        .map_err(map_call_err)?;
    Ok(serde_json::to_value(result)?)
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
    let ok = service()?
        .call_restart_ice(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
        )
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(ok))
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
    let result = service()?
        .call_resume(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
        )
        .await
        .map_err(map_call_err)?;
    Ok(serde_json::to_value(result)?)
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
    let ok = service()?
        .add_ice_candidate(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
            &p.candidate,
        )
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(ok))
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
    let ok = service()?
        .send_data(
            &p.neighbourhood_url,
            &p.room_name,
            &agent_did,
            &p.participant_id,
            &p.channel_label,
            data,
            binary,
        )
        .await
        .map_err(map_room_err)?;
    Ok(Value::Bool(ok))
}

/// Whether every member of a neighbourhood is hosted on this executor, so all
/// of them can join its SFU. A call's `auto` topology uses the SFU only then:
/// a member on another executor could not join the same room. See
/// [`crate::sfu::config_store::hosts_every_member`].
async fn serves_all_members(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective = super::perspectives_ws::guarded_perspective(&params).await?;
    let shared_url = perspective
        .persisted
        .load()
        .shared_url
        .clone()
        .ok_or_else(|| WsRpcError::bad_request("Not a neighbourhood".to_string()))?;
    member_did(&ctx, &shared_url)?;
    service()?;
    let hosted = crate::sfu::config_store::hosts_every_member(&perspective)
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(Value::Bool(hosted))
}

/// Whether all of `dids` can join this executor's SFU for a neighbourhood:
/// each is one of its members on this node, which is who `sfu.callJoin`
/// admits. For an app that asks about the people in one call, where
/// `sfu.servesAllMembers` asks about everybody.
///
/// It reads this node's member list alone, never the link language. So a
/// `true` names only agents this node's members already see in the
/// neighbourhood, and any other DID, hosted here or not, is `false`.
async fn serves_agents(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective = super::perspectives_ws::guarded_perspective(&params).await?;
    let p: SfuServesAgentsParams = parse(params)?;
    let shared_url = perspective
        .persisted
        .load()
        .shared_url
        .clone()
        .ok_or_else(|| WsRpcError::bad_request("Not a neighbourhood".to_string()))?;
    member_did(&ctx, &shared_url)?;
    service()?;
    let members = neighbourhood_members(&shared_url);
    let served = !p.dids.is_empty() && p.dids.iter().all(|did| members.contains(did));
    Ok(Value::Bool(served))
}

/// Read-only query: SFU service status including public reachability.
/// Clients use this to determine whether this executor can serve as an
/// SFU relay for remote participants.
async fn sfu_status(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let svc = service()?;
    let reach = svc.reachability();
    let counters = svc.media_counters();
    Ok(serde_json::to_value(SfuStatus {
        reachability: reach.label().to_string(),
        is_public: reach.is_public(),
        bind_address: svc.local_addr().to_string(),
        advertised_address: svc.advertised_addr().map(|a| a.to_string()),
        detail: reach.to_string(),
        loop_iterations: counters.loop_iterations.load(Ordering::Relaxed),
        datagrams_sent: counters.datagrams_sent.load(Ordering::Relaxed),
    })?)
}

/// Read-only query: how many SFU↔SFU pipe transports are fully
/// established right now.  The cascade scenarios poll this to assert
/// the gossip-driven offer/answer round-trip lit up.
async fn cascade_status(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let svc = service()?;
    let room_neighbourhoods = svc.room_neighbourhoods().await;
    let pipes: Vec<SfuCascadePipe> = visible_to(
        &ctx,
        svc.cascade_established_pipes().await,
        |(room_id, _)| room_neighbourhoods.get(room_id).cloned(),
    )?
    .into_iter()
    .map(|(room_id, remote_did)| SfuCascadePipe {
        room_id,
        remote_did,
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
    let svc = service()?;
    let participant_neighbourhoods = svc.participant_neighbourhoods().await;
    let prefs: Vec<SfuParticipantQualityPreference> = visible_to(
        &ctx,
        svc.get_quality_preferences().await,
        |(participant_id, _)| participant_neighbourhoods.get(participant_id).cloned(),
    )?
    .into_iter()
    .map(
        |(participant_id, preference)| SfuParticipantQualityPreference {
            participant_id,
            preference,
        },
    )
    .collect();
    Ok(serde_json::to_value(prefs)?)
}

// ── Registration ────────────────────────────────────────────────────────────

/// Every method checks its capability in its guard. A neighbourhood is named by URL, which
/// no `Owner` reads, so the handlers that name one check membership on this executor
/// themselves ([`member_did`], [`require_owner`], the config creator); `servesAllMembers`
/// and `servesAgents` name a perspective, which its guard checks.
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
    map.method::<SfuPerspectiveParams, bool>("sfu.servesAllMembers", serves_all_members)
        .read()
        .guard(Guard::perspective(neighbourhood_read));
    map.method::<SfuServesAgentsParams, bool>("sfu.servesAgents", serves_agents)
        .read()
        .guard(Guard::perspective(neighbourhood_read));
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

fn neighbourhood_read(_: Vec<String>) -> crate::agent::capabilities::Capability {
    NEIGHBOURHOOD_READ_CAPABILITY.clone()
}

// ── Contracts ──

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SfuNeighbourhoodParams {
    pub neighbourhood_url: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SfuRoomParams {
    pub neighbourhood_url: String,
    pub room_name: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
}

/// `sfu.callLeave`: the session to leave, as its join returned it.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SfuCallLeaveParams {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// The `participantId` the join returned. Only the caller's own session
    /// is left; any other id leaves nothing (`false`).
    pub participant_id: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SfuSetConfigParams {
    pub neighbourhood_url: String,
    pub config: SfuConfig,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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

/// A neighbourhood by its perspective's UUID.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SfuPerspectiveParams {
    pub uuid: String,
}

/// `sfu.servesAgents`: the neighbourhood, and the agents asked about.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SfuServesAgentsParams {
    pub uuid: String,
    /// The agents in one call. List the caller too: the answer is about these
    /// alone, and the executor does not add the caller. An empty list is `false`.
    pub dids: Vec<String>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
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
    use crate::agent::capabilities::get_user_default_capabilities;
    use crate::api::tests::support::{admin_ctx, registered_perspective};
    use crate::api::ws_handler::build_handler_map;
    use serde_json::json;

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

    /// `sfu.servesAgents` answers for the DIDs it is given, and only true for
    /// members of this neighbourhood on this node: who `sfu.callJoin` admits.
    #[tokio::test]
    async fn serves_agents_is_about_the_given_members_of_this_node() {
        crate::sfu::SfuService::install_for_rpc_tests().await;
        let registered = registered_perspective(&[]).await;
        let perspective = crate::perspectives::get_perspective(&registered.0).unwrap();
        let url = format!("neighbourhood://serves-agents-{}", registered.0);
        perspective
            .persisted
            .update(|h| {
                h.shared_url = Some(url.clone());
                h.owners = Some(vec!["did:key:alice".into(), "did:key:bob".into()]);
            })
            .await;
        crate::db_backend::db_backend()
            .add_perspective(&perspective.persisted.snapshot())
            .unwrap();

        let ask = |caller: &str, dids: serde_json::Value| {
            let ctx = Arc::new(RequestContext::user_for_test(
                caller,
                get_user_default_capabilities(),
            ));
            let params = json!({ "uuid": registered.0, "dids": dids });
            async move {
                build_handler_map()
                    .dispatch("sfu.servesAgents", params, ctx)
                    .await
            }
        };
        // A user of this executor who has not joined the neighbourhood.
        let hosted = format!("did:key:hosted-{}", registered.0);
        crate::db_backend::db_backend()
            .add_user(
                &hosted,
                Some(&format!("{}@example.com", registered.0)),
                Some("pw"),
            )
            .unwrap();

        for (dids, served) in [
            (json!(["did:key:alice"]), true),
            (json!(["did:key:alice", "did:key:bob"]), true),
            // One who is not at this node: the call can not go by its SFU.
            (json!(["did:key:alice", "did:key:data"]), false),
            // Hosted here is not enough: `sfu.callJoin` admits members.
            (json!(["did:key:alice", hosted]), false),
            (json!([]), false),
        ] {
            let got = ask("did:key:alice", dids.clone()).await;
            assert_eq!(got.expect("answered"), json!(served), "{dids}");
        }

        let refused = ask("did:key:carol", json!(["did:key:alice"])).await;
        // The guard: a perspective of others reads as not there.
        assert_eq!(refused.expect_err("not a member").code, 404);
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
                "sfu.listRooms",
                "sfu.qualityPreferences",
                "sfu.servesAgents",
                "sfu.servesAllMembers",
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

    /// A browser ends trickle with an empty candidate. The RPC keeps
    /// `candidate` a string, without the browser's line fields. The
    /// classifier drops that string.
    #[test]
    fn an_empty_end_of_candidates_trickle_is_accepted() {
        let params: SfuAddIceCandidateParams = serde_json::from_value(json!({
            "neighbourhoodUrl": "n",
            "roomName": "r",
            "participantId": "P1",
            "candidate": ""
        }))
        .unwrap();
        assert_eq!(params.candidate, "");
        assert!(
            crate::sfu::server::parse_trickle_candidate(&params.candidate)
                .unwrap()
                .is_none()
        );
    }

    /// Resuming another agent's session is 403. A missing room, and an
    /// answer for a session that is not in the room, are ordinary replies.
    #[tokio::test]
    async fn call_resume_for_another_agents_session_is_403() {
        let svc = crate::sfu::SfuService::install_for_rpc_tests().await;
        let url = "neighbourhood://rpc-resume-403";
        let mut caller = str0m::Rtc::builder().build(std::time::Instant::now());
        let mut change = caller.sdp_api();
        change.add_media(
            str0m::media::MediaKind::Audio,
            str0m::media::Direction::SendRecv,
            None,
            None,
            None,
        );
        let offer = serde_json::to_string(&change.apply().unwrap().0).unwrap();
        let session = svc
            .call_join(
                url,
                "r",
                "did:alice",
                "laptop",
                "key-rpc-403",
                &offer,
                false,
                || true,
            )
            .await
            .unwrap();

        let map = build_handler_map();
        // The operator passes the neighbourhood check. The DID is pinned so
        // the refusal is the session's owner, not a missing main-agent DID.
        let bob = Arc::new(RequestContext::for_session(
            crate::agent::session::Session::for_test(crate::agent::session::Principal::Operator)
                .with_did("did:bob"),
        ));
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
