//! Neighbourhood WS-native handlers.
//!
//! Every method that names a perspective declares `Guard::Owns` on it, as the
//! `perspective.*` methods do: a user who learns another user's perspective uuid must not
//! publish it (which adds the caller to its owners), signal or broadcast through it, or read
//! who is in it.

use serde::Deserialize;
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::*;
use crate::agent::{create_signed_expression, AgentContext};
use crate::neighbourhoods::{self, install_neighbourhood_with_context};
use crate::perspectives::admission::{AdmissionOutcome, AdmissionRule};
use crate::types::domain::Perspective as DomainPerspective;
use crate::types::prefixes;
use crate::types::*;

use super::guards::{Guard, IdParam, Owner};
use super::perspectives_ws::guarded_perspective;
use super::types::*;
use super::ws_handler::{HandlerMap, WsRpcError};

// The neighbourhood capabilities name no perspective; the guard's rule adds the owner check.
fn neighbourhood_create(_: Vec<String>) -> Capability {
    NEIGHBOURHOOD_CREATE_CAPABILITY.clone()
}
fn neighbourhood_read(_: Vec<String>) -> Capability {
    NEIGHBOURHOOD_READ_CAPABILITY.clone()
}
fn neighbourhood_update(_: Vec<String>) -> Capability {
    NEIGHBOURHOOD_UPDATE_CAPABILITY.clone()
}

/// The perspective `neighbourhood.publish` shares: `perspectiveUuid` (or the older
/// `perspectiveUUID`).
const PUBLISHED_PERSPECTIVE: IdParam = IdParam::FirstOf(&["perspectiveUuid", "perspectiveUUID"]);

async fn join_neighbourhood(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: JoinNeighbourhoodRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent_context = ctx.acts_as();
    let handle = install_neighbourhood_with_context(body.url, &agent_context)
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(serde_json::to_value(handle)?)
}

async fn publish_neighbourhood(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    // The perspective the guard checked.
    let perspective_uuid = PUBLISHED_PERSPECTIVE.require(&params)?;
    let body: PublishNeighbourhoodRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent_context = ctx.acts_as();
    let url = neighbourhoods::neighbourhood_publish_from_perspective_with_context(
        &perspective_uuid,
        body.link_language,
        body.meta,
        &agent_context,
    )
    .await
    .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::String(url))
}

fn build_signed_perspective(
    payload: &Value,
    signed: bool,
    agent_context: &AgentContext,
) -> Result<PerspectiveExpression, WsRpcError> {
    if signed {
        let perspective_input: crate::types::PerspectiveInput =
            serde_json::from_value(payload.clone()).map_err(|e| {
                WsRpcError::bad_request(format!("Invalid perspective input: {}", e))
            })?;
        let perspective = DomainPerspective::from(perspective_input);
        PerspectiveExpression::signed(perspective, agent_context)
            .map_err(|e| WsRpcError::internal(e.to_string()))
    } else {
        let unsigned: PerspectiveUnsignedInput =
            serde_json::from_value(payload.clone()).map_err(|e| {
                WsRpcError::bad_request(format!("Invalid unsigned perspective input: {}", e))
            })?;
        let links: Vec<DecoratedLinkExpression> = unsigned
            .links
            .into_iter()
            .map(|l| prefixes::expand_link(Link::from(l)).normalize())
            .map(|l| create_signed_expression(l, agent_context))
            .filter_map(Result::ok)
            .map(LinkExpression::from)
            // No `status`: a link language carries a signal's links without one
            // (p-diff-sync's zome type has no such field).
            .map(|l| DecoratedLinkExpression {
                status: None,
                ..DecoratedLinkExpression::own(l, LinkStatus::Shared)
            })
            .collect();
        let perspective = DomainPerspective { links };
        PerspectiveExpression::signed(perspective, agent_context)
            .map_err(|e| WsRpcError::internal(e.to_string()))
    }
}

/// A `neighbourhood.sendBroadcast` slower than this logs where its time went.
const SLOW_BROADCAST: std::time::Duration = std::time::Duration::from_secs(1);

async fn send_broadcast(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: BroadcastRequest = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let start = std::time::Instant::now();
    let (sent, phases) = crate::call_diag::timed(async {
        let agent_context = ctx.acts_as();
        let mut mark = std::time::Instant::now();
        let perspective_instance = guarded_perspective(&params).await?;
        crate::call_diag::phase("perspective_lookup", mark.elapsed());
        mark = std::time::Instant::now();
        let signed_perspective =
            build_signed_perspective(&body.payload, body.signed.unwrap_or(true), &agent_context)?;
        crate::call_diag::phase("sign", mark.elapsed());

        perspective_instance
            .send_broadcast(signed_perspective, body.loopback.unwrap_or(false))
            .await
            .map_err(|e| WsRpcError::internal(e.to_string()))
    })
    .await;
    let total = start.elapsed();
    if total > SLOW_BROADCAST {
        log_slow_broadcast(&params, &ctx, &phases, total, &sent);
    }
    sent?;

    Ok(Value::Bool(true))
}

/// One `[call-diag] event=broadcast.slow` line: where a slow broadcast spent its time.
/// `language` is the hand-off to the link language: since #1855 the remote send is queued
/// for a background task, so `language_queue` (the wait behind the language's other calls)
/// and `language_call` (the call itself) are only set by a send made inside the RPC, and
/// `language_other` is the rest of `language`.
fn log_slow_broadcast(
    params: &Value,
    ctx: &RequestContext,
    phases: &[(&'static str, std::time::Duration)],
    total: std::time::Duration,
    sent: &Result<(), WsRpcError>,
) {
    use crate::call_diag::phase_ms;
    let language = phase_ms(phases, "language");
    let queue = phase_ms(phases, "language_queue");
    let call = phase_ms(phases, "language_call");
    crate::call_diag!(
        log::Level::Warn,
        "broadcast.slow",
        "perspective" => params.get("uuid").and_then(Value::as_str).unwrap_or_default(),
        "did" => crate::api::ws_rpc::caller_label(ctx),
        "payload_bytes" => params.get("payload").map_or(0, |p| p.to_string().len()),
        "perspective_lookup_ms" => phase_ms(phases, "perspective_lookup"),
        "sign_ms" => phase_ms(phases, "sign"),
        "handle_lock_ms" => phase_ms(phases, "handle_lock"),
        "local_delivery_ms" => phase_ms(phases, "local_delivery"),
        "link_language_lock_ms" => phase_ms(phases, "link_language_lock"),
        "language_queue_ms" => queue,
        "language_call_ms" => call,
        "language_other_ms" => language.saturating_sub(queue + call),
        "total_ms" => total.as_millis(),
        "outcome" => match sent {
            Ok(()) => "ok".to_string(),
            Err(e) => format!("error:{}", e.code),
        },
    );
}

async fn send_signal(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: SignalRequest = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent_context = ctx.acts_as();
    let perspective_instance = guarded_perspective(&params).await?;

    let signed_perspective =
        build_signed_perspective(&body.payload, body.signed.unwrap_or(true), &agent_context)?;

    perspective_instance
        .send_signal(body.remote_agent_did, signed_perspective)
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

/// `neighbourhood.setAdmissionRule`: the creator's rule for who may join.
async fn set_admission_rule(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: NeighbourhoodAdmissionRuleParams = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let perspective_instance = guarded_perspective(&params).await?;
    perspective_instance
        .set_admission_rule(body.rule, &ctx.acts_as())
        .await?;
    Ok(Value::Bool(true))
}

/// `neighbourhood.admissionRule`: the rule this executor derives from the links it holds, or
/// `null` while none has arrived.
async fn admission_rule(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective_instance = guarded_perspective(&params).await?;
    let standing = perspective_instance.admission_standing().await?;
    Ok(serde_json::to_value(standing.rule)?)
}

/// `neighbourhood.requestAdmission`: asks the members to count the caller in, with the
/// credentials the app passes.
async fn request_admission(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: NeighbourhoodRequestAdmissionParams = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let perspective_instance = guarded_perspective(&params).await?;
    let outcome = perspective_instance
        .request_admission(&ctx.acts_as(), body.vrcs)
        .await?;
    Ok(serde_json::to_value(outcome)?)
}

async fn set_online_status(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: SetOnlineStatusRequest = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent_context = ctx.acts_as();
    let perspective_instance = guarded_perspective(&params).await?;

    let signed_perspective =
        build_signed_perspective(&body.status, body.signed.unwrap_or(true), &agent_context)?;

    perspective_instance
        .set_online_status(signed_perspective, &agent_context)
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

/// The caller's own online status in the neighbourhood, as it last set it
/// here, or `null`. Lets a client change part of its status without
/// replacing the rest.
async fn own_online_status(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective = guarded_perspective(&params).await?;
    let did = crate::agent::did_for_context(&ctx.acts_as())
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(serde_json::to_value(
        perspective.online_status_of(&did).await,
    )?)
}

async fn has_telepresence(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective = guarded_perspective(&params).await?;
    Ok(Value::Bool(perspective.has_telepresence_adapter().await))
}

async fn online_agents(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective = guarded_perspective(&params).await?;

    let agents = perspective
        .online_agents()
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(serde_json::to_value(agents)?)
}

/// The other agents in the neighbourhood: every member but the caller's own agent.
async fn other_agents(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let perspective = guarded_perspective(&params).await?;
    let current_user_did = crate::agent::did_for_context(&ctx.acts_as())
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    let all_dids = perspective
        .others()
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    let others: Vec<String> = all_dids
        .into_iter()
        .filter(|did| did != &current_user_did)
        .collect();

    Ok(serde_json::to_value(others)?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    // The caller joins and publishes as itself (`ctx.acts_as()`).
    map.method::<JoinNeighbourhoodRequest, PerspectiveHandle>(
        "neighbourhood.join",
        join_neighbourhood,
    )
    .long()
    .guard(Guard::Cap(NEIGHBOURHOOD_READ_CAPABILITY.clone()));
    // Publishing adds the caller to the perspective's owners, so it needs the perspective.
    map.method::<PublishNeighbourhoodRequest, String>(
        "neighbourhood.publish",
        publish_neighbourhood,
    )
    .long()
    .guard(Guard::Owns {
        cap: neighbourhood_create,
        id: PUBLISHED_PERSPECTIVE,
        owner: Owner::Perspective,
    });
    // The perspective that holds the neighbourhood decides who may use it.
    map.method::<NeighbourhoodBroadcastParams, bool>("neighbourhood.sendBroadcast", send_broadcast)
        .guard(Guard::perspective(neighbourhood_update));
    map.method::<NeighbourhoodSignalParams, bool>("neighbourhood.sendSignal", send_signal)
        .guard(Guard::perspective(neighbourhood_update));
    map.method::<NeighbourhoodAdmissionRuleParams, bool>(
        "neighbourhood.setAdmissionRule",
        set_admission_rule,
    )
    .guard(Guard::perspective(neighbourhood_update));
    map.method::<NeighbourhoodUuidParams, Option<AdmissionRule>>(
        "neighbourhood.admissionRule",
        admission_rule,
    )
    .read()
    .guard(Guard::perspective(neighbourhood_read));
    map.method::<NeighbourhoodRequestAdmissionParams, AdmissionOutcome>(
        "neighbourhood.requestAdmission",
        request_admission,
    )
    .long()
    .guard(Guard::perspective(neighbourhood_update));
    map.method::<NeighbourhoodOnlineStatusParams, bool>(
        "neighbourhood.setOnlineStatus",
        set_online_status,
    )
    .guard(Guard::perspective(neighbourhood_update));
    map.method::<NeighbourhoodUuidParams, Option<PerspectiveExpression>>(
        "neighbourhood.ownOnlineStatus",
        own_online_status,
    )
    .read()
    .guard(Guard::perspective(neighbourhood_read));
    map.method::<NeighbourhoodUuidParams, bool>("neighbourhood.hasTelepresence", has_telepresence)
        .read()
        .guard(Guard::perspective(neighbourhood_read));
    map.method::<NeighbourhoodUuidParams, Vec<OnlineAgent>>(
        "neighbourhood.onlineAgents",
        online_agents,
    )
    .read()
    .guard(Guard::perspective(neighbourhood_read));
    map.method::<NeighbourhoodUuidParams, Vec<String>>("neighbourhood.otherAgents", other_agents)
        .read()
        .guard(Guard::perspective(neighbourhood_read));
}

// ── Contracts ──

/// A perspective to sign and send: signed links when `signed` is true or
/// absent, bare links when `signed` is false.
#[derive(Deserialize, TS)]
#[serde(untagged)]
#[ts(export)]
pub enum NeighbourhoodPerspectivePayload {
    Signed(NeighbourhoodSignedPerspective),
    Unsigned(PerspectiveUnsignedInput),
}

/// Wire shape of `crate::types::PerspectiveInput`, named apart from the
/// api `PerspectiveInput` so the two TypeScript files do not collide.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodSignedPerspective {
    pub links: Vec<LinkExpressionInput>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodAdmissionRuleParams {
    pub uuid: String,
    pub rule: AdmissionRule,
}

/// `neighbourhood.requestAdmission`: `vrcs` are the caller's relationship credentials, as the
/// client's `vouch::credentials` reads them from the private record. An open rule needs none.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodRequestAdmissionParams {
    pub uuid: String,
    pub vrcs: Vec<crate::identity::types::Vrc>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodUuidParams {
    pub uuid: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodBroadcastParams {
    pub uuid: String,
    pub payload: NeighbourhoodPerspectivePayload,
    #[ts(optional)]
    pub signed: Option<bool>,
    #[ts(optional)]
    pub loopback: Option<bool>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodSignalParams {
    pub uuid: String,
    pub remote_agent_did: String,
    pub payload: NeighbourhoodPerspectivePayload,
    #[ts(optional)]
    pub signed: Option<bool>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NeighbourhoodOnlineStatusParams {
    pub uuid: String,
    pub status: NeighbourhoodPerspectivePayload,
    #[ts(optional)]
    pub signed: Option<bool>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// A signal as a link language delivers it on another node: p-diff-sync's
    /// zome carries each link as author, data, timestamp and a proof of key and
    /// signature, so nothing else survives the trip.
    fn through_link_language(signal: &PerspectiveExpression) -> PerspectiveExpression {
        let mut value = serde_json::to_value(signal).unwrap();
        for link in value["data"]["links"].as_array_mut().unwrap() {
            let link = link.as_object_mut().unwrap();
            link.retain(|key, _| ["author", "data", "timestamp", "proof"].contains(&key.as_str()));
            let proof = link["proof"].as_object_mut().unwrap();
            proof.retain(|key, _| ["key", "signature"].contains(&key.as_str()));
        }
        serde_json::from_value(value).unwrap()
    }

    // `sendBroadcastU` / `sendSignalU` / `setOnlineStatusU`: the executor signs
    // the links and the perspective. A remote receiver must verify both.
    #[test]
    fn an_unsigned_payload_verifies_after_crossing_a_link_language() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let payload = json!({ "links": [
            { "source": "{\"kind\":\"description\"}", "predicate": "ad4m://session/rtc", "target": "*" },
        ]});
        let signal = build_signed_perspective(&payload, false, &AgentContext::main_agent())
            .unwrap_or_else(|e| panic!("signing failed: {}", e.message));

        let mut received = through_link_language(&signal);
        assert!(
            received.signature_holds(),
            "the envelope holds before the links are judged again"
        );
        received.verify_signatures();

        assert_eq!(
            received.data.links[0].proof.valid,
            Some(true),
            "link signature"
        );
        assert_eq!(
            received.data.links[0].verdict,
            Some(crate::identity::verdict::LinkVerdict::Valid),
            "link verdict"
        );
        assert_eq!(received.proof.valid, Some(true), "perspective signature");
    }

    /// A signal an agent of this executor sends to another agent of it (`sendSignal`, and the
    /// local delivery and the loopback of `sendBroadcast`) is judged on the sender's own key,
    /// as a link the agent writes is: a signer's head the store confirmed more than
    /// `ADMIT_FRESHNESS` ago does not make its signal `cantCheck`, so the mesh of a call does not
    /// drop the signalling of two tenants of one host a minute after their logs were read.
    #[tokio::test]
    async fn a_signal_between_agents_of_this_executor_counts_on_a_stale_head() {
        use crate::events::Topic;
        use crate::identity::cache::tests::TestLog;
        use crate::identity::cache::{global_key_map, TrustedLog};
        use crate::identity::resolver::ADMIT_FRESHNESS;
        use crate::perspectives::perspective_instance::PerspectiveInstance;
        use ad4m_identity_core::build::Signer;

        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let main = crate::agent::did();
        // The main agent's key is the device of a log the store last confirmed long ago.
        let secret = crate::wallet::wallet_backend()
            .get_secret_key(crate::wallet::KEY_NAME_MAIN)
            .expect("the test wallet holds the main key");
        let device = ed25519_dalek::SigningKey::from_bytes(
            &secret[..32]
                .try_into()
                .expect("the wallet holds a 32-byte ed25519 secret"),
        );
        let log = TestLog::with_device(110, device);
        assert_eq!(format!("did:key:{}", log.device.key()), main);
        let map = global_key_map();
        map.publish(
            &log.scid(),
            TrustedLog {
                state: log.chain().state().clone(),
                trusted: 0,
            },
        );
        map.note_confirmed(
            &log.scid(),
            chrono::Utc::now().timestamp() as u64 - ADMIT_FRESHNESS - 10,
        );

        let run = uuid::Uuid::new_v4().to_string();
        let instance = PerspectiveInstance::new(
            PerspectiveHandle {
                uuid: run.clone(),
                shared_url: Some(format!("neighbourhood://{run}")),
                owners: Some(vec![main.clone(), "did:key:tenant-b".to_string()]),
                ..Default::default()
            },
            None,
        );
        let payload = json!({ "links": [
            { "source": "{\"kind\":\"description\"}", "predicate": "ad4m://session/rtc", "target": "*" },
        ]});
        let signal = build_signed_perspective(&payload, false, &AgentContext::main_agent())
            .unwrap_or_else(|e| panic!("signing failed: {}", e.message));

        let mut published = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let delivered = |published: &mut tokio::sync::broadcast::Receiver<
            std::sync::Arc<crate::events::Event>,
        >| {
            let mut got = Vec::new();
            while let Ok(event) = published.try_recv() {
                if event.topic == Topic::NeighbourhoodSignal
                    && event.perspective.as_deref() == Some(run.as_str())
                {
                    let signal = &event.payload["signal"];
                    got.push((
                        signal["proof"]["valid"].clone(),
                        signal["data"]["links"][0]["proof"]["valid"].clone(),
                    ));
                }
            }
            got
        };

        instance
            .send_signal("did:key:tenant-b".to_string(), signal.clone())
            .await
            .expect("an owner's signal is delivered here");
        assert_eq!(
            delivered(&mut published),
            vec![(json!(true), json!(true))],
            "sendSignal to another agent of this executor"
        );

        // No link language: the broadcast fails after its local delivery.
        let _ = instance.send_broadcast(signal, true).await;
        tokio::task::yield_now().await;
        let got = delivered(&mut published);
        assert_eq!(
            got.len(),
            4,
            "two copies to each of the two owners: {got:?}"
        );
        assert!(
            got.iter().all(|g| *g == (json!(true), json!(true))),
            "sendBroadcast on this executor: {got:?}"
        );
        map.forget(&log.scid());
    }

    // `sendSignal` / `setOnlineStatus` with a link the caller built: the executor
    // passes it on as given, and the receiver marks a bad signature invalid. The
    // SDK's telepresence payloads carry that verdict.
    #[test]
    fn a_forged_link_in_a_payload_comes_back_invalid() {
        use crate::identity::verdict::{InvalidReason, LinkVerdict};
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let signal: PerspectiveExpression = serde_json::from_value(json!({
            "author": "did:test",
            "timestamp": "2026-10-30T00:00:00.000Z",
            "data": { "links": [{
                "author": "did:test",
                "timestamp": "2026-10-30T00:00:00.000Z",
                "data": { "source": "alice", "target": "bob", "predicate": "signal" },
                "proof": { "key": "key", "signature": "sig" },
            }]},
            "proof": { "key": "key", "signature": "sig" },
        }))
        .unwrap();

        let mut received = through_link_language(&signal);
        received.verify_signatures();

        let link = &received.data.links[0];
        assert_eq!(link.proof.valid, Some(false));
        assert_eq!(link.proof.invalid, Some(true));
        assert_eq!(
            link.verdict,
            Some(LinkVerdict::Invalid(InvalidReason::BadSignature))
        );
        assert_eq!(
            serde_json::to_value(&link.verdict).unwrap(),
            json!({ "kind": "invalid", "reason": "badSignature" })
        );
    }

    /// The `broadcast.slow` line a broadcast past the 1 s bound gets, from the phases it
    /// recorded: one warning, each phase in its own field, `language_other` the language
    /// hand-off less its queue and call, the total, the payload's size, the caller and the
    /// outcome. The real wait past the bound is
    /// `broadcast_diag_tests::a_slow_broadcast_logs_its_phases_and_names_the_largest`.
    #[test]
    fn a_slow_broadcast_line_names_each_phase() {
        use crate::call_diag::capture;
        use std::time::Duration;
        let ms = Duration::from_millis;
        let phases = [
            ("perspective_lookup", ms(1)),
            ("sign", ms(2)),
            ("handle_lock", ms(3)),
            ("local_delivery", ms(4)),
            ("link_language_lock", ms(1200)),
            ("language", ms(30)),
            ("language_queue", ms(10)),
            ("language_call", ms(15)),
        ];
        let ctx = RequestContext::operator_for_test();
        let ok_uuid = uuid::Uuid::new_v4().to_string();
        let params = json!({ "uuid": ok_uuid, "payload": { "links": [] } });
        log_slow_broadcast(&params, &ctx, &phases, ms(1300), &Ok(()));

        let lines = capture::lines("broadcast.slow", &[&format!("perspective={ok_uuid}")]);
        assert_eq!(lines.len(), 1, "{lines:?}");
        assert_eq!(lines[0].level, log::Level::Warn);
        let line = &lines[0].line;
        capture::assert_format(line);
        let field =
            |key: &str| capture::field(line, key).unwrap_or_else(|| panic!("no {key} in {line}"));
        for (key, value) in [
            ("perspective_lookup_ms", "1"),
            ("sign_ms", "2"),
            ("handle_lock_ms", "3"),
            ("local_delivery_ms", "4"),
            ("link_language_lock_ms", "1200"),
            ("language_queue_ms", "10"),
            ("language_call_ms", "15"),
            ("language_other_ms", "5"),
            ("total_ms", "1300"),
            ("did", "admin"),
            ("outcome", "ok"),
        ] {
            assert_eq!(field(key), value, "{key} in {line}");
        }
        assert_eq!(
            field("payload_bytes"),
            params["payload"].to_string().len().to_string()
        );

        let failed_uuid = uuid::Uuid::new_v4().to_string();
        let failed = json!({ "uuid": failed_uuid, "payload": { "links": [] } });
        log_slow_broadcast(
            &failed,
            &ctx,
            &phases,
            ms(1300),
            &Err(WsRpcError::internal("x")),
        );
        let lines = capture::lines("broadcast.slow", &[&format!("perspective={failed_uuid}")]);
        assert_eq!(lines.len(), 1, "{lines:?}");
        assert_eq!(
            capture::field(&lines[0].line, "outcome").as_deref(),
            Some(format!("error:{}", WsRpcError::internal("x").code).as_str())
        );
    }
}
