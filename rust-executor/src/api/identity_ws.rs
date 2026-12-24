//! The `identity.*` WS RPC calls with their guards (the table in
//! `tests::every_identity_call_has_its_guard`). "The agent's own session" is `Cap(…)` with the
//! handler acting for `RequestContext::acts_as()`: the main agent for the operator and the main
//! agent's apps, the managed agent for a user. The work is in `identity::service`.

use std::sync::Arc;

use ad4m_identity_core::{Event, FoldError, FormatError};
use serde_json::value::RawValue;
use serde_json::Value;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};
use crate::agent::capabilities::{
    AGENT_READ_CAPABILITY, AGENT_SIGN_CAPABILITY, AGENT_UPDATE_CAPABILITY,
};
use crate::agent::AgentContext;
use crate::identity::types::{
    AcceptJoinParams, ApprovalRequest, CancelJoinParams, CancelPendingParams, ClaimOfferParams,
    ClaimOfferResult, CosignInceptParams, DeleteRequestParams, DeviceKeys, DeviceRequest,
    DeviceView, DidResolutionResult, EndPreparedParams, HolderFact, IdentityLog, IdentityStatus,
    InboxAckParams, InboxEntry, InboxPutParams, InboxStored, JoinAccepted, JoinCancelled,
    JoinStatus, JoinStatusParams, KeyOwner, KeyOwnerParams, LogParams, OfferListing, OfferOpened,
    OffersParams, OpenOfferParams, PendingChange, PostPendingParams, PostRequestParams,
    PrepareDeviceParams, PreparedDevice, PreparedEnded, PublishParams, RecordKey, RecordParams,
    RecordPutParams, RecordStored, RecoveryApproval, RequestPosted, RequestsParams, ResetLogParams,
    ResolveParams, SealedInboxMessage, SignHolderFactParams, SignedHead, StoredRecord,
    UnwrapRecordKeyParams, VrcCheckParams, VrcOffer, VrcProposeParams, VrcReceiveParams,
    VrcReceived, VrcSealed, VrcVerdict,
};
use crate::identity::types::{
    DiscoveryAskParams, DiscoveryAsked, DiscoveryConsent, DiscoveryOpenAsk, DiscoveryReceiveParams,
    DiscoveryReceived,
};
use crate::types::RequestContext;

fn parse<T: serde::de::DeserializeOwned>(params: Value) -> Result<T, WsRpcError> {
    serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {e}")))
}

fn answer<T: serde::Serialize>(value: T) -> Result<Value, WsRpcError> {
    Ok(serde_json::to_value(value)?)
}

/// The refusal of an `identity.publish` or `identity.cosignIncept` frame whose event (in
/// `params.events`, `params.event`) names a member twice, or whose frame repeats `params`,
/// `events` or `event`: `invalid: DuplicateMember (…)`, the
/// rule's name as the store gives it. The socket reads a frame into a `Value`, which keeps only the
/// last of the two, so the frame's own text is read here; every other rule of the event format
/// the handler applies to the values. `None` for another method, or a frame this does not read
/// (its params outside the contract, which dispatch refuses).
pub(crate) fn duplicate_member_refusal(method: &str, frame: &str) -> Option<WsRpcError> {
    #[derive(serde::Deserialize)]
    struct Frame<'a> {
        #[serde(borrow, default)]
        params: Option<Params<'a>>,
    }
    #[derive(serde::Deserialize)]
    struct Params<'a> {
        #[serde(borrow, default)]
        events: Option<Vec<&'a RawValue>>,
        #[serde(borrow, default)]
        event: Option<&'a RawValue>,
    }
    if !matches!(method, "identity.publish" | "identity.cosignIncept") {
        return None;
    }
    let refusal = |e: FormatError| WsRpcError::bad_request(format!("invalid: {} ({e})", e.name()));
    // A repeated `params`, `events` or `event` is a duplicate member too: the frame's `Value`
    // would carry only the last copy. The derived `Deserialize` refuses it as a duplicate field.
    let params = match serde_json::from_str::<Frame>(frame) {
        Ok(frame) => frame.params?,
        Err(e) => {
            let text = e.to_string();
            let name = text.strip_prefix("duplicate field `")?.split('`').next()?;
            return Some(refusal(FormatError::DuplicateMember(name.to_string())));
        }
    };
    let texts = match method {
        "identity.publish" => params.events.unwrap_or_default(),
        _ => params.event.into_iter().collect(),
    };
    texts
        .iter()
        .find_map(|text| match Event::from_json_text(text.get()) {
            Err(FoldError::Format(e @ FormatError::DuplicateMember(_))) => Some(e),
            _ => None,
        })
        .map(refusal)
}

async fn status(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(
        crate::identity::service()?
            .status_with_store_protocol(&ctx.acts_as())
            .await?,
    )
}

async fn log(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: LogParams = parse(params)?;
    let log = crate::identity::service()?
        .log(&p.did, p.from.unwrap_or(0), p.fresh.unwrap_or(false))
        .await?;
    answer(log)
}

async fn key_owner(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: KeyOwnerParams = parse(params)?;
    answer(crate::identity::service()?.key_owner(&p.key).await?)
}

async fn reset_log(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: ResetLogParams = parse(params)?;
    answer(crate::identity::service()?.reset_log(&p.did).await?)
}

/// A DID resolution result in every case: a refusal is `didResolutionMetadata.error`, not an
/// RPC error.
async fn resolve(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: ResolveParams = parse(params)?;
    let result = crate::identity::service()?
        .resolver
        .resolve_as(&p.did_url, p.fresh.unwrap_or(false), p.accept.as_deref())
        .await;
    answer(result)
}

/// `identity.cosignIncept`. From the custody credential the incept may list the custody
/// service's own X25519 key as this device's `enc`; from any other caller only the wallet's.
async fn cosign_incept(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: CosignInceptParams = parse(params)?;
    let custody =
        crate::identity::custody::admit(&ctx.session, crate::config::custody_channel_on()).is_ok();
    answer(
        crate::identity::service()?
            .cosign_incept(&ctx.acts_as(), &p.event, custody)
            .await?,
    )
}

async fn publish(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: PublishParams = parse(params)?;
    answer(
        crate::identity::service()?
            .publish(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.unlinkSelf`: this agent's device key unlinks itself from its identity and is dead
/// on this executor (`identity::unlink`).
async fn unlink_self(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(
        crate::identity::service()?
            .unlink_self(&ctx.acts_as())
            .await?,
    )
}

async fn open_offer(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: OpenOfferParams = parse(params)?;
    answer(
        crate::identity::service()?
            .open_offer(&p.signed_offer)
            .await?,
    )
}

async fn offers(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: OffersParams = parse(params)?;
    answer(
        crate::identity::service()?
            .offers(&p.request, p.wait.unwrap_or(0))
            .await?,
    )
}

async fn claim_offer(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: ClaimOfferParams = parse(params)?;
    let can_keep_master = p.can_keep_master.unwrap_or(false);
    // Only the custody service may say this device keeps the master key, and only with its
    // own key: the master key is sealed to it, never to a key this executor holds.
    if can_keep_master || p.enc.is_some() {
        crate::identity::custody::admit(&ctx.session, crate::config::custody_channel_on())?;
    }
    match (can_keep_master, &p.enc) {
        (true, None) => {
            return Err(WsRpcError::bad_request(
                "no-custody-enc: canKeepMaster needs enc, the custody service's X25519 key",
            ))
        }
        (false, Some(_)) => {
            return Err(WsRpcError::bad_request(
                "invalid: enc is the key of a device that keeps the master key; it needs \
                 canKeepMaster",
            ))
        }
        _ => {}
    }
    let offer = crate::identity::service::parse_offer(&p.offer)?;
    answer(
        crate::identity::service()?
            .claims()
            .claim(&ctx.acts_as(), &offer, p.enc.as_deref(), p.hint)
            .await?,
    )
}

async fn join_status(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: JoinStatusParams = parse(params)?;
    answer(
        crate::identity::service()?
            .claims()
            .join_status(&ctx.acts_as(), &p.offer_id)
            .await?,
    )
}

/// `identity.acceptJoin`: the person at this computer accepts the main agent's held first-run
/// claim (operator, this machine only).
async fn accept_join(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: AcceptJoinParams = parse(params)?;
    answer(
        crate::identity::service()?
            .claims()
            .accept_join(&AgentContext::main_agent(), &p.offer_id)
            .await?,
    )
}

/// `identity.cancelJoin`: the main agent's claim never binds (operator, this machine only).
async fn cancel_join(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: CancelJoinParams = parse(params)?;
    answer(
        crate::identity::service()?
            .claims()
            .cancel_join(&AgentContext::main_agent(), &p.offer_id)?,
    )
}

async fn devices(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(crate::identity::service()?.devices(&ctx.acts_as()).await?)
}

/// `identity.prepareDevice`: this executor's device string; its pre-join inbox is read until
/// the string expires, and a valid ticket is claimed (`identity::inbox`). With `enc` (the
/// custody service's key, the custody channel only) the claim says `canKeepMaster`.
async fn prepare_device(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: PrepareDeviceParams = parse(params)?;
    if p.enc.is_some() {
        crate::identity::custody::admit(&ctx.session, crate::config::custody_channel_on())?;
    }
    let service = crate::identity::service()?;
    answer(crate::identity::inbox::prepare_device(&service, p.enc).await?)
}

/// `identity.endPrepared`: ends a device string's read and cancels every claim it made, on
/// this executor only (`identity::inbox`).
async fn end_prepared(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: EndPreparedParams = parse(params)?;
    answer(crate::identity::service()?.end_prepared(&p.device).await?)
}

async fn inbox_put(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: InboxPutParams = parse(params)?;
    answer(crate::identity::service()?.inbox_put(&p).await?)
}

/// `identity.inbox`: the main agent's waiting messages, by id and times only.
async fn inbox(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(
        crate::identity::service()?
            .pull_inbox(
                &AgentContext::main_agent(),
                crate::config::custody_channel_on(),
            )
            .await?,
    )
}

/// `identity.inboxSealed`: the custody channel's call; the main agent's joined messages,
/// still sealed to the custody service's key.
async fn inbox_sealed(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    crate::identity::custody::admit(&ctx.session, crate::config::custody_channel_on())?;
    answer(
        crate::identity::service()?
            .inbox_sealed(&AgentContext::main_agent())
            .await?,
    )
}

/// `identity.inboxAck`: deletes a joined message. With the custody channel the joined inbox
/// holds master keys for the custody service, which reads them (`identity.inboxSealed`) until
/// it acknowledges each: only the custody service acknowledges, so the admin credential an
/// app's window may hold cannot drop a master key before the custody service has it. The
/// custody service acknowledges a stale or false message too, once it opened it.
async fn inbox_ack(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let channel_on = crate::config::custody_channel_on();
    if channel_on {
        crate::identity::custody::admit(&ctx.session, channel_on)?;
    }
    let p: InboxAckParams = parse(params)?;
    answer(
        crate::identity::service()?
            .inbox_ack(&AgentContext::main_agent(), &p.id)
            .await?,
    )
}

async fn record(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: RecordParams = parse(params)?;
    answer(
        crate::identity::service()?
            .record(&ctx.acts_as(), &p)
            .await?,
    )
}

async fn record_put(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: RecordPutParams = parse(params)?;
    answer(
        crate::identity::service()?
            .record_put(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.unwrapRecordKey`: the main agent's wallet-encrypted record key of one version,
/// for a local operator or the desktop custody service when the wallet owns the entry.
async fn unwrap_record_key(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    crate::identity::custody::require_main_agent(&ctx.acts_as())?;
    let p: UnwrapRecordKeyParams = parse(params)?;
    answer(
        crate::identity::service()?
            .unwrap_record_key(&AgentContext::main_agent(), &p)
            .await?,
    )
}

/// `identity.signHolderFact`: the custody channel's call. This device's word on whether it
/// keeps the master key decides where the next one is sent and what counts as a copy, so only
/// the custody service, which keeps that key, has the main agent's device key sign it.
async fn sign_holder_fact(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    crate::identity::custody::admit(&ctx.session, crate::config::custody_channel_on())?;
    let p: SignHolderFactParams = parse(params)?;
    answer(
        crate::identity::service()?
            .sign_holder_fact(&AgentContext::main_agent(), &p)
            .await?,
    )
}

async fn requests(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: RequestsParams = parse(params)?;
    answer(
        crate::identity::service()?
            .requests(&ctx.acts_as(), &p)
            .await?,
    )
}

async fn post_request(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: PostRequestParams = parse(params)?;
    answer(
        crate::identity::service()?
            .post_request(&ctx.acts_as(), &p)
            .await?,
    )
}

async fn delete_request(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: DeleteRequestParams = parse(params)?;
    answer(
        crate::identity::service()?
            .delete_request(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.rekey`: a new main wallet key; every place that holds the main agent's DID moves
/// to it (`identity::rekey`).
async fn rekey(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(crate::identity::rekey::rekey_main().await?)
}

/// `identity.custodyStatus`: the custody channel is open, and the main agent's device keys
/// (public keys only).
async fn custody_status(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    crate::identity::custody::admit(&ctx.session, crate::config::custody_channel_on())?;
    answer(crate::identity::custody::main_device_keys()?)
}

/// `identity.pending`: this agent's identity's events that wait in the store.
async fn pending(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(crate::identity::service()?.pending(&ctx.acts_as()).await?)
}

/// `identity.postPending`: the store gets a `guard` or `recover` to hold.
async fn post_pending(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: PostPendingParams = parse(params)?;
    answer(crate::identity::service()?.post_pending(p.event).await?)
}

/// `identity.cancelPending`: the store gets the master key's cancel request as signed.
async fn cancel_pending(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: CancelPendingParams = parse(params)?;
    answer(
        crate::identity::service()?
            .cancel_pending(&p.id, &p.request)
            .await?,
    )
}

/// `identity.vrcOffer`: an offer for a relationship credential, for this agent's device key.
async fn vrc_offer(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(
        crate::identity::service()?
            .vrc_offer(&ctx.acts_as())
            .await?,
    )
}

/// `identity.approveRecovery`: the main agent's device key approves another identity's
/// `recover`. The person at this computer decides, so only the operator on this machine.
async fn approve_recovery(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: ApprovalRequest = parse(params)?;
    answer(
        crate::identity::service()?
            .approve_recovery(&AgentContext::main_agent(), &p)
            .await?,
    )
}

/// `identity.vrcPropose`: the sealed proposal for another person's offer.
async fn vrc_propose(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: VrcProposeParams = parse(params)?;
    answer(
        crate::identity::service()?
            .vrc_propose(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.vrcReceive`: opens a sealed relationship message and stores its credential.
async fn vrc_receive(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: VrcReceiveParams = parse(params)?;
    answer(
        crate::identity::service()?
            .vrc_receive(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.vrcCheck`: a credential against the logs of both its identities.
async fn vrc_check(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: VrcCheckParams = parse(params)?;
    answer(crate::identity::service()?.vrc_check(&p).await?)
}

/// `identity.discoveryConsent`: what this person lets contacts' asks do, by context.
async fn discovery_consent(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(
        crate::identity::service()?
            .discovery_consents(&ctx.acts_as())
            .await?,
    )
}

/// `identity.discoverySetConsent`: turns `relay` and `introduce` on or off for one context.
async fn discovery_set_consent(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let p: DiscoveryConsent = parse(params)?;
    answer(
        crate::identity::service()?
            .discovery_set_consent(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.discoveryAsk`: asks each contact of a context who they know.
async fn discovery_ask(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: DiscoveryAskParams = parse(params)?;
    answer(
        crate::identity::service()?
            .discovery_ask(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.discoveryReceive`: opens a sealed discovery message and answers it as consent allows.
async fn discovery_receive(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: DiscoveryReceiveParams = parse(params)?;
    answer(
        crate::identity::service()?
            .discovery_receive(&ctx.acts_as(), &p)
            .await?,
    )
}

/// `identity.discoveryAsks`: the asks of this agent that wait for answers.
async fn discovery_asks(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(crate::identity::service()?.discovery_asks(&ctx.acts_as())?)
}

/// The `identity.*` methods and their guards.
pub fn register_ws_handlers(map: &mut HandlerMap) {
    // This agent's identity: a key log is public, the agent's own status is its session's.
    map.method::<NoParams, IdentityStatus>("identity.status", status)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Any identity's log: a key log is public, so the handler serves any identity.
    map.method::<LogParams, IdentityLog>("identity.log", log)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // The identity whose log lists a key: the store's key index, public like the logs.
    map.method::<KeyOwnerParams, Option<KeyOwner>>("identity.keyOwner", key_owner)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Any DID's document: public data derived from public logs.
    map.method::<ResolveParams, DidResolutionResult>("identity.resolve", resolve)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Drops this executor's copy of a log (the way out of a fork): the operator only.
    map.method::<ResetLogParams, bool>("identity.resetLog", reset_log)
        .guard(Guard::Operator);
    // Signs with the agent's own device key, and publishes what the custody service signed.
    // Both can bind the agent to an identity for good, so for the main agent only the
    // operator: every app holds these
    // capabilities by default. A user acts for their own agent. The private record and the
    // request box below take the same guard: they speak for this device to the identity's
    // other devices.
    map.method::<CosignInceptParams, Value>("identity.cosignIncept", cosign_incept)
        .guard(Guard::UserOrOperator(AGENT_SIGN_CAPABILITY.clone()));
    map.method::<PublishParams, SignedHead>("identity.publish", publish)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    // The device leaves the identity with its own key, no master key, and the key is dead for
    // good: for the main agent the operator, as `identity.publish`; for a managed agent only
    // the user's own login, never an app the user approved.
    map.method::<NoParams, SignedHead>("identity.unlinkSelf", unlink_self)
        .guard(Guard::UserLoginOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<OpenOfferParams, OfferOpened>("identity.openOffer", open_offer)
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<OffersParams, Vec<OfferListing>>("identity.offers", offers)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Claims with the acting agent's wallet key: for the main agent the operator only, a user
    // for their own agent. The first-link rule runs inside `claim`, so it never depends on
    // this guard.
    map.method::<ClaimOfferParams, ClaimOfferResult>("identity.claimOffer", claim_offer)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    // A write, though it answers a state: on `spent` it binds the claiming agent to the identity
    // and may record the operator, so a client does not replay it as a read.
    map.method::<JoinStatusParams, JoinStatus>("identity.joinStatus", join_status)
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // The person at this computer accepts a first-run claim (one that would record the
    // operator) before the main agent joins, or cancels any claim not yet joined: the
    // operator on this machine only, so whoever sees the device string and delivers a ticket
    // first does not take the desktop.
    map.method::<AcceptJoinParams, JoinAccepted>("identity.acceptJoin", accept_join)
        .local_only()
        .guard(Guard::Operator);
    map.method::<CancelJoinParams, JoinCancelled>("identity.cancelJoin", cancel_join)
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, Vec<DeviceView>>("identity.devices", devices)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // The device inbox of this executor's main key: the operator on this machine only. Its
    // device string, its messages and the claim of a ticket are the main agent's.
    map.method::<PrepareDeviceParams, PreparedDevice>("identity.prepareDevice", prepare_device)
        .local_only()
        .guard(Guard::Operator);
    // The person here cancelled the code screen: no claim of that device string binds.
    map.method::<EndPreparedParams, PreparedEnded>("identity.endPrepared", end_prepared)
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, Vec<InboxEntry>>("identity.inbox", inbox)
        .read()
        .local_only()
        .guard(Guard::Operator);
    // With the custody channel, only the custody service acknowledges (`inbox_ack`).
    map.method::<InboxAckParams, bool>("identity.inboxAck", inbox_ack)
        .local_only()
        .guard(Guard::Operator);
    // The joined messages as sealed, for the custody service to open with its own key: the
    // custody channel only (`identity::custody::admit`); every other caller gets 403.
    map.method::<NoParams, Vec<SealedInboxMessage>>("identity.inboxSealed", inbox_sealed)
        .read()
        .local_only()
        .guard(Guard::Operator);
    // Passes a master-signed inbox write: the signature is the authority, as for openOffer.
    map.method::<InboxPutParams, InboxStored>("identity.inboxPut", inbox_put)
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    // The private record and the request box of the agent's identity: reads and writes
    // signed by a key of the identity, or by the agent's own device key. A record write
    // carries an envelope a key of the identity signed, so the device's request only carries
    // it. The executor signs with the agent's device key when the caller passes no request,
    // and a post is signed by that key alone: each speaks for this device. Every app holds
    // agent:READ and agent:UPDATE by default, so as for publish: for the main agent only the
    // operator (and the custody service, `identity::custody::CUSTODY_METHODS`), and a user
    // acts for their own agent.
    map.method::<RecordParams, Option<StoredRecord>>("identity.record", record)
        .read()
        .guard(Guard::UserOrOperator(AGENT_READ_CAPABILITY.clone()));
    map.method::<RecordPutParams, RecordStored>("identity.recordPut", record_put)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    // The record key of the main agent's entry, opened in the wallet for the app on this
    // machine that reads the record through this executor: the operator here only.
    map.method::<UnwrapRecordKeyParams, RecordKey>("identity.unwrapRecordKey", unwrap_record_key)
        .local_only()
        .guard(Guard::Operator);
    // The device key's own word on the master key it keeps, for its record entry: the custody
    // channel only (`identity::custody::admit`), since only the custody service keeps that key.
    // Another caller's entry carries no fact, so it is sent no master and counts as no copy.
    map.method::<SignHolderFactParams, HolderFact>("identity.signHolderFact", sign_holder_fact)
        .local_only()
        .guard(Guard::Operator);
    map.method::<RequestsParams, Vec<DeviceRequest>>("identity.requests", requests)
        .read()
        .guard(Guard::UserOrOperator(AGENT_READ_CAPABILITY.clone()));
    map.method::<PostRequestParams, RequestPosted>("identity.postRequest", post_request)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<DeleteRequestParams, bool>("identity.deleteRequest", delete_request)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    // The events that wait in the store (format 2): a read for the agent's own session; a post
    // and a cancel carry their own authority (the store checks the event, the master key signs
    // the cancel), as `identity.inboxPut` does.
    map.method::<NoParams, Vec<PendingChange>>("identity.pending", pending)
        .read()
        .guard(Guard::UserOrOperator(AGENT_READ_CAPABILITY.clone()));
    map.method::<PostPendingParams, PendingChange>("identity.postPending", post_pending)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<CancelPendingParams, PendingChange>("identity.cancelPending", cancel_pending)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    // A guardian's approval of someone's recovery: the operator on this machine only.
    map.method::<ApprovalRequest, RecoveryApproval>("identity.approveRecovery", approve_recovery)
        .local_only()
        .guard(Guard::Operator);
    // A new main key for this executor: only on this machine, never from a network session.
    map.method::<NoParams, DeviceKeys>("identity.rekey", rekey)
        .local_only()
        .guard(Guard::Operator);
    // The custody channel: the custody credential on a loopback listener of an executor started
    // with --custody-channel (`identity::custody::admit`); any other caller, the admin
    // credential included, gets 403.
    map.method::<NoParams, DeviceKeys>("identity.custodyStatus", custody_status)
        .read()
        .local_only()
        .guard(Guard::Operator);
    // Relationship credentials: the exchange signs with this device's key and keeps nothing (the
    // app writes the credential to the private record), so only the person (or the operator)
    // makes one; an app on the main agent does not. A check reads public logs and no secret.
    map.method::<NoParams, VrcOffer>("identity.vrcOffer", vrc_offer)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<VrcProposeParams, VrcSealed>("identity.vrcPropose", vrc_propose)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<VrcReceiveParams, VrcReceived>("identity.vrcReceive", vrc_receive)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<VrcCheckParams, VrcVerdict>("identity.vrcCheck", vrc_check)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Discovery by trust: asking and answering sign with this device's key and use the
    // credentials the app passes, and the consent is the person's, so these follow the
    // credential calls.
    map.method::<DiscoveryAskParams, DiscoveryAsked>("identity.discoveryAsk", discovery_ask)
        .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<DiscoveryReceiveParams, DiscoveryReceived>(
        "identity.discoveryReceive",
        discovery_receive,
    )
    .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<DiscoveryConsent, DiscoveryConsent>(
        "identity.discoverySetConsent",
        discovery_set_consent,
    )
    .guard(Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<NoParams, Vec<DiscoveryConsent>>("identity.discoveryConsent", discovery_consent)
        .read()
        .guard(Guard::UserOrOperator(AGENT_READ_CAPABILITY.clone()));
    map.method::<NoParams, Vec<DiscoveryOpenAsk>>("identity.discoveryAsks", discovery_asks)
        .read()
        .guard(Guard::UserOrOperator(AGENT_READ_CAPABILITY.clone()));
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::capabilities::Capability;

    /// Only an event's duplicate member is refused from the frame; anything else is the
    /// handler's (and dispatch's) to refuse.
    #[test]
    fn a_frame_event_that_names_a_member_twice_is_refused() {
        let twice = r#"{"seq":0,"op":"add","seq":1}"#;
        let publish = |events: &str| {
            duplicate_member_refusal(
                "identity.publish",
                &format!(
                    r#"{{"id":"1","type":"identity.publish","params":{{"events":{events}}}}}"#
                ),
            )
        };
        let refused = publish(&format!("[{{\"seq\":0}},{twice}]")).expect("refused");
        assert_eq!(refused.code, 400);
        assert!(
            refused.message.starts_with("invalid: DuplicateMember")
                && refused.message.contains("\"seq\""),
            "{}",
            refused.message
        );
        let cosign = duplicate_member_refusal(
            "identity.cosignIncept",
            &format!(r#"{{"type":"identity.cosignIncept","params":{{"event":{twice}}}}}"#),
        );
        assert!(cosign.is_some());
        // A nested object counts too.
        assert!(publish(r#"[{"proof":[{"a":1,"a":2}]}]"#).is_some());
        // So does a frame that repeats `params`, `events` or `event`: its `Value` keeps the last.
        let repeated = |frame: &str, method: &str, member: &str| {
            let refused = duplicate_member_refusal(method, frame).expect("refused");
            assert_eq!(refused.code, 400);
            assert!(
                refused.message.starts_with("invalid: DuplicateMember")
                    && refused.message.contains(member),
                "{}",
                refused.message
            );
        };
        repeated(
            r#"{"type":"identity.publish","params":{"events":[]},"params":{"events":[{"seq":0}]}}"#,
            "identity.publish",
            "params",
        );
        repeated(
            r#"{"type":"identity.publish","params":{"events":[],"events":[{"seq":0}]}}"#,
            "identity.publish",
            "events",
        );
        repeated(
            r#"{"type":"identity.cosignIncept","params":{"event":{},"event":{"seq":0}}}"#,
            "identity.cosignIncept",
            "event",
        );
        // Another format error, params outside the contract, another method: not refused here.
        assert!(publish(r#"[{"seq":0}]"#).is_none());
        assert!(publish(r#""not a list""#).is_none());
        assert!(duplicate_member_refusal(
            "identity.log",
            &format!(r#"{{"params":{{"events":[{twice}]}}}}"#)
        )
        .is_none());
    }

    /// Each call carries its guard: reads the agent read capability; co-signing, publishing and
    /// every call on the private record and the request box the agent capabilities, and for the
    /// main agent the operator (unlinking, a user's login or the operator, no app); other
    /// writes the agent update capability; a claim the agent capability, for the main agent the
    /// operator; a log reset, a rekey and
    /// the main agent's record key (`identity.unwrapRecordKey`) the operator.
    #[test]
    fn every_identity_call_has_its_guard() {
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let cap = |c: &Capability| format!("{:?}", Guard::Cap(c.clone()));
        let user_or_operator = |c: &Capability| format!("{:?}", Guard::UserOrOperator(c.clone()));
        let expected = [
            ("identity.acceptJoin", format!("{:?}", Guard::Operator)),
            ("identity.approveRecovery", format!("{:?}", Guard::Operator)),
            ("identity.cancelJoin", format!("{:?}", Guard::Operator)),
            (
                "identity.cancelPending",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.claimOffer",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.cosignIncept",
                format!("{:?}", Guard::UserOrOperator(AGENT_SIGN_CAPABILITY.clone())),
            ),
            ("identity.custodyStatus", format!("{:?}", Guard::Operator)),
            (
                "identity.deleteRequest",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            ("identity.devices", cap(&AGENT_READ_CAPABILITY)),
            (
                "identity.discoveryAsk",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.discoveryAsks",
                user_or_operator(&AGENT_READ_CAPABILITY),
            ),
            (
                "identity.discoveryConsent",
                user_or_operator(&AGENT_READ_CAPABILITY),
            ),
            (
                "identity.discoveryReceive",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.discoverySetConsent",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            ("identity.endPrepared", format!("{:?}", Guard::Operator)),
            ("identity.inbox", format!("{:?}", Guard::Operator)),
            ("identity.inboxAck", format!("{:?}", Guard::Operator)),
            ("identity.inboxPut", cap(&AGENT_UPDATE_CAPABILITY)),
            ("identity.inboxSealed", format!("{:?}", Guard::Operator)),
            ("identity.joinStatus", cap(&AGENT_READ_CAPABILITY)),
            ("identity.keyOwner", cap(&AGENT_READ_CAPABILITY)),
            ("identity.log", cap(&AGENT_READ_CAPABILITY)),
            ("identity.offers", cap(&AGENT_READ_CAPABILITY)),
            ("identity.openOffer", cap(&AGENT_UPDATE_CAPABILITY)),
            ("identity.pending", user_or_operator(&AGENT_READ_CAPABILITY)),
            (
                "identity.postPending",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.postRequest",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            ("identity.prepareDevice", format!("{:?}", Guard::Operator)),
            (
                "identity.publish",
                format!(
                    "{:?}",
                    Guard::UserOrOperator(AGENT_UPDATE_CAPABILITY.clone())
                ),
            ),
            ("identity.record", user_or_operator(&AGENT_READ_CAPABILITY)),
            (
                "identity.recordPut",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            ("identity.rekey", format!("{:?}", Guard::Operator)),
            (
                "identity.requests",
                user_or_operator(&AGENT_READ_CAPABILITY),
            ),
            ("identity.resetLog", format!("{:?}", Guard::Operator)),
            ("identity.resolve", cap(&AGENT_READ_CAPABILITY)),
            ("identity.signHolderFact", format!("{:?}", Guard::Operator)),
            ("identity.status", cap(&AGENT_READ_CAPABILITY)),
            (
                "identity.unlinkSelf",
                format!(
                    "{:?}",
                    Guard::UserLoginOrOperator(AGENT_UPDATE_CAPABILITY.clone())
                ),
            ),
            ("identity.unwrapRecordKey", format!("{:?}", Guard::Operator)),
            ("identity.vrcCheck", cap(&AGENT_READ_CAPABILITY)),
            (
                "identity.vrcOffer",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.vrcPropose",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
            (
                "identity.vrcReceive",
                user_or_operator(&AGENT_UPDATE_CAPABILITY),
            ),
        ];
        let got: Vec<(String, String)> = map
            .guards()
            .into_iter()
            .map(|(name, guard)| (name.to_string(), format!("{:?}", guard.expect("a guard"))))
            .collect();
        let want: Vec<(String, String)> = expected
            .iter()
            .map(|(name, guard)| (name.to_string(), guard.clone()))
            .collect();
        assert_eq!(got, want);
    }

    /// An app on the main agent with only the default capabilities (agent:READ and agent:UPDATE
    /// among them) must not post to, read or delete from the identity's request box, nor read or
    /// write its private record: the executor signs those with this device's key. It gets 403
    /// before any handler runs; a user's session on its own agent passes the guard.
    #[tokio::test]
    async fn an_app_with_the_default_capabilities_does_not_speak_for_this_device() {
        // Admitting a user's call reads the tenant table (a user may be a `Held` tenant).
        crate::perspectives::interpretation_test_support::ensure_db_init();
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let defaults = crate::agent::capabilities::get_user_default_capabilities();
        assert!(defaults.contains(&AGENT_UPDATE_CAPABILITY));
        assert!(defaults.contains(&AGENT_READ_CAPABILITY));
        let app = Arc::new(RequestContext::app_for_test(defaults.clone()));
        let user = RequestContext::user_for_test("did:key:alice", defaults);
        for (method, params) in [
            (
                "identity.postRequest",
                serde_json::json!({ "body": { "kind": "send-master" } }),
            ),
            ("identity.deleteRequest", serde_json::json!({ "id": "r" })),
            ("identity.requests", serde_json::json!({})),
            ("identity.record", serde_json::json!({})),
            (
                "identity.recordPut",
                serde_json::json!({ "record": {
                    "version": 1, "wrapped": {}, "keyHash": "h", "nonce": "n",
                    "ciphertext": "c", "signer": "d1", "sig": "z",
                } }),
            ),
            ("identity.discoveryAsks", serde_json::json!({})),
            ("identity.discoveryConsent", serde_json::json!({})),
            (
                "identity.discoveryAsk",
                serde_json::json!({ "context": "friend", "hops": 1, "vrcs": [] }),
            ),
            (
                "identity.discoveryReceive",
                serde_json::json!({ "sealed": "s", "vrcs": [] }),
            ),
            (
                "identity.discoverySetConsent",
                serde_json::json!({ "context": "friend", "relay": true, "introduce": false }),
            ),
            ("identity.vrcOffer", serde_json::json!({})),
            (
                "identity.vrcPropose",
                serde_json::json!({ "offer": {
                    "did": "did:scid:coasys:1:x", "keyId": "d1", "enc": "z6LS",
                    "nonce": "n", "kelHash": "Qm", "expires": 1,
                }, "context": "friend" }),
            ),
            ("identity.vrcReceive", serde_json::json!({ "sealed": "s" })),
        ] {
            let refused = map
                .dispatch(method, params.clone(), app.clone())
                .await
                .unwrap_err();
            assert_eq!(
                (refused.code, refused.message),
                (
                    403,
                    format!("{method} for the main agent needs the admin credential")
                )
            );
            assert!(map.admit(method, &params, &user).await.is_ok(), "{method}");
        }
    }

    /// The idempotent reads a client resends after a reconnect. `identity.joinStatus` is none:
    /// on `spent` it binds the main agent and may record the operator.
    #[test]
    fn the_identity_reads_are_the_calls_that_change_nothing() {
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let reads: Vec<&str> = map
            .specs()
            .into_iter()
            .filter(|s| s.read)
            .map(|s| s.name.as_str())
            .collect();
        assert_eq!(
            reads,
            [
                "identity.custodyStatus",
                "identity.devices",
                "identity.discoveryAsks",
                "identity.discoveryConsent",
                "identity.inbox",
                "identity.inboxSealed",
                "identity.keyOwner",
                "identity.log",
                "identity.offers",
                "identity.pending",
                "identity.record",
                "identity.requests",
                "identity.resolve",
                "identity.status",
                "identity.vrcCheck",
            ]
        );
    }

    /// `identity.rekey`, the custody channel and the device inbox stay on this machine: the
    /// admin credential on a network listener and an operator from a key login get 403
    /// `local-only`, an app with every capability 403. The custody channel then also needs
    /// `--custody-channel`: without it the operator on this machine gets 403
    /// `no-custody-channel`.
    #[tokio::test]
    async fn rekey_and_the_custody_channel_refuse_every_caller_off_this_machine() {
        use crate::agent::session::{Principal, Session};
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let network = || {
            Arc::new(RequestContext::for_session(
                Session::for_test(Principal::Operator).on_network(),
            ))
        };
        let app = || {
            Arc::new(RequestContext::app_for_test(vec![
                crate::agent::capabilities::ALL_CAPABILITY.clone(),
            ]))
        };
        let key_login = || {
            Arc::new(RequestContext::for_session(
                Session::for_test(Principal::Operator).with_key_login(),
            ))
        };
        for (method, params) in [
            ("identity.rekey", serde_json::json!({})),
            ("identity.custodyStatus", serde_json::json!({})),
            ("identity.inboxSealed", serde_json::json!({})),
            ("identity.signHolderFact", serde_json::json!({ "n": 1 })),
            ("identity.prepareDevice", serde_json::json!({})),
            ("identity.endPrepared", serde_json::json!({ "device": "d" })),
            ("identity.inbox", serde_json::json!({})),
            ("identity.inboxAck", serde_json::json!({ "id": "m1" })),
            (
                "identity.unwrapRecordKey",
                serde_json::json!({ "wrapped": "x" }),
            ),
            ("identity.acceptJoin", serde_json::json!({ "offerId": "o" })),
            ("identity.cancelJoin", serde_json::json!({ "offerId": "o" })),
            (
                "identity.approveRecovery",
                serde_json::json!({
                    "owner": "o", "prev": "p", "newMaster": "m", "next": "n", "nonce": "n",
                    "vrc": { "id": "Qm", "a": "did:scid:coasys:1:A", "b": "did:scid:coasys:1:B",
                        "context": "friend", "issuedMs": 1, "nonce": "n",
                        "sigA": { "keyId": "d1", "kelHash": "Qm", "sig": "z" },
                        "sigB": { "keyId": "d1", "kelHash": "Qm", "sig": "z" } }
                }),
            ),
        ] {
            for caller in [network(), key_login()] {
                let refused = map
                    .dispatch(method, params.clone(), caller)
                    .await
                    .unwrap_err();
                assert_eq!(refused.code, 403, "{method}");
                assert!(
                    refused.message.starts_with("local-only"),
                    "{method}: {}",
                    refused.message
                );
            }
            let refused = map.dispatch(method, params, app()).await.unwrap_err();
            assert_eq!(refused.code, 403, "{method}");
        }
        let saved = crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone();
        crate::config::set_global_config(crate::Ad4mConfig::default());
        let mut no_channel = vec![];
        for method in ["identity.custodyStatus", "identity.inboxSealed"] {
            no_channel.push(
                map.dispatch(
                    method,
                    serde_json::json!({}),
                    Arc::new(RequestContext::operator_for_test()),
                )
                .await
                .unwrap_err(),
            );
        }
        // With the flag, a tokenless operator on loopback is still not the custody service.
        crate::config::set_global_config(crate::Ad4mConfig {
            custody_channel: Some(true),
            ..Default::default()
        });
        no_channel.push(
            map.dispatch(
                "identity.inboxSealed",
                serde_json::json!({}),
                Arc::new(RequestContext::for_session(
                    Session::for_test(Principal::Operator).without_credential(),
                )),
            )
            .await
            .unwrap_err(),
        );
        // With the flag, the admin credential on loopback is not the custody service either:
        // an app's window may hold it.
        for method in ["identity.custodyStatus", "identity.inboxSealed"] {
            no_channel.push(
                map.dispatch(
                    method,
                    serde_json::json!({}),
                    Arc::new(RequestContext::operator_for_test()),
                )
                .await
                .unwrap_err(),
            );
        }
        *crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner()) = saved;
        for refused in no_channel {
            assert_eq!(refused.code, 403);
            assert!(
                refused
                    .message
                    .starts_with(crate::identity::custody::NO_CUSTODY_CHANNEL),
                "{}",
                refused.message
            );
        }
    }

    /// A claim that says it keeps the master key needs the custody channel's caller: an
    /// executor without the channel would delete every master key sent to it, and with the
    /// channel only the custody credential on loopback (the custody service) reads one.
    #[tokio::test]
    async fn a_claim_keeps_the_master_key_only_through_the_custody_channel() {
        use crate::agent::session::{Principal, Session};
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let saved = crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone();
        let params = serde_json::json!({
            "offer": "coasys:offer:1:x",
            "canKeepMaster": true,
            "enc": CUSTODY_ENC,
        });
        crate::config::set_global_config(crate::Ad4mConfig::default());
        let mut refused = vec![map
            .dispatch(
                "identity.claimOffer",
                params.clone(),
                Arc::new(RequestContext::operator_for_test()),
            )
            .await
            .unwrap_err()];
        crate::config::set_global_config(crate::Ad4mConfig {
            custody_channel: Some(true),
            ..Default::default()
        });
        for session in [
            Session::for_test(Principal::Operator).with_key_login(),
            Session::for_test(Principal::Operator).on_network(),
            Session::for_test(Principal::Operator).without_credential(),
            Session::for_test(Principal::Operator),
            Session::for_test(Principal::Operator)
                .as_custody()
                .on_network(),
        ] {
            refused.push(
                map.dispatch(
                    "identity.claimOffer",
                    params.clone(),
                    Arc::new(RequestContext::for_session(session)),
                )
                .await
                .unwrap_err(),
            );
        }
        *crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner()) = saved;
        for refused in refused {
            assert_eq!(refused.code, 403);
            assert!(
                refused
                    .message
                    .starts_with(crate::identity::custody::NO_CUSTODY_CHANNEL),
                "{}",
                refused.message
            );
        }
    }

    /// This device's holder fact decides where a rotation sends the new master key and what
    /// counts as a copy of it, so only the custody service has it signed: not an operator
    /// session (an app's window may hold the admin credential), not an operator without a
    /// credential, not a user. The custody service gets it on a `--custody-channel` executor
    /// only.
    #[tokio::test]
    async fn only_the_custody_channel_has_a_holder_fact_signed() {
        use crate::agent::session::{Principal, Session};
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let call = |ctx: RequestContext| {
            map.dispatch(
                "identity.signHolderFact",
                serde_json::json!({ "masterIndex": 0, "vault": "1111111111111111", "n": 1 }),
                Arc::new(ctx),
            )
        };
        let custody =
            || RequestContext::for_session(Session::for_test(Principal::Operator).as_custody());
        let defaults = crate::agent::capabilities::get_user_default_capabilities();

        let channel = crate::config::CustodyChannelForTest::on();
        let others = [
            call(RequestContext::operator_for_test()).await,
            call(RequestContext::for_session(
                Session::for_test(Principal::Operator).without_credential(),
            ))
            .await,
            call(RequestContext::user_for_test("did:key:alice", defaults)).await,
        ];
        // Past the guard and the channel, the custody session reaches the handler: this test's
        // executor runs no identity service, which is what answers it.
        let admitted = call(custody()).await;
        drop(channel);
        for answer in others {
            let refused = answer.expect_err("only custody has a holder fact signed");
            assert_eq!(refused.code, 403, "{}", refused.message);
        }
        if let Err(e) = admitted {
            assert_ne!(e.code, 403, "{}", e.message);
        }

        let saved = crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone();
        crate::config::set_global_config(crate::Ad4mConfig::default());
        let off = call(custody()).await;
        *crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner()) = saved;
        let refused = off.expect_err("no custody channel, no holder fact");
        assert_eq!(refused.code, 403);
        assert!(
            refused
                .message
                .starts_with(crate::identity::custody::NO_CUSTODY_CHANNEL),
            "{}",
            refused.message
        );
    }

    /// The WE main renderer's socket is the admin credential on a loopback listener: an operator
    /// on this machine, but not the custody channel. The custody guard refuses it, and
    /// `identity.inboxSealed` with it (review on coasys/ad4m#1649).
    #[tokio::test]
    async fn the_renderers_admin_credential_does_not_pass_the_custody_guard() {
        use crate::agent::capabilities::ListenerReach;
        use crate::agent::session::{OperatorSource, Session};
        use crate::secret::Secret;

        let token = "a023150c-c1ef-449a-b17d-8139b1ea5d55";
        let admin_credential = Some(Secret::new(token));
        let renderer = Session::open(token, &admin_credential, ListenerReach::Loopback).unwrap();
        assert_eq!(renderer.operator_source(), Some(OperatorSource::Credential));
        assert!(renderer.is_operator_on_this_machine());
        let refused = crate::identity::custody::admit(&renderer, true).unwrap_err();
        assert!(
            refused
                .message
                .starts_with(crate::identity::custody::NO_CUSTODY_CHANNEL),
            "{}",
            refused.message
        );

        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let channel = crate::config::CustodyChannelForTest::on();
        let answer = map
            .dispatch(
                "identity.inboxSealed",
                serde_json::json!({}),
                Arc::new(RequestContext::for_session(renderer)),
            )
            .await;
        drop(channel);
        let refused = answer.expect_err("the renderer does not reach inboxSealed");
        assert!(
            refused
                .message
                .starts_with(crate::identity::custody::NO_CUSTODY_CHANNEL),
            "refused by something else than the custody guard: {} {}",
            refused.code,
            refused.message
        );
    }

    /// Review coasys/ad4m#1635: `identity.inboxAck` is `Guard::Operator`, so the renderer, which
    /// holds the admin credential, can delete a sealed master transfer before the custody service
    /// has taken and stored it. Acknowledging must be custody-only like the master key's read. Fails at
    /// 6e0ac329e (the error is not the custody guard's).
    #[tokio::test]
    async fn the_renderers_admin_credential_does_not_acknowledge_an_inbox_message() {
        use crate::agent::capabilities::ListenerReach;
        use crate::agent::session::Session;
        use crate::secret::Secret;

        let token = "a023150c-c1ef-449a-b17d-8139b1ea5d55";
        let renderer =
            Session::open(token, &Some(Secret::new(token)), ListenerReach::Loopback).unwrap();
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let channel = crate::config::CustodyChannelForTest::on();
        let answer = map
            .dispatch(
                "identity.inboxAck",
                serde_json::json!({ "id": "m1" }),
                Arc::new(RequestContext::for_session(renderer)),
            )
            .await;
        drop(channel);
        let refused = answer.expect_err("the renderer does not acknowledge inbox messages");
        assert!(
            refused.code == 403
                && refused
                    .message
                    .starts_with(crate::identity::custody::NO_CUSTODY_CHANNEL),
            "not refused by the custody guard: {} {}",
            refused.code,
            refused.message
        );
    }

    /// Review coasys/ad4m#1635: the custody credential opens a session for the custody calls
    /// and no other method. The executor's own settings, its key and its lock refuse it before
    /// their handlers run, while the calls the custody service makes pass.
    #[tokio::test]
    async fn the_custody_credential_reaches_only_the_custody_calls() {
        use crate::agent::capabilities::ListenerReach;
        use crate::agent::session::Session;
        use crate::secret::Secret;
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let map = crate::api::ws_handler::build_handler_map();
        let admin = Some(Secret::new("the-admin-credential"));
        let saved = crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone();
        crate::config::set_global_config(crate::Ad4mConfig {
            custody_channel: Some(true),
            admin_credential: admin.clone(),
            custody_credential: Some("custody-secret".into()),
            ..Default::default()
        });
        let custody = Session::open("custody-secret", &admin, ListenerReach::Loopback).unwrap();
        let ctx = RequestContext::for_session(custody);
        let mut answers = vec![];
        for (method, params) in [
            (
                "runtime.setConfig",
                serde_json::json!({ "set": { "logLevel": "debug" } }),
            ),
            ("identity.rekey", serde_json::json!({})),
            ("agent.lock", serde_json::json!({ "passphrase": "p" })),
            ("agent.generate", serde_json::json!({ "passphrase": "p" })),
            ("runtime.quit", serde_json::json!({})),
            ("user.currentSession", serde_json::json!({})),
            (
                "identity.resetLog",
                serde_json::json!({ "did": "did:scid:coasys:1:Qm" }),
            ),
        ] {
            answers.push((method, map.admit(method, &params, &ctx).await));
        }
        let mut admitted = vec![];
        for (method, params) in [
            ("identity.custodyStatus", serde_json::json!({})),
            ("identity.inboxSealed", serde_json::json!({})),
            ("identity.inboxAck", serde_json::json!({ "id": "m1" })),
            ("identity.inbox", serde_json::json!({})),
            ("identity.status", serde_json::json!({})),
            (
                "identity.claimOffer",
                serde_json::json!({
                    "offer": "coasys:offer:1:x",
                    "canKeepMaster": true,
                    "enc": CUSTODY_ENC,
                }),
            ),
            ("identity.joinStatus", serde_json::json!({ "offerId": "o" })),
            ("identity.acceptJoin", serde_json::json!({ "offerId": "o" })),
            ("identity.cancelJoin", serde_json::json!({ "offerId": "o" })),
            ("identity.prepareDevice", serde_json::json!({})),
            (
                "identity.prepareDevice",
                serde_json::json!({ "enc": CUSTODY_ENC }),
            ),
            ("identity.endPrepared", serde_json::json!({ "device": "d" })),
            ("identity.cosignIncept", serde_json::json!({ "event": {} })),
            ("identity.publish", serde_json::json!({ "events": [] })),
        ] {
            admitted.push((method, map.admit(method, &params, &ctx).await));
        }
        *crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner()) = saved;

        for (method, answer) in answers {
            let refused = answer.expect_err(method);
            assert_eq!(refused.code, 403, "{method}");
            assert!(
                refused
                    .message
                    .starts_with(crate::identity::custody::NOT_A_CUSTODY_CALL),
                "{method}: {}",
                refused.message
            );
        }
        for (method, answer) in admitted {
            assert!(answer.is_ok(), "{method}: {answer:?}");
        }
    }

    /// With `--custody-channel`, the custody credential on a loopback listener gets this
    /// computer's device keys.
    #[tokio::test]
    async fn the_custody_channel_answers_the_custody_credential_on_loopback() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        crate::config::set_global_config(crate::Ad4mConfig {
            custody_channel: Some(true),
            enable_multi_user: Some(true),
            ..Default::default()
        });
        let answer = map
            .dispatch(
                "identity.custodyStatus",
                serde_json::json!({}),
                Arc::new(RequestContext::for_session(
                    crate::agent::session::Session::for_test(
                        crate::agent::session::Principal::Operator,
                    )
                    .as_custody(),
                )),
            )
            .await;
        crate::config::set_global_config(crate::Ad4mConfig::default());
        let keys: DeviceKeys = serde_json::from_value(answer.unwrap()).unwrap();
        assert_eq!(keys.sign, crate::agent::did());
        let signing = crate::identity::device::multikey_of(&keys.sign).unwrap();
        assert_eq!(
            keys.enc,
            crate::identity::device::enc_key_of(&signing).unwrap()
        );
    }

    /// Tenants may link a device but cannot ask this host to keep a master key, even
    /// when its owner's desktop custody channel is open alongside hosting.
    #[tokio::test]
    async fn a_managed_users_claim_never_enters_host_custody() {
        use crate::agent::session::{Principal, Session};
        // A managed session's call passes the tenant gate, which reads the database.
        crate::perspectives::interpretation_test_support::ensure_db_init();
        let saved = crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap().clone();
        crate::config::set_global_config(crate::Ad4mConfig {
            custody_channel: Some(true),
            enable_multi_user: Some(true),
            ..Default::default()
        });
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let session = Session::for_test(Principal::Agent(AgentContext::managed(
            "did:key:tenant".to_string(),
        )))
        .with_caps(vec![crate::agent::capabilities::ALL_CAPABILITY.clone()]);
        let refused = map
            .dispatch(
                "identity.claimOffer",
                serde_json::json!({"offer": "invalid", "canKeepMaster": true, "enc": CUSTODY_ENC}),
                Arc::new(RequestContext::for_session(session)),
            )
            .await
            .unwrap_err();
        *crate::config::GLOBAL_AD4M_CONFIG.lock().unwrap() = saved;
        assert_eq!(refused.code, 403);
        assert_eq!(
            refused.message,
            crate::identity::custody::MANAGED_USER_CUSTODY_ERROR
        );
    }

    /// An X25519 multikey: the custody service's own `enc` key in these tests.
    const CUSTODY_ENC: &str = "z6LSbysY2xFMRpGMhb7tFTLMpeuPRaqaWM1yECx2AtzE3KCc";

    /// The master key never leaves the executor in an answer: `identity.takeMaster` is no
    /// method, and the custody service reads its messages sealed (`identity.inboxSealed`).
    #[tokio::test]
    async fn no_call_takes_the_master_key_from_the_executor() {
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let custody = Arc::new(RequestContext::for_session(
            crate::agent::session::Session::for_test(crate::agent::session::Principal::Operator)
                .as_custody(),
        ));
        let channel = crate::config::CustodyChannelForTest::on();
        let answer = map
            .dispatch("identity.takeMaster", serde_json::json!({}), custody)
            .await;
        drop(channel);
        let refused = answer.expect_err("no such method");
        assert_eq!(refused.code, 404, "{}", refused.message);
        assert!(crate::identity::custody::CUSTODY_METHODS.contains(&"identity.inboxSealed"));
        assert!(!crate::identity::custody::CUSTODY_METHODS.contains(&"identity.takeMaster"));
    }

    /// `enc`, the custody service's own key, comes from the custody service only and goes with
    /// `canKeepMaster`: the custody service without it gets 400 `no-custody-enc`, `enc`
    /// without `canKeepMaster` 400, and the admin credential with `enc` 403. Each is refused
    /// before the offer is read.
    #[tokio::test]
    async fn the_custody_enc_comes_from_the_custody_service_with_can_keep_master() {
        use crate::agent::session::{Principal, Session};
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let custody = || {
            Arc::new(RequestContext::for_session(
                Session::for_test(Principal::Operator).as_custody(),
            ))
        };
        let admin = || Arc::new(RequestContext::operator_for_test());
        let offer = "coasys:offer:1:x";
        let channel = crate::config::CustodyChannelForTest::on();
        let mut answers = vec![];
        for (caller, method, params) in [
            (
                custody(),
                "identity.claimOffer",
                serde_json::json!({ "offer": offer, "canKeepMaster": true }),
            ),
            (
                custody(),
                "identity.claimOffer",
                serde_json::json!({ "offer": offer, "enc": CUSTODY_ENC }),
            ),
            (
                custody(),
                "identity.claimOffer",
                serde_json::json!({ "offer": offer, "canKeepMaster": false, "enc": CUSTODY_ENC }),
            ),
            (
                admin(),
                "identity.claimOffer",
                serde_json::json!({ "offer": offer, "canKeepMaster": true, "enc": CUSTODY_ENC }),
            ),
            (
                admin(),
                "identity.prepareDevice",
                serde_json::json!({ "enc": CUSTODY_ENC }),
            ),
        ] {
            answers.push(map.dispatch(method, params, caller).await);
        }
        drop(channel);
        let refusals: Vec<(u16, String)> = answers
            .into_iter()
            .map(|a| {
                let e = a.expect_err("refused");
                (
                    e.code,
                    e.message.split(':').next().unwrap_or("").to_string(),
                )
            })
            .collect();
        let no_channel = crate::identity::custody::NO_CUSTODY_CHANNEL
            .split(':')
            .next()
            .unwrap()
            .to_string();
        assert_eq!(
            refusals,
            [
                (400, "no-custody-enc".to_string()),
                (400, "invalid".to_string()),
                (400, "invalid".to_string()),
                (403, no_channel.clone()),
                (403, no_channel),
            ]
        );
    }
}
