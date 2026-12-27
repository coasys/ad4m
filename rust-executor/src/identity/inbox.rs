//! The executor's side of the device inbox (spec section 17): its own joined inbox, the
//! pre-join inbox an `identity.prepareDevice` reads, and `identity.inboxSealed`.
//!
//! The executor opens only pre-join messages: they are sealed to the device string's `enc`
//! key, the X25519 form of its wallet key, and only the wallet opens them
//! (`WalletBackend::open_sealed`); every opened payload is wiped when it drops ([`Opened`]).
//! A joined message is sealed to the `enc` key the log lists for this device key. On a desktop
//! computer that is the custody service's own X25519 key, which the executor never holds, so
//! the executor opens no joined message and a master key sent after the join is never in its
//! memory. A pre-join message is opened before its type is known: a master key found there is
//! wiped and dropped (`take_ticket`).
//!
//! - **The joined inbox** of the main agent is read at start, whenever the wallet unlocks or
//!   the agent is bound to an identity ([`wake`]), and every [`PULL_EVERY`]
//!   ([`run_pull`]). On an executor with the custody channel each message stays in the store
//!   and `inbox-message {id}` goes to the operator on this machine once per message and run
//!   of the executor ([`Inbox::seen`] is in memory). Every
//!   other executor keeps no master key (a master key must not rest on a server), and the
//!   only message a joined inbox carries is a master key, so it deletes each message unopened
//!   and logs an alarm.
//! - **`identity.inboxSealed`** (custody channel only) answers the joined messages as the
//!   store keeps them. The custody service opens each with its own key, checks it against
//!   the log, and acknowledges it (`identity.inboxAck`).
//! - **`identity.prepareDevice`** makes the main key's device string with a fresh `r` and
//!   reads the pre-join inbox `Pre(a)` until the string expires (one at a time; a new one
//!   ends the last). A ticket opens only with the string's `r`, which the device never sends
//!   to the store. `ClaimService::claim_scanned` claims a valid offer ticket (the
//!   first-link rule); its match code covers `r` and the next step of the string's
//!   `link::CodeChain`, which the claim reveals. A string takes `link::CODE_STEPS` offers. A claim that needs no accept ends the read;
//!   a first-run claim held for `identity.acceptJoin` does not, so a later ticket (the
//!   person's own, behind one from whoever else saw the QR code) is claimed and announced too,
//!   while fewer than [`MAX_HELD_TICKETS`] of the read's claims are held. At that many, later
//!   tickets wait in the store until a held claim is cancelled or its offer ends.
//!   `identity.acceptJoin` ends the read and cancels the other held claims the reads made.
//!   With the custody service's key (`enc`, custody channel only) the claim
//!   says `canKeepMaster` and carries that key; without it, neither. A claim sends
//!   `link-ticket` (the identity and the match code). A master key never travels before a
//!   device joins: one found there is dropped with an alarm.
//! - **`identity.endPrepared`** ends one device string (the person cancelled the code screen):
//!   its read stops after the round under way, and every claim the read made is cancelled
//!   (`ClaimService::cancel_join`'s rule), so a holder who confirms later binds nothing here
//!   (the store is not told: it may still accept the confirmation). A claim that bound already
//!   answers `already-joined`. The end runs in its own task, so a dropped call still cancels
//!   the claims, and its first answer is kept for every later call.

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use ad4m_identity_core::inbox::{
    check_payload, pre_address, sign_pre_auth, Accept, InboxAddress as SealedAt, InboxBody,
    InboxError, InboxPayload,
};
use ad4m_identity_core::link::{self, DeviceString};
use ad4m_identity_core::{device, did_of};
use ad4m_ldk::identity::{ForbiddenReason, InboxAddress, InboxAuth, InboxMessage, InboxWrite};
use tokio::sync::{Notify, OwnedMutexGuard};
use tokio_util::sync::CancellationToken;
use zeroize::Zeroize;

use super::backend::IdentityError;
use super::cache::CacheError;
use super::claim::ClaimService;
use super::device::{device_key, enc_key_of, WalletSigner, REQUEST_TTL_S};
use super::record::DevicePosition;
use super::service::{backend_error, db, error, now, IdentityService};
use super::types::{
    convert, InboxEntry, InboxMessageEvent, InboxPutParams, InboxStored, LinkTicketEvent,
    PreparedDevice, PreparedEnded, SealedInboxMessage,
};
use crate::agent::AgentContext;
use crate::api::ws_handler::WsRpcError;
use crate::db::JoinCancel;
use crate::events::{Audience, Event, Topic};

/// How often the joined inbox is read besides at start, unlock and binding.
pub const PULL_EVERY: Duration = Duration::from_secs(15 * 60);
/// How long a device string is valid, and so how long its pre-join inbox is read.
pub const DEVICE_STRING_TTL_S: u64 = 300;
/// The longest wait of one pre-join read (the store's longest).
const PRE_WAIT_S: u8 = 8;
/// The shortest round of the pre-join read: one that answered sooner waits out the rest, so
/// neither a store that ignores `wait` nor a message left for the next round makes a tight
/// loop.
const PRE_MIN_ROUND: Duration = Duration::from_secs(1);

/// The most pages one round of an inbox read walks (each from the `seq` of the last message
/// of the page before). The store answers a page of at most its byte cap; a round that stops
/// at this bound starts again from the first message in the next one.
const INBOX_PAGES_PER_ROUND: usize = 8;

/// The most claims of one device string's read that wait for the person's accept at once
/// (a first-run desktop). A held claim binds nothing, so the read goes on after one: a ticket
/// of whoever else saw the QR code does not stop the person's own. Each is announced with its
/// own match code, and the person accepts the one their other device shows. A held claim that
/// is cancelled, or whose offer ended, frees its place.
pub(crate) const MAX_HELD_TICKETS: usize = 3;

/// What the executor holds of its inbox: never a body.
#[derive(Default)]
pub struct Inbox {
    /// The joined messages announced on this executor, by id: their times.
    seen: Mutex<BTreeMap<String, InboxEntry>>,
    /// Held through one read of the joined inbox: the pull and `identity.inbox` take turns, so
    /// a message is announced once.
    pulling: tokio::sync::Mutex<()>,
    /// The device strings `identity.prepareDevice` made, oldest first, each until
    /// [`PREPARED_KEPT_S`] after it expires (dropped on the next access after that) or until
    /// [`PREPARED_KEPT`] newer ones were made: `identity.endPrepared` ends one by its string.
    prepared: Mutex<Vec<Arc<Prepared>>>,
    /// Held through one `identity.acceptJoin`, until the other held claims are cancelled
    /// ([`IdentityService::accept_turn`]).
    accepting: Arc<tokio::sync::Mutex<()>>,
    /// Wakes [`run_pull`].
    wake: Notify,
}

impl Inbox {
    fn seen(&self) -> std::sync::MutexGuard<'_, BTreeMap<String, InboxEntry>> {
        self.seen.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// The device strings still kept; one past [`PREPARED_KEPT_S`] after its expiry goes here.
    fn prepared(&self) -> std::sync::MutexGuard<'_, Vec<Arc<Prepared>>> {
        let mut all = self.prepared.lock().unwrap_or_else(|e| e.into_inner());
        let at = now();
        all.retain(|p| p.expires.saturating_add(PREPARED_KEPT_S) > at);
        all
    }
}

/// How long after a device string expires `identity.endPrepared` still knows it: a claim its
/// read made stays open for its offer's life, after the string expired.
pub const PREPARED_KEPT_S: u64 = 3600;
/// The most device strings kept at once; the oldest goes first.
const PREPARED_KEPT: usize = 16;

/// One device string `identity.prepareDevice` made, and what its pre-join read did.
struct Prepared {
    device: String,
    expires: u64,
    /// Cancelled to end the pre-join read.
    done: CancellationToken,
    /// Held while the read takes the tickets of one round: `identity.endPrepared` waits for it.
    turn: tokio::sync::Mutex<()>,
    /// Every offer the read tried to claim, noted before the claim's row can go in.
    offers: Mutex<Vec<String>>,
    /// The string's code chain: each offer the read claims opens its next step.
    codes: Mutex<link::CodeChain>,
    /// The answer of `identity.endPrepared`, once one was decided: every later call gives it.
    ended: tokio::sync::OnceCell<PreparedEnded>,
}

impl Prepared {
    fn offers(&self) -> std::sync::MutexGuard<'_, Vec<String>> {
        self.offers.lock().unwrap_or_else(|e| e.into_inner())
    }
}

/// An opened payload. A secret it carries (a master key, an offer's secret) is wiped when it
/// drops.
struct Opened(InboxPayload);

impl Drop for Opened {
    fn drop(&mut self) {
        match &mut self.0.body {
            // A `MasterSecret` wipes itself when it drops.
            InboxBody::Master { .. } | InboxBody::PendingNotice { .. } => {}
            InboxBody::OfferTicket(ticket) => ticket.s.zeroize(),
            // Signed terms and a credential: nothing secret.
            InboxBody::VrcProposal(_)
            | InboxBody::VrcAccept { .. }
            | InboxBody::DiscoveryAsk { .. }
            | InboxBody::DiscoveryAnswer { .. }
            | InboxBody::DiscoveryRoute { .. } => {}
        }
    }
}

/// Why a message did not open.
enum Unopened {
    /// The wallet is locked or lacks the key: try again later, keep the message.
    NoKey,
    /// It does not open with this device's key at this address: it is for no one here.
    Sealed(String),
}

impl From<anyhow::Error> for Unopened {
    /// What a failed [`crate::wallet::WalletBackend::open_sealed`] says of the message.
    fn from(e: anyhow::Error) -> Self {
        if e.is::<crate::wallet::KeyUnavailable>() {
            Unopened::NoKey
        } else {
            Unopened::Sealed(e.to_string())
        }
    }
}

/// Opens `sealed`, a message for `address`, with `agent`'s wallet key; `r` is the device
/// string's `r` for a pre-join address (a message sealed without it does not open).
fn open(
    agent: &AgentContext,
    address: &SealedAt,
    r: Option<&str>,
    sealed: &str,
) -> Result<Opened, Unopened> {
    let wallet = crate::wallet::wallet_backend();
    let name = agent.wallet_key_name().map_err(|_| Unopened::NoKey)?;
    if !wallet.is_unlocked() || !wallet.key_exists(&name) {
        return Err(Unopened::NoKey);
    }
    wallet
        .open_sealed(&name, address, r, sealed)
        .map(Opened)
        .map_err(Unopened::from)
}

/// The event to the operator on this machine.
fn publish(topic: Topic, payload: impl serde::Serialize) {
    crate::pubsub::get_global_pubsub_sync().publish_event(Event::new(
        topic,
        Audience::LocalOperator,
        payload,
    ));
}

fn joined(position: &DevicePosition) -> (InboxAddress, String) {
    (
        InboxAddress::Joined {
            scid: position.scid.clone(),
            key_id: position.key_id.clone(),
        },
        format!("/v1/inbox/{}/{}", position.scid, position.key_id),
    )
}

impl IdentityService {
    async fn list_joined(
        &self,
        position: &DevicePosition,
    ) -> Result<Vec<InboxMessage>, WsRpcError> {
        let (address, path) = joined(position);
        let mut messages: Vec<InboxMessage> = vec![];
        let mut after = 0;
        for _ in 0..INBOX_PAGES_PER_ROUND {
            // Each page is a request of its own, signed fresh.
            let auth = InboxAuth::Request(position.request("GET", &path, b"")?);
            let page = self
                .backend
                .inbox_list(&address, &auth, 0, after)
                .await
                .map_err(backend_error)?;
            let Some(last) = page.last() else { break };
            after = last.seq;
            messages.extend(page);
        }
        Ok(messages)
    }

    /// Deletes joined message `id` at the store and forgets it. One that is gone already
    /// counts as deleted.
    async fn ack_joined(&self, position: &DevicePosition, id: &str) -> Result<(), WsRpcError> {
        let (address, path) = joined(position);
        let auth = InboxAuth::Request(position.request("DELETE", &format!("{path}/{id}"), b"")?);
        self.inbox.seen().remove(id);
        match self.backend.inbox_ack(&address, id, &auth).await {
            Ok(()) | Err(super::backend::IdentityError::NotFound) => Ok(()),
            Err(e) => Err(backend_error(e)),
        }
    }

    /// Deletes joined message `id`; a failure is logged (the next read tries again).
    async fn delete_joined(&self, position: &DevicePosition, id: &str) {
        if let Err(e) = self.ack_joined(position, id).await {
            log::warn!(
                "identity: inbox message {id} could not be deleted: {}",
                e.message
            );
        }
    }

    /// Reads `agent`'s joined inbox: the messages waiting, by id and times, never a body.
    /// With `custody` (the custody channel) each message stays in the store and a new one is
    /// announced (`inbox-message`) once per run; the executor opens none, as none is sealed
    /// to a key it holds. Without it each message is deleted unopened.
    pub(crate) async fn pull_inbox(
        &self,
        agent: &AgentContext,
        custody: bool,
    ) -> Result<Vec<InboxEntry>, WsRpcError> {
        let Some(position) = self.device_position(agent).await? else {
            return Ok(vec![]);
        };
        let _turn = self.inbox.pulling.lock().await;
        let mut entries = vec![];
        for message in self.list_joined(&position).await? {
            if !custody {
                log::error!(
                    "identity: a message waited in this device's inbox ({}). This executor has \
                     no custody channel and keeps no master key, so it deletes it unopened",
                    message.id
                );
                self.delete_joined(&position, &message.id).await;
                continue;
            }
            if let Some(entry) = self.inbox.seen().get(&message.id).cloned() {
                entries.push(entry);
                continue;
            }
            let entry = InboxEntry {
                id: message.id.clone(),
                stored_at: message.stored_at,
                expires: message.expires,
            };
            self.inbox.seen().insert(entry.id.clone(), entry.clone());
            publish(
                Topic::InboxMessage,
                InboxMessageEvent {
                    id: entry.id.clone(),
                },
            );
            entries.push(entry);
        }
        let listed: Vec<&str> = entries.iter().map(|e| e.id.as_str()).collect();
        self.inbox
            .seen()
            .retain(|id, _| listed.contains(&id.as_str()));
        Ok(entries)
    }

    /// `identity.inboxSealed` for `agent` (the custody channel admitted the caller): its joined
    /// messages as the store keeps them, sealed. The executor opens none; the custody service
    /// opens each with its own key and acknowledges it (`identity.inboxAck`).
    pub(crate) async fn inbox_sealed(
        &self,
        agent: &AgentContext,
    ) -> Result<Vec<SealedInboxMessage>, WsRpcError> {
        let Some(position) = self.device_position(agent).await? else {
            return Ok(vec![]);
        };
        Ok(self
            .list_joined(&position)
            .await?
            .into_iter()
            .map(|message| SealedInboxMessage {
                id: message.id,
                sealed: message.sealed,
                scid: position.scid.clone(),
                key_id: position.key_id.clone(),
                stored_at: message.stored_at,
                expires: message.expires,
            })
            .collect())
    }

    /// `identity.inboxAck`: deletes `agent`'s joined message `id`.
    pub(crate) async fn inbox_ack(
        &self,
        agent: &AgentContext,
        id: &str,
    ) -> Result<bool, WsRpcError> {
        let position = self.bound_position(agent).await?;
        self.ack_joined(&position, id).await?;
        Ok(true)
    }

    /// `identity.inboxPut`: passes a master-signed inbox write to the agent language.
    pub async fn inbox_put(&self, params: &InboxPutParams) -> Result<InboxStored, WsRpcError> {
        let bad = |e: serde_json::Error| WsRpcError::bad_request(format!("invalid: {e}"));
        let write = InboxWrite {
            sealed: params.sealed.clone(),
            bind: params.bind.as_ref().map(convert).transpose().map_err(bad)?,
            ttl: params.ttl,
        };
        let stored = self
            .backend
            .inbox_put(
                &convert(&params.address).map_err(bad)?,
                &write,
                &convert(&params.request).map_err(bad)?,
            )
            .await
            .map_err(backend_error)?;
        convert(&stored).map_err(|e| WsRpcError::internal(e.to_string()))
    }

    /// Reads the main agent's joined inbox when the wallet is unlocked; logs a failure. The
    /// first run comes at start, before the agent service may exist: then it reads nothing.
    async fn pull_main(&self) {
        let ready = crate::agent::AgentService::global_instance()
            .lock()
            .ok()
            .and_then(|agent| {
                agent
                    .as_ref()
                    .map(|agent| agent.is_initialized() && agent.is_unlocked())
            })
            .unwrap_or(false);
        if !ready {
            return;
        }
        let custody = crate::config::custody_channel_on();
        if let Err(e) = self.pull_inbox(&AgentContext::main_agent(), custody).await {
            log::warn!(
                "identity: reading this device's inbox failed: {}",
                e.message
            );
        }
    }
}

/// `identity.prepareDevice`: the main key's device string with a fresh `r`, valid
/// [`DEVICE_STRING_TTL_S`]; its pre-join inbox is read until then (and the last one's read
/// ends). `custody_enc` (the custody service's X25519 key, passed only through the custody
/// channel) goes into the claim with `canKeepMaster`; without it the claim says neither.
pub async fn prepare_device(
    service: &Arc<IdentityService>,
    custody_enc: Option<String>,
) -> Result<PreparedDevice, WsRpcError> {
    let agent = AgentContext::main_agent();
    let (_, sign) = device_key(&agent).map_err(WsRpcError::internal)?;
    if let Some(enc) = &custody_enc {
        super::claim::check_custody_enc(enc, &sign)?;
    }
    let store_url = service.store_url.clone().ok_or_else(|| {
        error(
            503,
            "no-store-url: identity.storeUrl is not set, so a device string names no store",
        )
    })?;
    service.refuse_without_store_keys()?;
    let stores: Vec<String> = service
        .cache
        .store_keys()
        .iter()
        .map(|key| format!("did:key:{key}"))
        .collect();
    if stores.is_empty() {
        return Err(WsRpcError::internal("identity.storeKeys is empty"));
    }
    let enc = enc_key_of(&sign).map_err(WsRpcError::internal)?;
    let r = bs58::encode(rand::random::<[u8; link::DEVICE_R_LEN]>()).into_string();
    let expires = now() + DEVICE_STRING_TTL_S;
    let address = pre_address(&sign, &r).map_err(|e| WsRpcError::internal(e.to_string()))?;
    let codes = device::new_code_chain(&mut rand::rngs::OsRng);
    let device = DeviceString {
        kind: link::ShownBy::Device,
        sign: sign.clone(),
        enc: enc.clone(),
        r: r.clone(),
        commit: codes.commit(),
        exp: expires,
        hint: None,
        store: store_url,
    }
    .encode();
    let prepared = Arc::new(Prepared {
        device: device.clone(),
        expires,
        done: CancellationToken::new(),
        turn: Default::default(),
        offers: Default::default(),
        codes: Mutex::new(codes),
        ended: Default::default(),
    });
    {
        let mut all = service.inbox.prepared();
        for earlier in all.iter() {
            earlier.done.cancel();
        }
        while all.len() >= PREPARED_KEPT {
            all.remove(0);
        }
        all.push(prepared.clone());
    }
    let read = PreRead {
        agent,
        sign: sign.clone(),
        r,
        address,
        stores,
        expires,
    };
    tokio::spawn(read_pre_inbox(service.clone(), read, prepared, custody_enc));
    Ok(PreparedDevice {
        sign,
        enc,
        device,
        expires,
    })
}

/// One open pre-join inbox.
struct PreRead {
    agent: AgentContext,
    sign: String,
    r: String,
    address: String,
    /// `identity.storeKeys` as `did:key`s, at least one. A pre-join read names the first;
    /// no signed answer names the store's key before the read, so a store that refuses the
    /// name (its key rotates) moves the read to the next one.
    stores: Vec<String>,
    expires: u64,
}

impl PreRead {
    fn path(&self) -> String {
        format!("/v1/inbox/pre/{}", self.address)
    }

    /// A pre-join read or acknowledgement of `method path`, signed by the device key.
    fn auth(&self, method: &str, path: &str) -> Result<InboxAuth, String> {
        let signer = WalletSigner::new(&self.agent)?;
        let nonce = bs58::encode(rand::random::<[u8; 16]>()).into_string();
        let auth = sign_pre_auth(
            &self.r,
            &self.stores[0],
            method,
            path,
            &nonce,
            now() + REQUEST_TTL_S,
            &signer,
        )
        .map_err(|e| e.to_string())?;
        signer.check()?;
        Ok(InboxAuth::Pre(convert(&auth).map_err(|e| e.to_string())?))
    }
}

/// What [`IdentityService::take_ticket`] did with one pre-join message.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Taken {
    /// No claim: the message was dropped, or waits for the next round.
    Nothing,
    /// A claim that binds once the holder confirms: the read ends.
    Claimed,
    /// A first-run claim that waits for the person's accept: the read goes on.
    Held(HeldClaim),
}

/// A claim of a pre-join read that waits for the person's accept.
#[derive(Clone, Debug, PartialEq, Eq)]
struct HeldClaim {
    did: String,
    offer_id: String,
}

/// Reads the pre-join inbox of `read` until it expires, `prepared` is ended (also by
/// `identity.acceptJoin`) or a ticket led to a claim that needs no accept. While
/// [`MAX_HELD_TICKETS`] claims wait for one, it takes no further ticket.
async fn read_pre_inbox(
    service: Arc<IdentityService>,
    mut read: PreRead,
    prepared: Arc<Prepared>,
    custody_enc: Option<String>,
) {
    let done = prepared.done.clone();
    let address = InboxAddress::Pre {
        pre: read.address.clone(),
    };
    let mut held: Vec<HeldClaim> = vec![];
    while now() < read.expires && !done.is_cancelled() {
        let started = Instant::now();
        let mut claimed = false;
        // [`MAX_HELD_TICKETS`] claims are held: the other messages wait.
        let mut full = false;
        // A round walks the pages from the first: a message kept for the next round (a log not
        // readable now, a claim the store refused for now) must not hide the ones behind it.
        let mut after = 0;
        for page_no in 0..INBOX_PAGES_PER_ROUND {
            // Only the first page waits for a message; each read is signed fresh.
            let wait = if page_no == 0 { PRE_WAIT_S } else { 0 };
            let listed = match read.auth("GET", &read.path()) {
                Ok(auth) => tokio::select! {
                    _ = done.cancelled() => break,
                    listed = service.backend.inbox_list(&address, &auth, wait, after) => {
                        if matches!(
                            listed,
                            Err(IdentityError::Forbidden(ForbiddenReason::Store))
                        ) {
                            read.stores.rotate_left(1);
                        }
                        listed.map_err(|e| e.to_string())
                    }
                },
                Err(e) => Err(e),
            };
            let messages = listed.unwrap_or_else(|e| {
                log::debug!("identity: reading the pre-join inbox failed: {e}");
                vec![]
            });
            let Some(last) = messages.last() else { break };
            after = last.seq;
            // `identity.endPrepared` cancels `done`, then waits for this turn: a round that
            // began before it ends first, and one after it takes no ticket.
            let _turn = prepared.turn.lock().await;
            for message in &messages {
                if done.is_cancelled() {
                    break;
                }
                if held.len() >= MAX_HELD_TICKETS {
                    service.drop_ended_claims(&read, &mut held).await;
                    full = held.len() >= MAX_HELD_TICKETS;
                    if full {
                        break;
                    }
                }
                match service
                    .take_ticket(&read, &prepared, message, custody_enc.as_deref())
                    .await
                {
                    Taken::Nothing => {}
                    Taken::Claimed => claimed = true,
                    // A second ticket for a held offer takes no second place.
                    Taken::Held(claim) => {
                        if !held.contains(&claim) {
                            held.push(claim);
                        }
                    }
                }
                if claimed {
                    break;
                }
            }
            if claimed || full || done.is_cancelled() {
                break;
            }
        }
        if claimed {
            break;
        }
        // A message left waiting (a locked wallet, a log not readable now) comes back at once.
        if let Some(rest) = PRE_MIN_ROUND.checked_sub(started.elapsed()) {
            tokio::select! {
                _ = done.cancelled() => break,
                _ = tokio::time::sleep(rest) => {}
            }
        }
    }
    done.cancel();
}

impl IdentityService {
    /// Acknowledges a pre-join message; a failure is logged.
    async fn ack_pre(&self, read: &PreRead, id: &str) {
        let address = InboxAddress::Pre {
            pre: read.address.clone(),
        };
        let acked = match read.auth("DELETE", &format!("{}/{id}", read.path())) {
            Ok(auth) => self
                .backend
                .inbox_ack(&address, id, &auth)
                .await
                .map_err(|e| e.to_string()),
            Err(e) => Err(e),
        };
        if let Err(e) = acked {
            log::warn!("identity: pre-join message {id} could not be deleted: {e}");
        }
    }

    /// Drops from `held` every claim that no longer waits for an accept: cancelled or accepted
    /// here, or its offer ended at the store. A store that cannot answer now ends nothing.
    async fn drop_ended_claims(&self, read: &PreRead, held: &mut Vec<HeldClaim>) {
        let Ok((_, key)) = device_key(&read.agent) else {
            return;
        };
        for claim in std::mem::take(held) {
            let waits = match db(|db| db.join(&claim.offer_id)) {
                Ok(Some(join)) => ClaimService::held(&join).unwrap_or(true),
                Ok(None) => false,
                Err(_) => true,
            };
            if !waits {
                continue;
            }
            let ended = self
                .claims()
                .offer_ended(&claim.did, &claim.offer_id, &key)
                .await;
            if !ended {
                held.push(claim);
            }
        }
    }

    /// One message of a pre-join inbox: a valid ticket is claimed for the main agent, and the
    /// claim sends `link-ticket`. [`Taken::Held`] for a claim that waits for the person's
    /// accept (the read goes on), [`Taken::Claimed`] for one that does not. Every message it
    /// acts on, or that is for no one here, is acknowledged; one whose identity's log cannot be
    /// read now, or that was signed past the head of that log, waits for the next round.
    async fn take_ticket(
        &self,
        read: &PreRead,
        prepared: &Prepared,
        message: &InboxMessage,
        custody_enc: Option<&str>,
    ) -> Taken {
        let sealed_at = SealedAt::Pre(read.address.clone());
        // The seal covers the device string's `r`, which only the holder that scanned the QR
        // code has: a ticket from the store, or from anyone who saw only the address and the
        // device key, does not open and is dropped below (1632-N1, 1635-N2).
        let opened = match open(&read.agent, &sealed_at, Some(&read.r), &message.sealed) {
            Ok(opened) => opened,
            Err(Unopened::NoKey) => return Taken::Nothing,
            Err(Unopened::Sealed(why)) => {
                log::warn!(
                    "identity: pre-join message {} does not open ({why})",
                    message.id
                );
                self.ack_pre(read, &message.id).await;
                return Taken::Nothing;
            }
        };
        let scid = match &opened.0.body {
            InboxBody::OfferTicket(ticket) => ticket.scid.clone(),
            InboxBody::VrcProposal(_)
            | InboxBody::VrcAccept { .. }
            | InboxBody::DiscoveryAsk { .. }
            | InboxBody::DiscoveryAnswer { .. }
            | InboxBody::DiscoveryRoute { .. } => {
                drop(opened);
                log::error!(
                    "identity: a relationship or discovery message arrived in the pre-join inbox ({}); \
                     it is dropped",
                    message.id
                );
                self.ack_pre(read, &message.id).await;
                return Taken::Nothing;
            }
            InboxBody::Master { .. } => {
                drop(opened);
                log::error!(
                    "identity: a master key arrived in the pre-join inbox ({}); a master key \
                     never travels before a device joins, so it is dropped",
                    message.id
                );
                self.ack_pre(read, &message.id).await;
                return Taken::Nothing;
            }
            InboxBody::PendingNotice { .. } => {
                drop(opened);
                log::error!(
                    "identity: a pending notice arrived in the pre-join inbox ({}); the store \
                     writes notices to joined inboxes only, so it is dropped",
                    message.id
                );
                self.ack_pre(read, &message.id).await;
                return Taken::Nothing;
            }
        };
        let chain = match self.cache.refresh(self.backend.as_ref(), &scid).await {
            Ok(chain) => chain,
            // A store behind the cache, or whose head names another hash, is no fork: the
            // cached log up to its trusted seq answers, as in `refreshed_or_cached`.
            Err(e @ (CacheError::Behind { .. } | CacheError::Conflict(_))) => {
                match self.cache.trusted(&scid).await {
                    Ok(Some((chain, _))) => {
                        log::debug!(
                            "identity: the store is behind for {} ({e}); checking the pre-join \
                             ticket against the cached log",
                            did_of(&scid)
                        );
                        chain
                    }
                    Ok(None) | Err(_) => {
                        log::warn!(
                            "identity: the log of {} for a pre-join ticket cannot be read now ({e})",
                            did_of(&scid)
                        );
                        return Taken::Nothing;
                    }
                }
            }
            Err(e) => {
                log::warn!(
                    "identity: the log of {} for a pre-join ticket cannot be read now ({e})",
                    did_of(&scid)
                );
                return Taken::Nothing;
            }
        };
        let mut ticket = match check_payload(&opened.0, &read.sign, &chain, now()) {
            Ok(Accept::ClaimOffer(ticket)) => ticket,
            Ok(_) => return Taken::Nothing,
            // The ticket was signed after the log copy at hand ends: it waits like one whose
            // log cannot be read.
            Err(e @ InboxError::Behind(_)) => {
                log::debug!(
                    "identity: pre-join message {} waits for a newer log of {} ({e})",
                    message.id,
                    did_of(&scid)
                );
                return Taken::Nothing;
            }
            Err(e) => {
                log::warn!(
                    "identity: pre-join message {} is refused ({})",
                    message.id,
                    e.name()
                );
                self.ack_pre(read, &message.id).await;
                return Taken::Nothing;
            }
        };
        drop(opened);
        // The page or the log read may have outlasted the device string: no claim after it.
        if now() >= read.expires {
            ticket.s.zeroize();
            return Taken::Nothing;
        }
        let mut offer = ticket.offer_string();
        ticket.s.zeroize();
        let did = did_of(&ticket.scid);
        {
            // Noted before the claim's row goes in, so `identity.endPrepared` cancels it.
            let mut offers = prepared.offers();
            if !offers.contains(&ticket.offer_id) {
                offers.push(ticket.offer_id.clone());
            }
        }
        let reveal = prepared
            .codes
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .reveal_for(&ticket.offer_id);
        let Some(reveal) = reveal else {
            offer.s.zeroize();
            log::warn!(
                "identity: the device string took its last offer; the ticket for {} is dropped",
                ticket.offer_id
            );
            self.ack_pre(read, &message.id).await;
            return Taken::Nothing;
        };
        let claimed = self
            .claims()
            .claim_scanned(
                &AgentContext::main_agent(),
                &offer,
                custody_enc,
                None,
                Some(link::Scanned {
                    kind: link::ShownBy::Device,
                    r: &read.r,
                    reveal: &reveal,
                }),
            )
            .await;
        offer.s.zeroize();
        let taken = match claimed {
            Ok(claim) => {
                log::info!(
                    "identity: claimed offer {} of {did} from the pre-join inbox",
                    claim.offer_id
                );
                let taken = if claim.needs_accept {
                    Taken::Held(HeldClaim {
                        did: did.clone(),
                        offer_id: claim.offer_id.clone(),
                    })
                } else {
                    Taken::Claimed
                };
                // After the claim: the code the device shows is the one the holder sees.
                publish(
                    Topic::LinkTicket,
                    LinkTicketEvent {
                        device: prepared.device.clone(),
                        did,
                        offer_id: claim.offer_id,
                        match_code: claim.match_code,
                        needs_accept: claim.needs_accept,
                    },
                );
                taken
            }
            Err(e) => {
                log::warn!(
                    "identity: the pre-join ticket for offer {} of {did} was not claimed: {}",
                    ticket.offer_id,
                    e.message
                );
                // A rate limit or a store that is down may pass: the ticket stays for the next
                // round. The other refusals (first-link, cancelled, 400, 403, 410) never will.
                if e.code == 429 || e.code >= 500 {
                    return Taken::Nothing;
                }
                Taken::Nothing
            }
        };
        self.ack_pre(read, &message.id).await;
        taken
    }

    /// `identity.endPrepared`: ends the device string `device`. Its pre-join read stops, a round that
    /// is taking tickets finishes first, and every claim the read made is cancelled, so none binds
    /// this executor when the holder confirms. The cancel is local, as `identity.cancelJoin`'s: the
    /// store is not told and may still accept the holder's confirmation. `already-joined` (with the
    /// offer and identity) when one bound already; a cancel does not undo it. The first answer is
    /// kept: every later call gives it. The end runs in a task of its own, so a call dropped while
    /// it waits (`request.cancel`, the session's end) still cancels the claims. `not-found` for a
    /// string this executor did not make since it started, or no longer keeps: from
    /// [`PREPARED_KEPT_S`] after it expired, or once [`PREPARED_KEPT`] newer ones were made.
    pub async fn end_prepared(&self, device: &str) -> Result<PreparedEnded, WsRpcError> {
        let prepared = self
            .inbox
            .prepared()
            .iter()
            .find(|p| p.device == device)
            .cloned()
            .ok_or_else(|| WsRpcError::not_found("not-found: no device string of this executor"))?;
        prepared.done.cancel();
        // Its own task: a dropped call stops waiting for it, not the cancel of the claims.
        tokio::spawn(async move {
            prepared
                .ended
                .get_or_try_init(|| end_claims(&prepared))
                .await
                .cloned()
        })
        .await
        .map_err(|e| WsRpcError::internal(format!("ending the device string failed: {e}")))?
    }

    /// The turn of one `identity.acceptJoin`: of two tickets of one read accepted at once, the
    /// second waits here and then finds its claim cancelled.
    pub(crate) async fn accept_turn(&self) -> OwnedMutexGuard<()> {
        self.inbox.accepting.clone().lock_owned().await
    }

    /// `identity.acceptJoin` accepted the claim of `accepted`: every pre-join read ends, and
    /// every other claim the reads made that still waits for an accept is cancelled, once the
    /// round under way finished. `again` (the claim was accepted before) ends no read: it
    /// finishes that work on the reads ended since. It runs in a task of its own, which holds
    /// `turn`, so a dropped call still cancels.
    pub(crate) async fn end_reads_for_accept(
        &self,
        accepted: &str,
        again: bool,
        turn: OwnedMutexGuard<()>,
    ) -> Result<(), WsRpcError> {
        let mut reads: Vec<Arc<Prepared>> = self.inbox.prepared().clone();
        if again {
            reads.retain(|read| read.done.is_cancelled());
        }
        for read in &reads {
            read.done.cancel();
        }
        tokio::spawn(drop_other_claims(reads, accepted.to_string(), turn))
            .await
            .map_err(|e| WsRpcError::internal(format!("ending the pre-join read failed: {e}")))?
    }
}

/// Cancels every claim of `reads` that waits for an accept, except `accepted`'s. A claim
/// that fails does not stop the pass; the first failure is the answer.
async fn drop_other_claims(
    reads: Vec<Arc<Prepared>>,
    accepted: String,
    _turn: OwnedMutexGuard<()>,
) -> Result<(), WsRpcError> {
    let (agent_did, _) = device_key(&AgentContext::main_agent()).map_err(WsRpcError::internal)?;
    let winner = db(|db| db.join(&accepted))?
        .map(|join| join.scid)
        .ok_or_else(|| WsRpcError::internal("an accepted claim has no row"))?;
    let mut failed = None;
    for read in reads {
        drop(read.turn.lock().await);
        let offers = read.offers().clone();
        for offer_id in offers {
            if offer_id == accepted {
                continue;
            }
            if let Err(e) = drop_if_held(&offer_id, &winner, &agent_did) {
                log::warn!(
                    "identity: the claim of offer {offer_id} could not be dropped: {}",
                    e.message
                );
                failed.get_or_insert(e);
            }
        }
    }
    failed.map_or(Ok(()), Err)
}

/// Cancels the claim of `offer_id` if it waits for an accept. One whose identity the main
/// agent joined already cannot be cancelled: nothing to do when that is `winner`, the accepted
/// claim's identity, else `already-joined`, as the accepted claim cannot bind.
fn drop_if_held(offer_id: &str, winner: &str, agent_did: &str) -> Result<(), WsRpcError> {
    let Some(join) = db(|db| db.join(offer_id))? else {
        return Ok(());
    };
    if !ClaimService::held(&join)? {
        return Ok(());
    }
    match db(|db| db.cancel_join(offer_id, agent_did))? {
        JoinCancel::Cancelled => log::info!(
            "identity: the held claim of offer {offer_id} is dropped: another one is accepted"
        ),
        JoinCancel::NoClaim => {}
        JoinCancel::AlreadyJoined if join.scid == winner => {}
        JoinCancel::AlreadyJoined => {
            return Err(error(
                409,
                format!(
                    "already-joined: the main agent speaks for {} already, not for the \
                     identity of the accepted claim",
                    did_of(&join.scid)
                ),
            ))
        }
    }
    Ok(())
}

/// Waits for the round of `prepared`'s read under way (its `done` is cancelled, so no later
/// round takes a ticket), then cancels every claim the read made: the answer of
/// `identity.endPrepared`.
async fn end_claims(prepared: &Prepared) -> Result<PreparedEnded, WsRpcError> {
    drop(prepared.turn.lock().await);
    let (agent_did, _) = device_key(&AgentContext::main_agent()).map_err(WsRpcError::internal)?;
    let offers = prepared.offers().clone();
    let (mut cancelled, mut joined) = (vec![], None);
    for offer_id in offers {
        match db(|db| db.cancel_join(&offer_id, &agent_did))? {
            JoinCancel::Cancelled => cancelled.push(offer_id),
            // The claim was refused before its row went in.
            JoinCancel::NoClaim => {}
            JoinCancel::AlreadyJoined => {
                joined.get_or_insert(offer_id);
            }
        }
    }
    if let Some(offer_id) = joined {
        let scid = db(|db| db.join(&offer_id))?
            .map(|join| join.scid)
            .ok_or_else(|| WsRpcError::internal("a joined claim has no row"))?;
        return Ok(PreparedEnded::AlreadyJoined {
            offer_id,
            did: did_of(&scid),
        });
    }
    log::info!(
        "identity: the device string's link is ended; claims cancelled: {}",
        cancelled.len()
    );
    Ok(PreparedEnded::Ended { cancelled })
}

/// Wakes the inbox pull (the wallet unlocked, or the main agent was bound to an identity).
/// Does nothing before the identity module starts.
pub fn wake() {
    if let Ok(service) = super::service() {
        service.inbox.wake.notify_one();
    }
}

/// The inbox pull: at start, at each [`wake`], and [`PULL_EVERY`] after the last read.
pub async fn run_pull(service: Arc<IdentityService>) {
    let pulled = service.clone();
    run_schedule(&service.inbox.wake, PULL_EVERY, move || {
        let service = pulled.clone();
        async move { service.pull_main().await }
    })
    .await
}

/// Runs `pull` at once, at each notification of `wake`, and `every` after the last run ended.
pub(crate) async fn run_schedule<F, Fut>(wake: &Notify, every: Duration, mut pull: F)
where
    F: FnMut() -> Fut,
    Fut: std::future::Future<Output = ()>,
{
    let mut tick = tokio::time::interval(every);
    loop {
        tokio::select! {
            _ = tick.tick() => {}
            _ = wake.notified() => {}
        }
        pull().await;
        // `every` from the end of this run, however long it took.
        tick.reset();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::Ad4mDb;
    use crate::identity::cache::tests::{trusting, FakeStore, TestLog};
    use crate::identity::record::tests::Bound;
    use ad4m_identity_core::inbox::{seal, sign_payload, verify_pre_auth, OfferTicket};
    use ad4m_identity_core::link::{offer_commit, sign_offer, Offer, OfferKind, SignedBy};
    use std::sync::atomic::{AtomicUsize, Ordering};

    /// The position of `log`'s master `m0` at its head.
    fn by_master(log: &TestLog) -> SignedBy {
        let chain = log.chain();
        let head = chain.head();
        SignedBy {
            key_id: "m0".into(),
            kel_seq: head.seq,
            kel_hash: head.hash.clone(),
        }
    }

    /// `body` from `log`'s master to the device `to`, sealed to `to_enc` for `address`.
    fn sealed(
        log: &TestLog,
        to: &str,
        to_enc: &str,
        address: &SealedAt,
        r: Option<&str>,
        body: InboxBody,
    ) -> String {
        let payload = sign_payload(to.into(), body, now(), by_master(log), &log.master).unwrap();
        seal(to_enc, address, r, &payload, &mut rand::rngs::OsRng).unwrap()
    }

    /// Master key `index` of `log` with the secret `secret`.
    fn master_body(log: &TestLog, index: u32, secret: &[u8; 32]) -> InboxBody {
        InboxBody::Master {
            did: did_of(&log.scid()),
            index,
            secret: bs58::encode(secret).into_string().into(),
        }
    }

    fn joined_of(world: &Bound) -> (InboxAddress, SealedAt) {
        let scid = world.log.scid();
        (
            InboxAddress::Joined {
                scid: scid.clone(),
                key_id: "d2".into(),
            },
            SealedAt::Joined {
                scid,
                key_id: "d2".into(),
            },
        )
    }

    /// The inbox events published since `events` subscribed.
    fn inbox_events(events: &mut tokio::sync::broadcast::Receiver<Arc<Event>>) -> Vec<Arc<Event>> {
        let mut seen = vec![];
        while let Ok(event) = events.try_recv() {
            if matches!(event.topic, Topic::InboxMessage | Topic::LinkTicket) {
                seen.push(event);
            }
        }
        seen
    }

    /// An executor without the custody channel keeps no master key: it deletes each message
    /// of its inbox at the pull, lists none, and announces none.
    #[tokio::test]
    async fn without_the_custody_channel_a_pulled_message_is_deleted_unopened() {
        let world = Bound::new(81).await;
        let (address, sealed_at) = joined_of(&world);
        let enc = enc_key_of(&world.key).unwrap();
        let master = sealed(
            &world.log,
            &world.key,
            &enc,
            &sealed_at,
            None,
            master_body(&world.log, 0, &world.log.master.to_bytes()),
        );
        world.store.deliver(address, "m1", master);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let listed = world.service.pull_inbox(&world.agent, false).await.unwrap();
        assert!(listed.is_empty());
        assert_eq!(*world.store.acks.lock().unwrap(), vec!["m1".to_string()]);
        assert!(world.store.inbox.lock().unwrap().is_empty());
        assert!(inbox_events(&mut events).is_empty());
        // Every read and the deletion are signed by the device key itself.
        for auth in world.store.inbox_auths.lock().unwrap().iter() {
            let InboxAuth::Request(request) = auth else {
                panic!("a joined inbox takes a signed request");
            };
            assert_eq!(request.req.key_id, "d2");
        }
    }

    /// The custody service's own X25519 key: a key the executor does not hold.
    fn custody_key(seed: u8) -> (ad4m_identity_core::X25519Secret, String) {
        let secret = ad4m_identity_core::X25519Secret::from([seed; 32]);
        let enc = ad4m_identity_core::x25519_multikey_of(&secret);
        (secret, enc)
    }

    /// With the custody channel the pull lists each message by id and times, never a body,
    /// leaves it in the store and sends `inbox-message {id}` to the operator on this machine
    /// once. It deletes nothing, also a message no key opens.
    #[tokio::test]
    async fn with_the_custody_channel_the_inbox_lists_and_keeps_each_message() {
        let world = Bound::new(82).await;
        let (address, sealed_at) = joined_of(&world);
        let (_, custody_enc) = custody_key(41);
        let secret = world.log.master.to_bytes();
        let master = sealed(
            &world.log,
            &world.key,
            &custody_enc,
            &sealed_at,
            None,
            master_body(&world.log, 0, &secret),
        );
        world.store.deliver(address.clone(), "m1", master);
        world
            .store
            .deliver(address, "m2", "not a sealed message".into());
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let listed = world.service.pull_inbox(&world.agent, true).await.unwrap();
        let ids: Vec<&str> = listed.iter().map(|e| e.id.as_str()).collect();
        assert_eq!(ids, ["m1", "m2"]);
        let json = serde_json::to_value(&listed).unwrap();
        let mut fields: Vec<&String> = json[0].as_object().unwrap().keys().collect();
        fields.sort();
        assert_eq!(fields, ["expires", "id", "storedAt"]);
        assert!(world.store.acks.lock().unwrap().is_empty());
        assert_eq!(world.store.inbox.lock().unwrap().len(), 2, "both wait");

        let announced = inbox_events(&mut events);
        assert_eq!(announced.len(), 2);
        assert_eq!(announced[0].audience, Audience::LocalOperator);
        assert_eq!(announced[0].payload, serde_json::json!({ "id": "m1" }));
        assert_eq!(announced[1].payload, serde_json::json!({ "id": "m2" }));

        // A second read lists them again and announces nothing new.
        let again = world.service.pull_inbox(&world.agent, true).await.unwrap();
        assert_eq!(again, listed);
        assert!(inbox_events(&mut events).is_empty());
        assert!(world.store.acks.lock().unwrap().is_empty());
    }

    /// The executor of a custody computer opens no joined message, also one sealed to its own
    /// wallet's key: neither the pull nor `identity.inboxSealed` asks the wallet to open it.
    #[tokio::test]
    async fn a_custody_executor_never_opens_a_joined_message() {
        let world = Bound::new(102).await;
        let (address, sealed_at) = joined_of(&world);
        let wallet_enc = enc_key_of(&world.key).unwrap();
        let master = sealed(
            &world.log,
            &world.key,
            &wallet_enc,
            &sealed_at,
            None,
            master_body(&world.log, 0, &world.log.master.to_bytes()),
        );
        world.store.deliver(address, "m1", master);

        world.service.pull_inbox(&world.agent, true).await.unwrap();
        world.service.inbox_sealed(&world.agent).await.unwrap();
        world.service.pull_inbox(&world.agent, true).await.unwrap();

        let opened = crate::wallet::OPENED_FOR_TEST
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clone();
        assert!(
            !opened.contains(&sealed_at),
            "the wallet opened a joined message"
        );
        assert_eq!(world.store.inbox.lock().unwrap().len(), 1);
    }

    /// The pull and `identity.inbox` take turns: two reads at once announce a new message
    /// once.
    #[tokio::test]
    async fn two_reads_at_once_announce_a_message_once() {
        let world = Bound::new(89).await;
        let (address, sealed_at) = joined_of(&world);
        let (_, custody_enc) = custody_key(42);
        let master = sealed(
            &world.log,
            &world.key,
            &custody_enc,
            &sealed_at,
            None,
            master_body(&world.log, 0, &world.log.master.to_bytes()),
        );
        world.store.deliver(address, "m1", master);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let (first, second) = tokio::join!(
            world.service.pull_inbox(&world.agent, true),
            world.service.pull_inbox(&world.agent, true)
        );
        assert_eq!((first.unwrap().len(), second.unwrap().len()), (1, 1));
        assert_eq!(inbox_events(&mut events).len(), 1);
    }

    /// `identity.inboxSealed`'s work: each joined message as the store keeps it, with the
    /// address it was sealed for. The custody service's key opens it to the master key; the
    /// message waits for the acknowledgement.
    #[tokio::test]
    async fn inbox_sealed_answers_each_joined_message_unchanged() {
        let world = Bound::new(83).await;
        let (address, sealed_at) = joined_of(&world);
        let (custody_secret, custody_enc) = custody_key(43);
        let secret = world.log.master.to_bytes();
        let master = sealed(
            &world.log,
            &world.key,
            &custody_enc,
            &sealed_at,
            None,
            master_body(&world.log, 0, &secret),
        );
        world.store.deliver(address, "m1", master.clone());
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let answered = world.service.inbox_sealed(&world.agent).await.unwrap();
        assert_eq!(answered.len(), 1);
        let message = &answered[0];
        assert_eq!(message.id, "m1");
        assert_eq!(message.sealed, master);
        assert_eq!(message.scid, world.log.scid());
        assert_eq!(message.key_id, "d2");
        let at = SealedAt::Joined {
            scid: message.scid.clone(),
            key_id: message.key_id.clone(),
        };
        let payload = ad4m_identity_core::inbox::open(&custody_secret, &at, None, &message.sealed)
            .expect("the custody key opens it");
        assert_eq!(payload.body, master_body(&world.log, 0, &secret));
        assert!(
            matches!(
                open(&world.agent, &at, None, &message.sealed),
                Err(Unopened::Sealed(_))
            ),
            "the executor's wallet key does not open a message sealed to the custody key"
        );
        assert!(world.store.acks.lock().unwrap().is_empty());
        assert!(inbox_events(&mut events).is_empty(), "no event carries it");

        assert!(world.service.inbox_ack(&world.agent, "m1").await.unwrap());
        assert!(world
            .service
            .inbox_sealed(&world.agent)
            .await
            .unwrap()
            .is_empty());
    }

    /// The pull runs at once, at each wake-up, and every period after the last run (a wake-up
    /// starts the period again).
    #[tokio::test(start_paused = true)]
    async fn the_pull_runs_at_start_at_each_wake_and_every_period() {
        let wake = Arc::new(Notify::new());
        let runs = Arc::new(AtomicUsize::new(0));
        let every = Duration::from_secs(15 * 60);
        let schedule = {
            let (wake, runs) = (wake.clone(), runs.clone());
            tokio::spawn(async move {
                run_schedule(&wake, every, || {
                    let runs = runs.clone();
                    async move {
                        runs.fetch_add(1, Ordering::SeqCst);
                    }
                })
                .await
            })
        };
        let settle = || tokio::time::sleep(Duration::from_millis(1));
        settle().await;
        assert_eq!(runs.load(Ordering::SeqCst), 1, "at start");
        tokio::time::sleep(every - Duration::from_secs(1)).await;
        assert_eq!(runs.load(Ordering::SeqCst), 1);
        tokio::time::sleep(Duration::from_secs(2)).await;
        assert_eq!(runs.load(Ordering::SeqCst), 2, "after the period");
        wake.notify_one();
        settle().await;
        assert_eq!(runs.load(Ordering::SeqCst), 3, "at the wake-up");
        tokio::time::sleep(every - Duration::from_secs(1)).await;
        assert_eq!(
            runs.load(Ordering::SeqCst),
            3,
            "the wake-up started the period again"
        );
        tokio::time::sleep(Duration::from_secs(2)).await;
        assert_eq!(runs.load(Ordering::SeqCst), 4);
        schedule.abort();
    }

    /// The period counts from the end of a pull, so a slow one shortens no pause.
    #[tokio::test(start_paused = true)]
    async fn the_period_counts_from_the_end_of_a_pull() {
        let wake = Arc::new(Notify::new());
        let runs = Arc::new(AtomicUsize::new(0));
        let every = Duration::from_secs(15 * 60);
        let takes = Duration::from_secs(10);
        let schedule = {
            let (wake, runs) = (wake.clone(), runs.clone());
            tokio::spawn(async move {
                run_schedule(&wake, every, || {
                    let runs = runs.clone();
                    async move {
                        runs.fetch_add(1, Ordering::SeqCst);
                        tokio::time::sleep(takes).await;
                    }
                })
                .await
            })
        };
        tokio::time::sleep(takes + every - Duration::from_secs(1)).await;
        assert_eq!(runs.load(Ordering::SeqCst), 1);
        tokio::time::sleep(Duration::from_secs(2)).await;
        assert_eq!(runs.load(Ordering::SeqCst), 2);
        schedule.abort();
    }

    /// The pull's first run comes at start, which may be before the agent service exists: it
    /// reads nothing, and neither panics nor poisons the agent service's lock (an executor
    /// that did failed to start).
    #[tokio::test]
    async fn the_pull_before_the_agent_service_exists_reads_nothing() {
        let log = TestLog::new(92);
        let (service, store) = holder_store(&log);
        let global = crate::agent::AgentService::global_instance();
        let saved = global.lock().unwrap_or_else(|e| e.into_inner()).take();
        let pulled = tokio::spawn(async move { service.pull_main().await }).await;
        let poisoned = global.is_poisoned();
        global.clear_poison();
        *global.lock().unwrap_or_else(|e| e.into_inner()) = saved;
        assert!(pulled.is_ok(), "the pull panicked");
        assert!(!poisoned);
        assert!(store.inbox_auths.lock().unwrap().is_empty());
    }

    /// The operator record of the shared test database for one test.
    struct OperatorRecord;

    impl OperatorRecord {
        fn set(did: &str) -> Self {
            Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(Some(did))).unwrap();
            OperatorRecord
        }
    }

    impl Drop for OperatorRecord {
        fn drop(&mut self) {
            let _ = Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(None));
        }
    }

    /// A service over a store that holds `log`, the holder's identity.
    fn holder_store(log: &TestLog) -> (Arc<IdentityService>, Arc<FakeStore>) {
        holder_store_with(log, trusting())
    }

    /// [`holder_store`] with `cache`, which holds the `identity.storeKeys` of the test.
    fn holder_store_with(
        log: &TestLog,
        cache: crate::identity::cache::KelCache,
    ) -> (Arc<IdentityService>, Arc<FakeStore>) {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let cache = Arc::new(cache);
        let backend: Arc<dyn crate::identity::backend::IdentityBackend> = store.clone();
        let service = Arc::new(IdentityService {
            resolver: Arc::new(crate::identity::resolver::Resolver::new(
                cache.clone(),
                backend.clone(),
                None,
                false,
            )),
            backend,
            cache,
            store_url: Some("http://store.test".into()),
            challenges: Default::default(),
            inbox: Default::default(),
            audiences: Default::default(),
            connect: Default::default(),
            store_keys_source: crate::identity::StoreSource::Config,
            main_identity: Default::default(),
        });
        (service, store)
    }

    /// The holder's side after scanning `device`: an offer bound to its key, sealed in a
    /// ticket into its pre-join inbox. Answers the offer id.
    fn push_ticket(log: &TestLog, store: &FakeStore, device: &DeviceString) -> String {
        push_ticket_as(log, store, device, "t1")
    }

    /// [`push_ticket`] as message `id`.
    fn push_ticket_as(log: &TestLog, store: &FakeStore, device: &DeviceString, id: &str) -> String {
        push_ticket_sealed_with(log, store, device, id, &device.r)
    }

    /// [`push_ticket_as`], sealed with `r` as the device string's `r`: a sender that has the
    /// device key and the address (what a store has) but not the QR code's `r`.
    fn push_ticket_sealed_with(
        log: &TestLog,
        store: &FakeStore,
        device: &DeviceString,
        id: &str,
        r: &str,
    ) -> String {
        let s = [5u8; 32];
        let offer_id = bs58::encode(rand::random::<[u8; 16]>()).into_string();
        let offer = Offer {
            scid: log.scid(),
            offer_id: offer_id.clone(),
            kind: OfferKind::Device,
            commit: offer_commit(&s),
            expires: now() + 200,
            device_key: Some(device.sign.clone()),
        };
        let signed_offer = sign_offer(offer, by_master(log), &log.master).unwrap();
        let ticket = InboxBody::OfferTicket(Box::new(OfferTicket {
            store: device.store.clone(),
            scid: log.scid(),
            offer_id: offer_id.clone(),
            s: bs58::encode(s).into_string(),
            signed_offer,
        }));
        let address = pre_address(&device.sign, &device.r).unwrap();
        let text = sealed(
            log,
            &device.sign,
            &device.enc,
            &SealedAt::Pre(address.clone()),
            Some(r),
            ticket,
        );
        store.deliver(InboxAddress::Pre { pre: address }, id, text);
        offer_id
    }

    async fn until(what: &str, mut done: impl FnMut() -> bool) {
        for _ in 0..500 {
            if done() {
                return;
            }
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        panic!("timed out waiting for {what}");
    }

    fn ends(service: &IdentityService) {
        for open in service.inbox.prepared().drain(..) {
            open.done.cancel();
        }
    }

    /// `identity.prepareDevice`'s device string names the main key, its wallet's `enc` key and
    /// the store; with the custody service's key the main key claims a ticket in its pre-join
    /// inbox with that key and `canKeepMaster`, and the claim sends `link-ticket` with the
    /// match code the holder shows. The reads are the device key's pre-join reads for this store.
    #[tokio::test]
    async fn a_ticket_in_the_pre_join_inbox_is_announced_and_claimed() {
        let log = TestLog::new(84);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        let (_, custody_enc) = custody_key(44);
        let prepared = prepare_device(&service, Some(custody_enc.clone()))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let (_, main_key) = device_key(&AgentContext::main_agent()).unwrap();
        assert_eq!(
            (device.sign.as_str(), prepared.sign.as_str()),
            (main_key.as_str(), main_key.as_str())
        );
        assert_eq!(device.enc, enc_key_of(&main_key).unwrap());
        assert_eq!(device.store, "http://store.test");
        assert_eq!(device.exp, prepared.expires);
        let offer_id = push_ticket(&log, &store, &device);

        until("the claim", || !store.claims.lock().unwrap().is_empty()).await;
        let (claimed, claim) = store.claims.lock().unwrap()[0].clone();
        assert_eq!(claimed, offer_id);
        assert_eq!(claim.device_key, main_key);
        assert_eq!(claim.enc_key, custody_enc);
        assert!(claim.can_keep_master);
        let core: link::Claim = convert(&claim).unwrap();
        link::verify_claim(&log.scid(), &core).unwrap();
        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        assert_eq!(*store.acks.lock().unwrap(), vec!["t1".to_string()]);

        let announced = inbox_events(&mut events);
        assert_eq!(announced.len(), 1);
        assert_eq!(announced[0].topic, Topic::LinkTicket);
        assert_eq!(announced[0].audience, Audience::LocalOperator);
        let event: LinkTicketEvent = serde_json::from_value(announced[0].payload.clone()).unwrap();
        assert_eq!(event.did, did_of(&log.scid()));
        // The device-string path: the claim opens the string's `commit`, and the code covers
        // what it reveals and the string's `r` (1635-N1).
        let reveal = core.reveal.as_deref().unwrap();
        link::check_reveal(&device.commit, Some(reveal)).unwrap();
        let scanned = link::Scanned {
            kind: device.kind,
            r: &device.r,
            reveal,
        };
        assert_eq!(
            event.match_code,
            link::match_code(&log.scid(), &offer_id, &main_key, Some(scanned))
        );
        assert_ne!(
            event.match_code,
            link::match_code(&log.scid(), &offer_id, &main_key, None)
        );
        // With an operator record the claim sets none: it needs no accept.
        assert!(!event.needs_accept);

        let store_did = format!("did:key:{}", store.key.multikey());
        for auth in store.inbox_auths.lock().unwrap().iter() {
            let InboxAuth::Pre(auth) = auth else {
                panic!("a pre-join inbox takes a pre-join read");
            };
            let core: ad4m_identity_core::inbox::PreInboxAuth = convert(auth).unwrap();
            verify_pre_auth(&core).unwrap();
            assert_eq!(
                (core.sign.as_str(), core.store.as_str()),
                (main_key.as_str(), store_did.as_str())
            );
        }
        ends(&service);
    }

    /// `identity.storeKeys` holds two keys while a store's key rotates, in either order. A
    /// pre-join read the store refuses for naming the other one names the next, so the ticket
    /// is read, claimed and acknowledged.
    #[tokio::test]
    async fn a_pre_join_read_finds_the_stores_key_among_two() {
        let log = TestLog::new(95);
        let other = ad4m_identity_core::build::Signer::key(&TestLog::new(96).master);
        let keys = vec![other, crate::identity::cache::tests::store_key().multikey()];
        let cache = crate::identity::cache::tests::in_memory(keys);
        let (service, store) = holder_store_with(&log, cache);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        push_ticket(&log, &store, &device);

        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        assert_eq!(store.claims.lock().unwrap().len(), 1);
        ends(&service);
    }

    /// A page or a log read can outlast the device string: a ticket taken after it expired is
    /// not claimed, announced or acknowledged.
    #[tokio::test]
    async fn a_ticket_taken_after_the_string_expired_is_not_claimed() {
        let log = TestLog::new(97);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let prepared = prepare_device(&service, None).await.unwrap();
        let kept = service.inbox.prepared()[0].clone();
        // The test takes the ticket itself.
        ends(&service);
        let device = DeviceString::parse(&prepared.device).unwrap();
        push_ticket(&log, &store, &device);
        let read = PreRead {
            agent: AgentContext::main_agent(),
            sign: device.sign.clone(),
            r: device.r.clone(),
            address: pre_address(&device.sign, &device.r).unwrap(),
            stores: vec![format!("did:key:{}", store.key.multikey())],
            expires: now(),
        };
        let message = store.inbox.lock().unwrap()[0].1.clone();

        let taken = service.take_ticket(&read, &kept, &message, None).await;
        assert_eq!(taken, Taken::Nothing);
        assert!(store.claims.lock().unwrap().is_empty());
        assert!(store.acks.lock().unwrap().is_empty());
    }

    /// A store behind the cache (restored from a backup: it answers no log of an identity whose
    /// head it signed) is no fork and no outage: the ticket is checked against the cached log
    /// and claimed, not left waiting.
    #[tokio::test]
    async fn a_ticket_is_claimed_against_the_cached_log_while_the_store_is_behind() {
        let log = TestLog::new(93);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        service
            .cache
            .refresh(store.as_ref(), &log.scid())
            .await
            .unwrap();
        store.events.lock().unwrap().clear();
        assert!(matches!(
            service.cache.refresh(store.as_ref(), &log.scid()).await,
            Err(CacheError::Behind { store: None, .. })
        ));
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);

        until("the claim", || !store.claims.lock().unwrap().is_empty()).await;
        let (claimed, claim) = store.claims.lock().unwrap()[0].clone();
        assert_eq!(claimed, offer_id);
        // Without the custody service's key the claim keeps no master key: it carries the
        // wallet's `enc` key, the device string's.
        assert_eq!(claim.enc_key, device.enc);
        assert!(!claim.can_keep_master);
        ends(&service);
    }

    /// A custody key that is no X25519 key is refused before a device string is made.
    #[tokio::test]
    async fn a_device_string_with_an_enc_that_is_no_x25519_key_is_refused() {
        let log = TestLog::new(103);
        let (service, _store) = holder_store(&log);
        let (_, main_key) = device_key(&AgentContext::main_agent()).unwrap();
        let refused = prepare_device(&service, Some(main_key.clone()))
            .await
            .unwrap_err();
        assert_eq!(refused.code, 400);
        assert!(service.inbox.prepared().is_empty());

        // The executor's own X25519 key is an X25519 key, but no custody key.
        let own = enc_key_of(&main_key).unwrap();
        let refused = prepare_device(&service, Some(own)).await.unwrap_err();
        assert_eq!(refused.code, 400);
        assert!(
            refused
                .message
                .starts_with("wrong-enc: enc is the executor's own key"),
            "{}",
            refused.message
        );
        assert!(service.inbox.prepared().is_empty());
    }

    /// On the ticket path the first-link rule holds as on the RPC path: with an operator record
    /// for another identity the ticket is refused (`first-link`), deleted, nothing claimed, and
    /// no `link-ticket` shows a match code for a claim that never happened.
    #[tokio::test]
    async fn a_ticket_of_another_identity_than_the_operator_is_not_claimed() {
        let log = TestLog::new(85);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&TestLog::new(86).scid()));
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        push_ticket(&log, &store, &device);

        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        assert!(store.claims.lock().unwrap().is_empty());
        assert!(inbox_events(&mut events).is_empty());
        ends(&service);
    }

    /// 1632-N1 / 1635-N1 / 1635-N2: a ticket sealed by a sender without the device string's
    /// `r` (the store, or anyone who has only the address and the device key) does not open:
    /// it is acknowledged and dropped, it claims nothing and announces nothing, and the read
    /// goes on to the holder's ticket behind it.
    #[tokio::test]
    async fn a_ticket_sealed_without_r_is_dropped_and_the_read_goes_on() {
        let log = TestLog::new(97);
        let attacker = TestLog::new(98);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let guessed = bs58::encode([9u8; link::DEVICE_R_LEN]).into_string();
        push_ticket_sealed_with(&attacker, &store, &device, "t0", &guessed);
        let offer_id = push_ticket_as(&log, &store, &device, "t1");

        until("the claim", || !store.claims.lock().unwrap().is_empty()).await;
        until("both acknowledgements", || {
            store.acks.lock().unwrap().len() >= 2
        })
        .await;
        let claims = store.claims.lock().unwrap().clone();
        assert_eq!(claims.len(), 1);
        assert_eq!(claims[0].0, offer_id, "only the holder's ticket is claimed");
        let mut acks = store.acks.lock().unwrap().clone();
        acks.sort();
        assert_eq!(acks, vec!["t0".to_string(), "t1".to_string()]);
        let announced = inbox_events(&mut events);
        assert_eq!(announced.len(), 1);
        let event: LinkTicketEvent = serde_json::from_value(announced[0].payload.clone()).unwrap();
        assert_eq!(event.did, did_of(&log.scid()));
        ends(&service);
    }

    /// A claim that fails for a reason that may pass (the store is down or rate-limits) leaves
    /// the ticket in the inbox: the next round claims it. A permanent refusal deletes it.
    #[tokio::test]
    async fn a_ticket_whose_claim_failed_for_a_retryable_reason_is_kept() {
        let log = TestLog::new(92);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        store
            .claim_down
            .store(true, std::sync::atomic::Ordering::SeqCst);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);

        // Two attempts: the failed one left the ticket for the next round.
        until("the retry", || store.claims.lock().unwrap().len() >= 2).await;
        assert!(store.acks.lock().unwrap().is_empty());
        assert_eq!(store.inbox.lock().unwrap().len(), 1, "the ticket waits");
        assert!(inbox_events(&mut events).is_empty());

        store
            .claim_down
            .store(false, std::sync::atomic::Ordering::SeqCst);
        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        let announced = inbox_events(&mut events);
        assert_eq!(announced.len(), 1);
        let event: LinkTicketEvent = serde_json::from_value(announced[0].payload.clone()).unwrap();
        assert_eq!(event.offer_id, offer_id);
        ends(&service);
    }

    /// A ticket signed past the end of the log the store serves waits in the inbox: that log
    /// copy cannot judge it. The round that reads the signed position claims it.
    #[tokio::test]
    async fn a_ticket_signed_past_the_served_log_is_kept() {
        let mut log = TestLog::new(94);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        log.revoke_d1();
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);

        // Two looks at the log: the first one left the ticket for the next round.
        until("a second look", || {
            store.log_calls.load(Ordering::SeqCst) >= 2 || !store.acks.lock().unwrap().is_empty()
        })
        .await;
        assert!(store.acks.lock().unwrap().is_empty());
        assert!(store.claims.lock().unwrap().is_empty());

        store.events.lock().unwrap().push(log.events[1].clone());
        until("the claim", || !store.claims.lock().unwrap().is_empty()).await;
        assert_eq!(store.claims.lock().unwrap()[0].0, offer_id);
        ends(&service);
    }

    /// The store answers pages: a first page of tickets kept for a retry (their claims fail for
    /// now) must not hide the usable ticket on the next page. The round walks on from the last
    /// `seq` and claims it, and ends there.
    #[tokio::test]
    async fn a_usable_ticket_behind_a_page_of_kept_ones_is_claimed_in_the_same_round() {
        let log = TestLog::new(93);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        *store.inbox_page_limit.lock().unwrap() = Some(2);
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        for id in ["t1", "t2"] {
            let kept = push_ticket_as(&log, &store, &device, id);
            store.claim_down_for.lock().unwrap().insert(kept);
        }
        let usable = push_ticket_as(&log, &store, &device, "t3");

        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        assert_eq!(store.acks.lock().unwrap().as_slice(), ["t3"]);
        let claims = store.claims.lock().unwrap();
        assert_eq!(claims.len(), 3, "the kept ones were tried, then the usable");
        assert_eq!(claims[2].0, usable);
        // The first page from 0, the second from the last seq of the first; the claim ended the
        // round.
        assert_eq!(store.inbox_afters.lock().unwrap().as_slice(), [0, 2]);
        ends(&service);
    }

    /// A round that read every page (the last one empty) starts the next from the first
    /// message, so the tickets it kept are tried again.
    #[tokio::test]
    async fn the_next_round_reads_again_from_the_first_message() {
        let log = TestLog::new(94);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        *store.inbox_page_limit.lock().unwrap() = Some(1);
        store
            .claim_down
            .store(true, std::sync::atomic::Ordering::SeqCst);
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        push_ticket_as(&log, &store, &device, "t1");
        push_ticket_as(&log, &store, &device, "t2");

        until("the second round", || {
            store.claims.lock().unwrap().len() >= 4
        })
        .await;
        let afters = store.inbox_afters.lock().unwrap().clone();
        assert_eq!(afters[..4], [0, 1, 2, 0], "{afters:?}");
        assert!(store.acks.lock().unwrap().is_empty());
        ends(&service);
    }

    /// "Show my code" on a desktop app's executor at its first run (`--custody-channel`, no
    /// operator record, the main agent of no identity): the ticket is claimed, not refused
    /// `no-operator`, and the claim records no operator: until the main agent joins, "Show my
    /// code" again takes a ticket of another identity (the record is written at the join,
    /// `joinStatus`, as on the RPC path). The claim waits for the person here to accept it:
    /// `link-ticket` says `needsAccept` and the claim is held.
    #[tokio::test]
    async fn a_desktop_with_no_operator_record_claims_its_first_ticket() {
        let log = TestLog::new(88);
        let (service, store) = holder_store(&log);
        let (main_did, _) = device_key(&AgentContext::main_agent()).unwrap();
        Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(None)).unwrap();
        Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(&main_did)).unwrap();
        let _record = OperatorRecord;
        let _channel = crate::config::CustodyChannelForTest::on();
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let prepared = prepare_device(&service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);

        until("the claim", || !store.claims.lock().unwrap().is_empty()).await;
        assert_eq!(store.claims.lock().unwrap()[0].0, offer_id);
        let record = || Ad4mDb::with_global_instance(|db| db.operator_record()).unwrap();
        assert_eq!(record(), None, "a claim alone records no operator");
        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        let announced = inbox_events(&mut events);
        assert_eq!(announced.len(), 1);
        assert_eq!(announced[0].topic, Topic::LinkTicket);
        let event: LinkTicketEvent = serde_json::from_value(announced[0].payload.clone()).unwrap();
        assert_eq!(event.offer_id, offer_id);
        assert!(event.needs_accept, "a first-run claim waits for accept");
        assert_eq!(
            Ad4mDb::with_global_instance(|db| db.join(&offer_id))
                .unwrap()
                .map(|j| j.accept),
            Some(crate::db::JoinAccept::Awaiting)
        );

        // The wrong code was scanned: "Show my code" again, and a ticket of another identity
        // is claimed, not refused `first-link`.
        let other = TestLog::new(89);
        *store.events.lock().unwrap() = other.events.clone();
        let prepared = prepare_device(&service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let second = push_ticket(&other, &store, &device);
        until("the second claim", || {
            store.claims.lock().unwrap().len() == 2
        })
        .await;
        assert_eq!(store.claims.lock().unwrap()[1].0, second);
        assert_eq!(record(), None);
        ends(&service);
    }

    /// On a first-run desktop a claim is held until the person accepts it, so the
    /// first ticket that verifies must not end the read: someone who saw the QR code (and so
    /// has `r`) could otherwise stop it with a ticket of their own before the person's
    /// arrives. The read goes on, every valid ticket is claimed (held) and announced with its
    /// own code, so the person accepts the one whose code their other device shows.
    #[tokio::test]
    async fn a_second_valid_ticket_is_still_offered_while_the_first_awaits_accept() {
        let log = TestLog::new(99);
        let (service, store) = holder_store(&log);
        let (main_did, _) = device_key(&AgentContext::main_agent()).unwrap();
        Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(None)).unwrap();
        Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(&main_did)).unwrap();
        let _record = OperatorRecord;
        let _channel = crate::config::CustodyChannelForTest::on();
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let prepared = prepare_device(&service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let first = push_ticket_as(&log, &store, &device, "t1");
        until("the first claim", || {
            !store.claims.lock().unwrap().is_empty()
        })
        .await;
        // The person's ticket arrives after the first one was claimed and held.
        let second = push_ticket_as(&log, &store, &device, "t2");
        until("the second claim", || {
            store.claims.lock().unwrap().len() == 2
        })
        .await;
        let claimed: Vec<String> = store
            .claims
            .lock()
            .unwrap()
            .iter()
            .map(|(id, _)| id.clone())
            .collect();
        assert_eq!(claimed, vec![first.clone(), second.clone()]);
        let mut announced = vec![];
        for _ in 0..100 {
            announced.extend(inbox_events(&mut events));
            if announced.len() >= 2 {
                break;
            }
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        let offers: Vec<(String, bool)> = announced
            .iter()
            .map(|e| {
                let e: LinkTicketEvent = serde_json::from_value(e.payload.clone()).unwrap();
                (e.offer_id, e.needs_accept)
            })
            .collect();
        assert_eq!(offers, vec![(first, true), (second, true)]);
        ends(&service);
    }

    /// A first-run desktop with no operator record and no identity, until dropped.
    struct FirstRun {
        _record: OperatorRecord,
        _channel: crate::config::CustodyChannelForTest,
    }

    impl FirstRun {
        fn new() -> Self {
            let (main_did, _) = device_key(&AgentContext::main_agent()).unwrap();
            Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(None)).unwrap();
            Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(&main_did)).unwrap();
            FirstRun {
                _record: OperatorRecord,
                _channel: crate::config::CustodyChannelForTest::on(),
            }
        }
    }

    fn accept_of(offer_id: &str) -> Option<crate::db::JoinAccept> {
        Ad4mDb::with_global_instance(|db| db.join(offer_id))
            .unwrap()
            .map(|j| j.accept)
    }

    /// An address is one of its two forms: one that names both is refused, not read as the
    /// pre-join one while its request is signed for the joined one.
    #[test]
    fn an_inbox_address_of_both_forms_is_refused() {
        use crate::identity::types::InboxAddress;
        let read = |json| serde_json::from_value::<InboxAddress>(json);
        read(serde_json::json!({"pre": "zPre"})).unwrap();
        read(serde_json::json!({"scid": "Qm", "keyId": "d1"})).unwrap();
        read(serde_json::json!({"pre": "zPre", "scid": "Qm", "keyId": "d1"})).unwrap_err();
    }

    /// A holder's pre-join write names its bound offer without `r`, as the store's `bind` does,
    /// and passes through to the agent language.
    #[tokio::test]
    async fn a_pre_join_write_with_its_bound_offer_reaches_the_store() {
        let log = TestLog::new(105);
        let (service, store) = holder_store(&log);
        let params: InboxPutParams = serde_json::from_value(serde_json::json!({
            "address": {"pre": "zPre"},
            "sealed": "sealed-bytes",
            "bind": {"scid": log.scid(), "offerId": "offer", "sign": "z6Mk"},
            "request": {
                "req": {
                    "did": did_of(&log.scid()), "store": "did:key:zStore", "keyId": "m0",
                    "kelSeq": 0, "kelHash": "zHash", "method": "PUT",
                    "path": "/v1/inbox/pre/zPre", "bodyHash": "zBody", "nonce": "zNonce",
                    "expires": now() + 60
                },
                "sig": "zSig"
            }
        }))
        .expect("a bind without r is a whole write");
        service.inbox_put(&params).await.unwrap();
        assert_eq!(store.inbox.lock().unwrap()[0].1.sealed, "sealed-bytes");
    }

    /// "Show my code" at a first run, then [`MAX_HELD_TICKETS`] tickets, all claimed and held,
    /// and one more that waits: the pre-join read took the held claims' places.
    async fn full_of_held_claims(
        log: &TestLog,
        service: &Arc<IdentityService>,
        store: &FakeStore,
    ) -> (Vec<String>, String) {
        let prepared = prepare_device(service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let held: Vec<String> = (1..=MAX_HELD_TICKETS)
            .map(|i| push_ticket_as(log, store, &device, &format!("t{i}")))
            .collect();
        until("the held claims", || {
            store.claims.lock().unwrap().len() == MAX_HELD_TICKETS
        })
        .await;
        let waiting = push_ticket_as(log, store, &device, "waiting");
        // Two more reads from the first message: a whole round saw the waiting ticket.
        let rounds = || {
            let afters = store.inbox_afters.lock().unwrap();
            afters.iter().filter(|after| **after == 0).count()
        };
        let before = rounds();
        until("a round over the waiting ticket", || rounds() >= before + 2).await;
        assert_eq!(
            store.claims.lock().unwrap().len(),
            MAX_HELD_TICKETS,
            "no more than MAX_HELD_TICKETS claims are held at once"
        );
        (held, waiting)
    }

    /// The cap counts the claims held now: a held claim that is cancelled here, or whose offer
    /// ends at the store, frees its place, and the ticket that waited is claimed.
    #[tokio::test]
    async fn a_held_claim_that_ends_frees_its_place_for_a_waiting_ticket() {
        for end in ["cancelJoin", "cancelled", "expired"] {
            let log = TestLog::new(103);
            let (service, store) = holder_store(&log);
            let _first_run = FirstRun::new();
            let (held, waiting) = full_of_held_claims(&log, &service, &store).await;

            if end == "cancelJoin" {
                service
                    .claims()
                    .cancel_join(&AgentContext::main_agent(), &held[1])
                    .unwrap();
            } else {
                store
                    .offer_states
                    .lock()
                    .unwrap()
                    .insert(held[1].clone(), end.to_string());
            }

            until(&format!("the waiting ticket's claim after {end}"), || {
                store.claims.lock().unwrap().len() == MAX_HELD_TICKETS + 1
            })
            .await;
            assert_eq!(store.claims.lock().unwrap()[MAX_HELD_TICKETS].0, waiting);
            assert_eq!(accept_of(&waiting), Some(crate::db::JoinAccept::Awaiting));
            ends(&service);
        }
    }

    /// `identity.acceptJoin` ends the pre-join read and cancels the other held claims: no
    /// later ticket is claimed, and only the accepted claim can bind.
    #[tokio::test]
    async fn accepting_a_held_claim_ends_the_read_and_drops_the_others() {
        use crate::db::JoinAccept;
        let log = TestLog::new(104);
        let (service, store) = holder_store(&log);
        let _first_run = FirstRun::new();
        let prepared = prepare_device(&service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let first = push_ticket_as(&log, &store, &device, "t1");
        let second = push_ticket_as(&log, &store, &device, "t2");
        until("both claims", || {
            accept_of(&first).is_some() && accept_of(&second).is_some()
        })
        .await;

        service
            .claims()
            .accept_join(&AgentContext::main_agent(), &second)
            .await
            .unwrap();

        assert!(
            service
                .inbox
                .prepared()
                .iter()
                .all(|p| p.done.is_cancelled()),
            "the read ended"
        );
        assert_eq!(accept_of(&second), Some(JoinAccept::Accepted));
        assert_eq!(accept_of(&first), Some(JoinAccept::Cancelled));
        ends(&service);
    }

    /// "Show my code" at a first run and `count` tickets, all claimed and held: their offers, in
    /// the order claimed.
    async fn held_claims(
        log: &TestLog,
        service: &Arc<IdentityService>,
        store: &FakeStore,
        count: usize,
    ) -> Vec<String> {
        let prepared = prepare_device(service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let mut offers = vec![];
        for i in 1..=count {
            let offer = push_ticket_as(log, store, &device, &format!("t{i}"));
            until("the claim", || accept_of(&offer).is_some()).await;
            offers.push(offer);
        }
        offers
    }

    /// Of two accepts at once for two tickets of one read, one wins and the other finds its
    /// claim cancelled.
    #[tokio::test]
    async fn two_accepts_of_one_read_at_once_accept_one_claim() {
        use crate::db::JoinAccept;
        let log = TestLog::new(106);
        let (service, store) = holder_store(&log);
        let _first_run = FirstRun::new();
        let held = held_claims(&log, &service, &store, 2).await;
        let (claims, main) = (service.claims(), AgentContext::main_agent());

        let (first, second) = tokio::join!(
            claims.accept_join(&main, &held[0]),
            claims.accept_join(&main, &held[1]),
        );

        first.unwrap();
        let refused = second.unwrap_err();
        assert!(refused.message.starts_with("cancelled"), "{refused:?}");
        assert_eq!(accept_of(&held[0]), Some(JoinAccept::Accepted));
        assert_eq!(accept_of(&held[1]), Some(JoinAccept::Cancelled));
        ends(&service);
    }

    /// A claim that cannot be cancelled at an accept does not keep the others held; it cannot
    /// be accepted beside the winner, and the same accept again cancels it.
    #[tokio::test]
    async fn a_failed_cancel_at_accept_is_reported_and_finished_by_the_next_accept() {
        use crate::db::JoinAccept;
        let log = TestLog::new(107);
        let (service, store) = holder_store(&log);
        let _first_run = FirstRun::new();
        let held = held_claims(&log, &service, &store, 3).await;
        let (claims, main) = (service.claims(), AgentContext::main_agent());

        crate::db::FAIL_NEXT_JOIN_CANCEL.store(true, std::sync::atomic::Ordering::SeqCst);
        claims.accept_join(&main, &held[2]).await.unwrap_err();
        assert_eq!(accept_of(&held[0]), Some(JoinAccept::Awaiting));
        assert_eq!(accept_of(&held[1]), Some(JoinAccept::Cancelled));

        let refused = claims.accept_join(&main, &held[0]).await.unwrap_err();
        assert_eq!(refused.code, 409, "{refused:?}");
        assert!(
            refused.message.starts_with("another-accepted") && refused.message.contains(&held[2]),
            "{refused:?}"
        );
        assert_eq!(accept_of(&held[0]), Some(JoinAccept::Awaiting));

        claims.accept_join(&main, &held[2]).await.unwrap();
        assert_eq!(accept_of(&held[0]), Some(JoinAccept::Cancelled));
        assert_eq!(accept_of(&held[2]), Some(JoinAccept::Accepted));
        ends(&service);
    }

    /// The winner is kept in the join rows, so it holds after a restart, for a claim of any
    /// read, until it can no longer bind: its offer ended at the store, or it is cancelled here.
    #[tokio::test]
    async fn an_accepted_claim_refuses_another_until_it_can_no_longer_bind() {
        use crate::db::JoinAccept;
        for end in [
            "expired",
            "cancelled",
            "superseded",
            "contested",
            "cancelJoin",
        ] {
            let log = TestLog::new(108);
            let (service, store) = holder_store(&log);
            let _first_run = FirstRun::new();
            let (claims, main) = (service.claims(), AgentContext::main_agent());
            let first = held_claims(&log, &service, &store, 1).await.remove(0);
            claims.accept_join(&main, &first).await.unwrap();
            let second = held_claims(&log, &service, &store, 1).await.remove(0);
            // As after a restart: nothing in memory says which reads made the claims.
            ends(&service);

            for live in ["claimed", "spent"] {
                store
                    .offer_states
                    .lock()
                    .unwrap()
                    .insert(first.clone(), live.to_string());
                let refused = claims.accept_join(&main, &second).await.unwrap_err();
                assert!(
                    refused.message.starts_with("another-accepted"),
                    "{live}: {refused:?}"
                );
                assert_eq!(accept_of(&second), Some(JoinAccept::Awaiting));
            }

            if end == "cancelJoin" {
                claims.cancel_join(&main, &first).unwrap();
            } else {
                store
                    .offer_states
                    .lock()
                    .unwrap()
                    .insert(first.clone(), end.to_string());
            }
            claims
                .accept_join(&main, &second)
                .await
                .unwrap_or_else(|e| panic!("after {end}: {}", e.message));
            assert_eq!(accept_of(&second), Some(JoinAccept::Accepted));
            // The store does not pick the winner: a claim it called ended is cancelled here,
            // so it never binds, even when the store later serves its offer as spent.
            assert_eq!(
                accept_of(&first),
                Some(JoinAccept::Cancelled),
                "after {end}"
            );
        }
    }

    /// A held claim whose identity the main agent joined already cannot be cancelled. That is
    /// no failure when the accepted claim is of the same identity; of another one, the accept
    /// says so: the accepted claim cannot bind.
    #[tokio::test]
    async fn an_accept_reports_a_sibling_of_another_identity_that_already_joined() {
        use crate::db::{JoinAccept, JoinRow};
        let log = TestLog::new(109);
        let (service, store) = holder_store(&log);
        let _first_run = FirstRun::new();
        let (claims, main) = (service.claims(), AgentContext::main_agent());

        let held = held_claims(&log, &service, &store, 2).await;
        {
            let _joined = Joined::to(&log.scid());
            claims.accept_join(&main, &held[0]).await.unwrap();
        }
        assert_eq!(accept_of(&held[1]), Some(JoinAccept::Awaiting));
        claims.cancel_join(&main, &held[0]).unwrap();

        let winner = held_claims(&log, &service, &store, 1).await.remove(0);
        let sibling = format!("{winner}-other");
        Ad4mDb::with_global_instance(|db| {
            db.add_join(&JoinRow {
                offer_id: sibling.clone(),
                scid: "QmOther".into(),
                agent: None,
                claimed_at: now(),
                accept: JoinAccept::Awaiting,
            })
        })
        .unwrap();
        service
            .inbox
            .prepared()
            .last()
            .unwrap()
            .offers()
            .push(sibling.clone());
        let _joined = Joined::to("QmOther");

        let refused = claims.accept_join(&main, &winner).await.unwrap_err();
        assert_eq!(refused.code, 409, "{refused:?}");
        assert!(refused.message.starts_with("already-joined"), "{refused:?}");
        assert_eq!(accept_of(&sibling), Some(JoinAccept::Awaiting));
        ends(&service);
    }

    /// A key the wallet cannot read (locked since the check, or gone) is no verdict on the
    /// message: it is kept for a later read, not acknowledged as one that does not open.
    #[test]
    fn a_key_the_wallet_cannot_read_keeps_the_message() {
        crate::test_utils::setup_wallet();
        let gone = crate::wallet::wallet_backend()
            .open_sealed("no-such-key", &SealedAt::Pre("a".into()), None, "x")
            .unwrap_err();
        assert!(matches!(Unopened::from(gone), Unopened::NoKey));
    }

    /// A ticket left for the next round (here: its identity's log cannot be read now) comes
    /// back at once on each read; the pre-join read still waits out its shortest round and
    /// does not spin on the store.
    #[tokio::test]
    async fn a_ticket_left_waiting_does_not_spin_the_pre_join_read() {
        let log = TestLog::new(90);
        let (service, store) = holder_store(&log);
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        push_ticket(&TestLog::new(91), &store, &device);

        tokio::time::sleep(Duration::from_millis(2500)).await;
        // A round is a read from the first message, then one past the last (empty).
        let rounds = store
            .inbox_afters
            .lock()
            .unwrap()
            .iter()
            .filter(|after| **after == 0)
            .count();
        assert!((1..=4).contains(&rounds), "{rounds} rounds in 2.5 s");
        assert_eq!(store.inbox.lock().unwrap().len(), 1, "the ticket waits");
        ends(&service);
    }

    /// A master key never travels before a device joins: one in the pre-join inbox is
    /// deleted and nothing is claimed or announced.
    #[tokio::test]
    async fn a_master_key_in_the_pre_join_inbox_is_dropped() {
        let log = TestLog::new(87);
        let (service, store) = holder_store(&log);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let prepared = prepare_device(&service, Some(custody_key(44).1))
            .await
            .unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let address = pre_address(&device.sign, &device.r).unwrap();
        let text = sealed(
            &log,
            &device.sign,
            &device.enc,
            &SealedAt::Pre(address.clone()),
            Some(&device.r),
            master_body(&log, 0, &log.master.to_bytes()),
        );
        store.deliver(InboxAddress::Pre { pre: address }, "t1", text);

        until("the acknowledgement", || {
            !store.acks.lock().unwrap().is_empty()
        })
        .await;
        assert!(store.claims.lock().unwrap().is_empty());
        assert!(inbox_events(&mut events).is_empty());
        ends(&service);
    }

    /// A second `identity.prepareDevice` ends the first one's read.
    #[tokio::test]
    async fn a_new_device_string_ends_the_last_ones_read() {
        let log = TestLog::new(88);
        let (service, _store) = holder_store(&log);
        let first = prepare_device(&service, None).await.unwrap();
        let first_read = service.inbox.prepared().last().unwrap().done.clone();
        let second = prepare_device(&service, None).await.unwrap();
        assert!(first_read.is_cancelled());
        assert_ne!(
            DeviceString::parse(&first.device).unwrap().r,
            DeviceString::parse(&second.device).unwrap().r,
            "a fresh r"
        );
        assert!(!service.inbox.prepared().last().unwrap().done.is_cancelled());
        ends(&service);
    }

    /// The main agent bound to an identity for one test.
    struct Joined(String);

    impl Joined {
        fn to(scid: &str) -> Self {
            let (main_did, _) = device_key(&AgentContext::main_agent()).unwrap();
            Ad4mDb::with_global_instance(|db| db.set_agent_identity(&main_did, scid, now()))
                .unwrap();
            Joined(main_did)
        }
    }

    impl Drop for Joined {
        fn drop(&mut self) {
            let _ = Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(&self.0));
        }
    }

    /// Cancel on the code screen before any ticket came: `identity.endPrepared` stops the read
    /// and cancels nothing. A ticket the holder sends afterwards is not read, so it is never
    /// claimed. Again answers the same; a device string this executor never made is 404.
    #[tokio::test]
    async fn ending_a_code_with_no_ticket_stops_its_read_and_takes_no_later_ticket() {
        let log = TestLog::new(94);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();

        let ended = service.end_prepared(&prepared.device).await.unwrap();
        assert_eq!(ended, PreparedEnded::Ended { cancelled: vec![] });
        assert!(service.inbox.prepared().last().unwrap().done.is_cancelled());

        push_ticket(&log, &store, &device);
        tokio::time::sleep(Duration::from_millis(1500)).await;
        assert!(
            store.claims.lock().unwrap().is_empty(),
            "no claim after the end"
        );
        assert_eq!(
            store.inbox.lock().unwrap().len(),
            1,
            "the ticket is not read"
        );

        assert_eq!(
            service.end_prepared(&prepared.device).await.unwrap(),
            PreparedEnded::Ended { cancelled: vec![] }
        );
        let unknown = service
            .end_prepared("coasys:device:1:unknown")
            .await
            .unwrap_err();
        assert_eq!(unknown.code, 404);
        ends(&service);
    }

    /// A ticket being taken when the person cancels: `identity.endPrepared` waits for it, then
    /// cancels the claim it made, so the claim never binds, and a later claim of that offer is
    /// refused `cancelled`. Again answers the same.
    #[tokio::test]
    async fn ending_a_code_waits_for_the_ticket_being_taken_and_cancels_its_claim() {
        let log = TestLog::new(95);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);
        // The read opened the ticket and reads its identity's log.
        tokio::time::timeout(Duration::from_secs(5), entered.notified())
            .await
            .expect("the ticket is being taken");

        let ending = service.end_prepared(&prepared.device);
        tokio::pin!(ending);
        assert!(
            tokio::time::timeout(Duration::from_millis(300), &mut ending)
                .await
                .is_err(),
            "the end waits for the ticket being taken"
        );
        release.notify_one();
        let ended = ending.await.unwrap();
        assert_eq!(
            ended,
            PreparedEnded::Ended {
                cancelled: vec![offer_id.clone()]
            }
        );
        assert_eq!(
            store.claims.lock().unwrap()[0].0,
            offer_id,
            "it was claimed"
        );
        assert_eq!(
            Ad4mDb::with_global_instance(|db| db.join(&offer_id))
                .unwrap()
                .map(|j| j.accept),
            Some(crate::db::JoinAccept::Cancelled)
        );

        // A later claim of the offer (a second ticket, a pasted link) is refused.
        let offer = link::OfferString {
            scid: log.scid(),
            offer_id: offer_id.clone(),
            s: bs58::encode([5u8; 32]).into_string(),
            store: "http://store.test".into(),
        };
        let again = service
            .claims()
            .claim_for_main(&offer, None, None)
            .await
            .unwrap_err();
        assert_eq!(again.code, 409);
        assert!(again.message.starts_with("cancelled"), "{}", again.message);
        assert_eq!(store.claims.lock().unwrap().len(), 1);

        assert_eq!(service.end_prepared(&prepared.device).await.unwrap(), ended);
        ends(&service);
    }

    /// Cancel after the claim joined: `identity.endPrepared` does not undo it and answers
    /// `already-joined` with the offer and the identity, again too.
    #[tokio::test]
    async fn ending_a_code_whose_claim_joined_answers_already_joined() {
        let log = TestLog::new(96);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);
        until("the claim", || !store.claims.lock().unwrap().is_empty()).await;
        let _joined = Joined::to(&log.scid());

        let joined = PreparedEnded::AlreadyJoined {
            offer_id: offer_id.clone(),
            did: did_of(&log.scid()),
        };
        assert_eq!(
            service.end_prepared(&prepared.device).await.unwrap(),
            joined
        );
        assert_ne!(
            Ad4mDb::with_global_instance(|db| db.join(&offer_id))
                .unwrap()
                .map(|j| j.accept),
            Some(crate::db::JoinAccept::Cancelled),
            "a joined claim is not cancelled"
        );
        assert_eq!(
            service.end_prepared(&prepared.device).await.unwrap(),
            joined
        );
        ends(&service);
    }

    /// The call dropped (`request.cancel`, the session's end) while the end waits for the
    /// ticket being taken: the claim the read makes is still cancelled, so accepting it is
    /// refused and the holder's confirmation binds nothing.
    #[tokio::test]
    async fn an_end_dropped_while_a_ticket_is_taken_still_cancels_its_claim() {
        let log = TestLog::new(97);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let prepared = prepare_device(&service, None).await.unwrap();
        let device = DeviceString::parse(&prepared.device).unwrap();
        let offer_id = push_ticket(&log, &store, &device);
        tokio::time::timeout(Duration::from_secs(5), entered.notified())
            .await
            .expect("the ticket is being taken");

        let mut ending = Box::pin(service.end_prepared(&prepared.device));
        assert!(
            tokio::time::timeout(Duration::from_millis(300), &mut ending)
                .await
                .is_err(),
            "the end waits for the ticket being taken"
        );
        drop(ending);
        release.notify_one();

        let accept = || {
            Ad4mDb::with_global_instance(|db| db.join(&offer_id))
                .unwrap()
                .map(|j| j.accept)
        };
        until("the claim's cancel", || {
            accept() == Some(crate::db::JoinAccept::Cancelled)
        })
        .await;
        assert_eq!(
            store.claims.lock().unwrap()[0].0,
            offer_id,
            "it was claimed"
        );
        let refused = service
            .claims()
            .accept_join(&AgentContext::main_agent(), &offer_id)
            .await
            .unwrap_err();
        assert_eq!(refused.code, 409);
        assert!(
            refused.message.starts_with("cancelled"),
            "{}",
            refused.message
        );
        let (main_did, _) = device_key(&AgentContext::main_agent()).unwrap();
        assert!(
            Ad4mDb::with_global_instance(|db| {
                db.set_agent_identity_of_join(&main_did, &log.scid(), now(), &offer_id)
            })
            .is_err(),
            "the holder's confirmation binds nothing"
        );
        assert_eq!(
            Ad4mDb::with_global_instance(|db| db.agent_identity(&main_did)).unwrap(),
            None
        );
        assert_eq!(
            service.end_prepared(&prepared.device).await.unwrap(),
            PreparedEnded::Ended {
                cancelled: vec![offer_id]
            }
        );
        ends(&service);
    }

    /// End string A after its claim, then join the same identity through string B: ending A
    /// again still answers `ended` with A's claim, and B's join is B's.
    #[tokio::test]
    async fn ending_a_code_again_after_another_code_joined_answers_the_same() {
        let log = TestLog::new(98);
        let (service, store) = holder_store(&log);
        let _record = OperatorRecord::set(&did_of(&log.scid()));
        let first = prepare_device(&service, None).await.unwrap();
        let first_offer = push_ticket(&log, &store, &DeviceString::parse(&first.device).unwrap());
        until("the first claim", || {
            store.claims.lock().unwrap().len() == 1
        })
        .await;
        let ended = PreparedEnded::Ended {
            cancelled: vec![first_offer],
        };
        assert_eq!(service.end_prepared(&first.device).await.unwrap(), ended);

        let second = prepare_device(&service, None).await.unwrap();
        let second_offer = push_ticket(&log, &store, &DeviceString::parse(&second.device).unwrap());
        until("the second claim", || {
            store.claims.lock().unwrap().len() == 2
        })
        .await;
        let (main_did, _) = device_key(&AgentContext::main_agent()).unwrap();
        Ad4mDb::with_global_instance(|db| {
            db.set_agent_identity_of_join(&main_did, &log.scid(), now(), &second_offer)
        })
        .unwrap();
        let _joined = Joined(main_did);

        assert_eq!(service.end_prepared(&first.device).await.unwrap(), ended);
        assert_eq!(
            service.end_prepared(&second.device).await.unwrap(),
            PreparedEnded::AlreadyJoined {
                offer_id: second_offer,
                did: did_of(&log.scid()),
            }
        );
        ends(&service);
    }
}
