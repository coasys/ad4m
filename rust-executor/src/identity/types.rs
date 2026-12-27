//! The `identity.*` RPC contracts and the `identity-fork`, `link-ticket` and `inbox-message`
//! events.
//!
//! The agent language speaks `ad4m_ldk::identity`'s wire types; these mirror the ones an RPC
//! method carries, with `ts_rs` for the SDK, and serialise to the same JSON (camelCase,
//! absent fields of a signed offer left out, so its signature still covers its JCS form).
//! [`convert`] crosses between the two through JSON.

use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use ts_rs::TS;

use crate::types::Agent;

/// The same JSON read as another type: between these mirrors and `ad4m_ldk::identity`'s.
pub fn convert<A: Serialize, B: DeserializeOwned>(value: &A) -> Result<B, serde_json::Error> {
    serde_json::from_value(serde_json::to_value(value)?)
}

/// The store's signature over a log's head (`coasys:head`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignedHead {
    pub scid: String,
    #[ts(type = "number")]
    pub seq: u64,
    pub hash: String,
    #[ts(type = "number")]
    pub time: u64,
    /// The store's `did:key`.
    pub store: String,
    pub sig: String,
}

/// Two different events at one seq of a log, as the cache recorded them: `ours` the hash of the
/// cached event at `seq`, `theirs` the hash of the other one, which holds on the log before
/// `seq`. A store that answers a shorter log records none (it is behind, or an unverified
/// conflict).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ForkRecord {
    #[ts(type = "number")]
    pub seq: u64,
    pub ours: String,
    pub theirs: String,
}

/// `identity.status`: what this agent's device key speaks for.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct IdentityStatus {
    /// The `did:scid` this agent speaks for, or `null` (a device-only identity).
    pub did: Option<String>,
    /// The agent's device key, a multikey (`z6Mk…`): its `did:key` without the prefix.
    pub device_key: String,
    /// The X25519 key `did_key` derives from the device key (`z6LS…`), the `enc` an `incept`
    /// or `add` lists for it.
    pub device_enc: String,
    /// The device key's id in the log (`d1`), once the log lists it.
    pub key_id: Option<String>,
    /// The seq of the event that revoked the device key, if one did.
    #[ts(type = "number | null")]
    pub revoked: Option<u64>,
    /// The seq of the `unlink` that ended the device key, if one did (the device's own
    /// `identity.unlinkSelf` or the person's master key): a dead key, like a revoked one.
    #[ts(type = "number | null")]
    pub unlinked: Option<u64>,
    /// The last head of the log the cache accepted.
    pub head: Option<SignedHead>,
    /// The first fork the cache recorded for the log.
    pub fork: Option<ForkRecord>,
    /// Set while the configured store answers the log behind the cache (a store restored from
    /// a backup, or not caught up): the cached log answers meanwhile. `null` once it catches up.
    pub store_behind: Option<StoreBehind>,
    /// Set while the store's log holds an event of a later format than this build reads: the
    /// cached log (the events before it) answers meanwhile, and this build signs nothing on the
    /// identity. Not stored: every status call reads the store again.
    pub newer_format: Option<NewerFormat>,
    /// The identity store this executor uses (the config's, else its universe seed's), and
    /// whether it trusts a key for it; `null` when it has none (a universe without a store).
    pub store: Option<StoreInfo>,
    /// The identity's events that wait in the store before they join the log (a `guard`, a
    /// `recover`), and those that ended there. Empty while the store does not answer or holds
    /// none. Filled by `identity.status` only, as `store.protocol` is.
    #[serde(default)]
    pub pending: Vec<PendingChange>,
}

/// An event that waits in the identity store (`identity.pending`, `identity.status`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PendingChange {
    /// The hash of the event.
    pub id: String,
    pub kind: PendingKind,
    /// When the store appends the event, in unix milliseconds on the store's clock.
    #[ts(type = "number")]
    pub due_at_ms: u64,
    pub state: PendingState,
    /// Why a `failed` event failed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<String>,
}

/// The kind of a pending event.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "lowercase")]
pub enum PendingKind {
    Guard,
    Recover,
}

/// Where a pending event stands.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "lowercase")]
pub enum PendingState {
    Pending,
    Appended,
    Cancelled,
    Failed,
}

/// `identity.approveRecovery` params: the `recover` of `owner` that a guardian approves. It
/// extends the owner's log at `prev` and hands the identity to `newMaster`, which commits to
/// `next`. The guardian's executor adds its own DID and head and signs with its device key.
/// `nonce` is the in-person nonce the recovering device showed; `vrc` is the guardian's copy of
/// its credential with the owner, which the app read from the guardian's private record (the
/// executor keeps none).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ApprovalRequest {
    pub owner: String,
    pub prev: String,
    pub new_master: String,
    pub next: String,
    pub nonce: String,
    pub vrc: Vrc,
}

/// `identity.approveRecovery` result: one guardian's approval of a `recover`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecoveryApproval {
    /// The guardian's DID.
    pub guardian: String,
    /// The guardian's device key id.
    pub key_id: String,
    pub head: ApprovalHead,
    /// The in-person nonce the approval signs.
    pub nonce: String,
    /// The credential the approval signs over (its id is in the signed statement).
    pub vrc: Vrc,
    /// base58btc signature over the approval statement.
    pub sig: String,
}

/// `identity.postPending` params: a `guard` or `recover` event (JSON) for the store to hold.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PostPendingParams {
    pub event: Value,
}

/// `identity.cancelPending` params: the pending event and the request the current master key
/// signed for `POST /v1/logs/{scid}/pending/{id}/cancel`.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct CancelPendingParams {
    pub id: String,
    pub request: SignedRequest,
}

/// The head of the guardian's own log an approval names.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ApprovalHead {
    #[ts(type = "number")]
    pub seq: u64,
    pub hash: String,
}

/// The identity store an executor uses (`identity.status`).
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct StoreInfo {
    /// The store's base URL, as the agent language reaches it.
    pub url: String,
    /// Whether the executor trusts a key for the store (`identity.storeKeys`, or the seed's
    /// keys). Without one it accepts no head from it, so no `did:scid` record verifies, and
    /// `identity.publish` and `identity.claimOffer` refuse `no-store-keys`.
    pub trusted: bool,
    /// The interface number the store's `/v1/health` names (`0`: it names none); `null` when the
    /// store did not answer, or was not asked (`identity.status` only).
    pub protocol: Option<u32>,
    /// The store serves an older interface than this build needs: it lacks routes a flow calls,
    /// and the person is told to update it (`ad4m_ldk::identity::STORE_PROTOCOL`).
    pub outdated: bool,
}

/// The configured store answering a log behind this executor's cache (`identity.status`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct StoreBehind {
    /// When the executor first saw it behind (unix seconds; in this run of the executor).
    #[ts(type = "number")]
    pub since: u64,
    /// The seq of the store's head at its last answer; `null` when it answered no log.
    #[ts(type = "number | null")]
    pub seq: Option<u64>,
}

/// The first event of a format this build cannot read (`identity.status`).
#[derive(Clone, Debug, PartialEq, Eq, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct NewerFormat {
    /// The seq of that event.
    #[ts(type = "number")]
    pub seq: u64,
    /// Its format, `coasys/<n>`.
    pub format: String,
}

/// `identity.log` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct LogParams {
    /// A `did:scid:coasys:1:…`.
    pub did: String,
    /// The first seq to return (default 0).
    #[ts(type = "number", optional)]
    #[serde(default)]
    pub from: Option<u64>,
    /// Refresh from the agent language before answering.
    #[ts(optional)]
    #[serde(default)]
    pub fresh: Option<bool>,
}

/// `identity.keyOwner` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct KeyOwnerParams {
    /// An Ed25519 multikey (`z6Mk…`): a device key or a master key.
    pub key: String,
}

/// `identity.keyOwner`: the identity whose log lists a key, by the store's key index. A hint
/// only: a caller reads the named log and checks the key there.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct KeyOwner {
    /// The owner's `did:scid:coasys:1:…`.
    pub did: String,
    /// The key's id in that log (`m0`, `d3`).
    pub key_id: String,
    /// The seq of the event that added it.
    #[ts(type = "number")]
    pub added: u64,
    /// The seq of the revoke that ended it, the rotate that rotated it out (a master key), or the
    /// event that ended the log. `None` for a key that was only unlinked.
    #[ts(type = "number | null")]
    pub revoked: Option<u64>,
}

/// `identity.resetLog` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ResetLogParams {
    /// The `did:scid:coasys:1:…` whose cached log, accepted head and forks this executor drops.
    pub did: String,
}

/// `identity.log`: a log as the cache holds it. Every event passed `fold` here.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct IdentityLog {
    pub did: String,
    /// The events from `from` on, in seq order, as JSON.
    pub events: Vec<Value>,
    /// The last head of the log the cache accepted from the agent language.
    pub head: Option<SignedHead>,
    pub fork: Option<ForkRecord>,
}

/// `identity.cosignIncept` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct CosignInceptParams {
    /// An `incept` that lists this agent's device key, with the master's proof.
    pub event: Value,
}

/// `identity.publish` params. A vouching token comes only with event #0 of a new log: the store
/// redeems it at the vouching service and admits the log on the note it answers. There is no
/// proof of work.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PublishParams {
    /// Signed events that continue the log's head (or start a log), as JSON.
    pub events: Vec<Value>,
    /// The one-use token the vouching service gave after it checked an email address, bound to
    /// the log's DID.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub vouch_token: Option<String>,
}

/// What an offer is for: `node` is an executor.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "lowercase")]
pub enum OfferKind {
    Device,
    Node,
    Bot,
    /// A key that only proves the person is here; serialised `"sign-in"`.
    #[serde(rename = "sign-in")]
    SignIn,
}

/// An offer. Absent fields are left out: the signature covers the JCS form.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct Offer {
    pub scid: String,
    pub offer_id: String,
    pub kind: OfferKind,
    pub commit: String,
    #[ts(type = "number")]
    pub expires: u64,
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub device_key: Option<String>,
}

/// The log position of the key that signed.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignedBy {
    pub key_id: String,
    #[ts(type = "number")]
    pub kel_seq: u64,
    pub kel_hash: String,
}

/// An offer signed by the identity's current master key (`coasys:offer`).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignedOffer {
    pub offer: Offer,
    pub by: SignedBy,
    pub sig: String,
}

/// A request signed by a key of the identity (`X-Coasys-Request`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignedRequest {
    pub req: RequestBody,
    pub sig: String,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RequestBody {
    pub did: String,
    /// The `did:key` of the store the request is for; another store refuses it.
    pub store: String,
    pub key_id: String,
    #[ts(type = "number")]
    pub kel_seq: u64,
    pub kel_hash: String,
    pub method: String,
    pub path: String,
    pub body_hash: String,
    pub nonce: String,
    #[ts(type = "number")]
    pub expires: u64,
}

/// `identity.openOffer` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct OpenOfferParams {
    pub signed_offer: SignedOffer,
}

/// `identity.openOffer`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct OfferOpened {
    pub offer_id: String,
}

/// `identity.offers` params: a list request signed by the current master key.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct OffersParams {
    pub request: SignedRequest,
    /// Seconds to wait for a change (0–8).
    #[ts(optional)]
    #[serde(default)]
    pub wait: Option<u8>,
}

/// What the holder sees of a claim; the secret is gone.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ClaimView {
    pub device_key: String,
    pub enc_key: String,
    pub can_keep_master: bool,
    #[serde(default)]
    pub hint: Option<String>,
    pub co_sig: String,
    #[ts(type = "number")]
    pub claimed_at: u64,
    /// On the device-string path: opens the scanned string's `commit`. Without it the holder
    /// refuses the claim.
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reveal: Option<String>,
}

/// An offer's state.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(tag = "state", rename_all = "kebab-case")]
pub enum OfferState {
    Open,
    Claimed {
        claim: ClaimView,
    },
    Spent {
        #[ts(type = "number")]
        seq: u64,
    },
    Expired,
    Cancelled,
    Contested,
    Superseded,
}

/// One open or claimed offer of the identity.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct OfferListing {
    pub offer: SignedOffer,
    pub state: OfferState,
}

/// `identity.claimOffer` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ClaimOfferParams {
    /// The offer string (`coasys:offer:1:…`) or the offer link (`https://coasys.id/o#…`).
    pub offer: String,
    /// A name for this device the holder sees on the confirm card (at most 64 characters).
    #[ts(optional)]
    #[serde(default)]
    pub hint: Option<String>,
    /// The claim says this device may keep the master key: only the custody service of an
    /// executor started with `--custody-channel` (the desktop app's) may say so, with `enc`.
    /// Default `false`.
    #[ts(optional)]
    #[serde(default)]
    pub can_keep_master: Option<bool>,
    /// The custody service's own X25519 key (`z6LS…`): the claim carries it as `encKey`, so the
    /// log lists it and a master key is sealed to it, never to a key this executor opens.
    /// Required with `canKeepMaster: true` (`no-custody-enc`), refused without it.
    #[ts(optional)]
    #[serde(default)]
    pub enc: Option<String>,
}

/// An executor's device keys from its one wallet key: the `did:key` it signs with, and the
/// X25519 multikey (`z6LS…`) a sender seals to. `identity.rekey` answers the new ones;
/// `identity.custodyStatus` the current ones.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DeviceKeys {
    pub sign: String,
    pub enc: String,
}

/// `identity.claimOffer`: the claim is made; the holder confirms with the same match code.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ClaimOfferResult {
    pub did: String,
    pub offer_id: String,
    /// "R7K Q2M": the holder shows the same code.
    pub match_code: String,
    pub kind: OfferKind,
    #[ts(type = "number")]
    pub expires: u64,
    /// The claim would make its identity this executor's operator (a desktop app's first run:
    /// `--custody-channel`, no operator record): it binds only after `identity.acceptJoin`.
    /// Until then `identity.joinStatus` answers `awaiting-accept`, even once the offer is spent.
    pub needs_accept: bool,
}

/// `identity.joinStatus` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct JoinStatusParams {
    pub offer_id: String,
}

/// `identity.acceptJoin` params: the offer of the claim to accept.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct AcceptJoinParams {
    pub offer_id: String,
}

/// `identity.acceptJoin`: the claim is accepted; the next `identity.joinStatus` that reads
/// `spent` binds the main agent and records the operator. One claim is accepted at a time:
/// 409 `another-accepted` (the message names its offer) while an accepted claim's offer has
/// not ended at the store, also when the store cannot answer; `identity.cancelJoin` of that
/// claim lifts it. 409 `already-joined` when the main agent speaks for another identity than
/// the accepted claim's, through a held claim of the same read.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct JoinAccepted {
    #[ts(type = "true")]
    pub accepted: bool,
}

/// `identity.cancelJoin` params: the offer of the claim to cancel.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct CancelJoinParams {
    pub offer_id: String,
}

/// `identity.cancelJoin`: the claim never binds, even if the holder confirms it later.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct JoinCancelled {
    #[ts(type = "true")]
    pub cancelled: bool,
}

/// `identity.joinStatus`: the claim's state for this executor's key. The store's offer
/// states (`open`, `claimed`, `spent`, `expired`, `cancelled`, `contested`, `superseded`),
/// and two of this executor's: `awaiting-accept` while a claim that needs accept
/// (`ClaimOfferResult.needsAccept`) is claimed or spent and not yet accepted (nothing is
/// bound), and `cancelled` once `identity.cancelJoin` cancelled the claim (it never binds).
/// On `spent` the log lists the key and the agent speaks for `did`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct JoinStatus {
    pub state: String,
    pub did: Option<String>,
    pub key_id: Option<String>,
    #[ts(type = "number | null")]
    pub seq: Option<u64>,
}

/// One device key of the identity, from its log. Names, places and the master-key holders
/// are in the private record, which only an app opens (the executor never does): the app
/// joins its entries to these by `keyId`.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DeviceView {
    pub key_id: String,
    pub sign: String,
    /// The key carries the bot mark.
    pub bot: bool,
    #[ts(type = "number")]
    pub added_seq: u64,
    #[ts(type = "number | null")]
    pub revoked_seq: Option<u64>,
    #[ts(type = "number | null")]
    pub unlinked_seq: Option<u64>,
    /// The key is this agent's device key.
    pub this_device: bool,
}

/// `identity.vrcOffer`: what a person shows as a QR code so another person can propose a
/// relationship credential (VRC). `nonce` is single use and ties the credential to this
/// exchange; `kelHash` is the head of this device's log that the credential names; the
/// proposal is sealed to `enc`. The executor keeps the offer until `expires` (seconds).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcOffer {
    pub did: String,
    pub key_id: String,
    pub enc: String,
    pub nonce: String,
    pub kel_hash: String,
    #[ts(type = "number")]
    pub expires: u64,
}

/// `identity.vrcPropose`: the offer another person showed, and the context the credential
/// states (what the relationship is, 1 to 128 bytes).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcProposeParams {
    pub offer: VrcOffer,
    pub context: String,
}

/// A sealed relationship message (`identity.vrcPropose` answers it): it travels out of band, as
/// a QR code or an NFC tap, and opens only with the key of the device it is for.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcSealed {
    pub sealed: String,
}

/// One end's signature on a VRC.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcSignature {
    pub key_id: String,
    /// The head of the signer's log that the signature names.
    pub kel_hash: String,
    pub sig: String,
}

/// A relationship credential: two people, each by a device key of their identity, signed the
/// same terms. `a` is the lower of the two DIDs.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct Vrc {
    pub id: String,
    pub a: String,
    pub b: String,
    pub context: String,
    #[ts(type = "number")]
    pub issued_ms: u64,
    pub nonce: String,
    pub sig_a: VrcSignature,
    pub sig_b: VrcSignature,
}

/// `identity.vrcReceive`: a sealed relationship message.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcReceiveParams {
    pub sealed: String,
}

/// `identity.vrcReceive`: the credential the message makes, and, for a proposal, the sealed
/// `VrcAccept` that the proposer opens with `identity.vrcReceive` to get the same credential.
/// The executor keeps none: the app writes it to the private record.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcReceived {
    pub vrc: Vrc,
    pub reply: Option<String>,
}

/// `identity.vrcCheck`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcCheckParams {
    pub vrc: Vrc,
}

/// The verdict of `identity.vrcCheck`. `code` names the refusal (`bad-signature`,
/// `key-revoked`, `key-revoked-since`, `log-unavailable`, ...) and `end` the end (`a` or `b`)
/// it concerns, when it concerns one.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct VrcVerdict {
    pub valid: bool,
    pub code: Option<String>,
    pub end: Option<String>,
    pub message: Option<String>,
}

/// What this person lets discovery do in one context (`identity.discoverySetConsent`): with
/// `relay`, contacts asking "who in this context do you know?" are passed on to this person's
/// contacts of that context; with `introduce`, this person lets a contact's contact be
/// introduced to them. Both are off until the person turns them on.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryConsent {
    pub context: String,
    pub relay: bool,
    pub introduce: bool,
}

/// `identity.discoveryAsk`: the context to ask about, and how many hops the ask may pass (1 asks
/// the contacts' contacts; at most 3).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryAskParams {
    pub context: String,
    pub hops: u8,
    /// The caller's own credentials, as the app reads them from the identity's private record.
    /// The executor keeps none; it picks the contacts of `context` from these and checks each
    /// one it uses.
    pub vrcs: Vec<Vrc>,
}

/// A sealed discovery message and the identity whose executor it goes to. The executor does not
/// send it: the app carries it, as it carries a relationship message.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoverySealed {
    pub to: String,
    pub sealed: String,
}

/// `identity.discoveryAsk`: the ask this executor opened (`nonce`, until `expires`, in seconds)
/// and one sealed message for each contact of the context it can reach.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryAsked {
    pub nonce: String,
    #[ts(type = "number")]
    pub expires: u64,
    pub asks: Vec<DiscoverySealed>,
}

/// `identity.discoveryReceive`: a sealed discovery message.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryReceiveParams {
    pub sealed: String,
    /// The caller's own credentials, as for `identity.discoveryAsk`.
    pub vrcs: Vec<Vrc>,
}

/// One introduction the asker opened: `offer` is the other person's open relationship offer, to
/// pass to `identity.vrcPropose`; `via` is the contact of the asker that passed it on.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryIntro {
    pub nonce: String,
    pub via: String,
    pub context: String,
    pub offer: VrcOffer,
}

/// `identity.discoveryReceive`: what to send on (`out`) and what the asker opened (`intros`).
/// A hop that refuses, or that holds no credential with the sender, answers with neither.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryReceived {
    pub out: Vec<DiscoverySealed>,
    pub intros: Vec<DiscoveryIntro>,
}

/// An ask of this agent that waits for answers: the only discovery state an executor keeps.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DiscoveryOpenAsk {
    pub nonce: String,
    pub context: String,
    #[ts(type = "number")]
    pub expires: u64,
}

/// `identity.prepareDevice`: this executor's device string (`coasys:device:1:…`), shown as a QR
/// code, and the keys it holds; the executor reads its pre-join inbox until `expires`. `enc` is
/// the string's: the wallet's X25519 key, which opens the pre-join ticket.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PreparedDevice {
    pub sign: String,
    pub enc: String,
    pub device: String,
    #[ts(type = "number")]
    pub expires: u64,
}

/// `identity.prepareDevice` params.
#[derive(Clone, Debug, Default, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PrepareDeviceParams {
    /// The custody service's own X25519 key (custody channel only). With it a ticket's claim
    /// says `canKeepMaster: true` and carries this key; without it the claim says `false` and
    /// carries the wallet's X25519 key.
    #[ts(optional)]
    #[serde(default)]
    pub enc: Option<String>,
}

/// `identity.endPrepared` params: the device string `identity.prepareDevice` answered.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct EndPreparedParams {
    pub device: String,
}

/// `identity.endPrepared`: how a device string's link ended. `ended`: its pre-join read is over
/// and no claim it made binds this executor; `cancelled` names those claims' offers (none when no
/// ticket was taken). The cancel is local: the store may still accept the holder's confirmation.
/// `already-joined`: a claim it made already bound the main agent to `did`, which a cancel does
/// not undo. Every later call answers the same while the executor keeps the device string
/// (`PREPARED_KEPT_S` past its expiry, at most `PREPARED_KEPT` of them); then `not-found`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(tag = "state", rename_all = "kebab-case")]
pub enum PreparedEnded {
    Ended {
        cancelled: Vec<String>,
    },
    #[serde(rename_all = "camelCase")]
    AlreadyJoined {
        offer_id: String,
        did: String,
    },
}

/// An inbox's address: before the device joins `{pre}`, after it `{scid, keyId}`; one that
/// names fields of both is refused.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(untagged, deny_unknown_fields)]
pub enum InboxAddress {
    Pre {
        pre: String,
    },
    #[serde(rename_all = "camelCase")]
    Joined {
        scid: String,
        key_id: String,
    },
}

/// The bound offer a pre-join write is for. It carries no `r`: `r` is the secret the device
/// string shares with the holder that scanned it, and never reaches the store.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct InboxBind {
    pub scid: String,
    pub offer_id: String,
    pub sign: String,
}

/// `identity.inboxPut` params: a sealed message and the master-signed request of the write
/// (with `bind` for a pre-join address).
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct InboxPutParams {
    pub address: InboxAddress,
    pub sealed: String,
    #[serde(default)]
    #[ts(optional)]
    pub bind: Option<InboxBind>,
    /// Seconds the message lives. The store caps it at the message's normal life, which it
    /// also is without `ttl`: pre-join, until the offer expires; joined, 30 days. The executor
    /// adds none, so the sender of a master key sets 86400 (`InboxBody::ttl_s`): the device
    /// refuses an older one, and without `ttl` the store keeps the sealed key for 30 days.
    #[serde(default)]
    #[ts(optional, type = "number")]
    pub ttl: Option<u64>,
    pub request: SignedRequest,
}

/// `identity.inboxPut`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct InboxStored {
    pub id: String,
    #[ts(type = "number")]
    pub expires: u64,
}

/// One message waiting in this executor's joined inbox (`identity.inbox`): its id and times,
/// never its body or its type (the executor opens no joined message).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct InboxEntry {
    pub id: String,
    #[ts(type = "number")]
    pub stored_at: u64,
    #[ts(type = "number")]
    pub expires: u64,
}

/// `identity.inboxSealed`: one joined message of the main agent, as the store keeps it. The
/// custody channel's call: the executor does not open it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SealedInboxMessage {
    pub id: String,
    /// base64url HPKE text, sealed to the enc key the log lists for this device key.
    pub sealed: String,
    /// The address the seal's `info` binds: `{scid, keyId}`.
    pub scid: String,
    pub key_id: String,
    #[ts(type = "number")]
    pub stored_at: u64,
    #[ts(type = "number")]
    pub expires: u64,
}

/// `identity.inboxAck` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct InboxAckParams {
    pub id: String,
}

/// The private details record as the store keeps it: the executor passes it and never
/// opens it. Its writer signs the envelope (`signer`, `sig`), and a recovery key counts only
/// with the current master's attestation (`ad4m_identity_core::record`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SealedRecord {
    #[ts(type = "number")]
    pub version: u64,
    /// Key id, `"recovery"` or `"guardians"` → the record key sealed to that reader.
    pub wrapped: std::collections::BTreeMap<String, String>,
    /// sha2-256 multihash of the record key, base58btc: a reader refuses a wrap that holds
    /// another key.
    pub key_hash: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub recovery_key: Option<String>,
    /// The current master's attestation of `recovery_key`; present exactly when it is.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub recovery_attestation: Option<RecoveryAttestation>,
    /// The public half of the guardians key (`"guardians"` entry of `wrapped`), when set.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub guardians_key: Option<String>,
    /// The current master's attestation of `guardians_key`; present exactly when it is.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub guardians_attestation: Option<RecoveryAttestation>,
    pub nonce: String,
    pub ciphertext: String,
    /// The writer's key id: a device key (`"d3"`) or the current master (`"m0"`).
    pub signer: String,
    /// That key's signature over the envelope, base58btc (`z…`).
    pub sig: String,
}

/// A master key's attestation that a record's `recoveryKey` is the identity's recovery key.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecoveryAttestation {
    /// The master key's id (`"m0"`).
    pub key_id: String,
    /// The master's counter for its attestations: a reader refuses a lower one than it has
    /// seen.
    #[ts(type = "number")]
    pub n: u64,
    /// base58btc (`z…`).
    pub sig: String,
}

/// `identity.record` params: a request signed by a key of the identity, or none for one
/// signed with this agent's device key.
#[derive(Clone, Debug, Default, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecordParams {
    #[serde(default)]
    #[ts(optional)]
    pub request: Option<SignedRequest>,
}

/// `identity.recordPut` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecordPutParams {
    pub record: SealedRecord,
    #[serde(default)]
    #[ts(optional)]
    pub request: Option<SignedRequest>,
}

/// The store's word that it accepted a record write: its head key (`store`, a did:key) over
/// `{scid, version, envelope, seq, kelHash, time, store}` (domain `coasys:record-receipt`).
/// `envelope` is the sha2-256 multihash of the signed envelope (with `sig`), `seq` and
/// `kelHash` the log's head the write was checked against and `time` the store's clock then: a
/// reader checks that its log holds `kelHash` at `seq`, checks the record's writer there, and
/// refuses one revoked with `since` at or before `time`
/// (`ad4m_identity_core::record::open_record`). The executor passes it unchanged.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecordReceipt {
    pub scid: String,
    #[ts(type = "number")]
    pub version: u64,
    /// sha2-256 multihash of the signed envelope, base58btc.
    pub envelope: String,
    #[ts(type = "number")]
    pub seq: u64,
    /// sha2-256 multihash of the log's event at `seq`, base58btc.
    pub kel_hash: String,
    /// The store's clock when it accepted the write, in seconds: a reader refuses a writer
    /// revoked with a `since` at or before it.
    #[ts(type = "number")]
    pub time: u64,
    /// did:key of the store.
    pub store: String,
    /// The store's signature, base58btc (`z…`).
    pub sig: String,
}

/// `identity.record`: the sealed record with the store's receipt for it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct StoredRecord {
    pub record: SealedRecord,
    pub receipt: RecordReceipt,
}

/// `identity.recordPut`: the version written, the signature of the stored envelope and the
/// store's receipt for it. With `sig` the writer of an envelope the executor signed has the
/// stored envelope, so it can check the receipt against it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecordStored {
    #[ts(type = "number")]
    pub version: u64,
    /// The signed envelope's `sig`: the device key's for an envelope sent with none, else
    /// the one sent.
    pub sig: String,
    pub receipt: RecordReceipt,
}

/// `identity.signHolderFact` params: the index of the master key this device keeps and the
/// vault that keeps it (without both the device keeps none), and the fact's counter.
#[derive(Clone, Debug, Default, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignHolderFactParams {
    #[serde(default)]
    #[ts(optional)]
    pub master_index: Option<u32>,
    /// The vault id (base58btc of 16 bytes); goes with `masterIndex`.
    #[serde(default)]
    #[ts(optional)]
    pub vault: Option<String>,
    /// Higher than the `n` of every earlier fact of this device: a reader refuses a lower one
    /// than it has seen. The caller, which reads the record, picks it.
    #[ts(type = "number")]
    pub n: u64,
}

/// `identity.signHolderFact`: this device's word on whether it keeps the master key, for its
/// entry of the private record (`ad4m_identity_core::record::HolderFact`, domain
/// `coasys:holder-fact`). Signed for the custody channel only, by the device key alone: a fact
/// that names a master counts in the record once the app that keeps that master adds
/// `masterSig`, its signature over the same bytes (the executor has no master key).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct HolderFact {
    pub scid: String,
    /// This device's key id in the log (`d3`).
    pub key_id: String,
    pub holds_master: bool,
    /// The index of the master key kept; absent when `holdsMaster` is false.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub master_index: Option<u32>,
    /// The id of the vault that keeps that key; absent when `holdsMaster` is false.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub vault: Option<String>,
    /// The counter of this device's facts, as the caller passed it.
    #[ts(type = "number")]
    pub n: u64,
    /// The device key's signature, base58btc (`z…`).
    pub sig: String,
}

/// `identity.unwrapRecordKey` params: this executor's entry of a record's `wrapped`.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct UnwrapRecordKeyParams {
    pub wrapped: String,
}

/// `identity.unwrapRecordKey`: the record key of one version of the private record, for the
/// app on this machine that opens the record. Wiped when dropped; `Debug` without the key.
#[derive(PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RecordKey {
    /// 32 bytes, base58btc.
    pub key: String,
}

impl Drop for RecordKey {
    fn drop(&mut self) {
        zeroize::Zeroize::zeroize(&mut self.key);
    }
}

impl std::fmt::Debug for RecordKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("RecordKey").finish_non_exhaustive()
    }
}

/// What a device asks in the request box.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(tag = "kind", rename_all = "kebab-case")]
pub enum DeviceRequestBody {
    /// A device whose master key no longer counts asks for the current one.
    SendMaster {},
    /// An app without the master key asks one with it to sign a revocation.
    #[serde(rename_all = "camelCase")]
    ConfirmRevoke { key_ids: Vec<String>, rotate: bool },
}

/// `identity.postRequest` params. `expires` defaults to the longest a request lives. Only a
/// device key posts (the store refuses a master key), so the agent's device key signs it.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct PostRequestParams {
    pub body: DeviceRequestBody,
    #[serde(default)]
    #[ts(optional, type = "number")]
    pub expires: Option<u64>,
}

/// `identity.postRequest`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RequestPosted {
    pub id: String,
}

/// `identity.requests` params.
#[derive(Clone, Debug, Default, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RequestsParams {
    /// Unix seconds: only requests made since then.
    #[serde(default)]
    #[ts(optional, type = "number")]
    pub since: Option<u64>,
    #[serde(default)]
    #[ts(optional)]
    pub request: Option<SignedRequest>,
}

/// One request of the box; `signed` is the poster's own signed request, so a reader checks
/// the poster without trusting the store.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DeviceRequest {
    pub id: String,
    pub body: DeviceRequestBody,
    /// The posting device key's id.
    pub by: String,
    #[ts(type = "number")]
    pub created: u64,
    #[ts(type = "number")]
    pub expires: u64,
    pub signed: SignedRequest,
}

/// `identity.deleteRequest` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DeleteRequestParams {
    pub id: String,
    #[serde(default)]
    #[ts(optional)]
    pub request: Option<SignedRequest>,
}

/// `link-ticket`: a holder sent this executor an offer bound to its key (`identity.prepareDevice`)
/// and the executor claimed it; the device shows the identity and the claim's match code,
/// which the holder shows too.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct LinkTicketEvent {
    /// The device string (`identity.prepareDevice`) whose pre-join inbox held the ticket.
    pub device: String,
    pub did: String,
    pub offer_id: String,
    pub match_code: String,
    /// The claim binds only after `identity.acceptJoin` (as `ClaimOfferResult.needsAccept`).
    pub needs_accept: bool,
}

/// `inbox-message`: a message waits in this executor's joined inbox; the custody service reads
/// it with `identity.inboxSealed` and opens it itself.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct InboxMessageEvent {
    pub id: String,
}

/// `identity-fork`: the cache found two different valid events at one seq of a log. It kept its
/// history and appended nothing. A store that answers a shorter log raises none.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct IdentityForkEvent {
    pub did: String,
    #[ts(type = "number")]
    pub seq: u64,
    pub ours: String,
    pub theirs: String,
}

/// `agent.get`: the agent's profile, and the identity its device key speaks for (`did`
/// stays the device `did:key`).
#[derive(Clone, Debug, Serialize, Deserialize, TS)]
pub struct AgentWithIdentity {
    #[serde(flatten)]
    #[ts(flatten)]
    pub agent: Agent,
    /// The `did:scid` this agent speaks for, or `null`.
    pub identity: Option<String>,
}

/// `identity.resolve` params.
#[derive(Clone, Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct ResolveParams {
    /// A `did:scid:coasys:1:<scid>` DID URL (`?src=`, `?versionId=`, `#d1`), or a bare device
    /// `did:key:z6Mk…`.
    pub did_url: String,
    /// Read the log from its sources even when the cache holds it.
    #[ts(optional)]
    #[serde(default)]
    pub fresh: Option<bool>,
    /// The representation asked for; only `application/did+ld+json` (the default).
    #[ts(optional)]
    #[serde(default)]
    pub accept: Option<String>,
}

/// `identity.resolve`: a W3C DID Core resolution result. `didDocument` is the JSON-LD the
/// identity core writes (`ad4m_identity_core::did_document`); with a fragment (`#d1`) it is
/// `null` and `verificationMethod` holds that one method, its `id` made absolute
/// (`<did>#d1`). On an error both are `null` and `didResolutionMetadata.error` names it.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DidResolutionResult {
    #[ts(as = "Option<DidDocument>")]
    pub did_document: Option<Value>,
    pub did_document_metadata: DidDocumentMetadata,
    pub did_resolution_metadata: DidResolutionMetadata,
    #[ts(as = "Option<DidVerificationMethod>", optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub verification_method: Option<Value>,
}

/// DID document metadata: seqs as decimal strings (DID Core makes them strings). Empty on an
/// error.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DidDocumentMetadata {
    /// The seq whose state the document shows.
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub version_id: Option<String>,
    /// The seq after it, when the log holds one.
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub next_version_id: Option<String>,
    /// The log has ended (whatever the version).
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub deactivated: Option<bool>,
}

/// DID resolution metadata, with the executor's `coasys:` members.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct DidResolutionMetadata {
    /// `application/did+ld+json` on success.
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub content_type: Option<String>,
    /// The DID Core error: `invalidDid`, `invalidDidUrl`, `methodNotSupported`, `notFound`,
    /// `representationNotSupported`, `internalError`.
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    /// Why, in words, with an error.
    #[ts(optional)]
    #[serde(
        rename = "coasys:message",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub message: Option<String>,
    /// The host that answered the log (`host[:port][/path]`), or `cache`.
    #[ts(optional)]
    #[serde(
        rename = "coasys:source",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub source: Option<String>,
    /// The log's head is one the cache accepted signed by a key of `identity.storeKeys`.
    #[ts(optional)]
    #[serde(
        rename = "coasys:headTrusted",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub head_trusted: Option<bool>,
    /// The first fork the cache recorded for the log; the document is from the log it held
    /// first.
    #[ts(optional)]
    #[serde(
        rename = "coasys:fork",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub fork: Option<ForkRecord>,
    /// For a `did:key`: the key's id in its person's log (`d2`).
    #[ts(optional)]
    #[serde(
        rename = "coasys:keyId",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub key_id: Option<String>,
    /// For a `did:key`: the key is valid at the head (a revoked key still resolves to its
    /// person, with `false`).
    #[ts(optional)]
    #[serde(
        rename = "coasys:keyValid",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub key_valid: Option<bool>,
    /// For a `did:key`: the key index named an identity whose log does not list the key.
    #[ts(optional)]
    #[serde(
        rename = "coasys:keyIndexMismatch",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub key_index_mismatch: Option<bool>,
    /// Sources the resolver did not use, with why (refused address, unsupported scheme, a
    /// failed fetch).
    #[serde(
        rename = "coasys:skipped",
        default,
        skip_serializing_if = "Vec::is_empty"
    )]
    #[ts(as = "Option<Vec<SkippedSource>>", optional)]
    pub skipped: Vec<SkippedSource>,
}

/// A source of a resolution the resolver did not read from.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SkippedSource {
    pub src: String,
    pub reason: String,
}

/// The JSON-LD of a `did:scid:coasys:1` DID document (the TypeScript contract of
/// `DidResolutionResult.didDocument`; the executor passes on the core's own JSON).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct DidDocument {
    #[serde(rename = "@context")]
    pub context: Vec<String>,
    pub id: String,
    pub controller: String,
    pub verification_method: Vec<DidVerificationMethod>,
    pub authentication: Vec<String>,
    pub assertion_method: Vec<String>,
    pub key_agreement: Vec<String>,
    pub capability_invocation: Vec<String>,
    #[ts(optional)]
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub also_known_as: Option<Vec<String>>,
}

/// A verification method of a [`DidDocument`].
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct DidVerificationMethod {
    /// `#d1` in a document; `<did>#d1` when dereferenced alone.
    pub id: String,
    #[serde(rename = "type")]
    pub type_: String,
    pub controller: String,
    pub public_key_multibase: String,
    /// `true` on the signing key of a bot.
    #[ts(optional)]
    #[serde(
        rename = "coasys:bot",
        default,
        skip_serializing_if = "Option::is_none"
    )]
    pub bot: Option<bool>,
}

// ---------------------------------------------------------------------------------------------
// Key sessions (`user.sessionChallenge`, `user.loginWithKey`, `user.renewSession`, ...)
// ---------------------------------------------------------------------------------------------

/// What a key statement asks for.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "lowercase")]
pub enum KeyPurpose {
    /// A new session.
    Login,
    /// One more hour for the session's grant that `grant` names.
    Renew,
}

/// The app a key statement is signed for.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(tag = "kind", rename_all = "lowercase")]
pub enum SessionClient {
    /// A native app that signed with its own device key (a desktop or phone shell).
    Native,
    /// A web page the person's master key signed in (the coasys.id site holds it). The login answers
    /// a one-time code ([`WebLoginCode`]), never a token. `origin` is the page's origin: the
    /// executor reads no registry, it keeps this origin with the grant (`app_url`), and a
    /// renewal must name the same one.
    Web { origin: String },
}

/// A statement a device key signs to log in to one executor, or to renew a session there. The
/// signed bytes are `signing_bytes("coasys:session", statement)`: JCS of the statement (absent
/// optional fields left out, never `null`), with `"domain": "coasys:session"` added.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct KeyStatement {
    /// `1`.
    pub v: u8,
    pub purpose: KeyPurpose,
    /// The identity the key belongs to: `did:scid:coasys:1:…`.
    pub scid: String,
    /// The signing device key, a multikey (`z6Mk…`).
    pub key: String,
    /// The executor's DID, from `user.sessionChallenge`.
    pub executor: String,
    /// The origin the client dialed, `scheme://host[:port]` (e.g. `https://ad4m.example.org`):
    /// chosen by the client, never taken from the server's answers. The executor accepts the
    /// statement only when this is one of its configured `public_origins`, or, with none
    /// configured, one of its own loopback origins (`http://127.0.0.1:<port>`,
    /// `http://localhost:<port>`, `http://[::1]:<port>`) — and only on a loopback-only
    /// listener, since a network listener without `public_origins` accepts none; so a
    /// server that relays the
    /// statement to another executor gets a refusal. Compared after normalising: `ws`/`wss`
    /// read as `http`/`https`, the host lowercase, a default port left out.
    pub audience: String,
    /// The challenge from `user.sessionChallenge`.
    pub challenge: String,
    pub client: SessionClient,
    /// PKCE for a web login (S256 of the verifier the app's page holds, base64url, 43
    /// characters); a native statement and a renewal carry none.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub code_challenge: Option<String>,
    /// The grant id a `renew` statement renews; a `login` statement carries none.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub grant: Option<String>,
    /// The app a web login is for, signed with the rest: a web login carries it, a native
    /// statement and a renewal carry none.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub app: Option<StatementApp>,
    /// Unix seconds; within 120 s of the executor's clock.
    #[ts(type = "number")]
    pub issued_at: u64,
}

/// What a web login asks for, in the statement the sign-in key signs: the executor grants
/// exactly this, whatever else the call carries.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct StatementApp {
    /// The app's own name for itself, kept with the grant: 1 to 64 of `[A-Za-z0-9-_.]`, not
    /// starting with `.`. Only its shape is checked; no registry lists it.
    pub app_id: String,
    /// The capabilities the grant holds (the main agent's grant may narrow them, never widen).
    pub capabilities: Vec<crate::types::CapabilityInput>,
}

/// A key statement with its signature (multibase base58btc, as a proof value).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignedKeyStatement {
    pub statement: KeyStatement,
    pub sig: String,
}

/// `user.sessionChallenge`: a one-use challenge for a key statement, and the executor's DID.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SessionChallenge {
    /// 32 random bytes, base64url without padding.
    pub challenge: String,
    /// The audience a statement names: the DID of the executor's token signing key.
    pub executor: String,
    /// Unix seconds by the executor's clock; a statement's `issuedAt` may follow it.
    #[ts(type = "number")]
    pub expires_at: u64,
}

/// `user.loginWithKey` params.
#[derive(Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct LoginWithKeyParams {
    pub proof: SignedKeyStatement,
    /// The app the session is for: its name and the capabilities it asks for. The operator
    /// role holds every capability whatever it asks. For a web statement the capabilities
    /// and the app id are the signed statement's (`app`); this one carries the name,
    /// description and icon only, and no capabilities.
    pub app: crate::types::AuthInfoInput,
}

/// `user.loginWithKey` for a web statement: the code that `user.redeemCode` turns into the
/// session, with the verifier of the statement's `codeChallenge`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct WebLoginCode {
    /// 32 random bytes, base64url without padding; good for one redeem.
    pub code: String,
    /// Unix seconds: 60 s after the login.
    #[ts(type = "number")]
    pub expires_at: u64,
}

/// What `user.loginWithKey` answers: a session for a native statement, a code for a web one.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(untagged)]
pub enum LoginWithKeyResult {
    Session(KeySessionResult),
    Code(WebLoginCode),
}

/// `user.redeemCode` params.
#[derive(Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RedeemCodeParams {
    pub code: String,
    /// The PKCE verifier whose S256 is the login's `codeChallenge`.
    pub code_verifier: String,
}

/// The role of a session.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "lowercase")]
pub enum SessionRole {
    /// The operator: the admin credential, the loopback caller, or a key login of the operator
    /// record's identity.
    Operator,
    /// A session on a managed agent.
    Tenant,
    /// A grant on the main agent.
    App,
    /// The custody service: the custody credential on a loopback listener.
    Custody,
    Anonymous,
}

/// `user.loginWithKey`: the session a key login opened.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct KeySessionResult {
    pub token: String,
    #[ts(type = "number")]
    pub expires_at: u64,
    pub grant_id: String,
    pub role: SessionRole,
    /// The DID of the agent the session acts as.
    pub did: String,
    /// The identity that logged in.
    pub scid: String,
}

/// `user.renewSession` params: a `renew` statement naming the caller's grant.
#[derive(Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RenewSessionParams {
    pub proof: SignedKeyStatement,
}

/// `user.renewSession`: a token for the same grant (the same id), and its new expiry.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct RenewedSession {
    pub token: String,
    #[ts(type = "number")]
    pub expires_at: u64,
}

/// `user.currentSession`: the caller's own session.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SessionInfo {
    pub role: SessionRole,
    /// The DID of the agent the session acts as.
    pub did: Option<String>,
    /// The identity of a key login.
    pub scid: Option<String>,
    /// The key id of a key login's device key in its log.
    pub key_id: Option<String>,
    pub grant_id: Option<String>,
    #[ts(type = "number | null")]
    pub expires_at: Option<u64>,
    /// `credential`, `loopback`, `key` or `custody`, for the operator.
    pub operator_source: Option<String>,
}

/// `user.endAllSessions` params.
#[derive(Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct EndAllSessionsParams {
    /// Keep the caller's own grant.
    pub keep_current: bool,
    /// End only grants made before this (Unix seconds).
    #[serde(default)]
    #[ts(optional, type = "number")]
    pub before: Option<u64>,
}

/// `user.endAllSessions`: how many active grants ended.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct EndedSessions {
    pub ended: u32,
}

/// A key statement for the executor's own device key to sign: `scid` and `key` are the main
/// agent's identity and device key, which the executor fills in.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct UnsignedKeyStatement {
    pub v: u8,
    pub purpose: KeyPurpose,
    pub executor: String,
    /// The origin the client dialed (see [`KeyStatement::audience`]), signed as given.
    pub audience: String,
    pub challenge: String,
    pub client: SessionClient,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub code_challenge: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub grant: Option<String>,
    #[ts(type = "number")]
    pub issued_at: u64,
}

/// `agent.signSessionStatement` params.
#[derive(Debug, Deserialize, Serialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SignSessionStatementParams {
    pub statement: UnsignedKeyStatement,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The mirrors read and write the agent language's JSON unchanged.
    #[test]
    fn the_mirrors_round_trip_the_ldk_wire_types() {
        let offer = ad4m_ldk::identity::SignedOffer {
            offer: ad4m_ldk::identity::Offer {
                scid: "QmScid".into(),
                offer_id: "offer".into(),
                kind: ad4m_ldk::identity::OfferKind::Node,
                commit: "QmCommit".into(),
                expires: 1_700_000_300,
                device_key: None,
            },
            by: ad4m_ldk::identity::SignedBy {
                key_id: "m0".into(),
                kel_seq: 0,
                kel_hash: "QmHash".into(),
            },
            sig: "zSig".into(),
        };
        let mirror: SignedOffer = convert(&offer).unwrap();
        assert_eq!(
            serde_json::to_value(&mirror).unwrap(),
            serde_json::to_value(&offer).unwrap()
        );
        // Absent optional fields stay absent: the offer's signature covers its JCS form.
        assert!(serde_json::to_value(&mirror).unwrap()["offer"]
            .get("deviceKey")
            .is_none());
        let back: ad4m_ldk::identity::SignedOffer = convert(&mirror).unwrap();
        assert_eq!(back, offer);

        // Every field of a claim reaches the holder through this executor.
        let claimed = ad4m_ldk::identity::OfferState::Claimed {
            claim: ad4m_ldk::identity::ClaimView {
                device_key: "z6Mk".into(),
                enc_key: "z6LS".into(),
                can_keep_master: true,
                hint: Some("Pixel 8".into()),
                co_sig: "z".into(),
                claimed_at: 3,
                reveal: Some("zReveal".into()),
            },
        };
        let mirror: OfferState = convert(&claimed).unwrap();
        let back: ad4m_ldk::identity::OfferState = convert(&mirror).unwrap();
        assert_eq!(back, claimed);
        // An identity's sign-in offer is listed too: an unknown kind fails the whole list.
        let sign_in: OfferKind = convert(&ad4m_ldk::identity::OfferKind::SignIn).unwrap();
        assert_eq!(serde_json::to_value(sign_in).unwrap(), "sign-in");
    }
}
