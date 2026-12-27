//! The store client through the executor (`ViaExecutor`): every log read, append
//! and offer goes through the executor's `identity.*` calls, so the executor checks what it
//! passes and keeps its cache current. The transport is [`ExecutorRpc`]: the desktop custody
//! service calls its executor over the shell's loopback channel with the custody credential
//! (which the custody service writes as the first line of its executor's stdin at start; the
//! admin credential never opens the custody channel);
//! `ad4m-client`'s WebSocket client serves it natively (feature `ws`).

use ad4m_identity_core::inbox::InboxAddress;
use ad4m_identity_core::record::{
    HolderFact, RecordReceipt, SealedRecord, VaultId, RECORD_KEY_LEN,
};
use ad4m_identity_core::vrc::Vrc;
use ad4m_identity_core::Event;
use ad4m_ldk::identity::{
    DeviceRequest, DeviceRequestBody, InboxStored, InboxWrite, OfferListing, OfferOpened,
    SignedHead, SignedOffer, SignedRequest,
};
use zeroize::Zeroize;

use crate::secret::Secret;
use async_trait::async_trait;
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};

/// An RPC refusal or failure: the executor's status code and message.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
#[error("{code}: {message}")]
pub struct RpcError {
    pub code: u16,
    pub message: String,
}

/// One executor RPC call: `method` with `params`, answering the result JSON.
#[async_trait(?Send)]
pub trait ExecutorRpc {
    async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError>;

    /// The calls on this transport whose answer is a secret key. Required, so a transport
    /// that wraps another says where they go.
    fn keys(&self) -> &dyn KeyCalls;
}

/// The calls that answer a secret key. They answer it typed, in a [`Secret`] that wipes it,
/// and a key the app's own enc key opens is never a `String` in a JSON value, which nothing
/// wipes. The one key that does cross as JSON is the record key the executor's wallet opens
/// (the default [`KeyCalls::unwrap_record_key`]): it is decoded and that string is wiped.
/// The defaults are those of a plain executor connection.
#[async_trait(?Send)]
pub trait KeyCalls: ExecutorRpc {
    /// The oldest current master key sealed to this device; `None` when none waits. No
    /// executor answers it: [`crate::WithEncKey`] and the phone's `ViaStore` do.
    async fn take_master(&self) -> Result<Option<TakenMaster>, RpcError> {
        Err(RpcError {
            code: 404,
            message:
                "not-found: an executor takes no master key; the adapter with the enc key does"
                    .into(),
        })
    }

    /// The record key that `wrapped` seals to this device's enc key. The default is the
    /// executor's `identity.unwrapRecordKey`, which answers it as JSON over its transport;
    /// the string of the parsed answer is decoded and wiped, the transport's buffers are not.
    async fn unwrap_record_key(
        &self,
        wrapped: &str,
    ) -> Result<Secret<[u8; RECORD_KEY_LEN]>, RpcError> {
        const METHOD: &str = "identity.unwrapRecordKey";
        let mut value = self.call(METHOD, json!({ "wrapped": wrapped })).await?;
        take_secret(&mut value, METHOD, "key")
    }
}

/// `identity.status`.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityStatus {
    pub did: Option<String>,
    pub device_key: String,
    pub device_enc: String,
    pub key_id: Option<String>,
    pub revoked: Option<u64>,
    pub unlinked: Option<u64>,
    pub head: Option<SignedHead>,
    pub fork: Option<ForkRecord>,
    /// Set while the executor's configured store answers the log behind its cache.
    #[serde(default)]
    pub store_behind: Option<StoreBehind>,
    /// Set while the store's log holds an event of a later format than this build reads.
    #[serde(default)]
    pub newer_format: Option<NewerFormat>,
    /// The identity store the executor uses (its config's, else its universe seed's) and whether
    /// it trusts a key for it; `None` without a store.
    pub store: Option<StoreInfo>,
    /// The identity's events that wait in the store (a `guard`, a `recover`) or ended there.
    #[serde(default)]
    pub pending: Vec<PendingChange>,
}

/// An event that waits in the identity store before it joins the log (`identity.pending`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PendingChange {
    /// The hash of the event.
    pub id: String,
    /// `guard` or `recover`.
    pub kind: String,
    /// When the store appends the event, in unix milliseconds on the store's clock.
    pub due_at_ms: u64,
    /// `pending`, `appended`, `cancelled` or `failed`.
    pub state: String,
    /// Why a `failed` event failed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<String>,
}

/// What a guardian is asked to approve (`identity.approveRecovery`): the `recover` of `owner`
/// that extends the log at `prev`, to `new_master` with the commitment `next`. The guardian's
/// executor adds its own DID and head. `nonce` is the in-person nonce the recovering device
/// showed; `vrc` is the guardian's copy of its credential with the owner, which the guardian's
/// app read from the guardian's private record (the executor keeps none).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ApprovalRequest {
    pub owner: String,
    pub prev: String,
    pub new_master: String,
    pub next: String,
    pub nonce: String,
    pub vrc: Vrc,
}

/// The executor's identity store (`identity.status.store`): its base URL, and whether the
/// executor trusts a key for it. Untrusted, the executor accepts no head from it, so no
/// `did:scid` record verifies and `identity.publish` / `identity.claimOffer` refuse
/// `no-store-keys`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct StoreInfo {
    pub url: String,
    pub trusted: bool,
    /// The store's interface number; `None` when it did not answer.
    #[serde(default)]
    pub protocol: Option<u32>,
    /// The store serves an older interface than the executor needs.
    #[serde(default)]
    pub outdated: bool,
}

/// The executor's configured store answering a log behind its cache, since `since` (unix
/// seconds); `seq` is the store's head at its last answer, `None` when it answered no log.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct StoreBehind {
    pub since: u64,
    pub seq: Option<u64>,
}

/// The first event of a format this build cannot read (`identity.status.newerFormat`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct NewerFormat {
    pub seq: u64,
    pub format: String,
}

/// A fork the executor's cache recorded.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ForkRecord {
    pub seq: u64,
    pub ours: String,
    pub theirs: String,
}

/// `identity.keyOwner`: the identity a key belongs to, by the store's key index.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct KeyOwner {
    pub did: String,
    /// `m0` for master #0, `d3` for a device key.
    pub key_id: String,
    pub added: u64,
    pub revoked: Option<u64>,
}

/// `identity.claimOffer`: the claim is made; the holder shows the same match code.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct OfferClaimed {
    pub did: String,
    pub offer_id: String,
    pub match_code: String,
    pub expires: u64,
    /// A desktop executor's first claim, and every claim of a phone (`ViaStore`), is held
    /// until the person on that device accepts it ([`ViaExecutor::accept_join`]); until then
    /// the `add` binds nothing.
    #[serde(default)]
    pub needs_accept: bool,
}

/// `identity.log`.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityLog {
    pub did: String,
    pub events: Vec<Value>,
    pub head: Option<SignedHead>,
    pub fork: Option<ForkRecord>,
}

/// `identity.record`'s answer: the stored record with the store's receipt for it, which the
/// reader checks before it trusts any field (`crate::record`).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct StoredRecord {
    pub record: SealedRecord,
    pub receipt: RecordReceipt,
}

/// `identity.recordPut`: the version written, the stored envelope's `sig` (the executor signs
/// an envelope sent with none) and the store's receipt for it.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RecordStored {
    pub version: u64,
    pub sig: String,
    pub receipt: RecordReceipt,
}

/// A master key sealed to this device's enc key, opened by [`crate::WithEncKey`] (or the
/// phone's `ViaStore`) with that key, never by the executor. The secret is wiped when this
/// drops.
pub struct TakenMaster {
    /// Acknowledge it (`identity.inboxAck`) once the vault keeps the key and the record says this
    /// device holds it.
    pub message_id: String,
    pub did: String,
    pub index: u32,
    pub secret: Secret<[u8; 32]>,
}

impl std::fmt::Debug for TakenMaster {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("TakenMaster")
            .field("message_id", &self.message_id)
            .field("did", &self.did)
            .field("index", &self.index)
            .finish_non_exhaustive()
    }
}

/// 32 bytes of base58btc in `value[field]`, taken out of the JSON and wiped there.
fn take_secret(value: &mut Value, method: &str, field: &str) -> Result<Secret<[u8; 32]>, RpcError> {
    let bad = || RpcError {
        code: 502,
        message: format!("{method} answered no 32-byte {field}"),
    };
    let Value::String(mut text) = value.get_mut(field).map(Value::take).unwrap_or_default() else {
        return Err(bad());
    };
    let decoded = bs58::decode(&text).into_vec();
    text.zeroize();
    let mut bytes = decoded.map_err(|_| bad())?;
    let secret = <[u8; 32]>::try_from(bytes.as_slice()).map(Secret::new);
    bytes.zeroize();
    secret.map_err(|_| bad())
}

/// An inbox address as the executor's calls name it: `{pre}` or `{scid, keyId}`.
fn address_json(address: &InboxAddress) -> Value {
    match address {
        InboxAddress::Pre(pre) => json!({ "pre": pre }),
        InboxAddress::Joined { scid, key_id } => json!({ "scid": scid, "keyId": key_id }),
    }
}

/// `identity.vrcOffer`: what a person shows as a QR code so another can propose a credential.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct VrcOffer {
    pub did: String,
    pub key_id: String,
    pub enc: String,
    pub nonce: String,
    pub kel_hash: String,
    pub expires: u64,
}

#[derive(Deserialize)]
struct VrcSealed {
    sealed: String,
}

/// `identity.vrcReceive`: the credential the executor stored, and for a proposal the sealed
/// accept to carry back to the proposer.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct VrcReceived {
    pub vrc: Vrc,
    pub reply: Option<String>,
}

/// `identity.vrcCheck`: `code` names a refusal (`key-revoked-since`, `log-unavailable`, ...) and
/// `end` the end (`a` or `b`) it concerns.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct VrcVerdict {
    pub valid: bool,
    pub code: Option<String>,
    pub end: Option<String>,
    pub message: Option<String>,
}

/// The executor's identity calls, typed.
pub struct ViaExecutor<R: ExecutorRpc> {
    rpc: R,
}

fn read<T: DeserializeOwned>(method: &str, value: Value) -> Result<T, RpcError> {
    serde_json::from_value(value).map_err(|e| RpcError {
        code: 502,
        message: format!("{method} answered {e}"),
    })
}

fn json_of<T: Serialize>(value: &T) -> Result<Value, RpcError> {
    serde_json::to_value(value).map_err(|e| RpcError {
        code: 400,
        message: e.to_string(),
    })
}

impl<R: ExecutorRpc> ViaExecutor<R> {
    pub fn new(rpc: R) -> Self {
        ViaExecutor { rpc }
    }

    pub fn rpc(&self) -> &R {
        &self.rpc
    }

    async fn call<T: DeserializeOwned>(&self, method: &str, params: Value) -> Result<T, RpcError> {
        read(method, self.rpc.call(method, params).await?)
    }

    pub async fn status(&self) -> Result<IdentityStatus, RpcError> {
        self.call("identity.status", json!({})).await
    }

    /// The base URL of the identity services of the executor's universe (`runtime.info`'s
    /// `universe.identityServices`); `None` where the universe names none (local).
    pub async fn identity_services(&self) -> Result<Option<String>, RpcError> {
        let info: Value = self.call("runtime.info", json!({})).await?;
        Ok(info
            .pointer("/universe/identityServices")
            .and_then(Value::as_str)
            .map(str::to_string))
    }

    /// The log of `did` through the executor's cache; `fresh` refreshes it first.
    pub async fn log(&self, did: &str, from: u64, fresh: bool) -> Result<IdentityLog, RpcError> {
        self.call(
            "identity.log",
            json!({ "did": did, "from": from, "fresh": fresh }),
        )
        .await
    }

    /// The events of a log, parsed with the identity core.
    pub async fn events(&self, did: &str) -> Result<Vec<Event>, RpcError> {
        let log = self.log(did, 0, true).await?;
        log.events
            .iter()
            .map(Event::from_json)
            .collect::<Result<_, _>>()
            .map_err(|e| RpcError {
                code: 502,
                message: format!("identity.log served an event that does not parse: {e}"),
            })
    }

    /// The identity's pending events, asked of the store with the executor's device key.
    pub async fn pending(&self) -> Result<Vec<PendingChange>, RpcError> {
        self.call("identity.pending", json!({})).await
    }

    /// Puts a `guard` or `recover` event into the store's waiting list. The store checks it
    /// and answers the waiting event.
    pub async fn post_pending(&self, event: &Event) -> Result<PendingChange, RpcError> {
        self.call("identity.postPending", json!({ "event": json_of(event)? }))
            .await
    }

    /// Cancels pending event `id` with the master-signed `request`.
    pub async fn cancel_pending(
        &self,
        id: &str,
        request: &SignedRequest,
    ) -> Result<PendingChange, RpcError> {
        self.call(
            "identity.cancelPending",
            json!({ "id": id, "request": json_of(request)? }),
        )
        .await
    }

    /// The approval of this executor's identity for the `recover` in `request`, signed by the
    /// executor's device key.
    pub async fn approve_recovery(
        &self,
        request: &ApprovalRequest,
    ) -> Result<ad4m_identity_core::Approval, RpcError> {
        self.call("identity.approveRecovery", json_of(request)?)
            .await
    }

    /// Adds the executor's device-key proof to `incept`.
    pub async fn cosign_incept(&self, incept: &Event) -> Result<Event, RpcError> {
        let value: Value = self
            .call(
                "identity.cosignIncept",
                json!({ "event": json_of(incept)? }),
            )
            .await?;
        Event::from_json(&value).map_err(|e| RpcError {
            code: 502,
            message: format!("identity.cosignIncept answered an event that does not parse: {e}"),
        })
    }

    /// Appends signed events through the executor.
    pub async fn publish(&self, events: &[Event]) -> Result<SignedHead, RpcError> {
        self.publish_vouched(events, None).await
    }

    /// [`ViaExecutor::publish`] of event #0 with the vouching token the store redeems to admit
    /// the new log.
    pub async fn publish_vouched(
        &self,
        events: &[Event],
        vouch_token: Option<&str>,
    ) -> Result<SignedHead, RpcError> {
        let mut params = json!({ "events": json_of(&events)? });
        if let Some(token) = vouch_token {
            params["vouchToken"] = json!(token);
        }
        self.call("identity.publish", params).await
    }

    pub async fn open_offer(&self, offer: &SignedOffer) -> Result<OfferOpened, RpcError> {
        self.call(
            "identity.openOffer",
            json!({ "signedOffer": json_of(offer)? }),
        )
        .await
    }

    pub async fn offers(
        &self,
        request: &SignedRequest,
        wait: u8,
    ) -> Result<Vec<OfferListing>, RpcError> {
        self.call(
            "identity.offers",
            json!({ "request": json_of(request)?, "wait": wait }),
        )
        .await
    }

    /// Puts `write` into an inbox with the master-signed `request` of it. The request signs the
    /// body the store reads, so every field of `write` goes along (`bind` names the bound offer
    /// of a pre-join address, `ttl` how long the store keeps the message).
    pub async fn inbox_put(
        &self,
        address: &InboxAddress,
        write: &InboxWrite,
        request: &SignedRequest,
    ) -> Result<InboxStored, RpcError> {
        let mut params = json_of(write)?;
        params["address"] = address_json(address);
        params["request"] = json_of(request)?;
        self.call("identity.inboxPut", params).await
    }

    /// The oldest current master key sealed to this device; `None` when none waits
    /// ([`KeyCalls::take_master`]). Only [`crate::WithEncKey`] and the phone's `ViaStore`
    /// answer it: they open the sealed inbox with the device's enc key. The executor does not.
    pub async fn take_master(&self) -> Result<Option<TakenMaster>, RpcError> {
        self.rpc.keys().take_master().await
    }

    /// The ids of the master-key messages in this device's inbox. Only an adapter with the
    /// device's enc key names a message's kind (`identity.inbox`, each message opened with it):
    /// [`crate::WithEncKey`] and a phone's `ViaStore`. A plain executor's answer names none: no
    /// app takes a master key through it.
    pub async fn waiting_masters(&self) -> Result<Vec<String>, RpcError> {
        let messages: Vec<Value> = self.call("identity.inbox", json!({})).await?;
        Ok(messages
            .iter()
            .filter(|message| message["kind"] == "master")
            .filter_map(|message| message["id"].as_str().map(str::to_string))
            .collect())
    }

    /// Acknowledges message `id` of this device's inbox: the store deletes it.
    pub async fn inbox_ack(&self, id: &str) -> Result<(), RpcError> {
        let _: Value = self.call("identity.inboxAck", json!({ "id": id })).await?;
        Ok(())
    }

    /// The sealed private record of the executor's identity, read with its device key, with
    /// the store's receipt for it; `None` before the first write.
    pub async fn record(&self) -> Result<Option<StoredRecord>, RpcError> {
        self.call("identity.record", json!({})).await
    }

    /// Writes the next version of the record with the executor's device key; answers what
    /// the executor says the store took, unchecked.
    pub async fn record_put(&self, record: &SealedRecord) -> Result<RecordStored, RpcError> {
        self.call("identity.recordPut", json!({ "record": json_of(record)? }))
            .await
    }

    /// The sealed private record of an identity the executor may not speak for, read with the
    /// signed `request` of a `GET /v1/private/{scid}` (the current master key's, on a restore),
    /// with the store's receipt for it; `None` before the first write.
    pub async fn record_with(
        &self,
        request: &SignedRequest,
    ) -> Result<Option<StoredRecord>, RpcError> {
        self.call("identity.record", json!({ "request": json_of(request)? }))
            .await
    }

    /// Writes the next version of a record with the signed `request` of its
    /// `PUT /v1/private/{scid}`; answers what the executor says the store took, unchecked.
    pub async fn record_put_with(
        &self,
        record: &SealedRecord,
        request: &SignedRequest,
    ) -> Result<RecordStored, RpcError> {
        self.call(
            "identity.recordPut",
            json!({ "record": json_of(record)?, "request": json_of(request)? }),
        )
        .await
    }

    /// The identity the signing multikey `key` belongs to, by the store's key index (master
    /// keys included); `None` when it is in no log.
    pub async fn key_owner(&self, key: &str) -> Result<Option<KeyOwner>, RpcError> {
        self.call("identity.keyOwner", json!({ "key": key })).await
    }

    /// `identity.vrcOffer`: an offer for a relationship credential, to show as a QR code.
    pub async fn vrc_offer(&self) -> Result<VrcOffer, RpcError> {
        self.call("identity.vrcOffer", json!({})).await
    }

    /// `identity.vrcPropose`: the sealed proposal for the offer another person showed.
    pub async fn vrc_propose(&self, offer: &VrcOffer, context: &str) -> Result<String, RpcError> {
        let answer: VrcSealed = self
            .call(
                "identity.vrcPropose",
                json!({ "offer": json_of(offer)?, "context": context }),
            )
            .await?;
        Ok(answer.sealed)
    }

    /// `identity.vrcReceive`: opens a sealed relationship message; the executor stores the
    /// credential it carries.
    pub async fn vrc_receive(&self, sealed: &str) -> Result<VrcReceived, RpcError> {
        self.call("identity.vrcReceive", json!({ "sealed": sealed }))
            .await
    }

    /// `identity.vrcCheck`: the executor's verdict on a credential.
    pub async fn vrc_check(&self, vrc: &Vrc) -> Result<VrcVerdict, RpcError> {
        self.call("identity.vrcCheck", json!({ "vrc": json_of(vrc)? }))
            .await
    }

    /// Claims the offer `offer` (its string or link) with this executor's device key, the
    /// operator's call. `can_keep_master` needs an executor with the custody channel.
    pub async fn claim_offer(
        &self,
        offer: &str,
        hint: Option<&str>,
        can_keep_master: bool,
    ) -> Result<OfferClaimed, RpcError> {
        let mut params = json!({ "offer": offer, "canKeepMaster": can_keep_master });
        if let Some(hint) = hint {
            params["hint"] = json!(hint);
        }
        self.call("identity.claimOffer", params).await
    }

    /// Accepts the held claim `offer_id`, the call of the person on the claiming device (a
    /// desktop's first claim, any claim of a phone): the `add` that spends it then binds the
    /// device (a desktop binds its main agent and records the operator).
    pub async fn accept_join(&self, offer_id: &str) -> Result<(), RpcError> {
        let _: Value = self
            .call("identity.acceptJoin", json!({ "offerId": offer_id }))
            .await?;
        Ok(())
    }

    /// Forgets the held claim `offer_id`, so it never binds.
    pub async fn cancel_join(&self, offer_id: &str) -> Result<(), RpcError> {
        let _: Value = self
            .call("identity.cancelJoin", json!({ "offerId": offer_id }))
            .await?;
        Ok(())
    }

    /// The record key that `wrapped` (the executor's entry of a record's `wrapped`) seals to
    /// the enc key the log lists for the executor's device key. Over [`crate::WithEncKey`] the
    /// app opens it with that key.
    pub async fn unwrap_record_key(
        &self,
        wrapped: &str,
    ) -> Result<Secret<[u8; RECORD_KEY_LEN]>, RpcError> {
        self.rpc.keys().unwrap_record_key(wrapped).await
    }

    /// The executor's device key signs its own holder fact for its record entry: it keeps
    /// the master of index `kept.0` in the vault `kept.1`, or none, as its fact number `n`.
    /// The executor takes the identity and the key id from the device,
    /// and signs for the custody service only: `None` when it answers 403 (this caller is not
    /// custody), so the entry carries no fact: a rotation does not send such a device the new
    /// master key by itself, and it counts as no copy.
    pub async fn sign_holder_fact(
        &self,
        kept: Option<(u32, VaultId)>,
        n: u64,
    ) -> Result<Option<HolderFact>, RpcError> {
        match self
            .call(
                "identity.signHolderFact",
                json!({
                    "masterIndex": kept.map(|(index, _)| index),
                    "vault": kept.map(|(_, vault)| vault),
                    "n": n,
                }),
            )
            .await
        {
            Ok(fact) => Ok(Some(fact)),
            Err(RpcError { code: 403, .. }) => Ok(None),
            Err(e) => Err(e),
        }
    }

    /// The request box since `since` (unix seconds), read with the executor's device key.
    pub async fn requests(&self, since: u64) -> Result<Vec<DeviceRequest>, RpcError> {
        self.call("identity.requests", json!({ "since": since }))
            .await
    }

    /// Posts `body` to the request box with the executor's device key; it lives until
    /// `expires` (default: the longest, 7 days). Answers the request's id.
    pub async fn post_request(
        &self,
        body: &DeviceRequestBody,
        expires: Option<u64>,
    ) -> Result<String, RpcError> {
        let mut params = json!({ "body": json_of(body)? });
        if let Some(expires) = expires {
            params["expires"] = json!(expires);
        }
        let posted: Value = self.call("identity.postRequest", params).await?;
        posted["id"].as_str().map(str::to_string).ok_or(RpcError {
            code: 502,
            message: "identity.postRequest answered no id".into(),
        })
    }

    /// Deletes request `id` with the master-signed `request`.
    pub async fn delete_request(&self, id: &str, request: &SignedRequest) -> Result<(), RpcError> {
        let _: Value = self
            .call(
                "identity.deleteRequest",
                json!({ "id": id, "request": json_of(request)? }),
            )
            .await?;
        Ok(())
    }
}

#[cfg(feature = "ws")]
mod ws {
    use super::*;

    /// "RPC error 403: message" (the WebSocket client's error text) as its code and message;
    /// any other failure (a closed socket) is 503.
    pub(crate) fn rpc_error(text: String) -> RpcError {
        let parsed = text.strip_prefix("RPC error ").and_then(|rest| {
            let (code, message) = rest.split_once(": ")?;
            Some(RpcError {
                code: code.parse().ok()?,
                message: message.to_string(),
            })
        });
        parsed.unwrap_or(RpcError {
            code: 503,
            message: text,
        })
    }

    #[async_trait(?Send)]
    impl KeyCalls for ad4m_client::ws_rpc::WsRpcClient {}

    #[async_trait(?Send)]
    impl ExecutorRpc for ad4m_client::ws_rpc::WsRpcClient {
        async fn call(&self, method: &str, params: Value) -> Result<Value, RpcError> {
            ad4m_client::ws_rpc::WsRpcClient::call::<Value>(self, method, params)
                .await
                .map_err(|e| rpc_error(e.to_string()))
        }

        fn keys(&self) -> &dyn KeyCalls {
            self
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        #[test]
        fn the_ws_clients_error_text_gives_the_code() {
            let e = rpc_error("RPC error 403: first-link: no".into());
            assert_eq!((e.code, e.message.as_str()), (403, "first-link: no"));
            assert_eq!(rpc_error("closed".into()).code, 503);
        }

        #[test]
        fn the_ws_clients_newer_format_refusal_is_the_one_named_client_error() {
            let e = rpc_error(
                "RPC error 409: newer-format: event 3 of this identity uses coasys/2; install the latest Coasys on this device"
                    .into(),
            );
            match crate::ClientError::from(e) {
                crate::ClientError::NewerFormat { detail } => {
                    assert!(detail.starts_with("event 3 of this identity uses coasys/2"));
                }
                other => panic!("expected NewerFormat, got {other:?}"),
            }
        }

        /// The executor's error reply goes over a real socket and through the real client
        /// (`WsRpcClient`, then `ExecutorRpc::call`): a `newer-format` refusal arrives as the
        /// one named error, and a store outage on the same call does not.
        #[tokio::test]
        async fn a_newer_format_reply_over_a_real_socket_is_the_named_client_error() {
            use futures_util::{SinkExt, StreamExt};
            use tokio_tungstenite::tungstenite::Message;

            let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
            let port = listener.local_addr().unwrap().port();
            tokio::spawn(async move {
                let (stream, _) = listener.accept().await.unwrap();
                let socket = tokio_tungstenite::accept_async(stream).await.unwrap();
                let (mut write, mut read) = socket.split();
                while let Some(Ok(Message::Text(text))) = read.next().await {
                    let request: Value = serde_json::from_str(&text).unwrap();
                    let (code, message) = match request["type"].as_str() {
                        Some("identity.log") => (
                            409,
                            "newer-format: event 3 of this identity uses coasys/2; install the latest Coasys on this device",
                        ),
                        _ => (503, "unavailable: the store did not answer"),
                    };
                    let reply = json!({ "id": request["id"], "error": { "code": code, "message": message } });
                    write.send(Message::Text(reply.to_string())).await.unwrap();
                }
            });

            let client =
                ad4m_client::ws_rpc::WsRpcClient::connect(&format!("http://127.0.0.1:{port}"), "")
                    .await
                    .unwrap();
            let refused = ExecutorRpc::call(
                &client,
                "identity.log",
                json!({ "did": "d", "fresh": true }),
            )
            .await
            .unwrap_err();
            assert_eq!(refused.code, 409);
            match crate::ClientError::from(refused) {
                crate::ClientError::NewerFormat { detail } => {
                    assert!(
                        detail.starts_with("event 3 of this identity uses coasys/2"),
                        "{detail}"
                    );
                }
                other => panic!("expected NewerFormat, got {other:?}"),
            }

            let outage = ExecutorRpc::call(&client, "identity.unlinkSelf", json!({}))
                .await
                .unwrap_err();
            assert!(
                matches!(crate::ClientError::from(outage), crate::ClientError::Rpc(e) if e.code == 503),
                "an outage is the executor's own refusal"
            );
        }
    }
}
