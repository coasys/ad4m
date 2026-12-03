//! What every flow that writes for the master key needs: the log folded here, the store the
//! executor accepted its head from, the master key's position at the head, and a store request
//! signed by the master key there.

use ad4m_hash_chain::{canonical_json, encode_proof_value, hash_bytes, Head};
use ad4m_identity_core::link::SignedBy;
use ad4m_identity_core::{event_hash, signing_bytes, Event, KelChain, KeyId, Op, REQUEST_DOMAIN};
use ad4m_ldk::identity::{RequestBody, SignedHead, SignedRequest};
use serde::Serialize;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::vault::{MasterSigner, Vault};
use crate::{fold, ClientError, Random};

/// How long a signed store request stays valid (the store takes at most 300 s).
pub(crate) const REQUEST_TTL_S: u64 = 60;

/// `len` random bytes, base58btc.
pub(crate) fn b58_random(random: &dyn Random, len: usize) -> String {
    let mut bytes = vec![0u8; len];
    random.fill(&mut bytes);
    bs58::encode(bytes).into_string()
}

/// The identity's log through the executor, refreshed and folded here.
pub(crate) async fn chain_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<KelChain, ClientError> {
    Ok(log_of(executor, did).await?.1)
}

/// [`chain_of`] with the events it folded, for a check that reads the events themselves (the
/// master-key rule, [`ad4m_identity_core::link::may_keep_master`]).
pub(crate) async fn log_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<(Vec<Event>, KelChain), ClientError> {
    let events = executor.events(did).await?;
    let chain = fold(&events)?;
    if chain.state().did != did {
        return Err(ClientError::Protocol(format!(
            "the executor served the log of {} for {did}",
            chain.state().did
        )));
    }
    Ok((events, chain))
}

/// Whether publishing a new event that ends the keys `ends` stands in for `kept`: every key
/// `kept` ends, the new one ends too.
pub(crate) fn covered(kept: &Event, ends: &[KeyId]) -> bool {
    match &kept.op {
        Op::Revoke { revoke, .. } => revoke.iter().all(|id| ends.contains(id)),
        Op::Unlink { unlink } => ends.contains(unlink),
        _ => false,
    }
}

/// `event`'s place in its log: its seq and the hash the next event names as `prev`.
fn place_of(event: &Event) -> Result<Head, ClientError> {
    let hash = event_hash(event).map_err(|e| ClientError::Protocol(e.to_string()))?;
    Ok(Head {
        seq: event.seq,
        hash,
    })
}

/// Whether `chain` holds the event `named`: that hash at that seq.
fn shows(chain: &KelChain, named: &Head) -> bool {
    chain.hash_at(named.seq) == Some(&named.hash)
}

/// Refused unless `chain` holds the head a use of the master key of `scid` was served with the
/// highest seq ([`Vault::head_used`]), and the event the master signed and no log showed yet
/// ([`Vault::pending_publish`]; not counted when the event the caller is about to publish
/// `replaces` it). A log that ends under one of them is [`ClientError::ServedLog`], a log with
/// another event at its seq [`ClientError::ForkedLog`]: an executor serving an older log, or an
/// older log with an event of its own after it, where a since-revoked device is still valid,
/// gets no master signature and no master key.
pub(crate) fn check_used(
    vault: &dyn Vault,
    scid: &str,
    chain: &KelChain,
    replaces: bool,
) -> Result<(), ClientError> {
    let kept = match vault.pending_publish(scid)?.filter(|_| !replaces) {
        Some(event) => Some(place_of(&event)?),
        None => None,
    };
    let named = [vault.head_used(scid)?, kept];
    let served = chain.head().seq;
    if let Some(used) = named.iter().flatten().map(|n| n.seq).max() {
        if served < used {
            return Err(ClientError::ServedLog { served, used });
        }
    }
    if let Some(other) = named.iter().flatten().find(|n| !shows(chain, n)) {
        return Err(ClientError::ForkedLog { seq: other.seq });
    }
    Ok(())
}

/// [`log_of`] for a use of the master key, so a flow calls it before its unlock, and again for
/// every log it reads under that unlock: checked with [`check_used`], then the served head is
/// noted ([`Vault::mark_head_used`]).
pub(crate) async fn master_log_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
) -> Result<(Vec<Event>, KelChain), ClientError> {
    master_log_ending(executor, vault, did, &[]).await
}

/// [`master_log_of`] for a flow about to end the keys `ends` with a `revoke` or `unlink`.
///
/// A log that ends under the kept event's seq ([`Vault::pending_publish`]) gets that event
/// published again and is read again: the way on after a publish that really failed. The kept
/// event cannot land when the executor refuses that publish for good, or when the log holds
/// another event at its seq (a device's self-`unlink`, or another holder of the master key, was
/// first). Then two cases need no log that shows it. A kept `add` is forgotten: it ends no key,
/// so a log without it holds no key that a log with it revoked. A kept `revoke` whose keys the
/// served log already revokes, or a kept `unlink` whose key it already ends, is forgotten too: its
/// work is done, and the log would refuse it. Any other kept event that ending `ends` stands in
/// for is left to be replaced, so the person can sign it again on the served head (also a `since`
/// the store refused, one before the key's `add`). The mark gives way to neither.
pub(crate) async fn master_log_ending<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    ends: &[KeyId],
) -> Result<(Vec<Event>, KelChain), ClientError> {
    let (mut events, mut chain) = log_of(executor, did).await?;
    let mut replaces = false;
    if let Some(kept) = vault.pending_publish(chain.id())? {
        let mut refused = false;
        if chain.head().seq < kept.seq {
            let sent = executor.publish(std::slice::from_ref(&kept)).await;
            refused = matches!(&sent, Err(e) if (400..500).contains(&e.code) && e.code != 429);
            (events, chain) = log_of(executor, did).await?;
        }
        let place = place_of(&kept)?;
        let taken = chain
            .hash_at(place.seq)
            .is_some_and(|hash| *hash != place.hash);
        if refused || taken {
            // A kept `add` ends no key. A kept `revoke` whose keys the served log already revokes
            // (another holder was first), or a kept `unlink` whose key it already ends, has
            // nothing left to do: the log refuses a second revoke, so it could never land.
            // A key that only unlinked itself still waits for the revoke, which also ends what it
            // signed after `since`.
            let state = chain.state();
            let done = match &kept.op {
                Op::Add { .. } => true,
                Op::Revoke { revoke, .. } => revoke
                    .iter()
                    .all(|id| state.record(id).is_some_and(|r| r.revoked.is_some())),
                Op::Unlink { unlink } => !state.key_valid_at(unlink, chain.head().seq),
                _ => false,
            };
            if done {
                vault.publish_done(chain.id())?;
            } else {
                replaces = covered(&kept, ends);
            }
        }
    }
    check_used(vault, chain.id(), &chain, replaces)?;
    vault.mark_head_used(chain.id(), &chain.head())?;
    if let Some(kept) = vault.pending_publish(chain.id())? {
        if shows(&chain, &place_of(&kept)?) {
            vault.publish_done(chain.id())?;
        }
    }
    Ok((events, chain))
}

/// Publishes `event`, which the master key signed: kept in the vault first
/// ([`Vault::keep_publish`]), so the mark stands whatever the executor answers. Once the
/// executor takes it, the head mark holds it instead.
pub(crate) async fn publish_by_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    event: &Event,
) -> Result<SignedHead, ClientError> {
    let place = place_of(event)?;
    vault.keep_publish(event)?;
    let head = executor.publish(std::slice::from_ref(event)).await?;
    // The event is published: a vault that fails now keeps it, which holds the mark as well.
    if vault.mark_head_used(&event.scid, &place).is_ok() {
        let _ = vault.publish_done(&event.scid);
    }
    Ok(head)
}

/// The `did:key` of the store whose head the executor accepted for `did`: a signed request is
/// for that store only.
pub(crate) async fn store_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<String, ClientError> {
    executor
        .log(did, 0, false)
        .await?
        .head
        .map(|head| head.store)
        .ok_or_else(|| {
            ClientError::Protocol(format!(
                "the executor accepted no head from the identity store for {did}"
            ))
        })
}

/// The scid of `did`, a `did:scid:coasys:1`.
pub(crate) fn scid_of(did: &str) -> Result<String, ClientError> {
    ad4m_identity_core::scid_of(did)
        .map(str::to_string)
        .ok_or_else(|| ClientError::Protocol(format!("{did} is not a did:scid:coasys:1")))
}

/// `signer`'s position at `chain`'s head; refused unless it is the current master key.
pub(crate) fn master_at_head(
    chain: &KelChain,
    signer: &dyn MasterSigner,
) -> Result<SignedBy, ClientError> {
    let master = chain
        .state()
        .current_master()
        .ok_or_else(|| ClientError::Protocol("the identity has ended".into()))?;
    if master.sign != signer.key() {
        return Err(ClientError::Protocol(
            "the vault's master key is not the identity's current master".into(),
        ));
    }
    let head = chain.head();
    Ok(SignedBy {
        key_id: master.id.clone(),
        kel_seq: head.seq,
        kel_hash: head.hash.clone(),
    })
}

/// The bytes a store request's `bodyHash` covers: the canonical JSON of the body.
pub(crate) fn body_bytes<T: Serialize>(body: &T) -> Result<Vec<u8>, ClientError> {
    let value = serde_json::to_value(body).map_err(|e| ClientError::Protocol(e.to_string()))?;
    canonical_json(&value)
        .map(String::into_bytes)
        .map_err(|e| ClientError::Protocol(e.to_string()))
}

/// Where a master key signs from: the identity, the store its requests name, and the master
/// key's position at the head.
pub(crate) struct MasterPosition<'a> {
    pub did: &'a str,
    pub store: &'a str,
    pub by: &'a SignedBy,
}

/// A store request for `method path` with `body` (empty for a read or a deletion), signed by
/// `signer` at `at`, valid from `now` for [`REQUEST_TTL_S`].
pub(crate) fn master_request(
    at: &MasterPosition<'_>,
    signer: &dyn MasterSigner,
    method: &str,
    path: &str,
    body: &[u8],
    random: &dyn Random,
    now: u64,
) -> Result<SignedRequest, ClientError> {
    let req = RequestBody {
        did: at.did.to_string(),
        store: at.store.to_string(),
        key_id: at.by.key_id.clone(),
        kel_seq: at.by.kel_seq,
        kel_hash: at.by.kel_hash.clone(),
        method: method.into(),
        path: path.into(),
        body_hash: hash_bytes(body),
        nonce: b58_random(random, 16),
        expires: now + REQUEST_TTL_S,
    };
    let bytes =
        signing_bytes(REQUEST_DOMAIN, &req).map_err(|e| ClientError::Protocol(e.to_string()))?;
    let sig = encode_proof_value(&signer.sign(&bytes));
    Ok(SignedRequest { req, sig })
}
