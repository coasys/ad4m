//! What every flow that writes for the master key needs: the log folded here, the store the
//! executor accepted its head from, the master key's position at the head, and a store request
//! signed by the master key there.

use ad4m_hash_chain::{canonical_json, encode_proof_value, hash_bytes, Head};
use ad4m_identity_core::link::SignedBy;
use ad4m_identity_core::{event_hash, signing_bytes, Event, KelChain, KeyId, Op, REQUEST_DOMAIN};
use ad4m_ldk::identity::{RequestBody, SignedHead, SignedRequest};
use serde::Serialize;

use crate::executor::{ExecutorRpc, RpcError, ViaExecutor};
use crate::vault::{MasterSigner, Vault, VaultError};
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

/// The keys `kept` ends that `chain` has not ended yet: what a replacement of `kept` still has
/// to end. None are left when there is nothing to do: a kept `add` ends no key, a key already
/// revoked takes no second revoke, and an `unlink` is done once its key is no longer valid. A
/// key that only unlinked itself still waits for a kept `revoke`, which also ends what it
/// signed after `since`. `None` for an event [`publish_by_master`] never keeps.
fn still_to_end<'e>(kept: &'e Event, chain: &KelChain) -> Option<Vec<&'e KeyId>> {
    let state = chain.state();
    match &kept.op {
        Op::Add { .. } => Some(Vec::new()),
        Op::Revoke { revoke, .. } => Some(
            revoke
                .iter()
                .filter(|id| state.record(id).is_none_or(|r| r.revoked.is_none()))
                .collect(),
        ),
        Op::Unlink { unlink } if state.key_valid_at(unlink, chain.head().seq) => Some(vec![unlink]),
        Op::Unlink { .. } => Some(Vec::new()),
        _ => None,
    }
}

/// A vault read or write for a flow that `narrows` trust (a `revoke` or `unlink`) or not.
/// Ending keys is best effort: a broken vault must not stop a stolen device's revoke, so there
/// a failure counts as nothing kept. Every flow that hands out trust gets the error.
fn unless_narrowing<T: Default>(
    result: Result<T, VaultError>,
    narrows: bool,
) -> Result<T, VaultError> {
    match result {
        Err(_) if narrows => Ok(T::default()),
        other => other,
    }
}

/// `event`'s place in its log: its seq and the hash the next event names as `prev`.
pub(crate) fn place_of(event: &Event) -> Result<Head, ClientError> {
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
/// ([`Vault::pending_publish`]; not counted when it is the event `replaces` names, which the
/// caller is about to replace). A log that ends under one of them is [`ClientError::ServedLog`], a log with
/// another event at its seq [`ClientError::ForkedLog`]: an executor serving an older log, or an
/// older log with an event of its own after it, where a since-revoked device is still valid,
/// gets no master signature and no master key.
pub(crate) fn check_used(
    vault: &dyn Vault,
    scid: &str,
    chain: &KelChain,
    replaces: Option<&Head>,
) -> Result<(), ClientError> {
    // Each is read on its own: what one read fails to answer does not hide what the other does.
    let kept = vault.pending_publish(scid);
    let used = vault.head_used(scid);
    let kept_place = match &kept {
        Ok(Some(event)) => Some(place_of(event)?).filter(|place| Some(place) != replaces),
        _ => None,
    };
    let named = [used.as_ref().ok().cloned().flatten(), kept_place];
    let served = chain.head().seq;
    if let Some(used) = named.iter().flatten().map(|n| n.seq).max() {
        if served < used {
            return Err(ClientError::ServedLog { served, used });
        }
    }
    if let Some(other) = named.iter().flatten().find(|n| !shows(chain, n)) {
        return Err(ClientError::ForkedLog { seq: other.seq });
    }
    kept?;
    used?;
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
    let log = master_log_ending(executor, vault, did, &[], Ending::Unlink).await?;
    Ok((log.events, log.chain))
}

/// How far an event ends the trust in a key, the least first. An event replaces a kept one that
/// cannot land only when it ends at least as far: an `unlink` leaves what the key signed before
/// it valid, and a `revoke` without a `since` what it signed up to the `revoke`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) enum Ending {
    Unlink,
    Revoke,
    RevokeSince,
}

impl Ending {
    /// How far the event `op` ends. One that ends no key is the least.
    fn of(op: &Op) -> Self {
        match op {
            Op::Revoke { since: Some(_), .. } => Ending::RevokeSince,
            Op::Revoke { .. } => Ending::Revoke,
            _ => Ending::Unlink,
        }
    }
}

/// A log read for a use of the master key ([`master_log_ending`]).
pub(crate) struct MasterLog {
    pub events: Vec<Event>,
    pub chain: KelChain,
    /// The place of the kept event that cannot land and that the flow may replace: what it hands
    /// to [`publish_by_master`].
    pub replaces: Option<Head>,
}

/// [`master_log_of`] for a flow about to end the keys `ends`, as far as `how`, with a `revoke`
/// or `unlink` (`ends` empty: the flow ends no key).
///
/// With `ends` non-empty the vault is best effort ([`unless_narrowing`]): the log is answered
/// also when the vault cannot be read, raise the mark or forget a kept event. A log that does
/// not hold what the vault does answer is refused on every path ([`check_used`]).
///
/// A log that ends under the kept event's seq ([`Vault::pending_publish`]) gets that event
/// published again and is read again: the way on after a publish that really failed. One whose
/// publish was refused as an event ([`publish_marking_refusal`]) is not sent again. The kept event cannot
/// land when it was refused so, when the executor refuses that publish for good, or when the log
/// holds another event at its seq (a device's self-`unlink`, or another holder of the master key, was
/// first). Then a kept event with no key left to end ([`still_to_end`]) is forgotten: its work
/// is done, and a kept `add` ends no key, so a log without it holds no key that a log with it
/// revoked. A kept event is forgotten only after the log passed [`check_used`] and the mark was
/// raised to its head, also where the log shows the event. Any other is left to be replaced
/// when `ends` holds every key it has left to end and `how` reaches at least as far
/// ([`Ending`]; only that event: one another flow kept meanwhile still counts), so the person
/// can sign it again on the served head (also a `since` the store refused, one before the key's
/// `add`). The mark gives way to neither.
pub(crate) async fn master_log_ending<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    ends: &[KeyId],
    how: Ending,
) -> Result<MasterLog, ClientError> {
    let (mut events, mut chain) = log_of(executor, did).await?;
    let narrows = !ends.is_empty();
    let mut replaces = None;
    // The kept event with nothing left to do, if any.
    let mut done = None;
    if let Some(kept) = unless_narrowing(vault.pending_publish(chain.id()), narrows)? {
        let mut refused = false;
        let place = place_of(&kept)?;
        if chain.head().seq < kept.seq {
            // `None`: a revoke or unlink whose vault does not answer. The event is then
            // neither sent, as it may be a refused one, nor counted as refused.
            let flag =
                unless_narrowing(vault.publish_refused(chain.id(), &place).map(Some), narrows)?;
            refused = flag == Some(true);
            if flag == Some(false) {
                let sent = publish_marking_refusal(executor, vault, &kept, &place).await;
                refused = matches!(&sent, Err(e) if (400..500).contains(&e.code) && e.code != 429);
                (events, chain) = log_of(executor, did).await?;
            }
        }
        let taken = chain
            .hash_at(place.seq)
            .is_some_and(|hash| *hash != place.hash);
        if refused || taken {
            if let Some(left) = still_to_end(&kept, &chain) {
                let covers = how >= Ending::of(&kept.op) && left.iter().all(|id| ends.contains(id));
                if left.is_empty() || covers {
                    replaces = Some(place.clone());
                }
                done = left.is_empty().then_some(place);
            }
        }
    }
    let checked = match check_used(vault, chain.id(), &chain, replaces.as_ref()) {
        // Whatever head it is built on, a `revoke` or `unlink` can only end keys.
        Err(ClientError::Vault(_)) if narrows => false,
        other => other.map(|()| true)?,
    };
    let marked = vault.mark_head_used(chain.id(), &chain.head(), &|mark| shows(&chain, mark));
    let noted = marked.is_ok();
    // Another flow marked a head this log does not hold since the check above. That is the
    // vault's answer, not its failure, so it stops a `revoke` or `unlink` too.
    if matches!(marked, Ok(false)) {
        let mark = vault.head_used(chain.id()).ok().flatten();
        return Err(ClientError::ForkedLog {
            seq: mark.map_or(chain.head().seq, |mark| mark.seq),
        });
    }
    unless_narrowing(marked, narrows)?;
    // A kept event is forgotten only once the log passed the check and the mark holds its head:
    // until then it is all that refuses an older log.
    if checked && noted {
        if let Some(kept) = unless_narrowing(vault.pending_publish(chain.id()), narrows)? {
            let place = place_of(&kept)?;
            if shows(&chain, &place) || done.as_ref() == Some(&place) {
                unless_narrowing(vault.publish_done(chain.id(), &place), narrows)?;
            }
        }
    }
    Ok(MasterLog {
        events,
        chain,
        replaces,
    })
}

/// Sends `event`, kept at `place`, to the executor. A 400 refuses the event itself, so the vault
/// marks it ([`Vault::mark_publish_refused`]) and no flow sends it again: what was refused once
/// (a `since` ahead of the store's clock) may pass later and take the seq from what the person
/// signed instead. It stays kept, since an executor's refusal does not prove the event never
/// landed. A vault that cannot mark it leaves it to be sent again.
async fn publish_marking_refusal<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    event: &Event,
    place: &Head,
) -> Result<SignedHead, RpcError> {
    let sent = executor.publish(std::slice::from_ref(event)).await;
    if matches!(&sent, Err(e) if e.code == 400) {
        let _ = vault.mark_publish_refused(&event.scid, place);
    }
    sent
}

/// Publishes `event`, which the master key signed: kept in the vault first
/// ([`Vault::keep_publish`], with `replaces` from the flow's [`MasterLog`]), so the mark stands
/// whatever the executor answers. When another flow signed first, nothing is published
/// ([`ClientError::SignedMeanwhile`]). `chain` is the log `event` was built on. Once the
/// executor takes it and the head mark is this event, the mark holds it instead; a mark that is
/// another head leaves it kept. A `revoke` or `unlink` is published also when the vault cannot
/// keep it ([`unless_narrowing`]); an `add` is not.
pub(crate) async fn publish_by_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    chain: &KelChain,
    event: &Event,
    replaces: Option<&Head>,
) -> Result<SignedHead, ClientError> {
    let place = place_of(event)?;
    let narrows = matches!(event.op, Op::Revoke { .. } | Op::Unlink { .. });
    match vault.keep_publish(event, replaces) {
        Ok(true) => {}
        Ok(false) => return Err(ClientError::SignedMeanwhile { seq: event.seq }),
        Err(_) if narrows => {}
        Err(e) => return Err(e.into()),
    }
    let head = publish_marking_refusal(executor, vault, event, &place).await?;
    // The event is published: a vault that fails now, or whose mark is another head (on
    // another branch, or higher), keeps it, which holds the mark as well.
    let marked = vault.mark_head_used(&event.scid, &place, &|mark| shows(chain, mark));
    if matches!(marked, Ok(true))
        && matches!(vault.head_used(&event.scid), Ok(Some(mark)) if mark == place)
    {
        // Names this event: another flow may have kept a newer one while the answer was out.
        let _ = vault.publish_done(&event.scid, &place);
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
