//! What every flow that writes for the master key needs: the log folded here, the store the
//! executor accepted its head from, the master key's position at the head, and a store request
//! signed by the master key there.

use ad4m_hash_chain::{canonical_json, Head};
use ad4m_identity_core::link::SignedBy;
use ad4m_identity_core::{event_hash, Event, KelChain, KeyId, Op};
use ad4m_ldk::identity::{SignedHead, SignedRequest};
use serde::Serialize;

use crate::executor::{ExecutorRpc, RpcError, ViaExecutor};
use crate::vault::{MasterSigner, Vault, VaultError};
use crate::{fold, ClientError, Random};

pub(crate) use ad4m_identity_core::requests::STORE_REQUEST_TTL_S as REQUEST_TTL_S;

/// `len` random bytes, base58btc.
pub(crate) fn b58_random(random: &dyn Random, len: usize) -> String {
    let mut bytes = vec![0u8; len];
    random.fill(&mut bytes);
    bs58::encode(bytes).into_string()
}

/// [`fold`] for a log that may hold a `recover`: the approvals of each `recover` are checked
/// against the guardians' logs, which the executor serves (`identity.log`). A guardian whose
/// log does not fold, or holds a `recover` itself, refuses the log (the core fails closed).
pub(crate) async fn fold_checked<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    events: &[Event],
) -> Result<KelChain, ClientError> {
    let guardians: std::collections::BTreeSet<&str> = events
        .iter()
        .filter_map(|event| match &event.op {
            Op::Recover { approvals, .. } => Some(approvals.iter()),
            _ => None,
        })
        .flatten()
        .map(|approval| approval.guardian.as_str())
        .collect();
    if guardians.is_empty() {
        return fold(events);
    }
    let mut logs = std::collections::BTreeMap::new();
    for guardian in guardians {
        let chain = fold(&executor.events(guardian).await?)?;
        logs.insert(guardian.to_string(), chain);
    }
    ad4m_identity_core::fold_with(events, &ad4m_identity_core::ChainLookup::over(&logs))
        .map_err(|e| ClientError::Fold(ad4m_identity_core::error_code(&e).to_string()))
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
    let chain = fold_checked(executor, &events).await?;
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
/// revoked takes no second revoke, an `unlink` is done once its key is no longer valid, and a
/// `rotate` once the log shows a rotation to the same master. A key
/// that only unlinked itself still waits for a kept `revoke`, which also ends what it signed
/// after `since`. `None` for a `rotate` to a master the log does not list, which only another
/// rotation replaces, and for an event [`publish_by_master`] never keeps.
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
        // Another event at its seq is not enough: it may be a fork of the log the rotation
        // is in.
        Op::Rotate { master, .. } if state.masters.iter().any(|m| m.sign == *master) => {
            Some(Vec::new())
        }
        // A `guard` ends no key.
        Op::Guard { .. } => Some(Vec::new()),
        // A `recover` ends every device key and changes the master key, as a `rotate` does:
        // done once the log lists its new master, else only another event replaces it. It has no
        // proof by a key of the log, so `publish_by_master` never keeps one.
        Op::Recover { new_master, .. } if state.masters.iter().any(|m| m.sign == *new_master) => {
            Some(Vec::new())
        }
        Op::Recover { .. } | Op::Rotate { .. } | Op::Incept { .. } => None,
    }
}

/// Whether `vault` still holds the key a kept `rotate` names, staged or kept: master *n*+1 on
/// a `chain` that ends at master *n*. A kept rotate whose key was discarded (its publish was
/// refused) is not published again: custody comes before publish. `true` for every other event.
fn holds_named_key(vault: &dyn Vault, kept: &Event, chain: &KelChain) -> Result<bool, VaultError> {
    if !matches!(kept.op, Op::Rotate { .. }) {
        return Ok(true);
    }
    // The generation the kept rotate names, not a later one the vault happens to hold.
    let Some(named) = u32::try_from(chain.state().masters.len()).ok() else {
        return Ok(false);
    };
    let staged = vault.staged_index(chain.id())?;
    let kept_index = vault.master_index(chain.id())?;
    Ok(staged == Some(named) || kept_index == Some(named))
}

/// What a flow is about to publish, which decides the kept event it may replace.
#[derive(Clone, Copy)]
pub(crate) enum Publishing<'a> {
    /// A `revoke` or `unlink` of these keys, as far as the [`Ending`]; empty for any other use
    /// of the master key.
    Ending(&'a [KeyId], Ending),
    /// A `rotate`, from the words.
    Rotation {
        /// The keys the flow revokes after it.
        revokes: &'a [KeyId],
        /// How far that `revoke` ends them.
        how: Ending,
    },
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

/// Whether `chain` holds another event than `named` at its seq.
fn holds_another(chain: &KelChain, named: &Head) -> bool {
    chain
        .hash_at(named.seq)
        .is_some_and(|hash| *hash != named.hash)
}

/// Whether `vault` keeps a `rotate` whose seq another event holds on `chain`. A `revoke` or
/// `unlink` goes past it and leaves it and the mark as they are: the log may be a fork of the one
/// the rotation landed in, so every other use of the master key stays refused.
fn passes_a_taken_rotate(vault: &dyn Vault, chain: &KelChain) -> Result<bool, ClientError> {
    Ok(
        match unless_narrowing(vault.pending_publish(chain.id()), true)? {
            Some(kept) if matches!(kept.op, Op::Rotate { .. }) => {
                holds_another(chain, &place_of(&kept)?)
            }
            _ => false,
        },
    )
}

/// Whether `chain` holds the event `named`: that hash at that seq.
fn shows(chain: &KelChain, named: &Head) -> bool {
    chain.hash_at(named.seq) == Some(&named.hash)
}

/// Refused unless `chain` holds the head a use of the master key of `scid` was served with the
/// highest seq ([`Vault::head_used`]), and the event the master signed and no log showed yet
/// ([`Vault::pending_publish`]; not counted when it is the event `replaces` names, which the
/// caller is about to replace). A log that ends under one of them is
/// [`ClientError::ServedLog`], a log with another event at its seq [`ClientError::ForkedLog`]:
/// an executor serving an older log, or an older log with an event of its own after it, where a
/// since-revoked device is still valid, gets no master signature and no master key.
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

/// [`check_used`] before a record write seals on `chain`. A kept `rotate` that ends no key and is
/// the next event of `chain` does not count: it is on its way to the log (another app of this vault
/// rotates), and a record sealed on `chain` reaches the same devices as one sealed after it. So a
/// device write, such as the one that removes the master key, does not wait for that rotation.
pub(crate) fn check_used_for_seal(vault: &dyn Vault, chain: &KelChain) -> Result<(), ClientError> {
    let head = chain.head();
    let on_its_way = match vault.pending_publish(chain.id())? {
        Some(kept)
            if matches!(&kept.op, Op::Rotate { unlink, .. } if unlink.is_empty())
                && kept.seq == head.seq + 1
                && kept.prev.as_ref() == Some(&head.hash) =>
        {
            Some(place_of(&kept)?)
        }
        _ => None,
    };
    check_used(vault, chain.id(), chain, on_its_way.as_ref())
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
    /// How far a `revoke` with this `since` ends its keys.
    pub(crate) fn revoking(since: Option<u64>) -> Self {
        match since {
            Some(_) => Ending::RevokeSince,
            None => Ending::Revoke,
        }
    }

    /// How far the event `op` ends. One that ends no key is the least.
    fn of(op: &Op) -> Self {
        match op {
            Op::Revoke { since, .. } => Ending::revoking(*since),
            // `unlink`, `rotate` and `recover` end keys by unlinking them; the other ops end
            // none, which is the least.
            Op::Unlink { .. }
            | Op::Rotate { .. }
            | Op::Recover { .. }
            | Op::Incept { .. }
            | Op::Add { .. }
            | Op::Guard { .. } => Ending::Unlink,
        }
    }
}

/// A log read for a use of the master key ([`master_log_for`]).
pub(crate) struct MasterLog {
    pub events: Vec<Event>,
    pub chain: KelChain,
    /// The place of the kept event that cannot land and that the flow may replace: what it hands
    /// to [`publish_by_master`].
    pub replaces: Option<Head>,
}

/// [`master_log_of`] for a flow about to end the keys `ends`, as far as `how`, with a `revoke`
/// or `unlink` ([`master_log_for`]).
pub(crate) async fn master_log_ending<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    ends: &[KeyId],
    how: Ending,
) -> Result<MasterLog, ClientError> {
    master_log_for(executor, vault, did, Publishing::Ending(ends, how)).await
}

/// [`master_log_of`] for a flow about to publish `next`.
///
/// For a flow ending keys the vault is best effort ([`unless_narrowing`]): the log is answered
/// also when the vault cannot be read, raise the mark or forget a kept event. A log that does
/// not hold what the vault does answer is refused on every path ([`check_used`]). A rotation
/// hands the new master out, so there a vault error stops it.
///
/// A log that ends under the kept event's seq ([`Vault::pending_publish`]) gets that event
/// published again and is read again: the way on after a publish that really failed. One whose
/// publish was refused as an event ([`publish_marking_refusal`]) is not sent again. A kept
/// `rotate` goes out only while the vault holds its key ([`holds_named_key`]), and never from a
/// rotation, which builds its own (one sent again would rotate twice, and another flow sharing
/// the vault may still be sending it). The kept event cannot land when it does not go out
/// (marked refused included), when the executor refuses that publish for good, or when the log
/// holds another event at its seq (a device's self-`unlink`, or another holder of the master
/// key, was first). Then a kept event with no key left to end ([`still_to_end`]) is forgotten:
/// its work is done or it can never land, and a kept `add` ends no key, so a log without it
/// holds no key that a log with it revoked. A kept `revoke` or `unlink` with keys left is
/// replaced by a flow that ends every one of them and reaches at least as far ([`Ending`]), or
/// by a rotation that revokes them so after it. The person can then sign it again on the served
/// head (also a `since` the store refused, one before the key's `add`). Only that event is
/// replaced, so one another flow kept meanwhile still counts. A kept `rotate` to a master the
/// log does not list is replaced by a rotation only. When another event holds its seq, a flow
/// that narrows trust also goes past it ([`passes_a_taken_rotate`]): the rotate stays kept and
/// the mark stays where it is, so every other flow is still refused [`ClientError::ForkedLog`].
/// A kept event is forgotten only after the log passed [`check_used`] and the mark was raised
/// to its head, also where the log shows the event. The mark gives way to none of this.
pub(crate) async fn master_log_for<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    next: Publishing<'_>,
) -> Result<MasterLog, ClientError> {
    master_log_checked(executor, vault, did, next, &|_| Ok(())).await
}

/// [`master_log_of`] for a caller that uses the master key only on a log `accept` takes: one
/// it refuses is answered with its error and noted nowhere, as the mark never gives way.
pub(crate) async fn master_log_accepting<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    accept: &dyn Fn(&KelChain) -> Result<(), ClientError>,
) -> Result<(Vec<Event>, KelChain), ClientError> {
    let next = Publishing::Ending(&[], Ending::Unlink);
    let log = master_log_checked(executor, vault, did, next, accept).await?;
    Ok((log.events, log.chain))
}

/// [`master_log_for`], with the `accept` of [`master_log_accepting`] run on the final log
/// before anything is noted of it.
async fn master_log_checked<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    next: Publishing<'_>,
    accept: &dyn Fn(&KelChain) -> Result<(), ClientError>,
) -> Result<MasterLog, ClientError> {
    let (mut events, mut chain) = log_of(executor, did).await?;
    let (ends, how, rotates) = match next {
        Publishing::Ending(ends, how) => (ends, how, false),
        Publishing::Rotation { revokes, how } => (revokes, how, true),
    };
    let narrows = !rotates && !ends.is_empty();
    let mut replaces = None;
    // The kept event with nothing left to do, if any.
    let mut done = None;
    // Whether this flow goes past a taken kept `rotate` ([`passes_a_taken_rotate`]).
    let mut passes = false;
    if let Some(kept) = unless_narrowing(vault.pending_publish(chain.id()), narrows)? {
        // A rotation never sends a kept `rotate`: its own build replaces it.
        let mut refused = rotates && matches!(kept.op, Op::Rotate { .. });
        let place = place_of(&kept)?;
        if !refused && chain.head().seq < kept.seq {
            // `None`: a revoke or unlink whose vault does not answer. The event is then
            // neither sent, as it may be a refused one, nor counted as refused.
            let flag =
                unless_narrowing(vault.publish_refused(chain.id(), &place).map(Some), narrows)?;
            refused = flag == Some(true);
            if flag == Some(false) {
                if unless_narrowing(holds_named_key(vault, &kept, &chain), narrows)? {
                    let sent = publish_marking_refusal(
                        executor,
                        vault,
                        &kept.scid,
                        std::slice::from_ref(&kept),
                        &place,
                    )
                    .await;
                    refused =
                        matches!(&sent, Err(e) if (400..500).contains(&e.code) && e.code != 429);
                    (events, chain) = log_of(executor, did).await?;
                } else {
                    refused = true;
                }
            }
        }
        let taken = holds_another(&chain, &place);
        if refused || taken {
            match still_to_end(&kept, &chain) {
                Some(left) => {
                    let covers =
                        how >= Ending::of(&kept.op) && left.iter().all(|id| ends.contains(id));
                    if left.is_empty() || covers {
                        replaces = Some(place.clone());
                    }
                    done = left.is_empty().then_some(place);
                }
                None if rotates && matches!(kept.op, Op::Rotate { .. }) => replaces = Some(place),
                None if narrows && taken && matches!(kept.op, Op::Rotate { .. }) => {
                    replaces = Some(place);
                    passes = true;
                }
                None => {}
            }
        }
    }
    accept(&chain)?;
    let checked = match check_used(vault, chain.id(), &chain, replaces.as_ref()) {
        // Whatever head it is built on, a `revoke` or `unlink` can only end keys.
        Err(ClientError::Vault(_)) if narrows => false,
        other => other.map(|()| true)?,
    };
    if passes {
        return Ok(MasterLog {
            events,
            chain,
            replaces,
        });
    }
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

/// Sends `events`, the first one kept at `place`, to the executor in one append. A 400 refuses the event itself, so the vault
/// marks it ([`Vault::mark_publish_refused`]) and no flow sends it again: what was refused once
/// (a `since` ahead of the store's clock) may pass later and take the seq from what the person
/// signed instead. It stays kept, since an executor's refusal does not prove the event never
/// landed. A vault that cannot mark it leaves it to be sent again.
async fn publish_marking_refusal<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    scid: &str,
    events: &[Event],
    place: &Head,
) -> Result<SignedHead, RpcError> {
    let sent = executor.publish(events).await;
    if matches!(&sent, Err(e) if e.code == 400) {
        let _ = vault.mark_publish_refused(scid, place);
    }
    sent
}

/// Publishes `event`, which a master key signed on the log `on`: kept in the vault first
/// ([`Vault::keep_publish`], with `replaces` from the flow's [`MasterLog`]), so the mark stands
/// whatever the executor answers. When another flow signed first, nothing is published
/// ([`ClientError::SignedMeanwhile`]). `chain` is the log `event` was built on. Once the
/// executor takes it and the head mark is this event, the mark holds it instead
/// ([`mark_published`]); a mark that is another head leaves it kept. A `revoke` or `unlink` is
/// published also when the vault cannot keep it ([`unless_narrowing`]); an `add` or a `rotate`
/// is not. A `revoke` or `unlink` that goes past a taken kept `rotate`
/// ([`passes_a_taken_rotate`]) is neither kept nor marked: the vault holds one kept event per
/// identity, and the rotate stays. The same for an event the words signed.
pub(crate) async fn publish_by_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    chain: &KelChain,
    event: &Event,
    replaces: Option<&Head>,
) -> Result<SignedHead, ClientError> {
    let place = place_of(event)?;
    let narrows = matches!(event.op, Op::Revoke { .. } | Op::Unlink { .. });
    if narrows && passes_a_taken_rotate(vault, chain)? {
        return Ok(executor.publish(std::slice::from_ref(event)).await?);
    }
    match vault.keep_publish(event, replaces) {
        Ok(true) => {}
        Ok(false) => return Err(ClientError::SignedMeanwhile { seq: event.seq }),
        Err(_) if narrows => {}
        Err(e) => return Err(e.into()),
    }
    let events = std::slice::from_ref(event);
    let head = publish_marking_refusal(executor, vault, &event.scid, events, &place).await?;
    mark_published(vault, chain, event);
    Ok(head)
}

/// [`publish_by_master`] for the `rotates` of one rotation (one, or two in one append:
/// `ad4m_identity_core::rotate_past`). The vault keeps the first: it names the seq that another
/// event can take and the master key that is spent then, so a later rotation, in this call or in
/// another one, knows to go past that key.
pub(crate) async fn publish_rotates<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    chain: &KelChain,
    rotates: &[Event],
    replaces: Option<&Head>,
) -> Result<SignedHead, ClientError> {
    let [first, ..] = rotates else {
        return Err(ClientError::Protocol("a rotation without an event".into()));
    };
    if !vault.keep_publish(first, replaces)? {
        return Err(ClientError::SignedMeanwhile { seq: first.seq });
    }
    let place = place_of(first)?;
    let head = publish_marking_refusal(executor, vault, &first.scid, rotates, &place).await?;
    mark_rotated(vault, chain, rotates);
    Ok(head)
}

/// [`mark_published`] for a rotation in the log: the mark goes to its last event, and the kept
/// first one is forgotten once the mark is there.
pub(crate) fn mark_rotated(vault: &dyn Vault, chain: &KelChain, rotates: &[Event]) {
    let (Some(first), Some(last)) = (rotates.first(), rotates.last()) else {
        return;
    };
    mark_published(vault, chain, first);
    if rotates.len() > 1 {
        if let Ok(place) = place_of(last) {
            // The rotation goes on from `first`, which `chain` may be too old to show.
            let before = place_of(first).ok();
            let _ = vault.mark_head_used(&last.scid, &place, &|mark| {
                shows(chain, mark) || Some(mark) == before.as_ref()
            });
        }
    }
}

/// `event`, which a master key signed, is in the log: the head mark takes it over from the kept
/// event. `chain` is the log `event` was built on, or a later one that holds it. Best effort,
/// since the event is public: a vault that fails here, or whose mark is another head (on another
/// branch, or higher), keeps the event, which holds the mark as well.
pub(crate) fn mark_published(vault: &dyn Vault, chain: &KelChain, event: &Event) {
    let Ok(place) = place_of(event) else {
        return;
    };
    let marked = vault.mark_head_used(&event.scid, &place, &|mark| shows(chain, mark));
    if matches!(marked, Ok(true))
        && matches!(vault.head_used(&event.scid), Ok(Some(mark)) if mark == place)
    {
        // Names this event: another flow may have kept a newer one while the answer was out.
        let _ = vault.publish_done(&event.scid, &place);
    }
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
    let signed = ad4m_identity_core::requests::sign_request(
        signer,
        at.did,
        at.store,
        at.by,
        method,
        path,
        body,
        b58_random(random, 16),
        now,
        REQUEST_TTL_S,
    )
    .map_err(|e| ClientError::Protocol(e.to_string()))?;
    // The same members: the wire type is the core's signed store request.
    let signed = serde_json::to_value(&signed).map_err(|e| ClientError::Protocol(e.to_string()))?;
    serde_json::from_value(signed).map_err(|e| ClientError::Protocol(e.to_string()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use ad4m_identity_core::build::{cosign, incept_human, Signer};
    use ad4m_identity_core::{commitment, DeviceKey, GuardianPolicy, KeyLife};
    use ed25519_dalek::SigningKey;

    fn key(seed: u8) -> SigningKey {
        SigningKey::from_bytes(&[seed; 32])
    }

    /// A log of one human with device `d1` and master `m0` (key 1).
    fn log() -> (Event, KelChain) {
        let (m0, m1, d1) = (key(1), key(2), key(3));
        let mut incept = incept_human(
            &m0,
            commitment(&m1.key(), &bs58::encode([1u8; 16]).into_string()),
            vec![DeviceKey {
                id: "d1".into(),
                sign: d1.key(),
                enc: ad4m_identity_core::encode_x25519_multikey(&[5u8; 32]),
                life: KeyLife::Standing,
            }],
        )
        .unwrap();
        cosign(&mut incept, "d1", &d1).unwrap();
        let chain = crate::fold(std::slice::from_ref(&incept)).unwrap();
        (incept, chain)
    }

    /// A kept event with `op`; `still_to_end` reads its op only.
    fn kept(base: &Event, op: Op) -> Event {
        let mut event = base.clone();
        event.op = op;
        event
    }

    fn recover_to(new_master: &str) -> Op {
        Op::Recover {
            policy: GuardianPolicy {
                guardians: Vec::new(),
                threshold: 1,
                delay_s: 0,
                salt: "s".into(),
            },
            new_master: new_master.into(),
            next: "Qmnext".into(),
            nonces: Vec::new(),
            approvals: Vec::new(),
            unlink: vec!["d1".into()],
        }
    }

    #[test]
    fn a_kept_recover_is_done_once_the_log_lists_its_new_master_and_else_waits() {
        let (base, chain) = log();
        // A recover to a master that the log lists: nothing is left to end.
        let listed = chain.state().masters[0].sign.clone();
        let done = kept(&base, recover_to(&listed));
        assert_eq!(still_to_end(&done, &chain), Some(Vec::new()));
        // A recover to a master the log does not list: only another event replaces it.
        let waiting = kept(&base, recover_to(&key(9).key()));
        assert_eq!(still_to_end(&waiting, &chain), None);
        // A guard ends no key.
        let guard = kept(
            &base,
            Op::Guard {
                recovery: "Qmx".into(),
            },
        );
        assert_eq!(still_to_end(&guard, &chain), Some(Vec::new()));
    }

    #[test]
    fn a_recover_ends_keys_by_unlinking_them_and_a_guard_ends_none() {
        let (base, _) = log();
        let recover = kept(&base, recover_to("z6Mknew"));
        let guard = kept(
            &base,
            Op::Guard {
                recovery: "Qmx".into(),
            },
        );
        assert_eq!(Ending::of(&recover.op), Ending::Unlink);
        assert_eq!(Ending::of(&guard.op), Ending::Unlink);
    }
}
