//! Logs: the append with the admission checks of `identity-store/AGENTS.md`, log pages, heads
//! and the key index.

use std::sync::Arc;

use ad4m_hash_chain::store::{SqliteChainStore, StoreError, StoredEntry};
use ad4m_hash_chain::{verify_proof, ForkEvidence, Hash, Head, Multikey};
use ad4m_identity_core::{
    commitment, did_of, error_code, event_hash, pow, ChainError, ChainPolicy, Event, FoldError,
    FormatError, KelChain, KelPolicy, Op, KEL_DOMAIN,
};
use ad4m_ldk::identity::{AppendRequest, KeyIndexEntry, LogPage, SignedHead, VouchNote};
use rusqlite::{params, Connection, TransactionBehavior};

use crate::db::{self, to_sql, KEL};
use crate::error::ApiError;
use crate::held::{fold_bytes_of, state_before, FoldBytes};
use crate::transfer::LogImport;
use crate::{inbox, offers, vouch};
use crate::{Fault, Store, Topic};

/// Events per append.
pub const MAX_EVENTS: usize = 32;
/// Events per log page.
pub const PAGE_EVENTS: u32 = ad4m_ldk::identity::LOG_PAGE_EVENTS;
/// The most events a log holds (seqs 0 to 16 383): what its readers read. The executor's
/// resolver pages through a log at most 64 pages of [`PAGE_EVENTS`] (256) events deep, so an
/// event past this bound would never reach a reader. An append that would grow a log past it is
/// `400 log-full`.
pub const MAX_LOG_EVENTS: u64 = 64 * PAGE_EVENTS as u64;

pub(crate) fn chain_error(e: &ChainError<FoldError>) -> ApiError {
    let code = error_code(e);
    let name = code
        .get("reason")
        .filter(|_| code["code"] == "policy")
        .or_else(|| code.get("code"))
        .and_then(|v| v.as_str())
        .unwrap_or("malformed")
        .to_string();
    ApiError::invalid(&name, e.to_string())
}

/// The events of an append body, each parsed from its own text with `Event::from_json_text`.
/// A refused event is `400` with the format rule's name (`DuplicateMember`, `UnknownField`, …),
/// or the `FoldError` name for any other refusal.
fn events_of(body: &[u8]) -> Result<Vec<Event>, ApiError> {
    #[derive(serde::Deserialize)]
    struct Texts<'a> {
        #[serde(borrow)]
        events: Vec<&'a serde_json::value::RawValue>,
    }
    let texts: Texts =
        serde_json::from_slice(body).map_err(|e| ApiError::invalid("malformed", e.to_string()))?;
    texts
        .events
        .iter()
        .map(|text| parse_event(text.get()))
        .collect()
}

/// One event parsed from its own text (`Event::from_json_text`). A refused event is `400` with
/// the format rule's name or the `FoldError` name.
pub(crate) fn parse_event(text: &str) -> Result<Event, ApiError> {
    Event::from_json_text(text).map_err(|e| {
        let name = match &e {
            FoldError::Format(format) => format.name(),
            other => other.name(),
        };
        ApiError::invalid(name, e.to_string())
    })
}

/// How an append of event #0 to a log the store does not hold is admitted (section 14, host
/// admission policy, of `docs-src/identity/did-scid-coasys-1.md`).
#[derive(Clone, Copy)]
pub enum Admission<'a> {
    /// No vouching token: a proof of work, which `Settings::vouch_required` refuses.
    Open,
    /// A vouching token not yet redeemed: every check of the append runs, nothing is committed.
    VouchCheck,
    /// A token the vouching service redeemed for `note`: the log is committed with it.
    Vouched(&'a VouchNote),
}

/// How a new log with no vouching token is admitted. When the store requires a token
/// (`Settings::vouch_required`) it is refused (`403 vouch-required`), a proof of work or none.
/// Otherwise a proof that is sent must meet `pow_bits`, and none is needed: there is no brake yet
/// (no bucket per address, no store-wide ceiling). It runs once event #0 has replayed and before
/// the rest of the append replays.
pub fn admit_new_log(
    scid: &str,
    proof: Option<&ad4m_ldk::identity::Pow>,
    bits: u8,
    vouch_required: bool,
) -> Result<(), ApiError> {
    if vouch_required {
        return Err(ApiError::forbidden(
            "vouch-required",
            "this store admits a new log only with a vouching token (an email check)",
        ));
    }
    if let Some(proof) = proof {
        let proof = pow::Pow {
            nonce: proof.nonce.clone(),
            bits: proof.bits,
        };
        if !pow::check(scid, &proof, bits) {
            return Err(ApiError::forbidden(
                "pow",
                "the proof of work does not meet the store's bits",
            ));
        }
    }
    Ok(())
}

/// The signing keys an event lists: masters and device keys.
fn listed_keys(event: &Event) -> Vec<&str> {
    match &event.op {
        Op::Incept { master, add, .. } => std::iter::once(master.as_str())
            .chain(add.iter().map(|k| k.sign.as_str()))
            .collect(),
        Op::Add { add, .. } => add.iter().map(|k| k.sign.as_str()).collect(),
        Op::Rotate { master, .. } => vec![master.as_str()],
        Op::Recover { new_master, .. } => vec![new_master.as_str()],
        Op::Revoke { .. } | Op::Unlink { .. } | Op::Guard { .. } => Vec::new(),
    }
}

/// The next-key commitment of the event that added a master key: `Some(None)` is a `rotate`
/// that ended the log; `None` is an event that adds no master key.
fn next_commitment_of(op: Op) -> Option<Option<Hash>> {
    match op {
        Op::Incept { next, .. } | Op::Recover { next, .. } => Some(Some(next)),
        Op::Rotate { next, .. } => Some(next),
        Op::Add { .. } | Op::Revoke { .. } | Op::Unlink { .. } | Op::Guard { .. } => None,
    }
}

/// The key that must sign `event` (seq ≥ 1) of the stored log `scid`, by the key index alone (no
/// replay): the master current before `event.seq`, or for a `rotate` the master it names, which
/// must be the key the stored log rotated onto there or, at the current master, the key the
/// stored next-key commitment names (its id the next master id). Only masters sign events after
/// #0 (`KelPolicy`: `add`, `revoke` and `unlink` by the current master, `rotate` by the
/// master it reveals); a device key signs only its own `unlink` ([`self_unlink_signer`]). `Err` is the refusal the replay
/// would give: `Ended` past the end, `NextMismatch` for a `rotate` onto another key,
/// `InceptAfterGenesis` for an `incept`.
fn indexed_signer(
    conn: &Connection,
    scid: &str,
    event: &Event,
) -> Result<Result<(String, Multikey), FoldError>, ApiError> {
    let Some(at) = db::master_at(conn, scid, event.seq)? else {
        return Ok(Err(FoldError::Ended));
    };
    Ok(match &event.op {
        Op::Incept { .. } => Err(FormatError::InceptAfterGenesis.into()),
        Op::Rotate { master, salt, .. } => {
            let named = match at.revoked {
                Some(retired) => db::master_added_at(conn, scid, retired)?
                    .filter(|successor| successor.sign == *master)
                    .map(|successor| successor.id),
                None => (db::next_commitment(conn, scid)?.as_ref()
                    == Some(&commitment(master, salt)))
                .then(|| db::master_count(conn, scid))
                .transpose()?
                .map(|count| format!("m{count}")),
            };
            named
                .map(|id| (id, master.clone()))
                .ok_or(FoldError::NextMismatch)
        }
        // A `recover` has no proof by a key of the log: the master it names signs it. Which
        // master that is, the guardians' approvals decide; the replay checks them.
        Op::Recover { new_master, .. } => {
            let named = match at.revoked {
                Some(retired) => db::master_added_at(conn, scid, retired)?
                    .filter(|successor| successor.sign == *new_master)
                    .map(|successor| successor.id),
                None => Some(format!("m{}", db::master_count(conn, scid)?)),
            };
            named
                .map(|id| (id, new_master.clone()))
                .ok_or(FoldError::NextMismatch)
        }
        Op::Add { .. } | Op::Revoke { .. } | Op::Unlink { .. } | Op::Guard { .. } => {
            Ok((at.id, at.sign))
        }
    })
}

/// The signer of an `unlink` that the key itself signs, by the key index: the key named by
/// `unlink`, when `event` carries a proof by it and the index lists it, not revoked or unlinked
/// at the stored head. `None` otherwise: the master's path then answers. Used for an event that
/// continues the head only: a device key never makes a rival event (a fork is a master's).
fn self_unlink_signer(
    conn: &Connection,
    scid: &str,
    event: &Event,
) -> Result<Option<(String, Multikey)>, ApiError> {
    let Op::Unlink { unlink } = &event.op else {
        return Ok(None);
    };
    let method = format!("{}#{unlink}", did_of(scid));
    if !event.proof.iter().any(|p| p.verification_method == method) {
        return Ok(None);
    }
    let signs = db::indexed_signs(conn, scid, unlink)?;
    let [sign] = signs.as_slice() else {
        return Ok(None);
    };
    let active = db::standing(conn, sign)?.is_some_and(|s| !s.revoked);
    Ok(active.then(|| (unlink.clone(), sign.clone())))
}

/// The refusal of a `revoke`'s `since` (spec rule K17), by the store's clock `now` (unix
/// seconds): not after `now`, not before the store appended the `add` of any key the event
/// names (`added_at`, per key). `since` is in ms and compared by whole seconds, the grain of
/// the store's clock and append times: a `since` later in the append second is accepted, so a
/// client may send its own `Date.now()` without racing the store's second.
fn check_since(
    event: &Event,
    state: &ad4m_identity_core::KeyState,
    now: u64,
    added_at: &mut dyn FnMut(u64) -> Result<Option<u64>, ApiError>,
) -> Result<(), ApiError> {
    let Op::Revoke {
        revoke,
        since: Some(since),
    } = &event.op
    else {
        return Ok(());
    };
    let since_s = since / 1000;
    if since_s > now {
        return Err(ApiError::invalid(
            "since",
            "since is later than the store's time of the revoke",
        ));
    }
    for id in revoke {
        // A key the state does not hold is the replay's refusal (`UnknownKey`).
        let Some(record) = state.keys.get(id) else {
            continue;
        };
        if added_at(record.added)?.is_some_and(|added| since_s < added) {
            return Err(ApiError::invalid(
                "since",
                format!("since is before the store appended the add of {id}"),
            ));
        }
    }
    Ok(())
}

/// The proof by `id` (`<did>#<id>`) on `event` verifies under `key` in the `coasys:kel` domain:
/// the replay's own signer check for one signer. `MissingProof` when no proof names `id`,
/// `BadProof` when more than one does or it does not verify.
fn check_proof(scid: &str, event: &Event, id: &str, key: &Multikey) -> Result<(), FoldError> {
    let method = format!("{}#{id}", did_of(scid));
    let mut matching = event
        .proof
        .iter()
        .filter(|p| p.verification_method == method);
    let proof = matching
        .next()
        .ok_or_else(|| FoldError::MissingProof(id.to_string()))?;
    if matching.next().is_some() || verify_proof(event, proof, key, KEL_DOMAIN).is_err() {
        return Err(FoldError::BadProof(id.to_string()));
    }
    Ok(())
}

/// What an append spends and supersedes besides its events, and the time it is written at
/// ([`Store::record_append`]).
pub(crate) struct Recorded<'a> {
    /// The offers the `add`s claim, with the seq of the `add`.
    pub spends: &'a [(String, u64)],
    /// A `rotate` or `recover` supersedes the open offers.
    pub supersede: bool,
    pub now: u64,
}

/// What [`Store::authenticate_first`] found of an append's first event to a stored log.
enum First {
    /// It continues the stored head and carries the proof of the key the log lets sign it there.
    Continues,
    /// It differs from the stored event at its seq and carries the proof of the master that signs
    /// there, which has no recorded fork yet: a candidate fork.
    Rival,
}

impl Store {
    /// Whether `event`, a rival at seq ≥ 1 of the stored log `scid`, is refused on the state
    /// before its seq, rebuilt from the fold of the stored head (`Store::held_chain`: the held
    /// fold, or on a miss one fold that is then held, so a rival sent again replays nothing) by
    /// `held::state_before`, with the next-key commitment there read from the one stored event
    /// that set it, and with the checks a replay runs on it: its `prev` and chain id, then the
    /// identity core's full `apply`.
    fn refused_on_held_fold(
        &self,
        conn: &Connection,
        scid: &str,
        event: &Event,
    ) -> Result<bool, ApiError> {
        let Some(held) = self.held_chain(conn, scid)? else {
            return Ok(false);
        };
        let seq = event.seq;
        if seq == 0 || seq > held.head().seq {
            return Ok(false);
        }
        let Some(added) = held
            .state()
            .masters
            .iter()
            .rev()
            .find(|m| m.added < seq)
            .map(|m| m.added)
        else {
            return Ok(false);
        };
        let Some(next) =
            db::stored_event(conn, scid, added)?.and_then(|e| next_commitment_of(e.op))
        else {
            return Ok(false);
        };
        if event.prev.as_ref() != held.hash_at(seq - 1) || event.scid != *held.id() {
            return Ok(true);
        }
        let mut before = state_before(held.state(), seq, next);
        Ok(KelPolicy.apply(&mut before, event).is_err())
    }

    /// The fork `event` makes with the stored log of `scid`, when it is one: an event at a seq
    /// the store holds, with another hash than the stored event there, that replays on the
    /// stored events before it (the stored prefix folded as the store's own, `fold_stored`; the
    /// event itself checked in full by the identity core). Answers the evidence
    /// and the master that signed the event, read from that replay: the last master of the state
    /// after it (an `incept` or `rotate` is signed by the master it names, every other event by
    /// the master current before it). `None` for an event that does not replay.
    ///
    /// Called only for an event [`Store::authenticate_first`] found to be a rival signed by the
    /// master that signs at its seq, with no recorded fork: only then is the prefix replayed
    /// (event #0 needs no replay). A rival that does not replay is refused on the fold of the
    /// stored head first ([`Store::refused_on_held_fold`]), with no replay while the log is held;
    /// one that passes there is still replayed on the stored prefix before it is recorded,
    /// which happens once per signing master.
    fn competing_event(
        &self,
        conn: &Connection,
        scid: &str,
        event: &Event,
    ) -> Result<Option<(ForkEvidence, Multikey)>, ApiError> {
        let (Some(ours), Ok(theirs)) = (db::stored_hash(conn, scid, event.seq)?, event_hash(event))
        else {
            return Ok(None);
        };
        let evidence = ForkEvidence {
            chain: scid.to_string(),
            seq: event.seq,
            ours,
            theirs,
        };
        let after = if event.seq == 0 {
            KelChain::genesis(&KelPolicy, event).ok()
        } else if self.refused_on_held_fold(conn, scid, event)? {
            None
        } else {
            self.held.count_fold();
            match db::load_chain_before(conn, scid, event.seq)? {
                Some(mut prefix) => prefix.append(&KelPolicy, event).is_ok().then_some(prefix),
                None => None,
            }
        };
        let Some(signer) = after.and_then(|a| a.state().masters.last().map(|m| m.sign.clone()))
        else {
            return Ok(None);
        };
        Ok(Some((evidence, signer)))
    }
}

impl Store {
    /// Authenticates the first event of an append to the stored log of `scid` (head `head`) from
    /// the key index, before the log is read: nobody without a master key of the log makes the
    /// store replay it. Refuses, with no replay:
    /// - a non-`rotate` while a fork by the current master freezes the identity (`409 forked`);
    /// - an event that continues the head without the proof of the key that signs there: the
    ///   replay's own refusal (`400 MissingProof`, `BadProof`, `NextMismatch`, `Ended`);
    /// - an event past the head, a resend of a stored event, and a rival without the proof of
    ///   the master that signs at its seq (`409 {head}`), and a rival by a master that already
    ///   has a recorded fork (`409 forked` with that fork).
    ///
    /// The replay still checks everything once this passes; this only decides whether the
    /// sender may make the store read the log.
    fn authenticate_first(
        &self,
        conn: &Connection,
        scid: &str,
        head: &Head,
        first: &Event,
    ) -> Result<First, ApiError> {
        // A fork signed by the current master freezes the identity. The one append a frozen
        // identity takes is a `rotate`: it is signed by the committed next key, which the
        // rival's signer alone does not hold, and once appended the rival's signer is no longer
        // current, so the freeze ends.
        if !matches!(first.op, Op::Rotate { .. }) {
            if let Some(current) = db::master_at(conn, scid, head.seq + 1)? {
                if let Some(fork) = db::signer_fork(conn, scid, &current.sign)? {
                    return Err(ApiError::forked(&current_head(conn, scid)?, &fork));
                }
            }
        }
        self.authenticate_unfrozen(conn, scid, head, first)
    }

    /// [`Store::authenticate_first`] without its freeze guard: the checks of the event itself.
    /// The import of a recorded fork (`import_log`) calls it directly: the guard asks whether the
    /// identity is frozen at the head, and a fork filed while its signer was current is still a
    /// genuine fork after the owner rotated on.
    fn authenticate_unfrozen(
        &self,
        conn: &Connection,
        scid: &str,
        head: &Head,
        first: &Event,
    ) -> Result<First, ApiError> {
        if first.seq == head.seq + 1 && first.prev.as_ref() == Some(&head.hash) {
            let refusal = |e: FoldError| chain_error(&ChainError::Policy(e));
            let (id, key) = match self_unlink_signer(conn, scid, first)? {
                Some(signer) => signer,
                None => indexed_signer(conn, scid, first)?.map_err(refusal)?,
            };
            check_proof(scid, first, &id, &key).map_err(refusal)?;
            return Ok(First::Continues);
        }
        let conflict =
            || -> Result<First, ApiError> { Err(ApiError::conflict(&current_head(conn, scid)?)) };
        if first.seq > head.seq {
            return conflict();
        }
        let (Some(ours), Ok(theirs)) = (db::stored_hash(conn, scid, first.seq)?, event_hash(first))
        else {
            return conflict();
        };
        if theirs == ours {
            return conflict();
        }
        let signer = if first.seq == 0 {
            // A rival #0 names this SCID and carries its listed keys' proofs: the genesis check
            // replays nothing.
            match KelChain::genesis(&KelPolicy, first) {
                Ok(rival) if first.scid == scid => match rival.state().masters.first() {
                    Some(master) => master.sign.clone(),
                    None => return conflict(),
                },
                _ => return conflict(),
            }
        } else {
            match indexed_signer(conn, scid, first)? {
                Ok((id, key)) if check_proof(scid, first, &id, &key).is_ok() => key,
                _ => return conflict(),
            }
        };
        if let Some(fork) = db::signer_fork(conn, scid, &signer)? {
            return Err(ApiError::forked(&current_head(conn, scid)?, &fork));
        }
        Ok(First::Rival)
    }
}

pub(crate) fn current_head(conn: &Connection, scid: &str) -> Result<SignedHead, ApiError> {
    db::signed_head(conn, scid)?
        .ok_or_else(|| ApiError::internal(format!("log {scid} has no head")))
}

impl Store {
    /// Records `first`, a rival the key index found signed by the master that signs at its seq
    /// ([`First::Rival`]), as a fork of the stored log, and answers the fork's evidence; a rival
    /// that does not replay on the stored events before it is `409` with the stored head.
    fn record_rival(
        &self,
        tx: &Connection,
        scid: &str,
        first: &Event,
    ) -> Result<ForkEvidence, ApiError> {
        let Some((fork, signer)) = self.competing_event(tx, scid, first)? else {
            return Err(ApiError::conflict(&current_head(tx, scid)?));
        };
        let theirs = ad4m_hash_chain::entry_json(first)
            .map_err(|e| ApiError::invalid("malformed", e.to_string()))?;
        db::record_fork(tx, fork, &theirs, &signer)
    }

    /// The per-log budget the append of `events` leaves `chain` within: the live part of the
    /// fold (without the records of keys revoked at the head) at most `log_fold_bytes`, so after a
    /// thief pads a log with the keys of a stolen master, the owner's `rotate` and the revocation
    /// of those keys free the budget again; the whole fold at most twice it, so no log grows past
    /// what one fold may take in memory by padding and revoking over and over: every log the
    /// store takes can be held, and a miss on any of them costs a bounded replay. An append of
    /// `rotate`s only is refused by neither: a `rotate` is the recovery from a stolen master,
    /// which a thief holding that master could otherwise lock out by padding the log to the
    /// budget. A `rotate` adds one master record to the fold, and the length cap bounds how many
    /// there are.
    pub(crate) fn check_fold_budget(
        &self,
        chain: &KelChain,
        events: &[Event],
    ) -> Result<(), ApiError> {
        if events.iter().all(|e| matches!(e.op, Op::Rotate { .. })) {
            return Ok(());
        }
        let budget = self.settings.log_fold_bytes;
        let FoldBytes { total, live } = fold_bytes_of(chain);
        if total > budget.saturating_mul(2) {
            return Err(ApiError::invalid(
                "log-too-large",
                format!(
                    "the log's whole fold would take {total} bytes, above twice the store's \
                     budget of {budget} bytes per log"
                ),
            ));
        }
        if live > budget {
            return Err(ApiError::invalid(
                "log-too-large",
                format!(
                    "the live part of the log's fold (without revoked keys) would take {live} \
                     bytes, above the store's budget of {budget} bytes per log"
                ),
            ));
        }
        Ok(())
    }

    /// `POST /v1/logs/{scid}/events`.
    /// `body` is the text `req` was parsed from: the events are parsed again from their own
    /// text there, so an event that names a member twice is refused (`DuplicateMember`), which
    /// `req.events` (each a `Value`, holding only the last of the two) cannot show.
    ///
    /// Event #0 with a vouching token: every check of the append runs first (nothing committed),
    /// then the token is redeemed (`vouch.rs`), then the log is committed with its note
    /// (`admitted_by = 'vouch'`): a token is spent only on an append that passes.
    pub async fn append(
        &self,
        scid: &str,
        req: &AppendRequest,
        body: &[u8],
    ) -> Result<SignedHead, ApiError> {
        let committed = |head: Option<SignedHead>| {
            head.ok_or_else(|| ApiError::internal("the append committed no head"))
        };
        let Some(token) = &req.vouch else {
            return self.append_without_token(scid, req, body);
        };
        self.append_admitted(scid, req, body, Admission::VouchCheck)?;
        let note = self.redeem(token, &did_of(scid)).await?;
        committed(self.append_admitted(scid, req, body, Admission::Vouched(&note))?)
    }

    /// The append of a request with no vouching token: no network call, so no await.
    pub(crate) fn append_without_token(
        &self,
        scid: &str,
        req: &AppendRequest,
        body: &[u8],
    ) -> Result<SignedHead, ApiError> {
        self.append_admitted(scid, req, body, Admission::Open)?
            .ok_or_else(|| ApiError::internal("the append committed no head"))
    }

    /// What an append writes after its events: the key index, the feed, the spent claims, the
    /// superseded offers, the purges of what the events ended, the notices of pending events
    /// that the new head ends (format 2), and the signed head. `chain` is the fold at the new
    /// head `head`, `entries` the events just inserted. Every writer of events (the append route
    /// and the sweep of pending events) runs it in the transaction that inserted them
    /// (the one-transaction rule).
    ///
    /// `woken` gets the topics the append changes beyond its own (the inboxes that got a
    /// notice); the caller wakes them once the transaction has committed.
    #[cfg_attr(not(feature = "format-2"), allow(unused_variables, clippy::ptr_arg))]
    pub(crate) fn record_append(
        &self,
        tx: &Connection,
        chain: &KelChain,
        entries: &[StoredEntry],
        head: &Head,
        recorded: Recorded<'_>,
        woken: &mut Vec<Topic>,
    ) -> Result<SignedHead, ApiError> {
        let Recorded {
            spends,
            supersede,
            now,
        } = recorded;
        let scid = chain.id();
        db::put_keys(tx, chain.state())?;
        for entry in entries {
            tx.execute(
                "INSERT INTO feed (scid, seq, hash) VALUES (?1, ?2, ?3)",
                params![scid, to_sql(entry.seq)?, entry.hash],
            )?;
        }
        for (offer, seq) in spends {
            offers::spend(tx, scid, offer, *seq, now)?;
        }
        if supersede {
            offers::supersede(tx, scid, now)?;
        }
        // The inboxes and requests of keys this append ended, and the messages of a rotated-out
        // master, go with it.
        let first_seq = entries.first().map_or(head.seq, |e| e.seq);
        inbox::purge_ended(tx, chain.state(), first_seq, head.seq)?;
        // A pending event that extends an older head can no longer be appended.
        #[cfg(feature = "format-2")]
        woken.extend(self.fail_stale_pending(tx, chain, now)?);
        let signed = self.key.sign_head(scid, head.seq, &head.hash, now);
        db::put_head(tx, &signed)?;
        Ok(signed)
    }

    /// The append, with event #0 of a new log admitted by `admission`. `None` for
    /// [`Admission::VouchCheck`], which commits nothing.
    fn append_admitted(
        &self,
        scid: &str,
        req: &AppendRequest,
        body: &[u8],
        admission: Admission<'_>,
    ) -> Result<Option<SignedHead>, ApiError> {
        if req.events.is_empty() {
            return Err(ApiError::invalid(
                "malformed",
                "an append carries at least one event",
            ));
        }
        if req.events.len() > MAX_EVENTS {
            return Err(ApiError::invalid(
                "too-many-events",
                format!("an append carries at most {MAX_EVENTS} events"),
            ));
        }
        if req.vouch.is_some() && req.pow.is_some() {
            return Err(ApiError::invalid(
                "vouch-and-pow",
                "a new log carries a vouching token or a proof of work, not both",
            ));
        }
        let events = events_of(body)?;
        #[cfg(feature = "format-2")]
        self.check_events_format_2(&events)?;
        let first = &events[0];
        // The length cap: no log grows past what the readers read.
        if first.seq.saturating_add(events.len() as u64) > MAX_LOG_EVENTS {
            return Err(ApiError::invalid(
                "log-full",
                format!(
                    "a log holds at most {MAX_LOG_EVENTS} events, the most a reader pages through"
                ),
            ));
        }
        let now = self.now();

        let mut conn = self.db.lock()?;
        let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
        // The sender's authority before any replay: the first event must carry the proof of the
        // master the key index names for it (`authenticate_first`).
        if let Some(head) = SqliteChainStore::head_in(&tx, KEL, &scid.to_string())? {
            if let Admission::Vouched(_) = admission {
                // The log was created while the token was redeemed.
                return Err(ApiError::conflict(&current_head(&tx, scid)?));
            }
            if (req.vouch.is_some() || req.pow.is_some()) && first.seq == 0 {
                // A resent event #0 that the store holds is a stored event, as without a token:
                // `409` with the head, and the token is not redeemed again. The response of the
                // first append may have been lost, and the sender recovers the head from this.
                if let (Some(ours), Ok(theirs)) =
                    (db::stored_hash(&tx, scid, 0)?, event_hash(first))
                {
                    if ours == theirs {
                        return Err(ApiError::conflict(&current_head(&tx, scid)?));
                    }
                }
            }
            if req.vouch.is_some() || req.pow.is_some() {
                return Err(ApiError::invalid(
                    "malformed",
                    "a vouching token or a proof of work comes only with event #0",
                ));
            }
            if let First::Rival = self.authenticate_first(&tx, scid, &head, first)? {
                // A validly signed event at a seq the store holds, other than the stored one,
                // is a fork: the store records it (with the event, so anyone can check it) and
                // answers `409 forked`. It freezes the identity only when its signer is the
                // current master (`db::freezing_fork`). One fork is kept per signing master:
                // a further rival by the same master is answered with the recorded fork and
                // adds nothing (`authenticate_first`). Anything else is a plain conflict.
                let fork = self.record_rival(&tx, scid, first)?;
                let head = current_head(&tx, scid)?;
                tx.commit()?;
                drop(conn);
                self.changed(&[Topic::offers(scid)]);
                return Err(ApiError::forked(&head, &fork));
            }
        }
        let stored = self.held_chain(&tx, scid)?;
        let new_log = stored.is_none();

        // The continuity check, the new-log admission and the replay check. The batch steps on
        // one staged chain: for a stored log, one copy of the held fold, which each event then
        // changes in place (`Chain::appended`), so a batch costs one copy of the state whatever
        // its length and wherever it fails, and the held fold stays as it is until the commit.
        let mut chain: KelChain;
        // The claim check of each `add`, run on the staged state just before the `add` steps
        // (the state the core's `check_add` reads) and answered below in the order of the
        // checks, so no state before an event is kept.
        let mut claim_checks: Vec<Option<Result<(), ApiError>>> = Vec::with_capacity(events.len());
        let rest: &[Event];
        match stored {
            None => {
                if first.seq != 0 {
                    return Err(ApiError::not_found(format!("no log {scid}")));
                }
                if first.scid != scid {
                    return Err(ApiError::invalid(
                        "wrong-chain",
                        format!("event #0 names {}, the route {scid}", first.scid),
                    ));
                }
                chain = KelChain::genesis(&KelPolicy, first).map_err(|e| chain_error(&e))?;
                if let Admission::Open = admission {
                    admit_new_log(
                        scid,
                        req.pow.as_ref(),
                        self.settings.pow_bits,
                        self.settings.vouch_required,
                    )?;
                }
                claim_checks.push(None);
                rest = &events[1..];
            }
            Some(existing) => {
                // `authenticate_first` passed: the first event continues the stored head, signed
                // by the key that signs there, and the identity is not frozen against it.
                let head = existing.head();
                if first.seq != head.seq + 1 || first.prev.as_ref() != Some(&head.hash) {
                    return Err(ApiError::conflict(&current_head(&tx, scid)?));
                }
                // The one copy of the append: the held fold stays as it is until the commit.
                chain = KelChain::clone(&existing);
                rest = &events[..];
            }
        }
        for event in rest {
            claim_checks.push(match &event.op {
                Op::Add { offer, .. } => Some(offers::check_spend(
                    &tx,
                    scid,
                    offer,
                    chain.state(),
                    event,
                    now,
                )),
                _ => None,
            });
            check_since(event, chain.state(), now, &mut |seq| {
                if seq >= first.seq {
                    // added by this append
                    Ok(Some(now))
                } else {
                    db::stored_at(&tx, scid, seq)
                }
            })?;
            chain = chain
                .appended(&KelPolicy, event)
                .map_err(|e| chain_error(&e))?;
        }
        self.check_fold_budget(&chain, &events)?;

        // The one-key check and the claim check.
        let mut spends = Vec::new();
        let mut supersede = false;
        for (event, claim_check) in events.iter().zip(claim_checks) {
            for key in listed_keys(event) {
                if db::key_owner(&tx, key)?.is_some() {
                    return Err(ApiError::key_taken(key));
                }
            }
            match (&event.op, claim_check) {
                (Op::Add { offer, .. }, Some(checked)) => {
                    checked?;
                    spends.push((offer.clone(), event.seq));
                }
                (Op::Rotate { .. } | Op::Recover { .. }, _) => supersede = true,
                (Op::Incept { .. } | Op::Add { .. } | Op::Revoke { .. } | Op::Unlink { .. }, _)
                | (Op::Guard { .. }, _) => {}
            }
        }

        if let Admission::VouchCheck = admission {
            return Ok(None);
        }
        // The one-transaction rule: the events, the head, the key index, the feed, the spent
        // claims and the purges in one transaction.
        let entries = events
            .iter()
            .map(|e| StoredEntry::from_entry(e, now))
            .collect::<Result<Vec<_>, _>>()
            .map_err(|e| ApiError::invalid("malformed", e.to_string()))?;
        // The continuity check: `expect` is the head the request continues, read from the
        // request itself.
        let expect = match (&first.prev, first.seq) {
            (Some(prev), seq) if seq > 0 => Some(Head {
                seq: seq - 1,
                hash: prev.clone(),
            }),
            _ => None,
        };
        let head = match SqliteChainStore::append_in(
            &tx,
            KEL,
            &scid.to_string(),
            expect.as_ref(),
            &entries,
        ) {
            Ok(head) => head,
            Err(StoreError::Conflict(_)) => {
                return Err(ApiError::conflict(&current_head(&tx, scid)?))
            }
            Err(e) => return Err(e.into()),
        };
        self.fault_point(Fault::AfterEvents)?;
        if new_log {
            let admitted_by = match admission {
                Admission::Vouched(note) => {
                    vouch::put_note(&tx, scid, note, now)?;
                    "vouch"
                }
                Admission::Open => "brake",
                Admission::VouchCheck => {
                    return Err(ApiError::internal("a vouch check reached the commit"))
                }
            };
            tx.execute(
                "INSERT INTO logs (scid, created_at, admitted_by) VALUES (?1, ?2, ?3)",
                params![scid, to_sql(now)?, admitted_by],
            )?;
        }
        let mut topics = vec![Topic::offers(scid)];
        let signed = self.record_append(
            &tx,
            &chain,
            &entries,
            &head,
            Recorded {
                spends: &spends,
                supersede,
                now,
            },
            &mut topics,
        )?;
        tx.commit()?;
        // The new head's fold, held before the database lock is released, so the next request
        // checks against it (a revoked key is refused at once) with no replay.
        self.held.put(scid, Arc::new(chain));
        drop(conn);
        for event in &events {
            topics.extend(listed_keys(event).into_iter().map(Topic::key));
        }
        self.changed(&topics);
        Ok(Some(signed))
    }

    /// Writes the log of an export (`transfer.rs`) into a store that holds none of `scid`, in one
    /// transaction: `events` (seq 0 to the head) in appends of at most [`MAX_EVENTS`], each with
    /// the time the old store appended it (`appended_at`, parallel to `events`), then the head
    /// signed at `head_time`, then each of `rivals` recorded as a fork, in the order given.
    /// Every check of [`Store::append`] that decides whether the events are genuine runs as in the
    /// route: the genesis replay, the authentication of each batch's first event against the key
    /// index, the full replay of every event, the revoke's `since` against the times the old
    /// store recorded, the one-key check, and for a rival the fork rules (the signature of the
    /// master that signs at its seq, the replay on the log below its seq, one fork per master:
    /// `authenticate_unfrozen`, `competing_event`). What a replay cannot meet is replaced or
    /// skipped, because the old store already ran the check at the moment of the write:
    /// - Admission of event #0 (proof of work or a vouching token, `admit_new_log`): the old store
    ///   admitted the log, so `admitted_by` keeps what it recorded.
    /// - The clock: an event is stored at its own `appended_at` (the log page serves it), and a
    ///   revoke's `since` is checked against that time and the times of the adds, not against
    ///   the clock of the import. The head is signed at `head_time`, so it is the head the old
    ///   store signed (the signature is deterministic) when the head key is the same.
    /// - The claim check of an `add` against its offer and the offers a `rotate` supersedes:
    ///   offers are not exported, so there is none to check or end. Inbox messages are not
    ///   exported either, so no purge follows an event that ends a key.
    /// - The per-log fold budget (`check_fold_budget`): the old store enforced it at each append,
    ///   and the batches here are not its appends (a `rotate`-only append is exempt from it), so
    ///   a log it took could be refused. The length cap (`MAX_LOG_EVENTS`) stays: a reader limit.
    /// - Format 2 is not skipped: an event of format 2 is refused while `accept_format_2` is off,
    ///   and every `recover` passes `verify_recover` against the guardians' logs the store holds
    ///   (the checks a file cannot vouch for). The pending rows of the old store are written in
    ///   the same transaction, with their times.
    /// - The freeze guard of a rival (`409 forked` for a non-`rotate` while the master current at
    ///   the head has a fork): the rivals are checked against the head of the whole log, not the
    ///   head they were filed against, so a later rotation would refuse a fork the old store took.
    ///   The freeze after the import is derived from the recorded forks and the log, as in the
    ///   old store.
    ///
    /// Fails with `409 exists` when the store holds an event of `scid`.
    pub(crate) fn import_log(&self, log: &LogImport<'_>) -> Result<SignedHead, ApiError> {
        let LogImport {
            scid,
            events,
            appended_at,
            rivals,
            admitted_by,
            note,
            created_at,
            head_time,
            ..
        } = *log;
        #[cfg(feature = "format-2")]
        let pending = log.pending;
        if events.is_empty() || events.len() != appended_at.len() {
            return Err(ApiError::invalid(
                "malformed",
                "an identity has at least one event, and one appendedAt per event",
            ));
        }
        if appended_at.windows(2).any(|w| w[1] < w[0]) {
            return Err(ApiError::invalid(
                "malformed",
                "appendedAt never goes back: the old store appended the events in order",
            ));
        }
        if events.len() as u64 > MAX_LOG_EVENTS {
            return Err(ApiError::invalid(
                "log-full",
                format!("a log holds at most {MAX_LOG_EVENTS} events"),
            ));
        }
        let mut conn = self.db.lock()?;
        let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if SqliteChainStore::head_in(&tx, KEL, &scid.to_string())?.is_some() {
            return Err(ApiError::conflict_with(
                "exists",
                serde_json::json!({ "scid": scid }),
            ));
        }
        let mut chain: Option<KelChain> = None;
        for (batch, times) in events
            .chunks(MAX_EVENTS)
            .zip(appended_at.chunks(MAX_EVENTS))
        {
            let first = &batch[0];
            let genesis = chain.is_none();
            let mut staged = match chain.take() {
                None => {
                    if first.seq != 0 || first.scid != scid {
                        return Err(ApiError::invalid(
                            "wrong-chain",
                            format!(
                                "event #0 must name {scid}, it is seq {} of {}",
                                first.seq, first.scid
                            ),
                        ));
                    }
                    tx.execute(
                        "INSERT INTO logs (scid, created_at, admitted_by) VALUES (?1, ?2, ?3)",
                        params![scid, to_sql(created_at)?, admitted_by.as_str()],
                    )?;
                    KelChain::genesis(&KelPolicy, first).map_err(|e| chain_error(&e))?
                }
                Some(chain) => {
                    let head = SqliteChainStore::head_in(&tx, KEL, &scid.to_string())?
                        .ok_or_else(|| ApiError::internal(format!("log {scid} has no head")))?;
                    match self.authenticate_first(&tx, scid, &head, first)? {
                        First::Continues => chain,
                        First::Rival => {
                            return Err(ApiError::conflict(&current_head(&tx, scid)?));
                        }
                    }
                }
            };
            // The genesis replay took event #0; every other event steps on the staged chain.
            for (event, at) in batch.iter().zip(times).skip(usize::from(genesis)) {
                check_since(event, staged.state(), *at, &mut |seq| {
                    Ok(usize::try_from(seq)
                        .ok()
                        .and_then(|i| appended_at.get(i).copied()))
                })?;
                staged = staged
                    .appended(&KelPolicy, event)
                    .map_err(|e| chain_error(&e))?;
            }
            for event in batch {
                for key in listed_keys(event) {
                    if db::key_owner(&tx, key)?.is_some() {
                        return Err(ApiError::key_taken(key));
                    }
                }
            }
            let entries = batch
                .iter()
                .zip(times)
                .map(|(e, at)| StoredEntry::from_entry(e, *at))
                .collect::<Result<Vec<_>, _>>()
                .map_err(|e| ApiError::invalid("malformed", e.to_string()))?;
            let expect = batch[0]
                .prev
                .as_ref()
                .filter(|_| batch[0].seq > 0)
                .map(|prev| Head {
                    seq: batch[0].seq - 1,
                    hash: prev.clone(),
                });
            match SqliteChainStore::append_in(
                &tx,
                KEL,
                &scid.to_string(),
                expect.as_ref(),
                &entries,
            ) {
                Ok(_) => {}
                Err(StoreError::Conflict(_)) => {
                    return Err(ApiError::conflict(&current_head(&tx, scid)?))
                }
                Err(e) => return Err(e.into()),
            }
            db::put_keys(&tx, staged.state())?;
            for entry in &entries {
                tx.execute(
                    "INSERT INTO feed (scid, seq, hash) VALUES (?1, ?2, ?3)",
                    params![scid, to_sql(entry.seq)?, entry.hash],
                )?;
            }
            chain = Some(staged);
        }
        let chain = chain.ok_or_else(|| ApiError::internal("no batch"))?;
        #[cfg(feature = "format-2")]
        {
            self.check_import_format_2(&tx, &chain, events, pending)?;
            self.import_pending(&tx, scid, pending)?;
        }
        let head = chain.head();
        let signed = self.key.sign_head(scid, head.seq, &head.hash, head_time);
        db::put_head(&tx, &signed)?;
        if let Some(note) = note {
            // Only a note that verifies under the keys known here: an exported note is data of
            // the old file, and a note the store does not pass would read as `vouched: false`.
            if vouch::note_vouches(note, &did_of(scid), &self.vouch_keys_known()) {
                vouch::put_note(&tx, scid, note, created_at)?;
            } else {
                eprintln!(
                    "identity-store: the note of {scid} does not verify under the known vouching \
                     keys (VOUCH_KEYS); the log is imported without it"
                );
            }
        }
        for rival in rivals {
            let head = SqliteChainStore::head_in(&tx, KEL, &scid.to_string())?
                .ok_or_else(|| ApiError::internal(format!("log {scid} has no head")))?;
            match self.authenticate_unfrozen(&tx, scid, &head, rival) {
                Ok(First::Rival) => {
                    self.record_rival(&tx, scid, rival)?;
                }
                Ok(First::Continues) => {
                    return Err(ApiError::invalid(
                        "malformed",
                        "a rival event continues the log instead of competing with it",
                    ))
                }
                Err(e) => return Err(e),
            }
        }
        tx.commit()?;
        self.held.put(scid, Arc::new(chain));
        drop(conn);
        self.changed(&[Topic::offers(scid)]);
        Ok(signed)
    }

    /// `GET /v1/logs/{scid}?from=`: at most 256 events from `from`, with the signed head.
    pub fn log_page(&self, scid: &str, from: u64) -> Result<Option<LogPage>, ApiError> {
        let conn = self.db.lock()?;
        let Some(head) = db::signed_head(&conn, scid)? else {
            return Ok(None);
        };
        let rows = db::events_from(&conn, scid, from, PAGE_EVENTS)?;
        let (events, appended_at) = rows.into_iter().unzip();
        let note = vouch::stored_note(&conn, scid)?;
        // `vouched` is the store's reading of the note under the keys it knows (`vouch.rs`); a
        // reader with its own trusted keys checks `note` itself.
        let trusted = self.vouch_keys_known();
        let vouched = note
            .as_ref()
            .is_some_and(|n| vouch::note_vouches(n, &did_of(scid), &trusted));
        Ok(Some(LogPage {
            events,
            appended_at,
            head,
            note,
            vouched,
        }))
    }

    /// `GET /v1/heads/{scid}`.
    pub fn head(&self, scid: &str) -> Result<Option<SignedHead>, ApiError> {
        let conn = self.db.lock()?;
        db::signed_head(&conn, scid)
    }

    /// `GET /v1/keys/{multikey}` without waiting.
    pub fn key_entry(&self, multikey: &str) -> Result<Option<KeyIndexEntry>, ApiError> {
        let conn = self.db.lock()?;
        db::key_entry(&conn, multikey)
    }
}

#[cfg(test)]
mod op_tests {
    use super::*;
    use ad4m_identity_core::{GuardianPolicy, Op};

    fn recover(next: &str) -> Op {
        Op::Recover {
            policy: GuardianPolicy {
                guardians: Vec::new(),
                threshold: 1,
                delay_s: 0,
                salt: String::new(),
            },
            new_master: "z6Mk".into(),
            next: next.into(),
            approvals: Vec::new(),
            unlink: Vec::new(),
        }
    }

    #[test]
    fn a_recover_adds_a_master_whose_next_commitment_the_fork_check_reads() {
        assert_eq!(
            next_commitment_of(recover("Qmnext")),
            Some(Some("Qmnext".to_string()))
        );
        let rotate = Op::Rotate {
            master: "z6Mk".into(),
            salt: String::new(),
            next: None,
            unlink: Vec::new(),
            recovery: None,
        };
        assert_eq!(next_commitment_of(rotate), Some(None));
        let guard = Op::Guard {
            recovery: "Qmpolicy".into(),
        };
        assert_eq!(next_commitment_of(guard), None);
    }
}
