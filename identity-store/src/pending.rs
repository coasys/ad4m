//! Pending events: a `guard` or a `recover` of key log format 2 waits in the store for a delay
//! before the store appends it, so the owner can answer (`identity-store/AGENTS.md`, "Pending
//! events"; design: the plan "social recovery", decisions of 2026-12-07).
//!
//! - **Accept** (`POST /v1/logs/{scid}/pending`, the event as body). The event must extend the
//!   head of the stored log and replay on it (a `guard` carries the proof of the current master
//!   key, a `recover` the proof of the new master and the guardians' approvals). A `recover`
//!   also passes [`verify_recovers_from`] for its own seq, against the logs of the guardians
//!   that approved it (earlier `recover`s were checked when they were appended). The store holds
//!   a `guard` for `change_delay_s`, a `recover` for the delay of its policy cut to
//!   `min_recover_delay_s` to `max_recover_delay_s` (cut, not refused: the policy and its delay
//!   are fixed in the log before the store sees them, so a refusal would strand a recovery
//!   whose policy was made under other limits). A frozen log (a fork) takes neither.
//! - **The guardian's head.** `verify_recover` accepts a guardian key that ended after the head
//!   the approval names, so that an old `recover` stays valid. A thief holding a guardian's key
//!   can name an old head of the guardian's log, from before the guardian revoked the key. The
//!   store therefore also asks the guardian's log at its head now ([`CurrentGuardians`]): the
//!   key must be listed at the named head and still valid at the head the store holds. The
//!   sweep asks again when the delay has passed.
//! - **Cancel** (`POST /v1/logs/{scid}/pending/{id}/cancel`): a signed store request by the
//!   current master key, which takes effect at once. A device key is refused.
//! - **Sweep** ([`Store::sweep_pending`], run by [`Store::sweep`]): appends each event whose
//!   time has come, in one transaction with the head, the key index, the feed and the notices,
//!   after replaying it and checking its approvals again. An append of any other event first
//!   makes every pending event of the log `failed` (each names the head it extends), in the
//!   transaction of that append (`Store::record_append`).
//! - **Notices**: every device key valid at the head gets a sealed [`InboxBody::PendingNotice`]
//!   when an event is accepted, appended, cancelled or failed. The store holds no master key,
//!   so it signs the notice with its store key (`StoreKey::sign_notice`); a reader checks it
//!   against the store keys it trusts (`check_notice`). A notice is a hint: the device reads the
//!   list to learn the truth.

use std::collections::BTreeMap;
use std::sync::Arc;

use ad4m_hash_chain::store::{SqliteChainStore, StoreError, StoredEntry};
use ad4m_hash_chain::Head;
use ad4m_identity_core::inbox::{seal, InboxAddress, InboxBody, JOINED_TTL_S};
use ad4m_identity_core::{
    did_of, event_hash, scid_of, verify_recover, verify_recovers_from, Approval, ChainLookup,
    Event, FoldError, FormatError, GuardianHead, KelChain, KelPolicy, KeyListing, LogLookup,
    LookupError, Op, FORMAT,
};
use rusqlite::{params, Connection, OptionalExtension, TransactionBehavior};
use serde::{Deserialize, Serialize};
use serde_json::json;

use crate::db::{self, from_sql, to_sql, KEL};
use crate::error::ApiError;
use crate::log::{chain_error, current_head, parse_event, Recorded};
use crate::request::{Incoming, SignedTx, Signer};
use crate::{inbox, limits, Fault, Store, Topic};

/// How long the store keeps a pending event that ended (appended, cancelled or failed) in its
/// list, in seconds.
pub const KEEP_ENDED_S: u64 = 30 * 86_400;

/// Which event waits.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum PendingKind {
    Guard,
    Recover,
}

impl PendingKind {
    pub fn as_str(self) -> &'static str {
        match self {
            PendingKind::Guard => "guard",
            PendingKind::Recover => "recover",
        }
    }

    fn parse(text: &str) -> Option<PendingKind> {
        match text {
            "guard" => Some(PendingKind::Guard),
            "recover" => Some(PendingKind::Recover),
            _ => None,
        }
    }
}

/// Where a pending event stands.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum PendingState {
    /// Held until `dueAtMs`.
    Pending,
    /// The store appended it to the log.
    Appended,
    /// The master key cancelled it.
    Cancelled,
    /// The store could not append it: another event came first, or a check failed again.
    Failed,
}

impl PendingState {
    pub fn as_str(self) -> &'static str {
        match self {
            PendingState::Pending => "pending",
            PendingState::Appended => "appended",
            PendingState::Cancelled => "cancelled",
            PendingState::Failed => "failed",
        }
    }

    fn parse(text: &str) -> Option<PendingState> {
        match text {
            "pending" => Some(PendingState::Pending),
            "appended" => Some(PendingState::Appended),
            "cancelled" => Some(PendingState::Cancelled),
            "failed" => Some(PendingState::Failed),
            _ => None,
        }
    }
}

/// An event that waits in the store.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PendingEvent {
    /// The hash of the event.
    pub id: String,
    /// The identity, bare.
    pub scid: String,
    pub kind: PendingKind,
    /// The event as posted. It names the head it extends in `prev`.
    pub event: Event,
    /// The store's clock when it accepted the event, in unix milliseconds.
    pub accepted_at_ms: u64,
    /// When the store appends the event, in unix milliseconds.
    pub due_at_ms: u64,
    pub state: PendingState,
    /// Why a `failed` event failed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<String>,
}

const COLUMNS: &str = "id, scid, kind, event, accepted_at, due_at, state, reason";

type Raw = (
    String,
    String,
    String,
    String,
    i64,
    i64,
    String,
    Option<String>,
);

fn raw_of(r: &rusqlite::Row<'_>) -> rusqlite::Result<Raw> {
    Ok((
        r.get(0)?,
        r.get(1)?,
        r.get(2)?,
        r.get(3)?,
        r.get(4)?,
        r.get(5)?,
        r.get(6)?,
        r.get(7)?,
    ))
}

fn pending_of(raw: Raw) -> Result<PendingEvent, ApiError> {
    let (id, scid, kind, event, accepted_at, due_at, state, reason) = raw;
    let damaged = |what: &str| ApiError::internal(format!("pending row {id}: bad {what}"));
    Ok(PendingEvent {
        kind: PendingKind::parse(&kind).ok_or_else(|| damaged("kind"))?,
        event: Event::from_json_text(&event).map_err(|_| damaged("event"))?,
        state: PendingState::parse(&state).ok_or_else(|| damaged("state"))?,
        accepted_at_ms: from_sql(accepted_at),
        due_at_ms: from_sql(due_at),
        id,
        scid,
        reason,
    })
}

fn read_row(conn: &Connection, id: &str) -> Result<Option<PendingEvent>, ApiError> {
    conn.query_row(
        &format!("SELECT {COLUMNS} FROM pending WHERE id = ?1"),
        params![id],
        raw_of,
    )
    .optional()?
    .map(pending_of)
    .transpose()
}

fn rows_of(
    conn: &Connection,
    scid: &str,
    only: Option<PendingState>,
) -> Result<Vec<PendingEvent>, ApiError> {
    let mut stmt = conn.prepare_cached(&format!(
        "SELECT {COLUMNS} FROM pending WHERE scid = ?1 AND (?2 IS NULL OR state = ?2)
         ORDER BY accepted_at, id"
    ))?;
    let raws = stmt
        .query_map(params![scid, only.map(PendingState::as_str)], raw_of)?
        .collect::<Result<Vec<_>, _>>()?;
    raws.into_iter().map(pending_of).collect()
}

/// Ends the pending row `row` in `state` at `now` (seconds). Only a row that still waits ends.
fn end_row(
    conn: &Connection,
    row: &mut PendingEvent,
    state: PendingState,
    reason: Option<String>,
    now: u64,
) -> Result<(), ApiError> {
    conn.execute(
        "UPDATE pending SET state = ?2, reason = ?3, ended_at = ?4 WHERE id = ?1 AND state = 'pending'",
        params![
            row.id,
            state.as_str(),
            reason,
            to_sql(now.saturating_mul(1000))?
        ],
    )?;
    row.state = state;
    row.reason = reason;
    Ok(())
}

/// The refusal of an event of format 2 while the store does not accept it: the answer of a
/// store that does not know the format.
fn format_2_off(event: &Event) -> ApiError {
    let refused = FormatError::Version {
        format: event.format.clone(),
        seq: Some(event.seq),
    };
    ApiError::invalid(refused.name(), refused.to_string())
}

/// The guardians' logs the store holds, asked for the approvals of one `recover`. The plain
/// lookup answers for the key at the head the approval names (a key that ended after it still
/// counts, so an old `recover` stays valid). For an approval of the `recover` that is checked
/// now, the key must also be valid at the head of the guardian's log the store holds: a thief
/// with a guardian's key cannot name a head from before the guardian revoked it. Approvals of
/// older `recover`s of the same log are not asked: the store checked them at their append.
struct CurrentGuardians<'a> {
    logs: &'a BTreeMap<String, KelChain>,
    inner: ChainLookup<'a>,
    checking: &'a [Approval],
}

impl LogLookup for CurrentGuardians<'_> {
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: &GuardianHead,
    ) -> Result<KeyListing, LookupError> {
        let named = self.inner.key_listed(did, key_id, at_head)?;
        let checked_now = self
            .checking
            .iter()
            .any(|a| a.guardian == did && a.key_id == key_id && a.head == *at_head);
        if !checked_now || !matches!(named, KeyListing::Valid { .. }) {
            return Ok(named);
        }
        let Some(chain) = self.logs.get(did) else {
            return Ok(KeyListing::LogUnavailable);
        };
        let head = chain.head();
        let current = GuardianHead {
            seq: head.seq,
            hash: head.hash,
        };
        Ok(match self.inner.key_listed(did, key_id, &current)? {
            KeyListing::Valid { .. } => named,
            ended => ended,
        })
    }
}

/// How long the store holds `event`, in seconds.
fn kind_of(event: &Event) -> Result<PendingKind, ApiError> {
    match event.op {
        Op::Guard { .. } => Ok(PendingKind::Guard),
        Op::Recover { .. } => Ok(PendingKind::Recover),
        _ => Err(ApiError::invalid(
            "not-pending",
            "only a guard or a recover waits in the store: other events go to /v1/logs/{scid}/events",
        )),
    }
}

/// One row of the `pending` table as an export carries it, so that a store moved by export
/// and import keeps its pending events and their times.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct ExportedPending {
    /// The hash of the event.
    pub id: String,
    pub kind: PendingKind,
    pub event: Event,
    pub accepted_at_ms: u64,
    pub due_at_ms: u64,
    pub state: PendingState,
    pub reason: Option<String>,
    /// When the row ended, in unix seconds; absent while it waits.
    pub ended_at: Option<u64>,
}

/// The pending rows of identity `scid` in the database `conn`, for an export. A database from
/// before the `pending` table existed has none.
pub(crate) fn export_pending(
    conn: &Connection,
    scid: &str,
) -> Result<Vec<ExportedPending>, String> {
    let has_table: bool = conn
        .query_row(
            "SELECT EXISTS (SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'pending')",
            [],
            |r| r.get(0),
        )
        .map_err(|e| format!("reading tables: {e}"))?;
    if !has_table {
        return Ok(Vec::new());
    }
    let read = |e: rusqlite::Error| format!("reading pending events of {scid}: {e}");
    let mut stmt = conn
        .prepare(
            "SELECT id, kind, event, accepted_at, due_at, state, reason, ended_at FROM pending
             WHERE scid = ?1 ORDER BY accepted_at, id",
        )
        .map_err(read)?;
    let raws = stmt
        .query_map(params![scid], |r| {
            Ok((
                r.get::<_, String>(0)?,
                r.get::<_, String>(1)?,
                r.get::<_, String>(2)?,
                r.get::<_, i64>(3)?,
                r.get::<_, i64>(4)?,
                r.get::<_, String>(5)?,
                r.get::<_, Option<String>>(6)?,
                r.get::<_, Option<i64>>(7)?,
            ))
        })
        .map_err(read)?;
    let mut rows = Vec::new();
    for raw in raws {
        let (id, kind, event, accepted_at, due_at, state, reason, ended_at) = raw.map_err(read)?;
        let damaged = |what: &str| format!("pending row {id} of {scid}: bad {what}");
        rows.push(ExportedPending {
            kind: PendingKind::parse(&kind).ok_or_else(|| damaged("kind"))?,
            event: Event::from_json_text(&event).map_err(|_| damaged("event"))?,
            state: PendingState::parse(&state).ok_or_else(|| damaged("state"))?,
            accepted_at_ms: from_sql(accepted_at),
            due_at_ms: from_sql(due_at),
            reason,
            ended_at: ended_at.map(from_sql),
            id,
        });
    }
    Ok(rows)
}

impl Store {
    /// Whether the store takes key log format 2: the one place `Settings::accept_format_2` is
    /// read.
    pub(crate) fn accepts_format_2(&self) -> bool {
        self.settings.accept_format_2
    }

    /// The checks of an import of the log `chain` that holds `events` and the pending rows
    /// `pending`, in the transaction `conn` of the import. An event of format 2 while the store
    /// does not accept it is refused as a store that does not know the format refuses it. Every
    /// `recover` of the log passes [`verify_recover`] against the guardians' logs the store
    /// holds: the old store checked each when it appended it, but an import takes a file, and a
    /// file is no store. A `recover` whose guardian logs are missing is refused with
    /// `GuardianLogUnavailable`; `transfer::import` puts the log of a guardian first.
    pub(crate) fn check_import_format_2(
        &self,
        conn: &Connection,
        chain: &KelChain,
        events: &[Event],
        pending: &[ExportedPending],
    ) -> Result<(), ApiError> {
        if !self.accepts_format_2() {
            let found = events
                .iter()
                .chain(pending.iter().map(|row| &row.event))
                .find(|e| e.format != FORMAT);
            if let Some(event) = found {
                return Err(format_2_off(event));
            }
        }
        let mut logs = BTreeMap::new();
        for recover in &chain.state().recovers {
            for approval in &recover.approvals {
                if logs.contains_key(&approval.guardian) {
                    continue;
                }
                let held = match scid_of(&approval.guardian) {
                    Some(scid) => self.held_chain(conn, scid)?,
                    None => None,
                };
                if let Some(held) = held {
                    logs.insert(approval.guardian.clone(), KelChain::clone(&held));
                }
            }
        }
        verify_recover(chain, &ChainLookup::new(&logs))
            .map_err(|refused| ApiError::invalid(refused.name(), refused.to_string()))
    }

    /// Writes the pending rows of an import of `scid` in the import's transaction `conn`. Each
    /// row must belong to the log, carry the hash of its event as its id, be of the kind its
    /// event has, and hold times in order. Rows keep their state: a waiting row is swept at its
    /// time like any other, and replays against the head then.
    pub(crate) fn import_pending(
        &self,
        conn: &Connection,
        scid: &str,
        rows: &[ExportedPending],
    ) -> Result<(), ApiError> {
        let bad = |id: &str, why: &str| {
            ApiError::invalid("malformed", format!("pending event {id} of {scid}: {why}"))
        };
        for row in rows {
            let id = &row.id;
            if row.event.scid != scid {
                return Err(bad(id, "it names another log"));
            }
            let hash = event_hash(&row.event).map_err(|e| bad(id, &e.to_string()))?;
            if &hash != id {
                return Err(bad(id, "the id is not the hash of the event"));
            }
            if kind_of(&row.event)? != row.kind {
                return Err(bad(id, "the kind is not the kind of the event"));
            }
            if row.due_at_ms < row.accepted_at_ms {
                return Err(bad(id, "it is due before it was accepted"));
            }
            let ended = row.state != PendingState::Pending;
            if ended != row.ended_at.is_some() {
                return Err(bad(id, "endedAt is set exactly when the event ended"));
            }
            let event_text =
                serde_json::to_string(&row.event).map_err(|e| ApiError::internal(e.to_string()))?;
            conn.execute(
                "INSERT INTO pending (id, scid, kind, event, seq, accepted_at, due_at, state, reason, ended_at)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10)",
                params![
                    id,
                    scid,
                    row.kind.as_str(),
                    event_text,
                    to_sql(row.event.seq)?,
                    to_sql(row.accepted_at_ms)?,
                    to_sql(row.due_at_ms)?,
                    row.state.as_str(),
                    row.reason,
                    row.ended_at.map(to_sql).transpose()?,
                ],
            )?;
        }
        Ok(())
    }

    /// The refusals of `POST /v1/logs/{scid}/events` for format 2: an event of format 2 while
    /// the store does not accept it answers as a store that does not know the format; a `guard`
    /// or `recover` never appends here, it waits (`POST /v1/logs/{scid}/pending`).
    pub(crate) fn check_events_format_2(&self, events: &[Event]) -> Result<(), ApiError> {
        if !self.accepts_format_2() {
            if let Some(event) = events.iter().find(|e| e.format != FORMAT) {
                return Err(format_2_off(event));
            }
        }
        if events
            .iter()
            .any(|e| matches!(e.op, Op::Guard { .. } | Op::Recover { .. }))
        {
            return Err(ApiError::invalid(
                "pending-only",
                "a guard or a recover waits in the store: post it to /v1/logs/{scid}/pending",
            ));
        }
        Ok(())
    }

    /// How long the store holds `event` before it appends it, in seconds.
    fn hold_s(&self, event: &Event) -> u64 {
        match &event.op {
            Op::Recover { policy, .. } => policy
                .delay_s
                .max(self.settings.min_recover_delay_s)
                .min(self.settings.max_recover_delay_s),
            _ => self.settings.change_delay_s,
        }
    }

    /// The guardians' logs the store holds, for the approvals of `event` (the `recover` at the head
    /// of `chain`), and the check of those approvals. An earlier `recover` of the log was checked
    /// when the store appended it, so its guardians' logs are not needed.
    fn check_approvals(
        &self,
        conn: &Connection,
        chain: &KelChain,
        event: &Event,
    ) -> Result<Result<(), FoldError>, ApiError> {
        let Op::Recover { approvals, .. } = &event.op else {
            return Ok(Ok(()));
        };
        let mut logs = BTreeMap::new();
        for approval in approvals {
            if logs.contains_key(&approval.guardian) {
                continue;
            }
            let held = match scid_of(&approval.guardian) {
                Some(scid) => self.held_chain(conn, scid)?,
                None => None,
            };
            if let Some(held) = held {
                logs.insert(approval.guardian.clone(), KelChain::clone(&held));
            }
        }
        let lookup = CurrentGuardians {
            logs: &logs,
            inner: ChainLookup::new(&logs),
            checking: approvals,
        };
        Ok(verify_recovers_from(chain, event.seq, &lookup))
    }

    /// `POST /v1/logs/{scid}/pending`: the store accepts a `guard` or a `recover` and holds it.
    /// `body` is the event. A repeat of an event that still waits answers the same pending
    /// event. Every check runs before anything is written; the pending row, the bucket and the
    /// notices are written in one transaction.
    pub fn accept_pending(&self, scid: &str, body: &[u8]) -> Result<PendingEvent, ApiError> {
        let text =
            std::str::from_utf8(body).map_err(|e| ApiError::invalid("malformed", e.to_string()))?;
        let event = parse_event(text)?;
        if !self.accepts_format_2() {
            return Err(format_2_off(&event));
        }
        let kind = kind_of(&event)?;
        if event.scid != scid {
            return Err(ApiError::invalid(
                "wrong-chain",
                format!("the event names {}, the route {scid}", event.scid),
            ));
        }
        let id = event_hash(&event).map_err(|e| ApiError::invalid(e.name(), e.to_string()))?;
        let mut conn = self.db.lock()?;
        let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let now = self.now();
        let chain = self
            .held_chain(&tx, scid)?
            .ok_or_else(|| ApiError::not_found(format!("no log {scid}")))?;
        if let Some(fork) = db::freezing_fork(&tx, scid, &chain)? {
            return Err(ApiError::forked(&current_head(&tx, scid)?, &fork));
        }
        let head = chain.head();
        if event.seq != head.seq + 1 || event.prev.as_ref() != Some(&head.hash) {
            return Err(ApiError::conflict(&current_head(&tx, scid)?));
        }
        if let Some(held) = read_row(&tx, &id)? {
            if held.state == PendingState::Pending {
                return Ok(held);
            }
            // The head did not move since a cancelled event was posted: it may wait again.
            tx.execute("DELETE FROM pending WHERE id = ?1", params![id])?;
        }
        let staged = KelChain::clone(&chain)
            .appended(&KelPolicy, &event)
            .map_err(|e| chain_error(&e))?;
        if let Op::Recover { new_master, .. } = &event.op {
            if db::key_owner(&tx, new_master)?.is_some() {
                return Err(ApiError::key_taken(new_master));
            }
        }
        self.check_fold_budget(&staged, std::slice::from_ref(&event))?;
        if let Err(refused) = self.check_approvals(&tx, &staged, &event)? {
            return Err(ApiError::invalid(refused.name(), refused.to_string()));
        }
        let (waiting, first_due): (i64, Option<i64>) = tx.query_row(
            "SELECT COUNT(*), MIN(due_at) FROM pending WHERE scid = ?1 AND state = 'pending'",
            params![scid],
            |r| Ok((r.get(0)?, r.get(1)?)),
        )?;
        if waiting >= i64::from(self.settings.max_pending_per_identity) {
            let retry = first_due
                .map(|due| from_sql(due) / 1000)
                .map_or(60, |due| due.saturating_sub(now));
            return Err(ApiError::rate_limited("identity", retry.max(1)));
        }
        limits::take_pending_post(&tx, &self.settings, scid, now)?;
        let hold = self.hold_s(&event);
        let mut row = PendingEvent {
            id,
            scid: scid.to_string(),
            kind,
            event,
            accepted_at_ms: now.saturating_mul(1000),
            due_at_ms: now.saturating_add(hold).saturating_mul(1000),
            state: PendingState::Pending,
            reason: None,
        };
        let event_text =
            serde_json::to_string(&row.event).map_err(|e| ApiError::internal(e.to_string()))?;
        tx.execute(
            "INSERT INTO pending (id, scid, kind, event, seq, accepted_at, due_at, state)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, 'pending')",
            params![
                row.id,
                scid,
                kind.as_str(),
                event_text,
                to_sql(row.event.seq)?,
                to_sql(row.accepted_at_ms)?,
                to_sql(row.due_at_ms)?,
            ],
        )?;
        row.state = PendingState::Pending;
        let topics = self.notify(&tx, &chain, &row, now)?;
        tx.commit()?;
        drop(conn);
        self.changed(&topics);
        Ok(row)
    }

    /// `GET /v1/logs/{scid}/pending`: every pending event of the identity that the store still
    /// lists (the waiting ones and the ones that ended in the last [`KEEP_ENDED_S`]), to a
    /// signed request by any key of the identity.
    pub fn list_pending(
        &self,
        scid: &str,
        incoming: &Incoming<'_>,
    ) -> Result<Vec<PendingEvent>, ApiError> {
        let did = did_of(scid);
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        self.verify_request_in(&tx, incoming, Some(&did), Signer::AnyKey)?;
        let rows = rows_of(&tx, scid, None)?;
        tx.commit()?;
        Ok(rows)
    }

    /// `POST /v1/logs/{scid}/pending/{id}/cancel`: the current master key cancels a pending
    /// event, with a signed store request (its path holds the id). A device key is refused.
    pub fn cancel_pending(
        &self,
        scid: &str,
        id: &str,
        incoming: &Incoming<'_>,
    ) -> Result<PendingEvent, ApiError> {
        let did = did_of(scid);
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        let now = self.now();
        let verified = self.verify_request_in(&tx, incoming, Some(&did), Signer::Master)?;
        self.checked();
        let mut row = read_row(&tx, id)?
            .filter(|row| row.scid == scid)
            .ok_or_else(|| ApiError::not_found("no such pending event"))?;
        if row.state != PendingState::Pending {
            return Err(ApiError::conflict_with(
                "not-pending",
                json!({ "state": row.state }),
            ));
        }
        end_row(&tx, &mut row, PendingState::Cancelled, None, now)?;
        let topics = self.notify(&tx, &verified.chain, &row, now)?;
        tx.commit()?;
        drop(conn);
        self.changed(&topics);
        Ok(row)
    }

    /// Appends every pending event whose time has come. Answers how many ended (appended or
    /// failed). A pending event that cannot be read or appended for a store failure stays
    /// pending for the next sweep; the first such failure is the answer once the others ran.
    pub fn sweep_pending(&self) -> Result<usize, ApiError> {
        let now = self.now();
        let due: Vec<String> = {
            let conn = self.db.lock()?;
            conn.execute(
                "DELETE FROM pending WHERE state <> 'pending' AND ended_at <= ?1",
                params![to_sql(
                    now.saturating_sub(KEEP_ENDED_S).saturating_mul(1000)
                )?],
            )?;
            let mut stmt = conn.prepare_cached(
                "SELECT id FROM pending WHERE state = 'pending' AND due_at <= ?1 ORDER BY due_at, id",
            )?;
            let ids = stmt
                .query_map(params![to_sql(now.saturating_mul(1000))?], |r| r.get(0))?
                .collect::<Result<_, _>>()?;
            ids
        };
        let mut ended = 0;
        let mut failure = None;
        for id in due {
            match self.append_pending(&id) {
                Ok(true) => ended += 1,
                Ok(false) => {}
                Err(e) => failure = failure.or(Some(e)),
            }
        }
        failure.map_or(Ok(ended), Err)
    }

    /// The sweep of one pending event: replays it on the stored head and checks its approvals
    /// again, then appends it in the transaction that marks it appended, or marks it failed
    /// with the reason. `false` when the event no longer waits or is not due.
    fn append_pending(&self, id: &str) -> Result<bool, ApiError> {
        let mut conn = self.db.lock()?;
        let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
        // Read once the write lock is held: a cancel or an append that came first counts.
        let now = self.now();
        let Some(mut row) = read_row(&tx, id)? else {
            return Ok(false);
        };
        if row.state != PendingState::Pending || row.due_at_ms > now.saturating_mul(1000) {
            return Ok(false);
        }
        let scid = row.scid.clone();
        let chain = self
            .held_chain(&tx, &scid)?
            .ok_or_else(|| ApiError::internal(format!("pending event of unknown log {scid}")))?;
        let judged = self.judge(&tx, &chain, &row.event)?;
        let staged = match judged {
            Ok(staged) => staged,
            Err(reason) => {
                end_row(&tx, &mut row, PendingState::Failed, Some(reason), now)?;
                let topics = self.notify(&tx, &chain, &row, now)?;
                tx.commit()?;
                drop(conn);
                self.changed(&topics);
                return Ok(true);
            }
        };
        // A second process appending now waits for this transaction's lock.
        self.checked();
        let entries = [StoredEntry::from_entry(&row.event, now)
            .map_err(|e| ApiError::internal(e.to_string()))?];
        let expect = Head {
            seq: row.event.seq - 1,
            hash: chain.head().hash,
        };
        let head =
            match SqliteChainStore::append_in(&tx, KEL, &scid.to_string(), Some(&expect), &entries)
            {
                Ok(head) => head,
                Err(StoreError::Conflict(_)) => {
                    return Err(ApiError::internal(format!(
                        "the head of {scid} moved under the sweep's transaction"
                    )))
                }
                Err(e) => return Err(e.into()),
            };
        self.fault_point(Fault::AfterEvents)?;
        // Marked before the append is recorded: the record fails the events still waiting.
        end_row(&tx, &mut row, PendingState::Appended, None, now)?;
        let mut topics = vec![Topic::offers(&scid)];
        if let Op::Recover { new_master, .. } = &row.event.op {
            topics.push(Topic::key(new_master));
        }
        self.record_append(
            &tx,
            &staged,
            &entries,
            &head,
            Recorded {
                spends: &[],
                supersede: row.kind == PendingKind::Recover,
                now,
            },
            &mut topics,
        )?;
        topics.extend(self.notify(&tx, &staged, &row, now)?);
        tx.commit()?;
        self.held.put(&scid, Arc::new(staged));
        drop(conn);
        self.changed(&topics);
        Ok(true)
    }

    /// The checks of an append of a pending `event` to the stored log `chain`: the head is still
    /// the one it extends, the log is not frozen, it replays, its new master key is in no log,
    /// and a `recover`'s approvals hold against the guardians' logs now. `Ok(Ok(chain))` is the
    /// log with the event appended; `Ok(Err(reason))` is a refusal that fails the event.
    fn judge(
        &self,
        conn: &Connection,
        chain: &KelChain,
        event: &Event,
    ) -> Result<Result<KelChain, String>, ApiError> {
        let head = chain.head();
        if event.seq != head.seq + 1 || event.prev.as_ref() != Some(&head.hash) {
            return Ok(Err(
                "another event was appended before the delay ended".to_string()
            ));
        }
        if db::freezing_fork(conn, chain.id(), chain)?.is_some() {
            return Ok(Err("the identity is frozen by a fork".to_string()));
        }
        let staged = match KelChain::clone(chain).appended(&KelPolicy, event) {
            Ok(staged) => staged,
            Err(e) => return Ok(Err(format!("the event no longer replays: {e}"))),
        };
        if let Op::Recover { new_master, .. } = &event.op {
            if db::key_owner(conn, new_master)?.is_some() {
                return Ok(Err(format!("the new master key {new_master} is in a log")));
            }
        }
        Ok(self
            .check_approvals(conn, &staged, event)?
            .map_err(|e| e.to_string())
            .map(|()| staged))
    }

    /// Fails every pending event of the log `chain` ends at: an event appended now moved the
    /// head, and each names the head it extended. Writes the notices; answers the inboxes to
    /// wake once the transaction has committed.
    pub(crate) fn fail_stale_pending(
        &self,
        conn: &Connection,
        chain: &KelChain,
        now: u64,
    ) -> Result<Vec<Topic>, ApiError> {
        let mut topics = Vec::new();
        for mut row in rows_of(conn, chain.id(), Some(PendingState::Pending))? {
            end_row(
                conn,
                &mut row,
                PendingState::Failed,
                Some("another event was appended before the delay ended".to_string()),
                now,
            )?;
            topics.extend(self.notify(conn, chain, &row, now)?);
        }
        Ok(topics)
    }

    /// Writes a notice of `row`'s state to every device key valid at the head of `chain` (not
    /// a bot or sign-in key, and with an encryption key), none to a key that ended. The inboxes
    /// to wake once the transaction has committed.
    fn notify(
        &self,
        conn: &Connection,
        chain: &KelChain,
        row: &PendingEvent,
        now: u64,
    ) -> Result<Vec<Topic>, ApiError> {
        let state = chain.state();
        let head = chain.head();
        let mut topics = Vec::new();
        for record in state.keys.values() {
            let Some(enc) = &record.enc else { continue };
            if record.bot || record.sign_in || !state.key_valid_at(&record.id, head.seq) {
                continue;
            }
            let body = InboxBody::PendingNotice {
                scid: row.scid.clone(),
                id: row.id.clone(),
                kind: row.kind.as_str().to_string(),
                state: row.state.as_str().to_string(),
                due_at_ms: row.due_at_ms,
            };
            let payload = self
                .key
                .sign_notice(record.sign.clone(), body, now, &head)
                .map_err(|e| ApiError::internal(e.to_string()))?;
            let address = InboxAddress::Joined {
                scid: row.scid.clone(),
                key_id: record.id.clone(),
            };
            let sealed = seal(enc, &address, None, &payload, &mut rand::rngs::OsRng)
                .map_err(|e| ApiError::internal(e.to_string()))?;
            inbox::put_store_notice(
                conn,
                &row.scid,
                &record.id,
                &sealed,
                now,
                now.saturating_add(JOINED_TTL_S),
            )?;
            topics.push(Topic::inbox(&address.text()));
        }
        Ok(topics)
    }
}
