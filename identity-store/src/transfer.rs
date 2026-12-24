//! `identity-store export` and `identity-store import`: moving every identity from one store
//! database to another, for example across a change of schema that a new build cannot read
//! (the store has no migrations).
//!
//! A log is self-certifying: every event carries its signatures and the DID names no host. So
//! an identity moves by replaying its data, and the new build checks it under its own rules.
//! `export` reads the database file directly and streams NDJSON, one line per identity
//! ([`ExportedIdentity`]), then one line per `did:key` agent record ([`ExportedKeyAgent`]).
//! `import` reads those lines and writes each through the functions the HTTP routes use
//! ([`Store::import_log`], [`Store::import_agent`], [`Store::import_record`]), each of which
//! documents the checks of a new write that a replay cannot meet and what replaces them.
//!
//! A vouching note travels with its log. `import` keeps it only when it verifies for the log's
//! DID under the keys the importing store knows without a network call (`VOUCH_KEYS`; the
//! service key the serving store fetches is not known to the `import` command). A note that
//! does not verify is not imported: the log is, `vouched` stays false, and `identity-store:`
//! names the scid on stderr. Set `VOUCH_KEYS` for the `import` run to keep the notes.
//!
//! With the feature `format-2`, a line also carries the `pending` rows of the identity
//! (`ExportedPending`, with their times), and `import` refuses format 2 while the store does
//! not accept it. A log with a `recover` needs the logs of its guardians: a line they refuse
//! for a missing guardian log is tried again after the whole input, so the order of the lines
//! does not matter.
//!
//! Not exported: inbox messages, requests, open offers and claims (short-lived: senders send
//! again), the rate-limit buckets and nonces, and the head key file (the operator keeps it:
//! the imported heads and the record receipts are signed by that key, so the new store must run
//! under the same one). The feed is rebuilt by the replay, so its cursors are new.
//!
//! A store that already holds an identity refuses that identity's line (`409 exists`): an
//! import fills an empty store, and a second run of the same input changes nothing. A `did:key`
//! agent record the store already holds is refused the same way.
//!
//! The log of one identity is written in one transaction. Its agent records and private record
//! are written after it, one by one, so a failure of one of them leaves the log (and the records
//! before it) imported and is reported with the scid.

use std::io::{BufRead, Write};
use std::path::Path;

use ad4m_identity_core::record::{RecordReceipt, SealedRecord};
use ad4m_identity_core::{did_of, Event, FoldError};
use ad4m_ldk::identity::{AgentRecord, VouchNote};
use rusqlite::{params, Connection, OpenFlags, OptionalExtension};
use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;

use crate::db::{self, from_sql, KEL};
use crate::error::ApiError;
use crate::Store;

/// How the old store admitted a new log (`logs.admitted_by`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Admission {
    Vouch,
    Brake,
}

impl Admission {
    pub fn as_str(self) -> &'static str {
        match self {
            Admission::Vouch => "vouch",
            Admission::Brake => "brake",
        }
    }
}

/// One identity of an export, as the old store held it. Events and rivals are the stored JSON
/// texts, so the new store parses each from its own text, as an append does.
#[derive(Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct ExportedIdentity {
    pub scid: String,
    /// The held log, seq 0 to the head.
    pub events: Vec<Box<RawValue>>,
    /// When the old store appended each event (unix seconds), parallel to `events`: the log
    /// page serves it and a revoke's `since` is checked against it.
    pub appended_at: Vec<u64>,
    /// The recorded fork events (rivals of a stored event), in the order they were recorded.
    pub rivals: Vec<Box<RawValue>>,
    pub admitted_by: Admission,
    /// The log's vouching note (`notes`). Absent when the log has none.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub note: Option<VouchNote>,
    /// When the old store took the log (`logs.created_at`).
    pub created_at: u64,
    /// The time the stored signed head carries; the new head is signed at it.
    pub head_time: u64,
    /// The identity's agent record (the store keeps one per did), as stored: it carries its
    /// anchor and version.
    pub agent_record: Option<AgentRecord>,
    pub private_record: Option<SealedRecord>,
    /// The old store's receipt of `private_record`; present exactly when the record is.
    pub private_receipt: Option<RecordReceipt>,
    /// The log's pending events, with their states and times (key log format 2). Absent when
    /// the log has none.
    #[cfg(feature = "format-2")]
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub pending: Vec<crate::pending::ExportedPending>,
}

/// One `did:key` agent record: it belongs to no identity, so it has a line of its own.
#[derive(Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct ExportedKeyAgent {
    pub agent_record: AgentRecord,
}

fn stored<T>(what: &str, r: rusqlite::Result<T>) -> Result<T, String> {
    r.map_err(|e| format!("reading {what}: {e}"))
}

fn raw(text: String, scid: &str) -> Result<Box<RawValue>, String> {
    RawValue::from_string(text).map_err(|e| format!("stored event of {scid}: {e}"))
}

fn write_line(out: &mut impl Write, line: &impl Serialize) -> Result<(), String> {
    serde_json::to_writer(&mut *out, line).map_err(|e| e.to_string())?;
    out.write_all(b"\n").map_err(|e| e.to_string())
}

/// Writes every identity of the database at `path` to `out` as NDJSON, one identity at a time
/// (the memory held is one identity's log), and answers how many identities and `did:key` agent
/// records it wrote. The file is opened read-only and as it is: nothing is created or changed.
/// A database from before the `records` table existed exports with no private records.
pub fn export(path: &Path, out: &mut impl Write) -> Result<(usize, usize), String> {
    if !path.exists() {
        return Err(format!("no database at {}", path.display()));
    }
    let conn = Connection::open_with_flags(path, OpenFlags::SQLITE_OPEN_READ_ONLY)
        .map_err(|e| format!("open {}: {e}", path.display()))?;
    conn.busy_timeout(std::time::Duration::from_secs(5))
        .map_err(|e| e.to_string())?;
    // One read transaction: every line comes from one snapshot, even while the store serves.
    conn.execute_batch("BEGIN DEFERRED")
        .map_err(|e| format!("begin read: {e}"))?;
    // `serve` creates missing tables on its first start; an export opens read-only and reads a
    // database without `records` as one without private records.
    let has_records = stored(
        "tables",
        conn.query_row(
            "SELECT EXISTS (SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'records')",
            [],
            |r| r.get::<_, bool>(0),
        ),
    )?;
    let mut logs = stored(
        "logs",
        conn.prepare("SELECT scid, created_at, admitted_by FROM logs ORDER BY created_at, scid"),
    )?;
    let rows = stored(
        "logs",
        logs.query_map([], |r| {
            Ok((
                r.get::<_, String>(0)?,
                r.get::<_, i64>(1)?,
                r.get::<_, String>(2)?,
            ))
        }),
    )?;
    let mut identities = 0;
    for row in rows {
        let (scid, created_at, admitted_by) = stored("logs", row)?;
        let line = identity_of(
            &conn,
            &scid,
            from_sql(created_at),
            &admitted_by,
            has_records,
        )?;
        write_line(out, &line)?;
        identities += 1;
    }
    let mut keyed = stored(
        "agents",
        conn.prepare("SELECT record FROM agents WHERE did LIKE 'did:key:%' ORDER BY did"),
    )?;
    let rows = stored("agents", keyed.query_map([], |r| r.get::<_, String>(0)))?;
    let mut key_agents = 0;
    for row in rows {
        let text = stored("agents", row)?;
        let agent_record =
            serde_json::from_str(&text).map_err(|e| format!("stored agent record: {e}"))?;
        write_line(out, &ExportedKeyAgent { agent_record })?;
        key_agents += 1;
    }
    out.flush().map_err(|e| e.to_string())?;
    Ok((identities, key_agents))
}

fn identity_of(
    conn: &Connection,
    scid: &str,
    created_at: u64,
    admitted_by: &str,
    has_records: bool,
) -> Result<ExportedIdentity, String> {
    let admitted_by = match admitted_by {
        "vouch" => Admission::Vouch,
        "brake" => Admission::Brake,
        other => return Err(format!("{scid}: unknown admission {other:?}")),
    };
    let (mut events, mut appended_at) = (Vec::new(), Vec::new());
    let mut entries = stored(
        "events",
        conn.prepare(
            "SELECT json, stored_at FROM chain_entries WHERE type = ?1 AND chain = ?2 ORDER BY seq",
        ),
    )?;
    let rows = stored(
        "events",
        entries.query_map(params![KEL, scid], |r| {
            Ok((r.get::<_, String>(0)?, r.get::<_, i64>(1)?))
        }),
    )?;
    for row in rows {
        let (text, at) = stored("events", row)?;
        events.push(raw(text, scid)?);
        appended_at.push(from_sql(at));
    }
    let mut forks = stored(
        "forks",
        conn.prepare(
            "SELECT theirs_json FROM chain_forks WHERE type = ?1 AND chain = ?2 ORDER BY rowid",
        ),
    )?;
    let rows = stored(
        "forks",
        forks.query_map(params![KEL, scid], |r| r.get::<_, String>(0)),
    )?;
    let mut rivals = Vec::new();
    for row in rows {
        rivals.push(raw(stored("forks", row)?, scid)?);
    }
    let head = db::signed_head(conn, scid)
        .map_err(|e| format!("head of {scid}: {}", e.body))?
        .ok_or_else(|| format!("log {scid} has no head"))?;
    let agent_text: Option<String> = stored(
        "agents",
        conn.query_row(
            "SELECT record FROM agents WHERE did = ?1",
            params![did_of(scid)],
            |r| r.get(0),
        )
        .optional(),
    )?;
    let agent_record = agent_text
        .map(|text| serde_json::from_str(&text))
        .transpose()
        .map_err(|e| format!("agent record of {scid}: {e}"))?;
    let private: Option<(String, String)> = if has_records {
        stored(
            "private record",
            conn.query_row(
                "SELECT sealed, receipt FROM records WHERE scid = ?1",
                params![scid],
                |r| Ok((r.get(0)?, r.get(1)?)),
            )
            .optional(),
        )?
    } else {
        None
    };
    let (private_record, private_receipt) = match private {
        Some((sealed, receipt)) => (
            Some(serde_json::from_str(&sealed).map_err(|e| format!("record of {scid}: {e}"))?),
            Some(serde_json::from_str(&receipt).map_err(|e| format!("receipt of {scid}: {e}"))?),
        ),
        None => (None, None),
    };
    Ok(ExportedIdentity {
        scid: scid.to_string(),
        events,
        appended_at,
        rivals,
        admitted_by,
        note: crate::vouch::stored_note(conn, scid)
            .map_err(|e| format!("note of {scid}: {}", e.body))?,
        created_at,
        head_time: head.time,
        agent_record,
        private_record,
        private_receipt,
        #[cfg(feature = "format-2")]
        pending: crate::pending::export_pending(conn, scid)?,
    })
}

/// The log of an identity, parsed, for [`Store::import_log`].
#[derive(Clone, Copy)]
pub(crate) struct LogImport<'a> {
    pub scid: &'a str,
    pub events: &'a [Event],
    pub appended_at: &'a [u64],
    pub rivals: &'a [Event],
    pub admitted_by: Admission,
    pub note: Option<&'a VouchNote>,
    pub created_at: u64,
    pub head_time: u64,
    #[cfg(feature = "format-2")]
    pub pending: &'a [crate::pending::ExportedPending],
}

/// What an import did.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct ImportSummary {
    /// Identities whose log, records and fork were all written.
    pub identities: usize,
    /// `did:key` agent records written.
    pub key_agents: usize,
    /// Lines that failed (each reported on `errors` with its scid).
    pub failed: usize,
}

fn describe(e: &ApiError) -> String {
    format!("{} {}", e.status.as_u16(), e.body)
}

fn event_of(text: &RawValue) -> Result<Event, ApiError> {
    Event::from_json_text(text.get()).map_err(|e| {
        let name = match &e {
            FoldError::Format(format) => format.name(),
            other => other.name(),
        };
        ApiError::invalid(name, e.to_string())
    })
}

fn import_identity(store: &Store, line: ExportedIdentity) -> Result<(), ApiError> {
    let ExportedIdentity {
        scid,
        events,
        appended_at,
        rivals,
        admitted_by,
        note,
        created_at,
        head_time,
        agent_record,
        private_record,
        private_receipt,
        ..
    } = line;
    #[cfg(feature = "format-2")]
    let pending = line.pending;
    let events = events
        .iter()
        .map(|e| event_of(e))
        .collect::<Result<Vec<_>, _>>()?;
    let rivals = rivals
        .iter()
        .map(|e| event_of(e))
        .collect::<Result<Vec<_>, _>>()?;
    let did = did_of(&scid);
    if let Some(other) = agent_record.as_ref().filter(|r| r.did != did) {
        return Err(ApiError::invalid(
            "malformed",
            format!(
                "the agent record of {} sits in the line of {scid}",
                other.did
            ),
        ));
    }
    store.import_log(&LogImport {
        scid: &scid,
        events: &events,
        appended_at: &appended_at,
        rivals: &rivals,
        admitted_by,
        note: note.as_ref(),
        created_at,
        head_time,
        #[cfg(feature = "format-2")]
        pending: &pending,
    })?;
    if let Some(record) = &agent_record {
        store.import_agent(record)?;
    }
    match (private_record, private_receipt) {
        (Some(record), Some(receipt)) => store.import_record(&scid, &record, &receipt)?,
        (None, None) => {}
        _ => {
            return Err(ApiError::invalid(
                "malformed",
                "privateRecord and privateReceipt come together",
            ))
        }
    }
    Ok(())
}

fn import_key_agent(store: &Store, line: ExportedKeyAgent) -> Result<(), ApiError> {
    let record = line.agent_record;
    if !record.did.starts_with("did:key:") {
        return Err(ApiError::invalid(
            "malformed",
            "an agentRecord line holds a did:key record",
        ));
    }
    if store.agent(&record.did)?.is_some() {
        return Err(ApiError::conflict_with(
            "exists",
            serde_json::json!({ "did": record.did }),
        ));
    }
    store.import_agent(&record)
}

/// Reads NDJSON from `input` into `store` and reports each failed line on `errors`, with the
/// scid, and goes on with the next: the lines are independent, with one exception. A log with a
/// `recover` needs the logs of its guardians in the store (the `recover` is checked again, see
/// [`Store::import_log`]), and the file may hold a guardian's line after it. A line refused for
/// that reason only waits until the end of the input and is tried again, as long as each round
/// imports one more; a line still refused then is reported. `Err` only when the input or
/// `errors` cannot be read or written.
pub fn import(
    store: &Store,
    input: impl BufRead,
    errors: &mut impl Write,
) -> Result<ImportSummary, String> {
    #[derive(Deserialize)]
    struct Kind {
        scid: Option<String>,
        #[serde(rename = "agentRecord")]
        agent_record: Option<serde::de::IgnoredAny>,
    }
    fn report(
        errors: &mut impl Write,
        summary: &mut ImportSummary,
        name: &str,
        message: &str,
    ) -> Result<(), String> {
        summary.failed += 1;
        writeln!(errors, "identity-store: import: {name}: {message}").map_err(|e| e.to_string())
    }
    // The lines that wait for a guardian's log: the scid, the line and the refusal.
    let mut waiting: Vec<(String, String, String)> = Vec::new();
    let mut summary = ImportSummary::default();
    for (n, line) in input.lines().enumerate() {
        let line = line.map_err(|e| format!("reading line {}: {e}", n + 1))?;
        if line.trim().is_empty() {
            continue;
        }
        let (name, result) = match serde_json::from_str::<Kind>(&line) {
            Err(e) => (format!("line {}", n + 1), Err(format!("not JSON: {e}"))),
            Ok(Kind {
                scid: Some(scid), ..
            }) => {
                let result = match serde_json::from_str::<ExportedIdentity>(&line) {
                    Err(e) => Err(format!("malformed identity: {e}")),
                    Ok(l) => match import_identity(store, l) {
                        Ok(()) => Ok(()),
                        Err(e) if guardian_log_missing(&e) => {
                            waiting.push((scid, line, describe(&e)));
                            continue;
                        }
                        Err(e) => Err(describe(&e)),
                    },
                };
                if result.is_ok() {
                    summary.identities += 1;
                }
                (format!("scid {scid}"), result)
            }
            Ok(Kind {
                agent_record: Some(_),
                ..
            }) => {
                let result = serde_json::from_str::<ExportedKeyAgent>(&line)
                    .map_err(|e| format!("malformed agent record: {e}"))
                    .and_then(|l| import_key_agent(store, l).map_err(|e| describe(&e)));
                if result.is_ok() {
                    summary.key_agents += 1;
                }
                (format!("line {}", n + 1), result)
            }
            Ok(_) => (
                format!("line {}", n + 1),
                Err("neither an identity nor an agentRecord line".to_string()),
            ),
        };
        if let Err(message) = result {
            report(errors, &mut summary, &name, &message)?;
        }
    }
    while !waiting.is_empty() {
        let before = waiting.len();
        let mut again = Vec::new();
        for (scid, line, _) in std::mem::take(&mut waiting) {
            let name = format!("scid {scid}");
            match serde_json::from_str::<ExportedIdentity>(&line) {
                Err(e) => report(
                    errors,
                    &mut summary,
                    &name,
                    &format!("malformed identity: {e}"),
                )?,
                Ok(l) => match import_identity(store, l) {
                    Ok(()) => summary.identities += 1,
                    Err(e) if guardian_log_missing(&e) => again.push((scid, line, describe(&e))),
                    Err(e) => report(errors, &mut summary, &name, &describe(&e))?,
                },
            }
        }
        if again.len() == before {
            for (scid, _, refusal) in again {
                report(errors, &mut summary, &format!("scid {scid}"), &refusal)?;
            }
            break;
        }
        waiting = again;
    }
    Ok(summary)
}

/// Whether `e` refuses a `recover` because the store holds no log of one of its guardians.
fn guardian_log_missing(e: &ApiError) -> bool {
    e.body["error"] == "GuardianLogUnavailable"
}
