//! The identity bucket: a token bucket per identity over its writes (offer opens, inbox
//! writes, record writes, request posts). `IDENTITY_BURST` writes pass at once, then one per
//! `IDENTITY_REFILL_S` seconds (a 0 in either counts as 1). Inside it each writing key has its
//! own, smaller bucket (6/10 of the burst, at least 1, refilling at half the rate), so one key
//! cannot drain the bucket for the master and the other devices. Past either the store answers `429 {scope:"identity"}`
//! with `Retry-After`. Reads and waits never count against an identity.
//!
//! A write takes its tokens inside its own transaction, after every other check passed, so a
//! refused or failed write costs nothing.

use rusqlite::{params, Connection, OptionalExtension};

use crate::db::{from_sql, to_sql};
use crate::error::ApiError;
use crate::Settings;

/// Takes one write of `scid` by the key `key_id` at `now` from the key's bucket and the
/// identity's, or refuses with the seconds until the next token of the one that is empty. `conn`
/// is the write's transaction: a refusal rolls back what the other bucket gave.
pub(crate) fn take_identity_write(
    conn: &Connection,
    settings: &Settings,
    scid: &str,
    key_id: &str,
    now: u64,
) -> Result<(), ApiError> {
    let burst = u64::from(settings.identity_burst).max(1);
    let refill = settings.identity_refill_s.max(1);
    take(
        conn,
        &format!("key:{scid}/{key_id}"),
        (burst * 3 / 5).max(1),
        refill.saturating_mul(2),
        now,
    )?;
    take(conn, &format!("identity:{scid}"), burst, refill, now)
}

/// Takes one post of a pending event (`guard` or `recover`) of `scid` at `now` from the
/// identity's pending bucket: its own, the size and rate of the identity bucket, so a flood of
/// pending posts does not use the tokens of the identity's other writes. Format 2 only.
#[cfg(feature = "format-2")]
pub(crate) fn take_pending_post(
    conn: &Connection,
    settings: &Settings,
    scid: &str,
    now: u64,
) -> Result<(), ApiError> {
    let burst = u64::from(settings.identity_burst).max(1);
    take(
        conn,
        &format!("pending:{scid}"),
        burst,
        settings.identity_refill_s.max(1),
        now,
    )
}

/// Takes one token of `bucket`, which holds `burst` and gains one per `refill` seconds.
fn take(
    conn: &Connection,
    bucket: &str,
    burst: u64,
    refill: u64,
    now: u64,
) -> Result<(), ApiError> {
    let row: Option<(i64, i64)> = conn
        .query_row(
            "SELECT tokens, refilled_at FROM buckets WHERE bucket = ?1",
            params![bucket],
            |r| Ok((r.get(0)?, r.get(1)?)),
        )
        .optional()?;
    let (tokens, refilled_at) = match row {
        Some((tokens, at)) => {
            let (tokens, at) = (from_sql(tokens), from_sql(at).min(now));
            let earned = (now - at) / refill;
            let tokens = (tokens + earned).min(burst);
            // A full bucket starts its next refill now; otherwise the partial period carries.
            let at = if tokens == burst {
                now
            } else {
                at + earned * refill
            };
            (tokens, at)
        }
        None => (burst, now),
    };
    if tokens == 0 {
        let retry = (refilled_at + refill).saturating_sub(now).max(1);
        return Err(ApiError::rate_limited("identity", retry));
    }
    conn.execute(
        "INSERT INTO buckets (bucket, tokens, refilled_at) VALUES (?1, ?2, ?3)
         ON CONFLICT(bucket) DO UPDATE SET tokens = excluded.tokens, refilled_at = excluded.refilled_at",
        params![bucket, to_sql(tokens - 1)?, to_sql(refilled_at)?],
    )?;
    Ok(())
}
