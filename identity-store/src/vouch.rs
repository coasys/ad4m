//! Vouching notes: the store redeems a one-use token at the identity services' vouching service
//! and keeps the note it answers beside the log (table `notes`, at most one per log; a fresh
//! note replaces one that no longer passes under the trusted keys).
//!
//! `POST {IDENTITY_SERVICES}/api/vouch/redeem {token, did}` with `Authorization: Bearer
//! {VOUCH_CREDENTIAL}` answers `200 VouchNote`, `409 already-vouched` when the address already
//! vouched another identity, `410` when the token is spent, expired or for another DID, `401`
//! when the credential is wrong; a second redeem of the same token for the same `did` answers
//! the same note. The store maps: a note for `did` that [`verify_note`] passes under the
//! service key is taken; `409` and `410` are `403 {error:"vouch"}`; anything else (no
//! `IDENTITY_SERVICES`, the service unreachable, a `5xx`, a `401`, a note that does not verify)
//! is `503 {error:"vouch-unavailable"}`: the service failed, not the client.
//!
//! The trusted keys are the setting `VOUCH_KEYS` when it lists keys (the operator's full list:
//! during a rotation it lists the old key and the new one). Else they are every key `GET
//! {IDENTITY_SERVICES}/api/vouch/key` answered, which the store keeps in the table
//! `vouch_keys` (so a restart keeps them): it fetches the key when it knows none, and once more
//! when a redeemed note does not verify under the keys it knows (the service rotated its key).
//! A new key joins the old ones, so the notes the old key signed still pass. A key stops
//! passing only when the operator removes it: from `VOUCH_KEYS`, or a learned key with
//! `identity-store forget-vouch-key` ([`forget_key`]), which also keeps the store from learning it
//! again. The store reads the keys from the
//! database at every check, so a running store stops trusting a forgotten key at once.

use std::time::Duration;

use ad4m_identity_core::{did_of, is_ed25519_multikey, verify_note};
use ad4m_ldk::identity::{LogPage, VouchNote};
use reqwest::StatusCode;
use rusqlite::{params, Connection, OptionalExtension, TransactionBehavior};
use serde_json::json;

use crate::db::to_sql;
use crate::error::ApiError;
use crate::request::{Incoming, Signer};
use crate::Store;

/// How long a call to the vouching service may take.
pub const SERVICE_TIMEOUT: Duration = Duration::from_secs(10);

/// The store's credential at the vouching service. Its `Debug` hides it.
#[derive(Clone, PartialEq, Eq)]
pub struct Credential(pub String);

impl std::fmt::Debug for Credential {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("Credential(…)")
    }
}

/// The HTTP client of the vouching service.
pub(crate) fn client() -> reqwest::Client {
    reqwest::Client::builder()
        .timeout(SERVICE_TIMEOUT)
        .build()
        .unwrap_or_default()
}

fn unavailable(detail: impl std::fmt::Display) -> ApiError {
    eprintln!("identity-store: vouching service: {detail}");
    ApiError::unavailable("vouch-unavailable")
}

fn refused() -> ApiError {
    ApiError::forbidden(
        "vouch",
        "the vouching token is spent, expired or vouched another identity",
    )
}

fn already_vouched() -> ApiError {
    ApiError::conflict_with("already-vouched", json!({}))
}

/// The core's form of a wire note.
fn core_note(note: &VouchNote) -> ad4m_identity_core::VouchNote {
    ad4m_identity_core::VouchNote {
        did: note.did.clone(),
        method: note.method.clone(),
        time: note.time,
        voucher: note.voucher.clone(),
        sig: note.sig.clone(),
    }
}

/// True when `note` vouches for `did` and verifies under one of `trusted`.
pub fn note_vouches(note: &VouchNote, did: &str, trusted: &[String]) -> bool {
    note.did == did && verify_note(&core_note(note), trusted)
}

/// The note stored beside the log `scid`.
pub(crate) fn stored_note(conn: &Connection, scid: &str) -> Result<Option<VouchNote>, ApiError> {
    let text: Option<String> = conn
        .query_row(
            "SELECT note FROM notes WHERE scid = ?1",
            params![scid],
            |r| r.get(0),
        )
        .optional()?;
    text.map(|t| {
        serde_json::from_str(&t).map_err(|e| ApiError::internal(format!("stored note: {e}")))
    })
    .transpose()
}

/// Upserts `note` beside `scid`. Only [`Store::put_note`] calls it, after its check.
fn write_note(conn: &Connection, scid: &str, note: &VouchNote, now: u64) -> Result<(), ApiError> {
    let text = serde_json::to_string(note).map_err(|e| ApiError::internal(e.to_string()))?;
    conn.execute(
        "INSERT INTO notes (scid, note, stored_at) VALUES (?1, ?2, ?3)
         ON CONFLICT (scid) DO UPDATE SET note = excluded.note, stored_at = excluded.stored_at",
        params![scid, text, to_sql(now)?],
    )?;
    Ok(())
}

/// The vouching keys the store learned from the service (table `vouch_keys`), oldest first.
pub fn learned_keys(conn: &Connection) -> Result<Vec<String>, ApiError> {
    let mut statement = conn.prepare("SELECT key FROM vouch_keys ORDER BY learned_at, key")?;
    let keys = statement
        .query_map([], |r| r.get(0))?
        .collect::<Result<Vec<String>, _>>()?;
    Ok(keys)
}

/// Keeps `key` among the learned keys (a key it already holds keeps its first time). A key the
/// operator forgot is never learned again ([`forget_key`]).
fn learn_key(conn: &Connection, key: &str, now: u64) -> Result<(), ApiError> {
    conn.execute(
        "INSERT OR IGNORE INTO vouch_keys (key, learned_at)
         SELECT ?1, ?2 WHERE NOT EXISTS (SELECT 1 FROM forgotten_vouch_keys WHERE key = ?1)",
        params![key, to_sql(now)?],
    )?;
    Ok(())
}

/// Drops `key` from the learned keys and records it as forgotten, so the store never learns it
/// again: not from a fetch that was in flight, and not from a service that still answers it. The
/// notes it signed stop passing, and each such identity may take a fresh note. True when the
/// store held it. The operator runs it (`identity-store forget-vouch-key`); `VOUCH_KEYS` can
/// still list the key, because the operator's list alone decides when it is set. A learned key
/// stays learned when the operator removes it from `VOUCH_KEYS` only, and passes again once
/// `VOUCH_KEYS` is unset: after a leak, forget it here also when `VOUCH_KEYS` is set.
pub fn forget_key(conn: &Connection, key: &str, now: u64) -> Result<bool, ApiError> {
    conn.execute(
        "INSERT OR IGNORE INTO forgotten_vouch_keys (key, forgotten_at) VALUES (?1, ?2)",
        params![key, to_sql(now)?],
    )?;
    Ok(conn.execute("DELETE FROM vouch_keys WHERE key = ?1", params![key])? > 0)
}

impl Store {
    /// The trusted vouching keys, read on `conn` with no call to the service: `VOUCH_KEYS`,
    /// else every key learned from the service.
    pub(crate) fn trusted_keys(&self, conn: &Connection) -> Result<Vec<String>, ApiError> {
        if !self.settings.vouch_keys.is_empty() {
            return Ok(self.settings.vouch_keys.clone());
        }
        learned_keys(conn)
    }

    /// [`Store::trusted_keys`] under the database lock.
    pub fn vouch_keys_known(&self) -> Result<Vec<String>, ApiError> {
        let conn = self.db.lock()?;
        self.trusted_keys(&conn)
    }

    /// Stores `note` beside `scid` on `conn`, which the caller holds in its write transaction
    /// (so the check and the write are one step): `503 vouch-unavailable` when `note` itself no
    /// longer passes under the trusted keys, `409 already-vouched` when the log holds a note
    /// that passes. A stored note that no longer passes (its key is
    /// not trusted any more) is replaced.
    pub(crate) fn put_note(
        &self,
        conn: &Connection,
        scid: &str,
        note: &VouchNote,
        now: u64,
    ) -> Result<(), ApiError> {
        let did = did_of(scid);
        let trusted = self.trusted_keys(conn)?;
        // The keys may have changed since the redeem checked `note` (an operator forgot its key).
        if !note_vouches(note, &did, &trusted) {
            return Err(unavailable(format!(
                "the note for {did} by {} does not pass the trusted keys any more",
                note.voucher
            )));
        }
        if let Some(stored) = stored_note(conn, scid)? {
            if note_vouches(&stored, &did, &trusted) {
                return Err(already_vouched());
            }
        }
        write_note(conn, scid, note, now)
    }

    /// `GET {IDENTITY_SERVICES}/api/vouch/key`: the service's note-signing key, added to the
    /// learned keys (the keys learned before stay).
    async fn fetch_service_key(&self) -> Result<(), ApiError> {
        let Some(base) = self.settings.identity_services.as_deref() else {
            return Err(ApiError::unavailable("vouch-unavailable"));
        };
        let url = format!("{}/api/vouch/key", base.trim_end_matches('/'));
        let response = self
            .http
            .get(&url)
            .send()
            .await
            .map_err(|e| unavailable(format!("key at {url}: {e}")))?;
        if response.status() != StatusCode::OK {
            return Err(unavailable(format!("key answered {}", response.status())));
        }
        let body: serde_json::Value = response
            .json()
            .await
            .map_err(|e| unavailable(format!("key answered no JSON: {e}")))?;
        let key = body
            .get("publicKeyMultibase")
            .and_then(|k| k.as_str())
            .filter(|k| is_ed25519_multikey(k))
            .ok_or_else(|| unavailable("key answered no Ed25519 multikey"))?
            .to_string();
        let conn = self.db.lock()?;
        learn_key(&conn, &key, self.now())
    }

    /// The keys a note must verify under, fetching the service key when none is known.
    pub(crate) async fn vouch_keys(&self) -> Result<Vec<String>, ApiError> {
        let known = self.vouch_keys_known()?;
        if !known.is_empty() {
            return Ok(known);
        }
        // The trusted keys as stored after the fetch: a forgotten key the service answers is not
        // among them.
        self.fetch_service_key().await?;
        self.vouch_keys_known()
    }

    /// Redeems `token` for `did` at the vouching service (see the module's mapping).
    pub async fn redeem(&self, token: &str, did: &str) -> Result<VouchNote, ApiError> {
        let Some(base) = self.settings.identity_services.as_deref() else {
            return Err(ApiError::unavailable("vouch-unavailable"));
        };
        let url = format!("{}/api/vouch/redeem", base.trim_end_matches('/'));
        let mut request = self
            .http
            .post(&url)
            .json(&json!({ "token": token, "did": did }));
        if let Some(credential) = &self.settings.vouch_credential {
            request = request.bearer_auth(&credential.0);
        }
        let response = request
            .send()
            .await
            .map_err(|e| unavailable(format!("redeem at {url}: {e}")))?;
        match response.status() {
            StatusCode::OK => {
                let note: VouchNote = response
                    .json()
                    .await
                    .map_err(|e| unavailable(format!("redeem answered no note: {e}")))?;
                let mut trusted = self.vouch_keys().await?;
                if !note_vouches(&note, did, &trusted) && self.settings.vouch_keys.is_empty() {
                    // The service may have rotated its key since the store fetched it: the
                    // store learns the new key and keeps the old ones.
                    self.fetch_service_key().await?;
                    trusted = self.vouch_keys_known()?;
                }
                if !note_vouches(&note, did, &trusted) {
                    return Err(unavailable(format!(
                        "redeem answered a note for {} by {} that the service key does not pass",
                        note.did, note.voucher
                    )));
                }
                Ok(note)
            }
            StatusCode::CONFLICT | StatusCode::GONE => Err(refused()),
            other => Err(unavailable(format!("redeem answered {other}"))),
        }
    }

    /// `POST /v1/notes/{scid} {token}`: a signed request by a device key without the bot or the sign-in mark valid at the head
    /// or the current master key, then the redeem, then the note stored. `409 already-vouched`
    /// when the log has a note that passes under the trusted keys (checked before the redeem,
    /// so no token is spent on it, and again in the transaction that stores the new note). A
    /// stored note that no longer passes is replaced by the new one.
    pub async fn attach_note(
        &self,
        scid: &str,
        incoming: &Incoming<'_>,
    ) -> Result<VouchNote, ApiError> {
        let did = did_of(scid);
        let verified = self.verify_request(incoming, Some(&did), Signer::AnyKey)?;
        let signer = verified.key_id;
        // Before the redeem: a web page's key spends no token and takes no note slot.
        if !verified.chain.state().speaks_for_person(&signer) {
            return Err(not_the_persons());
        }
        let token = note_token(incoming.body)?;
        let stored = {
            let conn = self.db.lock()?;
            stored_note(&conn, scid)?
        };
        // A note that no longer passes (its key is not trusted any more) does not hold the slot:
        // the identity may take a fresh note, which replaces it.
        if let Some(stored) = stored {
            if note_vouches(&stored, &did, &self.vouch_keys().await?) {
                return Err(already_vouched());
            }
        }
        let note = self.redeem(&token, &did).await?;
        let now = self.now();
        {
            let mut conn = self.db.lock()?;
            let tx = conn.transaction_with_behavior(TransactionBehavior::Immediate)?;
            // The redeem took up to its timeout: a revocation or a rotation may have retired
            // the requesting key since it was verified. It is checked again here, in the
            // transaction that takes the identity's one note slot.
            if !self.speaks_for(&tx, scid, &signer)? {
                return Err(not_the_persons());
            }
            self.put_note(&tx, scid, &note, now)?;
            tx.commit()?;
        }
        Ok(note)
    }

    /// True when the key `key_id` is valid at the stored head of `scid` and the identity is not
    /// frozen, which [`Store::verify_request`] checked too, and the key is no bot's and no sign-in key.
    fn speaks_for(&self, conn: &Connection, scid: &str, key_id: &str) -> Result<bool, ApiError> {
        let Some(chain) = self.held_chain(conn, scid)? else {
            return Ok(false);
        };
        Ok(crate::db::freezing_fork(conn, scid, &chain)?.is_none()
            && chain.state().speaks_for_person(key_id)
            && chain.state().key_valid_at(key_id, chain.head().seq))
    }

    /// `GET /v1/logs/{scid}` with the service key known: a page whose log has a note reads
    /// `vouched` under the key, which the store fetches first when it holds none.
    pub async fn log_page_vouched(
        &self,
        scid: &str,
        from: u64,
    ) -> Result<Option<LogPage>, ApiError> {
        let Some(page) = self.log_page(scid, from)? else {
            return Ok(None);
        };
        if page.note.is_none() || page.vouched || !self.vouch_keys_known()?.is_empty() {
            return Ok(Some(page));
        }
        // A fetch that fails leaves `vouched` false: the reader checks `note` itself.
        if self.fetch_service_key().await.is_err() {
            return Ok(Some(page));
        }
        self.log_page(scid, from)
    }
}

fn not_the_persons() -> ApiError {
    ApiError::forbidden(
        "vouch",
        "the requesting key does not speak for the identity",
    )
}

/// The `token` of a `{token}` body (`400 malformed` for any other shape).
fn note_token(body: &[u8]) -> Result<String, ApiError> {
    let value: serde_json::Value =
        serde_json::from_slice(body).map_err(|e| ApiError::invalid("malformed", e.to_string()))?;
    match value.as_object() {
        Some(o) if o.len() == 1 => match o.get("token").and_then(|t| t.as_str()) {
            Some(token) => Ok(token.to_string()),
            None => Err(ApiError::invalid("malformed", "the body is {token}")),
        },
        _ => Err(ApiError::invalid("malformed", "the body is {token}")),
    }
}
