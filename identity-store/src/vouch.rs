//! Vouching notes: the store redeems a one-use token at the identity services' vouching service
//! and keeps the note it answers beside the log (table `notes`, at most one per log).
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
//! The service key is the setting `VOUCH_KEYS` when it lists keys, else the key `GET
//! {IDENTITY_SERVICES}/api/vouch/key` answers, fetched when first needed and kept. A note that
//! does not verify under a fetched key makes the store fetch it once more (the service rotated
//! its key) before it refuses the note.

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

/// Stores `note` beside `scid`: `409 already-vouched` when the log has one.
pub(crate) fn put_note(
    conn: &Connection,
    scid: &str,
    note: &VouchNote,
    now: u64,
) -> Result<(), ApiError> {
    let text = serde_json::to_string(note).map_err(|e| ApiError::internal(e.to_string()))?;
    let inserted = conn.execute(
        "INSERT OR IGNORE INTO notes (scid, note, stored_at) VALUES (?1, ?2, ?3)",
        params![scid, text, to_sql(now)?],
    )?;
    if inserted == 0 {
        return Err(already_vouched());
    }
    Ok(())
}

impl Store {
    /// The vouching keys the store knows now, with no call to the service: `VOUCH_KEYS`, else
    /// the key fetched earlier.
    pub fn vouch_keys_known(&self) -> Vec<String> {
        if !self.settings.vouch_keys.is_empty() {
            return self.settings.vouch_keys.clone();
        }
        self.service_key
            .lock()
            .ok()
            .and_then(|key| key.clone())
            .into_iter()
            .collect()
    }

    /// `GET {IDENTITY_SERVICES}/api/vouch/key`: the service's note-signing key, kept for later.
    async fn fetch_service_key(&self) -> Result<String, ApiError> {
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
        if let Ok(mut kept) = self.service_key.lock() {
            *kept = Some(key.clone());
        }
        Ok(key)
    }

    /// The keys a note must verify under, fetching the service key when none is known.
    pub(crate) async fn vouch_keys(&self) -> Result<Vec<String>, ApiError> {
        let known = self.vouch_keys_known();
        if !known.is_empty() {
            return Ok(known);
        }
        Ok(vec![self.fetch_service_key().await?])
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
                    // The service may have rotated its key since the store fetched it.
                    trusted = vec![self.fetch_service_key().await?];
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
    /// when the log has a note (checked before the redeem, so no token is spent on it, and again
    /// when it is stored).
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
        let vouched = {
            let conn = self.db.lock()?;
            stored_note(&conn, scid)?.is_some()
        };
        if vouched {
            return Err(already_vouched());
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
            put_note(&tx, scid, &note, now)?;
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
        if page.note.is_none() || page.vouched || !self.vouch_keys_known().is_empty() {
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
