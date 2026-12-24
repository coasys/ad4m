//! The device inbox: sealed messages for a device before it joins (a pre-join address) and
//! after (its key id in the log). The store keeps only the ciphertext and who wrote it.
//!
//! Who may write and read:
//! - **Pre-join** `pre:<a>`: written by the current master key that opened an `open` offer
//!   bound to the device string's `sign` (`403 writer` otherwise). The store never learns the
//!   device string's `r` (the secret the QR code shares; it enters the seal), so it cannot tie
//!   `a` to `sign`: it keeps the message under `pre:<a>#<sign>`, and only a read by `sign` sees
//!   it. At most 2 messages per writing identity at the address, so another identity
//!   that learned the device string cannot fill the room of the holder that scanned it, and
//!   at most 2 per offer over every address, so an identity holds at most 2 × its open offers;
//!   each lives until the offer's `expires`, or the writer's shorter `ttl`. Read and
//!   acknowledged with a pre-join read (`X-Coasys-Inbox`, no `r`) by `sign` for this store.
//! - **Joined** `<scid>/<keyId>`: written by the current master key of `scid` (`403 writer`
//!   otherwise) to a device key valid at the head without the bot mark (`404` otherwise); at
//!   most 16 messages; each lives 30 days, or the writer's shorter `ttl` (a longer one is cut
//!   to 30 days). Read and acknowledged by a signed request of `keyId`. With the feature
//!   `format-2` the store itself also writes pending notices there (`STORE_WRITER`, see
//!   `pending.rs`): they stay when the master rotates, do not count in the 16 messages, and an
//!   address keeps the newest 8.
//!
//! Listing never deletes; an acknowledgement does. Messages go, in the transaction that ends
//! them, when their offer leaves `open`, when the receiving key is revoked, and when a
//! `rotate` rotates out the master key that wrote them.

use ad4m_identity_core::inbox::{
    check_sealed, verify_pre_auth, InboxAddress, PreInboxAuth, JOINED_TTL_S, MAX_JOINED_MESSAGES,
    MAX_PRE_MESSAGES, MAX_SEALED_BYTES, PRE_AUTH_MAX_AHEAD_S,
};
use ad4m_identity_core::link::life_may_keep_master;
use ad4m_identity_core::KeyState;
use ad4m_ldk::identity::{InboxMessage, InboxWrite, InboxWriter, MAX_INBOX_PAGE_BYTES};
use rusqlite::{params, Connection};
use serde_json::{json, Value};

use crate::db::{self, from_sql, to_sql};
use crate::error::ApiError;
use crate::request::{decode_json_header, percent_decode, take_nonce, Incoming, SignedTx, Signer};
use crate::{limits, offers, Store, Topic};

/// The header of a pre-join read: base64url(JCS(PreInboxAuth)).
pub const PRE_INBOX_HEADER: &str = "x-coasys-inbox";

fn writer_refused(detail: impl Into<String>) -> ApiError {
    ApiError::forbidden("writer", detail)
}

fn reader_refused(detail: impl Into<String>) -> ApiError {
    ApiError::forbidden("signer", detail)
}

/// The write the store takes: `413` for a sealed text over 8 KiB, `400` when it is not
/// base64url or `ttl` is 0.
fn check_write(write: &InboxWrite) -> Result<(), ApiError> {
    if write.sealed.len() > MAX_SEALED_BYTES {
        return Err(ApiError::too_large());
    }
    if write.ttl == Some(0) {
        return Err(ApiError::invalid("malformed", "ttl is at least 1 second"));
    }
    check_sealed(&write.sealed).map_err(|e| ApiError::invalid(e.name(), e.to_string()))
}

/// `429 {scope:"identity"}` when `scid` already holds `max` live messages at `address`; the
/// retry is when the oldest of them expires. Room is counted per writing identity: at a
/// pre-join address several identities may write (each needs its own open offer bound to the
/// device key), and one of them filling its room must not keep the others out. A joined
/// address belongs to one identity, so there the count is the address's.
fn check_room(
    conn: &Connection,
    address: &str,
    scid: &str,
    max: usize,
    now: u64,
) -> Result<(), ApiError> {
    let room = conn.query_row(
        "SELECT COUNT(*), MIN(expires) FROM inbox
         WHERE address = ?1 AND scid = ?2 AND expires > ?3 AND writer_key IS NOT ?4",
        params![address, scid, to_sql(now)?, STORE_WRITER],
        |r| Ok((r.get(0)?, r.get(1)?)),
    )?;
    room_left(room, max, now)
}

/// `429 {scope:"identity"}` when the offer `offer_id` of `scid` already backs `max` live
/// pre-join messages, at any address. The pre-join address depends on the device string's `r`
/// as well as its key, and the offer binds only the key, so without this count one offer would
/// back `max` messages at each of as many addresses as its writer names. Counted within `scid`,
/// so another identity's messages never use this offer's room.
fn check_offer_room(
    conn: &Connection,
    scid: &str,
    offer_id: &str,
    max: usize,
    now: u64,
) -> Result<(), ApiError> {
    let room = conn.query_row(
        "SELECT COUNT(*), MIN(expires) FROM inbox WHERE scid = ?1 AND offer_id = ?2 AND expires > ?3",
        params![scid, offer_id, to_sql(now)?],
        |r| Ok((r.get(0)?, r.get(1)?)),
    )?;
    room_left(room, max, now)
}

/// `429 {scope:"identity"}` when `count` live messages reach `max`; the retry is when the
/// first of them (`first`, its `expires`) goes.
fn room_left((count, first): (i64, Option<i64>), max: usize, now: u64) -> Result<(), ApiError> {
    if count as usize >= max {
        let retry = first.map(|e| from_sql(e).saturating_sub(now)).unwrap_or(60);
        return Err(ApiError::rate_limited("identity", retry.max(1)));
    }
    Ok(())
}

/// The joined address text of `key_id` in `scid` (`<scid>/<keyId>`), as the core writes it.
pub fn joined_address(scid: &str, key_id: &str) -> String {
    InboxAddress::Joined {
        scid: scid.to_string(),
        key_id: key_id.to_string(),
    }
    .text()
}

/// Where the store keeps the pre-join messages at address `a` bound to the device key `sign`:
/// `pre:<a>#<sign>`. A pre-join read carries no `r` (it is the secret the device string shares
/// with the holder that scans it), so the store cannot check that a reader's key is the
/// address's; it keeps each message under the key its writer's offer is bound to, and a reader
/// reads, waits on and acknowledges only the messages under its own key.
pub fn pre_text(a: &str, sign: &str) -> String {
    format!("{}#{sign}", InboxAddress::Pre(a.to_string()).text())
}

/// Deletes the pre-join messages of `scid` whose offer is no longer `open`.
pub(crate) fn drop_closed_offer_messages(conn: &Connection, scid: &str) -> Result<(), ApiError> {
    conn.execute(
        "DELETE FROM inbox WHERE scid = ?1 AND offer_id IS NOT NULL AND offer_id NOT IN
           (SELECT offer_id FROM offers WHERE scid = ?1 AND state = 'open')",
        params![scid],
    )?;
    Ok(())
}

/// After an append whose first event is `first_seq`: deletes the joined inboxes and the
/// requests of every key this append ended (unlinked or revoked at `first_seq` or later, so
/// not valid at `head_seq`), and every joined message written by a master key that is no
/// longer the current one.
pub(crate) fn purge_ended(
    conn: &Connection,
    state: &KeyState,
    first_seq: u64,
    head_seq: u64,
) -> Result<(), ApiError> {
    let scid = &state.scid;
    for record in state.keys.values() {
        let ended = [record.revoked, record.unlinked]
            .into_iter()
            .flatten()
            .min()
            .is_some_and(|seq| seq >= first_seq);
        if ended && !state.key_valid_at(&record.id, head_seq) {
            conn.execute(
                "DELETE FROM inbox WHERE scid = ?1 AND key_id = ?2",
                params![scid, record.id],
            )?;
            conn.execute(
                "DELETE FROM requests WHERE scid = ?1 AND by_key = ?2",
                params![scid, record.id],
            )?;
        }
    }
    let current = state.current_master().map(|m| m.id.as_str());
    // The store's own notices stay: no master wrote them (`put_store_notice`).
    conn.execute(
        "DELETE FROM inbox WHERE scid = ?1 AND key_id IS NOT NULL AND writer_key IS NOT ?2
         AND writer_key IS NOT ?3",
        params![scid, current, STORE_WRITER],
    )?;
    Ok(())
}

/// The `writer_key` of a message the store itself writes: a pending notice (`pending.rs`). It
/// names no master key, so a rotation does not purge it, and the room of the 16 messages a master
/// may leave at an address does not count it.
pub const STORE_WRITER: &str = "store";

/// The most notices of the store one joined address keeps; a newer one pushes the oldest out.
#[cfg(feature = "format-2")]
pub(crate) const MAX_STORE_NOTICES: i64 = 8;

/// Writes a notice of the store (`sealed` to the device's `enc` key) to the joined address of
/// `key_id`, which lives until `expires`. Keeps the newest [`MAX_STORE_NOTICES`] of the
/// address. The caller checked that the key is valid at the head and takes the write's
/// transaction.
#[cfg(feature = "format-2")]
pub(crate) fn put_store_notice(
    conn: &Connection,
    scid: &str,
    key_id: &str,
    sealed: &str,
    now: u64,
    expires: u64,
) -> Result<(), ApiError> {
    let address = joined_address(scid, key_id);
    conn.execute(
        "DELETE FROM inbox WHERE address = ?1 AND writer_key = ?2 AND seq NOT IN
           (SELECT seq FROM inbox WHERE address = ?1 AND writer_key = ?2
            ORDER BY seq DESC LIMIT ?3)",
        params![address, STORE_WRITER, MAX_STORE_NOTICES - 1],
    )?;
    insert(
        conn,
        &address,
        scid,
        Some(key_id),
        None,
        STORE_WRITER,
        sealed,
        now,
        expires,
    )?;
    Ok(())
}

#[allow(clippy::too_many_arguments)]
fn insert(
    conn: &Connection,
    address: &str,
    scid: &str,
    key_id: Option<&str>,
    offer_id: Option<&str>,
    writer_key: &str,
    sealed: &str,
    now: u64,
    expires: u64,
) -> Result<Value, ApiError> {
    let id = db::new_id();
    conn.execute(
        "INSERT INTO inbox (id, address, scid, key_id, offer_id, writer_key, sealed, stored_at, expires)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
        params![
            id,
            address,
            scid,
            key_id,
            offer_id,
            writer_key,
            sealed,
            to_sql(now)?,
            to_sql(expires)?
        ],
    )?;
    Ok(json!({ "id": id, "expires": expires }))
}

impl Store {
    /// `PUT /v1/inbox/pre/{address}`: the holder that scanned a device string sends the device
    /// a message before it joins (an offer ticket). The write rule is checked in the write's
    /// transaction, so an offer that leaves `open` meanwhile takes no message.
    pub fn inbox_put_pre(
        &self,
        address: &str,
        write: &InboxWrite,
        incoming: &Incoming<'_>,
    ) -> Result<Value, ApiError> {
        check_write(write)?;
        let bind = write.bind.as_ref().ok_or_else(|| {
            ApiError::invalid("malformed", "a pre-join write names its offer in bind")
        })?;
        let did = ad4m_identity_core::did_of(&bind.scid);
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        // The clock is read once the write lock is held: the offer's expiry is judged at the
        // time the message is stored.
        let now = self.now();
        // The request, the offer and the writer are checked against the log and the offers as
        // this transaction sees them.
        let verified = self.verify_request_in(&tx, incoming, Some(&did), Signer::AnyKey)?;
        self.checked();
        // Without `r` the store cannot tie the address to `sign`; it keeps the message under the
        // bound key, so only that key's reads see it (`pre_text`).
        if !ad4m_identity_core::is_ed25519_multikey(&bind.sign) {
            return Err(ApiError::invalid(
                "malformed",
                "bind.sign is an Ed25519 multikey",
            ));
        }
        let offer = offers::open_offer_at(&tx, &bind.scid, &bind.offer_id, now)?
            .ok_or_else(|| writer_refused("no open offer of that id"))?;
        if offer.offer.device_key.as_deref() != Some(bind.sign.as_str()) {
            return Err(writer_refused(
                "the offer is not bound to the device string's key",
            ));
        }
        let current = verified.chain.state().current_master().map(|m| &m.id);
        if current != Some(&verified.key_id) || offer.by.key_id != verified.key_id {
            return Err(writer_refused(
                "only the current master key that opened the offer writes",
            ));
        }
        let text = pre_text(address, &bind.sign);
        check_room(&tx, &text, &bind.scid, MAX_PRE_MESSAGES, now)?;
        check_offer_room(&tx, &bind.scid, &bind.offer_id, MAX_PRE_MESSAGES, now)?;
        limits::take_identity_write(&tx, &self.settings, &bind.scid, &verified.key_id, now)?;
        let stored = insert(
            &tx,
            &text,
            &bind.scid,
            None,
            Some(&bind.offer_id),
            &verified.key_id,
            &write.sealed,
            now,
            write.ttl.map_or(offer.offer.expires, |ttl| {
                offer.offer.expires.min(now.saturating_add(ttl))
            }),
        )?;
        tx.commit()?;
        drop(conn);
        self.changed(&[Topic::inbox(&text)]);
        Ok(stored)
    }

    /// `PUT /v1/inbox/{scid}/{keyId}`: the current master key sends a joined device a message.
    pub fn inbox_put_joined(
        &self,
        scid: &str,
        key_id: &str,
        write: &InboxWrite,
        incoming: &Incoming<'_>,
    ) -> Result<Value, ApiError> {
        check_write(write)?;
        if write.bind.is_some() {
            return Err(ApiError::invalid(
                "malformed",
                "only a pre-join write carries bind",
            ));
        }
        let did = ad4m_identity_core::did_of(scid);
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        let now = self.now();
        // The writer and the receiver are checked against the log as this transaction sees it.
        let verified = self.verify_request_in(&tx, incoming, Some(&did), Signer::AnyKey)?;
        self.checked();
        let chain = &verified.chain;
        let state = chain.state();
        if state.current_master().map(|m| &m.id) != Some(&verified.key_id) {
            return Err(writer_refused("only the current master key writes"));
        }
        // A joined inbox carries master keys and nothing else, so only a key that may keep one
        // has one.
        let receiver = state.keys.get(key_id).filter(|r| {
            life_may_keep_master(r.life()) && state.key_valid_at(&r.id, chain.head().seq)
        });
        if receiver.is_none() {
            return Err(ApiError::not_found(
                "no device key of that id valid at the head that may keep a master key",
            ));
        }
        let address = joined_address(scid, key_id);
        check_room(&tx, &address, scid, MAX_JOINED_MESSAGES, now)?;
        limits::take_identity_write(&tx, &self.settings, scid, &verified.key_id, now)?;
        let stored = insert(
            &tx,
            &address,
            scid,
            Some(key_id),
            None,
            &verified.key_id,
            &write.sealed,
            now,
            now.saturating_add(write.ttl.map_or(JOINED_TTL_S, |ttl| ttl.min(JOINED_TTL_S))),
        )?;
        tx.commit()?;
        drop(conn);
        self.changed(&[Topic::inbox(&address)]);
        Ok(stored)
    }

    /// Checks the reader of the joined inbox `<scid>/<keyId>`: a signed request by that key.
    pub fn check_joined_reader(
        &self,
        scid: &str,
        key_id: &str,
        incoming: &Incoming<'_>,
    ) -> Result<(), ApiError> {
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        self.check_joined_reader_in(&tx, scid, key_id, incoming)?;
        tx.commit()?;
        Ok(())
    }

    /// [`Store::check_joined_reader`] inside the caller's transaction, nonce included.
    fn check_joined_reader_in(
        &self,
        conn: &SignedTx<'_>,
        scid: &str,
        key_id: &str,
        incoming: &Incoming<'_>,
    ) -> Result<(), ApiError> {
        let did = ad4m_identity_core::did_of(scid);
        let verified = self.verify_request_in(conn, incoming, Some(&did), Signer::AnyKey)?;
        if verified.key_id != key_id || !verified.chain.state().keys.contains_key(key_id) {
            return Err(reader_refused("only the inbox's own device key reads it"));
        }
        Ok(())
    }

    /// Checks the reader of the pre-join inbox `pre:<address>`: header `X-Coasys-Inbox` signed
    /// by the device string's key, for this store (`403 store` otherwise, as a signed request),
    /// address, method and path, not expired, with a fresh nonce.
    pub fn check_pre_reader(
        &self,
        address: &str,
        header: Option<&str>,
        method: &str,
        path: &str,
    ) -> Result<String, ApiError> {
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        let text = self.check_pre_reader_in(&tx, address, header, method, path)?;
        tx.commit()?;
        Ok(text)
    }

    /// [`Store::check_pre_reader`] inside the caller's transaction, nonce included. Answers
    /// where the reader's messages are kept ([`pre_text`] of the address and its key).
    fn check_pre_reader_in(
        &self,
        conn: &SignedTx<'_>,
        address: &str,
        header: Option<&str>,
        method: &str,
        path: &str,
    ) -> Result<String, ApiError> {
        let header =
            header.ok_or_else(|| reader_refused("a pre-join read carries X-Coasys-Inbox"))?;
        let auth: PreInboxAuth = decode_json_header(header, "X-Coasys-Inbox")?;
        self.check_store(&auth.store)?;
        if auth.address != address {
            return Err(reader_refused("the read is signed for another address"));
        }
        verify_pre_auth(&auth).map_err(|e| reader_refused(e.to_string()))?;
        if !auth.method.eq_ignore_ascii_case(method)
            || percent_decode(path).as_deref() != Some(auth.path.as_str())
        {
            return Err(reader_refused(
                "the read is signed for another method or path",
            ));
        }
        let now = self.now();
        if auth.expires <= now || auth.expires > now.saturating_add(PRE_AUTH_MAX_AHEAD_S) {
            return Err(reader_refused(
                "the read has expired or expires more than 5 minutes ahead",
            ));
        }
        take_nonce(conn, &auth.nonce, now)?;
        Ok(pre_text(address, &auth.sign))
    }

    /// One page of the live messages at `address` (`pre:<a>` or `<scid>/<keyId>`) with `seq`
    /// above `after`, oldest first, at most `MAX_INBOX_PAGE_BYTES` serialized (always at least
    /// one message when any is there). A reader passes the last `seq` it has as `after` until a
    /// page is empty, so no number of writers makes one reply too large and no message is hidden.
    pub fn inbox_list(&self, address: &str, after: u64) -> Result<Vec<InboxMessage>, ApiError> {
        self.inbox_page(address, after, MAX_INBOX_PAGE_BYTES)
    }

    /// [`Store::inbox_list`] with a page budget of `budget` serialized bytes.
    pub fn inbox_page(
        &self,
        address: &str,
        after: u64,
        budget: usize,
    ) -> Result<Vec<InboxMessage>, ApiError> {
        let conn = self.db.lock()?;
        // Read once the lock is held: a message that expires while this read waits is gone.
        let now = to_sql(self.now())?;
        let mut stmt = conn.prepare_cached(
            "SELECT seq, id, sealed, scid, key_id, offer_id, writer_key, stored_at, expires FROM inbox
             WHERE address = ?1 AND expires > ?2 AND seq > ?3 ORDER BY seq",
        )?;
        let mut rows = stmt.query(params![address, now, to_sql(after)?])?;
        let mut page = Vec::new();
        // The page as served: `[`, then each message with the `,` or `]` after it.
        let mut bytes = 1;
        while let Some(r) = rows.next()? {
            let scid: String = r.get(3)?;
            let key_id: Option<String> = r.get(4)?;
            let offer_id: Option<String> = r.get(5)?;
            let writer_key: String = r.get(6)?;
            let writer = match (key_id, offer_id) {
                (_, Some(offer_id)) => InboxWriter::Offer { scid, offer_id },
                _ if writer_key == STORE_WRITER => InboxWriter::Store {
                    key: self.key.multikey(),
                },
                _ => InboxWriter::Master {
                    scid,
                    key_id: writer_key,
                },
            };
            let message = InboxMessage {
                seq: from_sql(r.get(0)?),
                id: r.get(1)?,
                sealed: r.get(2)?,
                writer,
                stored_at: from_sql(r.get(7)?),
                expires: from_sql(r.get(8)?),
            };
            bytes += serde_json::to_vec(&message)
                .map_err(|e| ApiError::internal(e.to_string()))?
                .len()
                + 1;
            if !page.is_empty() && bytes > budget {
                break;
            }
            page.push(message);
        }
        Ok(page)
    }

    /// `DELETE` of message `id` of the pre-join inbox `address`: the reader's check and the
    /// delete run in one transaction.
    pub fn inbox_ack_pre(
        &self,
        address: &str,
        header: Option<&str>,
        method: &str,
        path: &str,
        id: &str,
    ) -> Result<(), ApiError> {
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        let text = self.check_pre_reader_in(&tx, address, header, method, path)?;
        self.ack_in(&tx, &text, id)?;
        tx.commit()?;
        Ok(())
    }

    /// `DELETE` of message `id` of the joined inbox `<scid>/<keyId>`: the reader's check and
    /// the delete run in one transaction.
    pub fn inbox_ack_joined(
        &self,
        scid: &str,
        key_id: &str,
        incoming: &Incoming<'_>,
        id: &str,
    ) -> Result<(), ApiError> {
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        self.check_joined_reader_in(&tx, scid, key_id, incoming)?;
        self.ack_in(&tx, &joined_address(scid, key_id), id)?;
        tx.commit()?;
        Ok(())
    }

    /// Deletes message `id` at `address`: `404` when it is not there.
    fn ack_in(&self, conn: &Connection, address: &str, id: &str) -> Result<(), ApiError> {
        let now = to_sql(self.now())?;
        let gone = conn.execute(
            "DELETE FROM inbox WHERE address = ?1 AND id = ?2 AND expires > ?3",
            params![address, id, now],
        )?;
        if gone == 0 {
            return Err(ApiError::not_found("no such message"));
        }
        Ok(())
    }
}
