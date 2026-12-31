//! Membrane passes: `POST /v1/pass` answers the signed statement that a device key speaks for
//! a vouched identity (`ad4m_identity_core::membrane`).
//!
//! The request is a normal signed store request ([`Signer::Device`]): a device key valid at the
//! head signs it, a bot key included (a bot's pass lets the bot write at the infra services).
//! The store refuses, in this order:
//!
//! 1. `409 forked` for a frozen identity, and `403 signer` for a request that does not verify
//!    (both from the request check);
//! 2. `403 sign-in-key` when the key is a sign-in key (it only proves the person is here);
//! 3. `403 denied` when `DENY_DIDS` lists the identity;
//! 4. `403 not-vouched` when the log has no vouching note that verifies under the store's
//!    vouching keys.
//!
//! It answers `200 {pass: {did, key, exp}, sig}`: `sig` is the store key's signature of the pass.
//! The pass lives [`PASS_TTL_S`]. A service takes no other proof of vouching, and the store
//! keeps no list of the passes it made.

use ad4m_identity_core::{did_of, sign_pass, MembranePass, PASS_MAX_TTL_S};
use serde::Serialize;

use crate::error::ApiError;
use crate::request::{Incoming, Signer};
use crate::vouch::{note_vouches, stored_note};
use crate::Store;

/// How long a pass lives: 5 minutes under the limit a service enforces
/// ([`PASS_MAX_TTL_S`]), so a service whose clock runs a little behind still takes it.
pub const PASS_TTL_S: u64 = PASS_MAX_TTL_S - 300;

/// The answer of `POST /v1/pass`.
#[derive(Clone, Debug, Serialize, PartialEq, Eq)]
pub struct PassAnswer {
    pub pass: MembranePass,
    /// The store key's signature of `pass`, as a proof value.
    pub sig: String,
}

impl Store {
    /// `POST /v1/pass`: see the module's refusals.
    pub async fn make_pass(&self, incoming: &Incoming<'_>) -> Result<PassAnswer, ApiError> {
        let verified = self.verify_request(incoming, None, Signer::Device)?;
        let did = did_of(&verified.scid);
        let record = verified
            .chain
            .state()
            .record(&verified.key_id)
            .ok_or_else(|| ApiError::internal("a verified key has no record"))?;
        if record.sign_in {
            return Err(ApiError::forbidden(
                "sign-in-key",
                "a sign-in key gets no pass: it only proves the person is here",
            ));
        }
        let key = record.sign.clone();
        if self.settings.deny_dids.contains(&did) {
            return Err(ApiError::forbidden("denied", "the identity gets no pass"));
        }
        let note = {
            let conn = self.db.lock()?;
            stored_note(&conn, &verified.scid)?
        };
        let vouched = match note {
            Some(note) => note_vouches(&note, &did, &self.vouch_keys().await?),
            None => false,
        };
        if !vouched {
            return Err(ApiError::forbidden(
                "not-vouched",
                "the identity holds no vouching note this store trusts",
            ));
        }
        let pass = MembranePass {
            did,
            key,
            exp: self.now() + PASS_TTL_S,
        };
        let sig = sign_pass(&pass, |bytes| self.key.sign_bytes(bytes))
            .map_err(|e| ApiError::internal(format!("pass: {e}")))?;
        Ok(PassAnswer { pass, sig })
    }
}
