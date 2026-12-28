//! `POST /v1/turn`: short-lived TURN credentials for a vouched identity.
//!
//! The store of a network holds the secret of that network's relay (`TURN_SECRET`, coturn's
//! `static-auth-secret`) and the relay's URLs (`TURN_URLS`). A device key of an identity signs the
//! request (empty body, as every signed route). The store answers with one entry that lists the
//! URLs, with a login minted for the identity's DID that expires in 24 hours
//! (`ad4m_identity_core::turn`). An identity without a vouching note that verifies under the
//! known vouching keys gets an empty list: a relay is bandwidth the network pays for. The empty
//! list expires after [`UNVOUCHED_ASK_AGAIN`], so a client asks again later, not on every call.
//!
//! The route answers `404` when `TURN_SECRET` or `TURN_URLS` is not set. A request takes one
//! token from the identity's bucket `turn:{scid}` (`429` when it is empty).

use std::time::{Duration, UNIX_EPOCH};

use ad4m_identity_core::did_of;
use ad4m_identity_core::turn::{turn_credential, RelayServer, TurnGrant};

use crate::error::ApiError;
use crate::request::{decode_header, Incoming, SignedTx, Signer};
use crate::{limits, vouch, Store};

/// How long the empty list of an identity that is not vouched holds.
pub const UNVOUCHED_ASK_AGAIN: Duration = Duration::from_secs(15 * 60);

fn no_relay() -> ApiError {
    ApiError::not_found("this store runs no TURN relay")
}

impl Store {
    /// `POST /v1/turn`: the relay entries of the identity that signed `incoming`.
    pub async fn turn_grant(&self, incoming: &Incoming<'_>) -> Result<TurnGrant, ApiError> {
        let urls = &self.settings.turn_urls;
        let secret = self.settings.turn_secret.as_ref().ok_or_else(no_relay)?;
        if urls.is_empty() {
            return Err(no_relay());
        }
        // The request, the bucket and the note under the database lock.
        let (scid, now, note) = {
            let mut conn = self.db.lock()?;
            let tx = SignedTx::begin(&mut conn)?;
            let now = self.now();
            let verified = self.verify_request_in(&tx, incoming, None, Signer::AnyKey)?;
            let signed = decode_header(incoming.header.unwrap_or_default())?;
            let chain = &verified.chain;
            let state = chain.state();
            let by = &verified.key_id;
            // The keys that post a request to the request box: a device key valid at the head and
            // at the position the request is signed for, without the bot or the sign-in mark, and
            // not a master key.
            let device = state.keys.contains_key(by)
                && state.speaks_for_person(by)
                && state.key_valid_at(by, chain.head().seq)
                && state.key_valid_at(by, signed.req.kel_seq);
            if !device {
                return Err(ApiError::forbidden(
                    "signer",
                    "only a device key without the bot or the sign-in mark asks for a relay",
                ));
            }
            limits::take_turn(&tx, &self.settings, &verified.scid, now)?;
            let note = vouch::stored_note(&tx, &verified.scid)?;
            tx.commit()?;
            (verified.scid, now, note)
        };
        let did = did_of(&scid);
        // The vouching keys only for a note, after the lock: after a restart the store knows the
        // service's key only once it fetched it, and an unknown key must not read as "not vouched".
        // A denied identity gets no relay, as it gets no membrane pass.
        let vouched = match note {
            _ if self.settings.deny_dids.contains(&did) => false,
            Some(note) => vouch::note_vouches(&note, &did, &self.vouch_keys().await?),
            None => false,
        };
        Ok(if vouched {
            let (username, credential, expires_at) = turn_credential(
                secret.0.as_bytes(),
                &did,
                UNIX_EPOCH + Duration::from_secs(now),
            );
            TurnGrant {
                ice_servers: vec![RelayServer {
                    urls: urls.clone(),
                    username,
                    credential,
                }],
                expires_at,
            }
        } else {
            TurnGrant {
                ice_servers: Vec::new(),
                expires_at: now + UNVOUCHED_ASK_AGAIN.as_secs(),
            }
        })
    }
}
