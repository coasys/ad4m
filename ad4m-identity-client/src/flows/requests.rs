//! The request box, the holder's side (spec section 17). A device posts a request with its own
//! key (`identity.postRequest`, [`ViaExecutor::post_request`]); an app with the master key lists
//! the box (`identity.requests`, [`ViaExecutor::requests`]), shows each request, and acts only
//! on the person's yes ([`answer`]): a request changes nothing by itself.
//!
//! [`answer`] first checks that the device the request names posted it: the request carries
//! the store request it was posted with, signed by that device key at a position the log
//! holds, over the hash of `JCS({body, expires})`; and that it still holds (not expired, and a
//! `confirm-revoke` names keys valid at the head). Then:
//! - `send-master`: the master key goes to the poster as a link's does ([`super::master`]),
//!   only when the key log lets the poster keep it (a standing key of the incept, or an `add`
//!   whose claim said `canKeepMaster`; never the record's device kind); the record marks it
//!   `holdsMaster: "offered"`.
//! - `confirm-revoke`: the listed keys are revoked ([`super::revoke`]). One that asks for a
//!   rotation too needs the 12 words: [`answer`] refuses it with [`ClientError::NeedsWords`],
//!   and [`answer_with_words`] rotates first, then revokes the keys with master *n*+1
//!   ([`super::revoke::revoke_and_rotate`]; the rotation comes first so a frozen log recovers).
//!
//! The answered request is deleted with a store request the master key signs (master *n*+1
//! after a rotation). What was done stands when the deletion fails (an unlock that expired by
//! then signs nothing): [`Answered`] says why, and the request stays until it expires or its
//! poster's key leaves the log.
//!
//! The device's side posts with its executor's device key: [`ask_for_master`] and
//! [`ask_confirm_revoke`].

use ad4m_hash_chain::{decode_proof_value, hash_bytes};
use ad4m_identity_core::{verify_signed, KelChain, REQUEST_DOMAIN};
use ad4m_ldk::identity::{DeviceRequest, DeviceRequestBody, PostedRequest};

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::flows::master::{self, Sent};
use crate::flows::revoke::{finish_revoke, revoke_and_rotate, revoke_with, PendingRevoke, Revoked};
use crate::flows::rotate::{master_of, Rotated};
use crate::request::{
    body_bytes, chain_of, check_used, master_at_head, master_log_ending, master_request, scid_of,
    store_of, Ending, MasterLog, MasterPosition,
};
use crate::vault::{MasterSigner, MasterUse, Vault};
use crate::{ClientError, Clock, Random};

/// What answering a request did, and whether the request left the box: the action stands when
/// its deletion fails.
#[derive(Debug)]
pub enum Answered {
    /// `send-master`: the master key is in the poster's inbox.
    MasterSent {
        sent: Sent,
        /// Why the request is still in the box, if it is.
        deleted: Result<(), ClientError>,
    },
    /// `confirm-revoke`: the keys are revoked.
    Revoked {
        revoked: Revoked,
        /// Why the request is still in the box, if it is.
        deleted: Result<(), ClientError>,
    },
    /// `confirm-revoke` with the words: the master key is rotated, then the keys are revoked.
    /// The rotation stands whatever `deleted` says: a request left in the box after it names
    /// keys the rotation already revoked, and answering it again is refused.
    Rotated {
        rotated: Rotated,
        /// The master-signed delete of the request after the rotation.
        deleted: Result<(), ClientError>,
    },
}

/// Checks that `request` of `did`'s box was posted by the device key it names: a device key
/// of the log without the bot mark, valid at the head and at the position its signed request
/// names, which signed a `POST /v1/requests/{scid}` over this body and expiry.
pub fn check_poster(
    request: &DeviceRequest,
    did: &str,
    chain: &KelChain,
) -> Result<(), ClientError> {
    let refused = |why: &str| ClientError::Poster(why.to_string());
    let state = chain.state();
    let req = &request.signed.req;
    let key = state
        .keys
        .get(&request.by)
        .filter(|k| k.scopes.is_empty() && state.key_valid_at(&k.id, chain.head().seq))
        .ok_or_else(|| refused("the poster is no device key valid at the head"))?;
    if req.key_id != request.by
        || req.did != did
        || req.method != "POST"
        || req.path != format!("/v1/requests/{}", chain.id())
    {
        return Err(refused("the signed request is for another post"));
    }
    let posted = PostedRequest {
        body: request.body.clone(),
        expires: request.expires,
    };
    if req.body_hash != hash_bytes(&body_bytes(&posted)?) {
        return Err(refused("the signed request covers another body"));
    }
    if chain.hash_at(req.kel_seq) != Some(&req.kel_hash)
        || !state.key_valid_at(&key.id, req.kel_seq)
    {
        return Err(refused(
            "the signed request names a position the log does not hold",
        ));
    }
    let sig = decode_proof_value(&request.signed.sig).ok_or_else(|| refused("signature"))?;
    if !verify_signed(REQUEST_DOMAIN, req, &key.sign, &sig) {
        return Err(refused("signature"));
    }
    Ok(())
}

/// Refused when `request` no longer holds at `now` and at `chain`'s head: it expired, or a
/// `confirm-revoke` names a key that is not valid there (revoked since, or never in the log).
fn check_current(request: &DeviceRequest, chain: &KelChain, now: u64) -> Result<(), ClientError> {
    if request.expires <= now {
        return Err(ClientError::Protocol("the request expired".into()));
    }
    if let DeviceRequestBody::ConfirmRevoke { key_ids, .. } = &request.body {
        let state = chain.state();
        if let Some(id) = key_ids
            .iter()
            .find(|id| !state.keys.contains_key(*id) || !state.key_valid_at(id, chain.head().seq))
        {
            return Err(ClientError::Protocol(format!(
                "{id} is no device key valid at the head"
            )));
        }
    }
    Ok(())
}

/// The person said yes to `request` of `did`'s box, the executor's identity: does what it asks
/// with one unlock, then deletes it (a failed deletion is in [`Answered`], not an error).
/// Refused before the unlock when its poster did not sign it ([`check_poster`]), when it no
/// longer holds against the log and the clock (expired, or a `confirm-revoke` naming a key not
/// valid at the head), or when the poster may not keep the master key
/// ([`master::check_keeper`]).
pub async fn answer<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    request: &DeviceRequest,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Answered, ClientError> {
    let scid = scid_of(did)?;
    let ends: &[_] = match &request.body {
        DeviceRequestBody::ConfirmRevoke {
            key_ids,
            rotate: false,
            ..
        } => key_ids,
        _ => &[],
    };
    // A `revoke` without a `since`: it does not replace a kept one that has one.
    let MasterLog {
        events,
        chain,
        replaces,
    } = master_log_ending(executor, vault, did, ends, Ending::Revoke).await?;
    check_poster(request, did, &chain)?;
    check_current(request, &chain, clock.now())?;
    match &request.body {
        DeviceRequestBody::SendMaster {} => {
            master::check_keeper(&events, &chain, &request.by)?;
            let unlocked = vault.unlock(&scid, MasterUse::SendMaster, clock.now())?;
            let sent = master::send_with(
                executor,
                vault,
                &events,
                &chain,
                did,
                &unlocked,
                &request.by,
                clock,
                random,
            )
            .await?;
            let deleted = async {
                let store = store_of(executor, did).await?;
                // Another flow may have used the master key at a later head since `chain` was
                // read.
                check_used(vault, &scid, &chain, None)?;
                // An unlock that expired meanwhile signs no deletion.
                let signer = unlocked.signer(clock.now())?;
                delete(executor, &store, &chain, signer, &request.id, clock, random).await
            }
            .await;
            Ok(Answered::MasterSent { sent, deleted })
        }
        DeviceRequestBody::ConfirmRevoke { rotate: true, .. } => Err(ClientError::NeedsWords),
        DeviceRequestBody::ConfirmRevoke { key_ids, .. } => {
            let unlocked = vault.unlock(&scid, MasterUse::Revoke, clock.now())?;
            let signer = unlocked.signer(clock.now())?;
            let revoked = revoke_with(
                executor,
                vault,
                did,
                &chain,
                signer,
                key_ids,
                None,
                replaces.as_ref(),
                random,
            )
            .await?;
            let deleted = async {
                let store = store_of(executor, did).await?;
                // The last await before the deletion is signed, so this read's check covers it.
                // Still the path that ends keys: a broken vault does not stop the deletion.
                let log = master_log_ending(executor, vault, did, key_ids, Ending::Revoke).await?;
                let signer = unlocked.signer(clock.now())?;
                delete(
                    executor,
                    &store,
                    &log.chain,
                    signer,
                    &request.id,
                    clock,
                    random,
                )
                .await
            }
            .await;
            Ok(Answered::Revoked { revoked, deleted })
        }
    }
}

/// [`answer`] with the 12 `words`, which a `confirm-revoke` asking for a rotation needs. A
/// `confirm-revoke` answered here always rotates, whether or not it asked to: the
/// `rotate` to master *n*+1 is published first (it unlinks the listed keys still valid, so the
/// log shows them ended there), then the listed keys are revoked with master
/// *n*+1 ([`super::revoke::revoke_and_rotate`]; this device keeps *n*+1 and sends it to the apps
/// that kept the master key, never to the keys being revoked), and the request is deleted with
/// master *n*+1. The revoke carries `since` (ms; `None` is the revoke's own append time), the
/// same `since` [`super::revoke::revoke_and_rotate`] takes. A rotation that landed with a revoke
/// that failed is `RotatedNotRevoked`, the
/// request stays, and [`finish_answer`] publishes only the revoke (answering again would rotate
/// again). A request of another kind is answered as [`answer`] does.
#[allow(clippy::too_many_arguments)]
pub async fn answer_with_words<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    request: &DeviceRequest,
    words: &ad4m_identity_core::words::Words,
    since: Option<u64>,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Answered, ClientError> {
    let DeviceRequestBody::ConfirmRevoke { key_ids, .. } = &request.body else {
        return answer(executor, vault, did, request, clock, random).await;
    };
    let chain = chain_of(executor, did).await?;
    check_poster(request, did, &chain)?;
    check_current(request, &chain, clock.now())?;
    let rotated =
        revoke_and_rotate(executor, vault, did, key_ids, since, words, clock, random).await?;
    // The rotation is public from here: a failed delete is reported with it, not as an error.
    let deleted = async {
        let signer = master_of(&ad4m_identity_core::words::seed(words), rotated.index)?;
        let store = store_of(executor, did).await?;
        // The last await before the deletion is signed, so this read's check covers it.
        // The same narrowing read as a confirm-revoke without the words: a vault that cannot
        // be read does not keep an answered request, and a served or forked log still refuses.
        let log = master_log_ending(executor, vault, did, key_ids, Ending::revoking(since)).await?;
        delete(
            executor,
            &store,
            &log.chain,
            &signer,
            &request.id,
            clock,
            random,
        )
        .await
    }
    .await;
    Ok(Answered::Rotated { rotated, deleted })
}

/// The resume of [`answer_with_words`] after `RotatedNotRevoked`: [`finish_revoke`] publishes
/// only the revoke of `pending` (with `since`, which the caller may correct), then the request
/// is deleted with master `pending.index`. The revoke stands whatever the delete says.
#[allow(clippy::too_many_arguments)]
pub async fn finish_answer<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    request: &DeviceRequest,
    words: &ad4m_identity_core::words::Words,
    pending: &PendingRevoke,
    since: Option<u64>,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<(Revoked, Result<(), ClientError>), ClientError> {
    let revoked = finish_revoke(executor, vault, did, words, pending, since, clock, random).await?;
    let deleted = async {
        let signer = master_of(&ad4m_identity_core::words::seed(words), pending.index)?;
        let store = store_of(executor, did).await?;
        // The last await before the deletion is signed, so this read's check covers it.
        // The same narrowing read as a confirm-revoke without the words: a vault that cannot
        // be read does not keep an answered request, and a served or forked log still refuses.
        let log = master_log_ending(
            executor,
            vault,
            did,
            &pending.key_ids,
            Ending::revoking(since),
        )
        .await?;
        delete(
            executor,
            &store,
            &log.chain,
            &signer,
            &request.id,
            clock,
            random,
        )
        .await
    }
    .await;
    Ok((revoked, deleted))
}

/// The device's side: asks a holder for the current master key (a `send-master` request,
/// posted with this executor's device key; it lives until `expires`, default 7 days). Answers
/// the request's id.
pub async fn ask_for_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    expires: Option<u64>,
) -> Result<String, ClientError> {
    Ok(executor
        .post_request(&DeviceRequestBody::SendMaster {}, expires)
        .await?)
}

/// The device's side: asks a holder to revoke `key_ids` of `did`, its executor's identity,
/// and with `rotate` to replace the master key too ("Also replace my master key": a
/// `rotate` event, then the revoke; the holder needs the 12 words for it). Refused before the post when no key is named,
/// a named key is not valid at the head, or `did` is not the identity this executor speaks for
/// (the post is signed for that identity). Answers the request's id.
pub async fn ask_confirm_revoke<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
    key_ids: &[String],
    rotate: bool,
    expires: Option<u64>,
) -> Result<String, ClientError> {
    if key_ids.is_empty() {
        return Err(ClientError::Protocol("a revocation names a key".into()));
    }
    let status = executor.status().await?;
    if status.did.as_deref() != Some(did) {
        return Err(ClientError::Protocol(format!(
            "the executor's device key is no device of {did}"
        )));
    }
    let chain = chain_of(executor, did).await?;
    let state = chain.state();
    if let Some(id) = key_ids
        .iter()
        .find(|id| !state.keys.contains_key(*id) || !state.key_valid_at(id, chain.head().seq))
    {
        return Err(ClientError::Protocol(format!(
            "{id} is no device key valid at the head"
        )));
    }
    let body = DeviceRequestBody::ConfirmRevoke {
        key_ids: key_ids.to_vec(),
        rotate,
    };
    Ok(executor.post_request(&body, expires).await?)
}

/// Deletes request `id` of `chain`'s identity with a store request for `store` that `signer`
/// signs at `chain`'s head. Signs before its first await, so the caller's check of `chain`
/// against the vault still holds. One the store no longer holds (it expired, or its poster's
/// key left the log) is gone already.
async fn delete<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    store: &str,
    chain: &KelChain,
    signer: &dyn MasterSigner,
    id: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<(), ClientError> {
    let by = master_at_head(chain, signer)?;
    let at = MasterPosition {
        did: &chain.state().did,
        store,
        by: &by,
    };
    let path = format!("/v1/requests/{}/{id}", chain.id());
    let request = master_request(&at, signer, "DELETE", &path, b"", random, clock.now())?;
    match executor.delete_request(id, &request).await {
        Err(e) if e.code != 404 => Err(e.into()),
        _ => Ok(()),
    }
}
