//! `vouch`: two people make a relationship credential (VRC) of their devices, and a third
//! checks it.
//!
//! The executor does the signing (`identity.vrc*`); it keeps no credential. The credential
//! lives in the identity's private record (`PrivateRecord::credentials`, spec section 17),
//! which the executor never opens, so this flow writes it ([`crate::record::write`], with
//! [`Change::Credential`]) and reads it ([`credentials`]). The app runs:
//!
//! 1. The first person shows [`offer`] as a QR code.
//! 2. The second scans it and runs [`propose`]; the sealed text it answers goes back to the
//!    first person by QR code or NFC (the store's inbox takes no message of another identity).
//! 3. The first runs [`receive`] on that text: the credential is checked and written to the
//!    record, and the answer is the sealed accept, which goes back the same way.
//! 4. The second runs [`receive`] on the accept and writes the same credential.
//!
//! The record syncs between the devices of one identity through the store, so each of them
//! reads the credential once the write has landed.
//!
//! The app does not take the executor's word: [`receive`] and [`check`] read both logs through
//! the executor, fold them here and run `ad4m_identity_core::vrc::check_vrc` on them. A
//! credential that fails is not written.
//!
//! The executor spends the offer or the proposal when it opens the message. A write that
//! fails after that (the store is out of reach) leaves the credential unwritten, and the two
//! people make it again.

use ad4m_identity_core::lookup::ChainLookup;
use ad4m_identity_core::vrc::{check_vrc, Vrc};

use crate::executor::{ExecutorRpc, ViaExecutor, VrcOffer, VrcReceived};
use crate::record::{self, Change};
use crate::request::chain_of;
use crate::vault::Vault;
use crate::{ClientError, Clock, Random};

/// The offer to show as a QR code (it stays open for five minutes).
pub async fn offer<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> Result<VrcOffer, ClientError> {
    Ok(executor.vrc_offer().await?)
}

/// The proposal for the offer the other person showed, sealed to its device. `context` says
/// what the relationship is (1 to 128 bytes).
pub async fn propose<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    offer: &VrcOffer,
    context: &str,
) -> Result<String, ClientError> {
    Ok(executor.vrc_propose(offer, context).await?)
}

/// Opens a sealed proposal or accept, checks the credential against both logs read fresh, and
/// writes it to the private record of `did`, this executor's identity. A credential that
/// fails the check is an error and is not written; a later `revoke` in a log ends one that
/// was.
pub async fn receive<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    clock: &dyn Clock,
    random: &dyn Random,
    did: &str,
    sealed: &str,
) -> Result<VrcReceived, ClientError> {
    let received = executor.vrc_receive(sealed).await?;
    check(executor, clock, &received.vrc).await?;
    record::write(
        executor,
        vault,
        did,
        &[Change::Credential(received.vrc.clone())],
        random,
    )
    .await?;
    Ok(received)
}

/// The credentials in the private record of `did`, as the record keeps them: none before the
/// first write.
pub async fn credentials<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
) -> Result<Vec<Vrc>, ClientError> {
    Ok(record::read(executor, vault, did)
        .await?
        .map(|opened| opened.record.credentials)
        .unwrap_or_default())
}

/// Checks `vrc` against the logs of both its identities, read through the executor.
pub async fn check<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    clock: &dyn Clock,
    vrc: &Vrc,
) -> Result<(), ClientError> {
    let a = chain_of(executor, &vrc.a).await?;
    let b = chain_of(executor, &vrc.b).await?;
    let lookup = ChainLookup::new().with(&a).with(&b);
    check_vrc(vrc, &lookup, clock.now().saturating_mul(1000))
        .map_err(|e| ClientError::Protocol(format!("the credential does not hold: {e}")))
}
