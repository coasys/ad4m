//! `vouch`: two people make a relationship credential (VRC) of their devices, and a third
//! checks it.
//!
//! The executor does the signing and keeps the credential (`identity.vrc*`); this flow is what
//! the app runs around it:
//!
//! 1. The first person shows [`offer`] as a QR code.
//! 2. The second scans it and runs [`propose`]; the sealed text it answers goes back to the
//!    first person by QR code or NFC (the store's inbox takes no message of another identity).
//! 3. The first runs [`receive`] on that text: the credential is stored and the answer is the
//!    sealed accept, which goes back the same way.
//! 4. The second runs [`receive`] on the accept and stores the same credential.
//!
//! The app does not take the executor's word: [`receive`] and [`check`] read both logs through
//! the executor, fold them here and run `ad4m_identity_core::vrc::check_vrc` on them.

use ad4m_identity_core::lookup::ChainLookup;
use ad4m_identity_core::vrc::{check_vrc, Vrc};

use crate::executor::{ExecutorRpc, ViaExecutor, VrcOffer, VrcReceived};
use crate::request::chain_of;
use crate::{ClientError, Clock};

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

/// Opens a sealed proposal or accept. The credential the executor stored is checked here too,
/// against both logs read fresh: a credential that fails is an error, and the executor keeps it
/// (`identity.vrcs` lists it; a later `revoke` in a log ends it).
pub async fn receive<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    clock: &dyn Clock,
    sealed: &str,
) -> Result<VrcReceived, ClientError> {
    let received = executor.vrc_receive(sealed).await?;
    check(executor, clock, &received.vrc).await?;
    Ok(received)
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
