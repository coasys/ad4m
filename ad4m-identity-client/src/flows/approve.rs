//! `approve`: a guardian approves the `recover` of another identity.
//!
//! The guardian's executor signs the approval with its device key, at the head of the guardian's
//! own log (`identity.approveRecovery`). The approval carries two more things:
//!
//! - the **nonce** the recovering device showed in person ([`RecoveryAsk::nonce`]); the approval
//!   signs it;
//! - the guardian's **credential** with the owner (a relationship credential, `vouch.rs`). The
//!   executor keeps none: this flow reads the guardian's private record, takes the oldest
//!   credential that links the guardian and the owner and still checks against both logs, and
//!   hands it to the executor, which signs over its id. A guardian that holds none refuses.
//!
//! Before it asks, this flow reads the owner's log and refuses a request whose `prev` is not the
//! owner's head: an approval pins one head, and a guardian does not sign for a state of the log
//! it cannot see.
//!
//! With the approval the guardian also gives back its share of the owner's guardians key, when
//! it holds one for the policy the owner's log commits to ([`ad4m_identity_core::guardian_shares::HeldShare`]).
//! The share goes out sealed to the share key in the ask ([`RecoveryAsk::share_key`]), which the
//! recovering device made for this recovery and showed in the same handover as the nonce; it
//! keeps the secret half in memory, and no one else opens the share.

use ad4m_identity_core::guardian_shares::{SealedShare, ShareHeader};
use ad4m_identity_core::vrc::Vrc;
use ad4m_identity_core::{scid_of, Approval, Multikey};

use super::recover::RecoveryAsk;
use super::vouch;
use super::FlowCtx;
use crate::executor::{ApprovalRequest, ExecutorRpc};
use crate::record;
use crate::request::chain_of;
use crate::{ClientError, RandomRng};

/// What a guardian gives back for a recovery.
#[derive(Clone, Debug)]
pub struct Approved {
    pub approval: Approval,
    /// The guardian's share of the owner's guardians key, sealed to the share key of the ask.
    /// `None` when the guardian holds none for the owner's current policy.
    pub share: Option<SealedShare>,
}

/// The approval of `guardian` (this executor's identity) for the `recover` in `ask`, with the
/// oldest credential the guardian's record holds with the owner ([`credential_with`]) and its
/// share sealed to the share key of the ask.
pub async fn approve<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    guardian: &str,
    ask: &RecoveryAsk,
) -> Result<Approved, ClientError> {
    let vrc = credential_with(ctx, guardian, &ask.owner).await?;
    approve_with(ctx, guardian, ask, vrc).await
}

/// [`approve`] with the credential `vrc` that the caller names, not the oldest the record holds:
/// a guardian whose record holds a younger one too approves with the one the caller picks.
pub async fn approve_with<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    guardian: &str,
    ask: &RecoveryAsk,
    vrc: Vrc,
) -> Result<Approved, ClientError> {
    let chain = chain_of(ctx.executor, &ask.owner).await?;
    if chain.head().hash != ask.prev {
        return Err(ClientError::Protocol(format!(
            "the log of {} is at another head than the request names",
            ask.owner
        )));
    }
    let request = ApprovalRequest {
        owner: ask.owner.clone(),
        prev: ask.prev.clone(),
        new_master: ask.new_master.clone(),
        next: ask.next.clone(),
        nonce: ask.nonce.clone(),
        vrc,
    };
    let approval = ctx.executor.approve_recovery(&request).await?;
    let share = share_for(
        ctx,
        guardian,
        &ask.owner,
        chain.state().recovery.as_deref(),
        &ask.share_key,
    )
    .await?;
    Ok(Approved { approval, share })
}

/// The oldest credential in the private record of `me` that links `me` and `owner` and checks
/// against both logs. The oldest is the one most likely to be old enough for the store.
pub async fn credential_with<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    me: &str,
    owner: &str,
) -> Result<Vrc, ClientError> {
    let mut held: Vec<Vrc> = vouch::credentials(ctx.executor, ctx.vault, me)
        .await?
        .into_iter()
        .filter(|vrc| vrc.partner_of(me) == Some(owner))
        .collect();
    held.sort_by_key(|vrc| vrc.issued_ms);
    for vrc in held {
        if vouch::check(ctx.executor, ctx.clock, &vrc).await.is_ok() {
            return Ok(vrc);
        }
    }
    Err(ClientError::Protocol(format!(
        "{me} holds no relationship credential with {owner} that checks: a guardian needs one"
    )))
}

/// The share of `own` for the guardians key of `owner` and the policy `commitment` the owner's
/// log holds, sealed to `share_key`.
async fn share_for<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    own: &str,
    owner: &str,
    commitment: Option<&str>,
    share_key: &Multikey,
) -> Result<Option<SealedShare>, ClientError> {
    let (Some(commitment), Some(own_scid), Some(owner_scid)) =
        (commitment, scid_of(own), scid_of(owner))
    else {
        return Ok(None);
    };
    let Some(opened) = record::read(ctx.executor, ctx.vault, own).await? else {
        return Ok(None);
    };
    // A share made for an older policy opens nothing the log's policy needs.
    let Some(held) = opened
        .record
        .guardian_shares
        .iter()
        .find(|held| held.for_did == owner && held.policy_hash == commitment)
    else {
        return Ok(None);
    };
    let header = ShareHeader {
        owner: owner_scid.to_string(),
        guardian: own_scid.to_string(),
        label: owner_scid.to_string(),
        policy_hash: held.policy_hash.clone(),
        threshold: held.threshold,
    };
    Ok(Some(SealedShare::seal(
        header,
        &held.bytes()?,
        share_key,
        &mut RandomRng(ctx.random),
    )?))
}
