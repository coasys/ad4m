//! `approve`: a guardian approves the `recover` of another identity.
//!
//! The guardian's executor signs the approval with its device key, at the head of the guardian's
//! own log (`identity.approveRecovery`). Before it asks, this flow reads the owner's log and
//! refuses a request whose `prev` is not the owner's head: an approval pins one head, and a
//! guardian does not sign for a state of the log it cannot see.
//!
//! With the approval the guardian also gives back its share of the owner's guardians key, when
//! it holds one for the policy the owner's log commits to ([`HeldShare`]) and the asker names a
//! share key. The share goes out sealed to that key, which the recovering device made for this
//! recovery and keeps in memory; no one else opens it.

use ad4m_identity_core::guardian_shares::{SealedShare, ShareHeader};
use ad4m_identity_core::{scid_of, Approval, Multikey};

use super::FlowCtx;
use crate::executor::{ApprovalRequest, ExecutorRpc};
use crate::record;
use crate::request::chain_of;
use crate::{ClientError, RandomRng};

/// What a guardian gives back for a recovery.
#[derive(Clone, Debug)]
pub struct Approved {
    pub approval: Approval,
    /// The guardian's share of the owner's guardians key, sealed to the asker's share key.
    /// `None` when none was asked, or when the guardian holds none for the owner's current
    /// policy.
    pub share: Option<SealedShare>,
}

/// The approval of this executor's identity for the `recover` in `request`, with its share
/// sealed to `share_key` when given.
pub async fn approve<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    request: &ApprovalRequest,
    share_key: Option<&Multikey>,
) -> Result<Approved, ClientError> {
    let chain = chain_of(ctx.executor, &request.owner).await?;
    if chain.head().hash != request.prev {
        return Err(ClientError::Protocol(format!(
            "the log of {} is at another head than the request names",
            request.owner
        )));
    }
    let approval = ctx.executor.approve_recovery(request).await?;
    let share = match share_key {
        Some(key) => share_for(ctx, request, chain.state().recovery.as_deref(), key).await?,
        None => None,
    };
    Ok(Approved { approval, share })
}

/// This guardian's share of `request.owner`'s guardians key for the policy `commitment` the
/// owner's log holds, sealed to `share_key`.
async fn share_for<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    request: &ApprovalRequest,
    commitment: Option<&str>,
    share_key: &Multikey,
) -> Result<Option<SealedShare>, ClientError> {
    let own = ctx
        .executor
        .status()
        .await?
        .did
        .ok_or_else(|| ClientError::Protocol("this executor speaks for no identity".into()))?;
    let (Some(commitment), Some(own_scid), Some(owner_scid)) =
        (commitment, scid_of(&own), scid_of(&request.owner))
    else {
        return Ok(None);
    };
    let Some(opened) = record::read(ctx.executor, ctx.vault, &own).await? else {
        return Ok(None);
    };
    // A share made for an older policy opens nothing the log's policy needs.
    let Some(held) = opened
        .record
        .guardian_shares
        .iter()
        .find(|held| held.for_did == request.owner && held.policy_hash == commitment)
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
