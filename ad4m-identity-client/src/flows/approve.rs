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

use ad4m_identity_core::vrc::Vrc;
use ad4m_identity_core::Approval;

use super::recover::RecoveryAsk;
use super::vouch;
use super::FlowCtx;
use crate::executor::{ApprovalRequest, ExecutorRpc};
use crate::request::chain_of;
use crate::ClientError;

/// The approval of `guardian` (this executor's identity) for the `recover` in `ask`.
pub async fn approve<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    guardian: &str,
    ask: &RecoveryAsk,
) -> Result<Approval, ClientError> {
    let chain = chain_of(ctx.executor, &ask.owner).await?;
    if chain.head().hash != ask.prev {
        return Err(ClientError::Protocol(format!(
            "the log of {} is at another head than the request names",
            ask.owner
        )));
    }
    let vrc = credential_with(ctx, guardian, &ask.owner).await?;
    let request = ApprovalRequest {
        owner: ask.owner.clone(),
        prev: ask.prev.clone(),
        new_master: ask.new_master.clone(),
        next: ask.next.clone(),
        nonce: ask.nonce.clone(),
        vrc,
    };
    Ok(ctx.executor.approve_recovery(&request).await?)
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
