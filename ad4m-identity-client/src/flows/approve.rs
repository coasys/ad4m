//! `approve`: a guardian approves the `recover` of another identity.
//!
//! The guardian's executor signs the approval with its device key, at the head of the guardian's
//! own log (`identity.approveRecovery`). Before it asks, this flow reads the owner's log and
//! refuses a request whose `prev` is not the owner's head: an approval pins one head, and a
//! guardian does not sign for a state of the log it cannot see.

use ad4m_identity_core::Approval;

use super::FlowCtx;
use crate::executor::{ApprovalRequest, ExecutorRpc};
use crate::request::chain_of;
use crate::ClientError;

/// The approval of this executor's identity for the `recover` in `request`.
pub async fn approve<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    request: &ApprovalRequest,
) -> Result<Approval, ClientError> {
    let chain = chain_of(ctx.executor, &request.owner).await?;
    if chain.head().hash != request.prev {
        return Err(ClientError::Protocol(format!(
            "the log of {} is at another head than the request names",
            request.owner
        )));
    }
    Ok(ctx.executor.approve_recovery(request).await?)
}
