//! `recover`: a person who lost the 12 words and the master key takes the identity back with
//! the approvals of their guardians.
//!
//! 1. [`ask_of`] derives the new master key from the *new* 12 words (the master after the log's
//!    current one) and the commitment to the next, and answers the [`ApprovalRequest`] each
//!    guardian signs. It pins the head of the owner's log.
//! 2. Each guardian approves through [`super::approve::approve`].
//! 3. [`recover`] builds the `recover` event (it reveals the policy, carries the approvals, and
//!    is signed by the new master key alone) and posts it to the store. The store holds it for
//!    the policy's delay ([`PendingChange`]); the owner can cancel it before then with the
//!    current master key ([`super::cancel::cancel`]), and any other event that lands first
//!    ends it.

use ad4m_identity_core::build;
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{Approval, GuardianPolicy, KelChain};

use super::rotate::master_of;
use super::FlowCtx;
use crate::executor::{ApprovalRequest, ExecutorRpc, PendingChange};
use crate::request::chain_of;
use crate::ClientError;

/// The index of the master key a `recover` of `chain` reveals.
fn new_index(chain: &KelChain) -> Result<u32, ClientError> {
    u32::try_from(chain.state().masters.len())
        .map_err(|_| ClientError::Protocol("the log lists too many masters".into()))
}

/// What the guardians approve for a `recover` of `owner` to the master key of `new_words`.
pub async fn ask_of<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    new_words: &Words,
) -> Result<ApprovalRequest, ClientError> {
    let chain = chain_of(ctx.executor, owner).await?;
    request_for(&chain, owner, new_words)
}

fn request_for(
    chain: &KelChain,
    owner: &str,
    new_words: &Words,
) -> Result<ApprovalRequest, ClientError> {
    let seed = words::seed(new_words);
    let index = new_index(chain)?;
    let master = master_of(&seed, index)?;
    let (next, _) = words::next_commitment(&seed, index + 1)?;
    Ok(ApprovalRequest {
        owner: owner.to_string(),
        prev: chain.head().hash.clone(),
        new_master: ad4m_identity_core::build::Signer::key(&master),
        next,
    })
}

/// Posts the `recover` of `owner` with `approvals` (any order) and the revealed `policy`. The
/// new master key is that of `new_words`. The store checks the policy against the `guard`, the
/// approvals against the guardians' logs, and the head; a refusal comes back as an error.
pub async fn recover<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    approvals: Vec<Approval>,
    policy: &GuardianPolicy,
    new_words: &Words,
) -> Result<PendingChange, ClientError> {
    let chain = chain_of(ctx.executor, owner).await?;
    let ask = request_for(&chain, owner, new_words)?;
    let seed = words::seed(new_words);
    let master = master_of(&seed, new_index(&chain)?)?;
    let mut approvals = approvals;
    approvals.sort_by(|a, b| a.guardian.cmp(&b.guardian));
    let event = build::recover(&chain, policy, &master, ask.next, approvals)?;
    Ok(ctx.executor.post_pending(&event).await?)
}
