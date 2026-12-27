//! `cancel`: the current master key ends a pending event of its identity (a `recover` that the
//! owner did not start, or a `guard` the owner changed their mind on). The store takes the
//! request from the current master key only: a device key is refused.

use ad4m_identity_core::words::{self, Words};

use super::rotate::{current_index, master_of};
use super::FlowCtx;
use crate::executor::{ExecutorRpc, PendingChange};
use crate::request::{chain_of, master_at_head, master_request, store_of, MasterPosition};
use crate::ClientError;

/// Cancels pending event `id` of `did`. `words` derive the current master key.
pub async fn cancel<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    did: &str,
    words: &Words,
    id: &str,
) -> Result<PendingChange, ClientError> {
    let seed = words::seed(words);
    let chain = chain_of(ctx.executor, did).await?;
    let signer = master_of(&seed, current_index(&chain, &seed)?)?;
    let store = store_of(ctx.executor, did).await?;
    let by = master_at_head(&chain, &signer)?;
    let at = MasterPosition {
        did,
        store: &store,
        by: &by,
    };
    let path = format!("/v1/logs/{}/pending/{id}/cancel", chain.id());
    let request = master_request(
        &at,
        &signer,
        "POST",
        &path,
        b"",
        ctx.random,
        ctx.clock.now(),
    )?;
    Ok(ctx.executor.cancel_pending(id, &request).await?)
}
