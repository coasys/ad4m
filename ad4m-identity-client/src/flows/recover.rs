//! `recover`: a person who lost the 12 words and the master key takes the identity back with
//! the approvals of their guardians.
//!
//! 1. [`ask_of`] derives the new master key from the *new* 12 words (the master after the log's
//!    current one) and the commitment to the next, and answers the [`RecoveryAsk`] one guardian
//!    signs. It pins the head of the owner's log and holds a fresh in-person nonce: the app
//!    shows the ask to that guardian (a QR code), one ask for each guardian, and keeps the
//!    nonces it issued.
//! 2. Each guardian approves through [`super::approve::approve`]: the approval signs the nonce
//!    and carries the guardian's credential with the owner.
//! 3. [`recover`] builds the `recover` event (it reveals the policy, lists the nonces it
//!    issued, carries the approvals, and is signed by the new master key alone) and posts it to
//!    the store. The store holds it for the policy's delay ([`PendingChange`]); the owner can
//!    cancel it before then with the current master key ([`super::cancel::cancel`]), and any
//!    other event that lands first ends it.

use ad4m_identity_core::build;
use ad4m_identity_core::vrc::NONCE_LEN;
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{Approval, GuardianPolicy, KelChain};
use serde::{Deserialize, Serialize};

use super::rotate::master_of;
use super::FlowCtx;
use crate::executor::{ExecutorRpc, PendingChange};
use crate::request::{b58_random, chain_of};
use crate::ClientError;

/// What the recovering device shows one guardian in person: the `recover` of `owner` that
/// extends the log at `prev`, to `new_master` with the commitment `next`, and a fresh `nonce`.
/// The guardian's approval signs all of it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RecoveryAsk {
    pub owner: String,
    pub prev: String,
    pub new_master: String,
    pub next: String,
    /// The in-person nonce: base58btc of 16 bytes, used by this guardian's approval only.
    pub nonce: String,
}

/// The index of the master key a `recover` of `chain` reveals.
fn new_index(chain: &KelChain) -> Result<u32, ClientError> {
    u32::try_from(chain.state().masters.len())
        .map_err(|_| ClientError::Protocol("the log lists too many masters".into()))
}

/// What a guardian approves for a `recover` of `owner` to the master key of `new_words`, with a
/// nonce this call issued. Call it once for each guardian and keep the nonces.
pub async fn ask_of<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    new_words: &Words,
) -> Result<RecoveryAsk, ClientError> {
    let chain = chain_of(ctx.executor, owner).await?;
    let (new_master, next) = target_of(&chain, new_words)?;
    Ok(RecoveryAsk {
        owner: owner.to_string(),
        prev: chain.head().hash.clone(),
        new_master,
        next,
        nonce: b58_random(ctx.random, NONCE_LEN),
    })
}

/// The new master key and the commitment to the next one, for a `recover` of `chain`.
fn target_of(chain: &KelChain, new_words: &Words) -> Result<(String, String), ClientError> {
    let seed = words::seed(new_words);
    let index = new_index(chain)?;
    let master = master_of(&seed, index)?;
    let (next, _) = words::next_commitment(&seed, index + 1)?;
    Ok((ad4m_identity_core::build::Signer::key(&master), next))
}

/// Posts the `recover` of `owner` with `approvals` (any order) and the revealed `policy`. The
/// new master key is that of `new_words`. `issued` are the nonces [`ask_of`] issued: an approval
/// whose nonce is not among them is refused here, and the event lists the nonce of each
/// approval (the new master signs the list). The store checks the policy against the `guard`,
/// the approvals and their credentials against the guardians' logs, the age of the credentials,
/// and the head; a refusal comes back as an error.
pub async fn recover<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    issued: &[String],
    approvals: Vec<Approval>,
    policy: &GuardianPolicy,
    new_words: &Words,
) -> Result<PendingChange, ClientError> {
    if let Some(stranger) = approvals.iter().find(|a| !issued.contains(&a.nonce)) {
        return Err(ClientError::Protocol(format!(
            "the approval by {} carries a nonce this device did not issue",
            stranger.guardian
        )));
    }
    let chain = chain_of(ctx.executor, owner).await?;
    let (_, next) = target_of(&chain, new_words)?;
    let seed = words::seed(new_words);
    let master = master_of(&seed, new_index(&chain)?)?;
    let mut approvals = approvals;
    approvals.sort_by(|a, b| a.guardian.cmp(&b.guardian));
    let nonces = approvals.iter().map(|a| a.nonce.clone()).collect();
    let event = build::recover(&chain, policy, &master, next, nonces, approvals)?;
    Ok(ctx.executor.post_pending(&event).await?)
}
