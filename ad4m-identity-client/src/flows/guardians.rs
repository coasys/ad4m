//! `guardians`: name the guardians of an identity.
//!
//! A `guard` event puts the hash of a [`GuardianPolicy`] into the log; the policy itself (who the
//! guardians are, how many must approve, how long a recovery waits) stays out of the log. The
//! owner keeps it in the private record (`safeguards.guardians`), so a person who lost the 12
//! words and the master key can still reveal it in a `recover` from a device that opens the
//! record.
//!
//! 1. [`GuardiansFlow::start`] checks the guardians (each must hold a relationship credential
//!    with `did` in the private record: a guardian approves with it) and builds the `guard`, signed by the
//!    current master key, which the 12 words derive. Nothing leaves the device.
//! 2. [`GuardiansFlow::finish`] writes the policy into the record first (custody before
//!    publish), then posts the `guard` to the store, which holds it for its change delay
//!    ([`PendingChange`]) and appends it after that, unless another event lands first.

use ad4m_identity_core::build;
use ad4m_identity_core::record::PrivateRecord;
use ad4m_identity_core::words::{Seed, Words};
use ad4m_identity_core::{policy_hash, scid_of, Event, GuardianPolicy};

use super::approve::credential_with;
use super::rotate::{current_index, master_of};
use super::FlowCtx;
use crate::executor::{ExecutorRpc, PendingChange};
use crate::record::{self, guardians_of, Change};
use crate::request::{b58_random, chain_of};
use crate::ClientError;

/// A `guard` built and a policy chosen, not yet sent.
#[derive(Clone, Debug)]
pub struct GuardiansDraft {
    pub policy: GuardianPolicy,
    pub event: Event,
}

pub struct GuardiansFlow;

impl GuardiansFlow {
    /// The `guard` of `did` for `guardians` (DIDs; any order), of whom `threshold` must
    /// approve a recovery that then waits `delay_s` seconds. `words` derive the master key that
    /// signs the `guard`.
    pub async fn start<R: ExecutorRpc>(
        ctx: &FlowCtx<'_, R>,
        did: &str,
        words: &Words,
        guardians: &[String],
        threshold: u32,
        delay_s: u64,
    ) -> Result<GuardiansDraft, ClientError> {
        let mut sorted = guardians.to_vec();
        sorted.sort();
        sorted.dedup();
        if sorted.len() != guardians.len() {
            return Err(ClientError::Protocol(
                "a guardian is named twice".to_string(),
            ));
        }
        let policy = GuardianPolicy {
            guardians: sorted,
            threshold,
            delay_s,
            salt: b58_random(ctx.random, 16),
        };
        policy
            .check(did)
            .map_err(|e| ClientError::Protocol(format!("the guardian policy is refused: {e}")))?;
        if scid_of(did).is_none() {
            return Err(ClientError::Protocol(format!(
                "{did} is not a did:scid:coasys:1"
            )));
        }
        // A guardian must hold a credential with this identity before the guard: an approval
        // carries it. The age is not checked here: the credential may mature during the delay.
        for guardian in &policy.guardians {
            credential_with(ctx, did, guardian).await?;
        }
        let seed: Seed = ad4m_identity_core::words::seed(words);
        let chain = chain_of(ctx.executor, did).await?;
        let index = current_index(&chain, &seed)?;
        let signer = master_of(&seed, index)?;
        let commitment = build::guard_commitment(&policy)?;
        let event = build::guard(&chain, &signer, &commitment)?;
        Ok(GuardiansDraft { policy, event })
    }

    /// Keeps the policy in the record of `did`, then posts the `guard` to the store's waiting
    /// list. A failed post leaves a policy in the record that no log commits to: nothing reads it
    /// until a `guard` for it lands.
    pub async fn finish<R: ExecutorRpc>(
        ctx: &FlowCtx<'_, R>,
        did: &str,
        draft: GuardiansDraft,
    ) -> Result<PendingChange, ClientError> {
        record::write(
            ctx.executor,
            ctx.vault,
            did,
            &[Change::Guardians(draft.policy.clone())],
            ctx.random,
        )
        .await?;
        Ok(ctx.executor.post_pending(&draft.event).await?)
    }

    /// The guardian policy the record of `did` holds, which the owner reveals in a `recover`.
    pub async fn policy_of<R: ExecutorRpc>(
        ctx: &FlowCtx<'_, R>,
        did: &str,
    ) -> Result<Option<GuardianPolicy>, ClientError> {
        let opened = record::read(ctx.executor, ctx.vault, did).await?;
        Ok(opened.and_then(|o| policy_in(&o.record)))
    }
}

fn policy_in(record: &PrivateRecord) -> Option<GuardianPolicy> {
    guardians_of(record)
}

/// The hash a `guard` of `policy` puts in the log.
pub fn commitment_of(policy: &GuardianPolicy) -> Result<String, ClientError> {
    policy_hash(policy).map_err(|e| ClientError::Protocol(e.to_string()))
}
