//! `guardians`: name the guardians of an identity.
//!
//! A `guard` event puts the hash of a [`GuardianPolicy`] into the log; the policy itself (who the
//! guardians are, how many must approve, how long a recovery waits) stays out of the log. The
//! owner keeps it in the private record (`safeguards.guardians`), so a person who lost the 12
//! words and the master key can still reveal it in a `recover` from a device that opens the
//! record.
//!
//! The policy also makes a guardians key: a fresh X25519 key pair whose secret exists only as
//! Shamir shares, one per guardian, any `threshold` of which rebuild it. The record is wrapped
//! to the public half (its `"guardians"` entry), so the guardians who complete a recovery
//! restore the whole record, not only the log. A changed policy makes a new key and new shares.
//!
//! 1. [`GuardiansFlow::start`] checks the guardians (each must hold a relationship credential
//!    with `did` in the private record: a guardian approves with it), builds the `guard`, signed
//!    by the current master key (which the 12 words derive), makes the guardians key and splits
//!    it. Each share is sealed to the devices of its guardian ([`SealedShares`]). Nothing leaves
//!    the device.
//! 2. [`GuardiansFlow::finish`] writes the policy and the guardians key into the record first,
//!    signed by the master key (custody before publish), then posts the `guard` to the store,
//!    which holds it for its change delay ([`PendingChange`]) and appends it after that, unless
//!    another event lands first. The owner hands each guardian its sealed shares.
//! 3. [`accept_share`] is the guardian's side: its executor opens the sealed share, and the
//!    guardian keeps it in its own private record ([`HeldShare`]).

use ad4m_identity_core::build;
use ad4m_identity_core::guardian_shares::{
    split_secret, HeldShare, SealedShare, SealedShares, ShareHeader,
};
use ad4m_identity_core::record::{readers, PrivateRecord};
use ad4m_identity_core::words::{self, Seed, Words};
use ad4m_identity_core::{
    policy_hash, scid_of, x25519_multikey_of, Event, GuardianPolicy, Multikey, X25519Secret,
};
use zeroize::Zeroizing;

use super::approve::credential_with;
use super::rotate::{current_index, master_of, recovery_key_of};
use super::FlowCtx;
use crate::executor::{ExecutorRpc, PendingChange};
use crate::record::{self, guardians_of, Change, GuardiansWrite, Reader, RecoveryWrite};
use crate::request::{b58_random, chain_of};
use crate::{ClientError, RandomRng};

/// A `guard` built, a policy chosen and its guardians key split, not yet sent.
#[derive(Clone, Debug)]
pub struct GuardiansDraft {
    pub policy: GuardianPolicy,
    pub event: Event,
    /// The public half of the guardians key this setup made: the record's `guardiansKey`.
    pub guardians_key: Multikey,
    /// The share of each guardian, sealed to the guardian's device keys, by guardian DID. The
    /// owner hands each guardian its own.
    pub shares: SealedShares,
}

pub struct GuardiansFlow;

impl GuardiansFlow {
    /// The `guard` of `did` for `guardians` (DIDs; any order), of whom `threshold` must
    /// approve a recovery that then waits `delay_s` seconds, with the guardians key split among
    /// them. `words` derive the master key that signs the `guard`.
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
        let Some(owner_scid) = scid_of(did) else {
            return Err(ClientError::Protocol(format!(
                "{did} is not a did:scid:coasys:1"
            )));
        };
        // A guardian must hold a credential with this identity before the guard: an approval
        // carries it. The age is not checked here: the credential may mature during the delay.
        for guardian in &policy.guardians {
            credential_with(ctx, did, guardian).await?;
        }
        let seed: Seed = words::seed(words);
        let chain = chain_of(ctx.executor, did).await?;
        let index = current_index(&chain, &seed)?;
        let signer = master_of(&seed, index)?;
        let commitment = build::guard_commitment(&policy)?;
        let event = build::guard(&chain, &signer, &commitment)?;

        let (guardians_key, shares) =
            split_guardians_key(ctx, owner_scid, &policy, &commitment).await?;
        Ok(GuardiansDraft {
            policy,
            event,
            guardians_key,
            shares,
        })
    }

    /// Keeps the policy and the guardians key in the record of `did`, signed by the master key
    /// that `words` derive, then posts the `guard` to the store's waiting list. A failed post
    /// leaves a policy and a key in the record that no log commits to: nothing reads them until
    /// a `guard` for the policy lands. The shares in `draft` are for the owner to hand out.
    pub async fn finish<R: ExecutorRpc>(
        ctx: &FlowCtx<'_, R>,
        did: &str,
        words: &Words,
        draft: &GuardiansDraft,
    ) -> Result<PendingChange, ClientError> {
        let seed: Seed = words::seed(words);
        let chain = chain_of(ctx.executor, did).await?;
        let master = master_of(&seed, current_index(&chain, &seed)?)?;
        let secret = words::recovery_secret(&seed);
        let reader = Reader::Recovery {
            secret: &secret,
            master: &master,
            clock: ctx.clock,
        };
        // Only a master-signed write installs the guardians key.
        record::write_inner(
            ctx.executor,
            ctx.vault,
            did,
            &reader,
            &[Change::Guardians(draft.policy.clone())],
            RecoveryWrite::Replace(&recovery_key_of(&seed)),
            GuardiansWrite::Replace(&draft.guardians_key),
            &|_, _| Ok(()),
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

/// A fresh guardians key, split for `policy`: its public half and each guardian's share, sealed
/// to the devices the guardian's log lists. The secret is wiped before this returns.
async fn split_guardians_key<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner_scid: &str,
    policy: &GuardianPolicy,
    commitment: &str,
) -> Result<(Multikey, SealedShares), ClientError> {
    let threshold = u8::try_from(policy.threshold)
        .map_err(|_| ClientError::Protocol("the threshold is over 255".into()))?;
    let mut bytes = Zeroizing::new([0u8; 32]);
    ctx.random.fill(bytes.as_mut());
    let secret = X25519Secret::from(*bytes);
    let key = x25519_multikey_of(&secret);
    let parts = split_secret(
        &secret,
        policy.threshold as usize,
        policy.guardians.len(),
        &mut RandomRng(ctx.random),
    )?;
    let mut shares = SealedShares::new();
    for (guardian, part) in policy.guardians.iter().zip(parts.iter()) {
        let chain = chain_of(ctx.executor, guardian).await?;
        let devices = readers(chain.state(), chain.head().seq, None, None);
        if devices.is_empty() {
            return Err(ClientError::Protocol(format!(
                "{guardian} lists no device key to seal a share to"
            )));
        }
        let header = ShareHeader {
            owner: owner_scid.to_string(),
            guardian: chain.id().to_string(),
            label: chain.id().to_string(),
            policy_hash: commitment.to_string(),
            threshold,
        };
        let mut sealed = Vec::new();
        for enc in devices.values() {
            sealed.push(SealedShare::seal(
                header.clone(),
                part,
                enc,
                &mut RandomRng(ctx.random),
            )?);
        }
        shares.insert(guardian.clone(), sealed);
    }
    Ok((key, shares))
}

/// The guardian's side: this executor's device opens `sealed` (its `header.label` is this
/// identity's scid, which the executor's `identity.unwrapRecordKey` needs) and the share goes
/// into this identity's own private record, replacing the share it held for `owner`. A share
/// for another owner or another guardian is refused.
pub async fn accept_share<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    sealed: &SealedShare,
) -> Result<(), ClientError> {
    let own = ctx
        .executor
        .status()
        .await?
        .did
        .ok_or_else(|| ClientError::Protocol("this executor speaks for no identity".into()))?;
    let own_scid = scid_of(&own)
        .ok_or_else(|| ClientError::Protocol(format!("{own} is not a did:scid:coasys:1")))?;
    let header = &sealed.header;
    if scid_of(owner) != Some(header.owner.as_str())
        || header.guardian != own_scid
        || header.label != own_scid
    {
        return Err(ClientError::Protocol(
            "the share is not one of this guardian for that owner".into(),
        ));
    }
    let key = ctx.executor.unwrap_record_key(&sealed.wrapped).await?;
    let share = sealed.open_with_key(key.expose(), &header.policy_hash)?;
    let held = HeldShare::new(owner, &header.policy_hash, header.threshold, &share);
    record::write(
        ctx.executor,
        ctx.vault,
        &own,
        &[Change::HeldShare(held)],
        ctx.random,
    )
    .await?;
    Ok(())
}

fn policy_in(record: &PrivateRecord) -> Option<GuardianPolicy> {
    guardians_of(record)
}

/// The hash a `guard` of `policy` puts in the log.
pub fn commitment_of(policy: &GuardianPolicy) -> Result<String, ClientError> {
    policy_hash(policy).map_err(|e| ClientError::Protocol(e.to_string()))
}
