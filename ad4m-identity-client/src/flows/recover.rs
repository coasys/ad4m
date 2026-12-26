//! `recover`: a person who lost the 12 words and the master key takes the identity back with
//! the approvals of their guardians.
//!
//! 1. [`ask_of`] derives the new master key from the *new* 12 words (the master after the log's
//!    current one) and the commitment to the next, and answers the [`RecoveryAsk`] one guardian
//!    signs. It pins the head of the owner's log, holds a fresh in-person nonce and names the
//!    [`ShareKey`] of this recovery: the app shows the ask to that guardian (one QR code carries
//!    the nonce and the share key together), one ask for each guardian, and keeps the nonces it
//!    issued.
//! 2. Each guardian approves through [`super::approve::approve`]: the approval signs the nonce,
//!    carries the guardian's credential with the owner, and comes with the guardian's share of
//!    the guardians key, sealed to the share key of the ask.
//! 3. [`recover`] builds the `recover` event (it reveals the policy, lists the nonces it
//!    issued, carries the approvals, and is signed by the new master key alone) and posts it to
//!    the store. The store holds it for the policy's delay ([`PendingChange`]); the owner can
//!    cancel it before then with the current master key ([`super::cancel::cancel`]), and any
//!    other event that lands first ends it.
//! 4. Once the `recover` has landed, [`recover_record`] rebuilds the guardians key from the
//!    shares the guardians gave with their approvals (sealed to the [`ShareKey`] the new device
//!    made), opens the owner's old private record through it and writes the record again under
//!    the new master key and the new words' recovery key. A restore or an enrolment follows, and
//!    reads that record.

use ad4m_identity_core::build;
use ad4m_identity_core::guardian_shares::{combine_secret, SealedShare};
use ad4m_identity_core::vrc::NONCE_LEN;
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{
    policy_hash, scid_of, x25519_multikey_of, Approval, GuardianPolicy, KelChain, Multikey,
    X25519Secret,
};
use serde::{Deserialize, Serialize};
use zeroize::Zeroizing;

use super::rotate::{current_index, master_of, recovery_key_of};
use super::FlowCtx;
use crate::executor::{ExecutorRpc, PendingChange};
use crate::record::{self, GuardiansWrite, Reader, RecoveryWrite};
use crate::request::{b58_random, chain_of, master_log_of};
use crate::{ClientError, Random};

/// What the recovering device shows one guardian in person, in one handover: the `recover` of
/// `owner` that extends the log at `prev`, to `new_master` with the commitment `next`, a fresh
/// `nonce`, and the `share_key` the guardian seals its share to. The guardian's approval signs
/// all of it but the share key; the share key is public and signs nothing.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RecoveryAsk {
    pub owner: String,
    pub prev: String,
    pub new_master: String,
    pub next: String,
    /// The in-person nonce: base58btc of 16 bytes, used by this guardian's approval only.
    pub nonce: String,
    /// The public half of the [`ShareKey`] of this recovery. The same in the ask of each
    /// guardian.
    pub share_key: Multikey,
}

/// The index of the master key a `recover` of `chain` reveals.
fn new_index(chain: &KelChain) -> Result<u32, ClientError> {
    u32::try_from(chain.state().masters.len())
        .map_err(|_| ClientError::Protocol("the log lists too many masters".into()))
}

/// What a guardian approves for a `recover` of `owner` to the master key of `new_words`, with a
/// nonce this call issued and the public half of `share_key`. Call it once for each guardian and
/// keep the nonces.
pub async fn ask_of<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    new_words: &Words,
    share_key: &ShareKey,
) -> Result<RecoveryAsk, ClientError> {
    let chain = chain_of(ctx.executor, owner).await?;
    let (new_master, next) = target_of(&chain, new_words)?;
    Ok(RecoveryAsk {
        owner: owner.to_string(),
        prev: chain.head().hash.clone(),
        new_master,
        next,
        nonce: b58_random(ctx.random, NONCE_LEN),
        share_key: share_key.public().clone(),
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

/// The key a recovering device makes, before [`ask_of`], for the guardians' shares: its public
/// half goes to each guardian in the ask ([`RecoveryAsk::share_key`]), and the secret stays in
/// this client's memory, like the new words, until [`recover_record`] has opened the shares. It
/// is made fresh for each recovery.
pub struct ShareKey {
    secret: X25519Secret,
    public: Multikey,
}

impl ShareKey {
    pub fn new(random: &dyn Random) -> Self {
        let mut bytes = Zeroizing::new([0u8; 32]);
        random.fill(bytes.as_mut());
        let secret = X25519Secret::from(*bytes);
        let public = x25519_multikey_of(&secret);
        ShareKey { secret, public }
    }

    /// The public half, which a guardian seals its share to.
    pub fn public(&self) -> &Multikey {
        &self.public
    }
}

/// After the `recover` of `owner` has landed (the new master of `new_words` is the log's
/// current one): rebuilds the guardians key from the guardians' `shares` (made for `policy`, at
/// least its threshold of them), opens the owner's record through its `"guardians"` entry and
/// writes it again, signed by the new master key: wrapped to the log's readers and to the
/// recovery key of `new_words`, with no guardians entry. The old guardians key is gone because
/// the `recover` revealed the policy and so cleared the log's `guard`; the owner sets guardians
/// again for a new key and new shares. Answers the version written.
///
/// Run it before a restore or an enrolment writes the record: those write a record over the
/// one this opens, and a record the new device cannot open yet is not theirs to replace.
/// A share made for another policy, or for another owner, is refused, as are fewer shares than
/// the threshold.
pub async fn recover_record<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    owner: &str,
    new_words: &Words,
    share_key: &ShareKey,
    shares: &[SealedShare],
    policy: &GuardianPolicy,
) -> Result<u64, ClientError> {
    let commitment = policy_hash(policy).map_err(|e| ClientError::Protocol(e.to_string()))?;
    let owner_scid = scid_of(owner)
        .ok_or_else(|| ClientError::Protocol(format!("{owner} is not a did:scid:coasys:1")))?;
    let mut parts = Vec::with_capacity(shares.len());
    for sealed in shares {
        if sealed.header.owner != owner_scid || sealed.header.label != owner_scid {
            return Err(ClientError::Protocol(
                "a share is made for another owner".into(),
            ));
        }
        parts.push(sealed.open(&share_key.secret, &commitment)?);
    }
    let seed = words::seed(new_words);
    let (_, chain) = master_log_of(ctx.executor, ctx.vault, owner).await?;
    let master = master_of(&seed, current_index(&chain, &seed)?)?;
    let named = record::stored_guardians_key(
        ctx.executor,
        ctx.vault,
        owner,
        &chain,
        &master,
        ctx.clock,
        ctx.random,
    )
    .await?;
    let secret = combine_secret(&parts, policy.threshold as usize, &named)?;
    let reader = Reader::Guardians {
        secret: &secret,
        master: &master,
        clock: ctx.clock,
    };
    let written = record::write_inner(
        ctx.executor,
        ctx.vault,
        owner,
        &reader,
        &[],
        RecoveryWrite::Replace(&recovery_key_of(&seed)),
        GuardiansWrite::Drop,
        &|_, _| Ok(()),
        ctx.random,
    )
    .await?;
    Ok(written.version)
}
