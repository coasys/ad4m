//! `create`: make an identity on this surface for its executor.
//!
//! 1. New words; the surface shows them ([`CreateScreen::ShowWords`]).
//! 2. The person types two of them back ([`CreateScreen::ConfirmWords`]); the words are wiped,
//!    the seed stays for the flow.
//! 3. Master #0 and the commitment to master #1 from the seed; an `incept` listing the
//!    executor's device key as `d1` with its `enc` key (`identity.status`); the executor adds
//!    its proof (`identity.cosignIncept`); the client folds the event; `identity.publish`.
//! 4. *Before* the publish, the vault keeps the intent on `d1`'s custody note, master #0, the
//!    receipt that the intent becomes ([`master::settle`], with the words' recovery key) and the
//!    co-signed incept: a vault that refuses (a cancelled prompt, no screen lock) leaves nothing
//!    in the store, and a published identity always has its master key and its receipt on this
//!    surface.
//! 5. `identity.publish`; once it answers, the vault forgets the incept. When the publish
//!    fails or its answer is lost, [`resume`] (or `finish` with the same words) publishes the
//!    kept incept again: the executor answers a repeat of the events its store holds with the
//!    store's head, so the identity is made once, with the master key the vault holds.
//! 6. The private record's first version, with the words' recovery key: a restore from the
//!    words alone opens it and shows the devices by name. It lists this device (`d1`) as
//!    the surface names it, `holdsMaster: true` with `masterIndex` 0, and with the holder fact
//!    of that custody, which the custody channel signs and master #0 proves while the words
//!    are in hand. The proof is fenced by the custody epoch of this call's own store of master
//!    #0, never one read after the publish, so a removal that reserved meanwhile gets no newer
//!    proof over it. A `finish` of a kept incept stores master #0 again before its publish,
//!    where the vault still keeps it (and no key where it does not). Only that proven fact
//!    counts the creator as a copy of master #0 (`remove_master` on another holder) and has a
//!    rotation elsewhere send it the new master.
//!    When custody moved before the vault could keep that fact and it still keeps master #0, the
//!    record lists this device as holding none.

use ad4m_identity_core::build::{incept_human, Signer};
use ad4m_identity_core::record::{attest_recovery_key, DeviceEntry, Seen};
use ad4m_identity_core::words::{self, Seed, Words};
use ad4m_identity_core::{DeviceKey, Event, KelChain, KeyLife, Op};
use ad4m_ldk::identity::SignedHead;
use ed25519_dalek::SigningKey;

use crate::executor::{ExecutorRpc, IdentityStatus, ViaExecutor};
use crate::flows::master;
use crate::flows::rotate::{master_of, recovery_key_of};
use crate::record::{Reader, RecoveryWrite};
use crate::secret::Secret;
use crate::vault::{CustodyNote, Stored, Vault};
use crate::{fold, ClientError, Clock, Random};

/// What the surface shows at each step.
pub enum CreateScreen {
    /// The 12 words, to write down (screen capture off). Zeroed when the screen drops; read
    /// them with [`Secret::expose`].
    ShowWords(Secret<Vec<String>>),
    /// Ask for the words at these positions (counted from 1).
    ConfirmWords { positions: [usize; 2] },
}

/// Never the words: a surface that logs a screen, or a test that panics with one, must not put
/// the 12 words in a log or a crash report.
impl std::fmt::Debug for CreateScreen {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            CreateScreen::ShowWords(words) => {
                write!(f, "ShowWords(<{} words>)", words.expose().len())
            }
            CreateScreen::ConfirmWords { positions } => f
                .debug_struct("ConfirmWords")
                .field("positions", positions)
                .finish(),
        }
    }
}

/// The identity made.
#[derive(Debug)]
pub struct Created {
    pub did: String,
    pub scid: String,
    /// The executor's device key's id in the log (`d1`).
    pub device_key_id: String,
    pub head: SignedHead,
    /// The record write that sets the words' recovery key and lists this device as holding
    /// master #0, or as holding none where the vault refused the holder fact and keeps the
    /// key with none (`None` from [`resume`], which has no words).
    /// The identity stands either way. After [`resume`], a failed write or a failed step before
    /// it, the next [`refresh_master`](crate::flows::master::refresh_master) writes the first
    /// record from the receipt the create kept before its publish, with the words' recovery key
    /// it carries (one more unlock: only the master installs that key). When another device made
    /// the record first, that write adds this device's entry and the key to it.
    pub record: Option<Result<u64, ClientError>>,
}

enum Step {
    Shown(Words),
    Asked(Words, [usize; 2]),
    Confirmed(Seed),
}

/// The `create` flow, one state per step. Dropping it wipes the words and the seed.
pub struct CreateFlow {
    /// `None` only while a step moves the state on.
    step: Option<Step>,
    /// The vouching token that goes with event #0 ([`CreateFlow::vouched_by`]).
    vouch_token: Option<String>,
}

fn random_index(random: &dyn Random, below: usize) -> usize {
    let mut bytes = [0u8; 8];
    random.fill(&mut bytes);
    (u64::from_le_bytes(bytes) % below as u64) as usize
}

impl CreateFlow {
    /// New words from `random`; the first screen shows them.
    pub fn start(random: &dyn Random) -> (CreateFlow, CreateScreen) {
        let mut entropy = zeroize::Zeroizing::new([0u8; 16]);
        random.fill(&mut entropy[..]);
        Self::from_words(words::from_entropy(&entropy))
    }

    /// The flow over given words (a surface that made them itself, and tests).
    pub fn from_words(words: Words) -> (CreateFlow, CreateScreen) {
        let shown = words.words().iter().map(|w| w.to_string()).collect();
        (
            CreateFlow {
                step: Some(Step::Shown(words)),
                vouch_token: None,
            },
            CreateScreen::ShowWords(Secret::new(shown)),
        )
    }

    /// The vouching token of the person's checked email, bound to this identity's DID, that
    /// `finish` sends with event #0, and sends again with a retry that finds the incept kept: a
    /// send the store did not commit leaves the token good (the vouching service answers the same
    /// note for the same address and DID, also after it redeemed the token), and a send it did
    /// not get leaves it unspent.
    pub fn vouched_by(&mut self, token: impl Into<String>) {
        self.vouch_token = Some(token.into());
    }

    /// The DID that `finish` makes on the executor `status` describes, once the words are
    /// confirmed: what the vouching service binds its token to.
    pub fn new_did(&self, status: &IdentityStatus) -> Result<String, ClientError> {
        let Some(Step::Confirmed(seed)) = &self.step else {
            return Err(ClientError::Step("new_did follows confirm"));
        };
        new_did(seed, status)
    }

    /// The person wrote the words down: ask for two of them, at random distinct positions.
    pub fn words_written(&mut self, random: &dyn Random) -> Result<CreateScreen, ClientError> {
        let Some(Step::Shown(words)) = self.step.take_if(|s| matches!(s, Step::Shown(_))) else {
            return Err(ClientError::Step("words_written follows start"));
        };
        let first = random_index(random, words::WORD_COUNT);
        let mut second = random_index(random, words::WORD_COUNT - 1);
        if second >= first {
            second += 1;
        }
        let positions = [first.min(second) + 1, first.max(second) + 1];
        self.step = Some(Step::Asked(words, positions));
        Ok(CreateScreen::ConfirmWords { positions })
    }

    /// The two words typed back, in the order of the positions asked. On a match the words
    /// are wiped and the seed kept for [`CreateFlow::finish`]; on a mismatch the flow asks
    /// again for the same positions.
    pub fn confirm(&mut self, answers: [&str; 2]) -> Result<(), ClientError> {
        let Some(Step::Asked(words, positions)) =
            self.step.take_if(|s| matches!(s, Step::Asked(..)))
        else {
            return Err(ClientError::Step("confirm follows words_written"));
        };
        let list = words.words();
        let matches = positions
            .iter()
            .zip(answers)
            .all(|(p, a)| list[p - 1] == a.trim().to_lowercase());
        if !matches {
            self.step = Some(Step::Asked(words, positions));
            return Err(ClientError::WrongWords);
        }
        let seed = words::seed(&words);
        drop(words);
        self.step = Some(Step::Confirmed(seed));
        Ok(())
    }

    /// Makes the identity on `executor`, keeps master #0 in `vault`, and lists this device as
    /// `this_device` in the record (its `holdsMaster` and `masterIndex` are set here, to what
    /// `vault` keeps: `true`, 0).
    pub async fn finish<R: ExecutorRpc>(
        self,
        executor: &ViaExecutor<R>,
        vault: &dyn Vault,
        this_device: DeviceEntry,
        clock: &dyn Clock,
        random: &dyn Random,
    ) -> Result<Created, ClientError> {
        let Some(Step::Confirmed(seed)) = self.step else {
            return Err(ClientError::Step("finish follows confirm"));
        };
        create_from_seed(
            &seed,
            executor,
            vault,
            this_device,
            clock,
            random,
            self.vouch_token.as_deref(),
        )
        .await
    }
}

/// Steps 3 to 6 of `create` from the seed of confirmed words; the record lists this device as
/// `this_device`, holding master #0. When the vault keeps an incept of these words for this
/// executor (an earlier `create` that did not see its publish answered), publishes that one
/// again instead of making another.
pub async fn create_from_seed<R: ExecutorRpc>(
    seed: &Seed,
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    this_device: DeviceEntry,
    clock: &dyn Clock,
    random: &dyn Random,
    vouch_token: Option<&str>,
) -> Result<Created, ClientError> {
    let (mut created, owed) = publish_from_seed(seed, executor, vault, random, vouch_token).await?;
    let installed = owed.as_ref().map(|(epoch, _)| *epoch);
    // The first version installs the recovery key: a master-signed write (only the master
    // attests a recovery key), which master #0 signs. Master #0 also proves this device's
    // holder fact, while the words are in hand, for the custody this call stored and no later
    // one. The `holdsMaster` mark is read from the vault after the publish. The identity is
    // public from here, so what fails is reported on the record; no mark is written without
    // its fence.
    let written = async {
        let kept = vault.master_index(&created.scid)?;
        let master = master_of(seed, 0)?;
        let mut unproven = None;
        if let (Some(epoch), Some(0)) = (installed, kept) {
            // Custody that moved on since keeps nothing, and the mark follows the vault.
            let proven = master::prove_custody(
                executor,
                vault,
                &created.scid,
                &created.device_key_id,
                &master,
                epoch,
            )
            .await?;
            if !proven {
                unproven = Some(0);
            }
        }
        let secret = words::recovery_secret(seed);
        let reader = Reader::Recovery {
            secret: &secret,
            master: &master,
            clock,
        };
        let marked = master::mark_this(
            executor,
            vault,
            &created.did,
            &created.scid,
            &created.device_key_id,
            &reader,
            Some(&this_device),
            RecoveryWrite::Replace(&recovery_key_of(seed)),
            unproven,
            random,
        )
        .await?;
        if let Some((_, owed)) = &owed {
            master::clear_own(
                vault,
                &created.scid,
                &created.device_key_id,
                owed.token(),
                &marked,
            )?;
        }
        Ok(marked.version)
    }
    .await;
    created.record = Some(written);
    Ok(created)
}

/// Master #0 of `seed` and the incept it makes with this executor's device key as `d1`. The
/// incept has no clock or randomness, so the same words on the same executor always make the
/// same identity.
fn incept_of(seed: &Seed, status: &IdentityStatus) -> Result<(SigningKey, Event), ClientError> {
    let master = words::master_key(seed, 0)?;
    let (next, _) = words::next_commitment(seed, 1)?;
    let device = DeviceKey {
        id: "d1".into(),
        sign: status.device_key.clone(),
        enc: status.device_enc.clone(),
        life: KeyLife::Standing,
    };
    let incept = incept_human(&master, next, vec![device])?;
    Ok((master, incept))
}

/// The DID `create_from_seed` makes of `seed` on the executor `status` describes: known before
/// anything is published, so the vouching service can bind its token to it.
pub fn new_did(seed: &Seed, status: &IdentityStatus) -> Result<String, ClientError> {
    let (_, incept) = incept_of(seed, status)?;
    Ok(ad4m_identity_core::did_of(&incept.scid))
}

/// Steps 3 to 5. Beside the identity, the custody epoch this call's store of master #0 moved to
/// ([`install`]); `None` where it stored none.
async fn publish_from_seed<R: ExecutorRpc>(
    seed: &Seed,
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    random: &dyn Random,
    vouch_token: Option<&str>,
) -> Result<(Created, Option<(u64, CustodyNote)>), ClientError> {
    let status = executor.status().await?;
    let key_id = "d1";
    let (master, incept) = incept_of(seed, &status)?;
    if let Some(pending) = pending_for(vault, &status.device_key)? {
        if pending.scid != incept.scid {
            return Err(ClientError::CreatePending(ad4m_identity_core::did_of(
                &pending.scid,
            )));
        }
        // The words are in hand again: master #0 is stored again, so this call proves custody
        // it installed. Only over a kept #0: a removed key stays removed.
        let installed = match vault.master_index(&pending.scid)? {
            Some(0) => {
                let chain = fold(std::slice::from_ref(&pending))?;
                install(vault, &chain, key_id, &master, seed, random)?
            }
            _ => None,
        };
        // The token goes with the kept incept too: a first publish the store refused for the
        // token (expired) is tried again with the new one.
        let created = publish_kept(executor, vault, &status, pending, vouch_token).await?;
        return Ok((created, installed));
    }
    if let Some(did) = status.did {
        return Err(ClientError::HasIdentity(did));
    }
    let cosigned: Event = executor.cosign_incept(&incept).await?;
    if cosigned.op != incept.op || cosigned.scid != incept.scid {
        return Err(ClientError::Protocol(
            "the executor changed the incept it co-signed".into(),
        ));
    }
    let chain = fold(std::slice::from_ref(&cosigned))?;
    if chain.state().masters.first().map(|m| m.sign.clone()) != Some(Signer::key(&master)) {
        return Err(ClientError::Protocol(
            "the incept names another master".into(),
        ));
    }
    // Custody first: nothing is public until the vault holds the master key, its receipt and
    // the incept. The receipt comes before the incept, so no `resume` finds an incept without
    // one.
    let installed = install(vault, &chain, key_id, &master, seed, random)?;
    vault.store_pending_incept(&cosigned)?;
    let created = publish_kept(executor, vault, &status, cosigned, vouch_token).await?;
    Ok((created, installed))
}

/// Stores `master` as master #0 of `chain`'s identity, as every acquisition does: the intent goes
/// on device `key_id`'s custody note before the store ([`master::note_owed`]), and the store
/// settles it ([`master::settle`]). So a release that another app writes after the store stays
/// above the receipt and does not drop it. Answers the custody epoch the store moved to and the
/// receipt's note; `None` where the vault keeps a newer key. The receipt carries the recovery key
/// of `seed`, attested by `master`, for a repair to install while the record has none.
fn install(
    vault: &dyn Vault,
    chain: &KelChain,
    key_id: &str,
    master: &SigningKey,
    seed: &Seed,
    random: &dyn Random,
) -> Result<Option<(u64, CustodyNote)>, ClientError> {
    let scid = chain.id();
    let attested = attest_recovery_key(chain, recovery_key_of(seed), &Seen::default(), master)?;
    // An unreadable epoch fails nothing here: a retried create's identity can be public already,
    // and the record reports the vault. The intent then names epoch 0, so its receipt takes out
    // no release written over it.
    let read = vault.custody_epoch(scid).unwrap_or(0);
    let mut owed = CustodyNote::owed(0, read, random);
    if let CustodyNote::MarkOwed { recovery, .. } = &mut owed {
        *recovery = Some(attested);
    }
    master::note_owed(vault, scid, key_id, &owed)?;
    let installed = match vault.store_master(scid, 0, Secret::new(master.to_bytes())) {
        Ok(Stored::Stored { epoch }) => Some(epoch),
        Ok(Stored::AlreadyNewer { .. }) => None,
        Err(e) => {
            master::abandon(vault, scid, key_id, &owed)?;
            return Err(e.into());
        }
    };
    master::settle(vault, scid, key_id, &owed, installed.is_some())?;
    Ok(installed.map(|epoch| (epoch, owed)))
}

/// Finishes a `create` whose publish failed or went unanswered: publishes the incept the vault
/// keeps for this executor again (the executor answers a repeat of a held log with its head).
/// `None` when the vault keeps no such incept. `vouch_token` goes with the incept, as in
/// [`CreateFlow::vouched_by`]: a store that asks for one (`vouch-required`) is answered with a
/// token for this incept's DID.
pub async fn resume<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    vouch_token: Option<&str>,
) -> Result<Option<Created>, ClientError> {
    let status = executor.status().await?;
    let Some(pending) = pending_for(vault, &status.device_key)? else {
        return Ok(None);
    };
    publish_kept(executor, vault, &status, pending, vouch_token)
        .await
        .map(Some)
}

/// The kept incept that lists `device_key`.
fn pending_for(vault: &dyn Vault, device_key: &str) -> Result<Option<Event>, ClientError> {
    Ok(vault
        .pending_incepts()?
        .into_iter()
        .find(|e| listed_id(e, device_key).is_some()))
}

fn listed_id(incept: &Event, device_key: &str) -> Option<String> {
    let Op::Incept { add, .. } = &incept.op else {
        return None;
    };
    add.iter()
        .find(|d| d.sign == device_key)
        .map(|d| d.id.clone())
}

/// Publishes `incept`, which the vault keeps with its master #0, and forgets it once the
/// executor answers. An executor that speaks for another identity is refused before the publish.
async fn publish_kept<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    status: &IdentityStatus,
    incept: Event,
    vouch_token: Option<&str>,
) -> Result<Created, ClientError> {
    let did = ad4m_identity_core::did_of(&incept.scid);
    if let Some(held) = &status.did {
        if *held != did {
            return Err(ClientError::HasIdentity(held.clone()));
        }
    }
    fold(std::slice::from_ref(&incept))?;
    let device_key_id = listed_id(&incept, &status.device_key).ok_or_else(|| {
        ClientError::Protocol("the kept incept does not list this executor's key".into())
    })?;
    let head = executor
        .publish_vouched(std::slice::from_ref(&incept), vouch_token)
        .await?;
    vault.incept_published(&incept.scid)?;
    Ok(Created {
        did,
        scid: incept.scid,
        device_key_id,
        head,
        record: None,
    })
}
