//! `restore`: the 12 words alone give the identity back on a new device, and lock out the
//! devices that were lost with the old one.
//!
//! 1. [`RestoreFlow::start`]: the words are parsed (a word not in the list is named, with its
//!    position and the nearest word of the list); they derive master #0, and the store's key
//!    index (`identity.keyOwner`) names the identity whose `m0` it is. The log must list that
//!    key as master #0, and the words must derive its current master. The record is read with
//!    the words' recovery key (the current master key signs the read), so the devices are
//!    shown with their names; without a readable record they are shown by key id.
//! 2. The person picks the devices to lock out. Every device is ticked by default, whatever
//!    the record calls it: any linked device can write the record, so a stolen one could call
//!    itself a server. Beside the record's name and kind, each device is shown with what the
//!    log says of it: its key id, the seq that added it, and whether it may keep the master
//!    key.
//! 3. [`RestoreFlow::finish`]: an executor that speaks for another identity
//!    ([`ClientError::HasIdentity`]), or whose device key the log ended, is refused before
//!    anything is published. Then one `rotate` to a
//!    fresh master *n*+1 that unlinks the ticked
//!    devices still valid at the head (a device already unlinked ended earlier), so the log
//!    itself shows them ended at the rotation and never sent *n*+1
//!    ([`super::rotate`], with its rebuild after a `409`); the vault stages *n*+1 before the
//!    publish (a vault that refuses leaves nothing public) and promotes it after. A new device
//!    has no memory of the log, so a log read that ends before a master the key index lists is
//!    refused unsigned ([`ClientError::LogBehind`]; `finish` may be called again). Then an
//!    explicit `revoke` of all the ticked devices, signed by *n*+1, with the person's `since`
//!    (ms; the time from which a lost device is no longer trusted). Rotating first recovers an
//!    identity a rival event froze (the store then accepts only a `rotate`); the lock-out is a
//!    revoke, not an unlink, because a lost device is the case where a thief signs new links
//!    with an old anchor, which only a revoke flags. The devices are reported locked out
//!    ([`Restored::revoked`]) only once the revoke is published; those another revoke had
//!    already ended with another `since` are reported apart ([`Restored::revoked_before`]).
//!    Then this device is enrolled ([`RestoreFlow::enrol`]): linked as a device: an offer bound to this executor's device key,
//!    claimed by this executor and spent by an `add` signed by master *n*+1 from the words (the
//!    vault is not unlocked). A device whose key
//!    the log already lists is not linked again; when its executor records no identity, the
//!    event that listed it is published again, so the executor records it.
//! 4. Master *n*+1 goes to every app that kept the master key and was not locked out (the
//!    revoked devices are no devices of the log then), and the record is written with the
//!    recovery key: this device listed as holding the master key, the revoked ones dropped.
//!
//! Once the rotation is published, `finish` answers [`Restored`] whatever comes after: the
//! rotation stands (*n*+1 is current) and the lock-out is revoked. A revoke that failed after
//! the rotation, or a log that moved to another master before it, is
//! [`ClientError::RotatedNotRevoked`]: [`RestoreFlow::revoke_locked_out`]
//! publishes only the revoke again on the same flow, with a `since` the caller may correct
//! (the store refuses one before a key's add), and then enrols (once the log moved to another
//! master it is refused, and a new restore starts over). Until it is published the lost
//! devices are still valid, so [`RestoreFlow::enrol`] and `finish` refuse. An enrolment that
//! failed (the vault, the link, the store) is [`Restored::enrolled`]'s error, and
//! [`RestoreFlow::enrol`] retries it on the same flow, without the words typed again and
//! without another rotation.

use std::sync::{Mutex, MutexGuard, PoisonError};

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::link::{may_keep_master, OfferKind};
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, PrivateRecord};
use ad4m_identity_core::words::{self, Seed};
use ad4m_identity_core::{Event, KelChain, KeyId, Multikey};
use ad4m_ldk::identity::SignedHead;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::flows::link::{Claimed, LinkFlow};
use crate::flows::master::{abandon, commit_own, note_owed, settle, unanswered};
use crate::flows::revoke::{chain_head, check_since, publish_pending, unfinished, PendingRevoke};
use crate::flows::rotate::{
    current_index, hand_over, keep, master_of, publish_rotation, recovery_key_of, ThisDevice,
};
use crate::record::{self, Reader};
use crate::request::{chain_of, master_log_of, scid_of, Ending};
use crate::vault::{CustodyNote, KeySigner, MasterSigner, Vault};
use crate::{ClientError, Clock, Random};

/// A device key of the log, as the lock-out screen shows it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ListedDevice {
    pub key_id: KeyId,
    /// The seq of the log event that added the key.
    pub added: u64,
    /// The log lets it keep the master key ([`may_keep_master`]).
    pub keeper: bool,
    /// From the record, which any linked device can write; `None` when the record does not name
    /// it or could not be read.
    pub name: Option<String>,
    pub kind: Option<DeviceKind>,
    /// Ticked by default: every device is.
    pub lock_out: bool,
}

/// A restore whose rotation is published: it stands whatever `enrolled` says.
#[derive(Debug)]
pub struct Restored {
    pub did: String,
    /// The head after the rotation, or after the revoke that follows it.
    pub head: SignedHead,
    /// The new master's index.
    pub index: u32,
    /// The device keys locked out: revoked by an event published before this answer, with the
    /// `since` the caller gave.
    pub revoked: Vec<KeyId>,
    /// The rest of the lock-out: keys a revoke had already ended whose `since` is not the
    /// caller's, each with that revoke's `since` (`None`: its append time).
    pub revoked_before: Vec<(KeyId, Option<u64>)>,
    /// Rotations built (more than 1 when another event landed first).
    pub tries: usize,
    /// This device enrolled after the rotation. An error (the vault did not keep master
    /// *n*+1, the link failed) leaves the rotation as it is: [`RestoreFlow::enrol`] retries.
    pub enrolled: Result<Enrolled, ClientError>,
}

/// This device enrolled after a restore's rotation: the vault keeps the new master, this
/// executor's device key is in the log, the apps that kept the master key were sent it.
#[derive(Debug)]
pub struct Enrolled {
    /// This device's key id in the log.
    pub key_id: KeyId,
    /// The new master key put into each kept holder's inbox.
    pub pushes: Vec<(KeyId, Result<String, ClientError>)>,
    /// The record write that lists this device. The rotation and the link stand either way.
    pub record: Result<u64, ClientError>,
}

/// One restore, between the words typed and the lock-out chosen. Dropping it wipes the seed.
pub struct RestoreFlow<'a, R: ExecutorRpc> {
    executor: &'a ViaExecutor<R>,
    vault: &'a dyn Vault,
    clock: &'a dyn Clock,
    random: &'a dyn Random,
    seed: Seed,
    did: String,
    devices: Vec<ListedDevice>,
    record_error: Option<ClientError>,
    /// The index of the master this flow's rotation made current, once it is published.
    rotated: Option<u32>,
    /// The custody epoch [`RestoreFlow::finish`] read before it published the rotation, which
    /// every enrolment of this flow passes to [`keep`]: a retry reads none of its own, as one
    /// read after a removal would take the removal's epoch for the flow's.
    custody_before: Option<u64>,
    /// The lock-out whose revoke is not published yet, after a published rotation.
    pending: Option<LockOut>,
    /// The offer of this computer's link whose claim was accepted here and whose confirm did
    /// not get through: a first-run executor accepts no other claim while its offer runs.
    accepted: Mutex<Option<(LinkFlow<'a, R>, Claimed)>>,
}

/// The accepted offer a confirmation is using. Dropped, it goes back to the flow's slot while
/// `keep` is set, so a cancelled `enrol` leaves the offer for the next one: the executor
/// accepts no other claim while it runs.
struct HeldOffer<'s, 'a, R: ExecutorRpc> {
    slot: &'s Mutex<Option<(LinkFlow<'a, R>, Claimed)>>,
    pair: Option<(LinkFlow<'a, R>, Claimed)>,
    keep: bool,
}

impl<R: ExecutorRpc> Drop for HeldOffer<'_, '_, R> {
    fn drop(&mut self) {
        if let Some(pair) = self.pair.take().filter(|_| self.keep) {
            *self.slot.lock().unwrap_or_else(PoisonError::into_inner) = Some(pair);
        }
    }
}

/// A lock-out waiting for its revoke.
struct LockOut {
    revoke: PendingRevoke,
    /// Rotations the flow built.
    tries: usize,
}

/// The refusal while the lock-out's revoke is not published.
fn pending_revoke() -> ClientError {
    ClientError::Protocol(
        "the lost devices of this restore are not revoked yet; publish the revoke with \
         revoke_locked_out first"
            .into(),
    )
}

/// The id of the executor's device key `device_key` in `chain`, `None` when the log does not
/// list it. Refused when the log ended it: a key does not join again.
fn own_key(chain: &KelChain, device_key: &str, did: &str) -> Result<Option<KeyId>, ClientError> {
    let state = chain.state();
    match state.device_key_id_of(&device_key.to_string()) {
        Some(id) if !state.key_valid_at(id, chain.head().seq) => {
            Err(ClientError::Protocol(format!(
                "this device's key was revoked or unlinked from {did}; it cannot join again: \
                 restore with another executor"
            )))
        }
        id => Ok(id.cloned()),
    }
}

/// The device keys of `chain` (the fold of `events`) valid at its head, except `own` (this
/// executor's device key), named from `record`.
fn listed(
    events: &[Event],
    chain: &KelChain,
    own: &str,
    record: Option<&PrivateRecord>,
) -> Vec<ListedDevice> {
    let state = chain.state();
    let head = chain.head().seq;
    state
        .keys
        .values()
        .filter(|k| k.sign != own && state.key_valid_at(&k.id, head))
        .map(|k| {
            let entry = record.and_then(|r| r.devices.get(&k.id));
            ListedDevice {
                key_id: k.id.clone(),
                added: k.added,
                keeper: may_keep_master(events, &k.id),
                name: entry.map(|e| e.name.clone()),
                kind: entry.map(|e| e.kind),
                lock_out: true,
            }
        })
        .collect()
}

impl<'a, R: ExecutorRpc> RestoreFlow<'a, R> {
    /// Finds the identity of the typed `words` and lists its devices for the lock-out screen.
    /// Refused with [`ClientError::Words`] when a word is not in the list or the checksum
    /// fails, and with [`ClientError::NotTheseWords`] when no identity has the master #0 they
    /// derive or they do not derive its current master.
    pub async fn start(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        words: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<RestoreFlow<'a, R>, ClientError> {
        let seed = words::seed(&words::parse(words)?);
        let m0 = Signer::key(&words::master_key(&seed, 0)?);
        let owner = executor
            .key_owner(&m0)
            .await?
            .filter(|owner| owner.key_id == "m0")
            .ok_or_else(|| {
                ClientError::NotTheseWords(
                    "no identity has the master key they derive; check each word".into(),
                )
            })?;
        Self::open(executor, vault, &owner.did, seed, Some(&m0), clock, random).await
    }

    /// [`RestoreFlow::start`] for the words that a social recovery made the master key's: they
    /// are not master #0 of the identity, so the person names `did`, and the words must derive
    /// the log's current master key. Refused with [`ClientError::NotTheseWords`] when they do
    /// not.
    pub async fn start_of(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        words: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<RestoreFlow<'a, R>, ClientError> {
        let seed = words::seed(&words::parse(words)?);
        Self::open(executor, vault, did, seed, None, clock, random).await
    }

    /// The flow on `did`'s log, which `seed` must derive the current master of; `m0` is the
    /// first master that the log must list, when the words are the identity's first.
    async fn open(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        seed: Seed,
        m0: Option<&Multikey>,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<RestoreFlow<'a, R>, ClientError> {
        // The recovery read below signs with the master key: the log is checked against the
        // vault's mark and noted there first.
        let (events, mut chain) = master_log_of(executor, vault, did).await?;
        if let Some(m0) = m0 {
            if chain.state().masters.first().map(|m| &m.sign) != Some(m0) {
                return Err(ClientError::NotTheseWords(
                    "the log does not list their master key as master #0".into(),
                ));
            }
        }
        let index = current_index(&chain, &seed)?;
        let status = executor.status().await?;
        let master = master_of(&seed, index)?;
        let secret = words::recovery_secret(&seed);
        let reader = Reader::Recovery {
            secret: &secret,
            master: &master,
            clock,
        };
        let (record, record_error) =
            match record::read_as(executor, vault, did, &mut chain, &reader, random).await {
                Ok(opened) => (opened.map(|o| o.record), None),
                Err(e) => (None, Some(e)),
            };
        let devices = listed(&events, &chain, &status.device_key, record.as_ref());
        Ok(RestoreFlow {
            executor,
            vault,
            clock,
            random,
            seed,
            did: did.to_string(),
            devices,
            record_error,
            rotated: None,
            custody_before: None,
            pending: None,
            accepted: Mutex::new(None),
        })
    }

    /// The identity the words are master #0 of.
    pub fn did(&self) -> &str {
        &self.did
    }

    /// The device keys of the log valid at its head (this device's own key left out), with
    /// the default lock-out.
    pub fn devices(&self) -> &[ListedDevice] {
        &self.devices
    }

    /// Why the record could not be read, when it could not: the devices are shown by key id.
    pub fn record_error(&self) -> Option<&ClientError> {
        self.record_error.as_ref()
    }

    /// Rotates to a fresh master on this device, then revokes `lock_out` (key ids of
    /// [`RestoreFlow::devices`]) with an event signed by it, carrying `since` (ms: the time
    /// from which the devices are no longer trusted; `None` is the revoke's append time), then
    /// enrols this device as `this_device` ([`RestoreFlow::enrol`]). An error means nothing
    /// was published (or, after a publish whose answer was lost, that it is not known; the
    /// vault keeps the staged key for `refresh_master`), except
    /// [`ClientError::RotatedNotRevoked`]: the rotation is published and the revoke is not
    /// ([`RestoreFlow::revoke_locked_out`] retries it). `since` later than now is refused
    /// before the rotation, and so are an executor of another identity
    /// ([`ClientError::HasIdentity`]) and one whose device key the log ended. Once the rotation and the revoke are published it answers
    /// [`Restored`], whose `enrolled` says whether the enrolment worked. Refused after a
    /// rotation of this flow was published: retry the enrolment with [`RestoreFlow::enrol`],
    /// or, while its revoke is pending, with [`RestoreFlow::revoke_locked_out`].
    pub async fn finish(
        &mut self,
        lock_out: &[KeyId],
        since: Option<u64>,
        this_device: DeviceEntry,
    ) -> Result<Restored, ClientError> {
        if self.pending.is_some() {
            return Err(pending_revoke());
        }
        if let Some(index) = self.rotated {
            return Err(ClientError::Protocol(format!(
                "this restore already made master #{index} current; enrol this device again"
            )));
        }
        if let Some(id) = lock_out
            .iter()
            .find(|id| !self.devices.iter().any(|d| &d.key_id == *id))
        {
            return Err(ClientError::Protocol(format!(
                "{id} is not a device listed for the lock-out"
            )));
        }
        check_since(since, self.clock)?;
        // The store takes this identity's rotation from any executor: one that speaks for
        // another identity could not enrol afterwards, so nothing is published through it.
        let status = self.executor.status().await?;
        if let Some(other) = status.did.filter(|did| *did != self.did) {
            return Err(ClientError::HasIdentity(other));
        }
        // Nor through one whose key the log ended.
        let chain = chain_of(self.executor, &self.did).await?;
        own_key(&chain, &status.device_key, &self.did)?;
        let scid = scid_of(&self.did)?;
        // The rotation unlinks the lock-out (those still valid at the head), so the log shows
        // them ended at the rotation and never sent the new master; the revoke follows.
        // The custody the enrolment below may fill: a removal during the publish moves it on.
        self.custody_before = self.vault.custody_epoch(&scid).ok();
        // Each build is on a log that still lets this executor's key join.
        let admit = |chain: &KelChain| own_key(chain, &status.device_key, &self.did).map(drop);
        let published = publish_rotation(
            self.executor,
            self.vault,
            &scid,
            &self.did,
            &self.seed,
            lock_out,
            lock_out,
            Ending::revoking(since),
            &admit,
            self.random,
        )
        .await?;
        let index = published.signer.index();
        self.rotated = Some(index);
        let revoke = PendingRevoke {
            did: self.did.clone(),
            index,
            key_ids: lock_out.to_vec(),
        };
        self.pending = Some(LockOut {
            revoke: revoke.clone(),
            tries: published.tries,
        });
        self.lock_out_and_enrol(published.head, since, this_device)
            .await
            .map_err(|e| unfinished(&revoke, e))
    }

    /// Publishes only the revoke of the lock-out of a [`RestoreFlow::finish`] whose rotation was
    /// published and whose revoke was not ([`ClientError::RotatedNotRevoked`]), with `since`
    /// (ms; the caller may correct the one `finish` used, e.g. one the store refused for being
    /// before a key's add), then enrols this device. Refused when no revoke is pending, and
    /// as [`super::revoke::finish_revoke`] is.
    pub async fn revoke_locked_out(
        &mut self,
        since: Option<u64>,
        this_device: DeviceEntry,
    ) -> Result<Restored, ClientError> {
        let Some(revoke) = self.pending.as_ref().map(|lock| lock.revoke.clone()) else {
            return Err(ClientError::Protocol(
                "this restore has no lock-out waiting for its revoke".into(),
            ));
        };
        let head = chain_head(self.executor, &self.did)
            .await
            .map_err(|e| unfinished(&revoke, e))?;
        self.lock_out_and_enrol(head, since, this_device).await
    }

    /// Publishes the pending revoke (the new master, from the words, signs it), then enrols.
    async fn lock_out_and_enrol(
        &mut self,
        head: SignedHead,
        since: Option<u64>,
        this_device: DeviceEntry,
    ) -> Result<Restored, ClientError> {
        let index = self.rotated.ok_or_else(|| {
            ClientError::Protocol("this restore has published no rotation yet".into())
        })?;
        let mut head = head;
        let mut lock_out = Vec::new();
        let mut revoked_before = Vec::new();
        let mut tries = 1;
        if let Some(lock) = &self.pending {
            tries = lock.tries;
            if !lock.revoke.key_ids.is_empty() {
                (head, revoked_before) = publish_pending(
                    self.executor,
                    self.vault,
                    &self.did,
                    &self.seed,
                    &lock.revoke,
                    since,
                    self.clock,
                )
                .await?;
                lock_out = lock.revoke.key_ids.clone();
            }
        }
        self.pending = None;
        // The rotation and the revoke are public from here: what fails after them is reported,
        // not returned. The record write of the enrolment drops the revoked devices, and the
        // hand-over sends the new master to none of them.
        let enrolled = self.enrol_excluding(this_device, &lock_out).await;
        let revoked = lock_out
            .into_iter()
            .filter(|id| !revoked_before.iter().any(|(before, _)| before == id))
            .collect();
        Ok(Restored {
            did: self.did.clone(),
            head,
            index,
            revoked,
            revoked_before,
            tries,
            enrolled,
        })
    }

    /// Enrols this device after this flow's published rotation (what [`RestoreFlow::finish`]
    /// does after the publish; call it again when [`Restored::enrolled`] is an error): the
    /// vault keeps the new master (it promotes the staged key, or stores it again from the
    /// words this flow holds), this executor is linked as `this_device` when the log does not
    /// list it, the new master goes to the apps that kept the old one, and the record is
    /// written. Refused before a rotation of this flow was published, while its lock-out
    /// revoke is pending (the lost devices are valid until then, and would be sent the new
    /// master: [`RestoreFlow::revoke_locked_out`]), and when the log's current master is no
    /// longer the one this flow made current.
    pub async fn enrol(&self, this_device: DeviceEntry) -> Result<Enrolled, ClientError> {
        if self.pending.is_some() {
            return Err(pending_revoke());
        }
        self.enrol_excluding(this_device, &[]).await
    }

    /// [`RestoreFlow::enrol`] that sends the new master to none of `exclude` (the lock-out).
    async fn enrol_excluding(
        &self,
        this_device: DeviceEntry,
        exclude: &[KeyId],
    ) -> Result<Enrolled, ClientError> {
        let index = self.rotated.ok_or_else(|| {
            ClientError::Protocol("this restore has published no rotation yet".into())
        })?;
        let scid = scid_of(&self.did)?;
        let chain = chain_of(self.executor, &self.did).await?;
        if current_index(&chain, &self.seed)? != index {
            return Err(ClientError::Protocol(format!(
                "master #{index} of this restore was rotated out; restore again with the words"
            )));
        }
        // The custody epoch before the acquisition: the intent names it. A device the log
        // lists already writes the intent before the promote or store, and makes it a receipt
        // right after, when its own call installed the key ([`settle`]). A device linked only
        // below has no key id until then: its receipt is written after its link, again only
        // for its own install. A later enrolment of the same flow installs again and writes
        // its own. A crash between the install and the receipt leaves the key kept and the
        // device unmarked: an under-claim, never a copy the record names without one.
        let epoch = self.vault.custody_epoch(&scid)?;
        let status = self.executor.status().await?;
        let listed = chain
            .state()
            .device_key_id_of(&status.device_key)
            .filter(|id| chain.state().key_valid_at(id, chain.head().seq))
            .cloned();
        let owed = CustodyNote::owed(index, epoch, self.random);
        if let Some(key_id) = &listed {
            note_owed(self.vault, &scid, key_id, &owed)?;
        }
        // The new master is current in the log: the vault keeps it, or a later one ([`keep`]).
        let installed = match keep(self.vault, &scid, &self.seed, index, self.custody_before) {
            Ok((_, installed)) => installed,
            Err(e) => {
                if let Some(key_id) = &listed {
                    abandon(self.vault, &scid, key_id, &owed)?;
                }
                return Err(e);
            }
        };
        if let Some(key_id) = &listed {
            settle(self.vault, &scid, key_id, &owed, installed.is_some())?;
        }
        let key_id = self
            .link_this(&this_device, master_of(&self.seed, index)?)
            .await?;
        // An install whose receipt is still to be written, now that this device has a key id.
        if listed.is_none() && installed.is_some() {
            commit_own(self.vault, &scid, &key_id, &owed)?;
        }
        let signer = master_of(&self.seed, index)?;
        let secret = words::recovery_secret(&self.seed);
        let reader = Reader::Recovery {
            secret: &secret,
            master: &signer,
            clock: self.clock,
        };
        let (pushes, record) = hand_over(
            self.executor,
            self.vault,
            &self.did,
            &signer,
            &reader,
            ThisDevice {
                key_id: key_id.clone(),
                entry: Some(this_device),
                installed,
            },
            Some(owed),
            &recovery_key_of(&self.seed),
            exclude,
            self.clock,
            self.random,
        )
        .await;
        Ok(Enrolled {
            key_id,
            pushes,
            record,
        })
    }

    /// The slot for [`RestoreFlow::accepted`].
    fn accepted_offer(&self) -> MutexGuard<'_, Option<(LinkFlow<'a, R>, Claimed)>> {
        // Taken and put whole, so a panic elsewhere leaves nothing half-written.
        self.accepted.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// This executor's device key in the log: its id when the log lists it, else a link of
    /// it, with an offer bound to it that this executor claims and `master` (the new master,
    /// from the words: the vault is not unlocked) signs.
    async fn link_this(
        &self,
        this_device: &DeviceEntry,
        master: KeySigner,
    ) -> Result<KeyId, ClientError> {
        let status = self.executor.status().await?;
        let chain = chain_of(self.executor, &self.did).await?;
        if let Some(id) = own_key(&chain, &status.device_key, &self.did)? {
            // Listed, yet the executor records no identity: its write failed after the store
            // took the `add`.
            if status.did.is_none() {
                self.bind_listed(chain.state().keys[&id].added).await?;
            }
            return Ok(id);
        }
        if let Some(other) = status.did {
            return Err(ClientError::HasIdentity(other));
        }
        // An accepted offer an earlier enrol could not confirm is confirmed, while it runs:
        // another one could not be accepted.
        let held = self.accepted_offer().take();
        let (flow, claimed, accepted) = match held.filter(|(flow, _)| flow.confirmable()) {
            Some((flow, claimed)) => (flow, claimed, true),
            None => {
                let store_url = status.store.map(|s| s.url).ok_or_else(|| {
                    ClientError::Protocol("the executor has no identity store".into())
                })?;
                let flow = LinkFlow::open_bound(
                    self.executor,
                    self.vault,
                    &self.did,
                    OfferKind::Device,
                    Some(&status.device_key),
                    None,
                    None,
                    Some(master),
                    &store_url,
                    self.clock,
                    self.random,
                )
                .await?;
                // The restored device holds the new master: the claim says it may keep it, so
                // the log lets it (`may_keep_master`): sent later rotations, a keeper,
                // another copy.
                let made = self
                    .executor
                    .claim_offer(&flow.offer_string(), Some(&this_device.name), true)
                    .await?;
                let claimed = flow.wait_for_claim().await?;
                if claimed.device_key != status.device_key {
                    return Err(ClientError::Protocol(
                        "the claim is not this executor's device key".into(),
                    ));
                }
                // A desktop's first claim and a phone's claim are held until the person here
                // accepts them, and the person here typed the 12 words. Accepted before the
                // `add`, so the publish that spends the claim also binds (a desktop binds its
                // main agent and records the operator in one write).
                if made.needs_accept {
                    self.executor.accept_join(&made.offer_id).await?;
                }
                (flow, claimed, made.needs_accept)
            }
        };
        // The link's own record write cannot open the record yet (the newest version is not
        // wrapped to this device); the restore writes it next with the recovery key.
        // Back in the slot when this future is dropped or the confirmation may be tried again.
        let mut held = HeldOffer {
            slot: &self.accepted,
            pair: Some((flow, claimed)),
            keep: accepted,
        };
        let confirmed = {
            let (flow, claimed) = held.pair.as_ref().expect("set above");
            flow.confirm(claimed, this_device.clone(), false).await
        };
        match confirmed {
            Ok(linked) => {
                held.keep = false;
                Ok(linked.key_id)
            }
            Err(e) => {
                held.keep = accepted
                    && (unanswered(&e) || matches!(e, ClientError::SignedMeanwhile { .. }));
                Err(e)
            }
        }
    }

    /// Publishes again the event at seq `added`, which listed this executor's key and which the
    /// store holds already: the executor records the identity on a publish. Refused when it still
    /// does not speak for the identity (a claim nobody accepted).
    async fn bind_listed(&self, added: u64) -> Result<(), ClientError> {
        let mut events = self.executor.events(&self.did).await?;
        events.retain(|event| event.seq == added);
        self.executor.publish(&events).await?;
        if self.executor.status().await?.did.as_deref() != Some(self.did.as_str()) {
            return Err(ClientError::Protocol(format!(
                "the log of {} lists this device's key, but its executor does not speak for it yet",
                self.did
            )));
        }
        Ok(())
    }
}
