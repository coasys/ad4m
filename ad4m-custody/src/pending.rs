//! The incepts of identities made on this computer whose publish has not been confirmed.
//!
//! `create` keeps master #0 and the co-signed incept before it publishes, and forgets the incept once
//! the publish answers. If the app stops in between, the incept is what lets the person finish the
//! same identity later instead of leaving a master key for an identity nobody can find. So it must
//! survive a restart — and it can sit in a plain file: an incept holds public keys and proofs only,
//! no secret, which is also why it is not in the OS secret store with the master key.
//!
//! On disk: `<dir>/pending-incepts.json`, a JSON array of key-log events in their wire form, written
//! whole through a temp file so a crash leaves the previous list. The file is removed when the list
//! empties.
//!
//! Beside it, the same way, the **retry list of master-key pushes** (`<dir>/pending-pushes.json`):
//! a master key this computer is putting into another device's inbox (the person chose "Keep the
//! master key on this device" while linking it, or said yes to its request) is listed here before
//! the put and forgotten once the store answers it (takes it, or refuses it for good: any refusal
//! but a 5xx or 429), so a push the app did not see through is tried again when a step the person
//! started next unlocks that master key (`flows::master::retry_pushes`; the `retry-send` step does
//! only that). Each entry is an identity and a device key id: no secret — every try seals the master
//! key current then.
//!
//! The index of the master key kept here is not one of these lists: a list beside the item can
//! fall behind it (a write that fails after the item's), and a reader that trusts it would forget
//! the current key for a rotated-out one. It lives with the item (`crate::vault`).
//!
//! And each **signed key-log event not yet seen in a served log** (`<dir>/pending-publishes.json`,
//! [`Vault::keep_publish`]), one per identity, so a publish whose answer was lost is sent again
//! rather than signed over. Keeping is a compare-and-set against that slot and the head mark
//! below, so of two flows that signed on the same log only one publishes. Public data. An event
//! whose publish the store refused ([`Vault::mark_publish_refused`]) stays kept with
//! `"refused": true` beside its own members, so that no later start sends it again; the member is
//! absent otherwise, and keeping an event again clears it.
//!
//! And the **custody epochs** (`<dir>/custody-epochs.json`, [`Epoch`]): per identity, how many
//! times its kept master key changed here, bumped under the folder's lock by the vault.
//!
//! And the **high-water marks**: for each identity the newest key-log head a use of its master key
//! was served with (`<dir>/head-used.json`, [`Vault::head_used`]), and what this computer has
//! accepted of its private record (`<dir>/record-seen.json`, [`Vault::record_seen`]: the version,
//! the receipt's seq, and the counters of the recovery attestations and of the devices' holder
//! facts, `holderFacts`), so an executor or a store serving back an older one is refused. Public
//! numbers and hashes, no secret. Noting a head is a compare-and-set under the exclusive folder
//! lock ([`Vault::mark_head_used`]): the mark rises only to a head whose log holds it, and another
//! hash at the marked seq, or a higher head on another branch, changes nothing and is answered
//! `false`. So of two flows that read two branches of one log only the first to note its head goes
//! on.
//!
//! And the **custody notes** (`<dir>/custody-notes.json`, [`Vault::custody_note`]): per identity
//! and per device key, that device's account of its custody decisions (an acquisition whose
//! record mark is owed, a release), kept as the client's serde JSON and never read here. Each
//! change is a compare-and-swap of the whole note under the folder's lock. Not secret. Like the
//! epochs and the marks, the file is noted once written and never removed: gone, it is an error,
//! never "no note" (a release would read as never made). A note cleared leaves the file, on
//! purpose, so the folder notes the file only, not each identity in it. A note kept under
//! `VAULT_NOTE` (`"vault"`, the note of the vault itself, which every app sharing it reads) is
//! kept like any device key's: the folder never reads key ids.
//!
//! The **vault ids** are not here: an id is kept beside the master key, in the store that keeps
//! it (`crate::vault`), so a folder reset cannot lose it while the key stays.
//!
//! And the **keys leaving this computer** (`<dir>/leaving-keys.json`, [`Leaving`]): noted before a
//! self-unlink, so that the master key can still be deleted once the executor no longer says which
//! identity this computer was, also after a delete that failed or a restart. Public ids.
//!
//! A note covers the master key kept when it was written, and no later one: the folder is shared, so
//! another app account can link the same identity and keep its master key before a failed delete is
//! tried again. Each write of a master key is given a random id first (`<dir>/master-stored.json`,
//! [`StoredMaster`]), the note records the id current then, and the delete leaves a master key whose
//! id is another ([`DesktopVault::delete_left`]). Writing a master key and that delete each hold
//! `<dir>/masters.lock` throughout, across processes: a lock of its own, since a keychain can hold a
//! write or a delete at its prompt, and the delete changes the lists meanwhile.
//!
//! The epochs and the marks are not lists that may empty: what they hold is what a missing one
//! would undo (a forget at an epoch counted again from nothing, a rolled-back record or log taken
//! as the first). So none of these files is ever removed once written, an identity's entry in one
//! never leaves (a forgotten key's epoch stays, a reset record mark is kept as a reset), and the
//! folder notes each file in `<dir>/custody-metadata.json` once it is first written
//! ([`write_noted`]: the file and its entries first, the note second). A noted file that is gone
//! has been lost, not never written: reading it is an error, never an empty start. The metadata
//! notes each identity too, once its entry in a file is first written, so an entry missing for a
//! noted identity is the same loss, one entry at a time, while an identity
//! never noted simply has none yet (a second identity first staged into a folder that counts
//! another's epoch, an identity kept by a build before epochs were): its entry is made with its
//! first stage, change or mark.
//!
//! The folder is shared by every desktop app and build on this computer, and two can run at once (a
//! WE build and a white-labelled one each hold their own single-instance lock). So each read and
//! each read-modify-write holds an advisory lock on `<dir>/pending-incepts.lock` for its length,
//! across processes — the in-process mutex alone let two services each write back a list without
//! the other's incept. Every list takes that one lock, and so does every read-decide-write of the
//! vault's master-key slots ([`PendingIncepts::exclusive`], `crate::vault`): it is the custody
//! folder's one lock, whatever it guards (its name is older than that, and kept so every build on
//! the computer takes the same file).
//!
//! [`Vault::keep_publish`]: ad4m_identity_client::Vault::keep_publish
//! [`Vault::mark_publish_refused`]: ad4m_identity_client::Vault::mark_publish_refused
//! [`Vault::head_used`]: ad4m_identity_client::Vault::head_used
//! [`Vault::mark_head_used`]: ad4m_identity_client::Vault::mark_head_used
//! [`Vault::record_seen`]: ad4m_identity_client::Vault::record_seen
//! [`Vault::custody_note`]: ad4m_identity_client::Vault::custody_note
//! [`DesktopVault::delete_left`]: crate::vault::DesktopVault::delete_left

use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::Mutex;

use ad4m_identity_client::{CustodyNote, Head, PendingPush, VaultError};
use ad4m_identity_core::record::{HolderFact, Seen};
use ad4m_identity_core::{event_hash, Event};
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};

/// The file's name inside the custody folder.
pub const FILE_NAME: &str = "pending-incepts.json";

/// The retry list's file inside the custody folder.
pub const PUSHES_FILE_NAME: &str = "pending-pushes.json";

/// The record high-water marks' file inside the custody folder.
pub const SEEN_FILE_NAME: &str = "record-seen.json";

/// The identities whose record is still to be told what this computer keeps of their master key.
pub const OWED_FILE_NAME: &str = "owed-marks.json";

/// The custody epochs' file inside the custody folder.
pub const EPOCHS_FILE_NAME: &str = "custody-epochs.json";

/// The custody notes' file inside the custody folder.
pub const NOTES_FILE_NAME: &str = "custody-notes.json";

/// The file of the newest key-log head used per identity, inside the custody folder.
pub const HEAD_USED_FILE_NAME: &str = "head-used.json";

/// The file of signed events not yet seen in a served log, inside the custody folder.
pub const PUBLISHES_FILE_NAME: &str = "pending-publishes.json";

/// The file of the keys leaving this computer, inside the custody folder.
pub const LEAVING_FILE_NAME: &str = "leaving-keys.json";

/// An executor's key that is being unlinked from its identity: `scid`'s master key is to be deleted
/// from this computer once the key log shows `device_key` ended.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Leaving {
    pub scid: String,
    pub device_key: String,
    /// The id of the write of the master key kept when this was noted ([`StoredMaster::id`]):
    /// the only master key this note deletes. `None` where no write was given one.
    #[serde(default)]
    pub master: Option<u64>,
}

/// The file of the id of each identity's master key as last written, inside the custody folder.
pub const MASTERS_FILE_NAME: &str = "master-stored.json";

/// Which write of `scid`'s master key this computer holds.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct StoredMaster {
    pub scid: String,
    /// Random, new with every write.
    pub id: u64,
}

/// The file of each identity's proven holder fact, inside the custody folder
/// ([`Exclusive::keep_holder_fact`]). Public data: signatures over what this computer keeps. One
/// that is gone is only proven again by a step that opens the key.
pub const FACTS_FILE_NAME: &str = "holder-facts.json";

/// The file in the custody folder that notes which of the files that must not go missing
/// (the epochs, the high-water marks, the custody notes) have been written.
pub const METADATA_FILE_NAME: &str = "custody-metadata.json";

/// What [`METADATA_FILE_NAME`] holds.
#[derive(Default, Serialize, Deserialize)]
struct Metadata {
    version: u32,
    /// The files written in this folder that must exist from then on.
    written: Vec<String>,
    /// Per file of [`written`](Self::written), the identities an entry was made for in it,
    /// noted once the entry is written: an entry missing for one of them has been lost; one
    /// missing for an identity never noted was never made. Absent in metadata written before
    /// identities were noted (an identity whose entry is in the file is found there all the
    /// same, and is noted with the file's next change).
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    entries: BTreeMap<String, Vec<String>>,
}

/// The format of [`METADATA_FILE_NAME`] and of the epochs' file.
const FORMAT: u32 = 1;

/// What this computer has accepted of one identity's private record.
///
/// Strict: an entry with another member, or without `seen`, does not read, so a file of another
/// layout fails as a lost mark does and never reads as a reset.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RecordMark {
    pub scid: String,
    /// `None` (written as `null`) after [`PendingIncepts::record_seen_reset`]: the reset is
    /// kept, not the entry dropped, so a reset is never confused with marks lost. The member
    /// must be there.
    #[serde(deserialize_with = "Option::deserialize")]
    pub seen: Option<Seen>,
}

/// The newest key-log head a use of one identity's master key was served with.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct HeadMark {
    pub scid: String,
    pub head: Head,
}

/// An entry of a file that must not go missing: one per identity.
pub trait Mark: Serialize + DeserializeOwned {
    fn scid(&self) -> &str;
}

impl Mark for RecordMark {
    fn scid(&self) -> &str {
        &self.scid
    }
}

impl Mark for HeadMark {
    fn scid(&self) -> &str {
        &self.scid
    }
}

/// An identity's custody epoch: how many times the kept master key of the identity changed on
/// this computer (stored, promoted or forgotten). A flow that reads it and later changes the
/// kept key only while it is unchanged knows no other app changed the key in between, whatever
/// index that app wrote. Counted per custody folder, under its lock; not secret.
///
/// The value ([`Epoch::value`]) is a random `incarnation`, drawn when the entry is made, above
/// a `count` from 1: an entry made again (after the folder lost the file and its note, or by
/// [`Exclusive::recover_epoch`]) counts in another incarnation, so it comes back to a value read
/// from the one before only if the new draw equals the old: improbable (1 in 2³² per draw, the
/// chance adding up over draws), not impossible. The count is checked: at its last value the key
/// can no longer change, rather than wrap.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Epoch {
    pub scid: String,
    pub incarnation: u32,
    pub count: u32,
}

impl Epoch {
    /// A new entry for `scid`, in a fresh incarnation, at its first change.
    fn fresh(scid: &str) -> Self {
        Epoch {
            scid: scid.to_string(),
            incarnation: rand_core::RngCore::next_u32(&mut rand_core::OsRng),
            count: 1,
        }
    }

    /// The epoch a flow reads: never 0, which stands for no change ever counted.
    pub fn value(&self) -> u64 {
        (u64::from(self.incarnation) << 32) | u64::from(self.count)
    }
}

/// The epochs' file.
#[derive(Serialize, Deserialize)]
struct Epochs {
    version: u32,
    epochs: Vec<Epoch>,
}

/// The epochs' file as it is read: this build's, or the bare counters of the build before,
/// whose value is kept (its high half the incarnation, its low half the count).
#[derive(Deserialize)]
#[serde(untagged)]
enum EpochsFile {
    Current(Epochs),
    Before(Vec<CountedBefore>),
}

#[derive(Deserialize)]
struct CountedBefore {
    scid: String,
    epoch: u64,
}

impl EpochsFile {
    fn epochs(self) -> Result<Vec<Epoch>, VaultError> {
        match self {
            EpochsFile::Current(epochs) if epochs.version == FORMAT => Ok(epochs.epochs),
            EpochsFile::Current(epochs) => Err(unavailable(format!(
                "custody epochs in format {}, not {FORMAT}",
                epochs.version
            ))),
            EpochsFile::Before(before) => Ok(before
                .into_iter()
                .map(|b| Epoch {
                    scid: b.scid,
                    incarnation: (b.epoch >> 32) as u32,
                    count: b.epoch as u32,
                })
                .collect()),
        }
    }
}

/// A file that must not go missing, as read, with the identities noted as having an entry in it
/// ([`Metadata::entries`]).
enum Noted<T> {
    Read(T, Vec<String>),
    /// Never written in this folder.
    Never,
    /// Written, and gone.
    Lost(Vec<String>),
}

/// One device's custody note for one identity ([`Vault::custody_note`]), kept as the serde JSON
/// the client's [`CustodyNote`] wrote: the folder never reads its layers, and a swap compares
/// the whole value, every layer below the top included.
///
/// [`Vault::custody_note`]: ad4m_identity_client::Vault::custody_note
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Note {
    pub scid: String,
    pub key_id: String,
    pub note: serde_json::Value,
}

/// The custody notes' file.
#[derive(Serialize, Deserialize)]
struct Notes {
    version: u32,
    notes: Vec<Note>,
}

/// The custody epochs as read under the lock, and the identities noted as having one.
#[derive(Default)]
struct Counted {
    epochs: Vec<Epoch>,
    noted: Vec<String>,
}

impl Counted {
    /// `scid`'s entry; `None` when none was ever made for it. One made and gone is an error.
    fn find(&self, scid: &str) -> Result<Option<&Epoch>, VaultError> {
        match self.epochs.iter().find(|e| e.scid == scid) {
            Some(epoch) => Ok(Some(epoch)),
            None if self.noted.iter().any(|s| s == scid) => Err(lost_epoch(scid)),
            None => Ok(None),
        }
    }
}

/// A kept publish: the event in its wire form and, in the same object, whether the store refused
/// it.
#[derive(Clone, Serialize, Deserialize)]
struct KeptPublish {
    #[serde(flatten)]
    event: Event,
    /// Written only when set.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    refused: bool,
}

impl KeptPublish {
    /// Whether this is the event of `scid` at `place` (its seq and event hash).
    fn is_at(&self, scid: &str, place: &Head) -> bool {
        self.event.scid == scid
            && self.event.seq == place.seq
            && event_hash(&self.event).ok().as_ref() == Some(&place.hash)
    }
}

/// The lists a memory store keeps (tests).
#[derive(Default)]
pub struct Lists {
    incepts: Vec<Event>,
    pushes: Vec<PendingPush>,
    publishes: Vec<KeptPublish>,
    seen: Vec<RecordMark>,
    heads: Vec<HeadMark>,
    epochs: Vec<Epoch>,
    notes: Vec<Note>,
    owed: Vec<String>,
    leaving: Vec<Leaving>,
    masters: Vec<StoredMaster>,
    facts: Vec<HolderFact>,
}

/// The custody folder's lock, held exclusively until dropped ([`PendingIncepts::exclusive`]).
/// What it guards that lives beside the lists (the custody epochs) is read and changed through
/// it, since the lock is not taken twice.
pub struct Exclusive<'a> {
    _in_process: Option<std::sync::MutexGuard<'a, ()>>,
    lists: Option<std::sync::MutexGuard<'a, Lists>>,
    _folder: Option<std::fs::File>,
    dir: Option<&'a std::path::Path>,
}

impl Exclusive<'_> {
    /// The custody folder this lock is on; `None` for a memory store (tests).
    pub fn folder(&self) -> Option<&std::path::Path> {
        self.dir
    }

    /// Keeps that the record is to be told what this computer keeps of `scid`'s master key, until
    /// [`PendingIncepts::mark_landed`]. The vault notes it before it changes the kept key.
    pub fn owe_mark(&mut self, scid: &str) -> Result<(), VaultError> {
        self.change_owed(|owed| {
            if !owed.iter().any(|s| s == scid) {
                owed.push(scid.to_string());
            }
        })
    }

    /// Records `stored`, in place of the identity's last. Through the held lock, so a write of the
    /// master key notes its id between its own check and its put.
    pub fn keep_master_id(&mut self, stored: &StoredMaster) -> Result<(), VaultError> {
        let replace = |masters: &mut Vec<StoredMaster>| {
            masters.retain(|m| m.scid != stored.scid);
            masters.push(stored.clone());
        };
        match (&mut self.lists, self.dir) {
            (Some(lists), _) => {
                replace(&mut lists.masters);
                Ok(())
            }
            (None, Some(dir)) => {
                let mut masters = read(dir, MASTERS_FILE_NAME)?;
                replace(&mut masters);
                write(dir, MASTERS_FILE_NAME, &masters)
            }
            (None, None) => Err(unavailable("no custody folder")),
        }
    }

    /// The holder fact kept for `scid`, whichever key it names.
    pub fn holder_fact(&self, scid: &str) -> Result<Option<HolderFact>, VaultError> {
        let facts = match (&self.lists, self.dir) {
            (Some(lists), _) => lists.facts.clone(),
            (None, Some(dir)) => read(dir, FACTS_FILE_NAME)?,
            (None, None) => return Err(unavailable("no custody folder")),
        };
        Ok(facts.into_iter().find(|fact| fact.scid == scid))
    }

    /// Keeps `fact` in place of its identity's last, durably.
    pub fn keep_holder_fact(&mut self, fact: &HolderFact) -> Result<(), VaultError> {
        self.change_facts(|facts| {
            facts.retain(|f| f.scid != fact.scid);
            facts.push(fact.clone());
        })
    }

    /// Forgets the holder fact of `scid`; no error when none is kept.
    pub fn drop_holder_fact(&mut self, scid: &str) -> Result<(), VaultError> {
        if self.holder_fact(scid)?.is_none() {
            return Ok(());
        }
        self.change_facts(|facts| facts.retain(|f| f.scid != scid))
    }

    fn change_facts(&mut self, edit: impl FnOnce(&mut Vec<HolderFact>)) -> Result<(), VaultError> {
        match (&mut self.lists, self.dir) {
            (Some(lists), _) => {
                edit(&mut lists.facts);
                Ok(())
            }
            (None, Some(dir)) => {
                let mut facts = read(dir, FACTS_FILE_NAME)?;
                edit(&mut facts);
                write(dir, FACTS_FILE_NAME, &facts)
            }
            (None, None) => Err(unavailable("no custody folder")),
        }
    }

    fn change_owed(&mut self, edit: impl FnOnce(&mut Vec<String>)) -> Result<(), VaultError> {
        match (&mut self.lists, self.dir) {
            (Some(lists), _) => {
                edit(&mut lists.owed);
                Ok(())
            }
            (None, Some(dir)) => {
                let mut owed = read(dir, OWED_FILE_NAME)?;
                edit(&mut owed);
                write(dir, OWED_FILE_NAME, &owed)
            }
            (None, None) => Err(unavailable("no custody folder")),
        }
    }

    /// `scid`'s custody epoch: 0 while no entry was ever made for it here (no key of it kept or
    /// staged yet, or kept only by a build before epochs were). An entry this folder made and
    /// has lost is an error, never 0, as is a file of epochs that has gone: the folder notes each
    /// identity once its entry is first written ([`Metadata::entries`]), so a missing entry is
    /// told apart from one never made.
    pub fn epoch(&self, scid: &str) -> Result<u64, VaultError> {
        Ok(self.epochs(false)?.find(scid)?.map_or(0, Epoch::value))
    }

    /// The kept key of `scid` changed: its epoch goes up by one, or, when no entry was ever made
    /// for it, starts in a fresh incarnation. Answers the new epoch. A lost entry or file as for
    /// [`epoch`](Self::epoch): an error, the epoch not counted again from nothing. A count at
    /// its last value is an error too, never a wrap.
    pub fn bump_epoch(&mut self, scid: &str) -> Result<u64, VaultError> {
        let mut counted = self.epochs(false)?;
        counted.find(scid)?;
        let value = match counted.epochs.iter_mut().find(|e| e.scid == scid) {
            Some(epoch) => {
                epoch.count = epoch.count.checked_add(1).ok_or_else(|| {
                    unavailable("this identity's custody epoch is at its last value")
                })?;
                epoch.value()
            }
            None => {
                let epoch = Epoch::fresh(scid);
                let value = epoch.value();
                counted.epochs.push(epoch);
                value
            }
        };
        self.keep_epochs(counted.epochs)?;
        Ok(value)
    }

    /// Makes `scid`'s entry when none was ever made, in a fresh incarnation; one that is there
    /// keeps its value (a stage does not change the kept key), and is noted if a stop between its
    /// first write and its note left it unnoted. Taken before a key of `scid` is first staged, so
    /// the promote that follows finds the entry it bumps, or finds it lost. A lost entry or file
    /// is an error, as for [`epoch`](Self::epoch). Answers the epoch.
    pub fn establish_epoch(&mut self, scid: &str) -> Result<u64, VaultError> {
        let mut counted = self.epochs(false)?;
        let (value, noted) = match counted.find(scid)? {
            Some(epoch) => (epoch.value(), counted.noted.iter().any(|s| s == scid)),
            None => {
                let epoch = Epoch::fresh(scid);
                let value = epoch.value();
                counted.epochs.push(epoch);
                (value, false)
            }
        };
        if !noted {
            self.keep_epochs(counted.epochs)?;
        }
        Ok(value)
    }

    /// The way back from a lost epoch ([`epoch`](Self::epoch)), taken on purpose: when `scid`
    /// has no entry (or the whole file is lost), a new one is made in a fresh incarnation, so an
    /// epoch read before the loss matches it only by a 1 in 2³² draw. An entry that is there is
    /// left as it is, and so is every other identity's: one whose entry went with a lost file
    /// stays lost until it is recovered too. Answers `scid`'s epoch.
    pub fn recover_epoch(&mut self, scid: &str) -> Result<u64, VaultError> {
        let mut counted = self.epochs(true)?;
        if let Some(epoch) = counted.epochs.iter().find(|e| e.scid == scid) {
            return Ok(epoch.value());
        }
        let epoch = Epoch::fresh(scid);
        let value = epoch.value();
        counted.epochs.push(epoch);
        self.keep_epochs(counted.epochs)?;
        Ok(value)
    }

    /// The epochs counted in this folder (none when it never counted one) and the identities
    /// noted as having one. A lost file is an error, or, `recovering`, no epochs at all.
    fn epochs(&self, recovering: bool) -> Result<Counted, VaultError> {
        match (&self.lists, self.dir) {
            (Some(lists), _) => Ok(Counted {
                epochs: lists.epochs.clone(),
                noted: lists.epochs.iter().map(|e| e.scid.clone()).collect(),
            }),
            (None, Some(dir)) => match read_noted::<EpochsFile>(dir, EPOCHS_FILE_NAME)? {
                Noted::Read(file, noted) => Ok(Counted {
                    epochs: file.epochs()?,
                    noted,
                }),
                Noted::Never => Ok(Counted::default()),
                Noted::Lost(noted) if recovering => Ok(Counted {
                    epochs: Vec::new(),
                    noted,
                }),
                Noted::Lost(_) => Err(lost_file(EPOCHS_FILE_NAME)),
            },
            (None, None) => Ok(Counted::default()),
        }
    }

    fn keep_epochs(&mut self, epochs: Vec<Epoch>) -> Result<(), VaultError> {
        match (&mut self.lists, self.dir) {
            (Some(lists), _) => {
                lists.epochs = epochs;
                Ok(())
            }
            (None, Some(dir)) => {
                let scids: Vec<String> = epochs.iter().map(|e| e.scid.clone()).collect();
                write_noted(
                    dir,
                    EPOCHS_FILE_NAME,
                    &scids,
                    &Epochs {
                        version: FORMAT,
                        epochs,
                    },
                )
            }
            (None, None) => Err(unavailable("no custody folder")),
        }
    }
}

/// Whether `error` is a custody epoch this folder lost ([`Exclusive::epoch`]): the one a
/// person recovers from with their words ([`crate::vault::DesktopVault::recover_custody_epoch`]).
pub fn is_lost_epoch(error: &VaultError) -> bool {
    matches!(error, VaultError::Unavailable(why)
        if why.contains(LOST_EPOCH) || why.contains(&format!("{EPOCHS_FILE_NAME} {LOST_FILE}")))
}

/// The desktop vault's custody epochs, for the words-gated recovery the steps shared with the
/// phone make before a rotation (`ad4m_identity_steps::recover_lost_epoch`).
impl ad4m_identity_steps::EpochRecovery for crate::vault::DesktopVault {
    fn custody_epoch(&self, scid: &str) -> Result<u64, VaultError> {
        crate::vault::DesktopVault::custody_epoch(self, scid)
    }

    fn recover_custody_epoch(&self, scid: &str) -> Result<u64, VaultError> {
        crate::vault::DesktopVault::recover_custody_epoch(self, scid)
    }

    fn is_lost_epoch(&self, error: &VaultError) -> bool {
        is_lost_epoch(error)
    }
}

/// What a lost epoch's error says, and [`is_lost_epoch`] looks for.
const LOST_EPOCH: &str = "custody epoch was made in this custody folder and is gone";

/// What a lost file's error says after its name.
const LOST_FILE: &str = "was written in this custody folder and is gone";

fn lost_epoch(scid: &str) -> VaultError {
    unavailable(format!(
        "{scid}'s {LOST_EPOCH}; it is not counted again from nothing"
    ))
}

fn lost_file(file: &str) -> VaultError {
    unavailable(format!("{file} {LOST_FILE}; it is not started again empty"))
}

fn lost_mark(scid: &str, file: &str) -> VaultError {
    unavailable(format!(
        "the mark of {scid} in {file} was made in this custody folder and is gone; it is not \
         started again empty"
    ))
}

/// The lock every process holds while it reads or changes the file.
pub const LOCK_NAME: &str = "pending-incepts.lock";

/// The lock held while a master key is written or deleted ([`PendingIncepts::lock_masters`]).
const MASTERS_LOCK_NAME: &str = "masters.lock";

/// Holds the folder's lock until dropped: shared to read, exclusive to change.
fn lock_folder(dir: &std::path::Path, exclusive: bool) -> Result<std::fs::File, VaultError> {
    lock_file(dir, LOCK_NAME, exclusive)
}

/// Holds the lock file `name` of `dir` until dropped.
fn lock_file(
    dir: &std::path::Path,
    name: &str,
    exclusive: bool,
) -> Result<std::fs::File, VaultError> {
    std::fs::create_dir_all(dir).map_err(unavailable)?;
    let file = std::fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(dir.join(name))
        .map_err(unavailable)?;
    if exclusive {
        file.lock().map_err(unavailable)?;
    } else {
        file.lock_shared().map_err(unavailable)?;
    }
    Ok(file)
}

/// Where the pending incepts, and the retry list of master-key pushes, are kept.
pub enum PendingIncepts {
    /// `<dir>/pending-incepts.json` and `<dir>/pending-pushes.json`: what the app uses.
    File { dir: PathBuf, lock: Mutex<()> },
    /// Kept only as long as the value (tests). Boxed: the lists are far larger than the folder.
    Memory(Box<Mutex<Lists>>),
}

fn unavailable(why: impl std::fmt::Display) -> VaultError {
    VaultError::Unavailable(format!("pending incept: {why}"))
}

impl PendingIncepts {
    /// Kept in `dir`, the folder the custody service already owns.
    pub fn file(dir: impl Into<PathBuf>) -> Self {
        PendingIncepts::File {
            dir: dir.into(),
            lock: Mutex::new(()),
        }
    }

    pub fn memory() -> Self {
        PendingIncepts::Memory(Box::default())
    }

    /// The kept incepts.
    pub fn list(&self) -> Result<Vec<Event>, VaultError> {
        self.read_one(FILE_NAME, |m| m.incepts.clone())
    }

    /// Keeps `incept`, replacing a kept incept of the same identity.
    pub fn keep(&self, incept: &Event) -> Result<(), VaultError> {
        self.change(
            FILE_NAME,
            |m| &mut m.incepts,
            |events: &mut Vec<Event>| {
                events.retain(|e| e.scid != incept.scid);
                events.push(incept.clone());
            },
        )
    }

    /// Forgets the incept of `scid`; nothing to do when none is kept.
    pub fn forget(&self, scid: &str) -> Result<(), VaultError> {
        self.change(
            FILE_NAME,
            |m| &mut m.incepts,
            |events: &mut Vec<Event>| events.retain(|e| e.scid != scid),
        )
    }

    /// The master-key pushes kept and not yet confirmed sent.
    pub fn pushes(&self) -> Result<Vec<PendingPush>, VaultError> {
        self.read_one(PUSHES_FILE_NAME, |m| m.pushes.clone())
    }

    /// Keeps `push` on the retry list; keeping one already listed is no change.
    pub fn keep_push(&self, push: &PendingPush) -> Result<(), VaultError> {
        self.change(
            PUSHES_FILE_NAME,
            |m| &mut m.pushes,
            |pushes: &mut Vec<PendingPush>| {
                if !pushes.contains(push) {
                    pushes.push(push.clone());
                }
            },
        )
    }

    /// Forgets `push`; nothing to do when it is not listed.
    pub fn push_done(&self, push: &PendingPush) -> Result<(), VaultError> {
        self.change(
            PUSHES_FILE_NAME,
            |m| &mut m.pushes,
            |pushes: &mut Vec<PendingPush>| pushes.retain(|p| p != push),
        )
    }

    /// Whether the record is still to be told what this computer keeps of `scid`'s master key
    /// ([`Exclusive::owe_mark`]).
    pub fn mark_owed(&self, scid: &str) -> Result<bool, VaultError> {
        let owed = self.read_one(OWED_FILE_NAME, |m| m.owed.clone())?;
        Ok(owed.iter().any(|s: &String| s == scid))
    }

    /// The owed mark of `scid` landed, written from what was kept at custody `epoch`: it stays
    /// owed when the kept key has changed since. The epoch is compared and the debt removed under
    /// one lock, so a key kept in between keeps its own debt.
    pub fn mark_landed(&self, scid: &str, epoch: u64) -> Result<(), VaultError> {
        let mut folder = self.exclusive()?;
        if folder.epoch(scid)? != epoch {
            return Ok(());
        }
        folder.change_owed(|owed| owed.retain(|s| s != scid))
    }

    /// The keys noted as leaving this computer.
    pub fn leaving(&self) -> Result<Vec<Leaving>, VaultError> {
        self.read_one(LEAVING_FILE_NAME, |m| m.leaving.clone())
    }

    /// Notes `leaving`, in place of an earlier note of the same identity and key.
    pub fn keep_leaving(&self, leaving: &Leaving) -> Result<(), VaultError> {
        self.change(
            LEAVING_FILE_NAME,
            |m| &mut m.leaving,
            |noted: &mut Vec<Leaving>| {
                noted.retain(|n| n.scid != leaving.scid || n.device_key != leaving.device_key);
                noted.push(leaving.clone());
            },
        )
    }

    /// Forgets the note `left`; nothing to do when it is not noted.
    pub fn leaving_done(&self, left: &Leaving) -> Result<(), VaultError> {
        self.change(
            LEAVING_FILE_NAME,
            |m| &mut m.leaving,
            |noted: &mut Vec<Leaving>| noted.retain(|n| n != left),
        )
    }

    /// Held until dropped while a master key is written or deleted, across processes, so that a
    /// delete cannot take a key written after it compared [`master_id`](Self::master_id). `None`
    /// for a memory store, which no other process shares.
    pub fn lock_masters(&self) -> Result<Option<std::fs::File>, VaultError> {
        match self {
            PendingIncepts::File { dir, .. } => lock_file(dir, MASTERS_LOCK_NAME, true).map(Some),
            PendingIncepts::Memory(_) => Ok(None),
        }
    }

    /// The id of the last write of `scid`'s master key; `None` when no write was given one.
    pub fn master_id(&self, scid: &str) -> Result<Option<u64>, VaultError> {
        let stored = self.read_one(MASTERS_FILE_NAME, |m| m.masters.clone())?;
        Ok(stored
            .into_iter()
            .find(|m: &StoredMaster| m.scid == scid)
            .map(|m| m.id))
    }

    /// Keeps `event` until a served log shows it, in the one slot of its identity, not marked
    /// refused (also when it is the event the slot held). A compare-and-set: it keeps nothing and
    /// answers `false` when another flow signed first, that is when the head mark
    /// ([`head_used`](Self::head_used)) is at `event.seq` or past it with another event, or the
    /// slot holds another event at `event.seq` or past it that is not at `replaces`. The mark is
    /// read and the slot written under one lock. A lost mark is an error.
    pub fn keep_publish(&self, event: &Event, replaces: Option<&Head>) -> Result<bool, VaultError> {
        let offered = KeptPublish {
            event: event.clone(),
            refused: false,
        };
        let keep = |mark: Option<HeadMark>, kept: &mut Vec<KeptPublish>| {
            let marked = mark.is_some_and(|mark| {
                mark.head.seq >= event.seq && !offered.is_at(&event.scid, &mark.head)
            });
            let taken = kept.iter().any(|k| {
                k.event.scid == event.scid
                    && k.event.seq >= event.seq
                    && k.event != *event
                    && !replaces.is_some_and(|place| k.is_at(&event.scid, place))
            });
            if marked || taken {
                return false;
            }
            kept.retain(|k| k.event.scid != event.scid);
            kept.push(offered.clone());
            true
        };
        match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _exclusive = lock_folder(dir, true)?;
                let mark = noted_mark(dir, HEAD_USED_FILE_NAME, &event.scid)?;
                let mut kept = read(dir, PUBLISHES_FILE_NAME)?;
                let answer = keep(mark, &mut kept);
                if answer {
                    write(dir, PUBLISHES_FILE_NAME, &kept)?;
                }
                Ok(answer)
            }
            PendingIncepts::Memory(lists) => {
                let mut lists = lists.lock().map_err(|_| unavailable("lock poisoned"))?;
                let mark = lists.heads.iter().find(|m| m.scid == event.scid).cloned();
                Ok(keep(mark, &mut lists.publishes))
            }
        }
    }

    /// The kept event of `scid`.
    pub fn pending_publish(&self, scid: &str) -> Result<Option<Event>, VaultError> {
        let kept = self.read_one(PUBLISHES_FILE_NAME, |m| m.publishes.clone())?;
        Ok(kept
            .into_iter()
            .map(|k: KeptPublish| k.event)
            .find(|e| e.scid == scid))
    }

    /// Forgets the kept event of `scid` when it is the one at `done` (its seq and event hash);
    /// another kept there stays, and none kept is no error.
    pub fn publish_done(&self, scid: &str, done: &Head) -> Result<(), VaultError> {
        self.change(
            PUBLISHES_FILE_NAME,
            |m| &mut m.publishes,
            |kept: &mut Vec<KeptPublish>| kept.retain(|k| !k.is_at(scid, done)),
        )
    }

    /// Marks the kept event of `scid` refused when it is the one at `refused`; it stays kept.
    /// Another kept there is not marked, and none kept is no error.
    pub fn mark_publish_refused(&self, scid: &str, refused: &Head) -> Result<(), VaultError> {
        self.change(
            PUBLISHES_FILE_NAME,
            |m| &mut m.publishes,
            |kept: &mut Vec<KeptPublish>| {
                for k in kept.iter_mut().filter(|k| k.is_at(scid, refused)) {
                    k.refused = true;
                }
            },
        )
    }

    /// Whether the event of `scid` kept at `place` is marked refused.
    pub fn publish_refused(&self, scid: &str, place: &Head) -> Result<bool, VaultError> {
        let kept: Vec<KeptPublish> = self.read_one(PUBLISHES_FILE_NAME, |m| m.publishes.clone())?;
        Ok(kept.iter().any(|k| k.refused && k.is_at(scid, place)))
    }

    /// The marks of `scid`'s record, the default before the first and after a reset.
    ///
    /// Marks this folder wrote and lost (the file gone, or unreadable, or the entry of an
    /// identity the folder noted as marked gone from it) are an error, never the default: an
    /// older record that still verifies would be taken as the first.
    pub fn record_seen(&self, scid: &str) -> Result<Seen, VaultError> {
        let mark = self.mark_of(SEEN_FILE_NAME, scid, |m| &m.seen)?;
        Ok(mark.and_then(|m| m.seen).unwrap_or_default())
    }

    /// Raises the marks of `scid`'s record to those of `seen`: they only rise. One
    /// read-modify-write under the lock, so two apps noting at once keep the higher. Lost marks
    /// are an error, as [`record_seen`](Self::record_seen) has it.
    pub fn mark_record_seen(&self, scid: &str, seen: &Seen) -> Result<(), VaultError> {
        self.change_noted(
            SEEN_FILE_NAME,
            false,
            |m| &mut m.seen,
            |marks: &mut Vec<RecordMark>, noted: &[String]| {
                match marks.iter_mut().find(|m| m.scid == scid) {
                    Some(mark) => mark.seen.get_or_insert_with(Seen::default).raise(seen),
                    None if noted.iter().any(|s| s == scid) => {
                        return Err(lost_mark(scid, SEEN_FILE_NAME))
                    }
                    None => marks.push(RecordMark {
                        scid: scid.to_string(),
                        seen: Some(seen.clone()),
                    }),
                }
                Ok(())
            },
        )
    }

    /// Forgets the marks of `scid`'s record. Kept as a reset ([`RecordMark::seen`] `None`), so
    /// the next [`record_seen`](Self::record_seen) answers the default on purpose.
    ///
    /// Also the way back from marks lost (the file gone, or `scid`'s entry): the file is
    /// written again with this reset in it. Only `scid`'s: another identity's mark that went
    /// with the file stays lost until it is reset too.
    pub fn record_seen_reset(&self, scid: &str) -> Result<(), VaultError> {
        self.change_noted(
            SEEN_FILE_NAME,
            true,
            |m| &mut m.seen,
            |marks: &mut Vec<RecordMark>, _: &[String]| {
                match marks.iter_mut().find(|m| m.scid == scid) {
                    Some(mark) => mark.seen = None,
                    None => marks.push(RecordMark {
                        scid: scid.to_string(),
                        seen: None,
                    }),
                }
                Ok(())
            },
        )
    }

    /// The custody note of device `key_id` for `scid` ([`Vault::custody_note`]); `None` when it
    /// has none. Read under the folder's lock. A notes' file this folder wrote and lost is an
    /// error, never `None`: a release would read as never made, a receipt as never owed.
    ///
    /// [`Vault::custody_note`]: ad4m_identity_client::Vault::custody_note
    pub fn custody_note(
        &self,
        scid: &str,
        key_id: &str,
    ) -> Result<Option<CustodyNote>, VaultError> {
        let notes = match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _shared = lock_folder(dir, false)?;
                read_notes(dir)?
            }
            PendingIncepts::Memory(lists) => lists
                .lock()
                .map_err(|_| unavailable("lock poisoned"))?
                .notes
                .clone(),
        };
        notes
            .into_iter()
            .find(|n| n.scid == scid && n.key_id == key_id)
            .map(|n| serde_json::from_value(n.note).map_err(unavailable))
            .transpose()
    }

    /// Sets the custody note of device `key_id` for `scid` to `note` (`None` clears it) only
    /// while the kept one is still `expected` (`None`: none kept), and answers whether it was
    /// set ([`Vault::swap_custody_note`]). One read-compare-write under the folder's lock, the
    /// one every app on this computer takes for the vault's writes. The compare is on the whole
    /// note as JSON values, every layer included. Durable when it answers `true`: the file is
    /// written whole through a temp file and synced, its rename too.
    ///
    /// [`Vault::swap_custody_note`]: ad4m_identity_client::Vault::swap_custody_note
    pub fn swap_custody_note(
        &self,
        scid: &str,
        key_id: &str,
        expected: Option<&CustodyNote>,
        note: Option<&CustodyNote>,
    ) -> Result<bool, VaultError> {
        let expected = expected
            .map(serde_json::to_value)
            .transpose()
            .map_err(unavailable)?;
        let note = note
            .map(serde_json::to_value)
            .transpose()
            .map_err(unavailable)?;
        match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _exclusive = lock_folder(dir, true)?;
                let mut notes = read_notes(dir)?;
                match swap_note(&mut notes, scid, key_id, expected.as_ref(), note) {
                    Swap::Refused => Ok(false),
                    Swap::Unchanged => Ok(true),
                    Swap::Changed => {
                        // The file only: the folder never reads per-identity entries of it,
                        // since a note cleared leaves on purpose.
                        write_noted(dir, NOTES_FILE_NAME, &[], &readable_notes(notes)?)?;
                        Ok(true)
                    }
                }
            }
            PendingIncepts::Memory(lists) => {
                let mut lists = lists.lock().map_err(|_| unavailable("lock poisoned"))?;
                let mut notes = lists.notes.clone();
                match swap_note(&mut notes, scid, key_id, expected.as_ref(), note) {
                    Swap::Refused => Ok(false),
                    Swap::Unchanged => Ok(true),
                    Swap::Changed => {
                        lists.notes = readable_notes(notes)?.notes;
                        Ok(true)
                    }
                }
            }
        }
    }

    /// Holds the custody folder's lock exclusively until the answer drops: across processes on a
    /// folder (the advisory lock on `<dir>/pending-incepts.lock`) and across threads of this one.
    /// The vault takes it around each read-decide-write of a master-key slot. Nothing else of
    /// this value may be called while it is held (each takes the same lock).
    pub fn exclusive(&self) -> Result<Exclusive<'_>, VaultError> {
        match self {
            PendingIncepts::File { dir, lock } => {
                let in_process = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let folder = lock_folder(dir, true)?;
                Ok(Exclusive {
                    _in_process: Some(in_process),
                    lists: None,
                    _folder: Some(folder),
                    dir: Some(dir),
                })
            }
            PendingIncepts::Memory(lists) => Ok(Exclusive {
                _in_process: None,
                lists: Some(lists.lock().map_err(|_| unavailable("lock poisoned"))?),
                _folder: None,
                dir: None,
            }),
        }
    }

    /// The newest key-log head noted for `scid` (`None` before the first). A lost mark is an
    /// error, as [`record_seen`](Self::record_seen) has it.
    pub fn head_used(&self, scid: &str) -> Result<Option<Head>, VaultError> {
        let mark = self.mark_of(HEAD_USED_FILE_NAME, scid, |m| &m.heads)?;
        Ok(mark.map(|m| m.head))
    }

    /// Notes `head` for `scid`, as [`Vault::mark_head_used`] has it. `holds` answers whether the
    /// log that ends at `head` has that head's hash at its seq.
    ///
    /// A compare-and-set: the mark is read, `holds` asked and the mark written under one lock (the
    /// folder's exclusive lock, held across processes), on the calling thread. It answers `false`
    /// and changes nothing when the mark holds another hash at `head.seq`, or is below it on a
    /// branch `holds` says the log does not have. Else it answers `true`; the mark only rises, so a
    /// head below its seq leaves it. A lost mark is an error. `holds` must not call this store.
    ///
    /// [`Vault::mark_head_used`]: ad4m_identity_client::Vault::mark_head_used
    pub fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, VaultError> {
        self.change_noted(
            HEAD_USED_FILE_NAME,
            false,
            |m| &mut m.heads,
            |marks: &mut Vec<HeadMark>, noted: &[String]| {
                match marks.iter_mut().find(|m| m.scid == scid) {
                    Some(mark) if mark.head.seq == head.seq => {
                        return Ok(mark.head.hash == head.hash)
                    }
                    Some(mark) if mark.head.seq > head.seq => {}
                    Some(mark) if !holds(&mark.head) => return Ok(false),
                    Some(mark) => mark.head = head.clone(),
                    None if noted.iter().any(|s| s == scid) => {
                        return Err(lost_mark(scid, HEAD_USED_FILE_NAME))
                    }
                    None => marks.push(HeadMark {
                        scid: scid.to_string(),
                        head: head.clone(),
                    }),
                }
                Ok(true)
            },
        )
    }

    /// `scid`'s entry of a file that must not go missing, read without writing: an error when
    /// the file, or the entry of a noted identity, is gone.
    fn mark_of<M: Mark + Clone>(
        &self,
        file: &str,
        scid: &str,
        memory: impl FnOnce(&Lists) -> &Vec<M>,
    ) -> Result<Option<M>, VaultError> {
        match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _shared = lock_folder(dir, false)?;
                noted_mark(dir, file, scid)
            }
            PendingIncepts::Memory(lists) => {
                let lists = lists.lock().map_err(|_| unavailable("lock poisoned"))?;
                Ok(memory(&lists).iter().find(|m| m.scid() == scid).cloned())
            }
        }
    }

    fn read_one<T: DeserializeOwned>(
        &self,
        file: &str,
        memory: impl FnOnce(&Lists) -> Vec<T>,
    ) -> Result<Vec<T>, VaultError> {
        match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _shared = lock_folder(dir, false)?;
                read(dir, file)
            }
            PendingIncepts::Memory(lists) => Ok(memory(
                &*lists.lock().map_err(|_| unavailable("lock poisoned"))?,
            )),
        }
    }

    fn change<T: Serialize + DeserializeOwned, R>(
        &self,
        file: &str,
        memory: impl FnOnce(&mut Lists) -> &mut Vec<T>,
        edit: impl FnOnce(&mut Vec<T>) -> R,
    ) -> Result<R, VaultError> {
        match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _exclusive = lock_folder(dir, true)?;
                let mut items = read(dir, file)?;
                let answer = edit(&mut items);
                write(dir, file, &items)?;
                Ok(answer)
            }
            PendingIncepts::Memory(lists) => Ok(edit(memory(
                &mut *lists.lock().map_err(|_| unavailable("lock poisoned"))?,
            ))),
        }
    }

    /// [`change`](Self::change) for the high-water marks, files that must not go missing
    /// ([`read_noted`]): a lost one is an error (or, `recovering`, started again with nothing
    /// in it), and the file is kept even when the list empties. `edit` is given the identities
    /// the folder noted as marked, so it can tell a lost entry from one never made.
    fn change_noted<M: Mark, R>(
        &self,
        file: &str,
        recovering: bool,
        memory: impl FnOnce(&mut Lists) -> &mut Vec<M>,
        edit: impl FnOnce(&mut Vec<M>, &[String]) -> Result<R, VaultError>,
    ) -> Result<R, VaultError> {
        match self {
            PendingIncepts::File { dir, lock } => {
                let _held = lock.lock().map_err(|_| unavailable("lock poisoned"))?;
                let _exclusive = lock_folder(dir, true)?;
                let (mut items, noted) = match read_noted(dir, file)? {
                    Noted::Read(items, noted) => (items, noted),
                    Noted::Never => (Vec::new(), Vec::new()),
                    Noted::Lost(noted) if recovering => (Vec::new(), noted),
                    Noted::Lost(_) => return Err(lost_file(file)),
                };
                let answer = edit(&mut items, &noted)?;
                let scids: Vec<String> = items.iter().map(|s| s.scid().to_string()).collect();
                write_noted(dir, file, &scids, &items)?;
                Ok(answer)
            }
            PendingIncepts::Memory(lists) => {
                let mut lists = lists.lock().map_err(|_| unavailable("lock poisoned"))?;
                let items = memory(&mut lists);
                let noted: Vec<String> = items.iter().map(|s| s.scid().to_string()).collect();
                edit(items, &noted)
            }
        }
    }
}

/// What [`swap_note`] did.
enum Swap {
    /// The kept note is not the one expected: nothing changed.
    Refused,
    /// Expected, and already the note asked for (none kept, none asked): nothing to write.
    Unchanged,
    Changed,
}

/// The compare-and-swap of [`PendingIncepts::swap_custody_note`] on the notes as read under
/// the lock: `note` replaces the note of (`scid`, `key_id`) only while it is `expected`.
fn swap_note(
    notes: &mut Vec<Note>,
    scid: &str,
    key_id: &str,
    expected: Option<&serde_json::Value>,
    note: Option<serde_json::Value>,
) -> Swap {
    let at = notes
        .iter()
        .position(|n| n.scid == scid && n.key_id == key_id);
    if !same_note(at.map(|i| &notes[i].note), expected) {
        return Swap::Refused;
    }
    match (at, note) {
        (None, None) => return Swap::Unchanged,
        (Some(i), Some(note)) => notes[i].note = note,
        (Some(i), None) => {
            notes.remove(i);
        }
        (None, Some(note)) => notes.push(Note {
            scid: scid.to_string(),
            key_id: key_id.to_string(),
            note,
        }),
    }
    Swap::Changed
}

/// Whether the kept note is the one expected: the whole JSON value, every layer below the top
/// included, never the top layer alone (two notes may share their top and differ beneath).
fn same_note(kept: Option<&serde_json::Value>, expected: Option<&serde_json::Value>) -> bool {
    kept == expected
}

/// The custody notes, read under the folder's lock: none when the file was never written; a
/// file written and gone is an error ([`read_noted`]).
fn read_notes(dir: &std::path::Path) -> Result<Vec<Note>, VaultError> {
    match read_noted::<Notes>(dir, NOTES_FILE_NAME)? {
        Noted::Read(file, _) if file.version == FORMAT => Ok(file.notes),
        Noted::Read(file, _) => Err(unavailable(format!(
            "{NOTES_FILE_NAME} in format {}, not {FORMAT}",
            file.version
        ))),
        Noted::Never => Ok(Vec::new()),
        Noted::Lost(_) => Err(lost_file(NOTES_FILE_NAME)),
    }
}

/// The notes' file as it would be written, once read back with the reader [`read_notes`] uses.
/// A note serde_json writes and cannot read (nested past its recursion limit of 128) is refused
/// here, before the file is replaced: written, it would make the whole file unreadable, every
/// identity's notes with it, and a lost note reads as a release never made.
fn readable_notes(notes: Vec<Note>) -> Result<Notes, VaultError> {
    let file = Notes {
        version: FORMAT,
        notes,
    };
    let bytes = serde_json::to_vec(&file).map_err(unavailable)?;
    serde_json::from_slice::<Notes>(&bytes).map_err(|e| {
        unavailable(format!(
            "a custody note that cannot be read back was refused, and {NOTES_FILE_NAME} left as \
             it was: {e}"
        ))
    })?;
    Ok(file)
}

/// `scid`'s entry of `file`, one that must not go missing: `None` when none was ever made, an
/// error when the file, or the entry of a noted identity, is gone. Read under the folder's lock.
fn noted_mark<M: Mark>(
    dir: &std::path::Path,
    file: &str,
    scid: &str,
) -> Result<Option<M>, VaultError> {
    let (items, noted): (Vec<M>, Vec<String>) = match read_noted(dir, file)? {
        Noted::Read(items, noted) => (items, noted),
        Noted::Never => return Ok(None),
        Noted::Lost(_) => return Err(lost_file(file)),
    };
    match items.into_iter().find(|m| m.scid() == scid) {
        Some(mark) => Ok(Some(mark)),
        None if noted.iter().any(|s| s == scid) => Err(lost_mark(scid, file)),
        None => Ok(None),
    }
}

/// `file`, one that must not go missing once written: [`Noted::Lost`] when the folder's
/// metadata says it was written and it is not there. With it, the identities the metadata notes
/// as having an entry in it. Read under the folder's lock; metadata that cannot be read is an
/// error either way.
fn read_noted<T: DeserializeOwned>(
    dir: &std::path::Path,
    file: &str,
) -> Result<Noted<T>, VaultError> {
    let noted = metadata(dir)?;
    let entries = noted.entries.get(file).cloned().unwrap_or_default();
    match std::fs::read(dir.join(file)) {
        Ok(bytes) => serde_json::from_slice(&bytes)
            .map(|value| Noted::Read(value, entries))
            .map_err(unavailable),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            if noted.written.iter().any(|f| f == file) {
                Ok(Noted::Lost(entries))
            } else {
                Ok(Noted::Never)
            }
        }
        Err(e) => Err(unavailable(e)),
    }
}

/// Writes `file`, one that must not go missing, holding entries for `scids`, then notes the file
/// and each identity in the folder's metadata: the file and its entries first, durable, the note
/// second. A crash between the two leaves an entry that is there and not yet noted, which reads
/// as it is and is noted with the next change; the other way round (note first) a crash left an
/// identity noted with no entry, a loss with no way back in a first restore on a computer not
/// linked yet. What the note buys is the detection of a loss *after* it exists: a file or entry
/// that was noted and is gone. The metadata a file that predates it never had is written with
/// the file's next change. A noted identity is never dropped from the metadata.
fn write_noted<T: Serialize + ?Sized>(
    dir: &std::path::Path,
    file: &str,
    scids: &[String],
    value: &T,
) -> Result<(), VaultError> {
    let mut noted = metadata(dir)?;
    write_bytes(dir, file, &serde_json::to_vec(value).map_err(unavailable)?)?;
    let mut changed = false;
    if !noted.written.iter().any(|f| f == file) {
        noted.written.push(file.to_string());
        changed = true;
    }
    let entries = noted.entries.entry(file.to_string()).or_default();
    for scid in scids {
        if !entries.contains(scid) {
            entries.push(scid.clone());
            changed = true;
        }
    }
    if changed {
        noted.version = FORMAT;
        write_bytes(
            dir,
            METADATA_FILE_NAME,
            &serde_json::to_vec(&noted).map_err(unavailable)?,
        )?;
    }
    Ok(())
}

/// The folder's [`Metadata`]: none written yet when its file is absent; unreadable is an error.
fn metadata(dir: &std::path::Path) -> Result<Metadata, VaultError> {
    match std::fs::read(dir.join(METADATA_FILE_NAME)) {
        Ok(bytes) => {
            let metadata: Metadata = serde_json::from_slice(&bytes).map_err(unavailable)?;
            if metadata.version != FORMAT {
                return Err(unavailable(format!(
                    "custody metadata in format {}, not {FORMAT}",
                    metadata.version
                )));
            }
            Ok(metadata)
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(Metadata::default()),
        Err(e) => Err(unavailable(e)),
    }
}

fn read<T: DeserializeOwned>(dir: &std::path::Path, file: &str) -> Result<Vec<T>, VaultError> {
    match std::fs::read(dir.join(file)) {
        Ok(bytes) => serde_json::from_slice(&bytes).map_err(unavailable),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(Vec::new()),
        Err(e) => Err(unavailable(e)),
    }
}

fn write<T: Serialize>(dir: &std::path::Path, file: &str, events: &[T]) -> Result<(), VaultError> {
    let path = dir.join(file);
    if events.is_empty() {
        return match std::fs::remove_file(&path) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(unavailable(e)),
            Err(_) => Ok(()),
            Ok(()) => crate::store::sync_dir(dir).map_err(unavailable),
        };
    }
    write_bytes(dir, file, &serde_json::to_vec(events).map_err(unavailable)?)
}

/// Writes `bytes` as `<dir>/<file>`, whole through a temp file, durable when it answers.
fn write_bytes(dir: &std::path::Path, file: &str, bytes: &[u8]) -> Result<(), VaultError> {
    use std::io::Write;
    let path = dir.join(file);
    std::fs::create_dir_all(dir).map_err(unavailable)?;
    // Its own temp name per process, so two writers never share one half-written file.
    let tmp = path.with_extension(format!("json.{}.tmp", std::process::id()));
    let mut file = std::fs::File::create(&tmp).map_err(unavailable)?;
    file.write_all(bytes).map_err(unavailable)?;
    file.sync_all().map_err(unavailable)?;
    std::fs::rename(&tmp, &path).map_err(unavailable)?;
    // The rename too, not only the bytes: a custody epoch bumped and answered must not come
    // back lower after a power loss, or a later bump would repeat a value a flow already read.
    crate::store::sync_dir(dir).map_err(unavailable)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The entry is written before the metadata note. Written the other way round, a crash between
    /// the two in an identity's first `establish_epoch` (a first restore on a computer not linked
    /// yet) would leave the identity noted with no entry: lost, and the way back it names, "Rotate
    /// master key", refuses on a computer that is not linked. With the entry written first, that
    /// crash leaves nothing of the identity: a fresh start, and the restore goes on. Here the
    /// epochs file's write fails once, after whatever is written before it: its temp name is taken
    /// by a directory.
    #[test]
    fn a_crash_between_an_identitys_first_entry_and_its_note_is_a_fresh_start_not_a_loss() {
        let dir = tempfile::tempdir().unwrap();
        let folder = PendingIncepts::file(dir.path().to_path_buf());
        let blocked = dir
            .path()
            .join(format!("{EPOCHS_FILE_NAME}.{}.tmp", std::process::id()));
        std::fs::create_dir_all(&blocked).unwrap();
        assert!(folder.exclusive().unwrap().establish_epoch("QmB").is_err());
        std::fs::remove_dir_all(&blocked).unwrap();

        let epoch = folder.exclusive().unwrap().epoch("QmB");
        assert!(
            matches!(epoch, Ok(0)),
            "after the crash the identity reads {epoch:?}, not as never made"
        );
        let established = folder.exclusive().unwrap().establish_epoch("QmB").unwrap();
        assert_eq!(
            folder.exclusive().unwrap().epoch("QmB").unwrap(),
            established
        );
    }
    use ad4m_identity_client::vault::KeySigner;
    use ad4m_identity_core::build::{incept_human, Signer};
    use ad4m_identity_core::{words, DeviceKey, KeyLife};

    /// An incept of fixed words listing one device (public data only).
    fn incept(entropy: u8) -> Event {
        let seed = words::seed(&words::from_entropy(&[entropy; 16]));
        let master = words::master_key(&seed, 0).unwrap();
        let (next, _) = words::next_commitment(&seed, 1).unwrap();
        let device = DeviceKey {
            id: "d1".into(),
            sign: Signer::key(&KeySigner::new(&[5u8; 32], 0)),
            enc: ad4m_identity_core::encode_x25519_multikey(&[6u8; 32]),
            life: KeyLife::Standing,
        };
        incept_human(&master, next, vec![device]).unwrap()
    }

    #[test]
    fn a_kept_incept_survives_reopening_until_it_is_published() {
        let dir = tempfile::tempdir().unwrap();
        let (a, b) = (incept(1), incept(2));
        let pending = PendingIncepts::file(dir.path());
        assert!(pending.list().unwrap().is_empty());
        pending.keep(&a).unwrap();
        pending.keep(&b).unwrap();
        // Keeping the same identity again replaces it rather than adding a second.
        pending.keep(&a).unwrap();
        drop(pending);

        let reopened = PendingIncepts::file(dir.path());
        let kept = reopened.list().unwrap();
        assert_eq!(kept.len(), 2);
        assert!(kept.contains(&a) && kept.contains(&b));

        reopened.forget(&a.scid).unwrap();
        assert_eq!(
            PendingIncepts::file(dir.path()).list().unwrap(),
            vec![b.clone()]
        );
        reopened.forget(&b.scid).unwrap();
        reopened.forget(&b.scid).unwrap();
        assert!(PendingIncepts::file(dir.path()).list().unwrap().is_empty());
        // An empty list leaves no file behind.
        assert!(!dir.path().join(FILE_NAME).exists());
    }

    #[test]
    fn two_services_keeping_at_once_lose_neither_incept() {
        // Each its own `PendingIncepts`, as two apps' custody services are: only the folder's lock
        // stands between their read-modify-writes.
        let dir = tempfile::tempdir().unwrap();
        let incepts: Vec<Event> = (10..30).map(incept).collect();
        std::thread::scope(|scope| {
            for chunk in incepts.chunks(5) {
                let dir = dir.path();
                scope.spawn(move || {
                    let service = PendingIncepts::file(dir);
                    for event in chunk {
                        service.keep(event).unwrap();
                    }
                });
            }
        });
        let kept = PendingIncepts::file(dir.path()).list().unwrap();
        assert_eq!(kept.len(), incepts.len());
    }

    #[test]
    fn the_kept_file_holds_no_secret() {
        let dir = tempfile::tempdir().unwrap();
        let seed = words::seed(&words::from_entropy(&[3; 16]));
        let master = words::master_key(&seed, 0).unwrap();
        PendingIncepts::file(dir.path()).keep(&incept(3)).unwrap();
        let bytes = std::fs::read(dir.path().join(FILE_NAME)).unwrap();
        let text = String::from_utf8(bytes.clone()).unwrap();
        assert!(!bytes.windows(32).any(|w| w == master.to_bytes()));
        assert!(!text.contains(&bs58::encode(master.to_bytes()).into_string()));
    }

    #[test]
    fn the_retry_list_keeps_each_push_once_beside_the_incepts() {
        let dir = tempfile::tempdir().unwrap();
        let push = |key_id: &str| PendingPush {
            scid: "QmA".into(),
            key_id: key_id.into(),
        };
        let pending = PendingIncepts::file(dir.path());
        pending.keep(&incept(4)).unwrap();
        pending.keep_push(&push("d2")).unwrap();
        pending.keep_push(&push("d3")).unwrap();
        // Kept again before its put passed: still once.
        pending.keep_push(&push("d2")).unwrap();
        drop(pending);

        let reopened = PendingIncepts::file(dir.path());
        assert_eq!(reopened.pushes().unwrap(), vec![push("d2"), push("d3")]);
        // The two lists are apart: forgetting a push leaves the incept, and the other way round.
        reopened.push_done(&push("d2")).unwrap();
        reopened.forget(&incept(4).scid).unwrap();
        assert_eq!(reopened.pushes().unwrap(), vec![push("d3")]);
        reopened.push_done(&push("d3")).unwrap();
        reopened.push_done(&push("d3")).unwrap();
        assert!(PendingIncepts::file(dir.path())
            .pushes()
            .unwrap()
            .is_empty());
        assert!(!dir.path().join(PUSHES_FILE_NAME).exists());

        let memory = PendingIncepts::memory();
        memory.keep_push(&push("d2")).unwrap();
        memory.keep_push(&push("d2")).unwrap();
        assert_eq!(memory.pushes().unwrap(), vec![push("d2")]);
        assert!(memory.list().unwrap().is_empty());
    }

    /// Record marks of `version`, accepted at receipt `seq`, with master `m0`'s attestation `n`
    /// and device `d1`'s holder fact `n`.
    fn marks(version: u64, seq: u64, n: u64) -> Seen {
        Seen {
            version,
            seq,
            attestations: [("m0".to_string(), n)].into(),
            guardian_attestations: Default::default(),
            holder_facts: [("d1".to_string(), n)].into(),
        }
    }

    #[test]
    fn the_record_marks_rise_only_and_survive_reopening() {
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        assert_eq!(pending.record_seen("QmA").unwrap(), Seen::default());
        // Reading notes nothing.
        assert!(!dir.path().join(SEEN_FILE_NAME).exists());
        pending.mark_record_seen("QmA", &marks(3, 1, 2)).unwrap();
        drop(pending);
        let reopened = PendingIncepts::file(dir.path());
        // Each mark rises by itself; none falls.
        reopened.mark_record_seen("QmA", &marks(2, 4, 1)).unwrap();
        assert_eq!(reopened.record_seen("QmA").unwrap(), marks(3, 4, 2));
        assert_eq!(reopened.record_seen("QmB").unwrap(), Seen::default());
        reopened.record_seen_reset("QmA").unwrap();
        assert_eq!(reopened.record_seen("QmA").unwrap(), Seen::default());
        // The other lists are apart.
        assert!(reopened.list().unwrap().is_empty());
        assert!(reopened.pushes().unwrap().is_empty());

        let memory = PendingIncepts::memory();
        memory.mark_record_seen("QmA", &marks(4, 1, 1)).unwrap();
        memory.mark_record_seen("QmA", &marks(2, 1, 1)).unwrap();
        assert_eq!(memory.record_seen("QmA").unwrap(), marks(4, 1, 1));
    }

    /// After version 20 was opened here, the marks' file disappears (a partial clean-up, an
    /// incomplete restore of the folder). Read as no marks at all, an older record that still
    /// verifies would be taken as the first ever opened. Lost marks are an error; only a reset
    /// forgets one.
    #[test]
    fn lost_record_marks_are_an_error_and_only_a_reset_forgets_one() {
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        pending.mark_record_seen("QmA", &marks(20, 1, 1)).unwrap();
        std::fs::remove_file(dir.path().join(SEEN_FILE_NAME)).unwrap();
        let rolled_back = pending.record_seen("QmA");
        assert!(rolled_back.is_err(), "{rolled_back:?}");
        assert!(pending.mark_record_seen("QmA", &marks(10, 1, 1)).is_err());
        // A new handle (the next start) the same.
        assert!(PendingIncepts::file(dir.path()).record_seen("QmA").is_err());
        // And a file that cannot be read.
        std::fs::write(dir.path().join(SEEN_FILE_NAME), b"not json").unwrap();
        assert!(pending.record_seen("QmA").is_err());

        // A reset is kept as a reset: what follows starts again, and the file stays.
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        pending.mark_record_seen("QmA", &marks(20, 1, 1)).unwrap();
        pending.record_seen_reset("QmA").unwrap();
        assert!(dir.path().join(SEEN_FILE_NAME).exists());
        assert_eq!(pending.record_seen("QmA").unwrap(), Seen::default());
        pending.mark_record_seen("QmA", &marks(10, 1, 1)).unwrap();
        assert_eq!(pending.record_seen("QmA").unwrap(), marks(10, 1, 1));
        // A folder that never kept marks has none to lose.
        let fresh = tempfile::tempdir().unwrap();
        assert_eq!(
            PendingIncepts::file(fresh.path())
                .record_seen("QmA")
                .unwrap(),
            Seen::default()
        );
    }

    /// Makes the next write of `file` in `dir` fail, as a crash before it would leave the
    /// folder: its temp name taken by a directory. Undone by the guard's drop.
    struct Blocked(std::path::PathBuf);

    impl Blocked {
        fn write_of(dir: &std::path::Path, file: &str) -> Self {
            let path = dir.join(format!("{file}.{}.tmp", std::process::id()));
            std::fs::create_dir_all(&path).unwrap();
            Blocked(path)
        }
    }

    impl Drop for Blocked {
        fn drop(&mut self) {
            std::fs::remove_dir_all(&self.0).unwrap();
        }
    }

    /// What the metadata notes as having an entry in the epochs' file.
    fn noted_epochs(dir: &std::path::Path) -> Vec<String> {
        metadata(dir)
            .unwrap()
            .entries
            .get(EPOCHS_FILE_NAME)
            .cloned()
            .unwrap_or_default()
    }

    /// A crash at the other point: an identity's first epoch written, the process gone before its
    /// note. The entry is there and read as it is, never as lost; the next change notes it, and
    /// from then on its loss is told apart. In a folder that never counted an epoch, and beside
    /// another identity's.
    #[test]
    fn a_crash_after_an_identitys_first_entry_before_its_note_reads_the_entry() {
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        {
            let _crash = Blocked::write_of(dir.path(), METADATA_FILE_NAME);
            assert!(pending.exclusive().unwrap().establish_epoch("QmA").is_err());
        }
        assert!(dir.path().join(EPOCHS_FILE_NAME).exists());
        assert!(noted_epochs(dir.path()).is_empty());
        // The next start.
        let pending = PendingIncepts::file(dir.path());
        let read = pending.exclusive().unwrap().epoch("QmA");
        assert!(matches!(read, Ok(e) if e != 0), "{read:?}");
        let read = read.unwrap();
        assert_eq!(
            pending.exclusive().unwrap().establish_epoch("QmA").unwrap(),
            read
        );
        assert_eq!(
            pending.exclusive().unwrap().bump_epoch("QmA").unwrap(),
            read + 1
        );
        assert_eq!(noted_epochs(dir.path()), ["QmA"]);

        // A second identity, beside the first.
        {
            let _crash = Blocked::write_of(dir.path(), METADATA_FILE_NAME);
            assert!(pending.exclusive().unwrap().establish_epoch("QmB").is_err());
        }
        let pending = PendingIncepts::file(dir.path());
        let folder = pending.exclusive().unwrap();
        assert_eq!(folder.epoch("QmA").unwrap(), read + 1);
        assert!(matches!(folder.epoch("QmB"), Ok(e) if e != 0));
        drop(folder);
        // Noted, a loss of the file is a loss for both.
        pending.exclusive().unwrap().bump_epoch("QmB").unwrap();
        assert_eq!(noted_epochs(dir.path()), ["QmA", "QmB"]);
        std::fs::remove_file(dir.path().join(EPOCHS_FILE_NAME)).unwrap();
        let folder = pending.exclusive().unwrap();
        assert!(folder.epoch("QmA").as_ref().is_err_and(is_lost_epoch));
        assert!(folder.epoch("QmB").as_ref().is_err_and(is_lost_epoch));
    }

    /// A first stage stopped between the epoch and its note, then tried again: the retry notes
    /// the epoch it found, so a file lost before the promote reads as lost, never as no epoch.
    #[test]
    fn a_retried_stage_notes_the_epoch_a_stop_left_unnoted() {
        use ad4m_identity_client::Vault as _;
        let dir = tempfile::tempdir().unwrap();
        let vault = crate::vault::DesktopVault::new(
            Box::new(crate::store::MemoryStore::as_kind(
                crate::store::StoreKind::Keychain,
            )),
            PendingIncepts::file(dir.path()),
        );
        let flow = vault.unlocking(None);
        let stage = || {
            flow.stage_master(
                "QmA",
                1,
                ad4m_identity_client::Secret::new([5u8; 32]),
                &ad4m_identity_client::StageToken([1; 16]),
            )
        };
        {
            let _crash = Blocked::write_of(dir.path(), METADATA_FILE_NAME);
            assert!(stage().is_err());
        }
        stage().unwrap();
        assert_eq!(noted_epochs(dir.path()), ["QmA"]);
        std::fs::remove_file(dir.path().join(EPOCHS_FILE_NAME)).unwrap();
        let promoted = flow.promote_master("QmA", 1);
        assert!(promoted.as_ref().is_err_and(is_lost_epoch), "{promoted:?}");
    }

    /// A change of an entry that is there, stopped before it is written, leaves the entry it
    /// had: the next change counts on from it.
    #[test]
    fn a_bump_stopped_before_its_write_leaves_the_entry_it_had() {
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        let first = pending.exclusive().unwrap().establish_epoch("QmA").unwrap();
        {
            let _crash = Blocked::write_of(dir.path(), EPOCHS_FILE_NAME);
            assert!(pending.exclusive().unwrap().bump_epoch("QmA").is_err());
        }
        assert_eq!(pending.exclusive().unwrap().epoch("QmA").unwrap(), first);
        assert_eq!(
            pending.exclusive().unwrap().bump_epoch("QmA").unwrap(),
            first + 1
        );
    }

    /// A reset is the way back from a lost marks file, so it does not fail on the read that lost
    /// it. It writes the file again with its reset; another identity's mark that went with the file
    /// is still lost, not a first opening.
    #[test]
    fn a_reset_repairs_a_lost_marks_file_for_its_identity_only() {
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        pending.mark_record_seen("QmA", &marks(20, 1, 1)).unwrap();
        pending.mark_record_seen("QmB", &marks(7, 1, 1)).unwrap();
        std::fs::remove_file(dir.path().join(SEEN_FILE_NAME)).unwrap();
        assert!(pending.record_seen("QmA").is_err());

        pending.record_seen_reset("QmA").unwrap();
        assert!(dir.path().join(SEEN_FILE_NAME).exists());
        assert_eq!(pending.record_seen("QmA").unwrap(), Seen::default());
        let other = pending.record_seen("QmB");
        assert!(other.is_err(), "a lost mark taken as a first: {other:?}");
        pending.record_seen_reset("QmB").unwrap();
        assert_eq!(pending.record_seen("QmB").unwrap(), Seen::default());
        // An identity never marked has nothing to lose.
        assert_eq!(pending.record_seen("QmC").unwrap(), Seen::default());

        // One entry gone from a file that is there: the same.
        std::fs::write(
            dir.path().join(SEEN_FILE_NAME),
            serde_json::to_vec(&[RecordMark {
                scid: "QmA".into(),
                seen: Some(marks(10, 1, 1)),
            }])
            .unwrap(),
        )
        .unwrap();
        assert!(pending.record_seen("QmB").is_err());
        pending.record_seen_reset("QmB").unwrap();
        assert_eq!(pending.record_seen("QmB").unwrap(), Seen::default());
    }

    #[test]
    fn a_record_mark_of_another_layout_is_an_error_not_a_reset() {
        let dir = tempfile::tempdir().unwrap();
        let pending = PendingIncepts::file(dir.path());
        pending.mark_record_seen("QmA", &marks(20, 1, 1)).unwrap();
        // An older layout: the version beside the SCID, no `seen` member.
        std::fs::write(
            dir.path().join(SEEN_FILE_NAME),
            br#"[{"scid":"QmA","version":20}]"#,
        )
        .unwrap();
        let read = pending.record_seen("QmA");
        assert!(read.is_err(), "an old mark read as a reset: {read:?}");
        assert!(pending.mark_record_seen("QmA", &marks(3, 1, 1)).is_err());

        // A real reset is written as `null`, and reads as one.
        std::fs::write(
            dir.path().join(SEEN_FILE_NAME),
            br#"[{"scid":"QmA","seen":null}]"#,
        )
        .unwrap();
        assert_eq!(pending.record_seen("QmA").unwrap(), Seen::default());
    }

    #[test]
    fn the_head_mark_rises_only_and_a_lost_one_is_an_error() {
        let dir = tempfile::tempdir().unwrap();
        let head = |event: &Event, seq| Head {
            seq,
            hash: event_hash(event).unwrap(),
        };
        let (a, b) = (incept(1), incept(2));
        let pending = PendingIncepts::file(dir.path());
        assert_eq!(pending.head_used("QmA").unwrap(), None);
        // Of a log that holds whatever is marked, and of one that does not.
        let (held, forked) = (|_: &Head| true, |_: &Head| false);
        pending.mark_head_used("QmA", &head(&a, 3), &held).unwrap();
        drop(pending);

        let reopened = PendingIncepts::file(dir.path());
        // At or below its seq, whatever the hash, the mark stays.
        assert!(!reopened.mark_head_used("QmA", &head(&b, 3), &held).unwrap());
        assert!(reopened
            .mark_head_used("QmA", &head(&b, 1), &forked)
            .unwrap());
        assert_eq!(reopened.head_used("QmA").unwrap(), Some(head(&a, 3)));
        reopened.mark_head_used("QmA", &head(&b, 4), &held).unwrap();
        assert_eq!(reopened.head_used("QmA").unwrap(), Some(head(&b, 4)));
        assert_eq!(reopened.head_used("QmB").unwrap(), None);

        std::fs::remove_file(dir.path().join(HEAD_USED_FILE_NAME)).unwrap();
        assert!(reopened.head_used("QmA").is_err());
        assert!(reopened.mark_head_used("QmA", &head(&a, 1), &held).is_err());

        let memory = PendingIncepts::memory();
        memory.mark_head_used("QmA", &head(&a, 2), &held).unwrap();
        memory.mark_head_used("QmA", &head(&b, 1), &held).unwrap();
        assert_eq!(memory.head_used("QmA").unwrap(), Some(head(&a, 2)));
    }

    /// Every row of the compare-and-set, each call on what `open` answers: a reopened store for
    /// the file, so what a row reads is what an earlier one left on disk.
    fn head_mark_compare_and_set<P: std::ops::Deref<Target = PendingIncepts>>(
        open: impl Fn() -> P,
    ) {
        let (a, b) = (incept(1), incept(2));
        let head = |event: &Event, seq| Head {
            seq,
            hash: event_hash(event).unwrap(),
        };
        // The mark of a log that holds `held` and nothing else.
        let mark = |at: &Head, held: &[Head]| {
            open()
                .mark_head_used("QmA", at, &|m| held.contains(m))
                .unwrap()
        };
        let marked = || open().head_used("QmA").unwrap();

        // None yet: stored.
        assert!(mark(&head(&a, 2), &[]));
        assert_eq!(marked(), Some(head(&a, 2)));
        // The same seq and hash: nothing to do.
        assert!(mark(&head(&a, 2), &[]));
        assert_eq!(marked(), Some(head(&a, 2)));
        // The same seq, another hash: refused, and the mark stays.
        assert!(!mark(&head(&b, 2), &[head(&a, 2)]));
        assert_eq!(marked(), Some(head(&a, 2)));
        // A lower seq than the mark, whatever its hash and log: nothing to do.
        assert!(mark(&head(&b, 1), &[]));
        assert!(mark(&head(&a, 1), &[]));
        assert_eq!(marked(), Some(head(&a, 2)));
        // A higher seq on another branch, its log without the mark: refused, and the mark stays.
        assert!(!mark(&head(&b, 4), &[head(&b, 2), head(&b, 3)]));
        assert_eq!(marked(), Some(head(&a, 2)));
        // A higher seq whose log holds the mark: stored, and compared against from then on.
        assert!(mark(&head(&b, 3), &[head(&a, 2)]));
        assert_eq!(marked(), Some(head(&b, 3)));
        assert!(!mark(&head(&a, 3), &[]));
        assert_eq!(marked(), Some(head(&b, 3)));
    }

    #[test]
    fn marking_a_head_is_a_compare_and_set_in_the_file_and_memory_stores() {
        let dir = tempfile::tempdir().unwrap();
        head_mark_compare_and_set(|| Box::new(PendingIncepts::file(dir.path())));
        let memory = PendingIncepts::memory();
        head_mark_compare_and_set(|| &memory);
    }

    #[test]
    fn a_kept_publish_survives_reopening_and_only_its_own_place_ends_it() {
        let dir = tempfile::tempdir().unwrap();
        let (a, b) = (incept(1), incept(2));
        let place = |event: &Event| Head {
            seq: event.seq,
            hash: event_hash(event).unwrap(),
        };
        let pending = PendingIncepts::file(dir.path());
        assert!(pending.keep_publish(&a, None).unwrap());
        assert!(pending.keep_publish(&b, None).unwrap());
        drop(pending);

        let reopened = PendingIncepts::file(dir.path());
        assert_eq!(reopened.pending_publish(&a.scid).unwrap(), Some(a.clone()));
        // A late answer for another event at this identity leaves the kept one.
        reopened.publish_done(&a.scid, &place(&b)).unwrap();
        assert_eq!(reopened.pending_publish(&a.scid).unwrap(), Some(a.clone()));
        reopened.publish_done(&a.scid, &place(&a)).unwrap();
        reopened.publish_done(&a.scid, &place(&a)).unwrap();
        assert_eq!(reopened.pending_publish(&a.scid).unwrap(), None);
        assert_eq!(reopened.pending_publish(&b.scid).unwrap(), Some(b.clone()));
        // Apart from the pending incepts.
        assert!(reopened.list().unwrap().is_empty());
    }

    #[test]
    fn the_exclusive_lock_holds_another_handle_off_until_it_drops() {
        // Two values on one folder, as two processes' services are.
        let dir = tempfile::tempdir().unwrap();
        let held = PendingIncepts::file(dir.path());
        let other = PendingIncepts::file(dir.path());
        let guard = held.exclusive().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::scope(|scope| {
            scope.spawn(|| {
                other
                    .keep_push(&PendingPush {
                        scid: "QmA".into(),
                        key_id: "d2".into(),
                    })
                    .unwrap();
                tx.send(()).unwrap();
            });
            assert!(rx
                .recv_timeout(std::time::Duration::from_millis(200))
                .is_err());
            drop(guard);
            rx.recv_timeout(std::time::Duration::from_secs(10)).unwrap();
        });
        assert_eq!(held.pushes().unwrap().len(), 1);
    }

    use ad4m_identity_client::{CustodyNote, NoteToken};

    /// A release over an intent over `deepest`: three layers, so a note that differs from
    /// another only two layers down can be made.
    fn stacked(deepest: CustodyNote) -> CustodyNote {
        CustodyNote::Released {
            epoch: 9,
            token: NoteToken([3; 16]),
            restores: Some(Box::new(CustodyNote::MarkOwed {
                index: 1,
                epoch: 8,
                token: NoteToken([2; 16]),
                acquired: false,
                recovery: None,
                restores: Some(Box::new(deepest)),
            })),
        }
    }

    fn receipt(acquired: bool) -> CustodyNote {
        CustodyNote::MarkOwed {
            index: 0,
            epoch: 1,
            token: NoteToken([1; 16]),
            acquired,
            recovery: None,
            restores: None,
        }
    }

    /// A note is kept per identity and per device key, whole: every layer comes back after the
    /// folder is opened again, and another device's or identity's note is its own.
    #[test]
    fn a_custody_note_survives_reopening_whole_and_per_device() {
        let dir = tempfile::tempdir().unwrap();
        let note = stacked(receipt(true));
        let folder = PendingIncepts::file(dir.path());
        assert_eq!(folder.custody_note("QmA", "d1").unwrap(), None);
        assert!(folder
            .swap_custody_note("QmA", "d1", None, Some(&note))
            .unwrap());
        drop(folder);

        let folder = PendingIncepts::file(dir.path());
        assert_eq!(
            folder.custody_note("QmA", "d1").unwrap(),
            Some(note.clone())
        );
        assert_eq!(folder.custody_note("QmA", "d2").unwrap(), None);
        assert_eq!(folder.custody_note("QmB", "d1").unwrap(), None);
        // Cleared only from what is there; then none, and the file stays (its loss is a loss).
        assert!(folder
            .swap_custody_note("QmA", "d1", Some(&note), None)
            .unwrap());
        assert_eq!(folder.custody_note("QmA", "d1").unwrap(), None);
        assert!(dir.path().join(NOTES_FILE_NAME).exists());
    }

    /// The compare is on the whole note: an expected note equal to the kept one at the top, and
    /// different only in the deepest layer's receipt, is stale and changes nothing.
    #[test]
    fn a_swap_from_a_note_that_differs_only_in_a_nested_layer_is_refused() {
        for folder in [
            PendingIncepts::memory(),
            PendingIncepts::file(tempfile::tempdir().unwrap().keep()),
        ] {
            let kept = stacked(receipt(true));
            let stale = stacked(receipt(false));
            assert_eq!(kept.token(), stale.token(), "the same top layer");
            assert!(folder
                .swap_custody_note("QmA", "d1", None, Some(&kept))
                .unwrap());
            assert!(!folder
                .swap_custody_note("QmA", "d1", Some(&stale), None)
                .unwrap());
            assert!(!folder
                .swap_custody_note("QmA", "d1", None, Some(&stale))
                .unwrap());
            assert_eq!(
                folder.custody_note("QmA", "d1").unwrap(),
                Some(kept.clone())
            );
            assert!(folder
                .swap_custody_note("QmA", "d1", Some(&kept), Some(&receipt(true)))
                .unwrap());
            assert_eq!(
                folder.custody_note("QmA", "d1").unwrap(),
                Some(receipt(true))
            );
        }
    }

    /// Two handles on one folder (two apps) swapping at once: each swap is one step under the
    /// folder's lock, so of every pair that read the same note one wins, and none is lost.
    #[test]
    fn swaps_from_two_handles_on_one_folder_never_lose_one() {
        let dir = tempfile::tempdir().unwrap();
        let counter = |n: u64| CustodyNote::Released {
            epoch: n,
            token: NoteToken([0; 16]),
            restores: None,
        };
        PendingIncepts::file(dir.path())
            .swap_custody_note("QmA", "d1", None, Some(&counter(0)))
            .unwrap();
        let threads: Vec<_> = (0..2)
            .map(|_| {
                let dir = dir.path().to_path_buf();
                std::thread::spawn(move || {
                    let folder = PendingIncepts::file(dir);
                    let mut won = 0;
                    while won < 20 {
                        let Some(CustodyNote::Released { epoch, .. }) =
                            folder.custody_note("QmA", "d1").unwrap()
                        else {
                            panic!("the counter's note is gone");
                        };
                        if folder
                            .swap_custody_note(
                                "QmA",
                                "d1",
                                Some(&counter(epoch)),
                                Some(&counter(epoch + 1)),
                            )
                            .unwrap()
                        {
                            won += 1;
                        }
                    }
                })
            })
            .collect();
        for t in threads {
            t.join().unwrap();
        }
        assert_eq!(
            PendingIncepts::file(dir.path())
                .custody_note("QmA", "d1")
                .unwrap(),
            Some(counter(40))
        );
    }

    /// The notes' file, once written, must not go missing: gone, it is an error, never "no
    /// note" (a release taken back, a receipt forgotten).
    #[test]
    fn a_lost_notes_file_is_an_error_not_no_note() {
        let dir = tempfile::tempdir().unwrap();
        let folder = PendingIncepts::file(dir.path());
        folder
            .swap_custody_note("QmA", "d1", None, Some(&receipt(true)))
            .unwrap();
        std::fs::remove_file(dir.path().join(NOTES_FILE_NAME)).unwrap();
        assert!(folder.custody_note("QmA", "d1").is_err());
        assert!(folder
            .swap_custody_note("QmA", "d1", None, Some(&receipt(true)))
            .is_err());
    }

    /// The note of the vault itself (`VAULT_NOTE`, key id `"vault"`) is kept like a device
    /// key's: its whole stack comes back after reopening, a swap from a stale note is refused,
    /// and it is its own beside a device key's note of the same identity.
    #[test]
    fn the_vault_note_round_trips_whole_with_its_compare_and_swap() {
        use ad4m_identity_client::VAULT_NOTE;
        assert_eq!(VAULT_NOTE, "vault");
        let dir = tempfile::tempdir().unwrap();
        let kept = stacked(receipt(true));
        let stale = stacked(receipt(false));
        let folder = PendingIncepts::file(dir.path());
        assert_eq!(folder.custody_note("QmA", VAULT_NOTE).unwrap(), None);
        assert!(folder
            .swap_custody_note("QmA", VAULT_NOTE, None, Some(&kept))
            .unwrap());
        assert!(folder
            .swap_custody_note("QmA", "d1", None, Some(&receipt(false)))
            .unwrap());
        drop(folder);

        let folder = PendingIncepts::file(dir.path());
        assert_eq!(
            folder.custody_note("QmA", VAULT_NOTE).unwrap(),
            Some(kept.clone())
        );
        assert_eq!(
            folder.custody_note("QmA", "d1").unwrap(),
            Some(receipt(false))
        );
        assert!(!folder
            .swap_custody_note("QmA", VAULT_NOTE, Some(&stale), None)
            .unwrap());
        assert!(!folder
            .swap_custody_note("QmA", VAULT_NOTE, None, Some(&stale))
            .unwrap());
        assert_eq!(
            folder.custody_note("QmA", VAULT_NOTE).unwrap(),
            Some(kept.clone())
        );
        assert!(folder
            .swap_custody_note("QmA", VAULT_NOTE, Some(&kept), None)
            .unwrap());
        assert_eq!(folder.custody_note("QmA", VAULT_NOTE).unwrap(), None);
        assert_eq!(
            folder.custody_note("QmA", "d1").unwrap(),
            Some(receipt(false))
        );
    }

    /// The nested note is kept as the client's serde JSON, unchanged: what lands in the file is
    /// exactly `serde_json::to_value` of the note, and reads back as the same note.
    #[test]
    fn a_nested_note_is_kept_as_the_clients_json_and_reads_back_equal() {
        let dir = tempfile::tempdir().unwrap();
        let note = stacked(stacked(receipt(true)));
        let folder = PendingIncepts::file(dir.path());
        assert!(folder
            .swap_custody_note("QmA", "d1", None, Some(&note))
            .unwrap());
        let file: serde_json::Value =
            serde_json::from_slice(&std::fs::read(dir.path().join(NOTES_FILE_NAME)).unwrap())
                .unwrap();
        assert_eq!(
            file["notes"][0]["note"],
            serde_json::to_value(&note).unwrap()
        );
        assert_eq!(folder.custody_note("QmA", "d1").unwrap(), Some(note));
    }

    /// A note nested past serde_json's recursion limit (128) is written by it and cannot be read
    /// back: it is refused before the file is replaced, so the file, and every other note in it,
    /// stays readable. The memory folder refuses it the same way.
    #[test]
    fn a_note_nested_past_what_can_be_read_back_is_refused_and_the_file_stays_readable() {
        let mut deep = receipt(true);
        for _ in 0..70 {
            deep = stacked(deep);
        }
        let kept = stacked(receipt(true));
        let dir = tempfile::tempdir().unwrap();
        for folder in [PendingIncepts::file(dir.path()), PendingIncepts::memory()] {
            assert!(folder
                .swap_custody_note("QmB", "d1", None, Some(&kept))
                .unwrap());
            assert!(folder
                .swap_custody_note("QmA", "d1", None, Some(&deep))
                .is_err());
            assert_eq!(folder.custody_note("QmA", "d1").unwrap(), None);
            assert_eq!(
                folder.custody_note("QmB", "d1").unwrap(),
                Some(kept.clone())
            );
        }
        // Opened again, the file reads as it was before the refused write.
        let folder = PendingIncepts::file(dir.path());
        assert_eq!(folder.custody_note("QmB", "d1").unwrap(), Some(kept));
        assert_eq!(folder.custody_note("QmA", "d1").unwrap(), None);
    }

    #[test]
    fn a_refused_mark_is_only_for_the_kept_events_place_and_survives_reopening() {
        let dir = tempfile::tempdir().unwrap();
        let (a, b) = (incept(1), incept(2));
        let place = |event: &Event| Head {
            seq: event.seq,
            hash: event_hash(event).unwrap(),
        };
        let later = Head {
            seq: a.seq + 1,
            ..place(&a)
        };
        for pending in [PendingIncepts::file(dir.path()), PendingIncepts::memory()] {
            // None kept: no error, and nothing is made.
            pending.mark_publish_refused(&a.scid, &place(&a)).unwrap();
            assert!(!pending.publish_refused(&a.scid, &place(&a)).unwrap());
            assert_eq!(pending.pending_publish(&a.scid).unwrap(), None);

            assert!(pending.keep_publish(&a, None).unwrap());
            assert!(pending.keep_publish(&b, None).unwrap());
            assert!(!pending.publish_refused(&a.scid, &place(&a)).unwrap());
            // Another hash, another seq, another identity: not the kept event's place.
            pending.mark_publish_refused(&a.scid, &place(&b)).unwrap();
            pending.mark_publish_refused(&a.scid, &later).unwrap();
            pending.mark_publish_refused(&b.scid, &place(&a)).unwrap();
            assert!(!pending.publish_refused(&a.scid, &place(&a)).unwrap());
            assert!(!pending.publish_refused(&b.scid, &place(&b)).unwrap());

            pending.mark_publish_refused(&a.scid, &place(&a)).unwrap();
            assert!(pending.publish_refused(&a.scid, &place(&a)).unwrap());
            assert!(!pending.publish_refused(&a.scid, &place(&b)).unwrap());
            assert!(!pending.publish_refused(&a.scid, &later).unwrap());
            assert!(!pending.publish_refused(&b.scid, &place(&b)).unwrap());
            // A later mark for another place leaves the one made.
            pending.mark_publish_refused(&a.scid, &place(&b)).unwrap();
            assert!(pending.publish_refused(&a.scid, &place(&a)).unwrap());
            // The refused event stays kept.
            assert_eq!(pending.pending_publish(&a.scid).unwrap(), Some(a.clone()));
        }

        let reopened = PendingIncepts::file(dir.path());
        assert!(reopened.publish_refused(&a.scid, &place(&a)).unwrap());
        assert!(!reopened.publish_refused(&b.scid, &place(&b)).unwrap());
        assert_eq!(reopened.pending_publish(&a.scid).unwrap(), Some(a.clone()));

        // Keeping the same event again is a new keep: not refused.
        assert!(reopened.keep_publish(&a, None).unwrap());
        assert!(!reopened.publish_refused(&a.scid, &place(&a)).unwrap());

        reopened.mark_publish_refused(&a.scid, &place(&a)).unwrap();
        reopened.publish_done(&a.scid, &place(&a)).unwrap();
        assert!(!reopened.publish_refused(&a.scid, &place(&a)).unwrap());
        assert_eq!(reopened.pending_publish(&a.scid).unwrap(), None);
        assert_eq!(reopened.pending_publish(&b.scid).unwrap(), Some(b.clone()));
    }

    #[test]
    fn a_kept_publish_written_without_the_mark_reads_as_not_refused() {
        let dir = tempfile::tempdir().unwrap();
        let a = incept(1);
        let place = Head {
            seq: a.seq,
            hash: event_hash(&a).unwrap(),
        };
        // The file as it was written before the mark: the events alone, in their wire form.
        let file = dir.path().join(PUBLISHES_FILE_NAME);
        let bare = serde_json::to_vec(std::slice::from_ref(&a)).unwrap();
        std::fs::write(&file, &bare).unwrap();

        let pending = PendingIncepts::file(dir.path());
        assert_eq!(pending.pending_publish(&a.scid).unwrap(), Some(a.clone()));
        assert!(!pending.publish_refused(&a.scid, &place).unwrap());
        // An unrefused keep writes that same form.
        assert!(pending.keep_publish(&a, None).unwrap());
        assert_eq!(std::fs::read(&file).unwrap(), bare);
    }

    /// An event of one identity at `seq`, its content set by `entropy`.
    fn signed(entropy: u8, seq: u64) -> Event {
        Event {
            scid: "QmA".into(),
            seq,
            ..incept(entropy)
        }
    }

    fn place_of(event: &Event) -> Head {
        Head {
            seq: event.seq,
            hash: event_hash(event).unwrap(),
        }
    }

    /// The file store and the memory store, each in a state of its own, under `test`.
    fn each_store(test: impl Fn(PendingIncepts)) {
        let dir = tempfile::tempdir().unwrap();
        test(PendingIncepts::file(dir.path()));
        test(PendingIncepts::memory());
    }

    #[test]
    fn a_head_mark_at_or_past_the_seq_with_another_event_keeps_nothing() {
        for marked_seq in [2, 3] {
            each_store(|pending| {
                let first = signed(1, marked_seq);
                pending
                    .mark_head_used("QmA", &place_of(&first), &|_| true)
                    .unwrap();
                assert!(!pending.keep_publish(&signed(2, 2), None).unwrap());
                assert_eq!(pending.pending_publish("QmA").unwrap(), None);
                // Naming the marked event as replaced does not get past the mark.
                let place = place_of(&first);
                assert!(!pending.keep_publish(&signed(2, 2), Some(&place)).unwrap());
                assert_eq!(pending.pending_publish("QmA").unwrap(), None);
                // The next seq is past the mark.
                let next = signed(2, marked_seq + 1);
                assert!(pending.keep_publish(&next, None).unwrap());
                assert_eq!(pending.pending_publish("QmA").unwrap(), Some(next));
            });
        }
        // The marked event itself is taken.
        each_store(|pending| {
            let marked = signed(1, 2);
            pending
                .mark_head_used("QmA", &place_of(&marked), &|_| true)
                .unwrap();
            assert!(pending.keep_publish(&marked, None).unwrap());
            assert_eq!(pending.pending_publish("QmA").unwrap(), Some(marked));
        });
    }

    #[test]
    fn another_kept_event_at_or_past_the_seq_is_replaced_only_when_named() {
        for held_seq in [2, 3] {
            each_store(|pending| {
                let (held, other) = (signed(1, held_seq), signed(2, 2));
                assert!(pending.keep_publish(&held, None).unwrap());
                pending
                    .mark_publish_refused("QmA", &place_of(&held))
                    .unwrap();
                // Not named, or another place named: nothing is kept, the slot stays as it was.
                assert!(!pending.keep_publish(&other, None).unwrap());
                let elsewhere = place_of(&other);
                assert!(!pending.keep_publish(&other, Some(&elsewhere)).unwrap());
                assert_eq!(pending.pending_publish("QmA").unwrap(), Some(held.clone()));
                assert!(pending.publish_refused("QmA", &place_of(&held)).unwrap());
                // Named: replaced.
                let place = place_of(&held);
                assert!(pending.keep_publish(&other, Some(&place)).unwrap());
                assert_eq!(pending.pending_publish("QmA").unwrap(), Some(other));
            });
        }
        // An event under the new one's seq needs no naming.
        each_store(|pending| {
            assert!(pending.keep_publish(&signed(1, 1), None).unwrap());
            assert!(pending.keep_publish(&signed(2, 2), None).unwrap());
            assert_eq!(pending.pending_publish("QmA").unwrap(), Some(signed(2, 2)));
        });
    }

    #[test]
    fn the_kept_event_is_taken_again_and_no_longer_refused() {
        each_store(|pending| {
            let event = signed(1, 2);
            let place = place_of(&event);
            assert!(pending.keep_publish(&event, None).unwrap());
            pending.mark_publish_refused("QmA", &place).unwrap();
            assert!(pending.keep_publish(&event, None).unwrap());
            assert!(!pending.publish_refused("QmA", &place).unwrap());
            assert_eq!(pending.pending_publish("QmA").unwrap(), Some(event));
        });
    }

    #[test]
    fn the_compare_and_set_holds_after_reopening() {
        let dir = tempfile::tempdir().unwrap();
        let open = || PendingIncepts::file(dir.path());
        let (held, other) = (signed(1, 2), signed(2, 2));
        assert!(open().keep_publish(&held, None).unwrap());
        open()
            .mark_publish_refused("QmA", &place_of(&held))
            .unwrap();
        assert!(!open().keep_publish(&other, None).unwrap());
        assert_eq!(open().pending_publish("QmA").unwrap(), Some(held.clone()));
        assert!(open().keep_publish(&held, None).unwrap());
        assert!(!open().publish_refused("QmA", &place_of(&held)).unwrap());
        assert!(open().keep_publish(&other, Some(&place_of(&held))).unwrap());
        // The other flow's event landed: the mark alone refuses, with the slot empty.
        open().publish_done("QmA", &place_of(&other)).unwrap();
        open()
            .mark_head_used("QmA", &place_of(&other), &|_| true)
            .unwrap();
        assert!(!open().keep_publish(&held, None).unwrap());
        assert_eq!(open().pending_publish("QmA").unwrap(), None);
        // A lost marks file is an error, and nothing is kept over it.
        std::fs::remove_file(dir.path().join(HEAD_USED_FILE_NAME)).unwrap();
        assert!(open().keep_publish(&signed(1, 3), None).is_err());
        assert_eq!(open().pending_publish("QmA").unwrap(), None);
    }

    #[test]
    fn of_flows_signing_at_one_seq_at_once_one_keeps() {
        // Each its own `PendingIncepts`, as two apps' custody services are.
        let dir = tempfile::tempdir().unwrap();
        let events: Vec<Event> = (10..18).map(|entropy| signed(entropy, 2)).collect();
        let took: usize = std::thread::scope(|scope| {
            let flows: Vec<_> = events
                .iter()
                .map(|event| {
                    let dir = dir.path();
                    scope
                        .spawn(move || PendingIncepts::file(dir).keep_publish(event, None).unwrap())
                })
                .collect();
            flows
                .into_iter()
                .map(|flow| usize::from(flow.join().unwrap()))
                .sum()
        });
        assert_eq!(took, 1);
    }
}
