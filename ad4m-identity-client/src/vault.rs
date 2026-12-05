//! The vault holds master keys; [`MasterSigner`] signs with one without giving its bytes out
//! Every use of a master key opens the vault once for a whole flow
//! ([`Vault::unlock`]: one prompt per change to the identity) and the flow's [`Unlocked`]
//! guard expires after [`MasterUse::ttl_s`] and wipes the key when it drops.
//!
//! Implementations: `DesktopVault` (the desktop shell), `PhoneVault` and `WebVault` (neither
//! written yet), and [`MemoryVault`] for tests (feature `test-vault`, never in a release build).

use ad4m_hash_chain::Head;
use ad4m_identity_core::build::Signer;
use ad4m_identity_core::inbox::{seal, sign_payload, InboxAddress, InboxBody, InboxError};
use ad4m_identity_core::link::SignedBy;
use ad4m_identity_core::record::Seen;
use ad4m_identity_core::{Event, KeyId, Multikey};
use serde::{Deserialize, Serialize};
use zeroize::Zeroizing;

use crate::secret::Secret;
use crate::{Random, RandomRng};

/// How long one unlock serves a revocation or a push of the master key: five minutes, then the
/// surface asks again.
pub const UNLOCK_TTL_S: u64 = 300;

/// Why the surface asks for the unlock; shown in the OS prompt where the OS allows it. The
/// flows unlock for a link, a revocation, an unlink and sending the master key to a device that
/// keeps it (`create` stores master #0 without an unlock).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MasterUse {
    Link,
    Revoke,
    Unlink,
    SendMaster,
}

impl MasterUse {
    /// How long an unlock for this use lasts. A link signs its `add` up to the end of the
    /// store's confirm grace: the offer lives [`OFFER_TTL_S`](ad4m_identity_core::link::OFFER_TTL_S)
    /// from the unlock and the store takes the `add` [`CONFIRM_GRACE_S`](ad4m_identity_core::link::CONFIRM_GRACE_S)
    /// longer. A revocation, an unlink and a push of the master key (one seal, one inbox put,
    /// the record) last [`UNLOCK_TTL_S`].
    pub fn ttl_s(self) -> u64 {
        match self {
            MasterUse::Link => {
                ad4m_identity_core::link::OFFER_TTL_S + ad4m_identity_core::link::CONFIRM_GRACE_S
            }
            MasterUse::Revoke | MasterUse::Unlink | MasterUse::SendMaster => UNLOCK_TTL_S,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum VaultError {
    #[error("the unlock was cancelled")]
    Cancelled,
    #[error("the device has no screen lock")]
    NoScreenLock,
    #[error("the vault is unavailable: {0}")]
    Unavailable(String),
    #[error("no master key for this identity")]
    NotFound,
    #[error("the unlock expired")]
    Expired,
    #[error("the vault's item was tampered with")]
    Tampered,
}

/// Signs with a master key; never gives its bytes out.
pub trait MasterSigner: Signer {
    /// The master key's index *n*.
    fn index(&self) -> u32;
    /// This master key as `InboxBody::Master { did, index, secret }` in a payload to the device
    /// key `to`, signed by this key at `by`, sealed to the device's `enc` key `to_enc` for
    /// `address`. The secret leaves only sealed. The copies this crate and the core make on the
    /// way are wiped, whether the seal succeeds or fails: the encoded secret in the body, the
    /// JSON values built to sign and seal the payload, the signed bytes and the payload's text
    /// before the seal (both written once at their length, so no shorter copy is left behind
    /// as they grow). What the libraries underneath keep is not
    /// covered: the hash state of the Ed25519 signature over the payload, the cipher's working
    /// buffers, and copies on the stack.
    #[allow(clippy::too_many_arguments)]
    fn seal_self(
        &self,
        did: &str,
        to: &str,
        to_enc: &str,
        address: &InboxAddress,
        by: SignedBy,
        sent_at: u64,
        random: &dyn Random,
    ) -> Result<String, InboxError>;
}

/// One unlocked master key for one flow. Expires [`MasterUse::ttl_s`] after the unlock; the key
/// is wiped when the guard drops.
pub struct Unlocked {
    signer: Box<dyn MasterSigner + Send + Sync>,
    expires_at: u64,
}

impl Unlocked {
    /// The unlock of `signer` at `now` for `why`; it lasts `why`'s [`MasterUse::ttl_s`].
    pub fn new(signer: Box<dyn MasterSigner + Send + Sync>, why: MasterUse, now: u64) -> Self {
        Unlocked {
            signer,
            expires_at: now.saturating_add(why.ttl_s()),
        }
    }

    /// The signer, while the unlock lasts at `now`.
    pub fn signer(&self, now: u64) -> Result<&dyn MasterSigner, VaultError> {
        if now >= self.expires_at {
            return Err(VaultError::Expired);
        }
        Ok(self.signer.as_ref())
    }
}

/// The custody of master keys on one surface.
///
/// `create` keeps master #0 and the co-signed incept here *before* it publishes the incept
/// ([`Vault::store_pending_incept`]), and forgets the incept once the publish is confirmed
/// ([`Vault::incept_published`]): a publish whose answer is lost is finished later from the
/// vault (`flows::create::resume`), with the same master key and the same identity.
pub trait Vault: Send + Sync {
    /// Stores master `index` for `scid`, replacing an older index.
    fn store_master(
        &self,
        scid: &str,
        index: u32,
        secret: Secret<[u8; 32]>,
    ) -> Result<(), VaultError>;
    /// One unlock (one prompt where the OS needs it) for a flow that uses the master key `why`.
    /// `now` starts the unlock's [`MasterUse::ttl_s`] (pass `why` to [`Unlocked::new`]).
    fn unlock(&self, scid: &str, why: MasterUse, now: u64) -> Result<Unlocked, VaultError>;
    /// Keeps the co-signed incept of a new identity (`incept.scid`), whose master #0 the vault
    /// holds, until [`Vault::incept_published`]; replaces a kept incept of the same identity.
    /// The incept holds public keys and proofs only, no secret.
    fn store_pending_incept(&self, incept: &Event) -> Result<(), VaultError>;
    /// The incepts kept and not yet confirmed published.
    fn pending_incepts(&self) -> Result<Vec<Event>, VaultError>;
    /// The store holds `scid`'s incept: the vault forgets it (no error when it holds none).
    fn incept_published(&self, scid: &str) -> Result<(), VaultError>;
    /// Keeps `push` on the retry list before the master key is put into the device's inbox
    /// (`flows::master`); keeping one already listed is no change.
    fn keep_push(&self, push: &PendingPush) -> Result<(), VaultError>;
    /// The pushes kept and not yet confirmed sent.
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, VaultError>;
    /// The push is done (the store took it) or no longer wanted: the vault forgets it (no error
    /// when it holds none).
    fn push_done(&self, push: &PendingPush) -> Result<(), VaultError>;
    /// The marks of `scid`'s private record ([`Seen`]): what this client has accepted of it,
    /// the default before the first. A store can serve back an older record with a receipt
    /// that still verifies, so the reader refuses one older than these (`crate::record`).
    fn record_seen(&self, scid: &str) -> Result<Seen, VaultError>;
    /// Raises the marks of `scid`'s record to those of `seen` ([`Seen::raise`]) in one step, so
    /// no flow lowers what another noted.
    fn mark_record_seen(&self, scid: &str, seen: &Seen) -> Result<(), VaultError>;
    /// Forgets the marks of `scid`'s record: a caller that means to read an older version on
    /// purpose resets them first.
    fn record_seen_reset(&self, scid: &str) -> Result<(), VaultError>;
    /// The mark of `scid`: the head [`Vault::mark_head_used`] stored last, which has the highest
    /// seq of those stored (`None` before the first use). An executor can serve an older log that is
    /// still valid, with a since-revoked device in it, also one it made long enough again with
    /// an event of its own, so a flow refuses to use the master key on a log that does not hold
    /// the mark's hash at the mark's seq (`crate::request`).
    fn head_used(&self, scid: &str) -> Result<Option<Head>, VaultError>;
    /// Notes `head`, an event of `scid`'s key log (its seq and hash), as served or published for
    /// a use of the master key. `holds` answers whether the log that ends at `head` has that
    /// head's hash at its seq; it does not call the vault.
    ///
    /// A compare-and-set in one step: the mark is read, `holds` asked and the mark written under
    /// one lock, so no other flow's mark comes between.
    ///
    /// | mark before | answer | mark after |
    /// |---|---|---|
    /// | none | `true` | `head` |
    /// | `head` | `true` | unchanged |
    /// | another hash at `head.seq` | `false` | unchanged |
    /// | above `head.seq` | `true` | unchanged (it only rises) |
    /// | below `head.seq`, `holds(mark)` | `true` | `head` |
    /// | below `head.seq`, not `holds(mark)` | `false` | unchanged |
    ///
    /// `false` means another flow of this vault used the master key on another branch since this
    /// flow's check, and the flow then stops. A mark above `head.seq` answers `true`: a flow on
    /// that older log is refused by the check before it (`ServedLog`); when the mark rose after
    /// that check, the flow can still sign, but [`Vault::keep_publish`] keeps its event from
    /// being published.
    fn mark_head_used(
        &self,
        scid: &str,
        head: &Head,
        holds: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, VaultError>;
    /// Keeps `event`, which the master key signed, before it is published; the vault holds one
    /// slot per identity. A compare-and-set in one step: it keeps nothing and answers `false`
    /// when another flow signed first, so that of two flows of one vault that signed on the same
    /// log only one publishes. Another flow signed first when the mark ([`Vault::head_used`])
    /// is at `event.seq` or past it with another event, or when the slot holds another event at
    /// `event.seq` or past it that is not at `replaces` (the kept event this flow's log check
    /// chose to replace). The event already kept or marked is taken again. A publish can land
    /// while its answer is an error or lost, so until a served log holds the event at its seq
    /// the master key is not used on that log, and a log that ends under that seq gets it
    /// published again, unless it is marked refused (`crate::request`). It holds public data
    /// only, no secret. An error here, or from the mark's calls, stops every flow that hands out
    /// trust; a `revoke` or `unlink` goes on without it. The event kept is not marked refused
    /// ([`Vault::mark_publish_refused`]), also when it is the one the slot held.
    fn keep_publish(&self, event: &Event, replaces: Option<&Head>) -> Result<bool, VaultError>;
    /// The event of `scid` kept and not yet seen in a served log.
    fn pending_publish(&self, scid: &str) -> Result<Option<Event>, VaultError>;
    /// A served log holds the event of `scid` at `done` (its seq and event hash), or that event
    /// can never matter: the vault forgets it. A kept event at another place stays (a late
    /// answer must not drop a newer one), and it is no error when the vault holds none.
    fn publish_done(&self, scid: &str, done: &Head) -> Result<(), VaultError>;
    /// The publish of the event of `scid` at `refused` answered a refusal of the event itself
    /// (400): the vault keeps that with the event, which stays kept, and no flow sends it again.
    /// The store may take later what it refused once (a `revoke` whose `since` was ahead of its
    /// clock), over what the person signs instead. A kept event at another place is not marked,
    /// and it is no error when the vault holds none.
    fn mark_publish_refused(&self, scid: &str, refused: &Head) -> Result<(), VaultError>;
    /// Whether the event of `scid` kept at `place` is marked refused.
    fn publish_refused(&self, scid: &str, place: &Head) -> Result<bool, VaultError>;
}

/// A master key to put into a device's inbox: the identity and the device's key id. The retry
/// list keeps it until the store takes it; each try seals the master key current then.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PendingPush {
    pub scid: String,
    pub key_id: KeyId,
}

/// A master key in memory: an Ed25519 key that zeroes on drop.
pub struct KeySigner {
    key: ed25519_dalek::SigningKey,
    index: u32,
}

impl KeySigner {
    pub fn new(secret: &[u8; 32], index: u32) -> Self {
        KeySigner {
            key: ed25519_dalek::SigningKey::from_bytes(secret),
            index,
        }
    }
}

impl Signer for KeySigner {
    fn key(&self) -> Multikey {
        Signer::key(&self.key)
    }
    fn sign(&self, bytes: &[u8]) -> [u8; 64] {
        Signer::sign(&self.key, bytes)
    }
}

impl MasterSigner for KeySigner {
    fn index(&self) -> u32 {
        self.index
    }

    fn seal_self(
        &self,
        did: &str,
        to: &str,
        to_enc: &str,
        address: &InboxAddress,
        by: SignedBy,
        sent_at: u64,
        random: &dyn Random,
    ) -> Result<String, InboxError> {
        let secret = Zeroizing::new(self.key.to_bytes());
        let body = InboxBody::Master {
            did: did.to_string(),
            index: self.index,
            secret: bs58::encode(secret.as_ref()).into_string().into(),
        };
        let payload = sign_payload(to.to_string(), body, sent_at, by, self)?;
        seal(to_enc, address, None, &payload, &mut RandomRng(random))
    }
}

#[cfg(any(test, feature = "test-vault"))]
pub use memory::MemoryVault;

#[cfg(any(test, feature = "test-vault"))]
mod memory {
    use std::collections::HashMap;
    use std::sync::Mutex;

    use super::*;
    use crate::request::place_of;

    /// Each identity's master index and key.
    type Keys = HashMap<String, (u32, Secret<[u8; 32]>)>;

    /// Master keys in memory, for tests. Records every unlock so tests can count prompts.
    #[derive(Default)]
    pub struct MemoryVault {
        keys: Mutex<Keys>,
        pending: Mutex<Vec<Event>>,
        pushes: Mutex<Vec<PendingPush>>,
        unlocks: Mutex<Vec<MasterUse>>,
        record_seen: Mutex<HashMap<String, Seen>>,
        head_used: Mutex<HashMap<String, Head>>,
        /// The kept event per identity, and whether its publish was refused.
        publishes: Mutex<HashMap<String, (Event, bool)>>,
    }

    impl MemoryVault {
        pub fn new() -> Self {
            Self::default()
        }

        /// Every unlock so far, in order.
        pub fn unlocks(&self) -> Vec<MasterUse> {
            self.unlocks.lock().map(|u| u.clone()).unwrap_or_default()
        }
    }

    /// Whether `event` is the one at `place`.
    fn is_at(event: &Event, place: &Head) -> bool {
        place_of(event).is_ok_and(|at| at == *place)
    }

    fn poisoned<T>(_: T) -> VaultError {
        VaultError::Unavailable("the memory vault's lock is poisoned".into())
    }

    impl Vault for MemoryVault {
        fn store_master(
            &self,
            scid: &str,
            index: u32,
            secret: Secret<[u8; 32]>,
        ) -> Result<(), VaultError> {
            let mut keys = self.keys.lock().map_err(poisoned)?;
            keys.insert(scid.to_string(), (index, secret));
            Ok(())
        }

        fn unlock(&self, scid: &str, why: MasterUse, now: u64) -> Result<Unlocked, VaultError> {
            let keys = self.keys.lock().map_err(poisoned)?;
            let (index, secret) = keys.get(scid).ok_or(VaultError::NotFound)?;
            self.unlocks.lock().map_err(poisoned)?.push(why);
            Ok(Unlocked::new(
                Box::new(KeySigner::new(secret.expose(), *index)),
                why,
                now,
            ))
        }

        fn store_pending_incept(&self, incept: &Event) -> Result<(), VaultError> {
            let mut pending = self.pending.lock().map_err(poisoned)?;
            pending.retain(|e| e.scid != incept.scid);
            pending.push(incept.clone());
            Ok(())
        }

        fn pending_incepts(&self) -> Result<Vec<Event>, VaultError> {
            Ok(self.pending.lock().map_err(poisoned)?.clone())
        }

        fn incept_published(&self, scid: &str) -> Result<(), VaultError> {
            self.pending
                .lock()
                .map_err(poisoned)?
                .retain(|e| e.scid != scid);
            Ok(())
        }

        fn keep_push(&self, push: &PendingPush) -> Result<(), VaultError> {
            let mut pushes = self.pushes.lock().map_err(poisoned)?;
            if !pushes.contains(push) {
                pushes.push(push.clone());
            }
            Ok(())
        }

        fn pending_pushes(&self) -> Result<Vec<PendingPush>, VaultError> {
            Ok(self.pushes.lock().map_err(poisoned)?.clone())
        }

        fn push_done(&self, push: &PendingPush) -> Result<(), VaultError> {
            self.pushes.lock().map_err(poisoned)?.retain(|p| p != push);
            Ok(())
        }

        fn record_seen(&self, scid: &str) -> Result<Seen, VaultError> {
            let marks = self.record_seen.lock().map_err(poisoned)?;
            Ok(marks.get(scid).cloned().unwrap_or_default())
        }

        fn mark_record_seen(&self, scid: &str, seen: &Seen) -> Result<(), VaultError> {
            let mut marks = self.record_seen.lock().map_err(poisoned)?;
            marks.entry(scid.to_string()).or_default().raise(seen);
            Ok(())
        }

        fn record_seen_reset(&self, scid: &str) -> Result<(), VaultError> {
            self.record_seen.lock().map_err(poisoned)?.remove(scid);
            Ok(())
        }

        fn head_used(&self, scid: &str) -> Result<Option<Head>, VaultError> {
            Ok(self.head_used.lock().map_err(poisoned)?.get(scid).cloned())
        }

        fn mark_head_used(
            &self,
            scid: &str,
            head: &Head,
            holds: &dyn Fn(&Head) -> bool,
        ) -> Result<bool, VaultError> {
            let mut marks = self.head_used.lock().map_err(poisoned)?;
            match marks.get(scid) {
                Some(mark) if mark.seq == head.seq => return Ok(mark.hash == head.hash),
                Some(mark) if mark.seq > head.seq => return Ok(true),
                Some(mark) if !holds(mark) => return Ok(false),
                _ => {}
            }
            marks.insert(scid.to_string(), head.clone());
            Ok(true)
        }

        fn keep_publish(&self, event: &Event, replaces: Option<&Head>) -> Result<bool, VaultError> {
            // Both locks for the whole check and write: the one step the trait asks for.
            let mut publishes = self.publishes.lock().map_err(poisoned)?;
            let marks = self.head_used.lock().map_err(poisoned)?;
            let marked = marks
                .get(&event.scid)
                .is_some_and(|mark| mark.seq >= event.seq && !is_at(event, mark));
            let kept = publishes.get(&event.scid).is_some_and(|(kept, _)| {
                kept.seq >= event.seq
                    && kept != event
                    && !replaces.is_some_and(|place| is_at(kept, place))
            });
            if marked || kept {
                return Ok(false);
            }
            publishes.insert(event.scid.clone(), (event.clone(), false));
            Ok(true)
        }

        fn pending_publish(&self, scid: &str) -> Result<Option<Event>, VaultError> {
            let publishes = self.publishes.lock().map_err(poisoned)?;
            Ok(publishes.get(scid).map(|(event, _)| event.clone()))
        }

        fn publish_done(&self, scid: &str, done: &Head) -> Result<(), VaultError> {
            let mut publishes = self.publishes.lock().map_err(poisoned)?;
            if publishes
                .get(scid)
                .is_some_and(|(kept, _)| is_at(kept, done))
            {
                publishes.remove(scid);
            }
            Ok(())
        }

        fn mark_publish_refused(&self, scid: &str, refused: &Head) -> Result<(), VaultError> {
            let mut publishes = self.publishes.lock().map_err(poisoned)?;
            if let Some((kept, marked)) = publishes.get_mut(scid) {
                *marked |= is_at(kept, refused);
            }
            Ok(())
        }

        fn publish_refused(&self, scid: &str, place: &Head) -> Result<bool, VaultError> {
            let publishes = self.publishes.lock().map_err(poisoned)?;
            Ok(publishes
                .get(scid)
                .is_some_and(|(kept, marked)| *marked && is_at(kept, place)))
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        #[test]
        fn an_unlock_serves_one_flow_until_it_expires() {
            let vault = MemoryVault::new();
            assert!(matches!(
                vault.unlock("Qm", MasterUse::Link, 0),
                Err(VaultError::NotFound)
            ));
            vault.store_master("Qm", 0, Secret::new([3; 32])).unwrap();
            let unlocked = vault.unlock("Qm", MasterUse::Revoke, 100).unwrap();
            let signer = unlocked.signer(100 + UNLOCK_TTL_S - 1).unwrap();
            assert_eq!(signer.index(), 0);
            assert_eq!(
                signer.key(),
                Signer::key(&ed25519_dalek::SigningKey::from_bytes(&[3; 32]))
            );
            assert!(matches!(
                unlocked.signer(100 + UNLOCK_TTL_S),
                Err(VaultError::Expired)
            ));
            assert_eq!(vault.unlocks(), vec![MasterUse::Revoke]);
        }

        /// A link's unlock lasts until the store's confirm grace ends, so the `add` can be
        /// signed while the store still takes it.
        #[test]
        fn a_link_unlock_lasts_through_the_confirm_grace() {
            use ad4m_identity_core::link::{CONFIRM_GRACE_S, OFFER_TTL_S};
            let vault = MemoryVault::new();
            vault.store_master("Qm", 0, Secret::new([3; 32])).unwrap();
            let unlocked = vault.unlock("Qm", MasterUse::Link, 100).unwrap();
            let end = 100 + OFFER_TTL_S + CONFIRM_GRACE_S;
            assert!(unlocked.signer(100 + OFFER_TTL_S + 1).is_ok());
            assert!(unlocked.signer(end - 1).is_ok());
            assert!(matches!(unlocked.signer(end), Err(VaultError::Expired)));
        }

        /// A push of the master key (a seal, an inbox put, the record) lasts a revocation's
        /// five minutes, not a link's grace.
        #[test]
        fn a_send_master_unlock_lasts_five_minutes() {
            let vault = MemoryVault::new();
            vault.store_master("Qm", 0, Secret::new([3; 32])).unwrap();
            let unlocked = vault.unlock("Qm", MasterUse::SendMaster, 100).unwrap();
            assert!(unlocked.signer(100 + UNLOCK_TTL_S - 1).is_ok());
            assert!(matches!(
                unlocked.signer(100 + UNLOCK_TTL_S),
                Err(VaultError::Expired)
            ));
        }

        /// The head mark takes a higher head whose log holds it, keeps its head against a lower
        /// one, and answers `false`, unchanged, to another hash at its seq and to a higher head
        /// whose log does not hold it.
        #[test]
        fn the_head_mark_rises_only_along_its_branch() {
            let vault = MemoryVault::new();
            let head = |seq, of: &str| Head {
                seq,
                hash: ad4m_hash_chain::hash_bytes(of.as_bytes()),
            };
            // The mark of a log that holds `held` and nothing else.
            let mark = |at: Head, held: &[Head]| {
                vault
                    .mark_head_used("Qm", &at, &|m| held.contains(m))
                    .unwrap()
            };
            assert!(mark(head(2, "a"), &[]));
            assert!(mark(head(2, "a"), &[]));
            assert!(!mark(head(2, "b"), &[]));
            assert!(mark(head(1, "b"), &[]));
            assert!(!mark(head(4, "b"), &[head(3, "b")]));
            assert_eq!(vault.head_used("Qm").unwrap(), Some(head(2, "a")));
            assert!(mark(head(3, "a"), &[head(2, "a")]));
            assert_eq!(vault.head_used("Qm").unwrap(), Some(head(3, "a")));
        }

        /// Each identity's marks only rise, one by one, whatever order they are noted in;
        /// `record_seen_reset` clears them.
        #[test]
        fn the_record_marks_rise_only() {
            let vault = MemoryVault::new();
            let marks = |version, seq, n| Seen {
                version,
                seq,
                attestations: [("m0".to_string(), n)].into(),
            };
            assert_eq!(vault.record_seen("Qm").unwrap(), Seen::default());
            vault.mark_record_seen("Qm", &marks(3, 1, 2)).unwrap();
            vault.mark_record_seen("Qm", &marks(2, 4, 1)).unwrap();
            assert_eq!(vault.record_seen("Qm").unwrap(), marks(3, 4, 2));
            // A version-only update notes no seq and no attestation: neither mark falls.
            vault
                .mark_record_seen(
                    "Qm",
                    &Seen {
                        version: 5,
                        ..Seen::default()
                    },
                )
                .unwrap();
            assert_eq!(vault.record_seen("Qm").unwrap(), marks(5, 4, 2));
            assert_eq!(vault.record_seen("Qm2").unwrap(), Seen::default());
            vault.record_seen_reset("Qm").unwrap();
            assert_eq!(vault.record_seen("Qm").unwrap(), Seen::default());
        }
    }
}
