//! The replayed state of one log (section 6 of `docs-src/identity/did-scid-coasys-1.md`). The
//! head and the hash at each seq live in `KelChain`, not here.

use ad4m_hash_chain::{Hash, Multikey};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashSet};

use crate::event::{KeyLife, Kind};
use crate::recovery::AppliedRecover;
use crate::KeyId;

/// The replayed state of one log.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct KeyState {
    pub did: String,
    pub scid: String,
    pub kind: Kind,
    /// m0, m1, …: each valid from the `incept` or `rotate` that named it.
    pub masters: Vec<KeyRecord>,
    /// The commitment to the next master key; `None` once ended.
    pub next: Option<Hash>,
    /// Every device key ever added, bot keys included.
    pub keys: BTreeMap<KeyId, KeyRecord>,
    /// The `enc` of every key in `keys`, so rule K9 looks a new one up without a scan. Not part
    /// of the serialized state, which `keys` already holds.
    #[serde(skip)]
    pub encs: HashSet<Multikey>,
    pub ended: bool,
    /// The number of the format of the latest event: 1 until a later-format event (it never goes
    /// down along a log). Left out of the JSON while it is 1, so a format-1 state serialises as it did.
    #[serde(skip_serializing_if = "is_format_one")]
    pub format: u32,
    /// The hash of the latest guardian policy: set by a `guard`, cleared by a `recover` (its
    /// policy is revealed, so the hash no longer hides it). `None` while no `guard` is in force.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub recovery: Option<Hash>,
    /// The seq of the `guard` that set `recovery`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub guard_seq: Option<u64>,
    /// Every `recover` the log holds with what its approvals sign, for
    /// [`crate::recovery::verify_recover`]: the fold checks the structure of a `recover`; the
    /// guardians' keys sit in other logs, so this record is what a verifier checks against them.
    #[serde(skip)]
    pub recovers: Vec<AppliedRecover>,
}

fn is_format_one(format: &u32) -> bool {
    *format == 1
}

/// One key of a log: a master (`m<n>`, no `enc`) or a device key (`d<n>`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct KeyRecord {
    pub id: KeyId,
    pub sign: Multikey,
    /// Masters carry no encryption key.
    pub enc: Option<Multikey>,
    /// The seq that added it.
    pub added: u64,
    /// The seq that revoked it, rotated it out (a master at a `rotate`) or ended the log.
    pub revoked: Option<u64>,
    /// The seq of the `unlink` that stopped it signing anything new. A revoke may follow.
    pub unlinked: Option<u64>,
    /// The `since` (ms since the epoch) of the `revoke` that ended it: the time from which the
    /// person no longer trusts the key. `None` for a revoke without one, and for any other end.
    pub revoked_since: Option<u64>,
    /// The bot flag: the `add` that listed the key marked it `kind: "bot"`.
    pub bot: bool,
    /// The sign-in mark: the `add` that listed the key marked it `kind: "sign-in"`.
    #[serde(default)]
    pub sign_in: bool,
}

impl KeyRecord {
    /// The mark the log gives the key (a master has none).
    pub fn life(&self) -> KeyLife {
        match (self.bot, self.sign_in) {
            (true, _) => KeyLife::Bot,
            (_, true) => KeyLife::SignIn,
            _ => KeyLife::Standing,
        }
    }

    fn valid_at(&self, seq: u64) -> bool {
        self.added <= seq
            && self.revoked.is_none_or(|r| seq < r)
            && self.unlinked.is_none_or(|u| seq < u)
    }
}

impl KeyState {
    /// The record of `key`, a key id (`m0`, `d3`) or a signing multikey.
    pub fn record(&self, key: &str) -> Option<&KeyRecord> {
        if let Some(record) = self.keys.get(key) {
            return Some(record);
        }
        if let Some(record) = self.masters.iter().find(|m| m.id == key) {
            return Some(record);
        }
        self.masters
            .iter()
            .chain(self.keys.values())
            .find(|r| r.sign == key)
    }

    /// True when `key` (a key id or a signing multikey) was added at or before `seq`
    /// and not revoked, rotated out or unlinked at or before `seq`.
    pub fn key_valid_at(&self, key: &str, seq: u64) -> bool {
        self.record(key).is_some_and(|r| r.valid_at(seq))
    }

    /// True when `key` (a key id or a signing multikey) carries the bot flag.
    pub fn is_bot(&self, key: &str) -> bool {
        self.record(key).is_some_and(|r| r.bot)
    }

    /// True when `key` (a key id or a signing multikey) carries the sign-in mark.
    pub fn is_sign_in(&self, key: &str) -> bool {
        self.record(key).is_some_and(|r| r.sign_in)
    }

    /// Whether what `key` signs counts as the person's word (links, records, native logins): a
    /// key with neither mark. A bot is not the person, and a sign-in key only proves the person is here.
    /// Validity at a seq is `key_valid_at`, and a master is no content signer either
    /// ([`KeyState::device_key_id_of`]).
    pub fn speaks_for_person(&self, key: &str) -> bool {
        self.record(key).is_some_and(|r| !r.bot && !r.sign_in)
    }

    /// The master key in force at the head; `None` once the log has ended.
    pub fn current_master(&self) -> Option<&KeyRecord> {
        self.masters.last().filter(|m| m.revoked.is_none())
    }

    /// The key id of a signing multikey, master or device. For one key, one place (rule K8)
    /// and log events. A content signer uses [`KeyState::device_key_id_of`].
    pub fn key_id_of(&self, sign: &Multikey) -> Option<&KeyId> {
        self.masters
            .iter()
            .chain(self.keys.values())
            .find(|r| &r.sign == sign)
            .map(|r| &r.id)
    }

    /// The key id of a device key (`d<n>`, bot keys included) with this signing multikey;
    /// `None` for a master key and for a key the log does not list.
    ///
    /// Use this, not `key_id_of`, to find who signed content (links, records, logins): a master
    /// never signs for the person (spec section 9). It signs log events and offers only, and the
    /// DID document omits it. A content signature under a master key is not the person's. The
    /// caller still checks validity at its seq (`key_valid_at`) and the marks
    /// (`speaks_for_person`).
    pub fn device_key_id_of(&self, sign: &Multikey) -> Option<&KeyId> {
        self.keys.values().find(|r| &r.sign == sign).map(|r| &r.id)
    }

    /// The id the next added device key must carry (`d1`, `d2`, …; spec rule K7).
    pub fn next_device_id(&self) -> KeyId {
        format!("d{}", self.keys.len() + 1)
    }

    /// The id the master revealed by the next `rotate` takes (`m1`, `m2`, …).
    pub fn next_master_id(&self) -> KeyId {
        format!("m{}", self.masters.len())
    }

    /// The standing device keys valid at `seq`, with their encryption keys: the keys the DID
    /// document lists in `keyAgreement`. Bot keys are left out (a bot has no inbox), so a caller
    /// that seals to the person through this never seals to a bot.
    pub fn encryption_keys_at(&self, seq: u64) -> Vec<(&KeyId, &Multikey)> {
        self.keys
            .values()
            .filter(|r| r.valid_at(seq) && !r.bot)
            .filter_map(|r| r.enc.as_ref().map(|enc| (&r.id, enc)))
            .collect()
    }
}
