//! The replayed state of one log (section 6 of `docs-src/identity/did-scid-coasys-1.md`). The
//! head and the hash at each seq live in `KelChain`, not here.

use ad4m_hash_chain::{Hash, Multikey};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashSet};

use crate::event::{BotScope, Kind};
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
    /// The seq that revoked it, replaced it (a master at a `rotate`) or ended the log.
    pub revoked: Option<u64>,
    /// The seq of the `unlink` that stopped it signing anything new. A revoke may follow.
    pub unlinked: Option<u64>,
    /// The `since` (ms since the epoch) of the `revoke` that ended it: the time from which the
    /// person no longer trusts the key. `None` for a revoke without one, and for any other end.
    pub revoked_since: Option<u64>,
    /// A bot key: `(seq, scope)` per `add` or `scope`, in seq order. Empty for every other key.
    pub scopes: Vec<(u64, BotScope)>,
}

impl KeyRecord {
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
    /// and not revoked, replaced or unlinked at or before `seq`. It reads no expiry.
    pub fn key_valid_at(&self, key: &str, seq: u64) -> bool {
        self.record(key).is_some_and(|r| r.valid_at(seq))
    }

    /// `key_valid_at`, and for a bot key `now` (the caller's trusted time, unix seconds) before
    /// the `expires` of the scope in force at `seq`.
    pub fn key_valid_at_time(&self, key: &str, seq: u64, now: u64) -> bool {
        let Some(record) = self.record(key) else {
            return false;
        };
        if !record.valid_at(seq) {
            return false;
        }
        if !record.scopes.is_empty() {
            return scope_at(record, seq).is_some_and(|s| now < s.expires);
        }
        true
    }

    /// The bot scope of `key` in force at `seq`: the latest `add` or `scope` at or before it.
    /// `None` for every key without the bot mark.
    pub fn bot_scope_at(&self, key: &str, seq: u64) -> Option<&BotScope> {
        scope_at(self.record(key)?, seq)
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
    /// caller still checks validity at its seq (`key_valid_at`) and a bot key's scope.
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
            .filter(|r| r.valid_at(seq) && r.scopes.is_empty())
            .filter_map(|r| r.enc.as_ref().map(|enc| (&r.id, enc)))
            .collect()
    }
}

fn scope_at(record: &KeyRecord, seq: u64) -> Option<&BotScope> {
    record
        .scopes
        .iter()
        .rev()
        .find(|(at, _)| *at <= seq)
        .map(|(_, s)| s)
}
