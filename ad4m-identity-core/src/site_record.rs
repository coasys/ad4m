//! The private record ([`crate::record`]) for the coasys.id site: a page opens the person's list
//! of devices, and a page that keeps the master key writes it. The envelope, its checks and the
//! store routes are the ones every other client uses.
//!
//! | who | reads with | writes |
//! |---|---|---|
//! | the page with the master key | its own device key ([`crate::site_key`]) | signed by the master key |
//! | a restore | the 12 words | signed by the master key |
//! | a linked browser | its device key | nothing (no function here signs with a device key) |
//!
//! A write applies its [`SiteChange`]s to the newest version and leaves every other entry as it
//! was, holder facts included. It then drops what the log no longer holds and seals the result to
//! the log's readers, so a write with no change is what a revoke needs. When the store answers
//! that something moved ([`moved`]), the page reads the log and the record again and writes again.
//!
//! [`Marks`] is what the page keeps between reads. It refuses an older record ([`Seen`]) and an
//! older log: a log without the last revoke would have the next version sealed to the revoked key.
//!
//! Names and addresses in a record are whatever its last writer put there. [`Listed::hosts`] gives
//! them cleaned, with an address only as [`host_url`] takes it.
//!
//! Like [`crate::holder`]: no I/O, no clock.

use std::net::Ipv4Addr;

use ad4m_hash_chain::{canonical_json, Multikey};
use rand_core::{CryptoRng, RngCore};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::device::EncKey;
use crate::holder::{at_head, failure, malformed, sign_store_request, Failure, MasterKey};
use crate::keys::{x25519_multikey_of, X25519Secret};
use crate::record::{
    attest_recovery_key, open_record, readers, recovery_of, seal_record, verify_receipt,
    DeviceEntry, DeviceKind, HoldsMaster, Place, PrivateRecord, RecordError, RecordReceipt,
    Recovery, SealedRecord, Seen, RECOVERY_ENTRY,
};
use crate::{words, Head, KelChain, KeyId};

/// Characters of a name the site writes or shows.
pub const NAME_MAX_CHARS: usize = 64;

impl From<RecordError> for Failure {
    fn from(e: RecordError) -> Self {
        failure("record", e.name(), e)
    }
}

fn refused(reason: &str, detail: impl std::fmt::Display) -> Failure {
    failure("record", reason, detail)
}

/// The answer of `GET /v1/private/{scid}`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Stored {
    pub record: SealedRecord,
    pub receipt: RecordReceipt,
}

/// The answer of `PUT /v1/private/{scid}`.
#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct PutAnswer {
    pub version: u64,
    pub receipt: RecordReceipt,
}

/// What a page has accepted of one identity. It keeps this between visits; losing it loses the
/// protection against an older record or log, nothing else.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Marks {
    pub scid: String,
    #[serde(default)]
    pub seen: Seen,
    /// The newest head of the log used.
    #[serde(default)]
    pub head: Option<Head>,
}

impl Marks {
    /// The log `events`, refused when it is another identity's or lacks the head used before.
    pub fn check(&self, events: &[Value]) -> Result<KelChain, Failure> {
        let chain = crate::fold_json(events)?;
        if *chain.id() != self.scid {
            return Err(failure("log", "OtherIdentity", "the log is another one's"));
        }
        if let Some(head) = &self.head {
            match chain.hash_at(head.seq) {
                None => {
                    return Err(failure(
                        "log",
                        "OlderLog",
                        format!("the log ends before seq {}, used before", head.seq),
                    ))
                }
                Some(hash) if *hash != head.hash => {
                    return Err(failure(
                        "log",
                        "ForkedLog",
                        format!("the log holds another event at seq {}", head.seq),
                    ))
                }
                Some(_) => {}
            }
        }
        Ok(chain)
    }
}

/// One change the page with the master key makes. Everything else in the record stays.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(
    tag = "type",
    rename_all = "camelCase",
    rename_all_fields = "camelCase",
    deny_unknown_fields
)]
pub enum SiteChange {
    /// A host the person joined: it runs an executor at `address`.
    Host {
        key_id: KeyId,
        name: String,
        /// `server`, `community-host`, `coasys-cloud` or `desktop-app`.
        kind: DeviceKind,
        /// As [`host_url`] takes it.
        address: String,
        /// The host's operator, a bare did:scid.
        #[serde(default)]
        operator: Option<String>,
    },
    /// A browser the person linked.
    Browser { key_id: KeyId, name: String },
    /// A desktop app the person linked. The change sets the name, the kind and that it runs an
    /// executor. A new entry has no address, so a page does not offer it as a host. A listed
    /// entry keeps its place, address and operator. A key with the sign-in mark is no app
    /// (`NotAnApp`).
    App { key_id: KeyId, name: String },
    /// A bot the person added: the entry the desktop app writes for one. Only a key with the bot
    /// mark is one (`NotABot`), and such a key takes no other change (`NotListed`).
    Bot { key_id: KeyId, name: String },
}

/// A host of the person that a page can offer for a sign-in.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Host {
    pub key_id: KeyId,
    /// Cleaned ([`clean_name`]), still only a writer's word: show `url` beside it.
    pub name: String,
    pub kind: DeviceKind,
    /// [`host_url`] of the entry's address.
    pub url: String,
    /// The address is on the computer that runs this host, so it works in a browser there only.
    pub loopback: bool,
}

/// An opened record.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Listed {
    pub version: u64,
    /// The key id that signed this version (`m0`, `d3`). A lost device wrote what it liked: when
    /// the log ended this key, the person checks the names and addresses.
    pub writer: KeyId,
    /// The whole record, as its writers left it. Its texts are not cleaned.
    pub record: PrivateRecord,
    /// The hosts to pick from.
    pub hosts: Vec<Host>,
    /// Device keys valid at the log's head that the record does not name: hosts joined before
    /// the site wrote the record.
    pub unlisted: Vec<KeyId>,
    /// The page with the master key owes a write (one with no change does): the log's readers
    /// changed since, or the recovery key is missing or waits for a new attestation.
    pub stale: bool,
    /// The 12 words open this version.
    pub recoverable: bool,
}

/// A write to send: `PUT path` with exactly `body` and the header `X-Coasys-Request: header`.
#[derive(Clone, Debug)]
pub struct Write {
    pub path: String,
    pub body: String,
    pub header: String,
    /// The newest version was refused because its writer is distrusted (a revoke with a
    /// `since`), so this one starts from nothing: the hosts have to be named again.
    pub started_over: bool,
    sealed: SealedRecord,
    facts: Seen,
}

/// What opens the record.
enum Opener {
    /// This browser's device key. `name` is its entry's, when the record has none.
    Key { enc: EncKey, name: String },
    /// The recovery key of the 12 words.
    Words(X25519Secret),
}

/// The newest record at the store.
enum Newest {
    Missing,
    Opened {
        record: PrivateRecord,
        recovery: Option<Recovery>,
    },
    Distrusted {
        recovery: Option<Recovery>,
    },
}

/// One identity's private record on one page.
pub struct SiteRecord {
    marks: Marks,
    /// The store's `did:key`.
    store: String,
    opener: Opener,
    /// The recovery key of the words, to install in a record that names none.
    recovery_key: Option<Multikey>,
    /// The next write goes over a version that the words do not open.
    start_over: bool,
}

impl SiteRecord {
    /// A page that reads with its device key. `recovery_key` ([`recovery_key`]) goes into a
    /// record that names none; only the page with the master key has it.
    pub fn with_key(
        marks: Marks,
        store: &str,
        enc: EncKey,
        name: &str,
        recovery_key: Option<Multikey>,
    ) -> Self {
        SiteRecord {
            marks,
            store: store.to_string(),
            opener: Opener::Key {
                enc,
                name: name.to_string(),
            },
            recovery_key,
            start_over: false,
        }
    }

    /// A restore: the 12 words (their `entropy`) open the record, and their recovery key replaces
    /// any other one in the next write.
    pub fn with_words(marks: Marks, store: &str, entropy: &[u8]) -> Result<Self, Failure> {
        let secret = recovery_secret(entropy)?;
        Ok(SiteRecord {
            marks,
            store: store.to_string(),
            recovery_key: Some(x25519_multikey_of(&secret)),
            opener: Opener::Words(secret),
            start_over: false,
        })
    }

    /// What to keep after each call that succeeded.
    pub fn marks(&self) -> &Marks {
        &self.marks
    }

    /// `/v1/private/{scid}`.
    pub fn path(&self) -> String {
        format!("/v1/private/{}", self.marks.scid)
    }

    /// Raises the log mark to `events`. The page calls it with the log that holds its own `add`
    /// or `revoke` as soon as the store took it.
    pub fn note_log(&mut self, events: &[Value]) -> Result<(), Failure> {
        let chain = self.log(events)?;
        self.marks.head = Some(chain.head());
        Ok(())
    }

    fn log(&self, events: &[Value]) -> Result<KelChain, Failure> {
        self.marks.check(events)
    }

    fn stores(&self) -> [Multikey; 1] {
        let key = self.store.strip_prefix("did:key:").unwrap_or(&self.store);
        [key.to_string()]
    }

    /// This browser's key id, when the log lists its key and it is valid at the head.
    fn own_id(&self, chain: &KelChain) -> Option<KeyId> {
        let Opener::Key { enc, .. } = &self.opener else {
            return None;
        };
        let enc = enc.multikey();
        readers(chain.state(), chain.head().seq, None)
            .into_iter()
            .find_map(|(id, key)| (key == enc).then_some(id))
    }

    /// The newest record, checked and opened; the marks rise when it opens. `None` is the
    /// store's `404`.
    fn newest(&mut self, chain: &KelChain, stored: Option<&Stored>) -> Result<Newest, Failure> {
        let Some(Stored {
            record: sealed,
            receipt,
        }) = stored
        else {
            let min = self.marks.seen.version;
            return match min {
                0 => Ok(Newest::Missing),
                _ => Err(RecordError::Rollback { version: 0, min }.into()),
            };
        };
        if receipt.seq > chain.head().seq {
            return Err(failure(
                "log",
                "OlderLog",
                "the record is newer than the log: read the log again",
            ));
        }
        let stores = self.stores();
        match verify_receipt(sealed, receipt, chain, &stores) {
            Err(RecordError::Distrusted(_)) => {
                self.marks.seen.check(sealed, receipt, chain)?;
                let recovery = recovery_of(sealed, chain);
                if recovery.is_none()
                    && sealed.recovery_key.is_some()
                    && self.recovery_key.is_none()
                {
                    return Err(refused(
                        "RecoveryNeedsWords",
                        "only the 12 words can put the recovery key back",
                    ));
                }
                return Ok(Newest::Distrusted { recovery });
            }
            other => other?,
        };
        let own = self.own_id(chain);
        let words;
        let (entry, secret) = match &self.opener {
            Opener::Words(secret) => (RECOVERY_ENTRY.to_string(), secret),
            Opener::Key { enc, .. } => {
                let id = own.ok_or_else(|| {
                    refused("NotListed", "the log does not list this browser's key")
                })?;
                words = X25519Secret::from(enc.secret());
                (id, &words)
            }
        };
        if self.start_over {
            // It still is the store's newest one, and not older than what was read before.
            self.marks.seen.check(sealed, receipt, chain)?;
            let mut seen = self.marks.seen.clone();
            if open_record(sealed, receipt, chain, &stores, &mut seen, &entry, secret).is_err() {
                return Ok(Newest::Distrusted {
                    recovery: recovery_of(sealed, chain),
                });
            }
        }
        if !sealed.wrapped.contains_key(&entry) {
            // Never written over: the entries in it would be lost.
            return Err(refused(
                "NotAReader",
                "the newest version is not sealed to this reader: another device or the 12 words must write it again",
            ));
        }
        let record = open_record(
            sealed,
            receipt,
            chain,
            &stores,
            &mut self.marks.seen,
            &entry,
            secret,
        )?;
        self.marks.head = Some(chain.head());
        Ok(Newest::Opened {
            record,
            recovery: recovery_of(sealed, chain),
        })
    }

    /// Opens what the store answered (`None` for its `404`) against the log `events`. `None`
    /// when the identity has no record yet. `Distrusted` when a revoke took its writer's word
    /// back: only a write goes on from there.
    pub fn read(
        &mut self,
        events: &[Value],
        stored: Option<&Stored>,
    ) -> Result<Option<Listed>, Failure> {
        let chain = self.log(events)?;
        let (record, recovery, sealed) = match (self.newest(&chain, stored)?, stored) {
            (Newest::Opened { record, recovery }, Some(stored)) => {
                (record, recovery, &stored.record)
            }
            (Newest::Distrusted { .. }, Some(stored)) => {
                return Err(refused(
                    "Distrusted",
                    RecordError::Distrusted(stored.record.signer.clone()),
                ))
            }
            _ => return Ok(None),
        };
        let valid = readers(
            chain.state(),
            chain.head().seq,
            sealed.recovery_key.as_ref(),
        );
        let recoverable = recovery.is_some();
        Ok(Some(Listed {
            version: sealed.version,
            writer: sealed.signer.clone(),
            hosts: hosts(&record, &chain),
            unlisted: valid
                .keys()
                .filter(|id| *id != RECOVERY_ENTRY && !record.devices.contains_key(*id))
                .cloned()
                .collect(),
            stale: !valid.keys().eq(sealed.wrapped.keys())
                || (!recoverable && (sealed.recovery_key.is_some() || self.recovery_key.is_some())),
            recoverable,
            record,
        }))
    }

    /// The next version: `changes` on the newest one (`stored`, as in [`SiteRecord::read`]),
    /// sealed to the log's readers at the head of `events` and signed by `master`. Refused with
    /// `NotListed` when a change names a key the log does not hold any more.
    pub fn write<R: CryptoRng + RngCore>(
        &mut self,
        master: &MasterKey,
        events: &[Value],
        stored: Option<&Stored>,
        changes: &[SiteChange],
        now: u64,
        rng: &mut R,
    ) -> Result<Write, Failure> {
        let chain = self.log(events)?;
        let (_, signer, _) = at_head(master, events)?;
        let newest = self.newest(&chain, stored)?;
        let version = stored.map_or(0, |s| s.record.version) + 1;
        let started_over = matches!(newest, Newest::Distrusted { .. });
        let (mut record, carried) = match newest {
            Newest::Missing => (PrivateRecord::default(), None),
            Newest::Opened { record, recovery } => (record, recovery),
            Newest::Distrusted { recovery } => (PrivateRecord::default(), recovery),
        };
        let own = self.own_id(&chain);
        if let (Some(id), Opener::Key { name, .. }) = (own, &self.opener) {
            record
                .devices
                .entry(id.clone())
                .or_insert_with(|| browser_entry(&id, name));
        }
        for change in changes {
            apply(&mut record, &chain, change)?;
        }
        keep_valid(&mut record, &chain);

        // The next attestation counts from the highest one known of this master.
        let mut seen = self.marks.seen.clone();
        if let Some(Recovery { attestation, .. }) = &carried {
            let n = seen
                .attestations
                .entry(attestation.key_id.clone())
                .or_default();
            *n = (*n).max(attestation.n);
        }
        let stale_key = stored
            .filter(|_| !started_over)
            .and_then(|s| s.record.recovery_key.clone());
        let attest = match (&carried, &self.opener, &self.recovery_key) {
            // The words are here: their key is the one that counts.
            (Some(kept), Opener::Words(_), Some(key)) if kept.key != *key => Some(key.clone()),
            (Some(_), _, _) => None,
            (None, Opener::Words(_), key) => key.clone(),
            (None, Opener::Key { .. }, key) => key.clone().or(stale_key),
        };
        let recovery = match attest {
            Some(key) => Some(attest_recovery_key(&chain, key, &seen, &signer)?),
            None => carried,
        };
        let sealed = seal_record(&chain, version, &record, recovery, &signer, rng)?;
        let body = serde_json::to_value(&sealed)
            .map_err(malformed)
            .and_then(|v| canonical_json(&v).map_err(malformed))?;
        let path = self.path();
        let header = sign_store_request(
            master,
            events,
            &self.store,
            "PUT",
            &path,
            body.as_bytes(),
            now,
            rng,
        )?;
        self.marks.head = Some(chain.head());
        Ok(Write {
            path,
            body,
            header,
            started_over,
            facts: Seen::of_facts(&record, &chain),
            sealed,
        })
    }

    /// [`SiteRecord::write`] for a restore whose words do not open the newest version: whoever held
    /// the old master key can put another recovery key in. The next version starts from nothing;
    /// one that opens is written as ever. The person agrees first: every name and address in the
    /// record is lost, and with them the proof of which apps keep the master key.
    pub fn start_over<R: CryptoRng + RngCore>(
        &mut self,
        master: &MasterKey,
        events: &[Value],
        stored: Option<&Stored>,
        changes: &[SiteChange],
        now: u64,
        rng: &mut R,
    ) -> Result<Write, Failure> {
        if !matches!(self.opener, Opener::Words(_)) {
            return Err(refused(
                "RecoveryNeedsWords",
                "only the 12 words start a record over",
            ));
        }
        self.start_over = true;
        let write = self.write(master, events, stored, changes, now, rng);
        self.start_over = false;
        write
    }

    /// The store's answer to `write`, checked: its receipt holds for the envelope sent. Raises
    /// the marks. `OlderLog` when the log grew meanwhile: read it again and call this again.
    pub fn written(
        &mut self,
        write: &Write,
        events: &[Value],
        answer: &PutAnswer,
    ) -> Result<(), Failure> {
        let chain = self.log(events)?;
        if answer.version != write.sealed.version {
            return Err(refused(
                "receipt",
                "the store's answer names another version",
            ));
        }
        if answer.receipt.seq > chain.head().seq {
            return Err(failure("log", "OlderLog", "read the log again"));
        }
        verify_receipt(&write.sealed, &answer.receipt, &chain, &self.stores())?;
        self.marks
            .seen
            .raise(&Seen::of(&write.sealed, &answer.receipt));
        self.marks.seen.raise(&write.facts);
        self.marks.head = Some(chain.head());
        Ok(())
    }
}

/// Whether the store refused a write because the record or the log moved: read both again and
/// write again. `status` and `body` are its answer to the `PUT`.
pub fn moved(status: u16, body: &Value) -> bool {
    let error = body.get("error").and_then(Value::as_str);
    status == 409 || (status == 400 && error == Some("wrapped"))
}

fn recovery_secret(entropy: &[u8]) -> Result<X25519Secret, Failure> {
    let entropy: &[u8; 16] = entropy
        .try_into()
        .map_err(|_| malformed("a master seed is 16 bytes"))?;
    Ok(words::recovery_secret(&words::seed(&words::from_entropy(
        entropy,
    ))))
}

/// The public recovery key of the 12 words. Not a secret: the page keeps it beside the master
/// key, so that a first write that comes after the words are gone still installs it.
pub fn recovery_key(entropy: &[u8]) -> Result<Multikey, Failure> {
    Ok(x25519_multikey_of(&recovery_secret(entropy)?))
}

fn browser_entry(id: &str, name: &str) -> DeviceEntry {
    DeviceEntry {
        name: name_or(name, id),
        kind: DeviceKind::Browser,
        place: None,
        address: None,
        runs_executor: false,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    }
}

fn place_of(kind: DeviceKind) -> Option<Place> {
    match kind {
        DeviceKind::DesktopApp => Some(Place::Computer),
        DeviceKind::Server => Some(Place::Server),
        DeviceKind::CommunityHost => Some(Place::CommunityHost),
        DeviceKind::CoasysCloud => Some(Place::CoasysCloud),
        DeviceKind::PhoneApp | DeviceKind::Browser | DeviceKind::Bot => None,
    }
}

/// Puts `change` into `record`. A listed entry keeps what the change does not say, its word on
/// the master key above all.
fn apply(record: &mut PrivateRecord, chain: &KelChain, change: &SiteChange) -> Result<(), Failure> {
    let (SiteChange::Host { key_id, .. }
    | SiteChange::Browser { key_id, .. }
    | SiteChange::App { key_id, .. }
    | SiteChange::Bot { key_id, .. }) = change;
    let state = chain.state();
    let bot = matches!(change, SiteChange::Bot { .. });
    if !state.keys.contains_key(key_id)
        || (state.is_bot(key_id) && !bot)
        || !state.key_valid_at(key_id, chain.head().seq)
    {
        return Err(refused(
            "NotListed",
            format!("{key_id} is no device key of the log at its head"),
        ));
    }
    if bot && !state.is_bot(key_id) {
        return Err(refused(
            "NotABot",
            format!("{key_id} is a key without the bot mark"),
        ));
    }
    if matches!(change, SiteChange::App { .. }) && state.is_sign_in(key_id) {
        return Err(refused(
            "NotAnApp",
            format!("{key_id} is a sign-in key, which no app has"),
        ));
    }
    let entry = record
        .devices
        .entry(key_id.clone())
        .or_insert_with(|| browser_entry(key_id, ""));
    match change {
        SiteChange::Browser { name, .. } => {
            entry.name = name_or(name, key_id);
            entry.kind = DeviceKind::Browser;
        }
        SiteChange::App { name, .. } => {
            entry.name = name_or(name, key_id);
            entry.kind = DeviceKind::DesktopApp;
            entry.runs_executor = true;
        }
        SiteChange::Bot { name, .. } => {
            entry.name = name_or(name, key_id);
            entry.kind = DeviceKind::Bot;
            // Another writer can have called the key a host, which a bot never is.
            entry.place = None;
            entry.address = None;
            entry.runs_executor = false;
            entry.operator = None;
        }
        SiteChange::Host {
            name,
            kind,
            address,
            operator,
            ..
        } => {
            let place = place_of(*kind)
                .ok_or_else(|| refused("NotAHost", "this kind of device is no host"))?;
            let (url, _) = host_url(address).ok_or_else(|| {
                refused("Address", "a host's address is https, or http on loopback")
            })?;
            entry.name = name_or(name, key_id);
            entry.kind = *kind;
            entry.place = Some(place);
            entry.address = Some(url);
            entry.runs_executor = true;
            if operator.is_some() {
                entry.operator = operator.clone();
            }
        }
    }
    Ok(())
}

/// Drops the entries of keys the log no longer holds and the pending revocations it has made, as
/// every client's write does.
fn keep_valid(record: &mut PrivateRecord, chain: &KelChain) {
    let state = chain.state();
    let head = chain.head().seq;
    record
        .devices
        .retain(|id, _| state.keys.contains_key(id) && state.key_valid_at(id, head));
    record.pending_revocations.retain(|p| {
        state
            .record(&p.key_id)
            .is_some_and(|key| key.revoked.is_none())
    });
}

/// The entries of `record` that run an executor at an address [`host_url`] takes, under a key
/// still valid in the log and without the bot mark, in key id order.
fn hosts(record: &PrivateRecord, chain: &KelChain) -> Vec<Host> {
    let state = chain.state();
    let head = chain.head().seq;
    record
        .devices
        .iter()
        .filter(|(id, d)| {
            d.runs_executor
                && state.keys.contains_key(*id)
                && !state.is_bot(id)
                && state.key_valid_at(id, head)
        })
        .filter_map(|(id, d)| {
            let (url, loopback) = host_url(d.address.as_deref()?)?;
            Some(Host {
                key_id: id.clone(),
                name: name_or(&d.name, id),
                kind: d.kind,
                url,
                loopback,
            })
        })
        .collect()
}

fn name_or(name: &str, fallback: &str) -> String {
    let name = clean_name(name);
    if name.is_empty() {
        fallback.to_string()
    } else {
        name
    }
}

/// `name` as text to show: no control characters, no invisible or direction-changing ones, at
/// most [`NAME_MAX_CHARS`] characters. A page still sets it as text, never as HTML.
pub fn clean_name(name: &str) -> String {
    let shown: String = name
        .chars()
        .filter(|c| {
            !c.is_control()
                && !matches!(c, '\u{ad}' | '\u{61c}' | '\u{200b}'..='\u{200f}'
                    | '\u{2028}'..='\u{202e}' | '\u{2060}'..='\u{206f}' | '\u{feff}')
        })
        .collect();
    let cut: String = shown.trim().chars().take(NAME_MAX_CHARS).collect();
    cut.trim_end().to_string()
}

/// The address of a host as a page may use it, and whether it is on loopback: `https://…`, or
/// `http://` with `localhost`, `127.0.0.0/8` or `[::1]`. `wss://` and `ws://`, which the apps
/// also write, become `https://` and `http://`. `None` for anything else: a user name, a query,
/// a fragment, or a character outside letters, digits and `-._~/` in the host and path.
pub fn host_url(address: &str) -> Option<(String, bool)> {
    let (scheme, rest) = address.split_once("://")?;
    let tls = match scheme.to_ascii_lowercase().as_str() {
        "https" | "wss" => true,
        "http" | "ws" => false,
        _ => return None,
    };
    let (authority, path) = match rest.find('/') {
        Some(at) => rest.split_at(at),
        None => (rest, ""),
    };
    let (host, port) = match authority.strip_prefix("[::1]") {
        Some("") => ("[::1]".to_string(), None),
        Some(port) => ("[::1]".to_string(), Some(port.strip_prefix(':')?)),
        None => match authority.split_once(':') {
            Some((host, port)) => (host.to_ascii_lowercase(), Some(port)),
            None => (authority.to_ascii_lowercase(), None),
        },
    };
    if let Some(port) = port {
        let digits = !port.is_empty() && port.bytes().all(|b| b.is_ascii_digit());
        if !digits || port.parse::<u16>().ok()? == 0 {
            return None;
        }
    }
    let loopback = host == "[::1]"
        || host == "localhost"
        || host.parse::<Ipv4Addr>().is_ok_and(|ip| ip.is_loopback());
    let named = !host.is_empty()
        && host.split('.').all(|label| {
            !label.is_empty()
                && label
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-')
        });
    if !(host == "[::1]" || named) || !(tls || loopback) {
        return None;
    }
    let plain = |b: u8| b.is_ascii_alphanumeric() || b"-._~/".contains(&b);
    if !path.bytes().all(plain) {
        return None;
    }
    let scheme = if tls { "https" } else { "http" };
    let port = port.map(|p| format!(":{p}")).unwrap_or_default();
    let path = path.trim_end_matches('/');
    Some((format!("{scheme}://{host}{port}{path}"), loopback))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn a_host_address_is_https_or_loopback() {
        for (address, url, loopback) in [
            ("https://Host.example/", "https://host.example", false),
            (
                "wss://host.example:12100/a",
                "https://host.example:12100/a",
                false,
            ),
            ("https://10.0.0.2:8443", "https://10.0.0.2:8443", false),
            ("http://localhost:12000", "http://localhost:12000", true),
            ("ws://127.0.0.1:12000/", "http://127.0.0.1:12000", true),
            ("http://[::1]:12000", "http://[::1]:12000", true),
        ] {
            assert_eq!(
                host_url(address),
                Some((url.to_string(), loopback)),
                "{address}"
            );
        }
        for address in [
            "",
            "host.example",
            "javascript://host.example/%0aalert(1)",
            "data:text/html,x",
            "http://host.example",
            "http://localhost.evil.example",
            "http://127.0.0.1.evil.example",
            "http://127.1",
            "http://localhost@evil.example",
            "https://coasys.id@evil.example",
            "https://coasys.id\\@evil.example",
            "https://evil.example?x=1",
            "https://evil.example#x",
            "https://evil.example/\"><script>",
            "https://ho st.example",
            "https://höst.example",
            "https://host.example:0",
            "https://host.example:99999",
            "https://host.example:+80",
            "https://host..example",
            "https://",
            "https://[::2]",
            "https://[::1]x",
        ] {
            assert_eq!(host_url(address), None, "{address}");
        }
    }

    #[test]
    fn a_name_is_shown_without_invisible_characters() {
        assert_eq!(clean_name("  My\u{202e} Mac\n\u{200b}Book "), "My MacBook");
        assert_eq!(clean_name(&"é".repeat(100)).chars().count(), NAME_MAX_CHARS);
        assert_eq!(name_or("\u{200b}\u{7}", "d3"), "d3");
    }

    #[test]
    fn only_a_moved_record_or_log_is_worth_another_try() {
        assert!(moved(409, &json!({"error": "version", "version": 4})));
        assert!(moved(400, &json!({"error": "wrapped"})));
        assert!(!moved(400, &json!({"error": "attestation"})));
        assert!(!moved(403, &json!({"error": "signer"})));
        assert!(!moved(429, &json!({"error": "rate-limited"})));
    }
}
