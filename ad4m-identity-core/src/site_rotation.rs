//! A coasys.id page changes the master key with the 12 words and locks out devices: a restore
//! after a lost phone, or "change my key" on a phone that is still there. The rules are those of
//! `ad4m-identity-client/src/flows/{rotate,restore}.rs`: change them together.
//!
//! | step | function | what the page does |
//! |---|---|---|
//! | 1 | [`WordsRotation::first_key`] | asks the store's key index whose master key #0 it is |
//! | 2 | [`devices`] | the person picks what stays; everything starts as locked out |
//! | 3 | [`WordsRotation::next_key`] | asks the key index: listed means that the log read is old |
//! | 4 | [`WordsRotation::build`] | seals the new key and keeps [`Pending`], **then** publishes |
//! | 5 | [`settle`] | after any answer, or none, reads the log and does what it says |
//! | 6 | [`SiteRecord::write`](crate::site_record::SiteRecord::write) | seals the record again |
//! | 7 | [`send_master`] | the new key to the apps that proved they keep the old one |
//!
//! The `rotate` and the `revoke` go out in one append, which the store takes whole or not at all.
//! The `rotate` comes first: a log that a thief's rival event froze takes nothing else.
//!
//! A `rotate` needs the words: the lost phone holds master key *n*, and only the words make
//! *n*+1. So the lost phone can sign until the append lands (it can add a key of its own), and
//! nothing after. [`WordsRotation::build`] refuses while the log holds a device the person was not
//! asked about.
//!
//! When another event wins the place, the store records the rotation it refused as a fork by master
//! key *n*+1, and freezes the identity once that key is current. So the next build takes the
//! refused [`Pending`] and rotates twice in the same append, to *n*+2, which no fork names.
//!
//! Like [`crate::holder`]: no I/O, no clock.

use ad4m_hash_chain::{canonical_json, Multikey};
use rand_core::{CryptoRng, RngCore};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};

use crate::build::{revoke, rotate, Signer};
use crate::holder::{at_head, failure, malformed, seed_of, sign_store_request, Failure, MasterKey};
use crate::inbox::{seal, sign_payload, InboxAddress, InboxBody, MASTER_TTL_S};
use crate::link::may_keep_master;
use crate::record::{held_master, DeviceKind, HoldsMaster, PrivateRecord};
use crate::site_record::{clean_name, Marks};
use crate::words::{self, Seed};
use crate::{did_of, event_hash, Event, KelChain, KeyId, KeyLife, KeyState, Op};

fn refusal(reason: &str, detail: impl std::fmt::Display) -> Failure {
    failure("rotation", reason, detail)
}

/// A device key valid at the head of the log, for the screen that asks which ones stay.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Device {
    pub key_id: KeyId,
    pub key: Multikey,
    /// The seq that added it.
    pub added: u64,
    /// The log's mark: `device` (an app or a host), `browser` or `bot`.
    pub life: &'static str,
    /// The log lets it keep the master key.
    pub may_keep_master: bool,
    /// The record's word, which any linked app can write: cleaned, and proof of nothing.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub kind: Option<DeviceKind>,
}

/// The device keys valid at the head of `events`, named from `record` when the page could open it.
pub fn devices(events: &[Value], record: Option<&PrivateRecord>) -> Result<Vec<Device>, Failure> {
    let chain = crate::fold_json(events)?;
    let typed = typed(events)?;
    let state = chain.state();
    Ok(valid_keys(&chain)
        .map(|k| {
            let entry = record.and_then(|r| r.devices.get(&k.id));
            Device {
                key_id: k.id.clone(),
                key: k.sign.clone(),
                added: k.added,
                life: match state.keys[&k.id].life() {
                    KeyLife::Standing => "device",
                    KeyLife::Browser => "browser",
                    KeyLife::Bot => "bot",
                },
                may_keep_master: may_keep_master(&typed, &k.id),
                name: entry.map(|e| clean_name(&e.name)).filter(|n| !n.is_empty()),
                kind: entry.map(|e| e.kind),
            }
        })
        .collect())
}

fn valid_keys(chain: &KelChain) -> impl Iterator<Item = &crate::KeyRecord> {
    let (state, head) = (chain.state(), chain.head().seq);
    state
        .keys
        .values()
        .filter(move |k| state.key_valid_at(&k.id, head))
}

fn typed(events: &[Value]) -> Result<Vec<Event>, Failure> {
    events
        .iter()
        .map(|e| Event::from_json(e).map_err(malformed))
        .collect()
}

/// What the person chose. Every device key valid at the head is in one of the two lists.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Choice {
    /// These go on as they are. The page's own key, when it has one in the log, belongs here.
    pub keep: Vec<KeyId>,
    pub revoke: Vec<KeyId>,
    /// Unix milliseconds: from when the revoked keys are not trusted any more. Without it, from
    /// the moment the store takes the revoke.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub since: Option<u64>,
}

/// A rotation that was built and whose end is not known yet. It holds no secret; the page keeps
/// it beside the sealed new master key until [`settle`] says `Done`.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Pending {
    /// The `rotate` (two of them after a refused one), and the `revoke` when there is one: the
    /// `events` of one
    /// `POST /v1/logs/{scid}/events`.
    pub events: Vec<Event>,
    pub revoke: Vec<KeyId>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub since: Option<u64>,
}

/// The 12 words, while the page changes the master key with them. The seed is wiped on drop.
pub struct WordsRotation {
    seed: Seed,
}

impl WordsRotation {
    pub fn new(entropy: &[u8]) -> Result<Self, Failure> {
        Ok(WordsRotation {
            seed: seed_of(entropy)?,
        })
    }

    /// Master key #0 of the words. `GET /v1/keys/{it}` names the identity, also one that an app
    /// made; a `404` means that no identity has these words.
    pub fn first_key(&self) -> Result<Multikey, Failure> {
        Ok(words::master_key(&self.seed, 0)?.key())
    }

    /// The index of the log's current master key, which the words must make.
    fn current(&self, state: &KeyState) -> Result<u32, Failure> {
        let current = state
            .current_master()
            .ok_or_else(|| failure("master", "Ended", "the identity has ended"))?;
        let index = u32::try_from(state.masters.len() - 1).map_err(malformed)?;
        let ours = state.masters[0].sign == self.first_key()?
            && words::master_key(&self.seed, index)?.key() == current.sign;
        if !ours {
            return Err(failure(
                "master",
                "NotTheseWords",
                "these words do not make the master key of this identity",
            ));
        }
        Ok(index)
    }

    /// The master key after the one current in `events`. The page asks `GET /v1/keys/{it}` before
    /// each [`WordsRotation::build`].
    pub fn next_key(&self, events: &[Value]) -> Result<Multikey, Failure> {
        let chain = crate::fold_json(events)?;
        let index = self.current(chain.state())? + 1;
        Ok(words::master_key(&self.seed, index)?.key())
    }

    /// The `rotate` to master key `index` at the head of `chain`, which takes it.
    fn rotate(&self, chain: &mut KelChain, index: u32, unlink: &[KeyId]) -> Result<Event, Failure> {
        let signer = words::master_key(&self.seed, index)?;
        let salt = bs58::encode(words::salt(&self.seed, index)).into_string();
        let (next, _) = words::next_commitment(&self.seed, index + 1)?;
        let event = rotate(chain, &signer, &salt, Some(next), unlink)?;
        crate::import(chain, std::slice::from_ref(&event))?;
        Ok(event)
    }

    /// The rotation at the head of `events`, with the new master key. Nothing is public yet: the
    /// page first seals the key beside the one it has, and keeps the [`Pending`].
    ///
    /// `owner` is the `did` the key index answered for [`WordsRotation::next_key`], `None` for its
    /// `404`. Refused with `LogBehind` when it is this identity: the store served a log that ends
    /// before a rotation, and a second one at that seq would be a fork.
    ///
    /// `refused` is the [`Pending`] that was sent and that [`settle`] answered `Again` for.
    #[allow(clippy::too_many_arguments)]
    pub fn build(
        &self,
        marks: &Marks,
        events: &[Value],
        owner: Option<&str>,
        choice: &Choice,
        refused: Option<&Pending>,
        now: u64,
    ) -> Result<(MasterKey, Pending), Failure> {
        let mut chain = marks.check(events)?;
        let mut index = self.current(chain.state())? + 1;
        if owner == Some(did_of(chain.id()).as_str()) {
            return Err(failure(
                "log",
                "LogBehind",
                format!("the log ends before the rotation to master key {index}: read it again"),
            ));
        }
        if choice.since.is_some_and(|since| since / 1000 > now) {
            return Err(refusal("Since", "since is later than now"));
        }
        let state = chain.state();
        if let Some(id) = choice
            .revoke
            .iter()
            .find(|id| !state.keys.contains_key(*id))
        {
            return Err(refusal("UnknownDevice", format!("the log has no {id}")));
        }
        if let Some(id) = choice.revoke.iter().find(|id| choice.keep.contains(id)) {
            return Err(refusal("KeepAndRevoke", format!("{id} is in both lists")));
        }
        let new: Vec<&str> = valid_keys(&chain)
            .map(|k| &k.id)
            .filter(|id| !choice.keep.contains(id) && !choice.revoke.contains(id))
            .map(String::as_str)
            .collect();
        if !new.is_empty() {
            return Err(refusal(
                "NewDevices",
                format!("the person was not asked about {}", new.join(", ")),
            ));
        }
        let ending: Vec<KeyId> = valid_keys(&chain)
            .map(|k| k.id.clone())
            .filter(|id| choice.revoke.contains(id))
            .collect();
        // One unlinked before may still be revoked.
        let revoked = unrevoked(state, &choice.revoke);

        let mut signer = words::master_key(&self.seed, index)?;
        let mut out = vec![self.rotate(&mut chain, index, &ending)?];
        if refused.is_some_and(|p| rotates_to(p, &signer.key())) {
            index += 1;
            signer = words::master_key(&self.seed, index)?;
            out.push(self.rotate(&mut chain, index, &[])?);
        }
        if !revoked.is_empty() {
            let event = revoke(&chain, &signer, &revoked, choice.since)?;
            crate::import(&mut chain, std::slice::from_ref(&event))?;
            out.push(event);
        }
        Ok((
            MasterKey::of(index, &signer),
            Pending {
                events: out,
                revoke: revoked,
                since: choice.since,
            },
        ))
    }
}

/// Whether a `rotate` of `pending` makes `key` the master key.
fn rotates_to(pending: &Pending, key: &Multikey) -> bool {
    let mut rotates = pending.events.iter();
    rotates.any(|e| matches!(&e.op, Op::Rotate { master, .. } if master == key))
}

/// The keys of `ids` that the log has and has not revoked, each once.
fn unrevoked(state: &KeyState, ids: &[KeyId]) -> Vec<KeyId> {
    state
        .keys
        .values()
        .filter(|k| k.revoked.is_none() && ids.contains(&k.id))
        .map(|k| k.id.clone())
        .collect()
}

/// What the log says about a [`Pending`].
#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(
    tag = "state",
    rename_all = "lowercase",
    rename_all_fields = "camelCase"
)]
pub enum Settled {
    /// Both landed: the new master key replaces the old one, and the `Pending` goes.
    Done,
    /// Publish these events, then settle again. It needs no words.
    Send { events: Vec<Event> },
    /// Another event took the place, so this rotation cannot land: build again, with the words.
    Again {
        /// The new master key is the log's current one all the same (another app with the same
        /// words made it, at another place): keep it until the next rotation.
        current: bool,
        /// Keys the person locked out that are not revoked.
        left: Vec<KeyId>,
    },
}

/// Reads the end of a rotation from the log `events`: after the store's answer, after a lost one,
/// and at the next visit when `pending` is still there. `master` is the new master key.
pub fn settle(
    marks: &Marks,
    master: &MasterKey,
    pending: &Pending,
    events: &[Value],
) -> Result<Settled, Failure> {
    let chain = marks.check(events)?;
    let state = chain.state();
    if !rotates_to(pending, &master.key()) {
        return Err(malformed("the pending rotation is to another master key"));
    }
    let head = chain.head();
    let mut rest = pending.events.as_slice();
    while let [first, later @ ..] = rest {
        if chain.hash_at(first.seq) != Some(&event_hash(first).map_err(malformed)?) {
            break;
        }
        rest = later;
    }
    let landed = !rest.iter().any(|e| matches!(e.op, Op::Rotate { .. }));
    let current = state.current_master().map(|m| &m.sign) == Some(&master.key());
    let left = unrevoked(state, &pending.revoke);
    if landed && current {
        if left.is_empty() {
            return Ok(Settled::Done);
        }
        let event = revoke(&chain, &master.signer(), &left, pending.since)?;
        return Ok(Settled::Send {
            events: vec![event],
        });
    }
    if let (false, Some(next)) = (landed, rest.first()) {
        if head.seq + 1 < next.seq {
            return Err(failure("log", "OlderLog", "read the log again"));
        }
        if head.seq + 1 == next.seq && next.prev.as_ref() == Some(&head.hash) {
            return Ok(Settled::Send {
                events: rest.to_vec(),
            });
        }
    }
    Ok(Settled::Again { current, left })
}

/// A master key on its way to one device: `PUT path` with exactly `body` and the header
/// `X-Coasys-Request: header`. The store drops it after [`MASTER_TTL_S`].
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Sent {
    pub key_id: KeyId,
    pub path: String,
    pub body: String,
    pub header: String,
}

/// The current master key, sealed to each app that kept the one before: the record says so, the
/// app proved it with that master key ([`held_master`]), its key is valid at the head and the log
/// lets it keep one ([`may_keep_master`]). No browser and no locked-out device is among them.
/// `record` is the one read after the write that followed the rotation. An app that already has
/// this master key gets none.
pub fn send_master<R: CryptoRng + RngCore>(
    master: &MasterKey,
    events: &[Value],
    record: &PrivateRecord,
    store: &str,
    now: u64,
    rng: &mut R,
) -> Result<Vec<Sent>, Failure> {
    let (chain, signer, by) = at_head(master, events)?;
    let typed = typed(events)?;
    let scid = chain.id().clone();
    let mut out = Vec::new();
    for key in valid_keys(&chain) {
        let Some(entry) = record.devices.get(&key.id) else {
            continue;
        };
        let holds = matches!(entry.holds_master, HoldsMaster::Yes | HoldsMaster::Offered)
            && held_master(&chain, &key.id, entry).is_some_and(|index| index < master.index)
            && may_keep_master(&typed, &key.id);
        let (true, Some(enc)) = (holds, &key.enc) else {
            continue;
        };
        let secret = InboxBody::Master {
            did: did_of(&scid),
            index: master.index,
            secret: bs58::encode(&master.secret[..]).into_string().into(),
        };
        let payload =
            sign_payload(key.sign.clone(), secret, now, by.clone(), &signer).map_err(malformed)?;
        let address = InboxAddress::Joined {
            scid: scid.clone(),
            key_id: key.id.clone(),
        };
        let sealed = seal(enc, &address, None, &payload, rng).map_err(malformed)?;
        let path = format!("/v1/inbox/{scid}/{}", key.id);
        let body =
            canonical_json(&json!({ "sealed": sealed, "ttl": MASTER_TTL_S })).map_err(malformed)?;
        let header = sign_store_request(
            master,
            events,
            store,
            "PUT",
            &path,
            body.as_bytes(),
            now,
            rng,
        )?;
        out.push(Sent {
            key_id: key.id.clone(),
            path,
            body,
            header,
        });
    }
    Ok(out)
}
