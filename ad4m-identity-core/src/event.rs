//! The five events of a key log (section 3 of `docs-src/identity/did-scid-coasys-1.md`) and
//! their strict JSON form.
//!
//! An event is parsed only through [`Event::from_json`] (the serde `Deserialize` impl calls it),
//! which refuses unknown ops, unknown fields, floats, integers at or above 2^53, `kind` other
//! than `human`, `bot` and `sign-in`, and any JSON that would not serialise back to the same value. The
//! last rule keeps the event hash a receiver computes equal to the hash of the bytes it got.
//! Text is read by [`Event::from_json_text`] or the `Deserialize` impl, which also refuse an
//! object that names one member twice: one text must not carry two events.

use ad4m_hash_chain::{canonical_json, CanonError, Entry, Hash, Multikey, Proof};
use serde::de::{MapAccess, SeqAccess, Visitor};
use serde::ser::SerializeMap;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use serde_json::{Map, Value};

use crate::policy::{FoldError, FormatError};
use crate::recovery::{Approval, GuardianPolicy};
use crate::KeyId;

/// One key-log event. Its fields do not change: a new field is a new format.
#[derive(Clone, Debug, PartialEq)]
pub struct Event {
    pub format: String,
    pub scid: String,
    pub seq: u64,
    pub prev: Option<Hash>,
    pub op: Op,
    /// Data Integrity proofs; outside the event hash. Serialised only when not empty.
    pub proof: Vec<Proof>,
}

/// The operation of an event, serialised flat into the event with its tag in `op`.
#[derive(Clone, Debug, PartialEq)]
pub enum Op {
    Incept {
        kind: Kind,
        master: Multikey,
        next: Hash,
        add: Vec<DeviceKey>,
    },
    /// Exactly one key. `co_sig` is the new key's claim co-signature; `fold` does not
    /// read it.
    Add {
        add: Vec<DeviceKey>,
        offer: String,
        co_sig: String,
    },
    /// `since` (ms since the epoch) is the time from which the person no longer trusts the
    /// keys; left out of the JSON when absent, meaning the revoke's own append time.
    Revoke {
        revoke: Vec<KeyId>,
        since: Option<u64>,
    },
    /// One active device, node or bot key signs nothing new from this seq on. Signed by the
    /// master key or by the key itself.
    Unlink { unlink: KeyId },
    /// `unlink` lists device keys the rotation drops: each is unlinked at this seq, as by an
    /// `unlink` event (never revoked: links it made earlier stay valid). Left out of the JSON
    /// when empty; an explicit `"unlink": []` is refused. `recovery` (format 2 only; left out of
    /// the JSON when absent) replaces the guardian policy hash at once; a rotate without it keeps
    /// the hash the log holds.
    Rotate {
        master: Multikey,
        salt: String,
        next: Option<Hash>,
        unlink: Vec<KeyId>,
        recovery: Option<Hash>,
    },
    /// Format 2. Commits the log to a guardian policy: `recovery` is the hash of the policy
    /// ([`crate::policy_hash`]); the policy itself stays private until a `recover` reveals it.
    /// Signed by the master key. A later `guard` replaces the commitment.
    Guard { recovery: Hash },
    /// Format 2. Hands the identity to a new master key on the approval of its guardians. It has
    /// no proof by a key of this log: the guardians' `approvals` are the authority, and the new
    /// master signs it to show it holds the key. It ends every device key (`unlink` lists them
    /// all, in the order of the state) and the old master, and keeps the DID.
    Recover {
        policy: GuardianPolicy,
        new_master: Multikey,
        next: Hash,
        /// The in-person nonces the recovering device issued, one per approval, each the
        /// base58btc of 16 bytes. The new master signs them with the event: an approval whose
        /// nonce is not listed here, or that repeats another's, does not count.
        nonces: Vec<String>,
        approvals: Vec<Approval>,
        unlink: Vec<KeyId>,
    },
}

impl Op {
    /// The wire name of the operation (`"incept"`, `"add"`, …).
    pub fn name(&self) -> &'static str {
        match self {
            Op::Incept { .. } => "incept",
            Op::Add { .. } => "add",
            Op::Revoke { .. } => "revoke",
            Op::Unlink { .. } => "unlink",
            Op::Rotate { .. } => "rotate",
            Op::Guard { .. } => "guard",
            Op::Recover { .. } => "recover",
        }
    }
}

/// A device key as the log lists it. Serialises flat:
/// `{id, sign, enc}` · `{id, sign, enc, kind: "bot"}` · `{id, sign, enc, kind: "sign-in"}`.
#[derive(Clone, Debug, PartialEq)]
pub struct DeviceKey {
    pub id: KeyId,
    pub sign: Multikey,
    pub enc: Multikey,
    pub life: KeyLife,
}

/// The mark a device key carries in the log. Every kind is valid until revoked or unlinked.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum KeyLife {
    /// No `kind`.
    Standing,
    /// `kind: "bot"`.
    Bot,
    /// `kind: "sign-in"`: a key that only proves the person is here. It signs logins and store
    /// requests; what it signs otherwise does not count as the person's
    /// ([`crate::KeyState::speaks_for_person`]). Which logins it may sign is the host's rule
    /// ([`crate::link::life_may_keep_master`] and the `client: web` rule of the device module).
    SignIn,
}

/// The kind of identity. `Human` is a person. `Group` is reserved: the fold refuses an `incept`
/// that names it (`parse_kind` reads `"human"` only), so no log of that kind exists yet. The
/// variant exists so that a rule on the kind of a log (only a person may be a guardian) has a
/// value to refuse.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum Kind {
    Human,
    Group,
}

impl Entry for Event {
    fn seq(&self) -> u64 {
        self.seq
    }
    fn prev(&self) -> Option<&Hash> {
        self.prev.as_ref()
    }
    fn proofs(&self) -> &[Proof] {
        &self.proof
    }
}

impl Serialize for DeviceKey {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut map = serializer.serialize_map(None)?;
        map.serialize_entry("id", &self.id)?;
        map.serialize_entry("sign", &self.sign)?;
        map.serialize_entry("enc", &self.enc)?;
        match self.life {
            KeyLife::Standing => {}
            KeyLife::Bot => map.serialize_entry("kind", "bot")?,
            KeyLife::SignIn => map.serialize_entry("kind", "sign-in")?,
        }
        map.end()
    }
}

impl<'de> Deserialize<'de> for DeviceKey {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let value = Value::deserialize(deserializer)?;
        check_canonical(&value).map_err(serde::de::Error::custom)?;
        parse_device_key(&value).map_err(serde::de::Error::custom)
    }
}

impl Serialize for Event {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut map = serializer.serialize_map(None)?;
        map.serialize_entry("format", &self.format)?;
        map.serialize_entry("scid", &self.scid)?;
        map.serialize_entry("seq", &self.seq)?;
        map.serialize_entry("prev", &self.prev)?;
        map.serialize_entry("op", self.op.name())?;
        match &self.op {
            Op::Incept {
                kind,
                master,
                next,
                add,
            } => {
                map.serialize_entry("kind", kind)?;
                map.serialize_entry("master", master)?;
                map.serialize_entry("next", next)?;
                map.serialize_entry("add", add)?;
            }
            Op::Add { add, offer, co_sig } => {
                map.serialize_entry("add", add)?;
                map.serialize_entry("offer", offer)?;
                map.serialize_entry("coSig", co_sig)?;
            }
            Op::Revoke { revoke, since } => {
                map.serialize_entry("revoke", revoke)?;
                if let Some(since) = since {
                    map.serialize_entry("since", since)?;
                }
            }
            Op::Unlink { unlink } => map.serialize_entry("unlink", unlink)?,
            Op::Rotate {
                master,
                salt,
                next,
                unlink,
                recovery,
            } => {
                map.serialize_entry("master", master)?;
                map.serialize_entry("salt", salt)?;
                map.serialize_entry("next", next)?;
                if !unlink.is_empty() {
                    map.serialize_entry("unlink", unlink)?;
                }
                if let Some(recovery) = recovery {
                    map.serialize_entry("recovery", recovery)?;
                }
            }
            Op::Guard { recovery } => map.serialize_entry("recovery", recovery)?,
            Op::Recover {
                policy,
                new_master,
                next,
                nonces,
                approvals,
                unlink,
            } => {
                map.serialize_entry("policy", policy)?;
                map.serialize_entry("newMaster", new_master)?;
                map.serialize_entry("next", next)?;
                map.serialize_entry("nonces", nonces)?;
                map.serialize_entry("approvals", approvals)?;
                map.serialize_entry("unlink", unlink)?;
            }
        }
        if !self.proof.is_empty() {
            map.serialize_entry("proof", &self.proof)?;
        }
        map.end()
    }
}

impl<'de> Deserialize<'de> for Event {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let read = Members::deserialize(deserializer)?;
        Event::from_members(read).map_err(serde::de::Error::custom)
    }
}

/// A JSON value read from text, with the first member name an object repeated, if any. A
/// `serde_json::Value` keeps only the last of two members of one name, so a duplicate (refused
/// by I-JSON, RFC 7493 section 2.3, and by rule P6) must be seen while the text is read.
struct Members {
    value: Value,
    duplicate: Option<String>,
}

impl Members {
    fn leaf(value: Value) -> Self {
        Members {
            value,
            duplicate: None,
        }
    }
}

impl<'de> Deserialize<'de> for Members {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        deserializer.deserialize_any(MembersVisitor)
    }
}

/// Builds the same `Value` as `serde_json`'s own visitor, and notes a repeated member name.
struct MembersVisitor;

impl<'de> Visitor<'de> for MembersVisitor {
    type Value = Members;

    fn expecting(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.write_str("a JSON value")
    }

    fn visit_bool<E>(self, v: bool) -> Result<Members, E> {
        Ok(Members::leaf(Value::Bool(v)))
    }

    fn visit_i64<E>(self, v: i64) -> Result<Members, E> {
        Ok(Members::leaf(Value::from(v)))
    }

    fn visit_u64<E>(self, v: u64) -> Result<Members, E> {
        Ok(Members::leaf(Value::from(v)))
    }

    fn visit_f64<E>(self, v: f64) -> Result<Members, E> {
        Ok(Members::leaf(
            serde_json::Number::from_f64(v).map_or(Value::Null, Value::Number),
        ))
    }

    fn visit_str<E>(self, v: &str) -> Result<Members, E> {
        Ok(Members::leaf(Value::String(v.to_string())))
    }

    fn visit_string<E>(self, v: String) -> Result<Members, E> {
        Ok(Members::leaf(Value::String(v)))
    }

    fn visit_unit<E>(self) -> Result<Members, E> {
        Ok(Members::leaf(Value::Null))
    }

    fn visit_none<E>(self) -> Result<Members, E> {
        Ok(Members::leaf(Value::Null))
    }

    fn visit_some<D: Deserializer<'de>>(self, deserializer: D) -> Result<Members, D::Error> {
        Members::deserialize(deserializer)
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Members, A::Error> {
        let mut items = Vec::new();
        let mut duplicate = None;
        while let Some(item) = seq.next_element::<Members>()? {
            duplicate = duplicate.or(item.duplicate);
            items.push(item.value);
        }
        Ok(Members {
            value: Value::Array(items),
            duplicate,
        })
    }

    fn visit_map<A: MapAccess<'de>>(self, mut access: A) -> Result<Members, A::Error> {
        let mut map = Map::new();
        let mut duplicate = None;
        while let Some(key) = access.next_key::<String>()? {
            let item = access.next_value::<Members>()?;
            duplicate = duplicate.or(item.duplicate);
            if map.contains_key(&key) {
                duplicate = duplicate.or(Some(key.clone()));
            }
            map.insert(key, item.value);
        }
        Ok(Members {
            value: Value::Object(map),
            duplicate,
        })
    }
}

/// The members every event carries, whatever its op.
const COMMON_FIELDS: &[&str] = &["format", "scid", "seq", "prev", "op", "proof"];
/// The members of a device key.
const DEVICE_KEY_FIELDS: &[&str] = &["id", "sign", "enc", "kind"];

impl Event {
    /// Parses one event from its JSON text: [`Event::from_json`], after refusing text that is
    /// not JSON (`NotJson`) and an object anywhere in it that names one member twice
    /// (`DuplicateMember`, rule P6). Text from outside goes through this (or the `Deserialize`
    /// impl, which applies the same check): a `Value` parsed elsewhere has already dropped all
    /// but one of two members of one name, and a parser keeping the other would read another event.
    pub fn from_json_text(text: &str) -> Result<Event, FoldError> {
        let read: Members = serde_json::from_str(text)
            .map_err(|e| format_err(FormatError::NotJson(e.to_string())))?;
        Event::from_members(read)
    }

    fn from_members(read: Members) -> Result<Event, FoldError> {
        if let Some(name) = read.duplicate {
            return Err(format_err(FormatError::DuplicateMember(name)));
        }
        Event::from_json(&read.value)
    }

    /// Parses one event from JSON under the parsing rules P1–P7 of the format
    /// spec. A `Value` cannot hold a duplicate member name; text is read with
    /// [`Event::from_json_text`].
    pub fn from_json(value: &Value) -> Result<Event, FoldError> {
        // The format comes first: a later format is named with its seq before format 1's
        // canonical form or any other format-1 rule can call the event invalid.
        if let Some(format) = value.get("format").and_then(Value::as_str) {
            if crate::format_number(format).is_none() {
                return Err(format_err(FormatError::Version {
                    format: format.to_string(),
                    seq: value.get("seq").and_then(Value::as_u64),
                }));
            }
        }
        check_canonical(value)?;
        let map = value
            .as_object()
            .ok_or_else(|| format_err(FormatError::Type("event".into())))?;
        let format = string(map, "format")?;
        let op_name = string(map, "op")?;
        let number = crate::format_number(&format)
            .ok_or_else(|| format_err(FormatError::Type("format".into())))?;
        let op_fields: &[&str] = match op_name.as_str() {
            "guard" if number >= 2 => &["recovery"],
            "recover" if number >= 2 => &[
                "policy",
                "newMaster",
                "next",
                "nonces",
                "approvals",
                "unlink",
            ],
            "incept" => &["kind", "master", "next", "add"],
            "add" => &["add", "offer", "coSig"],
            "revoke" => &["revoke", "since"],
            "unlink" => &["unlink"],
            "rotate" if number >= 2 => &["master", "salt", "next", "unlink", "recovery"],
            "rotate" => &["master", "salt", "next", "unlink"],
            _ => return Err(format_err(FormatError::UnknownOp(op_name))),
        };
        for key in map.keys() {
            if !COMMON_FIELDS.contains(&key.as_str()) && !op_fields.contains(&key.as_str()) {
                return Err(format_err(FormatError::UnknownField(key.clone())));
            }
        }
        let op = match op_name.as_str() {
            "incept" => Op::Incept {
                kind: parse_kind(&string(map, "kind")?)?,
                master: string(map, "master")?,
                next: string(map, "next")?,
                add: device_keys(map)?,
            },
            "add" => Op::Add {
                add: device_keys(map)?,
                offer: string(map, "offer")?,
                co_sig: string(map, "coSig")?,
            },
            "revoke" => Op::Revoke {
                revoke: strings(map, "revoke")?,
                since: match map.get("since") {
                    None => None,
                    Some(_) => Some(integer(map, "since")?),
                },
            },
            "unlink" => Op::Unlink {
                unlink: string(map, "unlink")?,
            },
            "guard" => Op::Guard {
                recovery: string(map, "recovery")?,
            },
            "recover" => Op::Recover {
                policy: typed(map, "policy")?,
                new_master: string(map, "newMaster")?,
                next: string(map, "next")?,
                nonces: strings(map, "nonces")?,
                approvals: typed(map, "approvals")?,
                unlink: strings(map, "unlink")?,
            },
            _ => Op::Rotate {
                master: string(map, "master")?,
                salt: string(map, "salt")?,
                next: optional_string(map, "next")?,
                unlink: match map.get("unlink") {
                    None => Vec::new(),
                    Some(_) => {
                        let list = strings(map, "unlink")?;
                        if list.is_empty() {
                            return Err(format_err(FormatError::NotCanonical(
                                "an empty `unlink` on rotate must be left out".into(),
                            )));
                        }
                        list
                    }
                },
                recovery: match map.get("recovery") {
                    None => None,
                    Some(_) => Some(string(map, "recovery")?),
                },
            },
        };
        let proof = match map.get("proof") {
            None => Vec::new(),
            Some(Value::Array(items)) if items.is_empty() => {
                return Err(format_err(FormatError::NotCanonical(
                    "an empty `proof` must be left out".into(),
                )))
            }
            Some(Value::Array(items)) => items
                .iter()
                .map(|p| {
                    serde_json::from_value::<Proof>(p.clone())
                        .map_err(|e| format_err(FormatError::Proof(e.to_string())))
                })
                .collect::<Result<_, _>>()?,
            Some(_) => return Err(format_err(FormatError::Type("proof".into()))),
        };
        let event = Event {
            format,
            scid: string(map, "scid")?,
            seq: integer(map, "seq")?,
            prev: optional_string(map, "prev")?,
            op,
            proof,
        };
        let back = serde_json::to_value(&event)
            .map_err(|e| format_err(FormatError::NotCanonical(e.to_string())))?;
        if &back != value {
            return Err(format_err(FormatError::NotCanonical(
                "the event does not serialise back to the same JSON".into(),
            )));
        }
        Ok(event)
    }

    /// The event as canonical JSON text, proofs included: the form on the wire and on disk.
    pub fn to_canonical_json(&self) -> Result<String, FormatError> {
        ad4m_hash_chain::entry_json(self).map_err(FormatError::from)
    }
}

fn format_err(e: FormatError) -> FoldError {
    FoldError::Format(e)
}

/// Refuses floats and integers outside ±(2^53 − 1) anywhere in `value` (P1), and a canonical
/// text longer than `EVENT_MAX_BYTES` (P7).
fn check_canonical(value: &Value) -> Result<(), FoldError> {
    let text = canonical_json(value).map_err(|e| format_err(FormatError::from(e)))?;
    if text.len() > crate::EVENT_MAX_BYTES {
        return Err(format_err(FormatError::TooLarge(text.len())));
    }
    Ok(())
}

impl From<CanonError> for FormatError {
    fn from(e: CanonError) -> Self {
        match e {
            CanonError::Float(n) => FormatError::Float(n),
            CanonError::Integer(n) => FormatError::BigInteger(n),
            CanonError::NotObject => FormatError::Type("event".into()),
            CanonError::Serde(reason) => FormatError::NotCanonical(reason),
            CanonError::NotCanonical => {
                FormatError::NotCanonical(CanonError::NotCanonical.to_string())
            }
        }
    }
}

fn field<'a>(map: &'a Map<String, Value>, name: &str) -> Result<&'a Value, FoldError> {
    map.get(name)
        .ok_or_else(|| format_err(FormatError::Missing(name.to_string())))
}

fn string(map: &Map<String, Value>, name: &str) -> Result<String, FoldError> {
    field(map, name)?
        .as_str()
        .map(str::to_string)
        .ok_or_else(|| format_err(FormatError::Type(name.to_string())))
}

/// A member read through serde into `T`; a member of the wrong shape is a `Type` error.
fn typed<T: serde::de::DeserializeOwned>(
    map: &Map<String, Value>,
    name: &str,
) -> Result<T, FoldError> {
    serde_json::from_value(field(map, name)?.clone())
        .map_err(|_| format_err(FormatError::Type(name.to_string())))
}

fn optional_string(map: &Map<String, Value>, name: &str) -> Result<Option<String>, FoldError> {
    match field(map, name)? {
        Value::Null => Ok(None),
        Value::String(s) => Ok(Some(s.clone())),
        _ => Err(format_err(FormatError::Type(name.to_string()))),
    }
}

fn integer(map: &Map<String, Value>, name: &str) -> Result<u64, FoldError> {
    field(map, name)?
        .as_u64()
        .ok_or_else(|| format_err(FormatError::Type(name.to_string())))
}

fn strings(map: &Map<String, Value>, name: &str) -> Result<Vec<String>, FoldError> {
    let items = field(map, name)?
        .as_array()
        .ok_or_else(|| format_err(FormatError::Type(name.to_string())))?;
    items
        .iter()
        .map(|v| {
            v.as_str()
                .map(str::to_string)
                .ok_or_else(|| format_err(FormatError::Type(name.to_string())))
        })
        .collect()
}

fn device_keys(map: &Map<String, Value>) -> Result<Vec<DeviceKey>, FoldError> {
    field(map, "add")?
        .as_array()
        .ok_or_else(|| format_err(FormatError::Type("add".into())))?
        .iter()
        .map(parse_device_key)
        .collect()
}

fn parse_kind(kind: &str) -> Result<Kind, FoldError> {
    match kind {
        "human" => Ok(Kind::Human),
        other => Err(format_err(FormatError::UnsupportedKind(other.to_string()))),
    }
}

fn parse_device_key(value: &Value) -> Result<DeviceKey, FoldError> {
    let map = value
        .as_object()
        .ok_or_else(|| format_err(FormatError::Type("add".into())))?;
    for key in map.keys() {
        if !DEVICE_KEY_FIELDS.contains(&key.as_str()) {
            return Err(format_err(FormatError::UnknownField(key.clone())));
        }
    }
    let life = match map.get("kind") {
        None => KeyLife::Standing,
        Some(Value::String(kind)) if kind == "bot" => KeyLife::Bot,
        Some(Value::String(kind)) if kind == "sign-in" => KeyLife::SignIn,
        Some(Value::String(kind)) => {
            return Err(format_err(FormatError::UnsupportedKind(kind.clone())))
        }
        Some(_) => return Err(format_err(FormatError::Type("kind".into()))),
    };
    Ok(DeviceKey {
        id: string(map, "id")?,
        sign: string(map, "sign")?,
        enc: string(map, "enc")?,
        life,
    })
}
