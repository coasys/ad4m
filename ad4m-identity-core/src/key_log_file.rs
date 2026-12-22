//! The key log as a file that a person downloads, and the check of such a file.
//!
//! The file is the answer of the store's log route, the `LogPage` of section 13 of
//! `docs-src/identity/did-scid-coasys-1.md`, with the whole log in one page and one member more,
//! `keyLogFile`, its version:
//!
//! ```json
//! { "keyLogFile": 1, "events": [], "appendedAt": [], "head": { "scid": "", "seq": 0, "hash": "",
//!   "time": 0, "store": "did:key:…", "sig": "" } }
//! ```
//!
//! | member | what proves it |
//! |---|---|
//! | `events` | themselves: the SCID is the hash of event #0, and each event is signed |
//! | `head` | the store key it names (`coasys:head`): the store held this log at `time` |
//! | `appendedAt` | nothing: the store's word |
//!
//! It holds nothing that the store does not answer to everyone: no secret and no private record.
//! It does not prove that the log goes no further. A file saved before a rotation still checks.

use ad4m_hash_chain::{ChainError, Multikey};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::{did_of, error_code, Event, FoldError, Head, HeadStatement, KelChain, KeyId, KeyLife};

/// The version this build writes and reads.
pub const KEY_LOG_FILE: u64 = 1;

/// Why a file, or a page to make one of, is refused.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum KeyLogError {
    #[error("not the JSON of a key log: {0}")]
    Malformed(String),
    #[error("this file is no key log file")]
    NotAKeyLogFile,
    #[error("this key log file has version {0}, and this build reads {KEY_LOG_FILE}")]
    Version(u64),
    #[error("the log does not hold: {0}")]
    Log(ChainError<FoldError>),
    #[error("the log is of {0}")]
    OtherIdentity(String),
    #[error("the log ends at line {got}, and its signed head is at line {want}")]
    Truncated { want: u64, got: u64 },
    #[error("the signed head does not name the end of this log")]
    Head,
    #[error("the store's signature of the head does not hold")]
    HeadSignature,
    #[error("the log lacks what was read before, at seq {0}")]
    OlderLog(u64),
    #[error("the log holds another event at seq {0} than was read before")]
    ForkedLog(u64),
}

impl KeyLogError {
    pub fn name(&self) -> &'static str {
        match self {
            KeyLogError::Malformed(_) => "Malformed",
            KeyLogError::NotAKeyLogFile => "NotAKeyLogFile",
            KeyLogError::Version(_) => "Version",
            KeyLogError::Log(_) => "Log",
            KeyLogError::OtherIdentity(_) => "OtherIdentity",
            KeyLogError::Truncated { .. } => "Truncated",
            KeyLogError::Head => "Head",
            KeyLogError::HeadSignature => "HeadSignature",
            KeyLogError::OlderLog(_) => "OlderLog",
            KeyLogError::ForkedLog(_) => "ForkedLog",
        }
    }

    /// The error of the replay, for [`KeyLogError::Log`].
    pub fn log_code(&self) -> Option<Value> {
        match self {
            KeyLogError::Log(e) => Some(error_code(e)),
            _ => None,
        }
    }
}

/// The store's signed head (`ad4m_ldk::identity::SignedHead`, member for member).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct FileHead {
    pub scid: String,
    pub seq: u64,
    pub hash: String,
    pub time: u64,
    pub store: String,
    pub sig: String,
}

impl FileHead {
    fn signed_by(&self, trusted: &[Multikey]) -> bool {
        HeadStatement {
            scid: &self.scid,
            seq: self.seq,
            hash: &self.hash,
            time: self.time,
            store: &self.store,
        }
        .verify(&self.sig, trusted)
    }
}

/// `E` is [`Event`], or [`Value`] to find out why an event was refused.
#[derive(Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct File<E> {
    key_log_file: u64,
    events: Vec<E>,
    appended_at: Vec<u64>,
    head: FileHead,
}

/// An answer of `GET /v1/logs/{scid}?from=`; its other members do not go into the file.
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Page {
    pub events: Vec<Value>,
    pub appended_at: Vec<u64>,
    pub head: FileHead,
}

/// A device key valid at the end of the log.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ValidKey {
    pub key_id: KeyId,
    pub key: Multikey,
    pub kind: &'static str,
}

/// What a checked file says.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct KeyLog {
    pub scid: String,
    pub did: String,
    /// Events in the log.
    pub lines: u64,
    pub head: Head,
    /// Unix seconds: when the store took the last line, by its own clock.
    pub time: u64,
    /// The `did:key` of the store that signed the head.
    pub store: String,
    /// Whether the caller trusts that store. Anyone can sign a head with a key of their own.
    pub store_trusted: bool,
    /// The current master key's id and public key; absent once the identity has ended.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub master: Option<MasterId>,
    pub keys: Vec<ValidKey>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct MasterId {
    pub key_id: KeyId,
    pub key: Multikey,
}

/// The file of the log of `scid`, from the store's pages in the order they were read, from seq 0
/// to the head. `used` is the newest head the caller used of this log, if any: a store that
/// answers an older or another log gets no file.
pub fn write(scid: &str, pages: Vec<Page>, used: Option<&Head>) -> Result<String, KeyLogError> {
    let head = pages
        .last()
        .map(|p| p.head.clone())
        .ok_or_else(|| KeyLogError::Malformed("no page".into()))?;
    let (mut events, mut appended_at) = (Vec::new(), Vec::new());
    for page in pages {
        for event in &page.events {
            events.push(
                Event::from_json(event).map_err(|e| KeyLogError::Log(ChainError::Policy(e)))?,
            );
        }
        appended_at.extend(page.appended_at);
    }
    let file = File {
        key_log_file: KEY_LOG_FILE,
        events,
        appended_at,
        head,
    };
    let chain = check(&file, Some(scid))?;
    if let Some(used) = used {
        match chain.hash_at(used.seq) {
            None => return Err(KeyLogError::OlderLog(used.seq)),
            Some(hash) if *hash != used.hash => return Err(KeyLogError::ForkedLog(used.seq)),
            Some(_) => {}
        }
    }
    serde_json::to_string(&file).map_err(|e| KeyLogError::Malformed(e.to_string()))
}

/// Checks the text of a file: every event from #0, and the store's head at the last one.
/// `scid` is the identity the caller expects, if it expects one; `trusted` are the store keys
/// (multikeys) it trusts.
pub fn verify(text: &str, scid: Option<&str>, trusted: &[Multikey]) -> Result<KeyLog, KeyLogError> {
    #[derive(Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Marked {
        key_log_file: Option<u64>,
    }
    let malformed = |e: serde_json::Error| KeyLogError::Malformed(e.to_string());
    match serde_json::from_str::<Marked>(text)
        .map_err(malformed)?
        .key_log_file
    {
        None => return Err(KeyLogError::NotAKeyLogFile),
        Some(KEY_LOG_FILE) => {}
        Some(other) => return Err(KeyLogError::Version(other)),
    }
    // From the text, not through `Value`: an event that names a member twice is refused.
    let file: File<Event> =
        serde_json::from_str(text).map_err(|e| {
            match serde_json::from_str::<File<Value>>(text).map(|f| crate::fold_json(&f.events)) {
                Ok(Err(log)) => KeyLogError::Log(log),
                _ => malformed(e),
            }
        })?;
    let chain = check(&file, scid)?;
    let (state, head) = (chain.state(), chain.head());
    Ok(KeyLog {
        scid: chain.id().clone(),
        did: did_of(chain.id()),
        lines: file.events.len() as u64,
        time: file.head.time,
        store_trusted: file.head.signed_by(trusted),
        store: file.head.store,
        master: state.current_master().map(|m| MasterId {
            key_id: m.id.clone(),
            key: m.sign.clone(),
        }),
        keys: state
            .keys
            .values()
            .filter(|k| state.key_valid_at(&k.id, head.seq))
            .map(|k| ValidKey {
                key_id: k.id.clone(),
                key: k.sign.clone(),
                kind: match k.life() {
                    KeyLife::Standing => "device",
                    KeyLife::Browser => "browser",
                    KeyLife::Bot => "bot",
                },
            })
            .collect(),
        head,
    })
}

fn check(file: &File<Event>, scid: Option<&str>) -> Result<KelChain, KeyLogError> {
    let chain = crate::fold(&file.events).map_err(KeyLogError::Log)?;
    if scid.is_some_and(|scid| scid != chain.id()) {
        return Err(KeyLogError::OtherIdentity(did_of(chain.id())));
    }
    let (at, head) = (chain.head(), &file.head);
    if head.scid == *chain.id() && head.seq > at.seq {
        return Err(KeyLogError::Truncated {
            want: head.seq + 1,
            got: at.seq + 1,
        });
    }
    if head.scid != *chain.id() || head.seq != at.seq || head.hash != at.hash {
        return Err(KeyLogError::Head);
    }
    let own = head.store.strip_prefix("did:key:").unwrap_or_default();
    if !head.signed_by(&[own.to_string()]) {
        return Err(KeyLogError::HeadSignature);
    }
    if file.appended_at.len() != file.events.len() {
        return Err(KeyLogError::Malformed("one appendedAt per event".into()));
    }
    Ok(chain)
}
