//! The verdict of a link: does it count, and where is it shown. A pure function of the link's
//! signature, its anchor, what the signer's log says up to its trusted seq, and where the link
//! entered the space's ordered history. No I/O: the caller reads the log (the key map in
//! `cache.rs`) and the order.
//!
//! | Verdict | Logic reads (values, counts, votes, roles, ordering) | Display reads |
//! |---|---|---|
//! | `Valid` | count | show |
//! | `Invalid(reason)` | exclude | hide |
//! | `CantCheck` | exclude until a re-check | show, with the verdict |
//! | `Flagged` | exclude | show, with the verdict |
//!
//! On wasm32 the web executor counts every shown verdict instead ([`LinkVerdict::counts`]):
//! no key log can be fetched in a tab, so `cantCheck` is the best verdict an anchored link
//! gets there — the interim of `web/stubs/AGENTS.md`, until native identity lands on wasm32
//! and `cantCheck` is a transient verdict again.

use ad4m_identity_core::KeyState;
use serde::{Deserialize, Serialize};
use ts_rs::TS;

/// Whether a link counts.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(tag = "kind", content = "reason", rename_all = "camelCase")]
#[ts(export)]
pub enum LinkVerdict {
    /// Every check holds.
    Valid,
    /// A check fails for good.
    Invalid(InvalidReason),
    /// The signer's log is not known up to the anchor yet (the store did not answer, or its
    /// trusted head is below the anchor). A re-check runs when the log is known.
    CantCheck,
    /// The signer's key was valid at the anchor, but the link entered the space's ordered
    /// history after the key's `revoke` entered it — or nothing orders them. It waits for
    /// the space's order (identity slice 3.B), which can lift it.
    Flagged,
}

/// Why a link is `Invalid`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub enum InvalidReason {
    /// The signature does not hold under the signer's key.
    BadSignature,
    /// The link has an anchor, but no log lists the signer, or the log the key index names
    /// does not list it.
    NotListed,
    /// The signer is a master key. A master signs log events, never content.
    MasterKey,
    /// The anchor is before the seq that added the key.
    NotYetValid,
    /// The key was revoked at or before the anchor.
    Revoked,
    /// The key was unlinked at or before the anchor.
    Unlinked,
}

impl InvalidReason {
    fn name(self) -> &'static str {
        match self {
            InvalidReason::BadSignature => "badSignature",
            InvalidReason::NotListed => "notListed",
            InvalidReason::MasterKey => "masterKey",
            InvalidReason::NotYetValid => "notYetValid",
            InvalidReason::Revoked => "revoked",
            InvalidReason::Unlinked => "unlinked",
        }
    }

    fn from_name(name: &str) -> Option<InvalidReason> {
        [
            InvalidReason::BadSignature,
            InvalidReason::NotListed,
            InvalidReason::MasterKey,
            InvalidReason::NotYetValid,
            InvalidReason::Revoked,
            InvalidReason::Unlinked,
        ]
        .into_iter()
        .find(|r| r.name() == name)
    }
}

impl LinkVerdict {
    /// Logic reads count the link.
    ///
    /// The web executor's interim policy: on wasm32 every shown verdict counts (`cantCheck`
    /// included, `invalid` never). A tab can never fetch a key log, so `cantCheck` is the
    /// best verdict an anchored link gets there, and its links must still hydrate the models
    /// a UI reads. Temporary until native identity lands on wasm32 — see
    /// `web/stubs/AGENTS.md`.
    pub fn counts(&self) -> bool {
        #[cfg(target_arch = "wasm32")]
        {
            self.shown()
        }
        #[cfg(not(target_arch = "wasm32"))]
        {
            matches!(self, LinkVerdict::Valid)
        }
    }

    /// The link may decide an authority question: which SDNA action a write runs, whether a
    /// role grant or tombstone holds, whether a signed expression verifies. `Valid` only, on
    /// every target: the wasm32 interim policy of [`Self::counts`] lets `cantCheck` hydrate
    /// models, but a link no one verified must not grant, revoke or define anything.
    pub fn authorizes(&self) -> bool {
        matches!(self, LinkVerdict::Valid)
    }

    /// Display reads show the link (all but `Invalid`).
    pub fn shown(&self) -> bool {
        !matches!(self, LinkVerdict::Invalid(_))
    }

    /// The verdict as the link store keeps it: `valid`, `invalid:<reason>`, `cantCheck`,
    /// `flagged`.
    pub fn stored(&self) -> String {
        match self {
            LinkVerdict::Valid => "valid".into(),
            LinkVerdict::Invalid(reason) => format!("invalid:{}", reason.name()),
            LinkVerdict::CantCheck => "cantCheck".into(),
            LinkVerdict::Flagged => "flagged".into(),
        }
    }

    /// The verdict from its stored form; `None` for a form [`LinkVerdict::stored`] never writes.
    pub fn from_stored(s: &str) -> Option<LinkVerdict> {
        match s {
            "valid" => Some(LinkVerdict::Valid),
            "cantCheck" => Some(LinkVerdict::CantCheck),
            "flagged" => Some(LinkVerdict::Flagged),
            _ => s
                .strip_prefix("invalid:")
                .and_then(InvalidReason::from_name)
                .map(LinkVerdict::Invalid),
        }
    }

    /// The verdict with the judge's version, `<stored>@<VERIFIER_VERSION>`: what the link rows
    /// persist (`perspectives/link_rows.rs`), so a reload can tell whether a stored verdict is
    /// this judge's own or one a rebuild must decide again.
    pub fn versioned(&self) -> String {
        format!("{}@{}", self.stored(), VERIFIER_VERSION)
    }

    /// The verdict a link row persisted, or `None` when it must be judged again: no stored
    /// verdict, an older [`VERIFIER_VERSION`], or a stored form [`LinkVerdict::from_stored`]
    /// rejects.
    pub fn from_versioned(s: Option<&str>) -> Option<LinkVerdict> {
        let (stored, version) = s?.rsplit_once('@')?;
        if version.parse::<u32>().ok() != Some(VERIFIER_VERSION) {
            return None;
        }
        LinkVerdict::from_stored(stored)
    }
}

/// The version of the judge a persisted verdict carries (`versioned`): `1` since verdicts
/// were persisted with the link rows.
///
/// The web executor keeps the store's `ad4m:linkVerdict` with each link row it mirrors to
/// SQLite, so a restart reloads the store without re-judging every proof. A row whose
/// verdict another version wrote is judged once more on load and re-persisted; changing how
/// [`judge`] decides means bumping this number.
pub const VERIFIER_VERSION: u32 = 1;

/// What the signer's log says, as the key map holds it.
#[derive(Clone, Copy, Debug)]
pub enum SignerLog<'a> {
    /// A log lists the signer. `trusted`: the seq of its accepted, store-signed head. Nothing
    /// past it counts.
    Listed { state: &'a KeyState, trusted: u64 },
    /// No log lists the signer: the key index does not know it, or the log it names does not
    /// list it.
    NoLog,
    /// Nothing is known: the lookup failed or did not run.
    Unknown,
}

/// The inputs of [`judge`].
#[derive(Clone, Copy, Debug)]
pub struct LinkFacts<'a> {
    /// The signature holds under the signer's `did:key` (the old signed bytes without an
    /// anchor, `coasys:link` over `{data, timestamp, anchor}` with one).
    pub signature_holds: bool,
    /// The signer's signing multikey.
    pub signer: &'a str,
    /// The seq of the signer's log that the link names; `None` for a link without one.
    pub anchor: Option<u64>,
    pub log: SignerLog<'a>,
    /// Where the link entered the space's ordered history, compared with the `revoke` of its
    /// key: `Some(true)` after it, `Some(false)` before it, `None` when nothing orders them.
    /// `Some(false)` when this store already counted the link as `Valid` before the
    /// revocation reached the key map.
    pub entered_after_revoke: Option<bool>,
    /// When this executor first received the statement the link's proof signs (unix ms): the
    /// store's receipt of that key and signature, set once and kept through removals. `None`
    /// for a proof with no receipt (a link stored before receipts). Read only against a
    /// revoke's `since`.
    pub received_at: Option<u64>,
}

/// The verdict of a link.
///
/// 1. A signature that does not hold: `Invalid(BadSignature)`.
/// 2. No anchor and no log that lists the signer (a device-only key, or nothing known):
///    `Valid`, as before key logs.
/// 3. No anchor, and a log lists the signer: judged as anchored at the seq that added the key.
/// 4. With an anchor: no log lists the signer, `Invalid(NotListed)`; nothing known, or the
///    anchor past the trusted seq, `CantCheck`; a master key, `Invalid(MasterKey)`; the key not
///    added yet at the anchor, `Invalid(NotYetValid)`; revoked at or before it,
///    `Invalid(Revoked)`; unlinked at or before it, `Invalid(Unlinked)`.
/// 5. Revoked after the anchor (at or below the trusted seq): `Valid` only when the link is
///    known to have entered the space's history before the revocation did
///    (`entered_after_revoke == Some(false)` — the store counted it before the revocation
///    reached the key map), else `Flagged`. A revoke that names a `since` also flags a link
///    this executor first received at or after it (`received_at`), whatever it counted before;
///    a link with no `received_at` is judged without that rule. With no order known, whoever still holds the revoked key could sign today and name an anchor
///    before the revocation (or no anchor at all), so the link is shown with its verdict
///    and does not count.
pub fn judge(facts: &LinkFacts) -> LinkVerdict {
    use LinkVerdict::*;
    if !facts.signature_holds {
        return Invalid(InvalidReason::BadSignature);
    }
    let unlisted = |anchored_verdict: LinkVerdict| match facts.anchor {
        None => Valid,
        Some(_) => anchored_verdict,
    };
    let (state, trusted) = match facts.log {
        SignerLog::Listed { state, trusted } => (state, trusted),
        SignerLog::NoLog => return unlisted(Invalid(InvalidReason::NotListed)),
        SignerLog::Unknown => return unlisted(CantCheck),
    };
    let signer = facts.signer.to_string();
    let Some(id) = state.device_key_id_of(&signer) else {
        if state.key_id_of(&signer).is_some() {
            return Invalid(InvalidReason::MasterKey);
        }
        return unlisted(Invalid(InvalidReason::NotListed));
    };
    let Some(record) = state.keys.get(id) else {
        return unlisted(Invalid(InvalidReason::NotListed));
    };
    if record.added > trusted {
        // Listed only past the trusted seq: no store-signed head proves the listing yet.
        return unlisted(CantCheck);
    }
    let at = facts.anchor.unwrap_or(record.added);
    if at > trusted {
        return CantCheck;
    }
    if at < record.added {
        return Invalid(InvalidReason::NotYetValid);
    }
    let revoked = record.revoked.filter(|r| *r <= trusted);
    if revoked.is_some_and(|r| r <= at) {
        return Invalid(InvalidReason::Revoked);
    }
    if record.unlinked.is_some_and(|u| u <= trusted && u <= at) {
        return Invalid(InvalidReason::Unlinked);
    }
    if revoked.is_some() {
        // A revoke with a `since` flags what this executor first received at or after it,
        // even a link it counted before.
        let late = record
            .revoked_since
            .zip(facts.received_at)
            .is_some_and(|(since, received)| received >= since);
        if late || facts.entered_after_revoke != Some(false) {
            return Flagged;
        }
    }
    Valid
}

/// Whether a new judgement `new` of a stored link replaces its stored verdict `stored`, on a
/// write of the same proof and on a re-check.
///
/// A stored `Valid` is never replaced by `CantCheck`. `CantCheck` only says the executor cannot
/// tell right now (the signer's log is not in the key map: before the held logs load, after an
/// eviction, after a log reset), while a stored `Valid` is the one order the executor knows: the
/// link counted before any revocation the key map holds. That order is read from the stored
/// verdict (`entered_after_revoke`), so writing `CantCheck` over it would lose it, and a later
/// revocation would flag the link for good. A stored `Valid` still moves to `Invalid` or
/// `Flagged`, which the log decides.
///
/// No other stored verdict needs this: `Invalid` and `Flagged` are computed again from the log,
/// and the signature alone, never from the stored verdict, so a link that passes
/// through `CantCheck` comes back to them on the re-check that runs once the log is known.
pub fn replaces(stored: Option<&LinkVerdict>, new: &LinkVerdict) -> bool {
    !matches!(
        (stored, new),
        (Some(LinkVerdict::Valid), LinkVerdict::CantCheck)
    )
}

/// A key's verdict at the head of its log, for the sessions that use the key and for the
/// re-check of links.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum KeyVerdict {
    Valid,
    Revoked,
    Unlinked,
    NotInLog,
}

/// The cache learnt that the verdict of `key` (a signing multikey) in the log of `scid` changed.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VerdictChange {
    pub key: String,
    pub scid: String,
    pub verdict: KeyVerdict,
}

/// The verdict of `key` (a signing multikey, device or master) at the trusted seq `trusted` of
/// the log `state`.
pub fn key_verdict(state: &KeyState, trusted: u64, key: &str) -> KeyVerdict {
    let Some(record) = state.record(key).filter(|r| r.added <= trusted) else {
        return KeyVerdict::NotInLog;
    };
    if record.revoked.is_some_and(|r| r <= trusted) {
        return KeyVerdict::Revoked;
    }
    if record.unlinked.is_some_and(|u| u <= trusted) {
        return KeyVerdict::Unlinked;
    }
    KeyVerdict::Valid
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;
    use crate::identity::cache::tests::TestLog;

    fn facts<'a>(log: SignerLog<'a>, signer: &'a str, anchor: Option<u64>) -> LinkFacts<'a> {
        LinkFacts {
            signature_holds: true,
            signer,
            anchor,
            log,
            entered_after_revoke: None,
            received_at: None,
        }
    }

    /// A log whose `d1` was added at 0 and, when `revoked`, revoked at that seq.
    fn log_with(revoked: Option<u64>) -> (KeyState, String, String) {
        let mut state = TestLog::new(41).chain().state().clone();
        let d1 = state.keys.get_mut("d1").expect("d1");
        d1.revoked = revoked;
        let device = d1.sign.clone();
        let master = state.masters[0].sign.clone();
        (state, device, master)
    }

    #[test]
    fn a_bad_signature_is_invalid_whatever_the_log() {
        let (state, device, _) = log_with(None);
        for log in [
            SignerLog::Listed {
                state: &state,
                trusted: 0,
            },
            SignerLog::NoLog,
            SignerLog::Unknown,
        ] {
            for anchor in [None, Some(0)] {
                let mut f = facts(log, &device, anchor);
                f.signature_holds = false;
                assert_eq!(judge(&f), LinkVerdict::Invalid(InvalidReason::BadSignature));
            }
        }
    }

    #[test]
    fn an_unanchored_link_without_a_log_is_valid_as_before() {
        assert_eq!(
            judge(&facts(SignerLog::NoLog, "z6MkAny", None)),
            LinkVerdict::Valid
        );
        assert_eq!(
            judge(&facts(SignerLog::Unknown, "z6MkAny", None)),
            LinkVerdict::Valid
        );
    }

    #[test]
    fn an_anchored_link_needs_a_log_that_lists_its_signer() {
        assert_eq!(
            judge(&facts(SignerLog::NoLog, "z6MkAny", Some(0))),
            LinkVerdict::Invalid(InvalidReason::NotListed)
        );
        assert_eq!(
            judge(&facts(SignerLog::Unknown, "z6MkAny", Some(0))),
            LinkVerdict::CantCheck
        );
        let (state, _, _) = log_with(None);
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 0,
        };
        assert_eq!(
            judge(&facts(listed, "z6MkSomeoneElse", Some(0))),
            LinkVerdict::Invalid(InvalidReason::NotListed)
        );
    }

    #[test]
    fn a_master_key_never_signs_a_link() {
        let (state, _, master) = log_with(None);
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 0,
        };
        for anchor in [None, Some(0)] {
            assert_eq!(
                judge(&facts(listed, &master, anchor)),
                LinkVerdict::Invalid(InvalidReason::MasterKey)
            );
        }
    }

    #[test]
    fn an_anchor_past_the_trusted_seq_cant_be_checked_yet() {
        let (state, device, _) = log_with(None);
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 0,
        };
        assert_eq!(
            judge(&facts(listed, &device, Some(1))),
            LinkVerdict::CantCheck
        );
        assert_eq!(judge(&facts(listed, &device, Some(0))), LinkVerdict::Valid);
    }

    #[test]
    fn a_key_revoked_at_or_before_the_anchor_is_invalid() {
        let (state, device, _) = log_with(Some(1));
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 2,
        };
        for anchor in [1, 2] {
            assert_eq!(
                judge(&facts(listed, &device, Some(anchor))),
                LinkVerdict::Invalid(InvalidReason::Revoked)
            );
        }
    }

    #[test]
    fn a_revocation_past_the_trusted_seq_does_not_count_yet() {
        let (state, device, _) = log_with(Some(1));
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 0,
        };
        let mut f = facts(listed, &device, Some(0));
        f.entered_after_revoke = Some(true);
        assert_eq!(judge(&f), LinkVerdict::Valid);
    }

    #[test]
    fn a_link_signed_before_a_revocation_is_judged_by_the_space_order() {
        let (state, device, _) = log_with(Some(1));
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 1,
        };
        let mut f = facts(listed, &device, Some(0));
        assert_eq!(
            judge(&f),
            LinkVerdict::Flagged,
            "no order: the holder of the revoked key could have signed it today"
        );
        f.entered_after_revoke = Some(false);
        assert_eq!(judge(&f), LinkVerdict::Valid, "entered before the revoke");
        f.entered_after_revoke = Some(true);
        assert_eq!(judge(&f), LinkVerdict::Flagged, "entered after the revoke");
    }

    #[test]
    fn an_unlinked_keys_link_is_valid_below_the_unlink_and_invalid_from_it() {
        let (mut state, device, _) = log_with(None);
        state.keys.get_mut("d1").expect("d1").unlinked = Some(2);
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 3,
        };
        for anchor in [0, 1] {
            assert_eq!(
                judge(&facts(listed, &device, Some(anchor))),
                LinkVerdict::Valid,
                "anchored at {anchor}, below the unlink"
            );
        }
        for anchor in [2, 3] {
            assert_eq!(
                judge(&facts(listed, &device, Some(anchor))),
                LinkVerdict::Invalid(InvalidReason::Unlinked),
                "anchored at {anchor}, at or after the unlink"
            );
        }
        // An unlink past the trusted seq does not count yet.
        let early = SignerLog::Listed {
            state: &state,
            trusted: 1,
        };
        assert_eq!(judge(&facts(early, &device, Some(1))), LinkVerdict::Valid);
    }

    /// A rotation salt: base58btc of 16 zero bytes.
    const SALT: &str = "1111111111111111";

    /// A log (m0, d1 at seq 0) whose next master is the returned key; the chain is folded from
    /// real events, not set by hand.
    fn rotatable() -> (Vec<ad4m_identity_core::Event>, ed25519_dalek::SigningKey) {
        use ad4m_identity_core::build::{cosign, incept_human, Signer};
        use ad4m_identity_core::{commitment, encode_x25519_multikey, DeviceKey, KeyLife};
        let m0 = ed25519_dalek::SigningKey::from_bytes(&[2; 32]);
        let m1 = ed25519_dalek::SigningKey::from_bytes(&[3; 32]);
        let d1 = ed25519_dalek::SigningKey::from_bytes(&[4; 32]);
        let mut incept = incept_human(
            &m0,
            commitment(&m1.key(), SALT),
            vec![DeviceKey {
                id: "d1".into(),
                sign: d1.key(),
                enc: encode_x25519_multikey(&[4; 32]),
                life: KeyLife::Standing,
            }],
        )
        .expect("incept");
        cosign(&mut incept, "d1", &d1).expect("cosign");
        (vec![incept], m1)
    }

    #[test]
    fn a_key_a_rotation_drops_is_unlinked_so_links_before_it_stay_valid() {
        use ad4m_identity_core::build::{rotate, Signer};
        use ad4m_identity_core::commitment;
        let (mut events, m1) = rotatable();
        let m2 = ed25519_dalek::SigningKey::from_bytes(&[5; 32]);
        let chain = ad4m_identity_core::fold(&events).expect("fold");
        let event = rotate(
            &chain,
            &m1,
            SALT,
            Some(commitment(&m2.key(), SALT)),
            &["d1".to_string()],
        )
        .expect("rotate");
        events.push(event);
        let chain = ad4m_identity_core::fold(&events).expect("fold");
        let state = chain.state();
        let device = state.keys["d1"].sign.clone();
        assert_eq!(
            (state.keys["d1"].unlinked, state.keys["d1"].revoked),
            (Some(1), None)
        );
        let listed = SignerLog::Listed { state, trusted: 1 };
        // anchored before the rotate: valid; at or after it: invalid, as an unlinked key's
        assert_eq!(judge(&facts(listed, &device, Some(0))), LinkVerdict::Valid);
        assert_eq!(
            judge(&facts(listed, &device, Some(1))),
            LinkVerdict::Invalid(InvalidReason::Unlinked)
        );
        // a link counted before is not flagged, however late this executor received it
        let mut late = facts(listed, &device, Some(0));
        late.received_at = Some(u64::MAX);
        late.entered_after_revoke = Some(true);
        assert_eq!(judge(&late), LinkVerdict::Valid);
        assert_eq!(key_verdict(state, 1, &device), KeyVerdict::Unlinked);
    }

    #[test]
    fn a_revoke_then_a_rotation_leaves_the_keys_revoked_with_their_since() {
        use ad4m_identity_core::build::{revoke, rotate, Signer};
        use ad4m_identity_core::commitment;
        let (mut events, m1) = rotatable();
        let m0 = ed25519_dalek::SigningKey::from_bytes(&[2; 32]);
        let m2 = ed25519_dalek::SigningKey::from_bytes(&[5; 32]);
        let chain = ad4m_identity_core::fold(&events).expect("fold");
        events.push(revoke(&chain, &m0, &["d1".to_string()], Some(5_000)).expect("revoke"));
        let chain = ad4m_identity_core::fold(&events).expect("fold");
        // the rotation names no key: the revoked one is not unlinked over its revoke
        events.push(
            rotate(&chain, &m1, SALT, Some(commitment(&m2.key(), SALT)), &[]).expect("rotate"),
        );
        let chain = ad4m_identity_core::fold(&events).expect("fold");
        let state = chain.state();
        let device = state.keys["d1"].sign.clone();
        let record = &state.keys["d1"];
        assert_eq!(
            (record.revoked, record.revoked_since, record.unlinked),
            (Some(1), Some(5_000), None)
        );
        let listed = SignerLog::Listed { state, trusted: 2 };
        // anchored at or after the revoke: invalid; before it, flagged unless it entered
        // before the revoke and was received before `since`
        assert_eq!(
            judge(&facts(listed, &device, Some(1))),
            LinkVerdict::Invalid(InvalidReason::Revoked)
        );
        let mut early = facts(listed, &device, Some(0));
        early.entered_after_revoke = Some(false);
        early.received_at = Some(4_999);
        assert_eq!(judge(&early), LinkVerdict::Valid);
        early.received_at = Some(5_000);
        assert_eq!(judge(&early), LinkVerdict::Flagged);
        assert_eq!(key_verdict(state, 2, &device), KeyVerdict::Revoked);
    }

    /// A restore locks out a lost device: the rotation names no key and the explicit revoke
    /// follows, signed by the new master, with the person's `since`. A thief holding the lost
    /// device signs a new link with an old anchor (or none): received after the restore, it is
    /// flagged or invalid, never valid. Under an unlink alone the same link counts as valid.
    #[test]
    fn a_restore_revokes_the_lost_device_so_a_new_link_with_an_old_anchor_is_not_valid() {
        use ad4m_identity_core::build::{revoke, rotate, Signer};
        use ad4m_identity_core::commitment;
        let (events, m1) = rotatable();
        let m2 = ed25519_dalek::SigningKey::from_bytes(&[5; 32]);
        let next = Some(commitment(&m2.key(), SALT));
        let chain = ad4m_identity_core::fold(&events).expect("fold");

        // The old lock-out: the rotation unlinks d1. A link anchored below the unlink stays
        // valid whenever it arrives, and so does one with no anchor.
        let mut unlinked = events.clone();
        unlinked
            .push(rotate(&chain, &m1, SALT, next.clone(), &["d1".to_string()]).expect("rotate"));
        let folded = ad4m_identity_core::fold(&unlinked).expect("fold");
        let device = folded.state().keys["d1"].sign.clone();
        let listed = SignerLog::Listed {
            state: folded.state(),
            trusted: 1,
        };
        for anchor in [Some(0), None] {
            let mut f = facts(listed, &device, anchor);
            f.received_at = Some(9_000);
            assert_eq!(judge(&f), LinkVerdict::Valid, "unlink alone, {anchor:?}");
        }

        // The restore: rotate (no key), then revoke signed by m1 with `since`.
        let mut restored = events.clone();
        restored.push(rotate(&chain, &m1, SALT, next, &[]).expect("rotate"));
        let chain = ad4m_identity_core::fold(&restored).expect("fold");
        restored.push(revoke(&chain, &m1, &["d1".to_string()], Some(5_000)).expect("revoke"));
        let folded = ad4m_identity_core::fold(&restored).expect("fold");
        let state = folded.state();
        let record = &state.keys["d1"];
        assert_eq!(
            (record.revoked, record.revoked_since, record.unlinked),
            (Some(2), Some(5_000), None)
        );
        let listed = SignerLog::Listed { state, trusted: 2 };
        for anchor in [Some(0), Some(1), None] {
            // received after the restore, order unknown or after the revoke
            for entered in [None, Some(true)] {
                let mut f = facts(listed, &device, anchor);
                f.received_at = Some(9_000);
                f.entered_after_revoke = entered;
                assert_eq!(judge(&f), LinkVerdict::Flagged, "{anchor:?} {entered:?}");
            }
            // even one this store counted before the revoke: received at or after `since`
            let mut f = facts(listed, &device, anchor);
            f.received_at = Some(9_000);
            f.entered_after_revoke = Some(false);
            assert_eq!(judge(&f), LinkVerdict::Flagged, "{anchor:?} counted");
        }
        // anchored at or after the revoke: invalid
        let mut f = facts(listed, &device, Some(2));
        f.received_at = Some(9_000);
        assert_eq!(judge(&f), LinkVerdict::Invalid(InvalidReason::Revoked));
        assert_eq!(key_verdict(state, 2, &device), KeyVerdict::Revoked);
    }

    #[test]
    fn a_revoke_with_a_since_flags_a_link_first_received_at_or_after_it() {
        let (mut state, device, _) = log_with(Some(1));
        state.keys.get_mut("d1").expect("d1").revoked_since = Some(5_000);
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 1,
        };
        let mut f = facts(listed, &device, Some(0));
        // Stored `valid` before the revocation reached the key map.
        f.entered_after_revoke = Some(false);
        f.received_at = Some(5_000);
        assert_eq!(judge(&f), LinkVerdict::Flagged, "received at since");
        f.received_at = Some(9_000);
        assert_eq!(judge(&f), LinkVerdict::Flagged, "received after since");
        f.received_at = Some(4_999);
        assert_eq!(judge(&f), LinkVerdict::Valid, "received before since");
        f.received_at = None;
        assert_eq!(
            judge(&f),
            LinkVerdict::Valid,
            "no received time: today's rule"
        );

        // Anchored at or after the revoke stays invalid, whatever the time.
        f.anchor = Some(1);
        f.received_at = Some(1);
        assert_eq!(judge(&f), LinkVerdict::Invalid(InvalidReason::Revoked));
    }

    #[test]
    fn a_revoke_without_a_since_ignores_the_received_time() {
        let (state, device, _) = log_with(Some(1));
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 1,
        };
        let mut f = facts(listed, &device, Some(0));
        f.entered_after_revoke = Some(false);
        f.received_at = Some(u64::MAX);
        assert_eq!(judge(&f), LinkVerdict::Valid);
    }

    #[test]
    fn a_key_added_after_the_anchor_is_not_yet_valid() {
        let (mut state, device, _) = log_with(None);
        state.keys.get_mut("d1").expect("d1").added = 2;
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 3,
        };
        assert_eq!(
            judge(&facts(listed, &device, Some(1))),
            LinkVerdict::Invalid(InvalidReason::NotYetValid)
        );
    }

    #[test]
    fn a_key_listed_only_past_the_trusted_seq_does_not_speak_yet() {
        let (mut state, device, _) = log_with(None);
        state.keys.get_mut("d1").expect("d1").added = 2;
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 1,
        };
        assert_eq!(judge(&facts(listed, &device, None)), LinkVerdict::Valid);
        assert_eq!(
            judge(&facts(listed, &device, Some(1))),
            LinkVerdict::CantCheck
        );
    }

    /// A key that a log listed after it signed (a guest key claimed as `d1`): judged as
    /// anchored at the seq that added it.
    #[test]
    fn an_unanchored_link_by_a_listed_key_is_judged_at_the_seq_that_added_it() {
        let (state, device, _) = log_with(Some(1));
        let listed = SignerLog::Listed {
            state: &state,
            trusted: 1,
        };
        let mut f = facts(listed, &device, None);
        assert_eq!(
            judge(&f),
            LinkVerdict::Flagged,
            "added at 0, revoked at 1, no order"
        );
        f.entered_after_revoke = Some(false);
        assert_eq!(judge(&f), LinkVerdict::Valid, "entered before the revoke");
        f.entered_after_revoke = Some(true);
        assert_eq!(judge(&f), LinkVerdict::Flagged);
    }

    #[test]
    fn stored_verdicts_read_back() {
        let all = [
            LinkVerdict::Valid,
            LinkVerdict::CantCheck,
            LinkVerdict::Flagged,
            LinkVerdict::Invalid(InvalidReason::BadSignature),
            LinkVerdict::Invalid(InvalidReason::NotListed),
            LinkVerdict::Invalid(InvalidReason::MasterKey),
            LinkVerdict::Invalid(InvalidReason::NotYetValid),
            LinkVerdict::Invalid(InvalidReason::Revoked),
            LinkVerdict::Invalid(InvalidReason::Unlinked),
        ];
        for v in all {
            assert_eq!(LinkVerdict::from_stored(&v.stored()), Some(v.clone()));
        }
        assert_eq!(LinkVerdict::from_stored("true"), None);
        assert_eq!(LinkVerdict::from_stored("invalid:other"), None);
    }

    /// A link row's verdict is trusted only at the version of the judge that wrote it:
    /// a missing verdict, another version's, or a stored form `from_stored` rejects is
    /// judged again on reload.
    #[test]
    fn a_versioned_verdict_reads_back_only_at_its_own_version() {
        for v in [
            LinkVerdict::Valid,
            LinkVerdict::CantCheck,
            LinkVerdict::Flagged,
            LinkVerdict::Invalid(InvalidReason::BadSignature),
        ] {
            assert_eq!(LinkVerdict::from_versioned(Some(&v.versioned())), Some(v));
        }
        assert_eq!(LinkVerdict::from_versioned(None), None);
        assert_eq!(LinkVerdict::from_versioned(Some("valid")), None);
        assert_eq!(LinkVerdict::from_versioned(Some("valid@0")), None);
        assert_eq!(LinkVerdict::from_versioned(Some("bogus@1")), None);
    }

    #[test]
    fn logic_reads_count_only_valid_and_display_hides_only_invalid() {
        assert!(LinkVerdict::Valid.counts() && LinkVerdict::Valid.shown());
        for v in [LinkVerdict::CantCheck, LinkVerdict::Flagged] {
            assert!(!v.counts() && v.shown());
        }
        let invalid = LinkVerdict::Invalid(InvalidReason::Revoked);
        assert!(!invalid.counts() && !invalid.shown());
    }

    /// Authority reads take `valid` only, on every target — the wasm32 display policy of
    /// `counts` must not let a `cantCheck` link grant, revoke or define an action.
    #[test]
    fn only_valid_authorizes() {
        assert!(LinkVerdict::Valid.authorizes());
        for v in [
            LinkVerdict::CantCheck,
            LinkVerdict::Flagged,
            LinkVerdict::Invalid(InvalidReason::Revoked),
        ] {
            assert!(!v.authorizes(), "{v:?}");
        }
    }

    /// A decorated row the wasm32 policy wrote with `proofValid` true and a `cantCheck`
    /// verdict counts for display but authorises nothing; a native row without a verdict
    /// field authorises when it counts.
    #[test]
    fn a_counted_cant_check_row_does_not_authorize() {
        let mut row = crate::types::DecoratedLinkExpression::default();
        row.proof.valid = Some(true);
        row.verdict = Some(LinkVerdict::CantCheck);
        assert!(row.counts() && !row.authorizes());
        row.verdict = Some(LinkVerdict::Valid);
        assert!(row.authorizes());
        row.verdict = None;
        assert!(row.authorizes());
        row.proof.valid = Some(false);
        assert!(!row.authorizes());
    }

    #[test]
    fn only_a_stored_valid_is_kept_over_cant_check() {
        let all = [
            LinkVerdict::Valid,
            LinkVerdict::CantCheck,
            LinkVerdict::Flagged,
            LinkVerdict::Invalid(InvalidReason::Revoked),
        ];
        for new in &all {
            assert!(replaces(None, new));
            for stored in &all {
                let kept = *stored == LinkVerdict::Valid && *new == LinkVerdict::CantCheck;
                assert_eq!(replaces(Some(stored), new), !kept, "{stored:?} -> {new:?}");
            }
        }
    }

    #[test]
    fn key_verdicts_read_the_log_up_to_its_trusted_seq() {
        let (state, device, _) = log_with(Some(1));
        assert_eq!(key_verdict(&state, 0, &device), KeyVerdict::Valid);
        assert_eq!(key_verdict(&state, 1, &device), KeyVerdict::Revoked);
        let (mut state, device, _) = log_with(None);
        state.keys.get_mut("d1").expect("d1").unlinked = Some(1);
        assert_eq!(key_verdict(&state, 0, &device), KeyVerdict::Valid);
        assert_eq!(key_verdict(&state, 1, &device), KeyVerdict::Unlinked);
        assert_eq!(key_verdict(&state, 1, "z6MkUnknown"), KeyVerdict::NotInLog);
    }
}
