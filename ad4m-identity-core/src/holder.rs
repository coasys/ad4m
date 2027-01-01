//! The master key's holder, for a surface that keeps the current master key (the coasys.id site,
//! which seals it in the browser): every step it takes, as pure functions on bytes, JSON and
//! text. The `wasm` exports call these and nothing else, so a native test runs the same steps.
//! None of them does I/O: the site does the HTTP and WebSocket calls and passes what it read in.
//!
//! The seed is the 16 bytes of entropy of the 12 words ([`crate::words`]): the words are its
//! text, and every master key *n* derives from it. The holder never keeps the entropy: it is
//! shown once at creation, and a stolen entropy would give every later master key. A step that
//! signs takes the derived [`MasterKey`] (its index and 32-byte secret) and refuses unless it is
//! the identity's current master key at the head of the log (`NotMaster`). Only [`create_log`]
//! takes the entropy (event #0 commits to the next master key), and [`current_master`] derives
//! the key again from the words, for a restore: it searches `0..`[`MASTER_SEARCH`].
//!
//! | step | function |
//! |---|---|
//! | a new master key | [`new_master`] |
//! | its words, and back | [`words_of`], [`entropy_from_words`] |
//! | the log of a new identity (event #0) | [`create_log`] |
//! | the master key the log names, from the words | [`current_master`] |
//! | open a node offer for a host | [`open_offer`] |
//! | a signed store request (offer list, publish) | [`sign_store_request`] |
//! | check the host's claim, the match code | [`check_claim`] |
//! | the `add` that spends the claim | [`sign_add`] |
//! | the same three for a bot | [`open_bot_offer`], [`check_bot_claim`], [`sign_bot_add`] |
//! | a web login of the identity | [`sign_web_login`] |

use std::fmt;

use ad4m_hash_chain::{canonical_json, encode_proof_value, Multikey};
use ed25519_dalek::SigningKey;
use rand_core::{CryptoRng, RngCore};
use serde_json::{json, Value};
use zeroize::Zeroizing;

use crate::build::{add_claimed, incept_human, sign_domain, BuildError, Signer};
use crate::domain::{DomainError, SESSION_DOMAIN};
use crate::link::{
    self, ClaimView, LinkError, Offer, OfferKind, OfferString, SignedBy, SignedOffer,
};
use crate::policy::FoldError;
use crate::requests::{sign_request, STORE_REQUEST_TTL_S};
use crate::words::{self, Seed, WordsError};
use crate::{did_of, Event, KelChain};

/// How many master keys a signing step tries (indexes `0..MASTER_SEARCH`) to find the one the
/// log or the statement names. A person's master key moves one index per rotation.
pub const MASTER_SEARCH: u32 = 64;

/// Why a step failed: `code` names the part (`malformed`, `master`, `link`, `words`, `log`),
/// `reason` the error's stable name, `detail` its message.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Failure {
    pub code: &'static str,
    pub reason: String,
    pub detail: String,
}

impl fmt::Display for Failure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.reason, self.detail)
    }
}

pub(crate) fn failure(code: &'static str, reason: &str, detail: impl fmt::Display) -> Failure {
    Failure {
        code,
        reason: reason.to_string(),
        detail: detail.to_string(),
    }
}

pub(crate) fn malformed(detail: impl fmt::Display) -> Failure {
    failure("malformed", "Malformed", detail)
}

impl From<LinkError> for Failure {
    fn from(e: LinkError) -> Self {
        failure("link", e.name(), e)
    }
}

impl From<BuildError> for Failure {
    fn from(e: BuildError) -> Self {
        failure("build", "Build", e)
    }
}

impl From<DomainError> for Failure {
    fn from(e: DomainError) -> Self {
        malformed(e)
    }
}

impl From<WordsError> for Failure {
    fn from(e: WordsError) -> Self {
        failure("words", "Words", e)
    }
}

impl From<crate::rotate_past::RotatePastError> for Failure {
    fn from(e: crate::rotate_past::RotatePastError) -> Self {
        use crate::rotate_past::RotatePastError::*;
        match e {
            Words(e) => e.into(),
            Build(e) => e.into(),
            Log(e) => e.into(),
        }
    }
}

impl From<ad4m_hash_chain::ChainError<FoldError>> for Failure {
    fn from(e: ad4m_hash_chain::ChainError<FoldError>) -> Self {
        failure("log", "Log", crate::error_code(&e))
    }
}

/// A derived master key: its index (master key *n* of the words) and its 32-byte Ed25519 secret.
/// The secret is wiped on drop, and `Debug` does not print it.
#[derive(Clone)]
pub struct MasterKey {
    pub index: u32,
    pub secret: Zeroizing<[u8; 32]>,
}

impl fmt::Debug for MasterKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("MasterKey")
            .field("index", &self.index)
            .finish_non_exhaustive()
    }
}

impl MasterKey {
    /// The key from its index and the 32 bytes of its secret; refused for another length.
    pub fn from_parts(index: u32, secret: &[u8]) -> Result<Self, Failure> {
        let secret: [u8; 32] = secret
            .try_into()
            .map_err(|_| malformed("a master key's secret is 32 bytes"))?;
        Ok(Self {
            index,
            secret: Zeroizing::new(secret),
        })
    }

    pub(crate) fn of(index: u32, signer: &SigningKey) -> Self {
        Self {
            index,
            secret: Zeroizing::new(signer.to_bytes()),
        }
    }

    pub(crate) fn signer(&self) -> SigningKey {
        SigningKey::from_bytes(&self.secret)
    }

    /// The public key as a multikey.
    pub fn key(&self) -> Multikey {
        self.signer().key()
    }
}

/// The seed of `entropy`: refused unless it is 16 bytes.
pub(crate) fn seed_of(entropy: &[u8]) -> Result<Seed, Failure> {
    let entropy: &[u8; 16] = entropy
        .try_into()
        .map_err(|_| malformed("a master seed is 16 bytes"))?;
    Ok(words::seed(&words::from_entropy(entropy)))
}

/// A new master key: its 16-byte seed and master key 0 as a multikey.
pub fn new_master<R: CryptoRng + RngCore>(
    rng: &mut R,
) -> Result<(Zeroizing<[u8; 16]>, Multikey), Failure> {
    let entropy = words::generate_with(rng).entropy();
    let key = words::master_key(&seed_of(&entropy[..])?, 0)?.key();
    Ok((entropy, key))
}

/// The 12 words of a seed.
pub fn words_of(entropy: &[u8]) -> Result<Vec<String>, Failure> {
    let entropy: &[u8; 16] = entropy
        .try_into()
        .map_err(|_| malformed("a master seed is 16 bytes"))?;
    Ok(words::from_entropy(entropy)
        .words()
        .into_iter()
        .map(str::to_string)
        .collect())
}

/// The seed of 12 words, as a person typed them (case and spacing do not matter); names the
/// first word the list lacks, or a failed checksum.
pub fn entropy_from_words(list: &[String]) -> Result<Zeroizing<[u8; 16]>, Failure> {
    Ok(words::parse(&list.join(" "))?.entropy())
}

/// Event #0 of a new identity, signed by master key 0, with no devices: it commits to master key
/// 1 as the next key. Offline; the first device key comes with an `add` ([`sign_add`]).
#[derive(Clone, Debug)]
pub struct Created {
    pub scid: String,
    pub did: String,
    pub events: Vec<Event>,
    /// Master key 0, which signed event #0: the holder keeps it, not the entropy.
    pub master: MasterKey,
}

/// The log of a new identity for `entropy`.
pub fn create_log(entropy: &[u8]) -> Result<Created, Failure> {
    let seed = seed_of(entropy)?;
    let master = words::master_key(&seed, 0)?;
    let (next, _) = words::next_commitment(&seed, 1)?;
    let event = incept_human(&master, next, Vec::new())?;
    crate::fold(std::slice::from_ref(&event))?;
    Ok(Created {
        scid: event.scid.clone(),
        did: did_of(&event.scid),
        events: vec![event],
        master: MasterKey::of(0, &master),
    })
}

fn not_master() -> Failure {
    failure(
        "master",
        "NotMaster",
        "this is not the current master key of the identity",
    )
}

/// The master key of the words `entropy` that is the current master key of the log `events`
/// (a restore from the words): found among the keys `0..`[`MASTER_SEARCH`]; `NotMaster` when the
/// words hold none.
pub fn current_master(entropy: &[u8], events: &[Value]) -> Result<MasterKey, Failure> {
    let chain = crate::fold_json(events)?;
    let current = chain
        .state()
        .current_master()
        .ok_or_else(|| failure("master", "Ended", "the identity has ended"))?;
    let seed = seed_of(entropy)?;
    for n in 0..MASTER_SEARCH {
        let key = words::master_key(&seed, n)?;
        if key.key() == current.sign {
            return Ok(MasterKey::of(n, &key));
        }
    }
    Err(not_master())
}

/// The log of `events` folded, `master`'s signer, and its position at the log's head; refused
/// unless `master` is the log's current master key.
pub(crate) fn at_head(
    master: &MasterKey,
    events: &[Value],
) -> Result<(KelChain, SigningKey, SignedBy), Failure> {
    let chain = crate::fold_json(events)?;
    let current = chain
        .state()
        .current_master()
        .ok_or_else(|| failure("master", "Ended", "the identity has ended"))?;
    let signer = master.signer();
    if signer.key() != current.sign {
        return Err(not_master());
    }
    let head = chain.head();
    let by = SignedBy {
        key_id: current.id.clone(),
        kel_seq: head.seq,
        kel_hash: head.hash,
    };
    Ok((chain, signer, by))
}

/// An offer opened: the signed offer to `POST` to the store, and the offer string (the text a
/// host's `host.join` takes), which carries the secret. The holder keeps the offer string until
/// the person confirms: the match code covers its secret ([`check_claim`]).
/// `Debug` prints neither text.
#[derive(Clone)]
pub struct Opened {
    pub signed_offer: SignedOffer,
    pub offer_string: String,
    /// The offer string as a link, for a person to pass on. It carries the secret too.
    pub offer_link: String,
}

impl fmt::Debug for Opened {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Opened")
            .field("signed_offer", &self.signed_offer)
            .finish_non_exhaustive()
    }
}

/// Opens an offer of kind `node` for the identity whose log is `events`, valid from `now` for
/// [`link::OFFER_TTL_S`], signed by the current master key at the log's head. The host's managed
/// agent claims it with the secret in the offer string.
pub fn open_offer<R: CryptoRng + RngCore>(
    master: &MasterKey,
    events: &[Value],
    store_url: &str,
    now: u64,
    rng: &mut R,
) -> Result<Opened, Failure> {
    open_kind(OfferKind::Node, master, events, store_url, now, rng)
}

/// [`open_offer`] for a bot: the kind is `bot`, and the person gives the offer link
/// ([`OfferString::link`]) to the bot, whose executor claims it.
pub fn open_bot_offer<R: CryptoRng + RngCore>(
    master: &MasterKey,
    events: &[Value],
    store_url: &str,
    now: u64,
    rng: &mut R,
) -> Result<Opened, Failure> {
    open_kind(OfferKind::Bot, master, events, store_url, now, rng)
}

fn open_kind<R: CryptoRng + RngCore>(
    kind: OfferKind,
    master: &MasterKey,
    events: &[Value],
    store_url: &str,
    now: u64,
    rng: &mut R,
) -> Result<Opened, Failure> {
    let (chain, signer, by) = at_head(master, events)?;
    let mut s = Zeroizing::new([0u8; link::SECRET_LEN]);
    rng.fill_bytes(&mut s[..]);
    let mut id = [0u8; link::OFFER_ID_LEN];
    rng.fill_bytes(&mut id);
    let offer = Offer {
        scid: chain.id().clone(),
        offer_id: bs58::encode(id).into_string(),
        kind,
        commit: link::offer_commit(&s),
        expires: now + link::OFFER_TTL_S,
        device_key: None,
    };
    let signed_offer = link::sign_offer(offer.clone(), by, &signer)?;
    let offer_string = OfferString {
        store: store_url.to_string(),
        scid: offer.scid,
        offer_id: offer.offer_id,
        s: bs58::encode(&s[..]).into_string(),
    };
    Ok(Opened {
        signed_offer,
        offer_link: offer_string.link(),
        offer_string: offer_string.encode(),
    })
}

/// The `X-Coasys-Request` header value of a store request for `method path` with `body` (empty
/// for a read), by the current master key at the head of `events`, for the store `store` (its
/// `did:key`): `base64url(JCS({ req, sig }))`.
#[allow(clippy::too_many_arguments)]
pub fn sign_store_request<R: CryptoRng + RngCore>(
    master: &MasterKey,
    events: &[Value],
    store: &str,
    method: &str,
    path: &str,
    body: &[u8],
    now: u64,
    rng: &mut R,
) -> Result<String, Failure> {
    use base64::Engine;
    let (chain, signer, by) = at_head(master, events)?;
    let mut nonce = [0u8; 16];
    rng.fill_bytes(&mut nonce);
    let signed = sign_request(
        &signer,
        &did_of(chain.id()),
        store,
        &by,
        method,
        path,
        body,
        bs58::encode(nonce).into_string(),
        now,
        STORE_REQUEST_TTL_S,
    )?;
    let value = serde_json::to_value(&signed).map_err(malformed)?;
    let text = canonical_json(&value).map_err(malformed)?;
    Ok(base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(text))
}

/// A claim of the host, checked: what the confirm screen shows.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Checked {
    /// "R7K Q2M": the host's screen shows the same code.
    pub match_code: String,
    pub device_key: Multikey,
    pub enc_key: Multikey,
    pub can_keep_master: bool,
    pub hint: Option<String>,
}

/// Refused unless `offer` is a host's: of kind `node` and bound to no key. A scanned browser's
/// offer is spent by [`crate::device_link::DeviceLink::approve`] only, which asks for the code.
fn for_a_host(offer: &Offer) -> Result<(), Failure> {
    if offer.kind != OfferKind::Node || offer.device_key.is_some() {
        return Err(failure(
            "link",
            "NotAHostOffer",
            "this offer is not for a host: a scanned device needs its typed match code",
        ));
    }
    Ok(())
}

/// Refused unless `offer` is a bot's. The offer is the holder's own, signed with its kind, and
/// [`add_claimed`] takes the key's mark from it: nothing in a claim makes a bot's key another kind.
fn for_a_bot(offer: &Offer) -> Result<(), Failure> {
    if offer.kind != OfferKind::Bot || offer.device_key.is_some() {
        return Err(failure(
            "link",
            "NotABotOffer",
            "this offer is not for a bot",
        ));
    }
    Ok(())
}

/// Checks the claim `view` the store listed against the offer: the device's co-signature covers
/// the claim as listed, and an offer bound to a key names that key. `offer_string` is the one
/// [`open_offer`] gave: the match code covers its secret, which the store never sees, so a store
/// that answers a key of its own cannot make the code the host shows.
pub fn check_claim(
    signed_offer: &SignedOffer,
    offer_string: &str,
    view: &ClaimView,
) -> Result<Checked, Failure> {
    for_a_host(&signed_offer.offer)?;
    checked(&signed_offer.offer, offer_string, view)
}

/// [`check_claim`] for the claim of a bot offer, with the offer string [`open_bot_offer`] gave.
/// The person adds the bot only when it shows the same match code.
pub fn check_bot_claim(
    signed_offer: &SignedOffer,
    offer_string: &str,
    view: &ClaimView,
) -> Result<Checked, Failure> {
    for_a_bot(&signed_offer.offer)?;
    checked(&signed_offer.offer, offer_string, view)
}

fn checked(offer: &Offer, offer_string: &str, view: &ClaimView) -> Result<Checked, Failure> {
    let string = OfferString::parse(offer_string)?;
    link::check_offer_string(offer, &string)?;
    link::verify_claim_view(offer, view)?;
    Ok(Checked {
        match_code: link::match_code(
            &offer.scid,
            &offer.offer_id,
            &view.device_key,
            link::MatchPath::Offer { s: &string.s },
        ),
        device_key: view.device_key.clone(),
        enc_key: view.enc_key.clone(),
        can_keep_master: view.can_keep_master,
        hint: view.hint.clone(),
    })
}

/// The `add` event that spends the claim `view` of `signed_offer`, signed by the current master
/// key at the head of `events`; the site publishes it once the person saw the same code on both
/// screens ([`check_claim`]). The offer is checked first ([`link::verify_offer_signer`]: this
/// identity's, signed as it stands by this master), then the claim: a host's offer, and a view
/// the device co-signed ([`link::verify_claim_view`]). Whether the offer ran out is the store's
/// to say.
pub fn sign_add(
    master: &MasterKey,
    events: &[Value],
    signed_offer: &SignedOffer,
    view: &ClaimView,
) -> Result<Event, Failure> {
    sign_claimed(for_a_host, master, events, signed_offer, view)
}

/// [`sign_add`] for a bot offer ([`check_bot_claim`]): the key joins the log with the bot mark.
pub fn sign_bot_add(
    master: &MasterKey,
    events: &[Value],
    signed_offer: &SignedOffer,
    view: &ClaimView,
) -> Result<Event, Failure> {
    sign_claimed(for_a_bot, master, events, signed_offer, view)
}

fn sign_claimed(
    for_kind: fn(&Offer) -> Result<(), Failure>,
    master: &MasterKey,
    events: &[Value],
    signed_offer: &SignedOffer,
    view: &ClaimView,
) -> Result<Event, Failure> {
    let (chain, signer, _) = at_head(master, events)?;
    link::verify_offer_signer(signed_offer, &chain)?;
    for_kind(&signed_offer.offer)?;
    link::verify_claim_view(&signed_offer.offer, view)?;
    Ok(add_claimed(&chain, &signer, &signed_offer.offer, view)?)
}

/// `{ statement, sig }`: the `SignedKeyStatement` of a web login (or a renewal) that the master
/// key signs. `statement` is the executor's `KeyStatement` without a signature. Refused unless it
/// is a `client: web` statement of purpose `login` or `renew` whose `key` is `master`'s public
/// key (`NotMaster` otherwise): a master key never signs a native statement.
pub fn sign_web_login(master: &MasterKey, statement: &Value) -> Result<Value, Failure> {
    let web = statement
        .pointer("/client/kind")
        .and_then(Value::as_str)
        .is_some_and(|kind| kind == "web");
    if !web {
        return Err(failure(
            "master",
            "NotWeb",
            "the master key signs a web login only, never a native one",
        ));
    }
    if !matches!(
        statement.get("purpose").and_then(Value::as_str),
        Some("login" | "renew")
    ) {
        return Err(malformed("purpose is login or renew"));
    }
    let key = statement
        .get("key")
        .and_then(Value::as_str)
        .ok_or_else(|| malformed("a statement names its key"))?;
    let signer = master.signer();
    if signer.key() != key {
        return Err(not_master());
    }
    let sig = encode_proof_value(&sign_domain(SESSION_DOMAIN, statement, &signer)?);
    Ok(json!({ "statement": statement, "sig": sig }))
}
