//! `link`, the holder's side: add a device or an executor to the identity. The device's side
//! (the claim) runs on the executor (`identity.claimOffer`, or the ticket of its pre-join inbox).
//!
//! 1. [`LinkFlow::open`]: one unlock of the vault for the whole flow; an offer signed by the
//!    current master key at the log's head (`identity.openOffer`); the offer link carries the
//!    secret `s` in its fragment only.
//! 2. The surface hands the link over (QR code, paste, `ad4m-executor claim <link>`). Or the
//!    holder scanned the device's string ([`LinkFlow::scan`]): the offer is bound to the
//!    device's key, and its ticket, sealed to the device's `enc` key and signed by the master
//!    key, goes into the device's pre-join inbox (`identity.inboxPut` with `bind`).
//! 3. [`LinkFlow::wait_for_claim`]: master-signed list requests (`identity.offers`) until the
//!    offer is claimed; the device's co-signature must cover the claim the store answered
//!    (`link::verify_claim_view`); the claim's device key gives the match code both sides show
//!    (with a scanned device string, its `r` too).
//! 4. [`LinkFlow::confirm`] after the person sees the same code: the `add` that spends the
//!    claim, signed by the current master key (`identity.publish`); then the device's entry in
//!    the private record (`holdsMaster: false`, never over one that says `true`); then, when the
//!    person ticked "Keep my master key on this device too" and the entry is in, the master key
//!    into the device's inbox ([`super::master`]), marked `"offered"` in the entry. A failed
//!    entry write leaves the send on the retry list.

use std::cell::Cell;

use ad4m_identity_core::build::add_claimed;
use ad4m_identity_core::inbox::{
    pre_address, seal, sign_payload, InboxAddress, InboxBody, OfferTicket,
};
use ad4m_identity_core::link::{
    self, ClaimView, DeviceString, Offer, OfferKind, OfferString, SignedOffer,
};
use ad4m_identity_core::record::{DeviceEntry, HoldsMaster, PrivateRecord};
use ad4m_identity_core::{BotScope, KelChain, KeyId, Op};
use ad4m_ldk::identity::{InboxBind, InboxWrite, OfferState, SignedHead, SignedRequest};
use serde_json::json;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::record::{self, Change};
use crate::request::{
    b58_random, body_bytes, check_used, master_at_head, master_log_ending, master_log_of,
    master_request, publish_by_master, scid_of, store_of, Ending, MasterLog, MasterPosition,
};
use crate::secret::Secret;
use crate::vault::{KeySigner, MasterUse, Unlocked, Vault};
use crate::{ClientError, Clock, Random, RandomRng};

/// Why a confirm pushed no master key: the device's record entry was not written.
const ENTRY_NOT_WRITTEN: &str =
    "the device's record entry was not written, so the master key waits on the retry list";

/// The seconds each list request waits for a change (the store's longest wait).
const LIST_WAIT_S: u8 = 8;

/// A claim that arrived: what the confirm card shows.
#[derive(Clone, Debug, PartialEq)]
pub struct Claimed {
    /// "R7K Q2M": the joining device shows the same code.
    pub match_code: String,
    pub device_key: String,
    pub hint: Option<String>,
    /// The device says it may keep the master key (an app): the card shows "Keep my master key
    /// on this device too" only then, and only for a `device` offer ([`LinkFlow::may_keep`]).
    pub can_keep_master: bool,
    claim: ClaimView,
}

/// A link confirmed.
#[derive(Debug)]
pub struct Linked {
    pub head: SignedHead,
    /// The new device key's id in the log.
    pub key_id: KeyId,
    /// The master key put into the device's inbox, when the person chose to: its message id,
    /// or why the push failed (a push that may pass later stays on the vault's retry list).
    pub master: Option<Result<String, ClientError>>,
    /// The record: the version that lists the device, and once the master key went, marks it
    /// `holdsMaster: "offered"`; [`ClientError::HoldsMaster`] when its entry already says
    /// `true` (the device took the key first), and that entry stays. The `add` stands either way.
    pub record: Result<u64, ClientError>,
}

/// The holder's side of one link.
pub struct LinkFlow<'a, R: ExecutorRpc> {
    executor: &'a ViaExecutor<R>,
    vault: &'a dyn Vault,
    clock: &'a dyn Clock,
    random: &'a dyn Random,
    unlocked: Unlocked,
    did: String,
    /// The store's `did:key`, from the head the executor accepted: what a signed request names.
    store: String,
    offer: Offer,
    signed: SignedOffer,
    offer_string: OfferString,
    _secret: Secret<[u8; 32]>,
    /// The `r` of the device string the offer is bound to: the match code covers it, so a
    /// ticket sender without the QR code cannot grind the code the device shows. `None` on
    /// the offer-string path.
    r: Option<zeroize::Zeroizing<String>>,
    /// `confirm` got past the add and ran the steps after it (the push, the record write).
    followed_up: Cell<bool>,
}

impl<'a, R: ExecutorRpc> LinkFlow<'a, R> {
    /// The offer is past its expiry: it ended, whatever the unlock says.
    pub(crate) fn expired(&self) -> bool {
        self.clock.now() >= self.offer.expires
    }

    /// The store still takes this offer's confirmation: its claim stays live until the grace
    /// after the expiry ([`link::CONFIRM_GRACE_S`]), as the `add` check does.
    pub(crate) fn confirmable(&self) -> bool {
        self.clock.now() < self.offer.expires.saturating_add(link::CONFIRM_GRACE_S)
    }

    /// Opens an offer of `kind` (`Node` for an executor) for the identity `did`, whose store
    /// is at `store_url`, and makes its link. With `device` (a device string the holder scanned)
    /// the offer is bound to its signing key: only that key may claim it, its
    /// [`LinkFlow::ticket`] goes to the device's pre-join inbox ([`LinkFlow::scan`] does both),
    /// and the match code covers the string's `r`. A `device` string past its `exp` opens no
    /// offer.
    #[allow(clippy::too_many_arguments)]
    pub async fn open(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        kind: OfferKind,
        device: Option<&DeviceString>,
        store_url: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<LinkFlow<'a, R>, ClientError> {
        Self::open_bound(
            executor,
            vault,
            did,
            kind,
            device.map(|device| device.sign.as_str()),
            device.map(|device| device.r.as_str()),
            device.map(|device| device.exp),
            None,
            store_url,
            clock,
            random,
        )
        .await
    }

    /// [`LinkFlow::open`] with the bound signing key, the match code's `r` and the `exp` of the
    /// device string apart: a flow that knows the device's key without a scanned string (a
    /// restore links the executor it runs against) binds the offer to `device_key` and has no
    /// `r` and no `expires`. With `words` (the current master key, derived from the 12 words)
    /// the flow signs with it and the vault is not unlocked.
    #[allow(clippy::too_many_arguments)]
    pub(crate) async fn open_bound(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        kind: OfferKind,
        device_key: Option<&str>,
        r: Option<&str>,
        expires: Option<u64>,
        words: Option<KeySigner>,
        store_url: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<LinkFlow<'a, R>, ClientError> {
        if kind == OfferKind::Bot {
            return Err(ClientError::Protocol(
                "a bot offer carries a scope: open it with LinkFlow::open_bot".into(),
            ));
        }
        Self::open_with(
            executor, vault, did, kind, device_key, r, expires, None, words, store_url, clock,
            random,
        )
        .await
    }

    /// Opens a bot offer for the identity `did`: the bot's key joins with the bot mark and
    /// `scope` (the actions it may take and until when, `expires` in seconds). An executor
    /// claims it with `bot.createAgent`, and the add the holder confirms lists the key as a
    /// bot's: it acts for the person within the scope and never speaks for them.
    #[allow(clippy::too_many_arguments)]
    pub async fn open_bot(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        scope: BotScope,
        store_url: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<LinkFlow<'a, R>, ClientError> {
        Self::open_with(
            executor,
            vault,
            did,
            OfferKind::Bot,
            None,
            None,
            None,
            Some(scope),
            None,
            store_url,
            clock,
            random,
        )
        .await
    }

    #[allow(clippy::too_many_arguments)]
    async fn open_with(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        kind: OfferKind,
        device_key: Option<&str>,
        r: Option<&str>,
        expires: Option<u64>,
        bot: Option<BotScope>,
        words: Option<KeySigner>,
        store_url: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<LinkFlow<'a, R>, ClientError> {
        let scid = scid_of(did)?;
        let (_, chain) = master_log_of(executor, vault, did).await?;
        let store = store_of(executor, did).await?;
        // The unlock and the offer start at the same time, so the unlock lasts exactly to the
        // end of the store's confirm grace ([`MasterUse::ttl_s`]).
        let now = clock.now();
        let unlocked = match words {
            Some(signer) => Unlocked::new(Box::new(signer), MasterUse::Link, now),
            None => vault.unlock(&scid, MasterUse::Link, now)?,
        };
        let mut s = zeroize::Zeroizing::new([0u8; link::SECRET_LEN]);
        random.fill(&mut s[..]);
        let secret = Secret::new(*s);
        let offer = Offer {
            scid: scid.clone(),
            offer_id: b58_random(random, link::OFFER_ID_LEN),
            kind,
            commit: link::offer_commit(secret.expose()),
            expires: now + link::OFFER_TTL_S,
            device_key: device_key.map(str::to_string),
            bot,
        };
        link::check_offer_shape(&offer).map_err(|e| ClientError::Protocol(e.to_string()))?;
        let signer = unlocked.signer(clock.now())?;
        let by = master_at_head(&chain, signer)?;
        // Another flow may have used the master key at a later head since `chain` was read.
        check_used(vault, &scid, &chain, None)?;
        let signed = link::sign_offer(offer.clone(), by, signer)?;
        let wire: ad4m_ldk::identity::SignedOffer = serde_json::from_value(json!(&signed))
            .map_err(|e| ClientError::Protocol(e.to_string()))?;
        // Asked after the unlock, whose prompt can take any time: past its `exp` the device
        // reads the string's inbox no more, so its ticket could not arrive.
        if expires.is_some_and(|exp| clock.now() >= exp) {
            return Err(ClientError::Protocol(
                "the device string expired: scan a new one".into(),
            ));
        }
        let opened = executor.open_offer(&wire).await?;
        if opened.offer_id != offer.offer_id {
            return Err(ClientError::Protocol(
                "the store answered another offer id".into(),
            ));
        }
        let offer_string = OfferString {
            store: store_url.to_string(),
            scid,
            offer_id: offer.offer_id.clone(),
            s: bs58::encode(secret.expose()).into_string(),
        };
        Ok(LinkFlow {
            executor,
            vault,
            clock,
            random,
            unlocked,
            did: did.to_string(),
            store,
            offer,
            signed,
            offer_string,
            r: r.map(|r| zeroize::Zeroizing::new(r.to_string())),
            _secret: secret,
            followed_up: Cell::new(false),
        })
    }

    /// The holder scanned `device`'s string: opens an offer of `kind` bound to the device's
    /// key and puts its [`LinkFlow::ticket`] into the device's pre-join inbox, sealed to the
    /// device's `enc` key and signed by the master key. Refused when the string expired or
    /// names another store than `store_url` (the device would never read the ticket).
    #[allow(clippy::too_many_arguments)]
    pub async fn scan(
        executor: &'a ViaExecutor<R>,
        vault: &'a dyn Vault,
        did: &str,
        kind: OfferKind,
        device: &DeviceString,
        store_url: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<LinkFlow<'a, R>, ClientError> {
        if clock.now() >= device.exp {
            return Err(ClientError::Protocol(
                "the device's code expired: it shows a new one".into(),
            ));
        }
        if device.store.trim_end_matches('/') != store_url.trim_end_matches('/') {
            return Err(ClientError::Protocol(format!(
                "the device reads its inbox at {}, not at {store_url}",
                device.store
            )));
        }
        let flow = Self::open(
            executor,
            vault,
            did,
            kind,
            Some(device),
            store_url,
            clock,
            random,
        )
        .await?;
        flow.put_ticket(device).await?;
        Ok(flow)
    }

    /// Puts the ticket into the pre-join inbox of `device`.
    async fn put_ticket(&self, device: &DeviceString) -> Result<(), ClientError> {
        let (_, chain) = master_log_of(self.executor, self.vault, &self.did).await?;
        // Sampled after the read, which can take any time: an unlock that expired during it
        // signs nothing.
        let now = self.clock.now();
        let signer = self.unlocked.signer(now)?;
        let by = master_at_head(&chain, signer)?;
        let pre = pre_address(&device.sign, &device.r)?;
        let address = InboxAddress::Pre(pre.clone());
        let ticket = InboxBody::OfferTicket(Box::new(self.ticket()));
        let ttl = Some(ticket.ttl_s());
        let mut payload = sign_payload(device.sign.clone(), ticket, now, by.clone(), signer)?;
        // The seal covers the device string's `r`, which the holder has from the QR code and
        // the store never sees: only a holder that scanned makes a ticket that opens.
        let sealed = seal(
            &device.enc,
            &address,
            Some(&device.r),
            &payload,
            &mut RandomRng(self.random),
        );
        if let InboxBody::OfferTicket(ticket) = &mut payload.body {
            zeroize::Zeroize::zeroize(&mut ticket.s);
        }
        let bind = InboxBind {
            scid: self.offer.scid.clone(),
            offer_id: self.offer.offer_id.clone(),
            sign: device.sign.clone(),
        };
        let write = InboxWrite {
            sealed: sealed?,
            bind: Some(bind),
            ttl,
        };
        let at = MasterPosition {
            did: &self.did,
            store: &self.store,
            by: &by,
        };
        let path = format!("/v1/inbox/pre/{pre}");
        let request = master_request(
            &at,
            signer,
            "PUT",
            &path,
            &body_bytes(&write)?,
            self.random,
            now,
        )?;
        self.executor.inbox_put(&address, &write, &request).await?;
        Ok(())
    }

    /// The offer link (`https://coasys.id/o#coasys:offer:1:…`): the QR code shows it.
    pub fn link(&self) -> String {
        self.offer_string.link()
    }

    /// The offer string alone (`coasys:offer:1:…`), for a server's CLI.
    pub fn offer_string(&self) -> String {
        self.offer_string.encode()
    }

    pub fn offer_id(&self) -> &str {
        &self.offer.offer_id
    }

    /// The offer as a ticket for the device's inbox (`InboxBody::OfferTicket`): the offer
    /// string's fields and the signed offer, which the device checks against the log.
    pub fn ticket(&self) -> OfferTicket {
        OfferTicket {
            store: self.offer_string.store.clone(),
            scid: self.offer_string.scid.clone(),
            offer_id: self.offer_string.offer_id.clone(),
            s: self.offer_string.s.clone(),
            signed_offer: self.signed.clone(),
        }
    }

    /// Whether the card may offer "Keep my master key on this device too" for `claimed`: a
    /// `device` offer whose claim says the device may keep it. The claim's co-signature covers
    /// `canKeepMaster` and the `add` carries it, so this is the log's rule
    /// ([`ad4m_identity_core::link::may_keep_master`]) before the add; the push after the add
    /// checks the log itself. The record's device kind never decides it.
    pub fn may_keep(&self, claimed: &Claimed) -> bool {
        self.offer.kind == OfferKind::Device && claimed.claim.can_keep_master
    }

    /// A list request signed by the current master key at `chain`'s head.
    fn list_request(&self, chain: &KelChain) -> Result<SignedRequest, ClientError> {
        let now = self.clock.now();
        let signer = self.unlocked.signer(now)?;
        let by = master_at_head(chain, signer)?;
        let at = MasterPosition {
            did: &self.did,
            store: &self.store,
            by: &by,
        };
        let path = format!("/v1/offers/{}", self.offer.scid);
        master_request(&at, signer, "GET", &path, b"", self.random, now)
    }

    /// Waits until the offer is claimed; fails when it ends unclaimed (expired, cancelled,
    /// superseded) or expires. A claim whose co-signature does not cover the view the store
    /// answered (another `encKey` or `canKeepMaster`) is `ClientError::Link(LinkError::CoSig)`.
    pub async fn wait_for_claim(&self) -> Result<Claimed, ClientError> {
        let (_, mut chain) = master_log_of(self.executor, self.vault, &self.did).await?;
        // The store's wait answers at a change or at its timeout, so the first look takes the
        // state as it is and later ones wait for the claim.
        let mut wait = 0;
        loop {
            if self.expired() {
                return Err(ClientError::OfferEnded("expired".into()));
            }
            // Another flow may have used the master key at a later head during the wait.
            if check_used(self.vault, &self.offer.scid, &chain, None).is_err() {
                chain = master_log_of(self.executor, self.vault, &self.did).await?.1;
            }
            let request = self.list_request(&chain)?;
            let listings = self.executor.offers(&request, wait).await?;
            wait = LIST_WAIT_S;
            let ours = listings
                .into_iter()
                .find(|l| l.offer.offer.offer_id == self.offer.offer_id);
            match ours.map(|l| l.state) {
                Some(OfferState::Claimed { claim }) => {
                    let view: ClaimView = serde_json::from_value(json!(claim))
                        .map_err(|e| ClientError::Protocol(e.to_string()))?;
                    // The match code covers the device key only, and `fold` never reads the
                    // co-signature: check that the device signed this very view (its `encKey`
                    // and `canKeepMaster` too) before the master can sign it into the log.
                    link::verify_claim_view(&self.offer, &view)?;
                    return Ok(Claimed {
                        // `r` enters the code on the device-string path only: on the
                        // offer-string path the device scanned this offer, so its id was
                        // fixed before the device key was known.
                        match_code: link::match_code(
                            &self.offer.scid,
                            &self.offer.offer_id,
                            &view.device_key,
                            self.r.as_ref().map(|r| r.as_str()),
                        ),
                        device_key: view.device_key.clone(),
                        hint: view.hint.clone(),
                        can_keep_master: view.can_keep_master,
                        claim: view,
                    });
                }
                Some(OfferState::Open) => {}
                Some(other) => {
                    return Err(ClientError::OfferEnded(
                        serde_json::to_value(&other)
                            .ok()
                            .and_then(|v| v["state"].as_str().map(str::to_string))
                            .unwrap_or_default(),
                    ))
                }
                // The list holds open and claimed offers only.
                None => return Err(ClientError::OfferEnded("closed".into())),
            }
        }
    }

    /// The person confirmed the same match code: appends the `add` that spends `claimed`;
    /// then writes `device` (its name, kind, …) into the record with `holdsMaster: false`, never
    /// over an entry that says `true`;
    /// then, with `keep_master` (only where [`LinkFlow::may_keep`]), puts the master key into
    /// the device's inbox and marks the device `holdsMaster: "offered"`
    /// ([`super::master::mark_offered`]: never over `true`). The entry goes in before the key,
    /// so a device that takes the key at once finds its entry and ends `true`. When the entry
    /// write failed, no key goes: the push is put on the retry list and answers an error, and
    /// the entry write is tried once more, whole, with `holdsMaster: false` (never over `true`).
    /// `claimed` is read through the claim the flow checked, never through its shown fields.
    ///
    /// The flow stays: after a failed publish it can confirm again while the claim is
    /// `claimed`. The push and the record write run only after the publish succeeded, so a
    /// failed confirm did neither. When the store took the add but its answer (or the log read
    /// after it) was lost, or the publish never reached it (the next read of the log for the
    /// master key publishes the kept `add` again, `request::master_log_of`), confirming again
    /// finds, in the refreshed log, the `add` of this offer with this claim's device key
    /// and co-signature, publishes nothing, and runs the push and the record write once, under
    /// the flow's one unlock (a push past [`MasterUse::Link`]'s ttl is refused as expired).
    /// Once a confirm ran those steps, or when the log's add is another key's or another
    /// offer's, a repeat goes to the store, which refuses it before anything is pushed or
    /// written. Of two calls that overlap, one runs those steps and the other answers
    /// [`ClientError::Step`].
    pub async fn confirm(
        &self,
        claimed: &Claimed,
        device: DeviceEntry,
        keep_master: bool,
    ) -> Result<Linked, ClientError> {
        if keep_master && !self.may_keep(claimed) {
            return Err(ClientError::NotAKeeper(claimed.claim.device_key.clone()));
        }
        // This log is read under the flow's unlock: checked before the master key signs.
        let MasterLog {
            events,
            chain,
            replaces,
        } = master_log_ending(self.executor, self.vault, &self.did, &[], Ending::Unlink).await?;
        // The store took this claim's add before, but its answer (or the read after it) was
        // lost, so this flow never ran the steps after it: they run now, with no publish. Any
        // other add (another key, another offer) leaves the publish to the store's refusal.
        let landed = !self.followed_up.get()
            && events.iter().any(|e| {
                matches!(&e.op, Op::Add { add, offer, co_sig }
                    if *offer == self.offer.offer_id
                        && *co_sig == claimed.claim.co_sig
                        && add.iter().any(|k| k.sign == claimed.claim.device_key))
            });
        let (head, events, chain) = if landed {
            let log = self.executor.log(&self.did, 0, false).await?;
            let head = log.head.ok_or_else(|| {
                ClientError::Protocol("the executor accepted no head for the log".into())
            })?;
            (head, events, chain)
        } else {
            let signer = self.unlocked.signer(self.clock.now())?;
            let event = add_claimed(&chain, signer, &self.offer, &claimed.claim)?;
            let head =
                publish_by_master(self.executor, self.vault, &chain, &event, replaces.as_ref())
                    .await?;
            let (events, chain) = master_log_of(self.executor, self.vault, &self.did).await?;
            (head, events, chain)
        };
        let key_id = chain
            .state()
            .key_id_of(&claimed.claim.device_key)
            .cloned()
            .ok_or_else(|| ClientError::Protocol("the log does not list the new key".into()))?;
        // The add stands, so an unlock that expired since is the push's answer in `Linked`
        // (`master::push` asks for the signer before it seals): the entry is still written.
        // From here on the steps after the add run (the push is on the retry list before its
        // put): a later confirm goes to the store again, which refuses the spent offer, and one
        // that overlaps this one stops here.
        if self.followed_up.replace(true) {
            return Err(ClientError::Step(
                "another confirm of this offer is running the steps after the add",
            ));
        }
        // The whole entry, never over one that says `true`: a confirm that finishes late finds
        // the device may have taken the key since, and another writer may have said so.
        let not_held = |record: Option<&PrivateRecord>, _: &KelChain| match record
            .and_then(|r| r.devices.get(&key_id))
        {
            Some(entry) if entry.holds_master == HoldsMaster::Yes => {
                Err(ClientError::HoldsMaster(key_id.clone()))
            }
            _ => Ok(()),
        };
        let entry = [Change::Device {
            key_id: key_id.clone(),
            entry: DeviceEntry {
                holds_master: HoldsMaster::No,
                vault: None,
                ..device
            },
        }];
        let write_entry = || {
            record::write_if(
                self.executor,
                self.vault,
                &self.did,
                &entry,
                &not_held,
                self.random,
            )
        };
        // The entry goes in before the master key goes: a device that takes the key at once
        // finds its entry to mark `holdsMaster: true`.
        let listed = write_entry().await;
        let entry_in = matches!(listed, Ok(_) | Err(ClientError::HoldsMaster(_)));
        // The key goes only once the entry is in: a device that takes it at once marks an entry
        // that exists. A failed entry write leaves the push on the retry list (`retry_pushes`)
        // instead of sending a key no record lists.
        let master = match (entry_in, keep_master) {
            (true, true) => Some(
                super::master::push(
                    self.executor,
                    self.vault,
                    &events,
                    &chain,
                    &self.did,
                    super::master::Sealer::Unlocked(&self.unlocked),
                    &key_id,
                    self.clock,
                    self.random,
                )
                .await,
            ),
            (false, true) => {
                // The `add` stands: a vault that cannot keep the push is the push's answer, and
                // the entry write below still runs.
                let kept = self.vault.keep_push(&crate::vault::PendingPush {
                    scid: chain.id().to_string(),
                    key_id: key_id.clone(),
                });
                Some(Err(match kept {
                    Ok(()) => ClientError::Step(ENTRY_NOT_WRITTEN),
                    Err(e) => e.into(),
                }))
            }
            (_, false) => None,
        };
        let pushed = matches!(master, Some(Ok(_)));
        let record = match listed {
            Ok(_) if pushed => {
                super::master::mark_offered(
                    self.executor,
                    self.vault,
                    &self.did,
                    &chain,
                    vec![key_id.clone()],
                    self.random,
                )
                .await
            }
            // The entry is not in yet, so no key went: one more try.
            _ if !entry_in => write_entry().await,
            listed => listed,
        };
        Ok(Linked {
            head,
            key_id,
            master,
            record,
        })
    }
}
