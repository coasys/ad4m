//! `link`, the holder's side: add a device or an executor to the identity. The device's side
//! (the claim) runs on the executor (`identity.claimOffer`).
//!
//! 1. [`LinkFlow::open`]: one unlock of the vault for the whole flow; an offer signed by the
//!    current master key at the log's head (`identity.openOffer`); the offer link carries the
//!    secret `s` in its fragment only.
//! 2. The surface hands the link over (QR code, paste, `ad4m-executor claim <link>`).
//! 3. [`LinkFlow::wait_for_claim`]: master-signed list requests (`identity.offers`) until the
//!    offer is claimed; the device's co-signature must cover the claim the store answered
//!    (`link::verify_claim_view`); the claim's device key gives the match code both sides show
//!    (with a scanned device string, its `r` too).
//! 4. [`LinkFlow::confirm`] after the person sees the same code: the `add` that spends the
//!    claim, signed by the current master key (`identity.publish`).

use ad4m_hash_chain::{encode_proof_value, hash_bytes};
use ad4m_identity_core::build::add_claimed;
use ad4m_identity_core::inbox::OfferTicket;
use ad4m_identity_core::link::{
    self, ClaimView, DeviceString, Offer, OfferKind, OfferString, SignedBy, SignedOffer,
};
use ad4m_identity_core::{signing_bytes, KelChain, REQUEST_DOMAIN};
use ad4m_ldk::identity::{OfferState, RequestBody, SignedHead, SignedRequest};
use serde_json::json;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::secret::Secret;
use crate::vault::{MasterSigner, MasterUse, Unlocked, Vault, VaultError};
use crate::{fold, ClientError, Clock, Random};

/// How long a signed list request stays valid (the store takes at most 300 s).
const REQUEST_TTL_S: u64 = 60;

/// The seconds each list request waits for a change (the store's longest wait).
const LIST_WAIT_S: u8 = 8;

/// A claim that arrived: what the confirm card shows.
#[derive(Clone, Debug, PartialEq)]
pub struct Claimed {
    /// "R7K Q2M": the joining device shows the same code.
    pub match_code: String,
    pub device_key: String,
    pub hint: Option<String>,
    claim: ClaimView,
}

/// The holder's side of one link.
pub struct LinkFlow<'a, R: ExecutorRpc> {
    executor: &'a ViaExecutor<R>,
    clock: &'a dyn Clock,
    random: &'a dyn Random,
    unlocked: Unlocked,
    did: String,
    /// The store's `did:key`, from the head the executor accepted: what a signed request names.
    store: String,
    offer: Offer,
    signed: SignedOffer,
    offer_string: OfferString,
    /// The scanned device string's `r`, which the match code covers.
    r: Option<zeroize::Zeroizing<String>>,
    _secret: Secret<[u8; 32]>,
}

fn b58_random(random: &dyn Random, len: usize) -> String {
    let mut bytes = vec![0u8; len];
    random.fill(&mut bytes);
    bs58::encode(bytes).into_string()
}

/// The identity's log through the executor, refreshed and folded here.
async fn chain_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<KelChain, ClientError> {
    fold(&executor.events(did).await?)
}

/// The `did:key` of the store whose head the executor accepted for `did`: a signed request is
/// for that store only.
async fn store_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<String, ClientError> {
    executor
        .log(did, 0, false)
        .await?
        .head
        .map(|head| head.store)
        .ok_or_else(|| {
            ClientError::Protocol(format!(
                "the executor accepted no head from the identity store for {did}"
            ))
        })
}

impl<'a, R: ExecutorRpc> LinkFlow<'a, R> {
    /// Opens an offer of `kind` (`Node` for an executor) for the identity `did`, whose store
    /// is at `store_url`, and makes its link. With `device` (a device string the holder scanned)
    /// the offer is bound to its signing key: only that key may claim it, its
    /// [`LinkFlow::ticket`] goes to the device's pre-join inbox, and the match code covers the
    /// string's `r`. A `device` string past its `exp` opens no offer.
    #[allow(clippy::too_many_arguments)]
    pub async fn open(
        executor: &'a ViaExecutor<R>,
        vault: &dyn Vault,
        did: &str,
        kind: OfferKind,
        device: Option<&DeviceString>,
        store_url: &str,
        clock: &'a dyn Clock,
        random: &'a dyn Random,
    ) -> Result<LinkFlow<'a, R>, ClientError> {
        let scid = ad4m_identity_core::scid_of(did)
            .ok_or_else(|| ClientError::Protocol(format!("{did} is not a did:scid:coasys:1")))?
            .to_string();
        let chain = chain_of(executor, did).await?;
        let store = store_of(executor, did).await?;
        // The unlock and the offer start at the same time, so the unlock lasts exactly to the
        // end of the store's confirm grace ([`MasterUse::ttl_s`]).
        let now = clock.now();
        let unlocked = vault.unlock(&scid, MasterUse::Link, now)?;
        let mut s = zeroize::Zeroizing::new([0u8; link::SECRET_LEN]);
        random.fill(&mut s[..]);
        let secret = Secret::new(*s);
        let offer = Offer {
            scid: scid.clone(),
            offer_id: b58_random(random, link::OFFER_ID_LEN),
            kind,
            commit: link::offer_commit(secret.expose()),
            expires: now + link::OFFER_TTL_S,
            device_key: device.map(|device| device.sign.clone()),
            bot: None,
        };
        let signer = unlocked.signer(clock.now())?;
        let head = chain.head();
        let master = chain
            .state()
            .current_master()
            .ok_or_else(|| ClientError::Protocol("the identity has ended".into()))?;
        if master.sign != signer.key() {
            return Err(ClientError::Protocol(
                "the vault's master key is not the identity's current master".into(),
            ));
        }
        let by = SignedBy {
            key_id: master.id.clone(),
            kel_seq: head.seq,
            kel_hash: head.hash.clone(),
        };
        let signed = link::sign_offer(offer.clone(), by, signer)?;
        let wire: ad4m_ldk::identity::SignedOffer = serde_json::from_value(json!(&signed))
            .map_err(|e| ClientError::Protocol(e.to_string()))?;
        // Asked after the unlock, whose prompt can take any time: past its `exp` the device
        // reads the string's inbox no more, so its ticket could not arrive.
        if device.is_some_and(|device| clock.now() >= device.exp) {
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
            clock,
            random,
            unlocked,
            did: did.to_string(),
            store,
            offer,
            signed,
            offer_string,
            r: device.map(|device| zeroize::Zeroizing::new(device.r.clone())),
            _secret: secret,
        })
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

    /// The current master under the flow's one unlock, for what the surface signs as part of
    /// this link: the ticket for the device's inbox and the store request that writes it.
    pub fn signer(&self) -> Result<&dyn MasterSigner, VaultError> {
        self.unlocked.signer(self.clock.now())
    }

    /// A list request signed by the current master key at `chain`'s head.
    fn list_request(&self, chain: &KelChain) -> Result<SignedRequest, ClientError> {
        let now = self.clock.now();
        let signer = self.unlocked.signer(now)?;
        let master = chain
            .state()
            .current_master()
            .ok_or_else(|| ClientError::Protocol("the identity has ended".into()))?;
        let head = chain.head();
        let req = RequestBody {
            did: self.did.clone(),
            store: self.store.clone(),
            key_id: master.id.clone(),
            kel_seq: head.seq,
            kel_hash: head.hash.clone(),
            method: "GET".into(),
            path: format!("/v1/offers/{}", self.offer.scid),
            body_hash: hash_bytes(b""),
            nonce: b58_random(self.random, 16),
            expires: now + REQUEST_TTL_S,
        };
        let bytes = signing_bytes(REQUEST_DOMAIN, &req)
            .map_err(|e| ClientError::Protocol(e.to_string()))?;
        let sig = encode_proof_value(&signer.sign(&bytes));
        Ok(SignedRequest { req, sig })
    }

    /// Waits until the offer is claimed; fails when it ends unclaimed (expired, cancelled,
    /// superseded) or expires. A claim whose co-signature does not cover the view the store
    /// answered (another `encKey` or `canKeepMaster`) is `ClientError::Link(LinkError::CoSig)`.
    pub async fn wait_for_claim(&self) -> Result<Claimed, ClientError> {
        let chain = chain_of(self.executor, &self.did).await?;
        // The store's wait answers at a change or at its timeout, so the first look takes the
        // state as it is and later ones wait for the claim.
        let mut wait = 0;
        loop {
            // Past the offer's expiry the offer ended, whatever the unlock says.
            if self.clock.now() >= self.offer.expires {
                return Err(ClientError::OfferEnded("expired".into()));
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

    /// The person confirmed the same match code: appends the `add` that spends `claimed`. The
    /// flow stays: after a failed publish it can confirm again while the claim is `claimed`
    /// (once the store took the add, the offer is `spent` and a repeat is refused).
    pub async fn confirm(&self, claimed: &Claimed) -> Result<SignedHead, ClientError> {
        let chain = chain_of(self.executor, &self.did).await?;
        let signer = self.unlocked.signer(self.clock.now())?;
        let event = add_claimed(&chain, signer, &self.offer, &claimed.claim)?;
        Ok(self.executor.publish(std::slice::from_ref(&event)).await?)
    }
}
