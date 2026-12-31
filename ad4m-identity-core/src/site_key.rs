//! A coasys.id page that keeps the master key gives its own browser a device key. The private
//! record is sealed to device keys, so the page needs one to read what other devices wrote.
//!
//! The page holds the master key and the new key, so it is both sides of the link: it opens an
//! offer bound to its own key, claims it and signs the `add`. No ticket, no match code: nothing
//! crosses to another screen. The store takes the `add` because it spends that claim.
//!
//! | step | function | what the page does |
//! |---|---|---|
//! | 1 | [`OwnKeyLink::open`] | posts the signed offer |
//! | 2 | [`OwnKeyLink::claim_bytes`] | signs them with its WebCrypto key |
//! | 3 | [`OwnKeyLink::claim`] | posts the claim |
//! | 4 | [`OwnKeyLink::add`] | publishes the event |
//!
//! Like [`crate::holder`]: no I/O, no clock. The signing key never comes here.

use ad4m_hash_chain::Multikey;
use rand_core::{CryptoRng, RngCore};
use serde_json::Value;
use zeroize::Zeroizing;

use crate::build::add_claimed;
use crate::domain::signing_bytes;
use crate::holder::{at_head, Failure, MasterKey};
use crate::link::{self, Claim, LinkError, Offer, OfferKind, SignedOffer, CLAIM_DOMAIN};
use crate::Event;

/// The kind of offer that adds the page's key: the one a scanned sign-in offer has.
const OWN_KEY_OFFER: OfferKind = OfferKind::SignIn;

/// The page's own key on its way into the log. In memory only: after a reload the page starts
/// again, with the same key when the log does not list it yet.
pub struct OwnKeyLink {
    signed_offer: SignedOffer,
    /// The claim secret of the offer's `s` ([`link::claim_secret`]): what the claim carries.
    claimed: Zeroizing<String>,
    device_key: Multikey,
    enc_key: Multikey,
}

impl OwnKeyLink {
    /// An offer bound to the page's `device_key`, signed by the current master key.
    pub fn open<R: CryptoRng + RngCore>(
        master: &MasterKey,
        events: &[Value],
        device_key: &str,
        enc_key: &str,
        now: u64,
        rng: &mut R,
    ) -> Result<Self, Failure> {
        let (chain, signer, by) = at_head(master, events)?;
        let mut s = Zeroizing::new([0u8; link::SECRET_LEN]);
        rng.fill_bytes(&mut s[..]);
        let mut id = [0u8; link::OFFER_ID_LEN];
        rng.fill_bytes(&mut id);
        let offer = Offer {
            scid: chain.id().clone(),
            offer_id: bs58::encode(id).into_string(),
            kind: OWN_KEY_OFFER,
            commit: link::offer_commit(&s),
            expires: now + link::OFFER_TTL_S,
            device_key: Some(device_key.to_string()),
        };
        Ok(OwnKeyLink {
            signed_offer: link::sign_offer(offer, by, &signer)?,
            claimed: Zeroizing::new(link::claim_secret(&s)),
            device_key: device_key.to_string(),
            enc_key: enc_key.to_string(),
        })
    }

    /// The body of `POST /v1/offers/{scid}`.
    pub fn signed_offer(&self) -> &SignedOffer {
        &self.signed_offer
    }

    /// `canKeepMaster` is false: the page's master key did not come through this key, and no
    /// other device should send it one.
    fn unsigned(&self) -> Claim {
        Claim {
            offer_id: self.signed_offer.offer.offer_id.clone(),
            s: self.claimed.to_string(),
            device_key: self.device_key.clone(),
            enc_key: self.enc_key.clone(),
            can_keep_master: false,
            hint: None,
            reveal: None,
            co_sig: String::new(),
        }
    }

    /// The bytes the page's device key signs.
    pub fn claim_bytes(&self) -> Result<Vec<u8>, Failure> {
        let claim = self.unsigned();
        let body = link::claim_body(&self.signed_offer.offer.scid, &claim);
        Ok(signing_bytes(CLAIM_DOMAIN, &body)?)
    }

    /// The body of `POST /v1/offers/{scid}/{offerId}/claim`, with the signature `co_sig` over
    /// [`OwnKeyLink::claim_bytes`].
    pub fn claim(&self, co_sig: &str) -> Result<Claim, Failure> {
        let mut claim = self.unsigned();
        claim.co_sig = co_sig.to_string();
        link::verify_claim(&self.signed_offer.offer.scid, &claim)?;
        Ok(claim)
    }

    /// The `add` that spends the claim, at the head of `events`.
    pub fn add(
        &self,
        master: &MasterKey,
        events: &[Value],
        co_sig: &str,
    ) -> Result<Event, Failure> {
        let (mut chain, signer, _) = at_head(master, events)?;
        let offer = &self.signed_offer.offer;
        if offer.scid != *chain.id() {
            return Err(LinkError::WrongScid.into());
        }
        let view = link::claim_view(&self.claim(co_sig)?, 0);
        link::verify_claim_view(offer, &view)?;
        let event = add_claimed(&chain, &signer, offer, &view)?;
        // A key the log already holds is refused here, not at the store.
        crate::import(&mut chain, std::slice::from_ref(&event))?;
        Ok(event)
    }
}
