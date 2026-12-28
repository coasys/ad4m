//! "Link this browser", the holder's side: a coasys.id page that keeps the current master key (a
//! phone's browser) gives another browser its own device key. The other browser's side is
//! [`crate::device`]. The same page links an app: its side is the executor's
//! (`identity.prepareDevice` and the ticket of its pre-join inbox), as for a holder that is an app.
//!
//! | step | who | what |
//! |---|---|---|
//! | 1 | computer | shows its device string as a QR code ([`crate::device::device_string`]) |
//! | 2 | phone | [`BrowserLink::open`]: an offer bound to that key, and the sealed ticket |
//! | 3 | computer | opens the ticket, claims the offer, shows the match code |
//! | 4 | phone | [`BrowserLink::check_claim`], then the person types the code the computer shows |
//! | 5 | phone | [`BrowserLink::approve`]: the `add`, only for the right code |
//!
//! The phone never shows the code and no function here returns it: a person who scanned a
//! forwarded QR code has no code to type, where a "do they match?" screen invites a yes.
//! One [`BrowserLink`] takes one [`BrowserLink::approve`], right or wrong, before
//! [`BROWSER_LINK_TTL_S`] has passed. It lives in memory only: after a reload the person scans
//! again.
//!
//! The code hashes the offer id, which [`BrowserLink::open`] draws after the scan, the device
//! string's `r`, which the store never sees, and the claim's `reveal`, which the string committed
//! to ([`link::CodeChain`]). So the asking browser cannot know the code before the phone scanned,
//! and has nothing left to vary after; the store cannot compute it; and one who swapped the QR
//! code cannot search for an offer that makes the real browser show the same code. What the code
//! does not stop is in the spec, section 11.
//!
//! A browser's key goes into the log with the sign-in mark, signed by the master key: it signs web
//! logins, never a native one (the host's rule, not part of the key's name).
//!
//! An app's key goes in without a mark: it acts as the person everywhere. So the page says which of
//! the two it expects ([`BrowserLink::open`]), and the device string has to say the same. It reads
//! the string's word first ([`shown_by`]) and asks the person with the words for that kind, before
//! it opens anything. An app's claim always says that it could keep the master key (its custody
//! service has a key for it): that is reported and never answered. Nothing here sends the master key.
//!
//! Like [`crate::holder`]: no I/O, no clock.

use ad4m_hash_chain::{canonical_json, Multikey};
use rand_core::{CryptoRng, RngCore};
use serde_json::{json, Value};
use zeroize::{Zeroize, Zeroizing};

use crate::build::{add_claimed, revoke};
use crate::holder::{at_head, failure, malformed, sign_store_request, Failure, MasterKey};
use crate::inbox::{pre_address, seal, sign_payload, InboxAddress, InboxBody, OfferTicket};
use crate::link::{self, ClaimView, DeviceString, LinkError, Offer, ShownBy, SignedOffer};
use crate::{Event, KeyId};

/// How long the phone takes an answer after the scan. An offer may live [`link::OFFER_TTL_S`];
/// this link needs one claim and one typed code, both within reach of one person.
pub const BROWSER_LINK_TTL_S: u64 = 180;
/// How far the asking browser's clock may run ahead of the phone's when its string's `exp` is
/// checked against [`link::OFFER_TTL_S`].
const CLOCK_SKEW_S: u64 = 60;

fn refused(reason: &str, detail: &str) -> Failure {
    failure("browser-link", reason, detail)
}

/// What the phone's page sends once a link is open: first the offer, then the ticket.
#[derive(Clone, Debug)]
pub struct Requests {
    /// The body of `POST /v1/offers/{scid}`.
    pub signed_offer: SignedOffer,
    /// `/v1/inbox/pre/{address}`: where the ticket is `PUT`.
    pub inbox_path: String,
    /// The exact body of that `PUT` (the header signs its hash).
    pub inbox_body: String,
    /// Its `X-Coasys-Request` header.
    pub inbox_header: String,
}

/// The asking device's claim, checked: what the phone shows. The match code is not in it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Claimant {
    pub device_key: Multikey,
    pub enc_key: Multikey,
    pub can_keep_master: bool,
    /// What the device calls itself. Nothing proves it. An app gives no name.
    pub hint: Option<String>,
}

/// What shows the scanned `text` (a device string or a device link), by its own word. Nothing is
/// opened and nothing is sent: the page asks the person with the words for this kind, and then opens
/// the link for it.
pub fn shown_by(text: &str) -> Result<ShownBy, Failure> {
    Ok(DeviceString::parse_link(text)?.kind)
}

/// One link in progress on the phone.
pub struct BrowserLink {
    /// What the person was asked about, and what the match code covers.
    expects: ShownBy,
    offer: Offer,
    r: Zeroizing<String>,
    commit: String,
    ended: bool,
}

impl BrowserLink {
    /// The person scanned `text` (a device string or a device link): an offer bound to that
    /// device's key, signed by the log's current master key, and its ticket sealed to the
    /// device. `store_url` is the store's address, `store` its `did:key`.
    ///
    /// `expects` is the kind the person was asked about: a string of the other kind opens nothing
    /// (`NotASignIn`, `NotAnApp`). [`ShownBy::SignIn`] adds a key with the sign-in mark,
    /// [`ShownBy::Device`] one without.
    ///
    /// `allow_keep_master` is a person's opt-in to a master key on the new device: always refused
    /// (`MasterNotAllowed`), because a sign-in key may not keep it and this page does not send it to
    /// an app.
    #[allow(clippy::too_many_arguments)]
    pub fn open<R: CryptoRng + RngCore>(
        master: &MasterKey,
        events: &[Value],
        text: &str,
        store_url: &str,
        store: &str,
        expects: ShownBy,
        allow_keep_master: bool,
        now: u64,
        rng: &mut R,
    ) -> Result<(BrowserLink, Requests), Failure> {
        if allow_keep_master {
            return Err(refused(
                "MasterNotAllowed",
                match expects {
                    ShownBy::SignIn => "a sign-in key may not keep the master key",
                    ShownBy::Device => "a page does not send the master key to an app",
                },
            ));
        }
        let device = DeviceString::parse_link(text)?;
        match (expects, device.kind) {
            (ShownBy::SignIn, ShownBy::Device) => {
                return Err(refused(
                    "NotASignIn",
                    "that code is an app's: the person was asked about a browser",
                ))
            }
            (ShownBy::Device, ShownBy::SignIn) => {
                return Err(refused(
                    "NotAnApp",
                    "that code is a browser's: the person was asked about an app",
                ))
            }
            (ShownBy::SignIn, ShownBy::SignIn) | (ShownBy::Device, ShownBy::Device) => {}
        }
        if now >= device.exp {
            return Err(refused("Expired", "the code on the other screen expired"));
        }
        if device.exp > now + link::OFFER_TTL_S + CLOCK_SKEW_S {
            return Err(refused(
                "TooLong",
                "the code on the other screen lives longer than a code may",
            ));
        }
        if device.store.trim_end_matches('/') != store_url.trim_end_matches('/') {
            return Err(refused(
                "OtherStore",
                "the other device reads its inbox at another store",
            ));
        }
        let (chain, signer, by) = at_head(master, events)?;
        let mut s = Zeroizing::new([0u8; link::SECRET_LEN]);
        rng.fill_bytes(&mut s[..]);
        let mut id = [0u8; link::OFFER_ID_LEN];
        rng.fill_bytes(&mut id);
        let offer = Offer {
            scid: chain.id().clone(),
            offer_id: bs58::encode(id).into_string(),
            kind: expects.offer_kind(),
            commit: link::offer_commit(&s),
            expires: now + BROWSER_LINK_TTL_S,
            device_key: Some(device.sign.clone()),
        };
        let signed_offer = link::sign_offer(offer.clone(), by.clone(), &signer)?;

        let pre = pre_address(&device.sign, &device.r).map_err(malformed)?;
        let ticket = InboxBody::OfferTicket(Box::new(OfferTicket {
            store: store_url.to_string(),
            scid: offer.scid.clone(),
            offer_id: offer.offer_id.clone(),
            s: bs58::encode(&s[..]).into_string(),
            signed_offer: signed_offer.clone(),
        }));
        let mut payload =
            sign_payload(device.sign.clone(), ticket, now, by, &signer).map_err(malformed)?;
        let sealed = seal(
            &device.enc,
            &InboxAddress::Pre(pre.clone()),
            Some(&device.r),
            &payload,
            rng,
        );
        if let InboxBody::OfferTicket(ticket) = &mut payload.body {
            ticket.s.zeroize();
        }
        let inbox_path = format!("/v1/inbox/pre/{pre}");
        let inbox_body = canonical_json(&json!({
            "sealed": sealed.map_err(malformed)?,
            "bind": { "scid": offer.scid, "offerId": offer.offer_id, "sign": device.sign },
            "ttl": BROWSER_LINK_TTL_S,
        }))
        .map_err(malformed)?;
        let inbox_header = sign_store_request(
            master,
            events,
            store,
            "PUT",
            &inbox_path,
            inbox_body.as_bytes(),
            now,
            rng,
        )?;
        Ok((
            BrowserLink {
                expects,
                offer,
                r: Zeroizing::new(device.r),
                commit: device.commit,
                ended: false,
            },
            Requests {
                signed_offer,
                inbox_path,
                inbox_body,
                inbox_header,
            },
        ))
    }

    /// The offer id, to find this link in the store's list and to cancel it there.
    pub fn offer_id(&self) -> &str {
        &self.offer.offer_id
    }

    /// Unix seconds: from then on the link takes no answer.
    pub fn expires(&self) -> u64 {
        self.offer.expires
    }

    fn live(&self, now: u64) -> Result<(), Failure> {
        if self.ended {
            return Err(refused("Ended", "this link has ended: scan a new code"));
        }
        if now >= self.offer.expires {
            return Err(refused("Expired", "this link expired: scan a new code"));
        }
        Ok(())
    }

    /// Checks the claim the store lists for this offer: it is the scanned device's own key, its
    /// co-signature covers the claim, and its `reveal` opens the string's `commit`. A browser's claim
    /// that asks to keep the master key is refused (`AsksForMaster`). An app's claim says so as a
    /// matter of course: [`Claimant::can_keep_master`] reports it, and nobody is sent anything.
    pub fn check_claim(&self, view: &ClaimView, now: u64) -> Result<Claimant, Failure> {
        self.live(now)?;
        if view.can_keep_master && self.expects == ShownBy::SignIn {
            return Err(refused(
                "AsksForMaster",
                "the other browser asks to keep the master key",
            ));
        }
        link::verify_claim_view(&self.offer, view)?;
        link::check_reveal(&self.commit, view.reveal.as_deref())?;
        Ok(Claimant {
            device_key: view.device_key.clone(),
            enc_key: view.enc_key.clone(),
            can_keep_master: view.can_keep_master,
            hint: view.hint.clone(),
        })
    }

    /// The `add` of the device's key, when `typed` is the code its screen shows (case, spaces
    /// and dashes do not matter). The link ends with this call, whatever it answers: after a
    /// wrong code (`WrongCode`) the page cancels the offer and the person scans again. A page
    /// whose publish of the `add` failed sends the same event again.
    pub fn approve(
        &mut self,
        master: &MasterKey,
        events: &[Value],
        view: &ClaimView,
        typed: &str,
        now: u64,
    ) -> Result<Event, Failure> {
        let checked = self.check_claim(view, now);
        self.ended = true;
        checked?;
        let code = link::match_code(
            &self.offer.scid,
            &self.offer.offer_id,
            &view.device_key,
            Some(link::Scanned {
                kind: self.expects,
                r: &self.r,
                reveal: view.reveal.as_deref().unwrap_or_default(),
            }),
        );
        if plain(typed) != plain(&code) {
            return Err(refused(
                "WrongCode",
                "that is not the code on the other screen",
            ));
        }
        let (chain, signer, _) = at_head(master, events)?;
        if self.offer.scid != *chain.id() {
            return Err(LinkError::WrongScid.into());
        }
        Ok(add_claimed(&chain, &signer, &self.offer, view)?)
    }
}

/// A code as compared: upper case, no spaces or dashes. The alphabet has no 0 and no 1, so those
/// read as the letters they look like.
fn plain(code: &str) -> String {
    code.chars()
        .filter(|c| !c.is_whitespace() && *c != '-')
        .map(|c| match c.to_ascii_uppercase() {
            '0' => 'O',
            '1' => 'I',
            c => c,
        })
        .collect()
}

/// The `revoke` of the device keys `key_ids`, signed by the current master key at the head of
/// `events`. It ends a linked browser or app: its sessions, and every signature after it.
pub fn sign_revoke(
    master: &MasterKey,
    events: &[Value],
    key_ids: &[KeyId],
) -> Result<Event, Failure> {
    let (mut chain, signer, _) = at_head(master, events)?;
    let event = revoke(&chain, &signer, key_ids, None)?;
    // A key the log does not list, or one revoked before, is refused here, not at the store.
    crate::import(&mut chain, std::slice::from_ref(&event))?;
    Ok(event)
}
