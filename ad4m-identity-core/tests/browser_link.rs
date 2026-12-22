//! "Link this browser" (`browser_link` and `device`): the phone's page holds the derived master
//! key, the computer's page a signing key it only signs bytes with. Each attack has its test.
//! Runs native and on wasm32.
#![cfg(all(feature = "build", feature = "words"))]

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

use std::cell::RefCell;

use ad4m_identity_core::browser_link::{sign_revoke, BrowserLink, Requests, BROWSER_LINK_TTL_S};
use ad4m_identity_core::build::Signer;
use ad4m_identity_core::device::{self, EncKey};
use ad4m_identity_core::holder::{self, MasterKey};
use ad4m_identity_core::inbox::{sign_payload, Accept, InboxBody};
use ad4m_identity_core::link::{
    claim_view, may_keep_master, sign_offer, verify_offer, ClaimView, CodeChain, DeviceString,
    OfferKind, ShownBy,
};
use ad4m_identity_core::{fold_json, Event, Op};
use ed25519_dalek::SigningKey;
use rand_core::OsRng;
use serde_json::Value;

const NOW: u64 = 1_800_000_000;
const STORE_URL: &str = "https://store.example";
const STORE: &str = "did:key:z6MkStore";

fn phone() -> (MasterKey, Vec<Value>) {
    let (entropy, _) = holder::new_master(&mut OsRng).unwrap();
    let created = holder::create_log(&entropy[..]).unwrap();
    let events = created
        .events
        .iter()
        .map(|e| serde_json::to_value(e).unwrap())
        .collect();
    (created.master, events)
}

/// The computer's page.
struct Computer {
    key: SigningKey,
    enc: EncKey,
    r: String,
    codes: RefCell<CodeChain>,
}

impl Computer {
    fn new(seed: u8) -> Self {
        Computer {
            key: SigningKey::from_bytes(&[seed; 32]),
            enc: EncKey::generate(&mut OsRng),
            r: device::new_r(&mut OsRng),
            codes: RefCell::new(device::new_code_chain(&mut OsRng)),
        }
    }

    fn string(&self, exp: u64) -> String {
        device::device_string(
            &self.key.key(),
            &self.enc.multikey(),
            &self.r,
            &self.codes.borrow().commit(),
            exp,
            Some("Firefox on a laptop"),
            STORE_URL,
        )
        .unwrap()
    }

    /// Takes the ticket of `requests` as the store hands it over, and claims: the claim as the
    /// store lists it, and the code this screen shows.
    fn claim(
        &self,
        requests: &Requests,
        events: &[Value],
        can_keep_master: bool,
    ) -> (ClaimView, String) {
        let address = device::pre_address(&self.key.key(), &self.r).unwrap();
        assert_eq!(requests.inbox_path, format!("/v1/inbox/pre/{address}"));
        let body: Value = serde_json::from_str(&requests.inbox_body).unwrap();
        let payload = device::open_message(
            &self.enc,
            &address,
            &self.r,
            body["sealed"].as_str().unwrap(),
        )
        .unwrap();
        let chain = fold_json(events).unwrap();
        let Accept::ClaimOffer(ticket) =
            device::check_message(&payload, &self.key.key(), &chain, NOW).unwrap()
        else {
            panic!("a ticket asks for a claim");
        };
        let (key, enc) = (self.key.key(), self.enc.multikey());
        let bytes = device::claim_bytes(&ticket, &key, &enc, can_keep_master).unwrap();
        let co_sig = device::proof_value(&Signer::sign(&self.key, &bytes)).unwrap();
        let reveal = self
            .codes
            .borrow_mut()
            .reveal_for(&ticket.offer_id)
            .unwrap();
        let claim =
            device::claim(&ticket, &key, &enc, can_keep_master, None, &co_sig, &reveal).unwrap();
        (
            claim_view(&claim, NOW + 5),
            device::match_code(&ticket.scid, &ticket.offer_id, &key, &self.r, &reveal),
        )
    }
}

fn open(
    master: &MasterKey,
    events: &[Value],
    text: &str,
    allow: bool,
) -> Result<(BrowserLink, Requests), holder::Failure> {
    BrowserLink::open(
        master, events, text, STORE_URL, STORE, allow, NOW, &mut OsRng,
    )
}

fn grown(events: &[Value], event: &Event) -> Vec<Value> {
    let mut all = events.to_vec();
    all.push(serde_json::to_value(event).unwrap());
    all
}

#[test]
fn the_typed_code_adds_the_browsers_own_key_and_a_revoke_ends_it() {
    let (master, events) = phone();
    let computer = Computer::new(1);
    // The camera opens the link; the bare string works too.
    let link_text = device::device_link(&computer.string(NOW + 300)).unwrap();
    assert!(link_text.starts_with("https://coasys.id/d#coasys:device:1:"));
    let (mut link, requests) = open(&master, &events, &link_text, false).unwrap();
    let chain = fold_json(&events).unwrap();
    assert_eq!(verify_offer(&requests.signed_offer, &chain, NOW), Ok(()));
    let offer = &requests.signed_offer.offer;
    assert_eq!(offer.kind, OfferKind::Browser);
    assert_eq!(offer.device_key, Some(computer.key.key()));
    assert_eq!(link.offer_id(), offer.offer_id);
    assert_eq!(link.expires(), NOW + BROWSER_LINK_TTL_S);

    let (view, code) = computer.claim(&requests, &events, false);
    let claimant = link.check_claim(&view, NOW + 10).unwrap();
    assert_eq!(claimant.device_key, computer.key.key());
    assert!(!claimant.can_keep_master);
    // Typed as a person types it.
    let typed = code.to_lowercase().replace(' ', "-");
    let add = link
        .approve(&master, &events, &view, &typed, NOW + 20)
        .unwrap();
    assert!(matches!(&add.op, Op::Add { offer: id, .. } if *id == offer.offer_id));
    let linked = grown(&events, &add);
    let chain = fold_json(&linked).unwrap();
    let id = chain
        .state()
        .device_key_id_of(&computer.key.key())
        .unwrap()
        .clone();
    assert!(chain.state().key_valid_at(&id, chain.head().seq));
    // The master key signed the browser mark with it: what the key signs is not the person's word.
    assert!(chain.state().is_browser(&id) && !chain.state().speaks_for_person(&id));
    // The log does not let this key keep the master key.
    let typed_events: Vec<Event> = linked
        .iter()
        .map(|e| Event::from_json(e).unwrap())
        .collect();
    assert!(!may_keep_master(&typed_events, &id));

    let revoke = sign_revoke(&master, &linked, std::slice::from_ref(&id)).unwrap();
    let chain = fold_json(&grown(&linked, &revoke)).unwrap();
    assert!(!chain.state().key_valid_at(&id, chain.head().seq));
    // A key the log does not list, or one revoked before, is refused before it is published.
    assert!(sign_revoke(&master, &linked, &["d9".into()]).is_err());
    assert!(sign_revoke(&master, &grown(&linked, &revoke), &[id]).is_err());
}

#[test]
fn a_forwarded_qr_code_without_the_code_adds_nothing() {
    let (master, events) = phone();
    let attacker = Computer::new(2);
    let (mut link, requests) = open(&master, &events, &attacker.string(NOW + 300), false).unwrap();
    let (view, code) = attacker.claim(&requests, &events, false);
    // The phone learns a claim is there, and never the code.
    let shown = format!("{:?}", link.check_claim(&view, NOW + 1).unwrap());
    assert!(!shown.contains(&code) && !shown.contains(&code.replace(' ', "")));
    let refused = link
        .approve(&master, &events, &view, "", NOW + 2)
        .unwrap_err();
    assert_eq!(refused.reason, "WrongCode");
}

#[test]
fn a_wrong_code_ends_the_link_and_so_does_a_right_one() {
    let (master, events) = phone();
    let computer = Computer::new(3);
    let (mut link, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let (view, code) = computer.claim(&requests, &events, false);
    let wrong = if code == "AAA AAA" {
        "BBB BBB"
    } else {
        "AAA AAA"
    };
    let first = link.approve(&master, &events, &view, wrong, NOW + 1);
    assert_eq!(first.unwrap_err().reason, "WrongCode");
    // The right code comes too late: one attempt per scan.
    let second = link.approve(&master, &events, &view, &code, NOW + 2);
    assert_eq!(second.unwrap_err().reason, "Ended");
    assert_eq!(
        link.check_claim(&view, NOW + 2).unwrap_err().reason,
        "Ended"
    );

    // Replay: after the right code the link signs no second event, and its claim fits no other
    // link.
    let (mut link, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let (view, code) = computer.claim(&requests, &events, false);
    link.approve(&master, &events, &view, &code, NOW + 1)
        .unwrap();
    let again = link.approve(&master, &events, &view, &code, NOW + 1);
    assert_eq!(again.unwrap_err().reason, "Ended");
    let (next, _) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    assert_eq!(
        next.check_claim(&view, NOW + 1).unwrap_err().reason,
        "cosig"
    );
}

#[test]
fn an_expired_string_or_link_is_refused() {
    let (master, events) = phone();
    let computer = Computer::new(4);
    let reason = |exp| {
        open(&master, &events, &computer.string(exp), false)
            .err()
            .map(|e| e.reason)
    };
    assert_eq!(reason(NOW).as_deref(), Some("Expired"));
    // A string that never runs out is no use to whoever forwards it.
    assert_eq!(reason(NOW + 86_400).as_deref(), Some("TooLong"));

    let (mut link, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let (view, code) = computer.claim(&requests, &events, false);
    let late = link.approve(&master, &events, &view, &code, NOW + BROWSER_LINK_TTL_S);
    assert_eq!(late.unwrap_err().reason, "Expired");
}

#[test]
fn a_browser_that_asks_for_the_master_key_is_refused() {
    let (master, events) = phone();
    let computer = Computer::new(5);
    let (mut link, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let (view, code) = computer.claim(&requests, &events, true);
    assert_eq!(
        link.check_claim(&view, NOW + 1).unwrap_err().reason,
        "AsksForMaster"
    );
    let refused = link.approve(&master, &events, &view, &code, NOW + 1);
    assert_eq!(refused.unwrap_err().reason, "AsksForMaster");
    // The flag cannot be dropped on the way: the co-signature covers it.
    let (link, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let (mut view, _) = computer.claim(&requests, &events, true);
    view.can_keep_master = false;
    assert_eq!(
        link.check_claim(&view, NOW + 1).unwrap_err().reason,
        "cosig"
    );

    // No opt-in exists yet: a page that asks for one opens no offer.
    let opted_in = open(&master, &events, &computer.string(NOW + 300), true);
    assert_eq!(opted_in.err().unwrap().reason, "MasterNotAllowed");
}

#[test]
fn a_store_cannot_swap_the_key_or_skip_the_code() {
    let (master, events) = phone();
    let (computer, other) = (Computer::new(6), Computer::new(7));
    let (link, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let (view, _) = computer.claim(&requests, &events, false);
    // Another key with its own valid co-signature over this very offer.
    let scid = &requests.signed_offer.offer.scid;
    let swapped = ad4m_identity_core::link::make_claim(
        scid,
        link.offer_id(),
        [1; 32],
        &other.key,
        other.enc.multikey(),
        false,
        None,
    )
    .unwrap();
    let swapped = claim_view(&swapped, NOW + 1);
    assert_eq!(
        link.check_claim(&swapped, NOW + 1).unwrap_err().reason,
        "bound"
    );
    // The host path, which asks for no code, takes no scanned browser's offer.
    for refused in [
        holder::check_claim(&requests.signed_offer, &view).err(),
        holder::sign_add(&master, &events, &requests.signed_offer, &view).err(),
    ] {
        assert_eq!(refused.unwrap().reason, "NotAHostOffer");
    }
}

/// The page that adds browsers takes an app's string for none, and a browser claims no offer that
/// would give it a key without the mark.
#[test]
fn an_unmarked_key_has_no_way_through_this_link() {
    let (master, events) = phone();
    let computer = Computer::new(11);
    let mut string = DeviceString::parse(&computer.string(NOW + 300)).unwrap();
    assert_eq!(string.kind, ShownBy::Browser);
    string.kind = ShownBy::Device;
    let refused = open(&master, &events, &string.encode(), false)
        .err()
        .unwrap();
    assert_eq!(refused.reason, "NotABrowser");

    let (_, requests) = open(&master, &events, &computer.string(NOW + 300), false).unwrap();
    let chain = fold_json(&events).unwrap();
    let address = device::pre_address(&computer.key.key(), &computer.r).unwrap();
    let body: Value = serde_json::from_str(&requests.inbox_body).unwrap();
    let sealed = body["sealed"].as_str().unwrap();
    let mut payload = device::open_message(&computer.enc, &address, &computer.r, sealed).unwrap();
    let me = computer.key.key();
    assert!(device::check_message(&payload, &me, &chain, NOW).is_ok());
    // The same ticket for an unmarked key, signed anew by the master.
    let signer = SigningKey::from_bytes(&master.secret);
    let InboxBody::OfferTicket(ticket) = &mut payload.body else {
        panic!("a ticket");
    };
    ticket.signed_offer.offer.kind = OfferKind::Device;
    ticket.signed_offer = sign_offer(
        ticket.signed_offer.offer.clone(),
        ticket.signed_offer.by.clone(),
        &signer,
    )
    .unwrap();
    let payload = sign_payload(
        me.clone(),
        payload.body.clone(),
        NOW,
        payload.by.clone(),
        &signer,
    );
    let refused = device::check_message(&payload.unwrap(), &me, &chain, NOW).unwrap_err();
    assert_eq!(refused.reason, "NotABrowserOffer");
}

/// An attacker reads the real QR code and shows the phone its own. It needs the real computer to
/// show the code the phone expects, so it searches among offers of its own identity. The search
/// needs the computer's `reveal`, which is out only once the computer has claimed one offer, and
/// a claim on another offer opens another step.
#[test]
fn a_swapped_qr_code_gives_no_code_to_search_for() {
    let (master, events) = phone();
    let (attackers_master, attackers_log) = phone();
    let computer = Computer::new(10);
    let string = computer.string(NOW + 300);
    let one = open(&attackers_master, &attackers_log, &string, false).unwrap();
    let two = open(&attackers_master, &attackers_log, &string, false).unwrap();
    let (first, shown) = computer.claim(&one.1, &attackers_log, false);
    let (second, _) = computer.claim(&two.1, &attackers_log, false);
    let key = computer.key.key();
    // With the first step the attacker computes the code of the offer it was for...
    let guess = |offer: &BrowserLink, reveal: &ClaimView| {
        let scid = fold_json(&attackers_log).unwrap().id().clone();
        let reveal = reveal.reveal.as_deref().unwrap();
        device::match_code(&scid, offer.offer_id(), &key, &computer.r, reveal)
    };
    assert_eq!(guess(&one.0, &first), shown);
    // ... and not the one the computer shows for any other offer.
    assert_ne!(guess(&two.0, &first), guess(&two.0, &second));

    // The other side: the attacker's own string fixed its steps before the phone drew the offer,
    // so its claim cannot carry a value it searched for, nor none.
    let attacker = Computer::new(11);
    let (link, requests) = open(&master, &events, &attacker.string(NOW + 300), false).unwrap();
    let (view, _) = attacker.claim(&requests, &events, false);
    for reveal in [None, first.reveal.clone()] {
        let searched = ClaimView {
            reveal,
            ..view.clone()
        };
        let refused = link.check_claim(&searched, NOW + 1).unwrap_err();
        assert_eq!(refused.reason, "reveal");
    }
    link.check_claim(&view, NOW + 1).unwrap();
}

#[test]
fn the_code_is_not_known_before_the_scan() {
    let (master, events) = phone();
    let computer = Computer::new(8);
    let string = computer.string(NOW + 300);
    let codes: std::collections::BTreeSet<String> = (0..10)
        .map(|_| {
            let (_, requests) = open(&master, &events, &string, false).unwrap();
            computer.claim(&requests, &events, false).1
        })
        .collect();
    assert_eq!(codes.len(), 10, "each scan draws its own offer id");
}

#[test]
fn only_the_current_master_opens_and_approves() {
    let (master, events) = phone();
    let (stranger, _) = phone();
    let computer = Computer::new(9);
    let string = computer.string(NOW + 300);
    assert_eq!(
        open(&stranger, &events, &string, false)
            .err()
            .unwrap()
            .reason,
        "NotMaster"
    );
    let (mut link, requests) = open(&master, &events, &string, false).unwrap();
    let (view, code) = computer.claim(&requests, &events, false);
    let refused = link.approve(&stranger, &events, &view, &code, NOW + 1);
    assert_eq!(refused.unwrap_err().reason, "NotMaster");
    // A device string read at another store, and a link with the string outside the fragment.
    let elsewhere = BrowserLink::open(
        &master,
        &events,
        &string,
        "https://other.example",
        STORE,
        false,
        NOW,
        &mut OsRng,
    );
    assert_eq!(elsewhere.err().unwrap().reason, "OtherStore");
    let in_path = format!("https://coasys.id/{string}#{string}");
    assert!(open(&master, &events, &in_path, false).is_err());
}

#[test]
fn before_it_joins_a_browser_opens_no_master_key_message() {
    use ad4m_identity_core::inbox::{seal, sign_payload, InboxAddress, InboxBody};
    use ad4m_identity_core::link::SignedBy;
    let (master, events) = phone();
    let chain = fold_json(&events).unwrap();
    let computer = Computer::new(10);
    let signer = SigningKey::from_bytes(&master.secret);
    let body = InboxBody::Master {
        did: chain.state().did.clone(),
        index: 0,
        secret: bs58::encode(&master.secret[..]).into_string().into(),
    };
    let by = SignedBy {
        key_id: "m0".into(),
        kel_seq: 0,
        kel_hash: chain.head().hash,
    };
    let payload = sign_payload(computer.key.key(), body, NOW, by, &signer).unwrap();
    let address = device::pre_address(&computer.key.key(), &computer.r).unwrap();
    let sealed = seal(
        &computer.enc.multikey(),
        &InboxAddress::Pre(address.clone()),
        Some(&computer.r),
        &payload,
        &mut OsRng,
    )
    .unwrap();
    let refused = device::open_message(&computer.enc, &address, &computer.r, &sealed);
    assert_eq!(refused.unwrap_err().reason, "NotATicket");
}
