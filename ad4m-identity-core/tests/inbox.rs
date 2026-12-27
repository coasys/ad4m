//! The device inbox: addresses, HPKE seals, payloads and the device's checks
//! (`inbox::check_payload`), and the pre-join read.
#![cfg(feature = "build")]

mod common;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

use ad4m_identity_core::inbox::*;
use ad4m_identity_core::link::{offer_commit, LinkError, Offer, OfferKind, SignedBy, OFFER_TTL_S};
use ad4m_identity_core::signing_bytes;
use ad4m_identity_core::x25519_multikey_of;
use common::*;

fn sealed_to_d1(log: &Log, payload: &InboxPayload) -> String {
    seal(
        &x25519_multikey_of(&enc_secret(1)),
        &joined(log, 1),
        None,
        payload,
        &mut TestRng::new("test"),
    )
    .unwrap()
}

#[test]
fn a_sealed_message_opens_with_the_device_key_at_its_address() {
    let log = devices_log();
    let payload = master_payload(&log, 1, 0);
    let sealed = sealed_to_d1(&log, &payload);
    assert_eq!(
        open(&enc_secret(1), &joined(&log, 1), None, &sealed),
        Ok(payload)
    );
}

#[test]
fn another_key_or_another_address_does_not_open_it() {
    let log = devices_log();
    let sealed = sealed_to_d1(&log, &master_payload(&log, 1, 0));
    assert_eq!(
        open(&enc_secret(2), &joined(&log, 1), None, &sealed),
        Err(InboxError::Open)
    );
    assert_eq!(
        open(&enc_secret(1), &joined(&log, 2), None, &sealed),
        Err(InboxError::Open)
    );
    let pre = InboxAddress::Pre(pre_address(&mk(&dev(1)), &device_r()).unwrap());
    assert_eq!(
        open(&enc_secret(1), &pre, None, &sealed),
        Err(InboxError::Open)
    );
}

#[test]
fn a_tampered_message_does_not_open() {
    let log = devices_log();
    let sealed = sealed_to_d1(&log, &master_payload(&log, 1, 0));
    for i in [0, sealed.len() / 2, sealed.len() - 2] {
        let mut bytes = sealed.clone().into_bytes();
        bytes[i] = if bytes[i] == b'A' { b'B' } else { b'A' };
        let tampered = String::from_utf8(bytes).unwrap();
        assert_eq!(
            open(&enc_secret(1), &joined(&log, 1), None, &tampered),
            Err(InboxError::Open),
            "byte {i}"
        );
    }
    assert_eq!(
        open(
            &enc_secret(1),
            &joined(&log, 1),
            None,
            &"A".repeat(MAX_SEALED_BYTES + 1)
        ),
        Err(InboxError::Open)
    );
}

#[test]
fn the_current_master_is_kept() {
    let log = devices_log();
    let p = master_payload(&log, 1, 0);
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Ok(Accept::KeepMaster { index: 0 })
    );
}

#[test]
fn a_payload_for_another_device_is_refused() {
    let log = devices_log();
    let p = master_payload(&log, 1, 0);
    assert_eq!(
        check_payload(&p, &mk(&dev(2)), &log.chain, LINK_NOW),
        Err(InboxError::Recipient)
    );
}

#[test]
fn a_payload_signed_by_a_device_key_is_refused() {
    let log = devices_log();
    let body = master_payload(&log, 1, 0).body;
    let by = SignedBy {
        key_id: "d2".into(),
        ..signed_by(&log)
    };
    let p = sign_payload(mk(&dev(1)), body, LINK_NOW, by, &dev(2)).unwrap();
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Signer)
    );
}

#[test]
fn a_payload_at_a_position_the_log_does_not_hold_is_refused() {
    let log = devices_log();
    let body = master_payload(&log, 1, 0).body;
    let by = SignedBy {
        kel_hash: log.chain.hash_at(0).unwrap().clone(),
        ..signed_by(&log)
    };
    let p = sign_payload(mk(&dev(1)), body, LINK_NOW, by, &master(0)).unwrap();
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Signer)
    );
}

/// A log copy that does not reach the signed position cannot judge it: not even whether the
/// signing key is a master of the identity.
#[test]
fn a_payload_signed_past_the_log_head_is_behind() {
    let log = devices_log();
    let body = master_payload(&log, 1, 0).body;
    let past = log.chain.head().seq + 1;
    for key_id in [signed_by(&log).key_id, "m9".to_string()] {
        let by = SignedBy {
            key_id,
            kel_seq: past,
            ..signed_by(&log)
        };
        let p = sign_payload(mk(&dev(1)), body.clone(), LINK_NOW, by, &master(0)).unwrap();
        assert_eq!(
            check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
            Err(InboxError::Behind(past))
        );
    }
}

#[test]
fn a_changed_body_or_a_foreign_signature_is_refused() {
    let log = devices_log();
    let mut p = master_payload(&log, 1, 0);
    p.sent_at += 1;
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Signature)
    );
    let body = master_payload(&log, 1, 0).body;
    let p = sign_payload(mk(&dev(1)), body, LINK_NOW, signed_by(&log), &master(1)).unwrap();
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Signature)
    );
}

#[test]
fn a_master_secret_for_another_index_is_refused() {
    let log = devices_log();
    let body = InboxBody::Master {
        did: log.chain.state().did.clone(),
        index: 0,
        secret: bs58::encode(master(1).to_bytes()).into_string().into(),
    };
    let p = sign_payload(mk(&dev(1)), body, LINK_NOW, signed_by(&log), &master(0)).unwrap();
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Master(0))
    );
    let body = InboxBody::Master {
        did: log.chain.state().did.clone(),
        index: 5,
        secret: bs58::encode(master(5).to_bytes()).into_string().into(),
    };
    let p = sign_payload(mk(&dev(1)), body, LINK_NOW, signed_by(&log), &master(0)).unwrap();
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Master(5))
    );
}

#[test]
fn a_master_of_another_identity_is_refused() {
    let log = devices_log();
    let body = InboxBody::Master {
        did: "did:scid:coasys:1:QmOther".into(),
        index: 0,
        secret: bs58::encode(master(0).to_bytes()).into_string().into(),
    };
    let p = sign_payload(mk(&dev(1)), body, LINK_NOW, signed_by(&log), &master(0)).unwrap();
    assert_eq!(
        check_payload(&p, &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Master(0))
    );
}

/// A message older than the life its kind has at the store is refused: a store that keeps
/// or replays one cannot have a device act on it later.
#[test]
fn a_payload_older_than_its_ttl_is_refused() {
    let log = devices_log();
    let master_message = master_payload(&log, 1, 0);
    let ticket_message = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), link_secret());
    assert_eq!(master_message.body.ttl_s(), MASTER_TTL_S);
    assert_eq!(ticket_message.body.ttl_s(), JOINED_TTL_S);
    for (message, me) in [(master_message, mk(&dev(1))), (ticket_message, mk(&dev(4)))] {
        let last = message.sent_at + message.body.ttl_s();
        assert_ne!(
            check_payload(&message, &me, &log.chain, last),
            Err(InboxError::Expired)
        );
        assert_eq!(
            check_payload(&message, &me, &log.chain, last + 1),
            Err(InboxError::Expired)
        );
    }
}

#[test]
fn debug_output_never_shows_a_master_secret() {
    let log = devices_log();
    let p = master_payload(&log, 1, 0);
    let InboxBody::Master { secret, .. } = &p.body else {
        panic!("a master payload");
    };
    assert!(!format!("{p:?}").contains(secret.as_str()));
    assert!(!format!("{secret:?}").contains(secret.as_str()));
    // On the wire it is the plain base58btc text, as before.
    let wire = serde_json::to_value(&p.body).unwrap();
    assert_eq!(wire["secret"], secret.as_str());
    assert_eq!(serde_json::from_value::<InboxBody>(wire).unwrap(), p.body);
}

#[test]
fn a_rotated_out_master_is_stale() {
    let mut log = devices_log();
    let old = master_payload(&log, 1, 0);
    log.rotate(&[], false);
    // Signed by m0 at a position it held: valid, but master 0 no longer counts.
    assert_eq!(
        check_payload(&old, &mk(&dev(1)), &log.chain, LINK_NOW),
        Ok(Accept::Stale)
    );
    let current = master_payload(&log, 1, 1);
    assert_eq!(
        check_payload(&current, &mk(&dev(1)), &log.chain, LINK_NOW),
        Ok(Accept::KeepMaster { index: 1 })
    );
}

fn bound_offer(log: &Log, bound: Option<String>) -> Offer {
    Offer {
        device_key: bound,
        ..link_offer(log, OfferKind::Device)
    }
}

fn ticket(log: &Log, offer: Offer, s: [u8; 32]) -> InboxPayload {
    let signed = signed_offer(log, offer);
    let body = InboxBody::OfferTicket(Box::new(OfferTicket {
        store: "https://store.ad4m.dev".into(),
        scid: log.chain.state().scid.clone(),
        offer_id: signed.offer.offer_id.clone(),
        s: bs58::encode(s).into_string(),
        signed_offer: signed,
    }));
    sign_payload(mk(&dev(4)), body, LINK_NOW, signed_by(log), &master(0)).unwrap()
}

#[test]
fn a_ticket_for_a_bound_offer_is_claimed() {
    let log = devices_log();
    let p = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), link_secret());
    let InboxBody::OfferTicket(t) = &p.body else {
        unreachable!()
    };
    assert_eq!(
        check_payload(&p, &mk(&dev(4)), &log.chain, LINK_NOW),
        Ok(Accept::ClaimOffer(t.clone()))
    );
    assert_eq!(t.offer_string().offer_id, link_offer_id());
}

#[test]
fn a_ticket_bound_to_another_key_or_unbound_is_refused() {
    let log = devices_log();
    for bound in [None, Some(mk(&dev(5)))] {
        let p = ticket(&log, bound_offer(&log, bound), link_secret());
        assert_eq!(
            check_payload(&p, &mk(&dev(4)), &log.chain, LINK_NOW),
            Err(InboxError::Ticket(LinkError::Bound))
        );
    }
}

#[test]
fn a_ticket_with_the_wrong_secret_or_an_expired_offer_is_refused() {
    let log = devices_log();
    let p = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), [9; 32]);
    assert_eq!(
        check_payload(&p, &mk(&dev(4)), &log.chain, LINK_NOW),
        Err(InboxError::Ticket(LinkError::Secret))
    );
    let p = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), link_secret());
    assert_eq!(
        check_payload(&p, &mk(&dev(4)), &log.chain, LINK_NOW + OFFER_TTL_S),
        Err(InboxError::Ticket(LinkError::Expired))
    );
}

#[test]
fn a_ticket_whose_offer_is_another_offer_is_refused() {
    let log = devices_log();
    let mut p = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), link_secret());
    let InboxBody::OfferTicket(t) = &mut p.body else {
        unreachable!()
    };
    t.offer_id = bs58::encode([1u8; 16]).into_string();
    let p = sign_payload(p.to, p.body, p.sent_at, p.by, &master(0)).unwrap();
    assert!(matches!(
        check_payload(&p, &mk(&dev(4)), &log.chain, LINK_NOW),
        Err(InboxError::Ticket(LinkError::Malformed(_)))
    ));
    assert_eq!(
        offer_commit(&link_secret()),
        link_offer(&log, OfferKind::Device).commit
    );
}

#[test]
fn a_payload_with_an_unknown_field_or_type_does_not_parse() {
    let log = devices_log();
    let mut value = serde_json::to_value(master_payload(&log, 1, 0)).unwrap();
    value["extra"] = 1.into();
    assert!(serde_json::from_value::<InboxPayload>(value).is_err());
    let mut value = serde_json::to_value(master_payload(&log, 1, 0)).unwrap();
    value["body"]["type"] = "unknown".into();
    assert!(serde_json::from_value::<InboxPayload>(value).is_err());
    let mut value = serde_json::to_value(master_payload(&log, 1, 0)).unwrap();
    value["body"]["extra"] = 1.into();
    assert!(serde_json::from_value::<InboxPayload>(value).is_err());
    let p = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), link_secret());
    let mut value = serde_json::to_value(&p).unwrap();
    value["body"]["extra"] = 1.into();
    assert!(serde_json::from_value::<InboxPayload>(value).is_err());
    let value = serde_json::to_value(master_payload(&log, 1, 0)).unwrap();
    assert_eq!(value["body"]["type"], "master");
    let p = ticket(&log, bound_offer(&log, Some(mk(&dev(4)))), link_secret());
    let value = serde_json::to_value(&p).unwrap();
    assert_eq!(value["body"]["type"], "offer-ticket");
    assert_eq!(serde_json::from_value::<InboxPayload>(value).unwrap(), p);
}

#[test]
fn the_pre_address_needs_a_signing_key_and_a_16_byte_r() {
    let a = pre_address(&mk(&dev(4)), &device_r()).unwrap();
    assert_eq!(a, pre_address(&mk(&dev(4)), &device_r()).unwrap());
    assert_ne!(a, pre_address(&mk(&dev(5)), &device_r()).unwrap());
    assert!(pre_address(&enc("d4"), &device_r()).is_err());
    assert!(pre_address(&mk(&dev(4)), &bs58::encode([1u8; 15]).into_string()).is_err());
    assert_eq!(
        InboxAddress::Pre(a.clone()).text(),
        format!("{PRE_PREFIX}{a}")
    );
}

#[test]
fn a_pre_join_read_verifies_only_for_its_address_and_signature() {
    let auth = sign_pre_auth(
        &device_r(),
        &store_did(),
        "GET",
        "/v1/inbox/pre/x",
        "n",
        LINK_NOW,
        &dev(4),
    )
    .unwrap();
    assert_eq!(verify_pre_auth(&auth), Ok(()));
    let mut elsewhere = auth.clone();
    elsewhere.store = format!("did:key:{}", mk(&sk("another store")));
    assert_eq!(verify_pre_auth(&elsewhere), Err(InboxError::Signature));
    let mut moved = auth.clone();
    moved.address = pre_address(&mk(&dev(5)), &device_r()).unwrap();
    // The address is signed, so a read cannot be moved to another address.
    assert_eq!(verify_pre_auth(&moved), Err(InboxError::Signature));
    let mut other = auth.clone();
    other.method = "DELETE".into();
    assert_eq!(verify_pre_auth(&other), Err(InboxError::Signature));
    // The same fields signed under the payload's domain are no pre-join read.
    let mut fields = serde_json::to_value(&auth).unwrap();
    fields.as_object_mut().unwrap().remove("sig");
    let bytes = signing_bytes(INBOX_DOMAIN, &fields).unwrap();
    let mut crossed = auth.clone();
    crossed.sig = ad4m_hash_chain::encode_proof_value(
        &ed25519_dalek::Signer::sign(&dev(4), &bytes).to_bytes(),
    );
    assert_eq!(verify_pre_auth(&crossed), Err(InboxError::Signature));
}

#[test]
fn the_store_takes_only_base64url_up_to_8_kib() {
    let log = devices_log();
    let sealed = sealed_to_d1(&log, &master_payload(&log, 1, 0));
    assert_eq!(check_sealed(&sealed), Ok(()));
    assert!(check_sealed("not base64url!").is_err());
    assert!(check_sealed("").is_err());
    assert!(check_sealed(&"A".repeat(MAX_SEALED_BYTES + 1)).is_err());
}

/// A seal is an encapsulated key (32 bytes), a ciphertext and a tag (16 bytes): the store keeps
/// no text that cannot hold all three.
#[test]
fn the_store_refuses_a_text_too_short_to_be_a_seal() {
    // 64 characters decode to 48 bytes, the framing alone; 66 to 49; 65 to nothing.
    for short in ["AAAA".to_string(), "A".repeat(64), "A".repeat(65)] {
        assert!(check_sealed(&short).is_err(), "{}", short.len());
    }
    assert_eq!(check_sealed(&"A".repeat(66)), Ok(()));
}

#[test]
fn debug_prints_neither_an_offer_secret_nor_a_master_secret() {
    let log = devices_log();
    let offer = link_offer(&log, OfferKind::Device);
    let s = bs58::encode(link_secret()).into_string();
    let ticket = OfferTicket {
        store: "https://store.example".into(),
        scid: offer.scid.clone(),
        offer_id: offer.offer_id.clone(),
        s: s.clone(),
        signed_offer: signed_offer(&log, offer),
    };
    let body = InboxBody::OfferTicket(Box::new(ticket.clone()));
    let payload = InboxPayload {
        body: body.clone(),
        ..master_payload(&log, 1, 0)
    };
    for printed in [
        format!("{ticket:?}"),
        format!("{body:?}"),
        format!("{payload:?}"),
        format!("{:?}", Accept::ClaimOffer(Box::new(ticket.clone()))),
    ] {
        assert!(printed.contains("https://store.example"), "{printed}");
        assert!(!printed.contains(&s), "{printed}");
    }
    // The wire form keeps it.
    assert_eq!(serde_json::to_value(&ticket).unwrap()["s"], s);
}

/// The bytes a master signs for a `Master` body hold the secret, so the type wipes them.
#[test]
fn payload_signing_bytes_are_wiped_when_dropped() {
    let log = devices_log();
    let p = master_payload(&log, 1, 0);
    let bytes: zeroize::Zeroizing<Vec<u8>> =
        payload_signing_bytes(&p.to, &p.body, p.sent_at, &p.by).unwrap();
    let InboxBody::Master { secret, .. } = &p.body else {
        panic!("a master payload");
    };
    let secret = secret.as_str().as_bytes();
    assert!(bytes.windows(secret.len()).any(|w| w == secret));
}

// 1632-N1: the device string's `r` is the secret the QR code carries. It enters the seal of
// a pre-join message, so a sender that has only what the store has (the address, `sign`)
// cannot make a message that opens, and it never goes to the store in a read.

fn pre_of_d1() -> InboxAddress {
    InboxAddress::Pre(pre_address(&mk(&dev(1)), &device_r()).unwrap())
}

#[test]
fn a_ticket_sealed_without_r_does_not_open() {
    let log = devices_log();
    let payload = master_payload(&log, 1, 0);
    let to = x25519_multikey_of(&enc_secret(1));
    // Sealed with the device string's r: it opens with r and not without it.
    let with_r = seal(
        &to,
        &pre_of_d1(),
        Some(&device_r()),
        &payload,
        &mut TestRng::new("r"),
    )
    .unwrap();
    assert_eq!(
        open(&enc_secret(1), &pre_of_d1(), Some(&device_r()), &with_r),
        Ok(payload.clone())
    );
    let other_r = bs58::encode([7u8; 16]).into_string();
    assert_eq!(
        open(&enc_secret(1), &pre_of_d1(), Some(&other_r), &with_r),
        Err(InboxError::Open)
    );
    assert_eq!(
        open(&enc_secret(1), &pre_of_d1(), None, &with_r),
        Err(InboxError::Open)
    );
    // A sender without r cannot seal for a pre address at all, and a seal made with
    // another r does not open with the device's.
    assert!(seal(&to, &pre_of_d1(), None, &payload, &mut TestRng::new("r")).is_err());
    let guessed = seal(
        &to,
        &pre_of_d1(),
        Some(&other_r),
        &payload,
        &mut TestRng::new("r"),
    )
    .unwrap();
    assert_eq!(
        open(&enc_secret(1), &pre_of_d1(), Some(&device_r()), &guessed),
        Err(InboxError::Open)
    );
}

#[test]
fn a_pre_join_read_does_not_carry_r() {
    let auth = sign_pre_auth(
        &device_r(),
        &store_did(),
        "GET",
        "/v1/inbox/pre/x",
        "n",
        LINK_NOW,
        &dev(4),
    )
    .unwrap();
    let value = serde_json::to_value(&auth).unwrap();
    assert!(value.get("r").is_none(), "{value}");
    assert!(!value.to_string().contains(&device_r()));
    assert_eq!(
        auth.address,
        pre_address(&mk(&dev(4)), &device_r()).unwrap()
    );
    // A header that still carries r is not a pre-join read.
    let mut old = value.clone();
    old["r"] = serde_json::json!(device_r());
    assert!(serde_json::from_value::<PreInboxAuth>(old).is_err());
}

// ----- the store's pending notice -----

/// A notice for `d1`, signed by the store key `sk("store")` at the head of `log`.
fn notice_to_d1(log: &Log) -> InboxPayload {
    let mut by = signed_by(log);
    by.key_id = mk(&sk("store"));
    let body = InboxBody::PendingNotice {
        scid: log.chain.id().clone(),
        id: "QmPendingEvent".into(),
        kind: "guard".into(),
        state: "pending".into(),
        due_at_ms: 1_000,
    };
    sign_payload(mk(&dev(1)), body, LINK_NOW, by, &sk("store")).unwrap()
}

fn store_keys() -> Vec<String> {
    vec![mk(&sk("store"))]
}

#[test]
fn a_pending_notice_opens_and_passes_the_notice_check_against_a_trusted_store_key() {
    let log = devices_log();
    let notice = notice_to_d1(&log);
    let sealed = sealed_to_d1(&log, &notice);
    let opened = open(&enc_secret(1), &joined(&log, 1), None, &sealed).unwrap();
    assert_eq!(opened, notice);
    assert_eq!(
        check_notice(&opened, &mk(&dev(1)), &store_keys(), LINK_NOW),
        Ok(())
    );
}

#[test]
fn a_pending_notice_is_refused_without_a_trusted_store_key_or_with_a_bad_signature() {
    let log = devices_log();
    let notice = notice_to_d1(&log);
    let me = mk(&dev(1));
    // No trusted store key: refused.
    assert_eq!(
        check_notice(&notice, &me, &[], LINK_NOW),
        Err(InboxError::Signer)
    );
    // Another store's key: refused.
    assert_eq!(
        check_notice(&notice, &me, &[mk(&sk("other store"))], LINK_NOW),
        Err(InboxError::Signer)
    );
    // A notice nobody signed, or one changed after signing: refused.
    let unsigned = InboxPayload {
        sig: String::new(),
        ..notice.clone()
    };
    assert_eq!(
        check_notice(&unsigned, &me, &store_keys(), LINK_NOW),
        Err(InboxError::Signature)
    );
    let mut changed = notice.clone();
    if let InboxBody::PendingNotice { state, .. } = &mut changed.body {
        *state = "cancelled".into();
    }
    assert_eq!(
        check_notice(&changed, &me, &store_keys(), LINK_NOW),
        Err(InboxError::Signature)
    );
    // A master key's signature is not a store's.
    let mut by_master = notice.clone();
    by_master.by.key_id = mk(&master(0));
    assert_eq!(
        check_notice(&by_master, &me, &store_keys(), LINK_NOW),
        Err(InboxError::Signer)
    );
}

#[test]
fn a_pending_notice_for_another_device_or_past_its_ttl_is_refused() {
    let log = devices_log();
    let notice = notice_to_d1(&log);
    assert_eq!(
        check_notice(&notice, &mk(&dev(2)), &store_keys(), LINK_NOW),
        Err(InboxError::Recipient)
    );
    assert_eq!(
        check_notice(
            &notice,
            &mk(&dev(1)),
            &store_keys(),
            notice.sent_at + JOINED_TTL_S + 1
        ),
        Err(InboxError::Expired)
    );
}

#[test]
fn the_notice_check_takes_only_a_notice_and_the_payload_check_never_takes_one() {
    let log = devices_log();
    let master = master_payload(&log, 1, 0);
    assert!(matches!(
        check_notice(&master, &mk(&dev(1)), &store_keys(), LINK_NOW),
        Err(InboxError::Malformed(_))
    ));
    assert_eq!(
        check_payload(&notice_to_d1(&log), &mk(&dev(1)), &log.chain, LINK_NOW),
        Err(InboxError::Notice)
    );
}
