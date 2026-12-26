//! The relationship credential (VRC): both signatures, the bound nonce, the fixed order and the
//! key states the check reads from the two logs.
#![cfg(feature = "build")]

mod common;

use ad4m_identity_core::inbox::{
    check_vrc_payload, open, seal, sign_payload, InboxAddress, InboxBody, InboxError, VrcMessage,
};
use ad4m_identity_core::link::SignedBy as LogPosition;
use ad4m_identity_core::lookup::{ChainLookup, LogLookup};
use ad4m_identity_core::vrc::{
    accept, check_proposal, check_vrc, propose, sign_terms, vrc_signing_bytes, End, Vrc, VrcError,
    VrcTerms,
};
use ad4m_identity_core::KeyLife;
use common::*;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

const ISSUED: u64 = 2_000_000;
const NOW: u64 = 2_000_100;
/// 16 bytes of 7, base58btc.
fn nonce(byte: u8) -> String {
    bs58::encode([byte; 16]).into_string()
}

/// Two logs of different people, the one with the lower DID first. Both list `d1` and `d2`; the
/// second also lists `d3` or the first does not (the id of a key is not its secret: `d<n>` signs
/// with `dev(n)`).
fn pair() -> (Log, Log) {
    let x = Log::incept(vec![
        sealable_device(1, KeyLife::Standing),
        sealable_device(2, KeyLife::Standing),
    ]);
    let y = Log::incept(vec![
        sealable_device(1, KeyLife::Standing),
        sealable_device(2, KeyLife::Standing),
        sealable_device(3, KeyLife::Standing),
    ]);
    if x.chain.state().did < y.chain.state().did {
        (x, y)
    } else {
        (y, x)
    }
}

fn did(l: &Log) -> String {
    l.chain.state().did.clone()
}

fn head(l: &Log) -> String {
    l.chain.head().hash
}

/// Terms of `a` with its key `ka` and `b` with its key `kb`, at the logs' heads.
fn terms(a: &Log, ka: &str, b: &Log, kb: &str) -> VrcTerms {
    VrcTerms {
        a: did(a),
        b: did(b),
        context: "met at the meetup".into(),
        issued_ms: ISSUED,
        nonce: nonce(7),
        key_a: ka.into(),
        key_b: kb.into(),
        kel_a: head(a),
        kel_b: head(b),
    }
}

fn secret(key_id: &str) -> ed25519_dalek::SigningKey {
    dev(key_id[1..].parse().unwrap())
}

/// A VRC both ends signed.
fn signed(t: &VrcTerms) -> Vrc {
    let sa = sign_terms(t, &secret(&t.key_a)).unwrap();
    let sb = sign_terms(t, &secret(&t.key_b)).unwrap();
    Vrc::from_parts(t, sa, sb).unwrap()
}

fn check(v: &Vrc, a: &Log, b: &Log) -> Result<(), VrcError> {
    check_vrc(v, &ChainLookup::new().with(&a.chain).with(&b.chain), NOW)
}

#[test]
fn both_signatures_make_a_credential() {
    let (a, b) = pair();
    let v = signed(&terms(&a, "d1", &b, "d1"));
    assert_eq!(check(&v, &a, &b), Ok(()));
    assert_eq!(v.id, v.terms().id().unwrap());
    let bytes = String::from_utf8(vrc_signing_bytes(&v).unwrap()).unwrap();
    assert!(bytes.contains("\"domain\":\"coasys:vrc\""), "{bytes}");
}

#[test]
fn a_signature_of_one_end_alone_is_no_credential() {
    let (a, b) = pair();
    let t = terms(&a, "d1", &b, "d1");
    // End b's slot holds a signature of end a: the same bytes, the wrong key.
    let sa = sign_terms(&t, &secret("d1")).unwrap();
    let wrong = sign_terms(&t, &secret("d2")).unwrap();
    let v = Vrc::from_parts(&t, sa.clone(), wrong).unwrap();
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::BadSignature { end: End::B })
    );
    // End b's slot holds no signature at all.
    let v = Vrc::from_parts(&t, sa, String::new()).unwrap();
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::BadSignature { end: End::B })
    );
}

#[test]
fn one_end_swapped_is_refused() {
    let (a, b) = pair();
    let t = terms(&a, "d1", &b, "d1");
    let v = signed(&t);
    // The key of end b signs with another person's key (a third log's device).
    let third = Log::incept(vec![
        device(1, KeyLife::Standing),
        device(2, KeyLife::Standing),
        device(3, KeyLife::Standing),
        device(4, KeyLife::Standing),
    ]);
    let mut swapped = v.clone();
    swapped.b = did(&third);
    swapped.id = swapped.terms().id().unwrap();
    // Ordered or not, the signatures do not cover these terms.
    let lookup = ChainLookup::new()
        .with(&a.chain)
        .with(&b.chain)
        .with(&third.chain);
    let err = check_vrc(&swapped, &lookup, NOW).unwrap_err();
    assert!(
        matches!(
            err,
            VrcError::Order | VrcError::BadSignature { .. } | VrcError::UnknownAnchor { .. }
        ),
        "{err:?}"
    );
    // The signature of end a, kept with another partner in the terms, is refused by name.
    let mut t2 = t.clone();
    t2.context = "another context".into();
    let mut other = v.clone();
    other.context = t2.context.clone();
    other.id = other.terms().id().unwrap();
    assert_eq!(
        check(&other, &a, &b),
        Err(VrcError::BadSignature { end: End::A })
    );
}

#[test]
fn the_nonce_is_bound() {
    let (a, b) = pair();
    let v = signed(&terms(&a, "d1", &b, "d1"));
    let mut other = v.clone();
    other.nonce = nonce(8);
    assert_eq!(check(&other, &a, &b), Err(VrcError::IdMismatch));
    other.id = other.terms().id().unwrap();
    assert_eq!(
        check(&other, &a, &b),
        Err(VrcError::BadSignature { end: End::A })
    );
    // A nonce of the wrong length is no nonce.
    let mut short = v.clone();
    short.nonce = "1111".into();
    assert!(matches!(check(&short, &a, &b), Err(VrcError::Malformed(_))));
}

#[test]
fn the_order_of_the_dids_is_fixed() {
    let (a, b) = pair();
    let t = terms(&a, "d1", &b, "d1");
    let flipped = VrcTerms {
        a: t.b.clone(),
        b: t.a.clone(),
        key_a: t.key_b.clone(),
        key_b: t.key_a.clone(),
        kel_a: t.kel_b.clone(),
        kel_b: t.kel_a.clone(),
        ..t
    };
    let v = signed(&flipped);
    assert_eq!(check(&v, &a, &b), Err(VrcError::Order));
    // The same person on both ends is no relationship either.
    let same = VrcTerms {
        b: flipped.b.clone(),
        a: flipped.b.clone(),
        ..flipped
    };
    assert_eq!(check(&signed(&same), &a, &b), Err(VrcError::Order));
}

#[test]
fn a_key_revoked_before_the_credential_was_issued_is_refused() {
    let (a, mut b) = pair();
    // The terms name d2 of b at the head before the revoke.
    let t = terms(&a, "d1", &b, "d2");
    let v = signed(&t);
    b.revoke_since(&["d2"], ISSUED - 1_000);
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::KeyRevokedSince {
            end: End::B,
            since: Some(ISSUED - 1_000)
        })
    );
}

#[test]
fn a_key_revoked_after_the_credential_was_issued_still_counts() {
    let (a, mut b) = pair();
    let v = signed(&terms(&a, "d1", &b, "d2"));
    b.revoke_since(&["d2"], ISSUED + 1_000);
    assert_eq!(check(&v, &a, &b), Ok(()));
}

#[test]
fn a_revoke_past_the_trusted_seq_is_not_seen() {
    let (a, mut b) = pair();
    let v = signed(&terms(&a, "d1", &b, "d2"));
    let trusted = b.seq();
    b.revoke_since(&["d2"], ISSUED - 1_000);
    // The lookup trusts the log of b only up to the seq before the revoke.
    let lookup = ChainLookup::new()
        .with(&a.chain)
        .with_trusted(&b.chain, trusted);
    assert_eq!(check_vrc(&v, &lookup, NOW), Ok(()));
    // Trusted to the head, the same credential is refused.
    let lookup = ChainLookup::new()
        .with(&a.chain)
        .with_trusted(&b.chain, b.seq());
    assert!(matches!(
        check_vrc(&v, &lookup, NOW),
        Err(VrcError::KeyRevokedSince { end: End::B, .. })
    ));
}

#[test]
fn a_revoke_without_a_time_is_refused() {
    let (a, mut b) = pair();
    let v = signed(&terms(&a, "d1", &b, "d2"));
    b.revoke(&["d2"]);
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::KeyRevokedSince {
            end: End::B,
            since: None
        })
    );
}

#[test]
fn a_signature_anchored_after_the_revoke_is_refused() {
    let (a, mut b) = pair();
    b.revoke_since(&["d2"], ISSUED + 1_000);
    // The head the signer names already holds the revoke: it cannot have been a standing key.
    let v = signed(&terms(&a, "d1", &b, "d2"));
    assert_eq!(check(&v, &a, &b), Err(VrcError::KeyRevoked { end: End::B }));
}

#[test]
fn a_key_unlinked_at_the_anchor_is_refused() {
    let (mut a, b) = pair();
    a.unlink("d2");
    let v = signed(&terms(&a, "d2", &b, "d1"));
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::KeyUnlinked { end: End::A })
    );
}

#[test]
fn a_key_unlinked_after_the_anchor_still_counts() {
    let (mut a, b) = pair();
    // Both signers name the heads their logs hold now; the keys end later, by an `unlink` and by
    // a `rotate` that drops a key. The credential was made while they stood.
    let v = signed(&terms(&a, "d1", &b, "d1"));
    let w = signed(&terms(&a, "d2", &b, "d2"));
    a.unlink("d2");
    assert_eq!(check(&v, &a, &b), Ok(()));
    assert_eq!(check(&w, &a, &b), Ok(()));
    a.rotate(&["d1"], false);
    assert_eq!(check(&v, &a, &b), Ok(()));
    // A credential anchored at the new head is refused for the ended key.
    let late = signed(&terms(&a, "d1", &b, "d1"));
    assert_eq!(
        check(&late, &a, &b),
        Err(VrcError::KeyUnlinked { end: End::A })
    );
}

#[test]
fn a_key_that_does_not_speak_for_the_person_is_refused() {
    let (mut a, b) = pair();
    let bot = a.add(KeyLife::Bot);
    let v = signed(&terms(&a, &bot, &b, "d1"));
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::KeyUnlisted { end: End::A })
    );
    // A key id the log does not hold.
    let v = signed(&{
        let mut t = terms(&a, "d1", &b, "d1");
        t.key_b = "d9".into();
        t
    });
    assert_eq!(
        check(&v, &a, &b),
        Err(VrcError::KeyUnlisted { end: End::B })
    );
}

#[test]
fn a_key_added_after_the_anchor_is_unlisted_there() {
    let (a, mut b) = pair();
    let old_head = head(&b);
    let added = b.add(KeyLife::Standing);
    let mut t = terms(&a, "d1", &b, &added);
    t.kel_b = old_head;
    assert_eq!(
        check(&signed(&t), &a, &b),
        Err(VrcError::KeyUnlisted { end: End::B })
    );
}

#[test]
fn a_missing_log_is_a_named_error_not_a_pass() {
    let (a, b) = pair();
    let v = signed(&terms(&a, "d1", &b, "d1"));
    let only_a = ChainLookup::new().with(&a.chain);
    assert_eq!(
        check_vrc(&v, &only_a, NOW),
        Err(VrcError::LogUnavailable { end: End::B })
    );
    let only_b = ChainLookup::new().with(&b.chain);
    assert_eq!(
        check_vrc(&v, &only_b, NOW),
        Err(VrcError::LogUnavailable { end: End::A })
    );
    assert_eq!(
        only_a.key_listed(&did(&b), "d1", None),
        Err(ad4m_identity_core::lookup::LookupError::NoLog(did(&b)))
    );
}

#[test]
fn an_anchor_outside_the_log_is_refused() {
    let (a, b) = pair();
    let mut t = terms(&a, "d1", &b, "d1");
    t.kel_a = head(&b);
    assert_eq!(
        check(&signed(&t), &a, &b),
        Err(VrcError::UnknownAnchor { end: End::A })
    );
}

#[test]
fn a_credential_from_the_future_is_refused() {
    let (a, b) = pair();
    let mut t = terms(&a, "d1", &b, "d1");
    t.issued_ms = NOW + 10 * 60 * 1000;
    assert_eq!(check(&signed(&t), &a, &b), Err(VrcError::FromTheFuture));
}

#[test]
fn a_proposal_and_its_acceptance_make_one_credential() {
    let (a, b) = pair();
    let t = terms(&a, "d1", &b, "d2");
    let p = propose(t.clone(), End::B, &secret("d2")).unwrap();
    let lookup = ChainLookup::new().with(&a.chain).with(&b.chain);
    assert_eq!(check_proposal(&p, &lookup, NOW), Ok(()));
    let v = accept(&p, sign_terms(&t, &secret("d1")).unwrap()).unwrap();
    assert_eq!(check_vrc(&v, &lookup, NOW), Ok(()));
    // The proposer's end is the one the proposal names: a proposal signed by the wrong key fails.
    let bad = propose(t.clone(), End::B, &secret("d1")).unwrap();
    assert_eq!(
        check_proposal(&bad, &lookup, NOW),
        Err(VrcError::BadSignature { end: End::B })
    );
    // The same signature put on the other end does not verify.
    let mut moved = p.clone();
    moved.end = End::A;
    assert_eq!(
        check_proposal(&moved, &lookup, NOW),
        Err(VrcError::BadSignature { end: End::A })
    );
}

/// B's proposal to A as a sealed relationship message from B's `d2` to A's `d1`, and A's address.
fn sealed_proposal(a: &Log, b: &Log, sent_at: u64) -> (String, InboxAddress, VrcTerms) {
    let t = terms(a, "d1", b, "d2");
    let p = propose(t.clone(), End::B, &secret("d2")).unwrap();
    let by = LogPosition {
        key_id: "d2".into(),
        kel_seq: b.seq(),
        kel_hash: head(b),
    };
    let payload = sign_payload(
        mk(&dev(1)),
        InboxBody::VrcProposal(Box::new(p)),
        sent_at,
        by,
        &secret("d2"),
    )
    .unwrap();
    let address = joined(a, 1);
    let sealed = seal(
        &enc_x25519(&secret_of_enc(1)),
        &address,
        None,
        &payload,
        &mut TestRng::new("vrc seal"),
    )
    .unwrap();
    (sealed, address, t)
}

fn enc_x25519(s: &ad4m_identity_core::X25519Secret) -> String {
    ad4m_identity_core::x25519_multikey_of(s)
}

fn secret_of_enc(n: u32) -> ad4m_identity_core::X25519Secret {
    enc_secret(n)
}

#[test]
fn a_sealed_proposal_opens_checks_and_is_accepted() {
    let (a, b) = pair();
    let (sealed, address, t) = sealed_proposal(&a, &b, 2_000);
    let lookup = ChainLookup::new().with(&a.chain).with(&b.chain);
    let payload = open(&enc_secret(1), &address, None, &sealed).unwrap();
    let message = check_vrc_payload(&payload, &mk(&dev(1)), &did(&a), &lookup, 2_100).unwrap();
    let VrcMessage::Proposal(p) = message else {
        panic!("a proposal")
    };
    assert_eq!(p.terms, t);
    // The sealed text opens at the address it was sealed for and nowhere else.
    assert_eq!(
        open(&enc_secret(1), &joined(&a, 2), None, &sealed),
        Err(InboxError::Open)
    );
    // The answer: A signs, joins, seals the accept to B's d2.
    let v = accept(&p, sign_terms(&t, &secret("d1")).unwrap()).unwrap();
    let by = LogPosition {
        key_id: "d1".into(),
        kel_seq: a.seq(),
        kel_hash: head(&a),
    };
    let reply = sign_payload(
        mk(&dev(2)),
        InboxBody::VrcAccept {
            vrc: Box::new(v.clone()),
        },
        2_050,
        by,
        &secret("d1"),
    )
    .unwrap();
    let back = check_vrc_payload(&reply, &mk(&dev(2)), &did(&b), &lookup, 2_100).unwrap();
    assert_eq!(back, VrcMessage::Accept(Box::new(v)));
}

#[test]
fn a_relationship_message_is_refused_when_it_does_not_hold() {
    let (a, b) = pair();
    let (sealed, address, _) = sealed_proposal(&a, &b, 2_000);
    let lookup = ChainLookup::new().with(&a.chain).with(&b.chain);
    let payload = open(&enc_secret(1), &address, None, &sealed).unwrap();
    let me = mk(&dev(1));
    // Another device.
    assert_eq!(
        check_vrc_payload(&payload, &mk(&dev(2)), &did(&a), &lookup, 2_100),
        Err(InboxError::Recipient)
    );
    // The wrong identity as the recipient.
    assert_eq!(
        check_vrc_payload(&payload, &me, &did(&b), &lookup, 2_100),
        Err(InboxError::Recipient)
    );
    // Older than its life.
    assert_eq!(
        check_vrc_payload(&payload, &me, &did(&a), &lookup, 2_000 + 3_601),
        Err(InboxError::Expired)
    );
    // The sender's signature does not cover another body.
    let mut changed = payload.clone();
    changed.sent_at += 1;
    assert_eq!(
        check_vrc_payload(&changed, &me, &did(&a), &lookup, 2_100),
        Err(InboxError::Signature)
    );
    // The sender's log is missing.
    let only_a = ChainLookup::new().with(&a.chain);
    assert!(matches!(
        check_vrc_payload(&payload, &me, &did(&a), &only_a, 2_100),
        Err(InboxError::Malformed(_))
    ));
    // A relationship body is not a master-signed message.
    assert!(matches!(
        ad4m_identity_core::inbox::check_payload(&payload, &me, &a.chain, 2_100),
        Err(InboxError::Malformed(_))
    ));
}
