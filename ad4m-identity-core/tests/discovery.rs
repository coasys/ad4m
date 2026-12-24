//! Discovery messages: the sender's device key signs, the receiver checks the sender's log, and
//! an introduction opens only with the asker's fresh key.
#![cfg(feature = "build")]

mod common;

use ad4m_identity_core::discovery::{
    check_discovery_payload, open_intro, seal_intro, via_hint, DiscoveryAnswer, DiscoveryAsk,
    DiscoveryMessage, DiscoveryRoute, IntroOffer, DISCOVERY_TTL_S, MAX_HOPS, MAX_OFFERS,
};
use ad4m_identity_core::inbox::{
    check_payload, open, seal, sign_payload, InboxBody, InboxError, InboxPayload,
};
use ad4m_identity_core::link::SignedBy as LogPosition;
use ad4m_identity_core::lookup::ChainLookup;
use ad4m_identity_core::{x25519_multikey_of, KeyLife, X25519Secret};
use common::*;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

const NOW: u64 = 2_000;

fn nonce(byte: u8) -> String {
    bs58::encode([byte; 16]).into_string()
}

/// A log of its own: `extra` more device keys than `d1` and `d2` make each log's DID differ.
fn log(extra: u32) -> Log {
    let mut devices = vec![
        sealable_device(1, KeyLife::Standing),
        sealable_device(2, KeyLife::Standing),
    ];
    for n in 0..extra {
        devices.push(sealable_device(3 + n, KeyLife::Standing));
    }
    Log::incept(devices)
}

fn did(l: &Log) -> String {
    l.chain.state().did.clone()
}

fn secret(key_id: &str) -> ed25519_dalek::SigningKey {
    dev(key_id[1..].parse().unwrap())
}

/// The asker's fresh key.
fn reply_key() -> X25519Secret {
    X25519Secret::from([9u8; 32])
}

fn ask(hops: u8) -> DiscoveryAsk {
    DiscoveryAsk {
        context: "neighbours".into(),
        hops_left: hops,
        nonce: nonce(3),
        reply_to: x25519_multikey_of(&reply_key()),
        ret: None,
    }
}

/// `body` signed by `from`'s key `d1` for the device key `d1` of another log.
fn payload(from: &Log, _to: &Log, body: InboxBody, sent_at: u64) -> InboxPayload {
    sign_payload(
        mk(&dev(1)),
        body,
        sent_at,
        LogPosition {
            key_id: "d1".into(),
            kel_seq: from.seq(),
            kel_hash: from.chain.head().hash,
        },
        &secret("d1"),
    )
    .unwrap()
}

fn ask_body(from: &Log, a: DiscoveryAsk) -> InboxBody {
    InboxBody::DiscoveryAsk {
        from: did(from),
        ask: a,
    }
}

#[test]
fn an_ask_from_a_standing_key_passes_the_check() {
    let (a, b) = (log(0), log(1));
    let lookup = ChainLookup::new().with(&a.chain);
    let p = payload(&a, &b, ask_body(&a, ask(1)), NOW);
    let got = check_discovery_payload(&p, &mk(&dev(1)), &did(&b), &lookup, NOW + 10).unwrap();
    assert_eq!(
        got,
        DiscoveryMessage::Ask {
            from: did(&a),
            ask: ask(1)
        }
    );
}

#[test]
fn a_sealed_ask_opens_at_its_address_only_and_is_no_master_message() {
    let (a, b) = (log(0), log(1));
    let p = payload(&a, &b, ask_body(&a, ask(1)), NOW);
    let address = joined(&b, 1);
    let sealed = seal(
        &enc_x25519(&enc_secret(1)),
        &address,
        None,
        &p,
        &mut TestRng::new("discovery seal"),
    )
    .unwrap();
    assert_eq!(open(&enc_secret(1), &address, None, &sealed).unwrap(), p);
    assert_eq!(
        open(&enc_secret(1), &joined(&b, 2), None, &sealed),
        Err(InboxError::Open)
    );
    // The master-key check never takes it.
    assert!(matches!(
        check_payload(&p, &mk(&dev(1)), &a.chain, NOW),
        Err(InboxError::Malformed(_))
    ));
}

fn enc_x25519(s: &X25519Secret) -> String {
    x25519_multikey_of(s)
}

#[test]
fn a_message_that_does_not_hold_is_refused() {
    let (a, b) = (log(0), log(1));
    let lookup = ChainLookup::new().with(&a.chain);
    let me = mk(&dev(1));
    let p = payload(&a, &b, ask_body(&a, ask(1)), NOW);
    // Another device.
    assert_eq!(
        check_discovery_payload(&p, &mk(&dev(2)), &did(&b), &lookup, NOW),
        Err(InboxError::Recipient)
    );
    // Too old.
    assert_eq!(
        check_discovery_payload(&p, &me, &did(&b), &lookup, NOW + DISCOVERY_TTL_S + 1),
        Err(InboxError::Expired)
    );
    // The sender's log is not held.
    let none = ChainLookup::new();
    assert_eq!(
        check_discovery_payload(&p, &me, &did(&b), &none, NOW),
        Err(InboxError::Signer)
    );
    // The sender names another identity than the key's.
    let c = log(2);
    let lie = payload(&a, &b, ask_body(&c, ask(1)), NOW);
    let both = ChainLookup::new().with(&a.chain).with(&c.chain);
    assert!(check_discovery_payload(&lie, &me, &did(&b), &both, NOW).is_err());
    // A changed body breaks the signature.
    let mut changed = p.clone();
    if let InboxBody::DiscoveryAsk { ask, .. } = &mut changed.body {
        ask.context = "family".into();
    }
    assert_eq!(
        check_discovery_payload(&changed, &me, &did(&b), &lookup, NOW),
        Err(InboxError::Signature)
    );
    // A relationship message is no discovery message.
    let other = InboxBody::DiscoveryRoute {
        from: did(&a),
        route: DiscoveryRoute {
            upstream: did(&a),
            context: "x".into(),
            nonce: nonce(1),
            ret: None,
        },
    };
    // A route names its own device as sender: B is not A.
    let p = payload(&a, &b, other, NOW);
    assert_eq!(
        check_discovery_payload(&p, &me, &did(&b), &lookup, NOW),
        Err(InboxError::Recipient)
    );
}

#[test]
fn the_shape_rules_hold() {
    let a = log(0);
    let bad = [
        DiscoveryAsk {
            context: String::new(),
            ..ask(1)
        },
        DiscoveryAsk {
            context: "x".repeat(129),
            ..ask(1)
        },
        DiscoveryAsk {
            hops_left: MAX_HOPS + 1,
            ..ask(1)
        },
        DiscoveryAsk {
            nonce: "short".into(),
            ..ask(1)
        },
        DiscoveryAsk {
            reply_to: mk(&dev(1)),
            ..ask(1)
        },
        DiscoveryAsk {
            ret: Some(String::new()),
            ..ask(1)
        },
    ];
    for b in bad {
        assert!(b.check_shape().is_err(), "{b:?}");
    }
    assert!(ask(MAX_HOPS).check_shape().is_ok());
    let offer = IntroOffer {
        via_hint: via_hint(&nonce(3), &did(&a)),
        sealed: "abc".into(),
    };
    let too_many = DiscoveryAnswer {
        nonce: nonce(3),
        offers: vec![offer.clone(); MAX_OFFERS + 1],
        ret: None,
    };
    assert!(too_many.check_shape().is_err());
    let ok = DiscoveryAnswer {
        offers: vec![offer; MAX_OFFERS],
        ..too_many
    };
    assert!(ok.check_shape().is_ok());
}

#[test]
fn an_introduction_opens_only_with_the_askers_key_and_nonce() {
    let to = x25519_multikey_of(&reply_key());
    let sealed = seal_intro(&to, &nonce(3), b"who", &mut TestRng::new("intro")).unwrap();
    assert_eq!(
        open_intro(&reply_key(), &nonce(3), &sealed)
            .unwrap()
            .as_slice(),
        b"who"
    );
    // Another key, another ask.
    assert_eq!(
        open_intro(&X25519Secret::from([8u8; 32]), &nonce(3), &sealed),
        Err(InboxError::Open)
    );
    assert_eq!(
        open_intro(&reply_key(), &nonce(4), &sealed),
        Err(InboxError::Open)
    );
}

#[test]
fn a_hint_differs_by_ask_and_by_hop_and_shows_neither() {
    let (a, b) = (log(0), log(1));
    let h = via_hint(&nonce(3), &did(&a));
    assert_eq!(h, via_hint(&nonce(3), &did(&a)));
    assert_ne!(h, via_hint(&nonce(4), &did(&a)));
    assert_ne!(h, via_hint(&nonce(3), &did(&b)));
    assert!(!h.contains(&did(&a)));
}
