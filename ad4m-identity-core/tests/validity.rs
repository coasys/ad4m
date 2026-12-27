//! Key validity over seqs (section 6 of the format spec).
#![cfg(feature = "build")]

mod common;

use ad4m_identity_core::{ChainError, FoldError, KeyLife};
use common::*;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

#[test]
fn nothing_applies_after_an_ending_rotate() {
    let mut log = Log::new();
    log.add(KeyLife::Bot); // d2, seq 1
    log.rotate(&[], true); // seq 2: m1, end
    let state = log.chain.state();
    assert!(state.ended);
    assert_eq!(state.next, None);
    assert!(state.current_master().is_none());
    for key in ["m0", "m1", "d1", "d2"] {
        assert!(!state.key_valid_at(key, 2), "{key} at the end");
        assert!(!state.key_valid_at(key, 3), "{key} after the end");
    }
    assert!(state.key_valid_at("d1", 1));
    assert!(state.key_valid_at("m0", 1));
    // Every op after the end is refused, whoever signs.
    let head = log.chain.head();
    let ops = [
        ad4m_identity_core::Op::Revoke {
            revoke: vec!["d1".into()],
            since: None,
        },
        ad4m_identity_core::Op::Add {
            add: vec![device(3, KeyLife::Standing)],
            offer: "o".into(),
            co_sig: "c".into(),
        },
        ad4m_identity_core::Op::Rotate {
            master: mk(&master(2)),
            salt: salt(2),
            next: Some(next(3)),
            unlink: vec![],
            recovery: None,
        },
    ];
    for op in ops {
        let mut event = ad4m_identity_core::Event {
            format: ad4m_identity_core::FORMAT.into(),
            scid: log.chain.id().clone(),
            seq: head.seq + 1,
            prev: Some(head.hash.clone()),
            op,
            proof: vec![],
        };
        sign(&mut event, "m1", &master(1));
        assert_eq!(
            log.try_push(&event),
            Err(ChainError::Policy(FoldError::Ended))
        );
    }
}

#[test]
fn revoked_key_valid_before_and_invalid_from_its_revocation() {
    let mut log = Log::new();
    log.add(KeyLife::Standing); // d2 at 1
    log.add(KeyLife::Standing); // d3 at 2
    log.revoke(&["d2", "d3"]); // at 3
    let state = log.chain.state();
    assert!(!state.key_valid_at("d2", 0));
    assert!(state.key_valid_at("d2", 1));
    assert!(state.key_valid_at("d2", 2));
    assert!(!state.key_valid_at("d2", 3));
    assert!(!state.key_valid_at(&mk(&dev(3)), 3));
    assert!(state.key_valid_at(&mk(&dev(3)), 2));
    assert!(!state.key_valid_at("d9", 1));
    assert_eq!(
        state.key_id_of(&mk(&dev(2))).map(String::as_str),
        Some("d2")
    );
    assert_eq!(state.encryption_keys_at(3).len(), 1);
    assert_eq!(state.encryption_keys_at(2).len(), 3);
}

#[test]
fn encryption_keys_leave_out_bots() {
    // A bot has no inbox (the document's `keyAgreement` rule): sealing to the person through
    // `encryption_keys_at` must never seal to a bot, though the bot's record carries `enc`.
    let mut log = Log::new();
    let bot_id = log.add(KeyLife::Bot); // d2 at 1
    let state = log.chain.state();
    assert!(state.key_valid_at(&bot_id, 1));
    assert!(state.record(&bot_id).unwrap().enc.is_some());
    let ids: Vec<&str> = state
        .encryption_keys_at(1)
        .into_iter()
        .map(|(id, _)| id.as_str())
        .collect();
    assert_eq!(ids, ["d1"]);
}

#[test]
fn content_signers_resolve_device_keys_only() {
    // A master never signs for the person (spec section 9): `device_key_id_of` answers no
    // master, current or rotated out, while `key_id_of` still finds every key of the log.
    let mut log = Log::new();
    let bot_id = log.add(KeyLife::Bot); // d2 at 1
    log.rotate(&[], false); // m1 at 2
    let state = log.chain.state();
    for (n, id) in [(0, "m0"), (1, "m1")] {
        let key = mk(&master(n));
        assert_eq!(state.device_key_id_of(&key), None, "{id}");
        assert_eq!(state.key_id_of(&key).map(String::as_str), Some(id));
    }
    assert_eq!(state.current_master().unwrap().sign, mk(&master(1)));
    assert_eq!(
        state.device_key_id_of(&mk(&dev(1))).map(String::as_str),
        Some("d1")
    );
    assert_eq!(state.device_key_id_of(&mk(&dev(2))), Some(&bot_id));
    assert_eq!(state.device_key_id_of(&mk(&dev(9))), None);
}

#[test]
fn a_bot_key_is_valid_like_any_device_key_until_revoked() {
    let mut log = Log::new();
    let id = log.add(KeyLife::Bot); // seq 1
    let state = log.chain.state();
    assert!(state.is_bot(&id) && state.is_bot(&mk(&dev(2))));
    assert!(!state.is_bot("d1") && !state.is_bot("d9"));
    assert!(state.key_valid_at(&id, 1));

    log.revoke(&[&id]); // seq 2: retires the bot
    let state = log.chain.state();
    assert!(state.key_valid_at(&id, 1));
    assert!(!state.key_valid_at(&id, 2));
    assert!(state.is_bot(&id), "a retired bot key stays a bot key");
}

#[test]
fn a_master_ends_at_its_rotation_and_has_no_enc_key() {
    let mut log = Log::new();
    log.rotate(&[], false);
    let state = log.chain.state();
    assert!(state.key_valid_at("m1", 1));
    assert!(!state.key_valid_at("m0", 1));
    assert!(state.record("m1").unwrap().enc.is_none());
}
