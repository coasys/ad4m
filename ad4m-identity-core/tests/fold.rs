//! `fold` refuses each crafted case (the rules of section 5 of the format spec), and the typed
//! and JSON paths agree. Wrong `seq` and `prev` are the module's `ChainError`; the rest are
//! `ChainError::Policy(FoldError)`.
#![cfg(feature = "build")]

mod common;

use ad4m_identity_core::{
    error_code, fold, fold_json, import, import_json, ChainError, DeviceKey, Event, FoldError,
    FormatError, ImportOutcome, KelPolicy, KeyLife, EVENT_MAX_BYTES,
};
use common::*;
use serde_json::json;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

fn refuse(name: &str) -> ChainError<FoldError> {
    let case = refusal_cases()
        .into_iter()
        .find(|c| c.name == name)
        .unwrap_or_else(|| panic!("no case {name}"));
    let err = fold_json(&case.events)
        .err()
        .unwrap_or_else(|| panic!("{name} folds"));
    assert_eq!(pinned(&error_code(&err)), case.error, "{name}");
    err
}

fn format_of(err: ChainError<FoldError>) -> FormatError {
    match err {
        ChainError::Policy(FoldError::Format(f)) => f,
        other => panic!("not a format error: {other:?}"),
    }
}

fn policy_of(err: ChainError<FoldError>) -> FoldError {
    match err {
        ChainError::Policy(f) => f,
        other => panic!("not a policy error: {other:?}"),
    }
}

#[test]
fn unknown_op() {
    assert_eq!(
        format_of(refuse("unknown op")),
        FormatError::UnknownOp("merge".into())
    );
}

#[test]
fn unknown_field() {
    assert_eq!(
        format_of(refuse("unknown field")),
        FormatError::UnknownField("name".into())
    );
}

#[test]
fn unknown_device_key_field() {
    assert_eq!(
        format_of(refuse("unknown device-key field")),
        FormatError::UnknownField("model".into())
    );
}

#[test]
fn float() {
    assert!(matches!(format_of(refuse("float")), FormatError::Float(_)));
}

#[test]
fn big_integer() {
    assert!(matches!(
        format_of(refuse("big integer")),
        FormatError::BigInteger(_)
    ));
}

#[test]
fn group_kind() {
    assert_eq!(
        format_of(refuse("group")),
        FormatError::UnsupportedKind("group".into())
    );
}

#[test]
fn other_format() {
    assert_eq!(
        format_of(refuse("other format")),
        FormatError::Version {
            format: "coasys/2".into(),
            seq: Some(0)
        }
    );
}

fn version_of(value: serde_json::Value) -> FormatError {
    match Event::from_json(&value) {
        Err(FoldError::Format(f)) => f,
        other => panic!("not a format error: {other:?}"),
    }
}

#[test]
fn later_format_is_named_with_its_seq_before_any_format_1_rule() {
    // Not canonical under format 1 (a float, an unknown op, an unknown member): still `Version`.
    for extra in [json!({}), json!({"op": "vote", "x": 1.5, "y": 1})] {
        let mut value = json!({"format": "coasys/3", "seq": 7});
        for (k, v) in extra.as_object().unwrap() {
            value[k] = v.clone();
        }
        let err = version_of(value);
        assert_eq!(
            err,
            FormatError::Version {
                format: "coasys/3".into(),
                seq: Some(7)
            }
        );
        assert_eq!(err.later_format(), Some((7, "coasys/3".to_string())));
        assert_eq!(err.name(), "Version");
    }
}

#[test]
fn only_coasys_n_above_1_at_seq_above_0_is_a_later_format() {
    let at = |format: &str, seq: serde_json::Value| {
        version_of(json!({"format": format, "seq": seq})).later_format()
    };
    assert_eq!(at("coasys/12", json!(3)), Some((3, "coasys/12".into())));
    assert_eq!(at("coasys/3", json!(0)), None);
    for bad in [
        "coasys/0",
        "coasys/02",
        "coasys/",
        "coasys/x",
        "coasys/-2",
        "other/2",
        "",
    ] {
        assert_eq!(at(bad, json!(4)), None, "{bad:?}");
    }
    assert_eq!(at("coasys/3", json!("4")), None);
    assert_eq!(at("coasys/3", json!(-1)), None);
    assert_eq!(
        version_of(json!({"format": "coasys/3"})).later_format(),
        None
    );
}

#[test]
fn empty_proof_array() {
    assert!(matches!(
        format_of(refuse("empty proof array")),
        FormatError::NotCanonical(_)
    ));
}

#[test]
fn event_too_large() {
    assert!(matches!(
        format_of(refuse("event too large")),
        FormatError::TooLarge(n) if n > EVENT_MAX_BYTES
    ));
}

#[test]
fn event_size_limit_is_inclusive() {
    // The limit counts the canonical text, proofs included: an event of exactly
    // EVENT_MAX_BYTES parses, one byte more does not.
    let mut add = Log::new().add_event(KeyLife::Standing);
    let with_offer = |add: &mut Event, len: usize| {
        if let ad4m_identity_core::Op::Add { offer, .. } = &mut add.op {
            *offer = "x".repeat(len);
        }
    };
    with_offer(&mut add, 0);
    let rest = add.to_canonical_json().unwrap().len();
    with_offer(&mut add, EVENT_MAX_BYTES - rest);
    assert_eq!(add.to_canonical_json().unwrap().len(), EVENT_MAX_BYTES);
    assert_eq!(Event::from_json(&json(&add)), Ok(add.clone()));
    with_offer(&mut add, EVENT_MAX_BYTES - rest + 1);
    assert_eq!(
        Event::from_json(&json(&add)),
        Err(FoldError::Format(FormatError::TooLarge(
            EVENT_MAX_BYTES + 1
        )))
    );
}

#[test]
fn a_bot_key_carries_no_scope() {
    assert_eq!(
        format_of(refuse("a bot key carries no scope")),
        FormatError::UnknownField("expires".into())
    );
}

#[test]
fn wrong_prev_is_the_modules() {
    assert!(matches!(refuse("wrong prev"), ChainError::Prev { .. }));
}

#[test]
fn wrong_seq_is_the_modules() {
    assert_eq!(refuse("wrong seq"), ChainError::Seq { want: 1, got: 2 });
}

#[test]
fn other_scid_is_wrong_chain() {
    assert!(matches!(
        refuse("other scid"),
        ChainError::WrongChain { .. }
    ));
}

#[test]
fn scid_not_derived() {
    assert!(matches!(
        format_of(refuse("scid not derived")),
        FormatError::Scid { .. }
    ));
}

#[test]
fn first_event_not_an_incept() {
    assert_eq!(
        format_of(refuse("first event not an incept")),
        FormatError::NotIncept
    );
}

#[test]
fn incept_after_genesis() {
    assert_eq!(
        format_of(refuse("incept after #0")),
        FormatError::InceptAfterGenesis
    );
}

#[test]
fn out_of_order_key_id() {
    assert_eq!(
        policy_of(refuse("out-of-order key id")),
        FoldError::KeyIdOrder {
            want: "d1".into(),
            got: "d2".into()
        }
    );
    // In an add too: the next id after d1 is d2.
    let log = Log::new();
    let mut event =
        ad4m_identity_core::build::add_unsigned(&log.chain, device(3, KeyLife::Standing), "o", "c")
            .unwrap();
    sign(&mut event, "m0", &master(0));
    assert_eq!(
        log.try_push(&event),
        Err(ChainError::Policy(FoldError::KeyIdOrder {
            want: "d2".into(),
            got: "d3".into()
        }))
    );
}

#[test]
fn duplicate_key() {
    assert_eq!(
        policy_of(refuse("duplicate key")),
        FoldError::DuplicateKey(mk(&master(0)))
    );
    // A revoked key cannot come back either.
    let mut log = Log::new();
    log.revoke(&["d1"]);
    let mut event = ad4m_identity_core::build::add_unsigned(
        &log.chain,
        DeviceKey {
            id: "d2".into(),
            ..device(1, KeyLife::Standing)
        },
        "o",
        "c",
    )
    .unwrap();
    sign(&mut event, "m0", &master(0));
    assert_eq!(
        log.try_push(&event),
        Err(ChainError::Policy(FoldError::DuplicateKey(mk(&dev(1)))))
    );
}

#[test]
fn bot_in_incept() {
    assert_eq!(policy_of(refuse("bot in incept")), FoldError::BotInIncept);
}

#[test]
fn add_with_two_keys() {
    assert_eq!(policy_of(refuse("add with two keys")), FoldError::AddNotOne);
}

#[test]
fn unsupported_key_types() {
    assert_eq!(
        policy_of(refuse("X25519 key as a signing key")),
        FoldError::UnsupportedKeyType
    );
    assert_eq!(
        policy_of(refuse("P-256 passkey key")),
        FoldError::UnsupportedKeyType
    );
}

#[test]
fn an_unsigned_incept_with_an_overlong_enc_key_is_refused_before_decoding() {
    let mut d1 = device(1, KeyLife::Standing);
    d1.enc = format!("z{}", huge_base58());
    let event =
        ad4m_identity_core::build::incept_unsigned(&mk(&master(0)), next(1), vec![d1]).unwrap();
    // As JSON, the 1 MiB key is above the event size limit (P7) and refused before any rule.
    let events = [json(&event)];
    let err = quickly(|| fold_json(&events).unwrap_err());
    assert!(matches!(
        format_of(err),
        FormatError::TooLarge(n) if n > EVENT_MAX_BYTES
    ));
    // A typed event skips the parser: the key-type rule refuses it before decoding the key.
    let err = quickly(|| fold(std::slice::from_ref(&event)).unwrap_err());
    assert_eq!(policy_of(err), FoldError::UnsupportedKeyType);
}

#[test]
fn incept_without_the_devices_proof() {
    assert_eq!(
        policy_of(refuse("incept without the device's proof")),
        FoldError::MissingProof("d1".into())
    );
}

#[test]
fn add_signed_by_a_device_key() {
    assert_eq!(
        policy_of(refuse("add signed by a device key")),
        FoldError::MissingProof("m0".into())
    );
}

#[test]
fn forged_master_proof() {
    assert_eq!(
        policy_of(refuse("add with a forged master proof")),
        FoldError::BadProof("m0".into())
    );
}

#[test]
fn proof_in_another_domain() {
    assert_eq!(
        policy_of(refuse("proof in another domain")),
        FoldError::BadProof("m0".into())
    );
}

#[test]
fn extra_proof_by_a_device_key() {
    assert_eq!(
        policy_of(refuse("an extra proof by a device key")),
        FoldError::BadProof("d1".into())
    );
}

#[test]
fn revoke_of_an_unknown_key() {
    assert_eq!(
        policy_of(refuse("revoke of an unknown key")),
        FoldError::UnknownKey("d9".into())
    );
}

#[test]
fn revoke_twice() {
    assert_eq!(
        policy_of(refuse("revoke twice")),
        FoldError::RevokedKey("d1".into())
    );
}

#[test]
fn unlink_of_a_master_key() {
    assert_eq!(
        policy_of(refuse("unlink of a master key")),
        FoldError::UnknownKey("m0".into())
    );
}

#[test]
fn unlink_twice() {
    assert_eq!(
        policy_of(refuse("unlink twice")),
        FoldError::UnlinkedKey("d1".into())
    );
}

#[test]
fn rotate_unlinking_a_key_already_unlinked() {
    assert_eq!(
        policy_of(refuse("rotate unlinking a key already unlinked")),
        FoldError::UnlinkedKey("d1".into())
    );
}

#[test]
fn rotate_unlinking_a_revoked_key() {
    assert_eq!(
        policy_of(refuse("rotate unlinking a revoked key")),
        FoldError::RevokedKey("d1".into())
    );
}

#[test]
fn unlink_signed_by_another_device() {
    assert_eq!(
        policy_of(refuse("unlink signed by another device")),
        FoldError::MissingProof("m0".into())
    );
}

#[test]
fn rotate_with_a_wrong_salt() {
    assert_eq!(
        policy_of(refuse("rotate with a wrong salt")),
        FoldError::NextMismatch
    );
}

#[test]
fn rotate_with_a_malformed_salt() {
    assert!(matches!(
        format_of(refuse("rotate with a salt that is not 16 bytes of base58btc")),
        FormatError::BadSalt(s) if s.is_empty()
    ));
}

#[test]
fn incept_next_not_a_multihash() {
    assert_eq!(
        format_of(refuse("incept whose next is not a multihash")),
        FormatError::BadHash("not-a-multihash".into())
    );
}

#[test]
fn rotate_next_not_a_multihash() {
    assert_eq!(
        format_of(refuse("rotate whose next is not a multihash")),
        FormatError::BadHash("not-a-multihash".into())
    );
}

#[test]
fn revoke_of_no_key() {
    assert_eq!(
        format_of(refuse("revoke of no key")),
        FormatError::EmptyRevoke
    );
}

#[test]
fn a_duplicate_member_name_is_refused_at_the_text() {
    // The last `next` is the signed incept's: a `Value` keeps only it, so the check must read
    // the text. Both text entry points refuse it.
    let case = text_refusal_cases()
        .into_iter()
        .find(|c| c.name == "duplicate member name")
        .unwrap();
    assert_eq!(fold_texts(&case.events), Some(case.error));
    let text = &case.events[0];
    assert_eq!(
        Event::from_json_text(text),
        Err(FoldError::Format(FormatError::DuplicateMember(
            "next".into()
        )))
    );
    let serde = serde_json::from_str::<Event>(text).unwrap_err();
    assert!(serde.to_string().contains("\"next\" twice"), "{serde}");
    // In a list, or in an object nested in the event, too.
    assert!(serde_json::from_str::<Vec<Event>>(&format!("[{text}]")).is_err());
    let nested = Log::new().events[0].to_canonical_json().unwrap().replacen(
        "\"id\":\"d1\"",
        "\"id\":\"d1\",\"id\":\"d1\"",
        1,
    );
    assert_eq!(
        Event::from_json_text(&nested),
        Err(FoldError::Format(FormatError::DuplicateMember("id".into())))
    );
    // The same text with one `next` parses to the event that folds.
    let once = Log::new().events[0].to_canonical_json().unwrap();
    assert_eq!(
        Event::from_json_text(&once),
        Ok(Log::new().events[0].clone())
    );
    assert!(matches!(
        Event::from_json_text("{\"seq\":"),
        Err(FoldError::Format(FormatError::NotJson(_)))
    ));
}

#[test]
fn event_after_the_end() {
    assert_eq!(policy_of(refuse("event after the end")), FoldError::Ended);
}

#[test]
fn every_case_has_a_test_above() {
    // Keeps the list and the tests in step: each case is refused by name in this file.
    let source = include_str!("fold.rs");
    for case in refusal_cases() {
        assert!(
            source.contains(&format!("refuse(\"{}\")", case.name)),
            "no test for {}",
            case.name
        );
    }
}

#[test]
fn empty_log() {
    assert_eq!(fold(&[]).unwrap_err(), ChainError::Empty);
}

#[test]
fn serde_parsing_is_strict() {
    let log = Log::new();
    let mut value = json(&log.events[0]);
    value["extra"] = json!(1);
    assert!(serde_json::from_value::<Event>(value).is_err());
    let text = serde_json::to_string(&log.events[0]).unwrap();
    let back: Event = serde_json::from_str(&text).unwrap();
    assert_eq!(back, log.events[0]);
    // A rotate leaves out an empty unlink, and refuses an explicit one.
    let mut log = Log::new();
    log.rotate(&[], false);
    let mut rotate = json(&log.events[1]);
    assert!(rotate.get("unlink").is_none());
    rotate["unlink"] = json!([]);
    assert!(matches!(
        Event::from_json(&rotate),
        Err(FoldError::Format(FormatError::NotCanonical(_)))
    ));
}

#[test]
fn device_key_round_trips_its_two_flat_forms() {
    let forms = [
        (
            KeyLife::Standing,
            json!({"id": "d1", "sign": mk(&dev(1)), "enc": enc("d1")}),
        ),
        (
            KeyLife::Bot,
            json!({"id": "d1", "sign": mk(&dev(1)), "enc": enc("d1"), "kind": "bot"}),
        ),
    ];
    for (life, wire) in forms {
        let key = device(1, life);
        assert_eq!(serde_json::to_value(&key).unwrap(), wire);
        assert_eq!(serde_json::from_value::<DeviceKey>(wire).unwrap(), key);
    }
    for field in ["can", "expires"] {
        let mut scoped = json!({"id": "d1", "sign": mk(&dev(1)), "enc": enc("d1"), "kind": "bot"});
        scoped[field] = json!(5);
        assert!(serde_json::from_value::<DeviceKey>(scoped).is_err());
    }
}

#[test]
fn append_one_by_one_equals_fold() {
    let log = vector_log();
    let folded = fold(&log.events).unwrap();
    let mut chain = fold(&log.events[..1]).unwrap();
    for event in &log.events[1..] {
        chain.append(&KelPolicy, event).unwrap();
    }
    assert_eq!(chain.state(), folded.state());
    assert_eq!(chain.head(), folded.head());
    assert_eq!(chain.head(), log.chain.head());
    // And JSON and typed folds agree.
    let from_json = fold_json(&log.json()).unwrap();
    assert_eq!(from_json.state(), folded.state());
    assert_eq!(from_json.hashes(), folded.hashes());
}

#[test]
fn import_appends_detects_gaps_and_forks() {
    let log = vector_log();
    let mut chain = fold(&log.events[..2]).unwrap();
    assert_eq!(
        import(&mut chain, &log.events[4..]).unwrap(),
        ImportOutcome::Gap { have: 1, first: 4 }
    );
    let mut shuffled: Vec<Event> = log.events[2..].to_vec();
    shuffled.reverse();
    match import(&mut chain, &shuffled).unwrap() {
        ImportOutcome::Appended { head, entries } => {
            assert_eq!(head, log.chain.head());
            assert_eq!(entries, log.events[2..].to_vec());
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(
        import(&mut chain, &log.events).unwrap(),
        ImportOutcome::AlreadyHave
    );
    // A second valid event at seq 1 is a fork, and nothing changes.
    let mut short = Log::new();
    let base = short.chain.clone();
    short.add(KeyLife::Standing);
    let mut other = base.clone();
    let rival = {
        let mut l = Log {
            events: vec![short.events[0].clone()],
            chain: base,
            n: 0,
        };
        l.revoke(&["d1"]);
        l.events[1].clone()
    };
    other.append(&KelPolicy, &rival).unwrap();
    let before = short.chain.head();
    match import(&mut short.chain, &[rival]).unwrap() {
        ImportOutcome::Fork(fork) => {
            assert_eq!(fork.seq, 1);
            assert_eq!(fork.ours, before.hash);
            assert_eq!(&fork.theirs, other.hash_at(1).unwrap());
        }
        other => panic!("{other:?}"),
    }
    assert_eq!(short.chain.head(), before);
}

#[test]
fn a_later_format_number_past_four_digits_is_not_named() {
    // The format string goes into user-facing text and a 409: its number is capped.
    let at = |format: &str| version_of(json!({"format": format, "seq": 3})).later_format();
    assert_eq!(at("coasys/9999"), Some((3, "coasys/9999".into())));
    assert_eq!(at("coasys/10000"), None);
    let long = format!("coasys/{}", "9".repeat(500));
    assert_eq!(at(&long), None);
}

/// Spec section 11: a format-1 build cannot verify a later-format event, so whoever serves
/// the log can stop it signing for this identity with one unsigned `{"format":"coasys/9",
/// "seq":N}`. Pinned: such an event is only ever "a later format at seq N". It never
/// moves the held head, never appends, and never makes the log before it invalid.
#[test]
fn a_fake_later_format_event_stops_signing_but_never_moves_the_head_or_invalidates() {
    let log = vector_log();
    let n = log.events.len() as u64;
    let fake = json!({"format": "coasys/9", "seq": n});
    let mut events = log.json();
    events.push(fake.clone());
    // Folding the store's log with the fake tail: named as a later format at seq n.
    let err = fold_json(&events).unwrap_err();
    assert_eq!(
        format_of(err).later_format(),
        Some((n, "coasys/9".to_string()))
    );
    // Importing it on the held chain: refused as a later format, the chain unchanged.
    let mut chain = fold_json(&log.json()).unwrap();
    let (head, state) = (chain.head(), chain.state().clone());
    let err = import_json(&mut chain, &[fake]).unwrap_err();
    assert_eq!(
        format_of(err).later_format(),
        Some((n, "coasys/9".to_string()))
    );
    assert_eq!(chain.head(), head);
    assert_eq!(chain.state(), &state);
    // The prefix before it still folds valid.
    assert_eq!(fold_json(&log.json()).unwrap().head(), head);
}
