//! Offers, claims, offer strings and the core's part of the store's claim check
//! (`link::check_add`).
#![cfg(feature = "build")]

mod common;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

use ad4m_identity_core::build;
use ad4m_identity_core::link::*;
use ad4m_identity_core::{KeyLife, Op};
use common::*;

#[test]
fn a_signed_offer_at_the_head_verifies() {
    let log = Log::new();
    let offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    assert_eq!(verify_offer(&offer, &log.chain, LINK_NOW), Ok(()));
}

#[test]
fn an_offer_signed_by_a_device_key_is_refused() {
    let log = Log::new();
    let offer = sign_offer(
        link_offer(&log, OfferKind::Device),
        signed_by(&log),
        &dev(1),
    )
    .unwrap();
    assert_eq!(
        verify_offer(&offer, &log.chain, LINK_NOW),
        Err(LinkError::Signature)
    );
    let mut as_device = offer.clone();
    as_device.by.key_id = "d1".into();
    assert_eq!(
        verify_offer(&as_device, &log.chain, LINK_NOW),
        Err(LinkError::Signer)
    );
}

#[test]
fn an_offer_by_the_old_master_after_a_rotation_is_refused() {
    let mut log = Log::new();
    let old = signed_offer(&log, link_offer(&log, OfferKind::Device));
    log.rotate(&[], false);
    assert_eq!(
        verify_offer(&old, &log.chain, LINK_NOW),
        Err(LinkError::Signer)
    );
    let fresh = signed_offer(&log, link_offer(&log, OfferKind::Device));
    assert_eq!(verify_offer(&fresh, &log.chain, LINK_NOW), Ok(()));
}

#[test]
fn an_offer_at_a_moved_head_is_refused_as_moved() {
    let mut log = Log::new();
    let offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    log.revoke(&["d1"]);
    assert_eq!(
        verify_offer(&offer, &log.chain, LINK_NOW),
        Err(LinkError::Moved)
    );
}

#[test]
fn an_offer_expiring_more_than_300_s_ahead_or_in_the_past_is_refused() {
    let log = Log::new();
    let mut long = link_offer(&log, OfferKind::Device);
    long.expires = LINK_NOW + OFFER_TTL_S + 1;
    assert_eq!(
        verify_offer(&signed_offer(&log, long), &log.chain, LINK_NOW),
        Err(LinkError::TooLong)
    );
    let offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    assert_eq!(
        verify_offer(&offer, &log.chain, LINK_NOW + OFFER_TTL_S),
        Err(LinkError::Expired)
    );
}

#[test]
fn an_offer_signature_does_not_cover_another_offer() {
    let log = Log::new();
    let mut offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    offer.offer.kind = OfferKind::Node;
    assert_eq!(
        verify_offer(&offer, &log.chain, LINK_NOW),
        Err(LinkError::Signature)
    );
}

#[test]
fn a_claim_verifies_and_its_cosig_covers_enc_key_and_can_keep_master() {
    let log = Log::new();
    let scid = log.chain.state().scid.clone();
    let claim = link_claim(&log, 2, true);
    assert_eq!(verify_claim(&scid, &claim), Ok(()));

    let mut flipped = claim.clone();
    flipped.can_keep_master = false;
    assert_eq!(verify_claim(&scid, &flipped), Err(LinkError::CoSig));

    let mut swapped = claim.clone();
    swapped.enc_key = enc("someone else");
    assert_eq!(verify_claim(&scid, &swapped), Err(LinkError::CoSig));

    assert_eq!(verify_claim("QmOther", &claim), Err(LinkError::CoSig));
}

/// The log decides which device may keep the master key: a standing key of the incept, or an
/// `add` whose co-signature is over a claim that said `canKeepMaster`. A claim that said no, a
/// co-signature that is no claim's, a bot key and a key the log does not list are not let.
#[test]
fn the_log_says_which_device_may_keep_the_master_key() {
    let mut log = Log::new();
    let offer = link_offer(&log, OfferKind::Device);
    for (n, can_keep_master) in [(2, true), (3, false)] {
        let view = claim_view(&link_claim(&log, n, can_keep_master), LINK_NOW + 5);
        let add = build::add_claimed(&log.chain, &master(0), &offer, &view).unwrap();
        log.push(add);
    }
    let d4 = log.add(KeyLife::Standing);
    let d5 = log.add(KeyLife::Bot);
    assert_eq!(
        ["d1", "d2", "d3", d4.as_str(), d5.as_str(), "d9", "m0"]
            .map(|id| may_keep_master(&log.events, id)),
        [true, true, false, false, false, false, false]
    );
}

/// A sign-in key never keeps the master key, even when its claim said it may and the master
/// signed the `add` all the same. A standing key with the very same claim may.
#[test]
fn a_sign_in_key_may_not_keep_the_master_key_whatever_its_claim_says() {
    for (kind, may) in [(OfferKind::SignIn, false), (OfferKind::Device, true)] {
        let mut log = Log::new();
        let offer = link_offer(&log, kind);
        let view = claim_view(&link_claim(&log, 2, true), LINK_NOW + 5);
        let add = build::add_claimed(&log.chain, &master(0), &offer, &view).unwrap();
        log.push(add);
        assert_eq!(may_keep_master(&log.events, "d2"), may, "{kind:?}");
    }
}

/// The holder and the store both refuse a browser's claim that asks for the master key.
#[test]
fn a_sign_in_claim_that_asks_for_the_master_key_is_refused() {
    let log = Log::new();
    let offer = signed_offer(&log, link_offer(&log, OfferKind::SignIn));
    let view = claim_view(&link_claim(&log, 2, true), LINK_NOW + 5);
    assert_eq!(
        verify_claim_view(&offer.offer, &view),
        Err(LinkError::KeepMaster)
    );
    let add = build::add_claimed(&log.chain, &master(0), &offer.offer, &view).unwrap();
    assert_eq!(
        check_add(&offer, &view, log.chain.state(), &add, LINK_NOW),
        Err(LinkError::KeepMaster)
    );
}

/// The mark in the `add` is the offer's kind: a sign-in key cannot enter the log unmarked, nor
/// another device's key marked.
#[test]
fn check_add_holds_the_sign_in_mark_to_the_offers_kind() {
    let log = Log::new();
    let view = claimed(&log, 2);
    let browser = signed_offer(&log, link_offer(&log, OfferKind::SignIn));
    let marked = build::add_claimed(&log.chain, &master(0), &browser.offer, &view).unwrap();
    for kind in [OfferKind::Device, OfferKind::Node, OfferKind::Bot] {
        let other = signed_offer(&log, link_offer(&log, kind));
        let unmarked = build::add_claimed(&log.chain, &master(0), &other.offer, &view).unwrap();
        let check = |offer, add| {
            check_add(offer, &view, log.chain.state(), add, LINK_NOW).map_err(|e| e.name())
        };
        assert_eq!(check(&browser, &marked), Ok(()));
        assert_eq!(check(&other, &unmarked), Ok(()));
        assert_eq!(check(&browser, &unmarked), Err("claim"), "{kind:?}");
        assert_eq!(check(&other, &marked), Err("claim"), "{kind:?}");
    }
}

#[test]
fn the_holder_checks_the_stores_claim_view_before_signing_the_add() {
    let log = Log::new();
    let offer = link_offer(&log, OfferKind::Device);
    let view = claim_view(&link_claim(&log, 2, true), LINK_NOW + 5);
    assert_eq!(verify_claim_view(&offer, &view), Ok(()));

    // A store that swaps the X25519 key the device's messages (and later the master key) are
    // sealed to, or the custody flag, or the signing key, or answers a view of another offer.
    let mut swapped = view.clone();
    swapped.enc_key = enc("someone else");
    assert_eq!(verify_claim_view(&offer, &swapped), Err(LinkError::CoSig));
    let mut flipped = view.clone();
    flipped.can_keep_master = false;
    assert_eq!(verify_claim_view(&offer, &flipped), Err(LinkError::CoSig));
    let mut other_key = view.clone();
    other_key.device_key = mk(&dev(3));
    assert_eq!(verify_claim_view(&offer, &other_key), Err(LinkError::CoSig));
    let mut other_offer = offer.clone();
    other_offer.offer_id = bs58::encode([9u8; 16]).into_string();
    assert_eq!(
        verify_claim_view(&other_offer, &view),
        Err(LinkError::CoSig)
    );
    let mut other_scid = offer.clone();
    other_scid.scid = "QmOther".into();
    assert_eq!(verify_claim_view(&other_scid, &view), Err(LinkError::CoSig));

    // Malformed keys and a long hint are refused before the signature is read.
    let mut bad_enc = view.clone();
    bad_enc.enc_key = mk(&dev(2));
    assert!(matches!(
        verify_claim_view(&offer, &bad_enc),
        Err(LinkError::Malformed(_))
    ));
    let mut long_hint = view.clone();
    long_hint.hint = Some("x".repeat(HINT_MAX_CHARS + 1));
    assert!(matches!(
        verify_claim_view(&offer, &long_hint),
        Err(LinkError::Malformed(_))
    ));
    // The hint is private and outside the co-signature: a changed one still verifies.
    let mut renamed = view;
    renamed.hint = Some("Pixel 9".into());
    assert_eq!(verify_claim_view(&offer, &renamed), Ok(()));
}

#[test]
fn a_store_that_swaps_the_whole_key_of_a_bound_offer_is_refused() {
    // The store answers its own deviceKey and encKey with a fresh co-signature over this offer's
    // scid and offerId: the co-signature verifies, so only the offer's bound key can refuse it.
    let log = Log::new();
    let view = claim_view(&link_claim(&log, 2, true), LINK_NOW + 5);
    let whole_swap = claim_view(&link_claim(&log, 3, true), LINK_NOW + 5);

    let mut bound = link_offer(&log, OfferKind::Device);
    bound.device_key = Some(mk(&dev(2)));
    assert_eq!(verify_claim_view(&bound, &view), Ok(()));
    assert_eq!(
        verify_claim_view(&bound, &whole_swap),
        Err(LinkError::Bound)
    );

    // An unbound offer names no key: any well-formed, co-signed view passes as before.
    let unbound = link_offer(&log, OfferKind::Device);
    assert_eq!(unbound.device_key, None);
    assert_eq!(verify_claim_view(&unbound, &whole_swap), Ok(()));
}

#[test]
fn a_claim_with_the_wrong_secret_fails_the_commit() {
    let log = Log::new();
    let offer = link_offer(&log, OfferKind::Device);
    let claim = link_claim(&log, 2, false);
    assert!(check_secret(&offer, &claim));
    let mut wrong = claim.clone();
    wrong.s = bs58::encode([7u8; 32]).into_string();
    assert!(!check_secret(&offer, &wrong));
    // The claim carries the claim secret: the offer string's own secret opens no commit.
    let mut bare = claim;
    bare.s = bs58::encode(link_secret()).into_string();
    assert!(!check_secret(&offer, &bare));
}

#[test]
fn a_claim_never_carries_the_offer_strings_secret() {
    let log = Log::new();
    let claim = link_claim(&log, 2, false);
    let s = bs58::encode(link_secret()).into_string();
    assert_eq!(claim.s, claim_secret(&link_secret()));
    assert_ne!(claim.s, s);
    assert!(!serde_json::to_string(&claim).unwrap().contains(&s));
}

#[test]
fn an_offer_string_checks_against_its_own_offer_only() {
    let log = Log::new();
    let offer = link_offer(&log, OfferKind::Bot);
    let string = |scid: &str, offer_id: &str, s: [u8; 32]| OfferString {
        store: "https://s.example".into(),
        scid: scid.into(),
        offer_id: offer_id.into(),
        s: bs58::encode(s).into_string(),
    };
    let scid = log.chain.state().scid.clone();
    assert_eq!(
        check_offer_string(&offer, &string(&scid, &link_offer_id(), link_secret())),
        Ok(())
    );
    assert_eq!(
        check_offer_string(&offer, &string(&scid, &link_offer_id(), [7; 32])),
        Err(LinkError::Secret)
    );
    for foreign in [
        string("QmOther", &link_offer_id(), link_secret()),
        string(&scid, "other-offer", link_secret()),
    ] {
        assert!(matches!(
            check_offer_string(&offer, &foreign),
            Err(LinkError::Malformed(_))
        ));
    }
}

#[test]
fn a_claim_with_a_long_hint_or_bad_keys_is_malformed() {
    let log = Log::new();
    let scid = log.chain.state().scid.clone();
    let mut long_hint = link_claim(&log, 2, false);
    long_hint.hint = Some("x".repeat(65));
    assert!(matches!(
        verify_claim(&scid, &long_hint),
        Err(LinkError::Malformed(_))
    ));
    let mut enc_as_sign = link_claim(&log, 2, false);
    enc_as_sign.enc_key = enc_as_sign.device_key.clone();
    assert!(matches!(
        verify_claim(&scid, &enc_as_sign),
        Err(LinkError::Malformed(_))
    ));
}

#[test]
fn the_match_code_is_the_same_on_both_sides_and_names_the_key() {
    let log = Log::new();
    let scid = log.chain.state().scid.clone();
    let claim = link_claim(&log, 2, false);
    let s = bs58::encode(link_secret()).into_string();
    let path = MatchPath::Offer { s: &s };
    let holder = match_code(&scid, &link_offer_id(), &claim.device_key, path);
    let device = match_code(&scid, &claim.offer_id, &mk(&dev(2)), path);
    assert_eq!(holder, device);
    assert_ne!(
        holder,
        match_code(&scid, &link_offer_id(), &mk(&dev(3)), path)
    );
    // The store holds the claim secret, not `s`: with it, it gets another code.
    let seen = MatchPath::Offer { s: &claim.s };
    assert_ne!(
        holder,
        match_code(&scid, &link_offer_id(), &claim.device_key, seen)
    );
}

fn claimed(log: &Log, n: u32) -> ClaimView {
    claim_view(&link_claim(log, n, false), LINK_NOW + 5)
}

#[test]
fn add_claimed_spends_the_claim_and_folds() {
    let mut log = Log::new();
    let offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    let view = claimed(&log, 2);
    let add = build::add_claimed(&log.chain, &master(0), &offer.offer, &view).unwrap();
    assert_eq!(
        check_add(&offer, &view, log.chain.state(), &add, LINK_NOW),
        Ok(())
    );
    let Op::Add { add: keys, .. } = &add.op else {
        panic!("not an add")
    };
    assert_eq!(keys[0].life, KeyLife::Standing);
    assert_eq!(keys[0].id, "d2");
    log.push(add);
    assert!(log.chain.state().key_valid_at(&mk(&dev(2)), 1));
}

#[test]
fn add_claimed_marks_the_key_of_a_bot_offer() {
    let mut log = Log::new();
    let bot = signed_offer(&log, link_offer(&log, OfferKind::Bot));
    assert_eq!(verify_offer(&bot, &log.chain, LINK_NOW), Ok(()));
    let view = claimed(&log, 2);
    let add = build::add_claimed(&log.chain, &master(0), &bot.offer, &view).unwrap();
    assert_eq!(
        check_add(&bot, &view, log.chain.state(), &add, LINK_NOW),
        Ok(())
    );
    log.push(add);
    assert!(log.chain.state().is_bot("d2"));
}

#[test]
fn check_add_refuses_each_condition_alone() {
    let log = Log::new();
    let offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    let view = claimed(&log, 2);
    let good = build::add_claimed(&log.chain, &master(0), &offer.offer, &view).unwrap();
    let state = log.chain.state();
    let claim_err = |r: Result<(), LinkError>| matches!(r, Err(LinkError::Claim(_)));

    // 2. The offer's signer is no longer the current master.
    let mut rotated = Log::new();
    let old_offer = signed_offer(&rotated, link_offer(&rotated, OfferKind::Device));
    rotated.rotate(&[], false);
    let after = build::add_claimed(&rotated.chain, &master(1), &old_offer.offer, &view).unwrap();
    assert!(claim_err(check_add(
        &old_offer,
        &view,
        rotated.chain.state(),
        &after,
        LINK_NOW
    )));

    // 3. Past expires plus the confirm grace.
    let late = offer.offer.expires + CONFIRM_GRACE_S;
    assert!(claim_err(check_add(&offer, &view, state, &good, late)));
    assert_eq!(check_add(&offer, &view, state, &good, late - 1), Ok(()));

    // 4. The key, its encryption key or the co-signature differ from the claim's.
    let other = claimed(&log, 3);
    let other_add = build::add_claimed(&log.chain, &master(0), &offer.offer, &other).unwrap();
    assert!(claim_err(check_add(
        &offer, &view, state, &other_add, LINK_NOW
    )));
    let mut other_enc = view.clone();
    other_enc.enc_key = enc("other");
    let enc_add = build::add_claimed(&log.chain, &master(0), &offer.offer, &other_enc).unwrap();
    assert!(claim_err(check_add(
        &offer, &view, state, &enc_add, LINK_NOW
    )));
    let mut other_sig = view.clone();
    other_sig.co_sig = "z1".into();
    let sig_add = build::add_claimed(&log.chain, &master(0), &offer.offer, &other_sig).unwrap();
    assert!(claim_err(check_add(
        &offer, &view, state, &sig_add, LINK_NOW
    )));

    // 5. A bot offer with an add without the mark, and a device offer with a bot key.
    let bot = signed_offer(&log, link_offer(&log, OfferKind::Bot));
    assert!(claim_err(check_add(&bot, &view, state, &good, LINK_NOW)));
    let bot_add = build::add_claimed(&log.chain, &master(0), &bot.offer, &view).unwrap();
    assert!(claim_err(check_add(
        &offer, &view, state, &bot_add, LINK_NOW
    )));

    // The add names another offer.
    let mut renamed = offer.clone();
    renamed.offer.offer_id = bs58::encode([9u8; 16]).into_string();
    assert!(claim_err(check_add(
        &renamed, &view, state, &good, LINK_NOW
    )));
}

fn offer_string() -> OfferString {
    OfferString {
        store: "https://store.ad4m.dev".into(),
        scid: Log::new().chain.state().scid.clone(),
        offer_id: link_offer_id(),
        s: bs58::encode(link_secret()).into_string(),
    }
}

#[test]
fn the_offer_string_round_trips_bare_and_as_a_link() {
    let string = offer_string();
    assert!(string.encode().starts_with("coasys:offer:2:"));
    assert!(string
        .link()
        .starts_with("https://coasys.id/o#coasys:offer:2:"));
    assert_eq!(OfferString::parse(&string.encode()).unwrap(), string);
    assert_eq!(OfferString::parse_link(&string.link()).unwrap(), string);
    assert_eq!(OfferString::parse_link(&string.encode()).unwrap(), string);
}

#[test]
fn the_offer_string_parser_refuses_other_prefixes_short_codes_and_extra_fields() {
    let string = offer_string();
    let body = string.encode()["coasys:offer:2:".len()..].to_string();
    assert!(OfferString::parse(&format!("coasys:device:1:{body}")).is_err());
    assert!(OfferString::parse("R7KQ2M").is_err());
    assert!(OfferString::parse_link("R7K Q2M").is_err());

    let mut value = serde_json::to_value(&string).unwrap();
    value["kind"] = "device".into();
    let text = ad4m_hash_chain::canonical_json(&value).unwrap();
    let extra = format!("coasys:offer:2:{}", bs58::encode(text).into_string());
    assert!(OfferString::parse(&extra).is_err());

    let mut short = string.clone();
    short.s = bs58::encode([1u8; 16]).into_string();
    assert!(OfferString::parse(&short.encode()).is_err());
}

/// A build that reads version 1 sends the raw `s` and shows a code without it, so a version 1
/// string is refused at the prefix, and a version 2 one is what such a build refuses.
#[test]
fn an_offer_string_of_another_version_is_refused_as_such() {
    let string = offer_string();
    let body = string.encode()[OFFER_STRING_PREFIX.len()..].to_string();
    for version in ["1", "3"] {
        let other = format!("coasys:offer:{version}:{body}");
        let refused = LinkError::Malformed(OTHER_OFFER_VERSION.into());
        assert_eq!(OfferString::parse(&other), Err(refused.clone()));
        assert_eq!(OfferString::parse_link(&other), Err(refused.clone()));
        let link = format!("https://coasys.id/o#{other}");
        assert_eq!(OfferString::parse_link(&link), Err(refused));
    }
}

#[test]
fn an_offer_link_with_the_string_in_a_query_or_path_is_refused() {
    let string = offer_string().encode();
    assert!(OfferString::parse_link(&format!("https://coasys.id/o?o={string}")).is_err());
    assert!(OfferString::parse_link(&format!("https://coasys.id/o?x=1#{string}")).is_err());
    assert!(OfferString::parse_link(&format!("https://coasys.id/{string}#{string}")).is_err());
}

/// The string says what shows it, whatever form it is scanned in: a page that shows the bare
/// string is still a browser, and a link around an app's string is refused.
#[test]
fn a_device_string_says_what_shows_it() {
    let mut device = DeviceString {
        kind: ShownBy::SignIn,
        sign: mk(&dev(2)),
        enc: enc("d2"),
        r: bs58::encode([3u8; 16]).into_string(),
        commit: device_codes().commit(),
        exp: LINK_NOW + 300,
        hint: None,
        store: "https://store.ad4m.dev".into(),
    };
    let local = format!("  http://localhost:5173/link#{}\n", device.encode());
    for shown in [device.encode(), device.link(), local] {
        let parsed = DeviceString::parse_link(&shown).unwrap();
        assert_eq!(parsed.kind.offer_kind(), OfferKind::SignIn, "{shown}");
    }
    let ftp = format!("ftp://x/#{}", device.encode());
    assert!(DeviceString::parse_link(&ftp).is_err());

    device.kind = ShownBy::Device;
    let parsed = DeviceString::parse_link(&device.encode()).unwrap();
    assert_eq!(parsed.kind.offer_kind(), OfferKind::Device);
    assert!(DeviceString::parse_link(&device.link()).is_err());

    // A string that names no kind, or another one, is no device string.
    for kind in [None, Some("node")] {
        let mut value = serde_json::to_value(&device).unwrap();
        match kind {
            Some(kind) => value["kind"] = kind.into(),
            None => drop(value.as_object_mut().unwrap().remove("kind")),
        }
        let text = ad4m_hash_chain::canonical_json(&value).unwrap();
        let text = format!("{DEVICE_STRING_PREFIX}{}", bs58::encode(text).into_string());
        assert!(DeviceString::parse(&text).is_err(), "{kind:?}");
    }
}

#[test]
fn the_device_string_round_trips_and_refuses_extra_fields() {
    let device = DeviceString {
        kind: ShownBy::Device,
        sign: mk(&dev(2)),
        enc: enc("d2"),
        r: bs58::encode([3u8; 16]).into_string(),
        commit: device_codes().commit(),
        exp: LINK_NOW + 300,
        hint: None,
        store: "https://store.ad4m.dev".into(),
    };
    assert_eq!(DeviceString::parse(&device.encode()).unwrap(), device);
    assert!(OfferString::parse(&device.encode()).is_err());
    let mut value = serde_json::to_value(&device).unwrap();
    value["s"] = "secret".into();
    let text = ad4m_hash_chain::canonical_json(&value).unwrap();
    assert!(DeviceString::parse(&format!(
        "coasys:device:1:{}",
        bs58::encode(text).into_string()
    ))
    .is_err());
}

/// Bytes of the JSON a string encodes.
fn json_len<T: serde::Serialize>(value: &T) -> usize {
    ad4m_hash_chain::canonical_json(&serde_json::to_value(value).unwrap())
        .unwrap()
        .len()
}

/// `store` grown with `a`s until the JSON of `value` is `bytes` long.
fn pad_store<T: serde::Serialize>(
    value: &mut T,
    store: impl Fn(&mut T) -> &mut String,
    bytes: usize,
) {
    let missing = bytes - json_len(value);
    store(value).push_str(&"a".repeat(missing));
    assert_eq!(json_len(value), bytes);
}

#[test]
fn the_longest_claim_fields_verify_and_overlong_ones_are_refused_before_decoding() {
    let log = Log::new();
    let scid = log.chain.state().scid.clone();
    // The co-signature does not cover `s`: the longest 32-byte text still verifies.
    let mut longest = link_claim(&log, 2, false);
    longest.s = bs58::encode([0xff; 32]).into_string();
    assert_eq!(longest.s.len(), 44);
    assert_eq!(verify_claim(&scid, &longest), Ok(()));
    let longest_id = bs58::encode([0xff; 16]).into_string();
    assert_eq!(longest_id.len(), 22);
    let claim = make_claim(
        &scid,
        &longest_id,
        [0xff; 32],
        &dev(2),
        enc("d2"),
        false,
        None,
    )
    .unwrap();
    assert_eq!(verify_claim(&scid, &claim), Ok(()));

    let mut huge_s = claim.clone();
    huge_s.s = huge_base58();
    assert!(matches!(
        quickly(|| verify_claim(&scid, &huge_s)),
        Err(LinkError::Malformed(_))
    ));
    assert!(!quickly(|| check_secret(
        &link_offer(&log, OfferKind::Device),
        &huge_s
    )));
    let mut huge_id = claim.clone();
    huge_id.offer_id = huge_base58();
    assert!(matches!(
        quickly(|| verify_claim(&scid, &huge_id)),
        Err(LinkError::Malformed(_))
    ));
    let mut huge_enc = claim;
    huge_enc.enc_key = format!("z{}", huge_base58());
    assert!(matches!(
        quickly(|| verify_claim(&scid, &huge_enc)),
        Err(LinkError::Malformed(_))
    ));
}

#[test]
fn an_offer_with_the_longest_id_is_well_formed_and_an_overlong_id_is_refused() {
    let log = Log::new();
    let mut offer = link_offer(&log, OfferKind::Device);
    offer.offer_id = bs58::encode([0xff; 16]).into_string();
    assert_eq!(check_offer_shape(&offer), Ok(()));
    offer.offer_id = huge_base58();
    assert!(matches!(
        quickly(|| check_offer_shape(&offer)),
        Err(LinkError::Malformed(_))
    ));
}

#[test]
fn an_offer_string_up_to_the_envelope_limit_parses_and_a_longer_one_is_refused() {
    let mut longest = offer_string();
    pad_store(&mut longest, |s| &mut s.store, ENVELOPE_JSON_MAX);
    assert_eq!(OfferString::parse(&longest.encode()).unwrap(), longest);
    assert_eq!(OfferString::parse_link(&longest.link()).unwrap(), longest);

    let mut over = longest;
    over.store.push('a');
    assert!(matches!(
        OfferString::parse(&over.encode()),
        Err(LinkError::Malformed(_))
    ));

    let huge = format!("{OFFER_STRING_PREFIX}{}", huge_base58());
    assert!(matches!(
        quickly(|| OfferString::parse(&huge)),
        Err(LinkError::Malformed(_))
    ));
    assert!(matches!(
        quickly(|| OfferString::parse_link(&format!("{OFFER_LINK_PAGE}#{huge}"))),
        Err(LinkError::Malformed(_))
    ));
}

#[test]
fn a_device_string_up_to_the_envelope_limit_parses_and_a_longer_one_is_refused() {
    // The largest device string with an empty store: the room left for the store's URL.
    let worst = DeviceString {
        kind: ShownBy::Device,
        sign: ad4m_hash_chain::encode_ed25519_multikey(&[0xff; 32]),
        // The high bytes of the largest canonical key.
        enc: ad4m_identity_core::encode_x25519_multikey(&[0x7e; 32]),
        r: bs58::encode([0xff; 16]).into_string(),
        commit: bs58::encode([0xff; 32]).into_string(),
        exp: ad4m_hash_chain::MAX_SAFE_INTEGER,
        hint: Some("\u{1}".repeat(HINT_MAX_CHARS)),
        store: String::new(),
    };
    assert!(json_len(&worst) < 680, "{}", json_len(&worst));

    let mut longest = worst;
    pad_store(&mut longest, |d| &mut d.store, ENVELOPE_JSON_MAX);
    assert_eq!(DeviceString::parse(&longest.encode()).unwrap(), longest);

    let mut over = longest;
    over.store.push('a');
    assert!(matches!(
        DeviceString::parse(&over.encode()),
        Err(LinkError::Malformed(_))
    ));

    let huge = format!("{DEVICE_STRING_PREFIX}{}", huge_base58());
    assert!(matches!(
        quickly(|| DeviceString::parse(&huge)),
        Err(LinkError::Malformed(_))
    ));
}

#[test]
fn offer_states_name_themselves_on_the_wire() {
    let view = claimed(&Log::new(), 2);
    let claimed_state = OfferState::Claimed { claim: view };
    let json = serde_json::to_value(&claimed_state).unwrap();
    assert_eq!(json["state"], "claimed");
    assert_eq!(json["claim"]["deviceKey"], mk(&dev(2)));
    assert_eq!(
        serde_json::to_value(OfferState::Spent { seq: 4 }).unwrap(),
        serde_json::json!({"state": "spent", "seq": 4})
    );
    for state in [
        OfferState::Open,
        OfferState::Expired,
        OfferState::Cancelled,
        OfferState::Contested,
        OfferState::Superseded,
    ] {
        assert_eq!(serde_json::to_value(&state).unwrap()["state"], state.name());
    }
    assert!(
        claimed_state.is_live() && OfferState::Open.is_live() && !OfferState::Expired.is_live()
    );
}
