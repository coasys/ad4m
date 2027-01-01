//! The master key holder's steps (`holder`): a seed, its words, the log of a new identity, the
//! node offer, the host's claim, the `add` that spends it, a signed store request and a web login.
//! Runs native and on wasm32.
#![cfg(all(feature = "build", feature = "words"))]

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

use ad4m_identity_core::build::{self, Signer};
use ad4m_identity_core::holder::{self, MasterKey, MASTER_SEARCH};
use ad4m_identity_core::link::{
    self, claim_view, ClaimView, OfferKind, OfferString, SignedOffer, OFFER_TTL_S,
};
use ad4m_identity_core::requests::SignedStoreRequest;
use ad4m_identity_core::words;
use ad4m_identity_core::{
    did_of, fold_json, verify_signed, x25519_multikey_of, KelChain, Op, X25519Secret,
    REQUEST_DOMAIN, SESSION_DOMAIN,
};
use base64::Engine;
use ed25519_dalek::SigningKey;
use rand_core::OsRng;
use serde_json::{json, Value};

const NOW: u64 = 1_800_000_000;

fn events_json(events: &[ad4m_identity_core::Event]) -> Vec<Value> {
    events
        .iter()
        .map(|e| serde_json::to_value(e).unwrap())
        .collect()
}

/// A new identity: its master key 0 (the entropy is dropped, as the site does) and its log.
fn identity() -> (MasterKey, Vec<Value>) {
    let (entropy, _) = holder::new_master(&mut OsRng).unwrap();
    let created = holder::create_log(&entropy[..]).unwrap();
    (created.master, events_json(&created.events))
}

/// A host's managed agent claims `opened`'s offer with its own device key.
fn claim_of(opened: &holder::Opened, device: &SigningKey) -> ClaimView {
    let offer = &opened.signed_offer.offer;
    let string = OfferString::parse(&opened.offer_string).unwrap();
    let s: [u8; link::SECRET_LEN] = bs58::decode(&string.s)
        .into_vec()
        .unwrap()
        .try_into()
        .unwrap();
    let enc = x25519_multikey_of(&X25519Secret::random_from_rng(OsRng));
    let claim =
        link::make_claim(&offer.scid, &offer.offer_id, s, device, enc, false, None).unwrap();
    claim_view(&claim, NOW + 1)
}

#[test]
fn a_new_master_has_words_that_give_the_same_seed_and_key() {
    let (seed, key) = holder::new_master(&mut OsRng).unwrap();
    assert_eq!(seed.len(), 16);
    let list = holder::words_of(&seed[..]).unwrap();
    assert_eq!(list.len(), 12);
    let back = holder::entropy_from_words(&list).unwrap();
    assert_eq!(back[..], seed[..]);
    // Master key 0 of the words' seed is the public key `new_master` named.
    let from_words = words::master_key(&words::seed(&words::parse(&list.join(" ")).unwrap()), 0)
        .unwrap()
        .key();
    assert_eq!(from_words, key);
    // The words as a person types them.
    let typed: Vec<String> = list.iter().map(|w| w.to_uppercase()).collect();
    assert_eq!(holder::entropy_from_words(&typed).unwrap()[..], seed[..]);
}

#[test]
fn bad_words_and_a_short_seed_are_refused() {
    let mut list = holder::words_of(&[7u8; 16]).unwrap();
    list.pop();
    assert_eq!(holder::entropy_from_words(&list).unwrap_err().code, "words");
    assert_eq!(holder::words_of(&[7u8; 32]).unwrap_err().code, "malformed");
    assert_eq!(
        holder::create_log(&[7u8; 15]).unwrap_err().code,
        "malformed"
    );
}

#[test]
fn the_log_of_a_new_identity_is_event_zero_with_no_devices() {
    let (seed, _) = holder::new_master(&mut OsRng).unwrap();
    let created = holder::create_log(&seed[..]).unwrap();
    assert_eq!(created.master.index, 0);
    assert_eq!(
        created.master.key(),
        words::master_key(&words::seed(&words::from_entropy(&seed)), 0)
            .unwrap()
            .key()
    );
    assert_eq!(created.events.len(), 1);
    assert_eq!(created.did, did_of(&created.scid));
    let chain = fold_json(&events_json(&created.events)).unwrap();
    assert_eq!(chain.id(), &created.scid);
    assert!(chain.state().keys.is_empty(), "no device yet");
    let s = words::seed(&words::from_entropy(&seed));
    let master0 = words::master_key(&s, 0).unwrap().key();
    assert_eq!(chain.state().current_master().unwrap().sign, master0);
    // It commits to master key 1, which the words give back.
    let (next, _) = words::next_commitment(&s, 1).unwrap();
    assert_eq!(chain.state().next.as_deref(), Some(next.as_str()));
}

#[test]
fn a_node_offer_verifies_against_the_log_and_carries_its_secret() {
    let (seed, events) = identity();
    let opened =
        holder::open_offer(&seed, &events, "https://store.example", NOW, &mut OsRng).unwrap();
    let chain: KelChain = fold_json(&events).unwrap();
    assert_eq!(
        link::verify_offer(&opened.signed_offer, &chain, NOW),
        Ok(())
    );
    let offer = &opened.signed_offer.offer;
    assert_eq!(offer.kind, OfferKind::Node);
    assert_eq!(offer.expires, NOW + OFFER_TTL_S);
    assert_eq!(offer.device_key, None);
    let string = OfferString::parse(&opened.offer_string).unwrap();
    assert_eq!(string.store, "https://store.example");
    assert_eq!(string.offer_id, offer.offer_id);
    let s: [u8; link::SECRET_LEN] = bs58::decode(&string.s)
        .into_vec()
        .unwrap()
        .try_into()
        .unwrap();
    assert_eq!(link::offer_commit(&s), offer.commit);
    assert_eq!(link::check_offer_string(offer, &string), Ok(()));
    // Another call opens another offer.
    let again =
        holder::open_offer(&seed, &events, "https://store.example", NOW, &mut OsRng).unwrap();
    assert_ne!(again.signed_offer.offer.offer_id, offer.offer_id);
}

#[test]
fn a_key_that_is_not_the_current_master_signs_nothing() {
    let (_, events) = identity();
    let (other, _) = identity();
    let err = holder::open_offer(&other, &events, "https://s.example", NOW, &mut OsRng)
        .err()
        .unwrap();
    assert_eq!((err.code, err.reason.as_str()), ("master", "NotMaster"));
    let err = holder::sign_store_request(
        &other,
        &events,
        "did:key:z",
        "GET",
        "/v1/x",
        b"",
        NOW,
        &mut OsRng,
    )
    .unwrap_err();
    assert_eq!(err.reason, "NotMaster");
    let (_, other_events) = identity();
    let (mine, _) = identity();
    let view = {
        let (m, ev) = identity();
        let opened = holder::open_offer(&m, &ev, "https://s.example", NOW, &mut OsRng).unwrap();
        (
            opened.signed_offer.clone(),
            claim_of(&opened, &SigningKey::from_bytes(&[43; 32])),
        )
    };
    assert_eq!(
        holder::sign_add(&mine, &other_events, &view.0, &view.1)
            .unwrap_err()
            .reason,
        "NotMaster"
    );
}

#[test]
fn the_master_comes_back_from_the_words_and_the_log() {
    let (entropy, _) = holder::new_master(&mut OsRng).unwrap();
    let created = holder::create_log(&entropy[..]).unwrap();
    let events = events_json(&created.events);
    let restored = holder::current_master(&entropy[..], &events).unwrap();
    assert_eq!(restored.index, 0);
    assert_eq!(restored.secret[..], created.master.secret[..]);
    // Other words hold no master key of this log.
    let (other, _) = holder::new_master(&mut OsRng).unwrap();
    assert_eq!(
        holder::current_master(&other[..], &events)
            .unwrap_err()
            .reason,
        "NotMaster"
    );
    // The key of the wrong length is refused.
    assert_eq!(
        MasterKey::from_parts(0, &[1u8; 31]).unwrap_err().code,
        "malformed"
    );
}

#[test]
fn the_hosts_claim_is_checked_and_its_add_joins_the_log() {
    let (seed, events) = identity();
    let opened = holder::open_offer(&seed, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let device = SigningKey::from_bytes(&[41; 32]);
    let view = claim_of(&opened, &device);

    let checked = holder::check_claim(&opened.signed_offer, &opened.offer_string, &view).unwrap();
    assert_eq!(checked.device_key, device.key());
    let string = OfferString::parse(&opened.offer_string).unwrap();
    assert_eq!(
        checked.match_code,
        link::match_code(
            &opened.signed_offer.offer.scid,
            &opened.signed_offer.offer.offer_id,
            &device.key(),
            link::MatchPath::Offer { s: &string.s }
        )
    );

    let add = holder::sign_add(&seed, &events, &opened.signed_offer, &view).unwrap();
    let mut grown = events.clone();
    grown.push(serde_json::to_value(&add).unwrap());
    let chain = fold_json(&grown).unwrap();
    let key_id = chain
        .state()
        .device_key_id_of(&device.key())
        .unwrap()
        .clone();
    assert!(chain.state().key_valid_at(&key_id, chain.head().seq));
    match &add.op {
        Op::Add { offer, co_sig, .. } => {
            assert_eq!(offer, &opened.signed_offer.offer.offer_id);
            assert_eq!(co_sig, &view.co_sig);
        }
        other => panic!("not an add: {other:?}"),
    }
    // Standing, not a bot: a node offer makes the host's device key a standing key.
    assert!(!chain.state().is_bot(&key_id));
}

/// The kind of an offer is the holder's: a claim, whatever it asks for, adds a bot offer's key with
/// the bot mark, and the steps for a host take no bot offer, nor the other way round.
#[test]
fn a_bot_offer_adds_a_bot_key_and_never_a_device() {
    let (seed, events) = identity();
    let opened =
        holder::open_bot_offer(&seed, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let chain = fold_json(&events).unwrap();
    assert_eq!(
        link::verify_offer(&opened.signed_offer, &chain, NOW),
        Ok(())
    );
    assert_eq!(opened.signed_offer.offer.kind, OfferKind::Bot);
    assert_eq!(
        OfferString::parse_link(&opened.offer_link),
        OfferString::parse(&opened.offer_string)
    );
    let device = SigningKey::from_bytes(&[44; 32]);
    let string = OfferString::parse(&opened.offer_string).unwrap();
    let greedy = link::make_claim(
        &string.scid,
        &string.offer_id,
        *link::decode_secret(&string.s).unwrap(),
        &device,
        x25519_multikey_of(&X25519Secret::random_from_rng(OsRng)),
        true,
        Some("A computer".into()),
    )
    .unwrap();
    let view = link::claim_view(&greedy, NOW);
    let reason = |f: holder::Failure| f.reason;
    assert_eq!(
        holder::check_claim(&opened.signed_offer, &opened.offer_string, &view).map_err(reason),
        Err("NotAHostOffer".into())
    );
    assert_eq!(
        holder::sign_add(&seed, &events, &opened.signed_offer, &view)
            .unwrap_err()
            .reason,
        "NotAHostOffer"
    );
    let checked =
        holder::check_bot_claim(&opened.signed_offer, &opened.offer_string, &view).unwrap();
    assert_eq!(checked.device_key, device.key());
    let add = holder::sign_bot_add(&seed, &events, &opened.signed_offer, &view).unwrap();
    assert_eq!(
        link::check_add(&opened.signed_offer, &view, chain.state(), &add, NOW),
        Ok(())
    );
    let mut grown = events.clone();
    grown.push(serde_json::to_value(&add).unwrap());
    let grown = fold_json(&grown).unwrap();
    assert!(grown.state().is_bot(&device.key()));

    let host = holder::open_offer(&seed, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let view = claim_of(&host, &device);
    assert_eq!(
        holder::check_bot_claim(&host.signed_offer, &host.offer_string, &view).map_err(reason),
        Err("NotABotOffer".into())
    );
    assert_eq!(
        holder::sign_bot_add(&seed, &events, &host.signed_offer, &view)
            .unwrap_err()
            .reason,
        "NotABotOffer"
    );
}

/// A bot offer is bound to no key, so a store that answers the holder its own key in place of the
/// bot's needs the person's screen to show the code the bot shows. What the store holds before it
/// answers (the signed offer and the claim the bot posted) must leave that code unknown to it, or
/// it could try keys offline until one gives the code.
#[test]
fn the_store_cannot_compute_the_code_a_bot_shows() {
    let (master, events) = identity();
    let opened =
        holder::open_bot_offer(&master, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let string = OfferString::parse(&opened.offer_string).unwrap();
    let bot = SigningKey::from_bytes(&[48; 32]);
    let posted = link::make_claim(
        &string.scid,
        &string.offer_id,
        *link::decode_secret(&string.s).unwrap(),
        &bot,
        x25519_multikey_of(&X25519Secret::random_from_rng(OsRng)),
        false,
        None,
    )
    .unwrap();
    let seen = serde_json::to_string(&json!([&opened.signed_offer, &posted])).unwrap();
    assert!(
        !seen.contains(&string.s),
        "the store never sees the offer string's secret"
    );
    let view = claim_view(&posted, NOW + 1);
    let checked =
        holder::check_bot_claim(&opened.signed_offer, &opened.offer_string, &view).unwrap();
    let offer = &opened.signed_offer.offer;
    // The best the store can do: the claim's secret in place of the offer string's.
    let guess = link::MatchPath::Offer { s: &posted.s };
    assert_ne!(
        link::match_code(&offer.scid, &offer.offer_id, &posted.device_key, guess),
        checked.match_code,
        "the code covers no more than the store holds"
    );
}

/// The holder checks a claim against the offer string it opened: a string of another offer, or
/// one with another secret, gives no code.
#[test]
fn a_claim_is_checked_only_with_its_own_offer_string() {
    let (master, events) = identity();
    let store = "https://s.example";
    let bot = holder::open_bot_offer(&master, &events, store, NOW, &mut OsRng).unwrap();
    let other = holder::open_bot_offer(&master, &events, store, NOW, &mut OsRng).unwrap();
    let view = claim_of(&bot, &SigningKey::from_bytes(&[49; 32]));
    let reason = |f: holder::Failure| f.reason;
    let mut wrong_secret = OfferString::parse(&bot.offer_string).unwrap();
    wrong_secret.s = OfferString::parse(&other.offer_string).unwrap().s;
    assert_eq!(
        holder::check_bot_claim(&bot.signed_offer, &wrong_secret.encode(), &view).map_err(reason),
        Err("secret".into())
    );
    assert_eq!(
        holder::check_bot_claim(&bot.signed_offer, &other.offer_string, &view).map_err(reason),
        Err("malformed".into())
    );
    let node = holder::open_offer(&master, &events, store, NOW, &mut OsRng).unwrap();
    let node_view = claim_of(&node, &SigningKey::from_bytes(&[49; 32]));
    assert_eq!(
        holder::check_claim(&node.signed_offer, &bot.offer_string, &node_view).map_err(reason),
        Err("malformed".into())
    );
    assert!(holder::check_claim(&node.signed_offer, &node.offer_string, &node_view).is_ok());
}

/// An opened offer's string and link carry its secret, so its `Debug` shows neither.
#[test]
fn debug_of_an_opened_offer_hides_the_secret() {
    let (master, events) = identity();
    let opened =
        holder::open_bot_offer(&master, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let secret = OfferString::parse(&opened.offer_string).unwrap().s;
    for shown in [format!("{opened:?}"), format!("{opened:#?}")] {
        assert!(shown.contains(&opened.signed_offer.offer.offer_id));
        for hidden in [&secret, &opened.offer_string, &opened.offer_link] {
            assert!(!shown.contains(hidden.as_str()));
        }
    }
}

type SignStep = fn(
    &MasterKey,
    &[Value],
    &SignedOffer,
    &ClaimView,
) -> Result<ad4m_identity_core::Event, holder::Failure>;

/// Both `add` steps check the offer they are handed against the log: a page may have kept it
/// somewhere since it opened it.
#[test]
fn an_add_is_signed_only_for_an_offer_the_master_signed() {
    let (master, events) = identity();
    let (stranger, other_events) = identity();
    let device = SigningKey::from_bytes(&[45; 32]);
    let store = "https://s.example";
    let node = holder::open_offer(&master, &events, store, NOW, &mut OsRng).unwrap();
    let bot = holder::open_bot_offer(&master, &events, store, NOW, &mut OsRng).unwrap();
    let steps: [(holder::Opened, OfferKind, SignStep, SignStep); 2] = [
        (node, OfferKind::Bot, holder::sign_add, holder::sign_bot_add),
        (bot, OfferKind::Node, holder::sign_bot_add, holder::sign_add),
    ];
    for (opened, other_kind, own_step, other_step) in steps {
        let view = claim_of(&opened, &device);
        let offer = &opened.signed_offer;
        let reason = |step: SignStep, master: &MasterKey, events: &[Value], offer: &SignedOffer| {
            step(master, events, offer, &view).unwrap_err().reason
        };
        assert!(own_step(&master, &events, offer, &view).is_ok());

        let mut changed = offer.clone();
        changed.offer.kind = other_kind;
        assert_eq!(reason(other_step, &master, &events, &changed), "signature");
        let mut other_signer = offer.clone();
        other_signer.by.key_id = "m1".into();
        assert_eq!(reason(own_step, &master, &events, &other_signer), "signer");
        assert_eq!(reason(own_step, &stranger, &events, offer), "NotMaster");
        assert_eq!(
            reason(own_step, &stranger, &other_events, offer),
            "wrong-chain"
        );
    }
}

/// The store takes an `add` for an offer opened before another device joined, so the step signs it.
#[test]
fn an_offer_opened_below_the_head_still_adds_its_key() {
    let (master, mut events) = identity();
    let open = |events: &[Value]| {
        holder::open_bot_offer(&master, events, "https://s.example", NOW, &mut OsRng).unwrap()
    };
    let (first, second) = (open(&events), open(&events));
    for (opened, seed) in [(first, 46), (second, 47)] {
        let device = SigningKey::from_bytes(&[seed; 32]);
        let view = claim_of(&opened, &device);
        let add = holder::sign_bot_add(&master, &events, &opened.signed_offer, &view).unwrap();
        events.push(serde_json::to_value(&add).unwrap());
        assert!(fold_json(&events).unwrap().state().is_bot(&device.key()));
    }
}

#[test]
fn a_claim_the_device_did_not_cosign_is_refused() {
    let (seed, events) = identity();
    let opened = holder::open_offer(&seed, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let device = SigningKey::from_bytes(&[42; 32]);
    let mut swapped = claim_of(&opened, &device);
    swapped.enc_key = x25519_multikey_of(&X25519Secret::random_from_rng(OsRng));
    assert_eq!(
        holder::check_claim(&opened.signed_offer, &opened.offer_string, &swapped)
            .unwrap_err()
            .reason,
        "cosig"
    );
    assert!(holder::sign_add(&seed, &events, &opened.signed_offer, &swapped).is_err());
    // A claim for an offer of another identity cannot be spent on this log.
    let (other_seed, other_events) = identity();
    let foreign = holder::open_offer(
        &other_seed,
        &other_events,
        "https://s.example",
        NOW,
        &mut OsRng,
    )
    .unwrap();
    let view = claim_of(&foreign, &device);
    let err = holder::sign_add(&seed, &events, &foreign.signed_offer, &view).unwrap_err();
    assert_eq!(err.reason, "wrong-chain");
}

#[test]
fn a_store_request_is_signed_by_the_current_master_at_the_head() {
    let (seed, events) = identity();
    let chain = fold_json(&events).unwrap();
    let header = holder::sign_store_request(
        &seed,
        &events,
        "did:key:z6MkStore",
        "GET",
        &format!("/v1/offers/{}", chain.id()),
        b"",
        NOW,
        &mut OsRng,
    )
    .unwrap();
    let bytes = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(header)
        .unwrap();
    let signed: SignedStoreRequest = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(signed.req.did, did_of(chain.id()));
    assert_eq!(signed.req.store, "did:key:z6MkStore");
    assert_eq!(signed.req.key_id, "m0");
    assert_eq!(signed.req.kel_seq, chain.head().seq);
    assert_eq!(signed.req.kel_hash, chain.head().hash);
    assert_eq!(signed.req.body_hash, ad4m_hash_chain::hash_bytes(b""));
    assert_eq!(
        signed.req.expires,
        NOW + ad4m_identity_core::requests::STORE_REQUEST_TTL_S
    );
    let master = chain.state().current_master().unwrap().sign.clone();
    let sig = ad4m_hash_chain::decode_proof_value(&signed.sig).unwrap();
    assert!(verify_signed(REQUEST_DOMAIN, &signed.req, &master, &sig));
}

#[test]
fn after_a_rotation_the_new_master_key_signs_and_the_old_one_does_not() {
    let (entropy, _) = holder::new_master(&mut OsRng).unwrap();
    let created = holder::create_log(&entropy[..]).unwrap();
    let old = created.master.clone();
    let events = events_json(&created.events);
    let s = words::seed(&words::from_entropy(&entropy));
    let chain = fold_json(&events).unwrap();
    let (_, salt) = words::next_commitment(&s, 1).unwrap();
    let m1 = words::master_key(&s, 1).unwrap();
    let (after, _) = words::next_commitment(&s, 2).unwrap();
    let rotate = build::rotate(&chain, &m1, &salt, Some(after), &[]).unwrap();
    let mut grown = events.clone();
    grown.push(serde_json::to_value(&rotate).unwrap());
    assert_eq!(
        holder::open_offer(&old, &grown, "https://s.example", NOW, &mut OsRng)
            .unwrap_err()
            .reason,
        "NotMaster"
    );
    // A restore from the words finds the new key.
    let new = holder::current_master(&entropy[..], &grown).unwrap();
    assert_eq!(new.index, 1);
    let opened = holder::open_offer(&new, &grown, "https://s.example", NOW, &mut OsRng).unwrap();
    assert_eq!(opened.signed_offer.by.key_id, "m1");
    let chain = fold_json(&grown).unwrap();
    assert_eq!(
        link::verify_offer(&opened.signed_offer, &chain, NOW),
        Ok(())
    );
}

fn web_statement(key: &str, client: Value, purpose: &str) -> Value {
    json!({
        "v": 1, "purpose": purpose, "scid": "did:scid:coasys:1:x", "key": key,
        "executor": "did:key:z6MkExecutor", "audience": "https://host.example",
        "challenge": "c-1", "client": client, "codeChallenge": "x".repeat(43),
        "app": { "appId": "app", "capabilities": [] }, "issuedAt": NOW,
    })
}

#[test]
fn the_master_signs_a_web_login_and_a_renewal_but_not_a_native_one() {
    let (held, _) = identity();
    let master = held.key();
    let web = json!({ "kind": "web", "origin": "https://coasys.id" });
    for purpose in ["login", "renew"] {
        let statement = web_statement(&master, web.clone(), purpose);
        let signed = holder::sign_web_login(&held, &statement).unwrap();
        assert_eq!(signed["statement"], statement);
        let sig = ad4m_hash_chain::decode_proof_value(signed["sig"].as_str().unwrap()).unwrap();
        assert!(verify_signed(SESSION_DOMAIN, &statement, &master, &sig));
    }
    let native = web_statement(&master, json!({ "kind": "native" }), "login");
    assert_eq!(
        holder::sign_web_login(&held, &native).unwrap_err().reason,
        "NotWeb"
    );
    let other = web_statement("z6MkNotHeld", web.clone(), "login");
    assert_eq!(
        holder::sign_web_login(&held, &other).unwrap_err().reason,
        "NotMaster"
    );
    let odd = web_statement(&master, web, "logout");
    assert_eq!(
        holder::sign_web_login(&held, &odd).unwrap_err().code,
        "malformed"
    );
}

#[test]
fn the_search_bound_covers_a_few_rotations() {
    const { assert!(MASTER_SEARCH >= 8) };
}

#[test]
fn an_offer_round_trips_as_the_json_the_site_posts() {
    let (seed, events) = identity();
    let opened = holder::open_offer(&seed, &events, "https://s.example", NOW, &mut OsRng).unwrap();
    let text = serde_json::to_string(&opened.signed_offer).unwrap();
    let back: SignedOffer = serde_json::from_str(&text).unwrap();
    assert_eq!(back, opened.signed_offer);
}
