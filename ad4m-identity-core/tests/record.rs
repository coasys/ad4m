//! The private details record: sealed to every device key without the bot mark and to the
//! recovery key, opened by each, refused by the rest; its JSON; the store's check.
#![cfg(feature = "build")]

mod common;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

use ad4m_identity_core::record::*;
use ad4m_identity_core::{x25519_multikey_of, Head, KelChain, KeyLife, Multikey, X25519Secret};
use common::*;
use ed25519_dalek::SigningKey;
use serde_json::json;

/// The store's head key in these tests.
fn store_key() -> SigningKey {
    sk("the identity store")
}

/// The store keys a reader trusts for signed heads.
fn stores() -> Vec<String> {
    vec![mk(&store_key())]
}

/// The store's clock when it accepted a write in these tests.
const ACCEPTED_AT: u64 = LINK_NOW;

/// The store's receipt for `s`, accepted when the log was `chain` (at its head).
fn receipt(s: &SealedRecord, chain: &KelChain) -> RecordReceipt {
    sign_receipt(chain.id(), s, &chain.head(), ACCEPTED_AT, &store_key()).unwrap()
}

/// A receipt the trusted store signs for `s` naming `seq`, with the hash `chain` holds there:
/// what a dishonest store signs to move a write in the log.
fn receipt_at(s: &SealedRecord, chain: &KelChain, seq: u64) -> RecordReceipt {
    let at = Head {
        seq,
        hash: chain.hash_at(seq).unwrap().clone(),
    };
    sign_receipt(chain.id(), s, &at, ACCEPTED_AT, &store_key()).unwrap()
}

/// [`open_record`] of `s` as a reader fetches it right after the store accepted it: with the
/// store's receipt at `chain`'s head.
fn open(
    s: &SealedRecord,
    chain: &KelChain,
    entry: &str,
    secret: &X25519Secret,
) -> Result<PrivateRecord, RecordError> {
    open_record(
        s,
        &receipt(s, chain),
        chain,
        &stores(),
        &mut Seen::default(),
        entry,
        secret,
    )
}

/// A record of `version` signed by d1.
fn sealed(log: &Log, version: u64, recovery: bool) -> SealedRecord {
    sealed_by(log, version, recovery, &dev(1))
}

/// A record of `version` signed by `signer`, with the fixture recovery key attested by the
/// log's current master when `recovery`.
fn sealed_by(log: &Log, version: u64, recovery: bool, signer: &SigningKey) -> SealedRecord {
    let recovery = recovery.then(|| attest(log, &x25519_multikey_of(&recovery_secret_fixture())));
    seal_record(
        &log.chain,
        version,
        &record_fixture(),
        recovery,
        signer,
        &mut TestRng::new(&format!("record {version}")),
    )
    .unwrap()
}

/// Version 1 by d1, with the record key and nonce the `seed` draws.
fn sealed_with_seed(log: &Log, seed: &str) -> SealedRecord {
    seal_record(
        &log.chain,
        1,
        &record_fixture(),
        None,
        &dev(1),
        &mut TestRng::new(seed),
    )
    .unwrap()
}

/// Signs `s` again with `key` after a test changed it, as a writer of the identity would.
fn resign(s: &mut SealedRecord, log: &Log, key: &SigningKey) {
    let bytes = envelope_signing_bytes(&scid(log), s).unwrap();
    s.sig =
        ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(key, &bytes));
}

/// `key` attested as the recovery key by the log's current master.
fn attest(log: &Log, key: &str) -> Recovery {
    attest_after(log, key, &Seen::default())
}

/// [`attest`] by a master that has opened a record with the marks `seen`.
fn attest_after(log: &Log, key: &str, seen: &Seen) -> Recovery {
    attest_recovery_key(&log.chain, key.to_string(), seen, &master(log.n)).unwrap()
}

fn scid(log: &Log) -> String {
    log.chain.state().scid.clone()
}

#[test]
fn the_record_is_wrapped_to_every_device_key_and_the_recovery_key_and_not_to_a_bot() {
    let log = devices_log();
    let s = sealed(&log, 1, true);
    let entries: Vec<&str> = s.wrapped.keys().map(String::as_str).collect();
    assert_eq!(entries, ["d1", "d2", "recovery"]);
    for (entry, secret) in [
        ("d1", enc_secret(1)),
        ("d2", enc_secret(2)),
        ("recovery", recovery_secret_fixture()),
    ] {
        assert_eq!(
            open(&s, &log.chain, entry, &secret),
            Ok(record_fixture()),
            "{entry}"
        );
    }
    // The bot key d3 has no entry, and its secret opens no other entry.
    assert_eq!(
        open(&s, &log.chain, "d3", &enc_secret(3)),
        Err(RecordError::NoEntry("d3".into()))
    );
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(3)),
        Err(RecordError::Open)
    );
    assert_eq!(
        check_sealed(&s, &log.chain),
        Ok(Writer::Device("d1".into()))
    );
}

/// A reader that holds its `enc` secret elsewhere (an executor's wallet) unwraps the record key
/// there and decrypts with the key alone; the key of one version opens no other, and the
/// envelope is still verified against the log first: a key does not make an unsigned or
/// re-signed-by-no-one envelope count.
#[test]
fn the_record_key_unwrapped_alone_decrypts_its_version_only() {
    let log = devices_log();
    let v1 = sealed(&log, 1, false);
    let key = unwrap_key(&v1.wrapped["d2"], &scid(&log), &enc_secret(2)).unwrap();
    let decrypt = |s: &SealedRecord, r: &RecordReceipt, seen: &mut Seen| {
        decrypt_record(s, r, &log.chain, &stores(), seen, &key)
    };
    let mut seen = Seen::default();
    assert_eq!(
        decrypt(&v1, &receipt(&v1, &log.chain), &mut seen),
        Ok(record_fixture())
    );
    // The marks of the record that opened.
    let marks = Seen {
        // The facts d1 and d2 signed in the fixture.
        holder_facts: [("d1".to_string(), 1), ("d2".to_string(), 1)].into(),
        ..Seen::of(&v1, &receipt(&v1, &log.chain))
    };
    assert_eq!(seen, marks);
    // A caller that read a later version refuses this one, as `open_record` does.
    let mut later = Seen {
        version: 2,
        ..Seen::default()
    };
    assert_eq!(
        decrypt(&v1, &receipt(&v1, &log.chain), &mut later),
        Err(RecordError::Rollback { version: 1, min: 2 })
    );
    assert_eq!(
        unwrap_key(&v1.wrapped["d2"], &scid(&log), &enc_secret(1)).map(|k| *k),
        Err(RecordError::Open)
    );
    // A record that does not open raises no mark.
    let v2 = sealed(&log, 2, false);
    assert_eq!(
        decrypt(&v2, &receipt(&v2, &log.chain), &mut seen),
        Err(RecordError::Open)
    );
    assert_eq!(seen, marks);
    let mut unsigned = v1.clone();
    unsigned.sig = String::new();
    // The store signed a receipt for each changed envelope, so the envelope check refuses it,
    // not a receipt for another envelope.
    assert_eq!(
        decrypt(
            &unsigned,
            &receipt(&unsigned, &log.chain),
            &mut Seen::default()
        ),
        Err(RecordError::Signature)
    );
    let mut renamed = v1.clone();
    renamed.signer = "d2".into();
    assert_eq!(
        decrypt(
            &renamed,
            &receipt(&renamed, &log.chain),
            &mut Seen::default()
        ),
        Err(RecordError::Signature)
    );
    // The unchanged envelope with its receipt still opens.
    assert_eq!(
        decrypt(&v1, &receipt(&v1, &log.chain), &mut Seen::default()),
        Ok(record_fixture())
    );
}

/// A writer whose key signs elsewhere (an app whose device key is in its executor's wallet)
/// seals without the signature, naming its key; the signature added later makes the same
/// envelope a device's write. Only the named key may sign it, and only a writer of the log
/// may be named.
#[test]
fn an_envelope_sealed_unsigned_counts_once_its_named_key_signs_it() {
    let log = devices_log();
    let mut s = seal_unsigned(
        &log.chain,
        1,
        &record_fixture(),
        None,
        "d1".into(),
        &mut TestRng::new("unsigned"),
    )
    .unwrap();
    assert!(s.sig.is_empty());
    assert!(check_sealed(&s, &log.chain).is_err());
    assert!(matches!(
        sign_envelope(&log.chain, &mut s.clone(), &dev(2)),
        Err(RecordError::Signer(_))
    ));
    sign_envelope(&log.chain, &mut s, &dev(1)).unwrap();
    assert_eq!(
        check_sealed(&s, &log.chain),
        Ok(Writer::Device("d1".into()))
    );
    assert_eq!(
        open(&s, &log.chain, "d2", &enc_secret(2)),
        Ok(record_fixture())
    );
    assert!(seal_unsigned(
        &log.chain,
        1,
        &record_fixture(),
        None,
        "d9".into(),
        &mut TestRng::new("unsigned"),
    )
    .is_err());
}

#[test]
fn a_revoked_device_cannot_open_the_next_version() {
    let mut log = devices_log();
    let v1 = sealed(&log, 1, true);
    log.revoke(&["d2"]);
    let v2 = sealed(&log, 2, true);
    let entries: Vec<&str> = v2.wrapped.keys().map(String::as_str).collect();
    assert_eq!(entries, ["d1", "recovery"]);
    // d2's wrap of version 1 holds the old record key, not the new one.
    let mut spliced = v2.clone();
    spliced
        .wrapped
        .insert("d2".into(), v1.wrapped["d2"].clone());
    resign(&mut spliced, &log, &dev(1));
    assert_eq!(
        open(&spliced, &log.chain, "d2", &enc_secret(2)),
        Err(RecordError::Open)
    );
    assert_eq!(
        open(&v2, &log.chain, "d1", &enc_secret(1)),
        Ok(record_fixture())
    );
}

/// The record key `wrap` holds for `secret`, opened here with HPKE directly.
fn record_key(log: &Log, wrap: &str, secret: &X25519Secret) -> Vec<u8> {
    use base64::Engine;
    use hpke::{aead::ChaCha20Poly1305, kdf::HkdfSha256, kem::X25519HkdfSha256};
    use hpke::{Deserializable, Kem, OpModeR};
    type Kx = X25519HkdfSha256;
    let bytes = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(wrap)
        .unwrap();
    let (enc, ciphertext) = bytes.split_at(32);
    let key = <Kx as Kem>::PrivateKey::from_bytes(&secret.to_bytes()).unwrap();
    let enc = <Kx as Kem>::EncappedKey::from_bytes(enc).unwrap();
    hpke::single_shot_open::<ChaCha20Poly1305, HkdfSha256, Kx>(
        &OpModeR::Base,
        &key,
        &enc,
        &wrap_info(&scid(log)),
        ciphertext,
        &[],
    )
    .unwrap()
}

#[test]
fn every_version_has_a_fresh_record_key_and_nonce() {
    let log = devices_log();
    let (a, b) = (sealed(&log, 1, false), sealed(&log, 2, false));
    assert_ne!(a.nonce, b.nonce);
    assert_ne!(a.wrapped["d1"], b.wrapped["d1"]);
    let (ka, kb) = (
        record_key(&log, &a.wrapped["d1"], &enc_secret(1)),
        record_key(&log, &b.wrapped["d1"], &enc_secret(1)),
    );
    assert_eq!(ka.len(), RECORD_KEY_LEN);
    assert_ne!(ka, kb);
    // One version wraps one record key to every reader.
    assert_eq!(ka, record_key(&log, &a.wrapped["d2"], &enc_secret(2)));
}

#[test]
fn a_ciphertext_moved_to_another_version_identity_or_recovery_key_does_not_open() {
    let log = devices_log();
    // Even signed again by a writer of the identity, the AAD binds the ciphertext.
    let mut s = sealed(&log, 1, false);
    s.version = 2;
    resign(&mut s, &log, &dev(1));
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Open)
    );
    let mut s = sealed(&log, 1, true);
    let other = attest(&log, &x25519_multikey_of(&enc_secret(9)));
    s.recovery_key = Some(other.key);
    s.recovery_attestation = Some(other.attestation);
    resign(&mut s, &log, &dev(1));
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Open)
    );
    // Another identity whose d1 is the same key: the signature names the scid.
    let s = sealed(&log, 1, false);
    let other = Log::new();
    assert_eq!(
        open(&s, &other.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signature)
    );
}

#[test]
fn a_version_past_the_safe_integers_is_refused_not_a_panic() {
    let log = devices_log();
    let mut s = sealed(&log, 1, false);
    let accepted = receipt(&s, &log.chain);
    s.version = 1 << 53;
    assert!(matches!(
        open_record(
            &s,
            &accepted,
            &log.chain,
            &stores(),
            &mut Seen::default(),
            "d1",
            &enc_secret(1)
        ),
        Err(RecordError::Malformed(_))
    ));
    assert!(matches!(
        RecordReceipt::unsigned(&scid(&log), &s, &log.chain.head(), ACCEPTED_AT, "did:key:z"),
        Err(RecordError::Malformed(_))
    ));
    assert!(matches!(
        seal_record(
            &log.chain,
            1 << 53,
            &record_fixture(),
            None,
            &dev(1),
            &mut TestRng::new("big")
        ),
        Err(RecordError::Malformed(_))
    ));
}

#[test]
fn a_tampered_ciphertext_does_not_open() {
    let log = devices_log();
    let mut s = sealed(&log, 1, false);
    let mut bytes = s.ciphertext.into_bytes();
    bytes[3] = if bytes[3] == b'A' { b'B' } else { b'A' };
    s.ciphertext = String::from_utf8(bytes).unwrap();
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signature)
    );
    resign(&mut s, &log, &dev(1));
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Open)
    );
}

#[test]
fn a_record_without_a_recovery_key_has_no_recovery_entry() {
    let log = devices_log();
    let s = sealed(&log, 1, false);
    assert_eq!(s.recovery_key, None);
    assert!(!s.wrapped.contains_key(RECOVERY_ENTRY));
    let value = serde_json::to_value(&s).unwrap();
    assert!(value.get("recoveryKey").is_none());
    assert_eq!(serde_json::from_value::<SealedRecord>(value).unwrap(), s);
    // A later write that sets the recovery key wraps to it.
    let s = sealed(&log, 2, true);
    assert!(s.wrapped.contains_key(RECOVERY_ENTRY));
}

#[test]
fn the_store_refuses_a_record_not_wrapped_to_exactly_the_logs_readers() {
    let mut log = devices_log();
    let v1 = sealed(&log, 1, true);
    // A key added since: d4 is missing.
    log.add_key(sealable_device(4, KeyLife::Standing));
    assert!(matches!(
        check_sealed(&v1, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
    // A revoked key still wrapped.
    let mut log = devices_log();
    log.revoke(&["d2"]);
    assert!(matches!(
        check_sealed(&v1, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
    // A bot key wrapped.
    let log = devices_log();
    let mut with_bot = sealed(&log, 1, true);
    with_bot
        .wrapped
        .insert("d3".into(), with_bot.wrapped["d1"].clone());
    resign(&mut with_bot, &log, &dev(1));
    assert!(matches!(
        check_sealed(&with_bot, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
    // A recovery entry without a recovery key, and the reverse.
    let mut no_key = sealed(&log, 1, true);
    no_key.recovery_key = None;
    no_key.recovery_attestation = None;
    resign(&mut no_key, &log, &dev(1));
    assert!(matches!(
        check_sealed(&no_key, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
    let mut no_entry = sealed(&log, 1, true);
    no_entry.wrapped.remove(RECOVERY_ENTRY);
    resign(&mut no_entry, &log, &dev(1));
    assert!(matches!(
        check_sealed(&no_entry, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
}

#[test]
fn the_store_refuses_a_malformed_record() {
    let log = devices_log();
    let good = sealed(&log, 1, true);
    let mut bad = good.clone();
    bad.nonce = "short".into();
    assert!(matches!(
        check_sealed(&bad, &log.chain),
        Err(RecordError::Malformed(_))
    ));
    let mut bad = good.clone();
    bad.ciphertext = "not base64!".into();
    assert!(matches!(
        check_sealed(&bad, &log.chain),
        Err(RecordError::Malformed(_))
    ));
    let mut bad = good.clone();
    bad.recovery_key = Some(mk(&dev(1)));
    assert!(matches!(
        check_sealed(&bad, &log.chain),
        Err(RecordError::Malformed(_))
    ));
    let mut bad = good;
    bad.version = 1 << 53;
    assert!(matches!(
        check_sealed(&bad, &log.chain),
        Err(RecordError::Malformed(_))
    ));
}

#[test]
fn the_store_refuses_a_ciphertext_or_wrap_a_reader_cannot_decode() {
    use base64::Engine;
    let log = devices_log();
    let good = sealed(&log, 1, true);
    let b64 = |n: usize| base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(vec![7u8; n]);
    let refused = |edit: &dyn Fn(&mut SealedRecord)| {
        let mut bad = good.clone();
        edit(&mut bad);
        resign(&mut bad, &log, &dev(1));
        assert!(
            matches!(
                check_sealed(&bad, &log.chain),
                Err(RecordError::Malformed(_))
            ),
            "{bad:?}"
        );
    };
    // One symbol is in the alphabet and decodes to nothing.
    refused(&|s| s.ciphertext = "A".into());
    refused(&|s| s.wrapped.insert("d1".into(), "A".into()).map(drop).unwrap());
    refused(&|s| {
        s.wrapped
            .insert("recovery".into(), "A".into())
            .map(drop)
            .unwrap()
    });
    // Decodable, but not the length of a seal.
    refused(&|s| s.ciphertext = b64(16));
    refused(&|s| s.wrapped.insert("d2".into(), b64(79)).map(drop).unwrap());
    refused(&|s| s.wrapped.insert("d2".into(), b64(81)).map(drop).unwrap());
    // A well-formed ciphertext and wraps of the right lengths pass, though the store cannot open
    // them.
    let mut fine = good.clone();
    fine.ciphertext = b64(17);
    fine.wrapped.insert("d2".into(), b64(80));
    resign(&mut fine, &log, &dev(1));
    assert_eq!(
        check_sealed(&fine, &log.chain),
        Ok(Writer::Device("d1".into()))
    );
}

#[test]
fn a_record_with_no_reader_is_refused_and_a_recovery_only_one_is_not() {
    let mut log = Log::new();
    log.revoke(&["d1"]);
    let master_key = master(log.n);
    let seal_as_master = |recovery: Option<Recovery>| {
        seal_record(
            &log.chain,
            1,
            &record_fixture(),
            recovery,
            &master_key,
            &mut TestRng::new("no reader"),
        )
    };
    // No standing device and no recovery key: nobody could open it.
    assert!(matches!(seal_as_master(None), Err(RecordError::Wrapped(_))));
    // The same envelope with the master's attested recovery key opens with it.
    let recovery = attest(&log, &x25519_multikey_of(&recovery_secret_fixture()));
    let only = seal_as_master(Some(recovery)).unwrap();
    let entries: Vec<&str> = only.wrapped.keys().map(String::as_str).collect();
    assert_eq!(entries, [RECOVERY_ENTRY]);
    assert_eq!(
        check_sealed(&only, &log.chain),
        Ok(Writer::Master("m0".into()))
    );
    assert_eq!(
        open(
            &only,
            &log.chain,
            RECOVERY_ENTRY,
            &recovery_secret_fixture()
        ),
        Ok(record_fixture())
    );
    // The store refuses the envelope that drops it: signed, and wrapped to no one.
    let mut empty = only.clone();
    empty.wrapped.clear();
    empty.recovery_key = None;
    empty.recovery_attestation = None;
    resign(&mut empty, &log, &master_key);
    assert!(matches!(
        check_sealed(&empty, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
}

#[test]
fn a_log_admits_each_enc_once_for_good() {
    let refused = |log: &Log, n: u32, life: KeyLife, enc: &Multikey| {
        let mut key = sealable_device(n, life);
        key.enc = enc.clone();
        let mut event =
            ad4m_identity_core::build::add_unsigned(&log.chain, key, "offer-1", "z3coSig").unwrap();
        let id = log.chain.state().current_master().unwrap().id.clone();
        sign(&mut event, &id, &master(log.n));
        assert_eq!(
            log.try_push(&event).unwrap_err(),
            ad4m_hash_chain::ChainError::Policy(ad4m_identity_core::FoldError::DuplicateKey(
                enc.clone()
            ))
        );
    };
    let mut log = devices_log();
    let d1_enc = x25519_multikey_of(&enc_secret(1));
    // A standing key's enc: refused for a device key and for a bot key.
    refused(&log, 4, KeyLife::Standing, &d1_enc);
    refused(&log, 4, KeyLife::Bot, &d1_enc);
    // A fresh enc key is admitted.
    let fresh = sealable_device(4, KeyLife::Standing);
    let fresh_enc = fresh.enc.clone();
    log.add_key(fresh);
    let fresh_id = log
        .chain
        .state()
        .key_id_of(&sealable_device(4, KeyLife::Standing).sign)
        .unwrap()
        .to_string();
    // An ended key's enc stays refused: its holder may still have the X25519 secret, whether
    // the key was unlinked or revoked. A device linked again makes a new enc.
    log.unlink("d1");
    refused(&log, 5, KeyLife::Standing, &d1_enc);
    log.revoke(&[&fresh_id]);
    refused(&log, 5, KeyLife::Standing, &fresh_enc);
}

#[test]
fn a_device_linked_again_with_a_fresh_enc_reads_and_writes_the_next_version() {
    let mut log = devices_log();
    sealed(&log, 1, true);
    // d2 is unlinked, and the same computer links again as d4 with a new enc.
    log.unlink("d2");
    log.add_key(sealable_device(4, KeyLife::Standing));
    for (version, signer, writer) in [(2, dev(1), "d1"), (3, dev(4), "d4")] {
        let s = sealed_by(&log, version, true, &signer);
        let entries: Vec<&str> = s.wrapped.keys().map(String::as_str).collect();
        assert_eq!(entries, ["d1", "d4", "recovery"]);
        assert_eq!(
            check_sealed(&s, &log.chain),
            Ok(Writer::Device(writer.into()))
        );
        assert_eq!(
            open(&s, &log.chain, "d4", &enc_secret(4)),
            Ok(record_fixture())
        );
        // The unlinked key's secret opens no entry of it.
        assert_eq!(
            open(&s, &log.chain, "d2", &enc_secret(2)),
            Err(RecordError::NoEntry("d2".into()))
        );
    }
}

#[test]
fn a_small_order_enc_or_recovery_key_is_refused_wherever_a_record_would_be_wrapped_to_it() {
    use ad4m_identity_core::{encode_x25519_multikey, is_usable_x25519_multikey};
    // The all-zero point and the order-8 point give every sender one shared secret.
    let mut order_eight = [0u8; 32];
    order_eight[0] = 1;
    let weak = [
        encode_x25519_multikey(&[0u8; 32]),
        encode_x25519_multikey(&order_eight),
    ];
    assert!(is_usable_x25519_multikey(&x25519_multikey_of(&enc_secret(
        1
    ))));
    let log = devices_log();
    for enc in &weak {
        assert!(!is_usable_x25519_multikey(enc));
        // The log does not admit a device key with it.
        let mut key = sealable_device(4, KeyLife::Standing);
        key.enc = enc.clone();
        let mut event =
            ad4m_identity_core::build::add_unsigned(&log.chain, key, "offer-1", "z3coSig").unwrap();
        let id = log.chain.state().current_master().unwrap().id.clone();
        sign(&mut event, &id, &master(log.n));
        assert_eq!(
            log.try_push(&event).unwrap_err(),
            ad4m_hash_chain::ChainError::Policy(ad4m_identity_core::FoldError::UnsupportedKeyType)
        );
        // The master does not attest it as the recovery key.
        assert!(matches!(
            attest_recovery_key(&log.chain, enc.clone(), &Seen::default(), &master(log.n)),
            Err(RecordError::Malformed(_))
        ));
    }
}

#[test]
fn a_non_canonical_enc_or_recovery_key_is_refused_wherever_a_record_would_be_wrapped_to_it() {
    use ad4m_identity_core::{decode_x25519_multikey, encode_x25519_multikey};
    let log = devices_log();
    // d1's key with the top bit set: another text, the same key to X25519.
    let mut bytes = decode_x25519_multikey(&x25519_multikey_of(&enc_secret(1))).unwrap();
    bytes[31] |= 0x80;
    let twin = encode_x25519_multikey(&bytes);
    let mut key = sealable_device(4, KeyLife::Standing);
    key.enc = twin.clone();
    let mut event =
        ad4m_identity_core::build::add_unsigned(&log.chain, key, "offer-1", "z3coSig").unwrap();
    let id = log.chain.state().current_master().unwrap().id.clone();
    sign(&mut event, &id, &master(log.n));
    assert_eq!(
        log.try_push(&event).unwrap_err(),
        ad4m_hash_chain::ChainError::Policy(ad4m_identity_core::FoldError::UnsupportedKeyType)
    );
    assert!(matches!(
        attest_recovery_key(&log.chain, twin, &Seen::default(), &master(log.n)),
        Err(RecordError::Malformed(_))
    ));
}

#[test]
fn the_recovery_key_is_no_enc_the_log_ever_held() {
    let mut log = devices_log();
    let refused = |log: &Log, n: u32| {
        let recovery = attest(log, &x25519_multikey_of(&enc_secret(n)));
        let err = seal_record(
            &log.chain,
            1,
            &record_fixture(),
            Some(recovery),
            &master(log.n),
            &mut TestRng::new("recovery enc"),
        )
        .unwrap_err();
        assert_eq!(
            err,
            RecordError::Wrapped(format!("recovery and d{n} share one enc key"))
        );
    };
    // A standing device's enc, and a bot's.
    refused(&log, 2);
    refused(&log, 3);
    // An ended key's enc: its holder may still have the secret.
    log.revoke(&["d2"]);
    refused(&log, 2);
    log.unlink("d1");
    refused(&log, 1);
    // The record now has no device reader: a recovery key of its own is taken, a logged one not.
    sealed_by(&log, 1, true, &master(log.n));
}

/// `s` with `record` as its plaintext, under its own record key, signed again by d1: what a
/// writer that skips [`seal_record`]'s checks can make.
fn with_plaintext(s: &SealedRecord, log: &Log, record: &PrivateRecord) -> SealedRecord {
    use base64::Engine;
    use chacha20poly1305::aead::{Aead, KeyInit, Payload};
    use chacha20poly1305::XChaCha20Poly1305;

    let key = record_key(log, &s.wrapped["d1"], &enc_secret(1));
    let aad = record_aad(&scid(log), s.version, None, &s.key_hash).unwrap();
    let nonce = bs58::decode(&s.nonce).into_vec().unwrap();
    let ciphertext = XChaCha20Poly1305::new(key.as_slice().into())
        .encrypt(
            nonce.as_slice().into(),
            Payload {
                msg: &serde_json::to_vec(record).unwrap(),
                aad: &aad,
            },
        )
        .unwrap();
    let mut out = s.clone();
    out.ciphertext = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(ciphertext);
    resign(&mut out, log, &dev(1));
    out
}

#[test]
fn a_record_names_an_operator_only_by_its_bare_did() {
    let log = devices_log();
    let operated_by = |operator: &str| {
        let mut record = record_fixture();
        record.devices.get_mut("d1").unwrap().operator = Some(operator.into());
        record
    };
    let seal = |record: &PrivateRecord| {
        seal_record(
            &log.chain,
            1,
            record,
            None,
            &dev(1),
            &mut TestRng::new("operator"),
        )
    };
    let bare = ad4m_identity_core::did_of(&scid(&log));
    let good = seal(&operated_by(&bare)).unwrap();
    assert_eq!(
        open(&good, &log.chain, "d1", &enc_secret(1)),
        Ok(operated_by(&bare))
    );
    for operator in [
        format!("{bare}?src=https://store.example"),
        format!("{bare}#d1"),
        format!("did:key:{}", mk(&dev(1))),
        String::new(),
    ] {
        let record = operated_by(&operator);
        assert!(
            matches!(seal(&record), Err(RecordError::Malformed(_))),
            "sealed {operator:?}"
        );
        assert!(
            matches!(
                open(
                    &with_plaintext(&good, &log, &record),
                    &log.chain,
                    "d1",
                    &enc_secret(1)
                ),
                Err(RecordError::Malformed(_))
            ),
            "opened {operator:?}"
        );
    }
}

#[test]
fn a_record_too_large_for_a_store_is_refused_at_sealing_with_its_size() {
    let log = Log::new();
    let mut record = record_fixture();
    record.devices.get_mut("d1").unwrap().name = "x".repeat(70_000);
    let err = seal_record(
        &log.chain,
        1,
        &record,
        None,
        &dev(1),
        &mut TestRng::new("too large"),
    )
    .unwrap_err();
    assert!(
        matches!(err, RecordError::TooLarge { size, .. } if size > ad4m_identity_core::EVENT_MAX_BYTES),
        "{err}"
    );
    assert_eq!(err.name(), "too-large");
    // The ordinary record fits.
    assert!(seal_record(
        &log.chain,
        1,
        &record_fixture(),
        None,
        &dev(1),
        &mut TestRng::new("fits"),
    )
    .is_ok());
}

/// A log replayed as stored, whose `d1` and `d2` share the `enc` of `d1`: a log the rule that
/// admits one `enc` per key never admitted.
#[cfg(feature = "stored-fold")]
fn shared_enc_log() -> Log {
    let mut shared = sealable_device(2, KeyLife::Standing);
    shared.enc = x25519_multikey_of(&enc_secret(1));
    let event = incept_event(vec![sealable_device(1, KeyLife::Standing), shared]);
    let chain = ad4m_identity_core::fold_stored(std::slice::from_ref(&event)).unwrap();
    Log {
        events: vec![event],
        chain,
        n: 0,
    }
}

#[cfg(feature = "stored-fold")]
#[test]
fn a_log_that_shares_an_enc_key_takes_no_record_until_every_sharing_key_is_replaced() {
    let mut log = shared_enc_log();
    let write = |log: &Log| {
        seal_record(
            &log.chain,
            1,
            &record_fixture(),
            None,
            &dev(1),
            &mut TestRng::new("shared"),
        )
    };
    assert!(matches!(write(&log), Err(RecordError::Wrapped(_))));
    // The store refuses an envelope wrapped to both, though it is signed by a writer of the log.
    let donor = sealed(&devices_log(), 1, false);
    let mut both = donor.clone();
    both.wrapped.remove("d3");
    resign(&mut both, &log, &dev(1));
    assert!(matches!(
        check_sealed(&both, &log.chain),
        Err(RecordError::Wrapped(_))
    ));
    // Revoking one of the two leaves the other on a key its revoked twin holds.
    log.revoke(&["d2"]);
    assert!(matches!(write(&log), Err(RecordError::Wrapped(_))));
    // Revoking both and linking a device with a fresh key lets the record through again.
    log.revoke(&["d1"]);
    log.add_key(sealable_device(3, KeyLife::Standing));
    let s = seal_record(
        &log.chain,
        1,
        &record_fixture(),
        None,
        &dev(3),
        &mut TestRng::new("replaced"),
    )
    .unwrap();
    assert_eq!(
        s.wrapped.keys().map(String::as_str).collect::<Vec<_>>(),
        ["d3"]
    );
    assert_eq!(
        check_sealed(&s, &log.chain),
        Ok(Writer::Device("d3".into()))
    );
}

// ----- the writer's signature -----

#[test]
fn a_forged_envelope_is_refused_by_the_reader_and_the_store() {
    let log = devices_log();
    let good = sealed(&log, 1, true);
    // No signature.
    let mut forged = good.clone();
    forged.sig = String::new();
    assert_eq!(
        open(&forged, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signature)
    );
    assert_eq!(
        check_sealed(&forged, &log.chain),
        Err(RecordError::Signature)
    );
    // Signed by a key outside the log, naming d1.
    let mut forged = good.clone();
    resign(&mut forged, &log, &sk("a hostile store"));
    assert_eq!(
        open(&forged, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signature)
    );
    assert_eq!(
        check_sealed(&forged, &log.chain),
        Err(RecordError::Signature)
    );
    // Naming a key the log does not hold.
    let mut forged = good.clone();
    forged.signer = "d9".into();
    assert_eq!(
        open(&forged, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signer("d9".into()))
    );
    assert_eq!(
        check_sealed(&forged, &log.chain),
        Err(RecordError::Signer("d9".into()))
    );
}

#[test]
fn every_field_of_the_envelope_is_signed() {
    let log = devices_log();
    let good = sealed(&log, 1, true);
    type Change = Box<dyn Fn(&mut SealedRecord)>;
    let changes: Vec<(&str, Change)> = vec![
        ("version", Box::new(|s| s.version = 2)),
        (
            "wrapped",
            Box::new(|s| {
                let d2 = s.wrapped["d2"].clone();
                s.wrapped.insert("d1".into(), d2);
            }),
        ),
        (
            "recoveryKey",
            Box::new(|s| s.recovery_key = Some(x25519_multikey_of(&enc_secret(9)))),
        ),
        (
            "recoveryAttestation",
            Box::new(|s| s.recovery_attestation.as_mut().unwrap().sig.push('1')),
        ),
        (
            "nonce",
            Box::new(|s| s.nonce = bs58::encode([7u8; 24]).into_string()),
        ),
        (
            "ciphertext",
            // Another first character: the same length, so still base64url.
            Box::new(|s| {
                let other = if s.ciphertext.starts_with('A') {
                    "B"
                } else {
                    "A"
                };
                s.ciphertext.replace_range(..1, other);
            }),
        ),
        ("signer", Box::new(|s| s.signer = "d2".into())),
    ];
    for (field, change) in changes {
        let mut s = good.clone();
        change(&mut s);
        assert_eq!(
            open(&s, &log.chain, "d2", &enc_secret(2)),
            Err(RecordError::Signature),
            "{field}"
        );
        assert_eq!(
            check_sealed(&s, &log.chain),
            Err(RecordError::Signature),
            "{field}"
        );
    }
}

#[test]
fn a_swapped_recovery_key_is_refused() {
    // A store swaps in its own recovery key, keeping the writer's signature over the original.
    let log = devices_log();
    let mut s = sealed(&log, 1, true);
    let store_key = X25519Secret::from([7u8; 32]);
    s.recovery_key = Some(x25519_multikey_of(&store_key));
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signature)
    );
    assert_eq!(check_sealed(&s, &log.chain), Err(RecordError::Signature));
}

#[test]
fn a_revoked_or_bot_device_cannot_sign_a_record() {
    let mut log = devices_log();
    let by_d2 = sealed_by(&log, 1, false, &dev(2));
    let accepted = receipt(&by_d2, &log.chain);
    assert_eq!(
        open(&by_d2, &log.chain, "d1", &enc_secret(1)),
        Ok(record_fixture())
    );
    log.revoke(&["d2"]);
    // The envelope d2 wrote before its revocation still opens for d1 with the store's receipt
    // from before the revocation; a receipt naming a seq at or after it does not.
    assert_eq!(
        open_record(
            &by_d2,
            &accepted,
            &log.chain,
            &stores(),
            &mut Seen::default(),
            "d1",
            &enc_secret(1)
        ),
        Ok(record_fixture())
    );
    assert_eq!(
        open(&by_d2, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signer("d2".into()))
    );
    // The store refuses it as a new write.
    assert_eq!(
        check_sealed(&by_d2, &log.chain),
        Err(RecordError::Signer("d2".into()))
    );
    // Nor can it write a new one.
    assert_eq!(
        seal_record(
            &log.chain,
            2,
            &record_fixture(),
            None,
            &dev(2),
            &mut TestRng::new("revoked")
        ),
        Err(RecordError::Signer("d2".into()))
    );
    // The bot key d3 neither seals nor signs one.
    assert_eq!(
        seal_record(
            &log.chain,
            2,
            &record_fixture(),
            None,
            &dev(3),
            &mut TestRng::new("bot")
        ),
        Err(RecordError::Signer("d3".into()))
    );
    let mut by_bot = sealed(&log, 2, false);
    by_bot.signer = "d3".into();
    resign(&mut by_bot, &log, &dev(3));
    assert_eq!(
        open(&by_bot, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signer("d3".into()))
    );
    // A key the log does not hold cannot seal.
    assert!(matches!(
        seal_record(
            &log.chain,
            2,
            &record_fixture(),
            None,
            &sk("stranger"),
            &mut TestRng::new("stranger")
        ),
        Err(RecordError::Signer(_))
    ));
}

#[test]
fn the_current_master_signs_a_record_and_a_rotated_out_one_does_not() {
    let mut log = devices_log();
    let by_master = sealed_by(&log, 1, true, &master(log.n));
    assert_eq!(by_master.signer, "m0");
    assert_eq!(
        check_sealed(&by_master, &log.chain),
        Ok(Writer::Master("m0".into()))
    );
    let accepted = receipt(&by_master, &log.chain);
    assert_eq!(
        open(&by_master, &log.chain, "d2", &enc_secret(2)),
        Ok(record_fixture())
    );
    log.rotate(&[], false);
    // The record m0 wrote before the rotation still opens with the receipt from then; m0 can
    // neither write a new one nor pass a receipt from after the rotation.
    assert_eq!(
        open_record(
            &by_master,
            &accepted,
            &log.chain,
            &stores(),
            &mut Seen::default(),
            "d2",
            &enc_secret(2)
        ),
        Ok(record_fixture())
    );
    assert_eq!(
        open(&by_master, &log.chain, "d2", &enc_secret(2)),
        Err(RecordError::Signer("m0".into()))
    );
    assert_eq!(
        check_sealed(&by_master, &log.chain),
        Err(RecordError::Signer("m0".into()))
    );
    assert_eq!(
        seal_record(
            &log.chain,
            2,
            &record_fixture(),
            None,
            &master(0),
            &mut TestRng::new("old master")
        ),
        Err(RecordError::Signer("m0".into()))
    );
    let by_new = sealed_by(&log, 2, false, &master(log.n));
    assert_eq!(
        check_sealed(&by_new, &log.chain),
        Ok(Writer::Master("m1".into()))
    );
}

// ----- the recovery key's attestation -----

/// `s` carrying `key` with `attestation`, signed again by d1 (as a device that forged them).
fn with_recovery(
    log: &Log,
    s: &SealedRecord,
    key: &str,
    attestation: RecoveryAttestation,
) -> SealedRecord {
    let mut s = s.clone();
    s.recovery_key = Some(key.to_string());
    s.recovery_attestation = Some(attestation);
    resign(&mut s, log, &dev(1));
    s
}

/// An attestation of `key` by `signer` under the id `key_id`.
fn attestation_by(log: &Log, key: &str, key_id: &str, signer: &SigningKey) -> RecoveryAttestation {
    let bytes = attestation_signing_bytes(&scid(log), key, key_id, 1).unwrap();
    RecoveryAttestation {
        key_id: key_id.into(),
        n: 1,
        sig: ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
            signer, &bytes,
        )),
    }
}

#[test]
fn a_recovery_key_counts_only_with_the_current_masters_attestation() {
    let log = devices_log();
    let key = x25519_multikey_of(&recovery_secret_fixture());
    let good = sealed(&log, 1, true);
    let attested = recovery_of(&good, &log.chain).unwrap();
    assert_eq!(attested.key, key);
    assert_eq!(attested.attestation.key_id, "m0");
    assert_eq!(
        check_sealed(&good, &log.chain),
        Ok(Writer::Device("d1".into()))
    );

    // A recovery key with no attestation, or an attestation with no key: malformed.
    let mut bare = good.clone();
    bare.recovery_attestation = None;
    resign(&mut bare, &log, &dev(1));
    let mut orphan = sealed(&log, 1, false);
    orphan.recovery_attestation = Some(attested.attestation.clone());
    resign(&mut orphan, &log, &dev(1));
    for s in [&bare, &orphan] {
        assert!(matches!(
            check_sealed(s, &log.chain),
            Err(RecordError::Malformed(_))
        ));
        assert!(matches!(
            open(s, &log.chain, "d1", &enc_secret(1)),
            Err(RecordError::Malformed(_))
        ));
        assert_eq!(recovery_of(s, &log.chain), None);
    }

    // A device attests a key of its own choosing, under its id or the master's: refused by the
    // store and the reader, and it does not count.
    for key_id in ["d1", "m0"] {
        let forged = with_recovery(
            &log,
            &good,
            &key,
            attestation_by(&log, &key, key_id, &dev(1)),
        );
        assert!(
            matches!(
                check_sealed(&forged, &log.chain),
                Err(RecordError::Attestation(_))
            ),
            "{key_id}"
        );
        assert!(
            matches!(
                open(&forged, &log.chain, "d1", &enc_secret(1)),
                Err(RecordError::Attestation(_))
            ),
            "{key_id}"
        );
        assert_eq!(recovery_of(&forged, &log.chain), None, "{key_id}");
    }
    // The master's attestation of one key carried with another.
    let other = x25519_multikey_of(&enc_secret(9));
    let moved = with_recovery(&log, &good, &other, attested.attestation.clone());
    assert!(matches!(
        check_sealed(&moved, &log.chain),
        Err(RecordError::Attestation(_))
    ));
    assert!(matches!(
        open(&moved, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Attestation(_))
    ));
    // The attestation names the identity: another identity's master does not attest this one.
    let stranger = Log::new();
    let elsewhere = attestation_by(&stranger, &key, "m0", &master(0));
    assert!(matches!(
        check_sealed(&with_recovery(&log, &good, &key, elsewhere), &log.chain),
        Err(RecordError::Attestation(_))
    ));

    // A writer cannot seal a key the current master did not attest, and only the current master
    // attests.
    let unattested = Recovery {
        key: other.clone(),
        attestation: attested.attestation.clone(),
    };
    assert!(matches!(
        seal_record(
            &log.chain,
            1,
            &record_fixture(),
            Some(unattested),
            &dev(1),
            &mut TestRng::new("unattested")
        ),
        Err(RecordError::Attestation(_))
    ));
    assert!(matches!(
        attest_recovery_key(&log.chain, other.clone(), &Seen::default(), &dev(1)),
        Err(RecordError::Attestation(_))
    ));
    assert!(matches!(
        attest_recovery_key(&log.chain, mk(&dev(1)), &Seen::default(), &master(0)),
        Err(RecordError::Malformed(_))
    ));
}

#[test]
fn the_master_replaces_the_recovery_key_and_a_device_copies_it() {
    let log = devices_log();
    let v1 = sealed(&log, 1, true);
    // A device writer copies what counts, unchanged.
    let copied = recovery_of(&v1, &log.chain);
    let v2 = seal_record(
        &log.chain,
        2,
        &record_fixture(),
        copied.clone(),
        &dev(2),
        &mut TestRng::new("copy"),
    )
    .unwrap();
    assert_eq!(recovery_of(&v2, &log.chain), copied);
    assert_eq!(v2.recovery_attestation, v1.recovery_attestation);
    // The master corrects it to another key.
    let replaced = attest(&log, &x25519_multikey_of(&enc_secret(9)));
    let v3 = seal_record(
        &log.chain,
        3,
        &record_fixture(),
        Some(replaced.clone()),
        &master(0),
        &mut TestRng::new("correct"),
    )
    .unwrap();
    assert_eq!(
        check_sealed(&v3, &log.chain),
        Ok(Writer::Master("m0".into()))
    );
    assert_eq!(recovery_of(&v3, &log.chain), Some(replaced));
    assert_eq!(
        open(&v3, &log.chain, RECOVERY_ENTRY, &enc_secret(9)),
        Ok(record_fixture())
    );
}

#[test]
fn after_a_rotation_the_old_masters_attestation_no_longer_counts() {
    let mut log = devices_log();
    let v1 = sealed(&log, 1, true);
    let old = recovery_of(&v1, &log.chain).unwrap();
    let before = log.chain.clone();
    log.rotate(&[], false);
    // The record d1 wrote still opens (with the receipt the store gave it then), but its
    // recovery key no longer counts, the store refuses it, and a writer cannot seal it again.
    assert_eq!(
        open_record(
            &v1,
            &receipt(&v1, &before),
            &log.chain,
            &stores(),
            &mut Seen::default(),
            "d1",
            &enc_secret(1)
        ),
        Ok(record_fixture())
    );
    assert_eq!(recovery_of(&v1, &log.chain), None);
    assert!(matches!(
        check_sealed(&v1, &log.chain),
        Err(RecordError::Attestation(_))
    ));
    assert!(matches!(
        seal_record(
            &log.chain,
            2,
            &record_fixture(),
            Some(old.clone()),
            &dev(1),
            &mut TestRng::new("stale")
        ),
        Err(RecordError::Attestation(_))
    ));
    // A device writer drops it; the new master attests it again.
    let v2 = sealed_by(&log, 2, false, &dev(1));
    assert_eq!(
        check_sealed(&v2, &log.chain),
        Ok(Writer::Device("d1".into()))
    );
    let again = attest(&log, &old.key);
    assert_eq!(again.attestation.key_id, "m1");
    let v3 = seal_record(
        &log.chain,
        3,
        &record_fixture(),
        Some(again.clone()),
        &master(log.n),
        &mut TestRng::new("again"),
    )
    .unwrap();
    assert_eq!(
        check_sealed(&v3, &log.chain),
        Ok(Writer::Master("m1".into()))
    );
    assert_eq!(recovery_of(&v3, &log.chain), Some(again));
}

#[test]
fn the_record_has_no_preferences_field() {
    let mut value = serde_json::to_value(record_fixture()).unwrap();
    value["preferences"] = json!({"theme": "dark"});
    assert!(serde_json::from_value::<PrivateRecord>(value).is_err());
}

#[test]
fn a_pending_revocation_carries_a_known_reason() {
    let value = serde_json::to_value(record_fixture()).unwrap();
    assert_eq!(value["pendingRevocations"][0]["reason"], "account-deleted");
    assert_eq!(
        serde_json::from_value::<PrivateRecord>(value.clone()).unwrap(),
        record_fixture()
    );
    let mut value = value;
    value["pendingRevocations"][0]["reason"] = "lost".into();
    assert!(serde_json::from_value::<PrivateRecord>(value).is_err());
    assert_eq!(
        serde_json::to_value(RevocationReason::LeftHost).unwrap(),
        "left-host"
    );
}

#[test]
fn holds_master_is_false_offered_or_true() {
    for (holds, wire) in [
        (HoldsMaster::No, json!(false)),
        (HoldsMaster::Offered, json!("offered")),
        (HoldsMaster::Yes, json!(true)),
    ] {
        assert_eq!(serde_json::to_value(holds).unwrap(), wire);
        assert_eq!(serde_json::from_value::<HoldsMaster>(wire).unwrap(), holds);
    }
    assert!(serde_json::from_value::<HoldsMaster>(json!("yes")).is_err());
    assert!(serde_json::from_value::<HoldsMaster>(json!(1)).is_err());
}

/// Only a device's own signature says that it keeps the master key: a fact another key signed,
/// one made for another identity or device, one whose words were changed, or none, says nothing.
#[test]
fn a_holder_fact_counts_only_signed_by_the_device_it_is_about() {
    let mut log = devices_log();
    let entry = |fact: Option<HolderFact>| {
        let mut entry = record_fixture().devices.remove("d1").unwrap();
        entry.holder_fact = fact;
        entry
    };
    let own = holder_fact(&log, 1, Some(0), 1, &dev(1));
    let held =
        |log: &Log, id: &str, fact: HolderFact| held_master(&log.chain, id, &entry(Some(fact)));
    assert_eq!(held(&log, "d1", own.clone()), Some(0));
    assert_eq!(held_master(&log.chain, "d1", &entry(None)), None);

    // Another device wrote it, or the master.
    for signer in [dev(2), master(0)] {
        assert_eq!(
            held(&log, "d1", holder_fact(&log, 1, Some(0), 1, &signer)),
            None
        );
    }
    // A device's own fact put into another device's entry.
    assert_eq!(held(&log, "d2", own.clone()), None);
    // Signed by d1 about another identity.
    let mut elsewhere = HolderFact::unsigned("another-scid", "d1", Some((0, VAULT)), 1);
    elsewhere.sig = ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
        &dev(1),
        &elsewhere.signing_bytes().unwrap(),
    ));
    assert_eq!(held(&log, "d1", elsewhere), None);
    // "Keeps none" cannot be turned into "keeps", nor the index changed, without the device.
    let none = holder_fact(&log, 1, None, 1, &dev(1));
    assert_eq!(held(&log, "d1", none.clone()), None);
    let mut flipped = none;
    flipped.holds_master = true;
    flipped.master_index = Some(0);
    assert_eq!(held(&log, "d1", flipped), None);
    // A master the log does not list yet, and a bot.
    let ahead = holder_fact(&log, 1, Some(1), 1, &dev(1));
    assert_eq!(held(&log, "d1", ahead.clone()), None);
    assert_eq!(
        held(&log, "d3", holder_fact(&log, 3, Some(0), 1, &dev(3))),
        None
    );

    // After a rotation the log lists master 1; a fact naming master 0 keeps saying so.
    log.rotate(&[], false);
    assert_eq!(held(&log, "d1", ahead), Some(1));
    assert_eq!(held(&log, "d1", own), Some(0));
    let mut changed = holder_fact(&log, 1, Some(0), 1, &dev(1));
    changed.master_index = Some(1);
    assert_eq!(held(&log, "d1", changed), None);
    // The vault is signed too: a writer cannot make one vault look like two.
    let mut moved = holder_fact(&log, 1, Some(0), 1, &dev(1));
    moved.vault = Some(VaultId([8; 16]));
    assert_eq!(held(&log, "d1", moved), None);
    // The counter is signed too: a writer cannot make an old fact look newer.
    let mut raised = holder_fact(&log, 1, Some(0), 1, &dev(1));
    raised.n = 2;
    assert_eq!(held(&log, "d1", raised), None);

    // A revoked device says nothing any more.
    let d2 = holder_fact(&log, 2, Some(1), 1, &dev(2));
    assert_eq!(held(&log, "d2", d2.clone()), Some(1));
    log.revoke(&["d2"]);
    assert_eq!(held(&log, "d2", d2), None);
}

/// The record claims a master key for a device whose entry says `true`, or says `false` beside
/// the device's own fact that it keeps one. An offer, a `false` with no fact, a "keeps none"
/// fact and a fact another key signed claim none.
#[test]
fn a_record_claims_a_master_by_the_entry_or_the_devices_own_fact() {
    let log = devices_log();
    let entry = |holds: HoldsMaster, fact: Option<HolderFact>| {
        let mut entry = record_fixture().devices.remove("d1").unwrap();
        entry.holds_master = holds;
        entry.holder_fact = fact;
        entry
    };
    let keeps = holder_fact(&log, 1, Some(0), 1, &dev(1));
    for (holds, fact, claims) in [
        (HoldsMaster::Yes, None, true),
        (HoldsMaster::No, Some(keeps.clone()), true),
        (HoldsMaster::No, None, false),
        (
            HoldsMaster::No,
            Some(holder_fact(&log, 1, None, 2, &dev(1))),
            false,
        ),
        (
            HoldsMaster::No,
            Some(holder_fact(&log, 1, Some(0), 1, &dev(2))),
            false,
        ),
        (HoldsMaster::Offered, Some(keeps), false),
    ] {
        assert_eq!(claims_master(&log.chain, "d1", &entry(holds, fact)), claims);
    }
}

/// The device key signs on after the device removed the master, so its signature alone keeps no
/// master: the named master signs the same fact, its counter included.
#[test]
fn a_holder_fact_counts_only_with_the_named_masters_proof() {
    let log = devices_log();
    let held = |fact: &HolderFact| {
        let mut entry = record_fixture().devices.remove("d1").unwrap();
        entry.holder_fact = Some(fact.clone());
        (
            own_fact(&log.chain, "d1", &entry).map(|fact| fact.n),
            held_master(&log.chain, "d1", &entry),
        )
    };
    let proven = holder_fact(&log, 1, Some(0), 1, &dev(1));
    assert_eq!(held(&proven), (Some(1), Some(0)));
    // The device's own word all the same, which orders its facts: it keeps no master.
    let mut bare = proven.clone();
    bare.master_sig = None;
    assert_eq!(held(&bare), (Some(1), None));
    for signer in [dev(1), master(1)] {
        let mut other = bare.clone();
        other.prove(&signer).unwrap();
        assert_eq!(held(&other), (Some(1), None));
    }
    // The proof of an earlier fact does not carry to a later one.
    let mut later = holder_fact(&log, 1, Some(0), 2, &dev(1));
    later.master_sig = proven.master_sig;
    assert_eq!(held(&later), (Some(2), None));
}

/// A reader refuses a record that carries a device's holder fact with a lower `n` than the one
/// it has seen of that device, and raises no mark for a fact the device did not sign.
#[test]
fn an_older_holder_fact_is_refused_after_a_newer_one_was_seen() {
    let log = devices_log();
    // d1's fact numbered `n` and signed by `signer`, as version `version`.
    let write_and_read = |version: u64, n: u64, signer: &SigningKey, seen: &mut Seen| {
        let mut record = record_fixture();
        record.devices.get_mut("d1").unwrap().holder_fact =
            Some(holder_fact(&log, 1, Some(0), n, signer));
        let s = seal_record(
            &log.chain,
            version,
            &record,
            None,
            &dev(2),
            &mut TestRng::new(&format!("fact {version}")),
        )
        .unwrap();
        read_with(&s, &receipt(&s, &log.chain), &log.chain, seen).map(|_| ())
    };
    let mut seen = Seen::default();
    assert_eq!(write_and_read(1, 2, &dev(1), &mut seen), Ok(()));
    assert_eq!(seen.holder_facts.get("d1"), Some(&2));
    assert_eq!(
        write_and_read(2, 1, &dev(1), &mut seen),
        Err(RecordError::StaleHolderFact {
            key_id: "d1".into(),
            n: 1,
            min: 2,
        })
    );
    // The refused record raised nothing.
    assert_eq!((seen.version, seen.holder_facts.get("d1")), (1, Some(&2)));
    // Another key's word about d1 is no fact of d1: it neither raises the mark nor is refused.
    assert_eq!(write_and_read(2, 9, &dev(2), &mut seen), Ok(()));
    assert_eq!(write_and_read(3, 1, &dev(2), &mut seen), Ok(()));
    assert_eq!(seen.holder_facts.get("d1"), Some(&2));
    assert_eq!(write_and_read(4, 2, &dev(1), &mut seen), Ok(()));
}

/// The next counter stops at the largest integer canonical JSON holds.
#[test]
fn the_next_holder_fact_counter_stops_at_the_highest_safe_integer() {
    let max = ad4m_hash_chain::MAX_SAFE_INTEGER;
    assert_eq!(next_fact_n("d1", 0), Ok(1));
    assert_eq!(next_fact_n("d1", max - 1), Ok(max));
    for highest in [max, max + 1, u64::MAX] {
        assert_eq!(
            next_fact_n("d1", highest),
            Err(RecordError::HolderFactExhausted {
                key_id: "d1".into()
            })
        );
    }
}

/// A fact with an `n` above the highest safe integer is no word of its device, also when the
/// device and its master signed the very text: it names no held master and raises no mark, and no record that
/// carries it is sealed.
#[test]
fn a_holder_fact_above_the_highest_safe_integer_does_not_count() {
    let max = ad4m_hash_chain::MAX_SAFE_INTEGER;
    let log = devices_log();
    let scid = log.chain.state().scid.clone();
    // The signed text written out by hand: canonical JSON refuses to make it above `max`.
    let signed = |n: u64| {
        let text = format!(
            r#"{{"domain":"coasys:holder-fact","holdsMaster":true,"keyId":"d1","masterIndex":0,"n":{n},"scid":"{scid}","vault":"{VAULT}"}}"#
        );
        let mut fact = HolderFact::unsigned(&scid, "d1", Some((0, VAULT)), n);
        let sign = |key: SigningKey| {
            ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
                &key,
                text.as_bytes(),
            ))
        };
        fact.sig = sign(dev(1));
        fact.master_sig = Some(sign(master(0)));
        fact
    };
    let record_with = |fact: HolderFact| {
        let mut record = record_fixture();
        record.devices.get_mut("d1").unwrap().holder_fact = Some(fact);
        record
    };

    // At the bound the hand-written text is the one the device signs.
    let at = record_with(signed(max));
    assert_eq!(held_master(&log.chain, "d1", &at.devices["d1"]), Some(0));
    assert_eq!(
        Seen::of_facts(&at, &log.chain).holder_facts.get("d1"),
        Some(&max)
    );

    let above = record_with(signed(max + 1));
    assert_eq!(own_fact(&log.chain, "d1", &above.devices["d1"]), None);
    assert_eq!(held_master(&log.chain, "d1", &above.devices["d1"]), None);
    assert_eq!(
        Seen::of_facts(&above, &log.chain).holder_facts.get("d1"),
        None
    );
    let sealed = seal_record(
        &log.chain,
        1,
        &above,
        None,
        &dev(2),
        &mut TestRng::new("above"),
    );
    assert!(
        matches!(sealed, Err(RecordError::Malformed(_))),
        "{sealed:?}"
    );
}

/// A holder's entry names the master index it holds (`masterIndex`); an entry without one (an
/// older record) still reads, as an unknown index, and is written back without the field.
#[test]
fn a_device_entry_names_the_master_index_it_holds() {
    let mut record = record_fixture();
    let entry = record.devices.get_mut("d1").unwrap();
    assert_eq!(entry.master_index, None);
    let value = serde_json::to_value(&*entry).unwrap();
    assert!(value.get("masterIndex").is_none(), "{value}");
    entry.master_index = Some(3);
    let value = serde_json::to_value(&record).unwrap();
    assert_eq!(value["devices"]["d1"]["masterIndex"], json!(3));
    assert_eq!(
        serde_json::from_value::<PrivateRecord>(value.clone()).unwrap(),
        record
    );
    let mut older = value;
    older["devices"]["d1"]
        .as_object_mut()
        .unwrap()
        .remove("masterIndex");
    let read: PrivateRecord = serde_json::from_value(older).unwrap();
    assert_eq!(read.devices["d1"].master_index, None);
    assert_eq!(read.devices["d1"].holds_master, HoldsMaster::Yes);
}

/// A holder's entry names the physical vault that keeps its copy (`vault`, base58btc of 16
/// bytes); an entry without one reads as `None` and is written back without the field.
#[test]
fn a_device_entry_names_the_vault_that_keeps_its_copy() {
    let mut record = record_fixture();
    let entry = record.devices.get_mut("d1").unwrap();
    assert_eq!(entry.vault, None);
    let value = serde_json::to_value(&*entry).unwrap();
    assert!(value.get("vault").is_none(), "{value}");
    let id = VaultId([7; 16]);
    entry.master_index = Some(2);
    entry.vault = Some(id);
    let value = serde_json::to_value(&record).unwrap();
    assert_eq!(
        value["devices"]["d1"]["vault"],
        json!(bs58::encode([7u8; 16]).into_string())
    );
    assert_eq!(
        serde_json::from_value::<PrivateRecord>(value.clone()).unwrap(),
        record
    );
    let mut without = value.clone();
    without["devices"]["d1"]
        .as_object_mut()
        .unwrap()
        .remove("vault");
    let read: PrivateRecord = serde_json::from_value(without).unwrap();
    assert_eq!(read.devices["d1"].vault, None);
    assert_eq!(read.devices["d1"].master_index, Some(2));
    // Only 16 bytes of base58btc are a vault id.
    for bad in [
        json!(bs58::encode([7u8; 15]).into_string()),
        json!("0OIl"),
        json!(7),
    ] {
        let mut wrong = value.clone();
        wrong["devices"]["d1"]["vault"] = bad.clone();
        assert!(
            serde_json::from_value::<PrivateRecord>(wrong).is_err(),
            "{bad} read as a vault id"
        );
    }
}

#[test]
fn device_kinds_and_places_use_kebab_case() {
    assert_eq!(
        serde_json::to_value(DeviceKind::CoasysCloud).unwrap(),
        "coasys-cloud"
    );
    assert_eq!(
        serde_json::to_value(Place::CommunityHost).unwrap(),
        "community-host"
    );
}

#[cfg(feature = "words")]
#[test]
fn the_words_open_the_record_through_the_recovery_key() {
    use ad4m_identity_core::words;
    let words = words::from_entropy(&WORDS_ENTROPY);
    let secret: X25519Secret = words::recovery_secret(&words::seed(&words));
    let log = devices_log();
    let s = seal_record(
        &log.chain,
        1,
        &record_fixture(),
        Some(attest(&log, &x25519_multikey_of(&secret))),
        &dev(1),
        &mut TestRng::new("words"),
    )
    .unwrap();
    assert_eq!(
        open(&s, &log.chain, RECOVERY_ENTRY, &secret),
        Ok(record_fixture())
    );
}

/// Review coasys/ad4m#1632 (Data's red test): at bc18061d2 the record's AAD was `{scid,
/// version}` and the envelope carried no writer signature, so a store could replace
/// `recoveryKey` with a key of its own while leaving the wraps and the ciphertext intact, and
/// the next honest writer copied the swapped key. The envelope signature covers `recoveryKey`
/// and its attestation, and the AAD binds `recoveryKey`.
#[test]
fn a_record_whose_recovery_key_the_store_swapped_is_refused_by_readers_and_the_store() {
    let log = devices_log();
    let mut s = sealed(&log, 1, true);
    // The store's own X25519 key, in the recovery key's place.
    s.recovery_key = Some(x25519_multikey_of(&enc_secret(3)));
    assert_eq!(
        open(&s, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signature),
        "a device opened a record whose recovery key was swapped"
    );
    assert_eq!(
        check_sealed(&s, &log.chain),
        Err(RecordError::Signature),
        "the store check passed a record whose recovery key was swapped"
    );
    // Nor does a copying writer carry it on: it no longer counts.
    assert_eq!(recovery_of(&s, &log.chain), None);
}

/// Review coasys/ad4m#1632 at d30f21318: the spec (`did-scid-coasys-1.md`, "A reader still
/// opens a record written before the rotation") and `open_record`'s own doc say a stored record
/// stays readable for its surviving recipients once its writer is rotated or revoked. At
/// d30f21318 `verify_envelope` checked the signer against the *current* head, so the last record
/// a device wrote before its revocation, and the record the old master wrote before a rotation,
/// opened for nobody (`Err(Signer("m0"))`). A reader now checks the writer at the seq of the
/// store's receipt.
#[test]
fn a_record_written_before_a_rotation_or_a_revocation_still_opens_for_its_readers() {
    // The master installs the recovery key and writes, then rotates: the devices and the words
    // still read it.
    let mut log = devices_log();
    let by_master = sealed_by(&log, 1, true, &master(log.n));
    let accepted = receipt(&by_master, &log.chain);
    assert_eq!(accepted.seq, log.chain.head().seq);
    log.rotate(&[], false);
    for (entry, secret) in [
        ("d1", enc_secret(1)),
        ("d2", enc_secret(2)),
        (RECOVERY_ENTRY, recovery_secret_fixture()),
    ] {
        assert_eq!(
            open_record(
                &by_master,
                &accepted,
                &log.chain,
                &stores(),
                &mut Seen::default(),
                entry,
                &secret
            ),
            Ok(record_fixture()),
            "the record the old master wrote no longer opens for {entry} after the rotation"
        );
    }
    // The record opens, but its recovery key needs the new master's attestation to count.
    assert_eq!(recovery_of(&by_master, &log.chain), None);

    // d2 writes the latest metadata and is then revoked: d1 still reads it, and rewrites it
    // signed by itself at the head, wrapped to the readers left.
    let mut log = devices_log();
    let by_d2 = sealed_by(&log, 1, false, &dev(2));
    let accepted = receipt(&by_d2, &log.chain);
    log.revoke(&["d2"]);
    let read = open_record(
        &by_d2,
        &accepted,
        &log.chain,
        &stores(),
        &mut Seen::default(),
        "d1",
        &enc_secret(1),
    );
    assert_eq!(
        read,
        Ok(record_fixture()),
        "the record d2 wrote no longer opens after d2's revocation"
    );
    let rewritten = seal_record(
        &log.chain,
        2,
        &read.unwrap(),
        None,
        &dev(1),
        &mut TestRng::new("rewrite"),
    )
    .unwrap();
    assert_eq!(
        check_sealed(&rewritten, &log.chain),
        Ok(Writer::Device("d1".into()))
    );
    let entries: Vec<&str> = rewritten.wrapped.keys().map(String::as_str).collect();
    assert_eq!(entries, ["d1"]);
    assert_eq!(
        open(&rewritten, &log.chain, "d1", &enc_secret(1)),
        Ok(record_fixture())
    );
}

/// A device key is stolen, writes a record, and is revoked later with a `since` that names the
/// theft. The receipt's seq is before the revoke, so only its `time` says that the thief may
/// have written it.
#[test]
fn a_writer_revoked_since_before_the_receipt_time_is_not_trusted() {
    let read_after_revoke = |since_ms: u64| {
        let mut log = devices_log();
        let by_d2 = sealed_by(&log, 1, false, &dev(2));
        let accepted = receipt(&by_d2, &log.chain);
        log.revoke_since(&["d2"], since_ms);
        open_record(
            &by_d2,
            &accepted,
            &log.chain,
            &stores(),
            &mut Seen::default(),
            "d1",
            &enc_secret(1),
        )
    };
    let distrusted = Err(RecordError::Distrusted("d2".into()));
    assert_eq!(read_after_revoke((ACCEPTED_AT - 100) * 1000), distrusted);
    // `since` counts in whole seconds, as the receipt's time does.
    assert_eq!(read_after_revoke(ACCEPTED_AT * 1000 + 999), distrusted);
    assert_eq!(
        read_after_revoke((ACCEPTED_AT + 1) * 1000),
        Ok(record_fixture())
    );
}

/// A store (or the network) serves an older envelope: its receipt still holds, so only the
/// version the reader already had tells it apart.
#[test]
fn an_envelope_below_the_readers_version_is_refused() {
    let log = devices_log();
    let old = sealed(&log, 1, false);
    let accepted = receipt(&old, &log.chain);
    let read = |min_version: u64| {
        open_record(
            &old,
            &accepted,
            &log.chain,
            &stores(),
            &mut Seen {
                version: min_version,
                ..Seen::default()
            },
            "d1",
            &enc_secret(1),
        )
    };
    assert_eq!(read(0), Ok(record_fixture()));
    assert_eq!(read(1), Ok(record_fixture()));
    assert_eq!(read(2), Err(RecordError::Rollback { version: 1, min: 2 }));
}

/// A writer gives d2 another record key and a ciphertext that opens under it, so that d2 would
/// read another text than the rest from one envelope. The signed `keyHash` stops it.
#[test]
fn a_wrap_of_another_record_key_to_one_reader_does_not_open() {
    use chacha20poly1305::aead::{Aead, KeyInit, Payload};
    use chacha20poly1305::XChaCha20Poly1305;

    let log = devices_log();
    let mut s = sealed(&log, 1, false);
    let other = sealed_with_seed(&log, "another key");
    let other_key = record_key(&log, &other.wrapped["d2"], &enc_secret(2));
    assert_ne!(
        other_key,
        record_key(&log, &s.wrapped["d2"], &enc_secret(2))
    );
    // d2's wrap holds the other key, and the ciphertext is made under it with the envelope's
    // own aad: the cipher alone accepts it.
    let aad = record_aad(&scid(&log), 1, None, &s.key_hash).unwrap();
    let nonce = bs58::decode(&s.nonce).into_vec().unwrap();
    let ciphertext = XChaCha20Poly1305::new(other_key.as_slice().into())
        .encrypt(
            nonce.as_slice().into(),
            Payload {
                msg: serde_json::to_string(&record_fixture()).unwrap().as_bytes(),
                aad: &aad,
            },
        )
        .unwrap();
    s.ciphertext = {
        use base64::Engine;
        base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(ciphertext)
    };
    s.wrapped.insert("d2".into(), other.wrapped["d2"].clone());
    resign(&mut s, &log, &dev(1));
    assert_eq!(
        open(&s, &log.chain, "d2", &enc_secret(2)),
        Err(RecordError::Open)
    );

    // A keyHash that is no hash is refused by the store.
    let mut bad = sealed(&log, 1, false);
    bad.key_hash = "zNotAHash".into();
    resign(&mut bad, &log, &dev(1));
    assert!(matches!(
        check_sealed(&bad, &log.chain),
        Err(RecordError::Malformed(_))
    ));
}

#[test]
fn a_receipt_that_does_not_hold_is_refused() {
    let mut log = devices_log();
    let by_d2 = sealed_by(&log, 1, false, &dev(2));
    let good = receipt(&by_d2, &log.chain);
    let read = |r: &RecordReceipt, chain: &KelChain| {
        open_record(
            &by_d2,
            r,
            chain,
            &stores(),
            &mut Seen::default(),
            "d1",
            &enc_secret(1),
        )
    };
    assert_eq!(read(&good, &log.chain), Ok(record_fixture()));

    // A bad signature: by another key under the store's name, or with any field changed after
    // the store signed.
    let mut forged = good.clone();
    let bytes = forged.signing_bytes().unwrap();
    forged.sig = ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
        &sk("a hostile store"),
        &bytes,
    ));
    assert!(matches!(
        read(&forged, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    // Another seq the log holds, at which d2 may write too: only the signature refuses it.
    log.add_key(sealable_device(4, KeyLife::Standing));
    assert_eq!(read(&good, &log.chain), Ok(record_fixture()));
    let mut later = good.clone();
    later.seq = log.chain.head().seq;
    assert_ne!(later.seq, good.seq);
    assert_eq!(
        read(&later, &log.chain),
        Err(RecordError::Receipt(
            "the store's signature does not verify".into()
        ))
    );
    // The time decides whether a later revoke's `since` reaches the write, so it is signed.
    let mut earlier = good.clone();
    earlier.time -= 1;
    assert!(matches!(
        read(&earlier, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    let mut garbled = good.clone();
    garbled.sig = "not a signature".into();
    assert!(matches!(
        read(&garbled, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    // A store the reader does not trust for heads, though its signature holds.
    let other = sign_receipt(
        &scid(&log),
        &by_d2,
        &Head {
            seq: good.seq,
            hash: good.kel_hash.clone(),
        },
        ACCEPTED_AT,
        &sk("another store"),
    )
    .unwrap();
    assert!(matches!(
        read(&other, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    // A receipt for another envelope (a wrong hash), another version or another identity, each
    // signed by the trusted store.
    let other_envelope = sealed_by(&log, 1, false, &dev(1));
    let wrong_hash = receipt(&other_envelope, &log.chain);
    assert_ne!(wrong_hash.envelope, good.envelope);
    assert!(matches!(
        read(&wrong_hash, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    let mut wrong_version = good.clone();
    wrong_version.version = 2;
    let bytes = wrong_version.signing_bytes().unwrap();
    wrong_version.sig = ad4m_hash_chain::encode_proof_value(
        &ad4m_identity_core::build::Signer::sign(&store_key(), &bytes),
    );
    assert!(matches!(
        read(&wrong_version, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    let stranger = Log::new();
    let mut wrong_scid = good.clone();
    wrong_scid.scid = scid(&stranger);
    let bytes = wrong_scid.signing_bytes().unwrap();
    wrong_scid.sig = ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
        &store_key(),
        &bytes,
    ));
    assert!(matches!(
        read(&wrong_scid, &log.chain),
        Err(RecordError::Receipt(_))
    ));
    // A seq past the reader's log: it reads the log first.
    let ahead = sign_receipt(
        &scid(&log),
        &by_d2,
        &Head {
            seq: log.chain.head().seq + 1,
            hash: log.chain.head().hash,
        },
        ACCEPTED_AT,
        &store_key(),
    )
    .unwrap();
    assert!(matches!(
        read(&ahead, &log.chain),
        Err(RecordError::Receipt(_))
    ));

    // A receipt at a seq at which the signer was already revoked: the store would have refused
    // that write, so a receipt naming it does not count, even signed by the trusted store.
    log.revoke(&["d2"]);
    let revoked_at = log.chain.head().seq;
    assert_eq!(read(&good, &log.chain), Ok(record_fixture()));
    let backdated = receipt_at(&by_d2, &log.chain, revoked_at);
    assert_eq!(
        read(&backdated, &log.chain),
        Err(RecordError::Signer("d2".into()))
    );
    // Nor does a receipt make a bot key a writer.
    let mut by_bot = sealed(&log, 2, false);
    by_bot.signer = "d3".into();
    resign(&mut by_bot, &log, &dev(3));
    assert_eq!(
        open(&by_bot, &log.chain, "d1", &enc_secret(1)),
        Err(RecordError::Signer("d3".into()))
    );
}

#[test]
fn the_receipt_round_trips_as_json_and_names_the_signed_envelope() {
    let log = devices_log();
    let s = sealed(&log, 1, true);
    let r = receipt(&s, &log.chain);
    let value = serde_json::to_value(&r).unwrap();
    assert_eq!(
        value.as_object().unwrap().keys().collect::<Vec<_>>(),
        ["envelope", "kelHash", "scid", "seq", "sig", "store", "time", "version"]
    );
    assert_eq!(
        serde_json::from_value::<RecordReceipt>(value.clone()).unwrap(),
        r
    );
    let mut extra = value;
    extra["extra"] = json!(1);
    assert!(serde_json::from_value::<RecordReceipt>(extra).is_err());
    assert_eq!(r.store, format!("did:key:{}", mk(&store_key())));
    // The hash covers the writer's signature too: the same fields with another sig differ,
    // and so does the envelope signed again by another writer.
    let mut other_sig = s.clone();
    other_sig.sig = "zAnotherSignature".into();
    assert_ne!(envelope_hash(&scid(&log), &other_sig).unwrap(), r.envelope);
    let mut resigned = s.clone();
    resign(&mut resigned, &log, &dev(2));
    assert_ne!(envelope_hash(&scid(&log), &resigned).unwrap(), r.envelope);
    assert!(String::from_utf8(r.signing_bytes().unwrap())
        .unwrap()
        .contains("\"domain\":\"coasys:record-receipt\""));
}

/// Lal's P2-2 at 8f8a46e56: a stored record's attestation is checked against the master that
/// was current when the store receipted it, as the envelope's writer is. A record receipted
/// after a rotation whose recovery key is attested by the rotated-out master is refused, and so is
/// one receipted before the rotation attested by the master that only came in with it. The
/// honest store refuses both at the write; a reader that trusts the receipt alone must too.
#[test]
fn a_stored_attestation_is_by_the_master_valid_at_the_receipt() {
    let mut log = devices_log();
    let v1 = sealed(&log, 1, true);
    let before = log.chain.clone();
    let old = recovery_of(&v1, &log.chain).unwrap();
    assert_eq!(old.attestation.key_id, "m0");
    log.rotate(&[], false);

    // Sealed as if before the rotation (m0's attestation), receipted after it: no honest store
    // takes this write after the rotation, and before it the version was not free.
    let stale = seal_record(
        &before,
        2,
        &record_fixture(),
        Some(old.clone()),
        &dev(1),
        &mut TestRng::new("stale"),
    )
    .unwrap();
    let read = open_record(
        &stale,
        &receipt(&stale, &log.chain),
        &log.chain,
        &stores(),
        &mut Seen::default(),
        "d1",
        &enc_secret(1),
    );
    assert!(
        matches!(read, Err(RecordError::Attestation(_))),
        "an attestation by the rotated-out master, receipted after the rotation, opened: {read:?}"
    );

    // Attested by m1 (sealed after the rotation), receipted before it, when m1 was not a
    // master yet.
    let early = sealed(&log, 2, true);
    assert_eq!(
        recovery_of(&early, &log.chain).unwrap().attestation.key_id,
        "m1"
    );
    let read = open_record(
        &early,
        &receipt(&early, &before),
        &log.chain,
        &stores(),
        &mut Seen::default(),
        "d1",
        &enc_secret(1),
    );
    assert!(
        matches!(read, Err(RecordError::Attestation(_))),
        "an attestation by a master not yet in force at the receipt opened: {read:?}"
    );

    // The record written before the rotation, receipted then, still opens after it.
    assert_eq!(
        open_record(
            &v1,
            &receipt(&v1, &before),
            &log.chain,
            &stores(),
            &mut Seen::default(),
            "d1",
            &enc_secret(1)
        ),
        Ok(record_fixture())
    );
}

// ----- what a reader keeps against the store -----

/// [`open_record`] of `s` through d1 with `r`, by a reader whose marks are `seen`.
fn read_with(
    s: &SealedRecord,
    r: &RecordReceipt,
    chain: &KelChain,
    seen: &mut Seen,
) -> Result<PrivateRecord, RecordError> {
    open_record(s, r, chain, &stores(), seen, "d1", &enc_secret(1))
}

/// The store accepted a write on one branch of the log and the reader holds another: the seq is
/// one the reader has, the event there is not.
#[test]
fn a_receipt_for_another_event_at_its_seq_is_refused() {
    let mut stores_log = devices_log();
    stores_log.revoke(&["d2"]);
    let mut log = devices_log();
    log.add_key(sealable_device(4, KeyLife::Standing));
    let seq = log.chain.head().seq;
    assert_eq!(stores_log.chain.head().seq, seq);
    assert_ne!(stores_log.chain.head().hash, log.chain.head().hash);

    let s = sealed(&log, 1, false);
    let theirs = receipt(&s, &stores_log.chain);
    let mut seen = Seen::default();
    assert_eq!(
        read_with(&s, &theirs, &log.chain, &mut seen),
        Err(RecordError::KelHash { seq })
    );
    assert_eq!(
        verify_receipt(&s, &theirs, &log.chain, &stores()),
        Err(RecordError::KelHash { seq })
    );
    assert_eq!(seen, Seen::default(), "a refused record leaves no mark");
    assert_eq!(
        read_with(&s, &receipt(&s, &log.chain), &log.chain, &mut seen),
        Ok(record_fixture())
    );
}

/// A stolen d2 is revoked; it signs a new version and a dishonest store signs a receipt naming a
/// seq before the revoke. A reader that has accepted a receipt at or past the revoke refuses it.
#[test]
fn a_store_cannot_backdate_a_revoked_devices_write() {
    let before = devices_log();
    let old_seq = before.chain.head().seq;
    let mut log = devices_log();
    log.revoke(&["d2"]);
    let revoked_at = log.chain.head().seq;

    let current = sealed(&log, 8, false);
    let mut seen = Seen::default();
    assert_eq!(
        read_with(
            &current,
            &receipt(&current, &log.chain),
            &log.chain,
            &mut seen
        ),
        Ok(record_fixture())
    );
    assert_eq!((seen.version, seen.seq), (8, revoked_at));

    let thief = sealed_by(&before, 9, false, &dev(2));
    let backdated = receipt_at(&thief, &log.chain, old_seq);
    let marks = seen.clone();
    assert_eq!(
        read_with(&thief, &backdated, &log.chain, &mut seen),
        Err(RecordError::Backdated {
            signer: "d2".into(),
            seq: old_seq,
            min: revoked_at,
        })
    );
    assert_eq!(seen, marks, "a refused record leaves no mark");

    // A writer the head still lets write is not asked for a later seq, and its lower seq does
    // not lower the mark.
    let by_d1 = sealed(&before, 9, false);
    assert_eq!(
        read_with(
            &by_d1,
            &receipt_at(&by_d1, &log.chain, old_seq),
            &log.chain,
            &mut seen
        ),
        Ok(record_fixture())
    );
    assert_eq!((seen.version, seen.seq), (9, revoked_at));

    // A reader whose mark is the seq of d2's last write still opens that write after the revoke.
    let mut earlier = Seen {
        seq: old_seq,
        ..Seen::default()
    };
    assert_eq!(
        read_with(&thief, &backdated, &log.chain, &mut earlier),
        Ok(record_fixture())
    );
}

#[test]
fn a_store_cannot_backdate_a_rotated_masters_write() {
    let mut log = devices_log();
    let old_seq = log.chain.head().seq;
    let by_m0 = sealed_by(&log, 2, false, &master(log.n));
    log.rotate(&[], false);
    let rotated_at = log.chain.head().seq;
    let mut seen = Seen {
        version: 1,
        seq: rotated_at,
        ..Seen::default()
    };
    assert_eq!(
        read_with(
            &by_m0,
            &receipt_at(&by_m0, &log.chain, old_seq),
            &log.chain,
            &mut seen
        ),
        Err(RecordError::Backdated {
            signer: "m0".into(),
            seq: old_seq,
            min: rotated_at,
        })
    );
}

/// The master replaces recovery key K1 by K2. A store with one device key serves K1 again, with
/// its still valid attestation.
#[test]
fn an_older_recovery_attestation_is_refused_after_a_newer_one_was_seen() {
    let mut log = devices_log();
    let k1 = x25519_multikey_of(&recovery_secret_fixture());
    let k2 = x25519_multikey_of(&enc_secret(9));
    // `version` signed by `signer`, carrying `recovery`, read by a reader with the marks `seen`.
    let write_and_read =
        |log: &Log, version: u64, recovery: &Recovery, signer: &SigningKey, seen: &mut Seen| {
            let s = seal_record(
                &log.chain,
                version,
                &record_fixture(),
                Some(recovery.clone()),
                signer,
                &mut TestRng::new(&format!("attested {version}")),
            )
            .unwrap();
            read_with(&s, &receipt(&s, &log.chain), &log.chain, seen)
        };
    let mut seen = Seen::default();

    let first = attest_after(&log, &k1, &seen);
    assert_eq!(first.attestation.n, 1);
    assert_eq!(
        write_and_read(&log, 1, &first, &master(log.n), &mut seen),
        Ok(record_fixture())
    );
    let second = attest_after(&log, &k2, &seen);
    assert_eq!(second.attestation.n, 2);
    assert_eq!(
        write_and_read(&log, 2, &second, &master(log.n), &mut seen),
        Ok(record_fixture())
    );
    assert_eq!(seen.attestations.get("m0"), Some(&2));

    // K1's attestation still verifies against the log; only the reader's mark refuses it.
    assert_eq!(
        verify_attestation(&k1, &first.attestation, &log.chain),
        Ok(())
    );
    assert_eq!(
        write_and_read(&log, 3, &first, &dev(1), &mut seen),
        Err(RecordError::StaleAttestation { n: 1, min: 2 })
    );
    assert_eq!((seen.version, seen.attestations.get("m0")), (2, Some(&2)));

    // A device's copy of the current one and a newer one both open.
    assert_eq!(
        write_and_read(&log, 3, &second, &dev(1), &mut seen),
        Ok(record_fixture())
    );
    let third = attest_after(&log, &k1, &seen);
    assert_eq!(third.attestation.n, 3);
    assert_eq!(
        write_and_read(&log, 4, &third, &master(log.n), &mut seen),
        Ok(record_fixture())
    );
    assert_eq!(seen.attestations.get("m0"), Some(&3));

    // The counter is signed: raising it breaks the signature.
    let mut raised = third.attestation.clone();
    raised.n = 4;
    assert!(matches!(
        verify_attestation(&k1, &raised, &log.chain),
        Err(RecordError::Attestation(_))
    ));

    // The counter is per master: the one a rotation brings starts again.
    log.rotate(&[], false);
    let rotated = attest_after(&log, &k1, &seen);
    assert_eq!(
        (rotated.attestation.key_id.as_str(), rotated.attestation.n),
        ("m1", 1)
    );
    assert_eq!(
        write_and_read(&log, 5, &rotated, &master(log.n), &mut seen),
        Ok(record_fixture())
    );
    assert_eq!(
        seen.attestations,
        [("m0".to_string(), 3), ("m1".to_string(), 1)].into()
    );
}

/// Relationship credentials ride in the sealed record as both people signed them: every reader
/// opens the same list, an empty list is not in the JSON, and a record of an older build (no
/// `credentials`) still reads.
#[test]
fn the_credentials_of_a_record_open_for_every_reader_as_made() {
    use ad4m_identity_core::vrc::{SignedBy, Vrc};
    let log = devices_log();
    let end = |key_id: &str, seed: u8| SignedBy {
        key_id: key_id.to_string(),
        kel_hash: ad4m_hash_chain::hash_bytes(&[seed]),
        sig: format!("z{seed}"),
    };
    let credential = Vrc {
        id: ad4m_hash_chain::hash_bytes(b"terms"),
        a: "did:scid:coasys:1:Qma".to_string(),
        b: "did:scid:coasys:1:Qmb".to_string(),
        context: "neighbours".to_string(),
        issued_ms: 1_700_000_000_000,
        nonce: "n1".to_string(),
        sig_a: end("d1", 1),
        sig_b: end("d3", 2),
    };
    let mut record = record_fixture();
    assert!(serde_json::to_value(&record)
        .unwrap()
        .get("credentials")
        .is_none());
    record.credentials.push(credential);
    let sealed = seal_record(
        &log.chain,
        1,
        &record,
        None,
        &dev(1),
        &mut TestRng::new("credentials"),
    )
    .unwrap();
    for (entry, secret) in [("d1", enc_secret(1)), ("d2", enc_secret(2))] {
        assert_eq!(
            open(&sealed, &log.chain, entry, &secret),
            Ok(record.clone()),
            "{entry}"
        );
    }
    let mut older = serde_json::to_value(&record).unwrap();
    older.as_object_mut().unwrap().remove("credentials");
    let older: PrivateRecord = serde_json::from_value(older).unwrap();
    assert!(older.credentials.is_empty());
}

/// What a recovery by new words does to a stored record: its record key is wrapped to the
/// device keys and the old words' recovery key it was written for, so a device key the log
/// lists later has no entry, and the recovery key that new words derive opens nothing of it.
/// The words' own rotation keeps the same recovery key, so that one still opens it.
#[test]
fn a_stored_record_opens_for_the_old_words_and_not_for_new_ones_or_a_later_device() {
    let log = devices_log();
    let written = sealed(&log, 1, true);
    let later_words = X25519Secret::from([9u8; 32]);
    assert_ne!(
        x25519_multikey_of(&later_words),
        x25519_multikey_of(&recovery_secret_fixture())
    );
    assert_eq!(
        open(
            &written,
            &log.chain,
            RECOVERY_ENTRY,
            &recovery_secret_fixture()
        ),
        Ok(record_fixture())
    );
    assert!(open(&written, &log.chain, RECOVERY_ENTRY, &later_words).is_err());
    assert_eq!(
        open(&written, &log.chain, "d9", &enc_secret(9)),
        Err(RecordError::NoEntry("d9".to_string()))
    );
}
