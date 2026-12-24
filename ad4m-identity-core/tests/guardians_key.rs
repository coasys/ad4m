//! The guardians key of the private record: the second special entry, wrapped to a key whose
//! secret the guardians hold in shares. Its rules mirror those of the recovery key
//! (`tests/record.rs`): only the current master's attestation counts, only a master-signed write
//! installs, replaces or drops it, a device writer copies it, a rotation makes the old
//! attestation stale.
#![cfg(feature = "build")]

mod common;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

use ad4m_identity_core::record::*;
use ad4m_identity_core::{x25519_multikey_of, KelChain, X25519Secret};
use common::*;
use ed25519_dalek::SigningKey;

fn store_key() -> SigningKey {
    sk("the identity store")
}

fn stores() -> Vec<String> {
    vec![mk(&store_key())]
}

fn receipt(s: &SealedRecord, chain: &KelChain) -> RecordReceipt {
    sign_receipt(chain.id(), s, &chain.head(), LINK_NOW, &store_key()).unwrap()
}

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

fn guardians_secret() -> X25519Secret {
    X25519Secret::from([0x61u8; 32])
}

fn guardians_public() -> String {
    x25519_multikey_of(&guardians_secret())
}

fn recovery_public() -> String {
    x25519_multikey_of(&recovery_secret_fixture())
}

fn attest_guardians(log: &Log, key: &str, seen: &Seen) -> Recovery {
    attest_guardians_key(&log.chain, key.to_string(), seen, &master(log.n)).unwrap()
}

fn attest_recovery(log: &Log, key: &str) -> Recovery {
    attest_recovery_key(
        &log.chain,
        key.to_string(),
        &Seen::default(),
        &master(log.n),
    )
    .unwrap()
}

/// A record of `version` signed by `signer` with the given special keys.
fn sealed(
    log: &Log,
    version: u64,
    recovery: Option<Recovery>,
    guardians: Option<Recovery>,
    signer: &SigningKey,
) -> Result<SealedRecord, RecordError> {
    seal_record(
        &log.chain,
        version,
        &record_fixture(),
        Specials {
            recovery,
            guardians,
        },
        signer,
        &mut TestRng::new(&format!("guardians record {version}")),
    )
}

fn with_guardians(
    log: &Log,
    s: &SealedRecord,
    key: &str,
    attestation: RecoveryAttestation,
) -> SealedRecord {
    let mut s = s.clone();
    s.guardians_key = Some(key.to_string());
    s.guardians_attestation = Some(attestation);
    let bytes = envelope_signing_bytes(&log.chain.state().scid, &s).unwrap();
    s.sig = ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
        &dev(1),
        &bytes,
    ));
    s
}

fn attestation_by(
    log: &Log,
    kind: SpecialKey,
    key: &str,
    key_id: &str,
    signer: &SigningKey,
) -> RecoveryAttestation {
    let bytes = special_signing_bytes(kind, &log.chain.state().scid, key, key_id, 1).unwrap();
    RecoveryAttestation {
        key_id: key_id.into(),
        n: 1,
        sig: ad4m_hash_chain::encode_proof_value(&ad4m_identity_core::build::Signer::sign(
            signer, &bytes,
        )),
    }
}

#[test]
fn the_record_opens_through_the_guardians_entry_and_through_each_device() {
    let log = devices_log();
    let guardians = attest_guardians(&log, &guardians_public(), &Seen::default());
    let recovery = attest_recovery(&log, &recovery_public());
    let s = sealed(&log, 1, Some(recovery), Some(guardians.clone()), &master(0)).unwrap();
    let entries: Vec<&str> = s.wrapped.keys().map(String::as_str).collect();
    assert_eq!(entries, ["d1", "d2", "guardians", "recovery"]);
    assert_eq!(
        check_sealed(&s, &log.chain),
        Ok(Writer::Master("m0".into()))
    );
    for (entry, secret) in [
        (GUARDIANS_ENTRY, guardians_secret()),
        (RECOVERY_ENTRY, recovery_secret_fixture()),
        ("d1", enc_secret(1)),
        ("d2", enc_secret(2)),
    ] {
        assert_eq!(
            open(&s, &log.chain, entry, &secret),
            Ok(record_fixture()),
            "{entry}"
        );
    }
    // The recovery secret does not open the guardians entry and the other way round.
    assert!(open(&s, &log.chain, GUARDIANS_ENTRY, &recovery_secret_fixture()).is_err());
    assert!(open(&s, &log.chain, RECOVERY_ENTRY, &guardians_secret()).is_err());
    assert_eq!(guardians_key_of(&s, &log.chain), Some(guardians));
}

#[test]
fn a_record_without_a_guardians_key_has_no_guardians_entry_and_the_old_bytes() {
    let log = devices_log();
    let s = sealed(&log, 1, None, None, &dev(1)).unwrap();
    assert!(!s.wrapped.contains_key(GUARDIANS_ENTRY));
    let text = serde_json::to_string(&s).unwrap();
    assert!(!text.contains("guardiansKey") && !text.contains("guardiansAttestation"));
    assert_eq!(guardians_key_of(&s, &log.chain), None);
    assert!(open(&s, &log.chain, GUARDIANS_ENTRY, &guardians_secret()).is_err());
}

#[test]
fn a_guardians_key_counts_only_with_the_current_masters_attestation() {
    let log = devices_log();
    let key = guardians_public();
    let good = sealed(
        &log,
        1,
        None,
        Some(attest_guardians(&log, &key, &Seen::default())),
        &dev(1),
    )
    .unwrap();

    // A key without an attestation, or an attestation without a key: malformed.
    let mut bare = good.clone();
    bare.guardians_attestation = None;
    let mut orphan = sealed(&log, 1, None, None, &dev(1)).unwrap();
    orphan.guardians_attestation = good.guardians_attestation.clone();
    for s in [&bare, &orphan] {
        assert!(matches!(
            check_sealed(s, &log.chain),
            Err(RecordError::Malformed(_))
        ));
        assert_eq!(guardians_key_of(s, &log.chain), None);
    }

    // A device attests a key of its own choosing, under its id or the master's.
    for key_id in ["d1", "m0"] {
        let forged = with_guardians(
            &log,
            &good,
            &key,
            attestation_by(&log, SpecialKey::Guardians, &key, key_id, &dev(1)),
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
        assert_eq!(guardians_key_of(&forged, &log.chain), None, "{key_id}");
    }

    // The master's attestation of one key carried with another.
    let other = x25519_multikey_of(&enc_secret(9));
    let moved = with_guardians(
        &log,
        &good,
        &other,
        good.guardians_attestation.clone().unwrap(),
    );
    assert!(matches!(
        check_sealed(&moved, &log.chain),
        Err(RecordError::Attestation(_))
    ));

    // The master's attestation of the same key as the recovery key is not an attestation as
    // the guardians key: the signing domains differ.
    let recovery_attestation = attest_recovery(&log, &key).attestation;
    let crossed = with_guardians(&log, &good, &key, recovery_attestation);
    assert!(matches!(
        check_sealed(&crossed, &log.chain),
        Err(RecordError::Attestation(_))
    ));

    // A writer cannot seal a key the current master did not attest.
    let unattested = Recovery {
        key: other.clone(),
        attestation: good.guardians_attestation.clone().unwrap(),
    };
    assert!(matches!(
        sealed(&log, 1, None, Some(unattested), &dev(1)),
        Err(RecordError::Attestation(_))
    ));
    assert!(matches!(
        attest_guardians_key(&log.chain, other, &Seen::default(), &dev(1)),
        Err(RecordError::Attestation(_))
    ));
}

#[test]
fn the_guardians_key_and_the_recovery_key_are_never_one_key() {
    let log = devices_log();
    let key = guardians_public();
    let result = sealed(
        &log,
        1,
        Some(attest_recovery(&log, &key)),
        Some(attest_guardians(&log, &key, &Seen::default())),
        &master(0),
    );
    assert!(matches!(result, Err(RecordError::Wrapped(_))));
}

#[test]
fn a_guardians_key_that_is_a_device_enc_key_is_refused() {
    let log = devices_log();
    let enc = x25519_multikey_of(&enc_secret(1));
    let attestation = attest_guardians(&log, &enc, &Seen::default());
    assert!(matches!(
        sealed(&log, 1, None, Some(attestation), &master(0)),
        Err(RecordError::Wrapped(_))
    ));
}

#[test]
fn a_dropped_guardians_key_does_not_open() {
    let log = devices_log();
    let good = sealed(
        &log,
        1,
        None,
        Some(attest_guardians(
            &log,
            &guardians_public(),
            &Seen::default(),
        )),
        &master(0),
    )
    .unwrap();
    // The ciphertext is bound to the guardians key: the same envelope with the key left out
    // no longer decrypts, so a store cannot drop the key and keep the entry.
    let mut dropped = good.clone();
    dropped.guardians_key = None;
    dropped.guardians_attestation = None;
    assert!(open(&dropped, &log.chain, "d1", &enc_secret(1)).is_err());
}

#[test]
fn the_master_replaces_and_drops_the_guardians_key_and_a_device_copies_it() {
    let log = devices_log();
    let first = attest_guardians(&log, &guardians_public(), &Seen::default());
    let v1 = sealed(&log, 1, None, Some(first.clone()), &master(0)).unwrap();
    // A device writer copies what counts, unchanged, and leaves it in place.
    let copied = specials_of(&v1, &log.chain);
    assert_eq!(copied.guardians, Some(first.clone()));
    let v2 = sealed(&log, 2, None, copied.guardians.clone(), &dev(2)).unwrap();
    assert_eq!(v2.guardians_attestation, v1.guardians_attestation);
    assert_eq!(
        check_sealed(&v2, &log.chain),
        Ok(Writer::Device("d2".into()))
    );
    assert_eq!(
        open(&v2, &log.chain, GUARDIANS_ENTRY, &guardians_secret()),
        Ok(record_fixture())
    );
    // The master replaces it with another key; the old secret no longer opens.
    let other_secret = enc_secret(9);
    let replaced = attest_guardians(
        &log,
        &x25519_multikey_of(&other_secret),
        &Seen::of(&v2, &receipt(&v2, &log.chain)),
    );
    let v3 = sealed(&log, 3, None, Some(replaced.clone()), &master(0)).unwrap();
    assert_eq!(guardians_key_of(&v3, &log.chain), Some(replaced));
    assert_eq!(
        open(&v3, &log.chain, GUARDIANS_ENTRY, &other_secret),
        Ok(record_fixture())
    );
    assert!(open(&v3, &log.chain, GUARDIANS_ENTRY, &guardians_secret()).is_err());
    // The master drops it: no entry stays.
    let v4 = sealed(&log, 4, None, None, &master(0)).unwrap();
    assert!(!v4.wrapped.contains_key(GUARDIANS_ENTRY));
    assert_eq!(guardians_key_of(&v4, &log.chain), None);
}

#[test]
fn after_a_rotation_the_old_masters_guardians_attestation_no_longer_counts() {
    let mut log = devices_log();
    let old = attest_guardians(&log, &guardians_public(), &Seen::default());
    let v1 = sealed(&log, 1, None, Some(old.clone()), &dev(1)).unwrap();
    let before = log.chain.clone();
    log.rotate(&[], false);
    // The record still opens with the receipt the store gave it then, its key no longer
    // counts, the store refuses it, and a writer cannot seal it again.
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
    assert_eq!(guardians_key_of(&v1, &log.chain), None);
    assert!(matches!(
        check_sealed(&v1, &log.chain),
        Err(RecordError::Attestation(_))
    ));
    assert!(matches!(
        sealed(&log, 2, None, Some(old.clone()), &dev(1)),
        Err(RecordError::Attestation(_))
    ));
    // A device writer drops it; the new master attests it again.
    let v2 = sealed(&log, 2, None, None, &dev(1)).unwrap();
    assert_eq!(
        check_sealed(&v2, &log.chain),
        Ok(Writer::Device("d1".into()))
    );
    let again = attest_guardians(&log, &old.key, &Seen::default());
    assert_eq!(again.attestation.key_id, "m1");
    let v3 = sealed(&log, 3, None, Some(again.clone()), &master(log.n)).unwrap();
    assert_eq!(
        check_sealed(&v3, &log.chain),
        Ok(Writer::Master("m1".into()))
    );
    assert_eq!(guardians_key_of(&v3, &log.chain), Some(again));
}

#[test]
fn an_older_guardians_attestation_is_refused_after_a_newer_one_was_seen() {
    let log = devices_log();
    let first = attest_guardians(&log, &guardians_public(), &Seen::default());
    let v1 = sealed(&log, 1, None, Some(first), &master(0)).unwrap();
    let seen = Seen::of(&v1, &receipt(&v1, &log.chain));
    let second = attest_guardians(&log, &guardians_public(), &seen);
    assert_eq!(second.attestation.n, 2);
    let v2 = sealed(&log, 2, None, Some(second), &master(0)).unwrap();
    let mut marks = Seen::default();
    open_record(
        &v2,
        &receipt(&v2, &log.chain),
        &log.chain,
        &stores(),
        &mut marks,
        "d1",
        &enc_secret(1),
    )
    .unwrap();
    // The marks of the guardians counter and of the recovery counter are separate.
    assert_eq!(marks.guardian_attestations.values().copied().max(), Some(2));
    assert!(marks.attestations.is_empty());
    // The first version, shown again by a store that rolled back, is refused.
    assert!(open_record(
        &v1,
        &receipt(&v1, &log.chain),
        &log.chain,
        &stores(),
        &mut marks,
        "d1",
        &enc_secret(1)
    )
    .is_err());
}
