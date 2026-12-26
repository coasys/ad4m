//! Format 2 of the key log: the approvals of a `recover` (social recovery), every forged variant,
//! the guardian head an approval names, and the comparison of the three ways to check a
//! guardian's approval (`docs-src/identity/format-2-guardian-check.md`). The `guard`, the
//! format rules and the policy are in `recover_rules.rs`.
#![cfg(all(feature = "build", feature = "format-2"))]

mod format2;

use ad4m_identity_core::build;
use ad4m_identity_core::recovery::approval_statement;
use ad4m_identity_core::{
    event_hash, fold, fold_json, fold_json_with, fold_with, import, import_with, verify_recover,
    verify_recovers_from, Approval, ChainError, ChainLookup, Event, FoldError, FormatError,
    GuardianHead, Hash, ImportOutcome, KelChain, KelPolicy, KeyListing, LogLookup, LookupError, Op,
    RecoverStatement, Revocation, APPROVAL_DOMAIN, EVENT_MAX_BYTES,
};
use format2::{
    changed, checked, events_with, format2_enc, logs_of, mk, sk, structure, with_approvals, Person,
    World, VRC_ISSUED_MS,
};
use serde_json::{json, Value};

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

// ---- recover: the approvals -------------------------------------------------------------------

#[test]
fn the_approvals_must_meet_the_threshold_with_distinct_guardians() {
    let world = World::new();
    let logs = world.logs();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    // below the threshold
    let one = world.recover_by(&[0]);
    assert_eq!(
        structure(&world.owner, &one).unwrap_err(),
        FoldError::ThresholdNotMet { have: 1, need: 2 }
    );
    let none = with_approvals(&world.owner, &honest, |a| a.clear());
    assert_eq!(
        structure(&world.owner, &none).unwrap_err(),
        FoldError::ThresholdNotMet { have: 0, need: 2 }
    );
    // one guardian twice reaches the count and not the threshold
    let twice = with_approvals(&world.owner, &honest, |a| {
        let first = a[0].clone();
        *a = vec![first.clone(), first];
    });
    assert_eq!(
        structure(&world.owner, &twice).unwrap_err(),
        FoldError::DuplicateApproval(g[0].did().min(g[2].did()))
    );
    // approvals out of order
    let unsorted = with_approvals(&world.owner, &honest, |a| a.reverse());
    assert_eq!(
        structure(&world.owner, &unsorted).unwrap_err(),
        FoldError::ApprovalOrder
    );
    // an approval by a person who is no guardian
    let eve = Person::new("eve");
    let (new, next) = world.owner.recovery_target();
    let foreign = with_approvals(&world.owner, &honest, |a| {
        a[1] = world.owner.approval(&eve, &mk(&new), &next);
    });
    assert_eq!(
        structure(&world.owner, &foreign).unwrap_err(),
        FoldError::ApprovalNotGuardian(eve.did())
    );
    // the owner approves its own recover
    let own = with_approvals(&world.owner, &honest, |a| {
        a[1] = Approval {
            guardian: world.owner.did(),
            key_id: "d1".into(),
            head: world.owner.guardian_head(),
            nonce: world.owner.nonce_for(&eve),
            vrc: None,
            sig: bs58::encode([0u8; 64]).into_string(),
        };
    });
    assert_eq!(
        structure(&world.owner, &own).unwrap_err(),
        FoldError::SelfApproval
    );
    // the honest one passes all of it
    checked(&world.owner, &logs, &honest).unwrap();
}

#[test]
fn a_forged_approval_is_refused_by_the_guardians_logs() {
    let world = World::new();
    let logs = world.logs();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    let (new, next) = world.owner.recovery_target();

    // The approval signs another new master (the thief's key).
    let thief = mk(&sk("thief"));
    let forged = with_approvals(&world.owner, &honest, |a| {
        a[0] = world.owner.approval(g[0], &thief, &next);
    });
    assert_eq!(
        checked(&world.owner, &logs, &forged).unwrap_err(),
        FoldError::ApprovalBadSignature(g[0].did())
    );

    // The signature is the thief's, under the guardian's name and key id.
    let impostor = with_approvals(&world.owner, &honest, |a| {
        let statement = statement_of(&world, g[0], &mk(&new), &next);
        a[0].sig =
            bs58::encode(build::sign_domain(APPROVAL_DOMAIN, &statement, &sk("thief")).unwrap())
                .into_string();
    });
    assert_eq!(
        checked(&world.owner, &logs, &impostor).unwrap_err(),
        FoldError::ApprovalBadSignature(g[0].did())
    );

    // A signature in another domain (a link signature of the same key) does not count.
    let wrong_domain = with_approvals(&world.owner, &honest, |a| {
        let statement = statement_of(&world, g[0], &mk(&new), &next);
        let sig = build::sign_domain("coasys:link", &statement, &g[0].dev()).unwrap();
        a[0].sig = bs58::encode(sig).into_string();
    });
    assert_eq!(
        checked(&world.owner, &logs, &wrong_domain).unwrap_err(),
        FoldError::ApprovalBadSignature(g[0].did())
    );

    // A signature that is not 64 bytes of base58btc.
    for sig in ["", "0OIl", "z", "3yZe7d"] {
        let junk = with_approvals(&world.owner, &honest, |a| a[0].sig = sig.to_string());
        assert_eq!(
            checked(&world.owner, &logs, &junk).unwrap_err(),
            FoldError::ApprovalBadSignature(g[0].did()),
            "{sig:?}"
        );
    }

    // A key id that the guardian's log does not list, and a master key id (a master signs log
    // events only).
    for key_id in ["d9", "m0"] {
        let unlisted = with_approvals(&world.owner, &honest, |a| a[0].key_id = key_id.into());
        assert_eq!(
            checked(&world.owner, &logs, &unlisted).unwrap_err(),
            FoldError::GuardianKeyUnlisted(g[0].did()),
            "{key_id}"
        );
    }

    // An approval signed by the guardian's own master key under a master id: not a device key.
    let by_master = with_approvals(&world.owner, &honest, |a| {
        let statement = statement_of(&world, g[0], &mk(&new), &next);
        let vrc = world.owner.vrc_with(g[0], VRC_ISSUED_MS);
        a[0] = ad4m_identity_core::recovery::sign_approval(&statement, "m0", vrc, &g[0].master)
            .unwrap();
    });
    assert_eq!(
        checked(&world.owner, &logs, &by_master).unwrap_err(),
        FoldError::GuardianKeyUnlisted(g[0].did())
    );
}

/// The statement `guardian` signs for a `recover` of the world's owner now, at its own head.
fn statement_of(
    world: &World,
    guardian: &Person,
    new_master: &ad4m_identity_core::Multikey,
    next: &ad4m_identity_core::Hash,
) -> RecoverStatement {
    approval_statement(
        &world.owner.chain,
        &guardian.did(),
        &guardian.guardian_head(),
        new_master,
        next,
        &world.owner.nonce_for(guardian),
        &world.owner.vrc_with(guardian, VRC_ISSUED_MS),
    )
}

/// `honest` with the approval of `guardian` replaced by `approval`.
fn replacing(world: &World, honest: &Event, guardian: &Person, approval: Approval) -> Event {
    with_approvals(&world.owner, honest, |a| {
        let at = a.iter().position(|x| x.guardian == guardian.did()).unwrap();
        a[at] = approval;
    })
}

/// The guardian `g` after `end` appended its events: ends its key `d1` in one of three ways.
type EndWay = (&'static str, fn(&mut Person));

fn ended_ways() -> Vec<EndWay> {
    fn revoke(p: &mut Person) {
        // With a `since` after the credential: a revoke without one ends every credential the
        // key signed (`recover_credentials.rs` pins that).
        p.revoke_since(&["d1"], VRC_ISSUED_MS + 1);
    }
    fn unlink(p: &mut Person) {
        let event = build::unlink(&p.chain, &p.master, &"d1".to_string()).unwrap();
        p.push(event);
    }
    fn end_log(p: &mut Person) {
        let event = build::rotate(&p.chain, &p.pending.0, &p.pending.1, None, &[]).unwrap();
        p.push(event);
    }
    vec![
        ("revoked", revoke),
        ("unlinked", unlink),
        ("log ended", end_log),
    ]
}

#[test]
fn an_approval_made_after_the_guardians_key_ended_is_refused() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    for (how, end) in ended_ways() {
        let mut ended = g[0].clone();
        end(&mut ended);
        // The approval names the head at which the key had ended.
        let (new, next) = world.owner.recovery_target();
        let late = world.owner.approval(&ended, &mk(&new), &next);
        assert_eq!(late.head, ended.guardian_head(), "{how}");
        let event = replacing(&world, &honest, g[0], late);
        let mut logs = world.logs();
        logs.insert(ended.did(), ended.chain.clone());
        assert_eq!(
            checked(&world.owner, &logs, &event).unwrap_err(),
            FoldError::GuardianKeyRevoked(g[0].did()),
            "{how}"
        );
    }
}

#[test]
fn an_approval_made_before_the_guardians_key_ended_stays_valid() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    for (how, end) in ended_ways() {
        // The guardian approved at its head, and ended the key after it.
        let mut ended = g[0].clone();
        end(&mut ended);
        let mut logs = world.logs();
        logs.insert(ended.did(), ended.chain.clone());
        let result = checked(&world.owner, &logs, &honest);
        if how == "log ended" {
            // The end of a whole log has no `since`: it ends every credential the keys signed.
            assert!(
                matches!(result, Err(FoldError::CredentialInvalid { .. })),
                "{how}: {result:?}"
            );
        } else {
            result.unwrap_or_else(|e| panic!("{how}: {e:?}"));
        }
    }
}

#[test]
fn the_guardian_head_is_inside_what_the_guardian_signs() {
    let mut world = World::new();
    let head_a = world.guardians[0].guardian_head();
    world.guardians[0].add_device();
    let head_b = world.guardians[0].guardian_head();
    assert_ne!(head_a, head_b);
    let logs = world.logs();
    let (new, next) = world.owner.recovery_target();
    let g = world.refs();
    // Both heads list the key `d1`, so an approval at the older head holds.
    let at_a = world.owner.approval_at(g[0], &head_a, &mk(&new), &next);
    assert_eq!(at_a.head, head_a);
    let honest = world.recover_by(&[0, 2]);
    let event = replacing(&world, &honest, g[0], at_a.clone());
    checked(&world.owner, &logs, &event).unwrap();
    // The statement the guardian signs holds the head, bound to the guardian's DID.
    let statement = approval_statement(
        &world.owner.chain,
        &g[0].did(),
        &head_a,
        &mk(&new),
        &next,
        &world.owner.nonce_for(g[0]),
        &world.owner.vrc_with(g[0], VRC_ISSUED_MS),
    );
    assert_eq!(statement.guardian, g[0].did());
    assert_eq!(statement.guardian_head, head_a);
    let value = serde_json::to_value(&statement).unwrap();
    assert_eq!(value["guardianHead"]["seq"], head_a.seq);
    assert_eq!(value["guardianHead"]["hash"], json!(head_a.hash));
    // Another head in the same log, written into the approval, breaks the signature.
    let moved = replacing(&world, &honest, g[0], {
        let mut a = at_a;
        a.head = head_b;
        a
    });
    assert_eq!(
        checked(&world.owner, &logs, &moved).unwrap_err(),
        FoldError::ApprovalBadSignature(g[0].did())
    );
    // The head must be in the approval: an unknown member of the approval does not parse.
    let mut value = serde_json::to_value(&honest).unwrap();
    value["approvals"][0]
        .as_object_mut()
        .unwrap()
        .remove("head");
    assert!(Event::from_json(&value).is_err());
}

#[test]
fn a_head_that_is_not_in_the_guardians_log_is_refused() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    let logs = world.logs();
    let (new, next) = world.owner.recovery_target();
    let head = g[0].guardian_head();
    let other_hash = event_hash(&honest).unwrap();
    let beyond = GuardianHead {
        seq: head.seq + 5,
        hash: head.hash.clone(),
    };
    let wrong_hash = GuardianHead {
        seq: head.seq,
        hash: other_hash,
    };
    // A fork: the guardian's log from the same prefix with another event at the same seq.
    let mut fork = g[0].clone();
    fork.add_device();
    let forked = fork.guardian_head();
    let mut real = g[0].clone();
    real.revoke(&["d1"]);
    assert_eq!(forked.seq, real.guardian_head().seq);
    assert_ne!(forked.hash, real.guardian_head().hash);
    for (name, head, logs) in [
        ("beyond the log", beyond, logs.clone()),
        ("a hash of no event of the log", wrong_hash, logs.clone()),
        ("the head of a fork", forked, {
            let mut l = logs.clone();
            l.insert(real.did(), real.chain.clone());
            l
        }),
    ] {
        // Signed by the right key over the right statement: only the head is wrong.
        let approval = world.owner.approval_at(g[0], &head, &mk(&new), &next);
        let event = replacing(&world, &honest, g[0], approval);
        assert_eq!(
            checked(&world.owner, &logs, &event).unwrap_err(),
            FoldError::GuardianHeadNotInLog(g[0].did()),
            "{name}"
        );
    }
}

#[test]
fn the_lookup_is_asked_about_the_head_the_approval_names() {
    use std::cell::RefCell;
    struct Recording<'a> {
        inner: ChainLookup<'a>,
        asked: RefCell<Vec<(String, String, Option<Hash>)>>,
    }
    impl LogLookup for Recording<'_> {
        fn key_listed(
            &self,
            did: &str,
            key_id: &str,
            at_head: Option<&Hash>,
        ) -> Result<KeyListing, LookupError> {
            self.asked
                .borrow_mut()
                .push((did.into(), key_id.into(), at_head.cloned()));
            self.inner.key_listed(did, key_id, at_head)
        }
    }
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let logs = world.logs();
    let chain = structure(&world.owner, &honest).unwrap();
    let lookup = Recording {
        inner: ChainLookup::over(&logs),
        asked: RefCell::new(Vec::new()),
    };
    verify_recover(&chain, &lookup).unwrap();
    let g = world.refs();
    let mut want: Vec<(String, String, Option<Hash>)> = [g[0], g[2]]
        .iter()
        .map(|p| (p.did(), "d1".to_string(), Some(p.guardian_head().hash)))
        .collect();
    want.sort_by(|a, b| a.0.cmp(&b.0));
    let mut asked = lookup.asked.into_inner();
    asked.sort_by(|a, b| a.0.cmp(&b.0));
    // The check of each guardian's credential asks about the same head again.
    asked.dedup();
    assert_eq!(asked, want);
}

#[test]
fn a_guardian_the_lookup_cannot_give_refuses_the_recover() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    // no log of that DID
    let mut logs = world.logs();
    logs.remove(&g[0].did());
    assert_eq!(
        checked(&world.owner, &logs, &honest).unwrap_err(),
        FoldError::GuardianLogUnavailable(g[0].did())
    );
    // a log held under another DID counts for no DID but its own
    let mut logs = world.logs();
    let moved = logs.remove(&g[0].did()).unwrap();
    logs.insert(g[1].did(), moved);
    assert!(checked(&world.owner, &logs, &honest).is_err());
    // a lookup that fails
    struct Down;
    impl LogLookup for Down {
        fn key_listed(
            &self,
            _: &str,
            _: &str,
            _: Option<&Hash>,
        ) -> Result<KeyListing, LookupError> {
            Err(LookupError::Failed("store down".into()))
        }
    }
    let chain = structure(&world.owner, &honest).unwrap();
    assert_eq!(
        verify_recover(&chain, &Down).unwrap_err(),
        FoldError::GuardianLookupFailed("store down".into())
    );
}

#[test]
fn the_chain_lookup_answers_by_head() {
    let mut guardian = Person::new("bo");
    let at_incept = guardian.guardian_head();
    guardian.add_device();
    let before_revoke = guardian.guardian_head();
    guardian.revoke(&["d2"]);
    let at_revoke = guardian.guardian_head();
    let logs = logs_of(&[&guardian]);
    let lookup = ChainLookup::over(&logs);
    let did = guardian.did();
    // The key `d2` was not yet added at the incept.
    assert_eq!(
        lookup
            .key_listed(&did, "d2", Some(&at_incept.hash))
            .unwrap(),
        KeyListing::Unlisted
    );
    // Revoked after the head: valid at the head.
    assert!(matches!(
        lookup
            .key_listed(&did, "d2", Some(&before_revoke.hash))
            .unwrap(),
        KeyListing::Valid {
            seq,
            revoked_later: Revocation::Unspecified,
            ..
        } if seq == before_revoke.seq
    ));
    // Revoked at the head: ended.
    assert_eq!(
        lookup
            .key_listed(&did, "d2", Some(&at_revoke.hash))
            .unwrap(),
        KeyListing::Revoked
    );
    // A head the log does not hold.
    let other = Hash::from("no event of the log has this hash");
    assert_eq!(
        lookup.key_listed(&did, "d2", Some(&other)),
        Err(LookupError::UnknownHead(other.clone()))
    );
    assert_eq!(
        lookup
            .key_listed(&did, "d7", Some(&at_revoke.hash))
            .unwrap(),
        KeyListing::Unlisted
    );
    assert_eq!(
        lookup.key_listed("did:scid:coasys:1:other", "d1", Some(&at_revoke.hash)),
        Err(LookupError::NoLog("did:scid:coasys:1:other".into()))
    );
}

// ---- recover: the other rules -----------------------------------------------------------------

#[test]
fn a_recover_has_no_proof_by_a_key_of_the_log() {
    let world = World::new();
    let logs = world.logs();
    let honest = world.recover_by(&[0, 2]);
    // The proof of the old master in place of the new master's.
    let mut by_old = honest.clone();
    by_old.proof.clear();
    build::cosign(&mut by_old, "m1", &world.owner.master).unwrap();
    assert_eq!(
        structure(&world.owner, &by_old).unwrap_err(),
        FoldError::BadProof("m1".into())
    );
    // The proof under the old master's id.
    let mut as_m0 = honest.clone();
    as_m0.proof.clear();
    build::cosign(&mut as_m0, "m0", &world.owner.master).unwrap();
    assert_eq!(
        structure(&world.owner, &as_m0).unwrap_err(),
        FoldError::MissingProof("m1".into())
    );
    // No proof at all.
    let mut bare = honest.clone();
    bare.proof.clear();
    assert_eq!(
        structure(&world.owner, &bare).unwrap_err(),
        FoldError::MissingProof("m1".into())
    );
    // The new master's proof and the old master's proof: an extra proof fails.
    let mut both = honest.clone();
    build::cosign(&mut both, "m0", &world.owner.master).unwrap();
    assert_eq!(
        structure(&world.owner, &both).unwrap_err(),
        FoldError::BadProof("m0".into())
    );
    // A device key's proof beside the new master's.
    let mut with_device = honest.clone();
    build::cosign(&mut with_device, "d1", &world.owner.dev()).unwrap();
    assert_eq!(
        structure(&world.owner, &with_device).unwrap_err(),
        FoldError::BadProof("d1".into())
    );
    checked(&world.owner, &logs, &honest).unwrap();
}

#[test]
fn a_recover_unlinks_exactly_the_active_device_keys() {
    let mut world = World::new();
    let honest = world.recover_by(&[0, 2]);
    // leaves a key out
    let short = changed(&world.owner, &honest, |op| match op {
        Op::Recover { unlink, .. } => {
            unlink.pop();
        }
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &short).unwrap_err(),
        FoldError::UnlinkMismatch
    );
    // names a key twice, or one that is not in the log
    let twice = changed(&world.owner, &honest, |op| match op {
        Op::Recover { unlink, .. } => unlink.push("d1".into()),
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &twice).unwrap_err(),
        FoldError::UnlinkMismatch
    );
    let unknown = changed(&world.owner, &honest, |op| match op {
        Op::Recover { unlink, .. } => unlink.push("d9".into()),
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &unknown).unwrap_err(),
        FoldError::UnlinkMismatch
    );
    // A key that was revoked earlier is not listed again: it has ended already.
    let mut other = World::new();
    other.owner.revoke(&["d2"]);
    let event = other.recover_by(&[0, 2]);
    match &event.op {
        Op::Recover { unlink, .. } => assert_eq!(unlink, &vec!["d1".to_string()]),
        _ => unreachable!(),
    }
    let logs = other.logs();
    let chain = checked(&other.owner, &logs, &event).unwrap();
    assert_eq!(chain.state().keys["d2"].revoked, Some(3));
    assert_eq!(chain.state().keys["d2"].unlinked, None);
    assert_eq!(chain.state().keys["d1"].unlinked, Some(4));
    // a log with no device key left recovers with an empty list; the credentials were made
    // while the owner's keys stood, and the revoke carries a `since` after them
    let g = [&world.guardians[0], &world.guardians[2]];
    let vrcs: Vec<_> = g
        .iter()
        .map(|p| world.owner.vrc_with(p, VRC_ISSUED_MS))
        .collect();
    world.owner.revoke_since(&["d1", "d2"], VRC_ISSUED_MS + 1);
    let (new, next) = world.owner.recovery_target();
    let mut approvals: Vec<_> = g
        .iter()
        .zip(vrcs)
        .map(|(p, vrc)| {
            let nonce = world.owner.nonce_for(p);
            world
                .owner
                .approval_with(p, &p.guardian_head(), &mk(&new), &next, &nonce, vrc)
        })
        .collect();
    approvals.sort_by(|a, b| a.guardian.cmp(&b.guardian));
    let event = world.owner.recover_event(&world.policy, approvals);
    match &event.op {
        Op::Recover { unlink, .. } => assert!(unlink.is_empty()),
        _ => unreachable!(),
    }
    checked(&world.owner, &world.logs(), &event).unwrap();
}

#[test]
fn the_new_master_must_be_new_and_ed25519() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    // the old master as the new one
    let same = changed(&world.owner, &honest, |op| match op {
        Op::Recover { new_master, .. } => *new_master = mk(&world.owner.master),
        _ => unreachable!(),
    });
    assert!(matches!(
        structure(&world.owner, &same).unwrap_err(),
        FoldError::DuplicateKey(_)
    ));
    // a device key as the new master
    let device = changed(&world.owner, &honest, |op| match op {
        Op::Recover { new_master, .. } => *new_master = mk(&world.owner.dev()),
        _ => unreachable!(),
    });
    assert!(matches!(
        structure(&world.owner, &device).unwrap_err(),
        FoldError::DuplicateKey(_)
    ));
    // an X25519 key
    let x25519 = changed(&world.owner, &honest, |op| match op {
        Op::Recover { new_master, .. } => *new_master = format2_enc(),
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &x25519).unwrap_err(),
        FoldError::UnsupportedKeyType
    );
    // a next-key commitment that is no multihash
    let bad_next = changed(&world.owner, &honest, |op| match op {
        Op::Recover { next, .. } => *next = "nonsense".into(),
        _ => unreachable!(),
    });
    assert!(matches!(
        structure(&world.owner, &bad_next).unwrap_err(),
        FoldError::Format(FormatError::BadHash(_))
    ));
}

#[test]
fn a_recover_after_a_rotate_is_refused_because_prev_moved() {
    let mut world = World::new();
    let logs = world.logs();
    // The guardians approved a recover of the head at seq 2; the words rotate first.
    let stale = world.recover_by(&[0, 2]);
    let stale_approvals = match &stale.op {
        Op::Recover { approvals, .. } => approvals.clone(),
        _ => unreachable!(),
    };
    world.owner.rotate(&[]);
    // The event as built points at the old head: the chain refuses it before any rule.
    let err = structure_chain(&world.owner, &stale).unwrap_err();
    assert!(
        matches!(err, ChainError::Prev { .. } | ChainError::Seq { .. }),
        "{err:?}"
    );
    // Rebuilt on the new head with the old approvals: they sign the old `prev`.
    let rebuilt = world.owner.recover_event(&world.policy, stale_approvals);
    let chain = structure(&world.owner, &rebuilt).unwrap();
    assert!(matches!(
        verify_recover(&chain, &ChainLookup::over(&logs)).unwrap_err(),
        FoldError::ApprovalBadSignature(_)
    ));
    // Approvals of the new head work.
    let fresh = world.recover_by(&[0, 2]);
    checked(&world.owner, &logs, &fresh).unwrap();
}

fn structure_chain(owner: &Person, event: &Event) -> Result<KelChain, ChainError<FoldError>> {
    let mut chain = owner.chain.clone();
    chain.append(&KelPolicy, event).map(|_| chain)
}

#[test]
fn a_recover_of_another_log_does_not_carry_over() {
    // The statement names the scid: the same guardians approving for one identity approve
    // nothing for another that has the same head position.
    let world = World::new();
    let logs = world.logs();
    let mut other = Person::new("ada2");
    other.add_device();
    other.guard(&world.policy);
    let (new, next) = other.recovery_target();
    let approvals = world.owner.approvals(&world.refs()[..2], &mk(&new), &next);
    let event = other.recover_event(&world.policy, approvals);
    let chain = structure(&other, &event).unwrap();
    assert!(matches!(
        verify_recover(&chain, &ChainLookup::over(&logs)).unwrap_err(),
        FoldError::ApprovalBadSignature(_)
    ));
}

// ---- where the guardians' keys are checked ----------------------------------------------------

#[test]
fn fold_and_import_refuse_a_recover_nobody_checked() {
    let world = World::new();
    let logs = world.logs();
    let honest = world.recover_by(&[0, 2]);
    let events = events_with(&world.owner, &honest);
    assert_eq!(
        fold(&events).unwrap_err(),
        ChainError::Policy(FoldError::ApprovalsUnchecked)
    );
    let json: Vec<Value> = events
        .iter()
        .map(|e| serde_json::to_value(e).unwrap())
        .collect();
    assert_eq!(
        fold_json(&json).unwrap_err(),
        ChainError::Policy(FoldError::ApprovalsUnchecked)
    );
    // The same events pass with the lookup.
    assert!(fold_with(&events, &ChainLookup::over(&logs)).is_ok());
    assert!(fold_json_with(&json, &ChainLookup::over(&logs)).is_ok());
    // import: refused, and the chain does not change.
    let mut chain = world.owner.chain.clone();
    let head = chain.head();
    assert_eq!(
        import(&mut chain, std::slice::from_ref(&honest)).unwrap_err(),
        ChainError::Policy(FoldError::ApprovalsUnchecked)
    );
    assert_eq!(chain.head(), head);
    assert!(chain.state().recovers.is_empty());
    // A batch without a recover goes through the plain import.
    let mut plain = world.owner.chain.clone();
    let add = {
        let mut o = world.owner.clone();
        o.add_device();
        o.events.last().unwrap().clone()
    };
    assert!(matches!(
        import(&mut plain, &[add]).unwrap(),
        ImportOutcome::Appended { .. }
    ));
}

#[test]
fn import_with_changes_nothing_when_an_approval_fails() {
    let world = World::new();
    let logs = world.logs();
    let (_, next) = world.owner.recovery_target();
    let thief = mk(&sk("thief"));
    let honest = world.recover_by(&[0, 2]);
    let forged = with_approvals(&world.owner, &honest, |a| {
        a[0] = world.owner.approval(&world.guardians[0], &thief, &next);
    });
    let mut chain = world.owner.chain.clone();
    let before = serde_json::to_value(chain.state()).unwrap();
    let head = chain.head();
    let err = import_with(&mut chain, &[forged], &ChainLookup::over(&logs)).unwrap_err();
    assert_eq!(
        err,
        ChainError::Policy(FoldError::ApprovalBadSignature(world.guardians[0].did()))
    );
    assert_eq!(chain.head(), head);
    assert_eq!(serde_json::to_value(chain.state()).unwrap(), before);
    assert!(chain.state().recovers.is_empty());
    // and the honest one still imports on the same chain
    assert!(import_with(&mut chain, &[honest], &ChainLookup::over(&logs)).is_ok());
}

// ---- the three options against a forged approval ----------------------------------------------

/// Option 1 (`fold` takes the lookup): the chain policy has no place for one. `ChainPolicy::apply`
/// takes the policy, the state and the entry; `KelPolicy` is a unit type that every caller of the
/// chain functions passes by reference.
#[test]
fn option_1_has_no_place_for_a_lookup_in_the_policy() {
    assert_eq!(std::mem::size_of::<KelPolicy>(), 0);
}

/// Option 2 (structure in `fold`, guardians in `verify_recover`) against the forged approval,
/// through every entry point: the checked ones refuse it; the plain ones refuse any recover;
/// the raw chain, which a store uses, accepts the structure, and `verify_recover` then refuses.
#[test]
fn option_2_refuses_a_forged_approval_in_every_checked_entry_point() {
    let world = World::new();
    let logs = world.logs();
    let (_, next) = world.owner.recovery_target();
    let honest = world.recover_by(&[0, 2]);
    let forged = with_approvals(&world.owner, &honest, |a| {
        a[0] = world
            .owner
            .approval(&world.guardians[0], &mk(&sk("thief")), &next);
    });
    let want = FoldError::ApprovalBadSignature(world.guardians[0].did());
    let lookup = ChainLookup::over(&logs);
    // fold_with, import_with
    let events = events_with(&world.owner, &forged);
    assert_eq!(
        fold_with(&events, &lookup).unwrap_err(),
        ChainError::Policy(want.clone())
    );
    let mut chain = world.owner.chain.clone();
    assert_eq!(
        import_with(&mut chain, std::slice::from_ref(&forged), &lookup).unwrap_err(),
        ChainError::Policy(want.clone())
    );
    // the plain entry points
    assert!(fold(&events).is_err());
    assert!(import(
        &mut world.owner.chain.clone(),
        std::slice::from_ref(&forged)
    )
    .is_err());
    // the raw chain accepts the structure: the hole that the store's append must close
    let raw = structure(&world.owner, &forged).unwrap();
    assert_eq!(raw.state().recovers.len(), 1);
    assert_eq!(verify_recover(&raw, &lookup).unwrap_err(), want);
}

#[test]
fn option_3_evidence_outgrows_an_event() {
    // A guardian with a log of ordinary length: a hundred devices linked over the years.
    let mut guardian = Person::new("bo");
    for _ in 0..120 {
        guardian.add_device();
    }
    let evidence = serde_json::to_string(&guardian.json()).unwrap();
    assert!(
        evidence.len() > EVENT_MAX_BYTES,
        "{} bytes of evidence for one approval, an event holds {EVENT_MAX_BYTES}",
        evidence.len()
    );
}

#[test]
fn verify_recovers_from_leaves_the_earlier_recovers_alone() {
    struct Down;
    impl LogLookup for Down {
        fn key_listed(
            &self,
            _: &str,
            _: &str,
            _: Option<&Hash>,
        ) -> Result<KeyListing, LookupError> {
            Err(LookupError::Failed("store down".into()))
        }
    }
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let chain = structure(&world.owner, &honest).unwrap();
    let at = honest.seq;
    let down = FoldError::GuardianLookupFailed("store down".into());
    // The recover is at `at`: a check from there on, and the check of all, both look at it.
    assert_eq!(verify_recovers_from(&chain, at, &Down).unwrap_err(), down);
    assert_eq!(verify_recover(&chain, &Down).unwrap_err(), down);
    // A check from the seq after it asks the lookup nothing, and with the lookup that has the
    // logs it also passes.
    verify_recovers_from(&chain, at + 1, &Down).unwrap();
    verify_recovers_from(&chain, at, &ChainLookup::over(&world.logs())).unwrap();
}

#[test]
fn a_guardian_that_is_not_a_person_is_refused() {
    use ad4m_identity_core::Kind;
    /// The lookup of the honest logs, except that the log of `not_a_person` answers with the
    /// kind `Group`: no log has that kind yet (`incept` refuses it), so the kind is injected.
    struct Kinds<'a> {
        inner: ChainLookup<'a>,
        not_a_person: String,
    }
    impl LogLookup for Kinds<'_> {
        fn key_listed(
            &self,
            did: &str,
            key_id: &str,
            at_head: Option<&Hash>,
        ) -> Result<KeyListing, LookupError> {
            Ok(match self.inner.key_listed(did, key_id, at_head)? {
                KeyListing::Valid {
                    sign,
                    seq,
                    revoked_later,
                    ..
                } if did == self.not_a_person => KeyListing::Valid {
                    sign,
                    kind: Kind::Group,
                    seq,
                    revoked_later,
                },
                other => other,
            })
        }
    }
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    let logs = world.logs();
    let chain = structure(&world.owner, &honest).unwrap();
    // The chain lookup reads the kind of the guardian's incept: a person.
    let head = g[0].guardian_head();
    assert!(matches!(
        ChainLookup::over(&logs)
            .key_listed(&g[0].did(), "d1", Some(&head.hash))
            .unwrap(),
        KeyListing::Valid {
            kind: Kind::Human,
            ..
        }
    ));
    // Persons only: the recover counts.
    verify_recover(&chain, &ChainLookup::over(&logs)).unwrap();
    // One guardian of the two that approved is not a person: the whole recover is refused, and
    // the error names that guardian, whichever one it is.
    for bad in [0, 2] {
        let lookup = Kinds {
            inner: ChainLookup::over(&logs),
            not_a_person: g[bad].did(),
        };
        assert_eq!(
            verify_recover(&chain, &lookup).unwrap_err(),
            FoldError::GuardianNotAPerson(g[bad].did()),
            "guardian {bad}"
        );
    }
    // A guardian that did not approve does not matter.
    let lookup = Kinds {
        inner: ChainLookup::over(&logs),
        not_a_person: g[1].did(),
    };
    verify_recover(&chain, &lookup).unwrap();
}
