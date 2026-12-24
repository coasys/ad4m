//! Format 2 of the key log: `guard` and `recover` (social recovery). Every rule of the format,
//! every forged variant of a `recover`, and the comparison of the three ways to check a
//! guardian's approval (`docs-src/identity/format-2-guardian-check.md`).
#![cfg(all(feature = "build", feature = "format-2"))]

mod format2;

use ad4m_identity_core::build;
use ad4m_identity_core::recovery::approval_statement;
use ad4m_identity_core::{
    event_hash, fold, fold_json, fold_json_with, fold_with, import, import_with, verify_recover,
    verify_signed, Approval, ChainError, ChainLookup, Event, FoldError, FormatError,
    GuardianPolicy, Hash, ImportOutcome, KelChain, KelPolicy, KeyListing, LogLookup, LookupError,
    Op, RecoverStatement, APPROVAL_DOMAIN, EVENT_MAX_BYTES,
};
use format2::{logs_of, mk, sk, Person, World};
use serde_json::{json, Value};
use std::collections::BTreeMap;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

fn policy_error(e: ChainError<FoldError>) -> FoldError {
    match e {
        ChainError::Policy(e) => e,
        other => panic!("not a policy error: {other:?}"),
    }
}

/// The structure rules only: the raw chain of the log, as a store appends.
fn structure(owner: &Person, event: &Event) -> Result<KelChain, FoldError> {
    let mut chain = owner.chain.clone();
    chain
        .append(&KelPolicy, event)
        .map(|_| chain)
        .map_err(policy_error)
}

/// The structure rules, then the approvals against the guardians' logs.
fn checked(
    owner: &Person,
    logs: &BTreeMap<String, KelChain>,
    event: &Event,
) -> Result<KelChain, FoldError> {
    let chain = structure(owner, event)?;
    verify_recover(&chain, &ChainLookup::new(logs))?;
    Ok(chain)
}

fn events_with(owner: &Person, last: &Event) -> Vec<Event> {
    let mut events = owner.events.clone();
    events.push(last.clone());
    events
}

/// `event` with its op changed by `f`, signed again by the new master (as `recover` is).
fn changed(owner: &Person, honest: &Event, f: impl FnOnce(&mut Op)) -> Event {
    let mut event = honest.clone();
    f(&mut event.op);
    event.proof.clear();
    let id = owner.chain.state().next_master_id();
    let (new, _) = owner.recovery_target();
    build::cosign(&mut event, &id, &new).unwrap();
    event
}

fn with_approvals(owner: &Person, honest: &Event, f: impl FnOnce(&mut Vec<Approval>)) -> Event {
    changed(owner, honest, |op| match op {
        Op::Recover { approvals, .. } => f(approvals),
        _ => unreachable!(),
    })
}

/// An owner `ada` that committed to `policy` (the same DID as the world's owner).
fn guarded_by(policy: &GuardianPolicy) -> Person {
    let mut owner = Person::new("ada");
    owner.add_device();
    owner.guard(policy);
    owner
}

// ---- guard ------------------------------------------------------------------------------------

#[test]
fn a_guard_commits_the_log_to_a_policy_hash() {
    let world = World::new();
    let state = world.owner.chain.state();
    let hash = ad4m_identity_core::policy_hash(&world.policy).unwrap();
    assert_eq!(state.recovery.as_ref(), Some(&hash));
    assert_eq!(state.guard_seq, Some(2));
    assert_eq!(state.format, 2);
    // The hash is multihash(JCS(policy)) and hides the guardians: the event holds only the hash.
    let guard = world.owner.events.last().unwrap();
    assert_eq!(guard.format, "coasys/2");
    let text = serde_json::to_string(guard).unwrap();
    for g in &world.policy.guardians {
        assert!(!text.contains(g));
    }
    assert!(matches!(&guard.op, Op::Guard { recovery } if recovery == &hash));
}

#[test]
fn a_later_guard_replaces_the_commitment() {
    let mut world = World::new();
    let mut other = world.policy.clone();
    other.threshold = 3;
    world.owner.guard(&other);
    let state = world.owner.chain.state();
    assert_eq!(
        state.recovery,
        Some(ad4m_identity_core::policy_hash(&other).unwrap())
    );
    assert_eq!(state.guard_seq, Some(3));
    // The first policy no longer opens a recover.
    let event = world.recover_by(&[0, 2]);
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::PolicyHashMismatch
    );
}

#[test]
fn a_guard_needs_the_master_key_and_no_other_key() {
    let world = World::new();
    let hash = ad4m_identity_core::policy_hash(&world.policy).unwrap();
    // by a device key
    let mut event = build::guard_unsigned(&world.owner.chain, &hash).unwrap();
    build::cosign(&mut event, "d1", &world.owner.dev()).unwrap();
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::MissingProof("m0".into())
    );
    // by a key that is no key of the log
    let mut event = build::guard_unsigned(&world.owner.chain, &hash).unwrap();
    build::cosign(&mut event, "m0", &sk("thief")).unwrap();
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::BadProof("m0".into())
    );
    // a hash that is no multihash
    let mut event = build::guard_unsigned(&world.owner.chain, &"nonsense".to_string()).unwrap();
    build::cosign(&mut event, "m0", &world.owner.master).unwrap();
    assert!(matches!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::Format(FormatError::BadHash(_))
    ));
}

// ---- format rules -----------------------------------------------------------------------------

#[test]
fn the_first_format_2_event_links_to_the_format_1_hash_before_it() {
    let world = World::new();
    let events = &world.owner.events;
    assert_eq!(events[1].format, "coasys/1");
    let guard = &events[2];
    assert_eq!(guard.format, "coasys/2");
    assert_eq!(guard.prev.as_ref(), Some(&event_hash(&events[1]).unwrap()));
    // The format-1 events keep their hashes: format 2 changes no earlier hash.
    let hashes = world.owner.chain.hashes();
    for (event, hash) in events.iter().zip(hashes) {
        assert_eq!(&event_hash(event).unwrap(), hash);
    }
    // The hash of an event is the hash of its JCS without the proof, in both formats.
    let mut bare = guard.clone();
    bare.proof.clear();
    assert_eq!(event_hash(&bare).unwrap(), event_hash(guard).unwrap());
}

#[test]
fn guard_and_recover_belong_to_format_2_only() {
    let world = World::new();
    // On the wire: format 1 has no such op.
    let mut value = serde_json::to_value(world.owner.events.last().unwrap()).unwrap();
    value["format"] = json!("coasys/1");
    assert!(matches!(
        Event::from_json(&value).unwrap_err(),
        FoldError::Format(FormatError::UnknownOp(op)) if op == "guard"
    ));
    // As a value of the type: the fold refuses the op under a format-1 event.
    let mut young = Person::new("ada");
    young.add_device();
    let mut event = young.guard_event(&world.policy);
    event.format = "coasys/1".into();
    event.proof.clear();
    build::cosign(&mut event, "m0", &young.master).unwrap();
    assert_eq!(
        structure(&young, &event).unwrap_err(),
        FoldError::OpNotInFormat {
            op: "guard",
            format: "coasys/1".into()
        }
    );
    // A format-2 event may not carry a member that the op does not have.
    let mut value = serde_json::to_value(world.owner.events.last().unwrap()).unwrap();
    value["extra"] = json!(1);
    assert!(matches!(
        Event::from_json(&value).unwrap_err(),
        FoldError::Format(FormatError::UnknownField(f)) if f == "extra"
    ));
}

#[test]
fn the_format_never_decreases() {
    let mut world = World::new();
    // A format-1 rotate after the guard.
    let mut event = world.owner.rotate_event(&[]);
    assert_eq!(
        event.format, "coasys/2",
        "the builder follows the log's format"
    );
    event.format = "coasys/1".into();
    event.proof.clear();
    build::cosign(&mut event, "m1", &world.owner.pending.0).unwrap();
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::FormatDecrease { from: 2, to: 1 }
    );
    // The same rotate in format 2 is accepted, and the log stays in format 2.
    world.owner.rotate(&[]);
    assert_eq!(world.owner.chain.state().format, 2);
}

#[test]
fn a_log_opens_in_format_1() {
    let world = World::new();
    let mut value = serde_json::to_value(&world.owner.events[0]).unwrap();
    value["format"] = json!("coasys/2");
    let err = fold_json(&[value]).unwrap_err();
    let ChainError::Policy(FoldError::Format(version)) = err else {
        panic!("not a format error");
    };
    assert_eq!(
        version,
        FormatError::Version {
            format: "coasys/2".into(),
            seq: Some(0)
        }
    );
    // At seq 0 it is not a later format of an identity that exists.
    assert_eq!(version.later_format(), None);
}

#[test]
fn a_rotate_by_the_committed_next_key_is_accepted_at_any_seq() {
    let mut world = World::new();
    // after the guard
    world.owner.rotate(&[]);
    assert_eq!(world.owner.events.last().unwrap().format, "coasys/2");
    assert_eq!(world.owner.chain.state().masters.len(), 2);
    // and again, and after more adds
    world.owner.add_device();
    world.owner.rotate(&["d1"]);
    assert_eq!(world.owner.chain.state().masters.len(), 3);
    // A format-2 rotate may end the log, as in format 1.
    let event = {
        let owner = &world.owner;
        build::rotate(&owner.chain, &owner.pending.0, &owner.pending.1, None, &[]).unwrap()
    };
    let chain = structure(&world.owner, &event).unwrap();
    assert!(chain.state().ended);
}

#[test]
fn a_rotate_by_the_words_leaves_a_guard_in_place() {
    // A known gap, pinned: the 12 words rotate the master, and the guard of the master before
    // it stays in force. The guardians then still recover the identity from the words' holder.
    let mut world = World::new();
    let before = world.owner.chain.state().recovery.clone();
    world.owner.rotate(&[]);
    assert_eq!(world.owner.chain.state().recovery, before);
    assert!(before.is_some());
}

// ---- recover: the accepted path ---------------------------------------------------------------

#[test]
fn a_recover_by_enough_guardians_hands_the_identity_to_a_new_master() {
    let mut world = World::new();
    let logs = world.logs();
    let did = world.owner.did();
    let event = world.recover_by(&[0, 2]);
    let (new, next) = world.owner.recovery_target();
    let mut chain = world.owner.chain.clone();
    let outcome = import_with(
        &mut chain,
        std::slice::from_ref(&event),
        &ChainLookup::new(&logs),
    )
    .unwrap();
    assert!(matches!(outcome, ImportOutcome::Appended { .. }));
    let state = chain.state();
    // The DID stays, the new master is in force, the old master and every device key ended.
    assert_eq!(state.did, did);
    assert_eq!(state.format, 2);
    assert_eq!(state.masters.len(), 2);
    assert_eq!(state.masters[0].revoked, Some(3));
    assert_eq!(state.current_master().unwrap().sign, mk(&new));
    assert_eq!(state.current_master().unwrap().id, "m1");
    assert_eq!(state.next.as_ref(), Some(&next));
    for id in ["d1", "d2"] {
        assert_eq!(state.keys[id].unlinked, Some(3), "{id}");
        assert!(state.key_valid_at(id, 2));
        assert!(!state.key_valid_at(id, 3));
        // unlinked, never revoked: what the keys signed before stays valid
        assert_eq!(state.keys[id].revoked, None);
    }
    // The policy is revealed, so the commitment is spent.
    assert_eq!(state.recovery, None);
    assert_eq!(state.guard_seq, None);
    assert_eq!(state.recovers.len(), 1);
    // The event round-trips through JSON and folds the same through the checked entry.
    let value = serde_json::to_value(&event).unwrap();
    assert_eq!(Event::from_json(&value).unwrap(), event);
    let events = events_with(&world.owner, &event);
    let again = fold_with(&events, &ChainLookup::new(&logs)).unwrap();
    assert_eq!(again.hashes(), chain.hashes());
    assert_eq!(
        serde_json::to_value(again.state()).unwrap(),
        serde_json::to_value(state).unwrap()
    );
    // The new master works the log, and the old master does not.
    world.owner.push(event);
    world.owner.took_recover();
    let id = world.owner.add_device();
    assert_eq!(id, "d3");
    let mut stale = build::add_unsigned(
        &world.owner.chain,
        ad4m_identity_core::DeviceKey {
            id: "d4".into(),
            sign: mk(&sk("late")),
            enc: format2_enc(),
            life: ad4m_identity_core::KeyLife::Standing,
        },
        "offer",
        "z3coSig",
    )
    .unwrap();
    build::cosign(&mut stale, "m1", &sk("ada master 0")).unwrap();
    assert!(structure(&world.owner, &stale).is_err());
    // And the new master's committed next key rotates, in format 2.
    world.owner.rotate(&[]);
    assert_eq!(world.owner.chain.state().masters.len(), 3);
}

fn format2_enc() -> String {
    ad4m_identity_core::encode_x25519_multikey(&{
        let mut key = ad4m_hash_chain::sha256(b"enc late");
        key[31] &= 0x7f;
        key
    })
}

#[test]
fn every_guardian_may_approve() {
    let world = World::new();
    let logs = world.logs();
    let event = world.recover_by(&[0, 1, 2]);
    checked(&world.owner, &logs, &event).unwrap();
}

#[test]
fn a_recover_cannot_follow_a_recover_without_a_new_guard() {
    let mut world = World::new();
    let logs = world.logs();
    let event = world.recover_by(&[0, 2]);
    let first_approvals = match &event.op {
        Op::Recover { approvals, .. } => approvals.clone(),
        _ => unreachable!(),
    };
    world.owner.push(event);
    world.owner.took_recover();
    // The policy is revealed and the commitment spent.
    let again = world.recover_by(&[0, 2]);
    assert_eq!(
        structure(&world.owner, &again).unwrap_err(),
        FoldError::NoGuardians
    );
    // A new master guards afresh, and the first recover's approvals do not carry over: they
    // sign the old head and the old new master.
    world.owner.guard(&world.policy);
    let replay = world.owner.recover_event(&world.policy, first_approvals);
    let chain = structure(&world.owner, &replay).unwrap();
    assert!(matches!(
        verify_recover(&chain, &ChainLookup::new(&logs)).unwrap_err(),
        FoldError::ApprovalBadSignature(_)
    ));
    // Fresh approvals work.
    let fresh = world.recover_by(&[1, 2]);
    checked(&world.owner, &logs, &fresh).unwrap();
}

// ---- recover: the policy ----------------------------------------------------------------------

#[test]
fn a_policy_that_breaks_a_rule_is_refused_when_the_recover_reveals_it() {
    let world = World::new();
    let g = world.refs();
    let owner_did = world.owner.did();
    let cases: Vec<(&str, GuardianPolicy, FoldError)> = vec![
        (
            "threshold 0",
            {
                let mut p = world.policy.clone();
                p.threshold = 0;
                p
            },
            FoldError::ThresholdOutOfRange {
                threshold: 0,
                guardians: 3,
            },
        ),
        (
            "threshold above the guardians",
            {
                let mut p = world.policy.clone();
                p.threshold = 4;
                p
            },
            FoldError::ThresholdOutOfRange {
                threshold: 4,
                guardians: 3,
            },
        ),
        (
            "no guardians",
            {
                let mut p = world.policy.clone();
                p.guardians.clear();
                p.threshold = 1;
                p
            },
            FoldError::ThresholdOutOfRange {
                threshold: 1,
                guardians: 0,
            },
        ),
        (
            "a duplicate guardian",
            {
                let mut p = world.policy.clone();
                p.guardians = vec![g[0].did(), g[0].did(), g[1].did()];
                p.guardians.sort();
                p
            },
            FoldError::DuplicateGuardian(g[0].did()),
        ),
        (
            "guardians out of order",
            {
                let mut p = world.policy.clone();
                p.guardians.reverse();
                p
            },
            FoldError::GuardiansNotSorted,
        ),
        (
            "the owner is a guardian",
            {
                let mut p = world.policy.clone();
                p.guardians[0] = owner_did.clone();
                p.guardians.sort();
                p
            },
            FoldError::OwnerIsGuardian,
        ),
        (
            "a guardian that is no DID",
            {
                let mut p = world.policy.clone();
                p.guardians = vec!["did:key:z6Mkbare".into(), g[0].did()];
                p.guardians.sort();
                p
            },
            FoldError::GuardianNotDid("did:key:z6Mkbare".into()),
        ),
        (
            "a bad salt",
            {
                let mut p = world.policy.clone();
                p.salt = "short".into();
                p
            },
            FoldError::Format(FormatError::BadSalt("short".into())),
        ),
    ];
    for (name, policy, want) in cases {
        // The guard accepts any hash: the policy stays private until the recover reveals it.
        let owner = guarded_by(&policy);
        let event = owner.honest_recover(&policy, &[g[0], g[1]]);
        assert_eq!(structure(&owner, &event).unwrap_err(), want, "{name}");
    }
}

#[test]
fn a_recover_reveals_the_policy_the_log_committed_to() {
    let world = World::new();
    let g = world.refs();
    // a policy that differs in one number
    let mut other = world.policy.clone();
    other.delay_s += 1;
    let event = world.owner.honest_recover(&other, &[g[0], g[2]]);
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::PolicyHashMismatch
    );
    // a policy with another salt
    let mut other = world.policy.clone();
    other.salt = format2::salt_of("another");
    let event = world.owner.honest_recover(&other, &[g[0], g[2]]);
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::PolicyHashMismatch
    );
    // a log with no guard at all
    let mut bare = Person::new("ada");
    bare.add_device();
    let event = bare.honest_recover(&world.policy, &[g[0], g[2]]);
    assert_eq!(
        structure(&bare, &event).unwrap_err(),
        FoldError::NoGuardians
    );
}

#[test]
fn the_policy_hash_is_the_jcs_multihash_of_the_camel_case_policy() {
    let policy = GuardianPolicy {
        guardians: vec!["did:scid:coasys:1:a".into()],
        threshold: 1,
        delay_s: 5,
        salt: "s".into(),
    };
    let value = serde_json::to_value(&policy).unwrap();
    assert_eq!(
        value,
        json!({"guardians": ["did:scid:coasys:1:a"], "threshold": 1, "delayS": 5, "salt": "s"})
    );
    let text = ad4m_hash_chain::canonical_json(&value).unwrap();
    assert_eq!(
        text,
        r#"{"delayS":5,"guardians":["did:scid:coasys:1:a"],"salt":"s","threshold":1}"#
    );
    assert_eq!(
        ad4m_identity_core::policy_hash(&policy).unwrap(),
        ad4m_hash_chain::hash_bytes(text.as_bytes())
    );
    // A policy with an unknown member does not parse.
    let mut bad = value;
    bad["extra"] = json!(1);
    assert!(serde_json::from_value::<GuardianPolicy>(bad).is_err());
}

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
        let statement = approval_statement(&world.owner.chain, &mk(&new), &next);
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
        let statement = approval_statement(&world.owner.chain, &mk(&new), &next);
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
        let statement = approval_statement(&world.owner.chain, &mk(&new), &next);
        a[0] = ad4m_identity_core::recovery::sign_approval(
            &statement,
            &g[0].did(),
            "m0",
            &g[0].master,
        )
        .unwrap();
    });
    assert_eq!(
        checked(&world.owner, &logs, &by_master).unwrap_err(),
        FoldError::GuardianKeyUnlisted(g[0].did())
    );
}

#[test]
fn an_approval_of_a_guardian_whose_key_ended_is_refused() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let g = world.refs();
    // revoked
    let mut revoked = g[2].clone();
    revoked.revoke(&["d1"]);
    let mut logs = world.logs();
    logs.insert(revoked.did(), revoked.chain.clone());
    assert_eq!(
        checked(&world.owner, &logs, &honest).unwrap_err(),
        FoldError::GuardianKeyRevoked(g[2].did())
    );
    // unlinked
    let mut unlinked = g[0].clone();
    let event = build::unlink(&unlinked.chain, &unlinked.master, &"d1".to_string()).unwrap();
    unlinked.push(event);
    let mut logs = world.logs();
    logs.insert(unlinked.did(), unlinked.chain.clone());
    assert_eq!(
        checked(&world.owner, &logs, &honest).unwrap_err(),
        FoldError::GuardianKeyRevoked(g[0].did())
    );
    // a guardian log that ended
    let mut ended = g[0].clone();
    let event = build::rotate(&ended.chain, &ended.pending.0, &ended.pending.1, None, &[]).unwrap();
    ended.push(event);
    let mut logs = world.logs();
    logs.insert(ended.did(), ended.chain.clone());
    assert_eq!(
        checked(&world.owner, &logs, &honest).unwrap_err(),
        FoldError::GuardianKeyRevoked(g[0].did())
    );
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
            Err(LookupError("store down".into()))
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
    let at_incept = guardian.chain.head().hash;
    guardian.revoke(&["d1"]);
    let logs = logs_of(&[&guardian]);
    let lookup = ChainLookup::new(&logs);
    let did = guardian.did();
    assert!(matches!(
        lookup.key_listed(&did, "d1", Some(&at_incept)).unwrap(),
        KeyListing::Valid { .. }
    ));
    assert_eq!(
        lookup.key_listed(&did, "d1", None).unwrap(),
        KeyListing::Revoked
    );
    assert_eq!(
        lookup
            .key_listed(&did, "d1", Some(&"Qmnotahead".to_string()))
            .unwrap(),
        KeyListing::LogUnavailable
    );
    assert_eq!(
        lookup.key_listed(&did, "d7", None).unwrap(),
        KeyListing::Unlisted
    );
    assert_eq!(
        lookup
            .key_listed("did:scid:coasys:1:other", "d1", None)
            .unwrap(),
        KeyListing::LogUnavailable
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
    // a log with no device key left recovers with an empty list
    world.owner.revoke(&["d1", "d2"]);
    let event = world.recover_by(&[0, 2]);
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
        verify_recover(&chain, &ChainLookup::new(&logs)).unwrap_err(),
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
        verify_recover(&chain, &ChainLookup::new(&logs)).unwrap_err(),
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
    assert!(fold_with(&events, &ChainLookup::new(&logs)).is_ok());
    assert!(fold_json_with(&json, &ChainLookup::new(&logs)).is_ok());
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
    let err = import_with(&mut chain, &[forged], &ChainLookup::new(&logs)).unwrap_err();
    assert_eq!(
        err,
        ChainError::Policy(FoldError::ApprovalBadSignature(world.guardians[0].did()))
    );
    assert_eq!(chain.head(), head);
    assert_eq!(serde_json::to_value(chain.state()).unwrap(), before);
    assert!(chain.state().recovers.is_empty());
    // and the honest one still imports on the same chain
    assert!(import_with(&mut chain, &[honest], &ChainLookup::new(&logs)).is_ok());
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
    let lookup = ChainLookup::new(&logs);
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

/// Option 3 (each approval carries evidence: the guardian's log at the time of approval) as a
/// model on the public API. The evidence proves that the key was listed at the time; it cannot
/// show that the guardian revoked it since, and a log of evidence does not fit an event.
#[test]
fn option_3_accepts_an_approval_of_a_key_the_guardian_has_since_revoked() {
    fn option_3_accepts(
        statement: &RecoverStatement,
        approval: &Approval,
        evidence: &[Value],
    ) -> bool {
        let Ok(chain) = fold_json(evidence) else {
            return false;
        };
        let logs = BTreeMap::from([(chain.state().did.clone(), chain)]);
        let Ok(KeyListing::Valid { sign }) =
            ChainLookup::new(&logs).key_listed(&approval.guardian, &approval.key_id, None)
        else {
            return false;
        };
        let sig = bs58::decode(&approval.sig).into_vec().unwrap_or_default();
        approval.guardian == chain_did(evidence)
            && verify_signed(APPROVAL_DOMAIN, statement, &sign, &sig)
    }
    fn chain_did(evidence: &[Value]) -> String {
        fold_json(evidence).unwrap().state().did.clone()
    }

    let world = World::new();
    let g = world.refs();
    let (new, next) = world.owner.recovery_target();
    let statement = approval_statement(&world.owner.chain, &mk(&new), &next);
    // The guardian's device is stolen. The thief signs an approval; the evidence is the
    // guardian's log as it was before the guardian revoked the key.
    let stale_evidence = g[0].json();
    let thief_approval = world.owner.approval(g[0], &mk(&new), &next);
    assert!(option_3_accepts(
        &statement,
        &thief_approval,
        &stale_evidence
    ));
    // The guardian then revokes the key. Option 3 cannot know: the evidence is the thief's to give.
    let mut revoked = g[0].clone();
    revoked.revoke(&["d1"]);
    let mut logs = world.logs();
    logs.insert(revoked.did(), revoked.chain.clone());
    let honest = world.recover_by(&[0, 2]);
    // Option 2 asks the log of the guardian and refuses.
    assert_eq!(
        checked(&world.owner, &logs, &honest).unwrap_err(),
        FoldError::GuardianKeyRevoked(g[0].did())
    );
    // Evidence made of a log that is not the guardian's does not pass either.
    assert!(!option_3_accepts(&statement, &thief_approval, &g[1].json()));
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
