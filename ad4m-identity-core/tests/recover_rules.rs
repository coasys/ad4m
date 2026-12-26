//! Format 2 of the key log: `guard`, the format rules, the `rotate` that carries a `recovery`, the
//! accepted path of a `recover` and the guardian policy. The approvals of a `recover` and the
//! three ways to check them are in `recover.rs`.
#![cfg(all(feature = "build", feature = "format-2"))]

mod format2;

use ad4m_identity_core::build;
use ad4m_identity_core::{
    event_hash, fold_json, fold_with, import_with, verify_recover, ChainError, ChainLookup, Event,
    FoldError, FormatError, GuardianPolicy, ImportOutcome, Op,
};
use format2::{
    checked, events_with, format2_enc, guarded_by, mk, sk, structure, Person, World, VRC_ISSUED_MS,
};
use serde_json::json;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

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

// ---- rotate: the words replace the guard ------------------------------------------------------

/// What a thief with the master key does, and the words do after it: a thief guards the log with
/// its own guardians. Returns the owner's world, with the thief's guard as the last event.
fn stolen_and_guarded_by_a_thief() -> (World, GuardianPolicy) {
    let mut world = World::new();
    let eve = Person::new("eve");
    let fay = Person::new("fay");
    let thief = Person::policy(&[&eve, &fay], 2);
    world.owner.guard(&thief);
    (world, thief)
}

#[test]
fn a_rotate_without_a_recovery_keeps_the_guard_in_place() {
    let mut world = World::new();
    let before = world.owner.chain.state().recovery.clone();
    assert!(before.is_some());
    world.owner.rotate(&[]);
    let state = world.owner.chain.state();
    assert_eq!(state.recovery, before);
    assert_eq!(state.guard_seq, Some(2));
    // The event has no `recovery` member on the wire.
    let value = serde_json::to_value(world.owner.events.last().unwrap()).unwrap();
    assert!(value.get("recovery").is_none());
}

#[test]
fn a_rotate_with_a_recovery_replaces_the_policy_hash_at_once() {
    let (mut world, thief) = stolen_and_guarded_by_a_thief();
    let thief_hash = ad4m_identity_core::policy_hash(&thief).unwrap();
    assert_eq!(world.owner.chain.state().recovery, Some(thief_hash));
    // The 12 words rotate and name the owner's own policy again, in the same event.
    world.owner.rotate_guarding(&[], &world.policy);
    let state = world.owner.chain.state();
    let own = ad4m_identity_core::policy_hash(&world.policy).unwrap();
    assert_eq!(state.recovery, Some(own));
    assert_eq!(state.guard_seq, Some(world.owner.events.len() as u64 - 1));
    // The event carries the hash as its `recovery` member and keeps format 2.
    let last = world.owner.events.last().unwrap();
    assert_eq!(last.format, "coasys/2");
    let value = serde_json::to_value(last).unwrap();
    assert_eq!(value["recovery"], json!(state.recovery));
    assert_eq!(Event::from_json(&value).unwrap(), *last);
    // The thief's guardians open nothing now: a recover that reveals the thief's policy fails.
    let eve = Person::new("eve");
    let fay = Person::new("fay");
    let by_thief = world.owner.honest_recover(&thief, &[&eve, &fay]);
    assert_eq!(
        structure(&world.owner, &by_thief).unwrap_err(),
        FoldError::PolicyHashMismatch
    );
    // The owner's guardians open it.
    let logs = world.logs();
    let by_owner = world.recover_by(&[0, 2]);
    checked(&world.owner, &logs, &by_owner).unwrap();
}

#[test]
fn a_rotate_with_a_recovery_works_on_a_log_that_never_had_a_guard() {
    let mut young = Person::new("ada");
    young.add_device();
    assert_eq!(young.chain.state().recovery, None);
    let g = World::new();
    young.rotate_guarding(&[], &g.policy);
    let state = young.chain.state();
    assert_eq!(state.format, 2);
    assert_eq!(
        state.recovery,
        Some(ad4m_identity_core::policy_hash(&g.policy).unwrap())
    );
    assert_eq!(state.guard_seq, Some(2));
}

#[test]
fn a_rotate_with_a_recovery_belongs_to_format_2_only() {
    let world = World::new();
    let event = world.owner.rotate_guarding_event(&[], &world.policy);
    // On the wire: a format-1 rotate has no `recovery` member.
    let mut value = serde_json::to_value(&event).unwrap();
    value["format"] = json!("coasys/1");
    assert!(matches!(
        Event::from_json(&value).unwrap_err(),
        FoldError::Format(FormatError::UnknownField(f)) if f == "recovery"
    ));
    // As a value: the fold refuses it under format 1, on a log still in format 1.
    let mut young = Person::new("ada");
    young.add_device();
    let mut event = young.rotate_guarding_event(&[], &world.policy);
    event.format = "coasys/1".into();
    event.proof.clear();
    build::cosign(&mut event, "m1", &young.pending.0).unwrap();
    assert_eq!(
        structure(&young, &event).unwrap_err(),
        FoldError::OpNotInFormat {
            op: "rotate",
            format: "coasys/1".into()
        }
    );
    // A format-1 rotate keeps its wire form exactly: no `recovery`, and it parses as before.
    let plain = young.rotate_event(&[]);
    let mut value = serde_json::to_value(&plain).unwrap();
    value["format"] = json!("coasys/1");
    let parsed = Event::from_json(&value).unwrap();
    assert!(matches!(parsed.op, Op::Rotate { recovery: None, .. }));
}

#[test]
fn a_rotate_with_a_recovery_that_is_no_multihash_is_refused() {
    let world = World::new();
    let mut event = world.owner.rotate_guarding_event(&[], &world.policy);
    if let Op::Rotate { recovery, .. } = &mut event.op {
        *recovery = Some("nonsense".into());
    }
    event.proof.clear();
    build::cosign(&mut event, "m1", &world.owner.pending.0).unwrap();
    assert!(matches!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::Format(FormatError::BadHash(_))
    ));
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
        &ChainLookup::over(&logs),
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
    let again = fold_with(&events, &ChainLookup::over(&logs)).unwrap();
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
    // The credentials of the second recover are made now: the first recover ends the owner's
    // device keys, and a credential cannot be made with an ended key.
    let later: Vec<_> = [1, 2]
        .iter()
        .map(|i| world.owner.vrc_with(&world.guardians[*i], VRC_ISSUED_MS))
        .collect();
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
        verify_recover(&chain, &ChainLookup::over(&logs)).unwrap_err(),
        FoldError::ApprovalBadSignature(_)
    ));
    // Fresh approvals work.
    let (new, next) = world.owner.recovery_target();
    let mut approvals: Vec<_> = [1, 2]
        .iter()
        .zip(later)
        .map(|(i, vrc)| {
            let guardian = &world.guardians[*i];
            let nonce = world.owner.nonce_for(guardian);
            let head = guardian.guardian_head();
            world
                .owner
                .approval_with(guardian, &head, &mk(&new), &next, &nonce, vrc)
        })
        .collect();
    approvals.sort_by(|a, b| a.guardian.cmp(&b.guardian));
    let fresh = world.owner.recover_event(&world.policy, approvals);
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
