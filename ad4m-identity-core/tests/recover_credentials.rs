//! Format 2 of the key log: what an approval of a `recover` must carry besides its signature. A
//! guardian holds a relationship credential with the identity it guards, and the approval signs
//! over a nonce that the recovering device issued (`docs-src/identity/format-2-guardian-check.md`,
//! "The credential and the nonce"). The age of the credential needs a clock; the store checks it
//! (`identity-store/tests/pending.rs`).
#![cfg(all(feature = "build", feature = "format-2"))]

mod format2;

use ad4m_identity_core::{Approval, FoldError, Op};
use format2::{changed, checked, mk, structure, with_approvals, Person, World, VRC_ISSUED_MS};

/// `honest` with the approval of the guardian `index` replaced.
fn with_first(world: &World, f: impl FnOnce(&mut Approval)) -> ad4m_identity_core::Event {
    let honest = world.recover_by(&[0, 2]);
    with_approvals(&world.owner, &honest, |a| f(&mut a[0]))
}

#[test]
fn an_approval_with_a_valid_credential_and_an_issued_nonce_counts() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    checked(&world.owner, &world.logs(), &honest).unwrap();
    // The event lists the nonces of its approvals, and each approval carries its credential.
    let Op::Recover {
        nonces, approvals, ..
    } = &honest.op
    else {
        unreachable!()
    };
    assert_eq!(nonces.len(), 2);
    for approval in approvals {
        assert!(nonces.contains(&approval.nonce));
        let vrc = approval.vrc.as_ref().unwrap();
        assert_eq!(
            vrc.partner_of(&approval.guardian),
            Some(world.owner.did().as_str())
        );
    }
}

#[test]
fn an_approval_without_a_credential_is_refused() {
    let world = World::new();
    let g = world.refs();
    let event = with_first(&world, |a| a.vrc = None);
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::ApprovalNoCredential(g[0].did())
    );
}

#[test]
fn a_credential_that_links_another_identity_is_refused() {
    let world = World::new();
    let logs = world.logs();
    let g = world.refs();
    let (new, next) = world.owner.recovery_target();
    let eve = Person::new("eve");
    // The guardian's credential with a third person, signed into the approval.
    let with_eve = g[0].vrc_with(&eve, VRC_ISSUED_MS);
    // A credential between two guardians does not link the guardian and the owner either.
    let with_guardian = g[0].vrc_with(g[1], VRC_ISSUED_MS);
    for vrc in [with_eve, with_guardian] {
        let approval = world.owner.approval_with(
            g[0],
            &g[0].guardian_head(),
            &mk(&new),
            &next,
            &world.owner.nonce_for(g[0]),
            vrc,
        );
        let honest = world.recover_by(&[0, 2]);
        let event = with_approvals(&world.owner, &honest, |a| a[0] = approval);
        assert_eq!(
            checked(&world.owner, &logs, &event).unwrap_err(),
            FoldError::CredentialNotBetween(g[0].did())
        );
    }
}

#[test]
fn a_credential_that_does_not_stand_is_refused() {
    let world = World::new();
    let logs = world.logs();
    let g = world.refs();
    let (new, next) = world.owner.recovery_target();
    // Terms changed after the signatures: the id no longer matches.
    let mut forged = world.owner.vrc_with(g[0], VRC_ISSUED_MS);
    forged.context = "forged".into();
    let approval = world.owner.approval_with(
        g[0],
        &g[0].guardian_head(),
        &mk(&new),
        &next,
        &world.owner.nonce_for(g[0]),
        forged,
    );
    let honest = world.recover_by(&[0, 2]);
    let event = with_approvals(&world.owner, &honest, |a| a[0] = approval);
    assert!(matches!(
        checked(&world.owner, &logs, &event).unwrap_err(),
        FoldError::CredentialInvalid { guardian, .. } if guardian == g[0].did()
    ));
}

#[test]
fn another_credential_of_the_same_pair_breaks_the_signature() {
    // The approval signs the id of its credential: swapping in another credential of the same
    // two people (made later) does not verify.
    let world = World::new();
    let g = world.refs();
    let other = world.owner.vrc_with(g[0], VRC_ISSUED_MS + 1);
    let event = with_first(&world, |a| a.vrc = Some(other));
    assert_eq!(
        checked(&world.owner, &world.logs(), &event).unwrap_err(),
        FoldError::ApprovalBadSignature(g[0].did())
    );
}

#[test]
fn an_approval_without_a_nonce_is_refused() {
    let world = World::new();
    let g = world.refs();
    for nonce in ["", "short", "0OIl-not-base58-but-22ch"] {
        let event = with_first(&world, |a| a.nonce = nonce.into());
        assert_eq!(
            structure(&world.owner, &event).unwrap_err(),
            FoldError::ApprovalNonceMissing(g[0].did()),
            "{nonce:?}"
        );
    }
}

#[test]
fn a_nonce_the_recovering_device_did_not_issue_is_refused() {
    let world = World::new();
    let g = world.refs();
    let honest = world.recover_by(&[0, 2]);
    // The list names other nonces than the approvals carry.
    let stranger = world.owner.nonce_for(&Person::new("stranger"));
    let event = changed(&world.owner, &honest, |op| match op {
        Op::Recover { nonces, .. } => nonces[0] = stranger.clone(),
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::ApprovalNonceNotIssued(g[0].did())
    );
    // No list at all.
    let empty = changed(&world.owner, &honest, |op| match op {
        Op::Recover { nonces, .. } => nonces.clear(),
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &empty).unwrap_err(),
        FoldError::ApprovalNonceNotIssued(g[0].did())
    );
}

#[test]
fn an_approval_that_takes_the_nonce_of_another_approval_is_refused() {
    let world = World::new();
    let g = world.refs();
    let honest = world.recover_by(&[0, 2]);
    let second = world.owner.nonce_for(g[2]);
    let event = with_approvals(&world.owner, &honest, |a| a[0].nonce = second.clone());
    // Two approvals now carry the same nonce, which the structure refuses first.
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::NonceReused(second)
    );
}

#[test]
fn a_nonce_signed_by_the_guardian_must_be_the_one_in_the_approval() {
    // The guardian signed nonce A; the approval says nonce B (also issued): bad signature.
    let world = World::new();
    let g = world.refs();
    let spare = world.owner.nonce_for(g[1]);
    let honest = world.recover_by(&[0, 2]);
    let event = changed(&world.owner, &honest, |op| match op {
        Op::Recover {
            nonces, approvals, ..
        } => {
            approvals[0].nonce = spare.clone();
            nonces[0] = spare.clone();
        }
        _ => unreachable!(),
    });
    assert_eq!(
        checked(&world.owner, &world.logs(), &event).unwrap_err(),
        FoldError::ApprovalBadSignature(g[0].did())
    );
}

#[test]
fn a_nonce_used_by_two_approvals_or_listed_twice_is_refused() {
    let world = World::new();
    let logs = world.logs();
    let g = world.refs();
    let (new, next) = world.owner.recovery_target();
    // Both guardians sign the same nonce, and the event lists it once.
    let shared = world.owner.nonce_for(g[0]);
    let approvals: Vec<Approval> = [g[0], g[2]]
        .iter()
        .map(|guardian| {
            let vrc = world.owner.vrc_with(guardian, VRC_ISSUED_MS);
            world.owner.approval_with(
                guardian,
                &guardian.guardian_head(),
                &mk(&new),
                &next,
                &shared,
                vrc,
            )
        })
        .collect();
    let mut sorted = approvals;
    sorted.sort_by(|a, b| a.guardian.cmp(&b.guardian));
    let once = world
        .owner
        .recover_event_with(&world.policy, vec![shared.clone()], sorted.clone());
    assert_eq!(
        checked(&world.owner, &logs, &once).unwrap_err(),
        FoldError::NonceReused(shared.clone())
    );
    // The same list with the nonce twice.
    let twice =
        world
            .owner
            .recover_event_with(&world.policy, vec![shared.clone(), shared.clone()], sorted);
    assert_eq!(
        checked(&world.owner, &logs, &twice).unwrap_err(),
        FoldError::NonceReused(shared)
    );
}

#[test]
fn a_listed_nonce_that_no_approval_carries_is_refused() {
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let extra = world.owner.nonce_for(&Person::new("nobody"));
    let event = changed(&world.owner, &honest, |op| match op {
        Op::Recover { nonces, .. } => nonces.push(extra.clone()),
        _ => unreachable!(),
    });
    assert_eq!(
        structure(&world.owner, &event).unwrap_err(),
        FoldError::NoncesUnused
    );
}

#[test]
fn an_event_without_the_new_fields_does_not_parse_as_a_valid_recover() {
    // `nonces` is part of the recover: an event without it is a format error, not a pass.
    let world = World::new();
    let honest = world.recover_by(&[0, 2]);
    let mut value = serde_json::to_value(&honest).unwrap();
    value.as_object_mut().unwrap().remove("nonces");
    assert!(ad4m_identity_core::Event::from_json(&value).is_err());
}

/// A `recover` ends every device key of the identity, like an `unlink`. A credential that the
/// identity signed before it, at a head before it, stays valid: guardians and other people keep
/// their copies. A credential anchored at the head that holds the `recover` does not.
#[test]
fn a_credential_made_before_a_recover_stands_after_it() {
    use ad4m_identity_core::vrc::{check_vrc, VrcError};
    use ad4m_identity_core::ChainLookup;

    let mut world = World::new();
    let friend = &world.guardians[0];
    let before = world.owner.vrc_with(friend, VRC_ISSUED_MS);
    let recover = world.recover_by(&[0, 2]);
    world.owner.push(recover);
    let after = world.owner.vrc_with(&world.guardians[0], VRC_ISSUED_MS);
    let mut logs = world.logs();
    logs.insert(world.owner.did(), world.owner.chain.clone());
    let lookup = ChainLookup::over(&logs);
    let now = VRC_ISSUED_MS + 1_000;
    assert_eq!(check_vrc(&before, &lookup, now), Ok(()));
    assert!(matches!(
        check_vrc(&after, &lookup, now),
        Err(VrcError::KeyUnlinked { .. })
    ));
}
