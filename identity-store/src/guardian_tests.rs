//! The store's guardian lookup (`CurrentGuardians`) hands the kind of the guardian's log on, so
//! a `recover` approved by a guardian that is not a person is refused. No JSON log has a kind
//! but person (`incept` refuses the others), so the plain lookup under the store's one answers
//! `Group` for one guardian.

use std::collections::BTreeMap;

use ad4m_identity_core::{
    verify_recovers_from, ChainLookup, FoldError, Hash, KelChain, KeyListing, Kind, LogLookup,
    LookupError, Op,
};

use crate::pending::CurrentGuardians;

use crate::race_tests::agent::Person;

/// The lookup of the logs held, except that `not_a_person` answers with the kind `Group`.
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

#[test]
fn a_recover_approved_by_a_guardian_that_is_not_a_person_is_refused() {
    let mut alice = Person::new("alice");
    let gina = Person::new("gina");
    let policy = Person::policy(&[&gina], 1, 86_400);
    let guard = alice.guard_event(&policy);
    alice.push(guard);
    let (new, next) = alice.recovery_target();
    let approval = alice.approval_at(&gina, &gina.guardian_head(), &new, &next);
    let recover = alice.recover_event(&policy, &new, next, vec![approval.clone()]);
    alice.push(recover.clone());
    assert!(matches!(recover.op, Op::Recover { .. }));

    let mut logs: BTreeMap<String, KelChain> = BTreeMap::new();
    logs.insert(gina.did(), gina.chain.clone());
    let checking = [approval];

    // A person: the approval counts, as the store checks it at accept.
    let plain = ChainLookup::over(&logs);
    let lookup = CurrentGuardians {
        inner: &plain,
        checking: &checking,
    };
    verify_recovers_from(&alice.chain, recover.seq, &lookup).unwrap();

    // Not a person: refused, with the guardian named.
    let kinds = Kinds {
        inner: ChainLookup::over(&logs),
        not_a_person: gina.did(),
    };
    let lookup = CurrentGuardians {
        inner: &kinds,
        checking: &checking,
    };
    assert_eq!(
        verify_recovers_from(&alice.chain, recover.seq, &lookup).unwrap_err(),
        FoldError::GuardianNotAPerson(gina.did())
    );
}
