//! Property test: logs that mix format 1 and format 2 (`add`, `revoke`, `guard`, `rotate`,
//! `recover` in random order) round-trip through JSON and fold to the same chain.
#![cfg(all(feature = "build", feature = "format-2", not(target_arch = "wasm32")))]

mod format2;

use ad4m_identity_core::{
    event_hash, fold, fold_json_with, fold_with, ChainError, ChainLookup, Event, FoldError, Op,
};
use format2::Person;
use proptest::prelude::*;

fn build_owner(steps: &[(u8, u8)], guardians: &[Person]) -> Person {
    let refs: Vec<&Person> = guardians.iter().collect();
    let policy = Person::policy(&refs, 2);
    let mut owner = Person::new("ada");
    for &(kind, a) in steps {
        match kind % 5 {
            0 => {
                owner.add_device();
            }
            1 => {
                let live: Vec<String> = owner
                    .chain
                    .state()
                    .keys
                    .values()
                    .filter(|r| r.revoked.is_none())
                    .map(|r| r.id.clone())
                    .collect();
                if !live.is_empty() {
                    let id = live[usize::from(a) % live.len()].clone();
                    owner.revoke(&[&id]);
                }
            }
            2 => owner.guard(&policy),
            3 => owner.rotate(&[]),
            _ => {
                // The guardians' credentials hold the owner's `d1`: it has to stand.
                let d1_stands = owner
                    .chain
                    .state()
                    .keys
                    .get("d1")
                    .is_some_and(|r| r.revoked.is_none() && r.unlinked.is_none());
                if owner.chain.state().recovery.is_some() && d1_stands {
                    let signers = [refs[usize::from(a) % 3], refs[(usize::from(a) + 1) % 3]];
                    let event = owner.honest_recover(&policy, &signers);
                    owner.push(event);
                    owner.took_recover();
                }
            }
        }
    }
    owner
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn mixed_format_logs_round_trip_and_fold_the_same(
        steps in prop::collection::vec((any::<u8>(), any::<u8>()), 0..14),
    ) {
        let guardians = [Person::new("bo"), Person::new("cy"), Person::new("di")];
        let owner = build_owner(&steps, &guardians);
        let logs = format2::logs_of(&guardians.iter().collect::<Vec<_>>());
        let lookup = ChainLookup::over(&logs);

        // Every event round-trips through JSON.
        for event in &owner.events {
            let back = Event::from_json(&serde_json::to_value(event).unwrap()).unwrap();
            prop_assert_eq!(&back, event);
        }
        // The formats never decrease, and a format-2 op sits in a format-2 event.
        let mut format = 1;
        for event in &owner.events {
            let number: u32 = event.format.trim_start_matches("coasys/").parse().unwrap();
            prop_assert!(number >= format);
            format = number;
            if matches!(event.op, Op::Guard { .. } | Op::Recover { .. }) {
                prop_assert_eq!(number, 2);
            }
        }
        // The JSON log folds to the chain the builders made.
        let json = owner.json();
        let replayed = fold_json_with(&json, &lookup).unwrap();
        prop_assert_eq!(replayed.hashes(), owner.chain.hashes());
        prop_assert_eq!(
            serde_json::to_value(replayed.state()).unwrap(),
            serde_json::to_value(owner.chain.state()).unwrap()
        );
        let typed = fold_with(&owner.events, &lookup).unwrap();
        prop_assert_eq!(typed.hashes(), owner.chain.hashes());
        // Each hash is the hash of its event.
        for (event, hash) in owner.events.iter().zip(owner.chain.hashes()) {
            prop_assert_eq!(&event_hash(event).unwrap(), hash);
        }
        // The plain fold refuses a log with a recover and accepts the others.
        let has_recover = owner.events.iter().any(|e| matches!(e.op, Op::Recover { .. }));
        match fold(&owner.events) {
            Ok(chain) => {
                prop_assert!(!has_recover);
                prop_assert_eq!(chain.hashes(), owner.chain.hashes());
            }
            Err(e) => {
                prop_assert!(has_recover);
                prop_assert_eq!(e, ChainError::Policy(FoldError::ApprovalsUnchecked));
            }
        }
    }
}
