//! Property test: for random valid logs, `key_valid_at` and `is_bot` match a reference model
//! built from the event list alone.
#![cfg(all(feature = "build", not(target_arch = "wasm32")))]

mod common;

use ad4m_identity_core::{Event, KeyLife, Op};
use common::*;
use proptest::prelude::*;
use std::collections::BTreeMap;

/// (signing key, added, revoked, bot flag)
type ModelKey = (String, u64, Option<u64>, bool);

#[derive(Default, Debug)]
struct Model {
    /// key id → its model
    keys: BTreeMap<String, ModelKey>,
    masters: u32,
}

/// A key stops being valid at the first of its unlink, revoke and the end.
fn stop(key: &mut ModelKey, seq: u64) {
    key.2 = Some(key.2.map_or(seq, |at| at.min(seq)));
}

fn model(events: &[Event]) -> Model {
    let mut m = Model::default();
    for e in events {
        let s = e.seq;
        match &e.op {
            Op::Incept { master, add, .. } => {
                m.keys.insert("m0".into(), (master.clone(), 0, None, false));
                m.masters = 1;
                for k in add {
                    m.keys
                        .insert(k.id.clone(), (k.sign.clone(), 0, None, false));
                }
            }
            Op::Add { add, .. } => {
                let k = &add[0];
                let bot = k.life == KeyLife::Bot;
                m.keys.insert(k.id.clone(), (k.sign.clone(), s, None, bot));
            }
            Op::Revoke { revoke, .. } => {
                for id in revoke {
                    stop(m.keys.get_mut(id).unwrap(), s);
                }
            }
            Op::Unlink { unlink } => stop(m.keys.get_mut(unlink).unwrap(), s),
            Op::Rotate {
                master,
                next,
                unlink,
                ..
            } => {
                let old = format!("m{}", m.masters - 1);
                m.keys.get_mut(&old).unwrap().2 = Some(s);
                let new = format!("m{}", m.masters);
                m.masters += 1;
                m.keys.insert(new, (master.clone(), s, None, false));
                for id in unlink {
                    stop(m.keys.get_mut(id).unwrap(), s);
                }
                if next.is_none() {
                    for k in m.keys.values_mut() {
                        k.2.get_or_insert(s);
                    }
                }
            }
            Op::Guard { .. } => {}
            Op::Recover {
                new_master, unlink, ..
            } => {
                let old = format!("m{}", m.masters - 1);
                m.keys.get_mut(&old).unwrap().2 = Some(s);
                let new = format!("m{}", m.masters);
                m.masters += 1;
                m.keys.insert(new, (new_master.clone(), s, None, false));
                for id in unlink {
                    stop(m.keys.get_mut(id).unwrap(), s);
                }
            }
        }
    }
    m
}

/// Device keys a revoke may name (`unlinked_too`) or that still sign (an unlink).
fn live_devices(log: &Log, unlinked_too: bool) -> Vec<String> {
    log.chain
        .state()
        .keys
        .values()
        .filter(|r| r.revoked.is_none() && (unlinked_too || r.unlinked.is_none()))
        .map(|r| r.id.clone())
        .collect()
}

fn build_log(steps: &[(u8, u8, u8)], end: bool) -> Log {
    let mut log = Log::new();
    for &(kind, a, b) in steps {
        match kind % 4 {
            0 => {
                let life = match b % 2 {
                    0 => KeyLife::Standing,
                    _ => KeyLife::Bot,
                };
                log.add(life);
            }
            1 => {
                let live = live_devices(&log, true);
                if !live.is_empty() {
                    let id = &live[usize::from(a) % live.len()];
                    log.revoke(&[id]);
                }
            }
            2 => {
                let live = live_devices(&log, false);
                if b % 2 == 1 && !live.is_empty() {
                    let id = live[usize::from(a) % live.len()].clone();
                    log.rotate(&[&id], false);
                } else {
                    log.rotate(&[], false);
                }
            }
            _ => {
                let live = live_devices(&log, false);
                if !live.is_empty() {
                    let id = live[usize::from(a) % live.len()].clone();
                    log.unlink(&id);
                }
            }
        }
    }
    if end {
        log.rotate(&[], true);
    }
    log
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(96))]

    #[test]
    fn key_validity_matches_the_reference_model(
        steps in prop::collection::vec((any::<u8>(), any::<u8>(), any::<u8>()), 0..14),
        end in any::<bool>(),
    ) {
        let log = build_log(&steps, end);
        // Replaying the JSON gives the same chain.
        let replayed = ad4m_identity_core::fold_json(&log.json()).unwrap();
        prop_assert_eq!(replayed.state(), log.chain.state());
        let state = log.chain.state();
        let m = model(&log.events);
        prop_assert_eq!(state.ended, end);
        let last = log.seq() + 1;
        for (id, (sign, added, revoked, bot)) in &m.keys {
            prop_assert_eq!(state.is_bot(id), *bot, "{}", id);
            for s in 0..=last {
                let want = *added <= s && revoked.is_none_or(|r| s < r);
                prop_assert_eq!(state.key_valid_at(id, s), want, "{} at {}", id, s);
                prop_assert_eq!(state.key_valid_at(sign, s), want, "{} by key at {}", id, s);
            }
        }
        // Nothing outside the model is valid.
        prop_assert!(!state.key_valid_at("d99", 0));
        prop_assert_eq!(state.masters.len() as u32, m.masters);
    }
}
