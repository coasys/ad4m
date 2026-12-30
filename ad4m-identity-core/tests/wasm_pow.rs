//! `powSolveRange`, the browser's solver of the proof of work (`crate::pow::solve_range`): its
//! nonce passes `pow::check`. Only the success paths run here; a throw builds a `JsValue`,
//! which needs wasm32.
#![cfg(feature = "wasm")]

use ad4m_identity_core::pow::{self, Pow};
use ad4m_identity_core::wasm::pow_solve_range;

const SCID: &str = "z6Mk-test-scid";

fn solved(start: f64, tries: f64, bits: u32) -> Option<String> {
    pow_solve_range(SCID, bits, start, tries).unwrap_or_else(|_| panic!("a valid range"))
}

#[test]
fn the_nonce_it_answers_meets_the_bits() {
    let nonce = solved(0.0, 1_048_576.0, 12).expect("a 12-bit proof within 2^20 tries");
    let proof = Pow { nonce, bits: 12 };
    assert!(pow::check(SCID, &proof, 12));
    // The nonce `solve_range` finds from the same start.
    assert_eq!(
        Some(proof.nonce),
        pow::solve_range(SCID, 12, 0, 1 << 20).map(|p| p.nonce)
    );
}

#[test]
fn a_range_is_counted_from_its_start() {
    let first = solved(0.0, 1_048_576.0, 8).unwrap();
    let bytes: [u8; 16] = bs58::decode(&first).into_vec().unwrap().try_into().unwrap();
    let at = u128::from_be_bytes(bytes);
    // A range that begins at the first hit answers it; one that begins after it answers a later one.
    assert_eq!(solved(at as f64, 1.0, 8), Some(first.clone()));
    let later = solved(at as f64 + 1.0, 1_048_576.0, 8).unwrap();
    assert_ne!(later, first);
    assert!(pow::check(
        SCID,
        &Pow {
            nonce: later,
            bits: 8
        },
        8
    ));
}

#[test]
fn a_range_with_no_hit_answers_undefined() {
    assert_eq!(solved(0.0, 0.0, 8), None);
    assert_eq!(solved(0.0, 16.0, 200), None);
    assert_eq!(solved(0.0, 16.0, 300), None);
}
