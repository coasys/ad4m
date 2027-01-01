# Proofs over relationships: which scheme proves "k distinct VRCs, from members of a space, none revoked" in about one second on a phone?

Status: research spike on a branch. No part of this crate is for production. This file is
written in the order the work ran. The prediction section was written before any measurement.

**Short answer.** Yes for candidate (a) on a desktop-class CPU: verify of k = 30 vouchers takes
about 105 to 117 ms native. A phone is not measured (see section 6). The best scheme is (a) with
the accumulator. The SNARK (b) proves in 0.19 s (k = 1) to 3.3 s (k = 30) on this desktop, so it
is not one second on a phone for k = 30, and needs a trusted setup per circuit size.

## 1. Prediction (written before the first benchmark run)

Counted from the design, not measured:

- Candidate (a), BBS+ with the member-set and accumulator proofs: the verifier needs about 5
  Miller loops per voucher and one final exponentiation, if all pairing equations fold into one
  check. On a desktop with arkworks I expect 0.5 to 1 ms per Miller loop. So verify for k = 30
  should take 80 to 200 ms, and verify for k = 3 about 10 to 20 ms. The prover does no pairing.
  It does about 5 G2 and about 20 G1 scalar multiplications per voucher, so prove for k = 30
  should take 60 to 150 ms. Proof size: about 1.1 KB per voucher, so about 33 KB for k = 30.
- The accumulator update when one VRC ends: one inversion and one G1 multiplication for the
  manager (below 1 ms). Each holder witness update is the same size, so 1000 witnesses take
  about 100 to 200 ms.
- wasm in Node: I expect 5 to 10 times slower than native, so k = 30 verify at 0.5 to 2 s.
- Phone (aarch64): I expect 2 to 4 times slower than this desktop for pairing code.
  So I expect k = 3 and k = 10 to fit in one second, and k = 30 to be near one second or over.
- Candidate (b), a Groth16 SNARK over Merkle-committed sets with an in-circuit signature check:
  about 15 000 constraints per voucher. For k = 30 that is about 450 000 constraints, and I
  expect a proof time of 5 to 15 s on this desktop, so it is not one second on a phone. Verify
  is cheap (a few ms) and the proof is small (192 bytes with BN254, 192 bytes with BLS12-381 in
  compressed form), but it needs a trusted setup for each circuit size.
- Fallback (expiry and renewal): no accumulator proof, so each voucher saves 2 pairings and
  about 6 G1 multiplications. I expect 20 to 30 percent less verify time.

## 2. Method

- Machine: AMD Ryzen AI Max+ 395 (32 threads), Linux, Rust 1.96.1, `--release`. The load
  average was 14 to 18 during the runs below, because other builds ran at the same time. Run 1
  and run 2 of the native benchmark differ by at most 10 percent, so the load did not change
  the picture, but treat each number as 10 percent uncertain. All single thread.
- Fixture: `fixture::World::build(1000, seed)` makes 1000 VRCs in the holder's set, with fresh
  synthetic keys. Vouchers: 1000 members of the space. The holder proves k of them.
- Commands (all inside `flock` and `systemd-run -p MemoryMax=16G`):
  - native: `target-spike/release/social-proof-bench 1000 5 3 10 30`
  - criterion: `cargo bench -p ad4m-social-proof --bench social_proof -- --sample-size 10 --warm-up-time 1 --measurement-time 3`
  - wasm in Node 26: `node scripts/run-wasm.mjs <glue-dir> 1000 3 3 10 30` (glue from
    `wasm-bindgen --target nodejs`, wasm-bindgen CLI 0.2.127 to match the lock file)
  - candidate (b): `cargo build --release -p ad4m-social-proof --features snark --bin snark-bench`,
    then `snark-bench 1 3` and `snark-bench 10 30`
  - tests: `cargo test --release -p ad4m-social-proof [--features snark]`
- Raw output of the runs is in section 3 and 5 tables. The scheme, the tests and the code are in
  `src/`.

### The scheme of candidate (a), as built

Curve BLS12-381, arkworks 0.6.

1. A voucher signs a VRC with BBS+ on the attributes `[holder, context, vrc id, time]`.
2. **The plan's wording leaks the voucher.** A BBS+ proof needs the issuer's public key. A
   verifier who gets that key learns who vouched. A set-membership proof of the voucher's DID does
   not help when the key is in the clear. Neither the dock crates nor zkryptium hide the key (see
   section 7). This is a negative result for the plan as written.
3. The fix: the space signs each member key with a structure-preserving signature on equivalence
   classes (SPS-EQ, Fuchsbauer, Hanser and Slamanig 2015). The space's public key (three G1
   points) is the member set. The prover re-randomises the voucher's key class and the member
   certificate with a fresh scalar for each voucher in each proof. The BBS+ check then runs
   against a key the verifier cannot link to the member.
4. Non-revocation: a Vitto-Biryukov positive accumulator with a zero-knowledge membership proof.
   The proof shares its response for the VRC id with the BBS+ proof, so the hidden id in the
   signature is the id in the accumulator.
5. Distinct vouchers: the voucher issues with each VRC a tag `x2 * H(context, holder)`. The
   prover blinds it with a fresh scalar per proof. The verifier checks one pairing equation for
   each blinded tag and counts distinct tags. Two VRCs of one voucher have the same tag, so they
   count once.
6. One Fiat-Shamir challenge covers all of it. The holder signs the proof body with Ed25519, so
   the proof is made under the holder's identity (no pseudonym) and nobody else can replay it.
   All pairing equations of all vouchers fold into one multi-pairing with random 128-bit weights.
7. Fallback (expiry): the time attribute is an epoch number and is shown to the verifier. There is
   no accumulator proof. A voucher renews by signing each VRC again.

What the verifier learns: the holder DID, the context, k, and k blinded tags. It learns no
voucher DID and no voucher key (tested on the bytes).

### Interface changes against plan 4.6

| Plan | Built | Why |
|---|---|---|
| `SocialStatement.accumulator` | `revocation: Revocation::{Accumulator(value), Epoch(n)}` | One statement type serves the scheme and the fallback. |
| `prove(statement, vrcs)` | `prove(statement, vrcs, signer, rng)` | The holder signs the body; the prover needs a random source. |
| `verify(statement, proof)` | `verify(statement, proof, &dyn HolderVerifier)` | The verifier resolves the holder DID to a key. |
| `Vrc` | `ProvableVrc`: a `VrcEdge`, the BBS+ signature, the tag, the voucher key class, an optional member certificate | The real `Vrc` was not available. Mapping: `id` = VRC id, `holder_did` = the party it is about, `voucher_did` = the other party, `context` = context anchor, `issued_at` = signing time (table in `src/lib.rs`). |

## 3. Results: candidate (a), native desktop

Run 2 (load average 14 to 15). Mean of 5 iterations, 1000 VRCs in the holder's set.

| k | prove ms | verify ms | proof bytes | fallback prove ms | fallback verify ms | fallback bytes |
|---|---|---|---|---|---|---|
| 3 | 10.1 | 12.8 | 3 337 | 8.8 | 10.5 | 2 857 |
| 10 | 33.7 | 37.5 | 10 617 | 29.4 | 33.1 | 9 017 |
| 30 | 99.4 | 116.6 | 31 417 | 83.5 | 95.5 | 26 617 |

Run 1 (load average 11): k = 30 prove 93.7 ms, verify 104.2 ms. Criterion (sample size 10, load
17): k = 30 prove 104.7 ms (98.8 to 112.0), verify 126.5 ms (121.3 to 131.5); fallback k = 30
prove 99.4 ms, verify 99.4 ms. The fallback saves 18 percent of verify time and 15 percent of
bytes at k = 30 (run 2). I predicted 20 to 30 percent.

One-time cost: building the world (1000 VRCs, 1000 member certificates) 3.8 s. Not a proof cost.

## 4. Results: accumulator against expiry and renewal

| Event | Accumulator | Expiry and renewal |
|---|---|---|
| Verify, k = 30 | 116.6 ms | 95.5 ms |
| Proof bytes, k = 30 | 31 417 | 26 617 |
| A VRC ends | manager: 0.09 ms (one inversion, one G1 multiplication). Each holder updates its witness: 0.083 ms. All 1000 witnesses: 83 ms. | Nothing to send; the VRC lapses at the end of the epoch. |
| Upkeep | none while nothing ends | A voucher signs each live VRC again each epoch: 1.24 ms per VRC, so 1.24 s for 1000 VRCs, and each holder fetches the new signatures. |
| Delay until a revoked VRC fails | as soon as the verifier has the new accumulator value | up to one epoch |
| Who holds a secret | an accumulator manager holds the accumulator secret | nobody extra |

The accumulator costs 20 ms more verify time at k = 30 and 4.8 KB more bytes. In return a
revocation is immediate and no voucher re-signs anything. If vouchers end few VRCs, the
accumulator wins on upkeep. If the epoch is short and vouchers have many VRCs, renewal costs more
than any update. The update cost of the accumulator grows with the number of holder witnesses
(one per VRC), not with the proof.

## 5. Results: candidate (b), Groth16 over Merkle-committed sets

Built for real (`src/snark.rs`, feature `snark`): Groth16 on BLS12-381 (arkworks), Poseidon
Merkle trees of depth 10 (member keys; valid VRC ids, which play the accumulator), a Schnorr
signature over Jubjub checked in the circuit, and a public tag per voucher. 1000 leaves in each
tree. The circuit has a fixed k, so each k has its own trusted setup. Single thread.

| k | constraints | setup ms | prove ms | verify ms | proof bytes | public inputs |
|---|---|---|---|---|---|---|
| 1 | 12 476 | 126 | 185 | 1.9 | 192 | 6 |
| 3 | 37 426 | 345 | 477 | 2.8 | 192 | 8 |
| 10 | 124 751 | 1 001 | 1 131 | 2.7 | 192 | 15 |
| 30 | 374 251 | 3 038 | 3 289 | 4.8 | 192 | 35 |

Load average 15 to 25. Update when a VRC ends: the manager recomputes one path of 10 hashes,
0.25 to 0.34 ms. A holder updates a path with no hash (copy one node): 999 paths in 0.006 ms.

I predicted about 15 000 constraints per voucher and 5 to 15 s for k = 30. The circuit has
12 500 per voucher and k = 30 proves in 3.3 s. The prediction was too high.

What (b) does better: proof of 192 bytes; verify of 2 to 5 ms; no pairing for the verifier per
voucher; the holder update is cheap. What (b) does worse or not at all:

- Prove time on a phone: this is 3.3 s of single-thread arkworks on the desktop for k = 30.
  Published phone Groth16 numbers are 3 to 10 s for circuits of about that size (section 6), so
  (b) does not reach one second at k = 30. At k = 3 (0.48 s here) it might.
- A trusted setup per k. A party that runs it can forge proofs. A ceremony, or a universal setup,
  is needed. Not built.
- The tag `Poseidon(voucher key, context, holder)` is the same in every proof of this holder in
  this context. Two verifiers can link the same voucher across proofs. Candidate (a) blinds the
  tag per proof. Fixing this in (b) adds a scalar multiplication in the circuit for each voucher.
  Not built.
- Member removal: (b) changes one leaf of the member tree, like the valid tree. It works the same
  way as a VRC ending. Candidate (a) has no cheap member removal (section 8).
- The Groth16 `parallel` feature was not measured.

## 6. Results: wasm and phone

### wasm32 in Node 26 (same machine, load 15 to 18)

| k | prove ms | verify ms | fallback verify ms |
|---|---|---|---|
| 3 | 43.1 | 51.2 | 47.7 |
| 10 | 146.2 | 156.7 | 142.6 |
| 30 | 423.9 | 465.1 | 455.1 |

wasm is 4.0 times slower than native for verify at k = 30. I predicted 5 to 10 times. Update when a
VRC ends in wasm: manager 0.48 ms, all 1000 holder witnesses 403 ms. Runs the same code through
`src/wasm.rs`. Headless Chromium was not run.

### Phone

I cannot reach a phone. I built the benchmark for the phone's CPU architecture:

- Binary: `target-spike/aarch64-linux-android/release/social-proof-bench` (1.28 MB, ELF aarch64,
  Android API 29, NDK r27c, built with `cargo ndk -t arm64-v8a --platform 29 build --release -p
  ad4m-social-proof --bin social-proof-bench`).
- Run command: `adb push social-proof-bench /data/local/tmp/ && adb shell
  /data/local/tmp/social-proof-bench 1000 5 3 10 30`. It prints JSON rows like the native run.
  Expect about 4 s of setup first for 1000 VRCs on the desktop, so more on a phone.

Estimate, **a guess, not a measurement**. I found no published BLS12-381 pairing benchmark that
pairs a phone with a desktop (searched: pairing on ARM, BLS on Android). The nearest data:

- mcl README: a pairing in 3.9 ms on a 1.2 GHz Cortex-A53 (curve not stated), and about
  2.3 M cycles for BLS12-381 on a 3.4 GHz Core i7-6700 (about 0.7 ms)
  (https://github.com/herumi/mcl). That is a low-end core; a current phone core is several times
  faster than a Cortex-A53.
- Groth16 on phones: about 4.5 s for 443 000 constraints with rapidsnark on an iPhone 15 Plus
  (https://github.com/zkmopro/mopro/issues/44); medians of about 2.9 to 3.1 s on current flagship
  phones and 10.4 s on a Galaxy A54 (https://arxiv.org/pdf/2608.19937).

With my prediction of 2 to 4 times slower than this desktop, candidate (a) at k = 30 would verify
in about 0.2 to 0.5 s native on a phone and prove in about 0.2 to 0.4 s. With wasm 4 times slower
again, k = 30 would be 1 to 2 s in a WebView, and k = 10 about 0.3 to 0.6 s. These are guesses.
The run command above replaces them with measurements.

**Answer to "about one second on a phone":** candidate (a) with the accumulator very likely
reaches it for k = 3 and k = 10 in native code, and probably for k = 30 in native code. In wasm,
k = 30 is near or over one second. Candidate (b) does not reach it for k = 30 (3.3 s on the
desktop). No claim about a phone is measured.

## 7. Crates and audit status

Versions are the ones in `Cargo.lock`. Dates are the `updated_at` or `created_at` of the newest
release on crates.io, read on 2026-12-24. "Audit" is what I could find; absence of an audit I
found does not prove there is none.

| Crate | Version used | Licence | Newest release | Audit |
|---|---|---|---|---|
| ark-bls12-381, ark-ec, ark-ff, ark-serialize, ark-std | 0.6.0 | MIT OR Apache-2.0 | 2026-04-26 | No public audit of arkworks `algebra` found. The Mysten fastcrypto Groth16 audit says arkworks Groth16 had no prior audit and excludes arkworks code. |
| ark-groth16, ark-snark, ark-relations, ark-r1cs-std (feature `snark`) | 0.6.0 | MIT OR Apache-2.0 | 2026-04-26 | None found. `r1cs-std` had a field-arithmetic soundness bug reported in the past (cited in a zkSecurity talk). |
| ark-crypto-primitives (feature `snark`) | 0.6.1 | MIT OR Apache-2.0 | 2026-12-09 | None found. |
| ark-ed-on-bls12-381 (feature `snark`) | 0.6.0 | MIT OR Apache-2.0 | 2026-04-26 | None found. |
| ed25519-dalek | 2.2.0 (newest 3.0.0) | BSD-3-Clause | 2026-07-06 (3.0.0) | From memory, not re-checked: the curve25519-dalek base was audited by Quarkslab in 2019. The workspace already uses it. |
| sha2 | 0.10.9 (newest 0.11.3) | MIT OR Apache-2.0 | 2026-11-30 | None found. The workspace already uses it. |
| thiserror | 2.0.20 | MIT OR Apache-2.0 | 2026-12-23 | Not crypto. |
| wasm-bindgen, js-sys, getrandom (feature `wasm`, wasm32) | 0.2.127, 0.3.104, 0.2.17 | MIT OR Apache-2.0 | 2026-10-30, 2026-10-30, 2026-12-07 (getrandom 0.4.4) | Not crypto, already in the workspace. |
| criterion 0.5.1, proptest 1.11.0 (dev) | | Apache-2.0 OR MIT; MIT OR Apache-2.0 | 2026-02-04 (0.8.2); 2026-10-10 (1.12.0) | Test only. |

New crypto crates for Josh's approval on this branch: the arkworks set above (ark-bls12-381,
ark-ec, ark-ff, ark-serialize, ark-std for candidate (a); the other ark crates only behind
feature `snark`). No other new crypto crate.

**The composition is custom and unreviewed.** The SPS-EQ certificate, the BBS+ proof, the
accumulator membership proof with a hidden accumulator key and the shared id response are my
composition of published schemes. I did not write a security proof, and nobody reviewed it. A
real deployment needs a cryptographer's review before any use.

Surveyed and not used:

| Crate | Version | Licence | Newest release | Why not |
|---|---|---|---|---|
| zkryptium | 0.9.0 | Apache-2.0 | 2026-11-26 | W3C BBS cryptosuite; the proof reveals the issuer key, no accumulator; useful for the VC 2.0 wrapper later |
| bbs_plus, vb_accumulator, proof_system (dock) | 0.25.0, 0.29.0, 0.34.0 | Apache-2.0 | 2025-08-03 | Same: the issuer key is a public input of the proof system; maintenance stopped in 2025 |
| bls12_381_plus, blstrs | 0.10.1, 0.8.0 | MIT OR Apache-2.0 | 2026-12-02, 2026-11-26 | Faster curve code is possible; the arkworks types fit the SNARK too, so one library serves both candidates |

I did not measure `blst`. It is likely faster than arkworks for pairings; the numbers here are
an upper bound for a tuned library (a guess).

## 8. Tests

`cargo test --release -p ad4m-social-proof --features snark`: 13 tests for candidate (a) and 7 for
candidate (b) pass. Without the feature, 13 pass.

| Plan 4.6 test | Test |
|---|---|
| k valid vouchers verify | `k_valid_vouchers_verify` |
| k - 1 fails | `k_minus_one_fails` |
| a revoked VRC fails | `revoked_vrc_fails`, `updated_witnesses_prove_after_add_and_remove` |
| a voucher outside the member set fails | `voucher_outside_member_set_fails` |
| two VRCs of one voucher count once | `two_vrcs_from_one_voucher_count_once` |
| another nonce fails | `another_nonce_fails` |
| no voucher DID and no voucher key in the bytes | `verifier_bytes_hold_no_voucher_did_and_no_voucher_key`, `two_proofs_of_one_holder_share_no_voucher_value` |
| random edge sets | `random_edge_sets` (proptest, 16 cases) |
| the fallback | `expiry_fallback_works_and_expired_vrcs_fail` |

Candidate (b): `valid_witness_satisfies_and_proof_verifies`, `wrong_tag_or_other_nonce_fails`,
`voucher_outside_member_tree_is_unsatisfied`, `ended_vrc_is_unsatisfied_after_tree_update`,
`forged_signature_is_unsatisfied`, `same_voucher_twice_fails_the_tag_check`,
`holder_path_update_matches_recomputed_tree`.

The "no voucher key in the bytes" test checks that the voucher's key class and its DID bytes do not
appear in the verifier's proof bytes. A blinded tag and a re-randomised key class are in the
bytes by design.

## 9. Chosen scheme and what is left

Chosen: candidate (a) with the accumulator, with the epoch fallback behind the same interface.
It gives 100 to 120 ms verify at k = 30 on this desktop, no setup ceremony, a blinded tag per
proof, and a cheap manager update.

Open:

- **Who is the accumulator manager?** It holds the accumulator secret and can forge membership
  proofs. The space, or a link-server operator, would run it. A different trust model than the
  rest of ADAM; needs Josh's decision.
- **Member removal.** The member set is the SPS-EQ public key of the space. A member who leaves
  needs a new space key and new certificates for all remaining members, or an accumulator over
  member keys with a second proof. Not built and not measured.
- **A minimum-age rule** (a VRC at least N days old) needs a range proof on the hidden time
  attribute. Not built. With the epoch fallback the time is visible and the check is free.
- **The verifier learns the holder DID, k and k blinded tags.** It cannot link tags across
  proofs. It can tell that two VRCs came from one voucher inside one proof.
- **A phone measurement.** Run the Android binary with the command in section 6.
- **Headless Chromium wasm** timing; **blst** instead of arkworks for pairings; **Groth16
  `parallel` feature**; a W3C VC 2.0 BBS wrapper (zkryptium) for the VRC format.
- **Review** of the composition (section 7).
