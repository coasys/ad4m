# Format 2: how the fold checks a guardian's approval

Status: spike. Format 2 (`guard` and `recover`, spec section 5, "Format 2") is built behind the
cargo feature `format-2` in `ad4m-identity-core`. This page records which way of checking a
guardian's approval the code uses, and the tests that show why.

## The threat

A `recover` hands the identity to a new master key. It has no proof by a key of the log. Its
approvals are its proofs. The threat is **a forged approval**: an attacker builds a `recover`
whose approvals look like a guardian's, and the log accepts it. These are the forged forms the
tests build (`tests/recover.rs`):

- an approval that signs another statement (another new master, another head, another log);
- a signature by the attacker under a guardian's DID and key id;
- a signature in another signing domain;
- an approval by a key that the guardian's log does not list, or lists as a master key;
- an approval by a key that the guardian has revoked or unlinked since;
- an approval of a guardian whose log is not available;
- one guardian twice, a person who is no guardian, the owner as its own guardian.

A signature check needs the guardian's key. The key is in the guardian's log, not in the log
that is being folded. So the question is where the guardian's log enters the check.

## The three options

| Option | Where the guardians' logs enter | Result |
|---|---|---|
| 1 | `fold` takes a `&dyn LogLookup` | Cannot be built without a change in `ad4m-hash-chain` or in the shape of `KelPolicy` |
| 2 | `fold` checks the structure; `verify_recover(&KelChain, &dyn LogLookup)` checks the guardians | **Chosen**, with entry points that fail closed |
| 3 | Each approval carries evidence (the guardian's log) | Evidence goes stale and does not fit in an event |

### Option 1: `fold` takes the lookup

`ChainPolicy::apply(&self, state, entry)` has no lookup parameter, and `Chain` keeps no events.
`KelPolicy` is a unit type (`tests/recover.rs`, `option_1_has_no_place_for_a_lookup_in_the_policy`
asserts that its size is 0). A lookup must either enter the policy, which makes `KelPolicy` a
value with a lifetime and a borrowed store, or enter the `ad4m-hash-chain` functions as one more
parameter. Twelve Rust files name `KelPolicy`; four of them are outside `ad4m-identity-core`
(`identity-store`, `rust-executor`). Every caller passes `&KelPolicy`. A change of that shape
is a change of the hash-chain crate and of the store and the executor, for a format that is
not released. Not chosen.

### Option 3: each approval carries evidence

An approval would carry the guardian's log up to the key. The fold could then check alone. Two
tests show why not:

- `option_3_accepts_an_approval_of_a_key_the_guardian_has_since_revoked`. A model of option 3
  on the public API accepts a thief's approval whose evidence is the guardian's log from before
  the guardian revoked the key. The evidence is the attacker's to choose, so it always shows a
  time when the key was valid. Option 2 asks the guardian's log as it is now and refuses
  (`GuardianKeyRevoked`).
- `option_3_evidence_outgrows_an_event`. A guardian with 120 linked devices has a log longer
  than `EVENT_MAX_BYTES` (64 KB). One approval would need more than one whole event.

Not chosen.

### Option 2: structure in `fold`, guardians in `verify_recover`

`fold` checks everything that the log alone can show (`apply_recover`, in this order):

1. a `guard` is in force (`NoGuardians`);
2. the hash of the revealed policy equals the latest `recovery` (`PolicyHashMismatch`);
3. the policy is valid: sorted guardians that are DIDs, no duplicate, not the owner,
   `1 <= threshold <= n`, a good salt;
4. the approvals are by distinct guardians of the policy, in order, none by the owner, at least
   `threshold` (`SelfApproval`, `ApprovalNotGuardian`, `DuplicateApproval`, `ApprovalOrder`,
   `ThresholdNotMet`);
5. the new master is a new Ed25519 key, `next` is a hash;
6. `unlink` lists exactly the active device keys (`UnlinkMismatch`);
7. the proof of the new master, and no other proof.

The fold records each `recover` in `KeyState.recovers`, because a `Chain` keeps no events.
`verify_recover(&chain, &lookup)` then builds the statement
`JCS({scid, prev, newMaster, next})` of each recover, asks the lookup whether the approval's key
is a device key of the guardian that is listed and valid, and checks the signature in the
domain `coasys:recover-approval`. Its errors are `ApprovalBadSignature`, `GuardianKeyRevoked`,
`GuardianKeyUnlisted`, `GuardianLogUnavailable` and `GuardianLookupFailed`.

The weak point of option 2 is a caller that forgets the second step. So the entry points fail
closed:

- `fold`, `fold_json`, `import` and `import_json` refuse any `recover` with
  `ApprovalsUnchecked`.
- `fold_with`, `fold_json_with`, `import_with` and `import_json_with` take the lookup, run the
  structure rules and then `verify_recover`. `import_with` works on a trial copy and changes the
  chain only when both pass (`import_with_changes_nothing_when_an_approval_fails`).
- A raw `KelChain::append(&KelPolicy, ..)`, `ad4m_hash_chain::{fold, import}` and `fold_stored`
  check the structure only. This is a known hole. `option_2_refuses_a_forged_approval_in_every_checked_entry_point`
  shows that a forged `recover` appends on the raw chain and that `verify_recover` then refuses
  it. The workstream that lets the store take format 2 must call `import_with` or
  `verify_recover`. The store stays a format-1 build until then: without the feature `format-2`,
  `coasys/2` is refused with `Version` (`tests/format2_off.rs`).

## Verdict

Option 2 with fail-closed entry points. The forged forms above are all refused through the
checked entry points (`a_forged_approval_is_refused_by_the_guardians_logs`,
`an_approval_of_a_guardian_whose_key_ended_is_refused`,
`a_guardian_the_lookup_cannot_give_refuses_the_recover`,
`the_approvals_must_meet_the_threshold_with_distinct_guardians`). The vector file
`vectors/recover.json` holds one accepted log and four refused ones, and runs on native and on
wasm32.

## Where a guardian-kind check goes

Which kinds of identity may be a guardian is an open question. Today the policy accepts any DID.
A kind rule is one added rule in `verify_recover`: `check_approval` in `src/recovery.rs` asks
`LogLookup::key_listed` for the guardian's key and gets `KeyListing::Valid`. The rule goes
after that call. `KeyListing::Valid` would carry the guardian's `Kind` (the `ChainLookup`
knows it from the guardian's state), and the rule would refuse a kind that the policy does not
allow. The fold, the events and the policy hash do not change.

## Limits

- An approval carries no guardian head. To check an old `recover` again later, the guardian's
  log is read as it is then. If the guardian has revoked the key since, the check fails.
  A signed head in the approval would fix it (an open question).
- A `rotate` by the 12 words leaves a thief's `guard` in force
  (`a_rotate_by_the_words_leaves_a_guard_in_place`). A format-2 `rotate` has no `recovery`
  member.
- `delayS` is hashed and carried. The fold reads no clock, so a store enforces it.

## Compatibility with the origin fold

A build without format 2 (the code of origin/dev) must refuse the first format-2 event with
`Version` and name it as a later format. The check feeds the events of
`vectors/recover.json` to `fold_json` of a checkout of origin/dev. A small program outside both
trees (a path dependency on that crate) does it. Command:

```bash
cd /tmp/compat-base   # Cargo.toml: path dependency on ad4m-identity-core of origin/dev
CARGO_TARGET_DIR=<origin/dev checkout>/target-spike cargo run --offline
```

The program (`src/main.rs`; its `recover.json` is a copy of `vectors/recover.json`):

```rust
use ad4m_identity_core::{fold_json, ChainError, FoldError};

fn main() {
    let file: serde_json::Value = serde_json::from_str(include_str!("../recover.json")).unwrap();
    let events = file["events"].as_array().unwrap();
    let prefix = fold_json(&events[..2]).unwrap();
    println!("prefix folds, head {}", prefix.head().hash);
    match fold_json(events) {
        Err(ChainError::Policy(FoldError::Format(err))) => {
            println!("Format({}): {err:?}", err.name());
            println!("later_format: {:?}", err.later_format());
        }
        _ => panic!("the origin fold accepted format 2"),
    }
}
```

Output (of the first version of the program, which also listed each event):

```text
event 0: format "coasys/1", op "incept"
event 1: format "coasys/1", op "add"
event 2: format "coasys/2", op "guard"
event 3: format "coasys/2", op "recover"
prefix of 2 events folds, head QmdjB24iBQyh8tjTD4iYan3DJGyh6JVbtaaDi7j47FJVeu
fold_json of the whole log: Format(Version)
error: Version { format: "coasys/2", seq: Some(2) }
later_format: Some((2, "coasys/2"))
```

The two format-1 events fold to the same head as the format-2 build (`hashes[1]` of
`vectors/recover.json`). A build of this branch without the feature gives the same refusal
(`tests/format2_off.rs`).
