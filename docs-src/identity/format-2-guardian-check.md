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
- an approval by a key that the guardian had revoked or unlinked at the head that the approval names;
- an approval that names a head that is not in the guardian's log;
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
reasons:

- The evidence is the attacker's to choose. A thief who holds a guardian's key can pick the
  guardian's log from before the revoke. In option 2 the approval names a head, and the verifier
  reads the guardian's log itself and checks that the head is in it. The head in the approval is
  the thief's choice too (see Limits), so the head does not make option 2 safer than option 3 on
  this point. It makes the check repeatable: the answer for one approval does not change when
  the guardian revokes a key later.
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
`JCS({scid, prev, newMaster, next, guardian, guardianHead})` of each approval of each recover.
It asks `LogLookup::key_listed(guardian, keyId, Some(head.hash))` with the head that the approval
names, and checks the signature in the domain `coasys:recover-approval`. `LogLookup` is the trait
in `src/lookup.rs` that `check_vrc` (relationship credentials) uses too; the credential check
reads the `revoked_later` field of the answer, and the guardian check ignores it. The lookup
answers:

- the head is not in the guardian's log (a head of a fork), or the answer was read at another
  seq than `head.seq`: `GuardianHeadNotInLog`;
- the key is no device key that the log listed at `head.seq`: `GuardianKeyUnlisted`;
- the key was revoked or unlinked at a seq up to `head.seq`: `GuardianKeyRevoked`;
- the key was revoked after `head.seq`: the approval is valid;
- no log for the guardian (`LookupError::NoLog`): `GuardianLogUnavailable`.

The other errors are `ApprovalBadSignature` and `GuardianLookupFailed`. Each guardian signs its
own statement, with its own DID and head, so one signature serves one guardian only. The vector
`vectors/recover.json` holds a case of each answer, and the list `alsoAccepted` holds the log
in which the key is revoked after the head.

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
  it. The store calls `verify_recovers_from` for the new `recover` only, with the logs of the
  guardians that approved it, at accept and again at append (`identity-store/src/pending.rs`).
  A second `recover` of a log thus needs the logs of its own guardians, not of the first
  one's (`a_second_recover_needs_only_the_logs_of_its_own_guardians`). `verify_recover` checks
  every `recover` of the chain, for a verifier that folds a log it never saw;
  `verify_recovers_from(chain, seq, lookup)` checks the `recover`s from `seq` on
  (`verify_recovers_from_leaves_the_earlier_recovers_alone`). `import_with` uses it for the
  events it adds. The identity store's import (`transfer.rs`) calls `verify_recover` on each
  imported log with the guardians' logs of the same import and of the store. Without the feature `format-2`, `coasys/2` is
  refused with `Version` (`tests/format2_off.rs`).

## Verdict

Option 2 with fail-closed entry points. The forged forms above are all refused through the
checked entry points (`a_forged_approval_is_refused_by_the_guardians_logs`,
`an_approval_made_after_the_guardians_key_ended_is_refused`,
`a_head_that_is_not_in_the_guardians_log_is_refused`,
`a_guardian_the_lookup_cannot_give_refuses_the_recover`,
`the_approvals_must_meet_the_threshold_with_distinct_guardians`). The vector file
`vectors/recover.json` holds one accepted log, one more accepted log (`alsoAccepted`) and the
refused ones, and runs on native and on wasm32. The wasm exports `foldWith`, `importWith`,
`verifyRecover`, `policyHash` and `approvalBytes` are tested on wasm32 against the same vectors
(`tests/wasm_recovery.rs`).

## The words replace the guard

A format-2 `rotate` may have the member `recovery`. With it, the policy hash of the log is
replaced at once by that value; without it, the hash stays as it was. A format-1 `rotate` is
unchanged and has no such member. The reason: a thief with the master key can add a `guard` of
his own guardians. The holder of the 12 words, who rotates to the committed next key, must be
able to end that `guard` in the same event, else the thief's guardians can take the identity
back later. The tests are `a_rotate_without_a_recovery_keeps_the_guard_in_place`,
`a_rotate_with_a_recovery_replaces_the_policy_hash_at_once` and
`a_rotate_with_a_recovery_works_on_a_log_that_never_had_a_guard`; the vector `guard.json` has the
section `rotateWithRecovery`.

## Only a person may be a guardian

An approval counts only when the guardian's log is of kind person: the `Kind` of its `incept`
is `Human`. `check_approval` in `src/recovery.rs` asks `LogLookup::key_listed` for the
guardian's key. `KeyListing::Valid` carries the `Kind` of the guardian's log (the
`ChainLookup` reads it from the guardian's state, and the store's `CurrentGuardians` passes
the answer of that lookup on). After the call, a kind other than `Human` is refused with
`GuardianNotAPerson`, before the signature is checked. The lookup answers with the kind and
does not decide, so no lookup can skip the rule. The fold, the events and the policy hash do
not change.

The rule lives at `recover` and not at `guard`. The policy is only a hash until a `recover`
reveals it, so at `guard` time neither the client nor the store can know who the guardians
are. A policy that names a guardian that is not a person is thus accepted at `guard` and
refused when its guardian approves. A device key of kind `bot` or `sign-in` is a different
case and is refused already: the lookup answers `Unlisted` for it.

Today `Kind` has one value that a log can have, `Human`: `incept` refuses every other kind
(`group` is reserved). The variant `Kind::Group` exists so that the rule has a value to
refuse. The tests use a lookup that answers `Group` (`a_guardian_that_is_not_a_person_is_refused`
in `tests/recover_rules.rs`, and the store test of the same name).

## The credential and the nonce

An approval counts only when two more things hold: the guardian has a relationship credential with
the owner that is old enough, and the approval answers a nonce that the recovering device issued
in person. Both are part of the approval, so the signature covers them.

**The credential.** The approval has the member `vrc`: the guardian's own copy of the
relationship credential (`vrc.rs`, `Vrc`) that the guardian and the owner made. The statement that
the guardian signs has `vrc`, the `id` of that credential, so one approval cannot carry another
credential. Two places check it:

1. `check_approval` in `src/recovery.rs` (the core, a pure function of the logs). A missing
   `vrc` is `ApprovalNoCredential`. A credential that does not link exactly the guardian and the
   owner is `CredentialNotBetween`. A credential that fails `check_vrc` is `CredentialInvalid`,
   with the reason. The check reads the guardian's log from the `LogLookup`. It reads the owner's
   end from the owner's own log, up to the event before the `recover` (the wrapper `WithOwnLog`),
   so a caller needs no log of the owner in its lookup. The call passes the largest time to
   `check_vrc`, which lifts only its rule against a credential from the future: the core has no
   clock.
2. `check_credentials_old_enough` in `src/recovery.rs`, called by the identity store. A credential
   whose `issuedMs` is less than `change_delay_s` before the store's now is `CredentialTooYoung`.
   Only the store has a clock, and the store already holds the other time rules of a recovery.
   The store checks it when it accepts the `recover` and again at the sweep (the same
   `check_approvals` of `identity-store/src/pending.rs` serves both). The age is counted from the
   store's clock at that moment, which is the plan's "before a `recover` counts it", and not from
   the time the guardian approved: the guardian's clock is not trusted, and the store's clock is
   the one that decides when a `recover` is due. A credential that is exactly `change_delay_s`
   old counts.

The reason for the age: a thief who takes the owner's device key and a guardian's device key
cannot make a new credential and use it at once. The credential must exist for the length of the
change delay, the time in which the owner can see a `guard` and cancel it. A guardian whose
credential matures during the `guard` delay is possible: the client checks that a credential
exists when it builds the `guard`, not that it is old.

The core does not require a context, such as `guardian-of`: a credential of any context counts.

A `recover` ends every device key of the owner, as an `unlink` does. `check_vrc` reads each key at
the head that its signer named, so a key that ended after that head does not void the credential:
a credential that the owner made before a `recover` stays valid for the guardians and for other
people. Only a credential that names a head at or after the end is refused (`KeyUnlinked`). The
tests are `a_key_unlinked_after_the_anchor_still_counts` (`tests/vrc.rs`) and
`a_credential_made_before_a_recover_stands_after_it` (`tests/recover_credentials.rs`).

**The nonce.** The recovering device shows each guardian in person (a QR code in the app) a
fresh nonce: 16 random bytes in base58btc. The guardian's approval has the member `nonce` and
signs it. The `recover` has the member `nonces`, the nonces that the recovering device issued;
the new master key signs the event, so the list is the list of the recovering device. The fold
checks, in `check_approvals`:

- each approval has a `nonce` of the right form (`ApprovalNonceMissing` otherwise);
- the nonce is in the list `nonces` (`ApprovalNonceNotIssued`);
- no nonce is in the list twice or in two approvals (`NonceReused`);
- the list holds no nonce that no approval carries (`NoncesUnused`).

This is the smallest mechanism that does the work: each approval answers a challenge that the
holder of the new master key chose for that approval, so approvals cannot be collected ahead of
time and used for one `recover` or reused for another. It does not prove that the guardian was in
the same room: the fold cannot see that. The nonce is a challenge that an approval answers once,
not a proof of presence.

The tests are in `tests/recover_credentials.rs` (the core), `tests/pending.rs` of the store (the
age, at the delay and one millisecond under it) and `tests/js/tests/identity-recovery.test.ts` (the
whole flow). The vectors `guard.json` and `recover.json` are made again with the new members.

## Limits

- A thief with a stolen guardian key can sign an approval that names a guardian head from before
  the guardian revoked the key. The check accepts it, by design: a key revoked after the named
  head stays valid for that approval, so that an old `recover` stays valid when the guardian
  revokes a key later. The core rule does not change. The identity store applies a stricter rule
  when it accepts a `recover` and again when it appends it (`CurrentGuardians` in
  `identity-store/src/pending.rs`): the key must be valid at the named head and at the head of
  the guardian's log that the store holds now. The thief's old head is then refused, as long as
  the store has the guardian's log up to the revoke. A guardian that revokes after the accept
  and before the due time fails the append; the delay and the cancel give the owner time to
  notice. A guardian whose log moved on with the key still valid keeps its approval. What stays
  open: a guardian log the store holds only up to a point before the revoke (the store is
  behind) gives the thief the old answer, and the store holds no clock rule for the age of the
  named head. The age of the guardian's credential is the one clock rule that the store holds
  for an approval ("The credential and the nonce").
- A device key of the owner that was revoked later, without a `since` time, ends the credentials
  that it signed (the rule of `check_vrc`). A guardian credential that such a key signed does
  not count in a `recover`: the owner and the guardian make a new one.
- A format-2 `rotate` without `recovery` leaves a thief's `guard` in force
  (`a_rotate_without_a_recovery_keeps_the_guard_in_place`). A wallet that rotates by the 12 words
  after a theft must send `recovery`.
- The store takes format 2 only through its own cargo feature `format-2`: a build that has it
  accepts format 2 always (there is no runtime setting), and the default build refuses it. Cargo unifies
  features, so another crate in the same build could turn the feature of the core on. The store
  fails to compile in that case (`const` assert in `identity-store/src/lib.rs`), and without the
  feature it refuses `coasys/2` (`identity-store/tests/format_2_opt_in.rs`).
- `delayS` is hashed and carried. The fold reads no clock, so a store enforces it. The identity
  store holds a `recover` for `delayS` cut to its own range (`MIN_RECOVER_DELAY_S`,
  `MAX_RECOVER_DELAY_S`: 24 hours to 30 days; the owner picks the delay inside it, the default
  in the client is 7 days) and never refuses a policy for its delay.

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
