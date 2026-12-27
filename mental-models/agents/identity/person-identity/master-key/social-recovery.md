# Social recovery

A **social recovery** gets a person identity back with a new master key when the master key and the 12 words are lost. The person names **guardians** (other person identities) and a threshold; a threshold of them approve one `recover` event; the store holds it for a delay; then it joins the key log and the same `did:scid` has a new master key.

**Why:** A person who lost the words has no other way to sign. The delay and the cancel give the owner (or a thief's victim) time to answer: the current master key cancels a pending event, and any other event that joins the log first ends it. The log holds only the hash of the guardian policy, so the guardians stay private until a recovery reveals them.

**Parent:** [Master key](README.md)

<details><summary>How it works</summary>

```
owner:     guardians-set ──► guard (pending) ──► log after CHANGE delay
new device: recover-ask ──► new master from new 12 words
guardians: approve (each guardian's executor, device key) ──► Approval × threshold
new device: recover ──► store: pending ──► log after the policy's delay
owner:     cancel (current master key) ends it; any other appended event fails it
```

1. `GuardiansFlow` names only people with whom the owner holds a [relationship credential](../relationship-credentials.md). It writes the policy and a new **guardians key** to the [Private record](../store-data/private-record.md) (`safeguards`) and posts a `guard` event with the policy's hash. The store holds a `guard` for its change delay. The secret of the guardians key is split into one share for each guardian (any threshold of them rebuild it). The flow answers each guardian's share, sealed to the guardian's device keys, and the owner hands it over; the guardian's device keeps it with `accept_share`.
2. `recover::ask_of` derives the new master key from new words, at the index after the log's current master, and names the owner's head. It issues a fresh nonce for each guardian and names the **share key** of this recovery (the device keeps its secret half in memory). One ask holds the nonce and the share key, so the app shows each guardian its ask in one handover in person (a QR code). The guardian's app reads its own credential with the owner from the private record (`approve::credential_with`) and calls `identity.approveRecovery` on its own executor: the executor reads the owner's log, refuses when the head differs (409 `log-moved`), and signs the approval with the agent's device key. The approval signs the nonce and the credential's id, and carries the credential. Only the operator on that machine may call it. The guardian's flow (`approve`) also gives back its share, sealed to the share key, when it holds one for the policy that the owner's log commits to.
3. `recover::recover` refuses an approval with a nonce that this device did not issue. It builds the event (the policy, the nonces, the approvals, signed by the new master key) and posts it with `identity.postPending`, which needs no signature: the store checks the event. The fold checks that each approval has its own issued nonce and a valid credential that links the guardian and the owner. The store also refuses a credential that is younger than its change delay, at the accept and at the sweep, so a person cannot make a guardian of a friend just before the recovery. The executor reads and checks a log that holds a `recover` against the guardians' logs (`KelCache`); a guardian log that it cannot read fails the check.
4. `identity.pending` and `identity.status.pending` list the identity's pending events (`PendingChange`: id, kind, due time, state). `cancel::cancel` signs the cancel request with the current master key; `identity.cancelPending` sends it.
5. After the `recover` joined the log, `recover_record` combines the threshold of shares, opens the old record through the guardians key and writes it again, signed by the new master key, for the new words. The new record has no guardians key: the `recover` cleared the `guard`, so the owner sets guardians again. This write comes before the restore. A threshold of guardians that completes a recovery can read the whole record. Every device key is unlinked. The new device enrols with `RestoreFlow::start_of`, which takes the identity's DID because the new words are not master #0.
6. An executor built without the `format-2` feature reports `newerFormat` in `identity.status` for such a log and does not accept it.

</details>

<details><summary>Where in the code</summary>

- [flows/](../../../../../ad4m-identity-client/src/flows/): `guardians.rs`, `approve.rs`, `recover.rs`, `cancel.rs`; the pending calls are on `ExecutorRpc` in [executor.rs](../../../../../ad4m-identity-client/src/executor.rs).
- [pending.rs](../../../../../rust-executor/src/identity/pending.rs): `identity.pending`, `postPending`, `cancelPending`, `approveRecovery` on `IdentityService`; the registrations are in [identity_ws.rs](../../../../../rust-executor/src/api/identity_ws.rs).
- [cache.rs](../../../../../rust-executor/src/identity/cache.rs): `KelCache::load_guardians`, `fold_log_with`.
- [pending.rs of the store](../../../../../identity-store/src/pending.rs): accept, cancel and sweep of pending events.
- [recovery.rs](../../../../../ad4m-identity-core/src/recovery.rs): the approval statement and its check, with the nonce and credential rules.
- [recover_credentials.rs](../../../../../ad4m-identity-core/tests/recover_credentials.rs): the tests of those rules.
- [identity-recovery.test.ts](../../../../../tests/js/tests/identity-recovery.test.ts): the whole flow on real executors.

</details>
