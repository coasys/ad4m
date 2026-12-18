# Tenants

A **tenant** is a person whose identity a multi-user executor (a **host**) serves. The host gives the tenant a [managed agent](managed-agents.md) whose key is a device of the person's identity (`did:scid`). The sign-up policy of the host alone decides who may join: `no_one` (the default), `by_invite` or `anyone`. The host asks for no email.

**Why:** A person who runs no executor can use a friend's host with the identity they already have, and take their data away again. The host holds a device key and no more; the person's key log stays with the person.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

1. `host.join { didScid, offer, inviteSecret, joinHandle? }` runs the gate in this order: multi-user mode, rate limit per network address, a key log for the identity at the identity store, a live record of the identity, the sign-up policy (an invite is looked up by its hash), the tenant cap, then the offer link. `host.info { didScid? }` answers `full` without counting a join of that identity that is still pending. `host.join` is open and a DID is public, so the DID alone changes no record: the offer is checked before any record changes, a `Held` record changes only on a call from a session of its own device, and a `Pending` record is replaced only by a request with its `joinHandle` or once it expired (an offer can be replayed, the handle cannot). A `Held` record is reactivated only while the key log still lists its key; a log that does not is a detach and a fresh join, an unreadable one a `store-unreachable`. The first refusal answers, with its code (`not-a-host`, `rate-limited`, `unknown-identity`, `already-a-tenant`, `signups-closed`, `invite-invalid`, `host-full`, `offer-invalid`, `store-unreachable`).
2. The tenant record starts `Pending`. The host creates the managed agent's wallet key and its `users` account, keyed by the key's DID with no email or password, and claims the person's link offer with it (`claim_for_tenant`). The person's holder then signs the key-log event that lists the key. A poll settles pending joins: the record turns `Active` when the log lists the key, and is abandoned when it expires: the abandon ends the device key the record names and deletes the account of a first join.
3. An email and password sign-up (`user.create`, not the operator's) passes the same sign-up setting and cap once the operator chose a policy (`by_invite` closes it: a sign-up carries no invite), and gets an `Active` tenant record with route `email` and its own DID as identity, so it counts against the cap and passes `admit_call` as every tenant. It has no key log: the revocation sweep skips it. Before the operator chose a policy, email sign-up stays open and `host.join` is closed (`no_one`).
4. An `Active` tenant has sessions on its managed agent. A tenant that is `Held` (a guest who kept their work and was not admitted) has reads, exports, usage and leave only. Every call of a tenant's session passes `admit_call`.
5. `host.leave { keepData }` first turns the record `leaving_keep` or `leaving_delete` (writes are refused, the key name and the choice stay on the record), then runs the steps below; a leave that stops half way, also one whose caller went, is finished by the sweep (one leave of an id runs at a time; a leave that fails in the sweep stays for the next pass and does not stop the other rows). With `keepData` the data stays and the tenant is `Detached`, open to a rejoin onto the same data (the rejoin's new device DID takes over the account, with its credits, and the perspectives, notifications, flow bookkeeping, tasks, AI sessions and billing rows, as an identity re-key does; a turn still running for the old DID is cancelled first, its task finished (also one a cancel or delete aborted just before, and a send a cancel left unfinished) and no row of its sessions left `running`, and a send for that DID is refused until the move ends). Without it the perspectives the tenant owns alone are removed, so are its tasks, AI sessions with their messages, and notifications, the tenant leaves the owners of shared ones, and the record is `Deleted`: a tombstone with no identity, key or route. The device key and its sessions end last, so `host.leave` still answers; a key that is already gone from an unlocked wallet counts as ended, so a retry finishes, and a locked wallet fails the step.
6. A key log that no longer lists a tenant's device key (or lists it as a bot key) makes the revocation sweep detach the tenant.
7. `host.usage` reports a tenant's spaces, private perspectives, storage, AI runs per day and free-access spend. The operator manages the policy, invites and tenants with `host.policy`, `host.setPolicy`, `host.createInvite`, `host.listInvites`, `host.revokeInvite`, `host.tenants` and `host.removeTenant`. `data.export*` and `data.import*` move a person's data in chunks between executors. Imports open at once, all people together, hold at most 4 GiB. An export holds only the perspectives the caller's token may read, and only that token's scope reads its chunks.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/hosting/tenants.rs](../../../rust-executor/src/hosting/tenants.rs): `TenantState`, the gate, `join`, `leave`, `remove_tenant`, `admit_call`, `admit_claimed_guest`.
- [rust-executor/src/hosting/policy.rs](../../../rust-executor/src/hosting/policy.rs): `HostPolicy` and `seed_from_config`.
- [rust-executor/src/hosting/live.rs](../../../rust-executor/src/hosting/live.rs): `LiveEnv`, the side effects on the wallet, the `users` table and the identity service.
- [rust-executor/src/hosting/meter.rs](../../../rust-executor/src/hosting/meter.rs): `host.usage`, `count_ai_run`.
- [rust-executor/src/hosting/export.rs](../../../rust-executor/src/hosting/export.rs), [rust-executor/src/hosting/transfer.rs](../../../rust-executor/src/hosting/transfer.rs): the export file and its chunked carriage.
- [rust-executor/src/api/host_ws.rs](../../../rust-executor/src/api/host_ws.rs), [rust-executor/src/api/data_ws.rs](../../../rust-executor/src/api/data_ws.rs): the `host.*` and `data.*` methods.
- [rust-executor/src/db/hosting.rs](../../../rust-executor/src/db/hosting.rs): the tenant, invite and AI-run tables.
- [rust-executor/src/identity/claim.rs](../../../rust-executor/src/identity/claim.rs): `claim_for_tenant`.
- [ad4m-custody/src/cloud.rs](../../../ad4m-custody/src/cloud.rs), [ad4m-custody/AGENTS.md](../../../ad4m-custody/AGENTS.md): the `add-cloud-device` step, how a person's desktop app joins a host (`host.info`, `host.join`, `host.joinStatus`).
- [deploy/coasys-cloud/README.md](../../../deploy/coasys-cloud/README.md): the deploy of Coasys cloud.

</details>
