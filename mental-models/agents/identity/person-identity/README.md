# Person identity

A person's identity is a `did:scid:coasys:1` DID: a key log signed by the person's master keys. A device key signs only one event: the `unlink` of itself. An agent's `did:key` can be a **device key** in that log, and then it speaks for the person, unless the key has the bot mark ([Bots](bots.md)). The executor holds device keys only; the master keys and the 12 words stay in the person's apps. The identity store also holds what a person's devices leave for each other: device inboxes, the private record and the request box.

**Why:** A master key that never reaches an executor cannot leak from it. The person adds and removes devices in the log, and every executor checks a key against the same log. Logs arrive through the agent language (the identity store), so a deployment can change the store without a change to the executor.

**Parent:** [Identity](../README.md)

## Parts
- [Store data](store-data/README.md): what the identity store holds for the devices besides key logs.
- [Joining](joining.md): how a device claims an offer, by link or device string, and binds.
- [Bots](bots.md): device keys with the bot mark.
- [Log admission](log-admission.md): how the store admits a new log, by a vouching note or by the brake.
- [Client flows](client-flows/README.md): the steps that an app runs, through its executor or through the identity store.
- [Master key](master-key/README.md): who keeps it, and how it is rotated, restored or removed.

<details><summary>How it works</summary>

1. `KelCache` keeps each log the executor checked (`SqliteChainStore` `coasys:kel`, and the accepted head in `identity_heads`). The **trusted seq** is the seq of the store-signed head it accepted under a key of `identity.storeKeys` (`KelCache::trusted`). `IdentitySettings::from_config` takes `identity.storeUrl` and `identity.storeKeys` from the config, else the bootstrap seed's `identityStore`. A configured store URL never takes the seed's keys: it needs its own `identity.storeKeys`, else `identity.publish` and `identity.claimOffer` refuse with `no-store-keys`.
2. `record_agent_if_listed` binds a local agent's `did:key` to the SCID in `identity_agents` when the key is valid at the trusted seq. On the first binding it publishes the **person profile** ([Agent profiles](../profiles.md)). For the main agent, the claim that listed the key can hold or stop this binding ([Joining](joining.md)). `identity_of_agent` reads the binding; `agent.get` and `agent.status` carry it as `identity`. A [bot](bots.md) has the binding but no `identity` and no person profile.
3. `LanguageController::verify_expression_proof` checks a profile by a `did:scid` author with `identity::verify_expression`: the signing key must be valid at the record's anchor ([Signing and verification](../signing-and-verification.md)). Links are judged at their own anchor ([Link verdicts](../../../perspectives/links/verdicts.md)).
4. A device joins when a holder confirms the claim of its key. For the main agent, the operator record limits the first link ([Joining](joining.md)).
5. A different valid event at a held seq is a fork: the executor sends `identity-fork` to the local agents bound to the identity, bots included. `identity.resetLog` drops the cached log.
6. `identity.rekey` (local only) gives the main agent a new wallet key; nothing changes in a log ([Wallet and keys](../wallet-and-keys.md)). It revokes the main agent's grants, moves owners from the retired DID, and republishes the profile.
7. `identity.unlinkSelf` publishes an `unlink` that the agent's device key signs (`identity/unlink.rs`). The executor then takes the key out of use and deletes its secret. The main agent gets a new key, as with `identity.rekey`. A managed agent's key is retired, and its grants end. When the log that a local agent is bound to (a bot too) shows its key unlinked or revoked, the key ends the same way.
8. The agent language offers the device inbox, the private record and the request box as `identity*` calls ([Language interface](../../../languages/runtime/interface.md)). In the identity store, each offer open, inbox write, record write and request post takes one token of a per-identity limit (`429`, scope `identity`).
9. A **holder** is an app that keeps the master key ([Master key](master-key/README.md)). It runs the [client flows](client-flows/README.md), which reach the store through its executor, or directly on a device without one. Its **vault** keeps the master key, and each flow that signs with a stored key opens the vault once. A flow uses a master key, from the vault or from the 12 words, only on a log that holds, at its seq, the highest head at which the vault saw a master key used and the last event that a master key signed. Before the holder publishes an event that a master key signed, the vault keeps it (`keep_publish`), and of two flows of one vault that signed on the same log only one publishes. If the served log ends before the kept event, the next use publishes it again, unless the store refused the event itself or the vault cannot read whether it did. If another event holds its seq, the holder forgets or replaces the kept one ([Device inbox](store-data/device-inbox.md)). A `revoke` or `unlink` goes on when the vault cannot keep or record these, but it does not send a kept event whose refusal it cannot read; every other use of the key is refused then.
10. `identity.status` also reports whether the store is too old for this build (`store.outdated`, read from the interface number in the store's `/v1/health`; a store that names none is older). A store that gave no whole answer is not called old. The custody service says so before any step that writes to the store or publishes to it starts (create, link, rename, take or ask for the master key, remove it from this computer, and the like), and its automatic refresh at startup does not run against it; reads still do.
11. This page owns the **custody state** an app shows, on the computer (`CustodyPublic`, from `publicState`) and on the phone (`PhoneIdentity`), where the two facts are `masterWaiting` and `recordOwed` (`master_waiting` and `record_owed` in Rust). `masterWaiting` is true when a master key another device sent waits in the device's inbox; the app offers to accept it. `recordOwed` is true when this device keeps the master key but its mark in the private record is still owed (a make or take whose record write failed); the app offers to finish setting up this device. The two are independent: a take that kept the key, whose record write failed and whose inbox message stayed, leaves both true. Then the app shows only the waiting key, because the same take (`take-master`, `take_master`) answers both and makes the mark. Other docs link here instead of restating them.

RPC calls: `identity.status`, `log`, `resolve`, `keyOwner`, `resetLog`, `cosignIncept`, `publish`, `unlinkSelf`, `openOffer`, `offers`, `claimOffer`, `joinStatus`, `acceptJoin`, `cancelJoin`, `prepareDevice`, `endPrepared`, `inbox`, `inboxSealed`, `inboxAck`, `inboxPut`, `record`, `recordPut`, `signHolderFact`, `unwrapRecordKey`, `requests`, `postRequest`, `deleteRequest`, `devices`, `rekey`, `custodyStatus`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/identity/](../../../../rust-executor/src/identity): the executor's side; file map and rules in its [AGENTS.md](../../../../rust-executor/src/identity/AGENTS.md).
- [rust-executor/src/api/identity_ws.rs](../../../../rust-executor/src/api/identity_ws.rs): the `identity.*` methods and their guards.
- [rust-executor/src/db/identity.rs](../../../../rust-executor/src/db/identity.rs): `operator_record`, `identity_agents`, `identity_joins`.
- [ad4m-hash-chain/](../../../../ad4m-hash-chain), [ad4m-identity-core/](../../../../ad4m-identity-core): the log and its rules. [ad4m-identity-client/](../../../../ad4m-identity-client): the holder's and the device's side (`flows/`, `Vault`, `WithEncKey`, `ViaStore`). [identity-store/](../../../../identity-store): the store.
- [core/src/identity/IdentityClient.ts](../../../../core/src/identity/IdentityClient.ts): the SDK calls. [cli/src/identity.rs](../../../../cli/src/identity.rs): `init --operator`, `claim`, `link-code`, `rekey`.
- [docs-src/identity/did-scid-coasys-1.md](../../../../docs-src/identity/did-scid-coasys-1.md): the DID method spec.

</details>
