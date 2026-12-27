# Custody channel

The **custody channel** is the set of calls that the desktop app's **custody service**, which keeps the person's master key, makes to the executor. It is no listener of its own: an executor started with `--custody-channel` admits the **custody credential** on a loopback listener.

**Why:** An app window can hold the admin credential, so the channel has a credential of its own. The executor never holds the custody service's X25519 key, so it cannot open a master key that is sealed to that key.

**Parent:** [Client flows](README.md)

<details><summary>How it works</summary>

1. The credential is the first line of the executor's stdin (`read_custody_credential`). A `--custody-channel` start is refused (exit 78) without it, when it is blank, shorter than 32 bytes or equal to the admin credential. Multi-user mode does not stop it: the channel serves only the owner's main agent; tenants (managed agents) never reach custody. `run` refuses to start when `AD4M_CUSTODY_CREDENTIAL` or `AD4M_CUSTODY_CREDENTIAL_FILE` is set.
2. The credential opens a `Custody` session ([Sessions](../../../access/sessions.md)). It holds no capability and acts as the main agent. Dispatch admits only the methods in `CUSTODY_METHODS`, in place of the guard and the local-only check (403 `not-a-custody-call`). The session receives only the events for the operator on this machine.
3. Only this session passes the channel's own check (`admit`, 403 `no-custody-channel`): `identity.custodyStatus`, `identity.inboxSealed`, `identity.signHolderFact`, `identity.claimOffer` with `canKeepMaster` and `enc`, `identity.prepareDevice` with `enc`, and `identity.inboxAck` on a channel executor.
4. The custody `enc` key is an X25519 key other than the wallet's (`wrong-enc`). A claim with it says `canKeepMaster`, so a sender seals the master key to the custody service. The custody service makes a new `enc` key for each link: the log refuses an `enc` that any of its keys has held, an unlinked or revoked one included (K9, `DuplicateKey`). `identity.cosignIncept` refuses nobody on the channel's check: it co-signs an incept that lists this key with the wallet's `enc`, and one with another `enc` only for this session (400 `wrong-enc` for any other caller).
5. The executor sends `inbox-message` for a message in the joined inbox. The custody service reads the sealed messages, each with the SCID and key id (`identity.inboxSealed`), and removes them (`identity.inboxAck`) ([Device inbox](../store-data/device-inbox.md)).
6. With `WithEncKey` (`ad4m-identity-client`), the holder's flows run in the custody service, and the custody `enc` key stays there. With that key, `WithEncKey` answers `identity.inbox`, and gives the master key and the record key typed (`KeyCalls`). A key that the custody `enc` key opens never becomes JSON. It adds the key to `identity.prepareDevice` and to `identity.claimOffer` with `canKeepMaster`, and puts it in the answers of `identity.status` and `identity.custodyStatus`.
7. When the custody key does not open a record key, `WithEncKey` asks the executor (`identity.unwrapRecordKey`), which answers it as JSON; the client decodes it and wipes it. The log of a device linked without `canKeepMaster` lists the wallet's key ([Private record](../store-data/private-record.md)).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/identity/custody.rs](../../../../../rust-executor/src/identity/custody.rs): `CUSTODY_METHODS`, `admit_call`, `admit`.
- [rust-executor/src/agent/session.rs](../../../../../rust-executor/src/agent/session.rs): `Principal::Custody`, `Session::is_custody`.
- [rust-executor/src/config.rs](../../../../../rust-executor/src/config.rs): `read_custody_credential`, `is_custody_credential`, `refuse_custody_channel_without_its_credential`.
- [rust-executor/src/identity/inbox.rs](../../../../../rust-executor/src/identity/inbox.rs): `pull_inbox`, `inbox_sealed`.
- [ad4m-identity-client/src/enc.rs](../../../../../ad4m-identity-client/src/enc.rs): `EncKey`, `WithEncKey`.
- [ad4m-custody/src/service.rs](../../../../../ad4m-custody/src/service.rs): the custody service that makes these calls.
- [ad4m-custody/src/sidecar.rs](../../../../../ad4m-custody/src/sidecar.rs): the same service as a sidecar process.
- [docs-src/identity/did-scid-coasys-1.md](../../../../../docs-src/identity/did-scid-coasys-1.md): the specification.

</details>
