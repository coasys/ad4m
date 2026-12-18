# Store data

The identity store also holds what the devices of a person's identity leave for each other: **device inboxes**, the **private record** and the **request box**. A write to one of them changes nothing in the key log.

**Why:** A device that is offline reads later what another device left. The key log holds the keys, so the messages, the device names and the requests stay outside it.

**Parent:** [Person identity](../README.md)

## Parts
- [Device inbox](device-inbox.md): the sealed messages that a master key sends one device, before and after it joins.
- [Private record](private-record.md): the encrypted description of the devices, which the identity's keys read.
- [Request box](request-box.md): the short requests that a device leaves, for the master key or for a revocation.

<details><summary>How it works</summary>

1. The agent language offers the device inbox, the private record and the request box as `identity*` calls ([Language interface](../../../../languages/runtime/interface.md)).
2. In the identity store, each offer open, inbox write, record write and request post takes one token of a per-identity limit (`429`, scope `identity`).

</details>

<details><summary>Where in the code</summary>

- [identity-store/src/inbox.rs](../../../../../identity-store/src/inbox.rs), [private.rs](../../../../../identity-store/src/private.rs), [request_box.rs](../../../../../identity-store/src/request_box.rs): the store's side.
- [identity-store/src/limits.rs](../../../../../identity-store/src/limits.rs): `take_identity_write`.
- [rust-executor/src/identity/backend.rs](../../../../../rust-executor/src/identity/backend.rs): `IdentityBackend`, the calls to the agent language.

</details>
