# Client flows

The **client flows** are the steps that an app runs, in `ad4m-identity-client`, for a person's identity. A flow makes its `identity.*` calls through one port (`ExecutorRpc`), and the app chooses what answers them: its executor, or the identity store.

**Why:** The same flows and the same checks run on an app with an executor and on a device without one. The words and the master keys stay with the app.

**Parent:** [Person identity](../README.md)

## Parts
- [Custody channel](custody-channel.md): the calls of the desktop app's custody service to its executor.
- [ViaStore](via-store.md): answers the calls from the identity store, for a device without an executor.

<details><summary>How it works</summary>

```
                          ┌─► executor RPC ──────────────────► executor ──► identity store
flow ──► ViaExecutor ─────┼─► WithEncKey ──► executor RPC ───► executor ──► identity store
                          └─► ViaStore ─────────────────────────────────► identity store
```

1. `ViaExecutor` holds the typed `identity.*` calls of the flows, over an `ExecutorRpc`.
2. With the `ws` feature, the WebSocket RPC client of an executor is an `ExecutorRpc`. `WithEncKey` wraps one for a custody service ([Custody channel](custody-channel.md)). `ViaStore` is one without an executor. The calls that answer a secret key are typed (`KeyCalls`): only `WithEncKey` and `ViaStore` give the master key (`take_master`).
3. The app also passes the **vault** that keeps the master key ([Master key](../master-key/README.md)), the clock and the random source.
4. The flows create an identity, link a device ([Joining](../joining.md)), send and take the master key ([Device inbox](../store-data/device-inbox.md)), write the [Private record](../store-data/private-record.md), answer the [Request box](../store-data/request-box.md), revoke or unlink device keys, and [rotate](../master-key/rotation.md), [restore](../master-key/restore.md) or [remove](../master-key/copies.md) the master key.

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/executor.rs](../../../../../ad4m-identity-client/src/executor.rs): `ExecutorRpc`, `ViaExecutor`.
- [ad4m-identity-client/src/flows/](../../../../../ad4m-identity-client/src/flows): the flows.
- [ad4m-identity-client/src/lib.rs](../../../../../ad4m-identity-client/src/lib.rs): `Clock`, `Random`.
- [ad4m-identity-client/AGENTS.md](../../../../../ad4m-identity-client/AGENTS.md): the file map and the rules of the crate.
- [ad4m-custody/AGENTS.md](../../../../../ad4m-custody/AGENTS.md), [ad4m-phone-custody/AGENTS.md](../../../../../ad4m-phone-custody/AGENTS.md), [ad4m-identity-steps/AGENTS.md](../../../../../ad4m-identity-steps/AGENTS.md): the apps' custody crates that run the flows (the desktop service, the phone's library, the steps both share).
- [ad4m-browser-custody/AGENTS.md](../../../../../ad4m-browser-custody/AGENTS.md): a browser page as a linked device: the join and the key-login signature, in wasm.

</details>
