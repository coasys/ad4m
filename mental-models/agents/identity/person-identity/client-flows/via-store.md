# ViaStore

**ViaStore** answers the `identity.*` calls of the [client flows](README.md) from the routes of the identity store. A device without an executor, such as a phone or a browser page, runs the flows with it and signs with its own device key. A browser page keeps no master key, so it runs only the join, the status and the device list.

**Why:** A phone has no executor that signs, opens messages and checks logs for it. `ViaStore` does that work in the app, and the app keeps the secret keys behind the ports that it passes.

**Parent:** [Client flows](README.md)

<details><summary>How it works</summary>

```
flow ── identity.* ──► ViaStore ── HTTPS, signed with the device key ──► identity store
                          │       (a restore passes requests that a master key signed)
                          │
                          └─ check each log before use; keep its accepted head (checkpoint)
```

1. The app passes these ports:

| Port | Job |
|---|---|
| `HttpClient` | sends one request; the app owns TLS and the timeouts |
| device key (`Signer`) | signs store requests, pre-join inbox reads, claims, the co-signature of an `incept` and record envelopes |
| X25519 key (`EncKey`) | opens inbox messages and unwraps the record key |
| `Clock`, `Random` | the expiry and nonce of a request, and the random value of a device string |
| `StoreEndpoint` | the store URL and the trusted store keys, which the app ships pinned and never takes from the store. A pre-join inbox read tries each until the store accepts the name |
| `LogCheckpoints` | the accepted head of each identity's log |

2. The app passes the SCID that the device key speaks for, which it keeps in its own storage (`ViaStore::identity`). Without it, the device speaks for an identity only after it publishes an `incept` that lists its key, or after the person accepts a claim ([Joining](../joining.md)). A log that lists the key binds nothing by itself.
3. Before `ViaStore` uses a log, it folds it (`admitted`). The SCID of the log must be the one that it read. The head must name that log and its last event, and a trusted store key must have signed it when `StoreEndpoint` names one.
4. A head below the checkpoint is refused (`store-behind`). A log that does not pass through the checkpoint is a fork (`fork`). `identity.resetLog` forgets the checkpoint. The default (`MemoryCheckpoints`) forgets on restart; an app can pass a port that persists (`with_checkpoints`).
5. A request that it signs as the device needs a device key that is valid at the head without the bot mark (`no-identity`).
6. Without a trusted store key, it refuses `identity.publish`, a claim, `identity.prepareDevice`, each call that signs or commits with the device or a caller's signature, and each request that it would sign as the device (`no-store-keys`). Reads that need no signature still answer.
7. A method that it does not serve, such as `identity.resolve` or `identity.rekey`, answers `501 not-served`.
8. It gives the master key and the record key to the flows typed (`KeyCalls`), in memory that it wipes, never as JSON.
9. Where a call differs from the executor's, the page of its concept says how: [Joining](../joining.md), [Private record](../store-data/private-record.md) and [Request box](../store-data/request-box.md).

</details>

<details><summary>Where in the code</summary>

- [ad4m-identity-client/src/store.rs](../../../../../ad4m-identity-client/src/store.rs) (feature `store`): `ViaStore`, `HttpClient`, `StoreEndpoint`, `LogCheckpoints`, `MemoryCheckpoints`.
- [ad4m-identity-client/src/enc.rs](../../../../../ad4m-identity-client/src/enc.rs): `EncKey`, `SoftEncKey`.
- [ad4m-identity-client/tests/store.rs](../../../../../ad4m-identity-client/tests/store.rs): the flows against the identity store.

</details>
