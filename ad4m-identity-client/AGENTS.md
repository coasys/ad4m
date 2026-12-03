# ad4m-identity-client — agent guide

The master-key side of `did:scid:coasys:1` for apps.
The executor holds device keys only; an app (the desktop custody service, later the phone and
the auth domain) holds the words and master keys through this crate, builds the events, and
lets its executor co-sign and publish them. No custody key: no service keeps a copy of a
master key for the person.

| File | What |
|---|---|
| `src/lib.rs` | `Clock`, `Random` (the surface passes both: no clock or randomness of its own), `SystemClock` (not wasm32), `OsRandom`, `ClientError` |
| `src/secret.rs` | `Secret<T>`: zeroed on drop, `Debug` prints `<redacted>`, no `Serialize`, no `Clone` |
| `src/vault.rs` | `Vault`, `Unlocked` (one unlock per flow, `MasterUse::ttl_s`: a link's lasts `OFFER_TTL_S + CONFIRM_GRACE_S`, so `confirm` works through the store's grace; a revocation's 300 s; a vault passes `why` to `Unlocked::new`), `MasterSigner` (`Signer` + `index`), `KeySigner`, `MasterUse` (`Link`, `Revoke`, `Unlink`), `VaultError`; the trait has `store_master`, `unlock` and the pending incept of a `create` (`store_pending_incept`, `pending_incepts`, `incept_published`); `MemoryVault` (tests and feature `test-vault`, never in a release build) |
| `src/executor.rs` | `ExecutorRpc` (one RPC call), `ViaExecutor` (the typed `identity.*` calls the flows make: status (`IdentityStatus`, with the executor's `store: Option<StoreInfo>`), log, cosignIncept, publish, openOffer, offers; claiming is the joining executor's call, `ad4m-executor claim`); feature `ws`: `ExecutorRpc` for `ad4m-client`'s `WsRpcClient` |
| `src/flows/create.rs` | `CreateFlow` (words shown, as `CreateScreen::ShowWords(Secret<Vec<String>>)`, zeroed on drop → two typed back → `finish`): master #0, `incept` listing the executor's key as `d1`, `identity.cosignIncept`, fold, the vault keeps master #0 and the co-signed incept, then `identity.publish`; `resume` publishes a kept incept again after a failed or unanswered publish |
| `src/flows/link.rs` | `LinkFlow`: `open` (offer signed by the current master at the head, offer link; with a scanned `DeviceString` the offer is bound to its key, and a string past its `exp` opens none), `signer` (the master under the flow's unlock, for the ticket and its store request), `wait_for_claim` (master-signed list requests; past the offer's `expires` it answers `OfferEnded("expired")` before any request; `link::verify_claim_view` refuses a claim view whose device co-signature does not cover its `encKey` and `canKeepMaster`, before anything is signed; the match code, which covers the device string's `r` when the flow was opened with one), `confirm` (the `add` that spends the claim; takes `&self`, so after a failed publish the flow confirms again while the claim is still `claimed`) |
| `src/flows/revoke.rs` | `revoke` (a `revoke` signed by the current master; optional `since` in ms: the time from which the keys are no longer trusted, within the store's bounds), `key_id_of` |
| `src/flows/unlink.rs` | `unlink_self` (a device signs its own `unlink`, no vault; the result, `SelfUnlinked`, names the key the caller must destroy at once: a surviving copy can still sign a link with an old anchor, which only a `revoke` ends; a key the executor holds unlinks itself through `identity.unlinkSelf`, which destroys it), `unlink_key` (the master unlinks another key; one unlock, `MasterUse::Unlink`) |
| `examples/holder.rs` | the flows over JSON lines against a real executor (features `ws,test-vault`), for `tests/js/tests/identity.test.ts` |
| `tests/flows.rs` | the flows against a real `identity-store` (router in process) through a test executor |

## Rules

- **The words and master keys never reach an executor or a log.** No `ViaExecutor` call takes
  or returns one. Master keys live in a `Vault`; a flow reads one only through `Unlocked`.
- **One unlock per flow** (`Vault::unlock`): linking signs the offer, the list requests, the
  `add` and the ticket push (`LinkFlow::signer`) under one unlock. A callback (`with_unlocked(callback)`) would fit a synchronous flow; the
  flows are async across network calls, so the unlock is a guard the flow holds instead.
- The client re-checks what it reads: every log goes through `fold` here too.
- The core (no features) builds for `wasm32-unknown-unknown`; keep `tokio`, sockets and the
  system clock out of it (they sit behind `ws`, in examples and tests).
- **Custody before publish.** `create` stores master #0 and the co-signed incept in the vault
  before `identity.publish`, and forgets the incept only when the publish answers. A vault that
  refuses leaves nothing public; a lost answer is finished by `resume` (or `finish` with the
  same words), which publishes the identical incept again (the executor answers a repeat of a
  held log with the store's head).
- `create` publishes no proof of work: the store has no brake yet and admits a `#0` without
  one; the `pow` step comes with the brake.

## Tests

```bash
cargo test -p ad4m-identity-client --features ws,test-vault
cargo clippy -p ad4m-identity-client --all-targets --features test-vault -- -D warnings
cargo fmt -p ad4m-identity-client --check
cargo build -p ad4m-identity-client --target wasm32-unknown-unknown
cargo build -p ad4m-identity-client --example holder --features ws,test-vault
```

The flows against a real executor: `cd tests/js && pnpm run test-main-identity`.
