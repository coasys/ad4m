# ad4m-identity-steps

The identity steps the desktop and the phone share: make an identity from new words, restore one
from its 12 words, and rotate its master key with them. A library only — nothing runs it on its
own.

Two crates use it, by path:

- `ad4m-custody` — the desktop's identity window (`src/service.rs`), over the executor's RPC.
- `ad4m-phone-custody` — the phone's step machines (`src/steps.rs`), over the identity store's
  HTTPS (`ViaStore`), with no executor on the phone.

Each keeps its own conversation with the person and its own vault. What both must do alike lives
here, so a make, a restore or a rotation means the same thing on either.

## Modules

| Module    | What it holds                                                                                                                                                                                                                                                      |
| --------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `make`    | `MakeWords`: the 12 words made (`Zeroizing`), two positions asked back, and the identity made from the seed with this device's key in its incept                                                                                                                   |
| `words`   | Why typed words were refused, in the sentences a person reads                                                                                                                                                                                                      |
| `epoch`   | `EpochRecovery`, `recover_lost_epoch`, `words_make_current_master`: the words-gated way back from a lost custody epoch, before a rotation                                                                                                                          |
| `rotate`  | Rotate the master key with the words                                                                                                                                                                                                                               |
| `restore` | The lock-out list, its check, the restore's rotation and enrolment, and `revoke_again` for a rotation whose revoke was refused                                                                                                                                     |
| `rpc`     | What a refusal from the executor says to a person, in a sentence; `refusal` reads the four the flows act on (a wait, a refused proof, a note kept already, no identity) from the answer's `error.data`, never from the message text                                  |
| `notes`   | What a hand-over of a new master key left undone                                                                                                                                                                                                                   |
| `publish` | `PublishGate`: publishing a kept incept one at a time per vault, with a store's refusal for good (not a refused proof, which a new proof can pass) remembered so it is not retried until the incept is discarded; a step holds the gate (`hold`) while it publishes something no kept incept may be published beside |

Generic over `ad4m_identity_client::ExecutorRpc`, which is how each caller reaches the identity
store: through the desktop's executor, or straight over HTTPS on the phone. The steps are
transport-neutral and platform-neutral, not backend-neutral: they are written against ad4m's
identity client (`ExecutorRpc`, `ViaExecutor`, `Vault`), and a different backend would need its own
steps. What they do not name is a transport, a runtime or a platform. The publish gate's lock waits
under any executor, so it runs on the desktop's tokio and on the phone's `block_on` alike.

## Boundary

`tests/boundary.rs` keeps it that way: the crate depends on no executor, transport, runtime or
platform crate (read from `cargo tree -p ad4m-identity-steps`).

## Testing

```sh
cargo clippy -p ad4m-identity-steps --all-targets --no-deps -- -D warnings
cargo test -p ad4m-identity-steps
```

The flows themselves are tested where they run: `ad4m-custody` (the identity window, against its
fakes) and `ad4m-phone-custody` (`tests/store.rs` against an in-process identity store,
`tests/real_store.rs` against the store binary).
