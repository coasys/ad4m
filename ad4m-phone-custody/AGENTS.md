# ad4m-phone-custody — agent guide

The phone's custody: its device keys, its master key and the identity flows, exported to the phone
app through uniffi. A member of the workspace; nothing on the desktop links it, and it does not
depend on `ad4m-custody` (which keeps master keys on a computer) or on the executor
(`tests/boundary.rs` reads `cargo tree`).

- **Device keys.** An Ed25519 signing key and an X25519 encryption key, made on the phone and kept
  only as seeds sealed by a key the platform holds (on Android a non-exportable Keystore AES-GCM
  key). The phone app's `DeviceKey` plugin is the only caller; what crosses into JavaScript is
  public keys and signatures.
- **Master key.** Kept behind a second, biometric-gated Keystore key. The phone has no executor: it
  runs `ad4m-identity-client`'s flows against the identity store through `ViaStore`, over the ports
  this crate supplies (`src/ports.rs`).
- **Custody state.** `PhoneIdentity::master_waiting` (a master key waits in the inbox) and
  `record_owed` (this phone's mark is owed) are two independent facts; the model page
  [Person identity](../mental-models/agents/identity/person-identity/README.md) owns what they mean
  and how an app shows each.
- **Without a computer.** It makes an identity from new words, restores one from its 12 words and
  rotates the master key with them (`src/steps.rs`, over the steps `ad4m-identity-steps` shares
  with the desktop). Event #0 without a vouching token carries a proof of work, solved up to
  `MAX_SOLVE_BITS` (26). Above that it sends no proof, and the store decides. A vouching token
  replaces the proof.

| Path | What it holds |
|---|---|
| `src/lib.rs` | The uniffi surface (`uniffi::setup_scaffolding!()`); the namespace is the crate name |
| `src/vault.rs`, `src/checkpoint.rs`, `src/file.rs` | The sealed key files, the master-key vault, its checkpoints; the folder lock (`flock_exclusive`) |
| `src/identity.rs`, `src/holder.rs`, `src/claim.rs`, `src/session.rs`, `src/ports.rs`, `src/steps.rs` | The flows over the store, the holder's answers, the claim, the session signature, the ports, the step machines |
| `src/bin/uniffi-bindgen.rs` | The bindings generator (feature `bindgen`), built with this crate's uniffi version |
| `tests/store.rs`, `tests/real_store.rs` | The flows against an in-process identity store, and against the store binary |
| `tests/origin_vectors.json` | The origins a session is signed for; read by `src/tests.rs` and by the phone app's JVM test |

`clippy.toml` bans `std::fs::File::lock` and its siblings: the pinned std has no Android
implementation for them. Lock with `crate::file::flock_exclusive`.

## Build and test

```sh
cargo test -p ad4m-phone-custody
cargo clippy -p ad4m-phone-custody --all-targets --no-deps -- -D warnings
```

The library is `ad4m_phone_custody` (crate types `lib`, `cdylib`, `staticlib`): the Android `.so`
is `libad4m_phone_custody.so`, and the generated Kotlin package is `uniffi.ad4m_phone_custody`.
Kotlin bindings: `cargo run -p ad4m-phone-custody --features bindgen --bin uniffi-bindgen -- generate --library <lib> --language kotlin --out-dir <dir>`.
The `.so` ships in the APK twice (arm64 and x86_64), so build it small with
`cargo build --profile phone-release` (the workspace's `[profile.phone-release]`).
