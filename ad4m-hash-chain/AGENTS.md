# ad4m-hash-chain — agent guide

The generic module under the key log of `did:scid:coasys:1`
(`docs-src/identity/did-scid-coasys-1.md`, sections 2, 4 and 5).
It stores and checks append-only, **linear** chains of signed JSON entries. It knows
bytes, hashes, signatures, order and forks; it does not know what an entry means. A
chain type gives the meaning through `ChainPolicy` (the KEL's `KelPolicy` lives in the
identity core, not here).

| File | What |
|---|---|
| `src/lib.rs` | `Entry`, `entry_hash`, `entry_hash_json`, `entry_json`, `entry_from_json`, `ChainPolicy`, `Chain<P>`, `fold`, `fold_stored`, `import`, `compare`, `ForkEvidence`, `ChainError`, `ImportOutcome` |
| `src/jcs.rs` | RFC 8785 canonical JSON; refuses floats (finite or not) and integers outside ±(2^53 − 1); `canonical_json_exact` writes a secret-bearing text once, at its length, and writes none of a refused value; the canonical-text check behind `entry_from_json` |
| `src/codec.rs` | SHA-256 multihash (`0x12 0x20`, base58btc, no multibase prefix, `Qm…`), Ed25519 multikey (`z6Mk…`), proof value |
| `src/proof.rs` | `Proof`, `signing_input`, `signing_input_json`, `verify_proof`, `verify_proof_json` (`eddsa-jcs-2022` with `domain`, Ed25519 `verify_strict`) |
| `src/store.rs` | feature `store`: `ChainStore`, `StoredEntry`, `StoreError`, `MemoryChainStore` |
| `src/store/sqlite.rs` | feature `sqlite`: `SqliteChainStore` (tables `chain_heads`, `chain_entries`, `chain_forks`), `append_in(&Transaction, …)` |
| `src/wasm.rs` | feature `wasm`: wasm-bindgen `entryHash`, `compare` |
| `vectors/*.json` | shared vectors; every build target must give the same answers |
| `tests/common/mod.rs` | the test chain type (`test:chain`) and the vector builder/checker; the builder computes signing inputs from the spec text, the checker runs the crate's own functions |
| `tests/rfc8785/` | RFC 8785 test data (source and the float cases left out: its README) |

## Rules

- **The core does no I/O, reads no clock, draws no randomness.** Only the store adapters
  touch storage. The core (no features) must build for `wasm32-unknown-unknown`.
- The entry hash is `multihash_b58(sha256(JCS(entry without "proof")))`. A receiver
  always computes it itself; never trust a hash a sender gives. Only multihash code
  `0x12` is accepted.
- The signing input is `sha256(JCS(proof without proofValue)) ‖ sha256(JCS(entry without
  proof))`; a verifier states the domain it expects. Which key must sign is the policy's
  question, never the module's.
- No function panics on outside data and there are no convenience twins: `entry_hash`
  and `signing_input` return `Result<_, CanonError>` (an entry with a float, an unsafe
  integer or no object form has no canonical form). A typed entry is checked for floats
  before it becomes JSON, so NaN and ±∞ are refused, not hashed as `null`. A `*_json`
  variant exists only where the crate itself needs it (the wasm export and the store hash
  JSON; `verify_proof` builds on `verify_proof_json`; the vectors check
  `signing_input_json`).
- **The hash covers the parsed entry, so a received text must be its canonical form.**
  Text from outside (a peer, a file, a store row) goes through `entry_from_json`, which
  refuses any text that is not byte for byte the JCS text of the entry it parses into:
  that refuses a duplicate member name (I-JSON, RFC 7493), a member the type drops
  (`"key": null` for a skipped `None`), and `1e2`, `-0` or `100.0`. A JavaScript object
  (the wasm exports) has no text: what `JSON.stringify` gives is what is hashed.
- `import` keeps every copy of a new entry that shares a hash (the hash leaves out
  `proof`) and appends the first copy that passes; it fails only when none does.
  `ImportOutcome::Appended { head, entries }` carries the copies it appended (owned, in
  seq order): a caller persists those, never its own pick from the batch, because a copy
  stripped of its proof hashes the same and fails the next `fold`. The serialized form
  (vectors) gives `count` only.
- `import` clones the state once per batch, plus once for each copy that has another copy
  of its entry still to try; a single copy steps on the staged state in place
  (`tests/chain.rs` counts the clones).
- The SQLite store answers as the memory store does (`range` past `i64::MAX` is empty)
  and reads a negative stored integer as an error. Its expect check is a compare-and-set
  in the head-row write itself. A deferred transaction whose snapshot another connection
  passed (`SQLITE_BUSY_SNAPSHOT`) gets `Conflict` with the head read on a fresh read-only
  connection, or `Backend` when that head is still the expected one.
- `Chain::append` and `import` change nothing when a check fails. Order of checks:
  canonical form, `seq`, `prev`, chain id, then the policy. `append` copies the state for
  that; `fold` fails as a whole, so it applies every entry to one state in place and never
  copies it (a state that grows with the chain would make a copy per entry quadratic;
  `tests/chain.rs` counts the copies). `Chain::appended` consumes the chain and steps it in
  place, no copy: for a batch a caller stages on one copy of a chain it keeps (the identity
  store's append), which so costs one copy whatever its length and wherever it fails.
- **Fork detection only.** Two entries at one seq give `ForkEvidence`; nothing appends;
  the store keeps both (`record_fork`). The module never truncates a chain, never picks a
  branch, and a shorter peer chain is `WeExtend` (the chain type decides if that alarms).
- A store checks nothing but the expected head (and that the batch runs on from it); the
  caller runs `Chain::append`/`import` first.
- `fold_stored` is for a host's own stored, already-verified chain only: it calls the
  policy's `genesis_stored`/`apply_stored`, which may leave out checks that only refuse (the
  proof verification first) and must change the state as `genesis`/`apply` do. Their
  defaults are `genesis`/`apply`, so a chain type that does not opt in loses no check. The
  canonical form, `seq`, `prev` and chain id checks run either way. Never use it on entries
  from outside.
- Linear core, no DAG. No networking, gossip, consensus, timestamps in entries, pruning or
  cross-call buffering of early entries: those belong to a chain type or a backend.
- Changing an encoding changes every KEL hash: the `coasys/1` bytes must not change.

## Tests

```bash
cargo test -p ad4m-hash-chain --all-features
cargo clippy -p ad4m-hash-chain --all-features --all-targets -- -D warnings
cargo fmt -p ad4m-hash-chain --check
cargo build -p ad4m-hash-chain --target wasm32-unknown-unknown --no-default-features
```

The vectors on wasm need a `wasm-bindgen-test-runner` of the same version as the locked
`wasm-bindgen` (see `Cargo.lock`), for example installed into the target dir:

```bash
cargo install wasm-bindgen-cli --version <locked version> --locked --root target/wasm-tools
CARGO_TARGET_WASM32_UNKNOWN_UNKNOWN_RUNNER=$PWD/target/wasm-tools/bin/wasm-bindgen-test-runner \
  cargo test -p ad4m-hash-chain --target wasm32-unknown-unknown --features wasm
```

CI runs the same in the `clippy` job (step `identity crates wasm tests`).

`tests/vectors_fresh.rs` fails when the committed vectors differ from what the generator
builds from its fixed seeds. After an intended change, regenerate and review the diff:
`AD4M_HASH_CHAIN_WRITE_VECTORS=1 cargo test -p ad4m-hash-chain --test vectors_fresh`.
A changed hash in `entry-hash.json` or `signing-input.json` is a format change.
