# ad4m-browser-custody — agent guide

A browser as a **linked device** of a person's `did:scid:coasys:1` identity, built for wasm32 and
shipped as the npm package `@coasys/browser-custody`. The browser makes a device key and an enc key
once, joins an identity by an offer link, waits for the holder's confirmation, shows the identity
and its devices, and signs the `coasys:session` statements that `user.sessionChallenge` →
`user.loginWithKey` → `user.renewSession` take. It keeps **no master key**: no make, restore or
rotate, and no take, ask or send of the master key (its claim says `canKeepMaster: false`, and
`NoMasterVault` refuses every master-key call).

It runs the phone's flows ([ad4m-phone-custody](../ad4m-phone-custody/AGENTS.md)) over the same
`ViaStore` of `ad4m-identity-client`, with the ports in JavaScript. It does not depend on the phone
crate (uniffi, files and `flock` do not build for wasm32), on `ad4m-custody` or on the executor
(`tests/boundary.rs` reads `cargo tree`, also that the wasm32 graph holds no `tokio`).

- **Keys.** The seeds are sealed at rest: `Sealer` is a non-extractable WebCrypto AES-GCM key kept
  in IndexedDB (`js/sealer.js`), the label (`device-sign`, `device-enc`) is the AES-GCM associated
  data. The key file (`device-keys`: public keys, sealed seeds, the identity joined, the pending
  claim) is one IndexedDB value (`js/storage.js`). Both seeds are unsealed into wasm memory once
  per page load, because `Signer` is synchronous. Page script of the same origin can still ask the
  package to sign: the seal protects the file as stored, not against code in the origin.
- **Join.** `Custody::join` stores the pending claim before it posts it, so a lost reply is
  followed by `waitJoined`, not repeated. `waitJoined` asks the store's `state` route for at most 8 s
  a time up to the caller's deadline; a store that does not answer is `waiting`, not an error.
- **Devices.** `devices` is the log's keys named from the private record. The holder adds a key to the
  log first and wraps the record to it after, so for a moment the record has no key for this
  browser: the devices are then the log's, named `Device d2`.
- **Not kept across page loads.** The log checkpoints (the heads this browser accepted) and the
  record's `record_seen` marks live in memory, so the rollback protection of a log or record older
  than one seen covers one page load, not more.
- **Ports.** `src/ports.rs`: `Storage`, `Sealer`, `Env` (clock and sleep); the store's HTTP is
  `ad4m_identity_client::HttpClient`. In a page they are JavaScript objects (`src/js.rs`, `fetch`
  for HTTP); natively the tests give in-memory ones.

| Path | What it holds |
|---|---|
| `src/custody.rs` | `Custody`: create, join, wait, cancel, sign, status, devices; the key file |
| `src/session.rs` | The `coasys:session` statement and its signature; `origin_of` (a copy of the phone's, same vectors) |
| `src/ports.rs`, `src/vault.rs`, `src/error.rs` | The ports; `NoMasterVault`; `Error` (its variant name is the JS `Error`'s `code`) |
| `src/js.rs` | wasm32 only: `BrowserCustody` (wasm-bindgen) and the JavaScript ports (storage, sealer, `fetch`, `Date`/`setTimeout`) |
| `js/` | The package's hand-written glue: `index.js` / `index.d.ts` (`openDeviceKey`, the `DeviceKey` plugin shape of WE), `storage.js` (IndexedDB), `sealer.js` (WebCrypto) |
| `scripts/build.mjs` | Builds `pkg/`: cargo for wasm32, `wasm-bindgen --target web`, `wasm-opt -Oz` when present, the glue copied beside |
| `tests/store.rs`, `tests/boundary.rs`, `tests/common/` | Native flows against an in-process identity store; the dependency graph; the store, router client and holder both test kinds share |
| `examples/fixture.rs` | A store on a local port plus a holder: the other side of `tests-js/` |
| `tests-js/node.test.mjs` | The built package under Node against the fixture |

## Build and test

```sh
cargo test -p ad4m-browser-custody
cargo clippy -p ad4m-browser-custody --all-targets --no-deps -- -D warnings
cargo clippy -p ad4m-browser-custody --target wasm32-unknown-unknown --no-deps -- -D warnings
node ad4m-browser-custody/scripts/build.mjs        # pkg/: needs wasm-bindgen CLI = Cargo.lock's version
node --test ad4m-browser-custody/tests-js/         # the wasm package in Node, against the fixture
```

The CLI must be the version of the `wasm-bindgen` crate in `Cargo.lock`
(`cargo install wasm-bindgen-cli --version <it> --locked`, or `WASM_BINDGEN_BIN`). `tests-js` runs
`cargo run --example fixture`: it makes an identity, opens an offer, and verifies the signed
statement the package hands it with `ad4m_identity_core::verify_signed`. Node has no IndexedDB, so
`tests-js` uses in-memory storage and a real WebCrypto sealer. `js/storage.js` and `js/sealer.js` are
checked in Chrome: serve `pkg/` over HTTP (any static server, `.wasm` as `application/wasm`), start
`target/debug/examples/fixture` with its stdin open, and from a page of that origin run
`openDeviceKey({ storeUrl, storeKeys })` with the `url` and `storeKeys` the fixture prints, then
`create`, `join({ link })`, `waitJoined`, `devices`, `signSession`.

`tests-js` needs the built `pkg/` and cargo, so its script is `test:fixture`, not `test`: the
workspace's `pnpm test` (CI's js-unit-tests, Node only) does not run it.

## Loading it

```js
import { openDeviceKey } from '@coasys/browser-custody';
const deviceKey = await openDeviceKey({ storeUrl, storeKeys }); // loads the wasm, opens the key file
```

`storeUrl` and `storeKeys` are the identity store's URL and its pinned keys (the app ships them; the
page never takes keys from the store). The store must answer the page's origin: set `CORS_ORIGINS`
of `identity-store` to it (it allows `GET`, `POST`, `PUT`, `DELETE` and the headers `content-type`,
`x-coasys-request`, `x-coasys-inbox`). Pass `wasm` to `openDeviceKey` (or call `init(module)`
first) when the app serves the `.wasm` itself.
