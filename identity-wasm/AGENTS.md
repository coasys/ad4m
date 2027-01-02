# @coasys/identity-wasm

`ad4m-identity-core`'s `wasm` feature built with wasm-bindgen for the `web` target. The
coasys.id site uses it for the master key holder's steps: a new master and its words, the key
log, the hosted-device link (node offer, claim check, `add`), the master-signed web login, and
"link this browser": a page with the master key (`DeviceLink`, `signRevoke`) gives another
coasys.id page a device key of its own (the `device` exports), and with the same class an app.
There is no Rust and no crypto in this directory: the code is
`ad4m-identity-core/src/{holder,device_link,device,membrane,turn,site_key,site_record,site_rotation,key_log_file,wasm}.rs` and `src/wasm/site.rs`.

## Build and test

```bash
cargo install wasm-bindgen-cli --version <the version in Cargo.lock> --locked   # once
pnpm --filter @coasys/identity-wasm build   # -> pkg/identity.js, identity.d.ts, identity_bg.wasm
pnpm --filter @coasys/identity-wasm smoke   # loads pkg/ with init() under Node and calls the exports
```

`scripts/build.mjs` refuses a wasm-bindgen CLI that differs from the locked crate (set
`WASM_BINDGEN_BIN` for one outside `PATH`). The behaviour is tested in Rust, on wasm32 under
Node: `ad4m-identity-core/tests/{holder,device_link,device,wasm_holder,wasm_device,wasm_site}.rs`; the
record, the rotation and the key log file against a real store and the client library:
`ad4m-identity-client/tests/site_record.rs` and `tests/site_record/rotation.rs`.

`verifyMembrane` (`wasm.rs`) is the one export that is not for the site: the Worker of
`bootstrap-store-gateway`, `relay-login` and the link server (`link-server/src/membrane.ts`, from `pkg/` by relative path; its image builds `pkg/` in a stage) import it to check `X-Coasys-Membrane` (they hold no key). `turnCredential` (`wasm.rs`) is the other one: `relay-login` mints the TURN login with it. `smoke.mjs`
runs it over `ad4m-identity-core/vectors/membrane.json`.

## Rules

- The only secret is the current derived master key, `{ index, secret }`. The site seals it in the
  browser; the package takes it as an argument and keeps nothing between calls. The 16 bytes of
  entropy of the 12 recovery words are never kept: `createLog` (event #0 commits to the next
  master key), `currentMaster`, `recoveryKey` and `SiteRecord.withWords` take them, and
  `WordsRotation` holds their seed until `free()`.
- A linked browser's signing key is a non-exportable WebCrypto Ed25519 key. No export takes or
  returns its private bytes: a `*Bytes` export answers what to sign, and the export after it
  takes the signature, checks it and answers the value to send. Only its X25519 key (`EncKey`,
  which opens sealed messages and signs nothing) lives in WASM memory.
- `DeviceLink` never answers the match code: the page asks the person to type the code the
  computer shows. One `approve` per link. An app's code
  opens a link only when the page says `expects: "device"`, after it asked the person about an app. `checkClaim` and `signAdd` take a host's `node` offer
  only, `checkBotClaim` and `signBotAdd` a `bot` offer only, so no path adds a scanned browser without the typed code.
- A `CodeChain` belongs to one device string and stays in memory: its `commit` is in the QR code,
  and each claim reveals the next step, so nobody can search for a match code
  (`ad4m-identity-core/src/link.rs`). Never log or store it.
- `canKeepMaster` is a parameter, false by default. No export copies the master key.
- A signing function refuses (`NotMaster`) a master key that is not the log's current master key
  at its head. `signWebLogin` signs a `client.kind: "web"` login or renew statement whose key is
  `master`'s, and refuses a native one.
- A new master key is sealed before its `rotate` is published, and the log decides if it counts
  (`settleRotation`), never the store's answer.
- Only the page with the master key writes the private record (`SiteRecord.write`); a linked browser
  reads it. A write never goes over a version that the page cannot open.
- `pkg/` is build output (git-ignored). Scripts are `.mjs` so the root `*.js` ignore does not
  hide them.
- Every export is one `holder`, `device_link`, `device` or `KelChain` function of the core. A new format goes into the
  core first (with its vector), then here.
- Releases: `setVersion.js` sets this package's version with the others; the snapshot workflow
  (`publish_snapshot.yml`) builds and publishes it to pkg.pr.new.
