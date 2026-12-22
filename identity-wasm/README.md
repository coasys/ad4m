# @coasys/identity-wasm

The master key holder's side of `did:scid:coasys:1` for the coasys.id site, as WebAssembly, built
from `ad4m-identity-core`: make a master key and its 12 recovery words, create the key log, link a
host's managed agent as a cloud device (open a node offer, check the host's claim, sign the `add`)
and sign a web login. The only secret the site keeps is the *current derived master key*, `{ index,
secret }` (a 32-byte Ed25519 secret), sealed in the browser. It never keeps the 16-byte entropy of
the words: a stolen entropy would give every later master key, so a rotation would not lock a thief
out. The words are shown once at creation, and a rotation or restore asks the person for them again
(`currentMaster`). No device key is ever in a browser.

```ts
import init, { newMaster, masterWords, masterEntropyFromWords, createLog, currentMaster,
  openNodeOffer, checkClaim, signAdd, signStoreRequest, signWebLogin, KelChain }
  from "@coasys/identity-wasm";

await init(); // loads identity_bg.wasm next to the module

const { entropy, publicKeyMultibase } = newMaster();  // entropy: Uint8Array (16 bytes)
const words = masterWords(entropy);                   // string[] (12), shown once
const { scid, did, events, master } = createLog(entropy); // event 0, no devices yet;
                                                      // master: { index, secret (32 bytes) }
// Keep `master`, drop `entropy`. After a restore from the words:
//   const master = currentMaster(masterEntropyFromWords(words), events);
const { signedOffer, offerString } = openNodeOffer(master, events, storeUrl, nowSeconds);
const checked = checkClaim(signedOffer, claimView);   // { matchCode, deviceKey, encKey, canKeepMaster, hint? }
const add = signAdd(master, events, signedOffer, claimView);
const { statement, sig } = signWebLogin(master, unsignedStatement); // client.kind "web" only
```

Exports (see `pkg/identity.d.ts`): `newMaster`, `masterWords`, `masterEntropyFromWords`, `createLog`,
`currentMaster`, `openNodeOffer`, `signStoreRequest` (the `X-Coasys-Request` header value for the store, signed by the
master at the log's head), `checkClaim`, `signAdd`, `signWebLogin`, `KelChain` / `KelHandle` (replay
and read a log), `ed25519Multikey`. A failure throws `{ code, reason, detail }`. A signing step
throws `NotMaster` unless `master` is the log's current master key at its head.

Build: `pnpm --filter @coasys/identity-wasm build` (Rust, the `wasm32-unknown-unknown` target and
the `wasm-bindgen` CLI at the version `Cargo.lock` pins).
