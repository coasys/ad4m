# @coasys/identity-wasm

The master key holder's side of `did:scid:coasys:1` for the coasys.id site, as WebAssembly, built
from `ad4m-identity-core`: make a master key and its 12 recovery words, create the key log, link a
host's managed agent as a cloud device (open a node offer, check the host's claim, sign the `add`)
and sign a web login. The master key is the 16-byte seed of the words; it is the only secret, and the
site seals it in the browser. No device key is ever in a browser.

```ts
import init, { newMaster, masterWords, masterSeedFromWords, createLog, openNodeOffer,
  checkClaim, signAdd, signStoreRequest, signWebLogin, KelChain } from "@coasys/identity-wasm";

await init(); // loads identity_bg.wasm next to the module

const { seed, publicKeyMultibase } = newMaster();     // seed: Uint8Array (16 bytes)
const words = masterWords(seed);                      // string[] (12)
const { scid, did, events } = createLog(seed);        // event 0, no devices yet
const { signedOffer, offerString } = openNodeOffer(seed, events, storeUrl, nowSeconds);
const checked = checkClaim(signedOffer, claimView);   // { matchCode, deviceKey, encKey, canKeepMaster, hint? }
const add = signAdd(seed, events, signedOffer, claimView);
const { statement, sig } = signWebLogin(seed, unsignedStatement); // client.kind "web" only
```

Exports (see `pkg/identity.d.ts`): `newMaster`, `masterWords`, `masterSeedFromWords`, `createLog`,
`openNodeOffer`, `signStoreRequest` (the `X-Coasys-Request` header value for the store, signed by the
master at the log's head), `checkClaim`, `signAdd`, `signWebLogin`, `KelChain` / `KelHandle` (replay
and read a log), `ed25519Multikey`. A failure throws `{ code, reason, detail }`.

Build: `pnpm --filter @coasys/identity-wasm build` (Rust, the `wasm32-unknown-unknown` target and
the `wasm-bindgen` CLI at the version `Cargo.lock` pins).
