# @coasys/identity-wasm

The master key holder's side of `did:scid:coasys:1` for the coasys.id site, as WebAssembly, built
from `ad4m-identity-core`: make a master key and its 12 recovery words, create the key log, link a
host's managed agent as a cloud device (open a node offer, check the host's claim, sign the `add`)
and sign a web login. The only secret the site keeps is the *current derived master key*, `{ index,
secret }` (a 32-byte Ed25519 secret), sealed in the browser. It never keeps the 16-byte entropy of
the words: a stolen entropy would give every later master key, so a rotation would not lock a thief
out. The words are shown once at creation, and a rotation or restore asks the person for them again
(`currentMaster`). A page without the master key can have a device key of its own ("Link this
browser", below).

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

## Link this browser

The computer's page (`key` is a WebCrypto Ed25519 pair made with `extractable: false`):

```ts
const sign = async (bytes) =>
  proofValue(new Uint8Array(await crypto.subtle.sign("Ed25519", key.privateKey, bytes)));
const me = ed25519Multikey(new Uint8Array(await crypto.subtle.exportKey("raw", key.publicKey)));
const enc = EncKey.generate(), r = newR(), codes = new CodeChain(); // `codes`: one per device string
const qr = deviceLink(deviceString(me, enc.multikey(), r, codes.commit, now + 300, "Firefox", storeUrl)); // 1; the string says it is a browser's
// 3. Poll GET /v1/inbox/pre/{address} with the header X-Coasys-Inbox:
const address = preInboxAddress(me, r);
const auth = { address, sign: me, store, method: "GET", path, nonce: newR(), expires: now + 60 };
const header = preInboxHeader(auth, await sign(preInboxBytes(auth)));
const payload = openMessage(enc, address, r, messages[0].sealed);
const chain = KelChain.fold(eventsOf(ticketScid(payload)));      // GET /v1/logs/{scid}
const { ticket } = checkMessage(payload, me, chain, now);        // name this identity on screen
const coSig = await sign(claimBytes(ticket, me, enc.multikey(), false));
// POST /v1/offers/{scid}/{offerId}/claim, then show the code:
const reveal = codes.revealFor(ticket.offerId);                  // undefined: show a new QR code
const body = claim(ticket, me, enc.multikey(), false, "Firefox", coSig, reveal);
const code = matchCode(ticket.scid, ticket.offerId, me, r, reveal);
// 6. Linked once the log lists the key: chain.deviceKeyId(me). A web login:
const proof = signedStatement(statement, await sign(statementBytes(statement)));
```

The phone's page (`master` is the current derived master key, `store` the store's `did:key`):

```ts
const link = BrowserLink.open(master, events, scannedText, storeUrl, store, now);           // 2
const { signedOffer, inboxPath, inboxBody, inboxHeader } = link.requests();
// POST /v1/offers/{scid} signedOffer; then PUT inboxPath inboxBody, X-Coasys-Request: inboxHeader.
// Poll GET /v1/offers/{scid} (signStoreRequest) until link.offerId is `claimed`:
const { hint } = link.checkClaim(claimView, now);                                           // 4
const add = link.approve(master, events, claimView, typedCode, now);                        // 5
// POST /v1/logs/{scid}/events { events: [add] }.
// After any error: DELETE /v1/offers/{scid}/{link.offerId} (signStoreRequest), and scan again.
const revoke = signRevoke(master, events, [keyId]); // later, to end that browser
```

## Exports

See `pkg/identity.d.ts`: `newMaster`, `masterWords`, `masterEntropyFromWords`, `createLog`,
`currentMaster`, `openNodeOffer`, `signStoreRequest` (the `X-Coasys-Request` header value for the store, signed by the
master at the log's head), `checkClaim`, `signAdd`, `signWebLogin`, `BrowserLink`, `signRevoke`, the linked browser's exports above and `openRecord`, `KelChain` / `KelHandle` (replay
and read a log), `ed25519Multikey`. A failure throws `{ code, reason, detail }`. A signing step
throws `NotMaster` unless `master` is the log's current master key at its head.

Build: `pnpm --filter @coasys/identity-wasm build` (Rust, the `wasm32-unknown-unknown` target and
the `wasm-bindgen` CLI at the version `Cargo.lock` pins).
