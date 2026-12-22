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

## The person's hosts (the private record)

The record is the encrypted list of the person's devices, at `/v1/private/{scid}`. The store cannot
open it. The page with the master key writes it; a linked browser reads it.

Keep with the sealed master key: the page's own WebCrypto key and `enc.secret()` (sealed),
`recoveryKey(entropy)` (public), and `record.marks()` after each call. `get()` is
`GET record.path`, `undefined` for a `404`; `log()` is the whole log.

```ts
// The phone's page. `me`, `sign` and `enc` are as in "Link this browser", for a key of its own.
const record = SiteRecord.withKey(scid, store, marks, enc, "Phone browser", recovery);

const save = async (changes) => {
  for (let i = 0; i < 4; i++) {
    const events = await log();
    const write = record.write(master, events, await get(), changes, now());
    const res = await put(write.path, write.body, { "X-Coasys-Request": write.header });
    if (res.ok) return record.written(write, await log(), await res.json());
    const body = await res.json();
    if (!recordMoved(res.status, body)) throw body;           // else read both again
  }
};
```

`get()` on the phone signs with `signStoreRequest(master, events, store, "GET", record.path, …)`, on
a linked browser with `requestBytes` / `requestHeader`.

| When | Calls, in this order |
|---|---|
| Create | `createLog` → publish → `recovery = recoveryKey(entropy)` and keep it → own key (below) → `save([])` |
| Own key | `link = OwnKeyLink.open(master, events, me, enc.multikey(), now)` → `POST` `link.signedOffer()` to `/v1/offers/{scid}` → `coSig = await sign(link.claimBytes())` → `POST` `link.claim(coSig)` to `/v1/offers/{scid}/{link.offerId}/claim` → publish `link.add(master, events, coSig)` → `record.noteLog(await log())` |
| Join a host | publish `signAdd` → `record.noteLog(await log())` → `keyId = KelChain.fold(events).deviceKeyId(checked.deviceKey)` → `save([{ type: "host", keyId, name, kind, address }])` |
| Link a browser | publish `link.approve` → `noteLog` → `save([{ type: "browser", keyId, name }])` |
| Revoke | publish `signRevoke` → `noteLog` → `save([])` |
| List hosts (computer) | `SiteRecord.withKey(scid, store, marks, enc, "Firefox")` → `record.read(await log(), await get())` → `hosts` |
| Identity without a record | own key if `deviceKeyId(me)` is `undefined` → `read` answers `undefined` → `save([])` → `read` → name each `unlisted` host with `save([{ type: "host", … }])` |
| Restore | `currentMaster` → own key (new) → `SiteRecord.withWords(scid, store, marks, entropy)` → its `save([{ type: "browser", keyId, name }])`, or, for a `404`, `withKey` and `save([])` → go on with `withKey` and its `marks()` |

- On each visit the phone's page calls `read` and, when `stale`, `save([])`. That finishes a step
  that a closed page left between the log and the record.
- `NotAReader`: the newest version is not sealed to this key. A linked browser waits for the
  phone's `save`; the phone needs the 12 words or another device's write. The page never writes over
  a record it cannot open.
- `OlderLog`: read the log again. `rollback`: the store served an older record than before.
- `Distrusted`: a revoke took the last writer's word back. `save` starts over, and
  `write.startedOver` says that the hosts have to be named again.
- `hosts[].url` is https, or http on loopback (`loopback: true`: the host's own computer only).
  Show the name as text, with the url beside it. The texts in `record` itself are not cleaned.

## Exports

See `pkg/identity.d.ts`: `newMaster`, `masterWords`, `masterEntropyFromWords`, `createLog`,
`currentMaster`, `openNodeOffer`, `signStoreRequest` (the `X-Coasys-Request` header value for the store, signed by the
master at the log's head), `checkClaim`, `signAdd`, `signWebLogin`, `BrowserLink`, `signRevoke`, the linked browser's exports above and `openRecord`, `SiteRecord`, `RecordWrite`, `OwnKeyLink`, `recoveryKey`, `recordMoved`, `hostUrl`, `KelChain` / `KelHandle` (replay
and read a log), `ed25519Multikey`. A failure throws `{ code, reason, detail }`. A signing step
throws `NotMaster` unless `master` is the log's current master key at its head.

Build: `pnpm --filter @coasys/identity-wasm build` (Rust, the `wasm32-unknown-unknown` target and
the `wasm-bindgen` CLI at the version `Cargo.lock` pins).
