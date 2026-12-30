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
  openNodeOffer, checkClaim, signAdd, openBotOffer, checkBotClaim, signBotAdd, signStoreRequest,
  signWebLogin, KelChain }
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
// A bot of the person, the same three steps. Its key joins the log with the bot mark, whatever its claim says:
const bot = openBotOffer(master, events, storeUrl, nowSeconds); // { signedOffer, offerString, offerLink }: give the link to the bot
// `botClaimView`: the claim the store lists for this offer; a claim is good for its own offer only.
const { matchCode } = checkBotClaim(bot.signedOffer, botClaimView); // add it only when the bot shows the same code
const addBot = signBotAdd(master, events, bot.signedOffer, botClaimView);
const { statement, sig } = signWebLogin(master, unsignedStatement); // client.kind "web" only
```

## Link this browser

The computer's page (`key` is a WebCrypto Ed25519 pair made with `extractable: false`):

```ts
const sign = async (bytes) =>
  proofValue(new Uint8Array(await crypto.subtle.sign("Ed25519", key.privateKey, bytes)));
const me = ed25519Multikey(new Uint8Array(await crypto.subtle.exportKey("raw", key.publicKey)));
const enc = EncKey.generate(), r = newR(), codes = new CodeChain(); // `codes`: one per device string
const qr = deviceLink(deviceString(me, enc.multikey(), r, codes.commit, now + 300, "Firefox", storeUrl)); // 1; the string says `kind: "sign-in"`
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
const link = DeviceLink.open(master, events, scannedText, storeUrl, store, now, "sign-in"); // 2; a browser's code only
const { signedOffer, inboxPath, inboxBody, inboxHeader } = link.requests();
// POST /v1/offers/{scid} signedOffer; then PUT inboxPath inboxBody, X-Coasys-Request: inboxHeader.
// Poll GET /v1/offers/{scid} (signStoreRequest) until link.offerId is `claimed`:
const { hint } = link.checkClaim(claimView, now);                                           // 4
const add = link.approve(master, events, claimView, typedCode, now);                        // 5
// POST /v1/logs/{scid}/events { events: [add] }.
// After any error: DELETE /v1/offers/{scid}/{link.offerId} (signStoreRequest), and scan again.
const revoke = signRevoke(master, events, [keyId]); // later, to end that browser
```

The same page links an app. Its key acts as the person everywhere, so read the kind first and ask with the words for it:

```ts
const kind = deviceStringKind(scannedText);   // "sign-in": a browser, "device": an app. Nothing is sent
// Ask the person about this kind, and go on only after their yes.
const link = DeviceLink.open(master, events, scannedText, storeUrl, store, now, kind);
```

`open` throws `NotASignIn` or `NotAnApp` for a code of the other kind. `checkClaim` answers `canKeepMaster: true` for an app: it
is what the app says of itself, and no export of this link sends the master key. In the private record the app is
`{ type: "app", keyId, name }`.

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
  throw new Error("The record kept moving. Nothing was saved.");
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
| Restore without a rotation (the lost phone keeps its master key: prefer the next section) | `currentMaster` → own key (new) → `SiteRecord.withWords(scid, store, marks, entropy)` → its `save([{ type: "browser", keyId, name }])`, or, for a `404`, `withKey` and `save([])` → go on with `withKey` and its `marks()` |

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

## Change the master key with the 12 words

One procedure for two pages: a restore after a lost phone, and "change my key" on a phone that is
still there. Only the words make the next master key, so the lost phone cannot do this.

```ts
const entropy = masterEntropyFromWords(typed);
const words = new WordsRotation(entropy);                       // free() in a `finally`, entropy.fill(0) too
const did = (await get(`/v1/keys/${words.firstKey}`))?.did;     // 404: no identity has these words
const scid = did.split(":").pop();

// 1. What stays? Every device starts as locked out.
let events = await log(), old = currentMaster(entropy, events);
const record = SiteRecord.withWords(scid, store, marks, entropy);
const listed = record.read(events, await getRecord(old, events)); // may throw: go on without names
const devices = listDevices(events, listed?.record);
const choice = { keep, revoke };                                // key ids; each device in one of the two

// 2. Rotate. `pending` holds no secret.
let refused, master, pending;
for (let i = 0; ; i++) {
  if (i === 4) throw new Error("busy");
  events = await log();
  const owner = await get(`/v1/keys/${words.nextKey(events)}`);  // null for a 404
  ({ master, pending } = words.build(record.marks(), events, owner, choice, now(), refused));
  await sealNext(master, pending);                              // beside the old key, BEFORE the publish
  if (await finish()) break;
  refused = pending;
}

// Also at the next visit while a `pending` is there: it needs no words.
async function finish() {
  for (let i = 0; i < 4; i++) {
    const events = await log(), end = settleRotation(scid, record.marks(), master, pending, events);
    if (end.state === "done") { await keepNext(); record.noteLog(events); return true; }
    if (end.state === "again") return false;
    await publish(end.events).catch(() => {});                  // one POST; the log says what happened
  }
  throw new Error("no answer");                                 // keep `pending`, try again later
}
```

3. A new phone adds its own key: `OwnKeyLink`, as in "Own key" above. Keep that key before you publish.
4. Seal the record with the words, in the `save` loop above: `record.write(master, …)` with
   `[{ type: "browser", keyId, name }]`. This also attests the recovery key again. Until it lands,
   no device that stays can write the record.
5. `sendMaster(master, await log(), listed.record, store, now())` with `listed` read after step 4:
   `PUT` each `path` with exactly `body` and `X-Coasys-Request: header`. These are the apps (a
   desktop) that proved they kept the old master key. Without it, such an app asks for the words. No
   browser and no revoked device is in the list. A failure here changes nothing else.
6. `words.free()`, `entropy.fill(0)`. Go on with `SiteRecord.withKey` and `record.marks()`.

- Call `log()` with `cache: "no-store"`: the store's last page may be cached for 10 seconds.
- `keepNext()` replaces the old key by the new one and drops `pending`, in one storage transaction.
- `NewDevices`: the log has a device the person was not asked about. The lost phone may have added it.
  Show the list again. The page's own key, when the log has it, goes in `keep`.
- `LogBehind`, `OlderLog`: the log read is old. Read it again.
- `NotTheseWords`: the words are of another identity.
- `again`: another event took the place. Build again and pass that `pending` as `refused`: the
  store has noted a fork for its key, so the next build goes one key further. At a later visit the
  words are gone. Then ask for them. If `current` is true, keep the new key until then, and tell the
  person that the devices in `left` are not locked out yet.
- The store answers a later request with `409 forked`: the identity is frozen. Do step 2 once more.
- The store refuses the publish with `400`: nothing landed. Drop `pending` and show the reason.
  `log-too-large`: publish `[pending.events[0]]` alone. It stops the devices, without a revoke.
- `choice.since` (Unix milliseconds) says from when the locked-out devices are not trusted. It also
  drops a record version that such a device wrote after that time (`startedOver`).
- `listed.writer` is the key id that wrote the record. If it is the old master key or a locked-out
  device, ask the person to check the hosts' addresses before they are used.
- The words do not open the record (`open`, `NotAReader`): the old master key's holder may have
  closed it. `record.startOver(…)`, with the arguments of `write`, begins an empty one. Ask first:
  all names and hosts are lost.

## Save the key log

```ts
const pages = [];                                               // the answers of the store, unchanged
for (let from = 0; ; ) {
  const page = await getJson(`/v1/logs/${scid}?from=${from}`);  // cache: "no-store"
  pages.push(page); from += page.events.length;
  if (from > page.head.seq) break;
}
const text = keyLogFile(scid, pages, record.marks());           // checked; name it `coasys-key-log-<scid>.json`
const info = verifyKeyLogFile(text, scid, [store]);             // info.lines, info.keys, info.master, info.time
```

The file is the store's `LogPage` with the whole log in it and `"keyLogFile": 1`
(`ad4m-identity-core/src/key_log_file.rs`). It holds what the store tells everyone: the signed
events, the times the store took them, and the store's signed head with the store's `did:key`. It
holds no secret, no words, no names and no private record.

`verifyKeyLogFile` throws `{ code: "key-log", reason, detail, log? }` with the reason `Malformed`,
`NotAKeyLogFile`, `Version`, `Log` (an event was changed, moved, taken out or is foreign; `log`
says which rule), `OtherIdentity`, `Truncated`, `Head` or `HeadSignature`. `storeTrusted` is false when
the head is signed by a store that is not in the list; the events hold all the same. An old file
still checks: it shows the log up to `info.time`, and cannot show that the log goes on.

## Exports

See `pkg/identity.d.ts`: `newMaster`, `masterWords`, `masterEntropyFromWords`, `createLog`,
`currentMaster`, `openNodeOffer`, `signStoreRequest` (the `X-Coasys-Request` header value for the store, signed by the
master at the log's head), `checkClaim`, `signAdd`, `openBotOffer`, `checkBotClaim`, `signBotAdd`, `signWebLogin`, `DeviceLink`, `deviceStringKind`, `signRevoke`, `powSolveRange(scid, bits, start, tries)` (the proof of work a new log with no vouching token carries in `AppendRequest.pow`: the base58 nonce of the first of `tries` nonces from `start` that meets `bits`, else `undefined`; call it in rounds, `bits` from `GET /v1/pow`), the linked browser's exports above and `openRecord`, `SiteRecord`, `RecordWrite`, `OwnKeyLink`, `recoveryKey`, `recordMoved`, `hostUrl`, `listDevices`, `WordsRotation`, `settleRotation`, `sendMaster`, `keyLogFile`, `verifyKeyLogFile`, `KelChain` / `KelHandle` (replay
and read a log), `ed25519Multikey`. A failure throws `{ code, reason, detail }`. A signing step
throws `NotMaster` unless `master` is the log's current master key at its head.

Build: `pnpm --filter @coasys/identity-wasm build` (Rust, the `wasm32-unknown-unknown` target and
the `wasm-bindgen` CLI at the version `Cargo.lock` pins).
