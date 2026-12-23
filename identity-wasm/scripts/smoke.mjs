// Loads the built package the way an app does (`init()` with the wasm bytes) and checks that the
// exports answer: run after `pnpm build`. The site's steps: a master, its words, a log, the
// derived master key (kept; the entropy is dropped), a node offer, a web login signed by the
// derived key (a native one refused, another log's key refused).
//
// `node scripts/smoke.mjs` checks `pkg/`, which must not export `signKeyStatement`;
// `node scripts/smoke.mjs --test-forgery` checks `pkg-test/` (`pnpm build:test-forgery`), which must.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const testForgery = process.argv.includes("--test-forgery");
const pkg = join(dirname(fileURLToPath(import.meta.url)), "..", testForgery ? "pkg-test" : "pkg");
const identity = await import(join(pkg, "identity.js"));
await identity.default({ module_or_path: readFileSync(join(pkg, "identity_bg.wasm")) });

const master = identity.newMaster();
assert.equal(master.entropy.length, 16);
assert.ok(master.publicKeyMultibase.startsWith("z6Mk"));
const words = identity.masterWords(master.entropy);
assert.equal(words.length, 12);
assert.deepEqual(Array.from(identity.masterEntropyFromWords(words)), Array.from(master.entropy));
assert.throws(() => identity.masterEntropyFromWords(["abandon"]));

const created = identity.createLog(master.entropy);
const held = created.master;
assert.equal(held.index, 0);
assert.equal(held.secret.length, 32);
assert.equal(created.events.length, 1);
assert.equal(created.did, `did:scid:coasys:1:${created.scid}`);
const chain = identity.KelChain.fold(created.events);
assert.equal(chain.id(), created.scid);

// A restore from the words finds the same derived key; the entropy of another person finds none.
const restored = identity.currentMaster(master.entropy, created.events);
assert.equal(restored.index, held.index);
assert.deepEqual(Array.from(restored.secret), Array.from(held.secret));
assert.throws(() => identity.currentMaster(identity.newMaster().entropy, created.events), (e) => e.reason === "NotMaster");
const stranger = identity.createLog(identity.newMaster().entropy).master;
assert.throws(() => identity.openNodeOffer(stranger, created.events, "https://store.example", 1_800_000_000), (e) => e.reason === "NotMaster");

const opened = identity.openNodeOffer(held, created.events, "https://store.example", 1_800_000_000);
assert.equal(opened.signedOffer.offer.kind, "node");
assert.ok(opened.offerString.length > 0);

const statement = {
  v: 1, purpose: "login", scid: created.did, key: master.publicKeyMultibase,
  executor: "did:key:z6MkExecutor", audience: "https://host.example", challenge: "c-1",
  client: { kind: "web", origin: "https://coasys.id" }, codeChallenge: "x".repeat(43),
  app: { appId: "app", capabilities: [] }, issuedAt: 1_800_000_000,
};
const signed = identity.signWebLogin(held, statement);
assert.ok(signed.sig.length > 0);
assert.throws(() => identity.signWebLogin(held, { ...statement, client: { kind: "native" } }));

// The 12 words of a fixed test vector (all-zero entropy) give master key 0, and `signKeyStatement`
// signs a native statement (which `signWebLogin` refuses) without ever naming a word in an error.
const vector = "abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about".split(" ");
const fromWords = identity.masterFromWords(vector);
assert.equal(fromWords.index, 0);
assert.equal(fromWords.secret.length, 32);
assert.equal(identity.masterFromWords(vector, 1).index, 1);
if (testForgery) {
  const forged = identity.signKeyStatement(vector, { ...statement, key: undefined, client: { kind: "native" } });
  assert.ok(forged.statement.key.startsWith("z6Mk") && forged.sig.length > 0);
  assert.throws(() => identity.signWebLogin(fromWords, forged.statement));
  assert.throws(() => identity.signKeyStatement(vector, { ...statement, key: "z6MkSomeoneElse" }), (e) => e.reason === "NotMaster");
  assert.throws(
    () => identity.signKeyStatement(["gardan", ...vector.slice(1)], statement),
    (e) => e.code === "words" && !JSON.stringify(e).includes("gardan"),
  );
} else {
  // The package the site ships cannot sign a native login with the master key.
  assert.equal(identity.signKeyStatement, undefined);
  assert.equal(typeof identity.masterFromWords, "function");
  assert.ok(!readFileSync(join(pkg, "identity.d.ts"), "utf8").includes("signKeyStatement"));
}
assert.throws(
  () => identity.masterFromWords(["gardan", ...vector.slice(1)]),
  (e) => e.code === "words" && !JSON.stringify(e).includes("gardan") && !JSON.stringify(e).includes("abandon"),
);

// "Link this browser", up to the claim: the phone's page opens a link for the computer's code.
const enc = identity.EncKey.generate();
const deviceKey = identity.ed25519Multikey(new Uint8Array(32).fill(9));
const codes = new identity.CodeChain();
assert.equal(codes.revealFor("offer"), codes.revealFor("offer"));
const deviceText = identity.deviceString(deviceKey, enc.multikey(), identity.newR(), codes.commit, 1_800_000_300, undefined, "https://store.example");
assert.ok(identity.deviceLink(deviceText).includes("#coasys:device:1:"));
const link = identity.BrowserLink.open(held, created.events, identity.deviceLink(deviceText), "https://store.example", "did:key:z6MkStore", 1_800_000_000);
const requests = link.requests();
assert.equal(requests.signedOffer.offer.deviceKey, deviceKey);
assert.equal(requests.signedOffer.offer.kind, "sign-in");
assert.ok(requests.inboxPath.startsWith("/v1/inbox/pre/"));
assert.equal(requests.signedOffer.offer.offerId, link.offerId);
assert.throws(() => identity.checkClaim(requests.signedOffer, {}));
assert.throws(() => identity.statementBytes({ ...statement, client: { kind: "native" } }), (e) => e.reason === "NotWeb");
// The private record: version 1 with the words' recovery key and this page as its first device.
const scid = created.scid, store = `did:key:${deviceKey}`;
const recoveryKey = identity.recoveryKey(master.entropy);
const record = identity.SiteRecord.withKey(scid, store, undefined, enc, "Phone", recoveryKey);
assert.equal(record.read(created.events, undefined), undefined);
const write = record.write(held, created.events, undefined, [], 1_800_000_000);
assert.equal(JSON.parse(write.body).recoveryKey, recoveryKey);
assert.equal(write.path, `/v1/private/${scid}`);
assert.equal(record.marks().head.seq, 0);
assert.equal(identity.hostUrl("http://host.example"), undefined);
const own = identity.OwnKeyLink.open(held, created.events, deviceKey, enc.multikey(), 1_800_000_000);
assert.equal(own.signedOffer().offer.offerId, own.offerId);
assert.ok(own.claimBytes().length > 0);
// The words change the master key; the old one signs nothing at the new head.
const rotation = new identity.WordsRotation(master.entropy);
assert.equal(rotation.firstKey, master.publicKeyMultibase);
const choice = { keep: [], revoke: [] };
assert.throws(() => rotation.build(undefined, created.events, undefined, choice, 1_800_000_000));
const rotated = rotation.build(undefined, created.events, null, choice, 1_800_000_000);
assert.equal(rotated.master.index, 1);
const settle = (events) => identity.settleRotation(scid, undefined, rotated.master, rotated.pending, events);
assert.deepEqual(settle(created.events), { state: "send", events: rotated.pending.events });
const after = [...created.events, ...rotated.pending.events];
assert.deepEqual(settle(after), { state: "done" });
assert.deepEqual(identity.listDevices(after), []);
assert.throws(() => identity.signRevoke(held, after, ["d1"]), (e) => e.reason === "NotMaster");
rotation.free();
assert.throws(() => identity.verifyKeyLogFile("{}", scid, []), (e) => e.reason === "NotAKeyLogFile");
console.log("identity-wasm: ok");
