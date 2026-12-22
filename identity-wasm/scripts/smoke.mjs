// Loads the built package the way an app does (`init()` with the wasm bytes) and checks that the
// exports answer: run after `pnpm build`. The site's steps: a master, its words, a log, the
// derived master key (kept; the entropy is dropped), a node offer, a web login signed by the
// derived key (a native one refused, another log's key refused).
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const pkg = join(dirname(fileURLToPath(import.meta.url)), "..", "pkg");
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
console.log("identity-wasm: ok");
