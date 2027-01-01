/**
 * The social demo: a person can follow it, step by step. It starts one identity-store (with the
 * test clock), an owner and four guardians, each with an executor and a holder, then shows what
 * the code of this branch can do:
 *
 *   1. every person makes an identity;
 *   2. the owner links a second device;
 *   3. the owner rotates the master key with the words;
 *   4. the store stops and starts again, and the owner's log is still there;
 *   5. the owner "loses" the device, a new executor restores the identity from the words, and
 *      the log of the recovered identity is printed;
 *   6. the store's clock jumps forward one day (a later step crosses a delay with the same jump).
 *
 * The jump is last on purpose: an executor keeps its own clock, and in a run with the jump before
 * the restore the store answered the new device's offer with `expired`. The restore here ends
 * with the master key rotated and `d1` locked out; the new device's enrolment needs an executor
 * with a custody channel, which this demo does not start, so the demo prints the refusal.
 *
 * Run it in `tests/js` after `pnpm run prepare-test-local` and `pnpm run build-identity-social`:
 *   pnpm run social-demo
 */
import { Cast, ClaimCommand, Holder, startIdentityNode, writeIdentitySeed } from "../helpers/identity";
import { baseUrl, quitExecutor } from "../utils/utils";
import { deregisterPorts } from "../helpers/ports.js";

const OWNER = "owner";
const GUARDIANS = ["guardian-1", "guardian-2", "guardian-3", "guardian-4"];
const DAY_MS = 24 * 60 * 60 * 1000;

let stepNumber = 0;
function say(text: string) {
    console.log(`\n=== Step ${++stepNumber}: ${text}`);
}
function show(label: string, value: unknown) {
    console.log(`    ${label}: ${typeof value === "string" ? value : JSON.stringify(value)}`);
}

async function makeIdentities(cast: Cast, words: Map<string, string>, dids: Map<string, string>) {
    say("everyone makes an identity");
    for (const name of [OWNER, ...GUARDIANS]) {
        const created = await cast.holder(name).send({ cmd: "create", name: `${name}'s computer` });
        dids.set(name, created.did);
        words.set(name, created.words);
        show(name, created.did);
    }
}

async function linkSecondDevice(cast: Cast, did: string) {
    say("the owner links a second device");
    const laptop = await cast.addExecutor("owner-laptop", ["--operator", did]);
    const opened = await cast.holder(OWNER).send({ cmd: "open", did, store: cast.store.url });
    show("link", opened.link);
    const claim = new ClaimCommand(laptop.ports[0], opened.link, "owner laptop");
    const code = await claim.matchCode();
    show("match code shown on the laptop", code);
    const claimed = await cast.holder(OWNER).send({ cmd: "waitClaim" });
    show("match code the owner sees", claimed.matchCode);
    const confirmed = await cast.holder(OWNER).send({ cmd: "confirm" });
    show("the log grew to seq", confirmed.seq);
    await claim.exited;
    const devices = await cast.node(OWNER).client.identity.devices();
    show("devices", devices.map((d) => `${d.keyId}${d.thisDevice ? " (this)" : ""}`));
}

async function rotateByWords(cast: Cast, did: string) {
    say("the owner rotates the master key with the words");
    const rotated = await cast.holder(OWNER).send({ cmd: "rotate", did });
    show("new master index", rotated.index);
    show("tries", rotated.tries);
}

async function restartStore(cast: Cast, did: string) {
    say("the store stops and starts again on its database");
    const scid = did.split(":").pop();
    const length = async () => (await (await fetch(`${cast.store.url}/v1/logs/${scid}`)).json()).events.length;
    const before = await length();
    await cast.restartStore();
    show("the owner's log before and after", `${before} events, ${await length()} events`);
}

async function jumpOneDay(cast: Cast) {
    say("the store's clock jumps forward one day");
    const before = await cast.store.clock();
    const after = await cast.fastForward(DAY_MS);
    show("clock before", new Date(before.now * 1000).toISOString());
    show("clock after", new Date(after.now * 1000).toISOString());
}

async function restoreFromWords(cast: Cast, did: string, words: string) {
    say("the owner loses every device; a new executor restores the identity from the words");
    const { seedPath } = writeIdentitySeed();
    const fresh = await startIdentityNode("owner-new", seedPath, cast.store.executorEnv(), { testDir: cast.dir });
    const restorer = new Holder();
    try {
        await restorer.send({ cmd: "connect", url: baseUrl(fresh.ports[0]), token: "" });
        const restored = await restorer.send({
            cmd: "restore", words, name: "New laptop", kind: "desktop-app", lockOut: ["d1"],
        });
        show("same identity", restored.did === did);
        show("master key index after the restore", restored.index);
        show("the new device's enrolment", restored.enrolled ?? { keyId: restored.keyId });
        show("locked out", restored.revoked);
        const log = await fresh.client.identity.log(did);
        console.log("    the log of the recovered identity:");
        for (const event of log.events) console.log(`      ${JSON.stringify(event)}`);
    } finally {
        await restorer.stop();
        if (fresh.process) await quitExecutor(fresh.process, fresh.ports[0]);
        deregisterPorts(fresh.ports);
    }
}

async function main() {
    const words = new Map<string, string>();
    const dids = new Map<string, string>();
    say("start one store, five holders and five executors");
    const began = Date.now();
    const cast = await Cast.start([OWNER, ...GUARDIANS]);
    show("started in ms", String(Date.now() - began));
    try {
        await makeIdentities(cast, words, dids);
        await linkSecondDevice(cast, dids.get(OWNER)!);
        await rotateByWords(cast, dids.get(OWNER)!);
        await restartStore(cast, dids.get(OWNER)!);
        await restoreFromWords(cast, dids.get(OWNER)!, words.get(OWNER)!);
        await jumpOneDay(cast);
        console.log("\nDone.");
    } finally {
        await cast.stop();
    }
}

main().then(
    () => process.exit(0),
    (e) => {
        console.error(e);
        process.exit(1);
    },
);
