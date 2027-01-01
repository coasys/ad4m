/**
 * The social harness (`Cast` in helpers/identity.ts): one identity-store, six named holders and six
 * named executors, started together; each holder makes an identity on the executor of its
 * name; the store stops and starts again on its database; its clock goes forward one day.
 *
 * Needs `pnpm run prepare-test-local` first, and an identity-store built with the `test-clock`
 * feature (`Cast.start` builds it).
 */
import { expect } from "chai";
import { Cast } from "../helpers/identity";

const NAMES = ["owner", "guardian-1", "guardian-2", "guardian-3", "guardian-4", "reader"];
const DAY_MS = 24 * 60 * 60 * 1000;

describe("Social harness: one store, six holders, six executors", function () {
    this.timeout(600_000);

    let cast: Cast;
    const dids = new Map<string, string>();
    let startMs = 0;

    before(async () => {
        const began = Date.now();
        cast = await Cast.start(NAMES);
        startMs = Date.now() - began;
        console.log(`[harness] one store, ${NAMES.length} holders and ${NAMES.length} executors started in ${startMs} ms`);
    });

    after(async () => {
        await cast?.stop();
    });

    it("starts a holder and an executor for every name", () => {
        expect([...cast.holders.keys()]).to.deep.equal(NAMES);
        expect([...cast.nodes.keys()]).to.deep.equal(NAMES);
        const ports = [...cast.nodes.values()].flatMap((n) => n.ports);
        expect(new Set(ports).size).to.equal(ports.length);
    });

    it("makes every holder an identity on its own executor", async () => {
        for (const name of NAMES) {
            const created = await cast.holder(name).send({ cmd: "create" });
            expect(created.did).to.match(/^did:scid:coasys:1:Qm/);
            dids.set(name, created.did);
            const status = await cast.node(name).client.identity.status();
            expect(status.did, name).to.equal(created.did);
        }
        expect(new Set(dids.values()).size).to.equal(NAMES.length);
    });

    it("keeps every identity across a stop and start of the store", async () => {
        const urlBefore = cast.store.url;
        await cast.restartStore();
        expect(cast.store.url).to.equal(urlBefore);
        for (const name of NAMES) {
            const scid = dids.get(name)!.split(":").pop();
            const page = await (await fetch(`${cast.store.url}/v1/logs/${scid}`)).json();
            expect(page.events, name).to.have.length(1);
        }
    });

    it("moves the store's clock forward one day", async () => {
        const before = await cast.store.clock();
        const after = await cast.fastForward(DAY_MS);
        expect(after.offsetS).to.equal(before.offsetS + 86_400);
        expect(after.now - before.now).to.be.within(86_400, 86_400 + 5);
        expect((await cast.store.clock()).now).to.be.at.least(after.now);
    });

    it("keeps the moved clock across a restart of the store", async () => {
        const before = await cast.store.clock();
        await cast.restartStore();
        const after = await cast.store.clock();
        expect(after.offsetS).to.equal(before.offsetS);
        expect(after.now).to.be.at.least(before.now);
    });
});
