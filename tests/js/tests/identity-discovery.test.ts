/**
 * Discovery by trust, end to end: three executors in a line, each for one person, one real
 * identity-store this suite starts on a temp file, and the centralized agent language seeded as
 * every executor's agent language.
 *
 * A knows B and B knows C, each pair by a real credential exchange (`identity.vrcOffer`,
 * `vrcPropose`, and the holder's `vrcReceive`, which writes the credential to the identity's
 * private record). A and C hold no credential. A asks for the contacts of its contacts in one
 * context (`identity.discoveryAsk`); every discovery call takes the caller's own credentials,
 * which the holder reads from the record (`vrcs`). The sealed messages pass between the
 * executors as the app would carry them (here, this test). B can refuse, C can refuse, and what
 * each executor keeps is read back from its perspectives.
 *
 * Needs `pnpm run prepare-test-local` first (it publishes the centralized agent language).
 */
import { expect } from "chai";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient, LinkQuery } from "@coasys/ad4m";
import { baseUrl, quitExecutor, startExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, Holder, IdentityStore } from "../helpers/identity";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const SEED_PATH = path.join(TEST_DIR, "identityDiscoveryBootstrapSeed.json");

type Sealed = { to: string; sealed: string };
type Vrc = Parameters<Ad4mClient["identity"]["vrcCheck"]>[0];
type Intro = Awaited<ReturnType<Ad4mClient["identity"]["discoveryReceive"]>>["intros"][number];

/** The local test seed with the centralized agent language as the agent language. */
function writeIdentitySeed(): void {
    const seed = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
    const agentLanguage = fs
        .readFileSync(path.join(__dirname, "..", "scripts", "centralized-agent-language-hash"), "utf8")
        .trim();
    if (!agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
    seed.agentLanguage = agentLanguage;
    fs.writeFileSync(SEED_PATH, JSON.stringify(seed));
}

interface Node {
    name: string;
    ports: number[];
    process: ChildProcess;
    client: Ad4mClient;
    holder: Holder;
    did: string;
}

describe("Discovery by trust", function () {
    this.timeout(600_000);

    let store: IdentityStore;
    const nodes: Node[] = [];
    const holders: Holder[] = [];
    let a: Node, b: Node, c: Node;
    const CONTEXT = "neighbours";

    async function startNode(name: string): Promise<Node> {
        const ports = await getFreePorts(3);
        registerPorts(ports);
        const dataPath = path.join(TEST_DIR, "agents", `identity-discovery-${name}`);
        fs.mkdirSync(path.dirname(dataPath), { recursive: true });
        const process = await startExecutor(
            dataPath, SEED_PATH, ports[0], ports[1], ports[2],
            false, undefined, undefined, undefined, undefined, false, undefined, undefined,
            false,          // runHolochain
            true,           // sharedStores
            store.executorEnv(),
            [],
        );
        const client = new Ad4mClient(baseUrl(ports[0]));
        await client.agent.generate("passphrase");
        const holder = new Holder();
        holders.push(holder);
        await holder.send({ cmd: "connect", url: baseUrl(ports[0]), token: "" });
        const created = await holder.send({ cmd: "create" });
        const node = { name, ports, process, client, holder, did: created.did as string };
        nodes.push(node);
        return node;
    }

    /** The credentials in the private record of `node`, read by its holder. */
    async function credentials(node: Node): Promise<Vrc[]> {
        return node.holder.send({ cmd: "vrcs", did: node.did });
    }

    /**
     * One exchange: `x` shows the offer, `y` proposes, `x` receives, `y` receives the accept; each
     * holder writes the credential to its record.
     */
    async function exchange(x: Node, y: Node, context: string): Promise<Vrc> {
        const offer = await x.client.identity.vrcOffer();
        const { sealed } = await y.client.identity.vrcPropose(offer, context);
        const atX = await x.holder.send({ cmd: "vrcReceive", did: x.did, sealed });
        const atY = await y.holder.send({ cmd: "vrcReceive", did: y.did, sealed: atX.reply });
        expect(atY.vrc).to.deep.equal(atX.vrc);
        return atX.vrc;
    }

    /** `node` asks, with the credentials its record holds. */
    async function ask(node: Node, context: string, hops: number) {
        return node.client.identity.discoveryAsk(context, hops, await credentials(node));
    }

    /** What the app does: hands each sealed text to the executor it names, until none is left. */
    async function carry(first: Sealed[]): Promise<{ intros: Intro[]; sent: [string, number][] }> {
        const queue = [...first];
        const intros: Intro[] = [];
        const sent: [string, number][] = [];
        while (queue.length > 0) {
            const message = queue.shift()!;
            const node = nodes.find((n) => n.did === message.to);
            expect(node, `an executor of this test for ${message.to}`).to.not.equal(undefined);
            const got = await node!.client.identity.discoveryReceive(message.sealed, await credentials(node!));
            sent.push([node!.name, got.out.length]);
            intros.push(...got.intros);
            queue.push(...got.out);
        }
        return { intros, sent };
    }

    /** Every link of every perspective of `node`, as JSON text with its perspective's name. */
    async function stored(node: Node): Promise<{ perspective: string; source: string; text: string }[]> {
        const out: { perspective: string; source: string; text: string }[] = [];
        for (const p of await node.client.perspective.all()) {
            const links = await node.client.perspective.queryLinks(p.uuid, new LinkQuery({ includeUnverified: true }));
            for (const l of links) {
                out.push({ perspective: p.name ?? p.uuid, source: l.data.source, text: JSON.stringify(l.data) });
            }
        }
        return out;
    }

    /**
     * What no executor on the path may keep: a record of the ask, and a record of the path.
     * The executor keeps no credential (they are in the private record). Discovery links are the
     * person's own consent settings only, in the local perspective `discovery-consent`; no link of
     * any perspective holds the nonce, and none names both ends of the path.
     */
    async function expectNoPathKept(nonce: string, ends: [Node, Node]) {
        for (const node of nodes) {
            const links = await stored(node);
            for (const l of links) {
                expect(l.text, `${node.name}: ${l.perspective}`).to.not.contain(nonce);
                expect(l.source.startsWith("vrc://"), `${node.name}: the executor keeps no credential`).to.equal(false);
                if (l.text.includes("discovery://")) {
                    expect(l.source, `${node.name}: a discovery link is a consent setting`).to.equal("discovery://consent");
                    expect(l.perspective, `${node.name}: the consent perspective`).to.equal("discovery-consent");
                }
                expect(
                    ends.every((n) => l.text.includes(n.did)),
                    `${node.name}: ${l.perspective} ties both ends of the path`,
                ).to.equal(false);
            }
            expect(
                (await node.client.perspective.all()).map((p) => p.name),
                `${node.name}: no perspective of credentials`,
            ).to.not.include("vrc-relationships");
        }
    }

    before(async () => {
        if (!fs.existsSync(TEST_DIR)) throw Error("run prepare-test-local before the identity suites");
        writeIdentitySeed();
        buildIdentityTools();
        const [storePort] = await getFreePorts(1);
        registerPorts([storePort]);
        store = await IdentityStore.start(path.join(TEST_DIR, "identity-discovery-store"), storePort);
        a = await startNode("a");
        b = await startNode("b");
        c = await startNode("c");
        expect(new Set([a.did, b.did, c.did]).size).to.equal(3);
        await exchange(a, b, CONTEXT);
        await exchange(b, c, CONTEXT);
    });

    after(async () => {
        for (const holder of holders) await holder.stop();
        for (const node of nodes) {
            await quitExecutor(node.process, node.ports[0]);
            deregisterPorts(node.ports);
        }
        await store?.stop();
        if (store) deregisterPorts([store.port]);
    });

    it("keeps no consent by default, and A asks only the contacts it has in the context", async () => {
        for (const node of nodes) expect(await node.client.identity.discoveryConsent()).to.deep.equal([]);
        const none = await ask(a, "no such context", 1);
        expect(none.asks).to.deep.equal([]);
        const asked = await ask(a, CONTEXT, 1);
        expect(asked.asks.map((m) => m.to)).to.deep.equal([b.did]);
        // The ask is for B: C cannot open it.
        const atC = await c.client.identity.discoveryReceive(asked.asks[0].sealed, await credentials(c)).then(() => null, (e) => e);
        expect(String(atC?.message ?? atC)).to.contain("open");
    });

    it("a hop that did not agree to pass asks on passes nothing on (B refuses)", async () => {
        await c.client.identity.discoverySetConsent({ context: CONTEXT, relay: true, introduce: true });
        expect(await b.client.identity.discoveryConsent()).to.deep.equal([]);
        const asked = await ask(a, CONTEXT, 1);
        const result = await carry(asked.asks);
        expect(result.sent).to.deep.equal([["b", 0]]);
        expect(result.intros).to.deep.equal([]);
    });

    it("a far end that did not agree to be introduced answers nothing (C refuses)", async () => {
        await b.client.identity.discoverySetConsent({ context: CONTEXT, relay: true, introduce: false });
        await c.client.identity.discoverySetConsent({ context: CONTEXT, relay: true, introduce: false });
        const asked = await ask(a, CONTEXT, 1);
        const result = await carry(asked.asks);
        // B asked C; C said nothing, as a person with no contacts would.
        expect(result.sent).to.deep.equal([["b", 1], ["c", 0]]);
        expect(result.intros).to.deep.equal([]);
    });

    it("a consent for one context lets nothing pass in another", async () => {
        const other = await ask(a, "family", 1);
        expect(other.asks).to.deep.equal([]);
        await b.client.identity.discoverySetConsent({ context: "family", relay: true, introduce: true });
        expect((await b.client.identity.discoveryConsent()).map((x) => x.context)).to.have.members([CONTEXT, "family"]);
        await b.client.identity.discoverySetConsent({ context: "family", relay: false, introduce: false });
        expect((await b.client.identity.discoveryConsent()).map((x) => x.context)).to.deep.equal([CONTEXT]);
    });

    it("A gets an introduction to C through B; neither B nor C learns more than its own neighbours", async () => {
        await b.client.identity.discoverySetConsent({ context: CONTEXT, relay: true, introduce: false });
        await c.client.identity.discoverySetConsent({ context: CONTEXT, relay: false, introduce: true });
        expect(await c.client.identity.discoveryConsent()).to.deep.equal([
            { context: CONTEXT, relay: false, introduce: true },
        ]);
        const asked = await ask(a, CONTEXT, 1);
        const result = await carry(asked.asks);

        // The ask went A to B to C; the answer went C to B to A.
        expect(result.sent).to.deep.equal([["b", 1], ["c", 1], ["b", 1], ["a", 0]]);
        expect(result.intros).to.have.length(1);
        const intro = result.intros[0];
        expect(intro.offer.did).to.equal(c.did);
        expect(intro.via).to.equal(b.did);
        expect(intro.context).to.equal(CONTEXT);
        expect(intro.nonce).to.equal(asked.nonce);

        // Only the asker keeps the ask.
        expect((await a.client.identity.discoveryAsks()).map((x) => x.nonce)).to.include(asked.nonce);
        expect(await b.client.identity.discoveryAsks()).to.deep.equal([]);
        expect(await c.client.identity.discoveryAsks()).to.deep.equal([]);

        // No executor stored the ask, a route or the path A - B - C.
        await expectNoPathKept(asked.nonce, [a, c]);

        // A takes the introduction: the normal exchange follows, and C's consent was given first.
        const { sealed } = await a.client.identity.vrcPropose(intro.offer, intro.context);
        const atC = await c.holder.send({ cmd: "vrcReceive", did: c.did, sealed });
        const atA = await a.holder.send({ cmd: "vrcReceive", did: a.did, sealed: atC.reply });
        expect(atA.vrc).to.deep.equal(atC.vrc);
        expect([atA.vrc.a, atA.vrc.b].sort()).to.deep.equal([a.did, c.did].sort());
        expect((await credentials(c)).map((v) => v.context)).to.deep.equal([CONTEXT, CONTEXT]);

        // The new credential names A and C and not B, and still nothing keeps the ask.
        await expectNoPathKept(asked.nonce, [a, c]);
        const mineWithC = (await credentials(a)).filter((v) => v.id === atA.vrc.id);
        expect(mineWithC).to.have.length(1);
        expect(JSON.stringify(mineWithC[0])).to.not.contain(b.did);
    });

    it("once A knows C, an ask for the same context gives it no introduction to C again", async () => {
        const asked = await ask(a, CONTEXT, 1);
        expect(asked.asks.map((m) => m.to).sort()).to.deep.equal([b.did, c.did].sort());
        // Both are contacts of A now: the far end of the ask through B is C, a person A knows.
        const result = await carry(asked.asks);
        expect(result.intros).to.deep.equal([]);
    });
});
