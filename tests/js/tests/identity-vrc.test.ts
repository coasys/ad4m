/**
 * Relationship credentials (VRC) end to end: three executors, each for one person, one real
 * identity-store this suite starts on a temp file, and the centralized agent language seeded as
 * every executor's agent language.
 *
 * Person A and person B make a credential by the exchange of `identity.vrcOffer`,
 * `identity.vrcPropose` and the holders' `vrcReceive` (which runs `identity.vrcReceive` and
 * writes the credential to the identity's private record; the sealed texts pass between them as
 * a QR code or NFC would carry them). Person C holds none of it and checks it against both key
 * logs. A neighbourhood of A and B shows that no credential reaches a perspective or a link
 * store. B then loses its device key from a time before a second credential, and C refuses
 * that one only.
 *
 * Needs `pnpm run prepare-test-local` first (it publishes the centralized agent language and
 * the server link language).
 */
import { expect } from "chai";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient, LinkQuery, Perspective, PerspectiveState } from "@coasys/ad4m";
import { baseUrl, pollUntil, quitExecutor, startExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, Holder, IdentityStore } from "../helpers/identity";
import { LinkServerHandle, startLinkServer } from "../utils/linkServer";
import { publishLinkLanguage, serverLinkLang } from "../utils/linkLangConfig";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const SEED_PATH = path.join(TEST_DIR, "identityVrcBootstrapSeed.json");

type Vrc = Parameters<Ad4mClient["identity"]["vrcCheck"]>[0];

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

function serverLinkLanguageHash(): string {
    const file = path.join(__dirname, "..", "scripts", "server-link-language-hash");
    const hash = fs.existsSync(file) ? fs.readFileSync(file, "utf8").trim() : "";
    if (!hash) throw new Error("run prepare-test-local first: no server link language");
    return hash;
}

interface Node {
    name: string;
    ports: number[];
    process: ChildProcess;
    client: Ad4mClient;
}

describe("Relationship credentials (VRC)", function () {
    this.timeout(600_000);

    let store: IdentityStore;
    let linkServer: LinkServerHandle | null = null;
    const nodes: Node[] = [];
    const holders: Holder[] = [];
    let a: Node, b: Node, c: Node;
    let holderA: Holder;
    let holderB: Holder;
    let didA = "";
    let didB = "";
    let first: Vrc;

    async function startNode(name: string): Promise<Node> {
        const ports = await getFreePorts(3);
        registerPorts(ports);
        const dataPath = path.join(TEST_DIR, "agents", `identity-vrc-${name}`);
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
        const node = { name, ports, process, client };
        nodes.push(node);
        return node;
    }

    /** The identity of `node`: made by a holder of its own, whose vault keeps the master key. */
    async function createIdentity(node: Node): Promise<{ holder: Holder; did: string }> {
        const holder = new Holder();
        holders.push(holder);
        await holder.send({ cmd: "connect", url: baseUrl(node.ports[0]), token: "" });
        const created = await holder.send({ cmd: "create" });
        return { holder, did: created.did };
    }

    /** One exchange: A shows the offer, B proposes, A receives, B receives the accept. */
    async function exchange(context: string): Promise<Vrc> {
        const offer = await a.client.identity.vrcOffer();
        const { sealed } = await b.client.identity.vrcPropose(offer, context);
        const atA = await holderA.send({ cmd: "vrcReceive", did: didA, sealed });
        expect(atA.reply, "the accept for the proposer").to.be.a("string");
        const atB = await holderB.send({ cmd: "vrcReceive", did: didB, sealed: atA.reply });
        expect(atB.reply ?? null).to.equal(null);
        expect(atB.vrc).to.deep.equal(atA.vrc);
        return atA.vrc;
    }

    before(async () => {
        if (!fs.existsSync(TEST_DIR)) throw Error("run prepare-test-local before the identity suites");
        writeIdentitySeed();
        buildIdentityTools();
        const [storePort] = await getFreePorts(1);
        registerPorts([storePort]);
        store = await IdentityStore.start(path.join(TEST_DIR, "identity-vrc-store"), storePort);
        a = await startNode("a");
        b = await startNode("b");
        c = await startNode("c");
        const madeA = await createIdentity(a);
        didA = madeA.did;
        holderA = madeA.holder;
        const made = await createIdentity(b);
        didB = made.did;
        holderB = made.holder;
        expect(didA).to.match(/^did:scid:coasys:1:Qm/);
        expect(didB).to.match(/^did:scid:coasys:1:Qm/);
        expect(didA).to.not.equal(didB);
    });

    after(async () => {
        for (const holder of holders) await holder.stop();
        for (const node of nodes) {
            await quitExecutor(node.process, node.ports[0]);
            deregisterPorts(node.ports);
        }
        await store?.stop();
        if (store) deregisterPorts([store.port]);
        await linkServer?.kill();
    });

    /** The credentials in the private record of `did`, read by its holder. */
    async function stored(holder: Holder, did: string): Promise<Vrc[]> {
        return holder.send({ cmd: "vrcs", did });
    }

    it("A and B make one credential, and both keep it in their private record", async () => {
        first = await exchange("neighbours");
        const [lower, higher] = [didA, didB].sort();
        expect(first.a).to.equal(lower);
        expect(first.b).to.equal(higher);
        expect(first.context).to.equal("neighbours");
        expect(await stored(holderA, didA)).to.deep.equal([first]);
        expect(await stored(holderB, didB)).to.deep.equal([first]);
    });

    it("C, who took no part, accepts the credential against both key logs", async () => {
        const verdict = await c.client.identity.vrcCheck(first);
        expect(verdict.valid, JSON.stringify(verdict)).to.be.true;
    });

    it("C refuses a credential whose terms changed", async () => {
        const forged = { ...first, context: "family" };
        const verdict = await c.client.identity.vrcCheck(forged);
        expect(verdict.valid).to.be.false;
        expect(verdict.code).to.be.a("string");
    });

    it("a proposal opens once", async () => {
        const offer = await a.client.identity.vrcOffer();
        const { sealed } = await b.client.identity.vrcPropose(offer, "once");
        await holderA.send({ cmd: "vrcReceive", did: didA, sealed });
        const again = await holderA.send({ cmd: "vrcReceive", did: didA, sealed }).then(() => null, (e) => e);
        expect(String(again?.message ?? again)).to.contain("vrc-no-offer");
        expect((await stored(holderA, didA)).map((v) => v.context)).to.have.members(["neighbours", "once"]);
    });

    it("keeps no credential in any perspective: no perspective and no neighbourhood link store holds a vrc:// link", async () => {
        linkServer = await startLinkServer();
        const linkLanguage = serverLinkLang(serverLinkLanguageHash(), linkServer.url);
        const onA = await a.client.perspective.add("vrc-shared");
        const language = await publishLinkLanguage(a.client, linkLanguage, "VRC neighbourhood");
        const url = await a.client.neighbourhood.publishFromPerspective(onA.uuid, language.address, new Perspective());
        const onB = await b.client.neighbourhood.joinFromUrl(url);
        for (const [client, uuid] of [[a.client, onA.uuid], [b.client, onB.uuid]] as const) {
            await pollUntil(async () => {
                const state = (await client.perspective.byUUID(uuid))?.state;
                return state === PerspectiveState.LinkLanguageInstalledButNotSynced || state === PerspectiveState.Synced;
            }, { timeoutMs: 60_000, intervalMs: 500, label: `link language attached for ${uuid}` });
        }
        // A credential made while both are in the neighbourhood, and a control link that does
        // travel: when B has the control link, B has had the time to get any other.
        await exchange("shared neighbourhood");
        await a.client.perspective.addLink(onA.uuid, {
            source: "vrc-test://control", predicate: "vrc-test://seen", target: "vrc-test://yes",
        });
        await pollUntil(async () => {
            const links = await b.client.perspective.queryLinks(onB.uuid, new LinkQuery({ source: "vrc-test://control" }));
            return links.length === 1;
        }, { timeoutMs: 90_000, intervalMs: 500, label: "B has the control link" });

        for (const [who, client, uuid] of [["A", a.client, onA.uuid], ["B", b.client, onB.uuid]] as const) {
            const all = await client.perspective.queryLinks(uuid, new LinkQuery({ includeUnverified: true }));
            expect(all.length, `${who}'s neighbourhood has links`).to.be.greaterThan(0);
            const leaked = all.filter((l) => JSON.stringify(l.data).includes("vrc://"));
            expect(leaked, `${who}'s neighbourhood links`).to.deep.equal([]);
            // No perspective of this executor holds a credential link.
            for (const perspective of await client.perspective.all()) {
                const links = await client.perspective.queryLinks(perspective.uuid, new LinkQuery({ includeUnverified: true }));
                const held = links.filter((l) => JSON.stringify(l.data).includes("vrc://"));
                expect(held, `${who}'s perspective ${perspective.name}`).to.deep.equal([]);
            }
        }
        // The record still holds the credentials made before and during the neighbourhood.
        expect((await stored(holderA, didA)).map((v) => v.context)).to.include.members(["neighbours", "shared neighbourhood"]);
    });

    it("C refuses a credential that B's key signed after the key's revoke time, and keeps the one signed before", async () => {
        // The second credential must be later than the first by more than the back-dating below.
        await pollUntil(() => Date.now() > first.issuedMs + 3_000, { timeoutMs: 10_000, intervalMs: 100, label: "time passes" });
        const second = await exchange("after the loss");
        expect(second.issuedMs).to.be.greaterThan(first.issuedMs + 1_000);
        expect((await c.client.identity.vrcCheck(second)).valid).to.be.true;

        // B's holder revokes B's device key from a time before the second credential (the key
        // is known lost since then).
        await holderB.send({ cmd: "revoke", did: didB, keyIds: ["d1"], since: second.issuedMs - 1_000 });

        const bEnd = second.a === didB ? "a" : "b";
        const refused = await c.client.identity.vrcCheck(second);
        expect(refused.valid, JSON.stringify(refused)).to.be.false;
        expect(refused.code).to.equal("key-revoked-since");
        expect(refused.end).to.equal(bEnd);
        // The first credential is older than the revoke time: it stands.
        const kept = await c.client.identity.vrcCheck(first);
        expect(kept.valid, JSON.stringify(kept)).to.be.true;
    });
});
