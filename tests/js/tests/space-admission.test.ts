/**
 * Space admission by a revealed vouch list, end to end: five executors, each for one person,
 * one real identity-store this suite starts on a temp file, the server link language on a real
 * link-server, and the centralized agent language as every executor's agent language.
 *
 * A creates a neighbourhood. B and C join and are admitted under the open rule. A then asks for
 * three vouches in the context of the space. A, B and C each make a relationship credential (VRC)
 * with D; D joins, shows the three to a member and is admitted: members keep D's links. E holds
 * two credentials only: the member refuses it, and no member keeps E's links, though E, who
 * holds the neighbourhood's URL, still reads what the members write. No `vrc://` link reaches any
 * neighbourhood: the credentials travel in a sealed signal.
 *
 * Needs `pnpm run prepare-test-local` first (it publishes the centralized agent language and
 * the server link language).
 */
import { expect } from "chai";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient, LinkQuery, PerspectiveState, Perspective } from "@coasys/ad4m";
import type { AdmissionRule } from "@coasys/ad4m";
import { baseUrl, pollUntil, quitExecutor, startExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, Holder, IdentityStore } from "../helpers/identity";
import { LinkServerHandle, startLinkServer } from "../utils/linkServer";
import { publishLinkLanguage, serverLinkLang } from "../utils/linkLangConfig";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const SEED_PATH = path.join(TEST_DIR, "spaceAdmissionBootstrapSeed.json");
const POLL = { timeoutMs: 90_000, intervalMs: 100 };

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

interface Person {
    name: string;
    ports: number[];
    process: ChildProcess;
    client: Ad4mClient;
    /** Writes the credentials to, and reads them from, the person's private record. */
    holder: Holder;
    did: string;
    /** The uuid of the person's copy of the neighbourhood. */
    uuid: string;
}

describe("Space admission by vouches", function () {
    this.timeout(900_000);

    let store: IdentityStore;
    let linkServer: LinkServerHandle | null = null;
    const people: Person[] = [];
    const holders: Holder[] = [];
    let a: Person, b: Person, c: Person, d: Person, e: Person;
    let url = "";
    let vouchContext = "";
    const vouches = (): AdmissionRule => ({ kind: "vouches", minCount: 3, context: vouchContext, membersOnly: true });

    async function startPerson(name: string): Promise<Person> {
        const ports = await getFreePorts(3);
        registerPorts(ports);
        const dataPath = path.join(TEST_DIR, "agents", `space-admission-${name}`);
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
        const person = { name, ports, process, client, holder, did: created.did as string, uuid: "" };
        people.push(person);
        return person;
    }

    /** `offerer` shows the offer, `proposer` proposes, both write the credential to their record. */
    async function vouch(offerer: Person, proposer: Person, context: string): Promise<Vrc> {
        const offer = await offerer.client.identity.vrcOffer();
        const { sealed } = await proposer.client.identity.vrcPropose(offer, context);
        const atOfferer = await offerer.holder.send({ cmd: "vrcReceive", did: offerer.did, sealed });
        const atProposer = await proposer.holder.send({ cmd: "vrcReceive", did: proposer.did, sealed: atOfferer.reply });
        expect(atProposer.vrc).to.deep.equal(atOfferer.vrc);
        return atOfferer.vrc;
    }

    async function join(person: Person): Promise<void> {
        const handle = await person.client.neighbourhood.joinFromUrl(url);
        person.uuid = handle.uuid;
        await pollUntil(async () => {
            const state = (await person.client.perspective.byUUID(handle.uuid))?.state;
            return state === PerspectiveState.LinkLanguageInstalledButNotSynced || state === PerspectiveState.Synced;
        }, { ...POLL, label: `link language attached for ${person.name}` });
    }

    /** The credentials in the person's private record, as the holder reads them. */
    async function credentials(person: Person): Promise<Vrc[]> {
        return person.holder.send({ cmd: "vrcs", did: person.did });
    }

    /** The newcomer asks, with the credentials of its record, as soon as a member's link, the rule, has reached it. */
    async function ask(person: Person) {
        await pollUntil(
            async () => (await person.client.neighbourhood.admissionRule(person.uuid)) !== null,
            { ...POLL, label: `the rule reached ${person.name}` },
        );
        return person.client.neighbourhood.requestAdmission(person.uuid, await credentials(person));
    }

    async function links(person: Person, source: string) {
        return person.client.perspective.queryLinks(person.uuid, new LinkQuery({ source, includeUnverified: true }));
    }

    async function waitForLink(person: Person, source: string, label: string) {
        await pollUntil(async () => (await links(person, source)).length > 0, { ...POLL, label });
    }

    before(async () => {
        if (!fs.existsSync(TEST_DIR)) throw Error("run prepare-test-local before the identity suites");
        writeIdentitySeed();
        buildIdentityTools();
        const [storePort] = await getFreePorts(1);
        registerPorts([storePort]);
        store = await IdentityStore.start(path.join(TEST_DIR, "space-admission-store"), storePort);
        a = await startPerson("a");
        b = await startPerson("b");
        c = await startPerson("c");
        d = await startPerson("d");
        e = await startPerson("e");
        expect(new Set(people.map((p) => p.did)).size).to.equal(5);
        for (const p of people) expect(p.did).to.match(/^did:scid:coasys:1:Qm/);
    });

    after(async () => {
        for (const holder of holders) await holder.stop();
        for (const person of people) {
            await quitExecutor(person.process, person.ports[0]);
            deregisterPorts(person.ports);
        }
        await store?.stop();
        if (store) deregisterPorts([store.port]);
        await linkServer?.kill();
    });

    it("A publishes a neighbourhood and sets the open rule; B and C join and are admitted", async () => {
        linkServer = await startLinkServer();
        const linkLanguage = serverLinkLang(serverLinkLanguageHash(), linkServer.url);
        const mine = await a.client.perspective.add("space-admission");
        a.uuid = mine.uuid;
        const language = await publishLinkLanguage(a.client, linkLanguage, "Admission neighbourhood");
        url = await a.client.neighbourhood.publishFromPerspective(a.uuid, language.address, new Perspective());
        vouchContext = `space:${a.uuid}:member`;
        await pollUntil(async () => {
            const state = (await a.client.perspective.byUUID(a.uuid))?.state;
            return state === PerspectiveState.LinkLanguageInstalledButNotSynced || state === PerspectiveState.Synced;
        }, { ...POLL, label: "link language attached for A" });

        expect(await a.client.neighbourhood.setAdmissionRule(a.uuid, { kind: "open" })).to.equal(true);
        for (const person of [b, c]) {
            await join(person);
            const outcome = await ask(person);
            expect(outcome, person.name).to.deep.equal({ admitted: true, reason: "open" });
        }
        // A holds the admission links the members will use as their list.
        await pollUntil(async () => (await links(a, "admission://members")).length === 2, {
            ...POLL, label: "A holds two admission links",
        });
    });

    it("only the creator sets the rule", async () => {
        const refused = await b.client.neighbourhood.setAdmissionRule(b.uuid, vouches()).then(() => null, (err) => err);
        expect(String(refused?.message ?? refused)).to.contain("only the creator");
    });

    it("A asks for three vouches; B and C read the rule", async () => {
        expect(await a.client.neighbourhood.setAdmissionRule(a.uuid, vouches())).to.equal(true);
        for (const person of [a, b, c]) {
            await pollUntil(async () => {
                const rule = await person.client.neighbourhood.admissionRule(person.uuid);
                return rule?.kind === "vouches";
            }, { ...POLL, label: `the vouches rule reached ${person.name}` });
            expect(await person.client.neighbourhood.admissionRule(person.uuid)).to.deep.equal(vouches());
        }
        // B and C hold the admission links of each other: a member's executor needs them to keep
        // the other's links under the new rule.
        for (const person of [b, c]) {
            await pollUntil(async () => (await links(person, "admission://members")).length === 2, {
                ...POLL, label: `${person.name} holds the two admission links`,
            });
        }
    });

    it("three members vouch for D; D shows them, is admitted, and the members keep D's links", async () => {
        for (const voucher of [a, b, c]) {
            const made = await vouch(voucher, d, vouchContext);
            expect(made.context).to.equal(vouchContext);
        }
        await join(d);
        const outcome = await ask(d);
        expect(outcome).to.deep.equal({ admitted: true, reason: "vouched" });

        // The admission link reaches the other members, who then keep D's links.
        for (const person of [a, b, c]) {
            await pollUntil(async () => {
                const admitted = await links(person, "admission://members");
                return admitted.some((l) => l.data.target === d.did);
            }, { ...POLL, label: `${person.name} holds D's admission link` });
        }
        await d.client.perspective.addLink(d.uuid, {
            source: "admission-test://d", predicate: "admission-test://says", target: "admission-test://hello-from-d",
        });
        for (const person of [a, b, c]) await waitForLink(person, "admission-test://d", `${person.name} has D's link`);
    });

    it("E has two vouches of three: the member refuses, and no member keeps E's links", async () => {
        await vouch(a, e, vouchContext);
        await vouch(b, e, vouchContext);
        // A credential of another context does not help.
        await vouch(c, e, "someone-elses-space");
        await join(e);
        const outcome = await ask(e);
        expect(outcome.admitted).to.equal(false);
        expect(outcome.reason).to.contain("2 of 3 vouches counted");

        await e.client.perspective.addLink(e.uuid, {
            source: "admission-test://e", predicate: "admission-test://says", target: "admission-test://hello-from-e",
        });
        // A sentinel written after E's link: when every member holds it, each has judged what
        // the room held before it.
        await a.client.perspective.addLink(a.uuid, {
            source: "admission-test://sentinel", predicate: "admission-test://says", target: "admission-test://after-e",
        });
        for (const person of [a, b, c, d]) await waitForLink(person, "admission-test://sentinel", `${person.name} has the sentinel`);
        for (const person of [a, b, c, d]) {
            expect(await links(person, "admission-test://e"), `${person.name} holds E's link`).to.deep.equal([]);
            const admitted = await links(person, "admission://members");
            expect(admitted.some((l) => l.data.target === e.did), `${person.name} admitted E`).to.equal(false);
        }
        // E holds the neighbourhood's URL and still reads what the members write.
        await waitForLink(e, "admission-test://sentinel", "E reads the members' links");
    });

    it("no vrc:// link reaches any neighbourhood, and the credentials stay in the identity's private record", async () => {
        for (const person of [a, b, c, d, e]) {
            const all = await person.client.perspective.queryLinks(person.uuid, new LinkQuery({ includeUnverified: true }));
            expect(all.length, `${person.name}'s neighbourhood has links`).to.be.greaterThan(0);
            const leaked = all.filter((l) => JSON.stringify(l.data).includes("vrc://") || JSON.stringify(l.data).includes("sigA"));
            expect(leaked, `${person.name}'s neighbourhood links`).to.deep.equal([]);
        }
        const held = await credentials(d);
        expect(held.filter((v) => v.context === vouchContext)).to.have.length(3);
    });
});
