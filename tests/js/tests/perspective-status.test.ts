// `perspective.status` and `perspective.languageLog` in multi-user mode, over the server link
// language and no Holochain.
//
// One executor runs two managed agents, Ann and Ben. Each publishes a neighbourhood of its own:
// each reads its own status and its own link language's log, and the other is refused (404).
// Both then share a third neighbourhood, one perspective with two owners: both see the same
// status with sharedWith 2, and a link Ann writes is in Ben's store at once. A third agent on a
// second executor joins that neighbourhood too; its link reaches the shared store by sync, as
// an inbound diff both see.
//
// Run: pnpm run test-perspective-status (after pnpm run prepare-test-local).

import { ChildProcess } from "node:child_process";
import { readFileSync, rmSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import * as chai from "chai";
import chaiAsPromised from "chai-as-promised";
import { Ad4mClient, Link, LinkQuery, Perspective, type PerspectiveStatus } from "@coasys/ad4m";
import { baseUrl, executorDataPath, gracefulShutdown, pollUntil, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";
import { startLinkServer, type LinkServerHandle } from "../utils/linkServer";
import { serverLinkLang, type LinkLangConfig } from "../utils/linkLangConfig";

chai.use(chaiAsPromised);
const expect = chai.expect;
const __dirname = path.dirname(fileURLToPath(import.meta.url));

const BOOTSTRAP_SEED = path.join(__dirname, "..", "bootstrapSeed.json");
const SERVER_LINK_HASH_PATH = path.join(__dirname, "..", "scripts", "server-link-language-hash");
const ADMIN_CREDENTIAL = "perspective-status-admin";
const PASSWORD = "perspective-status-password";
const NOT_FOUND = /not found/i;

interface Executor {
    name: string;
    ports: number[];
    dataPath: string;
    process: ChildProcess | null;
    clients: Ad4mClient[];
}

describe("perspective.status and perspective.languageLog [multi-user, server-link]", function () {
    this.timeout(300_000);

    const executors: Executor[] = [];
    let server: LinkServerHandle | null = null;
    let config: LinkLangConfig;
    /** The managed agents on the first executor. */
    let ann: Ad4mClient;
    let ben: Ad4mClient;
    /** The agent of the second executor. */
    let cid: Ad4mClient;

    async function start(name: string, multiUser: boolean): Promise<Ad4mClient> {
        const ports = await getFreePorts(3);
        registerPorts(ports);
        const dataPath = path.join(__dirname, "..", "tst-tmp", "agents", `perspective-status-${name}`);
        rmSync(dataPath, { recursive: true, force: true });
        const executor: Executor = { name, ports, dataPath, process: null, clients: [] };
        executors.push(executor);
        executor.process = await startExecutor(
            dataPath, BOOTSTRAP_SEED, ports[0], ports[1], ports[2],
            false, ADMIN_CREDENTIAL, undefined, undefined, undefined, false, undefined, undefined,
            false, // runHolochain
            true, // sharedStores: the second executor finds the language the first published
        );
        const admin = new Ad4mClient(baseUrl(ports[0]), ADMIN_CREDENTIAL);
        executor.clients.push(admin);
        await admin.agent.generate("passphrase");
        if (multiUser) await admin.runtime.setMultiUserEnabled(true);
        return admin;
    }

    async function user(admin: Ad4mClient, port: number, name: string): Promise<Ad4mClient> {
        const email = `${name}@example.com`;
        const created = await admin.agent.createUser(email, PASSWORD);
        expect(created.success, `createUser ${email}: ${created.error}`).to.equal(true);
        await admin.runtime.setUserFreeAccess(created.did, true);
        const token = await admin.agent.loginUser(email, PASSWORD);
        expect(token, `loginUser ${email}`).to.be.a("string").and.not.equal("");
        const client = new Ad4mClient(baseUrl(port), token);
        executors[0].clients.push(client);
        return client;
    }

    /** A new perspective of `client`, published as a neighbourhood with a link language of its own. */
    async function publish(client: Ad4mClient, name: string): Promise<{ uuid: string; url: string; address: string }> {
        const perspective = await client.perspective.add(name);
        const language = await client.languages.applyTemplateAndPublish(config.languageHash, config.buildTemplateParams(name));
        const url = await client.neighbourhood.publishFromPerspective(perspective.uuid, language.address, new Perspective([]));
        return { uuid: perspective.uuid, url, address: language.address };
    }

    /** Polls the status of `uuid` as `client` until `holds` is true; returns that status. */
    async function statusWhen(client: Ad4mClient, uuid: string, holds: (s: PerspectiveStatus) => boolean, label: string): Promise<PerspectiveStatus> {
        let last: PerspectiveStatus | undefined;
        await pollUntil(async () => holds((last = await client.perspective.status(uuid))), {
            timeoutMs: 60_000, intervalMs: 100, label,
        }).catch((err) => {
            throw new Error(`${err.message}; last status: ${JSON.stringify(last)}`);
        });
        return last!;
    }

    before(async () => {
        const languageHash = readFileSync(SERVER_LINK_HASH_PATH, "utf8").trim();
        expect(languageHash, `${SERVER_LINK_HASH_PATH}: run pnpm run prepare-test-local`).to.not.equal("");
        server = await startLinkServer();
        config = serverLinkLang(languageHash, server.url);
        const admin = await start("multi", true);
        ann = await user(admin, executors[0].ports[0], "ann");
        ben = await user(admin, executors[0].ports[0], "ben");
        cid = await start("single", false);
    });

    after(async () => {
        for (const executor of executors) {
            for (const client of executor.clients) client.close();
            await gracefulShutdown(executor.process, `perspective-status ${executor.name}`, 60_000);
            deregisterPorts(executor.ports);
            rmSync(executorDataPath(executor.dataPath), { recursive: true, force: true });
            rmSync(executor.dataPath, { recursive: true, force: true });
        }
        await server?.kill();
    });

    it("each agent sees the status and the language log of its own neighbourhood, and is refused on the other's", async () => {
        const annRoom = await publish(ann, "ann's room");
        const benRoom = await publish(ben, "ben's room");

        for (const [client, room] of [[ann, annRoom], [ben, benRoom]] as const) {
            // The heap and the report are read from the language on each call, so a first
            // status can come before the language answers them.
            const status = await statusWhen(
                client,
                room.uuid,
                (s) => s.state === "SYNCED" && s.language?.loaded === true && !!s.language.heap && !!s.language.report,
                "synced, with the link language loaded and reporting",
            );
            expect(status.uuid).to.equal(room.uuid);
            expect(status.sharedWith).to.equal(1);
            expect(status.language!.address).to.equal(room.address);
            expect(status.language!.calls).to.be.greaterThan(0);
            expect(status.language!.heap!.usedBytes).to.be.greaterThan(0);
            expect(status.language!.report).to.include.keys("cursor", "heldEntries", "socketConnected");
            expect(status.outbound.queuedDiffs).to.equal(0);
            // A query is activity; reading the status is not.
            const queriedAt = Date.now();
            await client.perspective.queryLinks(room.uuid, new LinkQuery({}));
            const afterQuery = await client.perspective.status(room.uuid);
            expect(afterQuery.lastActivityAt).to.be.at.least(queriedAt);
            expect((await client.perspective.status(room.uuid)).lastActivityAt).to.equal(afterQuery.lastActivityAt);

            // The language logs its key ring setup at start, so its log is not empty.
            let log = await client.perspective.languageLog(room.uuid);
            await pollUntil(async () => (log = await client.perspective.languageLog(room.uuid)).lines.length > 0, {
                timeoutMs: 30_000, intervalMs: 100, label: "the link language's first log line",
            });
            expect(log.lines.some((line) => line.text.includes("[server-link-language]"))).to.equal(true);
            expect(log.next).to.equal(log.lines[log.lines.length - 1].seq);
            expect(log.dropped).to.equal(false);
            const page = await client.perspective.languageLog(room.uuid, { after: log.lines[0].seq });
            expect(page.lines.slice(0, log.lines.length - 1)).to.deep.equal(log.lines.slice(1));
            const errors = await client.perspective.languageLog(room.uuid, { minLevel: "error" });
            expect(errors.lines.every((line) => line.level === "error")).to.equal(true);
        }

        await expect(ann.perspective.status(benRoom.uuid)).to.be.rejectedWith(NOT_FOUND);
        await expect(ben.perspective.status(annRoom.uuid)).to.be.rejectedWith(NOT_FOUND);
        await expect(ann.perspective.languageLog(benRoom.uuid)).to.be.rejectedWith(NOT_FOUND);
        await expect(ben.perspective.languageLog(annRoom.uuid)).to.be.rejectedWith(NOT_FOUND);
    });

    it("two agents in one neighbourhood see the same status, and a link from either side shows for both", async () => {
        const shared = await publish(ann, "shared room");
        const joined = await ben.neighbourhood.joinFromUrl(shared.url);
        expect(joined.uuid, "Ben joins the perspective Ann holds").to.equal(shared.uuid);

        const annStatus = await statusWhen(ann, shared.uuid, (s) => s.sharedWith === 2 && s.language?.loaded === true, "two owners");
        const benStatus = await ben.perspective.status(shared.uuid);
        expect(benStatus.sharedWith).to.equal(2);
        expect(benStatus.language!.address).to.equal(annStatus.language!.address);
        expect(benStatus.store).to.deep.equal(annStatus.store);
        // Both read one log.
        const annLog = await ann.perspective.languageLog(shared.uuid);
        const benLog = await ben.perspective.languageLog(shared.uuid, { after: 0 });
        expect(benLog.lines.slice(0, annLog.lines.length).map((l) => l.seq)).to.deep.equal(annLog.lines.map((l) => l.seq));

        // A link Ann writes is in Ben's store at once: they share the perspective.
        const before = benStatus;
        await ann.perspective.addLink(shared.uuid, new Link({ source: "ad4m://ann", predicate: "ad4m://says", target: "literal://string:hello" }));
        const afterAnn = await ben.perspective.status(shared.uuid);
        expect(afterAnn.store.links).to.equal(before.store.links + 1);
        expect(afterAnn.store.sharedLinks).to.equal(before.store.sharedLinks + 1);
        expect(afterAnn.store.linksAdded).to.equal(before.store.linksAdded + 1);
        await statusWhen(ben, shared.uuid, (s) => s.outbound.queuedDiffs === 0 && s.outbound.lastCommitAt !== undefined, "Ann's link committed");

        // A link from an agent on another executor comes in by sync, as an inbound diff.
        const cidJoined = await cid.neighbourhood.joinFromUrl(shared.url);
        await pollUntil(async () => (await cid.perspective.queryLinks(cidJoined.uuid, new LinkQuery({ source: "ad4m://ann" }))).length === 1, {
            timeoutMs: 60_000, intervalMs: 100, label: "Cid holds Ann's link",
        });
        await cid.perspective.addLink(cidJoined.uuid, new Link({ source: "ad4m://cid", predicate: "ad4m://says", target: "literal://string:hi" }));
        const inbound = await statusWhen(ben, shared.uuid, (s) => s.store.links === afterAnn.store.links + 1, "Cid's link in the store");
        expect(inbound.inbound.lastDiffAt).to.be.a("number");
        // The room also sends Ann's own commit back: the store holds her link already, so
        // only Cid's link counts.
        expect(inbound.store.linksAdded).to.equal(afterAnn.store.linksAdded + 1);
        const annInbound = await ann.perspective.status(shared.uuid);
        expect(annInbound.store).to.deep.equal(inbound.store);
        expect(annInbound.inbound.lastDiffAt).to.equal(inbound.inbound.lastDiffAt);
    });
});
