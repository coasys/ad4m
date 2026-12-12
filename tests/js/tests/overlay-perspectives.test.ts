import path from "node:path";
import { readFileSync, rmSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { ChildProcess } from "node:child_process";
import * as chai from "chai";
import chaiAsPromised from "chai-as-promised";
import { Ad4mClient, Link, LinkQuery, Perspective, SHACLShape } from "@coasys/ad4m";
import { baseUrl, executorDataPath, gracefulShutdown, pollUntil, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";

chai.use(chaiAsPromised);
const expect = chai.expect;
const __dirname = path.dirname(fileURLToPath(import.meta.url));
const ADMIN = "overlay-perspectives-admin";
const PASSWORD = "overlay-perspectives-password";
const SEED = path.join(__dirname, "..", "bootstrapSeed.json");
const DIFF_SYNC = readFileSync(path.join(__dirname, "..", "scripts", "perspective-diff-sync-hash"), "utf8").trim();
const JOIN = `SELECT ?title WHERE {
    ?message <rdf://type> <overlay-test://Message> .
    ?message <overlay-test://title> ?title .
}`;

function text(rows: unknown): string {
    return JSON.stringify(rows);
}

describe("per-owner overlay perspectives [multi-user]", function () {
    this.timeout(300_000);
    const ports: number[] = [];
    let dataPath: string;
    let executor: ChildProcess | null = null;
    let admin: Ad4mClient;
    let alice: Ad4mClient;
    let bob: Ad4mClient;

    async function makeUser(name: string): Promise<Ad4mClient> {
        const email = `${name}@example.com`;
        const created = await admin.agent.createUser(email, PASSWORD);
        expect(created.success, created.error).to.equal(true);
        await admin.runtime.setUserFreeAccess(email, true);
        const token = await admin.agent.loginUser(email, PASSWORD);
        return new Ad4mClient(baseUrl(ports[0]), token);
    }

    before(async () => {
        Object.assign(ports, await getFreePorts(3));
        registerPorts(ports);
        dataPath = path.join(__dirname, "..", "tst-tmp", "agents", "overlay-perspectives");
        rmSync(dataPath, { recursive: true, force: true });
        executor = await startExecutor(
            dataPath, SEED, ports[0], ports[1], ports[2], false, ADMIN,
            undefined, undefined, undefined, false, undefined, undefined, false,
        );
        admin = new Ad4mClient(baseUrl(ports[0]), ADMIN);
        await admin.agent.generate("passphrase");
        await admin.runtime.setMultiUserEnabled(true);
        alice = await makeUser("overlay-alice");
        bob = await makeUser("overlay-bob");
    });

    after(async () => {
        for (const client of [alice, bob, admin]) client?.close();
        await gracefulShutdown(executor, "overlay perspectives", 60_000);
        deregisterPorts(ports);
        rmSync(dataPath, { recursive: true, force: true });
        rmSync(executorDataPath(dataPath), { recursive: true, force: true });
    });

    it("joins base and own overlay only, with owner-scoped live queries", async () => {
        const base = await alice.perspective.add("Overlay base");
        const language = await alice.languages.applyTemplateAndPublish(
            DIFF_SYNC,
            JSON.stringify({ uid: base.uuid, name: "overlay language" }),
        );
        const url = await alice.neighbourhood.publishFromPerspective(
            base.uuid,
            language.address,
            new Perspective([]),
        );
        const joined = await bob.neighbourhood.joinFromUrl(url);
        expect(joined.uuid).to.equal(base.uuid);

        const p1 = (await alice.perspective.byUUID(base.uuid))!;
        const p2 = (await bob.perspective.byUUID(base.uuid))!;
        const shape = new SHACLShape("overlay-test://Message");
        shape.setConstructorActions([
            { action: "addLink", source: "this", predicate: "rdf://type", target: "overlay-test://Message" },
        ]);
        shape.addProperty({
            name: "title",
            path: "overlay-test://title",
            datatype: "xsd://string",
            maxCount: 1,
            writable: true,
            setter: [{ action: "setSingleTarget", source: "this", predicate: "overlay-test://title", target: "value" }],
        });
        await p1.registerShapes([shape]);
        await alice.perspective.addLink(base.uuid, new Link({
            source: "overlay-test://message/1",
            predicate: "rdf://type",
            target: "overlay-test://Message",
        }), "shared");

        const shapes = await p1.shapes();
        expect(shapes).to.have.length(1);
        await alice.perspective.ensureOverlay(base.uuid);
        await bob.perspective.ensureOverlay(base.uuid);
        expect((await alice.perspective.all()).filter((p) => p.uuid === base.uuid)).to.have.length(1);
        expect((await bob.perspective.all()).filter((p) => p.uuid === base.uuid)).to.have.length(1);

        const live1 = p1.liveSparql(JOIN);
        const live2 = p2.liveSparql(JOIN);
        await live1.first;
        await live2.first;
        for (const [client, title] of [[alice, "Alice"], [bob, "Bob"]] as const) {
            await client.perspective.overlayLinkMutations(base.uuid, {
                additions: [new Link({
                    source: "overlay-test://message/1",
                    predicate: "overlay-test://title",
                    target: `literal://string:${title}`,
                })],
                removals: [],
            }, "local");
        }

        for (const [proxy, client, own, other] of [[p1, alice, "Alice", "Bob"], [p2, bob, "Bob", "Alice"]] as const) {
            const rows = await proxy.querySparql(JOIN);
            expect(text(rows)).to.include(own);
            expect(text(rows)).to.not.include(other);
            const links = await proxy.get(new LinkQuery({ source: "overlay-test://message/1" }));
            expect(links).to.have.length(2);
            expect(text(links)).to.include(own);
            expect(text(links)).to.not.include(other);
            const model = await proxy.modelQuery("Message", JSON.stringify({ includeUnverified: true }));
            expect(text(model)).to.include(own);
            expect(text(model)).to.not.include(other);
        }

        await pollUntil(() => Promise.resolve(text(live1.getSnapshot().data).includes("Alice")), {
            timeoutMs: 15_000, intervalMs: 100, label: "Alice's live query joins her overlay",
        });
        await pollUntil(() => Promise.resolve(text(live2.getSnapshot().data).includes("Bob")), {
            timeoutMs: 15_000, intervalMs: 100, label: "Bob's live query joins his overlay",
        });
        expect(text(live1.getSnapshot().data)).to.not.include("Bob");
        expect(text(live2.getSnapshot().data)).to.not.include("Alice");

        // Re-keying the same live results through a base write is an ordered
        // sentinel: both owners see the sentinel, but still no other overlay.
        await alice.perspective.addLink(base.uuid, new Link({
            source: "overlay-test://message/1",
            predicate: "overlay-test://title",
            target: "literal://string:shared",
        }), "shared");
        await pollUntil(() => Promise.resolve(text(live1.getSnapshot().data).includes("shared") && text(live2.getSnapshot().data).includes("shared")), {
            timeoutMs: 15_000, intervalMs: 100, label: "base sentinel reaches both live queries",
        });
        expect(text(live1.getSnapshot().data)).to.not.include("Bob");
        expect(text(live2.getSnapshot().data)).to.not.include("Alice");
        live1.dispose();
        live2.dispose();

        // Each model query returns only the reader's private copy, never a
        // result cached for the other owner or interpreted through a union
        // view that executed Bob's query against Alice's overlay.
        expect((await alice.perspective.byUUID(base.uuid))).to.not.be.undefined;
        expect((await bob.perspective.byUUID(base.uuid))).to.not.be.undefined;
    });
});
