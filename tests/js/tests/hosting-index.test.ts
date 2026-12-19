/**
 * The hosting index (AR-07) end to end: a host executor lists itself in the real index service
 * (coasys/identity-services at the commit of `scripts/identity-services-ref`, run by `wrangler dev`,
 * see helpers/hosting-index.ts), the index lists it, and withdraws it; an operator the index does
 * not allow is refused with the index's own refusal.
 *
 * Real parts: the identity-store this suite starts, the person's executor A (the identity is made
 * on it), the host H (a multi-user executor started with `--operator <the identity>`, linked
 * through `ad4m-executor claim`), the index's own route code on workerd with its own migrations.
 * The index reads H's `host.info` and the store's key index, as it does deployed.
 *
 * Needs `pnpm run prepare-test-local` first (the centralized agent language), and the checkout of
 * identity-services (`IDENTITY_SERVICES_DIR`, or a fetch of the pinned commit; a private
 * repository, so `IDENTITY_SERVICES_TOKEN` there).
 */
import { expect } from "chai";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, pollUntil, quitExecutor, startExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, ClaimCommand, Holder, IdentityStore } from "../helpers/identity";
import { HostingIndex } from "../helpers/hosting-index";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const SEED_PATH = path.join(TEST_DIR, "hostingIndexBootstrapSeed.json");

/** H is multi-user, which needs an admin credential; the operator's calls carry it. */
const ADMIN_CREDENTIAL = "hosting-index-admin";

/** The one address the listing names; the index's fetch sends it to H (helpers/hosting-index.ts). */
const HOST_ADDRESS = "https://host.example.org";
const LISTING = {
    name: "E2E host",
    description: "A host of the hosting index end to end test",
    location: "Test",
    url: HOST_ADDRESS,
};

interface Node {
    dataPath: string;
    ports: number[];
    process: ChildProcess | null;
    client: Ad4mClient;
}

async function refusal(call: () => Promise<unknown>): Promise<string | null> {
    return call().then(
        () => null,
        (e: Error) => e.message,
    );
}

describe("Hosting index: configure, publish, list, status, withdraw, and the allow list", function () {
    this.timeout(900_000);

    let store: IdentityStore;
    let holder: Holder;
    let a: Node;
    let h: Node;
    let did = "";
    let allowed: HostingIndex;
    let closed: HostingIndex;
    const nodes: Node[] = [];
    const ports: number[] = [];

    async function startNode(name: string, initArgs: string[] = [], adminCredential?: string): Promise<Node> {
        const p = await getFreePorts(3);
        registerPorts(p);
        const dataPath = path.join(TEST_DIR, "agents", `hosting-index-${name}`);
        fs.mkdirSync(path.dirname(dataPath), { recursive: true });
        const process = await startExecutor(
            dataPath, SEED_PATH, p[0], p[1], p[2],
            false, adminCredential, undefined, undefined, undefined, false, undefined, undefined,
            false,          // runHolochain
            true,           // sharedStores
            store.executorEnv(),
            initArgs,
        );
        const client = new Ad4mClient(baseUrl(p[0]), adminCredential);
        // Listed before the first call, so the `after` hook stops it also when that call fails.
        const node = { dataPath, ports: p, process, client };
        nodes.push(node);
        await client.agent.generate("passphrase");
        return node;
    }

    async function freePort(): Promise<number> {
        const [port] = await getFreePorts(1);
        registerPorts([port]);
        ports.push(port);
        return port;
    }

    async function startIndex(name: string, allowList: boolean): Promise<HostingIndex> {
        return HostingIndex.start({
            dir: path.join(TEST_DIR, `hosting-index-${name}`),
            port: await freePort(),
            allowList: allowList
                ? [{
                    scid: did,
                    label: "e2e operator",
                    runByCoasys: false,
                    maxListings: 1,
                    approvalRef: "ad4m-e2e#0",
                    approvedOn: "2026-01-01",
                }]
                : [],
            storeUrl: store.url,
            storeKeys: store.key,
            hostAddress: HOST_ADDRESS,
            hostPort: h.ports[0],
        });
    }

    async function listedHosts(index: HostingIndex): Promise<any[]> {
        const res = await fetch(`${index.indexUrl}/hosts`);
        expect(res.status).to.equal(200);
        const body = await res.json();
        return Array.isArray(body) ? body : body.hosts;
    }

    before(async () => {
        if (!fs.existsSync(TEST_DIR)) throw Error("run prepare-test-local before the hosting index suite");
        const seed = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
        seed.agentLanguage = fs
            .readFileSync(path.join(__dirname, "..", "scripts", "centralized-agent-language-hash"), "utf8")
            .trim();
        if (!seed.agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
        fs.writeFileSync(SEED_PATH, JSON.stringify(seed));
        buildIdentityTools();

        store = await IdentityStore.start(path.join(TEST_DIR, "identity-store-hosting-index"), await freePort());
        a = await startNode("a");
        holder = new Holder();
        await holder.send({ cmd: "connect", url: baseUrl(a.ports[0]), token: "" });
        did = (await holder.send({ cmd: "create" })).did;

        // H is operated by the identity: started with `--operator`, then linked as the identity's device.
        h = await startNode("h", ["--operator", did], ADMIN_CREDENTIAL);
        const opened = await holder.send({ cmd: "open", did, store: store.url });
        const claim = new ClaimCommand(h.ports[0], opened.link, "host h", ADMIN_CREDENTIAL);
        await claim.matchCode();
        await holder.send({ cmd: "waitClaim" });
        await holder.send({ cmd: "confirm", name: "Host", kind: "server" });
        expect(await claim.exited).to.equal(0);
        expect((await h.client.identity.status()).did).to.equal(did);
        await h.client.runtime.setMultiUserEnabled(true);

        allowed = await startIndex("allowed", true);
        closed = await startIndex("closed", false);
    });

    after(async () => {
        await allowed?.stop();
        await closed?.stop();
        await holder?.stop();
        for (const node of nodes) {
            if (node.process) await quitExecutor(node.process, node.ports[0]);
            deregisterPorts(node.ports);
        }
        await store?.stop();
        deregisterPorts(ports);
    });

    it("answers its health and an empty host list", async () => {
        const health = await fetch(`${allowed.indexUrl}/health`);
        expect(health.status).to.equal(200);
        expect(await listedHosts(allowed)).to.have.length(0);
    });

    it("stays off until configured: no index is called, and the status says so", async () => {
        const status = await h.client.hostingIndex.status();
        expect(status.config.enabled).to.equal(false);
        expect(status.allowed).to.be.null;
        expect(status.listing).to.be.null;
        expect(status.scid).to.equal(did);
    });

    it("refuses an operator that is not on the index's allow list, with the index's refusal", async () => {
        await h.client.hostingIndex.configure({ url: closed.indexUrl, enabled: true });
        const status = await h.client.hostingIndex.status();
        // The sign-in is the index's own: it says this identity may not list hosts yet.
        expect(status.allowed).to.equal(false);
        expect(await refusal(() => h.client.hostingIndex.publish(LISTING))).to.match(
            /not-allowed|cannot offer devices|allow/i,
        );
        expect(await listedHosts(closed)).to.have.length(0);
    });

    it("lists the host once an allowed operator publishes: the index reads host.info and the key index", async () => {
        await h.client.hostingIndex.configure({ url: allowed.indexUrl, enabled: true });
        expect((await h.client.hostingIndex.status()).allowed).to.equal(true);

        const own = await h.client.hostingIndex.publish(LISTING);
        expect(own.state).to.equal("listed");
        expect(own.name).to.equal(LISTING.name);
        expect(own.operatorDid).to.equal(did);

        const hosts = await listedHosts(allowed);
        expect(hosts).to.have.length(1);
        const listed = hosts[0];
        expect(listed.listingId).to.equal(own.listingId);
        expect(listed.name).to.equal(LISTING.name);
        expect(listed.location).to.equal(LISTING.location);
        expect(listed.url).to.equal(LISTING.url);
        expect(listed.operatorDid).to.equal(did);
        expect(listed.executorDid).to.equal(own.executorDid);
        expect(listed.multiUser ?? true).to.equal(true);

        // The read behind a person's "Find a host": one listing by id, and a lookup by executor key.
        const one = await (await fetch(`${allowed.indexUrl}/hosts/${own.listingId}`)).json();
        expect(one.listingId).to.equal(own.listingId);
        const lookup = await (await fetch(`${allowed.indexUrl}/lookup?executorDid=${encodeURIComponent(own.executorDid)}`)).json();
        expect(lookup).to.deep.equal({ listed: true, listingId: own.listingId });
        // The other index lists nothing.
        expect(await listedHosts(closed)).to.have.length(0);
    });

    it("reports the listing in `hostingIndex.status`, and `host.info` names the operator while listed", async () => {
        const status = await h.client.hostingIndex.status();
        expect(status.allowed).to.equal(true);
        expect(status.indexError).to.be.null;
        expect(status.listing?.state).to.equal("listed");
        expect(status.listing?.url).to.equal(LISTING.url);
        expect(status.local?.state).to.equal("listed");
        const info = await h.client.host.info();
        expect(info.operatorDid).to.equal(did);
        expect(info.executorDid).to.equal(status.executorDid);
    });

    it("updates the listing in place with a second publish", async () => {
        const before = (await listedHosts(allowed))[0];
        const own = await h.client.hostingIndex.publish({ ...LISTING, name: "E2E host, renamed" });
        expect(own.listingId).to.equal(before.listingId);
        const hosts = await listedHosts(allowed);
        expect(hosts).to.have.length(1);
        expect(hosts[0].name).to.equal("E2E host, renamed");
    });

    it("withdraws the listing: the index no longer lists it, and the status shows it withdrawn", async () => {
        expect(await h.client.hostingIndex.withdraw()).to.equal(true);
        await pollUntil(async () => (await listedHosts(allowed)).length === 0, {
            timeoutMs: 15_000, intervalMs: 100, label: "the index stops listing the host",
        });
        const status = await h.client.hostingIndex.status();
        expect(status.listing?.state ?? "withdrawn").to.equal("withdrawn");
        expect(status.local?.state).to.equal("withdrawn");
        const lookup = await (await fetch(`${allowed.indexUrl}/lookup?executorDid=${encodeURIComponent(status.executorDid!)}`)).json();
        expect(lookup.listed).to.equal(false);
    });
});
