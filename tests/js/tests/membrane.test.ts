/**
 * The membrane of the infra services, end to end on the `local` universe: the identity store, the
 * link server and the bootstrap store gateway (wrangler dev, the real Worker) all check the pass
 * that the executor adds to each write of a language.
 *
 * - Agent A holds an identity that a vouching service vouched for: an expression of a test language
 *   that posts to the gateway is stored there, and its neighbourhood publish makes a room at the
 *   link server (only an agent with a pass can create a room there, and only A gets one).
 * - Agent B holds an identity that the store admitted by a proof of work, and the store's
 *   `DENY_DIDS` lists it: the store gives B no pass, the same write is refused, and the refusal
 *   reaches the client as `membrane-required` with the store's reason `denied`.
 * The local universe's own languages use the host's key-value store, not the gateway, so the seed of
 * the suite names the real `neighbourhood-language` and `centralized-file-storage` instead (built here
 * for the `local` universe, with this suite's gateway): a vouched agent publishes a neighbourhood whose
 * meta holds links and uploads a file, and the gateway accepts each only at the content address of its
 * value. The suite also publishes a small language that posts to the gateway the way a bootstrap
 * language does.
 * - Agent B is a member of A's room (the suite adds it to the room's ACL): it signs in without a
 *   pass, because the link server asks for one only of a newcomer. As a newcomer to another room of
 *   A, B is refused by the server, with the store's reason `denied`.
 * - A write to the gateway or the link server without the header is refused with `missing`.
 *
 * Needs the wrangler of `bootstrap-store-gateway` (`pnpm --filter bootstrap-store-gateway install`),
 * the built identity-wasm package and link server (this suite builds them when missing), `deno` and
 * the built `ad4m-ldk/js` (it builds the two languages). `prepare-test-local` is not needed. Services run on
 * free ports; the executors take them from a seed.
 */
import { expect } from "chai";
import { execFileSync } from "child_process";
import fs from "fs";
import { createRequire } from "module";
import path from "path";
import { fileURLToPath } from "url";
import { Ad4mClient, ExpressionProof, Link, LanguageMetaInput, LinkExpression, Perspective } from "@coasys/ad4m";
import { baseUrl, executorBinary, pollUntil } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, Holder, IdentityStore, REPO_ROOT } from "../helpers/identity";
import { generateKeyPairSync } from "crypto";
import { base58, VouchingService } from "../helpers/vouch";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const STACK = path.join(REPO_ROOT, "scripts", "local-universe", "stack.mjs");
const LOCAL_LANGUAGES = path.join(REPO_ROOT, "bootstrap-languages", "local");

/**
 * The bundle of the bootstrap language `name` (a directory of `bootstrap-languages`) as the universe
 * build makes it, for the `local` universe, with the gateway its sources name (`universes.json`)
 * replaced by `gateway`. Needs `deno` (and the built `ad4m-ldk/js`, as every language build does).
 */
function buildBootstrapLanguage(name: string, gateway: string): string {
    const dir = path.join(REPO_ROOT, "bootstrap-languages", name);
    execFileSync("deno", ["run", "--allow-all", "esbuild.ts"], {
        cwd: dir,
        env: { ...process.env, AD4M_UNIVERSE: "local" },
        stdio: "inherit",
    });
    const universes = JSON.parse(fs.readFileSync(path.join(REPO_ROOT, "universes.json"), "utf8"));
    const named = universes.universes.local.bootstrapStoreGateway.replace(/\/+$/, "");
    const bundle = fs.readFileSync(path.join(dir, "build", "bundle.js"), "utf8");
    if (!bundle.includes(named)) throw new Error(`${name}'s bundle does not name the gateway ${named}`);
    return bundle.split(named).join(gateway);
}

/** A `did:key` of a new Ed25519 key. */
function freshDidKey(): string {
    const spki = generateKeyPairSync("ed25519").publicKey.export({ format: "der", type: "spki" });
    return "did:key:z" + base58(Buffer.concat([Buffer.from([0xed, 0x01]), spki.subarray(spki.length - 32)]));
}

describe("The membrane of the infra services", () => {
    let stack: any;
    let ctx: any;
    let vouching: VouchingService;
    let store: IdentityStore;
    let holderA: Holder;
    let holderB: Holder;
    let clientA: Ad4mClient;
    let clientB: Ad4mClient;
    let didA = "";
    let neighbourhoodA = "";
    let roomA = "";
    let seed: any;
    /** The language fields of the seed: the local universe's, with the neighbourhood and file storage languages replaced by the bootstrap languages that post to the gateway. */
    let languageFields: any;
    const services: any[] = [];
    const ports: number[] = [];

    /** A seed that names this suite's gateway and link server, as the local seed of the binary. */
    function writeSeed(dir: string): void {
        const scratch = path.join(dir, "init");
        fs.rmSync(scratch, { recursive: true, force: true });
        fs.mkdirSync(dir, { recursive: true });
        execFileSync(executorBinary(), ["init", "--data-path", scratch, "--universe", "local"], { stdio: "inherit" });
        const builtIn = JSON.parse(fs.readFileSync(path.join(scratch, "mainnet_seed.seed"), "utf8"));
        seed = {
            ...builtIn,
            identityServices: vouching.url,
            linkServer: `http://127.0.0.1:${ctx.ports["link-server"]}`,
            bootstrapStoreGateway: `http://127.0.0.1:${ctx.ports.gateway}`,
            ...languageFields,
        };
        fs.writeFileSync(path.join(dir, "seed.json"), JSON.stringify(seed));
        fs.rmSync(scratch, { recursive: true, force: true });
    }

    /** The executor `name` of the universe, with its own seed file. */
    async function startAgent(name: string) {
        writeSeed(path.join(ctx.stateDir, name));
        const port = (await getFreePorts(1))[0];
        registerPorts([port]);
        ports.push(port);
        const service = await stack.startExecutor(ctx, { name, port, multiUser: false, holochain: false });
        services.push(service);
        const client = new Ad4mClient(baseUrl(port), service.adminCredential);
        const holder = new Holder();
        await holder.send({ cmd: "connect", url: baseUrl(port), token: service.adminCredential });
        return { client, holder };
    }

    before(async () => {
        fs.mkdirSync(TEST_DIR, { recursive: true });
        buildIdentityTools();
        stack = await import(STACK);
        const picked = await getFreePorts(4);
        registerPorts(picked);
        ports.push(...picked);
        const [storePort, linkPort, gatewayPort, servicesPort] = picked;

        vouching = await VouchingService.start();
        store = await IdentityStore.start(path.join(TEST_DIR, "identity-store-membrane"), storePort, {
            ...vouching.storeEnv(),
            VOUCH_REQUIRED: "false",
        });
        ctx = stack.createContext({
            stateDir: path.join(TEST_DIR, "membrane-universe"),
            skip: ["hosting-index", "identity-services-worker", "identity-site", "captcha-page"],
            ports: { store: storePort, "link-server": linkPort, gateway: gatewayPort, "identity-services": servicesPort },
            log: () => {},
        });
        fs.rmSync(ctx.stateDir, { recursive: true, force: true });
        ctx.running.store = { url: store.url, key: store.key };
        services.push(await stack.startLinkServer(ctx));
        services.push(await stack.startGateway(ctx));

        // The seed's neighbourhood and file storage languages are the real bootstrap languages of a
        // deployed universe (built here for the local universe, naming this suite's gateway): they
        // write a content address to the gateway, which accepts a write only for the address of its value.
        const languagesDir = path.join(ctx.stateDir, "bootstrap-languages");
        fs.mkdirSync(languagesDir, { recursive: true });
        for (const file of fs.readdirSync(LOCAL_LANGUAGES).filter((f) => f.endsWith(".js"))) {
            fs.copyFileSync(path.join(LOCAL_LANGUAGES, file), path.join(languagesDir, file));
        }
        const gateway = `http://127.0.0.1:${ctx.ports.gateway}`;
        // The language-language too: it reads every system language from the gateway its bundle names.
        fs.writeFileSync(path.join(languagesDir, "gateway-language-language.js"), buildBootstrapLanguage("language-language", gateway));
        fs.writeFileSync(path.join(languagesDir, "gateway-neighbourhood-language.js"), buildBootstrapLanguage("neighbourhood-language", gateway));
        fs.writeFileSync(path.join(languagesDir, "gateway-file-storage-language.js"), buildBootstrapLanguage("centralized-file-storage", gateway));
        const { localLanguageFields, publishLocalLanguages } = await import(path.join(LOCAL_LANGUAGES, "languages.mjs"));
        languageFields = localLanguageFields(languagesDir);
        // The executors find these languages only in the gateway; it takes the write with the replace token the launcher made for it.
        const { gatewayReplaceToken } = JSON.parse(fs.readFileSync(path.join(ctx.stateDir, "secrets.json"), "utf8"));
        await publishLocalLanguages(gateway, languagesDir, gatewayReplaceToken);

        const a = await startAgent("executor-a");
        const b = await startAgent("executor-b");
        clientA = a.client;
        holderA = a.holder;
        clientB = b.client;
        holderB = b.holder;

        const created = await holderA.send({ cmd: "create", vouch: vouching.token() });
        didA = created.did;
        // B's identity enters the store by a proof of work, so the store would give it a pass. The
        // store denies it instead: B's executor asks for a pass only at a write to a service, and
        // it makes none before this restart.
        const createdB = await holderB.send({ cmd: "create" });
        await store.deny([createdB.did]);
    });

    after(async () => {
        await holderA?.stop();
        await holderB?.stop();
        clientA?.close();
        clientB?.close();
        for (const service of services.reverse()) await service.stop().catch(() => {});
        await store?.stop();
        await vouching?.stop();
        deregisterPorts(ports);
    });

    /**
     * A language that stores each expression at the seed's gateway, as the bootstrap languages of a
     * deployed universe do: a plain POST of `{key, value}` through the language runtime's `fetch`.
     * The key is the content address of the value. The bootstrap bundles name their gateway when
     * they are built (https only, with Deno), so the suite brings its own.
     */
    const gatewayLanguage = (gateway: string) => `
import { agentCreateSignedExpression, hash } from "ad4m:host";
export const name = "membrane-gateway-store";
export const version = "0.1.0";
export async function init() {}
export function interactions() { return []; }
export async function teardown() {}
export async function expressionCreate(content) {
    const value = JSON.stringify(agentCreateSignedExpression(content));
    const key = hash(value);
    const response = await fetch(${JSON.stringify(gateway)}, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ key, value }),
    });
    const answer = await response.text();
    if (!response.ok) throw new Error("gateway " + response.status + " " + answer);
    return key;
}
export async function expressionGet(address) {
    const response = await fetch(${JSON.stringify(gateway)} + "/object/" + address);
    return response.ok ? JSON.parse(await response.text()) : null;
}
`;

    /** Publishes the gateway language at `client`'s executor. */
    async function publishGatewayLanguage(client: Ad4mClient, name: string): Promise<string> {
        const file = path.join(ctx.stateDir, `${name}.js`);
        fs.writeFileSync(file, gatewayLanguage(seed.bootstrapStoreGateway));
        const meta = new LanguageMetaInput(`membrane-gateway-${name}`, "Stores expressions at the gateway of the universe");
        return (await client.languages.publish(file, meta)).address;
    }

    /** The server link language of the seed, as a copy that is this test's own. */
    const publishLanguage = (client: Ad4mClient, uid: string) =>
        client.languages.applyTemplateAndPublish(
            seed.knownLinkLanguages[0],
            JSON.stringify({ SERVER_URL: seed.linkServer, UID: uid }),
        );

    /** The ids of the room rows of the link server, read from its SQLite file. */
    function rooms(): string[] {
        return linkServerDb((db) => db.prepare("SELECT id FROM rooms").all().map((r: { id: string }) => r.id));
    }

    /** Runs `use` on the link server's SQLite file. */
    function linkServerDb<T>(use: (db: any) => T, readonly = true): T {
        const Database = createRequire(path.join(REPO_ROOT, "link-server", "package.json"))("better-sqlite3");
        const db = new Database(path.join(ctx.stateDir, "link-server", "data.sqlite"), { readonly, fileMustExist: true });
        try {
            return use(db);
        } finally {
            db.close();
        }
    }

    /** True when `did` has signed in to `room` at the link server (it holds a session there). */
    const signedIn = (room: string, did: string): boolean =>
        linkServerDb((db) => db.prepare("SELECT 1 FROM sessions WHERE room_id = ? AND did = ?").get(room, did) !== undefined);

    /** Publishes a neighbourhood of `client` with a new copy of the server link language. */
    async function publishNeighbourhood(client: Ad4mClient, uid: string): Promise<string> {
        const language = await publishLanguage(client, uid);
        const perspective = await client.perspective.add(uid);
        return client.neighbourhood.publishFromPerspective(perspective.uuid, language.address, new Perspective([]));
    }

    it("lets a vouched agent store an expression at the gateway, which then serves it", async () => {
        const language = await publishGatewayLanguage(clientA, "a");
        const address = await clientA.expression.create({ text: "from a vouched agent" }, language);
        const key = address.split("://").pop()!;
        const served = await fetch(`${seed.bootstrapStoreGateway}/object/${key}`);
        expect(served.status).to.equal(200);
        expect(JSON.parse(await served.text()).data.text).to.equal("from a vouched agent");
    });

    it("lets a vouched agent publish a neighbourhood, which makes a room at the link server", async () => {
        const before = new Set(rooms());
        neighbourhoodA = await publishNeighbourhood(clientA, "membrane-neighbourhood");
        expect(neighbourhoodA).to.match(/^neighbourhood:\/\//);
        await pollUntil(async () => rooms().some((id) => !before.has(id)), {
            timeoutMs: 60000,
            label: "a new room of the link server",
        });
        roomA = rooms().find((id) => !before.has(id))!;
    });

    it("lets a vouched agent publish a neighbourhood whose meta holds links, and reads it back", async () => {
        const language = await publishLanguage(clientA, "membrane-meta");
        const perspective = await clientA.perspective.add("membrane-meta");
        const link = new LinkExpression();
        link.author = didA;
        link.timestamp = new Date().toISOString();
        link.data = new Link({ source: "ad4m://self", predicate: "ad4m://has_zome", target: "literal://string:meta" });
        link.proof = new ExpressionProof("signature", "key");
        const url = await clientA.neighbourhood.publishFromPerspective(perspective.uuid, language.address, new Perspective([link]));
        expect(url).to.match(/^neighbourhood:\/\//);
        const key = url.split("://").pop()!;
        const served = await fetch(`${seed.bootstrapStoreGateway}/object/${key}`);
        expect(served.status, "the gateway stores the neighbourhood under its address").to.equal(200);
        expect(JSON.parse(await served.text()).data.meta.links).to.have.length(1);
        // The client reads an expression's data as JSON text.
        const read = JSON.parse((await clientB.expression.get(url)).data);
        expect(read.meta.links[0].data.target).to.equal("literal://string:meta");
    });

    it("lets a vouched agent upload a file to the file storage language, which then serves it", async () => {
        const file = { name: "a.txt", file_type: "text/plain", data_base64: "aGVsbG8=" };
        const url = await clientA.expression.create(file, "file-storage");
        expect(url).to.match(/^file-storage:\/\/./);
        const served = await fetch(`${seed.bootstrapStoreGateway}/object/${url.split("://").pop()}`);
        expect(served.status, "the gateway stores the file under its address").to.equal(200);
        expect(JSON.parse(await served.text()).data.data_base64).to.equal(file.data_base64);
        const stored = JSON.parse((await clientB.expression.get(url)).data);
        expect(stored.data_base64).to.equal(file.data_base64);
    });

    it("lets a member who gets no pass sign in to a room without one", async () => {
        const room = roomA;
        const didB = (await clientB.agent.me()).did;
        linkServerDb((db) => db.prepare("INSERT INTO acl (room_id, did, added_at) VALUES (?, ?, ?)").run(room, didB, new Date().toISOString()), false);
        await clientB.neighbourhood.joinFromUrl(neighbourhoodA);
        await pollUntil(async () => signedIn(room, didB), {
            timeoutMs: 60000,
            label: "the member without a pass signed in to the room",
        });
    });

    it("refuses a newcomer who gets no pass at the link server, with the store's reason", async () => {
        const before = new Set(rooms());
        const url = await publishNeighbourhood(clientA, "membrane-newcomer");
        await pollUntil(async () => rooms().some((id) => !before.has(id)), {
            timeoutMs: 60000,
            label: "A's second room",
        });
        const room = rooms().find((id) => !before.has(id))!;
        const didB = (await clientB.agent.me()).did;
        const log = path.join(ctx.stateDir, "logs", "executor-b.log");
        await clientB.neighbourhood.joinFromUrl(url);
        await pollUntil(async () => /membrane-required.{0,20}denied/.test(fs.readFileSync(log, "utf8")), {
            timeoutMs: 60000,
            label: "the link server's refusal with the store's reason in B's log",
        });
        expect(signedIn(room, didB), "the newcomer holds no session").to.equal(false);
    });

    it("refuses an agent who gets no pass with membrane-required and the store's reason", async () => {
        // B cannot publish a language either (the language-language writes to the gateway), so it writes through a system language.
        const refusal = await clientB.expression.create({ name: "b.txt", file_type: "text/plain", data_base64: "aGVsbG8=" }, "file-storage").then(
            () => null,
            (e: Error) => e,
        );
        expect(refusal, "the publish must fail").to.not.be.null;
        expect(refusal!.message).to.include("membrane-required");
        expect(refusal!.message).to.include("denied");
    });

    it("refuses a write with no header at the gateway and at the link server", async () => {
        const gateway = await fetch(seed.bootstrapStoreGateway, {
            method: "POST",
            headers: { "content-type": "application/json" },
            body: JSON.stringify({ key: "membrane-missing", value: "x" }),
        });
        expect(gateway.status).to.equal(401);
        expect(await gateway.json()).to.deep.equal({ error: "membrane-required", reason: "missing" });

        const room = `membrane-no-pass-${Date.now()}`;
        const first = await fetch(`${seed.linkServer}/rooms/${room}/auth`, {
            method: "POST",
            headers: { "content-type": "application/json" },
            body: JSON.stringify({ did: freshDidKey() }),
        });
        expect(first.status, "step 1 only issues a challenge").to.equal(200);
        expect(rooms().includes(room)).to.equal(false);
    });
});
