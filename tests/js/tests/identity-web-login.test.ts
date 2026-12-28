/**
 * A web login end to end (Coasys Connect): the coasys.id site signs a page in with the person's
 * master key, the executor answers a one-time code, and the page redeems it with its PKCE
 * verifier. One executor with no Holochain, a real identity-store this suite starts, and the
 * centralized agent language. No app registry is read: a web login never gets the operator role.
 *
 * The person's identity is made by the identity-client holder on the executor, which also hands
 * out the 12 recovery words. The site's side is `@coasys/identity-wasm` (built from the Rust
 * core): the master key comes back from the words (`masterEntropyFromWords`, then `currentMaster`
 * against the log) and `signWebLogin` signs every web statement here with the derived key, never
 * the entropy. Nothing in the test asks the executor to sign.
 *
 * "Link this browser" runs both coasys.id pages with the same package: the phone's page holds the
 * derived master key, the computer's page a WebCrypto Ed25519 key that cannot be exported. They
 * meet at the real store, and the linked key signs web logins at the real executor.
 *
 * Needs `pnpm run prepare-test-local` first (the centralized agent language) and the built
 * `identity-wasm` package (`pnpm --filter @coasys/identity-wasm build`).
 */
import WS from "ws";
import { expect } from "chai";
import crypto from "crypto";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, quitExecutor, startExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, Holder, IdentityStore } from "../helpers/identity";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const SEED_PATH = path.join(TEST_DIR, "identityWebLoginBootstrapSeed.json");
const IDENTITY_WASM = path.join(__dirname, "..", "..", "..", "identity-wasm", "pkg");

const APP_ID = "web-login-test-app";
const APP_ORIGIN = "https://app.example";
const OTHER_ORIGIN = "https://other.example";
const APP = {
    appName: "web login test",
    appDesc: "a page signed in by the master key on the site",
    appDomain: "app.example",
};
/** What the page asks for: signed inside the statement, the grant is exactly this. */
const CAPABILITIES = [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }];

/** The message of the refusal `call` ends in, or null when it succeeds. */
async function refusal(call: () => Promise<unknown>): Promise<string | null> {
    return call().then(
        () => null,
        (e: Error) => e.message,
    );
}

function pkce() {
    const verifier = crypto.randomBytes(32).toString("base64url");
    return { verifier, challenge: crypto.createHash("sha256").update(verifier).digest("base64url") };
}

describe("Identity: web login with the master key (code, PKCE verifier, origin)", function () {
    this.timeout(600_000);

    let store: IdentityStore;
    let holder: Holder;
    let node: { dataPath: string; ports: number[]; process: ChildProcess | null; client: Ad4mClient };
    let did = "";
    /** `@coasys/identity-wasm`, the site's code. */
    let site: any;
    /** The derived master key the site rebuilds from the words and the log, and its public key. */
    let master: { index: number; secret: Uint8Array };
    let masterKey = "";

    /** The master key's statement of `purpose` for a page at `origin`, signed by the site's code. */
    async function statement(
        purpose: "login" | "renew",
        origin: string,
        extra: { codeChallenge?: string; grant?: string; app?: { appId: string; capabilities: unknown[] } },
        client: Record<string, unknown> = { kind: "web", origin },
    ) {
        const challenge = await node.client.agent.sessionChallenge();
        const body = {
            v: 1,
            purpose,
            scid: did,
            key: masterKey,
            executor: challenge.executor,
            audience: baseUrl(node.ports[0]),
            challenge: challenge.challenge,
            client,
            ...extra,
            issuedAt: Math.floor(Date.now() / 1000),
        };
        return site.signWebLogin(master, body) as any;
    }

    /** A web login for a page at `origin` of the app `appId`: the code and the verifier. */
    async function login(origin = APP_ORIGIN, appId = APP_ID) {
        const { verifier, challenge } = pkce();
        const proof = await statement("login", origin, {
            codeChallenge: challenge,
            app: { appId, capabilities: CAPABILITIES },
        });
        const answer = await node.client.agent.loginWithKeyForWeb(proof, APP);
        return { ...answer, verifier };
    }

    before(async () => {
        if (!fs.existsSync(TEST_DIR)) throw Error("run prepare-test-local before the web login suite");
        if (!fs.existsSync(path.join(IDENTITY_WASM, "identity_bg.wasm"))) {
            throw Error("build the identity-wasm package before the web login suite");
        }
        site = await import(path.join(IDENTITY_WASM, "identity.js"));
        await site.default({ module_or_path: fs.readFileSync(path.join(IDENTITY_WASM, "identity_bg.wasm")) });

        const bootstrap = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
        bootstrap.agentLanguage = fs
            .readFileSync(path.join(__dirname, "..", "scripts", "centralized-agent-language-hash"), "utf8")
            .trim();
        if (!bootstrap.agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
        fs.writeFileSync(SEED_PATH, JSON.stringify(bootstrap));
        buildIdentityTools();

        const [storePort] = await getFreePorts(1);
        registerPorts([storePort]);
        store = await IdentityStore.start(path.join(TEST_DIR, "identity-store-web-login"), storePort);

        const ports = await getFreePorts(3);
        registerPorts(ports);
        const dataPath = path.join(TEST_DIR, "agents", "identity-web-login");
        fs.mkdirSync(path.dirname(dataPath), { recursive: true });
        const process = await startExecutor(
            dataPath, SEED_PATH, ports[0], ports[1], ports[2],
            false, undefined, undefined, undefined, undefined, false, undefined, undefined,
            false,          // runHolochain
            true,           // sharedStores
            store.executorEnv(),
        );
        const client = new Ad4mClient(baseUrl(ports[0]));
        await client.agent.generate("passphrase");
        node = { dataPath, ports, process, client };

        holder = new Holder();
        await holder.send({ cmd: "connect", url: baseUrl(ports[0]), token: "" });
        const created = await holder.send({ cmd: "create" });
        did = created.did;
        const entropy: Uint8Array = site.masterEntropyFromWords(String(created.words).split(" "));
        const page = await (await fetch(`${store.url}/v1/logs/${did.split(":").pop()}`)).json();
        master = site.currentMaster(entropy, page.events);
        masterKey = page.events[0].master;
    });

    after(async () => {
        await holder?.stop();
        if (node?.process) await quitExecutor(node.process, node.ports[0]);
        if (node) deregisterPorts(node.ports);
        await store?.stop();
        if (store) deregisterPorts([store.port]);
    });

    it("rebuilds the master key from the 12 words: the site's key is the log's master", async () => {
        expect(master.index).to.equal(0);
        expect(master.secret).to.have.length(32);
        const { events } = await (await fetch(`${store.url}/v1/logs/${did.split(":").pop()}`)).json();
        const chain = site.KelChain.fold(events);
        expect(chain.id()).to.equal(did.split(":").pop());
        // A statement for a key the derived master is not is refused before it is signed.
        const foreign = site.newMaster();
        expect(() => site.signWebLogin(master, { v: 1, purpose: "login", key: foreign.publicKeyMultibase, client: { kind: "web", origin: APP_ORIGIN } }))
            .to.throw();
        // The words of another person give no master key of this log.
        expect(() => site.currentMaster(foreign.entropy, events))
            .to.throw();
    });

    it("answers a code, not a token, to a master-signed web statement", async () => {
        const answer = await login();
        expect(answer.code).to.be.a("string").that.is.not.empty;
        expect(answer).to.not.have.property("token");
        const now = Math.floor(Date.now() / 1000);
        expect(answer.expiresAt).to.be.within(now, now + 61);
    });

    it("redeems the code with the verifier: an app session of the master key, once, never the operator", async () => {
        const { code, verifier } = await login();
        const session = await node.client.agent.redeemCode(code, verifier);
        expect(session.token).to.be.a("string").that.is.not.empty;
        expect(session.scid).to.equal(did);
        expect(session.role).to.equal("app");

        const client = new Ad4mClient(baseUrl(node.ports[0]), session.token);
        const info = await client.agent.currentSession();
        expect(info.keyId).to.equal("m0");
        expect(info.scid).to.equal(did);
        expect(info.grantId).to.equal(session.grantId);
        expect((await client.identity.status()).did).to.equal(did);

        // The code is spent: a second redeem with the right verifier is refused.
        expect(await refusal(() => node.client.agent.redeemCode(code, verifier))).to.contain("code");
    });

    it("never takes the master key's signature on a native statement", async () => {
        // The site's code refuses to sign one; a hand-made one, signed by the same master over the
        // same bytes, is refused by the executor.
        const challenge = await node.client.agent.sessionChallenge();
        const native = {
            v: 1, purpose: "login", scid: did, key: masterKey, executor: challenge.executor,
            audience: baseUrl(node.ports[0]), challenge: challenge.challenge,
            client: { kind: "native" }, issuedAt: Math.floor(Date.now() / 1000),
        };
        expect(() => site.signWebLogin(master, native)).to.throw();
        const web = await statement("login", APP_ORIGIN, {
            codeChallenge: pkce().challenge,
            app: { appId: APP_ID, capabilities: CAPABILITIES },
        });
        // The web signature does not cover a native statement.
        const swapped = { statement: native, sig: web.sig };
        expect(await refusal(() => node.client.agent.loginWithKey(swapped as any, { ...APP, capabilities: CAPABILITIES } as any)))
            .to.not.be.null;
    });

    it("refuses capabilities beside a web statement, and a web statement that names no app", async () => {
        const { challenge } = pkce();
        const signed = await statement("login", APP_ORIGIN, {
            codeChallenge: challenge,
            app: { appId: APP_ID, capabilities: CAPABILITIES },
        });
        // The capabilities are the statement's: a second list beside it is refused, not merged.
        const beside = { ...APP, capabilities: CAPABILITIES };
        expect(await refusal(() => (node.client.agent as any).loginWithKeyForWeb(signed, beside))).to.not.be.null;
        const unnamed = await statement("login", APP_ORIGIN, { codeChallenge: challenge });
        expect(await refusal(() => node.client.agent.loginWithKeyForWeb(unnamed, APP))).to.not.be.null;
    });

    it("refuses a wrong verifier, and the refusal spends the code", async () => {
        const { code, verifier } = await login();
        expect(await refusal(() => node.client.agent.redeemCode(code, pkce().verifier))).to.contain("code");
        expect(await refusal(() => node.client.agent.redeemCode(code, verifier))).to.contain("code");
    });

    it("refuses to redeem a code from another origin, and the refusal spends the code", async () => {
        const { code, verifier } = await login();
        // A socket that opens with another page's `Origin` header, as a browser on that page would.
        class FromOtherOrigin extends WS {
            constructor(url: string) {
                super(url, { headers: { origin: OTHER_ORIGIN } });
            }
        }
        const other = new Ad4mClient(baseUrl(node.ports[0]), undefined, { webSocketImpl: FromOtherOrigin as any });
        expect(await refusal(() => other.agent.redeemCode(code, verifier))).to.contain("code");
        expect(await refusal(() => node.client.agent.redeemCode(code, verifier))).to.contain("code");
        other.close();
    });

    it("renews the session for its own origin and refuses a renewal from another origin", async () => {
        const { code, verifier } = await login();
        const session = await node.client.agent.redeemCode(code, verifier);
        const client = new Ad4mClient(baseUrl(node.ports[0]), session.token);

        const foreign = await statement("renew", OTHER_ORIGIN, { grant: session.grantId });
        expect(await refusal(() => client.agent.renewSession(foreign))).to.contain("grant");

        const own = await statement("renew", APP_ORIGIN, { grant: session.grantId });
        const renewed = await client.agent.renewSession(own);
        expect(renewed.token).to.be.a("string").that.is.not.empty;
    });

    describe("link this browser: a computer's page gets its own key from a phone's page", () => {
        const now = () => Math.floor(Date.now() / 1000);
        const scid = () => did.split(":").pop()!;
        const page = async () => (await fetch(`${store.url}/v1/logs/${scid()}?from=0`)).json() as any;

        async function send(method: string, path: string, body?: string, headers: Record<string, string> = {}) {
            const answer = await fetch(`${store.url}${path}`, {
                method,
                body,
                headers: { ...(body ? { "content-type": "application/json" } : {}), ...headers },
            });
            const text = await answer.text();
            return { status: answer.status, body: text ? JSON.parse(text) : null };
        }

        /** The computer's page: every signature is WebCrypto's, by a key it cannot export. */
        class Computer {
            readonly enc = site.EncKey.generate();
            readonly r: string = site.newR();
            readonly codes = new site.CodeChain();
            private constructor(private readonly pair: any, readonly key: string) {}

            static async create() {
                const { subtle } = crypto.webcrypto as any;
                const pair = await subtle.generateKey("Ed25519", false, ["sign", "verify"]);
                const raw = new Uint8Array(await subtle.exportKey("raw", pair.publicKey));
                expect(await refusal(() => subtle.exportKey("pkcs8", pair.privateKey))).to.not.be.null;
                return new Computer(pair, site.ed25519Multikey(raw));
            }

            async sign(bytes: Uint8Array): Promise<string> {
                const { subtle } = crypto.webcrypto as any;
                return site.proofValue(new Uint8Array(await subtle.sign("Ed25519", this.pair.privateKey, bytes)));
            }

            /** What the QR code holds. */
            qr(exp = now() + 300): string {
                return site.deviceLink(
                    site.deviceString(
                        this.key, this.enc.multikey(), this.r, this.codes.commit, exp, "Firefox on a laptop", store.url,
                    ),
                );
            }

            /** Reads the ticket, claims the offer and answers the code this screen shows. */
            async claim(canKeepMaster = false): Promise<string> {
                const address = site.preInboxAddress(this.key, this.r);
                const path = `/v1/inbox/pre/${address}`;
                const auth = {
                    address, sign: this.key, store: (await page()).head.store,
                    method: "GET", path, nonce: site.newR(), expires: now() + 60,
                };
                const header = site.preInboxHeader(auth, await this.sign(site.preInboxBytes(auth)));
                const read = await send("GET", path, undefined, { "X-Coasys-Inbox": header });
                expect(read.status, JSON.stringify(read.body)).to.equal(200);
                const payload = site.openMessage(this.enc, address, this.r, read.body[0].sealed);
                expect(site.ticketScid(payload)).to.equal(scid());
                const chain = site.KelChain.fold((await page()).events);
                const { kind, ticket } = site.checkMessage(payload, this.key, chain, now());
                expect(kind).to.equal("claim-offer");
                const encKey = this.enc.multikey();
                const coSig = await this.sign(site.claimBytes(ticket, this.key, encKey, canKeepMaster));
                const reveal = this.codes.revealFor(ticket.offerId);
                const claim = site.claim(ticket, this.key, encKey, canKeepMaster, "Firefox on a laptop", coSig, reveal);
                const posted = await send("POST", `/v1/offers/${scid()}/${ticket.offerId}/claim`, JSON.stringify(claim));
                expect(posted.status, JSON.stringify(posted.body)).to.equal(201);
                return site.matchCode(ticket.scid, ticket.offerId, this.key, this.r, reveal);
            }

            /** A statement of this key, as the page signs it. */
            async statement(purpose: "login" | "renew", extra: Record<string, unknown>) {
                const challenge = await node.client.agent.sessionChallenge();
                const body = {
                    v: 1, purpose, scid: did, key: this.key, executor: challenge.executor,
                    audience: baseUrl(node.ports[0]), challenge: challenge.challenge,
                    client: { kind: "web", origin: APP_ORIGIN }, ...extra, issuedAt: now(),
                };
                return site.signedStatement(body, await this.sign(site.statementBytes(body)));
            }

            async login() {
                const { verifier, challenge } = pkce();
                const proof = await this.statement("login", {
                    codeChallenge: challenge, app: { appId: APP_ID, capabilities: CAPABILITIES },
                });
                const { code } = await node.client.agent.loginWithKeyForWeb(proof, APP);
                return node.client.agent.redeemCode(code, verifier);
            }
        }

        /** The phone's page: a store request signed by the master key. */
        async function phoneSends(method: string, path: string) {
            const { events, head } = await page();
            const header = site.signStoreRequest(master, events, head.store, method, path, new Uint8Array(), now());
            return send(method, path, undefined, { "X-Coasys-Request": header });
        }

        /** The phone's page scans `qr`: the link, its offer and ticket at the store. */
        async function scan(qr: string) {
            const { events, head } = await page();
            const link = site.BrowserLink.open(master, events, qr, store.url, head.store, now(), "sign-in");
            const { signedOffer, inboxPath, inboxBody, inboxHeader } = link.requests();
            const offered = await send("POST", `/v1/offers/${scid()}`, JSON.stringify(signedOffer));
            expect(offered.status, JSON.stringify(offered.body)).to.be.below(300);
            const put = await send("PUT", inboxPath, inboxBody, { "X-Coasys-Request": inboxHeader });
            expect(put.status, JSON.stringify(put.body)).to.be.below(300);
            return link;
        }

        async function claimView(link: any) {
            const { body } = await phoneSends("GET", `/v1/offers/${scid()}`);
            return body.find((l: any) => l.offer.offer.offerId === link.offerId).state.claim;
        }

        async function publish(event: unknown) {
            const answer = await send("POST", `/v1/logs/${scid()}/events`, JSON.stringify({ events: [event] }));
            expect(answer.status, JSON.stringify(answer.body)).to.be.below(300);
        }

        const reasonOf = (call: () => unknown): string | undefined => {
            try {
                call();
            } catch (e: any) {
                return e.reason;
            }
            return undefined;
        };

        let computer: Computer;

        it("adds the computer's key once the phone has the typed code", async () => {
            computer = await Computer.create();
            const link = await scan(computer.qr());
            const code = await computer.claim();
            const view = await claimView(link);
            const seen = link.checkClaim(view, now());
            expect(seen).to.deep.equal({
                deviceKey: computer.key, encKey: computer.enc.multikey(), canKeepMaster: false, hint: "Firefox on a laptop",
            });
            await publish(link.approve(master, (await page()).events, view, code.toLowerCase(), now()));
            const chain = site.KelChain.fold((await page()).events);
            expect(chain.deviceKeyId(computer.key)).to.equal("d2");
            expect(reasonOf(() => link.approve(master, [], view, code, now()))).to.equal("Ended");
        });

        it("opens and renews a web session with the computer's own key, never the operator's", async () => {
            const session = await computer.login();
            expect(session.role).to.equal("app");
            const client = new Ad4mClient(baseUrl(node.ports[0]), session.token);
            const info = await client.agent.currentSession();
            expect(info.keyId).to.equal("d2");
            expect(info.scid).to.equal(did);
            const renewed = await client.agent.renewSession(await computer.statement("renew", { grant: session.grantId }));
            expect(renewed.token).to.be.a("string").that.is.not.empty;
        });

        it("gives the computer's page no bytes to sign for a native statement", async () => {
            expect(await refusal(() => computer.statement("login", { client: { kind: "native" } }))).to.not.be.null;
        });

        // A page that ignores the package signs the bytes itself: `coasys:session` over the
        // statement, in canonical JSON (the members below are sorted).
        it("refuses a native login by a sign-in key at the executor", async () => {
            const { challenge, executor } = await node.client.agent.sessionChallenge();
            const audience = baseUrl(node.ports[0]);
            const body = {
                audience, challenge, client: { kind: "native" }, domain: "coasys:session", executor,
                issuedAt: now(), key: computer.key, purpose: "login", scid: did, v: 1,
            };
            const sig = await computer.sign(new TextEncoder().encode(JSON.stringify(body)));
            const { domain: _, ...statement } = body;
            const refused = await refusal(() => node.client.agent.loginWithKey(
                { statement, sig } as any, { ...APP, capabilities: CAPABILITIES } as any,
            ));
            expect(refused).to.not.be.null;
            expect(refused).to.match(/403: key$/);
        });

        it("adds nothing for a forwarded code, a wrong code or an expired one", async () => {
            const { events } = await page();
            const attacker = await Computer.create();
            expect(reasonOf(() => site.BrowserLink.open(master, events, attacker.qr(now() - 1), store.url, "did:key:z", now(), "sign-in")))
                .to.equal("Expired");
            const link = await scan(attacker.qr());
            const code = await attacker.claim();
            const view = await claimView(link);
            // The phone's page is told no code: the person has only what the other screen shows.
            expect(JSON.stringify(link.checkClaim(view, now()))).to.not.contain(code);
            const wrong = code === "AAA AAA" ? "BBB BBB" : "AAA AAA";
            expect(reasonOf(() => link.approve(master, events, view, wrong, now()))).to.equal("WrongCode");
            expect(reasonOf(() => link.approve(master, events, view, code, now()))).to.equal("Ended");
            const cancelled = await phoneSends("DELETE", `/v1/offers/${scid()}/${link.offerId}`);
            expect(cancelled.status).to.be.below(300);

            const late = await scan((await Computer.create()).qr());
            expect(reasonOf(() => late.approve(master, events, view, code, late.expires))).to.equal("Expired");
            await phoneSends("DELETE", `/v1/offers/${scid()}/${late.offerId}`);
            expect((await page()).events).to.have.length(events.length);
        });

        it("refuses a browser that asks to keep the master key", async () => {
            const asking = await Computer.create();
            const link = await scan(asking.qr());
            const code = await asking.claim(true);
            const view = await claimView(link);
            expect(reasonOf(() => link.checkClaim(view, now()))).to.equal("AsksForMaster");
            const { events } = await page();
            expect(reasonOf(() => link.approve(master, events, view, code, now()))).to.equal("AsksForMaster");
            await phoneSends("DELETE", `/v1/offers/${scid()}/${link.offerId}`);
        });

        it("ends the computer's access when the phone revokes its key", async () => {
            const session = await computer.login();
            const client = new Ad4mClient(baseUrl(node.ports[0]), session.token);
            expect((await client.agent.currentSession()).keyId).to.equal("d2");
            await publish(site.signRevoke(master, (await page()).events, ["d2"]));
            expect(site.KelChain.fold((await page()).events).deviceKeyId(computer.key)).to.equal(undefined);
            // The next login makes the executor read the log: it is refused, and the open session ends.
            expect(await refusal(() => computer.login())).to.not.be.null;
            let ended: string | null = null;
            for (let i = 0; i < 50 && ended === null; i++) {
                ended = await refusal(() => new Ad4mClient(baseUrl(node.ports[0]), session.token).agent.currentSession());
                if (ended === null) await new Promise((r) => setTimeout(r, 200));
            }
            expect(ended).to.not.be.null;
        });
    });
});
