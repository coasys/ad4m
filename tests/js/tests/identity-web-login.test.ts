/**
 * A web login end to end (Coasys Connect): a page signs in with the person's browser key, the
 * executor answers a one-time code, and the page redeems it with its PKCE verifier. One executor
 * with no Holochain, a real identity-store this suite starts, and the centralized agent language.
 * No app registry is read: a web login never gets the operator role.
 *
 * The person's identity is made by the identity-client holder on the executor. The browser key
 * lives here, in JS, as in the Connect frame: it claims the holder's offer at the store with its
 * own co-signature, the holder confirms it as a `browser` device, and every statement is signed
 * here with that key. Nothing in the test asks the executor to sign.
 *
 * Needs `pnpm run prepare-test-local` first (the centralized agent language).
 */
import WS from "ws";
import { expect } from "chai";
import crypto from "crypto";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, pollUntil, quitExecutor, startExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { buildIdentityTools, Holder, IdentityStore } from "../helpers/identity";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const SEED_PATH = path.join(TEST_DIR, "identityWebLoginBootstrapSeed.json");

const APP_ID = "web-login-test-app";
const APP_ORIGIN = "https://app.example";
const OTHER_ORIGIN = "https://other.example";
const APP = {
    appName: "web login test",
    appDesc: "a page signed in with its browser key",
    appDomain: "app.example",
};
/** What the page asks for: signed inside the statement, the grant is exactly this. */
const CAPABILITIES = [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }];

const B58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

function b58encode(bytes: Uint8Array): string {
    let n = BigInt("0x" + Buffer.from(bytes).toString("hex") || "0");
    let out = "";
    while (n > 0n) {
        out = B58[Number(n % 58n)] + out;
        n /= 58n;
    }
    for (const byte of bytes) {
        if (byte !== 0) break;
        out = "1" + out;
    }
    return out;
}

function b58decode(text: string): Buffer {
    let n = 0n;
    for (const c of text) n = n * 58n + BigInt(B58.indexOf(c));
    let hex = n.toString(16);
    if (hex.length % 2) hex = "0" + hex;
    const zeros = text.length - text.replace(/^1+/, "").length;
    return Buffer.concat([Buffer.alloc(zeros), n === 0n ? Buffer.alloc(0) : Buffer.from(hex, "hex")]);
}

/** JSON Canonicalization Scheme for what this suite signs: objects, arrays, strings, integers, booleans. */
function jcs(value: unknown): string {
    if (Array.isArray(value)) return `[${value.map(jcs).join(",")}]`;
    if (value && typeof value === "object") {
        const entries = Object.entries(value as Record<string, unknown>)
            .filter(([, v]) => v !== undefined)
            .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
        return `{${entries.map(([k, v]) => `${JSON.stringify(k)}:${jcs(v)}`).join(",")}}`;
    }
    return JSON.stringify(value);
}

function rawPublic(key: crypto.KeyObject): Buffer {
    return Buffer.from(key.export({ format: "jwk" }).x!, "base64url");
}

function multikey(prefix: number[], key: crypto.KeyObject): string {
    return "z" + b58encode(Buffer.concat([Buffer.from(prefix), rawPublic(key)]));
}

/** A browser's device key: Ed25519 to sign, X25519 for the identity's sealed messages. */
class BrowserKey {
    private readonly signer = crypto.generateKeyPairSync("ed25519");
    private readonly enc = crypto.generateKeyPairSync("x25519");
    readonly key = multikey([0xed, 0x01], this.signer.publicKey);
    readonly encKey = multikey([0xec, 0x01], this.enc.publicKey);

    /** `signing_bytes(domain, value)`: JCS of the value with the domain member, signed as a proof value. */
    sign(domain: string, value: Record<string, unknown>): string {
        const bytes = Buffer.from(jcs({ ...value, domain }));
        return "z" + b58encode(crypto.sign(null, bytes, this.signer.privateKey));
    }
}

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

describe("Identity: web login with the browser key (code, PKCE verifier, origin)", function () {
    this.timeout(600_000);

    let store: IdentityStore;
    let holder: Holder;
    let node: { dataPath: string; ports: number[]; process: ChildProcess | null; client: Ad4mClient };
    let did = "";
    const browser = new BrowserKey();

    /** The browser key's statement of `purpose` for a page at `origin`, signed here. */
    async function statement(
        purpose: "login" | "renew",
        origin: string,
        extra: { codeChallenge?: string; grant?: string; app?: { appId: string; capabilities: unknown[] } },
    ) {
        const challenge = await node.client.agent.sessionChallenge();
        const body = {
            v: 1,
            purpose,
            scid: did,
            key: browser.key,
            executor: challenge.executor,
            audience: baseUrl(node.ports[0]),
            challenge: challenge.challenge,
            client: { kind: "web", origin },
            ...extra,
            issuedAt: Math.floor(Date.now() / 1000),
        };
        return { statement: body, sig: browser.sign("coasys:session", body) } as any;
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
        const seed = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
        seed.agentLanguage = fs
            .readFileSync(path.join(__dirname, "..", "scripts", "centralized-agent-language-hash"), "utf8")
            .trim();
        if (!seed.agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
        fs.writeFileSync(SEED_PATH, JSON.stringify(seed));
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
        did = (await holder.send({ cmd: "create" })).did;
    });

    after(async () => {
        await holder?.stop();
        if (node?.process) await quitExecutor(node.process, node.ports[0]);
        if (node) deregisterPorts(node.ports);
        await store?.stop();
        if (store) deregisterPorts([store.port]);
    });

    it("links a browser key held in JS: it claims the holder's offer, the holder lists it as a browser", async () => {
        const opened = await holder.send({ cmd: "open", did, store: store.url });
        const offer = JSON.parse(
            b58decode(opened.offerString.slice(opened.offerString.indexOf("coasys:offer:1:") + "coasys:offer:1:".length)).toString(),
        );
        const claim = {
            offerId: offer.offerId,
            s: offer.s,
            deviceKey: browser.key,
            encKey: browser.encKey,
            coSig: "",
        };
        claim.coSig = browser.sign("coasys:claim", {
            scid: offer.scid,
            offerId: offer.offerId,
            deviceKey: browser.key,
            encKey: browser.encKey,
            canKeepMaster: false,
        });
        const claimed = await fetch(`${offer.store}/v1/offers/${offer.scid}/${offer.offerId}/claim`, {
            method: "POST",
            headers: { "content-type": "application/json" },
            body: JSON.stringify(claim),
        });
        expect(claimed.status, await claimed.clone().text()).to.be.below(300);

        const seen = await holder.send({ cmd: "waitClaim" });
        expect(seen.deviceKey).to.equal(browser.key);
        const confirmed = await holder.send({ cmd: "confirm", name: "Browser", kind: "browser" });
        expect(confirmed.seq).to.equal(1);
        const page = await (await fetch(`${store.url}/v1/logs/${did.split(":").pop()}`)).json();
        expect(page.events).to.have.length(2);
    });

    it("answers a code, not a token, to a web statement", async () => {
        const answer = await login();
        expect(answer.code).to.be.a("string").that.is.not.empty;
        expect(answer).to.not.have.property("token");
        const now = Math.floor(Date.now() / 1000);
        expect(answer.expiresAt).to.be.within(now, now + 61);
    });

    it("redeems the code with the verifier: a working session of the browser key, once", async () => {
        const { code, verifier } = await login();
        const session = await node.client.agent.redeemCode(code, verifier);
        expect(session.token).to.be.a("string").that.is.not.empty;
        expect(session.scid).to.equal(did);
        expect(session.role).to.equal("app");

        const client = new Ad4mClient(baseUrl(node.ports[0]), session.token);
        const info = await client.agent.currentSession();
        expect(info.keyId).to.equal("d2");
        expect(info.scid).to.equal(did);
        expect(info.grantId).to.equal(session.grantId);
        expect((await client.identity.status()).did).to.equal(did);

        // The code is spent: a second redeem with the right verifier is refused.
        expect(await refusal(() => node.client.agent.redeemCode(code, verifier))).to.contain("code");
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

    it("never makes the web session the operator, on the executor the person operates", async () => {
        const { code, verifier } = await login();
        const session = await node.client.agent.redeemCode(code, verifier);
        const web = new Ad4mClient(baseUrl(node.ports[0]), session.token);

        // The session is an app's, with no operator source, though the identity is the executor's own.
        const info = await web.agent.currentSession();
        expect(info.role).to.equal("app");
        expect(info.role).to.not.equal("operator");
        expect(info.operatorSource).to.be.null;
        expect(info.scid).to.equal(did);

        // The operator-only calls refuse it with the admin rule, whatever its capabilities.
        expect(await refusal(() => web.host.createInvite(1, "from the web"))).to.match(/admin credential/i);
        expect(await refusal(() => web.host.setPolicy({ signup: "by_invite" }))).to.match(/admin credential/i);
        expect(await refusal(() => web.runtime.setMultiUserEnabled(true))).to.match(/admin credential/i);
        // The refusals changed nothing: this executor is still single-user, and no invite exists.
        expect(await node.client.runtime.multiUserEnabled()).to.equal(false);
        expect(await node.client.host.listInvites()).to.have.length(0);
        // The same calls work for the operator, so the refusals are the session's, not the method's.
        expect((await node.client.agent.currentSession()).role).to.equal("operator");
    });

    it("ends the web session, and refuses its renewal and a new login, once the browser key is removed", async () => {
        const { code, verifier } = await login();
        const session = await node.client.agent.redeemCode(code, verifier);
        const web = new Ad4mClient(baseUrl(node.ports[0]), session.token);
        expect((await web.agent.currentSession()).keyId).to.equal("d2");
        // Proofs prepared while the key is still listed, to be sent after it is removed.
        const renewal = await statement("renew", APP_ORIGIN, { grant: session.grantId });
        const another = await login();

        // The holder removes the browser device: it revokes d2 in the identity's key log.
        const revoked = await holder.send({ cmd: "revoke", did, keyIds: ["d2"] });
        expect(revoked.seq).to.equal(2);
        // The executor reads the log the revoke made: every grant bound to d2 ends.
        await node.client.identity.log(did, 0, true);
        await pollUntil(
            () => web.agent.currentSession().then(() => false, (e) => e?.status === 401),
            { timeoutMs: 15_000, intervalMs: 100, label: "the browser's session refused" },
        );
        expect(await refusal(() => web.perspective.all()), "a call with the revoked session").to.not.be.null;

        // The renewal prepared before the revoke is refused, and so is a code issued before it,
        // and a login the browser key signs now.
        expect(await refusal(() => web.agent.renewSession(renewal)), "the renewal").to.not.be.null;
        // The code still redeems (it only carries the grant), but the grant ended with the key: the
        // token it hands out opens nothing.
        const lateSession = await node.client.agent.redeemCode(another.code, another.verifier).catch(() => null);
        if (lateSession) {
            const lateWeb = new Ad4mClient(baseUrl(node.ports[0]), lateSession.token);
            expect(await refusal(() => lateWeb.perspective.all()), "a token of a code issued before the revoke").to.not.be.null;
            lateWeb.close();
        }
        const late = await statement("login", APP_ORIGIN, {
            codeChallenge: pkce().challenge,
            app: { appId: APP_ID, capabilities: CAPABILITIES },
        });
        expect(
            await refusal(() => node.client.agent.loginWithKeyForWeb(late, APP)),
            "a new login of the revoked key",
        ).to.not.be.null;
        // The executor's own key (d1) is not affected: it still speaks for the identity.
        expect((await node.client.identity.status()).did).to.equal(did);
    });
});
