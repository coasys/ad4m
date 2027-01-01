import path from "path";
import fs from "fs-extra";
import http from "http";
import crypto from "crypto";
import { execFileSync } from "child_process";
import { ChildProcess } from "node:child_process";
import { fileURLToPath } from "url";
import { Ad4mClient, RpcError } from "@coasys/ad4m";
import * as chai from "chai";
import chaiAsPromised from "chai-as-promised";
import { baseUrl, gracefulShutdown, pollUntil, runHcLocalServices, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";
import { TenantFactory } from "../helpers/tenants";
import { buildIdentityTools, Holder, IdentityStore } from "../helpers/identity";
import { VouchingService } from "../helpers/vouch";

const expect = chai.expect;
chai.use(chaiAsPromised);

const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);

/**
 * AD4M hosting billed in HoloFuel (HF) on a private Unyt network:
 *
 *   host executor (progenitor, multi-user, paid hosting)  --proposal-->  payer executor
 *   payer executor                                         --commit-->   host executor
 *   host executor accepts, settles in its 30 s poll, credits the hosted user
 *
 * Everything is local and real: the bundled alliance DNA, a `kitsune2-bootstrap-srv`, a
 * joining-service signer of our own (`ad4m unyt testnet-signer`/`testnet-provision`), and a
 * stub of the hc-auth `/now` endpoint. The identity services are the test vouching service:
 * the host and payer hold vouched Coasys IDs, and its `POST /api/unyt/join` answers each
 * executor's membrane-carrying request with the `testnet-provision` of the posted agent key.
 */

const HOST_ADMIN = "unyt-billing-host-admin";
const PAYER_ADMIN = "unyt-billing-payer-admin";
const SEED = `ad4m-unyt-billing-${crypto.randomBytes(6).toString("hex")}`;
const PAYMENT = "5";
/** The host's tracked-payment poll runs every 30 s; settlement may need two. */
const SETTLE_TIMEOUT_MS = 150_000;

function adBinary(): string {
    if (process.env.AD4M_PATH) return path.resolve(process.env.AD4M_PATH);
    return path.resolve(__dirname, "..", "..", "..", "target", "release", "ad4m");
}

/** The hc-auth endpoint of the Unyt joining service: `GET /now` is 32 random bytes, base64url. */
async function startAuthStub(port: number): Promise<http.Server> {
    const server = http.createServer((req, res) => {
        if (req.url === "/now") {
            res.writeHead(200, { "content-type": "text/plain" });
            res.end(crypto.randomBytes(32).toString("base64url"));
        } else {
            res.writeHead(404).end();
        }
    });
    await new Promise<void>((resolve) => server.listen(port, "127.0.0.1", resolve));
    return server;
}

describe("AD4M hosting billed in HoloFuel on a private Unyt network", function () {
    this.timeout(1_200_000);

    const dir = path.join(__dirname, "..", "tst-tmp", "unyt-billing");
    const seedPath = path.join(dir, "seed.json");
    const signerKeyFile = path.join(dir, "signer.key");
    let authServer: http.Server;
    let services: { process: ChildProcess; proxyUrl: string | null; bootstrapUrl: string | null; relayUrl: string | null };
    let ports: number[] = [];
    let hostApiPort: number;
    let hostProcess: ChildProcess;
    let payerProcess: ChildProcess;
    let host: Ad4mClient;
    let payer: Ad4mClient;
    let hostKey: string;
    let payerKey: string;
    let user: Ad4mClient;
    let userDid: string;
    let tenants: TenantFactory;
    let vouching: VouchingService;
    let store: IdentityStore;

    /** Signs the provision of `agentKey` and returns it; the progenitor is the host's key. */
    function provisionFor(agentKey: string, name: string): Record<string, unknown> {
        const out = path.join(dir, `${name}-provision.json`);
        fs.rmSync(out, { force: true });
        execFileSync(adBinary(), [
            "unyt", "testnet-provision",
            "--key-file", signerKeyFile, "--seed", SEED,
            "--progenitor", hostKey, "--agent-key", agentKey, "--out", out,
        ], { encoding: "utf8" });
        return JSON.parse(fs.readFileSync(out, "utf8"));
    }

    async function joined(client: Ad4mClient) {
        await pollUntil(async () => {
            const status = await client.runtime.unytStatus();
            if (status.installError) throw new Error(`Unyt install failed: ${status.installError}`);
            return !!status.dnaHash && status.dnaHash === status.expectedDnaHash;
        }, { timeoutMs: 180_000, intervalMs: 500, label: "alliance DNA installed" });
    }

    /** A vouched Coasys ID for the main agent of the executor at `port`: its writes to the identity services carry a membrane header. */
    async function createCoasysId(port: number, credential: string) {
        const holder = new Holder();
        try {
            await holder.send({ cmd: "connect", url: baseUrl(port), token: credential });
            await holder.send({ cmd: "create", vouch: vouching.token() });
        } finally {
            await holder.stop();
        }
    }

    before(async () => {
        const [hostApi, hostAdmin, hostApp, payerApi, payerAdmin, payerApp, authPort, storePort] = await getFreePorts(8);
        hostApiPort = hostApi;
        ports = [hostApi, hostAdmin, hostApp, payerApi, payerAdmin, payerApp, authPort, storePort];
        registerPorts(ports);
        fs.rmSync(dir, { recursive: true, force: true });
        fs.mkdirSync(dir, { recursive: true });

        buildIdentityTools();
        vouching = await VouchingService.start();
        // The hosted tenant is minted without a vouch.
        store = await IdentityStore.start(path.join(dir, "identity-store"), storePort, {
            ...vouching.storeEnv(),
            VOUCH_REQUIRED: "false",
        });
        const seed = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
        fs.writeFileSync(seedPath, JSON.stringify({ ...seed, identityServices: vouching.url }));

        authServer = await startAuthStub(authPort);
        services = await runHcLocalServices();
        const signer = execFileSync(adBinary(), ["unyt", "testnet-signer", "--key-file", signerKeyFile], { encoding: "utf8" }).trim();
        expect(signer).to.match(/^uhCAk/);

        tenants = TenantFactory.over("unyt-billing", store);
        const env = {
            ...tenants.executorEnv(),
            AD4M_UNYT_TRUSTED_SIGNERS: signer,
            AD4M_UNYT_BOOTSTRAP_URL: services.bootstrapUrl!,
            AD4M_UNYT_RELAY_URL: services.relayUrl ?? services.bootstrapUrl!,
            AD4M_UNYT_AUTH_URL: `http://127.0.0.1:${authPort}`,
        };
        const start = (name: string, api: number, admin: number, app: number, credential: string) =>
            startExecutor(
                path.join(dir, name), seedPath, api, admin, app, false, credential,
                services.proxyUrl!, services.bootstrapUrl!, services.relayUrl ?? undefined,
                false, undefined, false, true, true, env, [], undefined, path.join(dir, `${name}.log`),
            );
        hostProcess = await start("host", hostApi, hostAdmin, hostApp, HOST_ADMIN);
        payerProcess = await start("payer", payerApi, payerAdmin, payerApp, PAYER_ADMIN);
        host = new Ad4mClient(baseUrl(hostApi), HOST_ADMIN);
        payer = new Ad4mClient(baseUrl(payerApi), PAYER_ADMIN);
        await host.agent.generate("passphrase");
        await payer.agent.generate("passphrase");
        await createCoasysId(hostApi, HOST_ADMIN);
        await createCoasysId(payerApi, PAYER_ADMIN);
    });

    after(async () => {
        await gracefulShutdown(hostProcess, "host executor");
        await gracefulShutdown(payerProcess, "payer executor");
        await gracefulShutdown(services?.process, "local services");
        await tenants?.stop();
        await store?.stop();
        await vouching?.stop();
        await new Promise<void>((resolve) => (authServer ? authServer.close(() => resolve()) : resolve()));
        deregisterPorts(ports);
    });

    describe("the private network", () => {
        it("has identity services that refuse a join whose body the agent key did not sign", async () => {
            vouching.unytJoin = () => { throw new Error("an unsigned join gets no provision"); };
            const agentKey = await host.runtime.unytAgentKey();
            const body = JSON.stringify({ agentKey, email: "host@example.com", did: "did:scid:x", audience: vouching.url, issuedAt: Math.floor(Date.now() / 1000) });
            const answer = await fetch(`${vouching.url}/api/unyt/join`, {
                method: "POST",
                headers: { "content-type": "application/json", "x-coasys-membrane": "m", "x-unyt-agent-signature": crypto.randomBytes(64).toString("base64url") },
                body,
            });
            expect(answer.status).to.equal(403);
            const refusal = await answer.json();
            expect(refusal.error.code).to.equal("agent-signature-invalid");
            expect(refusal.error.message).to.match(/^signature: does not verify/);
            expect(vouching.unytJoins).to.deep.equal([]);
        });

        it("answers a membrane refusal of identity services with 403, not 401, and keeps the session", async () => {
            vouching.unytJoin = () => { throw new Error("a refused join gets no provision"); };
            const refusal = vouching.refuseNextUnytJoin(401, "membrane-invalid", "signature: the membrane does not verify");
            const rejection = await host.runtime.unytJoin("host@example.com")
                .then(() => { throw new Error("A refused join must fail"); }, (error) => error);
            expect(vouching.unytRefusalPending, "the request reached identity services").to.equal(false);
            expect(rejection).to.be.instanceOf(RpcError);
            // A 401 would tell the SDK its session ended, and it would close the socket.
            expect(rejection.status).to.equal(403);
            expect(rejection.data).to.deep.equal({ code: "membrane-invalid", correlationId: refusal.correlationId });
            expect(rejection.message).to.match(/refused the main agent's membrane/);
            expect(vouching.unytJoins).to.deep.equal([]);
            // The same client still answers: its session stayed open.
            expect(await host.runtime.unytAgentKey()).to.match(/^uhCAk/);
            expect((await host.runtime.info()).isInitialized).to.equal(true);
        });

        it("joins the host as progenitor and the payer to the same seed", async () => {
            hostKey = await host.runtime.unytAgentKey();
            payerKey = await payer.runtime.unytAgentKey();
            expect(hostKey).to.match(/^uhCAk/);
            expect(payerKey).to.match(/^uhCAk/).and.not.equal(hostKey);

            const names: Record<string, string> = { [hostKey]: "host", [payerKey]: "payer" };
            vouching.unytJoin = ({ agentKey }) => provisionFor(agentKey, names[agentKey] ?? "unknown");
            const hostJoin = await host.runtime.unytJoin("host@example.com");
            const payerJoin = await payer.runtime.unytJoin("payer@example.com");
            // Each executor asked the identity services for its own key, with its membrane, for its
            // own identity, and signed the body with that key: the service took only verified requests.
            const hostDid = (await host.identity.status()).did;
            const payerDid = (await payer.identity.status()).did;
            expect(hostDid).to.match(/^did:scid:/);
            expect(payerDid).to.match(/^did:scid:/).and.not.equal(hostDid);
            expect(vouching.unytJoins.map(({ agentKey, email, did, audience }) => [agentKey, email, did, audience])).to.deep.equal([
                [hostKey, "host@example.com", hostDid, vouching.url],
                [payerKey, "payer@example.com", payerDid, vouching.url],
            ]);
            expect(hostJoin.networkSeed).to.equal(SEED);
            expect(payerJoin.dnaHash).to.equal(hostJoin.dnaHash);
            await Promise.all([joined(host), joined(payer)]);
        });

        it("sees each other as peers", async () => {
            for (const [name, client] of [["host", host], ["payer", payer]] as const) {
                await pollUntil(async () => ((await client.runtime.unytStatus()).peers ?? 0) >= 1, {
                    timeoutMs: 180_000, intervalMs: 500, label: `${name} has a peer`,
                });
            }
        });

        it("has the progenitor create the global definition and the HF unit", async () => {
            const done = (await host.runtime.unytInitializeNetwork()) as { globalDefinition: unknown; units: Array<{ unit_symbol: string }> };
            expect(done.units.map((u) => u.unit_symbol)).to.include("HF");
            // Repeating changes nothing: the definition is not written twice.
            const again = (await host.runtime.unytInitializeNetwork()) as { globalDefinition: unknown };
            expect(again.globalDefinition).to.equal(null);
        });

        it("lets the payer see the network's HF wallet", async () => {
            await pollUntil(async () => {
                try {
                    await payer.runtime.unytWalletBalance();
                    return true;
                } catch {
                    return false;
                }
            }, { timeoutMs: 180_000, intervalMs: 1000, label: "payer reads its HF ledger" });
        });
    });

    describe("hosting", () => {
        before(async () => {
            expect(await host.runtime.setMultiUserEnabled(true)).to.equal(true);
            const tenant = await tenants.mint({ admin: host, port: hostApiPort }, "hosted");
            user = tenant.client;
            userDid = tenant.did;
        });

        it("writes for a hosted user while hosting is free", async () => {
            expect(await host.runtime.setFreeHostingEnabled(true)).to.equal(true);
            const id = await user.perspective.add("free");
            const link = await user.perspective.addLink(id.uuid, { source: "ad4m://a", target: "ad4m://b" });
            expect(link.data.target).to.equal("ad4m://b");
        });

        it("refuses a write of a user without credits once hosting is paid", async () => {
            expect(await host.runtime.setFreeHostingEnabled(false)).to.equal(false);
            const id = (await user.perspective.all())[0];
            // The public callback fires on the real executor's refusal, once per refused call,
            // and not after it is unsubscribed.
            const seen: RpcError[] = [];
            const off = user.onInsufficientCredits((e) => seen.push(e));
            const rejection = await user.perspective.addLink(id.uuid, { source: "ad4m://a", target: "ad4m://c" })
                .then(() => { throw new Error("An unpaid write must fail"); }, (error) => error);
            expect(rejection).to.be.instanceOf(RpcError);
            expect(rejection.status).to.equal(403);
            expect(rejection.message).to.match(/Insufficient compute credits/);
            expect(seen).to.have.length(1);
            expect(seen[0], "callback receives the rejection's RpcError").to.equal(rejection);
            off();
            await expect(user.perspective.addLink(id.uuid, { source: "ad4m://a", target: "ad4m://d" }))
                .to.be.rejectedWith(/Insufficient compute credits/);
            expect(seen, "no callback after unsubscribe").to.have.length(1);
        });

        it("refuses payment requests that cannot be made", async () => {
            await expect(user.agent.requestPayment(PAYMENT)).to.be.rejectedWith(/Set your HoloFuel wallet address/);
            expect(await user.agent.setHotWalletAddress(` ${payerKey} `)).to.equal(true);
            for (const bad of ["0", "-1", "oops", "1e3", "0.0000001", "1.1234567"]) {
                await expect(user.agent.requestPayment(bad), bad).to.be.rejectedWith(/positive decimal/);
            }
            // The wizard reads what was set.
            const info = await user.agent.hostingUserInfo();
            expect(info.hotWalletAddress).to.equal(payerKey);
        });

        it("refuses a payment request while hosting is free", async () => {
            expect(await host.runtime.setFreeHostingEnabled(true)).to.equal(true);
            await expect(user.agent.requestPayment(PAYMENT)).to.be.rejectedWith(/free access/);
            expect(await host.runtime.setFreeHostingEnabled(false)).to.equal(false);
        });
    });

    describe("a payment in HoloFuel", () => {
        let proposal: string;

        const credits = async () => Number((await user.agent.hostingUserInfo()).remainingCredits);

        it("is proposed by the host to the wallet of the user", async () => {
            const before = await credits();
            expect(before).to.equal(0);
            const result = await user.agent.requestPayment(PAYMENT);
            expect(result.success).to.equal(true);
            expect(result.amountHOT).to.equal(PAYMENT);
            // Equivalent spellings reuse the same tracked payment, not a second invoice.
            const retry = await user.agent.requestPayment("005.000");
            expect(retry).to.deep.equal(result);
        });

        it("is listed by the payer and committed to", async () => {
            let found: any;
            await pollUntil(async () => {
                const proposals = (await payer.runtime.unytIncomingProposals()) as any[];
                found = proposals.find((p) => p.amount && Number(Object.values(p.amount)[0]) === Number(PAYMENT));
                return !!found;
            }, { timeoutMs: 180_000, intervalMs: 1000, label: "the payer sees the host's proposal" });
            proposal = found.id;
            expect(proposal).to.match(/^uhCkk/);
            // The payer's cell may not have fetched the global definition yet: commit until it has.
            let commitment = "";
            await pollUntil(async () => {
                try {
                    commitment = await payer.runtime.unytCommit(proposal);
                    return true;
                } catch (e: any) {
                    if (String(e?.message ?? e).includes("No Global Definition found")) return false;
                    throw e;
                }
            }, { timeoutMs: 180_000, intervalMs: 1000, label: "the payer's cell sees the global definition" });
            expect(commitment).to.match(/^uhCkk/);
        });

        it("is accepted and settled by the host, which credits the user once", async () => {
            await pollUntil(async () => (await credits()) === Number(PAYMENT), {
                timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the user's credits rise by the payment",
            });
            // The proposal is answered: it no longer waits for the payer.
            const left = (await payer.runtime.unytIncomingProposals()) as any[];
            expect(left.map((p) => p.id)).to.not.include(proposal);
        });

        it("lets the user write again", async () => {
            const id = (await user.perspective.all())[0];
            const link = await user.perspective.addLink(id.uuid, { source: "ad4m://a", target: "ad4m://paid" });
            expect(link.data.target).to.equal("ad4m://paid");
        });

        it("is not credited a second time", async () => {
            // A second settlement pass over the same payment must not credit again: a fresh,
            // different payment goes through the whole path and lands exactly once on top.
            const again = await user.agent.requestPayment("1");
            expect(again.success).to.equal(true);
            // Free hosting stops every charge, so the balance moves only by settlements and
            // the credit can be checked exactly. Settlement itself is not gated by it.
            expect(await host.runtime.setFreeHostingEnabled(true)).to.equal(true);
            // The user's public view reports "unlimited" while hosting is free.
            // Operator statistics retain the actual numeric stored balance.
            const unchargedCredits = async () => Number(
                (await host.runtime.listUsers()).find((account) => account.did === userDid)!.remainingCredits,
            );
            const before = await unchargedCredits();
            try {
                let second: any;
                await pollUntil(async () => {
                    second = ((await payer.runtime.unytIncomingProposals()) as any[]).find((p) => p.id !== proposal);
                    return !!second;
                }, { timeoutMs: 180_000, intervalMs: 1000, label: "the payer sees the second proposal" });
                await pollUntil(async () => {
                    try {
                        await payer.runtime.unytCommit(second.id);
                        return true;
                    } catch (e: any) {
                        if (String(e?.message ?? e).includes("No Global Definition found")) return false;
                        throw e;
                    }
                }, { timeoutMs: 180_000, intervalMs: 1000, label: "the second commit goes through" });
                await pollUntil(async () => (await unchargedCredits()) > before, {
                    timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the second payment credits",
                });
                expect(await unchargedCredits()).to.equal(before + 1);
                // Inspect the durable exactly-once guard after settlement has signalled
                // completion through the balance; do not infer a second poll from a sleep.
                const ledgerFile = path.join(dir, "settlement-ledger.json");
                expect(await host.runtime.exportDb(ledgerFile)).to.equal(true);
                const ledger = JSON.parse(fs.readFileSync(ledgerFile, "utf8"));
                for (const hash of [proposal, second.id]) {
                    const rows = ledger.unyt_settlements.filter((row: any) =>
                        row.id === `${row.network_id}:${hash}`);
                    expect(rows, `one settlement row for ${hash}`).to.have.length(1);
                    expect(rows[0].status).to.equal("settled");
                }
            } finally {
                expect(await host.runtime.setFreeHostingEnabled(false)).to.equal(false);
            }
        });
    });
});
