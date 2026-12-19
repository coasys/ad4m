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
import { baseUrl, gracefulShutdown, pollUntil, resumeExecutor, runHcLocalServices, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";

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
 * stub of the hc-auth `/now` endpoint. Nothing is mocked.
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
    const seedPath = path.join(__dirname, "..", "bootstrapSeed.json");
    const signerKeyFile = path.join(dir, "signer.key");
    let authServer: http.Server;
    let services: { process: ChildProcess; proxyUrl: string | null; bootstrapUrl: string | null; relayUrl: string | null };
    let ports: number[] = [];
    let hostApiPort: number;
    /** Admin credential, API, Holochain admin and app ports of each executor, to start it again. */
    const nodes = {} as Record<"host" | "payer", { credential: string; api: number; admin: number; app: number }>;
    let executorEnv: Record<string, string>;
    let userToken: string;
    let restarts = 0;
    let hostProcess: ChildProcess;
    let payerProcess: ChildProcess;
    let host: Ad4mClient;
    let payer: Ad4mClient;
    let hostKey: string;
    let payerKey: string;
    let user: Ad4mClient;
    const email = "hosted@example.com";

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

    /** Every log the host executor wrote, from its first start and after each restart. */
    function executorLogs(name: "host" | "payer"): string {
        return fs.readdirSync(dir)
            .filter((file) => file.startsWith(`${name}`) && file.endsWith(".log"))
            .map((file) => fs.readFileSync(path.join(dir, file), "utf8"))
            .join("\n");
    }

    /** Stops `name`'s executor: SIGKILL is a crash, SIGTERM an orderly stop. */
    async function stopExecutor(name: "host" | "payer", signal: "SIGKILL" | "SIGTERM"): Promise<void> {
        const proc = name === "host" ? hostProcess : payerProcess;
        if (signal === "SIGTERM") {
            await gracefulShutdown(proc, `${name} executor`);
        } else {
            const closed = new Promise<void>((resolve) => proc.once("close", () => resolve()));
            proc.kill("SIGKILL");
            await closed;
        }
    }

    /**
     * Starts the stopped executor on its own data, unlocks its agent and waits until its Unyt
     * cell runs and sees a peer. `host` and `payer` (and `user` for the host) are new clients.
     */
    async function startAgain(name: "host" | "payer"): Promise<void> {
        const node = nodes[name];
        const proc = await resumeExecutor(
            path.join(dir, name), node.api, node.admin, node.app, node.credential,
            services.proxyUrl!, services.bootstrapUrl!, services.relayUrl ?? undefined, executorEnv,
            path.join(dir, `${name}-restart-${++restarts}.log`),
        );
        const client = new Ad4mClient(baseUrl(node.api), node.credential);
        if (name === "host") {
            hostProcess = proc;
            host = client;
            user = new Ad4mClient(baseUrl(node.api), userToken);
        } else {
            payerProcess = proc;
            payer = client;
        }
        await client.agent.unlock("passphrase");
        await joined(client);
        await pollUntil(async () => ((await client.runtime.unytStatus()).peers ?? 0) >= 1, {
            timeoutMs: 180_000, intervalMs: 500, label: `${name} has a peer after its restart`,
        });
    }

    /** The host's stored credits of a hosted user, a number whether hosting is free or not. */
    async function hostCredits(address: string = email): Promise<number> {
        return Number((await host.runtime.listUsers()).find((account) => account.email === address)!.remainingCredits);
    }

    /**
     * `call`, repeated while it fails with an error that matches `transient`, for up to 180 s. Any
     * other error fails the test at once (`pollUntil` would treat it as "not yet" and retry it).
     */
    async function retryingOn<T>(transient: RegExp, label: string, call: () => Promise<T>): Promise<T> {
        const deadline = Date.now() + 180_000;
        for (;;) {
            try {
                return await call();
            } catch (e: any) {
                if (!transient.test(String(e?.message ?? e)) || Date.now() > deadline) {
                    throw new Error(`${label}: ${e?.message ?? e}`);
                }
            }
            await new Promise((resolve) => setTimeout(resolve, 1000));
        }
    }

    /**
     * The user's payment request of `amount`. Just after an executor start the conductor can still
     * lack its relay URL ("Connection attempted before home relay URL is known" in the host's log),
     * which fails the proposal's DHT read; the executor refuses such a request before it writes
     * anything and answers with its plain "could not create the payment request" (or "still
     * syncing" before the network definition arrives), so only those are repeated.
     */
    async function requestPaymentWhenReachable(amount: string, asUser: Ad4mClient = user) {
        return retryingOn(
            /could not create the payment request|still syncing the Unyt currency network/,
            `the host proposes ${amount} HF`,
            () => asUser.agent.requestPayment(amount),
        );
    }

    /** The payer's incoming proposal of `amount` HF, once it is listed. */
    async function proposalOf(amount: string, who: Ad4mClient = payer): Promise<string> {
        let found: any;
        await pollUntil(async () => {
            const proposals = (await who.runtime.unytIncomingProposals()) as any[];
            found = proposals.find((p) => p.amount && Number(Object.values(p.amount)[0]) === Number(amount));
            return !!found;
        }, { timeoutMs: 180_000, intervalMs: 1000, label: `the payer sees the host's proposal of ${amount}` });
        return found.id;
    }

    /**
     * Commits the payer to `proposal`. Its cell may not have fetched the global definition yet, or
     * the proposal itself (`DepMissingFromDht`: the commitment's dependency has not reached its DHT
     * view); both pass once gossip arrives, so only those are repeated.
     */
    async function commitWhenReady(proposal: string, who: Ad4mClient = payer): Promise<string> {
        return retryingOn(/No Global Definition found|DepMissingFromDht/, "the payer commits", () =>
            who.runtime.unytCommit(proposal),
        );
    }

    /** The host's settlement rows of `proposal`: the durable exactly-once guard, read from an export. */
    async function settlementRows(proposal: string): Promise<any[]> {
        const ledgerFile = path.join(dir, "settlement-ledger.json");
        expect(await host.runtime.exportDb(ledgerFile)).to.equal(true);
        const ledger = JSON.parse(fs.readFileSync(ledgerFile, "utf8"));
        return ledger.unyt_settlements.filter((row: any) => row.id === `${row.network_id}:${proposal}`);
    }

    before(async () => {
        const [hostApi, hostAdmin, hostApp, payerApi, payerAdmin, payerApp, authPort] = await getFreePorts(7);
        hostApiPort = hostApi;
        ports = [hostApi, hostAdmin, hostApp, payerApi, payerAdmin, payerApp, authPort];
        registerPorts(ports);
        fs.rmSync(dir, { recursive: true, force: true });
        fs.mkdirSync(dir, { recursive: true });

        authServer = await startAuthStub(authPort);
        services = await runHcLocalServices();
        const signer = execFileSync(adBinary(), ["unyt", "testnet-signer", "--key-file", signerKeyFile], { encoding: "utf8" }).trim();
        expect(signer).to.match(/^uhCAk/);

        nodes.host = { credential: HOST_ADMIN, api: hostApi, admin: hostAdmin, app: hostApp };
        nodes.payer = { credential: PAYER_ADMIN, api: payerApi, admin: payerAdmin, app: payerApp };
        const env = executorEnv = {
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
    });

    after(async () => {
        await gracefulShutdown(hostProcess, "host executor");
        await gracefulShutdown(payerProcess, "payer executor");
        await gracefulShutdown(services?.process, "local services");
        await new Promise<void>((resolve) => (authServer ? authServer.close(() => resolve()) : resolve()));
        deregisterPorts(ports);
    });

    describe("the private network", () => {
        it("joins the host as progenitor and the payer to the same seed", async () => {
            hostKey = await host.runtime.unytAgentKey();
            payerKey = await payer.runtime.unytAgentKey();
            expect(hostKey).to.match(/^uhCAk/);
            expect(payerKey).to.match(/^uhCAk/).and.not.equal(hostKey);

            const hostJoin = await host.runtime.unytJoin(provisionFor(hostKey, "host"));
            const payerJoin = await payer.runtime.unytJoin(provisionFor(payerKey, "payer"));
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
            const created = await host.agent.createUser(email, "password123");
            expect(created.success, created.error).to.equal(true);
            const token = await host.agent.loginUser(email, "password123");
            userToken = token;
            user = new Ad4mClient(baseUrl(hostApiPort), token);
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
            proposal = await proposalOf(PAYMENT);
            expect(proposal).to.match(/^uhCkk/);
            expect(await commitWhenReady(proposal)).to.match(/^uhCkk/);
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
            const unchargedCredits = hostCredits;
            const before = await unchargedCredits();
            try {
                let second: any;
                await pollUntil(async () => {
                    second = ((await payer.runtime.unytIncomingProposals()) as any[]).find((p) => p.id !== proposal);
                    return !!second;
                }, { timeoutMs: 180_000, intervalMs: 1000, label: "the payer sees the second proposal" });
                await commitWhenReady(second.id);
                await pollUntil(async () => (await unchargedCredits()) > before, {
                    timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the second payment credits",
                });
                expect(await unchargedCredits()).to.equal(before + 1);
                // Inspect the durable exactly-once guard after settlement has signalled
                // completion through the balance; do not infer a second poll from a sleep.
                for (const hash of [proposal, second.id]) {
                    const rows = await settlementRows(hash);
                    expect(rows, `one settlement row for ${hash}`).to.have.length(1);
                    expect(rows[0].status).to.equal("settled");
                }
            } finally {
                expect(await host.runtime.setFreeHostingEnabled(false)).to.equal(false);
            }
        });
    });

    describe("a payment across an executor restart", () => {
        let crashed: string;

        /** The settlement is done once its row is `settled`, and the row is the only one. */
        async function expectSettledOnce(proposal: string) {
            const rows = await settlementRows(proposal);
            expect(rows, `one settlement row for ${proposal}`).to.have.length(1);
            expect(rows[0].status).to.equal("settled");
        }

        it("is credited once by a host that crashed with the payment open and restarted", async () => {
            const before = await hostCredits();
            expect((await user.agent.requestPayment("2")).success).to.equal(true);
            const proposal = await proposalOf("2");
            // The host dies with the proposal tracked and unanswered; the payer commits while it
            // is down, so the host's commitment signal is lost and only its restart can settle.
            await stopExecutor("host", "SIGKILL");
            expect(await commitWhenReady(proposal)).to.match(/^uhCkk/);
            await startAgain("host");
            // No read between the start and the settlement: the host's 30 s poll may settle the
            // payment before the test can look, so only the final count and the one row are checked.
            await pollUntil(async () => (await hostCredits()) > before, {
                timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the restarted host credits the payment",
            });
            expect(await hostCredits()).to.equal(before + 2);
            await expectSettledOnce(proposal);
            crashed = proposal;
            expect(((await payer.runtime.unytIncomingProposals()) as any[]).map((p) => p.id)).to.not.include(proposal);
        });

        it("is credited once when the host restarts again after the settlement", async () => {
            const before = await hostCredits();
            await stopExecutor("host", "SIGTERM");
            await startAgain("host");
            // The first poll after the start settles what is due again; the rows are the
            // exactly-once guard, and a new request after the restart still works end to end.
            expect(await hostCredits()).to.equal(before);
            expect((await requestPaymentWhenReachable("3")).success).to.equal(true);
            const proposal = await proposalOf("3");
            await commitWhenReady(proposal);
            await pollUntil(async () => (await hostCredits()) > before, {
                timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the payment after the restart credits",
            });
            expect(await hostCredits()).to.equal(before + 3);
            await expectSettledOnce(proposal);
            // The payment settled before the restart was not settled again.
            await expectSettledOnce(crashed);
        });

        it("is credited once when the payer restarts between the proposal and its commitment", async () => {
            const before = await hostCredits();
            expect((await requestPaymentWhenReachable("4")).success).to.equal(true);
            const proposal = await proposalOf("4");
            await stopExecutor("payer", "SIGTERM");
            await startAgain("payer");
            // The proposal is on the DHT: the restarted payer lists it and commits to it.
            expect(await proposalOf("4")).to.equal(proposal);
            expect(await commitWhenReady(proposal)).to.match(/^uhCkk/);
            await pollUntil(async () => (await hostCredits()) > before, {
                timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the payment credits after the payer's restart",
            });
            expect(await hostCredits()).to.equal(before + 4);
            await expectSettledOnce(proposal);
        });
    });

    describe("commitments the payer makes twice, to the wrong transaction, late or never", () => {
        let proposal: string;
        let commitment: string;
        let before: number;

        it("refuses a second commitment to the same proposal and credits the payment once", async () => {
            before = await hostCredits();
            expect((await requestPaymentWhenReachable("6")).success).to.equal(true);
            proposal = await proposalOf("6");
            commitment = await commitWhenReady(proposal);
            expect(commitment).to.match(/^uhCkk/);
            // The zome spends the proposal's link with the first commitment; the second finds
            // none. The executor answers it as an error of the call, not as a second commitment.
            await expect(payer.runtime.unytCommit(proposal)).to.be.rejectedWith(RpcError, /Link does not exist/);
            await pollUntil(async () => (await hostCredits()) > before, {
                timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the payment credits",
            });
            expect(await hostCredits()).to.equal(before + 6);
            const rows = await settlementRows(proposal);
            expect(rows, "one settlement row").to.have.length(1);
            expect(rows[0].status).to.equal("settled");
        });

        it("refuses a commitment to a proposal that is already accepted", async () => {
            await expect(payer.runtime.unytCommit(proposal)).to.be.rejectedWith(RpcError, /Link does not exist/);
            expect(((await payer.runtime.unytIncomingProposals()) as any[]).map((p) => p.id)).to.not.include(proposal);
            expect(await hostCredits(), "the refused commit moved nothing").to.equal(before + 6);
            expect(await settlementRows(proposal)).to.have.length(1);
        });

        it("refuses a commitment to a transaction that is not a proposal", async () => {
            await expect(payer.runtime.unytCommit(commitment)).to.be.rejectedWith(RpcError, /lives at entry def index/);
            expect(await hostCredits()).to.equal(before + 6);
        });

        it("keeps the proposal of a payer that never commits open, credits nothing and credits the late commit once", async () => {
            const credits = await hostCredits();
            const first = await requestPaymentWhenReachable("7");
            const open = await proposalOf("7");
            // The host's poll has looked at the proposal and found it unanswered.
            const checked = new RegExp(`Payment request ${open} status:`);
            await pollUntil(() => checked.test(executorLogs("host")), {
                timeoutMs: 120_000, intervalMs: 500, label: "the host's poll checks the open proposal",
            });
            expect(await hostCredits()).to.equal(credits);
            // The same request is the same open proposal, not a second one.
            expect(await requestPaymentWhenReachable("7")).to.deep.equal(first);
            const sevens = ((await payer.runtime.unytIncomingProposals()) as any[])
                .filter((p) => p.amount && Number(Object.values(p.amount)[0]) === 7);
            expect(sevens.map((p) => p.id)).to.deep.equal([open]);
            // The payer commits late: the same proposal settles, once.
            await commitWhenReady(open);
            await pollUntil(async () => (await hostCredits()) > credits, {
                timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: "the late commitment credits",
            });
            expect(await hostCredits()).to.equal(credits + 7);
            const rows = await settlementRows(open);
            expect(rows).to.have.length(1);
            expect(rows[0].status).to.equal("settled");
        });
    });

    describe("the credit limit of the network", () => {
        const OVER = "1000001";

        it("does not credit a payment above the limit of the payer", async () => {
            const credits = await hostCredits();
            expect((await requestPaymentWhenReachable(OVER)).success).to.equal(true);
            const proposal = await proposalOf(OVER);
            const refusal = await payer.runtime.unytCommit(proposal).then(() => null, (e: any) => e);
            expect(refusal, "the payer's commit above the limit is refused").to.be.instanceOf(RpcError);
            expect(refusal.message).to.match(/exceeds credit limit/);
            expect(await hostCredits()).to.equal(credits);
            expect(await settlementRows(proposal)).to.have.length(0);
        });
    });

    describe("payments that are requested at the same time", () => {
        const email2 = "second-hosted@example.com";
        let second: Ad4mClient;
        let secondPayer: Ad4mClient;
        let secondPayerProcess: ChildProcess;

        before(async () => {
            // A wallet address belongs to one hosted user, so the second user pays from a third executor.
            const [api, admin, app] = await getFreePorts(3);
            ports.push(api, admin, app);
            registerPorts([api, admin, app]);
            secondPayerProcess = await startExecutor(
                path.join(dir, "second-payer"), seedPath, api, admin, app, false, "unyt-billing-second-payer-admin",
                services.proxyUrl!, services.bootstrapUrl!, services.relayUrl ?? undefined,
                false, undefined, false, true, true, executorEnv, [], undefined, path.join(dir, "second-payer.log"),
            );
            secondPayer = new Ad4mClient(baseUrl(api), "unyt-billing-second-payer-admin");
            await secondPayer.agent.generate("passphrase");
            const secondKey = await secondPayer.runtime.unytAgentKey();
            await secondPayer.runtime.unytJoin(provisionFor(secondKey, "second-payer"));
            await joined(secondPayer);
            await pollUntil(async () => ((await secondPayer.runtime.unytStatus()).peers ?? 0) >= 1, {
                timeoutMs: 180_000, intervalMs: 500, label: "the second payer has a peer",
            });

            const created = await host.agent.createUser(email2, "password123");
            expect(created.success, created.error).to.equal(true);
            second = new Ad4mClient(baseUrl(hostApiPort), await host.agent.loginUser(email2, "password123"));
            expect(await second.agent.setHotWalletAddress(secondKey)).to.equal(true);
        });

        after(async () => {
            await gracefulShutdown(secondPayerProcess, "second payer executor");
        });

        /** The payer's incoming proposals of `amount` HF. */
        async function proposalsOf(amount: string): Promise<string[]> {
            return ((await payer.runtime.unytIncomingProposals()) as any[])
                .filter((p) => p.amount && Number(Object.values(p.amount)[0]) === Number(amount))
                .map((p) => p.id);
        }

        /** Waits for the proposal of each amount, commits to all of them at once, and waits for the credits. */
        async function commitAllAndWait(amounts: string[], expected: Array<[string, number]>, payers: Ad4mClient[] = amounts.map(() => payer)) {
            const proposals = await Promise.all(amounts.map((amount, i) => proposalOf(amount, payers[i])));
            await Promise.all(proposals.map((proposal, i) => commitWhenReady(proposal, payers[i])));
            for (const [address, credits] of expected) {
                await pollUntil(async () => (await hostCredits(address)) >= credits, {
                    timeoutMs: SETTLE_TIMEOUT_MS, intervalMs: 500, label: `${address} is credited ${credits}`,
                });
            }
            for (const proposal of proposals) {
                const rows = await settlementRows(proposal);
                expect(rows, `one settlement row for ${proposal}`).to.have.length(1);
                expect(rows[0].status).to.equal("settled");
            }
            return proposals;
        }

        it("proposes two requests of one user once each and credits both", async () => {
            const before = await hostCredits();
            const results = await Promise.all([requestPaymentWhenReachable("31"), requestPaymentWhenReachable("32")]);
            expect(results.map((r) => r.amountHOT)).to.deep.equal(["31", "32"]);
            await commitAllAndWait(["31", "32"], [[email, before + 63]]);
            expect(await proposalsOf("31"), "answered").to.have.length(0);
            expect(await hostCredits()).to.equal(before + 63);
        });

        it("proposes two identical requests of one user once and credits it once", async () => {
            const before = await hostCredits();
            const results = await Promise.allSettled([requestPaymentWhenReachable("33"), requestPaymentWhenReachable("33")]);
            expect(results.some((r) => r.status === "fulfilled"), "one of the requests is served").to.equal(true);
            for (const r of results) {
                if (r.status === "rejected") expect(String(r.reason?.message ?? r.reason)).to.match(/no additional proposal was created/);
            }
            await pollUntil(async () => (await proposalsOf("33")).length > 0, {
                timeoutMs: 180_000, intervalMs: 1000, label: "the payer sees the proposal of 33",
            });
            expect(await proposalsOf("33"), "one proposal for two identical requests").to.have.length(1);
            await commitAllAndWait(["33"], [[email, before + 33]]);
            expect(await hostCredits()).to.equal(before + 33);
        });

        it("credits two users who pay at the same time, each their own payment", async () => {
            const [first, other] = [await hostCredits(), await hostCredits(email2)];
            const results = await Promise.all([
                requestPaymentWhenReachable("41", user),
                requestPaymentWhenReachable("42", second),
            ]);
            expect(results.map((r) => r.amountHOT)).to.deep.equal(["41", "42"]);
            await commitAllAndWait(["41", "42"], [[email, first + 41], [email2, other + 42]], [payer, secondPayer]);
            expect(await hostCredits()).to.equal(first + 41);
            expect(await hostCredits(email2)).to.equal(other + 42);
        });
    });
});
