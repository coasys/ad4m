/**
 * `agent.hostingUserInfo().freeAccess` on a paid multi-user host.
 *
 * A tenant whose identity is the person the main agent speaks for reads true.
 * Another tenant reads false. Free hosting is off, and neither account's stored
 * flag is set.
 *
 * The tenant session is opened before the main agent is linked. A native login
 * of the operator record is the operator role, and `hosting.info` then names no
 * user. The host is a desktop first run: the custody channel is on and `init`
 * has no `--operator`, so `identity.claimOffer` waits for `identity.acceptJoin`
 * and that join makes the main agent speak for the person.
 *
 * Needs `pnpm run prepare-test-local` first.
 */
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { expect } from "chai";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, pollUntil, quitExecutor, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "../helpers/ports.js";
import { Holder } from "../helpers/identity";
import { TenantFactory, type Tenant } from "../helpers/tenants";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const ADMIN = "operator-free-admin";
const CUSTODY = "operator-free-custody-credential";
const PASSPHRASE = "passphrase";
const APP = {
    appName: "tenant",
    appDesc: "a tenant of the host",
    appDomain: "coasys.org",
    capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
};

describe("the operator's own identity is free on a paid host", function () {
    this.timeout(600_000);

    let factory: TenantFactory | null = null;
    let hostProcess: ChildProcess | null = null;
    let hostPorts: number[] = [];
    let personProcess: ChildProcess | null = null;
    let personPorts: number[] = [];
    let holder: Holder | null = null;
    const clients: Ad4mClient[] = [];

    after(async () => {
        for (const client of clients) client.close();
        await holder?.stop();
        if (personProcess) await quitExecutor(personProcess, personPorts[0]);
        if (hostProcess) await quitExecutor(hostProcess, hostPorts[0], ADMIN);
        deregisterPorts([...hostPorts, ...personPorts]);
        await factory?.stop();
    });

    it("reads free for the operator's person and not for another tenant", async () => {
        const tenants = await TenantFactory.start("operator-free");
        factory = tenants;
        hostPorts = await getFreePorts(3);
        registerPorts(hostPorts);
        const hostData = path.join(TEST_DIR, "agents", "operator-free-host");
        fs.mkdirSync(path.dirname(hostData), { recursive: true });
        hostProcess = await startExecutor(
            hostData, tenants.seedPath, hostPorts[0], hostPorts[1], hostPorts[2],
            false, ADMIN, undefined, undefined, undefined, false, undefined, undefined,
            false, // runHolochain
            true, // sharedStores
            { ...tenants.executorEnv(), AD4M_CUSTODY_CHANNEL: "true" },
            [],
            CUSTODY,
        );
        const admin = new Ad4mClient(baseUrl(hostPorts[0]), ADMIN);
        clients.push(admin);
        await admin.agent.generate(PASSPHRASE);
        expect(await admin.runtime.setMultiUserEnabled(true)).to.equal(true);
        expect(await admin.runtime.setFreeHostingEnabled(false)).to.equal(false);
        await admin.host.setPolicy({ signup: "anyone" });

        // The person's executor stays up: its holder confirms the tenant join and, after the
        // tenant has a session, the main agent's claim.
        personPorts = await getFreePorts(3);
        registerPorts(personPorts);
        const personData = path.join(TEST_DIR, "agents", "operator-free-person");
        personProcess = await startExecutor(
            personData, tenants.seedPath, personPorts[0], personPorts[1], personPorts[2],
            false, undefined, undefined, undefined, undefined, false, undefined, undefined,
            false,
            true,
            tenants.executorEnv(),
        );
        const person = new Ad4mClient(baseUrl(personPorts[0]));
        clients.push(person);
        await person.agent.generate(PASSPHRASE);
        holder = new Holder();
        await holder.send({ cmd: "connect", url: baseUrl(personPorts[0]), token: "" });
        const didScid: string = (await holder.send({ cmd: "create" })).did;

        const opened = await holder.send({ cmd: "open", did: didScid, store: tenants.store.url });
        const anonymous = new Ad4mClient(baseUrl(hostPorts[0]));
        clients.push(anonymous);
        const joined = await anonymous.host.join(didScid, opened.offerString);
        await holder.send({ cmd: "waitClaim" });
        await holder.send({ cmd: "confirm", name: "Operator", kind: "server", keepMaster: false });
        await pollUntil(async () => (await admin.host.joinStatus(joined.joinHandle)).state === "active", {
            timeoutMs: 60_000, intervalMs: 200, label: "the operator's person joins as a tenant",
        });

        const challenge = await admin.agent.sessionChallenge();
        const proof = await person.agent.signSessionStatement({
            v: 1,
            purpose: "login",
            executor: challenge.executor,
            audience: baseUrl(hostPorts[0]),
            challenge: challenge.challenge,
            client: { kind: "native" },
            issuedAt: Math.floor(Date.now() / 1000),
        });
        const session = await admin.agent.loginWithKey(proof, APP);
        const own = new Ad4mClient(baseUrl(hostPorts[0]), session.token);
        clients.push(own);
        const ownDid = (await own.agent.status()).did!;

        const other: Tenant = await tenants.mint({ admin, port: hostPorts[0] }, "other");

        const link = await holder.send({ cmd: "open", did: didScid, store: tenants.store.url });
        const claimed = await admin.identity.claimOffer(link.offerString);
        expect(claimed.needsAccept, "a desktop first run binds only after acceptJoin").to.equal(true);
        const seen = await holder.send({ cmd: "waitClaim" });
        expect(seen.matchCode).to.equal(claimed.matchCode);
        await holder.send({ cmd: "confirm", name: "Host", kind: "server", keepMaster: false });
        // `joinStatus` is what binds the main agent once the offer is spent and accepted.
        await pollUntil(
            async () => (await admin.identity.joinStatus(claimed.offerId)).state === "awaiting-accept",
            { timeoutMs: 60_000, intervalMs: 500, label: "the confirmed claim held for accept" },
        );
        expect(await admin.identity.acceptJoin(claimed.offerId)).to.deep.equal({ accepted: true });
        await pollUntil(
            async () => (await admin.identity.joinStatus(claimed.offerId)).state === "spent",
            { timeoutMs: 60_000, intervalMs: 500, label: "the main agent's key in the log" },
        );
        expect((await admin.identity.status()).did).to.equal(didScid);

        expect((await own.agent.hostingUserInfo()).freeAccess).to.equal(true);
        expect((await other.client.agent.hostingUserInfo()).freeAccess).to.equal(false);
        expect((await own.agent.status()).did).to.equal(ownDid);
        expect(other.did).to.not.equal(ownDid);
    });
});
