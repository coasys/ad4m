// Tenants of a multi-user executor, made the only way a host has: by a key from the person's key
// log. A host has no email and password sign-up, so a suite that needs users on one executor
// mints them here.
//
// A tenant is a person's identity: `mint` starts the person's own executor (no Holochain),
// creates the identity on it (the test holder), joins the host H with it (`host.join`), signs a
// login to H with the person's device key (`user.loginWithKey`) and stops the person's executor
// again. What it returns is a client of H with the tenant's session token; the session lasts an
// hour, long enough for a suite. H must start with the factory's `executorEnv()` and shared
// stores, and be multi-user with an admin credential.
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";
import { ChildProcess } from "child_process";
import { Ad4mClient } from "@coasys/ad4m";
import { baseUrl, pollUntil, quitExecutor, startExecutor } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "./ports.js";
import { buildIdentityTools, Holder, IdentityStore } from "./identity";
import { VouchingService } from "./vouch";
import { RelayLogin, type TurnRelay } from "./relayLogin";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");
const PASSPHRASE = "passphrase";
/** What a tenant's app may do: everything, as the person's own app on the host would ask. */
const APP = {
    appName: "tenant",
    appDesc: "a tenant of the host",
    appDomain: "coasys.org",
    capabilities: [{ with: { domain: "*", pointers: ["*"] }, can: ["*"] }],
};

/** The executor that hosts the tenants: its admin client and its API port. */
export interface TenantHost {
    admin: Ad4mClient;
    port: number;
}

/** One tenant of a host: its managed agent's DID, its identity and a client of the host. */
export interface Tenant {
    label: string;
    /** The tenant's managed agent on the host (`agent.status().did` on its client). */
    did: string;
    /** The person's identity, `did:scid:coasys:1:…`. */
    didScid: string;
    token: string;
    client: Ad4mClient;
}

/** A refusal's message, or null when `call` succeeds. */
export async function refusalOf(call: () => Promise<unknown>): Promise<string | null> {
    return call().then(
        () => null,
        (e: Error) => e.message,
    );
}

export class TenantFactory {
    private minted = 0;
    private readonly opened = new Set<number>();
    private readonly clients: Ad4mClient[] = [];

    private constructor(
        readonly name: string,
        readonly store: IdentityStore,
        readonly seedPath: string,
        private readonly ownsStore = true,
        private readonly vouching: VouchingService | null = null,
        private readonly relayLogin: RelayLogin | null = null,
        /** A seed that names the relay-login service: the one a host starts with to give its members a relay. */
        readonly hostSeedPath: string | null = null,
    ) {}

    /**
     * Builds the identity tools and starts an identity-store. `name` keeps this suite's files
     * apart from another suite's under `tst-tmp`.
     */
    static async start(name: string, relay?: TurnRelay): Promise<TenantFactory> {
        const seedPath = TenantFactory.writeSeed(name);
        buildIdentityTools();
        const [port] = await getFreePorts(1);
        registerPorts([port]);
        // With a relay, the store admits identities by a vouching service of its own and a
        // relay-login service gives the vouched ones a relay: only a tenant minted `vouched` has a
        // pass.
        const vouching = relay ? await VouchingService.start() : null;
        const store = await IdentityStore.start(
            path.join(TEST_DIR, `identity-store-${name}`),
            port,
            vouching?.storeEnv() ?? {},
        );
        if (!relay) return new TenantFactory(name, store, seedPath, true, vouching);
        const relayLogin = await RelayLogin.start(path.join(TEST_DIR, `relay-login-${name}`), store, relay);
        const hostSeedPath = TenantFactory.writeSeed(name, { relayLogin: relayLogin.url }, "host");
        return new TenantFactory(name, store, seedPath, true, vouching, relayLogin, hostSeedPath);
    }

    /** A factory over the identity-store `store` of the suite, which the suite stops itself. */
    static over(name: string, store: IdentityStore): TenantFactory {
        return new TenantFactory(name, store, TenantFactory.writeSeed(name), false);
    }

    /** A copy of the test seed with `fields` set, in this suite's file `kind`. */
    private static writeSeed(name: string, fields: Record<string, string> = {}, kind = "seed"): string {
        if (!fs.existsSync(TEST_DIR)) throw Error("run prepare-test-local before a suite that mints tenants");
        const seed = JSON.parse(fs.readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
        const agentLanguage = fs
            .readFileSync(path.join(__dirname, "..", "scripts", "centralized-agent-language-hash"), "utf8")
            .trim();
        if (!agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
        // The people's executors publish through the centralized agent language.
        seed.agentLanguage = agentLanguage;
        Object.assign(seed, fields);
        const seedPath = path.join(TEST_DIR, kind === "seed" ? `tenants-${name}-seed.json` : `tenants-${name}-${kind}-seed.json`);
        fs.writeFileSync(seedPath, JSON.stringify(seed));
        return seedPath;
    }

    /**
     * The environment a host starts with to claim offers through this factory's store. A host
     * lets one address join ten times an hour; a suite's tenants all join from this machine.
     */
    executorEnv(): Record<string, string> {
        return { ...this.store.executorEnv(), AD4M_JOINS_PER_HOUR: "100000" };
    }

    /** Lets anyone join `host`: the setting is `No one` until the operator changes it. */
    private async openSignups(host: TenantHost): Promise<void> {
        if (this.opened.has(host.port)) return;
        await host.admin.host.setPolicy({ signup: "anyone" });
        this.opened.add(host.port);
    }

    /** A login to `host` that `person`'s device key signs: the tenant's token. */
    private async login(host: TenantHost, person: Ad4mClient): Promise<string> {
        const challenge = await host.admin.agent.sessionChallenge();
        const proof = await person.agent.signSessionStatement({
            v: 1,
            purpose: "login",
            executor: challenge.executor,
            audience: baseUrl(host.port),
            challenge: challenge.challenge,
            client: { kind: "native" },
            issuedAt: Math.floor(Date.now() / 1000),
        });
        return (await host.admin.agent.loginWithKey(proof, APP)).token;
    }

    /**
     * A new tenant of `host`, `label` for the failure messages. Several `mint`s may run at once.
     */
    async mint(host: TenantHost, label: string, vouched = false): Promise<Tenant> {
        if (vouched && !this.vouching) throw new Error("only a factory started with a relay vouches");
        await this.openSignups(host);
        const index = this.minted++;
        const ports = await getFreePorts(3);
        registerPorts(ports);
        const dataPath = path.join(TEST_DIR, "agents", `tenants-${this.name}-${index}`);
        fs.mkdirSync(path.dirname(dataPath), { recursive: true });
        let process: ChildProcess | null = null;
        let holder: Holder | null = null;
        let person: Ad4mClient | null = null;
        let anonymous: Ad4mClient | null = null;
        try {
            process = await startExecutor(
                dataPath, this.seedPath, ports[0], ports[1], ports[2],
                false, undefined, undefined, undefined, undefined, false, undefined, undefined,
                false, // runHolochain
                true, // sharedStores
                this.executorEnv(),
            );
            person = new Ad4mClient(baseUrl(ports[0]));
            await person.agent.generate(PASSPHRASE);
            holder = new Holder();
            await holder.send({ cmd: "connect", url: baseUrl(ports[0]), token: "" });
            const didScid: string = (
                await holder.send({ cmd: "create", vouch: vouched ? this.vouching!.token() : undefined })
            ).did;

            const opened = await holder.send({ cmd: "open", did: didScid, store: this.store.url });
            anonymous = new Ad4mClient(baseUrl(host.port));
            const joined = await anonymous.host.join(didScid, opened.offerString);
            await holder.send({ cmd: "waitClaim" });
            await holder.send({ cmd: "confirm", name: label, kind: "server", keepMaster: false });
            await pollUntil(async () => (await host.admin.host.joinStatus(joined.joinHandle)).state === "active", {
                timeoutMs: 60_000, intervalMs: 200, label: `${label} joins the host`,
            });

            const token = await this.login(host, person);
            const client = new Ad4mClient(baseUrl(host.port), token);
            this.clients.push(client);
            const did = (await client.agent.status()).did!;
            return { label, did, didScid, token, client };
        } finally {
            // Before the executor stops: a client left open redials the dead port for the rest of the run.
            person?.close();
            anonymous?.close();
            await holder?.stop();
            if (process) await quitExecutor(process, ports[0]);
            deregisterPorts(ports);
        }
    }

    /** `count` tenants, `concurrency` of them minted at a time. */
    async mintMany(host: TenantHost, label: string, count: number, concurrency = 4): Promise<Tenant[]> {
        const tenants: Tenant[] = new Array(count);
        let next = 0;
        await Promise.all(
            Array.from({ length: Math.min(concurrency, count) }, async () => {
                for (let i = next++; i < count; i = next++) tenants[i] = await this.mint(host, `${label}-${i}`);
            }),
        );
        return tenants;
    }

    /** Closes the tenants' clients and stops the identity-store when the factory started it. */
    async stop(): Promise<void> {
        for (const client of this.clients) client.close();
        await this.relayLogin?.stop();
        await this.vouching?.stop();
        if (!this.ownsStore) return;
        await this.store.stop();
        deregisterPorts([this.store.port]);
    }
}
