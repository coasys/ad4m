// The identity suite's tools: a real identity-store on a temp SQLite file, the test holder
// (ad4m-identity-client's `holder` example: the client's flows with master keys in memory),
// and `ad4m-executor claim`. The store and the holder are built with cargo in the repo root,
// as the agent language suites build the store (bootstrap-languages/centralized-agent-language).
import { Ad4mClient } from "@coasys/ad4m";
import { ChildProcess, execSync, spawn } from "child_process";
import { copyFileSync, existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "fs";
import { createRequire } from "module";
import path from "path";
import readline from "readline";
import { fileURLToPath } from "url";
import { baseUrl, executorBinary, quitExecutor, startExecutor, stopChildProcess } from "../utils/utils";
import { deregisterPorts, getFreePorts, registerPorts } from "./ports.js";

const __dirname = path.dirname(fileURLToPath(import.meta.url));

/** The part of node:sqlite (Node 22.5+) used here: this package's @types/node predates it. */
const { DatabaseSync } = createRequire(import.meta.url)("node:sqlite") as {
    DatabaseSync: new (file: string, options: { readOnly: boolean }) => {
        prepare(sql: string): { get(...params: unknown[]): unknown };
        close(): void;
    };
};
export const REPO_ROOT = path.resolve(__dirname, "..", "..", "..");

/** The folder `prepare-test-local` fills; the identity suites keep their data under it. */
export const TEST_DIR = path.join(__dirname, "..", "tst-tmp");

/**
 * The local test seed with the centralized agent language as the agent language, written to
 * `<testDir>/identityBootstrapSeed.json`. Returns its path and the language's address.
 */
export function writeIdentitySeed(testDir = TEST_DIR): { seedPath: string; agentLanguage: string } {
    if (!existsSync(testDir)) throw new Error("run prepare-test-local before the identity suites");
    const seed = JSON.parse(readFileSync(path.join(__dirname, "..", "bootstrapSeed.json"), "utf8"));
    const agentLanguage = readFileSync(
        path.join(__dirname, "..", "scripts", "centralized-agent-language-hash"),
        "utf8",
    ).trim();
    if (!agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
    seed.agentLanguage = agentLanguage;
    const seedPath = path.join(testDir, "identityBootstrapSeed.json");
    writeFileSync(seedPath, JSON.stringify(seed));
    return { seedPath, agentLanguage };
}

/** An executor of an identity suite: no Holochain, multi-user mode, pointed at the store. */
export interface IdentityNode {
    name: string;
    dataPath: string;
    ports: number[];
    process: ChildProcess | null;
    client: Ad4mClient;
}

/**
 * Starts an executor named `name` under `<testDir>/agents` on `seedPath`, pointed at the store by
 * `env`, and makes its agent. `ports` are its three ports (free ones by default). The caller
 * stops it with `quitExecutor` and frees `ports`.
 */
export async function startIdentityNode(
    name: string,
    seedPath: string,
    env: Record<string, string>,
    {
        initArgs = [],
        ports,
        testDir = TEST_DIR,
        executable,
        custodyCredential,
        credential,
    }: {
        credential?: string;
        initArgs?: string[];
        ports?: number[];
        testDir?: string;
        executable?: string;
        custodyCredential?: string;
    } = {},
): Promise<IdentityNode> {
    ports ??= await getFreePorts(3);
    registerPorts(ports);
    const dataPath = path.join(testDir, "agents", `identity-${name}`);
    mkdirSync(path.dirname(dataPath), { recursive: true });
    const process = await startExecutor(
        dataPath, seedPath, ports[0], ports[1], ports[2],
        false, credential, undefined, undefined, undefined, false, undefined, undefined,
        false,          // runHolochain
        true,           // sharedStores
        env,
        initArgs,
        custodyCredential,  // stdinFirstLine
        undefined,      // logPath
        executable,
    );
    const client = new Ad4mClient(baseUrl(ports[0]), credential);
    await client.agent.generate("passphrase");
    return { name, dataPath, ports, process, client };
}

function targetDir(): string {
    return process.env.CARGO_TARGET_DIR
        ? path.resolve(process.env.CARGO_TARGET_DIR)
        : path.join(REPO_ROOT, "target");
}

const storeBinary = () => path.join(targetDir(), "release", "identity-store");
const holderBinary = () => path.join(targetDir(), "release", "examples", "holder");

/**
 * Release builds of `identity-store` and the test holder. CI's `build` job builds and stashes
 * them (the integration runners compile no Rust); locally this builds them when missing.
 */
export function buildIdentityTools({
    testClock = false,
    format2 = false,
}: { testClock?: boolean; format2?: boolean } = {}) {
    // Always ask cargo: it rebuilds only what changed. A binary that merely exists can be one an
    // older checkout built into the same target, and its holder lacks this branch's commands.
    const opts = { cwd: REPO_ROOT, stdio: "inherit" as const };
    // `testClock` builds the store with the `test-clock` feature, which `fastForward` needs.
    const features = ["ad4m-identity-client/ws", "ad4m-identity-client/test-vault"];
    if (testClock) features.push("identity-store/test-clock");
    // `format2` turns key log format 2 (guardians and recovery) on in the executor, the store and
    // the holder. The build is the only gate: a store built with `format-2` always accepts it.
    if (format2) features.push("identity-store/format-2", "ad4m/format-2", "ad4m-identity-client/format-2");
    // One invocation with `ad4m`, as CI builds them: only `ad4m`'s graph vendors OpenSSL.
    execSync(
        "cargo build --release -p ad4m -p identity-store -p ad4m-identity-client " +
            `--bin ad4m-executor --bin identity-store --example holder --features ${features.join(",")}`,
        opts,
    );
}

/** A running identity-store. `restart` keeps its port, key and database file. */
export class IdentityStore {
    url = "";
    key = "";
    private process: ChildProcess | null = null;
    /** Seconds the store's clock runs ahead of the system clock (a `test-clock` build only).
     *  A restart passes it again, so the clock does not fall back. */
    private clockOffsetS = 0;

    constructor(readonly dir: string, readonly port: number, private readonly settings: Record<string, string> = {}) {}

    get dbPath(): string {
        return path.join(this.dir, "store.sqlite");
    }

    /** `settings` are added to the store's environment (`CHANGE_DELAY_S`, `MIN_RECOVER_DELAY_S`, ...). */
    static async start(dir: string, port: number, settings: Record<string, string> = {}): Promise<IdentityStore> {
        rmSync(dir, { recursive: true, force: true });
        mkdirSync(dir, { recursive: true });
        const store = new IdentityStore(dir, port, settings);
        await store.run();
        return store;
    }

    private async run() {
        const binary = storeBinary();
        const args = this.clockOffsetS > 0 ? ["serve", "--clock-offset", String(this.clockOffsetS)] : ["serve"];
        const child = spawn(binary, args, {
            stdio: ["ignore", "pipe", "pipe"],
            env: {
                ...process.env,
                IDENTITY_STORE_DB: this.dbPath,
                IDENTITY_STORE_KEY: path.join(this.dir, "store-key"),
                IDENTITY_STORE_LISTEN: `127.0.0.1:${this.port}`,
                POW_BITS: "8",
                // A suite makes an identity's writes (offers, inbox puts, record writes, posts)
                // within seconds; the store's per-identity bucket is not under test here.
                IDENTITY_BURST: "100",
                ...this.settings,
            },
        });
        child.stderr!.on("data", (d) => console.log(`[identity-store] ${d}`));
        const ready = await new Promise<string>((resolve, reject) => {
            const timer = setTimeout(() => reject(new Error("identity-store did not start in 30 s")), 30_000);
            const lines = readline.createInterface({ input: child.stdout! });
            lines.on("line", (line) => {
                console.log(`[identity-store] ${line}`);
                if (line.startsWith("identity-store listening on ")) {
                    clearTimeout(timer);
                    resolve(line);
                }
            });
            child.once("exit", (code) => {
                clearTimeout(timer);
                reject(new Error(`identity-store exited with ${code}`));
            });
        });
        // "identity-store listening on http://<addr> store-key <multikey>"
        const [, url, key] = ready.match(/listening on (\S+) store-key (\S+)/)!;
        this.url = url;
        this.key = key;
        this.process = child;
    }

    /**
     * The store's clock in unix seconds, and its offset from the system clock. Needs a store
     * built with the `test-clock` feature (`buildIdentityTools({ testClock: true })`).
     */
    async clock(): Promise<{ now: number; offsetS: number }> {
        const answer = await fetch(`${this.url}/v1/test/clock`);
        if (!answer.ok) {
            throw new Error(
                `GET /v1/test/clock answered ${answer.status}: this identity-store was built without the test-clock feature`,
            );
        }
        return answer.json();
    }

    /** Moves the store's clock forward by `ms` (whole seconds, at least one second). */
    async fastForward(ms: number): Promise<{ now: number; offsetS: number }> {
        const seconds = Math.floor(ms / 1000);
        if (!(seconds > 0)) throw new Error(`fastForward needs at least 1000 ms, got ${ms}`);
        const answer = await fetch(`${this.url}/v1/test/clock`, {
            method: "POST",
            headers: { "content-type": "application/json" },
            body: JSON.stringify({ seconds }),
        });
        if (!answer.ok) {
            throw new Error(
                `POST /v1/test/clock answered ${answer.status}: this identity-store was built without the test-clock feature`,
            );
        }
        const state = await answer.json();
        this.clockOffsetS = state.offsetS;
        return state;
    }

    async stop() {
        if (this.process) {
            await stopChildProcess(this.process);
            this.process = null;
        }
    }

    async restart() {
        await this.stop();
        await this.run();
    }

    /** Copies the database (stopped store) to `to`. */
    saveDb(to: string) {
        for (const suffix of ["", "-wal", "-shm"]) {
            rmSync(to + suffix, { force: true });
            if (existsSync(this.dbPath + suffix)) copyFileSync(this.dbPath + suffix, to + suffix);
        }
    }

    /** Puts the copy `from` back in place of the database (stopped store). */
    restoreDb(from: string) {
        for (const suffix of ["", "-wal", "-shm"]) {
            rmSync(this.dbPath + suffix, { force: true });
            if (existsSync(from + suffix)) copyFileSync(from + suffix, this.dbPath + suffix);
        }
    }

    /** Whether the database holds the device inbox message `id`: a read of its own, as no
     *  device but the receiving one may list an inbox. */
    holdsInboxMessage(id: string): boolean {
        const db = new DatabaseSync(this.dbPath, { readOnly: true });
        try {
            return db.prepare("SELECT 1 FROM inbox WHERE id = ?").get(id) !== undefined;
        } finally {
            db.close();
        }
    }

    /** The executor settings that point an executor at this store. */
    executorEnv(): Record<string, string> {
        return {
            AD4M_IDENTITY_STORE_URL: this.url,
            AD4M_IDENTITY_STORE_KEYS: this.key,
        };
    }
}

/** The test holder: the client's flows over JSON lines. */
export class Holder {
    private child: ChildProcess;
    private lines: readline.Interface;
    private answers: string[] = [];
    private waiting: ((line: string) => void)[] = [];

    constructor() {
        const binary = holderBinary();
        this.child = spawn(binary, [], { stdio: ["pipe", "pipe", "inherit"] });
        this.lines = readline.createInterface({ input: this.child.stdout! });
        this.lines.on("line", (line) => {
            const next = this.waiting.shift();
            if (next) next(line);
            else this.answers.push(line);
        });
    }

    /**
     * Sends one command; resolves with its answer, rejects with its `error`. A holder's socket to
     * its executor can be closed while the holder waits for a command; the client reconnects by
     * itself, and the call that met the closed socket is sent again after the reconnect.
     */
    async send(command: Record<string, unknown>): Promise<any> {
        for (let attempt = 1; ; attempt++) {
            try {
                return await this.sendOnce(command);
            } catch (e) {
                const closed = e instanceof Error && e.message.endsWith("WebSocket connection closed");
                if (!closed || attempt >= 5) throw e;
                await new Promise((resolve) => setTimeout(resolve, 2000));
            }
        }
    }

    private async sendOnce(command: Record<string, unknown>): Promise<any> {
        this.child.stdin!.write(JSON.stringify(command) + "\n");
        const line = this.answers.length
            ? this.answers.shift()!
            : await new Promise<string>((resolve) => this.waiting.push(resolve));
        const answer = JSON.parse(line);
        // `null` is an answer too (`takeMaster` with none waiting, `record` before the first write).
        if (answer?.error) throw new Error(answer.error);
        return answer;
    }

    async stop() {
        this.child.stdin!.end();
        await stopChildProcess(this.child);
    }
}

/** `ad4m-executor claim <offer>` on the executor at `port`, running until it ends. */
export class ClaimCommand {
    readonly output: string[] = [];
    readonly exited: Promise<number | null>;
    private child: ChildProcess;

    constructor(port: number, offer: string, hint?: string) {
        const args = ["--executor-url", `http://127.0.0.1:${port}`, "claim", offer];
        if (hint) args.push("--hint", hint);
        this.child = spawn(executorBinary(), args, { stdio: ["ignore", "pipe", "pipe"] });
        const take = (d: Buffer) => {
            const text = d.toString();
            console.log(`[claim] ${text}`);
            this.output.push(...text.split("\n").filter((l) => l.trim()));
        };
        this.child.stdout!.on("data", take);
        this.child.stderr!.on("data", take);
        this.exited = new Promise((resolve) => this.child.once("close", (code) => resolve(code)));
    }

    /** The match code it printed, once it printed one. */
    async matchCode(timeoutMs = 60_000): Promise<string> {
        const start = Date.now();
        while (Date.now() - start < timeoutMs) {
            const line = this.output.find((l) => l.startsWith("Match code: "));
            if (line) return line.slice("Match code: ".length).trim();
            if (this.child.exitCode !== null) break;
            await new Promise((r) => setTimeout(r, 200));
        }
        throw new Error(`claim printed no match code: ${this.output.join(" | ")}`);
    }
}

/**
 * A cast for the social suites: one identity-store, and a named holder and a named executor for
 * every name, each holder connected to the executor of its name. The store is built with the
 * `test-clock` feature, so `fastForward` works. Start it in `before`, stop it in `after`.
 */
export class Cast {
    readonly holders = new Map<string, Holder>();
    readonly nodes = new Map<string, IdentityNode>();

    private constructor(readonly store: IdentityStore, readonly dir: string) {}

    /**
     * Starts the store, then the executors and holders together. Needs `prepare-test-local`
     * first (the seed holds the centralized agent language). `dir` is the cast's data folder; it
     * is emptied at start.
     */
    static async start(
        names: string[],
        dir = path.join(TEST_DIR, "cast"),
        { storeSettings = {} }: { storeSettings?: Record<string, string> } = {},
    ): Promise<Cast> {
        if (new Set(names).size !== names.length) throw new Error(`cast names repeat: ${names.join(", ")}`);
        buildIdentityTools({ testClock: true, format2: true });
        const { seedPath } = writeIdentitySeed();
        rmSync(dir, { recursive: true, force: true });
        mkdirSync(dir, { recursive: true });
        const [storePort, ...nodePorts] = await getFreePorts(1 + 3 * names.length);
        registerPorts([storePort]);
        const cast = new Cast(await IdentityStore.start(path.join(dir, "store"), storePort, storeSettings), dir);
        try {
            // The ports are drawn together: nodes drawing their own, at the same time, could meet.
            await Promise.all(
                names.map(async (name, i) => {
                    const node = await startIdentityNode(name, seedPath, cast.store.executorEnv(), {
                        ports: nodePorts.slice(3 * i, 3 * i + 3),
                        testDir: dir,
                    });
                    cast.nodes.set(name, node);
                    const holder = new Holder();
                    cast.holders.set(name, holder);
                    await holder.send({ cmd: "connect", url: baseUrl(node.ports[0]), token: "" });
                }),
            );
        } catch (e) {
            await cast.stop();
            throw e;
        }
        // The starts end in any order; keep the order of `names`.
        for (const map of [cast.holders, cast.nodes] as Map<string, any>[]) {
            const started = names.map((name) => [name, map.get(name)] as const);
            map.clear();
            for (const [name, value] of started) map.set(name, value);
        }
        return cast;
    }

    holder(name: string): Holder {
        const holder = this.holders.get(name);
        if (!holder) throw new Error(`no holder named ${name}`);
        return holder;
    }

    node(name: string): IdentityNode {
        const node = this.nodes.get(name);
        if (!node) throw new Error(`no executor named ${name}`);
        return node;
    }

    /**
     * Starts one more executor named `name`, with no holder, for a device that joins later (give
     * it `--operator <did>` in `initArgs`). `executable` runs another build of `ad4m-executor`
     * (an older one, in a test of it); `env` and `custodyCredential` (`--custody-channel`'s
     * credential, the first line of stdin) are for a device whose custody service restores the
     * master key. `Cast.stop` stops it too.
     */
    async addExecutor(
        name: string,
        initArgs: string[] = [],
        {
            executable,
            env = {},
            custodyCredential,
            credential,
        }: { executable?: string; env?: Record<string, string>; custodyCredential?: string; credential?: string } = {},
    ): Promise<IdentityNode> {
        if (this.nodes.has(name)) throw new Error(`an executor named ${name} exists`);
        const { seedPath } = writeIdentitySeed();
        const node = await startIdentityNode(name, seedPath, { ...this.store.executorEnv(), ...env }, {
            initArgs,
            testDir: this.dir,
            executable,
            custodyCredential,
            credential,
        });
        this.nodes.set(name, node);
        return node;
    }

    /** Stops the store and starts it again on the same database, port, key and clock. */
    async restartStore() {
        await this.store.restart();
    }

    /** Moves the store's clock forward by `ms`. */
    async fastForward(ms: number) {
        return fastForward(this.store, ms);
    }

    /** Stops every holder, executor and the store. Safe to call twice. */
    async stop() {
        await Promise.all([...this.holders.values()].map((h) => h.stop()));
        this.holders.clear();
        await Promise.all(
            [...this.nodes.values()].map(async (node) => {
                if (node.process) await quitExecutor(node.process, node.ports[0]);
                node.process = null;
                deregisterPorts(node.ports);
            }),
        );
        this.nodes.clear();
        await this.store.stop();
        deregisterPorts([this.store.port]);
    }
}

/** Moves the clock of `store` forward by `ms`; answers the clock after the move. */
export function fastForward(store: IdentityStore, ms: number) {
    return store.fastForward(ms);
}
