// The hosting index (coasys/identity-services, `/v1/index`) as a real service for the suites: the
// repository's own route code, run by `wrangler dev` (workerd) with a local D1 database that the
// repository's own migrations build.
//
// The checkout is `IDENTITY_SERVICES_DIR`, or the commit named in `scripts/identity-services-ref`
// fetched into `tst-tmp/identity-services` (a private repository: set `IDENTITY_SERVICES_TOKEN` to
// a token that reads it). Its dependencies are installed with `pnpm install --frozen-lockfile`.
//
// The index's allow list is compiled into its Worker, and so is the check that a listing's
// address is a public https one. A test cannot change either through configuration, so the
// Worker started here is a small entry file (written next to the config, never into the
// checkout) that mounts the repository's `createIndexRoutes` with
//   - the allow list the test passes (`allowList`: the same `AllowListEntry` records), and
//   - a `fetch` that sends the one public-looking address a listing names (`hostAddress`) to the
//     executor that runs on this computer (`hostPort`), as DNS would. Every other address goes out
//     as it is, so the index reaches the real identity-store through its own URL.
// Nothing of the index's logic is replaced: sign-in, key check, host.info check, listing and
// withdraw are the repository's.
import { ChildProcess, execFileSync, spawn } from "child_process";
import fs from "fs";
import path from "path";
import { fileURLToPath } from "url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const TEST_DIR = path.join(__dirname, "..", "tst-tmp");

/** One entry of the index's operator allow list (`AllowListEntry` of identity-services). */
export interface AllowListEntry {
    scid: string;
    label: string;
    runByCoasys: boolean;
    executors?: string[];
    maxListings: number;
    approvalRef: string;
    approvedOn: string;
}

export function identityServicesRef(): string {
    return fs.readFileSync(path.join(__dirname, "..", "scripts", "identity-services-ref"), "utf8").trim();
}

/** The environment the checkout's own tools run with: no `IDENTITY_SERVICES_TOKEN`, which is for the fetch alone. */
function toolEnv(): NodeJS.ProcessEnv {
    const { IDENTITY_SERVICES_TOKEN: _fetchOnly, ...env } = process.env;
    return env;
}

/** `toolEnv()` without `NODE_ENV`: with `NODE_ENV=production` pnpm skips the dev dependencies, wrangler among them. */
function installEnv(): NodeJS.ProcessEnv {
    const { NODE_ENV: _skipsDevDependencies, ...env } = toolEnv();
    return env;
}

/** The checkout of identity-services with its dependencies installed. */
export function identityServicesCheckout(): string {
    const given = process.env.IDENTITY_SERVICES_DIR;
    if (given) {
        const dir = path.resolve(given);
        if (!fs.existsSync(path.join(dir, "package.json"))) {
            throw new Error(`IDENTITY_SERVICES_DIR ${given} is not a checkout of identity-services`);
        }
        return installed(dir);
    }
    const dir = path.join(TEST_DIR, "identity-services");
    const ref = identityServicesRef();
    if (!/^[0-9a-f]{40}$/.test(ref)) throw new Error("scripts/identity-services-ref does not hold a commit hash");
    // The default checkout is of the pinned commit, or it is made again: a changed pin never
    // tests the commit before it.
    if (checkedOut(dir) !== ref) {
        fs.rmSync(dir, { recursive: true, force: true });
        fs.mkdirSync(dir, { recursive: true });
        // The token goes to git in its environment, never in its arguments: an error of
        // `execFileSync` quotes the arguments.
        const token = process.env.IDENTITY_SERVICES_TOKEN;
        const env = token
            ? {
                  ...process.env,
                  GIT_CONFIG_COUNT: "1",
                  GIT_CONFIG_KEY_0: "http.extraHeader",
                  GIT_CONFIG_VALUE_0: `Authorization: Basic ${Buffer.from(`x-access-token:${token}`).toString("base64")}`,
              }
            : process.env;
        const git = (...args: string[]) => execFileSync("git", ["-C", dir, ...args], { stdio: "inherit", env });
        git("init", "--quiet");
        git("fetch", "--quiet", "--depth", "1", "https://github.com/coasys/identity-services.git", ref);
        git("checkout", "--quiet", "FETCH_HEAD");
    }
    return installed(dir);
}

/** The commit checked out in `dir`, or `null` when it is no git checkout. */
function checkedOut(dir: string): string | null {
    if (!fs.existsSync(path.join(dir, ".git"))) return null;
    try {
        return execFileSync("git", ["-C", dir, "rev-parse", "HEAD"], { encoding: "utf8" }).trim();
    } catch {
        return null;
    }
}

/** `dir` with its dependencies installed. */
function installed(dir: string): string {
    if (!fs.existsSync(path.join(dir, "node_modules", ".bin", "wrangler"))) {
        // `--ignore-workspace`: the default checkout sits inside this repository's pnpm workspace,
        // and identity-services is a project of its own.
        execFileSync("pnpm", ["install", "--frozen-lockfile", "--ignore-workspace"], { cwd: dir, stdio: "inherit", env: installEnv() });
    }
    return dir;
}

export interface HostingIndexOptions {
    dir: string;
    port: number;
    allowList: AllowListEntry[];
    storeUrl: string;
    /** The store's head-signing multikeys (`IdentityStore.key`). */
    storeKeys: string;
    /** The one address a listing may name, and the port of the executor behind it. */
    hostAddress: string;
    hostPort: number;
}

/** A running index. */
export class HostingIndex {
    private child: ChildProcess | null = null;
    readonly url: string;
    /** The base URL an executor is configured with (`hostingIndex.configure`). */
    readonly indexUrl: string;
    readonly log: string[] = [];

    private constructor(readonly options: HostingIndexOptions) {
        this.url = `http://127.0.0.1:${options.port}`;
        this.indexUrl = `${this.url}/v1/index`;
    }

    static async start(options: HostingIndexOptions): Promise<HostingIndex> {
        const index = new HostingIndex(options);
        try {
            await index.run();
        } catch (error) {
            // A start that fails stops what it started: the caller never gets the index to stop.
            await index.stop();
            throw error;
        }
        return index;
    }

    private async run() {
        const o = this.options;
        const checkout = identityServicesCheckout();
        fs.rmSync(o.dir, { recursive: true, force: true });
        fs.mkdirSync(o.dir, { recursive: true });
        const at = (p: string) => JSON.stringify(path.join(checkout, "src", p));
        fs.writeFileSync(
            path.join(o.dir, "entry.ts"),
            `import { createOpenAPIApp } from ${at("openapi")};
import { errorHandler } from ${at("middleware/error-handler")};
import { defaultIndexDeps } from ${at("hosting-index/deps")};
import { createIndexRoutes } from ${at("hosting-index/routes")};

const app = createOpenAPIApp();
app.onError(errorHandler);
app.route("/v1/index", createIndexRoutes((env: any) => ({
  ...defaultIndexDeps(env),
  allowList: JSON.parse(env.E2E_ALLOWLIST),
  fetch: (input: any, init?: any) => {
    const url = typeof input === "string" ? input : input instanceof URL ? input.href : input.url;
    const from = env.E2E_HOST_ADDRESS;
    return fetch(url.startsWith(from) ? env.E2E_HOST_LOCAL + url.slice(from.length) : input, init);
  },
})));
export default { fetch: app.fetch };
`,
        );
        const toml = (v: string) => JSON.stringify(v);
        fs.writeFileSync(
            path.join(o.dir, "wrangler.toml"),
            [
                'name = "index-e2e"',
                'main = "entry.ts"',
                'compatibility_date = "2024-12-01"',
                'compatibility_flags = ["nodejs_compat"]',
                "[[d1_databases]]",
                'binding = "DB"',
                'database_name = "index-e2e"',
                'database_id = "local"',
                `migrations_dir = ${toml(path.join(checkout, "migrations"))}`,
                "[vars]",
                'ENVIRONMENT = "development"',
                // The seed is base64url of the bytes 0..31: a test key, as the repository's own dev config.
                'INDEX_SIGNING_KEY = "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8"',
                `STORE_URL = ${toml(o.storeUrl)}`,
                `STORE_HEAD_KEYS = ${toml(o.storeKeys)}`,
                'INDEX_APP_ORIGINS = "http://localhost:3100"',
                'CLOSED_BETA_FREE = "true"',
                `E2E_ALLOWLIST = ${toml(JSON.stringify(o.allowList))}`,
                `E2E_HOST_ADDRESS = ${toml(o.hostAddress)}`,
                `E2E_HOST_LOCAL = ${toml(`http://127.0.0.1:${o.hostPort}`)}`,
                "",
            ].join("\n"),
        );
        const wrangler = path.join(checkout, "node_modules", ".bin", "wrangler");
        const common = ["--config", path.join(o.dir, "wrangler.toml"), "--persist-to", path.join(o.dir, "state")];
        // Polling file watchers: wrangler watches its config and entry, and a machine whose users
        // already hold the inotify instances (`fs.inotify.max_user_instances`) would refuse it.
        const env = {
            ...toolEnv(),
            CI: "1",
            WRANGLER_SEND_METRICS: "false",
            NO_COLOR: "1",
            CHOKIDAR_USEPOLLING: "1",
        };
        execFileSync(wrangler, ["d1", "migrations", "apply", "DB", "--local", ...common], {
            cwd: o.dir,
            env,
            stdio: "inherit",
        });
        this.child = spawn(
            wrangler,
            ["dev", "--ip", "127.0.0.1", "--port", String(o.port), "--inspector-port", "0", ...common],
            // A group of its own: `stop` signals wrangler and the workerd it starts together.
            { cwd: o.dir, env, stdio: ["ignore", "pipe", "pipe"], detached: true },
        );
        const take = (d: Buffer) => this.log.push(...d.toString().split("\n").filter((l) => l.trim()));
        this.child.stdout!.on("data", take);
        this.child.stderr!.on("data", take);
        const deadline = Date.now() + 120_000;
        for (;;) {
            if (this.child.exitCode !== null) throw new Error(`wrangler exited: ${this.log.slice(-20).join("\n")}`);
            const up = await fetch(`${this.indexUrl}/health`).then((r) => r.ok, () => false);
            if (up) return;
            if (Date.now() > deadline) throw new Error(`the index did not start: ${this.log.slice(-20).join("\n")}`);
            await new Promise((r) => setTimeout(r, 200));
        }
    }

    /** Stops wrangler and its workerd: SIGTERM to the group, SIGKILL to it after 5 s. */
    async stop() {
        const child = this.child;
        this.child = null;
        if (!child?.pid) return;
        const signal = (s: NodeJS.Signals) => {
            try {
                process.kill(-child.pid!, s);
            } catch {
                // The group is gone already.
            }
        };
        signal("SIGTERM");
        const exited = new Promise<void>((resolve) => {
            if (child.exitCode !== null || child.signalCode !== null) resolve();
            else child.once("exit", () => resolve());
        });
        const late = await Promise.race([exited.then(() => false), new Promise<boolean>((r) => setTimeout(() => r(true), 5_000))]);
        // Also after wrangler exited: a workerd left in its group ends here.
        signal("SIGKILL");
        if (late) await exited;
    }
}
