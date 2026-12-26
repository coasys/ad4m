// The platform's real Worker (accounts, key login and the ledger in one Worker and one D1),
// run locally for the usage tests of the executor.
//
// It builds the Worker from the platform repo and runs it in Miniflare, the engine behind
// `wrangler dev --local`. Nothing talks to a Cloudflare account. The platform repo is only read.
//
//   node billing-worker.mjs --platform <repo> --state <dir> --port <n> --control-port <n>
//
// The secret comes from the environment (the test makes a throwaway value):
//   EXECUTOR_TOKEN_KEY  (at least 32 characters; the Worker's key for instance tokens)
//
// D1 is persisted under <state> (`resourcePersistencePath`), so a stopped and restarted Worker keeps its ledger.
// When the Worker listens, the script prints `READY` on stdout. A second, loopback-only
// control server (the test's way to seed and to read the ledger) takes:
//   POST /seed    {did, accountId, instance}          -> {ok: true, token}   (an active account and its
//                  `hosted_executors` row; `token` is the instance token, the executor's `internal_api_token`.
//                  This script is the one place that mints it: `<instance>.<hex HMAC-SHA256(key, "ad4m-instance-token:" + instance)>`)
//   POST /grant   {accountId, micro, key}             -> {ok: true}   (a top up, once per key)
//   POST /rate    {name, micro_per_unit}              -> {ok: true}   (a price in force from the start; the usage reply's `rates` lists it)
//   GET  /ledger  -> {usage: [...], usageEntries: [...], grants: [...], balances: [...]}
//   POST /stop    -> stops Workers and exits

import { createHmac, generateKeyPairSync, randomBytes } from "node:crypto";
import { readFileSync } from "node:fs";
import { createServer } from "node:http";
import { createRequire } from "node:module";
import { join, resolve } from "node:path";
import { parseArgs } from "node:util";

const { values: args } = parseArgs({
  options: {
    platform: { type: "string" },
    state: { type: "string" },
    port: { type: "string" },
    "control-port": { type: "string" },
  },
});
for (const key of ["platform", "state", "port", "control-port"]) {
  if (!args[key]) throw new Error(`--${key} is required`);
}
const platform = resolve(args.platform);
const state = resolve(args.state);
// Miniflare writes a `.wrangler` cache into the working folder; keep it in the state folder.
process.chdir(state);
const tokenKey = process.env.EXECUTOR_TOKEN_KEY;
// The Worker's MIN_SECRET_LENGTH (apps/api/src/service-auth.ts).
if (!tokenKey || tokenKey.length < 32) throw new Error("EXECUTOR_TOKEN_KEY must be set (at least 32 characters)");

/** The instance token the Worker accepts (apps/api/src/services/instance-token.ts). */
function mintInstanceToken(instance) {
  const mac = createHmac("sha256", tokenKey).update(`ad4m-instance-token:${instance}`).digest("hex");
  return `${instance}.${mac}`;
}

const fromApi = createRequire(join(platform, "apps/api/package.json"));
const fromLedger = createRequire(join(platform, "packages/ledger-core/package.json"));
const { build } = fromApi("esbuild");
const { Miniflare, convertV4MiniflareOptions } = fromLedger("miniflare");

const ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

/** A throwaway `did:key` for the api Worker's identity store key. */
function throwawayDidKey() {
  const { publicKey } = generateKeyPairSync("ed25519");
  const raw = Buffer.from(publicKey.export({ format: "jwk" }).x, "base64url");
  let n = BigInt(`0x${Buffer.concat([Buffer.from([0xed, 0x01]), raw]).toString("hex")}`);
  let text = "";
  while (n > 0n) {
    text = ALPHABET[Number(n % 58n)] + text;
    n /= 58n;
  }
  return `did:key:z${text}`;
}

/** One Worker source as one ES module, bundled in memory. */
async function bundle(entry) {
  const result = await build({
    entryPoints: [entry],
    bundle: true,
    write: false,
    format: "esm",
    platform: "neutral",
    target: "es2023",
    conditions: ["workerd", "worker", "browser"],
    mainFields: ["module", "main"],
    logLevel: "silent",
  });
  return result.outputFiles[0].text;
}

/** A migration file as single statements; a trigger body ends at `END;`. */
function statements(file) {
  const text = readFileSync(file, "utf8")
    .split("\n")
    .map((line) => line.replace(/--.*$/, ""))
    .join("\n");
  const out = [];
  let current = "";
  let inTrigger = false;
  for (const part of text.split(";")) {
    current += (current ? ";" : "") + part;
    const head = current.trim();
    if (head === "") {
      current = "";
      continue;
    }
    if (/^CREATE\s+(TEMP\s+|TEMPORARY\s+)?TRIGGER\b/i.test(head)) inTrigger = true;
    if (inTrigger && !/\bEND\s*$/i.test(head)) continue;
    inTrigger = false;
    out.push(head);
    current = "";
  }
  if (current.trim()) out.push(current.trim());
  return out;
}

const apiOrigin = "https://api.example.test";
const signingJwk = {
  ...generateKeyPairSync("ed25519").privateKey.export({ format: "jwk" }),
  kid: `local-${randomBytes(4).toString("hex")}`,
};

const worker = {
  name: "coasys-api",
  compatibilityDate: "2026-12-01",
  modules: [{ type: "ESModule", path: "index.js", contents: await bundle(join(platform, "apps/api/src/index.ts")) }],
  d1Databases: { DB: "platform-db" },
  bindings: {
    API_ORIGIN: apiOrigin,
    CORS_ORIGINS: "https://app.example.test",
    IDENTITY_STORE_URL: "https://identity-store.example.test",
    IDENTITY_STORE_KEYS: throwawayDidKey(),
    VOUCH_KEYS: throwawayDidKey(),
    SESSION_SIGNING_JWK: JSON.stringify(signingJwk),
    LEDGER_UNIT: "credit",
    EXECUTOR_TOKEN_KEY: tokenKey,
  },
};

// Miniflare 5 takes a new option shape; the converter reads the old one.
const options = convertV4MiniflareOptions({
  host: "127.0.0.1",
  port: Number(args.port),
  workers: [worker],
});
// Without this root the D1 files live in a temporary folder of this process.
options.resourcePersistencePath = state;
const mf = new Miniflare(options);
await mf.ready;

const db = await mf.getD1Database("DB", "coasys-api");
await db.batch(
  [
    "0001_init.sql",
    "0002_executor_hosting.sql",
    "0003_billing.sql",
    "0004_executors.sql",
    "0005_reconcile.sql",
    "0006_rates.sql",
  ].flatMap((file) =>
    statements(join(platform, "apps/api/migrations", file)).map((sql) => db.prepare(sql)),
  ),
);

/** Seeds an active account and its executor instance; safe to call twice. Returns the instance token. */
async function seed({ did, accountId, instance }) {
  await db
    .prepare(
      `INSERT OR IGNORE INTO accounts (id, did, status, plan_id, terms_version, terms_accepted_at, created_at, updated_at)
       VALUES (?, ?, 'active', 'free', 'test', 1, 1, 1)`,
    )
    .bind(accountId, did)
    .run();
  await db
    .prepare(
      `INSERT OR IGNORE INTO hosted_executors (account_id, instance, host, state, created_at, updated_at)
       VALUES (?, ?, 'local', 'active', 1, 1)`,
    )
    .bind(accountId, instance)
    .run();
  return mintInstanceToken(instance);
}

/** A top up the platform made. The ledger counts a key once. */
async function grant({ accountId, micro, key }) {
  const [inserted] = await db.batch([
    db
      .prepare(
        `INSERT OR IGNORE INTO ledger_entries (account_id, bucket, delta_micro, kind, ref, idempotency_key, created_at)
         VALUES (?, 'top_up', ?, 'purchase', '', ?, ?)`,
      )
      .bind(accountId, micro, `grant:${key}`, Date.now()),
  ]);
  if (inserted.meta.changes === 0) return;
  await db
    .prepare(
      `INSERT INTO balances (account_id, bucket, micro) VALUES (?, 'top_up', ?)
       ON CONFLICT (account_id, bucket) DO UPDATE SET micro = micro + excluded.micro`,
    )
    .bind(accountId, micro)
    .run();
}

/** A price of the platform's list, in force from the start of time. The `/v1/internal/usage` reply lists it. */
async function rate({ name, micro_per_unit }) {
  await db
    .prepare(
      `INSERT OR REPLACE INTO rates (name, effective_from, micro_per_unit, created_at) VALUES (?, 0, ?, ?)`,
    )
    .bind(name, micro_per_unit, Date.now())
    .run();
}

async function ledger() {
  const rows = async (sql) => (await db.prepare(sql).all()).results;
  return {
    usage: await rows("SELECT * FROM usage_entries ORDER BY received_at, key"),
    usageEntries: await rows("SELECT * FROM ledger_entries WHERE kind = 'usage' ORDER BY id"),
    grants: await rows("SELECT * FROM ledger_entries WHERE delta_micro > 0 ORDER BY id"),
    balances: await rows("SELECT * FROM balances"),
  };
}

const body = (req) =>
  new Promise((done) => {
    let text = "";
    req.on("data", (chunk) => (text += chunk));
    req.on("end", () => done(text));
  });

const control = createServer(async (req, res) => {
  try {
    const url = new URL(req.url, "http://control");
    let reply = { ok: true };
    if (req.method === "POST" && url.pathname === "/seed") {
      reply = { ok: true, token: await seed(JSON.parse(await body(req))) };
    } else if (req.method === "POST" && url.pathname === "/grant") {
      await grant(JSON.parse(await body(req)));
    } else if (req.method === "POST" && url.pathname === "/rate") {
      await rate(JSON.parse(await body(req)));
    } else if (req.method === "GET" && url.pathname === "/ledger") {
      reply = await ledger();
    } else if (req.method === "POST" && url.pathname === "/stop") {
      res.writeHead(200, { "content-type": "application/json" }).end(JSON.stringify(reply));
      await mf.dispose();
      process.exit(0);
    } else {
      res.writeHead(404).end();
      return;
    }
    res.writeHead(200, { "content-type": "application/json" }).end(JSON.stringify(reply));
  } catch (error) {
    res.writeHead(500).end(String(error?.stack ?? error));
  }
});
control.listen(Number(args["control-port"]), "127.0.0.1", () => console.log("READY"));
