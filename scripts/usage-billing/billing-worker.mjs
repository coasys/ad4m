// The platform's real billing Worker, run locally for the usage tests of the executor.
//
// It builds the billing Worker and the api Worker (the one billing reaches through the
// ACCOUNTS service binding) from the platform repo and runs both in one Miniflare, the engine
// behind `wrangler dev --local`. Nothing talks to a Cloudflare account. The platform repo is
// only read.
//
//   node billing-worker.mjs --platform <repo> --state <dir> --port <n> --control-port <n>
//
// The secrets come from the environment (the test makes throwaway values):
//   SERVICE_TOKEN, SERVICE_HMAC_SECRET  (each at least 32 characters)
//
// D1 is persisted under <state> (`resourcePersistencePath`), so a stopped and restarted Worker keeps its ledger.
// When the Worker listens, the script prints `READY` on stdout. A second, loopback-only
// control server (the test's way to seed and to read the ledger) takes:
//   POST /seed    {did, accountId, grantMicro, rates: {op: microPerUnit}}   -> {ok: true}
//   GET  /ledger  -> {batches: [...], usageEntries: [...], balances: [...]}
//   POST /stop    -> stops Workers and exits

import { generateKeyPairSync, randomBytes } from "node:crypto";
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
const serviceToken = process.env.SERVICE_TOKEN;
const hmacSecret = process.env.SERVICE_HMAC_SECRET;
if (!serviceToken || !hmacSecret) throw new Error("SERVICE_TOKEN and SERVICE_HMAC_SECRET must be set");

const fromBilling = createRequire(join(platform, "apps/billing/package.json"));
const fromLedger = createRequire(join(platform, "packages/ledger-core/package.json"));
const { build } = fromBilling("esbuild");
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

const apiToken = randomBytes(32).toString("hex");
const apiOrigin = "https://api.example.test";
const signingJwk = {
  ...generateKeyPairSync("ed25519").privateKey.export({ format: "jwk" }),
  kid: `local-${randomBytes(4).toString("hex")}`,
};

const apiWorker = {
  name: "coasys-api",
  compatibilityDate: "2026-12-01",
  modules: [{ type: "ESModule", path: "index.js", contents: await bundle(join(platform, "apps/api/src/index.ts")) }],
  d1Databases: { DB: "api-db" },
  bindings: {
    API_ORIGIN: apiOrigin,
    CORS_ORIGINS: "https://app.example.test",
    IDENTITY_STORE_URL: "https://identity-store.example.test",
    IDENTITY_STORE_KEYS: throwawayDidKey(),
    VOUCH_KEYS: throwawayDidKey(),
    SESSION_SIGNING_JWK: JSON.stringify(signingJwk),
    INTERNAL_SERVICE_TOKEN: apiToken,
  },
};

const billingWorker = {
  name: "coasys-billing",
  compatibilityDate: "2026-12-01",
  modules: [{ type: "ESModule", path: "index.js", contents: await bundle(join(platform, "apps/billing/src/index.ts")) }],
  d1Databases: { BILLING_DB: "billing-db" },
  serviceBindings: { ACCOUNTS: "coasys-api" },
  bindings: {
    LEDGER_UNIT: "credit",
    SERVICE_TOKEN: serviceToken,
    SERVICE_HMAC_SECRET: hmacSecret,
    INTERNAL_SERVICE_TOKEN: apiToken,
    API_ORIGIN: apiOrigin,
    SESSION_AUDIENCE: "coasys-platform",
    SESSION_PUBLIC_KEYS: JSON.stringify({
      keys: [{ kty: "OKP", crv: "Ed25519", kid: signingJwk.kid, x: signingJwk.x }],
    }),
    CORS_ORIGINS: "https://app.example.test",
  },
};

// Miniflare 5 takes a new option shape; the converter reads the one the platform tests use.
const options = convertV4MiniflareOptions({
  host: "127.0.0.1",
  port: Number(args.port),
  workers: [billingWorker, apiWorker],
});
// Without this root the D1 files live in a temporary folder of this process.
options.resourcePersistencePath = state;
const mf = new Miniflare(options);
await mf.ready;

const billingDb = await mf.getD1Database("BILLING_DB", "coasys-billing");
const apiDb = await mf.getD1Database("DB", "coasys-api");

async function migrate(db, file) {
  await db.batch(statements(file).map((sql) => db.prepare(sql)));
}
await migrate(billingDb, join(platform, "packages/ledger-core/migrations/0001_init.sql"));
await migrate(apiDb, join(platform, "apps/api/migrations/0001_init.sql"));

/** Seeds an account, a grant and rates; safe to call twice. */
async function seed({ did, accountId, grantMicro = 0, rates = {} }) {
  const now = Date.now();
  const writes = [
    apiDb
      .prepare(
        `INSERT OR IGNORE INTO accounts (id, did, status, plan_id, terms_version, terms_accepted_at, created_at, updated_at)
         VALUES (?, ?, 'active', 'free', 'test', 1, 1, 1)`,
      )
      .bind(accountId, did),
  ];
  await apiDb.batch(writes);
  const ledger = [];
  if (grantMicro > 0) {
    ledger.push(
      billingDb
        .prepare(
          `INSERT OR IGNORE INTO ledger_entries (account_id, bucket, delta_micro, kind, ref, idempotency_key, created_at)
           VALUES (?, 'top_up', ?, 'purchase', '', ?, ?)`,
        )
        .bind(accountId, grantMicro, `seed:${accountId}`, now),
      billingDb
        .prepare(
          `INSERT INTO balances (account_id, bucket, micro) VALUES (?, 'top_up', ?)
           ON CONFLICT (account_id, bucket) DO NOTHING`,
        )
        .bind(accountId, grantMicro),
    );
  }
  for (const [op, micro] of Object.entries(rates)) {
    ledger.push(
      billingDb
        .prepare(`INSERT OR REPLACE INTO rates (op, micro_per_unit, effective_from) VALUES (?, ?, 0)`)
        .bind(op, micro),
    );
  }
  if (ledger.length > 0) await billingDb.batch(ledger);
}

async function ledger() {
  const rows = async (sql) => (await billingDb.prepare(sql).all()).results;
  return {
    batches: await rows("SELECT * FROM usage_batches ORDER BY received_at, batch_id"),
    lines: await rows("SELECT * FROM usage_lines ORDER BY batch_id, seq"),
    usageEntries: await rows("SELECT * FROM ledger_entries WHERE kind = 'usage' ORDER BY id"),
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
      await seed(JSON.parse(await body(req)));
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
