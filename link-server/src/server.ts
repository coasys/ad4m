import path from "node:path";
import Fastify, { type FastifyInstance } from "fastify";
import compressPlugin from "@fastify/compress";
import corsPlugin from "@fastify/cors";
import websocketPlugin from "@fastify/websocket";
import { AuthManager, ChallengeStore } from "./auth.js";
import { LinkServerDB } from "./db.js";
import { LogTail, teeDestination } from "./log-tail.js";
import { loadMembrane } from "./membrane.js";
import { buildOperatorApp, type OperatorOptions } from "./operator.js";
import { SlidingWindowLimiter } from "./rate-limit.js";
import { registerRoutes, type RouteContext } from "./routes.js";
import { TelepresenceManager } from "./telepresence.js";
import { WsManager, type WsManagerOptions } from "./ws.js";

export interface ServerOptions {
  /** Directory the SQLite database lives in, or ":memory:" for an ephemeral in-memory DB (tests). */
  dataDir: string;
  /** How long issued JWTs (and their backing session rows) remain valid. Default 24h. */
  jwtExpirySeconds?: number;
  /** Grace period before a disconnected agent is marked offline. Default 5s. */
  telepresenceGraceMs?: number;
  /** Enable Fastify's pino logger. Default false (quiet, e.g. for tests). */
  logger?: boolean;
  /**
   * Where the log lines go when `logger` is on. Default stdout. Each line is
   * also kept in `logTail` for the operator's live log view.
   */
  logDestination?: { write(line: string): unknown };
  /**
   * When true, any DID that passes the challenge-response flow gets
   * auto-admitted to any room's ACL on first contact. Designed for
   * testing (wind tunnel) and open-community deployments. Default false.
   */
  autoAdmit?: boolean;
  /**
   * The identity store's multikeys of the universe (`identityStore.keys` of its seed). When not
   * empty, creating a room and joining by auto-admit need a membrane: a pass that one of these keys
   * signed, and a request signature by the device key the pass names. A member the ACL lists joins
   * without one. Default none: a self-hosted server runs without a membrane.
   */
  membraneStoreKeys?: string[];
  /**
   * Override the sliding-window rate limiter thresholds. Defaults: 100/min
   * per-IP auth, 300/min per-JWT room endpoints (commits included), 32 MiB/min
   * of commit bodies per JWT, 2000/min per-JWT `/missing` calls (a member's
   * fallback sync of a large room asks about 500 links a call). The commit
   * budget counts bytes, not commits: a publish of 100 000 links sends about
   * 19 MB of commit bodies and passes without a wait, while one member cannot
   * write more than 32 MiB a minute into a room. Tests use small windows here
   * to exercise 429 behavior in milliseconds instead of real minutes.
   */
  rateLimits?: {
    authIp?: { limit: number; windowMs: number };
    roomJwt?: { limit: number; windowMs: number };
    /** `limit` is in bytes of commit bodies. */
    commitBytes?: { limit: number; windowMs: number };
    missingJwt?: { limit: number; windowMs: number };
  };
  /** Maximum HTTP request body size. Default "10mb". */
  bodyLimit?: number;
  /** How often expired sessions get swept from the DB (ms). Default 900 000 (15 min). */
  sessionSweepIntervalMs?: number;
  /** WebSocket rate-limit and auth-timeout overrides. */
  wsOptions?: WsManagerOptions;
  /**
   * Builds the operator admission app (operator.ts) next to the public one.
   * The caller listens on it separately, on loopback only. Off by default.
   */
  operator?: OperatorOptions;
}

export interface BuiltServer {
  app: FastifyInstance;
  /** Present when `operator` was given; not listening until the caller says so. */
  operatorApp?: FastifyInstance;
  db: LinkServerDB;
  /** The recent log lines of both apps; present when `logger` is on. */
  logTail?: LogTail;
  close: () => Promise<void>;
}

/**
 * Builds (but does not start listening on) a fully-wired link-server:
 * SQLite storage, DID auth, ACL, OR-Set link sync, WebSocket telepresence,
 * and E2E encryption. Call `app.listen(...)` on the result, or use
 * `close()` to tear everything down (used heavily by tests).
 */
export async function buildServer(opts: ServerOptions): Promise<BuiltServer> {
  // Before the database opens: a missing package must stop the start with nothing half-built.
  if ((opts.membraneStoreKeys ?? []).length > 0) await loadMembrane();
  const dbPath = opts.dataDir === ":memory:" ? ":memory:" : path.join(opts.dataDir, "data.sqlite");
  const db = new LinkServerDB(dbPath);

  // One destination for both apps, so the operator's log view shows the
  // public app's lines and its own.
  const logTail = opts.logger ? new LogTail() : undefined;
  const logger = logTail
    ? { stream: teeDestination(opts.logDestination ?? process.stdout, logTail) }
    : false;

  const app = Fastify({
    logger,
    bodyLimit: opts.bodyLimit ?? 10 * 1024 * 1024, // 10 MiB
  });
  // Compresses JSON answers (above 1 kB) for a client that sends
  // Accept-Encoding: the Deno host's fetch sends it and decodes br/gzip. A
  // client that sends none gets the uncompressed body, as before. Request
  // bodies stay uncompressed: decompressing them would let a small upload
  // grow past bodyLimit.
  await app.register(compressPlugin, { globalDecompression: false });
  // Any origin may call: a language that runs in a browser (the web
  // executor) calls from the page's origin. Auth is a bearer JWT in a
  // header, never a cookie, so a page gets nothing it could not get with its
  // own token. The operator app is a separate Fastify instance and keeps its
  // own origin check (operator.ts).
  await app.register(corsPlugin, {
    origin: "*",
    methods: ["GET", "POST", "DELETE"],
    exposedHeaders: ["Retry-After"],
  });
  await app.register(websocketPlugin, {
    options: {
      // Cap inbound WebSocket frames at 1 MiB — link diffs and telepresence
      // signals are small JSON payloads; anything larger signals a misbehaving
      // client or an attack. The `ws` library closes the socket with 1009
      // (message too big) when a frame exceeds this limit.
      maxPayload: 1 * 1024 * 1024,
    },
  });

  const auth = new AuthManager(db, { jwtExpirySeconds: opts.jwtExpirySeconds });
  const challenges = new ChallengeStore();
  const telepresence = new TelepresenceManager({ graceMs: opts.telepresenceGraceMs });
  const ws = new WsManager(auth, telepresence, opts.wsOptions);

  const rateLimits = {
    authIp: new SlidingWindowLimiter(
      opts.rateLimits?.authIp?.limit ?? 100,
      opts.rateLimits?.authIp?.windowMs ?? 60_000
    ),
    roomJwt: new SlidingWindowLimiter(
      opts.rateLimits?.roomJwt?.limit ?? 300,
      opts.rateLimits?.roomJwt?.windowMs ?? 60_000
    ),
    commitBytes: new SlidingWindowLimiter(
      opts.rateLimits?.commitBytes?.limit ?? 32 * 1024 * 1024,
      opts.rateLimits?.commitBytes?.windowMs ?? 60_000
    ),
    missingJwt: new SlidingWindowLimiter(
      opts.rateLimits?.missingJwt?.limit ?? 2000,
      opts.rateLimits?.missingJwt?.windowMs ?? 60_000
    ),
  };

  const ctx: RouteContext = {
    db, auth, challenges, ws, telepresence, rateLimits,
    autoAdmit: opts.autoAdmit ?? false,
    membraneStoreKeys: opts.membraneStoreKeys ?? [],
  };
  registerRoutes(app, ctx);
  ws.register(app);

  const operatorApp = opts.operator
    ? await buildOperatorApp(
        { db, auth, ws, telepresence, logTail, autoAdmit: opts.autoAdmit ?? false },
        { logger, ...opts.operator }
      )
    : undefined;

  const admission = opts.autoAdmit ? "auto" : "allowlist";
  app.log.info({ admission }, `admission mode: ${admission}`);
  app.log.info(
    { membraneStoreKeys: ctx.membraneStoreKeys.length },
    ctx.membraneStoreKeys.length > 0 ? "membrane on: room creation and auto-admit need a pass" : "membrane off"
  );

  // Periodic sweep of expired JWT sessions from the DB.
  const sweepInterval = setInterval(() => {
    db.sweepExpiredSessions();
  }, opts.sessionSweepIntervalMs ?? 15 * 60 * 1000);
  sweepInterval.unref();

  app.addHook("onClose", async () => {
    clearInterval(sweepInterval);
    challenges.close();
    telepresence.close();
    rateLimits.authIp.close();
    rateLimits.roomJwt.close();
    rateLimits.commitBytes.close();
    rateLimits.missingJwt.close();
    ws.closeAll();
    db.close();
  });

  return {
    app,
    operatorApp,
    db,
    logTail,
    close: async () => {
      // The operator app shares the DB the public app's onClose closes.
      await operatorApp?.close();
      await app.close();
    },
  };
}
