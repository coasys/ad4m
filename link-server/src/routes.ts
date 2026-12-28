import type { FastifyInstance, FastifyReply, FastifyRequest, RequestPayload } from "fastify";
import { Readable, Transform } from "node:stream";
import { didToPublicKey, hashMessageForVerify, verifyHex, type AuthManager, type ChallengeStore } from "./auth.js";
import type { LinkServerDB } from "./db.js";
import { MEMBRANE_HEADER, MembraneError, verifyMembrane, type MembranePass } from "./membrane.js";
import type { SealedBox } from "./encryption.js";
import type { SlidingWindowLimiter } from "./rate-limit.js";
import type { TelepresenceManager } from "./telepresence.js";
import type { BatchCommit, LogEntry, RoomParams } from "./types.js";
import type { WsManager } from "./ws.js";

export interface RouteContext {
  db: LinkServerDB;
  auth: AuthManager;
  challenges: ChallengeStore;
  ws: WsManager;
  telepresence: TelepresenceManager;
  autoAdmit: boolean;
  /**
   * The identity store's multikeys. When not empty, creating a room and joining by auto-admit need a
   * membrane (header `X-Coasys-Membrane`) from a pass one of these keys signed. Empty: no membrane.
   */
  membraneStoreKeys: readonly string[];
  rateLimits: {
    authIp: SlidingWindowLimiter;
    roomJwt: SlidingWindowLimiter;
    /** Commit body bytes per JWT and window. */
    commitBytes: SlidingWindowLimiter;
    missingJwt: SlidingWindowLimiter;
  };
}

function bearerToken(request: FastifyRequest): string | undefined {
  const header = request.headers.authorization;
  if (!header || !header.startsWith("Bearer ")) return undefined;
  return header.slice("Bearer ".length);
}

/** preHandler: verifies the JWT + live ACL membership, stashes claims on the request. */
function requireAuth(ctx: RouteContext) {
  return async (request: FastifyRequest, reply: FastifyReply): Promise<void> => {
    const { roomId } = request.params as RoomParams;
    const result = await ctx.auth.authenticate(bearerToken(request), roomId);
    if (!result.ok) {
      reply.code(result.status).send({ error: result.error });
      return;
    }
    request.authClaims = { did: result.did, roomId: result.roomId, token: result.token };
  };
}

/** preHandler: requires the authenticated agent to be the room's admin. Must run after requireAuth. */
function requireAdmin(ctx: RouteContext) {
  return async (request: FastifyRequest, reply: FastifyReply): Promise<void> => {
    const claims = request.authClaims!;
    const room = ctx.db.getRoom(claims.roomId);
    if (!room || room.admin_did !== claims.did) {
      reply.code(403).send({ error: "admin only" });
      return;
    }
  };
}

function isSealedBox(value: unknown): value is SealedBox {
  const box = value as Partial<SealedBox> | null;
  return (
    !!box &&
    typeof box === "object" &&
    typeof box.ephemeralPublicKey === "string" &&
    typeof box.nonce === "string" &&
    typeof box.ciphertext === "string"
  );
}

/** The ACL members lacking one or more of the room's key versions, by DID. */
function membersMissingKeys(
  ctx: Pick<RouteContext, "db">,
  roomId: string
): Array<{ did: string; missingVersions: number[] }> {
  const latestVersion = ctx.db.getLatestKeyVersion(roomId);
  if (latestVersion === 0) return [];
  const held = ctx.db.getAllMemberKeyVersions(roomId);
  const expected = Array.from({ length: latestVersion }, (_, i) => i + 1);
  const missing: Array<{ did: string; missingVersions: number[] }> = [];
  for (const row of ctx.db.getAcl(roomId)) {
    const has = new Set(held.get(row.did) ?? []);
    const missingVersions = expected.filter((v) => !has.has(v));
    if (missingVersions.length > 0) missing.push({ did: row.did, missingVersions });
  }
  return missing;
}

/**
 * Takes a DID out of a room: ACL row, sessions and open sockets, so access ends at once on every path.
 * Returns false when the DID was not a member (sessions and sockets are still cleared).
 */
export function removeMember(ctx: Pick<RouteContext, "db" | "auth" | "ws">, roomId: string, did: string): boolean {
  const removed = ctx.db.removeAcl(roomId, did);
  ctx.auth.revokeSessionsForDid(roomId, did);
  ctx.ws.disconnectDid(roomId, did);
  return removed;
}

function rateLimitHook(
  limiter: SlidingWindowLimiter,
  keyOf: (request: FastifyRequest) => string,
  costOf: (request: FastifyRequest) => number = () => 1
) {
  return async (request: FastifyRequest, reply: FastifyReply): Promise<void> => {
    const check = limiter.check(keyOf(request), costOf(request));
    if (!check.allowed) {
      reply
        .header("Retry-After", String(check.retryAfterSec))
        .code(429)
        .send({ error: "rate limit exceeded", retryAfterSec: check.retryAfterSec });
    }
  };
}

function ipRateLimit(limiter: SlidingWindowLimiter) {
  return rateLimitHook(limiter, (request) => request.ip);
}

function jwtRateLimit(limiter: SlidingWindowLimiter, costOf?: (request: FastifyRequest) => number) {
  return rateLimitHook(limiter, (request) => request.authClaims?.token ?? request.ip, costOf);
}

/**
 * Counts the bytes of a request's body as they arrive (`receivedBytes`), so
 * a body is charged its size on the wire, with or without Content-Length.
 */
async function countBody(request: FastifyRequest, _reply: FastifyReply, payload: RequestPayload): Promise<RequestPayload> {
  request.receivedBytes = 0;
  const counted = new Transform({
    transform(chunk: Buffer, _encoding, callback) {
      request.receivedBytes! += chunk.length;
      callback(null, chunk);
    },
  });
  payload.on("error", (err) => counted.destroy(err));
  return payload.pipe(counted);
}

/** The most bytes an auth request carries: a DID, a challenge and a signature. */
const AUTH_BODY_MAX_BYTES = 16 * 1024;

/** Keeps the bytes of an auth request's body (`rawBody`), which the membrane's body hash covers, and passes them on to the parser. */
async function keepBody(request: FastifyRequest, _reply: FastifyReply, payload: RequestPayload): Promise<RequestPayload> {
  const chunks: Uint8Array[] = [];
  let size = 0;
  for await (const chunk of payload as AsyncIterable<Buffer | string>) {
    const buffer = typeof chunk === "string" ? Buffer.from(chunk) : chunk;
    size += buffer.length;
    if (size > AUTH_BODY_MAX_BYTES) {
      throw Object.assign(new Error("request body is too large"), { statusCode: 413 });
    }
    chunks.push(new Uint8Array(buffer));
  }
  request.rawBody = new Uint8Array(Buffer.concat(chunks));
  return Readable.from([request.rawBody]);
}

/** The bytes of a request's body, as `countBody` counted them. */
function bodyBytes(request: FastifyRequest): number {
  return request.receivedBytes ?? 0;
}

/**
 * The JSON one `/render` or `/sync` page carries, in bytes. A page is about
 * 3 s at the 0.36 MB/s one connection to a far server gets, before
 * compression. The server sizes pages; a client cannot. A page stops before
 * the entry that would cross it, unless the page is empty: an entry larger
 * than this goes alone, never split.
 */
export const PAGE_BYTES = 1_000_000;

/**
 * The most link hashes one page carries, however small its entries are. An
 * entry with more hashes than this goes alone on a page, never split.
 */
export const MAX_PAGE_ITEMS = 5000;

/** The most hashes one `/missing` call asks about. */
export const MAX_MISSING_HASHES = 10_000;

/** Pages `entries`: stops before the entry that would make the page full, and names the last sequence sent as `next`. */
function page(entries: IterableIterator<LogEntry>): { entries: LogEntry[]; next: number | null } {
  const out: LogEntry[] = [];
  let items = 0;
  let bytes = 0;
  for (const entry of entries) {
    const count = entry.added.length + entry.removed.length;
    // The entry's JSON: its batch, and each hash quoted with a comma.
    const size = entry.batch.ciphertext.length + entry.batch.nonce.length + count * 67 + 200;
    if (out.length > 0 && (items + count > MAX_PAGE_ITEMS || bytes + size > PAGE_BYTES)) {
      return { entries: out, next: out[out.length - 1].sequence };
    }
    items += count;
    bytes += size;
    out.push(entry);
  }
  return { entries: out, next: null };
}

const LINK_HASH = /^[0-9a-f]{64}$/;

function isHashList(value: unknown): value is string[] {
  return Array.isArray(value) && value.every((h) => typeof h === "string" && LINK_HASH.test(h));
}

/** Whether `value` is canonical base64 (padded): the database keeps it as sent and serves it to every member. */
function isBase64(value: unknown): value is string {
  return typeof value === "string" && Buffer.from(value, "base64").toString("base64") === value;
}

/** A commit's body, or an error message. Only the batch fields: anything beside them would be stored in the clear. */
function parseCommit(body: Record<string, unknown>): BatchCommit | string {
  const { batch, added, removed } = body as Partial<BatchCommit>;
  if (Object.keys(body).some((key) => key !== "batch" && key !== "added" && key !== "removed")) {
    return "a commit carries only batch, added and removed";
  }
  if (
    !batch || typeof batch !== "object" || Object.keys(batch).length !== 3 ||
    !isBase64(batch.ciphertext) || !isBase64(batch.nonce) ||
    !(Number.isSafeInteger(batch.key_version) && batch.key_version > 0)
  ) {
    return "batch must be exactly {ciphertext, nonce, key_version}: base64, base64 and a positive integer";
  }
  if (!isHashList(added) || !isHashList(removed)) {
    return "added and removed must be arrays of link hashes (64 lowercase hex characters)";
  }
  if (added.length === 0 && removed.length === 0) {
    return "commit must contain at least one addition or removal";
  }
  return { batch, added, removed };
}

/** A non-negative integer query parameter, `fallback` when absent, null when malformed. */
function sequenceParam(raw: string | undefined, fallback: number): number | null {
  if (raw === undefined) return fallback;
  return /^\d+$/.test(raw) && Number.isSafeInteger(Number(raw)) ? Number(raw) : null;
}

/** Whether `did` lacks a version of the room's key, so a member holding it has to grant it. */
function lacksRoomKey(ctx: Pick<RouteContext, "db">, roomId: string, did: string): boolean {
  return ctx.db.getAllRoomKeys(roomId, did).length < ctx.db.getLatestKeyVersion(roomId);
}

export function registerRoutes(app: FastifyInstance, ctx: RouteContext): void {
  // ---- health check (public, unauthenticated) ----

  app.get("/health", async (_request, reply) => {
    return reply.send({ status: "ok" });
  });

  // ---- auth: DID challenge-response ----

  app.post(
    "/rooms/:roomId/auth",
    { preParsing: keepBody, preHandler: ipRateLimit(ctx.rateLimits.authIp) },
    async (request, reply) => {
      const { roomId } = request.params as RoomParams;
      const body = request.body as {
        did?: string;
        challenge?: string;
        signature?: string;
      } | null;

      if (!body || typeof body.did !== "string") {
        return reply.code(400).send({ error: "did is required" });
      }
      try {
        didToPublicKey(body.did);
      } catch {
        return reply.code(400).send({ error: "invalid did:key" });
      }

      // Step 1: no challenge/signature yet -> issue a fresh nonce.
      if (body.challenge === undefined && body.signature === undefined) {
        const challenge = ctx.challenges.create(roomId, body.did);
        return reply.send({ challenge });
      }

      if (typeof body.challenge !== "string" || typeof body.signature !== "string") {
        return reply.code(400).send({ error: "challenge and signature are required" });
      }

      // Step 2: verify the signed challenge.
      const challengeValid = ctx.challenges.consume(roomId, body.did, body.challenge);
      if (!challengeValid) {
        return reply.code(401).send({ error: "invalid or expired challenge" });
      }
      const pubkey = didToPublicKey(body.did);
      // The AD4M executor's agentSignStringHex signs SHA-256(message),
      // not the raw message bytes. Hash the challenge to match.
      const challengeHash = hashMessageForVerify(body.challenge);
      const sigValid = await verifyHex(pubkey, challengeHash, body.signature);
      if (!sigValid) {
        return reply.code(401).send({ error: "invalid signature" });
      }

      // Creating a room and joining by auto-admit are the two ways in that need a vouched identity;
      // a member the ACL lists signs in without a pass.
      const room = ctx.db.getRoom(roomId);
      const member = room !== undefined && ctx.db.isMember(roomId, body.did);
      let pass: MembranePass | undefined;
      if (ctx.membraneStoreKeys.length > 0 && !member && (room === undefined || ctx.autoAdmit)) {
        try {
          pass = await verifyMembrane(String(request.headers[MEMBRANE_HEADER] ?? ""), {
            aud: String(request.headers.host ?? ""),
            method: request.method,
            path: request.url.split("?")[0],
            body: request.rawBody ?? new Uint8Array(0),
            now: Math.floor(Date.now() / 1000),
            storeKeys: ctx.membraneStoreKeys,
          });
        } catch (e) {
          if (!(e instanceof MembraneError)) throw e;
          const reason = request.headers[MEMBRANE_HEADER] === undefined ? "missing" : e.reason;
          return reply.code(401).send({ error: "membrane-required", reason });
        }
      }
      if (!room) {
        ctx.db.createRoom(roomId, body.did, pass?.did ?? null);
        ctx.db.addAcl(roomId, body.did);
      } else if (!member) {
        if (ctx.autoAdmit) {
          ctx.db.addAcl(roomId, body.did);
        } else {
          return reply
            .code(403)
            .send({ error: "not authorized for this room; ask the admin to add your DID to the ACL" });
        }
      }

      const { token, expiresAt } = await ctx.auth.issueSession(body.did, roomId);
      // A member joins without the room's keys, and its WebSocket may never
      // connect (the joiner's catch-up can fail first). `key-needed` tells the
      // members online to grant them; it is not presence, so a sign-in does
      // not make the DID an online peer.
      if (lacksRoomKey(ctx, roomId, body.did)) {
        ctx.ws.broadcast(roomId, { type: "key-needed", did: body.did }, { excludeDid: body.did });
      }
      return reply.send({ token, expiresAt });
    }
  );

  // ---- commit ----

  app.post(
    "/rooms/:roomId/commit",
    {
      preParsing: countBody,
      preHandler: [
        requireAuth(ctx),
        jwtRateLimit(ctx.rateLimits.roomJwt),
        jwtRateLimit(ctx.rateLimits.commitBytes, bodyBytes),
      ],
    },
    async (request, reply) => {
      const claims = request.authClaims!;
      const body = request.body as Record<string, unknown> | null;
      if (!body || typeof body !== "object" || Array.isArray(body)) {
        return reply.code(400).send({ error: "request body must be a commit object" });
      }
      const commit = parseCommit(body);
      if (typeof commit === "string") return reply.code(400).send({ error: commit });

      const entry = ctx.db.commit(claims.roomId, commit, claims.did);
      // A commit that changed nothing (a resend) has no place in the log, so
      // its answer names no sequence.
      if (!entry) return reply.send({});

      ctx.ws.broadcast(claims.roomId, { type: "diff", entry }, { excludeDid: claims.did });

      return reply.send({ sequence: entry.sequence, revision: entry.revision });
    }
  );

  // ---- sync / render / revision / peers ----

  // Both routes are paged; see README, "Paged snapshot, then tail".
  app.get(
    "/rooms/:roomId/sync",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const since = sequenceParam((request.query as { since?: string }).since, 0);
      if (since === null) return reply.code(400).send({ error: "since must be a non-negative integer" });
      const { sequence } = ctx.db.head(claims.roomId);
      return reply.send({ ...page(ctx.db.entriesSince(claims.roomId, since)), sequence });
    }
  );

  app.get(
    "/rooms/:roomId/render",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const query = request.query as { after?: string; upto?: string };
      const head = ctx.db.head(claims.roomId).sequence;
      // The first page pins the snapshot at the room's head; the client sends it back as `upto`.
      const after = sequenceParam(query.after, 0);
      const upto = sequenceParam(query.upto, head);
      if (after === null || upto === null) {
        return reply.code(400).send({ error: "after and upto must be non-negative integers" });
      }
      const pinned = Math.min(upto, head);
      const { entries, next } = page(ctx.db.liveEntries(claims.roomId, after, pinned));
      return reply.send({ entries, upto: pinned, revision: ctx.db.revisionAt(claims.roomId, pinned), next });
    }
  );

  app.post(
    "/rooms/:roomId/missing",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.missingJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const hashes = (request.body as { hashes?: unknown } | null)?.hashes;
      if (!isHashList(hashes) || hashes.length > MAX_MISSING_HASHES) {
        return reply.code(400).send({ error: `hashes must be an array of at most ${MAX_MISSING_HASHES} link hashes` });
      }
      // The head names the state the answer is of: a member trusts it only at the same sequence.
      const { sequence } = ctx.db.head(claims.roomId);
      return reply.send({ missing: ctx.db.missing(claims.roomId, hashes), sequence });
    }
  );

  app.get(
    "/rooms/:roomId/revision",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      return reply.send(ctx.db.head(claims.roomId));
    }
  );

  app.get(
    "/rooms/:roomId/peers",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const agents = ctx.telepresence.getOnlineAgents(claims.roomId);
      return reply.send({ peers: agents.map((a) => a.did) });
    }
  );

  // ---- ACL ----

  app.post(
    "/rooms/:roomId/acl",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt), requireAdmin(ctx)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const body = request.body as { action?: string; did?: string } | null;
      if (body?.action !== "add" && body?.action !== "remove") {
        return reply.code(400).send({ error: 'action must be "add" or "remove"' });
      }
      if (typeof body.did !== "string") {
        return reply.code(400).send({ error: "did is required" });
      }

      if (body.action === "remove" && body.did === claims.did) {
        return reply.code(400).send({ error: "admin cannot remove themselves from the ACL" });
      }
      const changed =
        body.action === "remove" ? removeMember(ctx, claims.roomId, body.did) : ctx.db.addAcl(claims.roomId, body.did);
      // A repeated add or a removal of a non-member changes nothing, so it is not history.
      if (changed) ctx.db.recordAclChange(claims.roomId, body.did, body.action, claims.did, "room-admin");

      const acl = ctx.db.getAcl(claims.roomId);
      const room = ctx.db.getRoom(claims.roomId)!;
      return reply.send({ admin: room.admin_did, members: acl.map((a) => a.did) });
    }
  );

  app.get(
    "/rooms/:roomId/acl",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const room = ctx.db.getRoom(claims.roomId)!;
      const acl = ctx.db.getAcl(claims.roomId);
      return reply.send({
        admin: room.admin_did,
        // A member is its DID: its X25519 key for room keys follows from it.
        members: acl.map((a) => ({ did: a.did })),
      });
    }
  );

  // ---- E2E room keys ----

  app.get(
    "/rooms/:roomId/keys",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      // An empty list: the admin has not rotated a key in yet, or no holder
      // has granted this agent one.
      const rows = ctx.db.getAllRoomKeys(claims.roomId, claims.did);
      return reply.send({
        keys: rows.map((r) => ({
          encryptedKey: JSON.parse(r.encrypted_key),
          version: r.version,
          commitment: r.commitment ?? undefined,
        })),
      });
    }
  );

  app.post(
    "/rooms/:roomId/keys/rotate",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt), requireAdmin(ctx)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const body = request.body as {
        keys?: Array<{ did: string; encryptedKey: unknown }>;
        commitment?: unknown;
      } | null;

      if (!body || !Array.isArray(body.keys) || body.keys.length === 0) {
        return reply.code(400).send({
          error: "keys array is required and must not be empty — " +
                 "generate the room key client-side and seal it to each member",
        });
      }

      // Validate each entry: DID must exist in the room's ACL, encryptedKey
      // must have the expected shape.
      const aclDids = new Set(ctx.db.getAcl(claims.roomId).map((a) => a.did));
      for (const entry of body.keys) {
        if (!entry || typeof entry !== "object") {
          return reply.code(400).send({ error: "each key entry must be a non-null object" });
        }
        if (typeof entry.did !== "string" || !aclDids.has(entry.did)) {
          return reply.code(400).send({
            error: `DID ${entry.did ?? "(missing)"} is not in this room's ACL`,
          });
        }
        if (!isSealedBox(entry.encryptedKey)) {
          return reply.code(400).send({
            error: `malformed encryptedKey for DID ${entry.did}`,
          });
        }
      }

      // Members check every key they open against it, whoever granted the box.
      if (typeof body.commitment !== "string" || !/^[0-9a-f]{64}$/.test(body.commitment)) {
        return reply.code(400).send({ error: "commitment is required: 64 hex characters committing to the new key" });
      }

      const version = ctx.db.getLatestKeyVersion(claims.roomId) + 1;
      ctx.db.addKeyCommitment(claims.roomId, version, body.commitment);
      const recipients: string[] = [];
      for (const entry of body.keys) {
        ctx.db.addRoomKey(
          claims.roomId,
          entry.did,
          version,
          JSON.stringify(entry.encryptedKey),
        );
        recipients.push(entry.did);
      }

      return reply.send({ version, recipients, membersNeedingHistoricalKeys: membersMissingKeys(ctx, claims.roomId) });
    }
  );

  // ---- E2E missing keys (any member: who lacks which version?) ----

  app.get(
    "/rooms/:roomId/keys/missing",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      return reply.send({ membersNeedingHistoricalKeys: membersMissingKeys(ctx, claims.roomId) });
    }
  );

  // ---- E2E: a member drops its own box for a version (it did not open to the committed key) ----

  app.delete(
    "/rooms/:roomId/keys/:version",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const version = Number((request.params as { version: string }).version);
      if (!Number.isInteger(version) || version < 1) {
        return reply.code(400).send({ error: "version must be a positive integer" });
      }
      // The version is then missing for this member again, so a member holding it grants it.
      return reply.send({ deleted: ctx.db.deleteRoomKey(claims.roomId, claims.did, version) });
    }
  );

  // ---- E2E key grant (any member re-seals versions it holds for a member lacking them) ----

  app.post(
    "/rooms/:roomId/keys/grant",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const body = request.body as {
        targetDid?: string;
        keys?: Array<{ version: number; encryptedKey: SealedBox }>;
      } | null;

      if (!body || typeof body.targetDid !== "string") {
        return reply.code(400).send({ error: "targetDid is required" });
      }
      if (!Array.isArray(body.keys) || body.keys.length === 0) {
        return reply.code(400).send({ error: "keys array is required and must not be empty" });
      }

      // Target must exist in the room ACL.
      if (!ctx.db.isMember(claims.roomId, body.targetDid)) {
        return reply.code(404).send({ error: "target DID is not a member of this room" });
      }

      // Validate every entry before storing any: the version exists, the
      // granter holds it (a member passes on only what it was given), and the
      // box has the expected shape. The server cannot check the key inside;
      // the first box stored for a version stays.
      const latestVersion = ctx.db.getLatestKeyVersion(claims.roomId);
      const held = new Set(ctx.db.getAllRoomKeys(claims.roomId, claims.did).map((r) => r.version));
      for (const entry of body.keys) {
        if (!entry || typeof entry !== "object") {
          return reply.code(400).send({ error: "each key entry must be a non-null object" });
        }
        if (!Number.isInteger(entry.version) || entry.version < 1 || entry.version > latestVersion) {
          return reply.code(400).send({ error: `invalid version ${entry.version}; latest is ${latestVersion}` });
        }
        if (!held.has(entry.version)) {
          return reply.code(403).send({ error: `you do not hold key version ${entry.version}` });
        }
        if (!isSealedBox(entry.encryptedKey)) {
          return reply.code(400).send({ error: `malformed encryptedKey for version ${entry.version}` });
        }
      }

      const stored: number[] = [];
      for (const entry of body.keys) {
        if (ctx.db.addRoomKeyIfMissing(claims.roomId, body.targetDid, entry.version, JSON.stringify(entry.encryptedKey))) {
          stored.push(entry.version);
        }
      }
      // The grantee waits for these to read the room's history: tell it now.
      if (stored.length > 0) {
        ctx.ws.sendToDid(claims.roomId, body.targetDid, { type: "keys-granted", versions: stored });
      }
      return reply.send({ granted: stored });
    }
  );

  // ---- admin transfer ----

  app.post(
    "/rooms/:roomId/admin/transfer",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt), requireAdmin(ctx)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const body = request.body as { newAdminDid?: string } | null;
      if (!body || typeof body.newAdminDid !== "string") {
        return reply.code(400).send({ error: "newAdminDid is required" });
      }
      if (body.newAdminDid === claims.did) {
        return reply.code(400).send({ error: "already the admin" });
      }
      if (!ctx.db.isMember(claims.roomId, body.newAdminDid)) {
        return reply.code(400).send({ error: "newAdminDid must be a member of the room" });
      }
      ctx.db.transferAdmin(claims.roomId, body.newAdminDid);
      const room = ctx.db.getRoom(claims.roomId)!;
      const acl = ctx.db.getAcl(claims.roomId);
      return reply.send({ admin: room.admin_did, members: acl.map((a) => a.did) });
    }
  );
}
