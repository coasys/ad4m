import type { FastifyInstance, FastifyReply, FastifyRequest } from "fastify";
import { didToPublicKey, hashMessageForVerify, verifyHex, type AuthManager, type ChallengeStore } from "./auth.js";
import type { LinkServerDB } from "./db.js";
import type { SealedBox } from "./encryption.js";
import type { SlidingWindowLimiter } from "./rate-limit.js";
import type { TelepresenceManager } from "./telepresence.js";
import {
  isBatchCommit,
  isEncryptedLinkData,
  type BatchCommit,
  type CommitEntry,
  type EncryptedBatch,
  type LinkExpression,
  type PerspectiveDiff,
  type RoomParams,
} from "./types.js";
import type { WsManager } from "./ws.js";

export interface RouteContext {
  db: LinkServerDB;
  auth: AuthManager;
  challenges: ChallengeStore;
  ws: WsManager;
  telepresence: TelepresenceManager;
  autoAdmit: boolean;
  rateLimits: {
    authIp: SlidingWindowLimiter;
    roomJwt: SlidingWindowLimiter;
    commitJwt: SlidingWindowLimiter;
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

function rateLimitHook(limiter: SlidingWindowLimiter, keyOf: (request: FastifyRequest) => string) {
  return async (request: FastifyRequest, reply: FastifyReply): Promise<void> => {
    const check = limiter.check(keyOf(request));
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

function jwtRateLimit(limiter: SlidingWindowLimiter) {
  return rateLimitHook(limiter, (request) => request.authClaims?.token ?? request.ip);
}

/**
 * The JSON one `/render` or `/sync` page carries, in UTF-8 bytes of the
 * stored rows. A page is about 3 s at the 0.36 MB/s one connection to a far
 * server gets, before compression. The server sizes pages; a client's `limit` is ignored. A page stops before the
 * diff, link or batch that would cross it, unless the page is empty: a diff
 * or batch larger than this goes alone, never split. A batch counts with
 * all its hashes.
 */
export const PAGE_BYTES = 1_000_000;

/**
 * The most links (`/render`) or diffs (`/sync`) one page carries, however
 * small they are. A batch counts one item per hash; a batch with more
 * hashes than this goes alone on a page, never split.
 */
export const MAX_PAGE_ITEMS = 5000;

/** Whether a page holding `items` items and `bytes` bytes is full before `count` more items of `size` bytes. */
function pageFull(items: number, bytes: number, count: number, size: number): boolean {
  return items > 0 && (items + count > MAX_PAGE_ITEMS || bytes + size > PAGE_BYTES);
}

const LINK_HASH = /^[0-9a-f]{64}$/;

/** A batch commit's body, or an error message. Only the batch fields: anything beside them would be stored in the clear. */
function parseBatchCommit(body: Record<string, unknown>): BatchCommit | string {
  const { batch, added, removed } = body as Partial<BatchCommit>;
  if (Object.keys(body).some((key) => key !== "batch" && key !== "added" && key !== "removed")) {
    return "a batch commit carries only batch, added and removed";
  }
  if (
    !batch || typeof batch !== "object" || Object.keys(batch).length !== 3 ||
    typeof batch.ciphertext !== "string" || typeof batch.nonce !== "string" ||
    !(Number.isSafeInteger(batch.key_version) && batch.key_version > 0)
  ) {
    return "batch must be exactly {ciphertext, nonce, key_version} with a positive integer key_version";
  }
  for (const hashes of [added, removed]) {
    if (!Array.isArray(hashes) || !hashes.every((h) => typeof h === "string" && LINK_HASH.test(h))) {
      return "added and removed must be arrays of link hashes (64 lowercase hex characters)";
    }
  }
  if (added!.length === 0 && removed!.length === 0) {
    return "commit must contain at least one addition or removal";
  }
  return { batch, added: added!, removed: removed! };
}

/** A per-link commit's body (rooms made before batches), or an error message. */
function parsePerLinkCommit(body: Record<string, unknown>): PerspectiveDiff | string {
  if (body.additions !== undefined && !Array.isArray(body.additions)) return "additions must be an array";
  if (body.removals !== undefined && !Array.isArray(body.removals)) return "removals must be an array";
  const additions = (body.additions as LinkExpression[] | undefined) ?? [];
  const removals = (body.removals as LinkExpression[] | undefined) ?? [];
  if (additions.length === 0 && removals.length === 0) {
    return "commit must contain at least one addition or removal";
  }
  // Every room is end-to-end encrypted from creation: refuse plaintext links.
  for (const link of [...additions, ...removals]) {
    if (!link || typeof link !== "object") return "each link must be an object";
    if (!link.data || typeof link.data !== "object") return "each link must have a data object";
    // Only ciphertext and nonce: a plaintext key beside them would be stored and served in the clear.
    if (!isEncryptedLinkData(link.data) || Object.keys(link.data).length !== 2) {
      return "this room requires end-to-end encryption; link data must be exactly {ciphertext, nonce}";
    }
    if (!link.link_hash || typeof link.link_hash !== "string") return "encrypted links must include a link_hash";
    if (link.key_version !== undefined && !(Number.isSafeInteger(link.key_version) && link.key_version > 0)) {
      return "key_version must be a positive integer";
    }
  }
  return { additions, removals };
}

/** Whether `did` lacks a version of the room's key, so a member holding it has to grant it. */
function lacksRoomKey(ctx: Pick<RouteContext, "db">, roomId: string, did: string): boolean {
  return ctx.db.getAllRoomKeys(roomId, did).length < ctx.db.getLatestKeyVersion(roomId);
}

/** The batch of the batch commit at `sequence`, from the diff log. */
function batchAt(ctx: Pick<RouteContext, "db">, roomId: string, sequence: number): EncryptedBatch {
  const row = ctx.db.getDiff(roomId, sequence);
  const entry = row ? (JSON.parse(row.diff_data) as CommitEntry) : null;
  if (!entry || !isBatchCommit(entry)) {
    throw new Error(`room ${roomId}: links without data at sequence ${sequence}, which holds no batch`);
  }
  return entry.batch;
}

/** Where a paged `/render` resumes: the snapshot's `upto` and the last `(sequence, link_hash)` sent. */
interface RenderCursor {
  upto: number;
  sequence: number;
  hash: string;
}

function encodeRenderCursor(cursor: RenderCursor): string {
  return Buffer.from(JSON.stringify([cursor.upto, cursor.sequence, cursor.hash])).toString("base64url");
}

function decodeRenderCursor(raw: string): RenderCursor | null {
  try {
    const parsed = JSON.parse(Buffer.from(raw, "base64url").toString("utf8")) as unknown;
    if (!Array.isArray(parsed) || parsed.length !== 3) return null;
    const [upto, sequence, hash] = parsed as unknown[];
    if (!Number.isSafeInteger(upto) || !Number.isSafeInteger(sequence) || typeof hash !== "string") return null;
    return { upto: upto as number, sequence: sequence as number, hash };
  } catch {
    return null;
  }
}

export function registerRoutes(app: FastifyInstance, ctx: RouteContext): void {
  // ---- health check (public, unauthenticated) ----

  app.get("/health", async (_request, reply) => {
    return reply.send({ status: "ok" });
  });

  // ---- auth: DID challenge-response ----

  app.post(
    "/rooms/:roomId/auth",
    { preHandler: ipRateLimit(ctx.rateLimits.authIp) },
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

      const room = ctx.db.getRoom(roomId);
      if (!room) {
        ctx.db.createRoom(roomId, body.did);
        ctx.db.addAcl(roomId, body.did);
      } else if (!ctx.db.isMember(roomId, body.did)) {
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
      preHandler: [
        requireAuth(ctx),
        jwtRateLimit(ctx.rateLimits.roomJwt),
        jwtRateLimit(ctx.rateLimits.commitJwt),
      ],
    },
    async (request, reply) => {
      const claims = request.authClaims!;
      const body = request.body as Record<string, unknown> | null;
      if (!body || typeof body !== "object" || Array.isArray(body)) {
        return reply.code(400).send({ error: "request body must be a commit object" });
      }
      const commit = "batch" in body ? parseBatchCommit(body) : parsePerLinkCommit(body);
      if (typeof commit === "string") return reply.code(400).send({ error: commit });

      const { sequence, revision, entry } = ctx.db.applyDiffAndAppend(claims.roomId, commit, claims.did);
      // A commit that changed nothing (a resend) has no place in the log. Its
      // answer names no sequence: a member's cursor moves to a commit's
      // sequence when it is the next one, and the room's latest could be
      // another member's diff it has not applied yet.
      if (!entry) return reply.send({ revision });

      ctx.ws.broadcast(
        claims.roomId,
        { type: "diff", payload: entry, revision, sequence },
        { excludeDid: claims.did }
      );

      return reply.send({ sequence, revision });
    }
  );

  // ---- sync / render / revision / peers ----

  // Both routes are paged; see README, "Paged snapshot, then tail".
  app.get(
    "/rooms/:roomId/sync",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const query = request.query as { since?: string };
      const parsedSince = query.since !== undefined ? Number.parseInt(query.since, 10) : 0;
      const since = Number.isFinite(parsedSince) ? Math.max(parsedSince, 0) : 0;
      const revision = ctx.db.getRoomRevision(claims.roomId);
      const sequence = ctx.db.getMaxSequence(claims.roomId);
      // Each entry names its sequence, so a client's cursor never runs ahead of what it applied.
      const diffs: Array<CommitEntry & { sequence: number }> = [];
      let bytes = 0;
      let next: number | null = null;
      for (const row of ctx.db.diffsSince(claims.roomId, since)) {
        const size = Buffer.byteLength(row.diff_data, "utf8");
        if (pageFull(diffs.length, bytes, 1, size)) {
          next = diffs[diffs.length - 1].sequence;
          break;
        }
        bytes += size;
        diffs.push({ ...(JSON.parse(row.diff_data) as CommitEntry), sequence: row.sequence });
      }
      return reply.send({ diffs, revision, sequence, next });
    }
  );

  app.get(
    "/rooms/:roomId/render",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const query = request.query as { next?: string };
      const revision = ctx.db.getRoomRevision(claims.roomId);
      const sequence = ctx.db.getMaxSequence(claims.roomId);
      // The first page pins the snapshot at the room's current sequence; the
      // cursor carries it to every later page.
      let cursor: RenderCursor = { upto: sequence, sequence: 0, hash: "" };
      if (query.next !== undefined) {
        const decoded = decodeRenderCursor(query.next);
        if (!decoded) return reply.code(400).send({ error: "malformed next cursor" });
        cursor = decoded;
      }
      // Per-link rows carry their link. A batch commit's rows share its batch:
      // the page sends the batch once with the hashes of its links still
      // active, all in one page.
      const links: LinkExpression[] = [];
      const batches: Array<{ sequence: number; batch: EncryptedBatch; hashes: string[] }> = [];
      let items = 0;
      let bytes = 0;
      let last: { sequence: number; hash: string } | null = null;
      let next: string | null = null;
      for (const row of ctx.db.activeLinksAfter(claims.roomId, cursor.upto, cursor)) {
        const open = batches[batches.length - 1];
        if (row.link_data === null && open?.sequence === row.sequence) {
          // The batch already on this page, counted whole when it was admitted.
          open.hashes.push(row.link_hash);
        } else {
          const batch = row.link_data === null ? batchAt(ctx, claims.roomId, row.sequence) : null;
          // A batch is admitted with all its active hashes (each quoted, with a comma).
          const count = batch ? ctx.db.countLinksAt(claims.roomId, row.sequence) : 1;
          const size = batch
            ? Buffer.byteLength(JSON.stringify(batch), "utf8") + count * (row.link_hash.length + 3)
            : Buffer.byteLength(row.link_data!, "utf8");
          if (pageFull(items, bytes, count, size)) {
            next = encodeRenderCursor({ upto: cursor.upto, ...last! });
            break;
          }
          items += count;
          bytes += size;
          if (batch) batches.push({ sequence: row.sequence, batch, hashes: [row.link_hash] });
          else links.push(JSON.parse(row.link_data!) as LinkExpression);
        }
        last = { sequence: row.sequence, hash: row.link_hash };
      }
      return reply.send({ links, batches, revision, sequence, upto: cursor.upto, next });
    }
  );

  app.get(
    "/rooms/:roomId/revision",
    { preHandler: [requireAuth(ctx), jwtRateLimit(ctx.rateLimits.roomJwt)] },
    async (request, reply) => {
      const claims = request.authClaims!;
      const revision = ctx.db.getRoomRevision(claims.roomId);
      const sequence = ctx.db.getMaxSequence(claims.roomId);
      return reply.send({ revision, sequence });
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
