// The local universe's stand-in for Unyt's joining service (github.com/Holo-Host/joining-service): the one part of
// the Unyt join that is not the real program. It answers exactly what the identity services' Worker calls
// (`src/unyt/joining.ts` there), the delegated verification of the joining service's DELEGATED_VERIFICATION.md:
//
//   POST /v1/join  (X-Partner-Api-Key: <key>)
//     {agent_key, claims: {email}, delegated_verification: {partner_id, verified_at, verification_method,
//      reference_id, attested_claims}}
//     -> 200 {session, status: 'ready'}
//   GET /v1/join/{session}/provision  (no credential)
//     -> 200 {roles: {alliance: {membrane_proof, dna_modifiers}}, network_config: {bootstrap_url, relay_url}}
//
// Refusals are `{error: {code, message}}`: 401 `invalid_api_key`, 403 `partner_mismatch`, 400 `invalid_request`,
// `invalid_agent_key`, `claims_mismatch` (the upstream code), `verification_expired`; 409 `agent_already_joined`
// (the upstream code, which the Worker maps to `agent-already-joined`); 404 `session_not_found`. Codes other than
// the two upstream ones are this stand-in's own: the Worker turns any of them into `502 joining-failed`.
//
// The provision itself is not made here: `provision(agentKey)` answers it (runner.mjs runs `ad4m unyt
// testnet-provision`, which signs a real membrane proof with a local test signer). This module never logs the API
// key nor the email.
import { execFile } from 'node:child_process';
import { randomBytes, timingSafeEqual } from 'node:crypto';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import http from 'node:http';
import path from 'node:path';
import { promisify } from 'node:util';

const execFileAsync = promisify(execFile);

/** How old a delegated verification may be (the joining service's rule). */
export const MAX_VERIFICATION_AGE_MS = 24 * 60 * 60 * 1000;
/** How far ahead of the clock a verification may be. */
export const MAX_VERIFICATION_LEAD_MS = 5 * 60 * 1000;
/** The largest join body read. */
const MAX_BODY = 64 * 1024;

const isObject = (value) => typeof value === 'object' && value !== null && !Array.isArray(value);

/** Whether `key` is a Holochain AgentPubKey: `u` + base64url of 39 bytes that start `84 20 24`. */
export function isAgentKey(key) {
  if (typeof key !== 'string' || !/^u[A-Za-z0-9_-]+$/.test(key)) return false;
  const raw = Buffer.from(key.slice(1), 'base64url');
  return raw.length === 39 && raw[0] === 0x84 && raw[1] === 0x20 && raw[2] === 0x24;
}

/** Whether two flat claim objects hold the same keys with the same values. */
function sameClaims(a, b) {
  const keys = Object.keys(a);
  return keys.length === Object.keys(b).length && keys.every((key) => Object.hasOwn(b, key) && a[key] === b[key]);
}

const refusal = (status, code, message) => ({ status, code, message });

/**
 * Why the joining service refuses the join `body` of partner `partnerId` at `now` (ms), or null when it takes it.
 * Checks the shape, the partner, the attested claims and the age of the verification; not the key or the repeat.
 */
export function joinRefusal(body, { partnerId, now }) {
  if (!isObject(body)) return refusal(400, 'invalid_request', 'the body is not a JSON object');
  if (!isAgentKey(body.agent_key)) return refusal(400, 'invalid_agent_key', 'agent_key is not a Holochain agent key');
  if (!isObject(body.claims) || typeof body.claims.email !== 'string' || !body.claims.email) return refusal(400, 'invalid_request', 'claims.email is missing');
  const verification = body.delegated_verification;
  if (!isObject(verification)) return refusal(400, 'invalid_request', 'delegated_verification is missing');
  if (verification.partner_id !== partnerId) return refusal(403, 'partner_mismatch', 'partner_id is not the partner of this API key');
  if (typeof verification.verification_method !== 'string' || !verification.verification_method) return refusal(400, 'invalid_request', 'verification_method is missing');
  if (verification.reference_id !== undefined && typeof verification.reference_id !== 'string') return refusal(400, 'invalid_request', 'reference_id is not a string');
  if (verification.attested_claims !== undefined && (!isObject(verification.attested_claims) || !sameClaims(verification.attested_claims, body.claims))) {
    return refusal(400, 'claims_mismatch', 'attested_claims differ from claims');
  }
  const at = typeof verification.verified_at === 'string' ? Date.parse(verification.verified_at) : NaN;
  if (Number.isNaN(at)) return refusal(400, 'invalid_request', 'verified_at is not an ISO 8601 time');
  if (at > now + MAX_VERIFICATION_LEAD_MS) return refusal(400, 'verification_expired', 'verified_at is in the future');
  if (at < now - MAX_VERIFICATION_AGE_MS) return refusal(400, 'verification_expired', 'verified_at is older than 24 hours');
  return null;
}

/** Whether `given` (a header value) is `expected`, in constant time. */
function keyMatches(given, expected) {
  if (typeof given !== 'string') return false;
  const a = Buffer.from(given);
  const b = Buffer.from(expected);
  return a.length === b.length && timingSafeEqual(a, b);
}

/**
 * The joining service stand-in (not yet listening). `partnerId` and `apiKey` are the partner it knows;
 * `provision(agentKey)` (may be async) answers the provision of a joined agent key; `log(line)` gets one line per
 * request; `now()` is the clock in ms. The server's `joins` lists the joins it took, in order: `{agentKey, session,
 * partnerId, verificationMethod, referenceId}`.
 */
export function createJoiningServer({ partnerId, apiKey, provision, log = () => {}, now = () => Date.now() }) {
  if (!partnerId || !apiKey) throw new Error('the joining service stand-in needs a partner id and an API key');
  const sessions = new Map();
  const joinedKeys = new Set();
  const joins = [];
  const server = http.createServer((request, response) => {
    const reply = (status, body) => {
      response.writeHead(status, { 'content-type': 'application/json' });
      response.end(JSON.stringify(body));
    };
    const refuse = (what, { status, code, message }) => {
      log(`${what} refused ${status} ${code}`);
      reply(status, { error: { code, message } });
    };
    const target = new URL(request.url ?? '/', 'http://127.0.0.1');
    if (request.method === 'POST' && target.pathname === '/v1/join') {
      if (!keyMatches(request.headers['x-partner-api-key'], apiKey)) {
        request.resume();
        return refuse('join', refusal(401, 'invalid_api_key', 'no valid X-Partner-Api-Key'));
      }
      const chunks = [];
      let size = 0;
      request.on('data', (chunk) => {
        size += chunk.length;
        if (size <= MAX_BODY) chunks.push(chunk);
      });
      request.on('end', async () => {
        if (size > MAX_BODY) return refuse('join', refusal(400, 'invalid_request', 'the body is too large'));
        let body;
        try {
          body = JSON.parse(Buffer.concat(chunks).toString('utf8'));
        } catch {
          return refuse('join', refusal(400, 'invalid_request', 'the body is not JSON'));
        }
        const refused = joinRefusal(body, { partnerId, now: now() });
        if (refused) return refuse('join', refused);
        const agentKey = body.agent_key;
        if (joinedKeys.has(agentKey)) return refuse(`join agent=${agentKey}`, refusal(409, 'agent_already_joined', 'this agent key has joined'));
        joinedKeys.add(agentKey);
        let made;
        try {
          made = await provision(agentKey);
        } catch (error) {
          joinedKeys.delete(agentKey);
          return refuse(`join agent=${agentKey}`, refusal(500, 'provision_failed', String(error?.message ?? error)));
        }
        const session = randomBytes(16).toString('hex');
        sessions.set(session, made);
        const verification = body.delegated_verification;
        joins.push({ agentKey, session, partnerId: verification.partner_id, verificationMethod: verification.verification_method, referenceId: verification.reference_id });
        log(`join agent=${agentKey} partner=${verification.partner_id} method=${verification.verification_method} reference=${verification.reference_id ?? ''} session=${session} -> 200 ready`);
        reply(200, { session, status: 'ready' });
      });
      return;
    }
    const provisionPath = /^\/v1\/join\/([^/]+)\/provision$/.exec(target.pathname);
    if (request.method === 'GET' && provisionPath) {
      let session;
      try {
        session = decodeURIComponent(provisionPath[1]);
      } catch {
        session = '';
      }
      if (!sessions.has(session)) return refuse('provision', refusal(404, 'session_not_found', 'no such session'));
      log(`provision session=${session} -> 200`);
      return reply(200, sessions.get(session));
    }
    if (request.method === 'GET' && target.pathname === '/health') return reply(200, { ok: true });
    reply(404, { error: { code: 'not_found', message: 'no such route' } });
  });
  server.joins = joins;
  return server;
}

/**
 * The `provision` of `createJoiningServer` that the local universe uses: `ad4m unyt testnet-provision` (the `ad4m`
 * program `ad4m`) signs the alliance membrane proof of the agent key with the test signer in `keyFile`, for the network
 * `networkSeed` whose progenitor is in `progenitorFile` (written with the first agent key that joins, when missing, so
 * that agent can initialise the network). The provision names `networkConfig` (`bootstrap_url`, `relay_url`: the
 * universe's kitsune2 bootstrap and relay). Each proof is written to a new file in `dir`; `log(line)` gets the signer
 * and the DNA hash of each.
 */
export function cliProvision({ ad4m, keyFile, networkSeed, progenitorFile, dir, networkConfig }, log = () => {}) {
  let count = 0;
  // One at a time: the first of two joins at once must be the progenitor of both.
  let queue = Promise.resolve();
  const make = async (agentKey) => {
    if (!existsSync(progenitorFile)) writeFileSync(progenitorFile, `${agentKey}\n`, { mode: 0o600 });
    const progenitor = readFileSync(progenitorFile, 'utf8').trim();
    mkdirSync(dir, { recursive: true, mode: 0o700 });
    const out = path.join(dir, `${Date.now()}-${count++}-${randomBytes(4).toString('hex')}.json`);
    const { stdout } = await execFileAsync(ad4m, ['unyt', 'testnet-provision', '--key-file', keyFile, '--seed', networkSeed, '--progenitor', progenitor, '--agent-key', agentKey, '--out', out]);
    const { signer, dnaHash } = JSON.parse(stdout.trim().split('\n').at(-1));
    log(`signed agent=${agentKey} signer=${signer} dnaHash=${dnaHash} progenitor=${progenitor}`);
    const made = JSON.parse(readFileSync(out, 'utf8'));
    return { ...made, network_config: { ...made.network_config, ...networkConfig } };
  };
  return (agentKey) => {
    const next = queue.then(() => make(agentKey));
    queue = next.catch(() => {});
    return next;
  };
}
