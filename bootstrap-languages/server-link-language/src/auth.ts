/**
 * DID challenge-response authentication against link-server, plus
 * token-expiry tracking so callers can request a guaranteed-fresh JWT
 * without re-authenticating on every single call.
 */

import { getAgent, getConfig } from "./adapters.js";
import * as api from "./api.js";

export interface AuthSession {
    token: string;
    /** ms since epoch the token expires at, or null if it has no readable `exp` claim. */
    expiresAt: number | null;
}

let _session: AuthSession | null = null;
/** In-flight authenticate() promise — prevents two concurrent callers from
 * each consuming a fresh challenge (the second would overwrite the first's
 * token before it's used). */
let _authInFlight: Promise<AuthSession> | null = null;

/** Raised by resetAuth(): a login that began before a reset does not become the session after it. */
let _generation = 0;

/**
 * Decodes a JWT's payload WITHOUT verifying its signature — we only read
 * the `exp` claim to decide when to proactively refresh. The server
 * remains the sole source of truth for actual token validity; a token
 * this function can't parse is simply treated as non-expiring (refreshed
 * lazily on the next 401).
 */
export function parseJwtExpiryMs(token: string): number | null {
    const parts = token.split(".");
    if (parts.length !== 3) return null;
    try {
        const b64 = parts[1].replace(/-/g, "+").replace(/_/g, "/");
        const padded = b64 + "=".repeat((4 - (b64.length % 4)) % 4);
        const binary = atob(padded);
        const bytes = Uint8Array.from(binary, (c) => c.charCodeAt(0));
        const payload = JSON.parse(new TextDecoder().decode(bytes)) as { exp?: number };
        return typeof payload.exp === "number" ? payload.exp * 1000 : null;
    } catch {
        return null;
    }
}

/**
 * The link server's challenge: 32 random bytes as lowercase hex
 * (`generateChallenge` in `link-server/src/auth.ts`). The agent's key signs
 * more than auth challenges, so the language signs nothing else here.
 */
const CHALLENGE_FORMAT = /^[0-9a-f]{64}$/;

/** Runs the full two-step DID challenge-response flow and caches the result. */
export async function authenticate(): Promise<AuthSession> {
    const config = getConfig();
    const agent = getAgent();
    const did = agent.did();
    const generation = _generation;

    const challenge = await api.requestChallenge(config, did);
    if (typeof challenge !== "string" || !CHALLENGE_FORMAT.test(challenge)) {
        throw new Error("the link server's challenge is not 32 bytes of hex; not signing it");
    }
    const signature = agent.signStringHex(challenge);
    const token = await api.verifyChallenge(config, did, challenge, signature);

    const session: AuthSession = { token, expiresAt: parseJwtExpiryMs(token) };
    if (generation === _generation) _session = session;
    return session;
}

/**
 * Returns a token guaranteed valid for at least `skewMs` more milliseconds
 * (default 30s), transparently re-authenticating if there is no cached
 * session, the cached token is expired, or it's about to expire.
 *
 * Uses an in-flight promise cache so two concurrent callers (e.g. WS
 * reconnect + batched flush) share the same authenticate() round-trip
 * instead of each consuming a separate challenge.
 */
export async function getValidToken(skewMs = 30_000): Promise<string> {
    if (_session && (_session.expiresAt === null || _session.expiresAt - Date.now() > skewMs)) {
        return _session.token;
    }
    if (_authInFlight) {
        const session = await _authInFlight;
        return session.token;
    }
    // A login that resetAuth() left behind must not clear the one after it.
    const login = authenticate().finally(() => {
        if (_authInFlight === login) _authInFlight = null;
    });
    _authInFlight = login;
    const session = await login;
    return session.token;
}

/** Forces the next getValidToken() call to re-authenticate — call this
 * after a request comes back 401 even though the cached token looked fresh. */
export function invalidateSession(): void {
    _session = null;
}

export function resetAuth(): void {
    _generation++;
    _session = null;
    _authInFlight = null;
}
