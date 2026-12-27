/**
 * Tests for src/auth.ts — the DID challenge-response flow against a mock
 * link-server, and token-expiry-driven refresh behaviour.
 */

import { describe, it } from "node:test";
import assert from "node:assert/strict";
import { createHash } from "node:crypto";

import type { AgentAdapter, Transport, TransportResponse } from "../src/adapters.js";
import { initAdapters, resetAdapters } from "../src/adapters.js";
import * as auth from "../src/auth.js";

// ---------------------------------------------------------------------------
// Mock adapters
// ---------------------------------------------------------------------------

class MockTransport implements Transport {
    calls: Array<{ url: string; method: string; headers: Record<string, string>; body: string }> = [];
    private routes: Array<{
        test: (url: string, method: string) => boolean;
        handle: (body: string) => TransportResponse;
    }> = [];

    route(test: (url: string, method: string) => boolean, handle: (body: string) => TransportResponse): void {
        this.routes.push({ test, handle });
    }

    async fetch(url: string, method: string, headers: Record<string, string>, body: string): Promise<TransportResponse> {
        this.calls.push({ url, method, headers, body });
        const route = this.routes.find((r) => r.test(url, method));
        if (!route) throw new Error(`MockTransport: no route for ${method} ${url}`);
        return route.handle(body);
    }
}

class MockAgent implements AgentAdapter {
    constructor(private readonly didValue: string) {}
    did(): string {
        return this.didValue;
    }
    signed: string[] = [];
    signStringHex(payload: string): string {
        this.signed.push(payload);
        // Deterministic stand-in for EdDSA signing — auth.ts only relies on
        // determinism (same input -> same output), not on real Ed25519 math.
        return createHash("sha256").update(`${this.didValue}:${payload}`).digest("hex");
    }
    openSealed(): string {
        throw new Error("auth never opens");
    }
}

/** A challenge in the link server's format: 32 bytes, hex. */
const CHALLENGE = "c0".repeat(32);

/** Builds an unsigned (alg: none) JWT — auth.ts never verifies the
 * signature, it only decodes the payload to read `exp`. */
function makeJwt(payload: Record<string, unknown>): string {
    const b64url = (input: string) =>
        Buffer.from(input, "utf8").toString("base64").replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
    return `${b64url(JSON.stringify({ alg: "none", typ: "JWT" }))}.${b64url(JSON.stringify(payload))}.`;
}

function setup(transport: Transport, did = "did:key:zTestAgent"): MockAgent {
    resetAdapters();
    const agent = new MockAgent(did);
    initAdapters({
        transport,
        agent,
        config: { serverUrl: "https://server.example", roomId: "room-123" },
    });
    auth.resetAuth();
    return agent;
}

/** Routes both auth steps (same endpoint) to a challenge-then-token flow. */
function authRoute(transport: MockTransport, tokenPayload: Record<string, unknown> = { exp: Math.floor(Date.now() / 1000) + 3600 }) {
    let authCalls = 0;
    transport.route(
        (url, method) => method === "POST" && url.endsWith("/rooms/room-123/auth"),
        (body) => {
            const parsed = JSON.parse(body) as Record<string, unknown>;
            if (!("signature" in parsed)) {
                return { status: 200, headers: {}, body: JSON.stringify({ challenge: CHALLENGE }) };
            }
            authCalls++;
            return { status: 200, headers: {}, body: JSON.stringify({ token: makeJwt(tokenPayload) }) };
        },
    );
    return () => authCalls;
}

// ---------------------------------------------------------------------------
// parseJwtExpiryMs
// ---------------------------------------------------------------------------

describe("auth: parseJwtExpiryMs", () => {
    it("reads the exp claim (seconds) as milliseconds", () => {
        const token = makeJwt({ exp: 1700000000 });
        assert.equal(auth.parseJwtExpiryMs(token), 1700000000 * 1000);
    });

    it("returns null for a malformed token", () => {
        assert.equal(auth.parseJwtExpiryMs("not-a-jwt"), null);
    });

    it("returns null when there is no exp claim", () => {
        assert.equal(auth.parseJwtExpiryMs(makeJwt({ sub: "foo" })), null);
    });
});

// ---------------------------------------------------------------------------
// authenticate()
// ---------------------------------------------------------------------------

describe("auth: authenticate", () => {
    it("performs the two-step DID challenge-response flow, signing only the challenge", async () => {
        const transport = new MockTransport();
        const agent = setup(transport);

        transport.route(
            (url, method) => method === "POST" && url.endsWith("/rooms/room-123/auth"),
            (body) => {
                const parsed = JSON.parse(body) as Record<string, unknown>;
                if (!("signature" in parsed)) {
                    assert.equal(parsed.did, "did:key:zTestAgent");
                    return { status: 200, headers: {}, body: JSON.stringify({ challenge: CHALLENGE }) };
                }
                assert.deepEqual(
                    Object.keys(parsed).sort(),
                    ["challenge", "did", "signature"],
                    "step 2 carries the signed challenge and nothing else: members' keys come from their DIDs",
                );
                assert.equal(parsed.challenge, CHALLENGE);
                assert.ok(typeof parsed.signature === "string" && parsed.signature.length > 0);
                return {
                    status: 200,
                    headers: {},
                    body: JSON.stringify({ token: makeJwt({ exp: Math.floor(Date.now() / 1000) + 3600 }) }),
                };
            },
        );

        const session = await auth.authenticate();
        assert.ok(session.token);
        assert.ok(session.expiresAt !== null && session.expiresAt > Date.now());
        assert.equal(transport.calls.length, 2);
        assert.deepEqual(agent.signed, [CHALLENGE], "auth signs the challenge only");
        // Verify the session got cached — getValidToken should return the same
        // token without triggering another auth round-trip.
        const cached = await auth.getValidToken();
        assert.equal(cached, session.token);
        assert.equal(transport.calls.length, 2, "no extra auth call for cached token");
    });

    it("signs only a challenge in the link server's format", async () => {
        for (const challenge of ["chal-abc", "c0".repeat(31), "C0".repeat(32), "c0".repeat(33), ` ${"c0".repeat(32)}`, 42]) {
            const transport = new MockTransport();
            const agent = setup(transport);
            transport.route(
                (url, method) => method === "POST" && url.endsWith("/rooms/room-123/auth"),
                () => ({ status: 200, headers: {}, body: JSON.stringify({ challenge }) }),
            );
            await assert.rejects(() => auth.authenticate(), /not 32 bytes of hex/, `challenge ${JSON.stringify(challenge)}`);
            assert.deepEqual(agent.signed, [], `signed ${JSON.stringify(challenge)}`);
            assert.equal(transport.calls.length, 1, "no second auth step");
        }
    });

    it("propagates a server error from the challenge step", async () => {
        const transport = new MockTransport();
        setup(transport);
        transport.route(() => true, () => ({ status: 403, headers: {}, body: "forbidden" }));

        await assert.rejects(() => auth.authenticate());
    });
});

// ---------------------------------------------------------------------------
// getValidToken caching + refresh
// ---------------------------------------------------------------------------

describe("auth: getValidToken", () => {
    it("caches a token that is not close to expiring", async () => {
        const transport = new MockTransport();
        setup(transport);
        const authCalls = authRoute(transport, { exp: Math.floor(Date.now() / 1000) + 3600 });

        const t1 = await auth.getValidToken();
        const t2 = await auth.getValidToken();

        assert.equal(t1, t2);
        assert.equal(authCalls(), 1);
    });

    it("re-authenticates when the cached token is within the skew window", async () => {
        const transport = new MockTransport();
        setup(transport);
        // Expires in 5s — inside the default 30s skew.
        const authCalls = authRoute(transport, { exp: Math.floor(Date.now() / 1000) + 5 });

        await auth.getValidToken();
        await auth.getValidToken();

        assert.equal(authCalls(), 2);
    });

    it("re-authenticates after invalidateSession()", async () => {
        const transport = new MockTransport();
        setup(transport);
        const authCalls = authRoute(transport, { exp: Math.floor(Date.now() / 1000) + 3600 });

        await auth.getValidToken();
        auth.invalidateSession();
        await auth.getValidToken();

        assert.equal(authCalls(), 2);
    });

    it("treats a token with no exp claim as non-expiring", async () => {
        const transport = new MockTransport();
        setup(transport);
        let authCalls = 0;
        transport.route(
            (url, method) => method === "POST" && url.endsWith("/rooms/room-123/auth"),
            (body) => {
                const parsed = JSON.parse(body) as Record<string, unknown>;
                if (!("signature" in parsed)) return { status: 200, headers: {}, body: JSON.stringify({ challenge: CHALLENGE }) };
                authCalls++;
                return { status: 200, headers: {}, body: JSON.stringify({ token: "opaque-server-token" }) };
            },
        );

        await auth.getValidToken();
        await auth.getValidToken();

        assert.equal(authCalls, 1);
    });
});

describe("a login that a reset left behind", () => {
    /** A server that answers each challenge at once and holds each verify until the test answers it. */
    function heldServer() {
        const verifies: Array<(r: TransportResponse) => void> = [];
        const seen = { challenges: 0 };
        const transport: Transport = {
            async fetch(_url, _method, _headers, body) {
                if (!("signature" in (JSON.parse(body) as Record<string, unknown>))) {
                    seen.challenges++;
                    return { status: 200, body: JSON.stringify({ challenge: CHALLENGE }) };
                }
                return new Promise<TransportResponse>((resolve) => verifies.push(resolve));
            },
        };
        /** Waits for the n-th verify; fails the test, not hangs it, if the login ends first or 5 s pass. */
        const verify = async (n: number, login: Promise<unknown>) => {
            let ended = false;
            login.then(() => (ended = true), () => (ended = true));
            const deadline = Date.now() + 5_000;
            while (verifies.length < n) {
                assert.ok(!ended, `the login ended before verify ${n}`);
                assert.ok(Date.now() < deadline, `no verify ${n} after 5 s, saw ${verifies.length}`);
                await new Promise((r) => setImmediate(r));
            }
        };
        return { verifies, seen, transport, verify };
    }
    const tokenFor = (sub: string) => makeJwt({ sub, exp: Math.floor(Date.now() / 1000) + 3600 });
    const ok = (token: string): TransportResponse => ({ status: 200, body: JSON.stringify({ token }) });

    it("does not clear the login in flight that came after the reset", async () => {
        const server = heldServer();
        const newToken = tokenFor("new");
        setup(server.transport);

        const old = auth.getValidToken();
        await server.verify(1, old);
        auth.resetAuth();
        const next = auth.getValidToken();
        await server.verify(2, next);

        // The new challenge replaced the old one, so the server refuses the old login.
        server.verifies[0]({ status: 401, body: '{"error":"invalid or expired challenge"}' });
        await assert.rejects(old);

        const joined = auth.getValidToken();
        server.verifies[1](ok(newToken));
        assert.equal(await next, newToken);
        assert.equal(server.seen.challenges, 2, "the third caller joined the login in flight");
        assert.equal(await joined, newToken);
    });

    it("does not become the session when it succeeds after the reset", async () => {
        const server = heldServer();
        const oldToken = tokenFor("old");
        const newToken = tokenFor("new");
        setup(server.transport);

        const old = auth.getValidToken();
        await server.verify(1, old);
        auth.resetAuth();
        server.verifies[0](ok(oldToken));
        assert.equal(await old, oldToken, "its own caller still gets its token");

        const next = auth.getValidToken();
        await server.verify(2, next);
        server.verifies[1](ok(newToken));
        assert.equal(await next, newToken);
        assert.equal(server.seen.challenges, 2, "the caller after the reset logged in again");
    });
});
