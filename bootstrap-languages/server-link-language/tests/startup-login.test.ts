/**
 * init() must share the one login in flight: a sync() that lands while
 * init() authenticates must not start a second challenge-response — the
 * server keeps a single pending challenge per (room, DID), so the second
 * login's challenge request replaces the first's, the first verify fails,
 * and init() skips the whole startup sequence (the ACL read, the key ring,
 * the admin's rotation, the first catch-up).
 *
 * The language is imported as the executor publishes it — the template
 * variables filled (tests/ad4m-host.mjs) — and runs against a real
 * link-server in-process, so the challenge replacement is the server's own.
 * The sync() lands halfway through init()'s login: it is started from the
 * mock host's httpFetch when init()'s verify request is on its way out.
 */

import { describe, it, before, after, afterEach } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

import { fake, instance } from "./ad4m-host.mjs";
import { MemoryStorage, RealAgent } from "./real-adapters.js";
import {
    startTestServer,
    type TestServerHandle,
} from "../../../link-server/tests/helpers.js";
import { resetAdapters } from "../src/adapters.js";
import * as auth from "../src/auth.js";
import * as syncModule from "../src/sync.js";

let server: TestServerHandle | null = null;
// eslint-disable-next-line @typescript-eslint/no-explicit-any
let language: any = null;

/** The request's path after the `/rooms/<id>` prefix ("" for the room root). */
function roomPath(url: string): string {
    const parsed = new URL(url);
    return parsed.pathname.replace(/^.*\/rooms\/[^/]+/, "") + parsed.search;
}

/** The language, published for `roomId` on `server` as the executor publishes it: template variables filled. */
async function publish(serverUrl: string, roomId: string) {
    const source = readFileSync(new URL("../index.ts", import.meta.url), "utf8")
        .replace(
            'const SERVER_URL = "@ad4m-universe:linkServer@";',
            `const SERVER_URL = ${JSON.stringify(serverUrl)};`,
        )
        .replace(
            'const UID = "<to-be-filled>";',
            `const UID = ${JSON.stringify(roomId)};`,
        );
    assert.ok(
        source.includes(`const SERVER_URL = "${serverUrl}"`),
        "SERVER_URL was substituted — the language must run configured, not inert",
    );
    assert.ok(
        source.includes(`const UID = "${roomId}"`),
        "UID was substituted — the language must run configured, not inert",
    );
    instance.source = source;
    return import("../index.ts");
}

async function send(
    url: string,
    method: string,
    headersJson: string,
    body: string,
): Promise<{ status: number; body: string }> {
    const res = await fetch(url, {
        method,
        headers: JSON.parse(headersJson),
        body: method !== "GET" && method !== "HEAD" ? body : undefined,
    });
    return { status: res.status, body: await res.text() };
}

// One server for the whole file: the imported language module is cached
// between tests (one module instance serves one perspective in the
// runtime), so every init() here points at this server.
before(async () => {
    server = await startTestServer({ autoAdmit: true });
});

after(async () => {
    await server?.close();
});

afterEach(async () => {
    if (language) {
        await language.teardown();
        language = null;
    }
    instance.source = null;
    fake.agent = null;
    fake.storage = null;
    fake.httpFetch = null;
    fake.emittedDiffs.length = 0;
    fake.syncStates.length = 0;
    fake.telepresence.length = 0;
    syncModule._resetSyncStateForTests();
    auth.resetAuth();
    resetAdapters();
});

describe("init() shares the in-flight login", () => {
    it("a sync() during init() does not start a second login, and the startup sequence completes", async () => {
        const roomId = "startup-login-room";
        const agent = RealAgent.create();
        fake.agent = agent;
        fake.storage = new MemoryStorage();

        // The requests the server answered with success, in the order of the answers.
        const succeeded: string[] = [];
        let challenges = 0;
        let verifications = 0;
        let secondChallengeDone: Promise<unknown> | null = null;
        let syncPromise: Promise<unknown> | null = null;

        fake.httpFetch = async (url: string, method: string, headersJson: string, body: string) => {
            const path = roomPath(url);
            if (method === "POST" && path === "/auth") {
                if (!("signature" in (JSON.parse(body) as Record<string, unknown>))) {
                    challenges++;
                    const res = send(url, method, headersJson, body);
                    // A second login issues a second challenge request: hold
                    // init()'s verify back until it landed, so the server has
                    // replaced the pending challenge — the exact ordering that
                    // makes the second login break the first.
                    if (challenges === 2) secondChallengeDone = res;
                    return res;
                }
                verifications++;
                if (verifications === 1) {
                    // A sync() while init()'s login is between its two steps:
                    // the executor does not wait for init() to finish.
                    syncPromise = language.perspectiveSyncSync();
                    void syncPromise.catch(() => {});
                    if (secondChallengeDone) await secondChallengeDone;
                }
            }
            const res = await send(url, method, headersJson, body);
            if (res.status >= 200 && res.status < 300) succeeded.push(`${method} ${path}`);
            return res;
        };

        language = await publish(server!.url, roomId);
        await language.init();

        assert.ok(syncPromise, "the sync() during init() ran");
        const syncOutcome = await syncPromise!.then(
            () => "resolved",
            (err) => `rejected: ${err instanceof Error ? err.message : String(err)}`,
        );

        assert.equal(challenges, 1, "the sync() shared init()'s login: one challenge request");
        assert.equal(verifications, 1, "one challenge verify");
        assert.equal(syncOutcome, "resolved", "the sync() settled from the shared login");
        assert.ok(
            succeeded.includes("GET /acl"),
            "init() read the room's ACL — the startup sequence ran past the login",
        );
        assert.ok(
            succeeded.includes("POST /keys/rotate"),
            "the admin's key rotation succeeded — init() goes on to the catch-up only then",
        );
        assert.ok(
            succeeded.some((r) => r.startsWith("GET /render") || r.startsWith("GET /sync")),
            "init() ran the catch-up pull — the startup sequence ran to its end",
        );
    });

    it("a second init() after teardown logs in again — no stale session is reused", async () => {
        // The language module is cached from the first test (as one module
        // instance serves one perspective in the runtime): the second init()
        // runs in the same room on the same server.
        const roomId = "startup-login-room";
        fake.agent = RealAgent.create();
        fake.storage = new MemoryStorage();

        let challenges = 0;
        fake.httpFetch = (url: string, method: string, headersJson: string, body: string) => {
            if (method === "POST" && roomPath(url) === "/auth") {
                if (!("signature" in (JSON.parse(body) as Record<string, unknown>))) challenges++;
            }
            return send(url, method, headersJson, body);
        };

        language = await publish(server!.url, roomId);
        await language.init();
        assert.equal(challenges, 1, "the first init() logged in once");

        await language.teardown();
        await language.init();
        assert.equal(challenges, 2, "teardown drops the session: the second init() logs in fresh");
    });
});
