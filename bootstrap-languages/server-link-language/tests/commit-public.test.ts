/**
 * The executor calls `perspectiveCommit` (index.ts), not `sync.commit`.
 * A member with no open room key is rejected there, before `sync.commit`
 * records the wait. These tests go through that public handler.
 */

import { registerHooks } from "node:module";
import { afterEach, describe, it } from "node:test";
import assert from "node:assert/strict";
import { ed25519 } from "@noble/curves/ed25519";

import { state } from "./public-host.mjs";
import { didForEd25519PublicKey, openSealed } from "./sealed-box.js";
import { bytesToHex, generateRoomKey, roomKeyCommitment, sealToDid } from "../src/encryption.js";
import type { LinkExpression, PerspectiveDiff } from "../src/types.js";

const hostUrl = new URL("./public-host.mjs", import.meta.url).href;

registerHooks({
    resolve(specifier, context, next) {
        if (specifier === "ad4m:host") return { url: hostUrl, shortCircuit: true };
        return next(specifier, context);
    },
    load(url, context, next) {
        const finish = (loaded: { source?: string | ArrayBuffer | Uint8Array; format?: string | null }) => {
            if (!url.endsWith("/bootstrap-languages/server-link-language/index.ts")) return loaded;
            const source = Buffer.from(loaded.source ?? "").toString("utf8");
            // tsx keeps the declaration, with or without spaces around `=`.
            const rewritten = source.replace(/const UID\s*=\s*"<to-be-filled>"/, 'const UID = "room-public"');
            if (!rewritten.includes('const UID = "room-public"')) {
                const at = source.indexOf("UID");
                throw new Error(
                    `UID placeholder was not rewritten in ${url} (len ${source.length}): ${source.slice(Math.max(0, at - 80), at + 120)}`,
                );
            }
            // shortCircuit so the rewritten source is the module, not loaded again.
            return { ...loaded, source: rewritten, shortCircuit: true };
        };
        const result = next(url, context);
        return result && typeof (result as Promise<unknown>).then === "function"
            ? (result as Promise<Parameters<typeof finish>[0]>).then(finish)
            : finish(result as Parameters<typeof finish>[0]);
    },
});

const language = await import("../index.ts");
const syncModule = await import("../src/sync.js");

const secret = ed25519.utils.randomPrivateKey();
const memberDid = didForEd25519PublicKey(ed25519.getPublicKey(secret));
const ADMIN = "did:key:zAdmin";

class FakeSocket extends EventTarget {
    static latest: FakeSocket | null = null;

    constructor(_url: string) {
        super();
        FakeSocket.latest = this;
        queueMicrotask(() => this.dispatchEvent(new Event("open")));
    }

    send(data: string): void {
        const msg = JSON.parse(data) as { type?: string };
        if (msg.type !== "auth") return;
        queueMicrotask(() => {
            this.dispatchEvent(new MessageEvent("message", {
                data: JSON.stringify({ type: "online-agents", agents: [] }),
            }));
        });
    }

    close(code?: number, reason?: string): void {
        this.dispatchEvent(new CloseEvent("close", { code: code ?? 1000, reason: reason ?? "" }));
    }

    push(msg: unknown): void {
        this.dispatchEvent(new MessageEvent("message", { data: JSON.stringify(msg) }));
    }
}

function installSocket(): void {
    globalThis.WebSocket = FakeSocket as unknown as typeof WebSocket;
}

async function until(cond: () => Promise<boolean>, label: string): Promise<void> {
    const start = Date.now();
    while (!(await cond())) {
        if (Date.now() - start > 2000) throw new Error(`timed out waiting for ${label}`);
        await new Promise((resolve) => setTimeout(resolve, 5));
    }
}

interface Boot {
    /** Room keys `/keys` returns. A function so a test can change them. */
    keys: () => unknown;
    /** When set, `GET /keys` answers this status and body instead of `keys`. */
    keysError?: { status: number; body: string };
}

function httpFor(boot: Boot) {
    return async (url: string, method: string, _headersJson: string, body: string) => {
        const path = url.slice(url.indexOf("/rooms/"));
        if (path.endsWith("/auth") && method === "POST") {
            const parsed = JSON.parse(body) as { signature?: string };
            if (!parsed.signature) return { status: 200, body: JSON.stringify({ challenge: "ab".repeat(32) }) };
            return { status: 200, body: JSON.stringify({ token: "test-token" }) };
        }
        if (path.endsWith("/acl") && method === "GET") {
            return {
                status: 200,
                body: JSON.stringify({ admin: ADMIN, members: [{ did: memberDid }, { did: ADMIN }] }),
            };
        }
        if (path.endsWith("/keys/missing") && method === "GET") {
            return { status: 200, body: JSON.stringify({ membersNeedingHistoricalKeys: [] }) };
        }
        if (path.endsWith("/keys") && method === "GET") {
            if (boot.keysError) return boot.keysError;
            return { status: 200, body: JSON.stringify({ keys: boot.keys() }) };
        }
        if (path.includes("/sync") && method === "GET") {
            return { status: 200, body: JSON.stringify({ entries: [], sequence: 1, next: null }) };
        }
        if (path.includes("/render") && method === "GET") {
            return { status: 200, body: JSON.stringify({ entries: [], upto: 1, revision: "cd".repeat(32), next: null }) };
        }
        if (path.endsWith("/commit") && method === "POST") {
            return { status: 200, body: JSON.stringify({ sequence: 2, revision: "ef".repeat(32) }) };
        }
        throw new Error(`unexpected ${method} ${url}`);
    };
}

/** A restarted member: cursor 1 already stored, no held entry, then `init`. */
async function bootMember(boot: Boot): Promise<void> {
    state.did = memberDid;
    state.store.clear();
    state.calls.length = 0;
    state.store.set("cursor", JSON.stringify({ sequence: 1, revision: "cd".repeat(32) }));
    state.openSealed = (sealed) => bytesToHex(openSealed(sealed as Parameters<typeof openSealed>[0], secret));
    state.http = httpFor(boot);
    installSocket();
    syncModule._resetSyncStateForTests();
    await language.init();
    await until(async () => (await language.perspectiveSyncStatus()).socketConnected === true, "socket open");
}

const diff = (): PerspectiveDiff => ({
    additions: [{
        author: memberDid,
        timestamp: "2026-01-01T00:00:00.000Z",
        data: { source: "a", target: "b", predicate: "p" },
        proof: { signature: "sig", key: "key" },
    } satisfies LinkExpression],
    removals: [],
});

function commitsPosted(): number {
    return state.calls.filter((call) => call.method === "POST" && call.url.includes("/commit")).length;
}

afterEach(async () => {
    await language.teardown();
});

describe("public commit: a keyless rejection records the wait", { concurrency: false }, () => {
    it("a member with no keys rejects, reports waitingForKey 1, and a granted key clears it", async () => {
        let keys: unknown[] = [];
        await bootMember({ keys: () => keys });
        const before = await language.perspectiveSyncStatus();
        assert.equal(before.cursor, 1);
        assert.equal(before.heldEntries, 0);
        assert.equal(before.waitingForKey, 0);

        await assert.rejects(() => language.perspectiveCommit(diff()), /holds no room key/);

        assert.equal(commitsPosted(), 0);
        assert.equal((await language.perspectiveSyncStatus()).waitingForKey, 1);

        const roomKey = generateRoomKey();
        keys = [{
            version: 1,
            encryptedKey: sealToDid(memberDid, roomKey),
            commitment: roomKeyCommitment(roomKey),
        }];
        FakeSocket.latest?.push({ type: "keys-granted", versions: [1] });

        await until(async () => (await language.perspectiveSyncStatus()).waitingForKey === 0, "waitingForKey cleared");
        assert.equal((await language.perspectiveSyncStatus()).waitingForKey, 0);
        assert.equal(commitsPosted(), 0);
    });

    it("a member whose /keys read fails rejects, and a connection or auth error is not a missing key: waitingForKey stays 0", async () => {
        await bootMember({
            keys: () => [],
            keysError: { status: 500, body: "down" },
        });
        assert.equal((await language.perspectiveSyncStatus()).waitingForKey, 0);

        await assert.rejects(() => language.perspectiveCommit(diff()), /could not be acquired/);

        assert.equal(commitsPosted(), 0);
        assert.equal((await language.perspectiveSyncStatus()).waitingForKey, 0);
    });
});
