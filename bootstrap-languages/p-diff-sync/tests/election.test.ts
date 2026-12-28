/**
 * Tests for election.ts: two agents elect the same scribe. The host of a multi-user executor
 * elects with its main agent's DID `m` while its cell tells peers the DID `o` of a member (the
 * stall of 28 Dec): for `o < r < m` (r = the remote's DID) nobody was scribe.
 */

import { describe, it } from "node:test";
import assert from "node:assert/strict";

import { electionKey, isScribe, refreshedKey } from "../election.ts";

const DIDS = { a: "did:key:zA", b: "did:key:zB", c: "did:key:zC" };

function permutations<T>(items: T[]): T[][] {
    if (items.length <= 1) return [items];
    return items.flatMap((item, i) =>
        permutations([...items.slice(0, i), ...items.slice(i + 1)]).map((rest) => [item, ...rest]),
    );
}

/** Which of the two agents is the scribe, each by its own view. */
function scribes(hostKey: string, remoteKey: string, hostSees: string, remoteSees: string) {
    return { host: isScribe(hostKey, [hostSees]), remote: isScribe(remoteKey, [remoteSees]) };
}

describe("election key", () => {
    it("is the DID the cell names, else the main agent's DID", () => {
        assert.equal(electionKey("did:member", "did:main"), "did:member");
        assert.equal(electionKey(null, "did:main"), "did:main");
        assert.equal(electionKey(undefined, "did:main"), "did:main");
        assert.equal(electionKey("", "did:main"), "did:main");
    });
});

describe("scribe", () => {
    it("is the lowest key, also when the set holds the own key twice", () => {
        assert.equal(isScribe("b", ["c", "a"]), false);
        assert.equal(isScribe("a", ["c", "b", "a"]), true);
        assert.equal(isScribe("a", []), true);
    });

    it("is exactly one of two agents for every order of main DID, member DID and remote DID", () => {
        for (const [m, o, r] of permutations([DIDS.a, DIDS.b, DIDS.c])) {
            // The host: main agent m, its cell names the member o. Peers see o (signals carry the
            // key, get_online_agents asks the cell), the remote sees itself as r.
            const hostKey = electionKey(o, m);
            const remoteKey = electionKey(r, r);
            const { host, remote } = scribes(hostKey, remoteKey, remoteKey, hostKey);
            assert.equal(host !== remote, true, `m=${m} o=${o} r=${r}: host=${host} remote=${remote}`);
        }
    });

    it("was nobody for o < r < m when the host elected with its main DID", () => {
        const [o, r, m] = [DIDS.a, DIDS.b, DIDS.c];
        const oldHostKey = m;
        // Peers know the host as o: the remote's set is {r, o}, the host's set is {m, r}.
        const { host, remote } = scribes(oldHostKey, r, r, o);
        assert.deepEqual({ host, remote }, { host: false, remote: false });
    });
});

describe("refreshedKey", () => {
    it("follows the DID the cell names", async () => {
        assert.equal(await refreshedKey(async () => ({ did: DIDS.b }), DIDS.a, DIDS.c), DIDS.b);
    });

    it("keeps the last key when the read fails", async () => {
        const failing = async () => {
            throw new Error("no DID link yet");
        };
        assert.equal(await refreshedKey(failing, DIDS.a, DIDS.c), DIDS.a);
        assert.equal(await refreshedKey(failing, "", DIDS.c), DIDS.c);
    });

    it("falls back to the main DID when the cell names none", async () => {
        assert.equal(await refreshedKey(async () => ({ did: null }), DIDS.a, DIDS.c), DIDS.c);
    });
});
