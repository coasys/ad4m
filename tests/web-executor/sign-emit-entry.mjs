// The instrumented commit language of language-sync.test.mjs's signing case
// (S13b items 10 and 11). Its `perspectiveCommit` — the call the executor's
// commit() holds its locks across — forces a full link-server token renewal
// (fresh challenge, agentSignStringHex, verify) and then emits a routed diff
// carrying the fresh challenge and its signature inside one agent-signed
// link. The test verifies both signatures under the agent's DID: signing ran
// while the commit was held, and the emit from inside the JS commit was
// routed and ingested.
//
// `ad4m:host` resolves to web-executor/js/ad4m-host-shim.mjs at bundle time;
// `__AD4M_HOST_KEY__`, `__SIGN_EMIT_SERVER__` and `__SIGN_EMIT_ROOM__` are
// baked in by the build.

import {
    agentDid,
    agentSignStringHex,
    agentSigningKeyId,
    emitPerspectiveDiff,
    httpFetch,
} from "ad4m:host";

const AUTH = `${__SIGN_EMIT_SERVER__}/rooms/${__SIGN_EMIT_ROOM__}/auth`;
const HEADERS = JSON.stringify({ "content-type": "application/json" });
const json = (body) => JSON.parse(body);

export async function perspectiveCommit(_diff) {
    const did = agentDid();
    // A real renewal inside the held commit: a fresh challenge, signed, then
    // traded for a fresh session token. Any step failing fails the commit,
    // so the RPC caller sees it.
    const issued = await httpFetch(AUTH, "POST", HEADERS, JSON.stringify({ did }));
    const { challenge } = json(issued.body);
    const signature = agentSignStringHex(challenge);
    const verified = await httpFetch(
        AUTH,
        "POST",
        HEADERS,
        JSON.stringify({ did, challenge, signature }),
    );
    if (verified.status !== 200) {
        throw new Error(`mid-commit renewal failed: ${verified.status} ${verified.body}`);
    }
    // The emit, still inside the held commit. Its one link carries the
    // challenge and its signature, and its proof is a second signature —
    // over exactly what hash_data_and_timestamp hashes: SHA-256 of
    // serde_json(data) + the RFC 3339 milliseconds timestamp (the Link
    // struct serialises predicate, source, target, in that order).
    const data = {
        predicate: "test://emit/in-commit",
        source: `test://emit/challenge/${challenge}`,
        target: `test://emit/sig/${signature}`,
    };
    const timestamp = new Date().toISOString();
    const proof = agentSignStringHex(JSON.stringify(data) + timestamp);
    emitPerspectiveDiff({
        additions: [
            {
                author: did,
                timestamp,
                data,
                proof: { key: agentSigningKeyId(), signature: proof },
            },
        ],
        removals: [],
    });
}


export const peersSetLocal = () => {};
export const init = async () => {};
export const teardown = async () => {};
