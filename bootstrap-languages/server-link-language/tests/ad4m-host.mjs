// `ad4m:host` for the tests that drive the language's own index.ts, plus the
// publish-time template substitution, without an executor and without Deno.
//
// Two jobs:
//
//  - resolve `ad4m:host` to this module (registerHooks, same trick as
//    bootstrap-languages/local/tests/ad4m-host.mjs). index.ts pulls it in
//    through adapters-deno.ts and @coasys/ad4m-ldk's imports.js, which
//    re-exports every name below — so this file must export all of them.
//  - substitute the language's template variables (SERVER_URL, UID) as the
//    publisher does: a `load` hook returns the index.ts source the test put
//    in `instance.source`, so the imported language runs configured against
//    a real test server instead of staying inert on "<to-be-filled>".
//
// `fake` is the host's behaviour for the running test: the agent (DID +
// signing + openSealed), the KV store, the httpFetch implementation and the
// recorded emit* calls.

import { registerHooks } from "node:module";

export const fake = {
    agent: null,        // { did(), signStringHex(payload), openSealed(box) }
    storage: null,      // { get, put, delete, listKeys }
    httpFetch: null,    // (url, method, headersJson, body) => Promise<{status, body}>
    emittedDiffs: [],   // emitPerspectiveDiff payloads, in order
    syncStates: [],     // emitSyncStateChange states, in order
    telepresence: [],   // { payload, recipientDid } of emitTelepresenceSignal
};

const unused = (name) => () => {
    throw new Error(`ad4m:host mock: ${name}() is not implemented — this test's language path does not use it`);
};

export function agentDid() { return fake.agent.did(); }
export function agentSigningKeyId() { return `${fake.agent.did()}#primary`; }
export function agentSign() { unused("agentSign")(); }
export function agentSignStringHex(payload) { return fake.agent.signStringHex(payload); }
export function agentOpenSealed(sealed) { return fake.agent.openSealed(sealed); }
export function agentCreateSignedExpression() { unused("agentCreateSignedExpression")(); }
export function agentGetAllLocalUserDids() { return [fake.agent.did()]; }
export function agentCreateSignedExpressionForUser() { unused("agentCreateSignedExpressionForUser")(); }
export function agentDidForUser() { unused("agentDidForUser")(); }

export function holochainRegisterDnas() { unused("holochainRegisterDnas")(); }
export function holochainCall() { unused("holochainCall")(); }
export function holochainCallAsync() { unused("holochainCallAsync")(); }

export function httpFetch(url, method, headersJson, body) {
    return fake.httpFetch(url, method, headersJson, body);
}

export function hash() { unused("hash")(); }

export function languageStorageDirectory() { return ""; }
export function languageAddress() { return "server-link-language-test"; }
export function languageSettings() { return "{}"; }

export function emitPerspectiveDiff(diff) { fake.emittedDiffs.push(diff); }
export function emitSyncStateChange(state) { fake.syncStates.push(state); }
export function emitTelepresenceSignal(payload, recipientDid) {
    fake.telepresence.push({ payload, recipientDid });
}
export function emitSignal() {}

export function storageGet(key) { return fake.storage.get(key); }
export function storagePut(key, value) { fake.storage.put(key, value); }
export function storageDelete(key) { fake.storage.delete(key); }
export function storageListKeys(prefix) { return fake.storage.listKeys(prefix); }

export function readStorageFile() { return null; }
export function writeStorageFile() { unused("writeStorageFile")(); }

/**
 * The index.ts source the next `import("../index.ts")` receives, with the
 * template variables already filled (what the executor does at publish).
 * Set it before importing the language; the load hook serves it once.
 */
export const instance = { source: null };

const self = import.meta.url;
const indexUrl = new URL("../index.ts", import.meta.url).href;

registerHooks({
    resolve(specifier, context, next) {
        if (specifier === "ad4m:host") return { url: self, shortCircuit: true };
        return next(specifier, context);
    },
    load(url, context, nextLoad) {
        if (url === indexUrl) {
            if (instance.source === null) {
                throw new Error(
                    "tests/ad4m-host.mjs: set `instance.source` to the template-substituted index.ts source before importing the language",
                );
            }
            return { format: "module-typescript", source: instance.source, shortCircuit: true };
        }
        return nextLoad(url, context);
    },
});
