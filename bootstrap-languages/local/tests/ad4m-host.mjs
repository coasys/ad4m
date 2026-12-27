// `ad4m:host` for the tests: an in-memory store, no executor.
import { registerHooks } from "node:module";

const store = new Map();
const files = new Map();

const DID = "did:key:test";
export function agentDid() { return DID; }
export function storageGet(key) { return store.get(key) ?? null; }
export function storagePut(key, value) { store.set(key, value); }
export function emitPerspectiveDiff() {}
export function readStorageFile(path) { return files.get(path) ?? null; }
export function writeStorageFile(path, text) { files.set(path, text); }
export function agentCreateSignedExpression(data) {
    return { author: DID,timestamp: "2026-11-28T00:00:00.000Z", data, proof: { key: "", signature: "" } };
}

/**
 * What a test sets for the host functions of the agent language's identity interface:
 * `settings` (the language settings) and `http` (what `httpFetch` calls; `calls` records each
 * call as `{url, method, headers, body, maxBytes}`).
 */
export const fake = {
    settings: {},
    calls: [],
    http: async () => { throw new Error("no fake store"); },
};
export function languageSettings() { return JSON.stringify(fake.settings); }
export async function httpFetch(url, method, headersJson, body, maxBytes) {
    fake.calls.push({ url, method, headers: JSON.parse(headersJson), body, maxBytes });
    return fake.http(url, method, headersJson, body, maxBytes);
}

const self = import.meta.url;
registerHooks({
    resolve(specifier, context, next) {
        if (specifier === "ad4m:host") return { url: self, shortCircuit: true };
        return next(specifier, context);
    },
});
