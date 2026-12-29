// `ad4m:host` for the public commit test. The language imports it through
// `@coasys/ad4m-ldk`; the test resolves that specifier at this file.

export const state = {
    did: "did:key:zMember",
    /** @type {Map<string, string>} */
    store: new Map(),
    /** @type {Array<{ url: string, method: string, body: string }>} */
    calls: [],
    /** @type {(url: string, method: string, headersJson: string, body: string) => Promise<{ status: number, body: string }>} */
    http: async () => {
        throw new Error("no http handler");
    },
    /** @type {(sealed: unknown) => string} */
    openSealed: () => {
        throw new Error("no openSealed");
    },
};

function unused(name) {
    return () => {
        throw new Error(`ad4m:host ${name} is not used by this test`);
    };
}

export function agentDid() {
    return state.did;
}
export const agentSigningKeyId = unused("agentSigningKeyId");
export const agentSign = unused("agentSign");
export function agentSignStringHex() {
    return "aa".repeat(64);
}
export function agentOpenSealed(sealed) {
    return state.openSealed(sealed);
}
export const agentCreateSignedExpression = unused("agentCreateSignedExpression");
export const agentGetAllLocalUserDids = unused("agentGetAllLocalUserDids");
export const agentCreateSignedExpressionForUser = unused("agentCreateSignedExpressionForUser");
export const agentDidForUser = unused("agentDidForUser");
export const holochainRegisterDnas = unused("holochainRegisterDnas");
export const holochainCall = unused("holochainCall");
export const holochainCallAsync = unused("holochainCallAsync");
export function httpFetch(url, method, headersJson, body) {
    state.calls.push({ url, method, body });
    return state.http(url, method, headersJson, body);
}
export const hash = unused("hash");
export const languageStorageDirectory = unused("languageStorageDirectory");
export const languageAddress = unused("languageAddress");
export const languageSettings = unused("languageSettings");
export function emitPerspectiveDiff() {}
export function emitSyncStateChange() {}
export function emitTelepresenceSignal() {}
export function emitSignal() {}
export function storageGet(key) {
    return state.store.get(key) ?? null;
}
export function storagePut(key, value) {
    state.store.set(key, value);
}
export function storageDelete(key) {
    state.store.delete(key);
}
export function storageListKeys(prefix) {
    const keys = [...state.store.keys()];
    return prefix ? keys.filter((key) => key.startsWith(prefix)) : keys;
}
export const readStorageFile = unused("readStorageFile");
export const writeStorageFile = unused("writeStorageFile");
