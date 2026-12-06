// The `ad4m:host` module a local language bundle links against in the web
// executor. `tests/web-executor/server-link-bundle.mjs` resolves `ad4m:host`
// to this file at bundle time and defines `__AD4M_HOST_KEY__` as the
// bundle's per-language host key, so every language the page loads gets its
// own host (`local-language.ts` registers it under the key before the bundle
// imports). A bundle never sees another language's host. This file is a
// bundle input only: imported directly it throws, `__AD4M_HOST_KEY__` being
// defined nowhere.
//
// What delegates to the Wasm core's exports (`web-executor/src/lib.rs`,
// `rust_executor::web::languages`) is the part of `ad4m:host` the bundle's
// host object implements — signing, hashing, fetch, storage, the emit
// callbacks. Everything else throws "[ad4m:host] … is not available in the
// web executor" — Holochain included, the explicit error item 6 asks for.
// The names are all of `ad4m-ldk/js/src/imports.ts`'s re-exports: a bundle
// links at build time, and a name absent here fails the build, not the call.

// The bundle builder's `define` rewrites this identifier into the host key's
// string literal (esbuild replaces identifiers, not string contents).
const HOST_KEY = __AD4M_HOST_KEY__

const hosts = () => (globalThis.__ad4mHosts ??= new Map())

const host = () => {
    const found = hosts().get(HOST_KEY)
    if (!found) {
        throw new Error(`[ad4m:host] no host is registered for "${HOST_KEY}"`)
    }
    return found
}

const notAvailable = (what) => () => {
    throw new Error(`[ad4m:host] ${what} is not available in the web executor`)
}

// Agent (spec 7.1)
export const agentDid = () => host().agentDid()
export const agentSigningKeyId = () => host().agentSigningKeyId()
export const agentSign = notAvailable('agentSign (raw-payload signing)')
export const agentSignStringHex = (payload) => host().agentSignStringHex(payload)
export const agentOpenSealed = (sealed) => host().agentOpenSealed(sealed)
export const agentCreateSignedExpression = notAvailable('agentCreateSignedExpression')
export const agentGetAllLocalUserDids = notAvailable('agentGetAllLocalUserDids (managed agents)')
export const agentCreateSignedExpressionForUser = notAvailable('agentCreateSignedExpressionForUser (managed agents)')
export const agentDidForUser = notAvailable('agentDidForUser (managed agents)')

// Holochain (spec 7.2): the web executor runs no conductor.
export const holochainRegisterDnas = notAvailable('Holochain')
export const holochainCall = notAvailable('Holochain')
export const holochainCallAsync = notAvailable('Holochain')

// HTTP fetch (spec 7.2b)
export const httpFetch = (url, method, headers, body, maxBytes) =>
    host().httpFetch(url, method, headers, body, maxBytes)

// Runtime utilities (spec 7.7)
export const hash = (data) => host().hash(data)

// Language context (spec 7.3)
export const languageStorageDirectory = notAvailable('a language storage directory')
export const languageAddress = () => host().languageAddress()
export const languageSettings = () => host().languageSettings()

// Event emission (spec 7.5): fire-and-forget, as the core's exports are.
export const emitPerspectiveDiff = (diff) => host().emitPerspectiveDiff(diff)
export const emitSyncStateChange = (state) => host().emitSyncStateChange(state)
export const emitTelepresenceSignal = (payload, recipientDid) =>
    host().emitTelepresenceSignal(payload, recipientDid)
export const emitSignal = notAvailable('emitSignal (holochain signal)')

// Storage KV (spec 7.4): in memory, per language.
export const storageGet = (key) => host().storageGet(key)
export const storagePut = (key, value) => host().storagePut(key, value)
export const storageDelete = (key) => host().storageDelete(key)
export const storageListKeys = (prefix) => host().storageListKeys(prefix)

// Storage File I/O (spec 7.6): the optional extension is not installed.
export const readStorageFile = notAvailable('the Storage File I/O extension')
export const writeStorageFile = notAvailable('the Storage File I/O extension')
