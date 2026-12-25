// The `ad4m:host` module a language bundle links against in the web
// executor. Two ways in, one module each: a page-built bundle resolves
// `ad4m:host` to this file at bundle time and defines `__AD4M_HOST_KEY__`
// as its host key (`tests/web-executor/server-link-bundle.mjs`); a bundle
// fetched for install-by-address keeps `ad4m:host` as a bare specifier,
// which the install loader rewrites to this file's URL with the language's
// address and the attempt in `?key=` — the query makes every attempt's
// shim its own module (`local-language.ts` registers the host under the
// key before the bundle imports, and drops it when an attempt fails, so
// work a failed init left running resolves no host — a retry's host has
// a different key). A bundle never sees another language's host. Imported
// with neither a define nor a key it throws.
//
// What delegates to the Wasm core's exports (`web-executor/src/lib.rs`,
// `rust_executor::web::languages`) is the part of `ad4m:host` the bundle's
// host object implements — signing, hashing, fetch, storage, the emit
// callbacks. Everything else throws "[ad4m:host] … is not available in the
// web executor" — Holochain included, the explicit error item 6 asks for.
// The names are all of `ad4m-ldk/js/src/imports.ts`'s re-exports: a bundle
// links at build time, and a name absent here fails the build, not the call.

// The bundle builder's `define` rewrites this identifier into the host
// key's string literal (esbuild replaces identifiers, not string
// contents); a fetched bundle's shim reads its key out of its own URL.
const HOST_KEY = typeof __AD4M_HOST_KEY__ !== 'undefined'
    ? __AD4M_HOST_KEY__
    : new URL(import.meta.url).searchParams.get('key')

const hosts = () => (globalThis.__ad4mHosts ??= new Map())

const host = () => {
    const found = hosts().get(HOST_KEY)
    if (!found) {
        throw new Error(`[ad4m:host] no host is registered for "${HOST_KEY}"`)
    }
    return found
}

// The thrown error is classified by fields, not by its text: `code` is
// `AD4M_HOST_UNSUPPORTED` and `capability` names what is missing. The core
// (`rust_executor::web::languages::unsupported_capability`) reads these when
// a language's `init` rejects: a load that really reached Holochain latches
// its address uninstallable; a bundle that only mentions Holochain does not.
export const HOST_UNSUPPORTED = 'AD4M_HOST_UNSUPPORTED'
const notAvailable = (what, capability = what) => () => {
    const error = new Error(`[ad4m:host] ${what} is not available in the web executor`)
    error.code = HOST_UNSUPPORTED
    error.capability = capability
    throw error
}

// Agent (spec 7.1)
export const agentDid = () => host().agentDid()
export const agentSigningKeyId = () => host().agentSigningKeyId()
export const agentSign = (payload) => host().agentSign(payload)
export const agentSignStringHex = (payload) => host().agentSignStringHex(payload)
export const agentOpenSealed = (sealed) => host().agentOpenSealed(sealed)
export const agentCreateSignedExpression = (data) => host().agentCreateSignedExpression(data)
export const agentGetAllLocalUserDids = notAvailable('agentGetAllLocalUserDids (managed agents)')
export const agentCreateSignedExpressionForUser = notAvailable('agentCreateSignedExpressionForUser (managed agents)')
export const agentDidForUser = notAvailable('agentDidForUser (managed agents)')

// Holochain (spec 7.2): the web executor runs no conductor.
export const holochainRegisterDnas = notAvailable('Holochain', 'holochain')
export const holochainCall = notAvailable('Holochain', 'holochain')
export const holochainCallAsync = notAvailable('Holochain', 'holochain')

// HTTP fetch (spec 7.2b)
export const httpFetch = (url, method, headers, body, maxBytes) =>
    host().httpFetch(url, method, headers, body, maxBytes)

// Runtime utilities (spec 7.7)
export const hash = (data) => host().hash(data)

// Language context (spec 7.3): the storage directory is a logical per-language
// path — the web executor has no per-language filesystem dir, but languages
// that only touch the value must not fail on it.
export const languageStorageDirectory = () => `/lang-storage/${host().languageAddress()}`
export const languageAddress = () => host().languageAddress()
export const languageSettings = () => host().languageSettings()

// Event emission (spec 7.5): fire-and-forget, as the core's exports are.
export const emitPerspectiveDiff = (diff) => host().emitPerspectiveDiff(diff)
export const emitSyncStateChange = (state) => host().emitSyncStateChange(state)
export const emitTelepresenceSignal = (payload, recipientDid) =>
    host().emitTelepresenceSignal(payload, recipientDid)
export const emitSignal = notAvailable('emitSignal (holochain signal)', 'holochain')

// Storage KV (spec 7.4): in memory, per language.
export const storageGet = (key) => host().storageGet(key)
export const storagePut = (key, value) => host().storagePut(key, value)
export const storageDelete = (key) => host().storageDelete(key)
export const storageListKeys = (prefix) => host().storageListKeys(prefix)

// Storage File I/O (spec 7.6): shared-file stores read and write through
// the host's backend (Node's fs under the test harness; no backend on a
// host that does not provide one — `host()` throws the same way).
export const readStorageFile = (path) => host().readStorageFile(path)
export const writeStorageFile = (path, data) => host().writeStorageFile(path, data)
