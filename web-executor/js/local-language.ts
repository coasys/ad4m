// A local language: a plain ESM bundle the page loads beside the Wasm core
// and registers under its address with the language host. The bundle imports
// `ad4m:host`, which the bundle builder resolved to `ad4m-host-shim.mjs`
// keyed to this language: the host object below is what its calls reach.
//
// `load` registers the bundle's flat exports with the language host before
// running `init`, so a diff the language emits during `init` is routable —
// but only reaches a perspective whose attach (`linkLanguage.attach`)
// already wrote its neighbourhood. `unload` calls the bundle's `teardown`,
// then drops the host and the registration (the core's `unregisterLanguage`
// ends its call queue).

import type { WebExecutorCore } from './worker.ts'
import type { LanguageHost, HostedLanguage } from './language-host.ts'
import { currentWorkerAssets } from './worker-assets.ts'
// Before any bundle evaluates: the globals its module-level code expects
// (Buffer, the DOM stubs) — language-globals.ts.
import './language-globals.ts'

/** What the page is given to load one local language. */
export interface LocalLanguageSpec {
    /** The language's address — the identity its emits and calls carry. */
    address: string
    /** `import()` specifier of the bundle (a `file:` URL or relative path). */
    bundleUrl: string
    /** The key the bundle was built under; defaults to `address`. */
    hostKey?: string
}

/** A loaded local language: its address, and how to take it down. */
export interface LocalLanguage {
    address: string
    /** Runs the bundle's `teardown`, then drops the host and registration. */
    unload(): Promise<void>
}

interface LanguageModule {
    init?: () => Promise<void>
    teardown?: () => Promise<void>
}

// `globalThis.__ad4mHosts` is the map `ad4m-host-shim.mjs` reads: host key →
// the host object the bundle's `ad4m:host` calls delegate to.
type HostShim = ReturnType<typeof makeHost>
const hosts = (): Map<string, HostShim> => {
    const g = globalThis as { __ad4mHosts?: Map<string, HostShim> }
    g.__ad4mHosts ??= new Map()
    return g.__ad4mHosts
}

// Every host key a bundle ever imported under. The ESM cache keys on the
// specifier, and the bundle's `ad4m:host` key is baked at build time — a
// second `import()` returns the FIRST load's module, whose closures and
// in-flight calls then resolve the freshly registered host (an old HTTP
// response would write the new KV). `unload` cannot make a key loadable
// again: a reload means a new Worker.
const spentKeys = new Set<string>()

// The `ad4m:host` implementation one loaded bundle delegates to. The agent,
// hashing and emit functions are the synchronous Wasm exports; fetch goes to
// the platform's; storage is an in-memory map per language (gone on unload,
// as native's per-language KV is gone when the executor's store is). The
// shared-store extension's file calls are synchronous in the host contract
// (`host.d.ts`: `readStorageFile` answers a string, not a promise), so they
// read and write real files only where a synchronous fs exists — Node's
// builtin under the test harness; `process` absent on any other platform
// throws the same not-available error, and the store language runs on its
// KV mode when its settings name no `storagePath`.
const nodeFs = (): typeof import('node:fs') => {
    const fs = (globalThis as { process?: { getBuiltinModule?: (id: string) => unknown } })
        .process?.getBuiltinModule?.('node:fs') as typeof import('node:fs') | undefined
    if (!fs) {
        throw new Error(
            '[ad4m:host] the Storage File I/O extension is not available in the web executor',
        )
    }
    return fs
}

const nodePath = (): typeof import('node:path') => {
    const path = (globalThis as { process?: { getBuiltinModule?: (id: string) => unknown } })
        .process?.getBuiltinModule?.('node:path') as typeof import('node:path') | undefined
    if (!path) {
        throw new Error(
            '[ad4m:host] the Storage File I/O extension is not available in the web executor',
        )
    }
    return path
}

// `httpFetch` follows the native host's contract (js_core/host.js): one
// timeout on headers and body together (a language serves its calls one at
// a time, so a server that accepts and never answers would otherwise block
// it until the OS drops the connection), and a byte cap on the reply the
// caller's `maxBytes` may only lower. A refusal throws `code` "too-large";
// transport failures carry the text `httpFetch <method> <url> failed:` /
// `timed out after`, which the pending-diff queue reads to keep retrying.
const HTTP_FETCH_TIMEOUT_MS = 10_000
const HTTP_FETCH_MAX_BYTES = 32 * 1024 * 1024

const replyLimit = (maxBytes?: number): number =>
    typeof maxBytes === 'number' && isFinite(maxBytes) && maxBytes >= 0
        ? Math.min(Math.floor(maxBytes), HTTP_FETCH_MAX_BYTES)
        : HTTP_FETCH_MAX_BYTES

const tooLarge = (method: string, url: string, limit: number): Error => {
    const e = new Error(
        `httpFetch ${method} ${redactUrl(url)} ` +
            `refused: the reply body is larger than ${limit} bytes`,
    ) as Error & { code?: string }
    e.code = 'too-large'
    return e
}

// The body of `res` as text, read chunk by chunk and refused past `limit`
// bytes. A refusal cancels the body, which closes the connection.
const readCapped = async (
    res: Response,
    limit: number,
    method: string,
    url: string,
): Promise<string> => {
    if (!res.body) return ''
    const declared = res.headers.get('content-length')
    if (declared !== null && Number(declared) > limit) {
        void res.body.cancel().catch(() => {})
        throw tooLarge(method, url, limit)
    }
    const reader = res.body.getReader()
    const chunks: Uint8Array[] = []
    let total = 0
    for (;;) {
        const step = await reader.read()
        if (step.done) break
        total += step.value.byteLength
        if (total > limit) {
            void reader.cancel().catch(() => {})
            throw tooLarge(method, url, limit)
        }
        chunks.push(step.value)
    }
    const all = new Uint8Array(total)
    let at = 0
    chunks.forEach((c) => {
        all.set(c, at)
        at += c.byteLength
    })
    return new TextDecoder().decode(all)
}

// The URL as it may appear in an error: fetch sends `user:pass@` as Basic
// auth and query strings often carry tokens, and these errors reach the
// executor log and clients. Keeps scheme, host, port and path.
const redactUrl = (url: string): string => {
    try {
        const u = new URL(url)
        u.username = ''
        u.password = ''
        if (u.search) u.search = '?redacted'
        u.hash = ''
        return u.href
    } catch {
        return '<unparseable url>'
    }
}

// `message` with every form of `url` replaced by its redacted form, and any
// remaining copy of its password or query removed.
const scrubUrl = (message: unknown, url: string): string => {
    let out = String(message)
    const redacted = redactUrl(url)
    const secrets: string[] = []
    const forms = [url]
    try {
        const u = new URL(url)
        forms.push(u.href)
        if (u.password) secrets.push(u.password)
        if (u.search.length > 1) secrets.push(u.search.slice(1))
    } catch {
        // unparseable: only the raw form
    }
    forms.forEach((f) => {
        out = out.split(f).join(redacted)
    })
    secrets.forEach((s) => {
        out = out.split(s).join('<redacted>')
    })
    return out
}

// The File I/O extension's scope: the language's own directory — the
// `storagePath` its settings name. A fetched language's settings are the
// seed's `languageSettings[address]`, never the bundle's own words, so the
// operator's pin is the grant. Native scopes the same calls through Deno
// permissions to the language's storage dir (plus the working dir for a
// system language); here every path that resolves outside the granted
// directory — absolute or through `..` — is refused, and a language whose
// settings name no `storagePath` gets no file IO at all.
const storageDir = (settingsJson: string): string | null => {
    try {
        const settings = JSON.parse(settingsJson || 'null') as { storagePath?: unknown } | null
        return settings &&
            typeof settings === 'object' &&
            typeof settings.storagePath === 'string' &&
            settings.storagePath !== ''
            ? settings.storagePath
            : null
    } catch {
        return null
    }
}

function makeHost(core: WebExecutorCore, address: string, settingsJson = '{}') {
    const storage = new Map<string, string>()
    const root = storageDir(settingsJson)
    const scopedStoragePath = (path: string): string => {
        const node = nodePath()
        if (root === null) {
            throw new Error(
                '[ad4m:host] the Storage File I/O extension is not available in the web executor: ' +
                    'the language names no storagePath in its settings',
            )
        }
        const base = node.resolve(root)
        const resolved = node.resolve(base, path)
        if (resolved !== base && !resolved.startsWith(base + node.sep)) {
            throw new Error(
                `[ad4m:host] ${path} is outside the language's storage directory`,
            )
        }
        return resolved
    }
    return {
        agentDid: () => core.host_agent_did(),
        agentSigningKeyId: () => core.host_agent_signing_key_id(),
        agentSignStringHex: (payload: string) => core.host_agent_sign_string_hex(payload),
        agentSign: (payload: Uint8Array) => core.host_agent_sign(payload),
        agentCreateSignedExpression: (data: unknown) =>
            JSON.parse(core.host_agent_create_signed_expression(JSON.stringify(data))),
        agentOpenSealed: (sealed: unknown) =>
            core.host_agent_open_sealed(JSON.stringify(sealed)),
        hash: (data: string) => core.host_hash(data),
        languageAddress: () => address,
        languageSettings: () => settingsJson,
        readStorageFile: (path: string) =>
            nodeFs().readFileSync(scopedStoragePath(path), 'utf8'),
        writeStorageFile: (path: string, data: string) =>
            void nodeFs().writeFileSync(scopedStoragePath(path), data),
        async httpFetch(
            url: string,
            method: string,
            headersJson: string,
            body?: string,
            maxBytes?: number,
        ) {
            const limit = replyLimit(maxBytes)
            let headers: Record<string, string> = {}
            if (headersJson && headersJson.length > 0) {
                try {
                    const parsed = JSON.parse(headersJson)
                    if (parsed && typeof parsed === 'object') headers = parsed
                } catch {
                    // empty headers
                }
            }
            const signal = AbortSignal.timeout(HTTP_FETCH_TIMEOUT_MS)
            const verb = method || 'GET'
            const init: RequestInit = { method: verb, headers, signal }
            if (body && body.length > 0 && verb !== 'GET' && verb !== 'HEAD') {
                init.body = body
            }
            try {
                const res = await fetch(url, init)
                const text = await readCapped(res, limit, verb, url)
                return { status: res.status, body: text }
            } catch (e) {
                if (e && (e as { code?: string }).code === 'too-large') throw e
                if (signal.aborted) {
                    throw new Error(
                        `httpFetch ${verb} ${redactUrl(url)} ` +
                            `timed out after ${HTTP_FETCH_TIMEOUT_MS} ms`,
                    )
                }
                // The runtime's error names the raw URL, so the message is
                // rebuilt from a scrubbed copy and the original is not kept.
                throw new Error(
                    `httpFetch ${verb} ${redactUrl(url)} failed: ` +
                        scrubUrl(e instanceof Error ? e.message : e, url),
                )
            }
        },
        storageGet: (key: string) => storage.get(key) ?? null,
        storagePut: (key: string, value: string) => void storage.set(key, value),
        storageDelete: (key: string) => void storage.delete(key),
        storageListKeys: (prefix?: string) =>
            [...storage.keys()].filter((key) => prefix === undefined || key.startsWith(prefix)),
        emitPerspectiveDiff: (diff: unknown) =>
            core.language_emit_perspective_diff(address, JSON.stringify(diff)),
        emitSyncStateChange: (state: string) => core.language_emit_sync_state(address, state),
        emitTelepresenceSignal: (payload: unknown, recipientDid?: string) =>
            core.language_emit_telepresence_signal(
                address,
                JSON.stringify(payload),
                recipientDid ?? null,
            ),
    }
}

/** Loads a local language bundle and registers it under `spec.address`. */
export async function loadLocalLanguage(
    core: WebExecutorCore,
    languageHost: LanguageHost,
    spec: LocalLanguageSpec,
): Promise<LocalLanguage> {
    const key = spec.hostKey ?? spec.address
    if (hosts().has(key)) {
        throw new Error(`a local language is already loaded under "${key}"`)
    }
    if (spentKeys.has(key)) {
        throw new Error(
            `a local language under "${key}" was loaded once in this Worker; ` +
                `a reload would reuse its cached module — reload the Worker instead`,
        )
    }
    hosts().set(key, makeHost(core, spec.address))
    try {
        const module = (await import(spec.bundleUrl)) as LanguageModule & HostedLanguage
        // The module is cached from here on: whatever happens below, the key
        // can never load cleanly again in this Worker.
        spentKeys.add(key)
        // The module namespace itself is the hosted language: `register`
        // keeps only the exports `EXPORTS` names. Registering before `init`
        // runs is what makes a diff emitted during `init` routable.
        languageHost.register(spec.address, module)
        try {
            await module.init?.()
        } catch (error) {
            languageHost.unregister(spec.address)
            // A failed init's teardown cleans up what it already started;
            // the spent key keeps any of it from ever reaching a host.
            try {
                await module.teardown?.()
            } catch {}
            throw error
        }
        const unload = async () => {
            try {
                await module.teardown?.()
            } finally {
                hosts().delete(key)
                languageHost.unregister(spec.address)
            }
        }
        return { address: spec.address, unload }
    } catch (error) {
        hosts().delete(key)
        throw error
    }
}

// The `ad4m:host` specifier a fetched bundle asks for. Kept bare by the
// install path's bundles, so it is the one marker the rewrite looks for.
const HOST_SPECIFIER = /(['"`])ad4m:host\1/g

// The fetched path's per-address attempt count. Every install attempt
// gets its own `data:` specifier and its own host key below, so a retry
// after a failed init imports a fresh module — native's retry is a fresh
// isolate — rather than re-entering the failed attempt's cached one: a
// module once imported can never be un-imported.
const fetchedAttempts = new Map<string, number>()

// The host key a live fetched language imported under, by address: set
// when an attempt starts, deleted when it fails (a completed one is in
// `spentKeys` anyway). An attempt's key dies with it, so work a failed
// init left running — a timer, a socket — resolves no host and never
// reaches the host a retry makes under the same address.
const liveFetchedHosts = new Map<string, string>()

/**
 * Imports a module from its source text. In a browser it goes through a `blob:` URL, which an
 * app's CSP allows with `script-src blob:` (the Worker already needs it); a `data:` module would
 * need `script-src data:`, which no app should have to grant. Node cannot import `blob:` URLs, so
 * there (the tests) it stays a `data:` URL. The blob URL is revoked once the import settles: the
 * module is evaluated and cached by then.
 */
async function importSource(source: string): Promise<unknown> {
    const isNode = typeof (globalThis as { process?: { versions?: { node?: string } } }).process?.versions?.node === 'string'
    if (isNode || typeof URL.createObjectURL !== 'function') {
        return import(`data:text/javascript;charset=utf-8,${encodeURIComponent(source)}`)
    }
    const url = URL.createObjectURL(new Blob([source], { type: 'text/javascript' }))
    try {
        return await import(/* @vite-ignore */ url)
    } finally {
        URL.revokeObjectURL(url)
    }
}

/**
 * Loads a bundle the install path fetched and verified. The core calls this
 * through `register_language_loader` only after the address's hash — and, for
 * a user-named address, the meta's proof and author — checked, so what runs
 * here is already trusted to be the language `address` names. The bundle
 * imports `ad4m:host` as a bare specifier; the rewrite points it at
 * `ad4m-host-shim.mjs?key=<address>#<attempt>` — the query keys the host
 * lookup and makes each attempt's shim its own cached module — or, in a blob
 * Worker, at a blob of the shim made for the attempt (`worker-assets.ts`).
 * `settingsJson` is the install meta's settings, `"{}"` when it names none.
 */
export async function loadFetchedLanguage(
    core: WebExecutorCore,
    languageHost: LanguageHost,
    address: string,
    source: string,
    settingsJson: string,
): Promise<void> {
    if (spentKeys.has(address)) {
        throw new Error(
            `a language under "${address}" was loaded once in this Worker; ` +
                `a reload would reuse its cached module — reload the Worker instead`,
        )
    }
    if (liveFetchedHosts.has(address) || hosts().has(address)) {
        // A fetched install in flight, or a local language under that address.
        throw new Error(`a language is already loaded under "${address}"`)
    }
    const attempt = (fetchedAttempts.get(address) ?? 0) + 1
    fetchedAttempts.set(address, attempt)
    const hostKey = `${address}#${attempt}`
    // Set before the first await, so a second load of the address is refused.
    liveFetchedHosts.set(address, hostKey)
    hosts().set(hostKey, makeHost(core, address, settingsJson))
    try {
        // Beside the script, `?key=` keys it; in a blob Worker (no base) it is a
        // blob of its own per attempt with the key in its source (worker-assets.ts).
        const shimUrl = await currentWorkerAssets().hostShimUrl(
            hostKey,
            () => new URL('./ad4m-host-shim.mjs', import.meta.url),
        )
        // The attempt marker makes every install's specifier distinct: the
        // ESM cache keys on it, so the retry a failed install gets from the
        // Rust side runs a fresh module instead of the cached failed one.
        const rewritten =
            source.replace(HOST_SPECIFIER, JSON.stringify(shimUrl)) +
            `\n// ad4m install attempt ${attempt}`
        const importAt = Date.now()
        const module = (await importSource(rewritten)) as LanguageModule & HostedLanguage
        const importedMs = Date.now() - importAt
        // Registering before `init` runs is what makes a diff emitted
        // during `init` routable. A loop step between the import and `init`
        // keeps an install's synchronous stretches off the worker's message
        // loop for longer than one task — queued RPC frames and the other
        // installs' steps run in between.
        languageHost.register(address, module)
        await new Promise((resolve) => setTimeout(resolve, 0))
        const initAt = Date.now()
        try {
            await module.init?.()
        } catch (error) {
            languageHost.unregister(address)
            // The failed attempt's teardown runs before its host goes:
            // whatever it leaves running anyway is fenced by the deleted
            // host key — its shim can only resolve that key.
            try {
                await module.teardown?.()
            } catch {}
            throw error
        }
        // The install path's `language.load` timing split, for the boot log:
        // a slow import is a big bundle parsing, a slow init is the language's
        // own startup (a store connect, a schema read).
        console.log(
            `[ad4m lang] ${address}: import ${importedMs} ms, init ${Date.now() - initAt} ms`,
        )
        // Only a load that completed spends the key: a failed attempt's
        // module never entered service, and the install path's retry
        // re-runs the pipeline under the next attempt's specifier.
        spentKeys.add(address)
    } catch (error) {
        hosts().delete(hostKey)
        liveFetchedHosts.delete(address)
        throw error
    }
}

/**
 * The worker ops the page calls: `localLanguage.load`, `localLanguage.unload`,
 * `linkLanguage.attach`, `linkLanguage.detach`. Every one answers a JSON-able
 * value or throws, as `call` ops on `WorkerHost` expect.
 */
export function localLanguageCalls(core: WebExecutorCore, languageHost: LanguageHost) {
    const loaded = new Map<string, LocalLanguage>()
    return {
        async 'localLanguage.load'(spec: LocalLanguageSpec) {
            if (loaded.has(spec.address)) {
                throw new Error(`local language already loaded: ${spec.address}`)
            }
            const language = await loadLocalLanguage(core, languageHost, spec)
            loaded.set(spec.address, language)
            return { address: language.address }
        },
        async 'localLanguage.unload'({ address }: { address: string }) {
            const language = loaded.get(address)
            if (!language) {
                throw new Error(`no local language loaded under ${address}`)
            }
            loaded.delete(address)
            await language.unload()
            return null
        },
        async 'linkLanguage.attach'({
            perspectiveUuid,
            languageAddress,
            creator,
        }: {
            perspectiveUuid: string
            languageAddress: string
            creator?: boolean
        }) {
            await core.attach_link_language(perspectiveUuid, languageAddress, creator ?? false)
            return null
        },
        async 'linkLanguage.detach'({ perspectiveUuid }: { perspectiveUuid: string }) {
            await core.detach_link_language(perspectiveUuid)
            return null
        },
    }
}
