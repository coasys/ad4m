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
import type { HwcConductor } from './hwc/conductor.ts'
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

/**
 * The `holochain` object of the boot config: its presence opts the HWC
 * (holo-web-conductor) bridge in. `linkerUrl`/`linkerWsUrl` point it at an
 * h2hc-linker's HTTP API and signal WebSocket (the ws URL derives from
 * `linkerUrl` when absent); `bootstrapUrl` is the k2 bootstrap the deployment
 * runs — the zero-arc client does not consume it today, the linker does. All
 * optional: `{}` enables the bridge offline (local chain, no DHT).
 */
export interface HolochainOptions {
    linkerUrl?: string
    linkerWsUrl?: string
    bootstrapUrl?: string
}

// The HWC bridge state: off until a boot `holochain` object or a
// `holochain.configure` worker op names the options. The runtime import keeps
// every @hwc/* module out of the Worker's graph until a language actually
// calls holochain* — under Node the specifier resolves `hwc/conductor.ts`
// beside this file, in the browser bundle it fetches `hwc-conductor.js`, the
// second entry point the bundler builds (like `ribosome-worker.js`).
let hwcOptions: HolochainOptions | null = null
let hwcConductor: Promise<HwcConductor> | null = null

// `new Function` hides the specifier from the bundler, so nothing of the HWC
// subtree lands in worker.js.
const lazyImport = (spec: string): Promise<typeof import('./hwc/conductor.ts')> =>
    new Function('spec', 'return import(spec)')(spec) as Promise<
        typeof import('./hwc/conductor.ts')
    >

const HWC_CONDUCTOR_FILE = 'hwc-conductor.js'
const RIBOSOME_WORKER_FILE = 'ribosome-worker.js'

const isNodeRuntime = (): boolean =>
    typeof (globalThis as { process?: { versions?: { node?: string } } }).process?.versions
        ?.node === 'string'

function hwcModule(): Promise<typeof import('./hwc/conductor.ts')> {
    if (isNodeRuntime()) {
        return lazyImport(new URL('./hwc/conductor.ts', import.meta.url).href)
    }
    const url = currentWorkerAssets().url(
        HWC_CONDUCTOR_FILE,
        () => new URL(`./${HWC_CONDUCTOR_FILE}`, import.meta.url),
    )
    return lazyImport(url.href)
}

/**
 * The Worker's one conductor once HWC is enabled; throws the same
 * not-available error as the other unbridged calls while it is off —
 * synchronously, because the host contract's refusal must reach a caller
 * that does not await. The ribosome worker's URL resolves through this
 * module's `currentWorkerAssets` (hwc-conductor.js's bundled copy would not
 * see `setWorkerAssets`) and is handed to `configure`.
 */
function hwc(core: WebExecutorCore, languageHost: LanguageHost): Promise<HwcConductor> {
    const opts = hwcOptions
    if (opts === null) {
        throw new Error('Holochain is not available in the web executor')
    }
    hwcConductor ??= hwcModule().then(async (mod) => {
        const conductor = mod.getConductor(core, languageHost)
        await conductor.configure({
            ...opts,
            ribosomeWorkerUrl: currentWorkerAssets()
                .url(RIBOSOME_WORKER_FILE, () => new URL(`./${RIBOSOME_WORKER_FILE}`, import.meta.url))
                .href,
        })
        return conductor
    })
    // A failed first import (network, missing asset) is not final: the next
    // call tries again instead of returning the same rejection forever.
    hwcConductor.catch(() => {
        hwcConductor = null
    })
    return hwcConductor
}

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

function makeHost(core: WebExecutorCore, languageHost: LanguageHost, address: string, settingsJson = '{}') {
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
            const response = await fetch(url, {
                method,
                headers: headersJson ? (JSON.parse(headersJson) as Record<string, string>) : {},
                // An empty body is no body: undici refuses GET/HEAD with one.
                body: body || undefined,
            })
            let text = await response.text()
            if (maxBytes !== undefined && text.length > maxBytes) {
                text = text.slice(0, maxBytes)
            }
            return { status: response.status, body: text }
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
        // Holochain (the HWC zero-arc bridge): opt-in via the boot config's
        // `holochain` object or `holochain.configure`; while it is off the
        // calls throw the not-available error synchronously, as the stub did,
        // and a language that never calls these never loads the bridge nor
        // spawns the ribosome worker.
        holochainRegisterDnas: (dnas: { nick: string; bundle: string }[]) =>
            hwc(core, languageHost).then((c) => c.registerDnas(address, dnas)),
        holochainCall: (nick: string, zome: string, fn: string, args: unknown) =>
            hwc(core, languageHost).then((c) => c.callZome(address, nick, zome, fn, args)),
        holochainCallAsync: (nick: string, zome: string, fn: string, args: unknown) =>
            hwc(core, languageHost).then((c) => c.callZome(address, nick, zome, fn, args)),
        holochainAppInfo: (nick: string) =>
            hwc(core, languageHost).then((c) => c.appInfo(address, nick)),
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
    hosts().set(key, makeHost(core, languageHost, spec.address))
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
// gets its own `data:` specifier below, so a retry after a failed init
// imports a fresh module — native's retry is a fresh isolate — rather
// than re-entering the failed attempt's cached one: a module once
// imported can never be un-imported.
const fetchedAttempts = new Map<string, number>()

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
 * `ad4m-host-shim.mjs?key=<address>` — the query keys the host lookup and
 * makes each address's shim its own cached module — or, in a blob Worker,
 * at a blob of the shim made for the address (`worker-assets.ts`). `settingsJson` is the
 * install meta's settings, `"{}"` when it names none.
 */
export async function loadFetchedLanguage(
    core: WebExecutorCore,
    languageHost: LanguageHost,
    address: string,
    source: string,
    settingsJson: string,
): Promise<void> {
    // Before the checks below, so nothing awaits between them and `hosts().set`.
    // Beside the script, `?key=` keys it; in a blob Worker (no base) it is a blob of its own
    // per address with the key in its source (worker-assets.ts).
    const shimUrl = await currentWorkerAssets().hostShimUrl(
        address,
        () => new URL('./ad4m-host-shim.mjs', import.meta.url),
    )
    if (hosts().has(address)) {
        throw new Error(`a language is already loaded under "${address}"`)
    }
    if (spentKeys.has(address)) {
        throw new Error(
            `a language under "${address}" was loaded once in this Worker; ` +
                `a reload would reuse its cached module — reload the Worker instead`,
        )
    }
    const attempt = (fetchedAttempts.get(address) ?? 0) + 1
    fetchedAttempts.set(address, attempt)
    // The attempt marker makes every install's specifier distinct: the
    // ESM cache keys on it, so the retry a failed install gets from the
    // Rust side runs a fresh module instead of the cached failed one.
    const rewritten =
        source.replace(HOST_SPECIFIER, JSON.stringify(shimUrl)) +
        `\n// ad4m install attempt ${attempt}`
    hosts().set(address, makeHost(core, languageHost, address, settingsJson))
    try {
        const module = (await importSource(rewritten)) as LanguageModule & HostedLanguage
        // Registering before `init` runs is what makes a diff emitted
        // during `init` routable. A loop step between the import and `init`
        // keeps an install's synchronous stretches off the worker's message
        // loop for longer than one task — queued RPC frames and the other
        // installs' steps run in between.
        languageHost.register(address, module)
        await new Promise((resolve) => setTimeout(resolve, 0))
        try {
            await module.init?.()
        } catch (error) {
            languageHost.unregister(address)
            throw error
        }
        // Only a load that completed spends the key: a failed attempt's
        // module never entered service, and the install path's retry
        // re-runs the pipeline under the next attempt's specifier.
        spentKeys.add(address)
    } catch (error) {
        hosts().delete(address)
        throw error
    }
}

/**
 * The worker ops the page calls: `localLanguage.load`, `localLanguage.unload`,
 * `linkLanguage.attach`, `linkLanguage.detach`. Every one answers a JSON-able
 * value or throws, as `call` ops on `WorkerHost` expect.
 */
export function localLanguageCalls(
    core: WebExecutorCore,
    languageHost: LanguageHost,
    holochain?: HolochainOptions | null,
) {
    hwcOptions = holochain ?? null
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
        // Enable (or re-point) the HWC bridge at runtime: the options apply
        // to the first holochain* host call, and a live conductor is
        // reconfigured in place.
        async 'holochain.configure'(opts: HolochainOptions) {
            const live = hwcConductor !== null
            hwcOptions = opts
            const conductor = await hwc(core, languageHost)
            if (live) await conductor.configure(opts)
            return null
        },
    }
}
