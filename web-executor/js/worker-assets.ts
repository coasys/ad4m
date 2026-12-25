// The real URL of each file this Worker would resolve beside its own script, for when the
// script is a blob: URL. That is how Connect runs a package or cross-origin worker.js: a Worker
// script cannot come from another origin, so the page fetches (and digest-checks) the files,
// runs worker.js from a blob:, and sends the other files' URLs in the Worker's `name`
// ("assets").
//
// A blob: URL cannot be a base: `new URL('web_executor_bg.wasm', 'blob:https://…/<uuid>')`
// throws. So in a blob Worker nothing may resolve against `import.meta.url`. Each file URL is
// passed explicitly instead:
//
//   web_executor_bg.wasm   to the wasm-bindgen glue's `init({ module_or_path })`
//   brotli_wasm_bg.wasm    to brotli-wasm's `init(url)` (the brotli stream falls back to Wasm)
//   ad4m-host-shim.mjs     a fetched language's `ad4m:host` import (local-language.ts)
//
// A blob: URL takes no query, so the shim cannot be keyed by `?key=` there: each language key
// gets its own text/javascript blob of the shim with `__AD4M_HOST_KEY__` defined in its source.
// With no "assets" — a same-origin worker.js — the files resolve beside the script, as before.

export const EXECUTOR_WASM_FILE = 'web_executor_bg.wasm'
export const BROTLI_WASM_FILE = 'brotli_wasm_bg.wasm'
export const HOST_SHIM_FILE = 'ad4m-host-shim.mjs'

export interface WorkerAssets {
    /**
     * The URL of `name`: the asset the page passed, else `beside()` — the file next to the
     * script. `beside` is called only without assets: in a blob Worker it would throw.
     */
    url(name: string, beside: () => URL): URL
    /** The `ad4m:host` module URL for the language under `key`. */
    hostShimUrl(key: string, beside: () => URL): Promise<string>
}

export function workerAssets(
    assets: Record<string, string> | undefined,
    fetchImpl: typeof fetch = (...args) => fetch(...args),
): WorkerAssets {
    let shimSource: Promise<string> | undefined
    const url = (name: string, beside: () => URL): URL => {
        if (assets === undefined) return beside()
        const real = assets[name]
        if (real === undefined) {
            throw new Error(`the Worker runs from a blob: URL and was given no URL for ${name}`)
        }
        return new URL(real)
    }
    return {
        url,
        async hostShimUrl(key, beside) {
            if (assets === undefined) {
                const shim = beside()
                shim.searchParams.set('key', key)
                return shim.href
            }
            shimSource ??= fetchImpl(url(HOST_SHIM_FILE, beside)).then(async (response) => {
                if (!response.ok) throw new Error(`the host shim answered ${response.status}`)
                return response.text()
            })
            shimSource.catch(() => { shimSource = undefined })
            const source = `const __AD4M_HOST_KEY__ = ${JSON.stringify(key)};\n${await shimSource}`
            return URL.createObjectURL(new Blob([source], { type: 'text/javascript' }))
        },
    }
}

let current: WorkerAssets = workerAssets(undefined)

/** Sets the Worker's assets (browser-worker.ts, from its `name`, before anything loads). */
export function setWorkerAssets(assets: Record<string, string> | undefined): WorkerAssets {
    current = workerAssets(assets)
    return current
}

/** The Worker's assets; without `setWorkerAssets`, files resolve beside the script. */
export function currentWorkerAssets(): WorkerAssets {
    return current
}
