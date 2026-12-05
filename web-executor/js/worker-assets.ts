// The real URL of each file this Worker resolves beside its own script, for when the script
// is a blob: URL — `new URL(<file>, import.meta.url)` then yields a blob: name nothing
// serves. That is how Connect loads a cross-origin worker.js: a Worker script cannot come
// from another origin, so the page fetches the script itself, runs it from a blob:, and
// sends the file names in the Worker's `name` ("assets"). This module points what the
// bundles request under a blob: name at those URLs:
//
//   web_executor_bg.wasm   the wasm-bindgen glue's init() fetch
//   brotli_wasm_bg.wasm    brotli-wasm's lazy load (the brotli stream falls back to Wasm)
//   ad4m-host-shim.mjs     a fetched language's `ad4m:host` import (local-language.ts)
//
// The values may themselves be blob: URLs the page made or plain https: ones; either way
// the Worker fetches there. With no "assets" in the name — a same-origin worker.js —
// nothing is installed and the files resolve next to the script, as before.

const HOST_SHIM_FILE = 'ad4m-host-shim.mjs'

type ShimGlobal = { __ad4mHostShimUrl?: string }

/**
 * Redirects the Worker's fetches of a blob: URL to `assets[<file name>]` and tells the
 * language loader where the host shim really is (`hostShimUrl` below). A fetch for any other
 * URL — a language bundle's own blob: import, a remote fetch — is untouched, as is a blob:
 * name `assets` does not know.
 */
export function installWorkerAssets(
    scope: { fetch: typeof fetch },
    assets: Record<string, string>,
): void {
    const inner = scope.fetch
    const real = (url: string): string | undefined => {
        if (!url.startsWith('blob:')) return undefined
        const name = url.split(/[?#]/)[0].split('/').pop()
        return name === undefined ? undefined : assets[name]
    }
    scope.fetch = ((input: RequestInfo | URL, init?: RequestInit) => {
        const url = typeof input === 'string' ? input : input instanceof URL ? input.href : input.url
        const target = real(url)
        if (target === undefined) return inner(input, init)
        return inner(input instanceof Request ? new Request(target, input) : target, init)
    }) as typeof fetch
    if (assets[HOST_SHIM_FILE] !== undefined) {
        (globalThis as ShimGlobal).__ad4mHostShimUrl = assets[HOST_SHIM_FILE]
    }
}

/**
 * Where a fetched language's `ad4m:host` import points: the shim's real URL when
 * `installWorkerAssets` gave one (a blob: `import.meta.url` cannot resolve it), else `base` —
 * the shim next to the Worker's script, as before.
 */
export function hostShimUrl(base: URL): URL {
    const real = (globalThis as ShimGlobal).__ad4mHostShimUrl
    return real === undefined ? base : new URL(real)
}
