// "Run ADAM in this browser": the web executor (web-executor/js) in a Worker of this tab.
//
// Connect loads it only when the user picks the option (or a reload finds that choice stored):
// the import below is dynamic, and the heavy part (the executor's Wasm, ~15 MB) is fetched by
// the Worker, from `assetBaseUrl`. One tab per origin runs the Worker (`startTabExecutor`:
// a Web Lock elects a leader); the other tabs of the origin reach it over a BroadcastChannel.
//
// Assets: the app serves these four files next to each other, under `assetBaseUrl` (default
// `ad4m-web-executor/` relative to the page's base URL):
//   worker.js              the Worker (browser-worker.ts and the wasm-bindgen glue, bundled)
//   web_executor_bg.wasm   the executor
//   brotli_wasm_bg.wasm    the Worker's brotli fallback (Chromium has no brotli stream)
//   ad4m-host-shim.mjs     what local language bundles import as `ad4m:host`
// `pnpm run build:web-executor` in connect/ writes them to `dist/ad4m-web-executor/`; copy
// that directory into the app's public dir (see README, "Run ADAM in this browser").

import type { WebExecutorOptions } from './types';

/** The part of `web-executor/js/multitab.ts`'s `Tab` Connect uses. */
export interface BrowserTab {
  WorkerSocket: new (url: string, protocols?: string | string[]) => WebSocket;
  readonly role: 'follower' | 'leader' | 'closed';
  call(name: string, args?: unknown): Promise<unknown>;
  close(): void;
}

/** What `@coasys/ad4m-executor/browser` exports, as far as Connect needs it. */
export interface WebExecutorModule {
  startTabExecutor(options: {
    name?: string;
    files?: string | null;
    logLevel?: string;
    config?: object;
    workerUrl?: string | URL;
  }): BrowserTab;
}

/** Storage of the in-tab executor, for the settings view. */
export type BrowserStorage = {
  /** `opfs`, `file-store` (IndexedDB snapshot) or `memory` (lost on reload). */
  backend: 'opfs' | 'file-store' | 'memory';
  /** `navigator.storage.persisted()`: the browser keeps the data under storage pressure. */
  persistent: boolean;
  /** This tab runs the Worker (`leader`) or reaches another tab's (`follower`). */
  role: string;
};

/** localStorage key (through `setLocal`) for the user's choice of connection. */
export const MODE_KEY = 'ad4m-mode';
export const BROWSER_MODE = 'browser';

export const DEFAULT_ASSET_DIR = 'ad4m-web-executor/';

/** The directory the Worker and its Wasm files are served from, as an absolute URL. */
export function assetBase(options: WebExecutorOptions = {}): URL {
  const base = options.assetBaseUrl ?? DEFAULT_ASSET_DIR;
  const href = String(base).endsWith('/') ? String(base) : `${base}/`;
  return new URL(href, document.baseURI);
}

/** Loads the web executor's page side and starts (or joins) this origin's executor. */
export async function startBrowserTab(options: WebExecutorOptions = {}): Promise<BrowserTab> {
  const mod: WebExecutorModule = options.load
    ? await options.load()
    : await import('@coasys/ad4m-executor/browser');
  return mod.startTabExecutor({
    name: options.name,
    files: options.files,
    logLevel: options.logLevel,
    config: options.config,
    workerUrl: new URL('worker.js', assetBase(options)),
  });
}

export async function readBrowserStorage(tab: BrowserTab): Promise<BrowserStorage> {
  const status = await tab.call('storage.status') as { backend: BrowserStorage['backend'] };
  const persistent = await navigator.storage?.persisted?.().catch(() => false) ?? false;
  return { backend: status.backend, persistent, role: tab.role };
}
