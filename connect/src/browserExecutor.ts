// "Run ADAM in this browser": the web executor (web-executor/js) in a Worker of this tab.
//
// Connect loads it only when the user picks the option (or a reload finds that choice stored):
// the import below is dynamic, and the heavy part (the executor's Wasm, ~15 MB) is fetched by
// the Worker, from `assetBaseUrl`. One tab per origin runs the Worker (`startTabExecutor`:
// a Web Lock elects a leader); the other tabs of the origin reach it over a BroadcastChannel.
//
// Assets: the app serves these four files next to each other, under `assetBaseUrl` (default
// `ad4m-web-executor/` relative to the page's base URL). It must be on the page's own origin:
// `worker.js` becomes a module Worker, and a Worker script is always same-origin (CORS and
// `worker-src` do not change that). `assetBase` refuses another origin.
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
  /**
   * Resolves once this tab leads and its Worker booted; rejects when that boot failed (missing
   * Wasm, CSP, a store that would not open). A healthy follower never settles it.
   */
  leading?: Promise<void>;
  /** Called after each role change (this tab took over, or closed). */
  onRoleChange?: ((role: 'follower' | 'leader' | 'closed') => void) | null;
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
  /**
   * The agent file and the other core files are kept in IndexedDB (`files` not null). They are
   * separate from the database: a `memory` database with saved files keeps the agent.
   */
  filesSaved: boolean;
};

/**
 * localStorage key for the user's choice of connection. Unlike the session keys it carries no
 * package version: the agent stays in this origin's IndexedDB across an upgrade, so the choice
 * must too. `readMode` moves a choice stored under an older `${version}/ad4m-mode` key.
 */
export const MODE_KEY = 'ad4m-mode';
export const BROWSER_MODE = 'browser';

const VERSIONED_MODE = /\/ad4m-mode$/;

function versionedModeKeys(): string[] {
  const keys: string[] = [];
  for (let i = 0; i < localStorage.length; i++) {
    const key = localStorage.key(i);
    if (key && VERSIONED_MODE.test(key)) keys.push(key);
  }
  return keys;
}

function withStorage<T>(fallback: T, fn: () => T): T {
  try { return fn(); } catch { return fallback; }
}

/** The stored choice of connection; an older versioned key is moved to `MODE_KEY`. */
export function readMode(): string | null {
  return withStorage(null, () => {
    const mode = localStorage.getItem(MODE_KEY);
    if (mode !== null) return mode;
    const old = versionedModeKeys();
    const found = old.map((key) => localStorage.getItem(key)).find((value) => value === BROWSER_MODE) ?? null;
    if (found) localStorage.setItem(MODE_KEY, found);
    old.forEach((key) => localStorage.removeItem(key));
    return found;
  });
}

export function writeMode(mode: string): void {
  withStorage(undefined, () => localStorage.setItem(MODE_KEY, mode));
}

/** Forget the choice, under the stable key and any older versioned one. */
export function clearMode(): void {
  withStorage(undefined, () => {
    localStorage.removeItem(MODE_KEY);
    versionedModeKeys().forEach((key) => localStorage.removeItem(key));
  });
}

/**
 * Whether this browser holds a stored "Run ADAM in this browser" choice — an agent in this
 * origin's IndexedDB that a reload reconnects to. This is the app's read of the stored
 * session; no key of it is part of the API.
 */
export function hasStoredBrowserSession(): boolean {
  return readMode() === BROWSER_MODE;
}

export const DEFAULT_ASSET_DIR = 'ad4m-web-executor/';

/**
 * The directory the Worker and its Wasm files are served from, as an absolute URL. Throws for
 * another origin than the page's: the browser would refuse the module Worker anyway, later
 * and with a less clear error.
 */
export function assetBase(options: WebExecutorOptions = {}): URL {
  const base = options.assetBaseUrl ?? DEFAULT_ASSET_DIR;
  const href = String(base).endsWith('/') ? String(base) : `${base}/`;
  const url = new URL(href, document.baseURI);
  const page = new URL(document.baseURI).origin;
  if (url.origin !== page) {
    throw new Error(`webExecutor.assetBaseUrl must be on the page's same origin (${page}), not ${url.origin}: `
      + 'the executor runs in a module Worker, and a Worker script cannot come from another origin');
  }
  return url;
}

/**
 * The seed URL to fetch: `options.seedUrl` when set (a string/URL), the default
 * `mainnet_seed.json` next to `worker.js` when omitted, or `null` to skip the fetch.
 */
export function resolveSeedUrl(options: WebExecutorOptions = {}): URL | null {
  if (options.seedUrl === null) return null;
  const base = assetBase(options);
  if (options.seedUrl != null) return new URL(String(options.seedUrl), base);
  return new URL('mainnet_seed.json', base);
}

/** Loads the web executor's page side and starts (or joins) this origin's executor. */
export async function startBrowserTab(options: WebExecutorOptions = {}): Promise<BrowserTab> {
  const workerUrl = new URL('worker.js', assetBase(options));
  const mod: WebExecutorModule = options.load
    ? await options.load()
    : await import('@coasys/ad4m-executor/browser');

  // Fetch the bootstrap seed and pass it to the core unless the caller opts out.
  let config: object = options.config ?? {};
  const seedUrl = resolveSeedUrl(options);
  if (seedUrl !== null && !('seed' in config)) {
    const response = await fetch(seedUrl);
    if (!response.ok) {
      throw new Error(`web executor seed fetch failed: ${response.status} ${response.statusText} (${seedUrl})`);
    }
    const seed = await response.json() as object;
    config = { ...config, seed };
  }

  return mod.startTabExecutor({
    name: options.name,
    files: options.files,
    logLevel: options.logLevel,
    config,
    workerUrl,
  });
}

export async function readBrowserStorage(tab: BrowserTab, options: WebExecutorOptions = {}): Promise<BrowserStorage> {
  const status = await tab.call('storage.status') as { backend: BrowserStorage['backend'] };
  const persistent = await navigator.storage?.persisted?.().catch(() => false) ?? false;
  return { backend: status.backend, persistent, role: tab.role, filesSaved: options.files !== null };
}
