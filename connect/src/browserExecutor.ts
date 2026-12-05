// "Run ADAM in this browser": the web executor (web-executor/js) in a Worker of this tab.
//
// Connect loads it only when the user picks the option (or a reload finds that choice stored):
// the import below is dynamic, and the heavy part (the executor's Wasm, ~15 MB) is fetched at
// start. One tab per origin runs the Worker (`startTabExecutor`: a Web Lock elects a leader);
// the other tabs of the origin reach it over a BroadcastChannel.
//
// The files (`assetSource`): the `@coasys/ad4m-executor` package of this build's own commit —
// the pkg.pr.new snapshot a snapshot build is baked with (`AD4M_EXECUTOR_SNAPSHOT`, an esbuild
// define), else the npm tarball of its version. Either is fetched as one tar+gzip, and the
// Worker and the files it resolves beside its script are handed over as blob: URLs
// (`worker-assets.ts` answers them): a Worker script cannot come from another origin, so a
// blob: it is, and an app's CSP needs `script-src 'self' blob: 'wasm-unsafe-eval'` and
// `worker-src 'self' blob:`, plus `connect-src` to the package host. Nothing is served from
// the app's own origin.
//   worker.js              the Worker (browser-worker.ts and the wasm-bindgen glue, bundled)
//   web_executor_bg.wasm   the executor
//   brotli_wasm_bg.wasm    the Worker's brotli fallback (Chromium has no brotli stream)
//   ad4m-host-shim.mjs     what local language bundles import as `ad4m:host`
//   mainnet_seed.json      the bootstrap seed (`config.seed`); not a file the Worker resolves
//
// `assetBaseUrl` overrides the source with a directory of those files. Same-origin serves
// them straight (the Worker may be same-origin only). Cross-origin works the blob way:
// worker.js and the shim are fetched and run from blob: URLs; the Wasm files are fetched
// where they are, once a probe shows the origin answers this page — a cross-origin fetch
// without `Access-Control-Allow-Origin` fails. `pnpm run build:web-executor` in connect/
// writes the four files to `dist/ad4m-web-executor/` for an app that serves them itself.

//@ts-ignore
import { version } from '../../package.json';
import type { WebExecutorOptions } from './types';

// The ad4m commit the built dist was made of, written by the snapshot publish so this build's
// executor is the `@coasys/ad4m-executor` snapshot of the same commit. A release or dev build
// has none and reads the npm registry's tarball of the package's version instead.
declare const AD4M_EXECUTOR_SNAPSHOT: string | undefined;
const SNAPSHOT: string | undefined =
  typeof AD4M_EXECUTOR_SNAPSHOT === 'string' && AD4M_EXECUTOR_SNAPSHOT !== ''
    ? AD4M_EXECUTOR_SNAPSHOT
    : undefined;

// Node 16's @types — the tsconfig's `types: ["node"]` — know no Web streams; the browsers a
// package source runs in have them (every browser that runs a module Worker, since Safari 16.4).
declare class DecompressionStream {
  constructor(format: string);
  readable: ReadableStream<Uint8Array>;
  writable: WritableStream<Uint8Array>;
}

const EXECUTOR_PACKAGE = '@coasys/ad4m-executor';

/** Where the executor's files come from: a directory holding them, or the package's tar+gzip. */
export type ExecutorAssetSource =
  | { kind: 'dir'; url: URL }
  | { kind: 'package'; url: URL };

/**
 * Resolves the asset source: `options.assetBaseUrl` when the app serves the files itself
 * (relative URLs resolve against the page's base; a trailing slash is added), else the
 * `@coasys/ad4m-executor` package matching this build — its pkg.pr.new snapshot of the baked
 * commit, or the npm tarball of this version.
 */
export function assetSource(options: WebExecutorOptions = {}): ExecutorAssetSource {
  if (options.assetBaseUrl != null) {
    const href = String(options.assetBaseUrl);
    return { kind: 'dir', url: new URL(href.endsWith('/') ? href : `${href}/`, document.baseURI) };
  }
  if (SNAPSHOT !== undefined) {
    return { kind: 'package', url: new URL(`https://pkg.pr.new/coasys/ad4m/${EXECUTOR_PACKAGE}@${SNAPSHOT}`) };
  }
  return {
    kind: 'package',
    url: new URL(`https://registry.npmjs.org/${EXECUTOR_PACKAGE}/-/${EXECUTOR_PACKAGE.split('/')[1]}-${version}.tgz`),
  };
}

/**
 * The seed URL to fetch: `options.seedUrl` when set (relative to a dir source's base, else to
 * the page), the `mainnet_seed.json` of a dir source when omitted — or `null`: the opt-out,
 * and a package source, which carries the seed inside already.
 */
export function resolveSeedUrl(
  options: WebExecutorOptions = {},
  source: ExecutorAssetSource = assetSource(options),
): URL | null {
  if (options.seedUrl === null) return null;
  if (options.seedUrl != null) {
    const base = source.kind === 'dir' ? source.url : new URL(document.baseURI);
    return new URL(String(options.seedUrl), base);
  }
  return source.kind === 'dir' ? new URL('mainnet_seed.json', source.url) : null;
}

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
    /** The real URL of each file the Worker resolves beside its script; for a blob: `workerUrl`. */
    assets?: Record<string, string>;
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

// The package's files and what they are. The Worker resolves the last three beside its own
// script (`assets` when the script is a blob:); worker.js IS the script, and the seed is not
// a file the Worker resolves — Connect reads it for `config.seed`.
const [WORKER_SCRIPT, EXECUTOR_WASM, BROTLI_WASM, HOST_SHIM] =
  ['worker.js', 'web_executor_bg.wasm', 'brotli_wasm_bg.wasm', 'ad4m-host-shim.mjs'];
const RESOLVED_FILES = [EXECUTOR_WASM, BROTLI_WASM, HOST_SHIM];

/** A `blob:` URL the page hands the Worker, so the Worker's same URL is what it fetches. */
function blobUrl(contents: BlobPart, type = 'application/octet-stream'): URL {
  return new URL(URL.createObjectURL(new Blob([contents], { type })));
}

function sameOrigin(url: URL): boolean {
  return url.origin === new URL(document.baseURI).origin;
}

/**
 * `fetch` with the failure put into words: a rejected fetch on another origin is almost
 * always the host not sending `Access-Control-Allow-Origin` for this page — that is what the
 * message says, since the browser's own error does not.
 */
async function fetchOk(url: URL, what: string, init?: RequestInit): Promise<Response> {
  let response: Response;
  try {
    response = await fetch(url, init);
  } catch (error) {
    const cross = sameOrigin(url) ? '' : ' — it is on another origin, so the host must send Access-Control-Allow-Origin for this page';
    throw new Error(`the web executor's ${what} (${url}) could not be fetched${cross}: ${error instanceof Error ? error.message : String(error)}`);
  }
  if (!response.ok) {
    throw new Error(`the web executor's ${what} (${url}) answered ${response.status} ${response.statusText}`);
  }
  return response;
}

/** What the Worker and the seed are loaded as, for `startTabExecutor`. */
type PreparedExecutor = {
  workerUrl: URL;
  /** The real URL of each file the Worker resolves beside its script; unset when it is same-origin. */
  assets?: Record<string, string>;
  /** The seed when the source carried it (a package); else fetched separately. */
  seed?: object;
};

/**
 * The files of a cross-origin directory. worker.js is fetched and run from a blob: URL (the
 * Worker cannot come from another origin), and the Worker is told the real URL of each file
 * it resolves beside its script — `assets`. The Wasm files stay where they are: they are the
 * ~15 MB, so the Worker fetches them itself once a probe shows the origin answers this page.
 */
async function remoteDir(base: URL): Promise<PreparedExecutor> {
  const [workerJs, shim] = await Promise.all([
    fetchOk(new URL(WORKER_SCRIPT, base), 'Worker script').then((r) => r.text()),
    fetchOk(new URL(HOST_SHIM, base), 'language host shim').then((r) => r.text()),
  ]);
  const assets: Record<string, string> = { [HOST_SHIM]: blobUrl(shim, 'text/javascript').href };
  for (const name of [EXECUTOR_WASM, BROTLI_WASM]) {
    const url = new URL(name, base);
    const probe = await fetchOk(url, name, { headers: { Range: 'bytes=0-0' } });
    await probe.body?.cancel(); // a host that ignores Range would answer the whole Wasm
    assets[name] = url.href;
  }
  return { workerUrl: blobUrl(workerJs, 'text/javascript'), assets };
}

/** The `dist/` files of the package's tar+gzip (pkg.pr.new and the npm registry serve one). */
async function remotePackage(url: URL): Promise<PreparedExecutor> {
  const response = await fetchOk(url, 'package');
  const files = await untarGz(await response.arrayBuffer());
  const dist = new Map<string, Uint8Array>();
  for (const [path, bytes] of files) {
    const name = path.startsWith('package/') ? path.slice('package/'.length) : path;
    if (name.startsWith('dist/')) dist.set(name.slice('dist/'.length), bytes);
  }
  const workerJs = dist.get(WORKER_SCRIPT);
  if (workerJs === undefined) throw new Error(`the web executor package (${url}) holds no dist/${WORKER_SCRIPT}`);
  const assets: Record<string, string> = {};
  for (const name of RESOLVED_FILES) {
    const bytes = dist.get(name);
    if (bytes === undefined) throw new Error(`the web executor package (${url}) holds no dist/${name}`);
    assets[name] = blobUrl(bytes).href;
  }
  const seedBytes = dist.get('mainnet_seed.json');
  const seed = seedBytes === undefined ? undefined : JSON.parse(new TextDecoder().decode(seedBytes)) as object;
  return { workerUrl: blobUrl(workerJs, 'text/javascript'), assets, seed };
}

const UTF8 = new TextDecoder();

/**
 * The files of a gzipped tar (what `npm pack` and pkg.pr.new both serve), by path. Reads what
 * those write: ustar name/prefix, the pax `path` record, and a GNU longname entry. The 512-byte
 * header blocks end at the first all-zero block.
 */
async function untarGz(compressed: ArrayBuffer): Promise<Map<string, Uint8Array>> {
  const stream = new ReadableStream<Uint8Array>({
    start(controller) {
      controller.enqueue(new Uint8Array(compressed));
      controller.close();
    },
  }).pipeThrough(new DecompressionStream('gzip'));
  const chunks: Uint8Array[] = [];
  let length = 0;
  const reader = stream.getReader();
  for (;;) {
    const { done, value } = await reader.read();
    if (done) break;
    chunks.push(value);
    length += value.length;
  }
  const bytes = new Uint8Array(length);
  let at = 0;
  for (const chunk of chunks) { bytes.set(chunk, at); at += chunk.length; }
  const files = new Map<string, Uint8Array>();
  let paxName: string | null = null;
  let longName: string | null = null;
  for (let offset = 0; offset + 512 <= bytes.length;) {
    const header = bytes.subarray(offset, offset + 512);
    if (header.every((b) => b === 0)) break;
    const size = parseInt(UTF8.decode(header.subarray(124, 136)).trim() || '0', 8);
    const type = String.fromCharCode(header[156]);
    const name = UTF8.decode(header.subarray(0, 100)).replace(/\0[\s\S]*$/, '');
    const prefix = UTF8.decode(header.subarray(345, 500)).replace(/\0[\s\S]*$/, '');
    const data = bytes.subarray(offset + 512, offset + 512 + size);
    offset += 512 + Math.ceil(size / 512) * 512;
    if (type === 'x') { paxName = paxPath(data) ?? paxName; continue; }
    if (type === 'L') { longName = UTF8.decode(data).replace(/\0[\s\S]*$/, ''); continue; }
    if (type === 'g' || type === 'K' || type === '5') continue; // global header, long link name, dir
    const path = paxName ?? longName ?? (prefix ? `${prefix}/${name}` : name);
    paxName = null;
    longName = null;
    if (path !== '') files.set(path, data.slice());
  }
  return files;
}

/** The `path` of a pax extended header's `<length> key=value\n` records. */
function paxPath(data: Uint8Array): string | null {
  const text = UTF8.decode(data);
  for (const record of text.split('\n')) {
    const eq = record.indexOf(' ');
    const entry = record.slice(eq + 1);
    if (entry.startsWith('path=')) return entry.slice('path='.length);
  }
  return null;
}

/** Loads the web executor's page side and starts (or joins) this origin's executor. */
export async function startBrowserTab(options: WebExecutorOptions = {}): Promise<BrowserTab> {
  const mod: WebExecutorModule = options.load
    ? await options.load()
    : await import('@coasys/ad4m-executor/browser');
  const source = assetSource(options);
  let prepared: PreparedExecutor;
  if (source.kind === 'package') prepared = await remotePackage(source.url);
  else if (sameOrigin(source.url)) prepared = { workerUrl: new URL('worker.js', source.url) };
  else prepared = await remoteDir(source.url);

  // The bootstrap seed into `config.seed`, unless the caller set it or opted out: fetched from
  // `resolveSeedUrl` when the source does not carry it inside (a package does).
  let config: object = options.config ?? {};
  if (!('seed' in config) && options.seedUrl !== null) {
    const seedUrl = resolveSeedUrl(options, source);
    const seed = seedUrl !== null
      ? await fetchOk(seedUrl, 'seed').then((r) => r.json() as Promise<object>)
      : prepared.seed;
    if (seed !== undefined) config = { ...config, seed };
  }

  return mod.startTabExecutor({
    name: options.name,
    files: options.files,
    logLevel: options.logLevel,
    config,
    workerUrl: prepared.workerUrl,
    assets: prepared.assets,
  });
}

export async function readBrowserStorage(tab: BrowserTab, options: WebExecutorOptions = {}): Promise<BrowserStorage> {
  const status = await tab.call('storage.status') as { backend: BrowserStorage['backend'] };
  const persistent = await navigator.storage?.persisted?.().catch(() => false) ?? false;
  return { backend: status.backend, persistent, role: tab.role, filesSaved: options.files !== null };
}
