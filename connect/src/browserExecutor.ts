// "Run ADAM in this browser": the web executor (web-executor/js) in a Worker of this tab.
//
// Connect loads it only when the user picks the option (or a reload finds that choice stored):
// the import below is dynamic, and the heavy part (the executor's Wasm, ~15 MB) is fetched at
// start. One tab per origin runs the Worker (`startTabExecutor`: a Web Lock elects a leader);
// the other tabs of the origin reach it over a BroadcastChannel.
//
// The files (`assetSource`): the `@coasys/ad4m-executor` package of this build's own commit —
// the pkg.pr.new snapshot a snapshot build is baked with (`AD4M_EXECUTOR_SNAPSHOT`, an esbuild
// define), else the npm tarball of its version. Either is fetched as one tar+gzip, each file
// is checked against the sha512 digests baked into this build (`AD4M_EXECUTOR_DIGESTS`; the
// publish job builds the executor first), and only then are the Worker and its files handed
// over as blob: URLs. A Worker script cannot come from another origin, so a blob: it is. A
// blob: URL is no base, so the Worker gets each file's URL explicitly (`assets`;
// web-executor/js/worker-assets.ts). CSP: see the README (`blob:` in script-src is then allowed
// document-wide; same-origin self-hosting needs no `blob:`).
//
// The verified files are kept in Cache Storage keyed by their sha512 digest
// (`readAssetCache`/`writeAssetCache`): a reload asking for the same build reads them there —
// no fetch, no untar, no re-verify. Every step of the load is timed and logged
// (`[ad4m boot] phase <name> took N ms`), and reported to the caller as boot progress
// (`download` → `verify` → `worker`, then the Worker's own phases from `wasm` on).
//   worker.js              the Worker (browser-worker.ts and the wasm-bindgen glue, bundled)
//   web_executor_bg.wasm   the executor
//   brotli_wasm_bg.wasm    the Worker's brotli fallback (Chromium has no brotli stream)
//   ad4m-host-shim.mjs     what local language bundles import as `ad4m:host`
//   mainnet_seed.json      the bootstrap seed (`config.seed`); not a file the Worker resolves
//
// `assetBaseUrl` overrides the source with a directory of those files. Same-origin serves
// them straight (the Worker may be same-origin only) and unchecked: the app's own deploy.
// Cross-origin works the blob way: the page fetches every file, checks it against
// `options.integrity` or the baked digests, and runs it from a blob: URL. `pnpm run
// build:web-executor` in connect/ writes the files and their digests.json to
// `dist/ad4m-web-executor/` for an app that serves them itself.

import { validateIceEntry, validateIceServers } from './iceServers';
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

/**
 * One boot-progress update of the in-tab executor (web-executor's `BootProgress`; the
 * `boot-progress` RPC event carries the same payload). The page reports its own phases
 * first — `cache` (the verified asset cache check), `download` (the package/files
 * fetch — `index`/`total` bytes once the body's Content-Length is in — or `status`
 * `'cached'` when the cache answered), `verify` (the digest check), `worker` (the
 * Worker start) — then the Worker's `phase` walks wasm → files → storage → boot →
 * ready, then `perspective <name>` once per stored perspective while its links
 * restore (`index`/`total` the boot's "n of m"; no counts inside one perspective), then `languages` — one update per
 * language install, `index`/`total` the seed's "n of m" plan — until `done`; a
 * neighbourhood's link language posts `sync <name>` on its first sync ('synced' when
 * it lands). `pending` the addresses still installing; `error` a failed step's reason.
 * `phase` `'passphrase'` is Connect's own: `done` arrived while the agent still waits
 * for its passphrase.
 */
export interface BrowserProgress {
  phase: string;
  language?: string;
  status?: string;
  index?: number;
  total?: number;
  pending?: string[];
  error?: string;
  /** A phase's free-form line (a restore's split); the worker logs it as `[ad4m boot] …`. */
  detail?: string;
}

/** What a follower tab knows of the tab that leads it (web-executor's `LeaderInfo`). */
export interface BrowserLeaderInfo {
  /** The leader tab's id; null while none has answered yet. */
  id: string | null;
  /** The leader's executor build (`executor.status`); null until it announces one. */
  version: string | null;
  commit: string | null;
  /** The leader answered no ping for the follower's silence window — its page is likely frozen. */
  unresponsive: boolean;
}

/** The part of `web-executor/js/multitab.ts`'s `Tab` Connect uses. */
export interface BrowserTab {
  WorkerSocket: new (url: string, protocols?: string | string[]) => WebSocket;
  readonly role: 'follower' | 'leader' | 'closed';
  /** The leader's latest boot-progress update, or null before the first. */
  readonly progress?: BrowserProgress | null;
  /** Runs on every boot-progress update of the current leader. */
  onProgress?: ((progress: BrowserProgress) => void) | null;
  /**
   * Resolves once this tab leads and its Worker booted; rejects when that boot failed (missing
   * Wasm, CSP, a store that would not open). A healthy follower never settles it.
   */
  leading?: Promise<void>;
  /** Called after each role change (this tab took over, or closed). */
  onRoleChange?: ((role: 'follower' | 'leader' | 'closed') => void) | null;
  /** The leader this tab follows, or null once this tab leads. */
  readonly leader?: BrowserLeaderInfo | null;
  /** Runs when `leader` changes: a new leader, its build arriving, `unresponsive` flipping. */
  onLeaderChange?: ((leader: BrowserLeaderInfo | null) => void) | null;
  /** Take the leader lock over now: the holder is asked to step down, the lock is stolen. */
  takeover?(): void;
  call(name: string, args?: unknown): Promise<unknown>;
  close(): void;
}

/** The Worker's read of the stored agent file (`agent.peek`): answers while boot still runs. */
export interface AgentPeek {
  initialized: boolean;
  did: string | null;
}

/** One language's line of the `executor.status` worker op. */
export interface BrowserLanguageStatus {
  address: string;
  name: string | null;
  /** `pending` | `loading` | `ready` | `failed`. */
  state: string;
  error: string | null;
}

/** The executor's side of the "ADAM status" panel (`executor.status` worker op). */
export interface BrowserExecutorStatus {
  version: string;
  commit: string;
  languages: BrowserLanguageStatus[];
}

/** What the `agent.peek` worker op gives back, as `agent.status` says it (locked on a fresh boot). */
export function peekToStatus(peek: AgentPeek): { isInitialized: boolean; isUnlocked: boolean; did?: string } {
  return { isInitialized: !!peek?.initialized, isUnlocked: false, did: peek?.did ?? undefined };
}

/** One perspective's line of `Ad4mConnect.browserStatus()`. */
export interface BrowserPerspectiveStatus {
  uuid: string;
  name: string | null;
  /** The wire's `PerspectiveState` ('SYNCED', 'PRIVATE', …). */
  state: string;
  /** Its neighbourhood's shared URL; null for a private perspective. */
  sharedUrl: string | null;
  /** Links in it now; null when the snapshot read failed. */
  linkCount: number | null;
}

/** Everything the "ADAM status" panel shows; a part that did not answer is `null`. */
export interface BrowserStatus {
  mode: 'browser';
  /** This tab runs the Worker; a follower relays to the tab that does. */
  leader: boolean;
  /** The leader this tab follows, or null once this tab leads. */
  leaderInfo: BrowserLeaderInfo | null;
  /** The leader's announced build differs from this tab's (`unresponsive` likely means stale). */
  buildMismatch: boolean;
  /** The latest boot phase ('done' once it finished), null before the first update. */
  phase: string | null;
  agent: { initialized: boolean; unlocked: boolean; did: string | null } | null;
  executor: BrowserExecutorStatus | null;
  perspectives: BrowserPerspectiveStatus[] | null;
  storage: BrowserStorage | null;
  /** Bytes of this origin's storage in use (the browser's estimate), when it says. */
  storageUsage: number | null;
}

/**
 * Does the leader's announced build differ from this tab's? A snapshot build compares commits
 * (`AD4M_EXECUTOR_SNAPSHOT`), a release build the package version. An unanswered announce is no
 * mismatch — a leader that says nothing predates the field.
 */
export function leaderBuildMismatch(info: BrowserLeaderInfo | null | undefined): boolean {
  if (!info) return false;
  return SNAPSHOT !== undefined
    ? (info.commit != null && info.commit !== SNAPSHOT)
    : (info.version != null && info.version !== version);
}

/** The executor's version, commit and languages; `null` when the Worker does not answer. */
export async function readExecutorStatus(tab: BrowserTab): Promise<BrowserExecutorStatus | null> {
  try {
    return await tab.call('executor.status') as BrowserExecutorStatus;
  } catch {
    return null;
  }
}

/** The Worker's own console lines, newest last (`log.tail`); empty when it does not answer. */
export async function readLogTail(tab: BrowserTab, limit = 200): Promise<string[]> {
  try {
    const tail = await tab.call('log.tail') as { lines?: string[] } | undefined;
    return (tail?.lines ?? []).slice(-limit);
  } catch {
    return [];
  }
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
 * localStorage key of the "Calls" setting: the ICE servers `sfu.getConfig`
 * hands out (the boot config's `iceServers`: `stun:`/`turn:`/`turns:` urls
 * with a `username`/`credential`, or a relay's shared `secret`), as a JSON
 * array. Read at every executor start in place of the app's
 * `config.iceServers` — the setting overrides the app's (e.g. a
 * `VITE_ICE_SERVERS` build default).
 */
export const ICE_SERVERS_KEY = 'ad4m-ice-servers';

/** The stored "Calls" ICE servers, or null when none is set (or the value does not parse). */
export function readIceServers(): unknown[] | null {
  return withStorage(null, () => {
    const raw = localStorage.getItem(ICE_SERVERS_KEY);
    if (raw === null) return null;
    try {
      const parsed: unknown = JSON.parse(raw);
      if (!Array.isArray(parsed)) return null;
      // Drop entries the executor could not deserialize (also ones saved by older builds):
      // a bad stored value must never block boot.
      const valid: unknown[] = [];
      parsed.forEach((entry, i) => {
        const r = validateIceEntry(entry);
        if (r.error === null) valid.push(r.entry);
        else console.warn(`[Ad4m Connect] Ignoring invalid stored ICE server ${i}: ${r.error}`);
      });
      return valid.length > 0 ? valid : (parsed.length === 0 ? parsed : null);
    } catch {
      return null;
    }
  });
}

/** Store `servers` as the "Calls" setting; it applies at the next executor start. */
export function writeIceServers(servers: unknown[]): void {
  const v = validateIceServers(servers);
  if (v.error !== null) throw new Error(v.error);
  servers = v.servers;
  // Not through `withStorage`: a failed write must reach the caller, or the page reports a
  // save that never happened.
  localStorage.setItem(ICE_SERVERS_KEY, JSON.stringify(servers));
}

/** Forget the "Calls" setting: the app's `config.iceServers` (or none) applies again. */
export function clearIceServers(): void {
  withStorage(undefined, () => localStorage.removeItem(ICE_SERVERS_KEY));
}

/**
 * Whether this browser holds a stored "Run ADAM in this browser" choice — an agent in this
 * origin's IndexedDB that a reload reconnects to. This is the app's read of the stored
 * session; no key of it is part of the API.
 */
export function hasStoredBrowserSession(): boolean {
  return readMode() === BROWSER_MODE;
}

// The package's files and what they are. The Worker resolves RESOLVED_FILES beside its own
// script (`assets` when the script is a blob:); worker.js IS the script, and the seed is not
// a file the Worker resolves — Connect reads it for `config.seed`. The HWC bridge's two
// entries stay dormant until a boot config `holochain` object enables them.
const [WORKER_SCRIPT, EXECUTOR_WASM, BROTLI_WASM, HOST_SHIM, SEED_FILE, HWC_CONDUCTOR, RIBOSOME_WORKER] =
  ['worker.js', 'web_executor_bg.wasm', 'brotli_wasm_bg.wasm', 'ad4m-host-shim.mjs', 'mainnet_seed.json', 'hwc-conductor.js', 'ribosome-worker.js'];
const RESOLVED_FILES = [EXECUTOR_WASM, BROTLI_WASM, HOST_SHIM, HWC_CONDUCTOR, RIBOSOME_WORKER];
/** The files the digest manifest covers: everything Connect loads from a package or a cross-origin dir. */
export const EXECUTOR_FILES = [WORKER_SCRIPT, ...RESOLVED_FILES, SEED_FILE];
const MIME: Record<string, string> = {
  [WORKER_SCRIPT]: 'text/javascript',
  [EXECUTOR_WASM]: 'application/wasm',
  [BROTLI_WASM]: 'application/wasm',
  [HOST_SHIM]: 'text/javascript',
  [HWC_CONDUCTOR]: 'text/javascript',
  [RIBOSOME_WORKER]: 'text/javascript',
};

// The `sha512-<base64>` digest of each of `EXECUTOR_FILES`, baked into this build by the same
// job that built the executor package (`webExecutorPlugin.js` reads
// web-executor/npm/dist/digests.json). This is what binds the files fetched at runtime to this
// Connect build: the package host serves them, but only bytes this build was made with run.
declare const AD4M_EXECUTOR_DIGESTS: Record<string, string> | undefined;

/** The baked digests, or undefined in a build made without the executor package (dev). */
function bakedDigests(): Record<string, string> | undefined {
  return typeof AD4M_EXECUTOR_DIGESTS === 'object' && AD4M_EXECUTOR_DIGESTS !== null
    ? AD4M_EXECUTOR_DIGESTS
    : undefined;
}

/**
 * The digests to check a remote source against: the app's `integrity` when it gave one (a
 * cross-origin directory it serves itself), else this build's. None is an error: code with
 * agent authority is not run unchecked from another host.
 */
function digestsFor(options: WebExecutorOptions, where: URL): Record<string, string> {
  const digests = options.integrity ?? bakedDigests();
  if (digests === undefined) {
    throw new Error(
      `the web executor at ${where} is on another host and this Connect build carries no digests to check it against: ` +
      'build it with web-executor/npm built first (AD4M_EXECUTOR_DIGESTS), pass webExecutor.integrity, or serve the files from this origin (assetBaseUrl)');
  }
  // The seed is optional (may be absent in a package when the caller opts out); only the
  // Worker and its resolved files are required upfront. `verifiedExecutor` checks the seed
  // digest when it actually verifies the seed bytes.
  for (const name of EXECUTOR_FILES.filter((n) => n !== SEED_FILE)) {
    if (typeof digests[name] !== 'string') throw new Error(`the web executor digest manifest has no digest for ${name}`);
  }
  return digests;
}

function base64(bytes: Uint8Array): string {
  let binary = '';
  for (let i = 0; i < bytes.length; i += 0x8000) binary += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
  return btoa(binary);
}

/** `bytes`' sha512 in the SRI form (`sha512-<base64>`). */
async function sha512Sri(bytes: Uint8Array): Promise<string> {
  return `sha512-${base64(new Uint8Array(await crypto.subtle.digest('SHA-512', bytes)))}`;
}

/** Throws unless `bytes` hash to `expected` (`sha512-<base64>`, the SRI form). */
async function verifyDigest(name: string, bytes: Uint8Array, expected: string, from: URL): Promise<void> {
  const actual = await sha512Sri(bytes);
  if (actual !== expected) {
    throw new Error(`the web executor's ${name} from ${from} does not match this build's digest (expected ${expected}, got ${actual}); refusing to start it`);
  }
}

/**
 * Checks every file against `digests`, and only then makes the blob: URLs: nothing is handed to
 * the Worker, and the seed is not parsed, before all of them matched.
 */
async function verifiedExecutor(
  files: Map<string, Uint8Array>,
  digests: Record<string, string>,
  from: URL,
  withSeed: boolean,
): Promise<PreparedExecutor> {
  const names = withSeed ? EXECUTOR_FILES : EXECUTOR_FILES.filter((name) => name !== SEED_FILE);
  for (const name of names) {
    const bytes = files.get(name);
    if (bytes === undefined) throw new Error(`the web executor at ${from} holds no ${name}`);
    await verifyDigest(name, bytes, digests[name], from);
  }
  return prepareExecutor(files, withSeed);
}

/** The blob: URLs and the parsed seed of a files map that is trusted (verified or digest-keyed). */
function prepareExecutor(files: Map<string, Uint8Array>, withSeed: boolean): PreparedExecutor {
  const assets: Record<string, string> = {};
  for (const name of RESOLVED_FILES) assets[name] = blobUrl(files.get(name)!, MIME[name]).href;
  const seedBytes = withSeed ? files.get(SEED_FILE) : undefined;
  const seed = seedBytes === undefined ? undefined : JSON.parse(UTF8.decode(seedBytes)) as object;
  return { workerUrl: blobUrl(files.get(WORKER_SCRIPT)!, MIME[WORKER_SCRIPT]), assets, seed };
}

/** Logs one measured boot step — the same line shape the Worker logs for its own phases. */
function logPhase(phase: string, startedAt: number, note = ''): void {
  console.log(`[ad4m boot] phase ${phase} took ${Math.round(performance.now() - startedAt)} ms${note}`);
}

// ── The verified-asset cache ─────────────────────────────────────────────
// The executor's files in Cache Storage, one entry per file, keyed by the
// sha512 digest it was verified against: a reload that asks for the same build
// reads them here and skips the fetch and the untar. Only bytes that matched
// their digest are ever put under that key, but a hit is still hashed again
// (one sha512 per file): a corrupt or truncated entry is dropped and the boot
// takes the network path, so the cache heals itself instead of failing every
// reload. No Cache API (insecure context), a miss, a mismatch or a read error
// falls back to the network path; a failed `put` only loses the cache. `cache.keys()` is pruned to the wanted digest set so old
// builds do not pile up (~20 MB each).

const ASSET_CACHE = 'ad4m-executor-assets';

/** The cache key of one file under its sha512 digest; the name only keeps the key readable. */
function assetCacheKey(name: string, digest: string): Request {
  return new Request(`https://ad4m-executor.invalid/${name}?digest=${encodeURIComponent(digest)}`);
}

async function openAssetCache(): Promise<Cache | null> {
  try {
    return typeof caches === 'undefined' ? null : await caches.open(ASSET_CACHE);
  } catch {
    return null;
  }
}

/**
 * The `names` found in the cache under their digests, each re-hashed against its digest — all
 * of them, or null on any miss. An entry whose bytes do not match is deleted and counts as a
 * miss.
 */
async function readAssetCache(names: string[], digests: Record<string, string>): Promise<Map<string, Uint8Array> | null> {
  const cache = await openAssetCache();
  if (!cache) return null;
  try {
    const files = new Map<string, Uint8Array>();
    for (const name of names) {
      const digest = digests[name];
      if (typeof digest !== 'string') return null;
      const key = assetCacheKey(name, digest);
      const hit = await cache.match(key);
      if (!hit) return null;
      const bytes = new Uint8Array(await hit.arrayBuffer());
      if (await sha512Sri(bytes) !== digest) {
        console.warn(`[ad4m boot] cached ${name} does not match its digest: dropped, fetching again`);
        await cache.delete(key).catch(() => false);
        return null;
      }
      files.set(name, bytes);
    }
    return files;
  } catch {
    return null;
  }
}

/** Stores the verified `names` under their digests, and drops entries no wanted digest names. */
async function writeAssetCache(
  files: Map<string, Uint8Array>,
  names: string[],
  digests: Record<string, string>,
): Promise<void> {
  const cache = await openAssetCache();
  if (!cache) return;
  try {
    const wanted = new Set<string>();
    for (const name of names) {
      const bytes = files.get(name);
      const digest = digests[name];
      if (bytes === undefined || typeof digest !== 'string') continue;
      const key = assetCacheKey(name, digest);
      wanted.add(key.url);
      await cache.put(
        key,
        new Response(bytes.slice().buffer, {
          headers: { 'content-type': MIME[name] ?? 'application/octet-stream' },
        }),
      );
    }
    for (const key of await cache.keys()) {
      if (!wanted.has(key.url)) await cache.delete(key);
    }
  } catch { /* the cache is opportunistic: a failed write loses the cache, not the boot */ }
}

/** A `blob:` URL the page hands the Worker. A blob: URL takes no query or relative path. */
function blobUrl(contents: Uint8Array, type: string): URL {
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
  /** The URL of each file the Worker resolves beside its script; unset when it is same-origin. */
  assets?: Record<string, string>;
  /** The seed when the source carried it (a package, a cross-origin dir's default seed). */
  seed?: object;
};

/** What a remote source resolves to: the prepared Worker files, and what to cache. */
type RemoteAssets = {
  prepared: PreparedExecutor;
  /** Files the source delivered and verified, to write into the asset cache once the Worker is started. */
  toCache: { files: Map<string, Uint8Array>; names: string[]; digests: Record<string, string> } | null;
};

/**
 * The files of a cross-origin directory. All of them are fetched by the page, checked against
 * the digests, and handed over as blob: URLs (a Worker script cannot come from another origin,
 * and a file the Worker fetched itself would be unchecked). The default seed is fetched and
 * checked the same way; an explicit `seedUrl` is the app's own choice and is fetched as before.
 * The digest-keyed cache is read first: a hit (each file re-hashed) skips the fetch.
 */
async function remoteDir(base: URL, options: WebExecutorOptions, progress: (update: BrowserProgress) => void): Promise<RemoteAssets> {
  const digests = digestsFor(options, base);
  const withSeed = options.seedUrl === undefined && !(options.config && 'seed' in options.config);
  const names = withSeed ? EXECUTOR_FILES : EXECUTOR_FILES.filter((name) => name !== SEED_FILE);
  const cacheAt = performance.now();
  progress({ phase: 'cache' });
  const cached = await readAssetCache(names, digests);
  logPhase('cache', cacheAt, cached ? ` (hit: ${cached.size} files)` : ' (miss)');
  if (cached) {
    progress({ phase: 'download', status: 'cached' });
    return { prepared: prepareExecutor(cached, withSeed), toCache: null };
  }
  progress({ phase: 'download' });
  const downloadAt = performance.now();
  const files = new Map<string, Uint8Array>();
  // Fetch each file with a per-file ceiling: do not buffer an oversize response. The byte
  // count is determinate once every file's Content-Length is in.
  const lengths = new Map<string, number>();
  let received = 0;
  await Promise.all(names.map(async (name) => {
    const response = await fetchOk(new URL(name, base), name);
    let fileDone = 0;
    const buf = await streamBounded(response, MAX_DIR_FILE_BYTES, name, new URL(name, base), (done, total) => {
      received += done - fileDone;
      fileDone = done;
      if (total != null) lengths.set(name, total);
      progress({
        phase: 'download',
        index: received,
        ...(lengths.size === names.length ? { total: [...lengths.values()].reduce((a, b) => a + b, 0) } : {}),
      });
    });
    files.set(name, new Uint8Array(buf));
  }));
  logPhase('download', downloadAt);
  progress({ phase: 'verify' });
  const verifyAt = performance.now();
  const prepared = await verifiedExecutor(files, digests, base, withSeed);
  logPhase('verify', verifyAt);
  return { prepared, toCache: { files, names, digests } };
}

/** The `dist/` files of the package's tar+gzip (pkg.pr.new and the npm registry serve one). */
async function remotePackage(url: URL, options: WebExecutorOptions, progress: (update: BrowserProgress) => void): Promise<RemoteAssets> {
  const digests = digestsFor(options, url);
  // Require the seed unless the caller explicitly opts out (seedUrl: null) or supplied one
  // in config.seed. A package without a seed that the caller did not opt out of would boot
  // with no language-language and no system languages — neighbourhood.joinFromUrl would fail.
  const seedOptedOut = options.seedUrl === null || (options.config != null && 'seed' in options.config);
  const missingSeedError = () => new Error(
    `the web executor package (${url}) carries no mainnet_seed.json; ` +
    'pass webExecutor.seedUrl: null to boot without a seed (neighbourhood.joinFromUrl will fail)');
  // The digest-keyed cache is read first; the seed counts only while the boot wants it.
  const names = EXECUTOR_FILES.filter((name) => name !== SEED_FILE || !seedOptedOut);
  const cacheAt = performance.now();
  progress({ phase: 'cache' });
  const cached = await readAssetCache(names, digests);
  logPhase('cache', cacheAt, cached ? ` (hit: ${cached.size} files)` : ' (miss)');
  if (cached) {
    if (!cached.has(SEED_FILE) && !seedOptedOut) throw missingSeedError();
    progress({ phase: 'download', status: 'cached' });
    return { prepared: prepareExecutor(cached, cached.has(SEED_FILE) && !seedOptedOut), toCache: null };
  }
  progress({ phase: 'download' });
  const downloadAt = performance.now();
  const response = await fetchOk(url, 'package');
  // Stream the body: cancel before the ceiling, do not buffer the whole oversize response.
  const compressed = await streamBounded(response, MAX_PACKAGE_COMPRESSED_BYTES, 'package', url, (done, total) =>
    progress({ phase: 'download', index: done, ...(total != null ? { total } : {}) }));
  logPhase('download', downloadAt);
  const untarAt = performance.now();
  const keep = EXECUTOR_FILES.map((name) => `package/dist/${name}`);
  const files = await untarGz(compressed, { keep });
  const dist = new Map<string, Uint8Array>();
  for (const [path, bytes] of files) dist.set(path.slice('package/dist/'.length), bytes);
  for (const name of [WORKER_SCRIPT, ...RESOLVED_FILES]) {
    if (!dist.has(name)) throw new Error(`the web executor package (${url}) holds no dist/${name}`);
  }
  logPhase('untar', untarAt);
  if (!dist.has(SEED_FILE) && !seedOptedOut) throw missingSeedError();
  progress({ phase: 'verify' });
  const verifyAt = performance.now();
  const prepared = await verifiedExecutor(dist, digests, url, dist.has(SEED_FILE) && !seedOptedOut);
  logPhase('verify', verifyAt);
  // Cache every file that verified — the seed only when it is wanted (unverified files must
  // never land under a digest key).
  const verified = EXECUTOR_FILES.filter((name) => name !== SEED_FILE || (dist.has(name) && !seedOptedOut));
  return { prepared, toCache: { files: dist, names: verified, digests } };
}

const UTF8 = new TextDecoder();

/**
 * Reads a `Response` body as a stream, cancelling it once more than `maxBytes` arrive.
 * Unlike `response.arrayBuffer()` this refuses an oversize body before it is fully buffered.
 * `onBytes` gets the count received after each chunk, and the body's Content-Length when
 * it is known — the download's "n of m" for the boot bar.
 */
async function streamBounded(
  response: Response,
  maxBytes: number,
  what: string,
  url: URL,
  onBytes?: (done: number, total?: number) => void,
): Promise<ArrayBuffer> {
  const cl = response.headers?.get('content-length') ?? null;
  let expected: number | undefined;
  if (cl !== null) {
    const length = parseInt(cl, 10);
    if (Number.isFinite(length)) {
      if (length > maxBytes) {
        await response.body?.cancel();
        throw new Error(
          `the web executor's ${what} (${url}) reports ${length} bytes, larger than the ${maxBytes}-byte limit`);
      }
      expected = length;
    }
  }
  if (!response.body) {
    // Fallback for environments (tests) where body is null but arrayBuffer is provided.
    const buf = await response.arrayBuffer();
    onBytes?.(buf.byteLength, buf.byteLength);
    return buf;
  }
  const reader = response.body.getReader();
  const chunks: Uint8Array[] = [];
  let total = 0;
  for (;;) {
    const { done, value } = await reader.read();
    if (done) break;
    total += value.length;
    if (total > maxBytes) {
      await reader.cancel();
      throw new Error(
        `the web executor's ${what} (${url}) exceeds the ${maxBytes}-byte limit`);
    }
    chunks.push(value);
    onBytes?.(total, expected);
  }
  const result = new Uint8Array(total);
  let at = 0;
  for (const chunk of chunks) { result.set(chunk, at); at += chunk.length; }
  return result.buffer as ArrayBuffer;
}

/** Ceilings of `untarGz`: the executor package is ~6 MB gzipped, ~20 MB inflated. */
export const MAX_PACKAGE_COMPRESSED_BYTES = 64 * 1024 * 1024;
export const MAX_PACKAGE_INFLATED_BYTES = 256 * 1024 * 1024;
/** Per-file ceiling for `remoteDir`: the executor Wasm is ~15 MB, 32 MB gives headroom. */
export const MAX_DIR_FILE_BYTES = 32 * 1024 * 1024;

export type UntarOptions = {
  /** The paths to keep; every other entry is skipped, not copied. */
  keep: string[];
  maxCompressedBytes?: number;
  maxInflatedBytes?: number;
};

/** A ustar numeric field: octal digits, padded by NULs or spaces. Anything else is refused. */
function octal(field: Uint8Array, what: string): number {
  const text = UTF8.decode(field).replace(/[\0 ]+$/, '').replace(/^[\0 ]+/, '');
  if (!/^[0-7]*$/.test(text)) throw new Error(`the web executor package has a malformed tar ${what} (${JSON.stringify(text)})`);
  const value = text === '' ? 0 : parseInt(text, 8);
  if (!Number.isSafeInteger(value) || value < 0) throw new Error(`the web executor package has a tar ${what} out of range`);
  return value;
}

/**
 * The wanted files of a gzipped tar (what `npm pack` and pkg.pr.new both serve), by path.
 * Reads what those write: ustar name/prefix, the pax `path` record, and a GNU longname entry.
 * The 512-byte header blocks end at the first all-zero block. Bounded: the compressed and the
 * inflated size have ceilings (checked while streaming), every size must be a valid octal
 * number inside the archive, and a wanted path that appears twice is refused.
 */
export async function untarGz(compressed: ArrayBuffer, options: UntarOptions): Promise<Map<string, Uint8Array>> {
  const maxCompressed = options.maxCompressedBytes ?? MAX_PACKAGE_COMPRESSED_BYTES;
  const maxInflated = options.maxInflatedBytes ?? MAX_PACKAGE_INFLATED_BYTES;
  if (compressed.byteLength > maxCompressed) {
    throw new Error(`the web executor package is larger than ${maxCompressed} compressed bytes`);
  }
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
    length += value.length;
    if (length > maxInflated) {
      await reader.cancel();
      throw new Error(`the web executor package inflates to more than ${maxInflated} bytes`);
    }
    chunks.push(value);
  }
  const bytes = new Uint8Array(length);
  let at = 0;
  for (const chunk of chunks) { bytes.set(chunk, at); at += chunk.length; }
  chunks.length = 0;

  const keep = new Set(options.keep);
  const files = new Map<string, Uint8Array>();
  let paxName: string | null = null;
  let longName: string | null = null;
  for (let offset = 0; offset + 512 <= bytes.length;) {
    const header = bytes.subarray(offset, offset + 512);
    if (header.every((b) => b === 0)) break;
    const size = octal(header.subarray(124, 136), 'entry size');
    const start = offset + 512;
    const end = start + size;
    if (end > bytes.length) throw new Error('the web executor package has a tar entry size past the end of the archive');
    const type = String.fromCharCode(header[156]);
    const name = UTF8.decode(header.subarray(0, 100)).replace(/\0[\s\S]*$/, '');
    const prefix = UTF8.decode(header.subarray(345, 500)).replace(/\0[\s\S]*$/, '');
    const data = bytes.subarray(start, end);
    offset = start + Math.ceil(size / 512) * 512;
    if (type === 'x') { paxName = paxRecords(data).get('path') ?? paxName; continue; }
    if (type === 'L') { longName = UTF8.decode(data).replace(/\0[\s\S]*$/, ''); continue; }
    if (type === 'g' || type === 'K' || type === '5') continue; // global header, long link name, dir
    const path = paxName ?? longName ?? (prefix ? `${prefix}/${name}` : name);
    paxName = null;
    longName = null;
    if (!keep.has(path)) continue;
    if (files.has(path)) throw new Error(`the web executor package holds ${path} twice`);
    files.set(path, data.slice());
  }
  return files;
}

/**
 * The records of a pax extended header: `<length> <key>=<value>\n`, where `<length>` is the
 * decimal byte length of the whole record, itself included. Parsed by that length, so a value
 * may hold newlines. A record whose length does not fit is refused.
 */
export function paxRecords(data: Uint8Array): Map<string, string> {
  const records = new Map<string, string>();
  let at = 0;
  while (at < data.length) {
    if (data[at] === 0) break; // NUL padding after the last record
    let space = at;
    while (space < data.length && space - at < 20 && data[space] >= 0x30 && data[space] <= 0x39) space++;
    const length = Number(UTF8.decode(data.subarray(at, space)));
    if (space === at || data[space] !== 0x20 || !Number.isSafeInteger(length) || length <= space - at + 1
      || at + length > data.length || data[at + length - 1] !== 0x0a) {
      throw new Error('the web executor package has a malformed pax record');
    }
    const record = UTF8.decode(data.subarray(space + 1, at + length - 1));
    const eq = record.indexOf('=');
    if (eq <= 0) throw new Error('the web executor package has a malformed pax record');
    records.set(record.slice(0, eq), record.slice(eq + 1));
    at += length;
  }
  return records;
}

/**
 * Loads the web executor's page side and starts (or joins) this origin's executor.
 * `onProgress` gets the page's own boot phases — `download` → `verify` → `worker` — the
 * steps before the Worker exists; once it does, the returned tab's `onProgress` carries
 * its phases (`wasm` on).
 */
export async function startBrowserTab(
  options: WebExecutorOptions = {},
  onProgress?: (update: BrowserProgress) => void,
): Promise<BrowserTab> {
  const progress = onProgress ?? (() => {});
  const mod: WebExecutorModule = options.load
    ? await options.load()
    : await import('@coasys/ad4m-executor/browser');
  const source = assetSource(options);
  let prepared: PreparedExecutor;
  let toCache: RemoteAssets['toCache'] = null;
  if (source.kind === 'package') ({ prepared, toCache } = await remotePackage(source.url, options, progress));
  else if (sameOrigin(source.url)) prepared = { workerUrl: new URL(WORKER_SCRIPT, source.url) };
  else ({ prepared, toCache } = await remoteDir(source.url, options, progress));

  // The bootstrap seed into `config.seed`, unless the caller set it or opted out: the checked
  // one the source carried (a package, a cross-origin dir), else fetched from `resolveSeedUrl`.
  let config: object = options.config ?? {};
  if (!('seed' in config) && options.seedUrl !== null) {
    const seedUrl = prepared.seed !== undefined && options.seedUrl === undefined ? null : resolveSeedUrl(options, source);
    const seed = seedUrl !== null
      ? await fetchOk(seedUrl, 'seed').then((r) => r.json() as Promise<object>)
      : prepared.seed;
    if (seed !== undefined) config = { ...config, seed };
  }

  // The "Calls" setting's ICE servers override the app's `config.iceServers`
  // (e.g. a `VITE_ICE_SERVERS` build default) for `sfu.getConfig` to hand out.
  const iceServers = readIceServers();
  if (iceServers !== null) config = { ...config, iceServers };

  progress({ phase: 'worker' });
  const tab = mod.startTabExecutor({
    name: options.name,
    files: options.files,
    logLevel: options.logLevel,
    config,
    workerUrl: prepared.workerUrl,
    assets: prepared.assets,
  });
  // The verified files land in the asset cache while the Worker spawns and compiles; a failed
  // write only loses the cache (its phases log themselves as `cache-write`).
  if (toCache) {
    const writeAt = performance.now();
    void writeAssetCache(toCache.files, toCache.names, toCache.digests)
      .then(() => logPhase('cache-write', writeAt));
  }
  return tab;
}

export async function readBrowserStorage(tab: BrowserTab, options: WebExecutorOptions = {}): Promise<BrowserStorage> {
  const status = await tab.call('storage.status') as { backend: BrowserStorage['backend'] };
  const persistent = await navigator.storage?.persisted?.().catch(() => false) ?? false;
  return { backend: status.backend, persistent, role: tab.role, filesSaved: options.files !== null };
}

/**
 * `navigator.storage.persist()`: ask the browser to keep this origin's data when it is short
 * of storage. It may refuse (a site the person does not use often, or never installed), and a
 * browser without the API refuses too — `false` in both cases.
 */
export async function requestPersistentStorage(): Promise<boolean> {
  return await navigator.storage?.persist?.().catch(() => false) ?? false;
}
