import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest';
import { gzipSync } from 'node:zlib';
import { createHash } from 'node:crypto';
import { AgentStatus } from '@coasys/ad4m';

vi.mock('../../package.json', () => ({ version: '0.10.2-staging.3' }));

const { agent, client, tab, startTabExecutor } = vi.hoisted(() => {
  const agent = {
    status: vi.fn(),
    generate: vi.fn(),
    unlock: vi.fn(),
    hostingUserInfo: vi.fn(),
  };
  const client = { close: vi.fn(), onAuthFailed: vi.fn(), agent };
  const tab = {
    WorkerSocket: class {},
    role: 'leader',
    leader: null as null | { id: string | null; version: string | null; commit: string | null; unresponsive: boolean },
    onLeaderChange: null as null | ((leader: unknown) => void),
    takeover: vi.fn(),
    call: vi.fn(),
    close: vi.fn(),
    leading: new Promise<void>(() => {}) as Promise<void>,
    onRoleChange: null as null | ((role: string) => void),
  };
  const startTabExecutor = vi.fn(() => tab);
  return { agent, client, tab, startTabExecutor };
});

vi.mock('@coasys/ad4m', async (importOriginal) => ({
  ...(await importOriginal() as any),
  Ad4mClient: vi.fn().mockImplementation(() => client),
}));

vi.mock('./utils', async (importOriginal) => ({
  ...(await importOriginal() as any),
  checkConnection: vi.fn().mockRejectedValue(new Error('no node')),
  isEmbedded: vi.fn().mockReturnValue(false),
}));

import Ad4mConnect from './core';
import { Ad4mClient } from '@coasys/ad4m';
import { assetSource, resolveSeedUrl, hasStoredBrowserSession, untarGz, paxRecords, MAX_PACKAGE_COMPRESSED_BYTES, MAX_DIR_FILE_BYTES, readIceServers, writeIceServers, clearIceServers, requestPersistentStorage } from './browserExecutor';
import { getLocal } from './utils';

const options = (webExecutor: object = {}) => ({
  appInfo: { name: 'Test', description: '', url: 'http://localhost:3000' },
  capabilities: [],
  // A same-origin directory of the files: the source most tests exercise. The package
  // describe removes it and tests the default resolution.
  webExecutor: { load: async () => ({ startTabExecutor }), assetBaseUrl: '/ad4m-web-executor/', ...webExecutor },
});

/** Options for the default source: no `assetBaseUrl`, so the package is resolved. */
const packageOptions = () => {
  const o = options();
  delete (o.webExecutor as { assetBaseUrl?: string }).assetBaseUrl;
  return o;
};

/** A gzipped tar of `files`, in the shape `npm pack` and pkg.pr.new write (`package/...`). */
async function tarGz(files: Record<string, string | Uint8Array>): Promise<ArrayBuffer> {
  const enc = new TextEncoder();
  const bytes: number[] = [];
  const field = (header: number[], s: string, offset: number, len: number) => {
    const b = enc.encode(s);
    for (let i = 0; i < Math.min(len, b.length); i++) header[offset + i] = b[i];
  };
  for (const [name, content] of Object.entries(files)) {
    const data = typeof content === 'string' ? enc.encode(content) : content;
    const header = new Array(512).fill(0);
    // ustar: names here stay under 100 bytes, so no prefix split is needed.
    field(header, name, 0, 100);
    field(header, '0000644', 100, 8);
    field(header, data.length.toString(8).padStart(11, '0'), 124, 12);
    field(header, '        ', 148, 8);
    header[156] = '0'.charCodeAt(0);
    field(header, 'ustar', 257, 6);
    const sum = header.reduce((a, b) => a + b, 0);
    field(header, sum.toString(8).padStart(6, '0'), 148, 6);
    bytes.push(...header, ...data, ...new Array((512 - (data.length % 512)) % 512).fill(0));
  }
  bytes.push(...new Array(1024).fill(0));
  const gz = gzipSync(new Uint8Array(bytes));
  return gz.buffer.slice(gz.byteOffset, gz.byteOffset + gz.byteLength) as ArrayBuffer;
}

/** The `sha512-<base64>` digest of each file, as the build bakes them (`AD4M_EXECUTOR_DIGESTS`). */
function digestsOf(files: Record<string, string | Uint8Array>): Record<string, string> {
  return Object.fromEntries(Object.entries(files).map(([name, content]) =>
    [name, `sha512-${createHash('sha512').update(content).digest('base64')}`]));
}

/** A fake Cache Storage (`caches.open`): request url → stored bytes. */
function fakeCacheStorage() {
  const entries = new Map<string, Uint8Array>();
  const cache = {
    match: vi.fn(async (request: Request) => {
      const bytes = entries.get(request.url);
      return bytes === undefined ? undefined : new Response(bytes.slice().buffer);
    }),
    put: vi.fn(async (request: Request, response: Response) => {
      entries.set(request.url, new Uint8Array(await response.arrayBuffer()));
    }),
    keys: vi.fn(async () => [...entries.keys()].map((url) => new Request(url))),
    delete: vi.fn(async (request: Request) => entries.delete(request.url)),
  };
  vi.stubGlobal('caches', { open: vi.fn(async () => cache) });
  return { cache, entries };
}

/** The bytes behind a blob: URL the code under test made. */
async function blobOf(url: string): Promise<Blob> {
  const blob = (createdBlobs as Map<string, Blob>).get(url);
  if (!blob) throw new Error(`no blob made for ${url}`);
  return blob;
}
const createdBlobs = new Map<string, Blob>();
let objectUrlSpy: { mockRestore(): void } | undefined;

/** One raw tar entry: a header with `size` written as given (may be invalid) and `data`. */
function tarEntry(name: string, data: Uint8Array, opts: { size?: string; type?: string } = {}): number[] {
  const enc = new TextEncoder();
  const header = new Array(512).fill(0);
  const field = (s: string, offset: number, len: number) => {
    const b = enc.encode(s);
    for (let i = 0; i < Math.min(len, b.length); i++) header[offset + i] = b[i];
  };
  field(name, 0, 100);
  field('0000644', 100, 8);
  field(opts.size ?? data.length.toString(8).padStart(11, '0'), 124, 12);
  header[156] = (opts.type ?? '0').charCodeAt(0);
  field('ustar', 257, 6);
  return [...header, ...data, ...new Array((512 - (data.length % 512)) % 512).fill(0)];
}

function gz(bytes: number[]): ArrayBuffer {
  const out = gzipSync(new Uint8Array([...bytes, ...new Array(1024).fill(0)]));
  return out.buffer.slice(out.byteOffset, out.byteOffset + out.byteLength) as ArrayBuffer;
}

/** A pax `<length> key=value\n` record, its length counting itself. */
function paxRecord(key: string, value: string): string {
  const body = ` ${key}=${value}\n`;
  let n = body.length + 1;
  while (String(n).length + body.length !== n) n = String(n).length + body.length;
  return `${n}${body}`;
}

const status = (obj: object) => new AgentStatus(obj);

/**
 * The client's live `agent.status` entry: awaited it reads once (`agent.status.mock`), subscribed
 * it hears every `push` (another tab unlocked, a reconnect to a fresh Worker).
 */
function liveStatus(first: object) {
  const listeners = new Set<(s: unknown) => void>();
  let snapshot: any = { state: 'unknown', value: undefined };
  const live = {
    getSnapshot: () => snapshot,
    subscribe(fn: (s: unknown) => void) { listeners.add(fn); return () => listeners.delete(fn); },
    then(ok?: any, bad?: any) {
      snapshot = { state: 'fresh', value: status(first) };
      return Promise.resolve(snapshot.value).then(ok, bad);
    },
    push(obj: object) {
      snapshot = { state: 'fresh', value: status(obj) };
      listeners.forEach((fn) => fn(snapshot));
    },
    listeners,
  };
  agent.status.mockReturnValue(live);
  return live;
}

describe('Run ADAM in this browser', () => {
  beforeEach(() => {
    localStorage.clear();
    vi.clearAllMocks();
    tab.role = 'leader';
    tab.leader = null;
    tab.onLeaderChange = null;
    tab.leading = new Promise<void>(() => {});
    tab.onRoleChange = null;
    tab.call.mockImplementation(async (name: string) =>
      name === 'storage.status' ? { backend: 'opfs', persistent: false, skipped: [] } : undefined);
    createdBlobs.clear();
    const create = URL.createObjectURL.bind(URL);
    objectUrlSpy = vi.spyOn(URL, 'createObjectURL').mockImplementation((blob: Blob) => {
      const url = create(blob);
      createdBlobs.set(url, blob);
      return url;
    });
    // Default seed fetch: return a minimal OK seed so startBrowserTab succeeds.
    // Individual tests that check fetch behaviour override this in their own beforeEach.
    vi.stubGlobal('fetch', vi.fn(() => Promise.resolve({
      ok: true,
      json: () => Promise.resolve({ languageLanguageBundle: 'test-bundle' }),
    })));
  });
  afterEach(() => { vi.unstubAllGlobals(); objectUrlSpy?.mockRestore(); });

  it('starts the tab executor with the worker under the asset base and hands its socket to Ad4mClient', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
    const core = new Ad4mConnect(options({ assetBaseUrl: '/static/adam', name: 'my-app' }));
    const auth: string[] = [];
    core.addEventListener('authstatechange', (e: any) => auth.push(e.detail));

    const returned = await core.connectInBrowser();

    expect(returned).toBe(client);
    expect(core.ad4mClient).toBe(client);
    const [opts] = startTabExecutor.mock.calls[0] as any[];
    expect(opts.name).toBe('my-app');
    expect(String(opts.workerUrl)).toBe(new URL('/static/adam/worker.js', document.baseURI).href);
    expect(vi.mocked(Ad4mClient)).toHaveBeenCalledWith(window.location.origin, '', {
      webSocketImpl: tab.WorkerSocket,
      fetchImpl: expect.any(Function),
    });
    expect(core.browserAgent).toEqual({ initialized: false, did: undefined });
    expect(auth).toEqual(['locked']);
    expect(core.mode).toBe('browser');
  });

  it('creates the agent, flushes the files, then reports authenticated', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
    agent.generate.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();

    expect(await core.createBrowserAgent('pw')).toBe(true);
    expect(agent.generate).toHaveBeenCalledWith('pw');
    expect(tab.call).toHaveBeenCalledWith('files.flush');
    expect(core.authState).toBe('authenticated');
    expect(core.browserAgent?.did).toBe('did:key:z1');
  });

  it('a reload with the stored choice goes to the tab executor and asks to unlock', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: false, did: 'did:key:z1' }));
    const first = new Ad4mConnect(options());
    await first.connectInBrowser();

    const reloaded = new Ad4mConnect(options());
    expect(reloaded.mode).toBe('browser');
    await reloaded.connect();
    expect(startTabExecutor).toHaveBeenCalledTimes(2);
    expect(reloaded.authState).toBe('locked');
    expect(reloaded.browserAgent).toEqual({ initialized: true, did: 'did:key:z1' });

    agent.unlock.mockRejectedValueOnce(new Error('wrong passphrase'));
    expect(await reloaded.unlockBrowserAgent('nope')).toBe(false);
    expect(reloaded.authState).toBe('locked');

    agent.unlock.mockResolvedValueOnce(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
    expect(await reloaded.unlockBrowserAgent('pw')).toBe(true);
    expect(agent.unlock).toHaveBeenLastCalledWith('pw', false);
    expect(reloaded.authState).toBe('authenticated');
  });

  it('reads the storage status for the settings view', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    expect(await core.browserStorage()).toBeNull();
    await core.connectInBrowser();
    expect(await core.browserStorage()).toEqual({ backend: 'opfs', persistent: false, role: 'leader', filesSaved: true });
  });

  it('leaving the browser option forgets the choice and closes the tab', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    core.leaveBrowser();
    expect(tab.close).toHaveBeenCalled();
    expect(client.close).toHaveBeenCalled();
    expect(core.browserTab).toBeUndefined();
    expect(core.mode).toBe('node');
    expect(getLocal('ad4m-mode')).toBeFalsy();
    expect(localStorage.getItem('ad4m-mode')).toBeNull();
  });

  it('a failed executor start reports the error and keeps no tab', async () => {
    const core = new Ad4mConnect(options({ load: async () => { throw new Error('no wasm'); } }));
    await expect(core.connectInBrowser()).rejects.toThrow('no wasm');
    expect(core.connectionState).toBe('error');
    expect(core.browserTab).toBeUndefined();
  });

  it('isMultiUser answers false without a network round trip', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    vi.mocked(Ad4mClient).mockClear();
    expect(await core.isMultiUser()).toBe(false);
    expect(vi.mocked(Ad4mClient)).not.toHaveBeenCalled();
  });

  it('webExecutor: false disables the option', async () => {
    const core = new Ad4mConnect({ ...options(), webExecutor: false });
    await expect(core.connectInBrowser()).rejects.toThrow('disabled');
  });

  it('assetSource resolves a dir with the trailing slash, and the versioned npm tarball without assetBaseUrl', () => {
    expect(assetSource()).toEqual({
      kind: 'package',
      url: new URL('https://registry.npmjs.org/@coasys/ad4m-executor/-/ad4m-executor-0.10.2-staging.3.tgz'),
    });
    expect(assetSource({ assetBaseUrl: '/static/adam' })).toEqual({
      kind: 'dir',
      url: new URL('/static/adam/', document.baseURI),
    });
  });

  it('assetSource resolves the baked pkg.pr.new snapshot of AD4M_EXECUTOR_SNAPSHOT', async () => {
    // The snapshot publish bakes the commit in as an esbuild define — here, a global the
    // reloaded module reads — so the built connect loads the executor of its own commit.
    vi.stubGlobal('AD4M_EXECUTOR_SNAPSHOT', 'deadbeef42');
    vi.resetModules();
    const mod = await import('./browserExecutor');
    expect(mod.assetSource()).toEqual({
      kind: 'package',
      url: new URL('https://pkg.pr.new/coasys/ad4m/@coasys/ad4m-executor@deadbeef42'),
    });
  });

  describe('a cross-origin directory', () => {
    const FILES: Record<string, string | Uint8Array> = {
      'worker.js': 'WORKER JS',
      'web_executor_bg.wasm': new Uint8Array([0, 97, 115, 109]),
      'brotli_wasm_bg.wasm': new Uint8Array([0, 97, 115, 109, 1]),
      'ad4m-host-shim.mjs': 'SHIM',
      'mainnet_seed.json': JSON.stringify({ seed: 1 }),
      'hwc-conductor.js': 'HWC CONDUCTOR',
      'ribosome-worker.js': 'RIBOSOME WORKER',
    };
    let served: Record<string, string | Uint8Array>;
    const calls: string[] = [];

    beforeEach(() => {
      served = { ...FILES };
      calls.length = 0;
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      vi.stubGlobal('fetch', vi.fn(async (url: any) => {
        const u = String(url);
        calls.push(u);
        const name = u.startsWith('https://cdn.example/adam/') ? u.slice('https://cdn.example/adam/'.length) : '';
        const body = served[name];
        if (body === undefined) throw new Error(`unexpected fetch ${u}`);
        const bytes = typeof body === 'string' ? new TextEncoder().encode(body) : body;
        return {
          ok: true,
          arrayBuffer: async () => bytes.slice().buffer,
          text: async () => new TextDecoder().decode(bytes),
          json: async () => JSON.parse(new TextDecoder().decode(bytes)),
        } as Response;
      }));
    });

    it('verifies every file against the baked digests and hands them over as typed blob: URLs', async () => {
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(FILES));
      const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
      await core.connectInBrowser();

      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(String(opts.workerUrl)).toMatch(/^blob:/);
      expect((await blobOf(String(opts.workerUrl))).type).toBe('text/javascript');
      for (const name of ['web_executor_bg.wasm', 'brotli_wasm_bg.wasm']) {
        expect(opts.assets[name]).toMatch(/^blob:/);
        expect((await blobOf(opts.assets[name])).type).toBe('application/wasm');
      }
      expect((await blobOf(opts.assets['ad4m-host-shim.mjs'])).type).toBe('text/javascript');
      expect(opts.config).toMatchObject({ seed: { seed: 1 } });
    });

    it('an app-supplied integrity manifest is used for a cross-origin directory', async () => {
      const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam', integrity: digestsOf(FILES) }));
      await core.connectInBrowser();
      expect(startTabExecutor).toHaveBeenCalledOnce();
    });

    for (const name of Object.keys(FILES)) {
      it(`a tampered ${name} is refused before anything starts`, async () => {
        vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(FILES));
        served[name] = typeof FILES[name] === 'string' ? `${FILES[name]} ` : new Uint8Array([9, 9]);
        const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
        await expect(core.connectInBrowser()).rejects.toThrow(new RegExp(`${name.replace(/\./g, '\\.')}.*digest`));
        expect(startTabExecutor).not.toHaveBeenCalled();
      });
    }

    it('with no digests to check against, a cross-origin directory is refused', async () => {
      const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
      await expect(core.connectInBrowser()).rejects.toThrow(/digest/);
      expect(startTabExecutor).not.toHaveBeenCalled();
    });

    it('a reload over the asset cache fetches nothing', async () => {
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(FILES));
      const { entries } = fakeCacheStorage();
      const first = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
      await first.connectInBrowser();
      expect(calls.length).toBe(Object.keys(FILES).length);
      await vi.waitFor(() => expect(entries.size).toBe(Object.keys(FILES).length));

      calls.length = 0;
      const second = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
      await second.connectInBrowser();

      expect(calls).toEqual([]);
      const [opts] = startTabExecutor.mock.calls[1] as any[];
      expect(String(opts.workerUrl)).toMatch(/^blob:/);
      expect(opts.config).toMatchObject({ seed: { seed: 1 } });
    });
  });

  it('P2.1: an oversize per-file response from a cross-origin dir is refused before fully buffered', async () => {
    const FILES2 = {
      'worker.js': 'WORKER JS',
      'web_executor_bg.wasm': new Uint8Array([0, 97, 115, 109]),
      'brotli_wasm_bg.wasm': new Uint8Array([0, 97, 115, 109, 1]),
      'ad4m-host-shim.mjs': 'SHIM',
      'mainnet_seed.json': JSON.stringify({ seed: 1 }),
      'hwc-conductor.js': 'HWC CONDUCTOR',
      'ribosome-worker.js': 'RIBOSOME WORKER',
    };
    vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(FILES2));
    let streamCancelled = false;
    let chunksDelivered = 0;
    const CHUNK_SIZE = 512 * 1024; // 512 KiB
    const TOTAL_CHUNKS = Math.ceil(MAX_DIR_FILE_BYTES / CHUNK_SIZE) + 5; // well over the limit

    vi.stubGlobal('fetch', vi.fn(async (url: any) => {
      const name = String(url).slice('https://cdn.example/adam/'.length);
      if (name === 'worker.js') {
        // Return an oversized stream for the first file fetched
        streamCancelled = false;
        chunksDelivered = 0;
        const stream = new ReadableStream<Uint8Array>({
          pull(controller) {
            if (chunksDelivered < TOTAL_CHUNKS) {
              controller.enqueue(new Uint8Array(CHUNK_SIZE));
              chunksDelivered++;
            } else {
              controller.close();
            }
          },
          cancel() { streamCancelled = true; },
        });
        return { ok: true, headers: new Headers(), body: stream,
          arrayBuffer: () => Promise.reject(new Error('arrayBuffer should not be called')) } as any;
      }
      const body = FILES2[name as keyof typeof FILES2];
      if (!body) throw new Error(`unexpected fetch ${url}`);
      const bytes = typeof body === 'string' ? new TextEncoder().encode(body) : body;
      return { ok: true, headers: new Headers(), body: null, arrayBuffer: async () => bytes.slice().buffer } as any;
    }));

    const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
    await expect(core.connectInBrowser()).rejects.toThrow(new RegExp(`${MAX_DIR_FILE_BYTES}`));
    expect(streamCancelled).toBe(true);
    expect(chunksDelivered).toBeLessThan(TOTAL_CHUNKS);
  });

  it('a cross-origin dir the page cannot read fails with the CORS words', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => { throw new TypeError('Failed to fetch'); }));
    const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam', integrity: Object.fromEntries(
      ['worker.js', 'web_executor_bg.wasm', 'brotli_wasm_bg.wasm', 'ad4m-host-shim.mjs', 'mainnet_seed.json', 'hwc-conductor.js', 'ribosome-worker.js'].map((n) => [n, 'sha512-x'])) }));
    await expect(core.connectInBrowser()).rejects.toThrow(/Access-Control-Allow-Origin/);
    expect(startTabExecutor).not.toHaveBeenCalled();
  });

  it('a failed flush after create keeps the agent but surfaces the error', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
    agent.generate.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
    tab.call.mockImplementation(async (name: string) => {
      if (name === 'files.flush') throw new Error('QuotaExceededError');
    });
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    expect(await core.createBrowserAgent('pw')).toBe(true);
    expect(core.authState).toBe('authenticated');
    expect(core.browserSaveError).toMatch(/QuotaExceededError/);
  });

  it('follows the live agent status: another tab unlocks, a fresh leader comes up locked', async () => {
    const live = liveStatus({ isInitialized: true, isUnlocked: false, did: 'did:key:z1' });
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    expect(core.authState).toBe('locked');

    live.push({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' });
    expect(core.authState).toBe('authenticated');

    live.push({ isInitialized: true, isUnlocked: false, did: 'did:key:z1' });
    expect(core.authState).toBe('locked');

    core.leaveBrowser();
    expect(live.listeners.size).toBe(0);
  });

  it('a leader change is announced, so the view can refresh the role', async () => {
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    const roles: string[] = [];
    core.addEventListener('browserrolechange', (e: any) => roles.push(e.detail));
    tab.role = 'follower';
    await core.connectInBrowser();
    tab.role = 'leader';
    tab.onRoleChange!('leader');
    expect(roles).toEqual(['leader']);
  });

  it('a Worker that fails to boot fails the start at once, not after a status timeout', async () => {
    tab.leading = Promise.reject(new Error('web executor Worker failed: 404'));
    agent.status.mockReturnValue(new Promise(() => {}));
    const core = new Ad4mConnect(options());
    await expect(core.connectInBrowser()).rejects.toThrow(/404/);
    expect(core.connectionState).toBe('error');
    expect(tab.close).toHaveBeenCalled();
    expect(core.browserTab).toBeUndefined();
  });

  it('keeps the browser choice across a package upgrade', async () => {
    localStorage.setItem('0.10.1/ad4m-mode', 'browser');
    expect(new Ad4mConnect(options()).mode).toBe('browser');
    expect(localStorage.getItem('ad4m-mode')).toBe('browser');
    expect(localStorage.getItem('0.10.1/ad4m-mode')).toBeNull();

    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    core.leaveBrowser();
    expect(new Ad4mConnect(options()).mode).toBe('node');
  });

  // ── Mainnet seed (W0) ──────────────────────────────────────────────────────────
  //
  // `startBrowserTab` fetches the bootstrap seed before calling `startTabExecutor`
  // so the core boots with the language-language, neighbourhood language and agent
  // language from the mainnet network. Without a seed the tab has no system
  // languages and `neighbourhood.joinFromUrl` fails.

  describe('mainnet seed', () => {
    const SEED = { languageLanguageBundle: 'fake-bundle', neighbourhoodLanguage: 'Qm123' };
    let fetchMock: ReturnType<typeof vi.fn>;

    beforeEach(() => {
      fetchMock = vi.fn().mockResolvedValue({
        ok: true,
        json: async () => SEED,
      } as Response);
      vi.stubGlobal('fetch', fetchMock);
    });

    afterEach(() => {
      vi.unstubAllGlobals();
    });

    it('resolveSeedUrl defaults to mainnet_seed.json beside worker.js', () => {
      const url = resolveSeedUrl({ assetBaseUrl: 'ad4m-web-executor/' });
      expect(url?.href).toBe(new URL('ad4m-web-executor/mainnet_seed.json', document.baseURI).href);
    });

    it('resolveSeedUrl is null for the package source: the tarball carries the seed', () => {
      expect(resolveSeedUrl()).toBeNull();
    });

    it('resolveSeedUrl uses a custom seedUrl resolved against assetBaseUrl', () => {
      // A relative seedUrl must resolve against assetBaseUrl, not the page base.
      const url = resolveSeedUrl({ seedUrl: 'my-seed.json', assetBaseUrl: '/static/adam' });
      expect(url?.href).toBe(new URL('/static/adam/my-seed.json', document.baseURI).href);
    });

    it('resolveSeedUrl returns null when seedUrl is null (opt-out)', () => {
      expect(resolveSeedUrl({ seedUrl: null })).toBeNull();
    });

    it('connectInBrowser fetches the seed and passes it as config.seed to startTabExecutor', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      // The seed was fetched from the default URL
      expect(fetchMock).toHaveBeenCalledOnce();
      const fetchedUrl = String(fetchMock.mock.calls[0][0]);
      expect(fetchedUrl).toContain('mainnet_seed.json');
      // startTabExecutor received config.seed
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).toMatchObject({ seed: SEED });
    });

    it('connectInBrowser uses the custom seedUrl when provided', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const core = new Ad4mConnect(options({ seedUrl: '/custom/seed.json' }));
      await core.connectInBrowser();
      const fetchedUrl = String(fetchMock.mock.calls[0][0]);
      expect(fetchedUrl).toContain('/custom/seed.json');
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).toMatchObject({ seed: SEED });
    });

    it('connectInBrowser skips the seed fetch when seedUrl is null', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const core = new Ad4mConnect(options({ seedUrl: null }));
      await core.connectInBrowser();
      expect(fetchMock).not.toHaveBeenCalled();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).not.toHaveProperty('seed');
    });

    it('connectInBrowser skips the seed fetch when config.seed is already set', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const existingSeed = { languageLanguageBundle: 'pre-set' };
      const core = new Ad4mConnect(options({ config: { seed: existingSeed } }));
      await core.connectInBrowser();
      expect(fetchMock).not.toHaveBeenCalled();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config.seed).toBe(existingSeed);
    });

    it('a failed seed fetch rejects connectInBrowser with a clear error', async () => {
      fetchMock.mockResolvedValue({ ok: false, status: 404, statusText: 'Not Found' } as Response);
      const core = new Ad4mConnect(options());
      await expect(core.connectInBrowser()).rejects.toThrow(/seed.*404/);
      expect(startTabExecutor).not.toHaveBeenCalled();
    });
  });

  // ── The "Calls" ICE servers ─────────────────────────────────────────────────
  //
  // `sfu.getConfig` hands callers the executor's ICE servers. The app can set
  // them as `webExecutor.config.iceServers`; the stored "Calls" setting
  // (`ad4m-ice-servers`) overrides that at every executor start.

  describe('the "Calls" ICE servers', () => {
    const APP_SERVERS = [{ urls: ['stun:stun.l.google.com:19302'] }];
    const SETTING_SERVERS = [
      { urls: ['stun:stun.l.google.com:19302'] },
      { urls: ['turns:turn.example.org:443?transport=tcp'], username: 'u', credential: 'c' },
    ];

    it('the stored setting overrides the app\'s config.iceServers', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      localStorage.setItem('ad4m-ice-servers', JSON.stringify(SETTING_SERVERS));
      const core = new Ad4mConnect(options({ config: { iceServers: APP_SERVERS } }));
      await core.connectInBrowser();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config.iceServers).toEqual(SETTING_SERVERS);
    });

    it('the app\'s config.iceServers boots unchanged without a stored setting', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const core = new Ad4mConnect(options({ config: { iceServers: APP_SERVERS } }));
      await core.connectInBrowser();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config.iceServers).toEqual(APP_SERVERS);
    });

    it('no setting and no config leaves iceServers unset', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).not.toHaveProperty('iceServers');
    });

    it('a stored value that does not parse to an array is ignored', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      localStorage.setItem('ad4m-ice-servers', '{not an array');
      const core = new Ad4mConnect(options({ config: { iceServers: APP_SERVERS } }));
      await core.connectInBrowser();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config.iceServers).toEqual(APP_SERVERS);
    });

    it('a stored value with malformed entries boots with the valid ones, or the app\'s list', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
      const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
      localStorage.setItem('ad4m-ice-servers', JSON.stringify([null, {}, { urls: 'stun:a.example:3478' }, { urls: [] }]));
      let core = new Ad4mConnect(options({ config: { iceServers: APP_SERVERS } }));
      await core.connectInBrowser();
      expect((startTabExecutor.mock.calls[0] as any[])[0].config.iceServers).toEqual([{ urls: ['stun:a.example:3478'] }]);
      expect(warn).toHaveBeenCalled();

      startTabExecutor.mockClear();
      localStorage.setItem('ad4m-ice-servers', '[null, {"username":"u"}]');
      core = new Ad4mConnect(options({ config: { iceServers: APP_SERVERS } }));
      await core.connectInBrowser();
      expect((startTabExecutor.mock.calls[0] as any[])[0].config.iceServers).toEqual(APP_SERVERS);
      warn.mockRestore();
    });

    it('writeIceServers refuses malformed entries and stores nothing', () => {
      expect(() => writeIceServers([{}])).toThrow(/Entry 0/);
      expect(() => writeIceServers([null] as any)).toThrow();
      expect(localStorage.getItem('ad4m-ice-servers')).toBeNull();
      writeIceServers([{ urls: 'turn:t.example:3478', username: 'u' }]);
      expect(readIceServers()).toEqual([{ urls: ['turn:t.example:3478'], username: 'u' }]);
    });

    it('refuses a non-string secret on save, drops it on read, and logs no raw values', () => {
      expect(() => writeIceServers([{ urls: 'turn:r.example:3478', secret: 123 }])).toThrow(/Entry 0/);
      expect(localStorage.getItem('ad4m-ice-servers')).toBeNull();
      const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
      localStorage.setItem('ad4m-ice-servers', JSON.stringify([
        { urls: 'turn:r.example:3478', secret: 123 },
        { urls: 'turn:hunter2@r.example:99999', username: 'bob' },
        { urls: 'stun:ok.example:3478' },
      ]));
      expect(readIceServers()).toEqual([{ urls: ['stun:ok.example:3478'] }]);
      const logged = JSON.stringify(warn.mock.calls);
      expect(logged).toMatch(/server 0/);
      expect(logged).not.toMatch(/hunter2|bob|r\.example/);
      warn.mockRestore();
    });

    it('clearIceServers reverts the next boot to the app\'s list', async () => {
      writeIceServers(SETTING_SERVERS);
      expect(readIceServers()).toEqual(SETTING_SERVERS);
      clearIceServers();
      expect(readIceServers()).toBeNull();
      expect(localStorage.getItem('ad4m-ice-servers')).toBeNull();
    });
  });

  describe('keeping the browser\'s data', () => {
    /** Give the tab's navigator a StorageManager, which happy-dom has none of. */
    const withStorageManager = (manager: unknown) => {
      Object.defineProperty(navigator, 'storage', { value: manager, configurable: true });
      return () => { delete (navigator as unknown as Record<string, unknown>).storage; };
    };

    it('asks the browser to keep the data and answers what it said', async () => {
      const restore = withStorageManager({ persist: vi.fn().mockResolvedValue(true) });
      expect(await requestPersistentStorage()).toBe(true);

      const refusing = withStorageManager({ persist: vi.fn().mockResolvedValue(false) });
      expect(await requestPersistentStorage()).toBe(false);
      refusing();

      // A browser without the API, or one whose answer throws, counts as a refusal.
      withStorageManager({ persist: vi.fn().mockRejectedValue(new Error('nope')) });
      expect(await requestPersistentStorage()).toBe(false);
      restore();
    });

    it('a browser without storage.persist refuses', async () => {
      expect(await requestPersistentStorage()).toBe(false);
    });
  });

  // ── The @coasys/ad4m-executor package ────────────────────────────────────────
  //
  // With no `assetBaseUrl` the files come from the package matching this build: the npm
  // tarball of connect's version, or the baked pkg.pr.new snapshot. The tarball holds every
  // file — worker.js, the two Wasms, the host shim and the seed — so the Worker and its
  // files go over as blob: URLs and the seed is read out of it.

  describe('the package source', () => {
    const SEED = { languageLanguageBundle: 'pkg-bundle' };
    let fetchMock: ReturnType<typeof vi.fn>;
    let tarball: ArrayBuffer;

    const DIST: Record<string, string | Uint8Array> = {
      'worker.js': 'WORKER JS',
      'web_executor_bg.wasm': new Uint8Array([1, 2, 3]),
      'brotli_wasm_bg.wasm': new Uint8Array([4]),
      'ad4m-host-shim.mjs': 'SHIM',
      'mainnet_seed.json': JSON.stringify(SEED),
      'hwc-conductor.js': 'HWC CONDUCTOR',
      'ribosome-worker.js': 'RIBOSOME WORKER',
    };
    const packageOf = (dist: Record<string, string | Uint8Array>) => tarGz({
      'package/package.json': '{"name": "@coasys/ad4m-executor"}',
      ...Object.fromEntries(Object.entries(dist).map(([name, bytes]) => [`package/dist/${name}`, bytes])),
    });

    beforeEach(async () => {
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(DIST));
      tarball = await packageOf(DIST);
      fetchMock = vi.fn().mockResolvedValue({ ok: true, arrayBuffer: async () => tarball } as Response);
      vi.stubGlobal('fetch', fetchMock);
      agent.status.mockResolvedValue(status({ isInitialized: false, isUnlocked: false }));
    });

    it('fetches the tarball, runs the Worker from a blob:, hands it the files, seeds from inside', async () => {
      const core = new Ad4mConnect(packageOptions());
      await core.connectInBrowser();

      expect(String(fetchMock.mock.calls[0][0])).toBe(
        'https://registry.npmjs.org/@coasys/ad4m-executor/-/ad4m-executor-0.10.2-staging.3.tgz');
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(String(opts.workerUrl)).toMatch(/^blob:/);
      for (const name of ['web_executor_bg.wasm', 'brotli_wasm_bg.wasm', 'ad4m-host-shim.mjs']) {
        expect(String(opts.assets[name])).toMatch(/^blob:/);
        // A blob: URL takes no query: the Worker keys the shim itself.
        expect(new URL(opts.assets[name]).search).toBe('');
      }
      expect((await blobOf(String(opts.workerUrl))).type).toBe('text/javascript');
      expect((await blobOf(opts.assets['ad4m-host-shim.mjs'])).type).toBe('text/javascript');
      expect((await blobOf(opts.assets['web_executor_bg.wasm'])).type).toBe('application/wasm');
      expect(opts.config).toMatchObject({ seed: SEED });
      // The tarball carried the seed: no second fetch.
      expect(fetchMock).toHaveBeenCalledTimes(1);
    });

    for (const name of Object.keys(DIST)) {
      it(`a package whose ${name} does not match the baked digest is refused`, async () => {
        tarball = await packageOf({ ...DIST, [name]: typeof DIST[name] === 'string' ? `${DIST[name]}//` : new Uint8Array([7]) });
        fetchMock.mockResolvedValue({ ok: true, arrayBuffer: async () => tarball } as Response);
        const core = new Ad4mConnect(packageOptions());
        await expect(core.connectInBrowser()).rejects.toThrow(new RegExp(`${name.replace(/\./g, '\\.')}.*digest`));
        expect(startTabExecutor).not.toHaveBeenCalled();
        expect(URL.createObjectURL).not.toHaveBeenCalled();
      });
    }

    it('a build with no baked digests refuses the package', async () => {
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', undefined);
      const core = new Ad4mConnect(packageOptions());
      await expect(core.connectInBrowser()).rejects.toThrow(/digest/);
      expect(startTabExecutor).not.toHaveBeenCalled();
    });

    it('a duplicate entry of a required file is refused', async () => {
      const bytes = [
        ...tarEntry('package/dist/worker.js', new TextEncoder().encode('WORKER JS')),
        ...tarEntry('package/dist/worker.js', new TextEncoder().encode('EVIL')),
      ];
      fetchMock.mockResolvedValue({ ok: true, arrayBuffer: async () => gz(bytes) } as Response);
      const core = new Ad4mConnect(packageOptions());
      await expect(core.connectInBrowser()).rejects.toThrow(/twice/);
      expect(startTabExecutor).not.toHaveBeenCalled();
    });

    it('an explicit seedUrl is still fetched and wins over the packaged one', async () => {
      const custom = { languageLanguageBundle: 'custom-seed' };
      fetchMock.mockImplementation(async (url: any) =>
        String(url).endsWith('.json')
          ? { ok: true, json: async () => custom } as Response
          : { ok: true, arrayBuffer: async () => tarball } as Response);
      const o = packageOptions();
      (o.webExecutor as { seedUrl?: string }).seedUrl = '/custom/seed.json';
      const core = new Ad4mConnect(o);
      await core.connectInBrowser();

      const fetched = fetchMock.mock.calls.map((c) => String(c[0]));
      expect(fetched.some((u) => u.endsWith('/custom/seed.json'))).toBe(true);
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).toMatchObject({ seed: custom });
    });

    it('a seedUrl opt-out drops the packaged seed too', async () => {
      const o = packageOptions();
      (o.webExecutor as { seedUrl?: string | null }).seedUrl = null;
      const core = new Ad4mConnect(o);
      await core.connectInBrowser();

      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).not.toHaveProperty('seed');
    });

    it('a package without a file the Worker needs rejects with its name', async () => {
      const { 'brotli_wasm_bg.wasm': _, ...rest } = DIST;
      tarball = await packageOf(rest);
      fetchMock.mockResolvedValue({ ok: true, arrayBuffer: async () => tarball } as Response);
      const core = new Ad4mConnect(packageOptions());
      await expect(core.connectInBrowser()).rejects.toThrow(/brotli_wasm_bg\.wasm/);
      expect(startTabExecutor).not.toHaveBeenCalled();
    });

    // ── P2.2: seed required unless opted out ───────────────────────────────────

    it('P2.2: a package without mainnet_seed.json is refused with a clear error (no silent no-seed boot)', async () => {
      const noSeedDist = { ...DIST } as Record<string, string | Uint8Array>;
      delete (noSeedDist as any)['mainnet_seed.json'];
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(noSeedDist));
      tarball = await packageOf(noSeedDist);
      fetchMock.mockResolvedValue({ ok: true, arrayBuffer: async () => tarball } as Response);
      const core = new Ad4mConnect(packageOptions());
      await expect(core.connectInBrowser()).rejects.toThrow(/mainnet_seed\.json/);
      expect(startTabExecutor).not.toHaveBeenCalled();
    });

    it('P2.2: a package without mainnet_seed.json succeeds when seedUrl: null opts out', async () => {
      const noSeedDist = { ...DIST } as Record<string, string | Uint8Array>;
      delete (noSeedDist as any)['mainnet_seed.json'];
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(noSeedDist));
      tarball = await packageOf(noSeedDist);
      fetchMock.mockResolvedValue({ ok: true, arrayBuffer: async () => tarball } as Response);
      const o = packageOptions();
      (o.webExecutor as any).seedUrl = null;
      const core = new Ad4mConnect(o);
      await core.connectInBrowser();
      expect(startTabExecutor).toHaveBeenCalledOnce();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config).not.toHaveProperty('seed');
    });

    it('P2.2: a package without mainnet_seed.json succeeds when config.seed is already set', async () => {
      const noSeedDist = { ...DIST } as Record<string, string | Uint8Array>;
      delete (noSeedDist as any)['mainnet_seed.json'];
      vi.stubGlobal('AD4M_EXECUTOR_DIGESTS', digestsOf(noSeedDist));
      tarball = await packageOf(noSeedDist);
      fetchMock.mockResolvedValue({ ok: true, arrayBuffer: async () => tarball } as Response);
      const existingSeed = { languageLanguageBundle: 'pre-set' };
      // Supply config.seed directly
      const o = packageOptions();
      (o.webExecutor as any).config = { seed: existingSeed };
      const core2 = new Ad4mConnect(o);
      await core2.connectInBrowser();
      expect(startTabExecutor).toHaveBeenCalledOnce();
      const [opts] = startTabExecutor.mock.calls[0] as any[];
      expect(opts.config.seed).toBe(existingSeed);
    });

    // ── P2.1: oversize compressed body refused before full buffer ──────────────

    it('P2.1: an oversize package response is cancelled before the whole body is buffered', async () => {
      let streamCancelled = false;
      let chunksDelivered = 0;
      const CHUNK_SIZE = 1024 * 1024; // 1 MiB per chunk
      // 70 MiB total: well over the 64 MiB limit; stream must be cancelled before all 70 delivered
      const TOTAL_CHUNKS = 70;

      const stream = new ReadableStream<Uint8Array>({
        pull(controller) {
          if (chunksDelivered < TOTAL_CHUNKS) {
            controller.enqueue(new Uint8Array(CHUNK_SIZE));
            chunksDelivered++;
          } else {
            controller.close();
          }
        },
        cancel() { streamCancelled = true; },
      });

      fetchMock.mockResolvedValue({
        ok: true,
        headers: new Headers(),
        body: stream,
        // arrayBuffer must NOT be called: the stream path must handle it
        arrayBuffer: () => Promise.reject(new Error('arrayBuffer should not be called — use the stream')),
      } as any as Response);

      const core = new Ad4mConnect(packageOptions());
      await expect(core.connectInBrowser()).rejects.toThrow(new RegExp(`${MAX_PACKAGE_COMPRESSED_BYTES}`));
      expect(streamCancelled).toBe(true);
      // Stream was cancelled early: fewer than all 70 chunks were delivered
      expect(chunksDelivered).toBeLessThan(TOTAL_CHUNKS);
    });

    // ── The digest-keyed asset cache ─────────────────────────────────────────
    //
    // The files a remote source verified are kept in Cache Storage under their
    // sha512 digests (`writeAssetCache`, floated past the Worker start). A reload
    // asking for the same digests is a hit: no fetch, no untar; each hit is re-hashed.

    it('a reload over the asset cache skips the fetch and the untar', async () => {
      const { entries } = fakeCacheStorage();
      const first = new Ad4mConnect(packageOptions());
      await first.connectInBrowser();
      expect(fetchMock).toHaveBeenCalledTimes(1);
      // The verified files land in the cache while the Worker starts.
      await vi.waitFor(() => expect(entries.size).toBe(Object.keys(DIST).length));

      // A reload asking for the same digests boots even with the network gone.
      fetchMock.mockRejectedValue(new Error('offline'));
      const second = new Ad4mConnect(packageOptions());
      await second.connectInBrowser();

      expect(fetchMock).toHaveBeenCalledTimes(1);
      expect(startTabExecutor).toHaveBeenCalledTimes(2);
      const [opts] = startTabExecutor.mock.calls[1] as any[];
      expect(String(opts.workerUrl)).toMatch(/^blob:/);
      expect(await (await blobOf(String(opts.workerUrl))).text()).toBe('WORKER JS');
      expect((await blobOf(opts.assets['web_executor_bg.wasm'])).type).toBe('application/wasm');
      expect(opts.config).toMatchObject({ seed: SEED });
    });

    it('a corrupt cache hit is dropped and fetched again, never run', async () => {
      const { entries, cache } = fakeCacheStorage();
      await new Ad4mConnect(packageOptions()).connectInBrowser();
      await vi.waitFor(() => expect(entries.size).toBe(Object.keys(DIST).length));
      expect(fetchMock).toHaveBeenCalledTimes(1);

      // Truncate the cached worker.js under its (still right) digest key.
      const workerKey = [...entries.keys()].find((url) => url.includes('/worker.js?'))!;
      entries.set(workerKey, new TextEncoder().encode('WORKER'));
      vi.spyOn(console, 'warn').mockImplementation(() => {});

      await new Ad4mConnect(packageOptions()).connectInBrowser();
      // The bad entry went, the package was fetched and verified again, the good bytes run.
      expect(cache.delete).toHaveBeenCalledWith(expect.objectContaining({ url: workerKey }));
      expect(fetchMock).toHaveBeenCalledTimes(2);
      const [opts] = startTabExecutor.mock.calls[1] as any[];
      expect(await (await blobOf(String(opts.workerUrl))).text()).toBe('WORKER JS');
      // And the cache healed: the next reload is a hit again.
      await vi.waitFor(() => expect(new TextDecoder().decode(entries.get(workerKey))).toBe('WORKER JS'));
    });

    it('reports the page boot phases, the cached path marked', async () => {
      fakeCacheStorage();
      const coldPhases: string[] = [];
      const first = new Ad4mConnect(packageOptions());
      first.addEventListener('browserprogress', (e: any) =>
        coldPhases.push(`${e.detail.phase}:${e.detail.status ?? ''}`));
      await first.connectInBrowser();

      const warmPhases: string[] = [];
      const second = new Ad4mConnect(packageOptions());
      second.addEventListener('browserprogress', (e: any) =>
        warmPhases.push(`${e.detail.phase}:${e.detail.status ?? ''}`));
      await second.connectInBrowser();

      // Byte counts make several `download` updates a step: the phase sequence counts it once.
      const uniq = (list: string[]) => list.filter((p, i) => p !== list[i - 1]);
      expect(uniq(coldPhases)).toEqual(['cache:', 'download:', 'verify:', 'worker:']);
      expect(uniq(warmPhases)).toEqual(['cache:', 'download:cached', 'worker:']);
    });

    it('reports download bytes once the body size is known', async () => {
      const updates: any[] = [];
      const core = new Ad4mConnect(packageOptions());
      core.addEventListener('browserprogress', (e: any) => updates.push(e.detail));
      await core.connectInBrowser();

      const counted = updates.filter((u) => u.phase === 'download' && u.index != null);
      expect(counted.length).toBeGreaterThan(0);
      expect(counted.at(-1).index).toBe(tarball.byteLength);
      expect(counted.at(-1).total).toBe(tarball.byteLength);
    });

    it('logs each boot step as [ad4m boot] phase <name> took N ms', async () => {
      const { entries } = fakeCacheStorage();
      const log = vi.spyOn(console, 'log').mockImplementation(() => {});
      const phases = () => log.mock.calls.map((c) => String(c[0])).filter((l) => l.startsWith('[ad4m boot]'));

      await new Ad4mConnect(packageOptions()).connectInBrowser();
      const cold = phases().join('\n');
      expect(cold).toMatch(/phase cache took \d+ ms \(miss\)/);
      expect(cold).toMatch(/phase download took \d+ ms/);
      expect(cold).toMatch(/phase untar took \d+ ms/);
      expect(cold).toMatch(/phase verify took \d+ ms/);
      await vi.waitFor(() => expect(entries.size).toBe(Object.keys(DIST).length));

      log.mockClear();
      await new Ad4mConnect(packageOptions()).connectInBrowser();
      const lines = phases().join('\n');
      expect(lines).toMatch(new RegExp(`phase cache took \\d+ ms \\(hit: ${Object.keys(DIST).length} files\\)`));
      expect(lines).not.toMatch(/phase download took \d+ ms/);
      expect(lines).not.toMatch(/phase untar took \d+ ms/);
      log.mockRestore();
    });

    it('a partial cache is a miss: the network path runs and the write completes it', async () => {
      const { entries } = fakeCacheStorage();
      const digests = digestsOf(DIST);
      const onlyWorker = new URL(
        `https://ad4m-executor.invalid/worker.js?digest=${encodeURIComponent(digests['worker.js'])}`).href;
      entries.set(onlyWorker, new TextEncoder().encode('STALE'));

      const core = new Ad4mConnect(packageOptions());
      await core.connectInBrowser();

      expect(fetchMock).toHaveBeenCalledTimes(1);
      await vi.waitFor(() => expect(entries.size).toBe(Object.keys(DIST).length));
      expect(new TextDecoder().decode(entries.get(onlyWorker))).toBe('WORKER JS');
    });

    it('an entry no wanted digest names is pruned when the cache is written', async () => {
      const { entries } = fakeCacheStorage();
      const stale = 'https://ad4m-executor.invalid/worker.js?digest=sha512-ofAnOlderBuild';
      entries.set(stale, new Uint8Array([9]));

      const core = new Ad4mConnect(packageOptions());
      await core.connectInBrowser();

      await vi.waitFor(() => expect(entries.size).toBe(Object.keys(DIST).length));
      expect(entries.has(stale)).toBe(false);
    });

    it('a failed cache write only loses the cache, not the boot', async () => {
      const { cache } = fakeCacheStorage();
      cache.put.mockRejectedValue(new Error('QuotaExceededError'));

      const core = new Ad4mConnect(packageOptions());
      await expect(core.connectInBrowser()).resolves.toBe(client);
      expect(startTabExecutor).toHaveBeenCalledOnce();
    });
  });

  it('exposes the operator grant: all capabilities, operator true, and no token', async () => {
    // The Worker socket is the executor's operator connection, so the getters answer with the
    // operator's grant and the app never reads a token.
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    expect(core.token).toBe('');
    expect(core.operator).toBe(true);
    expect(core.capabilities).toEqual([{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }]);
  });

  it('hasStoredBrowserSession reads the stored choice', async () => {
    expect(hasStoredBrowserSession()).toBe(false);
    agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true }));
    const core = new Ad4mConnect(options());
    await core.connectInBrowser();
    expect(hasStoredBrowserSession()).toBe(true);
    core.leaveBrowser();
    expect(hasStoredBrowserSession()).toBe(false);
  });

  describe('ADAM status', () => {
    it('a locked reload answers the prompt from agent.peek while agent.status still waits', async () => {
      // The boot still runs: the RPC frame queues until it ends, so `agent.status` never
      // settles here; `agent.peek` reads the stored agent file ahead of the queue.
      agent.status.mockReturnValue(new Promise(() => {}));
      tab.call.mockImplementation(async (name: string) =>
        name === 'agent.peek' ? { initialized: true, did: 'did:key:z1' } : undefined);
      const core = new Ad4mConnect(options());
      const auth: string[] = [];
      core.addEventListener('authstatechange', (e: any) => auth.push(e.detail));

      await core.connectInBrowser();

      expect(tab.call).toHaveBeenCalledWith('agent.peek');
      expect(core.authState).toBe('locked');
      expect(core.browserAgent).toEqual({ initialized: true, did: 'did:key:z1' });
      expect(auth).toEqual(['locked']);
    });

    it('an executor without agent.peek falls back to agent.status', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: false, did: 'did:key:z9' }));
      tab.call.mockImplementation(async (name: string) => {
        if (name === 'agent.peek') throw new Error('unknown call op: agent.peek');
      });
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      expect(core.browserAgent).toEqual({ initialized: true, did: 'did:key:z9' });
      expect(core.authState).toBe('locked');
    });

    it('a peek rejected by a leader change retries once and still answers the prompt', async () => {
      // The first peek went to the relay and failed when this tab took the lock; the boot still
      // queues `agent.status`, so only the retry can settle the start.
      agent.status.mockReturnValue(new Promise(() => {}));
      let peeks = 0;
      tab.call.mockImplementation(async (name: string) => {
        if (name !== 'agent.peek') return undefined;
        if (++peeks === 1) throw new Error('this tab now leads the web executor');
        return { initialized: true, did: 'did:key:z2' };
      });
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      expect(peeks).toBe(2);
      expect(core.authState).toBe('locked');
      expect(core.browserAgent).toEqual({ initialized: true, did: 'did:key:z2' });
    });

    it('the real status still wins when the executor is already booted', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
      tab.call.mockImplementation(async (name: string) =>
        name === 'agent.peek' ? { initialized: true, did: 'did:key:z1' } : undefined);
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      // The settled status outranks the peek's blind "locked".
      expect(core.authState).toBe('authenticated');
    });

    it('browserStatus gathers the panel fields, unlocked from the live status', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
      (client as any).perspective = {
        all: vi.fn(async () => [
          { uuid: 'u1', name: 'main', state: 'SYNCED', sharedUrl: 'nh://x', neighbourhood: {} },
          { uuid: 'u2', name: 'priv', state: 'PRIVATE', sharedUrl: null, neighbourhood: null },
        ]),
        snapshotByUUID: vi.fn(async (uuid: string) => ({ links: uuid === 'u1' ? [{}, {}, {}] : [{}] })),
      };
      tab.call.mockImplementation(async (name: string) => {
        switch (name) {
          case 'agent.peek': return { initialized: true, did: 'did:key:z1' };
          case 'executor.status': return {
            version: '0.13.1-staging.25', commit: 'abc123',
            languages: [{ address: 'Qm1', name: 'languages', state: 'ready', error: null }],
          };
          case 'storage.status': return { backend: 'opfs', persistent: true, skipped: [] };
          case 'files.status': return { persistent: true };
          case 'log.tail': return { lines: ['[log] one', '[log] two'] };
          default: throw new Error(`unexpected ${name}`);
        }
      });
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();

      const s = await core.browserStatus();
      expect(s).toMatchObject({
        mode: 'browser',
        leader: true,
        agent: { initialized: true, unlocked: true, did: 'did:key:z1' },
        executor: { version: '0.13.1-staging.25', commit: 'abc123' },
        perspectives: [
          { uuid: 'u1', name: 'main', state: 'SYNCED', sharedUrl: 'nh://x', linkCount: null },
          { uuid: 'u2', name: 'priv', state: 'PRIVATE', sharedUrl: null, linkCount: null },
        ],
        storage: { backend: 'opfs' },
      });
      expect(s!.executor!.languages[0]).toMatchObject({ state: 'ready', name: 'languages' });

      const diagnostics = await core.browserDiagnostics();
      const [json] = diagnostics.split('\n\n');
      expect(JSON.parse(json).agent.did).toBe('did:key:z1');
      // The status view never pulls a full snapshot just to count links.
      expect(client.perspective.snapshotByUUID).not.toHaveBeenCalled();
      expect(diagnostics).toContain('[log] one');
      expect(diagnostics).toContain('[log] two');
    });

    it('browserStatus while still booting shows the peek and no perspectives', async () => {
      agent.status.mockReturnValue(new Promise(() => {}));
      tab.call.mockImplementation(async (name: string) => {
        switch (name) {
          case 'agent.peek': return { initialized: true, did: 'did:key:z1' };
          case 'executor.status': return { version: '0.13.1', commit: '', languages: [] };
          default: throw new Error(`unexpected ${name}`);
        }
      });
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      const s = await core.browserStatus();
      expect(s!.agent).toEqual({ initialized: true, unlocked: false, did: 'did:key:z1' });
      expect(s!.perspectives).toBeNull();
    });

    it('a follower reports the leader it sees: build, unresponsive, the mismatch flag', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
      tab.role = 'follower';
      tab.leader = { id: 'tab-a', version: '0.10.2-staging.3', commit: 'abc', unresponsive: false };
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();

      const s = await core.browserStatus();
      expect(s!.leader).toBe(false);
      expect(s!.leaderInfo).toEqual({ id: 'tab-a', version: '0.10.2-staging.3', commit: 'abc', unresponsive: false });
      expect(s!.buildMismatch).toBe(false);
    });

    it('a leader on another build is flagged; a frozen one reports unresponsive', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
      tab.role = 'follower';
      tab.leader = { id: 'tab-a', version: '0.10.2-staging.99', commit: null, unresponsive: true };
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();

      const s = await core.browserStatus();
      expect(s!.leaderInfo?.unresponsive).toBe(true);
      expect(s!.buildMismatch).toBe(true);
    });

    it('a leading tab reports no leaderInfo and no mismatch', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();
      const s = await core.browserStatus();
      expect(s!.leader).toBe(true);
      expect(s!.leaderInfo).toBeNull();
      expect(s!.buildMismatch).toBe(false);
    });

    it('a leader change announces browserleaderchange; takeoverBrowserTab takes the lock over', async () => {
      agent.status.mockResolvedValue(status({ isInitialized: true, isUnlocked: true, did: 'did:key:z1' }));
      const core = new Ad4mConnect(options());
      await core.connectInBrowser();

      const seen: unknown[] = [];
      core.addEventListener('browserleaderchange', (e: any) => seen.push(e.detail));
      const leader = { id: 'tab-a', version: '0.10.2-staging.3', commit: 'abc', unresponsive: true };
      tab.onLeaderChange!(leader);
      expect(seen).toEqual([leader]);

      core.takeoverBrowserTab();
      expect(tab.takeover).toHaveBeenCalledOnce();
    });
  });

  describe('untarGz', () => {
    const enc = new TextEncoder();
    const WANTED = ['package/dist/worker.js', 'package/dist/mainnet_seed.json'];

    it('a negative size is refused, not looped on', async () => {
      const bytes = tarEntry('package/dist/worker.js', enc.encode('x'), { size: '-0000000001' });
      await expect(untarGz(gz(bytes), { keep: WANTED })).rejects.toThrow(/size/);
    });

    it('a size past the end of the archive is refused', async () => {
      const bytes = tarEntry('package/dist/worker.js', enc.encode('x'), { size: '77777777777' });
      await expect(untarGz(gz(bytes), { keep: WANTED })).rejects.toThrow(/size|end/);
    });

    it('an archive that inflates past the ceiling is refused while streaming', async () => {
      const big = tarEntry('package/dist/worker.js', new Uint8Array(4 * 1024 * 1024));
      await expect(untarGz(gz(big), { keep: WANTED, maxInflatedBytes: 1024 * 1024 })).rejects.toThrow(/inflate|larger/);
    });

    it('a compressed body past its ceiling is refused', async () => {
      const bytes = tarEntry('package/dist/worker.js', crypto.getRandomValues(new Uint8Array(64 * 1024)));
      await expect(untarGz(gz(bytes), { keep: WANTED, maxCompressedBytes: 1024 })).rejects.toThrow(/compressed|larger/);
    });

    it('keeps only the wanted files', async () => {
      const bytes = [
        ...tarEntry('package/dist/worker.js', enc.encode('W')),
        ...tarEntry('package/dist/other.bin', enc.encode('O')),
      ];
      const files = await untarGz(gz(bytes), { keep: WANTED });
      expect([...files.keys()]).toEqual(['package/dist/worker.js']);
    });

    it('a pax path is read by its record length: a newline in a value does not start a record', async () => {
      // A comment value that holds what looks like a path record on its own line.
      const pax = paxRecord('comment', 'x\n30 path=package/dist/mainnet_seed.json') + paxRecord('path', 'package/dist/notes.txt');
      const bytes = [
        ...tarEntry('PaxHeader', enc.encode(pax), { type: 'x' }),
        ...tarEntry('package/dist/whatever', enc.encode('{"evil":true}')),
      ];
      const files = await untarGz(gz(bytes), { keep: [...WANTED, 'package/dist/notes.txt'] });
      expect([...files.keys()]).toEqual(['package/dist/notes.txt']);
    });

    it('paxRecords parses by length and rejects a malformed record', () => {
      const value = 'a\nb=c';
      expect(paxRecords(enc.encode(paxRecord('path', value) + paxRecord('size', '3'))))
        .toEqual(new Map([['path', value], ['size', '3']]));
      expect(() => paxRecords(enc.encode('99 path=x\n'))).toThrow(/pax/);
      expect(() => paxRecords(enc.encode('-5 path=x\n'))).toThrow(/pax/);
    });
  });

  describe('the boot step line and bar', () => {
    it('names every step of a boot', async () => {
      const { bootStepText, bootStepFill } = await import('./components/views/BrowserAgent');
      const text = bootStepText as (p: any) => string | null;
      expect(text({ phase: 'cache' })).toBe('Checking the cached executor…');
      expect(text({ phase: 'download' })).toBe('Downloading the executor…');
      expect(text({ phase: 'download', status: 'cached' })).toBe('Loading the cached executor…');
      expect(text({ phase: 'download', index: 2 * 1024 * 1024, total: 5 * 1024 * 1024 }))
        .toBe('Downloading the executor — 2.0 MB of 5.0 MB…');
      expect(text({ phase: 'download', index: 1024 })).toBe('Downloading the executor — 1 KB…');
      expect(text({ phase: 'verify' })).toBe('Verifying the executor…');
      expect(text({ phase: 'worker' })).toBe('Starting the executor worker…');
      expect(text({ phase: 'wasm' })).toBe('Loading the executor module…');
      expect(text({ phase: 'files' })).toBe('Restoring your data…');
      expect(text({ phase: 'storage' })).toBe('Opening the database…');
      expect(text({ phase: 'boot' })).toBe('Booting the core…');
      expect(text({ phase: 'ready' })).toBe('The core is up.');
      expect(text({ phase: 'perspective My space', index: 2, total: 3 })).toBe('Restoring My space (2 of 3)…');
      // No producer emits row/proof counts, so the UI promises none: a stray status
      // changes nothing about the line.
      expect(text({ phase: 'perspective My space', status: 'restoring', index: 512, total: 20000 }))
        .toBe('Restoring My space (512 of 20000)…');
      expect(text({ phase: 'perspective My space', status: 'verifying', index: 40, total: 90 }))
        .not.toMatch(/rows|proofs|signatures/);
      expect(text({ phase: 'languages', status: 'installing', language: 'abc', index: 1, total: 4 }))
        .toBe('Installing a language abc (1 of 4)…');
      expect(text({ phase: 'sync My space' })).toBe('Syncing My space…');
      expect(text({ phase: 'sync My space', status: 'synced' })).toBe('My space is in sync.');
      expect(text({ phase: 'passphrase' })).toBe('Waiting for your passphrase…');
      expect(text({ phase: 'done' })).toBeNull();
    });

    it('is determinate once a step names its total', async () => {
      const { bootStepFill } = await import('./components/views/BrowserAgent');
      expect(bootStepFill({ phase: 'download' })).toEqual({ max: 100 });
      expect(bootStepFill({ phase: 'download', index: 5, total: 10 })).toEqual({ now: 5, max: 10 });
      // A count past its total clamps at full.
      expect(bootStepFill({ phase: 'download', index: 11, total: 10 })).toEqual({ now: 10, max: 10 });
    });
  });
});
