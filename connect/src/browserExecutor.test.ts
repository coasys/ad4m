import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest';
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
import { assetBase, resolveSeedUrl, startBrowserTab, hasStoredBrowserSession } from './browserExecutor';
import { getLocal } from './utils';

const options = (webExecutor: object = {}) => ({
  appInfo: { name: 'Test', description: '', url: 'http://localhost:3000' },
  capabilities: [],
  webExecutor: { load: async () => ({ startTabExecutor }), ...webExecutor },
});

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
    tab.leading = new Promise<void>(() => {});
    tab.onRoleChange = null;
    tab.call.mockImplementation(async (name: string) =>
      name === 'storage.status' ? { backend: 'opfs', persistent: false, skipped: [] } : undefined);
    // Default seed fetch: return a minimal OK seed so startBrowserTab succeeds.
    // Individual tests that check fetch behaviour override this in their own beforeEach.
    vi.stubGlobal('fetch', vi.fn(() => Promise.resolve({
      ok: true,
      json: () => Promise.resolve({ languageLanguageBundle: 'test-bundle' }),
    })));
  });
  afterEach(() => vi.unstubAllGlobals());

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
    expect(vi.mocked(Ad4mClient)).toHaveBeenCalledWith(window.location.origin, '', { webSocketImpl: tab.WorkerSocket });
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

  it('assetBase adds the trailing slash and defaults to ad4m-web-executor/', () => {
    expect(assetBase().href).toBe(new URL('ad4m-web-executor/', document.baseURI).href);
    expect(assetBase({ assetBaseUrl: '/static/adam' }).href).toBe(new URL('/static/adam/', document.baseURI).href);
  });

  it('refuses a cross-origin assetBaseUrl: a module Worker must be same-origin', async () => {
    expect(() => assetBase({ assetBaseUrl: 'https://cdn.example/adam' })).toThrow(/same origin/);
    const core = new Ad4mConnect(options({ assetBaseUrl: 'https://cdn.example/adam' }));
    await expect(core.connectInBrowser()).rejects.toThrow(/same origin/);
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
      const url = resolveSeedUrl();
      expect(url?.href).toBe(new URL('ad4m-web-executor/mainnet_seed.json', document.baseURI).href);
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
      await expect(core.connectInBrowser()).rejects.toThrow(/seed fetch failed.*404/);
      expect(startTabExecutor).not.toHaveBeenCalled();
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
});
