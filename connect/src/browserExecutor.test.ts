import { describe, it, expect, beforeEach, vi } from 'vitest';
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
import { assetBase } from './browserExecutor';
import { getLocal } from './utils';

const options = (webExecutor: object = {}) => ({
  appInfo: { name: 'Test', description: '', url: 'http://localhost:3000' },
  capabilities: [],
  webExecutor: { load: async () => ({ startTabExecutor }), ...webExecutor },
});

const status = (obj: object) => new AgentStatus(obj);

describe('Run ADAM in this browser', () => {
  beforeEach(() => {
    localStorage.clear();
    vi.clearAllMocks();
    tab.role = 'leader';
    tab.call.mockImplementation(async (name: string) =>
      name === 'storage.status' ? { backend: 'opfs', persistent: false, skipped: [] } : undefined);
  });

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
    expect(await core.browserStorage()).toEqual({ backend: 'opfs', persistent: false, role: 'leader' });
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
    expect(assetBase({ assetBaseUrl: 'https://cdn.example/adam' }).href).toBe('https://cdn.example/adam/');
  });
});
