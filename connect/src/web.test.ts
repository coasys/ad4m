import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest';
import Ad4mConnect from './core';
import Ad4mConnectUI, { Ad4mConnectElement } from './web';
import { getLocal, setLocal } from './utils';
import type { RemoteHost } from './types';

const options = {
  appInfo: { name: 'Test App', description: 'A test application', url: 'http://localhost:3000', iconPath: '/icon.png' },
  capabilities: [{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }],
};

const host: RemoteHost = {
  id: 'host-1',
  name: 'Hosted node',
  profilePicUrl: '',
  location: '',
  url: 'https://hosted.example',
  rates: [],
  aiModels: [],
};

/** A core whose stored session fails to connect at load, as when its node is restarting. */
const unreachableAtLoad = () => {
  setLocal('ad4m-token', 'saved-jwt');
  const core = new Ad4mConnect(options);
  vi.spyOn(core, 'connect').mockRejectedValue(new Error('ECONNREFUSED'));
  const startCreditSubscription = vi.spyOn(core, 'startCreditSubscription').mockImplementation(() => {});
  return { core, startCreditSubscription };
};

describe('<ad4m-connect> stored session', () => {
  let element: Ad4mConnectElement | undefined;

  beforeEach(() => {
    localStorage.clear();
  });

  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  it('starts credit tracking when the background retry reaches a hosted node', async () => {
    const { core, startCreditSubscription } = unreachableAtLoad();
    vi.spyOn(core, 'connectWhenReachable').mockImplementation(async () => {
      core.connectedHost = host;
      return {} as any;
    });

    element = Ad4mConnectUI(core);

    await vi.waitFor(() => expect(startCreditSubscription).toHaveBeenCalled());
    expect((element as any).selectedHost).toBe(host);
  });

  it('stops the background retry when the element is removed', async () => {
    const { core } = unreachableAtLoad();
    let signal: AbortSignal | undefined;
    const retry = vi.spyOn(core, 'connectWhenReachable').mockImplementation(async (opts) => {
      signal = opts?.signal;
      return new Promise(() => {});
    });

    element = Ad4mConnectUI(core);
    await vi.waitFor(() => expect(retry).toHaveBeenCalled());
    expect(signal?.aborted).toBe(false);

    element.remove();
    element = undefined;
    expect(signal?.aborted).toBe(true);
  });

  it('starts no credit tracking when the background retry gives up', async () => {
    const { core, startCreditSubscription } = unreachableAtLoad();
    core.connectedHost = host;
    const retry = vi.spyOn(core, 'connectWhenReachable').mockResolvedValue(undefined);

    element = Ad4mConnectUI(core);

    await vi.waitFor(() => expect(retry).toHaveBeenCalled());
    await retry.mock.results[0].value;
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(startCreditSubscription).not.toHaveBeenCalled();
  });
});

describe('<ad4m-connect> with a remoteUrl', () => {
  const remoteUrl = 'https://executor.example';
  let element: Ad4mConnectElement | undefined;

  /** `/api/v1/health` answers as an AD4M executor does, or the request fails. */
  const executorHealth = (reachable: boolean) =>
    vi.stubGlobal('fetch', vi.fn(async () => {
      if (!reachable) throw new TypeError('Failed to fetch');
      return new Response(JSON.stringify({ status: 'ok' }));
    }));

  /** A core whose answers about the executor are given here; its own RPC reads are in core.test.ts. */
  const coreFor = (opts: { remoteUrl?: string }, multiUser = true) => {
    const core = new Ad4mConnect({ ...options, ...opts });
    vi.spyOn(core, 'isValidAd4mAPI').mockResolvedValue(true);
    vi.spyOn(core, 'isMultiUser').mockResolvedValue(multiUser);
    return core;
  };

  const view = (name: string) => element!.shadowRoot!.querySelector(name);
  const shows = (name: string) => vi.waitFor(() => expect(view(name)).not.toBeNull());

  beforeEach(() => {
    localStorage.clear();
  });

  afterEach(() => {
    element?.remove();
    element = undefined;
    vi.unstubAllGlobals();
  });

  it('opens on sign-in for that executor when there is no stored token', async () => {
    executorHealth(true);
    const core = coreFor({ remoteUrl });

    element = Ad4mConnectUI(core);

    await shows('remote-authentication');
    expect(core.url).toBe(remoteUrl);
    // The login stores the URL, not the form.
    expect(getLocal('ad4m-url')).toBeNull();
  });

  it.each([
    'wss://executor.example/api/v1/ws',
    'https://executor.example/',
  ])('asks the executor\'s own /api/v1/health when remoteUrl is %s', async (given) => {
    executorHealth(true);
    const core = coreFor({ remoteUrl: given });

    element = Ad4mConnectUI(core);

    await shows('remote-authentication');
    expect(fetch).toHaveBeenCalledWith('https://executor.example/api/v1/health', expect.anything());
  });

  it('uses the page\'s own origin when the executor answers there', async () => {
    executorHealth(true);
    const core = coreFor({});
    vi.spyOn(core, 'connect').mockResolvedValue({} as any);
    element = Ad4mConnectUI(core);
    await shows('connection-options');

    await (element as any).connectLocalNode();

    const { origin } = window.location;
    expect(fetch).toHaveBeenCalledWith(`${origin}/api/v1/health`, expect.anything());
    expect(core.url).toBe(origin);
    expect(getLocal('ad4m-url')).toBe(origin);
  });

  it.each([
    ['is unreachable', false, true],
    ['is not multi-user', true, false],
  ])('opens on the connection options when the executor %s', async (_, reachable, multiUser) => {
    executorHealth(reachable);
    vi.spyOn(console, 'error').mockImplementation(() => {});

    element = Ad4mConnectUI(coreFor({ remoteUrl }, multiUser));

    await shows('connection-options');
    expect(view('remote-authentication')).toBeNull();
    expect(getLocal('ad4m-url')).toBeNull();
  });

  it('opens on the connection options without a remoteUrl', async () => {
    executorHealth(true);

    element = Ad4mConnectUI(coreFor({}));

    await shows('connection-options');
    expect(view('remote-authentication')).toBeNull();
  });

  const rpcError = (status: number, body: string) => Object.assign(new Error(body), { name: 'RpcError', status, body });

  /** `connect()` as far as the auth read: a client whose `agent.status` fails with `error`, read by the real core. */
  const authFailsWith = (core: Ad4mConnect, error: Error) =>
    vi.spyOn(core, 'connect').mockImplementation(async () => {
      core.ad4mClient = {
        agent: { status: () => Promise.reject(error), isLocked: async () => false },
        close: () => {},
      } as any;
      await core.checkAuth();
      return core.ad4mClient!;
    });

  /** A stored session on `url`, the hosted node `host`. */
  const storedSession = (url: string) => {
    setLocal('ad4m-token', 'saved-jwt');
    setLocal('ad4m-url', url);
    setLocal('ad4m-last-host', JSON.stringify(host));
  };

  const quiet = () => {
    vi.spyOn(console, 'error').mockImplementation(() => {});
    vi.spyOn(console, 'warn').mockImplementation(() => {});
  };

  it('stays on the old executor when a failure keeps the stored token', async () => {
    executorHealth(true);
    quiet();
    storedSession(host.url);
    const core = coreFor({ remoteUrl });
    authFailsWith(core, rpcError(503, 'conductor not ready'));

    element = Ad4mConnectUI(core);

    await shows('connection-options');
    expect(core.token).toBe('saved-jwt');
    // The connection options ask the local node whether it runs; nothing asks `remoteUrl`.
    expect(fetch).not.toHaveBeenCalledWith(`${remoteUrl}/api/v1/health`, expect.anything());
    expect(core.url).toBe(host.url);
    expect(getLocal('ad4m-url')).toBe(host.url);
    expect(view('remote-authentication')).toBeNull();
  });

  it('opens on sign-in for that executor when it refuses the stored token, without the old host', async () => {
    executorHealth(true);
    quiet();
    storedSession(host.url);
    const core = coreFor({ remoteUrl });
    authFailsWith(core, rpcError(401, 'ExpiredSignature'));

    element = Ad4mConnectUI(core);

    await shows('remote-authentication');
    expect(core.token).toBe('');
    expect(core.url).toBe(remoteUrl);
    expect((view('remote-authentication') as any).host).toBeNull();
    expect(core.connectedHost).toBeNull();
    expect(getLocal('ad4m-last-host')).toBeNull();
  });

  it('keeps the hosted node when remoteUrl is the same executor', async () => {
    executorHealth(true);
    quiet();
    storedSession(host.url);
    const core = coreFor({ remoteUrl: 'wss://hosted.example/api/v1/ws' });
    authFailsWith(core, rpcError(401, 'ExpiredSignature'));

    element = Ad4mConnectUI(core);

    await shows('remote-authentication');
    expect((view('remote-authentication') as any).host).toEqual(core.connectedHost);
    expect(core.connectedHost?.id).toBe(host.id);
  });

  it('leaves an explicit Local Node choice alone, also when the first probe answers late', async () => {
    quiet();
    let answerRemote!: () => void;
    const remoteAnswers = new Promise<void>((resolve) => { answerRemote = resolve; });
    vi.stubGlobal('fetch', vi.fn(async (input: string) => {
      if (input.startsWith(remoteUrl)) await remoteAnswers;
      return new Response(JSON.stringify({ status: 'ok' }));
    }));
    const core = coreFor({ remoteUrl });
    authFailsWith(core, rpcError(401, 'no session'));
    const showStart = vi.spyOn(Ad4mConnectElement.prototype as any, 'showStart');
    element = Ad4mConnectUI(core);
    await element.updateComplete;

    await (element as any).connectLocalNode();
    await shows('local-authentication');
    answerRemote();
    // The start's probe has answered and `showStart` has acted on it (or not).
    await showStart.mock.results[0].value;
    showStart.mockRestore();

    expect(core.token).toBe('');
    expect(view('local-authentication')).not.toBeNull();
    expect(view('remote-authentication')).toBeNull();
    expect(core.url).toBe(window.location.origin);
    // One probe, the one from the start: the failed local handshake began no other.
    expect(core.isMultiUser).toHaveBeenCalledTimes(1);
  });

  it('connects with the stored token and shows no form', async () => {
    executorHealth(true);
    setLocal('ad4m-token', 'saved-jwt');
    const core = coreFor({ remoteUrl });
    const connect = vi.spyOn(core, 'connect').mockResolvedValue({} as any);

    element = Ad4mConnectUI(core);
    await element.updateComplete;

    expect(connect).toHaveBeenCalled();
    expect(element.modalOpen).toBe(false);
    expect(view('remote-authentication')).toBeNull();
    expect(core.url).not.toBe(remoteUrl);
  });
});
