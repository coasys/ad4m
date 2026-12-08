import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest';
import Ad4mConnect from './core';
import Ad4mConnectUI, { Ad4mConnectElement } from './web';
import { setLocal } from './utils';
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

describe('<ad4m-connect> run in this browser', () => {
  let element: Ad4mConnectElement | undefined;

  beforeEach(() => localStorage.clear());
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  /** A reload that finds the browser choice and a locked agent: the unlock screen. */
  const lockedAfterReload = () => {
    localStorage.setItem('ad4m-mode', 'browser');
    const core = new Ad4mConnect(options);
    vi.spyOn(core, 'connectInBrowser').mockImplementation(async () => {
      core.browserTab = { role: 'leader', close: vi.fn(), call: vi.fn() } as any;
      core.browserAgent = { initialized: true, did: 'did:key:z1' };
      return {} as any;
    });
    const leave = vi.spyOn(core, 'leaveBrowser');
    return { core, leave };
  };

  it('the unlock screen has a Back to the options, which keeps the agent data', async () => {
    const { core, leave } = lockedAfterReload();
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    expect(ui.currentView).toBe('browser-agent');
    expect(ui.backTarget).toBe('connection-options');

    ui.handleBack();
    expect(leave).toHaveBeenCalled();
    expect(ui.currentView).toBe('connection-options');
    expect(core.mode).toBe('node');
  });

  it('a Worker that failed to boot shows its error on the browser screen', async () => {
    const { core } = lockedAfterReload();
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    core.dispatchEvent(new CustomEvent('browserfailed', { detail: 'could not load worker.js' }));
    expect(ui.currentView).toBe('browser-agent');
    expect(ui.browserError).toMatch(/could not load worker\.js/);
  });

  it('a failed boot keeps a reset for the Calls setting, which clears it', async () => {
    const { core } = lockedAfterReload();
    localStorage.setItem('ad4m-ice-servers', '[{"bad":1}]');
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    core.browserAgent = null as any;
    core.dispatchEvent(new CustomEvent('browserfailed', { detail: 'deserialize' }));
    await ui.updateComplete;
    const agent = ui.shadowRoot.querySelector('browser-agent');
    await agent.updateComplete;
    const button = agent.shadowRoot.querySelector('[data-testid="reset-ice-servers"]') as HTMLButtonElement;
    expect(button).not.toBeNull();
    button.click();
    expect(localStorage.getItem('ad4m-ice-servers')).toBeNull();
  });
});
