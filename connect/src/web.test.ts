import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest';
import Ad4mConnect from './core';
import Ad4mConnectUI, { Ad4mConnectElement } from './web';
import { setLocal } from './utils';
import { writeIceServers } from './browserExecutor';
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

  it('a follower before authentication can take over a frozen leader and copy diagnostics', async () => {
    const { core } = lockedAfterReload();
    vi.spyOn(core, 'browserStatus').mockResolvedValue({
      mode: 'browser', leader: false, leaderInfo: { id: 'l', unresponsive: true },
    } as any);
    const takeover = vi.spyOn(core, 'takeoverBrowserTab').mockImplementation(() => {});
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    expect(core.authState).not.toBe('authenticated');
    (core as any).browserTab = { ...(core as any).browserTab, role: 'follower' };
    ui.modalOpen = true;
    await ui.refreshAdamStatus();
    await element.updateComplete;

    const panel = element.renderRoot.querySelector('adam-status') as any;
    expect(panel).toBeTruthy();
    await panel.updateComplete;
    const btn = panel.renderRoot.querySelector('[data-testid="adam-takeover"]') as HTMLButtonElement;
    expect(btn).toBeTruthy();
    expect(panel.renderRoot.querySelector('[data-testid="adam-copy"]')).toBeTruthy();
    btn.click();
    expect(takeover).toHaveBeenCalledOnce();
  });
  it('a fresh follower whose status never settles still offers take-over from its own role', async () => {
    const { core } = lockedAfterReload();
    // A frozen leader never answers: the status snapshot stays pending.
    vi.spyOn(core, 'browserStatus').mockReturnValue(new Promise(() => {}) as any);
    const takeover = vi.spyOn(core, 'takeoverBrowserTab').mockImplementation(() => {});
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    (core as any).browserTab = { ...(core as any).browserTab, role: 'follower' };
    ui.modalOpen = true;
    void ui.refreshAdamStatus();
    ui.requestUpdate();
    await element.updateComplete;

    expect(ui.adamStatus).toBeNull();
    const panel = element.renderRoot.querySelector('adam-status') as any;
    expect(panel).toBeTruthy();
    await panel.updateComplete;
    const btn = panel.renderRoot.querySelector('[data-testid="adam-takeover"]') as HTMLButtonElement;
    expect(btn).toBeTruthy();
    btn.click();
    expect(takeover).toHaveBeenCalledOnce();
  });
  it('take-over follows the local role even when a stale snapshot still says leader, and a role change re-renders on its own', async () => {
    const { core } = lockedAfterReload();
    // Stale snapshot from when this tab led; the frozen leader never answers a fresh read.
    vi.spyOn(core, 'browserStatus').mockReturnValue(new Promise(() => {}) as any);
    const takeover = vi.spyOn(core, 'takeoverBrowserTab').mockImplementation(() => {});
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    ui.modalOpen = true;
    ui.adamStatus = { mode: 'browser', leader: true } as any;
    (core as any).browserTab = { ...(core as any).browserTab, role: 'leader' };
    await element.updateComplete;
    let panel = element.renderRoot.querySelector('adam-status') as any;
    await panel.updateComplete;
    expect(panel.renderRoot.querySelector('[data-testid="adam-takeover"]')).toBeNull();

    // This tab becomes a follower. No manual render: the event alone must update the view.
    (core as any).browserTab = { ...(core as any).browserTab, role: 'follower' };
    core.dispatchEvent(new CustomEvent('browserrolechange', { detail: 'follower' }));
    await element.updateComplete;
    panel = element.renderRoot.querySelector('adam-status') as any;
    await panel.updateComplete;
    expect(ui.adamStatus.leader).toBe(true);
    const btn = panel.renderRoot.querySelector('[data-testid="adam-takeover"]') as HTMLButtonElement;
    expect(btn).toBeTruthy();
    btn.click();
    expect(takeover).toHaveBeenCalledOnce();
  });
  it('a status refresh pending at detach does not block refreshes after reattach', async () => {
    const { core } = lockedAfterReload();
    let resolveRead: (v: any) => void = () => {};
    const status = vi.spyOn(core, 'browserStatus').mockImplementation(
      () => new Promise((r) => { resolveRead = r; }) as any,
    );
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    await vi.waitFor(() => expect(ui.adamStatusRefreshing).toBe(true));
    const before = status.mock.calls.length;
    void ui.refreshAdamStatus(); // queued behind the read in flight
    resolveRead({ mode: 'browser', leader: true });
    // The read finished with one queued: a trailing read is scheduled.
    await vi.waitFor(() => expect(ui.adamStatusDelay).not.toBeUndefined());

    element.remove();
    expect(ui.adamStatusDelay).toBeUndefined();
    expect(ui.adamStatusQueued).toBe(false);

    document.body.appendChild(element);
    const afterReattach = status.mock.calls.length;
    // A later status event reads at once instead of only queueing.
    core.dispatchEvent(new CustomEvent('browserleaderchange'));
    await vi.waitFor(() => expect(status.mock.calls.length).toBeGreaterThan(afterReattach));
    expect(afterReattach).toBeGreaterThanOrEqual(before);
    resolveRead({ mode: 'browser', leader: false });
    await vi.waitFor(() => expect(ui.adamStatus.leader).toBe(false));
  });

  it('a status read that finishes after detach schedules no trailing read', async () => {
    const { core } = lockedAfterReload();
    let resolveRead: (v: any) => void = () => {};
    const status = vi.spyOn(core, 'browserStatus').mockImplementation(
      () => new Promise((r) => { resolveRead = r; }) as any,
    );
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    await vi.waitFor(() => expect(ui.adamStatusRefreshing).toBe(true));
    void ui.refreshAdamStatus(); // queued
    element.remove();
    const calls = status.mock.calls.length;
    resolveRead({ mode: 'browser', leader: true });
    await vi.waitFor(() => expect(ui.adamStatusRefreshing).toBe(false));
    expect(ui.adamStatusDelay).toBeUndefined();
    expect(ui.adamStatusQueued).toBe(false);
    expect(status.mock.calls.length).toBe(calls);
    element = undefined;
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

describe('<ad4m-connect> the connected dialog', () => {
  let element: Ad4mConnectElement | undefined;

  beforeEach(() => localStorage.clear());
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  /** A node connection: the settings button opens the connected view. */
  const nodeCore = () => {
    const core = new Ad4mConnect(options);
    element = Ad4mConnectUI(core);
    return { core, ui: element as any };
  };

  /** A connected in-tab executor whose status the dialog reads. */
  const browserCore = () => {
    localStorage.setItem('ad4m-mode', 'browser');
    const core = new Ad4mConnect(options);
    vi.spyOn(core, 'connectInBrowser').mockImplementation(async () => {
      core.browserTab = {
        role: 'leader',
        close: vi.fn(),
        call: vi.fn(async (name: string) => (name === 'storage.status' ? { backend: 'opfs' } : undefined)),
      } as any;
      core.browserAgent = { initialized: true, did: 'did:key:z1' };
      return {} as any;
    });
    vi.spyOn(core, 'browserStatus').mockResolvedValue({ mode: 'browser', leader: true } as any);
    return core;
  };

  it('shows the connected view in a modal of its own, without the big logo header', async () => {
    const { ui } = nodeCore();
    await ui.openSettings();
    await element!.updateComplete;

    expect(ui.currentView).toBe('current-state');
    const modal = element!.renderRoot.querySelector('.modal')!;
    expect(modal.classList.contains('connected')).toBe(true);
    expect(element!.renderRoot.querySelector('.modal-header')).toBeNull();
    const view = element!.renderRoot.querySelector('current-state') as any;
    expect(view).toBeTruthy();
    expect(view.inBrowser).toBe(false);
  });

  it('hands the ADAM status to the connected view instead of stacking it below', async () => {
    const core = browserCore();
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());
    await ui.openSettings();
    await element.updateComplete;

    const view = element.renderRoot.querySelector('current-state') as any;
    expect(view.inBrowser).toBe(true);
    expect(view.adamStatus).toEqual({ mode: 'browser', leader: true });
    // The panel lives in the view's Status tab, not beside the view.
    expect(element.renderRoot.querySelector('adam-status')).toBeNull();
  });

  it('leaves the Calls field empty when nothing sets ICE servers', async () => {
    const { ui } = nodeCore();
    expect(ui.iceServersJson).toBe('');

    writeIceServers([{ urls: ['turn:turn.example'] }]);
    expect(JSON.parse(ui.iceServersJson)).toEqual([{ urls: ['turn:turn.example'] }]);
  });

  it('fills the Calls field with the app\'s ICE servers when it sets any', async () => {
    const core = new Ad4mConnect({
      ...options,
      webExecutor: { config: { iceServers: [{ urls: ['stun:stun.example'] }] } },
    });
    element = Ad4mConnectUI(core);
    expect(JSON.parse((element as any).iceServersJson)).toEqual([{ urls: ['stun:stun.example'] }]);
  });

  it('asks the browser to keep the data, and reports what it answered', async () => {
    const core = browserCore();
    const persist = vi.spyOn(core, 'persistBrowserStorage').mockResolvedValue(true);
    element = Ad4mConnectUI(core);
    const ui = element as any;
    await vi.waitFor(() => expect(core.connectInBrowser).toHaveBeenCalled());

    await ui.persistStorage();
    expect(persist).toHaveBeenCalled();
    expect(ui.persistState).toBe('granted');

    persist.mockResolvedValue(false);
    await ui.persistStorage();
    expect(ui.persistState).toBe('denied');
  });
});
