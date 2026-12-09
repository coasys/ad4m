import { describe, it, expect, beforeEach, afterEach, vi } from 'vitest';
import './CurrentState';
import type { CurrentState } from './CurrentState';
import type { BrowserStatus, BrowserStorage } from '../../browserExecutor';
import { getLocal, setLocal } from '../../utils';

const DID = 'did:key:z6MkpTHR8VNsBxYAAWHut2Geadd9jSwuBV8xRoAnwWsdvktH';

const storage = (over: Partial<BrowserStorage> = {}): BrowserStorage => ({
  backend: 'opfs',
  persistent: false,
  role: 'leader',
  filesSaved: true,
  ...over,
});

const status = (over: Partial<BrowserStatus> = {}): BrowserStatus => ({
  mode: 'browser',
  leader: true,
  leaderInfo: null,
  buildMismatch: false,
  phase: 'done',
  agent: { initialized: true, unlocked: true, did: DID },
  executor: { version: '0.13.1', commit: 'abc1234', languages: [] },
  perspectives: [],
  storage: storage(),
  storageUsage: 1024,
  ...over,
});

let element: CurrentState | undefined;

/** A connected dialog with the given state, rendered and ready to query. */
async function mount(props: Partial<CurrentState> = {}): Promise<CurrentState> {
  const el = document.createElement('current-state') as CurrentState;
  Object.assign(el, props);
  document.body.append(el);
  await el.updateComplete;
  return el;
}

const query = (el: CurrentState, selector: string) => el.renderRoot.querySelector<HTMLElement>(selector);
const tab = (el: CurrentState, id: string) => query(el, `[data-testid="tab-${id}"]`) as HTMLButtonElement;
const panel = (el: CurrentState, id: string) => query(el, `#panel-${id}`) as HTMLElement;
const isActive = (el: CurrentState, id: string) => !panel(el, id).hasAttribute('hidden');

/** Press a key on the tab bar, as a keyboard user would. */
async function press(el: CurrentState, key: string) {
  query(el, '[role="tablist"]')!.dispatchEvent(new KeyboardEvent('keydown', { key, bubbles: true }));
  await el.updateComplete;
  // The focus moves once the bar has re-rendered.
  await new Promise((resolve) => setTimeout(resolve, 0));
}

describe('<current-state> tabs', () => {
  beforeEach(() => localStorage.clear());
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  it('browser mode has Status, AI, Calls and Advanced, with Status showing This Browser and the ADAM status', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', did: DID, adamStatus: status() });

    const tabs = [...element.renderRoot.querySelectorAll('[role="tab"]')];
    expect(tabs.map((t) => t.textContent?.trim())).toEqual(['Status', 'AI', 'Calls', 'Advanced']);
    expect(tabs[0].getAttribute('aria-selected')).toBe('true');
    expect(tabs[0].getAttribute('aria-controls')).toBe('panel-status');
    expect(tabs[1].getAttribute('aria-selected')).toBe('false');
    expect(tabs[1].getAttribute('tabindex')).toBe('-1');

    expect(isActive(element, 'status')).toBe(true);
    expect(isActive(element, 'ai')).toBe(false);
    expect(isActive(element, 'calls')).toBe(false);
    expect(isActive(element, 'advanced')).toBe(false);

    expect(panel(element, 'status').getAttribute('role')).toBe('tabpanel');
    expect(panel(element, 'status').getAttribute('aria-labelledby')).toBe('tab-status');
    expect(query(element, '[data-testid="this-browser"]')).toBeTruthy();
    expect(query(element, 'adam-status')).toBeTruthy();
    // The status panel is the read-only one: the actions live in Advanced alone.
    expect(panel(element, 'status').querySelector('[data-testid="adam-copy"]')).toBeNull();
    expect(panel(element, 'status').querySelector('[data-testid="adam-takeover"]')).toBeNull();
    expect(panel(element, 'advanced').querySelector('[data-testid="adam-copy"]')).toBeTruthy();
  });

  it('a click shows the panel and the dialog that opens next starts on that tab', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated' });

    tab(element, 'ai').click();
    await element.updateComplete;
    expect(isActive(element, 'ai')).toBe(true);
    expect(isActive(element, 'status')).toBe(false);
    expect(tab(element, 'ai').getAttribute('aria-selected')).toBe('true');
    expect(getLocal('ad4m-connect-tab')).toBe('ai');

    element.remove();
    element = await mount({ inBrowser: true, authState: 'authenticated' });
    expect(isActive(element, 'ai')).toBe(true);
  });

  it('arrow keys, Home and End move along the tab bar and activate what they land on', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated' });

    await press(element, 'ArrowRight');
    expect(isActive(element, 'ai')).toBe(true);
    expect(element.renderRoot.activeElement?.id).toBe('tab-ai');

    await press(element, 'End');
    expect(isActive(element, 'advanced')).toBe(true);

    await press(element, 'ArrowRight');
    expect(isActive(element, 'status')).toBe(true);

    await press(element, 'ArrowLeft');
    expect(isActive(element, 'advanced')).toBe(true);

    await press(element, 'Home');
    expect(isActive(element, 'status')).toBe(true);
  });

  it('a native node shows its connection details alone, without a tab bar', async () => {
    element = await mount({ inBrowser: false, url: 'http://localhost:12000', port: 12000, authState: 'authenticated' });

    expect(query(element, '[role="tablist"]')).toBeNull();
    expect(query(element, '[role="tabpanel"]')).toBeNull();
    expect(query(element, '[data-testid="node"]')?.textContent).toContain('Local Node');
    expect(query(element, '[data-testid="calls"]')).toBeNull();
    expect(query(element, '[data-testid="advanced"]')).toBeNull();
    expect(query(element, 'ai-section')).toBeNull();
    expect(query(element, 'adam-status')).toBeNull();
  });

  it('a remembered tab that does not apply here falls back to Status', async () => {
    setLocal('ad4m-connect-tab', 'calls');
    element = await mount({ inBrowser: false, url: 'http://localhost:12000', authState: 'authenticated' });

    expect(query(element, '[data-testid="node"]')).toBeTruthy();
    expect(query(element, '[role="tablist"]')).toBeNull();
  });
});

describe('<current-state> header', () => {
  beforeEach(() => localStorage.clear());
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  it('shows the agent short, its lock state, and disconnects from a small button', async () => {
    element = await mount({ inBrowser: true, authState: 'locked', did: DID });

    expect(query(element, '[data-testid="header-did"]')?.textContent).toBe(`${DID.slice(0, 16)}…${DID.slice(-6)}`);
    expect(query(element, '[data-testid="header-did"]')?.getAttribute('title')).toBe(DID);
    expect(query(element, '[data-testid="header-badge"]')?.textContent?.trim()).toBe('locked');

    const disconnected: string[] = [];
    element.addEventListener('disconnect', () => disconnected.push('disconnect'));
    query(element, '[data-testid="header-disconnect"]')!.click();
    expect(disconnected).toEqual(['disconnect']);
  });

  it('says unlocked once the agent is', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', did: DID });
    expect(query(element, '[data-testid="header-badge"]')?.textContent?.trim()).toBe('unlocked');
  });
});

describe('<current-state> Calls', () => {
  beforeEach(() => localStorage.clear());
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  it('shows an empty field with a placeholder when no ICE servers are set', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', iceServers: '' });
    tab(element, 'calls').click();
    await element.updateComplete;

    const field = query(element, '#ice-servers') as HTMLTextAreaElement;
    expect(field.value).toBe('');
    expect(field.placeholder).toContain('turn:');
  });

  it('saves what was typed and reports JSON that does not parse', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', iceServers: '' });
    tab(element, 'calls').click();
    await element.updateComplete;

    const field = query(element, '#ice-servers') as HTMLTextAreaElement;
    const saved: unknown[] = [];
    element.addEventListener('save-ice-servers', (e) => saved.push((e as CustomEvent).detail));

    field.value = 'not json';
    (query(element, '[data-testid="calls"] button') as HTMLButtonElement).click();
    await element.updateComplete;
    expect(query(element, '[data-testid="ice-servers-error"]')?.textContent).toMatch(/Invalid JSON/);
    expect(saved).toEqual([]);

    // A malformed entry holding a credential: the parser's own message may quote it back.
    field.value = '[{"urls": ["turn:t.example"], "credential": "sentinel-secret-9", ]';
    (query(element, '[data-testid="calls"] button') as HTMLButtonElement).click();
    await element.updateComplete;
    const shown = query(element, '[data-testid="ice-servers-error"]')?.textContent ?? '';
    expect(shown).toMatch(/Invalid JSON/);
    expect(shown).not.toContain('sentinel-secret-9');
    expect(shown).not.toContain('credential');
    expect(saved).toEqual([]);

    field.value = '[{"urls": ["turn:turn.example"]}]';
    (query(element, '[data-testid="calls"] button') as HTMLButtonElement).click();
    await element.updateComplete;
    expect(saved).toEqual([[{ urls: ['turn:turn.example'] }]]);
    expect(query(element, '[data-testid="ice-servers-error"]')).toBeNull();
  });

  it('shows the effective ICE servers — the app default — with credentials masked', async () => {
    const iceServers = JSON.stringify([
      { urls: ['stun:stun.example:3478', 'turn:turn.example:3478'], username: 'u', credential: 'topsecret' },
    ]);
    element = await mount({ inBrowser: true, authState: 'authenticated', iceServers, iceServersSource: 'default' });
    tab(element, 'calls').click();
    await element.updateComplete;

    expect(query(element, '[data-testid="ice-source"]')?.textContent).toContain("app's configured list");
    const shown = query(element, '[data-testid="ice-effective"]')?.textContent ?? '';
    expect(shown).toContain('turn:turn.example:3478');
    expect(shown).toContain('"credential": "***"');
    expect(shown).not.toContain('topsecret');
    // With servers configured the probe is offered.
    expect((query(element, '[data-testid="ice-probe"]') as HTMLButtonElement).disabled).toBe(false);
  });

  it('names the browser setting the list in effect when it overrides the default', async () => {
    element = await mount({
      inBrowser: true, authState: 'authenticated',
      iceServers: '[{"urls": ["stun:mine:3478"]}]', iceServersSource: 'override',
    });
    tab(element, 'calls').click();
    await element.updateComplete;

    expect(query(element, '[data-testid="ice-source"]')?.textContent).toContain("browser's setting");
  });

  it('says when nothing is configured and cannot probe then', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', iceServers: '', iceServersSource: 'none' });
    tab(element, 'calls').click();
    await element.updateComplete;

    expect(query(element, '[data-testid="ice-source"]')?.textContent?.trim()).toBe('none');
    expect(query(element, '[data-testid="ice-empty"]')).toBeTruthy();
    expect((query(element, '[data-testid="ice-probe"]') as HTMLButtonElement).disabled).toBe(true);
  });

  it('refuses to probe an invalid default list: the error shows and no RTCPeerConnection is created', async () => {
    const ctor = vi.fn();
    vi.stubGlobal('RTCPeerConnection', ctor);
    try {
      element = await mount({
        inBrowser: true, authState: 'authenticated',
        iceServers: JSON.stringify([{ urls: ['turn:turn.example:3478'], secret: '' }]),
        iceServersSource: 'default',
      });
      tab(element, 'calls').click();
      await element.updateComplete;
      (query(element, '[data-testid="ice-probe"]') as HTMLButtonElement).click();
      await vi.waitFor(() => {
        expect(query(element!, '[data-testid="ice-servers-error"]')?.textContent).toContain('must not be empty');
      });
      expect(ctor).not.toHaveBeenCalled();
    } finally {
      vi.unstubAllGlobals();
    }
  });
});

describe('<current-state> Advanced', () => {
  beforeEach(() => localStorage.clear());
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  it('asks the browser to keep the data, and says so when it is kept already', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', browserStorage: storage() });
    tab(element, 'advanced').click();
    await element.updateComplete;

    const asked: string[] = [];
    element.addEventListener('persist-storage', () => asked.push('persist-storage'));
    const button = query(element, '[data-testid="persist-storage"]') as HTMLButtonElement;
    expect(button.textContent?.trim()).toBe('Keep this data');
    button.click();
    expect(asked).toEqual(['persist-storage']);

    element.browserStorage = storage({ persistent: true });
    await element.updateComplete;
    expect(query(element, '[data-testid="persist-storage"]')?.textContent?.trim()).toBe('Data is kept');
    expect((query(element, '[data-testid="persist-storage"]') as HTMLButtonElement).disabled).toBe(true);
  });

  it('reports what the browser answered to keeping the data', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', browserStorage: storage(), persistState: 'denied' });
    tab(element, 'advanced').click();
    await element.updateComplete;
    expect(query(element, '[data-testid="persist-denied"]')).toBeTruthy();

    element.persistState = 'granted';
    await element.updateComplete;
    expect(query(element, '[data-testid="persist-granted"]')).toBeTruthy();
  });

  it('offers to run ADAM in this tab only while this tab follows another', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', adamStatus: status({ leader: false }) });
    tab(element, 'advanced').click();
    await element.updateComplete;

    const taken: string[] = [];
    element.addEventListener('takeover', () => taken.push('takeover'));
    query(element, '[data-testid="adam-takeover"]')!.click();
    expect(taken).toEqual(['takeover']);

    element.adamStatus = status({ leader: true });
    await element.updateComplete;
    expect(query(element, '[data-testid="adam-takeover"]')).toBeNull();
  });

  it('copies diagnostics and shows what the copy did', async () => {
    element = await mount({ inBrowser: true, authState: 'authenticated', adamStatus: status() });
    tab(element, 'advanced').click();
    await element.updateComplete;

    const copied: string[] = [];
    element.addEventListener('copy', () => copied.push('copy'));
    query(element, '[data-testid="adam-copy"]')!.click();
    expect(copied).toEqual(['copy']);
    expect(query(element, '[data-testid="adam-copy"]')?.textContent?.trim()).toBe('Copy diagnostics');

    element.adamCopyState = 'copied';
    await element.updateComplete;
    expect(query(element, '[data-testid="adam-copy"]')?.textContent?.trim()).toBe('Copied');
  });
});
