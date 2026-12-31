import { describe, it, expect, afterEach, vi } from 'vitest';
import './HostBrowser';
import type { HostBrowser } from './HostBrowser';
import type { RemoteHost } from '../../types';

describe('<host-browser>', () => {
  let element: HostBrowser | undefined;

  afterEach(() => {
    element?.remove();
    element = undefined;
    vi.restoreAllMocks();
  });

  const mount = async (defaultUrl = '') => {
    element = document.createElement('host-browser');
    element.defaultUrl = defaultUrl;
    document.body.appendChild(element);
    await element.updateComplete;
    return element;
  };

  it('asks no host list from the network and connects to the URL entered', async () => {
    const fetchSpy = vi.spyOn(globalThis, 'fetch');
    const browser = await mount('wss://hosted.example:12001');
    const selected = new Promise<RemoteHost>((resolve) =>
      browser.addEventListener('select-host', (e) => resolve((e as CustomEvent).detail.host)),
    );

    browser.shadowRoot!.querySelector<HTMLButtonElement>('.manual-entry button')!.click();

    const host = await selected;
    expect(host.url).toBe('https://hosted.example:12001');
    expect(host.name).toBe('hosted.example');
    expect(browser.shadowRoot!.querySelector('.host-list')).toBeNull();
    expect(fetchSpy).not.toHaveBeenCalled();
  });

  it('shows the error of a failed connection above the URL entry', async () => {
    const browser = await mount();
    browser.error = 'Server is reachable but does not appear to be an AD4M executor';
    await browser.updateComplete;
    expect(browser.shadowRoot!.textContent).toContain('does not appear to be an AD4M executor');
  });
});
