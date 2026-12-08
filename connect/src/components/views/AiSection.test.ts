import { describe, it, expect, afterEach } from 'vitest';
import './AiSection';
import type { AiSection } from './AiSection';

/** A client that answers what the tab reads on open, and a scan that found one server. */
function fakeClient(detected: unknown[] = []) {
  return {
    ai: {
      endpoints: async () => [],
      getModels: async () => [],
      getDefaultModel: async () => null,
      detectEndpoints: async () => ({ endpoints: detected, probes: [] }),
    },
  } as any;
}

const detected = {
  kind: 'OPEN_AI_COMPATIBLE',
  baseUrl: 'http://localhost:11434/v1',
  servedModels: ['llama3'],
};

let element: AiSection | undefined;

async function mount(client: unknown): Promise<AiSection> {
  const el = document.createElement('ai-section') as AiSection;
  el.client = client as any;
  document.body.append(el);
  await el.updateComplete;
  return el;
}

describe('<ai-section> layout', () => {
  afterEach(() => {
    element?.remove();
    element = undefined;
  });

  it('keeps the manual forms collapsed under "Add manually"', async () => {
    element = await mount(fakeClient());

    const toggle = element.renderRoot.querySelector<HTMLButtonElement>('[data-testid="ai-manual-toggle"]')!;
    const forms = element.renderRoot.querySelector<HTMLElement>('#ai-manual-forms')!;
    expect(toggle.textContent?.trim()).toBe('Add manually');
    expect(toggle.getAttribute('aria-expanded')).toBe('false');
    expect(toggle.getAttribute('aria-controls')).toBe('ai-manual-forms');
    expect(forms.hasAttribute('hidden')).toBe(true);
    expect(forms.querySelectorAll('form').length).toBe(2);
    expect(forms.querySelector('[data-testid="ai-transcription-url"]')).toBeTruthy();
    expect(forms.querySelector('[data-testid="ai-llm-url"]')).toBeTruthy();

    toggle.click();
    await element.updateComplete;
    expect(toggle.getAttribute('aria-expanded')).toBe('true');
    expect(forms.hasAttribute('hidden')).toBe(false);
  });

  it('lists what the scan found above the manual forms', async () => {
    element = await mount(fakeClient([detected]));

    const scan = element.renderRoot.querySelector<HTMLButtonElement>('[data-testid="ai-scan"]')!;
    scan.click();
    await new Promise((resolve) => setTimeout(resolve, 0));
    await element.updateComplete;

    const found = element.renderRoot.querySelector('[data-testid="ai-detected"]')!;
    const manual = element.renderRoot.querySelector('[data-testid="ai-manual-toggle"]')!;
    expect(found.textContent).toContain('http://localhost:11434/v1');
    expect(found.textContent).toContain('llama3');
    // The scan result comes first: it is before the manual forms in the tab.
    expect(found.compareDocumentPosition(manual) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
  });
});
