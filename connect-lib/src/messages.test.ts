import { describe, expect, it } from 'vitest';
import { isSiteMessage, originOf } from './messages';

const popup = {} as Window;
const event = (init: { origin: string; source: unknown; data: unknown }) => init as unknown as MessageEvent;

describe('messages', () => {
  it('takes a message from the popup on the auth origin only', () => {
    const data = { type: 'connected', state: 's' };
    expect(isSiteMessage(event({ origin: 'https://coasys.id', source: popup, data }), 'https://coasys.id', popup)).toBe(true);
    expect(isSiteMessage(event({ origin: 'https://evil.example', source: popup, data }), 'https://coasys.id', popup)).toBe(false);
    expect(isSiteMessage(event({ origin: 'https://coasys.id', source: {}, data }), 'https://coasys.id', popup)).toBe(false);
    expect(isSiteMessage(event({ origin: 'https://coasys.id', source: popup, data: 'text' }), 'https://coasys.id', popup)).toBe(false);
    expect(isSiteMessage(event({ origin: 'https://coasys.id', source: popup, data: null }), 'https://coasys.id', popup)).toBe(false);
  });

  it('reduces a URL to its origin', () => {
    expect(originOf('https://staging.coasys.id/connect?x=1')).toBe('https://staging.coasys.id');
    expect(originOf('http://localhost:5173')).toBe('http://localhost:5173');
    expect(() => originOf('data:text/plain,x')).toThrow('no origin');
  });
});
