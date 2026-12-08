import { describe, it, expect } from 'vitest';
import { validateIceServers } from './iceServers';

describe('validateIceServers', () => {
  it('accepts urls as a string or array and normalizes to an array', () => {
    expect(validateIceServers([{ urls: 'stun:a:1' }, { urls: ['turn:b:1', 'turns:c:443'], username: 'u', credential: 'c' }]))
      .toEqual({ servers: [{ urls: ['stun:a:1'] }, { urls: ['turn:b:1', 'turns:c:443'], username: 'u', credential: 'c' }], error: null });
  });
  it('accepts an empty list', () => {
    expect(validateIceServers([]).error).toBeNull();
  });
  it.each([
    ['not an array', {}],
    ['null entry', [null]],
    ['no urls', [{}]],
    ['empty urls', [{ urls: [] }]],
    ['empty string urls', [{ urls: '' }]],
    ['non-string url', [{ urls: [1] }]],
    ['http url', [{ urls: ['http://x'] }]],
    ['non-string username', [{ urls: ['stun:a:1'], username: 3 }]],
    ['non-string credential', [{ urls: ['stun:a:1'], credential: {} }]],
    ['array entry', [[]]],
  ])('rejects %s', (_n, v) => {
    expect(validateIceServers(v).error).toEqual(expect.any(String));
  });
  it('names the bad entry', () => {
    expect(validateIceServers([{ urls: 'stun:a:1' }, {}]).error).toMatch(/^Entry 1/);
  });
});
