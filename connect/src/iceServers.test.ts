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
    ['empty secret', [{ urls: 'turn:r.example:3478', secret: '' }]],
    ['numeric secret', [{ urls: 'turn:r.example:3478', secret: 123 }]],
    ['port too big', [{ urls: 'turn:relay.example:99999' }]],
    ['port zero', [{ urls: 'turn:relay.example:0' }]],
    ['bad transport', [{ urls: 'turn:relay.example:3478?transport=invalid' }]],
    ['stun query', [{ urls: 'stun:a.example?transport=udp' }]],
    ['extra query', [{ urls: 'turn:a.example?transport=udp&x=1' }]],
    ['empty host', [{ urls: 'turn:' }]],
    ['host with slash', [{ urls: 'turn:a/b' }]],
    ['unbracketed ipv6', [{ urls: 'turn:::1' }]],
  ])('rejects %s', (_n, v) => {
    expect(validateIceServers(v).error).toEqual(expect.any(String));
  });
  it('names the bad entry', () => {
    expect(validateIceServers([{ urls: 'stun:a:1' }, {}]).error).toMatch(/^Entry 1/);
  });
  it('accepts valid ports, transports, IPv6 and a string/null secret', () => {
    for (const u of ['turn:r.example', 'turn:r.example:65535', 'turns:r.example:443?transport=tcp', 'turn:r.example?transport=UDP', 'turn:[2001:db8::1]:3478', 'stun:[::1]', 'stun:1.2.3.4:1']) {
      expect(validateIceServers([{ urls: u }]).error, u).toBeNull();
    }
    expect(validateIceServers([{ urls: 'turn:a:1', secret: 's' }, { urls: 'turn:a:1', secret: null }]).error).toBeNull();
  });
  it('does not echo raw values in errors', () => {
    const r = validateIceServers([{ urls: ['turn:user:hunter2@relay.example:99999'], username: 'bob' }]);
    expect(r.error).not.toMatch(/hunter2|bob|relay/);
    expect(r.error).toMatch(/^Entry 0/);
  });
});
