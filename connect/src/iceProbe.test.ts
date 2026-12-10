import { describe, it, expect } from 'vitest';
import { validateIceServers } from './iceServers';
import { maskIceServers, probeIceServers, probeIceUrl, urlsOf, probeKind } from './iceProbe';

/**
 * A scripted RTCPeerConnection: `behavior` runs once the local description is
 * set and drives the events a real gather would (candidates, ICE errors, the
 * end-of-candidates `null`).
 */
class FakePeerConnection {
  config: RTCConfiguration;
  closed = false;
  onicecandidate: ((e: { candidate: unknown }) => void) | null = null;
  onicecandidateerror: ((e: object) => void) | null = null;
  onicegatheringstatechange: (() => void) | null = null;
  iceGatheringState = 'new';

  constructor(config: RTCConfiguration, private behavior: (pc: FakePeerConnection) => void) {
    this.config = config;
  }

  createDataChannel() { return {}; }
  async createOffer() { return { type: 'offer', sdp: '' }; }
  async setLocalDescription() { queueMicrotask(() => this.behavior(this)); }
  close() { this.closed = true; }
}

const candidate = (type: string, ip = '203.0.113.7', port = 51234) => ({
  candidate: `candidate:1 1 udp 2130706431 ${ip} ${port} typ ${type}`,
  address: ip,
  port,
});

/** A factory building scripted fakes, remembering every config it got. */
function fakeFactory(behavior: (pc: FakePeerConnection) => void) {
  const configs: RTCConfiguration[] = [];
  const factory = (config: RTCConfiguration) => {
    configs.push(config);
    return new FakePeerConnection(config, behavior) as unknown as RTCPeerConnection;
  };
  return { factory, configs };
}

const gatherDone = (pc: FakePeerConnection) => {
  pc.iceGatheringState = 'complete';
  pc.onicegatheringstatechange?.();
};

describe('urlsOf / probeKind', () => {
  it('normalizes a string or list of urls, and drops malformed entries', () => {
    expect(urlsOf({ urls: 'stun:a' })).toEqual(['stun:a']);
    expect(urlsOf({ urls: ['stun:a', 'turn:b'] })).toEqual(['stun:a', 'turn:b']);
    expect(urlsOf({})).toEqual([]);
    expect(urlsOf(null)).toEqual([]);
    expect(urlsOf({ urls: ['', 'stun:a'] })).toEqual(['stun:a']);
  });

  it('tells TURN from STUN, turns included', () => {
    expect(probeKind('turn:relay.example:3478')).toBe('turn');
    expect(probeKind('turns:relay.example:443')).toBe('turn');
    expect(probeKind('stun:stun.example:3478')).toBe('stun');
  });
});

describe('probeIceUrl', () => {
  it('reports relay when a TURN URL allocates, probing with iceTransportPolicy relay', async () => {
    const { factory, configs } = fakeFactory((pc) => {
      pc.onicecandidate?.({ candidate: candidate('relay', '10.0.0.9', 60000) });
    });

    const outcome = await probeIceUrl(
      { urls: ['turn:relay.example:3478'], username: 'u', credential: 'c', secret: 's' },
      'turn:relay.example:3478', 5000, factory,
    );

    expect(outcome.result).toBe('relay');
    expect(outcome.detail).toBe('10.0.0.9:60000');
    expect(configs[0].iceTransportPolicy).toBe('relay');
    // A secret entry: the executor mints the call's credential and ignores the fixed pair,
    // so the probe sends neither the pair nor the secret — only the URL.
    expect(configs[0].iceServers).toEqual([{ urls: ['turn:relay.example:3478'] }]);
    expect(outcome.note).toContain('executor');
  });

  it('in a mixed list, sends the fixed pair of a fixed entry and nothing of a secret entry', async () => {
    const { factory, configs } = fakeFactory((pc) => {
      pc.onicecandidate?.({ candidate: candidate('relay') });
    });

    await probeIceServers([
      { urls: ['turn:fixed.example:3478'], username: 'u', credential: 'c' },
      { urls: ['turn:rest.example:3478'], username: 'ignored', credential: 'ignored', secret: 'shh' },
    ], 5000, factory);

    const byUrl = (url: string) => configs.find((c) => (c.iceServers?.[0].urls as string[])[0] === url)!.iceServers;
    expect(byUrl('turn:fixed.example:3478')).toEqual([{ urls: ['turn:fixed.example:3478'], username: 'u', credential: 'c' }]);
    expect(byUrl('turn:rest.example:3478')).toEqual([{ urls: ['turn:rest.example:3478'] }]);
  });

  it('reports srflx when a STUN URL maps the browser, probing with iceTransportPolicy all', async () => {
    const { factory, configs } = fakeFactory((pc) => {
      pc.onicecandidate?.({ candidate: candidate('srflx') });
    });

    const outcome = await probeIceUrl({ urls: ['stun:stun.example:3478'] }, 'stun:stun.example:3478', 5000, factory);

    expect(outcome.result).toBe('srflx');
    expect(outcome.detail).toBe('203.0.113.7:51234');
    expect(configs[0].iceTransportPolicy).toBe('all');
  });

  it('reports the server answer behind an ICE error — 401 is a credential the server rejected', async () => {
    const { factory } = fakeFactory((pc) => {
      pc.onicecandidateerror?.({ url: 'turn:relay.example:3478', errorCode: 401, errorText: 'Unauthorized' });
      pc.onicecandidate?.({ candidate: null });
    });

    const outcome = await probeIceUrl(
      { urls: ['turn:relay.example:3478'], username: 'u', credential: 'wrong' },
      'turn:relay.example:3478', 5000, factory,
    );

    expect(outcome.result).toBe('error');
    expect(outcome.detail).toContain('401');
    expect(outcome.detail).toContain('credential');
  });

  it('reports none when the gather ends with neither a candidate nor an error', async () => {
    const { factory } = fakeFactory(gatherDone);
    const outcome = await probeIceUrl({ urls: ['stun:down.example'] }, 'stun:down.example', 5000, factory);
    expect(outcome.result).toBe('none');
    expect(outcome.detail).toContain('no candidates');
  });

  it('reports none when nothing answers before the deadline', async () => {
    const { factory } = fakeFactory(() => { /* silence */ });
    const outcome = await probeIceUrl({ urls: ['turn:blocked.example'] }, 'turn:blocked.example', 30, factory);
    expect(outcome.result).toBe('none');
    expect(outcome.detail).toContain('blocked');
  });

  it('reports error instead of throwing when no RTCPeerConnection exists', async () => {
    const outcome = await probeIceUrl({ urls: ['stun:a'] }, 'stun:a', 5000, () => {
      throw new ReferenceError('RTCPeerConnection is not defined');
    });
    expect(outcome.result).toBe('error');
    expect(outcome.detail).toMatch(/rejected this ICE server entry/);
  });
});

describe('probeIceServers', () => {
  it('runs one probe per URL of every entry and keeps the entry that has none visible', async () => {
    const { factory } = fakeFactory((pc) => {
      pc.onicecandidate?.({ candidate: candidate('relay') });
    });

    const outcomes = await probeIceServers([
      { urls: ['turn:a:3478', 'stun:a:3478'] },
      { urls: [] },
    ], 5000, factory);

    expect(outcomes).toHaveLength(3);
    expect(outcomes.map((o) => o.url)).toEqual(['turn:a:3478', 'stun:a:3478', '(entry without urls)']);
  });
});

describe('maskIceServers', () => {
  it('masks credentials and secrets but keeps urls and usernames', () => {
    const masked = JSON.parse(maskIceServers(JSON.stringify([
      { urls: ['turn:a'], username: 'u', credential: 'secret-cred', secret: 'secret-key' },
      { urls: ['stun:b'] },
    ])));
    expect(masked[0]).toEqual({ urls: ['turn:a'], username: 'u', credential: '***', secret: '***' });
    expect(masked[1]).toEqual({ urls: ['stun:b'] });
  });

  it('shows nothing for no or an empty list, and names broken JSON without echoing it', () => {
    expect(maskIceServers('')).toBe('');
    expect(maskIceServers(null)).toBe('');
    expect(maskIceServers('[]')).toBe('');
    expect(maskIceServers('not json')).toMatch(/not valid JSON/);
  });
});

describe('diagnostics never expose secrets', () => {
  const USER = 'SENTINEL_USERINFO_pw';
  const QUERY = 'SENTINEL_QUERY_token';
  const BAD = 'SENTINEL_MALFORMED_cred';

  it('renders endpoints as scheme, host and port only', async () => {
    const { safeIceEndpoint } = await import('./iceProbe');
    expect(safeIceEndpoint(`turn:alice:${USER}@relay.example.org:3478?transport=udp&t=${QUERY}`)).toBe('turn:relay.example.org:3478');
    expect(safeIceEndpoint('stun:[2001:db8::1]:19302')).toBe('stun:[2001:db8::1]:19302');
    expect(safeIceEndpoint(`https://x/${QUERY}`)).toBe('(unrecognised ICE URL)');
  });

  it('masks userinfo and query in the effective-servers view', () => {
    const out = maskIceServers([{ urls: [`turns:bob:${USER}@relay.example.org:443?key=${QUERY}`], username: 'bob', credential: 'c', secret: { nested: QUERY } }]);
    expect(out).not.toContain(USER);
    expect(out).not.toContain(QUERY);
    expect(out).toContain('turns:relay.example.org:443');
  });

  it('reports malformed JSON as a reason, not the raw text', () => {
    const out = maskIceServers(`[{"urls": "turn:x", "credential": "${BAD}"`);
    expect(out).not.toContain(BAD);
    expect(out).toMatch(/not valid JSON/);
  });

  it('probe outcomes carry the safe endpoint and no constructor text', async () => {
    const throwing = () => { throw new Error(`bad url turn:u:${USER}@h?${QUERY}`); };
    const [outcome] = await probeIceServers([{ urls: `turn:u:${USER}@h.example:3478?x=${QUERY}` }], 50, throwing as never);
    expect(JSON.stringify(outcome)).not.toContain(USER);
    expect(JSON.stringify(outcome)).not.toContain(QUERY);
    expect(outcome.url).toBe('turn:h.example:3478');
  });
});

describe('ICE error 701', () => {
  it('gives reachability guidance, not an allocation refusal', async () => {
    const { errorCause } = await import('./iceProbe');
    const cause = errorCause({ errorCode: 701, errorText: 'STUN host lookup received error.' });
    expect(cause).toMatch(/could not be reached/);
    expect(cause).toMatch(/firewall/);
    expect(cause).toMatch(/UDP/);
    expect(cause).not.toMatch(/refused the allocation/);
    expect(errorCause({ errorCode: 401 })).toMatch(/rejected the credential/);
  });
});

describe('validator to probe: scheme case', () => {
  it.each(['TURN:relay.example:3478', 'Turns:relay.example:5349'])('%s is accepted, probed as TURN with relay policy and the secret caveat', async (url) => {
    const v = validateIceServers([{ urls: [url], secret: 's' }]);
    expect(v.error).toBeNull();
    const server = v.servers![0];
    expect(probeKind(url)).toBe('turn');
    const { factory, configs } = fakeFactory((pc) => {
      pc.onicecandidate?.({ candidate: candidate('relay', '10.0.0.9', 60000) });
    });
    const outcome = await probeIceUrl(server, url, 5000, factory);
    expect(outcome.kind).toBe('turn');
    expect(configs[0].iceTransportPolicy).toBe('relay');
    expect(outcome.note).toContain('executor');
  });
});
