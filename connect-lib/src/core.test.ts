import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

const EXECUTOR = 'https://executor.example:12000';

// The executor side: every client the library builds is recorded here.
const clients: FakeClient[] = [];
// When set, every logout waits for it: the executor is slow to end a grant.
let logoutGate: Promise<void> | undefined;
let guestLogin: () => Promise<string>;
let redeem: (code: string, verifier: string) => Promise<unknown>;
let renewSession: (proof: unknown) => Promise<unknown>;

class FakeClient {
  token: string | undefined;
  closed = false;
  logouts = 0;
  constructor(public url: string, token?: string) {
    this.token = token;
    clients.push(this);
  }
  agent = {
    redeemCode: (code: string, verifier: string) => redeem(code, verifier),
    renewSession: (proof: unknown) => renewSession(proof),
    sessionChallenge: async () => ({ nonce: 'n' }),
    logout: async () => {
      this.logouts++;
      await logoutGate;
      return true;
    },
    createUser: async () => ({ success: true }),
    loginUser: () => guestLogin(),
  };
  setToken(token: string) {
    this.token = token;
  }
  close() {
    this.closed = true;
  }
  onAuthFailed() {
    return () => {};
  }
}

// Built when a client is made, after this file has run: the factory itself runs before it.
vi.mock('@coasys/ad4m', () => ({
  Ad4mClient: function (url: string, token?: string) {
    return new FakeClient(url, token);
  },
}));

import Ad4mConnect from './core';
import { challengeOf } from './pkce';
import type { ConnectGrant, ConnectRequest, ConnectSigner, RenewProof, RenewRequest } from './signer';

/** The app's signer: records what the library asks and answers from the handlers a test sets. */
class FakeSigner implements ConnectSigner {
  connects: ConnectRequest[] = [];
  renews: RenewRequest[] = [];
  signOuts: string[] = [];
  onConnect: (request: ConnectRequest) => Promise<ConnectGrant> = async () => ({
    executor: EXECUTOR,
    code: 'code-1',
    did: 'did:key:a',
  });
  onRenew: (request: RenewRequest) => Promise<RenewProof> = async () => ({ proof: { signed: true } as any });
  onSignOut: (grantId: string) => Promise<void> = async () => {};

  connect(request: ConnectRequest) {
    this.connects.push(request);
    return this.onConnect(request);
  }
  renew(request: RenewRequest) {
    this.renews.push(request);
    return this.onRenew(request);
  }
  signOut(grantId: string) {
    this.signOuts.push(grantId);
    return this.onSignOut(grantId);
  }
}

let signer: FakeSigner;

function options(extra = {}) {
  return {
    appId: 'coasys-app',
    capabilities: [{ with: { domain: '*', pointers: ['*'] }, can: ['*'] }],
    appInfo: { name: 'Test app', description: 'd' },
    signer,
    ...extra,
  } as any;
}

const session = (extra = {}) => ({
  token: 't1',
  grantId: 'g1',
  expiresAt: Date.now() / 1000 + 3600,
  did: 'did:key:a',
  scid: 'did:scid:s',
  ...extra,
});

beforeEach(() => {
  vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'setInterval', 'clearInterval', 'Date'] });
  localStorage.clear();
  clients.length = 0;
  logoutGate = undefined;
  guestLogin = async () => 'guest-token';
  signer = new FakeSigner();
  redeem = async () => session();
  renewSession = async () => ({ token: 't2', expiresAt: Date.now() / 1000 + 3600 });
});

afterEach(() => {
  vi.restoreAllMocks();
  vi.useRealTimers();
});

/**
 * Runs the fake clock until `promise` settles. The library's WebCrypto calls finish on real
 * time, so the clock moves in small steps between real ticks.
 */
async function pump<T>(promise: Promise<T>): Promise<T> {
  let done = false;
  promise.then(() => (done = true), () => (done = true));
  for (let i = 0; i < 1000 && !done; i++) {
    await vi.advanceTimersByTimeAsync(10);
    await new Promise((resolve) => setImmediate(resolve));
  }
  return promise;
}

describe('Ad4mConnect.connect', () => {
  it('asks the signer with a challenge for a verifier it keeps, and redeems the code with it', async () => {
    let verifier = '';
    redeem = async (_code, v) => {
      verifier = v;
      return session();
    };
    const connect = new Ad4mConnect(options());
    await pump(connect.connect());

    expect(signer.connects).toHaveLength(1);
    const request = signer.connects[0];
    expect(request.app).toEqual({ appId: 'coasys-app', name: 'Test app', description: 'd' });
    expect(request.origin).toBe(window.location.origin);
    expect(request.capabilities).toEqual(options().capabilities);
    expect(request.codeChallenge).toBe(await challengeOf(verifier));
    // The verifier is in nothing the signer was given.
    expect(JSON.stringify({ ...request, signal: null })).not.toContain(verifier);
    expect(connect.authState).toBe('authenticated');
    expect(connect.token).toBe('t1');
    expect(connect.baseUrl).toBe(EXECUTOR);
    expect(connect.port).toBe(12000);
  });

  it('names the page title when the app gives no info', async () => {
    document.title = 'Page title';
    const connect = new Ad4mConnect(options({ appInfo: undefined }));
    await pump(connect.connect());
    expect(signer.connects[0].app).toMatchObject({ appId: 'coasys-app', name: 'Page title', description: '' });
  });

  it('redeems the code the signer answered, once', async () => {
    const seen: string[] = [];
    redeem = async (code) => {
      seen.push(code);
      return session();
    };
    const connect = new Ad4mConnect(options());
    await pump(Promise.all([connect.connect(), connect.connect()]));
    expect(seen).toEqual(['code-1']);
    expect(signer.connects).toHaveLength(1);
  });

  it('keeps the token in memory and in no storage', async () => {
    const connect = new Ad4mConnect(options());
    await pump(connect.connect());
    expect(connect.token).toBe('t1');
    for (let i = 0; i < localStorage.length; i++) {
      expect(localStorage.getItem(localStorage.key(i)!)).not.toContain('t1');
    }
    expect(JSON.stringify(sessionStorage)).not.toContain('t1');
  });

  it('removes the tokens an old version left, on start', () => {
    localStorage.setItem('0.13.0/ad4m-token', 'old');
    new Ad4mConnect(options());
    expect(localStorage.getItem('0.13.0/ad4m-token')).toBeNull();
  });

  it('announces authenticated once', async () => {
    const connect = new Ad4mConnect(options());
    const events: string[] = [];
    connect.addEventListener('authstatechange', (e) => events.push((e as CustomEvent).detail));
    await pump(connect.connect());
    expect(events).toEqual(['authenticated']);
  });

  it('refuses when the signer refuses, and shows no session', async () => {
    signer.onConnect = async () => {
      throw new Error('cancelled');
    };
    const connect = new Ad4mConnect(options());
    await pump(expect(connect.connect()).rejects.toThrow('cancelled'));
    expect(connect.authState).toBe('unauthenticated');
    expect(connect.token).toBe('');
    expect(clients).toHaveLength(0);
  });

  it('refuses without a signer, and still connects as a guest', async () => {
    const connect = new Ad4mConnect(options({ signer: undefined }));
    await pump(expect(connect.connect()).rejects.toThrow('needs a signer'));
    expect(clients).toHaveLength(0);
    await connect.connectAsGuest('https://host.example');
    expect(connect.authState).toBe('authenticated');
  });

  it('refuses an answer without an executor or a code', async () => {
    signer.onConnect = async () => ({ executor: EXECUTOR, code: '', did: 'd' });
    await pump(expect(new Ad4mConnect(options()).connect()).rejects.toThrow('without an executor or a code'));
    expect(clients).toHaveLength(0);
  });

  it('refuses an executor URL that is not http(s) or ws(s)', async () => {
    signer.onConnect = async () => ({ executor: 'javascript:alert(1)', code: 'c', did: 'd' });
    await pump(expect(new Ad4mConnect(options()).connect()).rejects.toThrow('not an executor URL'));
    expect(clients).toHaveLength(0);
  });

  it('turns a ws URL into the executor\'s http base', async () => {
    signer.onConnect = async () => ({ executor: 'wss://executor.example:12000/rpc', code: 'c', did: 'd' });
    const connect = new Ad4mConnect(options());
    await pump(connect.connect());
    expect(connect.baseUrl).toBe('https://executor.example:12000');
  });

  it('does not keep a token when the executor refuses the code', async () => {
    redeem = async () => {
      throw new Error('code');
    };
    const connect = new Ad4mConnect(options());
    await pump(expect(connect.connect()).rejects.toThrow('code'));
    expect(connect.token).toBe('');
    expect(connect.ad4mClient).toBeUndefined();
    expect(clients.every((c) => c.closed)).toBe(true);
  });
});

describe('Ad4mConnect session', () => {
  async function connected() {
    const connect = new Ad4mConnect(options());
    await pump(connect.connect());
    return connect;
  }

  it('renews through the signer before the session ends and keeps the client', async () => {
    const connect = await connected();
    const client = connect.ad4mClient as unknown as FakeClient;
    const proofs: unknown[] = [];
    renewSession = async (proof) => {
      proofs.push(proof);
      return { token: 't2', expiresAt: Date.now() / 1000 + 3600 };
    };
    signer.onRenew = async () => ({ proof: { signed: 'by-signer' } as any });
    await vi.advanceTimersByTimeAsync((3600 - 300) * 1000 + 100);
    expect(signer.renews).toEqual([{ executor: EXECUTOR, grantId: 'g1', challenge: { nonce: 'n' } }]);
    expect(proofs).toEqual([{ signed: 'by-signer' }]);
    expect(connect.token).toBe('t2');
    expect(connect.ad4mClient).toBe(client);
    expect(client.token).toBe('t2');
  });

  it('renews again an hour after the first renewal', async () => {
    const connect = await connected();
    await vi.advanceTimersByTimeAsync((3600 - 300) * 1000 + 100);
    expect(signer.renews).toHaveLength(1);
    await vi.advanceTimersByTimeAsync((3600 - 300) * 1000 + 100);
    expect(signer.renews).toHaveLength(2);
    expect(connect.authState).toBe('authenticated');
  });

  it('tries the renewal again when the signer fails, and keeps the old token meanwhile', async () => {
    const connect = await connected();
    let failures = 1;
    signer.onRenew = async () => {
      if (failures-- > 0) throw new Error('key unavailable');
      return { proof: { signed: true } as any };
    };
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    await vi.advanceTimersByTimeAsync((3600 - 300) * 1000 + 100);
    expect(signer.renews).toHaveLength(1);
    expect(connect.token).toBe('t1');
    await vi.advanceTimersByTimeAsync(30_000 + 100);
    expect(signer.renews).toHaveLength(2);
    expect(connect.token).toBe('t2');
    expect(connect.authState).toBe('authenticated');
  });

  it('ends the session when it could not be renewed before it ends', async () => {
    const connect = await connected();
    signer.onRenew = async () => {
      throw new Error('key unavailable');
    };
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    await vi.advanceTimersByTimeAsync(3600 * 1000 + 31_000);
    expect(connect.authState).toBe('unauthenticated');
    expect(connect.token).toBe('');
    expect(connect.ad4mClient).toBeUndefined();
  });

  it('signs out: the executor ends the grant, the signer is told, the token goes', async () => {
    const connect = await connected();
    const client = connect.ad4mClient as unknown as FakeClient;
    await connect.disconnect();
    expect(client.logouts).toBe(1);
    expect(signer.signOuts).toEqual(['g1']);
    expect(connect.token).toBe('');
    expect(connect.authState).toBe('unauthenticated');
    // No renewal is left scheduled.
    expect(vi.getTimerCount()).toBe(0);
  });

  it('signs out even when the signer fails or has no sign-out', async () => {
    const connect = await connected();
    signer.onSignOut = async () => {
      throw new Error('gone');
    };
    vi.spyOn(console, 'warn').mockImplementation(() => {});
    await connect.disconnect();
    expect(connect.authState).toBe('unauthenticated');

    const bare = { connect: signer.connect.bind(signer), renew: signer.renew.bind(signer) };
    const other = new Ad4mConnect(options({ signer: bare }));
    await pump(other.connect());
    await other.disconnect();
    expect(other.authState).toBe('unauthenticated');
  });
});

describe('Ad4mConnect.connectAsGuest', () => {
  it('connects with a new guest account and writes nothing to storage', async () => {
    localStorage.clear();
    const connect = new Ad4mConnect(options());
    await connect.connectAsGuest('https://host.example');
    expect(connect.token).toBe('guest-token');
    expect(connect.authState).toBe('authenticated');
    expect(localStorage.length).toBe(0);
    expect(signer.connects).toHaveLength(0);
  });

  it('revokes the guest grant on disconnect, without telling the signer', async () => {
    const connect = new Ad4mConnect(options());
    await connect.connectAsGuest('https://host.example');
    const client = connect.ad4mClient as unknown as FakeClient;
    await connect.disconnect();
    expect(client.logouts).toBe(1);
    expect(signer.signOuts).toEqual([]);
    expect(connect.token).toBe('');
    expect(connect.authState).toBe('unauthenticated');
  });
});

describe('a disconnect while the sign-in is pending', () => {
  it('does not adopt a code redeemed after it, and logs the late token out', async () => {
    let release!: (session: unknown) => void;
    let redeeming!: () => void;
    const started = new Promise<void>((resolve) => (redeeming = resolve));
    redeem = () =>
      new Promise((resolve) => {
        release = resolve;
        redeeming();
      });
    const connect = new Ad4mConnect(options());
    const events: string[] = [];
    connect.addEventListener('authstatechange', (e) => events.push((e as CustomEvent).detail));
    const failed = expect(connect.connect()).rejects.toThrow('cancelled');
    await pump(started);

    await connect.disconnect();
    release(session({ token: 'late', grantId: 'g9' }));
    await pump(failed);

    expect(events).toEqual([]);
    expect(connect.authState).toBe('unauthenticated');
    expect(connect.token).toBe('');
    expect(connect.ad4mClient).toBeUndefined();
    const late = clients.find((c) => c.token === 'late')!;
    expect(late.logouts).toBe(1);
    expect(late.closed).toBe(true);
    // No renewal is scheduled for it.
    expect(vi.getTimerCount()).toBe(0);
  });

  it('aborts the request the signer is answering, and drops its late grant', async () => {
    let release!: (grant: ConnectGrant) => void;
    let asked!: () => void;
    const started = new Promise<void>((resolve) => (asked = resolve));
    signer.onConnect = () =>
      new Promise((resolve) => {
        release = resolve;
        asked();
      });
    const connect = new Ad4mConnect(options());
    const failed = expect(connect.connect()).rejects.toThrow('cancelled');
    await pump(started);
    expect(signer.connects[0].signal.aborted).toBe(false);

    await connect.disconnect();
    expect(signer.connects[0].signal.aborted).toBe(true);
    release({ executor: EXECUTOR, code: 'late-code', did: 'd' });
    await pump(failed);
    // The late code is never redeemed.
    expect(clients).toHaveLength(0);
    expect(connect.authState).toBe('unauthenticated');
  });

  it('signs in again after the disconnect, when the signer stops at once on the abort', async () => {
    let asked!: () => void;
    const started = new Promise<void>((resolve) => (asked = resolve));
    signer.onConnect = (request) =>
      new Promise((_, reject) => {
        request.signal.addEventListener('abort', () => reject(new Error('aborted')));
        asked();
      });
    const connect = new Ad4mConnect(options());
    // The signer's own refusal comes through.
    const failed = expect(connect.connect()).rejects.toThrow('aborted');
    await pump(started);
    await connect.disconnect();
    await pump(failed);

    signer.onConnect = async () => ({ executor: EXECUTOR, code: 'code-2', did: 'did:key:a' });
    await pump(connect.connect());
    expect(signer.connects).toHaveLength(2);
    expect(connect.authState).toBe('authenticated');
  });

  it('signs in again after the disconnect, while the cancelled request is still open', async () => {
    let asked!: () => void;
    const started = new Promise<void>((resolve) => (asked = resolve));
    signer.onConnect = () =>
      new Promise(() => {
        asked();
      });
    const connect = new Ad4mConnect(options());
    void connect.connect().catch(() => {});
    await pump(started);
    await connect.disconnect();

    signer.onConnect = async () => ({ executor: EXECUTOR, code: 'code-2', did: 'did:key:a' });
    await pump(connect.connect());
    expect(signer.connects).toHaveLength(2);
    expect(connect.token).toBe('t1');
  });
});

describe('a disconnect while a guest sign-in is pending', () => {
  it('does not adopt the guest token that arrives after it, and logs it out', async () => {
    let release!: (token: string) => void;
    let loggingIn!: () => void;
    const started = new Promise<void>((resolve) => (loggingIn = resolve));
    guestLogin = () =>
      new Promise((resolve) => {
        release = resolve;
        loggingIn();
      });
    const connect = new Ad4mConnect(options());
    const failed = expect(connect.connectAsGuest(EXECUTOR)).rejects.toThrow('cancelled');
    await pump(started);

    await connect.disconnect();
    release('late-guest');
    await pump(failed);

    expect(connect.authState).toBe('unauthenticated');
    expect(connect.token).toBe('');
    expect(connect.ad4mClient).toBeUndefined();
    const late = clients.find((c) => c.token === 'late-guest')!;
    expect(late.logouts).toBe(1);
    expect(late.closed).toBe(true);
  });
});

describe('a sign-in while the sign-out still runs', () => {
  it('keeps the new token and client: only the old session ends', async () => {
    const connect = new Ad4mConnect(options());
    await pump(connect.connect());
    const old = connect.ad4mClient as unknown as FakeClient;

    let released!: () => void;
    logoutGate = new Promise((resolve) => (released = resolve));
    const signingOut = connect.disconnect();
    logoutGate = undefined;
    redeem = async () => session({ token: 'new', grantId: 'g2' });
    await pump(connect.connect());
    released();
    await pump(signingOut);

    expect(connect.token).toBe('new');
    expect(connect.authState).toBe('authenticated');
    const fresh = connect.ad4mClient as unknown as FakeClient;
    expect(fresh).not.toBe(old);
    expect(fresh.closed).toBe(false);
    expect(old.closed).toBe(true);
  });
});
