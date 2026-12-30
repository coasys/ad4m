import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { authOrigin, PopupBlocked, PopupSigner } from './popup';
import type { SignInRequest } from './signer';

const SITE = 'https://coasys.id';

/** The popup window the browser hands back: it records what is posted to it. */
class FakePopup {
  closed = false;
  posted: { message: any; origin: string }[] = [];
  postMessage(message: unknown, origin: string) {
    this.posted.push({ message, origin });
  }
  close() {
    this.closed = true;
  }
}

let popup: FakePopup;
let opened: { url: string; name: string; features: string }[];
let blocked: boolean;
const opener = {
  open(url: string, name: string, features: string) {
    opened.push({ url, name, features });
    return blocked ? null : (popup as unknown as Window);
  },
};

/** A message as the browser delivers it: from `source` at `origin`. */
function deliver(data: unknown, init: { origin?: string; source?: unknown } = {}) {
  const event = new MessageEvent('message', { data, origin: init.origin ?? SITE });
  // `source` is read-only on a real event; a test event gets it the way the browser sets it.
  Object.defineProperty(event, 'source', { value: 'source' in init ? init.source : popup });
  window.dispatchEvent(event);
}

const request = (extra = {}): SignInRequest => ({
  app: { appId: 'app', name: 'App', description: 'd' },
  origin: 'https://app.example',
  capabilities: [],
  state: 's1',
  codeChallenge: 'c'.repeat(43),
  signal: new AbortController().signal,
  ...extra,
});

/** Lets promise callbacks run without moving the fake clock. */
const flush = () => vi.advanceTimersByTimeAsync(0);

beforeEach(() => {
  vi.useFakeTimers();
  popup = new FakePopup();
  opened = [];
  blocked = false;
});

afterEach(() => vi.useRealTimers());

describe('authOrigin', () => {
  it('takes a host as https and an origin as it is', () => {
    expect(authOrigin('coasys.id')).toBe(SITE);
    expect(authOrigin('http://localhost:5173')).toBe('http://localhost:5173');
    expect(authOrigin('https://staging.coasys.id/connect')).toBe('https://staging.coasys.id');
  });
});

describe('PopupSigner.connect', () => {
  it('opens {authDomain}/connect, posts the request to the auth origin once the page is ready, and answers the code', async () => {
    const signer = new PopupSigner('coasys.id', 'my-app', opener);
    signer.begin();
    expect(opened).toEqual([
      { url: `${SITE}/connect?appId=my-app`, name: 'coasys-connect', features: 'popup,width=480,height=720' },
    ]);

    const req = request();
    const grant = signer.connect(req);
    await flush();
    // Nothing is posted before the page says it listens.
    expect(popup.posted).toHaveLength(0);

    deliver({ type: 'ready' });
    await flush();
    expect(popup.posted).toHaveLength(1);
    const { message, origin } = popup.posted[0];
    expect(origin).toBe(SITE);
    expect(message).toEqual({
      type: 'connect',
      app: req.app,
      origin: 'https://app.example',
      capabilities: [],
      state: 's1',
      codeChallenge: req.codeChallenge,
    });

    deliver({ type: 'connected', state: 's1', executor: 'https://e.example', code: 'k', did: 'did:scid:coasys:1:x' });
    await expect(grant).resolves.toEqual({ executor: 'https://e.example', code: 'k', did: 'did:scid:coasys:1:x' });
    expect(popup.closed).toBe(true);
  });

  it('keeps a ready that came before connect() was called', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    deliver({ type: 'ready' });
    const grant = signer.connect(request());
    await flush();
    expect(popup.posted).toHaveLength(1);
    deliver({ type: 'connected', state: 's1', executor: 'e', code: 'k', did: 'd' });
    await grant;
  });

  it('posts the open request again when the reloaded page says ready again', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const grant = signer.connect(request());
    deliver({ type: 'ready' });
    await flush();
    expect(popup.posted).toHaveLength(1);

    deliver({ type: 'ready' });
    await flush();
    expect(popup.posted).toHaveLength(2);
    expect(popup.posted[1]).toEqual(popup.posted[0]);

    deliver({ type: 'connected', state: 's1', executor: 'e', code: 'k', did: 'd' });
    await grant;
    deliver({ type: 'ready' });
    expect(popup.posted).toHaveLength(2);
  });

  it('ignores answers from another origin, another window or another state', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const grant = signer.connect(request());
    const settled = vi.fn();
    grant.then(settled, settled);
    deliver({ type: 'ready' }, { origin: 'https://evil.example' });
    deliver({ type: 'ready' }, { source: {} });
    await flush();
    expect(popup.posted).toHaveLength(0);

    deliver({ type: 'ready' });
    await flush();
    const forged = { type: 'connected', state: 's1', executor: 'https://evil.example', code: 'stolen', did: 'd' };
    deliver(forged, { origin: 'https://evil.example' });
    deliver(forged, { source: {} });
    deliver({ ...forged, state: 'other' });
    await flush();
    expect(settled).not.toHaveBeenCalled();

    deliver({ ...forged, executor: 'https://e.example', code: 'real' });
    await expect(grant).resolves.toMatchObject({ code: 'real' });
  });

  it('rejects with the reason the page denies with', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const grant = signer.connect(request());
    const failed = expect(grant).rejects.toThrow('The person said no');
    deliver({ type: 'ready' });
    await flush();
    deliver({ type: 'denied', state: 's1', reason: 'The person said no' });
    await failed;
    expect(popup.closed).toBe(true);
  });

  it('rejects when the person closes the window, and when the app aborts', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const grant = signer.connect(request());
    const closed = expect(grant).rejects.toThrow('closed');
    deliver({ type: 'ready' });
    await flush();
    popup.closed = true;
    await vi.advanceTimersByTimeAsync(600);
    await closed;

    popup = new FakePopup();
    const abort = new AbortController();
    signer.begin();
    const second = signer.connect(request({ signal: abort.signal }));
    const cancelled = expect(second).rejects.toThrow('cancelled');
    abort.abort();
    await cancelled;
    expect(popup.closed).toBe(true);
  });

  it('gives up on a page that never says ready', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const grant = signer.connect(request());
    const failed = expect(grant).rejects.toThrow('did not load');
    await vi.advanceTimersByTimeAsync(30_001);
    await failed;
    expect(popup.closed).toBe(true);
  });

  it('is PopupBlocked when the browser blocks the window', async () => {
    blocked = true;
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    await expect(signer.connect(request())).rejects.toBeInstanceOf(PopupBlocked);
  });
});

describe('PopupSigner.renew', () => {
  const renew = { state: 's1', executor: 'https://e.example', challenge: { nonce: 'n' } as any, grantId: 'g1' };

  it('opens the window again, asks to renew the grant of that state and answers the proof', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    const proof = signer.renew(renew);
    expect(opened).toHaveLength(1);
    deliver({ type: 'ready' });
    await flush();
    expect(popup.posted[0]).toEqual({ origin: SITE, message: { type: 'renew', ...renew } });
    deliver({ type: 'renewed', state: 's1', proof: { sig: 'x' } });
    await expect(proof).resolves.toEqual({ proof: { sig: 'x' } });
    expect(popup.closed).toBe(true);
  });

  it('uses the window the click opened (begin) and does not open a second', async () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const proof = signer.renew(renew);
    expect(opened).toHaveLength(1);
    deliver({ type: 'ready' });
    await flush();
    deliver({ type: 'renewed', state: 's1', proof: { sig: 'x' } });
    await proof;
  });

  it('is PopupBlocked when no click opened the window and the browser blocks it', async () => {
    blocked = true;
    await expect(new PopupSigner('coasys.id', 'a', opener).renew(renew)).rejects.toBeInstanceOf(PopupBlocked);
  });
});

describe('PopupSigner.redirectUrl', () => {
  it('names the request and the page to return to, on the auth origin', () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    const { signal: _signal, ...req } = request({ capabilities: [{ can: ['*'] }] });
    const url = new URL(signer.redirectUrl(req, 'https://app.example/page'));
    expect(url.origin).toBe(SITE);
    expect(url.pathname).toBe('/connect');
    expect(Object.fromEntries(url.searchParams)).toEqual({
      appId: 'app',
      name: 'App',
      description: 'd',
      origin: 'https://app.example',
      capabilities: '[{"can":["*"]}]',
      state: 's1',
      codeChallenge: req.codeChallenge,
      return: 'https://app.example/page',
    });
  });

  it('names the host when the request has one, and leaves it out when not', () => {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    const { signal: _signal, ...req } = request({ host: 'wss://exec.example:12000' });
    const url = new URL(signer.redirectUrl(req, 'https://app.example/page'));
    expect(url.searchParams.get('host')).toBe('wss://exec.example:12000');
    const { host: _host, ...without } = req;
    expect(new URL(signer.redirectUrl(without, 'https://app.example/page')).searchParams.has('host')).toBe(false);
  });
});

describe('PopupSigner.connect host', () => {
  async function posted(extra: object) {
    const signer = new PopupSigner('coasys.id', 'a', opener);
    signer.begin();
    const answer = signer.connect(request(extra));
    deliver({ type: 'ready' });
    await flush();
    const message = popup.posted[0].message;
    deliver({ type: 'connected', state: 's1', executor: 'https://e.example', code: 'c', did: 'did:key:a' });
    await answer;
    return message;
  }

  it('puts the host in the connect message when the request has one', async () => {
    expect((await posted({ host: 'https://e.example' })).host).toBe('https://e.example');
  });

  it('leaves the host out of the connect message when the request has none', async () => {
    expect(await posted({})).not.toHaveProperty('host');
  });
});
