import {
  MENTION_TEXT_LIMIT,
  WakerSubscriptionManager,
  carriesWords,
  hintFor,
  holdsAWholeWordTerm,
  mentionOf,
} from './WakerSubscriptionManager';

/** The agent the mention subscriptions below are for, and another one. */
const ME = 'did:key:zAgent';
const OTHER = 'did:key:zOther';

/** When the text links of the rows below were written, unless a test gives its own. */
const WRITTEN = '2026-10-27T00:30:00.000Z';

/** The provenance of a mention in a text link {@link OTHER} wrote at {@link WRITTEN}. */
const byOther = { author: OTHER, timestamp: WRITTEN, verified: true };

/**
 * A row of the mention subscription's text query (a model query over TextContent): its `text`,
 * and its text links with their provenance under `__links`, as `links: ["text"]` returns them.
 * Without `links.text`, the text is in one link {@link OTHER} wrote at {@link WRITTEN}.
 */
function row(id: string, text: string, links: { text?: any[] } = {}) {
  return { id, text, __links: { text: links.text ?? [link(literal(text), OTHER, WRITTEN)] } };
}

/**
 * A row of the mention subscription's mention query (a model query over Mentioning): its mention
 * link to `target` (the agent) with its provenance under `__links`, as `links: ["mentions"]`
 * returns it. No text: the record may have none (a WE post's root).
 */
function mentionRow(id: string, author = OTHER, timestamp = WRITTEN, valid = true, target = ME) {
  return { id, __links: { mentions: [link(target, author, timestamp, valid)] } };
}

/** A delivery to the mention query's proxy, in the harnesses below. */
const toMentions = (...rows: any[]) => ({ mentions: result(...rows) });

/** A link as `__links` carries it. */
function link(target: string, author: string, timestamp: string, valid = true) {
  return { author, timestamp, data: { target }, proof: { key: '', signature: '', valid, invalid: !valid } };
}

/** `text` as a string property's link targets it. */
function literal(text: string) {
  return `literal:string:${encodeURIComponent(text)}`;
}

/** A record found through its text alone, which names the agent as a whole word. */
const named = (id: string) => row(id, 'hi Data!');

/** A model subscription's result. */
const result = (...rows: any[]) => ({ instances: rows, totalCount: rows.length });

/** What a {@link FakeLive}'s opening does: answer at once, never answer, answer after this many ms, or fail. */
type FakeOpen = 'open' | 'hang' | number | Error;

/**
 * A stand-in for the `LiveQuery` the manager opens (its `openLive`): the same surface
 * (`first`, `getSnapshot`, `subscribe`, `onStatus`, `dispose`), driven by hand. `opening` is the
 * value it holds once open (a snapshot with `initial`); `emit` gives it a later one, as the
 * executor's update would, and returns once the manager's listener has had its microtasks.
 * `LiveQuery.test.ts` covers the real class.
 */
class FakeLive {
  /** One entry per `dispose()` call. */
  disposed: string[] = [];
  at = Date.now();
  disposedAt?: number;
  /** Set once the manager listens. */
  deliver?: (result: any) => Promise<void>;
  readonly first: Promise<void>;
  #snapshot: any = { status: 'loading', initial: false, reopening: false };
  #listeners = new Set<(snapshot: any) => void>();
  #reject: (error: Error) => void = () => {};
  #timer?: ReturnType<typeof setTimeout>;

  constructor(
    readonly path: string,
    private options: {
      open?: FakeOpen;
      opening?: any;
      /** Whether the opening value is marked `initial` (default); `false` is a handle that already applied an update. */
      initial?: boolean;
      onListen?: (emit: (result: any) => Promise<void>) => void;
      onStatus?: (listener: (status: any) => void) => void;
      onDispose?: () => void;
    } = {},
  ) {
    const open = options.open ?? 'open';
    let resolve: () => void = () => {};
    this.first = new Promise<void>((res, rej) => { resolve = res; this.#reject = rej; });
    this.first.catch(() => {});
    const ready = () => {
      this.#snapshot = { status: 'ready', data: options.opening ?? result(), initial: options.initial ?? true, reopening: false };
      resolve();
    };
    if (open === 'open') ready();
    else if (typeof open === 'number') this.#timer = setTimeout(ready, open);
    else if (open instanceof Error) {
      this.#snapshot = { status: 'error', error: open, initial: false, reopening: false };
      this.#reject(open);
    }
  }

  getSnapshot = () => this.#snapshot;

  subscribe = (listener: (snapshot: any) => void) => {
    if (this.#snapshot.status !== 'loading') listener(this.#snapshot);
    this.#listeners.add(listener);
    this.deliver = this.emit;
    this.options.onListen?.(this.emit);
    return () => { this.#listeners.delete(listener); };
  };

  onStatus = (listener: (status: any) => void) => {
    this.options.onStatus?.(listener);
    return () => {};
  };

  emit = async (result: any): Promise<void> => {
    this.#snapshot = { status: 'ready', data: result, initial: false, reopening: false };
    for (const listener of [...this.#listeners]) listener(this.#snapshot);
    for (let i = 0; i < 100; i++) await Promise.resolve();
  };

  dispose = () => {
    this.disposed.push('disposed');
    this.disposedAt ??= Date.now();
    this.options.onDispose?.();
    clearTimeout(this.#timer);
    if (this.#snapshot.status === 'loading') this.#reject(new Error('disposed before it opened'));
    this.#listeners.clear();
  };
}

/** A manager whose opened live queries come from `live` (the options' test-only key), when given. */
function makeManager(options: any): WakerSubscriptionManager {
  const { live, ...rest } = options;
  const manager = new WakerSubscriptionManager(rest);
  if (live) (manager as any).openLive = live;
  return manager;
}

/** Which of a mention subscription's two queries a class name is. */
const pathOf = (className?: string | string[]) => (className === 'ad4m://Mentioning' ? 'mentions' : 'text');

/**
 * Regression guard for the fork that used to exist between this file and
 * plugins/ad4m/wakerSubscriptionManager.ts: the plugin copy learned to report
 * a rejected subscription and keep re-attempting it, while this copy — the one
 * `@coasys/ad4m` actually exports — still swallowed the failure and returned as
 * if the subscription were live. The plugin now re-exports this module, so
 * these tests cover both.
 */
describe('WakerSubscriptionManager', () => {
  const noopLogger = () => ({
    info: () => {},
    warn: () => {},
    error: () => {},
    debug: () => {},
  });

  const perspectiveClient = {
    querySparql: () => Promise.resolve([]),
  };

  const sub = {
    id: 'mention-locked',
    type: 'mention' as const,
    perspective: 'fake-uuid',
    channel: '',
    // What `get_mention_waker_config` returns: a model query over TextContent with its terms and
    // DID, and a model query over Mentioning.
    className: 'ad4m://TextContent',
    query: JSON.stringify({ where: { OR: [{ text: { contains: 'Data', author: { not: ME } } }] }, links: ['text'] }),
    terms: ['Data', ME],
    did: ME,
    mentionClass: 'ad4m://Mentioning',
    mentionQuery: JSON.stringify({ where: { mentions: { eq: ME, author: { not: ME } } }, links: ['mentions'] }),
  };

  /**
   * Live queries that answer at once. Each one's `emit` is kept in `delivers`, the mention
   * query's (over Mentioning) as `mentions`, the text query's as `text`, and each open in
   * `opened` (`[uuid, query, className]`); `initial` is each one's opening value.
   */
  function answeringLive(
    delivers: Record<string, (result: any) => Promise<void>>,
    opened: any[][] = [],
    initial: { text?: any; mentions?: any } = {},
  ) {
    return (uuid: string, query: string, className?: string | string[]) => {
      opened.push([uuid, query, className]);
      const path = pathOf(className);
      return new FakeLive(path, { opening: initial[path], onListen: (emit) => { delivers[path] = emit; } });
    };
  }

  /** Hand `delivery` to the query it is for: {@link toMentions}'s to the mention query's, else the text query's. */
  const deliverTo = (delivers: Record<string, (result: any) => Promise<void>>, delivery: any) =>
    delivery?.mentions ? delivers.mentions(delivery.mentions) : delivers.text(delivery);

  /** Live queries whose opening the executor rejects. */
  function rejectingLive(error: Error, disposed: { count: number }) {
    return () => new FakeLive('text', { open: error, onDispose: () => { disposed.count += 1; } });
  }

  it('rejects when the executor refuses the subscription, and keeps it pending', async () => {
    const disposed = { count: 0 };
    const persisted: { subs: any[] } = { subs: [{ placeholder: true }] };
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live: rejectingLive(
        new Error('RPC error 403: main key not found'),
        disposed,
      ),
      debounceMs: 10,
      // Stay pending for the assertion instead of racing a re-attempt.
      retryPendingMs: 60_000,
      onWake: () => {},
      onPersist: (subs) => {
        persisted.subs = subs;
      },
    });

    // Must not resolve: a silent resolve is what let the subscribe tools reply
    // "Subscribed..." to a subscription that was never registered.
    await expect(manager.subscribe(sub)).rejects.toThrow(/main key not found/);

    expect(manager.has(sub.id)).toBe(false);
    expect(manager.getActive()).toHaveLength(0);
    expect(persisted.subs).toHaveLength(0);
    expect(disposed.count).toBeGreaterThan(0);
    // ...but it is enrolled for re-attempt, because the caller asked for it.
    expect(manager.getPending().map((s) => s.id)).toEqual([sub.id]);

    manager.disposeAll();
    expect(manager.getPending()).toHaveLength(0);
  });

  /** Live queries whose opening never answers: the executor accepted the socket but nothing comes back (#1016). */
  function hangingLive(disposed: { count: number }) {
    return () => new FakeLive('text', { open: 'hang', onDispose: () => { disposed.count += 1; } });
  }

  async function waitUntil(cond: () => boolean, ms = 2000): Promise<void> {
    const deadline = Date.now() + ms;
    while (!cond() && Date.now() < deadline) {
      await new Promise((r) => setTimeout(r, 10));
    }
  }

  it('times out a subscribe handshake the executor never answers, and keeps it pending', async () => {
    const disposed = { count: 0 };
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live: hangingLive(disposed),
      debounceMs: 10,
      subscribeTimeoutMs: 50,
      retryPendingMs: 60_000,
      onWake: () => {},
    });

    // Before the deadline existed this await never settled: the subscription
    // was recorded neither as active nor as pending, so the 30s re-attempt
    // never saw it and the caller's tool invocation died at the harness
    // timeout instead (#1016).
    await expect(manager.subscribe(sub)).rejects.toThrow(/timed out after 50ms/);

    expect(manager.has(sub.id)).toBe(false);
    expect(manager.getActive()).toHaveLength(0);
    expect(manager.getPending().map((s) => s.id)).toEqual([sub.id]);
    // The proxy is dropped so a late answer backs out instead of registering.
    expect(disposed.count).toBeGreaterThan(0);

    manager.disposeAll();
  });

  it('re-attempts a timed-out subscription and enrolls it once the executor answers', async () => {
    // A mention subscription opens two live queries per attempt: its text and mention queries.
    let opened = 0;
    const live = () => {
      opened += 1;
      return new FakeLive('text', { open: opened > 2 ? 'open' : 'hang' });
    };
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live,
      debounceMs: 10,
      subscribeTimeoutMs: 30,
      retryPendingMs: 30,
      onWake: () => {},
    });

    await expect(manager.subscribe(sub)).rejects.toThrow(/re-attempting within/);
    expect(manager.getPending()).toHaveLength(1);

    await waitUntil(() => manager.has(sub.id));
    expect(manager.has(sub.id)).toBe(true);
    expect(manager.getPending()).toHaveLength(0);
    expect(opened).toBe(4);

    manager.disposeAll();
  });

  it('cancels the subscribe call of a handshake it gives up on (#1595)', async () => {
    const disposed = { count: 0 };
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live: hangingLive(disposed),
      subscribeTimeoutMs: 30,
      retryPendingMs: 60_000,
      onWake: () => {},
    });

    await expect(manager.subscribe(sub)).rejects.toThrow(/timed out after 30ms/);
    // Both queries of the mention subscription: otherwise the executor keeps
    // computing their first results for nobody.
    expect(disposed.count).toBe(2);

    manager.disposeAll();
  });

  it('backs off between re-attempt rounds, up to maxRetryPendingMs (#1595)', async () => {
    jest.useFakeTimers();
    try {
      let opened = 0;
      const openedAt: number[] = [];
      const ProxyClass = () => {
        opened += 1;
        openedAt.push(Date.now());
        return new FakeLive('text', { open: new Error('Perspective fake-uuid not found') });
      };
      const manager = makeManager({
        perspectiveClient,
        logger: noopLogger(),
        live: ProxyClass,
        subscribeTimeoutMs: 0,
        retryPendingMs: 1000,
        maxRetryPendingMs: 4000,
        onWake: () => {},
      });
      await expect(manager.subscribe(sub)).rejects.toThrow(/re-attempting within 1s, then less often \(at most every 4s\)/);
      // Two live queries per attempt (text and mention query).
      const attempts = () => opened / 2;
      expect(attempts()).toBe(1);

      await jest.advanceTimersByTimeAsync(1000 + 2000 + 4000 + 4000);
      expect(attempts()).toBeGreaterThanOrEqual(5);
      // One timestamp per attempt (each opens two live queries at once); the first five.
      const at = openedAt.filter((_, i) => i % 2 === 0).slice(0, 5);
      const waits = at.slice(1).map((t, i) => t - at[i]);
      // Each wait is between half and all of 1 s, 2 s, 4 s, then the 4 s cap.
      const ceilings = [1000, 2000, 4000, 4000];
      waits.forEach((wait, i) => {
        expect(wait).toBeGreaterThanOrEqual(ceilings[i] / 2);
        expect(wait).toBeLessThanOrEqual(ceilings[i]);
      });

      // Enrolling (or dropping) the last pending subscription starts the backoff over.
      manager.dispose(sub.id);
      await expect(manager.subscribe(sub)).rejects.toThrow(/re-attempting within 1s/);
      manager.disposeAll();
    } finally {
      jest.useRealTimers();
    }
  });

  it('reports a subscription whose live query is re-opening as pending, and active again once it re-opened (#1595)', async () => {
    const statusListeners: ((status: any) => void)[] = [];
    let disposals = 0;
    const ProxyClass = () =>
      new FakeLive('text', {
        onDispose: () => { disposals += 1; },
        onStatus: (listener) => { statusListeners.push(listener); },
      });
    const persisted: string[][] = [];
    const warnings: string[] = [];
    const manager = makeManager({
      perspectiveClient,
      logger: { ...noopLogger(), warn: (msg: string) => { warnings.push(msg); } },
      live: ProxyClass,
      retryPendingMs: 60_000,
      onWake: () => {},
      onPersist: (subs) => { persisted.push(subs.map((s) => s.id)); },
    });
    await manager.subscribe(sub);
    expect(manager.getActive().map((s) => s.id)).toEqual([sub.id]);
    // The text query and the mention query.
    expect(statusListeners).toHaveLength(2);
    const [text, mention] = statusListeners;
    const notFound = new Error('Perspective fake-uuid not found');

    // Both queries lose their subscription with the executor restart.
    text({ state: 'reopening', error: notFound, retryInMs: 1000 });
    mention({ state: 'reopening', error: notFound, retryInMs: 1000 });
    expect(manager.has(sub.id)).toBe(false);
    expect(manager.getActive()).toHaveLength(0);
    expect(manager.getPending().map((s) => s.id)).toEqual([sub.id]);
    expect(warnings.filter((w) => w.includes('could not be re-opened'))).toHaveLength(1);

    // The queries retry themselves: the manager does not open new ones.
    await manager.retryPending();
    expect(disposals).toBe(0);

    // Still persisted, so a restart in the meantime restores it.
    (manager as any).persist();
    expect(persisted[persisted.length - 1]).toEqual([sub.id]);

    // Active again only once both are open.
    text({ state: 'open' });
    expect(manager.getActive()).toHaveLength(0);
    mention({ state: 'open' });
    expect(manager.getActive().map((s) => s.id)).toEqual([sub.id]);
    expect(manager.getPending()).toHaveLength(0);

    // A status from a subscription replaced since is ignored.
    await manager.subscribe(sub);
    text({ state: 'reopening', error: notFound, retryInMs: 1000 });
    expect(manager.getActive().map((s) => s.id)).toEqual([sub.id]);

    manager.disposeAll();
  });

  it('offers a wake held back while re-opening once the live query is open again, once (#1595)', async () => {
    const statusListeners: ((status: any) => void)[] = [];
    const delivers: Record<string, (result: any) => Promise<void>> = {};
    const ProxyClass = (_uuid: string, _query: string, className?: string | string[]) => {
      const path = pathOf(className);
      return new FakeLive(path, {
        onListen: (emit) => { delivers[path] = emit; },
        onStatus: (listener) => { statusListeners.push(listener); },
      });
    };
    const wakes: string[][] = [];
    let taken = false;
    const manager = makeManager({
      perspectiveClient: {
        querySparql: () => Promise.resolve([]),
        modelQuery: () => Promise.resolve({ instances: [], totalCount: 0 }),
      },
      logger: noopLogger(),
      live: ProxyClass,
      debounceMs: 10,
      retryPendingMs: 60_000,
      retryWakeMs: 20,
      onWake: (_sub, _result, mentions) => {
        wakes.push(mentions.map((m: any) => m.address));
        return taken;
      },
    } as any);
    await manager.subscribe(sub);

    // A mention whose wake is not taken: it is offered again in 20 ms.
    await delivers.text(result(named('test://m1')));
    await waitUntil(() => wakes.length === 1);
    // Before then the executor restarts, and both queries are re-opening.
    const notFound = new Error('Perspective fake-uuid not found');
    for (const listener of statusListeners) listener({ state: 'reopening', error: notFound, retryInMs: 1000 });
    taken = true;
    await new Promise((r) => setTimeout(r, 100));
    expect(wakes).toHaveLength(1);

    for (const listener of statusListeners) listener({ state: 'open' });
    await waitUntil(() => wakes.length === 2, 500);
    await new Promise((r) => setTimeout(r, 100));
    expect(wakes).toEqual([['test://m1'], ['test://m1']]);

    manager.disposeAll();
  });

  it('starts the re-attempt backoff over once a re-attempt empties the pending set (#1595)', async () => {
    jest.useFakeTimers();
    try {
      let refuse = true;
      const ProxyClass = () =>
        new FakeLive('text', { open: refuse ? new Error('Perspective fake-uuid not found') : 'open' });
      const manager = makeManager({
        perspectiveClient,
        logger: noopLogger(),
        live: ProxyClass,
        subscribeTimeoutMs: 0,
        retryPendingMs: 1000,
        maxRetryPendingMs: 8000,
        onWake: () => {},
      });
      await expect(manager.subscribe(sub)).rejects.toThrow(/re-attempting within 1s/);
      // Two rounds fail (1 s, 2 s); the third (within 4 s) gets through.
      await jest.advanceTimersByTimeAsync(1000 + 2000);
      refuse = false;
      await jest.advanceTimersByTimeAsync(4000);
      expect(manager.has(sub.id)).toBe(true);

      refuse = true;
      await expect(manager.subscribe({ ...sub, id: 'another' })).rejects.toThrow(/re-attempting within 1s/);
      manager.disposeAll();
    } finally {
      jest.useRealTimers();
    }
  });

  /**
   * Live queries for #1735: the mention query (over Mentioning) answers as `mention` says,
   * each text query (over TextContent) as the next of `text` says, the last one for every
   * attempt after. `hang` never answers the opening, `open` answers at once with `textResult`,
   * a number answers that many ms after the opening starts. Every one is kept in `made` (a
   * {@link FakeLive}: `at`, `disposed`, `disposedAt`, `deliver`).
   */
  function slowTextProxyClass(
    text: ('hang' | 'open' | number)[],
    mention: 'hang' | 'open' = 'open',
    textResult?: any,
  ) {
    const made: FakeLive[] = [];
    let textAttempts = 0;
    const ProxyClass = (_uuid: string, _query: string, className?: string | string[]) => {
      const path = pathOf(className);
      const behaviour = path === 'mentions' ? mention : text[Math.min(textAttempts++, text.length - 1)];
      const entry = new FakeLive(path, { open: behaviour, opening: path === 'text' ? textResult : undefined });
      made.push(entry);
      return entry;
    };
    const texts = () => made.filter((p) => p.path === 'text');
    const mentions = () => made.filter((p) => p.path === 'mentions');
    return { ProxyClass, made, texts, mentions };
  }

  /**
   * A manager over {@link slowTextProxyClass} with a 1 s handshake budget and 5 s re-attempts,
   * restored from `previousSeenMessages` when given. `persisted` holds what it last persisted.
   */
  function slowTextManager(ProxyClass: any, previousSeenMessages?: Record<string, string[]>) {
    const wakes: string[][] = [];
    const warnings: string[] = [];
    const infos: string[] = [];
    const debugs: string[] = [];
    const persisted: { subs: any[]; seen: Record<string, string[]> } = { subs: [], seen: {} };
    const manager = makeManager({
      previousSeenMessages,
      onPersist: (subs, seen) => {
        persisted.subs = subs.map((s) => ({ ...s }));
        persisted.seen = seen;
      },
      perspectiveClient: {
        modelQuery: () => Promise.resolve({ instances: [], totalCount: 0 }),
      },
      logger: {
        ...noopLogger(),
        info: (msg: string) => { infos.push(msg); },
        warn: (msg: string) => { warnings.push(msg); },
        debug: (msg: string) => { debugs.push(msg); },
      },
      live: ProxyClass,
      debounceMs: 10,
      subscribeTimeoutMs: 1000,
      retryPendingMs: 5000,
      maxRetryPendingMs: 20_000,
      onWake: (_sub, _result, mentions) => { wakes.push(mentions!.map((m) => m.address)); },
    });
    return { manager, wakes, warnings, infos, debugs, persisted };
  }

  describe('a text query slower than the handshake budget (#1735)', () => {
    beforeEach(() => { jest.useFakeTimers(); });
    afterEach(() => { jest.useRealTimers(); });

    it('listens through the mention query, and disposes the text query it gave up on', async () => {
      const proxies = slowTextProxyClass(['hang']);
      const { manager, wakes, warnings } = slowTextManager(proxies.ProxyClass);

      const subscribed = manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await subscribed;

      expect(manager.getActive().map((s) => s.id)).toEqual([sub.id]);
      expect(manager.getPending()).toHaveLength(0);
      expect(proxies.texts()[0].disposed).toEqual(['disposed']);
      expect(proxies.mentions()[0].disposed).toEqual([]);
      expect(warnings.filter((w) => w.includes('listening through the mention query only'))).toEqual([
        expect.stringMatching(
          new RegExp(`^\\[waker\\] ${sub.id}: text query failed \\(subscription opening timed out after 1000ms\\); listening through the mention query only, re-attempting the text query in \\d+s$`),
        ),
      ]);

      await proxies.mentions()[0].deliver!(result(mentionRow('test://m1')));
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://m1']]);

      manager.disposeAll();
    });

    it('re-attempts the text query alone, which joins the subscription once it opens, and wakes once per record', async () => {
      // A record the mention query woke on is in the text query's opening result too.
      const proxies = slowTextProxyClass(['hang', 'hang', 'open'], 'open', result(named('test://m1')));
      const { manager, wakes, warnings, infos } = slowTextManager(proxies.ProxyClass);

      const subscribed = manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await subscribed;
      await proxies.mentions()[0].deliver!(result(mentionRow('test://m1')));
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://m1']]);

      // The second attempt starts within 5 s and times out a second later.
      await jest.advanceTimersByTimeAsync(5000 + 1000);
      expect(proxies.texts()).toHaveLength(2);
      expect(proxies.texts()[1].disposed).toEqual(['disposed']);
      // The third, within 10 s (the wait doubled), opens.
      await jest.advanceTimersByTimeAsync(10_000);
      expect(proxies.texts()).toHaveLength(3);
      expect(proxies.texts()[2].disposed).toEqual([]);
      expect(infos.some((i) => i.includes('text query opened'))).toBe(true);
      // Only the mention query was ever opened again: the subscription was not.
      expect(proxies.mentions()).toHaveLength(1);
      // Warned once, when the subscription opened without it.
      expect(warnings.filter((w) => w.includes('text query failed'))).toHaveLength(1);
      expect(manager.getActive().map((s) => s.id)).toEqual([sub.id]);

      // Its results wake; a record the mention query woke on does not wake again.
      await proxies.texts()[2].deliver!(result(named('test://m1'), named('test://m2')));
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://m1'], ['test://m2']]);

      // No more attempts once it joined.
      await jest.advanceTimersByTimeAsync(60_000);
      expect(proxies.texts()).toHaveLength(3);

      // Disposing the subscription disposes the text query that joined.
      manager.dispose(sub.id);
      expect(proxies.texts()[2].disposed).toEqual(['disposed']);
    });

    it('stops re-attempting the text query once disposed, while waiting and while an attempt is in flight', async () => {
      // Disposed while waiting for the next attempt.
      const waiting = slowTextProxyClass(['hang', 'open']);
      const first = slowTextManager(waiting.ProxyClass);
      const subscribed = first.manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await subscribed;
      first.manager.dispose(sub.id);
      await jest.advanceTimersByTimeAsync(60_000);
      expect(waiting.texts()).toHaveLength(1);
      expect(jest.getTimerCount()).toBe(0);

      // Disposed during an attempt: the attempt's query is cancelled at once, and never joins.
      const inFlight = slowTextProxyClass(['hang']);
      const second = slowTextManager(inFlight.ProxyClass);
      const again = second.manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await again;
      // Up to the moment the second attempt starts (within 5 s), which then hangs.
      while (inFlight.texts().length < 2) await jest.advanceTimersByTimeAsync(100);
      expect(inFlight.texts()[1].disposed).toEqual([]);
      second.manager.disposeAll();
      expect(inFlight.texts()[1].disposed).toEqual(['disposed']);
      await jest.advanceTimersByTimeAsync(60_000);
      expect(inFlight.texts()).toHaveLength(2);
      // Each proxy disposed once, with its opening cancelled: none left behind.
      for (const p of inFlight.made) expect(p.disposed).toEqual(['disposed']);
      expect(jest.getTimerCount()).toBe(0);
    });

    /**
     * Review of #1737 (Lal): restored, with a seen set saved while only the mention query
     * listened, the text query's opening result was read as news, and every old mention found
     * only through its text woke the agent at once.
     */
    it('reads the text query\'s opening result as history after a restart until it has read it once', async () => {
      // Saved by a version without `textHistoryRead`: the seen set holds a mention link only.
      const saved = { ...sub };
      const proxies = slowTextProxyClass(
        ['hang', 'open'],
        'open',
        result(named('test://m1'), named('test://old1'), named('test://old2')),
      );
      const { manager, wakes, persisted } = slowTextManager(proxies.ProxyClass, { [sub.id]: ['test://m1'] });

      const subscribed = manager.subscribe(saved);
      await jest.advanceTimersByTimeAsync(1000);
      await subscribed;
      expect(persisted.subs.map((s) => [s.id, s.textHistoryRead])).toEqual([[sub.id, undefined]]);

      // The re-attempt within 5 s opens; its old matches are history.
      await jest.advanceTimersByTimeAsync(5000);
      expect(proxies.texts()).toHaveLength(2);
      expect(proxies.texts()[1].disposed).toEqual([]);
      await jest.advanceTimersByTimeAsync(1000);
      expect(wakes).toEqual([]);
      expect(persisted.subs.map((s) => [s.id, s.textHistoryRead])).toEqual([[sub.id, true]]);
      expect([...persisted.seen[sub.id]].sort()).toEqual(['test://m1', 'test://old1', 'test://old2']);
      // A later match wakes.
      await proxies.texts()[1].deliver!(result(named('test://old1'), named('test://new')));
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://new']]);
      manager.disposeAll();

      // The next start, from what it persisted: the text query has read its history, so a match
      // written while the waker was down wakes when the text query opens, here on a re-attempt.
      const next = slowTextProxyClass(
        ['hang', 'open'],
        'open',
        result(named('test://old1'), named('test://new'), named('test://downtime')),
      );
      const restarted = slowTextManager(next.ProxyClass, persisted.seen);
      const again = restarted.manager.subscribe(persisted.subs[0]);
      await jest.advanceTimersByTimeAsync(1000);
      await again;
      await jest.advanceTimersByTimeAsync(5000 + 10);
      expect(next.texts()).toHaveLength(2);
      expect(restarted.wakes).toEqual([['test://downtime']]);
      restarted.manager.disposeAll();
    });

    it('gives each text re-attempt twice the handshake budget of the one before, up to maxRetryPendingMs', async () => {
      // Answers after 1.5 budgets: the first re-attempt (1 s) times out, the second (2 s) opens.
      const slow = slowTextProxyClass(['hang', 1500]);
      const first = slowTextManager(slow.ProxyClass);
      const subscribed = first.manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await subscribed;
      await jest.advanceTimersByTimeAsync(5000 + 1000 + 10_000 + 2000);
      expect(slow.texts()).toHaveLength(3);
      expect(slow.texts()[1].disposed).toEqual(['disposed']);
      expect(slow.texts()[2].disposed).toEqual([]);
      expect(first.infos.some((i) => i.includes('text query opened'))).toBe(true);
      first.manager.disposeAll();

      // Never answers: the budget doubles up to maxRetryPendingMs (20 s) and stays there.
      const never = slowTextProxyClass(['hang']);
      const second = slowTextManager(never.ProxyClass);
      const again = second.manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await again;
      await jest.advanceTimersByTimeAsync(400_000);
      const budgets = second.debugs
        .map((d) => /text query failed again \(subscription opening timed out after (\d+)ms\)/.exec(d)?.[1])
        .filter((b) => b !== undefined)
        .map(Number);
      expect(budgets.slice(0, 8)).toEqual([1000, 2000, 4000, 8000, 16_000, 20_000, 20_000, 20_000]);
      // One attempt in flight at a time, each given up with its opening cancelled.
      for (const t of never.texts().slice(0, -1)) expect(t.disposed).toEqual(['disposed']);
      second.manager.disposeAll();
    });

    it('waits twice as long before each text re-attempt, up to maxRetryPendingMs', async () => {
      // The longest wait each time, so the waits are exact.
      const random = jest.spyOn(Math, 'random').mockReturnValue(1);
      try {
        const never = slowTextProxyClass(['hang']);
        const { manager } = slowTextManager(never.ProxyClass);
        const subscribed = manager.subscribe(sub);
        await jest.advanceTimersByTimeAsync(1000);
        await subscribed;
        await jest.advanceTimersByTimeAsync(300_000);
        const texts = never.texts();
        // From the moment an attempt is given up on to the start of the next.
        const waits = texts.slice(1).map((t, i) => t.at - texts[i].disposedAt!);
        expect(waits.slice(0, 6)).toEqual([5000, 10_000, 20_000, 20_000, 20_000, 20_000]);
        manager.disposeAll();
      } finally {
        random.mockRestore();
      }
    });

    it('drops a text re-attempt in flight when the subscription is opened again under its id', async () => {
      // The first re-attempt answers 0.5 s into its handshake, after the subscription is replaced.
      const proxies = slowTextProxyClass(['hang', 500, 'hang']);
      const { manager, infos } = slowTextManager(proxies.ProxyClass);
      const subscribed = manager.subscribe(sub);
      await jest.advanceTimersByTimeAsync(1000);
      await subscribed;
      while (proxies.texts().length < 2) await jest.advanceTimersByTimeAsync(100);
      const inFlight = proxies.texts()[1];
      expect(inFlight.disposed).toEqual([]);

      const resubscribed = manager.subscribe(sub);
      // Cancelled at once.
      expect(inFlight.disposed).toEqual(['disposed']);
      await jest.advanceTimersByTimeAsync(1000);
      await resubscribed;
      // It answered meanwhile, and never joined: nothing listens to it.
      expect(inFlight.deliver).toBeUndefined();
      expect(inFlight.disposed).toEqual(['disposed']);
      expect(infos.some((i) => i.includes('text query opened'))).toBe(false);
      expect(manager.getActive().map((s) => s.id)).toEqual([sub.id]);

      manager.disposeAll();
      await jest.advanceTimersByTimeAsync(60_000);
      expect(jest.getTimerCount()).toBe(0);
      for (const p of proxies.made) expect(p.disposed).toEqual(['disposed']);
    });

    it('fails the subscription, as before, when the mention query does not open', async () => {
      const proxies = slowTextProxyClass(['open'], 'hang');
      const { manager } = slowTextManager(proxies.ProxyClass);

      const subscribed = manager.subscribe(sub);
      subscribed.catch(() => {});
      await jest.advanceTimersByTimeAsync(1000);
      await expect(subscribed).rejects.toThrow(/subscription opening timed out after 1000ms/);
      expect(manager.getActive()).toHaveLength(0);
      expect(manager.getPending().map((s) => s.id)).toEqual([sub.id]);
      for (const p of proxies.made) expect(p.disposed).toEqual(['disposed']);

      manager.disposeAll();
    });
  });

  /**
   * Delivers one new mention (or each of the `deliveries` in turn, {@link toMentions}'s to the mention query) and returns
   * what it woke with, every model query the manager made (`[className, parsed query]`), any warnings and the
   * subscriptions it opened. `answer` gets each query's `parent` scope and returns the rows' ids, or a raw result to
   * hand back as is.
   */
  async function wakeWith(
    answer: (scope: any) => unknown,
    ancestorDepth?: number,
    address = 'test://message',
    deliveries: any[] = [result(named(address))],
  ) {
    const delivers: Record<string, (result: any) => Promise<void>> = {};
    const opened: any[][] = [];
    const ProxyClass = answeringLive(delivers, opened);
    const queries: [string, any][] = [];
    const warnings: string[] = [];
    const client = {
      querySparql: () => Promise.reject(new Error('the waker resolves containment through Container')),
      modelQuery: (_uuid: string, className: string, queryJson: string) => {
        const query = JSON.parse(queryJson);
        queries.push([className, query]);
        const rows = answer(query.parent);
        return Promise.resolve(
          Array.isArray(rows) ? { instances: rows.map((id) => ({ id })), totalCount: rows.length } : rows,
        );
      },
    };
    const wakes: any[] = [];
    const manager = makeManager({
      perspectiveClient: client,
      logger: { ...noopLogger(), warn: (msg: string) => { warnings.push(msg); } },
      live: ProxyClass,
      debounceMs: 10,
      retryPendingMs: 60_000,
      ...(ancestorDepth !== undefined ? { ancestorDepth } : {}),
      onWake: (_sub, _result, mentions) => { wakes.push(mentions); },
    });

    await manager.subscribe({ ...sub, id: 'mention-parents' });
    for (const delivery of deliveries) {
      await deliverTo(delivers, delivery);
      await new Promise((resolve) => setTimeout(resolve, 30));
    }
    await waitUntil(() => wakes.length > 0);
    manager.disposeAll();
    return { wakes, queries, warnings, opened };
  }

  it('does not offer a mention again while the wake that carries it is still being delivered', async () => {
    jest.useFakeTimers();
    try {
      const delivers: Record<string, (result: any) => Promise<void>> = {};
      const wakes: string[][] = [];
      let arrive: () => void = () => {};
      const manager = makeManager({
        perspectiveClient: { modelQuery: () => Promise.resolve({ instances: [], totalCount: 0 }) },
        logger: noopLogger(),
        live: answeringLive(delivers),
        debounceMs: 10,
        retryPendingMs: 60_000,
        // The first wake takes until `arrive`, as a slow delivery does.
        onWake: (_sub, _result, mentions) => {
          wakes.push(mentions!.map((m) => m.address));
          return wakes.length === 1 ? new Promise<void>((resolve) => { arrive = resolve; }) : undefined;
        },
      });
      await manager.subscribe({ ...sub, id: 'mention-slow' });
      await delivers.text(result(named('test://a')));
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://a']]);
      // The second mention's debounce ends while the first wake is still on its way.
      await delivers.text(result(named('test://a'), named('test://b')));
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://a']]);
      // What arrived meanwhile is offered once the first wake returns.
      arrive();
      await jest.advanceTimersByTimeAsync(10);
      expect(wakes).toEqual([['test://a'], ['test://b']]);
      manager.disposeAll();
    } finally {
      jest.useRealTimers();
    }
  });

  it('opens a mention subscription as two model queries, over TextContent and over Mentioning', async () => {
    const { opened } = await wakeWith(() => []);
    expect(opened).toEqual([
      [sub.perspective, sub.query, 'ad4m://TextContent'],
      [sub.perspective, sub.mentionQuery, 'ad4m://Mentioning'],
    ]);
  });

  it('refuses a mention subscription without its TextContent class, terms, DID or Mentioning query', async () => {
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live: () => { throw new Error('never opened'); },
      onWake: () => {},
    });
    // What older executors saved: SPARQL over `we://mention` links, a TextContent query over the
    // text alone, or one over TextContent's `mentions` and text (#1557).
    const none = { mentionQuery: undefined, mentionClass: undefined };
    const sparql = { ...sub, ...none, className: undefined, terms: undefined, did: undefined, query: 'SELECT ?source WHERE { }' };
    const textOnly = { ...sub, ...none, did: undefined };
    const oneQuery = { ...sub, ...none };
    const noClass = { ...sub, mentionClass: undefined };
    const noTerms = { ...sub, terms: [] };
    for (const old of [sparql, textOnly, oneQuery, noClass, noTerms]) {
      await expect(manager.subscribe(old)).rejects.toThrow('needs its TextContent class, terms, DID and Mentioning query');
    }
    expect(manager.getActive()).toEqual([]);
    expect(manager.getPending()).toEqual([]);
  });

  it('ignores a result that is not instances, and a row without an id', async () => {
    const { wakes, queries } = await wakeWith(() => [], 0, 'test://message', [
      [{ source: 'test://sparql-row' }],
      result(named('test://message'), { text: 'hi Data, no id' }),
    ]);
    expect(wakes).toEqual([[{ address: 'test://message', parents: [], ancestors: [], ...byOther, via: 'text' }]]);
    expect(queries).toHaveLength(1);
  });

  /**
   * Two queries, two paths. A row of the mention query (a verified mention link to the agent's DID that another
   * agent wrote) wakes as it is, whatever its text, or with none: WE's chip label ran into the next word ("@Datai"),
   * and a post's mention sits on its root, which has no text. A row of the text query wakes on a whole word only.
   * The executor's query already leaves out the agent's own, unverified and someone else's mention links; a row
   * carrying only such a link does not wake it here either.
   */
  it('wakes through a mention link whatever the record, and through the text on a whole word only', async () => {
    const h = await mentionHarness(100);
    await h.deliverMentions([
      mentionRow('test://post-root'),
      mentionRow('test://forged', OTHER, WRITTEN, false),
      mentionRow('test://own-link', ME),
      mentionRow('test://someone-else', OTHER, WRITTEN, true, 'did:key:zBob'),
    ]);
    await h.deliver(
      result(
        row('test://chip', '@Datai have taken a dump of prod'),
        row('test://spoken', 'Hey, data!'),
        row('test://metadata', 'the metadata is stale'),
        row('test://html-chip', `<p>hey <span class="we-mention" data-did="${ME}">@someone</span></p>`),
        row('test://html-attr', '<p data-type="mention">for someone else</p>'),
      ),
    );
    await waitUntil(() => h.wakes.length > 0, 1000);
    h.manager.disposeAll();
    expect(h.wakes.map((w: any) => w.map((m: any) => [m.address, m.via]))).toEqual([
      [
        ['test://post-root', 'mentions'],
        ['test://spoken', 'text'],
        ['test://html-chip', 'text'],
      ],
    ]);
  });

  /**
   * #1563: a mention wake says who wrote the link the mention is in, when, and whether its proof verified: the
   * newest mention link to the agent on the mention path, the newest text link another agent wrote that names it on
   * the text path. A record both queries return wakes once, through the query whose result arrives first.
   */
  it('carries the provenance of the link the mention is in, and wakes once for a record both paths find', async () => {
    const editor = { author: 'did:key:zEditor', timestamp: '2026-10-27T00:41:23.437Z', verified: true };
    const deliveries = [
      toMentions({
        id: 'test://both',
        __links: {
          mentions: [
            link(ME, 'did:key:zWriter', '2026-10-27T00:41:22.242Z'),
            link(ME, editor.author, editor.timestamp),
            link('did:key:zBob', 'did:key:zLater', '2026-10-27T00:42:00.000Z'),
          ],
        },
      }),
      result(
        row('test://both', 'hey Data', { text: [link(literal('hey Data'), 'did:key:zWriter', '2026-10-27T00:41:22.242Z')] }),
        row('test://named', 'Data, can you look?', {
          text: [
            link(literal('Data, can you look'), 'did:key:zWriter', '2026-10-27T00:40:00.000Z'),
            link(literal('Data, can you look?'), editor.author, '2026-10-27T00:40:30.000Z'),
            link(literal('Data, can you look? On it.'), ME, '2026-10-27T00:40:40.000Z'),
          ],
        }),
      ),
    ];
    const writersText = { author: 'did:key:zWriter', timestamp: '2026-10-27T00:41:22.242Z', verified: true, via: 'text' };
    for (const [order, both] of [
      [deliveries, { ...editor, via: 'mentions' }],
      [[...deliveries].reverse(), writersText],
    ] as const) {
      const h = await mentionHarness(100);
      for (const delivery of order) await h.deliverTo(delivery);
      await waitUntil(() => h.wakes.length > 0, 1000);
      await new Promise((r) => setTimeout(r, 150));
      h.manager.disposeAll();
      const editorsText = { ...editor, timestamp: '2026-10-27T00:40:30.000Z' };
      expect(h.wakes).toEqual([
        [
          { address: 'test://both', parents: [], ancestors: [], ...both },
          { address: 'test://named', parents: [], ancestors: [], ...editorsText, via: 'text' },
        ],
      ]);
    }
  });

  it('wakes once for a record both queries report while the first is still resolving its parents', async () => {
    // Parent resolution is slow, so the mention result runs while the text result is mid-way.
    const slow = () => new Promise((r) => setTimeout(() => r({ instances: [], totalCount: 0 }), 30));
    const h = await mentionHarness(10, undefined, { modelQuery: slow });
    await Promise.all([h.deliver(result(row('test://both', 'hey Data'))), h.deliverMentions([mentionRow('test://both')])]);
    await waitUntil(() => h.wakes.length > 0, 1000);
    await new Promise((r) => setTimeout(r, 50));
    h.manager.disposeAll();
    expect(h.wakes.map((w: any) => w.map((m: any) => [m.address, m.via]))).toEqual([[['test://both', 'text']]]);
  });

  it('wakes on a record once its mention link arrives, after its text alone did not, and only once', async () => {
    const h = await mentionHarness(10);
    await h.deliver(result(row('test://late-link', '@Datai have news'), named('test://named')));
    await waitUntil(() => h.wakes.length > 0, 1000);
    await h.deliverMentions([mentionRow('test://late-link'), mentionRow('test://named')]);
    await waitUntil(() => h.wakes.length > 1, 1000);
    await new Promise((r) => setTimeout(r, 30));
    h.manager.disposeAll();
    expect(h.wakes.map((w: any) => w.map((m: any) => [m.address, m.via]))).toEqual([
      [['test://named', 'text']],
      [['test://late-link', 'mentions']],
    ]);
  });

  /**
   * Containment as a map of child → holders, answered as the executor's `Container` answers: a
   * step in returns each id's holders, a transitive walk in returns everything above the ids,
   * breadth first, each once, never an anchor, up to `maxDepth`.
   */
  const tree = (holders: Record<string, string[]>) => (scope: any) => {
    const anchors: string[] = scope.ids;
    if (!scope.transitive) return [...new Set(anchors.flatMap((id) => holders[id] ?? []))];
    const out: string[] = [];
    const seen = new Set(anchors);
    let level = anchors;
    for (let depth = 0; level.length && depth < (scope.maxDepth ?? Infinity); depth++) {
      const next = level.flatMap((id) => holders[id] ?? []).filter((h) => !seen.has(h) && (seen.add(h), true));
      out.push(...next);
      level = next;
    }
    return out;
  };

  it('asks Container for what holds a new mention, one step in', async () => {
    const { wakes, queries } = await wakeWith(() => ['test://parent']);
    expect(queries[0]).toEqual([
      'ad4m://Container',
      { parent: { ids: ['test://message'], direction: 'in' }, properties: [] },
    ]);
    expect(wakes).toEqual([[{ address: 'test://message', parents: ['test://parent'], ancestors: [], ...byOther, via: 'text' }]]);
  });

  it('reports no parents, without a warning, when the executor returns no instances', async () => {
    const { wakes, warnings } = await wakeWith(() => true);
    expect(wakes).toEqual([[{ address: 'test://message', parents: [], ancestors: [], ...byOther, via: 'text' }]]);
    expect(warnings).toEqual([]);
  });

  it('deduplicates two result rows for the same record in one mention pass', async () => {
    const { wakes, queries } = await wakeWith(() => [], undefined, 'addr://msg-1', [
      result(named('addr://msg-1'), named('addr://msg-1')),
    ]);
    expect(wakes).toEqual([[{ address: 'addr://msg-1', parents: [], ancestors: [], ...byOther, via: 'text' }]]);
    // The parent lookup runs once, not once per row.
    expect(queries).toHaveLength(1);
  });

  /** A mention subscription whose results the test pushes by hand, with the wakes it produced. */
  async function mentionHarness(
    debounceMs: number,
    onWake?: (mentions: any) => unknown,
    // What each query holds when it opens (the proxies' `result`), and what a restart restored.
    opening?: {
      initial?: any;
      initialMentions?: any[];
      previousSeen?: Record<string, string[]>;
      /** Whether the restored subscription was saved after its text query read its history. */
      textHistoryRead?: boolean;
      modelQuery?: (uuid: string, className: string, queryJson: string) => Promise<any>;
    },
  ) {
    const delivers: Record<string, (result: any) => Promise<void>> = {};
    const ProxyClass = answeringLive(delivers, [], {
      text: opening?.initial,
      mentions: opening?.initialMentions && result(...opening.initialMentions),
    });
    const wakes: any[] = [];
    const persistedSeen: string[][] = [];
    const manager = makeManager({
      perspectiveClient: {
        querySparql: () => Promise.resolve([]),
        modelQuery: opening?.modelQuery ?? (() => Promise.resolve({ instances: [], totalCount: 0 })),
      },
      logger: noopLogger(),
      live: ProxyClass,
      debounceMs,
      retryPendingMs: 60_000,
      retryWakeMs: 20,
      onWake: (_sub, _result, mentions) => {
        wakes.push(mentions);
        return onWake?.(mentions);
      },
      onPersist: (_subs, seen) => { persistedSeen.push(seen['mention-harness'] ?? []); },
      previousSeenMessages: opening?.previousSeen,
    } as any);
    await manager.subscribe({
      ...sub,
      id: 'mention-harness',
      ...(opening?.textHistoryRead !== undefined ? { textHistoryRead: opening.textHistoryRead } : {}),
    });
    const msg = (...ids: string[]) => result(...ids.map(named));
    return {
      manager,
      deliver: (r: any) => delivers.text(r),
      deliverMentions: (rows: any[]) => delivers.mentions(result(...rows)),
      deliverTo: (delivery: any) => deliverTo(delivers, delivery),
      msg,
      wakes,
      persistedSeen,
    };
  }

  /**
   * Live test 2026-10-21 (T13b): a mention written while the gateway was down. The subscription
   * opened after the restart already holds it, but the waker only listened for later changes.
   */
  it('wakes on a mention the restored subscription already holds when it opens', async () => {
    const msg = (...ids: string[]) => result(...ids.map(named));
    const h = await mentionHarness(10, undefined, {
      initial: msg('test://during-downtime', 'test://old', 'test://posted'),
      // The mention query opens first: a record both hold wakes through its mention link.
      initialMentions: [mentionRow('test://posted'), mentionRow('test://old')],
      previousSeen: { 'mention-harness': ['test://old'] },
      textHistoryRead: true,
    });
    await waitUntil(() => h.wakes.length > 0, 1000);
    h.manager.disposeAll();
    expect(h.wakes.map((w: any) => w.map((m: any) => [m.address, m.via]))).toEqual([
      [
        ['test://posted', 'mentions'],
        ['test://during-downtime', 'text'],
      ],
    ]);
  });

  it('takes the mentions a new subscription opens on as history, and wakes only on later ones', async () => {
    const h = await mentionHarness(10, undefined, {
      initial: result(named('test://old')),
    });
    await h.deliver(h.msg('test://new', 'test://old'));
    await waitUntil(() => h.wakes.length > 0, 1000);
    await new Promise((r) => setTimeout(r, 30));
    h.manager.disposeAll();
    expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://new']]);
  });

  /**
   * Review of #1737 (CodeRabbit): a result whose parents were still resolving when the
   * subscription was opened again under its id wrote its seen set over the new one's, and woke.
   */
  it('writes nothing and wakes for nothing when the subscription is replaced during a parent lookup', async () => {
    let lookups = 0;
    let resolveFirst: (rows: any) => void = () => {};
    const delivers: Record<string, (result: any) => Promise<void>> = {};
    const wakes: string[][] = [];
    const manager = makeManager({
      perspectiveClient: {
        modelQuery: () =>
          ++lookups === 1
            ? new Promise((r) => { resolveFirst = r; })
            : Promise.resolve({ instances: [], totalCount: 0 }),
      },
      logger: noopLogger(),
      live: answeringLive(delivers),
      debounceMs: 10,
      retryPendingMs: 60_000,
      onWake: (_sub, _result, mentions) => { wakes.push(mentions!.map((m) => m.address)); },
    });
    const replaced = { ...sub, id: 'mention-replaced' };
    await manager.subscribe(replaced);
    const stale = delivers.text(result(named('test://a')));
    await waitUntil(() => lookups === 1, 1000);

    await manager.subscribe(replaced);
    resolveFirst({ instances: [], totalCount: 0 });
    await stale;
    await new Promise((r) => setTimeout(r, 50));
    expect(wakes).toEqual([]);

    // The new subscription has not seen it: its own result wakes for it.
    await delivers.text(result(named('test://a')));
    await waitUntil(() => wakes.length > 0, 1000);
    expect(wakes).toEqual([['test://a']]);
    manager.disposeAll();
  });

  /** Review of #1512 (Lal): B was persisted as seen while its parents were still resolving. */
  it('does not persist a mention still resolving its parents when an earlier wake lands', async () => {
    let landA: (delivered: boolean) => void = () => {};
    let resolveB: () => void = () => {};
    let bLookupStarted = false;
    const h = await mentionHarness(
      10,
      () => (h.wakes.length === 1 ? new Promise((r) => { landA = r; }) : true),
      {
        // A's lookups answer at once; B's waits until the test lets it go.
        modelQuery: (_uuid: string, _className: string, queryJson: string) => {
          const empty = { instances: [], totalCount: 0 };
          if (!JSON.parse(queryJson).parent?.ids?.includes('test://b')) return Promise.resolve(empty);
          bLookupStarted = true;
          return new Promise((r) => { resolveB = () => r(empty); });
        },
      },
    );
    await h.deliver(h.msg('test://a'));
    await waitUntil(() => h.wakes.length === 1, 1000);
    const bHandled = h.deliver(h.msg('test://b', 'test://a'));
    await waitUntil(() => bLookupStarted, 1000);
    expect(bLookupStarted).toBe(true);
    landA(true);
    await waitUntil(() => h.persistedSeen.some((seen) => seen.includes('test://a')), 1000);
    expect(h.persistedSeen.at(-1)).toEqual(['test://a']);
    resolveB();
    await bHandled;
    await waitUntil(() => h.persistedSeen.some((seen) => seen.includes('test://b')), 1000);
    h.manager.disposeAll();
    expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://a'], ['test://b']]);
  });

  it('names every mention that arrived inside one debounce window in the wake', async () => {
    const h = await mentionHarness(100);
    await h.deliver(h.msg('test://a'));
    await new Promise((r) => setTimeout(r, 20));
    await h.deliver(h.msg('test://b', 'test://a'));
    await waitUntil(() => h.wakes.length > 0, 1000);
    await new Promise((r) => setTimeout(r, 150));
    h.manager.disposeAll();
    expect(h.wakes).toHaveLength(1);
    expect(h.wakes[0].map((m: any) => m.address).sort()).toEqual(['test://a', 'test://b']);
  });

  /**
   * Live test 2026-10-21 (T13): a mention reached the waker while the gateway drained for a
   * restart; the wake POST answered 503, the mention was persisted as seen and never woke anyone.
   */
  it('does not persist a mention as seen when its wake was not delivered, and retries it', async () => {
    let accept = false;
    const h = await mentionHarness(10, () => Promise.resolve(accept));
    await h.deliver(h.msg('test://lost'));
    await waitUntil(() => h.wakes.length > 0, 1000);
    await new Promise((r) => setTimeout(r, 30));
    expect(h.persistedSeen.every((seen) => !seen.includes('test://lost'))).toBe(true);
    accept = true;
    await waitUntil(() => h.persistedSeen.some((seen) => seen.includes('test://lost')), 5000);
    h.manager.disposeAll();
    expect(h.wakes.length).toBeGreaterThan(1);
    expect(h.wakes.at(-1).map((m: any) => m.address)).toEqual(['test://lost']);
    expect(h.persistedSeen.some((seen) => seen.includes('test://lost'))).toBe(true);
  });

  /**
   * Test 11 (#1446): a mention under a message held by a We block. The block is a parent beside
   * the channel that holds the message by has_child; the chain above both comes back nearest
   * first, from one bounded walk in from the parents.
   */
  it('reports every container holding a mention, and the chain above, nearest first', async () => {
    const { wakes, queries } = await wakeWith(
      tree({
        'test://message': ['test://channel', 'test://block'],
        'test://block': ['test://call'],
        'test://call': ['test://space'],
        'test://space': ['ad4m://self'],
      }),
    );
    expect(wakes).toEqual([
      [
        {
          address: 'test://message',
          parents: ['test://channel', 'test://block'],
          ancestors: ['test://call', 'test://space', 'ad4m://self'],
          ...byOther,
          via: 'text',
        },
      ],
    ]);
    expect(queries).toHaveLength(2);
    expect(queries[1]).toEqual([
      'ad4m://Container',
      {
        parent: { ids: ['test://channel', 'test://block'], direction: 'in', transitive: true, maxDepth: 3 },
        properties: [],
      },
    ]);
  });

  /**
   * A composition carries its parts' text (a message its blocks, a document its paragraphs), so a
   * name in a part matches twice: the record and the part. The agent is told once, about the
   * record, under the record's own parents.
   */
  describe('a mention whose words its holder already carries', () => {
    const composition = tree({
      'test://message/text': ['test://message'],
      'test://message': ['test://call'],
    });
    const said = 'Data, can you take the notes?';

    it('wakes once, through the holder', async () => {
      const { wakes } = await wakeWith(composition, 0, 'test://message', [
        result(row('test://message/text', said), row('test://message', said)),
      ]);
      expect(wakes).toEqual([[{ address: 'test://message', parents: ['test://call'], ancestors: [], ...byOther, via: 'text' }]]);
    });

    // "metadata".includes("data") is true, and that used to settle the part. The holder does not
    // carry the word Data, so the part is its own mention.
    it('wakes for a part whose text is a word inside the holder\'s longer word', async () => {
      const holder = {
        id: 'test://holder',
        text: 'metadata',
        __links: {
          text: [link(literal('metadata'), OTHER, WRITTEN)],
          mentions: [link(ME, OTHER, WRITTEN)],
        },
      };
      const { wakes } = await wakeWith(tree({ 'test://part': ['test://holder'] }), 0, 'test://part', [
        result(holder, row('test://part', 'Data')),
      ]);
      expect(wakes.flat().map((m: any) => m.address).sort()).toEqual(['test://holder', 'test://part']);
    });

    it('does not wake for a part whose whole word the holder carries', async () => {
      const { wakes } = await wakeWith(tree({ 'test://part': ['test://holder'] }), 0, 'test://part', [
        result(row('test://holder', 'Hello Data'), row('test://part', 'Data')),
      ]);
      expect(wakes.flat().map((m: any) => m.address)).toEqual(['test://holder']);
    });

    it('wakes for a holder whose text does not hold the words: a place, not the same words', async () => {
      const { wakes } = await wakeWith(
        tree({ 'test://message': ['test://channel'] }),
        0,
        'test://message',
        [result(row('test://channel', "Data's room"), row('test://message', 'hi Data!'))],
      );
      expect(wakes[0].map((m: any) => m.address).sort()).toEqual(['test://channel', 'test://message']);
    });

    it('wakes for the part when no result carried the holder', async () => {
      const { wakes } = await wakeWith(composition, 0, 'test://message', [result(row('test://message/text', said))]);
      expect(wakes).toEqual([[{ address: 'test://message/text', parents: ['test://message'], ancestors: [], ...byOther, via: 'text' }]]);
    });

    it('wakes for a part whose text is a word inside a holder already woken for', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({
          instances: tree({ 'test://part': ['test://holder'] })(JSON.parse(queryJson).parent).map((id: string) => ({ id })),
        });
      const h = await mentionHarness(10, undefined, { modelQuery: containers });
      const holder = {
        id: 'test://holder',
        text: 'metadata',
        __links: {
          text: [link(literal('metadata'), OTHER, WRITTEN)],
          mentions: [link(ME, OTHER, WRITTEN)],
        },
      };
      await h.deliver(result(holder));
      await waitUntil(() => h.wakes.length > 0, 1000);
      await h.deliver(result(holder, row('test://part', 'Data')));
      await waitUntil(() => h.wakes.length > 1, 1000);
      h.manager.disposeAll();
      expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://holder'], ['test://part']]);
    });

    it('does not wake again for a part that arrives after its holder was woken for', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({ instances: composition(JSON.parse(queryJson).parent).map((id) => ({ id })) });
      const h = await mentionHarness(10, undefined, { modelQuery: containers });
      await h.deliver(result(row('test://message', said)));
      await waitUntil(() => h.wakes.length > 0, 1000);
      // The holder's row again, beside its part: the text query reports the window it holds.
      await h.deliver(result(row('test://message', said), row('test://message/text', said), named('test://other')));
      await waitUntil(() => h.wakes.length > 1, 1000);
      await new Promise((r) => setTimeout(r, 50));
      h.manager.disposeAll();
      expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://message'], ['test://other']]);
      expect(h.persistedSeen.at(-1)).toEqual(expect.arrayContaining(['test://message', 'test://message/text', 'test://other']));
    });

    it('records a wake made only of parts as delivered, without calling onWake', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({ instances: composition(JSON.parse(queryJson).parent).map((id) => ({ id })) });
      const h = await mentionHarness(10, undefined, { modelQuery: containers });
      await h.deliver(result(row('test://message', said)));
      await waitUntil(() => h.wakes.length > 0, 1000);
      await h.deliver(result(row('test://message', said), row('test://message/text', said)));
      await waitUntil(() => h.persistedSeen.some((seen) => seen.includes('test://message/text')), 1000);
      h.manager.disposeAll();
      expect(h.wakes).toHaveLength(1);
    });

    // The holder was woken for with its first words; the words added to it since are news, though
    // the holder's text holds them now.
    it('wakes for a part whose words were added to its holder after the holder was woken for', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({ instances: composition(JSON.parse(queryJson).parent).map((id) => ({ id })) });
      const h = await mentionHarness(10, undefined, { modelQuery: containers });
      await h.deliver(result(row('test://message', said)));
      await waitUntil(() => h.wakes.length > 0, 1000);
      const added = 'Data, and the summary too.';
      await h.deliver(result(row('test://message', `${said} ${added}`), row('test://message/text', added)));
      await waitUntil(() => h.wakes.length > 1, 1000);
      h.manager.disposeAll();
      expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://message'], ['test://message/text']]);
    });

    // The holder's words change while its wake is in flight: the agent was told the words the wake
    // carried, so a part with the words added meanwhile is news.
    it('wakes for a part whose words reached its holder while the holder\'s wake was in flight', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({ instances: composition(JSON.parse(queryJson).parent).map((id) => ({ id })) });
      let release!: () => void;
      const held = new Promise<void>((r) => { release = r; });
      let first = true;
      const h = await mentionHarness(10, () => {
        if (!first) return;
        first = false;
        return held;
      }, { modelQuery: containers });
      await h.deliver(result(row('test://message', said)));
      await waitUntil(() => h.wakes.length > 0, 1000);
      const added = 'Data, and the summary too.';
      await h.deliver(result(row('test://message', `${said} ${added}`)));
      release();
      await new Promise((r) => setTimeout(r, 30));
      await h.deliver(result(row('test://message', `${said} ${added}`), row('test://message/text', added)));
      await waitUntil(() => h.wakes.length > 1, 1000);
      h.manager.disposeAll();
      expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://message'], ['test://message/text']]);
    });

    // A row whose text reads empty forgets the holder's words: they no longer cover a part.
    it('wakes for a part when its holder\'s text was emptied before the wake', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({ instances: composition(JSON.parse(queryJson).parent).map((id) => ({ id })) });
      const h = await mentionHarness(100, undefined, { modelQuery: containers });
      await h.deliver(result(row('test://message', said)));
      await h.deliver(result({ id: 'test://message', text: '' }, row('test://message/text', said)));
      await waitUntil(() => h.wakes.length > 0, 1000);
      h.manager.disposeAll();
      expect(h.wakes[0].map((m: any) => m.address).sort()).toEqual(['test://message', 'test://message/text']);
    });

    // Two records with the same words, each under the other: each is a part of the other, and the
    // agent is woken once, for the least address, not for neither.
    it('wakes once for records that hold one another round', async () => {
      const { wakes } = await wakeWith(
        tree({ 'test://b': ['test://a'], 'test://a': ['test://b'] }),
        0,
        'test://a',
        [result(row('test://b', said), row('test://a', said))],
      );
      expect(wakes.map((w: any[]) => w.map((m: any) => m.address))).toEqual([['test://a']]);
    });

    // The order a wake covers is the holder's first or both together: a part delivered first woke
    // the agent already, and its holder wakes it again.
    it('wakes for the part and then its holder when the part arrives first', async () => {
      const containers = (_uuid: string, _class: string, queryJson: string) =>
        Promise.resolve({ instances: composition(JSON.parse(queryJson).parent).map((id) => ({ id })) });
      const h = await mentionHarness(10, undefined, { modelQuery: containers });
      await h.deliver(result(row('test://message/text', said)));
      await waitUntil(() => h.wakes.length > 0, 1000);
      await h.deliver(result(row('test://message/text', said), row('test://message', said)));
      await waitUntil(() => h.wakes.length > 1, 1000);
      h.manager.disposeAll();
      expect(h.wakes.map((w: any) => w.map((m: any) => m.address))).toEqual([['test://message/text'], ['test://message']]);
    });
  });

  it('bounds the walk by ancestorDepth, and never reports the mention itself', async () => {
    const holders = {
      'test://message': ['test://a'],
      'test://a': ['test://b'],
      'test://b': ['test://c'],
      'test://c': ['test://message'],
    };
    const { wakes } = await wakeWith(tree(holders), 5);
    // c leads back to the message: it is the mention, not something above it.
    expect(wakes[0][0].ancestors).toEqual(['test://b', 'test://c']);
    const shallow = await wakeWith(tree(holders), 1);
    expect(shallow.wakes[0][0].ancestors).toEqual(['test://b']);
    const none = await wakeWith(tree(holders), 0);
    expect(none.wakes[0][0].ancestors).toEqual([]);
    expect(none.queries).toHaveLength(1);
  });

  it('sends an address with query syntax in it as data', async () => {
    const address = 'test://bad> . ?s ?p ?o . #';
    const { wakes, queries } = await wakeWith(() => [], 3, address);
    expect(queries[0][1].parent.ids).toEqual([address]);
    expect(wakes[0][0]).toEqual({ address, parents: [], ancestors: [], ...byOther, via: 'text' });
  });

  // The one test over the real LiveQuery: the executor's reply is the opening value (`initial`,
  // history), and only a later update wakes.
  it('takes the executor\'s opening values as history, through a real LiveQuery, and wakes on a later change', async () => {
    const updates: ((update: any) => void)[] = [];
    const replies: Record<string, any> = {
      'ad4m://TextContent': result(named('test://old')),
      'ad4m://Mentioning': result(),
    };
    const ids: Record<string, string> = {};
    const client = {
      modelQuery: () => Promise.resolve({ instances: [], totalCount: 0 }),
      onQueryUpdate: (cb: (update: any) => void) => { updates.push(cb); return () => {}; },
      onReconnect: () => () => {},
      disposeQuerySubscription: () => Promise.resolve(),
      resyncSubscription: () => Promise.resolve(),
      subscribe: (_uuid: string, target: any) => {
        const subscriptionId = `s-${Object.keys(ids).length}`;
        ids[target.className] = subscriptionId;
        return Promise.resolve({ subscriptionId, revision: 0, result: replies[target.className] });
      },
    };
    const wakes: string[][] = [];
    const manager = new WakerSubscriptionManager({
      perspectiveClient: client,
      logger: noopLogger(),
      debounceMs: 10,
      retryPendingMs: 60_000,
      onWake: (_sub, _result, mentions) => { wakes.push(mentions!.map((m) => m.address)); },
    } as any);
    await manager.subscribe(sub);
    await new Promise((r) => setTimeout(r, 50));
    // The opening value held test://old: history, no wake.
    expect(wakes).toEqual([]);

    for (const update of updates) {
      update({ subscriptionId: ids['ad4m://TextContent'], revision: 1, result: result(named('test://old'), named('test://new')) });
    }
    await waitUntil(() => wakes.length > 0, 1000);
    manager.disposeAll();
    expect(wakes).toEqual([['test://new']]);
  });

  // A handle that applied an update before the manager listened delivers a snapshot that is not
  // `initial`; the manager still reads it as the opening result, as history.
  it('takes a result the handle already updated to before listening as history', async () => {
    const delivers: Record<string, (result: any) => Promise<void>> = {};
    const wakes: string[][] = [];
    const manager = makeManager({
      perspectiveClient: { querySparql: () => Promise.resolve([]), modelQuery: () => Promise.resolve({ instances: [], totalCount: 0 }) },
      logger: noopLogger(),
      live: (_uuid: string, _query: string, className?: string | string[]) => {
        const path = pathOf(className);
        return new FakeLive(path, {
          opening: path === 'text' ? result(named('test://old')) : result(),
          initial: false,
          onListen: (emit) => { delivers[path] = emit; },
        });
      },
      debounceMs: 10,
      retryPendingMs: 60_000,
      onWake: (_sub: any, _result: any, mentions: any) => { wakes.push(mentions!.map((m: any) => m.address)); },
    });
    await manager.subscribe({ ...sub, id: 'mention-history' });
    await new Promise((r) => setTimeout(r, 50));
    manager.disposeAll();
    expect(wakes).toEqual([]);
  });

  // After a restart the mention query's opening result is news, and its parent lookups take a
  // while; the text query is read after them. A change the text query delivers meanwhile is
  // part of its opening result, history until it has read its history once.
  it('takes a result the handle delivers before its opening read as history', async () => {
    const delivers: Record<string, (result: any) => Promise<void>> = {};
    let release!: () => void;
    const held = new Promise<void>((r) => { release = r; });
    const wakes: string[][] = [];
    let lookups = 0;
    const manager = makeManager({
      perspectiveClient: {
        querySparql: () => { lookups++; return held.then(() => []); },
        modelQuery: () => { lookups++; return held.then(() => ({ instances: [], totalCount: 0 })); },
      },
      logger: noopLogger(),
      live: answeringLive(delivers, [], { text: undefined, mentions: result(mentionRow('test://seen')) }),
      debounceMs: 10,
      retryPendingMs: 60_000,
      onWake: (_sub: any, _result: any, mentions: any) => { wakes.push(mentions!.map((m: any) => m.address)); },
      previousSeenMessages: { 'mention-window': [] },
    } as any);
    const subscribed = manager.subscribe({ ...sub, id: 'mention-window', textHistoryRead: false });
    // The mention query's opening read is waiting on its lookups.
    await waitUntil(() => !!delivers.text && lookups > 0, 1000);
    await delivers.text(result(named('test://old')));
    release();
    await subscribed;
    await new Promise((r) => setTimeout(r, 50));
    manager.disposeAll();
    expect(wakes).toEqual([['test://seen']]);
  });

  // A failed re-open republishes the same data with `reopening` set, and recovery again: not news.
  it('does not wake on a snapshot that holds the data it already read', async () => {
    let deliver: ((result: any) => Promise<void>) | undefined;
    const wakes: any[] = [];
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live: () => new FakeLive('text', { onListen: (emit) => { deliver = emit; } }),
      debounceMs: 10,
      onWake: (_sub: any, result: any) => { wakes.push(result); },
    });
    await manager.subscribe({
      id: 'channel-status',
      type: 'channel-messages',
      perspective: 'fake-uuid',
      channel: 'test://call',
      query: '{}',
      className: 'ad4m://Container',
    });
    const rows = { instances: [{ id: 'test://call', children: ['test://block'] }], totalCount: 1 };
    for (let i = 0; i < 3; i++) {
      await deliver!(rows);
      await new Promise((r) => setTimeout(r, 40));
    }
    manager.disposeAll();
    expect(wakes).toHaveLength(1);
  });

  it('reads a model subscription by row id', async () => {
    let deliver: ((result: any) => Promise<void>) | undefined;
    const constructed: any[][] = [];
    const ProxyClass = (uuid: string, query: string, className?: string | string[]) => {
      constructed.push([uuid, query, className]);
      return new FakeLive('text', { onListen: (emit) => { deliver = emit; } });
    };
    const wakes: any[] = [];
    const manager = makeManager({
      perspectiveClient,
      logger: noopLogger(),
      live: ProxyClass,
      debounceMs: 10,
      onWake: (_sub, result) => { wakes.push(result); },
    });
    const query = JSON.stringify({ where: { id: 'test://call' }, properties: ['children'] });
    await manager.subscribe({
      id: 'children-of-call',
      type: 'channel-messages',
      perspective: 'fake-uuid',
      channel: 'test://call',
      query,
      className: 'ad4m://Container',
    });
    expect(constructed[0]).toEqual(['fake-uuid', query, 'ad4m://Container']);
    await deliver!({ instances: [{ id: 'test://call', children: ['test://block'] }], totalCount: 1 });
    await waitUntil(() => wakes.length > 0);
    expect(wakes[0].instances[0].children).toEqual(['test://block']);
    // Not a model result: ignored.
    await deliver!([{ source: 'x' }]);
    manager.disposeAll();
  });

  it('names the operator as the fix for a locked executor, on both message shapes', () => {
    // Current executor message (post-#973) and the older internal error must
    // both map to the same hint, and the hint must point at the executor's operator —
    // a remote agent cannot unlock someone else's executor.
    const current = hintFor('RPC error 403: Executor is locked: the wallet has not been unlocked since the last restart.');
    const legacy = hintFor('RPC error 403: main key not found');
    for (const hint of [current, legacy]) {
      expect(hint).toContain('executor is locked');
      expect(hint).toContain('operator');
    }
    expect(hintFor('connection refused')).toBe('');
  });
});

describe('carriesWords', () => {
  it('matches the part only on word boundaries', () => {
    expect(carriesWords('metadata', 'data')).toBe(false);
    expect(carriesWords('hello data', 'data')).toBe(true);
    expect(carriesWords('data, can you take the notes?', 'data, can you take the notes?')).toBe(true);
    expect(carriesWords("data's room", 'hi data!')).toBe(false);
  });
});

/** Ported from #1459 through dev's whole-word check, which the text path keeps. */
describe('holdsAWholeWordTerm', () => {
  it.each([
    ['hi Data!', true],
    ['the metadata is stale', false],
    ['DATA, look', true],
    ['a database row', false],
    ['@data', true],
    ["Data's turn", true],
    ['@Datai have taken a dump', false],
    ['<p>ask <b>Data</b></p>', true],
    ['<p data-type="mention">someone</p>', false],
    [`<a data-type="mention" href="${ME}">@x</a>`, true],
  ])('%s -> %s', (text, expected) => {
    expect(holdsAWholeWordTerm(text, ['Data', ME])).toBe(expected);
  });

  it('reads a bounded prefix, so a long run of unclosed openers cannot stall the waker', () => {
    const bot = ['Data', 'did:key:zBot'];
    // Unbounded, each of these took seconds: every unclosed opener scans to the end. The bound
    // itself is pinned below without a clock ("past it, it does not"), so a busy runner
    // cannot fail this test.
    for (const opener of ['<script>', '<style>', '<!--']) {
      expect(holdsAWholeWordTerm('the metadata ' + opener.repeat(125_000), bot)).toBe(false);
      expect(holdsAWholeWordTerm('hey Data ' + opener.repeat(125_000), bot)).toBe(true);
    }
    // Within the limit a long message still wakes, by name and by DID target.
    const filler = 'lorem ipsum '.repeat(1000);
    expect(holdsAWholeWordTerm(filler + 'ask Data', bot)).toBe(true);
    expect(holdsAWholeWordTerm(`${filler}<a href="did:key:zBot">@Bot</a>`, bot)).toBe(true);
    // Past it, it does not.
    expect(holdsAWholeWordTerm('x'.repeat(MENTION_TEXT_LIMIT) + ' Data', bot)).toBe(false);
  });
});

describe('mentionOf', () => {
  const sub = { did: ME, terms: ['Data', ME] };

  it('takes a verified mention link to the agent by someone else, with no text', () => {
    expect(mentionOf(mentionRow('x'), sub)).toEqual({ ...byOther, via: 'mentions' });
  });

  it("refuses a mention link that is the agent's own, unverified or someone else's", () => {
    for (const mention of [mentionRow('x', ME), mentionRow('x', OTHER, WRITTEN, false), mentionRow('x', OTHER, WRITTEN, true, 'did:key:zBob')]) {
      expect(mentionOf(mention, sub)).toBeNull();
    }
  });

  it('needs the DID for the mention path', () => {
    expect(mentionOf(mentionRow('x'), { terms: ['Data'] })).toBeNull();
  });

  it('takes a whole-word text mention in a link another agent wrote', () => {
    expect(mentionOf(row('x', 'hi Data'), sub)).toEqual({ ...byOther, via: 'text' });
    expect(mentionOf(row('x', '@Datai have taken a dump'), sub)).toBeNull();
    expect(mentionOf(row('x', 'hi Data', { text: [link(literal('hi Data'), ME, WRITTEN)] }), sub)).toBeNull();
  });

  /**
   * The executor answers with the record when any of its text links matches, hydrates `text`
   * from the newest one whoever wrote it, and lists every text link (Rust
   * `a_mention_rows_text_and_its_text_links_can_come_from_different_links`). The text path
   * reads each link's own text, so the link it reports is one whose text names the agent.
   */
  describe('through the text, the link that names the agent', () => {
    const t = (minute: number) => `2026-10-27T00:4${minute}:00.000Z`;

    it('is not one whose text only holds a term as a substring', () => {
      const line = row('x', 'Data', {
        text: [link(literal('the metadata is stale'), OTHER, t(1)), link(literal('Data'), ME, t(2))],
      });
      expect(mentionOf(line, sub)).toBeNull();
    });

    it('is the newest one another agent wrote that names it, not the newest one another agent wrote', () => {
      const line = row('x', 'Data, can you look? on it', {
        text: [
          link(literal('Data, can you look?'), OTHER, t(1)),
          link(literal('lunch?'), 'did:key:zLater', t(2)),
          link(literal('Data, can you look? on it'), ME, t(3)),
        ],
      });
      expect(mentionOf(line, sub)).toEqual({ author: OTHER, timestamp: t(1), verified: true, via: 'text' });
    });

    it('counts only while the record\'s text, the newest link\'s, names it too', () => {
      const line = row('x', 'lunch?', {
        text: [link(literal('hi Data'), OTHER, t(1)), link(literal('lunch?'), 'did:key:zLater', t(2))],
      });
      expect(mentionOf(line, sub)).toBeNull();
    });

    it('is a verified one, and without one the record is no mention', () => {
      expect(mentionOf(row('x', 'hi Data', { text: [] }), sub)).toBeNull();
      expect(mentionOf(row('x', 'hi Data', { text: [link(literal('hi Data'), OTHER, t(1), false)] }), sub)).toBeNull();
    });

    it('reads the text a link holds as the executor does', () => {
      const expression = `literal:json:${encodeURIComponent(
        JSON.stringify({ author: OTHER, timestamp: t(1), data: 'hi Data', proof: {} }),
      )}`;
      for (const target of [literal('hi Data'), expression, 'hi Data']) {
        expect(mentionOf(row('x', 'hi Data', { text: [link(target, OTHER, t(1))] }), sub)).toEqual({
          author: OTHER,
          timestamp: t(1),
          verified: true,
          via: 'text',
        });
      }
      expect(mentionOf(row('x', 'hi Data', { text: [link('literal:string:%E0%A4%A', OTHER, t(1))] }), sub)).toBeNull();
    });
  });
});
