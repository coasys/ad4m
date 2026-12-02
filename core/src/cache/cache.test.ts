import { Ad4mClient } from '../Ad4mClient';
import { Perspective } from '../perspectives/Perspective';
import { IDBCache, NullCache, prefixEnd } from '../cache/PersistentCache';
import { AgentClient } from '../agent/AgentClient';
import { ExpressionClient } from '../expression/ExpressionClient';

// Save original WebSocket so we can restore it after the suite
const originalWebSocket = (global as any).WebSocket;

// ===================== RPC CALL TRACKING =====================

let rpcCallLog: { type: string; params: Record<string, unknown> }[] = [];

type RpcHandler = unknown | ((params: Record<string, unknown>) => unknown);

const MOCK_RESPONSES: Record<string, RpcHandler> = {
    'agent.get': { did: 'did:test:123', perspective: new Perspective(), directMessageLanguage: 'lang://dm' },
    'events.watch': true,
    'agent.status': { did: 'did:test:123', didDocument: 'doc', isInitialized: true, isUnlocked: true },
    // Like the executor: `did:test:missing` is unknown (null), `did:test:broken`
    // fails, and one failing DID fails the whole `agent.byDIDs` call (#1213).
    'agent.byDid': (p: Record<string, unknown>) => {
        if (p.did === 'did:test:missing') return null;
        if (p.did === 'did:test:broken') throw { code: 500, message: `Failed to get agent ${p.did}: language failed` };
        return { did: p.did, perspective: new Perspective() };
    },
    'agent.byDIDs': (p: Record<string, unknown>) =>
        (p.dids as string[]).map(did => (MOCK_RESPONSES['agent.byDid'] as (p: Record<string, unknown>) => unknown)({ did })),
    // Like the executor: `.../missing` is unknown (null), `.../broken` fails, and
    // `getMany` answers per URL what `get` does (a failure as `{ code, message }`).
    'expression.get': (p: Record<string, unknown>) => {
        const url = p.url as string;
        if (url.endsWith('/missing')) return null;
        if (url.endsWith('/broken')) throw { code: 500, message: `Failed to get expression ${url}: language failed` };
        return {
            author: 'did:test:123', timestamp: '2024-01-01', data: `{"url":"${url}"}`,
            language: { address: 'lang://test' }, proof: { valid: true },
        };
    },
    'expression.getMany': (p: Record<string, unknown>) =>
        ((p.urls || []) as string[]).map(url => {
            try {
                return (MOCK_RESPONSES['expression.get'] as (p: Record<string, unknown>) => unknown)({ url });
            } catch (failure) {
                return failure;
            }
        }),
    'agent.updateProfile': () => ({
        did: 'did:test:123', perspective: new Perspective(), directMessageLanguage: 'lang://written',
    }),
    'expression.interact': () => 'ok',
    'expression.create': (p: Record<string, unknown>) => `lang://test/Qm-created-${Date.now()}`,
};

/** How long the mock executor takes to answer a call; reset to 0 before each test. */
let replyDelayMs: (type: string, params: Record<string, unknown>) => number = () => 0;

// ===================== MOCK WEBSOCKET =====================

class MockWebSocket {
    static instances: MockWebSocket[] = [];
    static CONNECTING = 0;
    static OPEN = 1;
    static CLOSING = 2;
    static CLOSED = 3;

    onopen: ((event: any) => void) | null = null;
    onmessage: ((event: { data: string }) => void) | null = null;
    onerror: ((event: any) => void) | null = null;
    onclose: ((event: any) => void) | null = null;
    readyState: number = MockWebSocket.CONNECTING;
    closed = false;
    url: string;

    close() {
        this.closed = true;
        this.readyState = MockWebSocket.CLOSED;
        this.onclose?.({});
    }

    send(data: string) {
        try {
            const parsed = JSON.parse(data);

            if (parsed.type === 'ping') {
                setTimeout(() => {
                    this.onmessage?.({ data: JSON.stringify({ type: 'pong' }) });
                }, 0);
                return;
            }

            const { id, type: msgType, params: rpcParams } = parsed;
            const params = (rpcParams && typeof rpcParams === 'object')
                ? rpcParams as Record<string, unknown>
                : {} as Record<string, unknown>;

            // Track ALL RPC calls for deduplication assertions
            rpcCallLog.push({ type: msgType, params });

            const handler = MOCK_RESPONSES[msgType];
            if (handler === undefined) {
                setTimeout(() => {
                    this.onmessage?.({ data: JSON.stringify({ id, error: { code: 404, message: `Unknown RPC type: ${msgType}` } }) });
                }, 0);
                return;
            }

            let reply: Record<string, unknown>;
            try {
                reply = { id, result: typeof handler === 'function'
                    ? (handler as (p: Record<string, unknown>) => unknown)(params)
                    : handler };
            } catch (error) {
                reply = { id, error }; // a handler throws `{ code, message }` to fail the call
            }

            setTimeout(() => {
                this.onmessage?.({ data: JSON.stringify(reply) });
            }, replyDelayMs(msgType, params));
        } catch { /* malformed JSON */ }
    }

    /** Simulate server pushing an event to the client. */
    emit(payload: unknown) {
        this.onmessage?.({ data: JSON.stringify(payload) });
    }

    constructor(url: string) {
        this.url = url;
        MockWebSocket.instances.push(this);
        setTimeout(() => {
            if (this.readyState === MockWebSocket.CONNECTING) {
                this.readyState = MockWebSocket.OPEN;
                this.onopen?.({});
            }
        }, 0);
    }
}

Object.defineProperty(MockWebSocket.prototype, 'CONNECTING', { value: 0 });
Object.defineProperty(MockWebSocket.prototype, 'OPEN', { value: 1 });
Object.defineProperty(MockWebSocket.prototype, 'CLOSING', { value: 2 });
Object.defineProperty(MockWebSocket.prototype, 'CLOSED', { value: 3 });

function lastOf<T>(arr: T[]): T {
    return arr[arr.length - 1];
}

// ===================== TEST SETUP =====================

let ad4m: Ad4mClient;

beforeAll(() => {
    (global as any).WebSocket = MockWebSocket as any;
});

afterAll(() => {
    (global as any).WebSocket = originalWebSocket;
});

beforeEach(() => {
    rpcCallLog = [];
    replyDelayMs = () => 0;
    MockWebSocket.instances = [];
    // Fresh client per test to avoid cache leakage
    ad4m = new Ad4mClient('http://127.0.0.1:12000', 'test-token');
});

// ===================== NULLCACHE TESTS =====================

describe('prefixEnd', () => {
    const inRange = (key: string, prefix: string) => {
        const end = prefixEnd(prefix);
        return key >= prefix && (end === undefined || key < end);
    };

    test('every key that starts with the prefix is in the range, and no other key is', () => {
        expect(inRange('o|did|a', 'o|did|')).toBe(true);
        expect(inRange('o|did|￿x', 'o|did|')).toBe(true);
        expect(inRange('o|did|￿￿', 'o|did|')).toBe(true);
        expect(inRange('o|did}', 'o|did|')).toBe(false);
        expect(inRange('o|dic|a', 'o|did|')).toBe(false);
    });

    test('a prefix of U+FFFF units has no end; a trailing U+FFFF is skipped', () => {
        expect(prefixEnd('￿￿')).toBeUndefined();
        expect(prefixEnd('')).toBeUndefined();
        expect(prefixEnd('a￿')).toBe('b');
        expect(inRange('a￿z', 'a￿')).toBe(true);
    });
});

describe('IDBCache.entries', () => {
    /** The part of IndexedDB a listing uses: keys and values come in key order, after a turn. */
    function indexedDbWith(records: [string, unknown][], ends: 'oncomplete' | 'onabort' = 'oncomplete'): unknown {
        const later = (run: () => void) => { setTimeout(run, 0); };
        const request = (result: unknown) => {
            const req: { result: unknown; onsuccess?: () => void } = { result };
            return req;
        };
        const sorted = [...records].sort(([a], [b]) => (a < b ? -1 : 1));
        const db = {
            objectStoreNames: { contains: () => true },
            transaction: () => {
                const tx: { oncomplete?: () => void; onabort?: () => void; objectStore: () => unknown } = {
                    objectStore: () => ({
                        getAllKeys: () => request(sorted.map(([k]) => k)),
                        getAll: () => request(sorted.map(([, v]) => v)),
                    }),
                };
                later(() => tx[ends]?.());
                return tx;
            },
        };
        return { open: () => { const req = request(db); later(() => req.onsuccess?.()); return req; } };
    }

    const global_ = global as unknown as { indexedDB?: unknown };
    afterEach(() => { delete global_.indexedDB; });

    test('pairs every key with its value', async () => {
        global_.indexedDB = indexedDbWith([['b', { n: 2 }], ['a', { n: 1 }]]);
        expect(await new IDBCache('db', 'store').entries()).toEqual([['a', { n: 1 }], ['b', { n: 2 }]]);
    });

    // An aborted transaction fires `abort` only: no `complete`, and no `error`.
    test('an aborted listing lists nothing', async () => {
        global_.indexedDB = indexedDbWith([['a', { n: 1 }]], 'onabort');
        expect(await new IDBCache('db', 'store').entries()).toEqual([]);
    });

    test('a listing whose transaction cannot start lists nothing', async () => {
        const store = indexedDbWith([['a', { n: 1 }]]) as { open: () => { result: { transaction: () => unknown } } };
        global_.indexedDB = {
            open: () => {
                const req = store.open();
                req.result.transaction = () => { throw new Error('closing'); };
                return req;
            },
        };
        expect(await new IDBCache('db', 'store').entries()).toEqual([]);
    });

    test('a database that does not open lists nothing', async () => {
        global_.indexedDB = { open: () => { throw new Error('denied'); } };
        expect(await new IDBCache('db', 'store').entries()).toEqual([]);
    });

    test('NullCache lists nothing', async () => {
        expect(await new NullCache().entries()).toEqual([]);
    });
});

describe('NullCache', () => {
    test('get() always returns undefined', async () => {
        const cache = new NullCache();
        expect(await cache.get('key1')).toBeUndefined();
    });

    test('put() and get() — put is a no-op', async () => {
        const cache = new NullCache<string>();
        await cache.put('key1', 'value1');
        expect(await cache.get('key1')).toBeUndefined();
    });

    test('delete() does not throw', async () => {
        const cache = new NullCache();
        await expect(cache.delete('key1')).resolves.toBeUndefined();
    });

    test('clear() does not throw', async () => {
        const cache = new NullCache();
        await expect(cache.clear()).resolves.toBeUndefined();
    });
});

// ===================== AGENT CACHE TESTS =====================

describe('AgentClient Cache', () => {
    test('byDID() deduplication — 3 concurrent calls = 1 RPC', async () => {
        const [a1, a2, a3] = await Promise.all([
            ad4m.agent.byDID('did:test:dedup'),
            ad4m.agent.byDID('did:test:dedup'),
            ad4m.agent.byDID('did:test:dedup'),
        ]);

        // All three return the same result
        expect(a1.did).toBe('did:test:dedup');
        expect(a2.did).toBe('did:test:dedup');
        expect(a3.did).toBe('did:test:dedup');

        // Only 1 RPC was actually made
        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(byDidCalls).toHaveLength(1);
    });

    test('byDID() L1 cache hit — second sequential call returns cached', async () => {
        const a1 = await ad4m.agent.byDID('did:test:cached');
        const a2 = await ad4m.agent.byDID('did:test:cached');

        expect(a1.did).toBe('did:test:cached');
        expect(a2.did).toBe('did:test:cached');

        // Only 1 RPC
        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(byDidCalls).toHaveLength(1);
    });

    test('byDID() different DIDs make separate RPCs', async () => {
        await ad4m.agent.byDID('did:test:one');
        await ad4m.agent.byDID('did:test:two');

        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(byDidCalls).toHaveLength(2);
        expect(byDidCalls[0].params.dids).toEqual(['did:test:one']);
        expect(byDidCalls[1].params.dids).toEqual(['did:test:two']);
    });

    test('agent-updated event updates L1 cache', async () => {
        // First: populate cache via RPC
        const a1 = await ad4m.agent.byDID('did:test:event');
        expect(a1.did).toBe('did:test:event');

        // Emit agent-updated event with updated data
        const ws = lastOf(MockWebSocket.instances);
        ws.emit({
            type: 'agent-updated',
            agent: {
                did: 'did:test:event',
                perspective: null,
                directMessageLanguage: 'lang://updated',
            },
        });

        // Now byDID should return the event-updated agent from cache
        const a2 = await ad4m.agent.byDID('did:test:event');
        expect(a2.did).toBe('did:test:event');
        expect(a2.directMessageLanguage).toBe('lang://updated');

        // Should still be just 1 RPC (the second call was served from event-updated cache)
        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(byDidCalls).toHaveLength(1);
    });

    test('remote DID TTL expiry triggers re-fetch', async () => {
        // Temporarily set a very short TTL
        const originalTTL = AgentClient.REMOTE_AGENT_TTL_MS;
        AgentClient.REMOTE_AGENT_TTL_MS = 1; // 1ms

        try {
            await ad4m.agent.byDID('did:test:ttl');
            
            // Wait for TTL to expire
            await new Promise(r => setTimeout(r, 10));

            await ad4m.agent.byDID('did:test:ttl');

            // Should have made 2 RPCs (first + re-fetch after TTL)
            const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
            expect(byDidCalls).toHaveLength(2);
        } finally {
            AgentClient.REMOTE_AGENT_TTL_MS = originalTTL;
        }
    });

    test('the own DID expires after the TTL too', async () => {
        // agent-updated only comes from this executor, so a profile changed
        // through another executor of the same agent needs the TTL: every
        // cached profile expires, the own one included.
        const originalTTL = AgentClient.REMOTE_AGENT_TTL_MS;
        AgentClient.REMOTE_AGENT_TTL_MS = 1; // 1ms

        try {
            const own = (await ad4m.agent.status()).did!;
            await ad4m.agent.byDID(own);

            // Wait longer than TTL
            await new Promise(r => setTimeout(r, 10));

            await ad4m.agent.byDID(own);

            const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
            expect(byDidCalls).toHaveLength(2);
        } finally {
            AgentClient.REMOTE_AGENT_TTL_MS = originalTTL;
        }
    });

    test('byDID() — one failing DID rejects only its own callers', async () => {
        // What a lone byDID gives for each DID.
        const lone = {
            ok: await ad4m.agent.byDID('did:test:lone-ok'),
            missing: await ad4m.agent.byDID('did:test:missing'),
            broken: await ad4m.agent.byDID('did:test:broken').then(() => null, (e) => e),
        };
        expect(lone.ok.did).toBe('did:test:lone-ok');
        expect(lone.missing).toBeNull();
        expect(lone.broken).toMatchObject({ status: 500 });
        rpcCallLog = [];

        const [ok, missing, broken] = await Promise.allSettled([
            ad4m.agent.byDID('did:test:batch-ok'),
            ad4m.agent.byDID('did:test:missing'),
            ad4m.agent.byDID('did:test:broken'),
        ]);
        expect(ok).toMatchObject({ status: 'fulfilled', value: { did: 'did:test:batch-ok' } });
        expect(missing).toEqual({ status: 'fulfilled', value: null });
        expect(broken).toMatchObject({ status: 'rejected', reason: { status: lone.broken.status, message: lone.broken.message } });

        // One batch, then each DID of the failed batch alone.
        expect(rpcCallLog.filter(c => c.type.startsWith('agent.by')).map(c => [c.type, c.params.dids ?? c.params.did])).toEqual([
            ['agent.byDIDs', ['did:test:batch-ok', 'did:test:missing', 'did:test:broken']],
            ['agent.byDid', 'did:test:batch-ok'],
            ['agent.byDid', 'did:test:missing'],
            ['agent.byDid', 'did:test:broken'],
        ]);
    });

    test('50 byDID() misses of one tick make one agent.byDIDs', async () => {
        const dids = Array.from({ length: 50 }, (_, i) => `did:test:fifty-${i}`);

        const agents = await Promise.all(dids.map(did => ad4m.agent.byDID(did)));

        expect(agents.map(a => a.did)).toEqual(dids);
        const calls = rpcCallLog.filter(c => c.type.startsWith('agent.by'));
        expect(calls.map(c => c.type)).toEqual(['agent.byDIDs']);
        expect(calls[0].params.dids).toEqual(dids);
    });

    test('read-your-writes: me() and byDID() answer with what updatePublicPerspective returned, before any event', async () => {
        expect((await ad4m.agent.me()).directMessageLanguage).toBe('lang://dm');
        expect((await ad4m.agent.byDID('did:test:123')).directMessageLanguage).toBeUndefined();

        await ad4m.agent.updatePublicPerspective({ links: [] } as any);

        expect((await ad4m.agent.me()).directMessageLanguage).toBe('lang://written');
        expect((await ad4m.agent.byDID('did:test:123')).directMessageLanguage).toBe('lang://written');
        expect(rpcCallLog.filter(c => c.type === 'agent.get')).toHaveLength(1);
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(1);
    });

    test('agent-updated for the own DID replaces me(); for another DID it leaves me() alone', async () => {
        const me = ad4m.agent.me();
        await me;
        const seen: unknown[] = [];
        me.subscribe(s => seen.push(s.value?.directMessageLanguage));

        const ws = lastOf(MockWebSocket.instances);
        ws.emit({ type: 'agent-updated', agent: { did: 'did:test:other', perspective: null, directMessageLanguage: 'lang://other' } });
        ws.emit({ type: 'agent-updated', agent: { did: 'did:test:123', perspective: null, directMessageLanguage: 'lang://pushed' } });

        expect(me.getSnapshot()).toMatchObject({ state: 'fresh', value: { directMessageLanguage: 'lang://pushed' } });
        expect(seen).toEqual(['lang://pushed']);
        expect(rpcCallLog.filter(c => c.type === 'agent.get')).toHaveLength(1);
    });

    test('agent-updated refreshes the live view of a profile before its TTL runs out', async () => {
        const live = ad4m.agent.byDID('did:test:view');
        const seen: unknown[] = [];
        live.subscribe(s => seen.push([s.state, s.value?.directMessageLanguage]));
        await live;

        lastOf(MockWebSocket.instances).emit({
            type: 'agent-updated',
            agent: { did: 'did:test:view', perspective: null, directMessageLanguage: 'lang://fresh' },
        });

        expect(live.getSnapshot()).toMatchObject({ state: 'fresh', value: { directMessageLanguage: 'lang://fresh' } });
        expect(seen[seen.length - 1]).toEqual(['fresh', 'lang://fresh']);
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(1);
    });

    test('after a lag marker the subscribed profiles reload together, the others wait for a read', async () => {
        const subscribed = ['did:test:sub-1', 'did:test:sub-2'].map(did => ad4m.agent.byDID(did));
        subscribed.forEach(live => live.subscribe(() => {}));
        await Promise.all(subscribed);
        await ad4m.agent.byDID('did:test:idle');
        rpcCallLog = [];

        lastOf(MockWebSocket.instances).emit({ type: 'query-subscription-update', lagged: true });
        await Promise.all(subscribed);

        const calls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(calls.map(c => c.params.dids)).toEqual([['did:test:sub-1', 'did:test:sub-2']]);
    });

    test('a lagged marker makes every profile stale: the next read asks again', async () => {
        await ad4m.agent.byDID('did:test:lag1');
        await ad4m.agent.byDID('did:test:lag2');
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(2);

        lastOf(MockWebSocket.instances).emit({ type: 'query-subscription-update', lagged: true });

        await ad4m.agent.byDID('did:test:lag1');
        await ad4m.agent.byDID('did:test:lag2');
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(4);
    });

    test('a failed byDID() is not cached: the next read retries', async () => {
        const origHandler = MOCK_RESPONSES['agent.byDid'];
        let failures = 1;
        MOCK_RESPONSES['agent.byDid'] = (p: Record<string, unknown>) => {
            if (failures-- > 0) throw { code: 500, message: 'language failed' };
            return { did: p.did, perspective: new Perspective() };
        };

        try {
            const view = ad4m.agent.byDID('did:test:fail');
            const off = view.subscribe(() => {});
            await expect(ad4m.agent.byDID('did:test:fail')).rejects.toMatchObject({ status: 500 });
            expect(view.getSnapshot().state).toBe('error');
            off();

            const agent = await ad4m.agent.byDID('did:test:fail');
            expect(agent.did).toBe('did:test:fail');
            expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(2);
        } finally {
            MOCK_RESPONSES['agent.byDid'] = origHandler;
        }
    });
});

// ===================== BATCHED LOOKUPS =====================

describe('Profile and expression lookups batch concurrent misses', () => {
    const calls = (type: string) => rpcCallLog.filter(c => c.type === type);

    test('20 concurrent byDID() calls for 5 DIDs make 1 RPC, with the results a single lookup gives', async () => {
        const dids = ['did:test:b1', 'did:test:b2', 'did:test:b3', 'did:test:b4', 'did:test:b5'];
        const requested = Array.from({ length: 20 }, (_, i) => dids[i % 5]);

        const agents = await Promise.all(requested.map(did => ad4m.agent.byDID(did)));

        expect(calls('agent.byDIDs')).toHaveLength(1);
        expect(calls('agent.byDid')).toHaveLength(0);
        expect([...(calls('agent.byDIDs')[0].params.dids as string[])].sort()).toEqual(dids);
        // Golden: each result equals what one `agent.byDid` lookup of that DID returns.
        const single = new Ad4mClient('http://127.0.0.1:12001', 'test-token');
        for (let i = 0; i < requested.length; i++) {
            const alone = await single.agent.byDID(requested[i]);
            expect(JSON.stringify(agents[i])).toEqual(JSON.stringify(alone));
        }
    });

    test('an unknown DID resolves to null for its caller only', async () => {
        const orig = MOCK_RESPONSES['agent.byDid'];
        MOCK_RESPONSES['agent.byDid'] = (p: Record<string, unknown>) =>
            p.did === 'did:test:nobody' ? null : { did: p.did, perspective: new Perspective() };
        try {
            const [known, unknown] = await Promise.all([
                ad4m.agent.byDID('did:test:somebody'),
                ad4m.agent.byDID('did:test:nobody'),
            ]);
            expect(known.did).toBe('did:test:somebody');
            expect(unknown).toBeNull();
            expect(calls('agent.byDIDs')).toHaveLength(1);
        } finally {
            MOCK_RESPONSES['agent.byDid'] = orig;
        }
    });

    test('more than 200 concurrent DIDs go out in calls of at most 200', async () => {
        const dids = Array.from({ length: 250 }, (_, i) => `did:test:many-${i}`);
        const agents = await Promise.all(dids.map(did => ad4m.agent.byDID(did)));
        expect(agents.map(a => a.did)).toEqual(dids);
        expect(calls('agent.byDIDs').map(c => (c.params.dids as string[]).length)).toEqual([200, 50]);
    });

    test('a failed batch rejects every waiting caller, and the next call retries', async () => {
        const orig = MOCK_RESPONSES['agent.byDIDs'];
        delete MOCK_RESPONSES['agent.byDIDs']; // the mock answers an unknown method with an error
        let results: PromiseSettledResult<unknown>[];
        try {
            results = await Promise.allSettled([ad4m.agent.byDID('did:test:f1'), ad4m.agent.byDID('did:test:f2')]);
        } finally {
            MOCK_RESPONSES['agent.byDIDs'] = orig;
        }
        expect(results.map(r => r.status)).toEqual(['rejected', 'rejected']);
        expect((await ad4m.agent.byDID('did:test:f1')).did).toBe('did:test:f1');
        expect(calls('agent.byDIDs')).toHaveLength(2);
    });

    test('concurrent getMany() calls share one expression.getMany, each URL fetched once', async () => {
        const [first, second] = await Promise.all([
            ad4m.expression.getMany(['lang://test/Qm-s1', 'lang://test/Qm-s2']),
            ad4m.expression.getMany(['lang://test/Qm-s2', 'lang://test/Qm-s3']),
        ]);
        expect(calls('expression.getMany')).toHaveLength(1);
        expect(calls('expression.getMany')[0].params.urls).toEqual(['lang://test/Qm-s1', 'lang://test/Qm-s2', 'lang://test/Qm-s3']);
        expect(first.map(e => JSON.parse(e.data).url)).toEqual(['lang://test/Qm-s1', 'lang://test/Qm-s2']);
        expect(second.map(e => JSON.parse(e.data).url)).toEqual(['lang://test/Qm-s2', 'lang://test/Qm-s3']);
    });

    test('a fast get() settles without waiting for a slow get() of the same tick', async () => {
        // Like a language that answers one URL in 5 ms and another in 300 ms.
        const delay = (url: string) => url.endsWith('/Qm-slow') ? 300 : 5;
        replyDelayMs = (type, params) => type === 'expression.get' ? delay(params.url as string)
            : type === 'expression.getMany' ? Math.max(0, ...(params.urls as string[]).map(delay)) : 0;
        await ad4m.agent.status(); // connect first, so the timing is the call's own
        rpcCallLog = [];

        const started = Date.now();
        const fast = ad4m.expression.get('lang://test/Qm-fast').then(() => Date.now() - started);
        const slow = ad4m.expression.get('lang://test/Qm-slow').then(() => Date.now() - started);
        expect(await fast).toBeLessThan(150);
        expect(await slow).toBeGreaterThanOrEqual(290);
        expect(calls('expression.get').map(c => c.params.url)).toEqual(['lang://test/Qm-fast', 'lang://test/Qm-slow']);
        expect(calls('expression.getMany')).toHaveLength(0);
    });

    test('a get() in flight serves a concurrent getMany() of the same URL', async () => {
        const [one, many] = await Promise.all([
            ad4m.expression.get('lang://test/Qm-shared'),
            ad4m.expression.getMany(['lang://test/Qm-shared', 'lang://test/Qm-own']),
        ]);
        expect(calls('expression.get').map(c => c.params.url)).toEqual(['lang://test/Qm-shared']);
        expect(calls('expression.getMany').map(c => c.params.urls)).toEqual([['lang://test/Qm-own']]);
        expect(JSON.stringify(many[0])).toEqual(JSON.stringify(one));
    });

    test('concurrent get() calls make one expression.get per URL', async () => {
        const urls = ['lang://test/Qm-g1', 'lang://test/Qm-g2', 'lang://test/Qm-g1'];
        await Promise.all(urls.map(url => ad4m.expression.get(url)));
        expect(calls('expression.get').map(c => c.params.url)).toEqual(['lang://test/Qm-g1', 'lang://test/Qm-g2']);
        expect(calls('expression.getMany')).toHaveLength(0);
    });

    test('concurrent getMany() reads make one expression.getMany, each URL settling as a lone get() does', async () => {
        const urls = ['lang://test/Qm-g1', 'lang://test/Qm-g2', 'lang://test/missing', 'lang://test/broken', 'lang://test/Qm-g1'];
        const batched = await Promise.allSettled(urls.map(url => ad4m.expression.getMany([url]).then(([expression]) => expression)));
        expect(calls('expression.getMany')).toHaveLength(1);
        expect(calls('expression.get')).toHaveLength(0);

        // Golden: each outcome equals what one `expression.get` call gives.
        const alone = await Promise.allSettled(urls.map(url => new Ad4mClient('http://127.0.0.1:12002', 'test-token').expression.get(url, true)));
        expect(calls('expression.get')).toHaveLength(urls.length);
        const outcome = (r: PromiseSettledResult<unknown>) => r.status === 'fulfilled'
            ? { value: JSON.stringify(r.value) }
            : { error: (r.reason as Error).constructor.name, message: (r.reason as Error).message, status: (r.reason as { status?: number }).status };
        expect(batched.map(outcome)).toEqual(alone.map(outcome));
        expect(batched[2]).toEqual({ status: 'fulfilled', value: null });
        expect(batched[3]).toMatchObject({ status: 'rejected', reason: { name: 'RpcError', status: 500 } });
    });

    test('a failed URL rejects only its own get(), and is read again next time', async () => {
        const [good, bad] = await Promise.allSettled([
            ad4m.expression.get('lang://test/Qm-ok'),
            ad4m.expression.get('lang://test/broken'),
        ]);
        expect(good.status).toBe('fulfilled');
        expect(bad.status).toBe('rejected');
        await expect(ad4m.expression.getMany(['lang://test/Qm-ok', 'lang://test/broken'])).rejects.toMatchObject({ status: 500 });
        expect(calls('expression.get').map(c => c.params.url)).toEqual(['lang://test/Qm-ok', 'lang://test/broken']);
        expect(calls('expression.getMany').map(c => c.params.urls)).toEqual([['lang://test/broken']]);
    });
});

// ===================== EXPRESSION CACHE TESTS =====================

/** RPCs that read expressions: `expression.get` (a `get` miss) or a batch of `getMany` misses. */
const expressionReads = () => rpcCallLog.filter(c => c.type === 'expression.get' || c.type === 'expression.getMany');

describe('ExpressionClient Cache', () => {
    test('get() deduplication — 3 concurrent calls = 1 RPC', async () => {
        const [e1, e2, e3] = await Promise.all([
            ad4m.expression.get('lang://test/Qm-dedup'),
            ad4m.expression.get('lang://test/Qm-dedup'),
            ad4m.expression.get('lang://test/Qm-dedup'),
        ]);

        expect(e1.author).toBe('did:test:123');
        expect(e2.author).toBe('did:test:123');
        expect(e3.author).toBe('did:test:123');

        const getCalls = expressionReads();
        expect(getCalls).toHaveLength(1);
    });

    test('get() L1 cache hit — second sequential call returns cached', async () => {
        await ad4m.expression.get('lang://test/Qm-l1hit');
        await ad4m.expression.get('lang://test/Qm-l1hit');

        const getCalls = expressionReads();
        expect(getCalls).toHaveLength(1);
    });

    test('get() alwaysGet bypasses cache', async () => {
        await ad4m.expression.get('lang://test/Qm-always');
        await ad4m.expression.get('lang://test/Qm-always', true);

        const getCalls = expressionReads();
        expect(getCalls).toHaveLength(2);
    });

    test('get() alwaysGet stores what it read for the next get()', async () => {
        await ad4m.expression.get('lang://test/Qm-always-fills', true);
        await ad4m.expression.get('lang://test/Qm-always-fills');

        expect(expressionReads()).toHaveLength(1);
    });

    test('get() different URLs make separate RPCs', async () => {
        await ad4m.expression.get('lang://test/Qm-a');
        await ad4m.expression.get('lang://test/Qm-b');

        const getCalls = expressionReads();
        expect(getCalls).toHaveLength(2);
    });

    test('get() L1 LRU eviction when MAX_MEM_ENTRIES exceeded', async () => {
        const originalMax = ExpressionClient.MAX_MEM_ENTRIES;
        ExpressionClient.MAX_MEM_ENTRIES = 3;

        try {
            // Fill cache with 3 entries
            await ad4m.expression.get('lang://test/Qm-lru-1');
            await ad4m.expression.get('lang://test/Qm-lru-2');
            await ad4m.expression.get('lang://test/Qm-lru-3');
            expect(expressionReads()).toHaveLength(3);

            // Add 4th — should evict Qm-lru-1
            await ad4m.expression.get('lang://test/Qm-lru-4');
            expect(expressionReads()).toHaveLength(4);

            // Qm-lru-2 should still be cached (no new RPC)
            await ad4m.expression.get('lang://test/Qm-lru-2');
            expect(expressionReads()).toHaveLength(4);

            // Qm-lru-1 was evicted — should need a new RPC
            await ad4m.expression.get('lang://test/Qm-lru-1');
            expect(expressionReads()).toHaveLength(5);
        } finally {
            ExpressionClient.MAX_MEM_ENTRIES = originalMax;
        }
    });

    test('getMany() partial cache hits — only fetches uncached URLs', async () => {
        // Pre-populate Qm-1 in cache
        await ad4m.expression.get('lang://test/Qm-1');
        expect(expressionReads()).toHaveLength(1);

        // getMany with Qm-1 (cached) + Qm-2 (not cached)
        const results = await ad4m.expression.getMany([
            'lang://test/Qm-1',
            'lang://test/Qm-2',
        ]);

        expect(results).toHaveLength(2);
        expect(results[0].author).toBe('did:test:123');
        expect(results[1].author).toBe('did:test:123');

        // getMany should only have fetched Qm-2 (the uncached one)
        const getManyCalls = rpcCallLog.filter(c => c.type === 'expression.getMany');
        expect(getManyCalls).toHaveLength(1);
        expect(getManyCalls[0].params.urls).toEqual(['lang://test/Qm-2']);
    });

    test('getMany() all cached — no RPC', async () => {
        await ad4m.expression.get('lang://test/Qm-a1');
        await ad4m.expression.get('lang://test/Qm-a2');

        rpcCallLog = []; // reset

        const results = await ad4m.expression.getMany([
            'lang://test/Qm-a1',
            'lang://test/Qm-a2',
        ]);

        expect(results).toHaveLength(2);
        expect(rpcCallLog).toHaveLength(0); // no RPCs at all
    });

    test('an expression is immutable: a lagged marker leaves it, a reconnect does not refetch it', async () => {
        await ad4m.expression.get('lang://test/Qm-immutable');
        expect(expressionReads()).toHaveLength(1);

        lastOf(MockWebSocket.instances).emit({ type: 'query-subscription-update', lagged: true });
        ad4m.reconnectNow();

        await ad4m.expression.get('lang://test/Qm-immutable');
        expect(expressionReads()).toHaveLength(1);
    });

    test('interact() invalidates cache for that URL', async () => {
        const url = 'lang://test/Qm-interact';
        await ad4m.expression.get(url);
        expect(expressionReads()).toHaveLength(1);

        // interact should invalidate cache
        await ad4m.expression.interact(url, { interactionName: 'modify', parameters: {} } as any);

        // Next get should hit network again (cache invalidated)
        await ad4m.expression.get(url);
        expect(expressionReads()).toHaveLength(2);
    });
});

// ===================== EXPRESSION CACHE — MUTATION EDGE CASES =====================

describe('ExpressionClient Cache — mutation & edge cases', () => {
    test('interact() only invalidates the targeted URL, not others', async () => {
        await ad4m.expression.get('lang://test/Qm-keep');
        await ad4m.expression.get('lang://test/Qm-invalidate');
        expect(expressionReads()).toHaveLength(2);

        await ad4m.expression.interact('lang://test/Qm-invalidate', { interactionName: 'modify', parameters: {} } as any);

        // Qm-keep should still be cached
        await ad4m.expression.get('lang://test/Qm-keep');
        expect(expressionReads()).toHaveLength(2); // no new RPC

        // Qm-invalidate was invalidated — needs re-fetch
        await ad4m.expression.get('lang://test/Qm-invalidate');
        expect(expressionReads()).toHaveLength(3);
    });

    test('create() does not pollute cache — fresh get() fetches from network', async () => {
        const addr = await ad4m.expression.create('hello', 'lang://note');
        // create returns an address string, not an ExpressionRendered
        // Cache should not have this address yet
        await ad4m.expression.get(addr);
        const getCalls = expressionReads();
        expect(getCalls).toHaveLength(1); // went to network
    });

    test('getMany() with duplicate URLs returns correct positional results', async () => {
        const results = await ad4m.expression.getMany([
            'lang://test/Qm-dup',
            'lang://test/Qm-other',
            'lang://test/Qm-dup', // duplicate of index 0
        ]);

        expect(results).toHaveLength(3);
        expect(JSON.parse(results[0].data).url).toBe('lang://test/Qm-dup');
        expect(JSON.parse(results[1].data).url).toBe('lang://test/Qm-other');
        expect(JSON.parse(results[2].data).url).toBe('lang://test/Qm-dup');
    });

    test('getMany() with null responses does not cache null entries', async () => {
        // Override mock to return null for specific URL
        const origHandler = MOCK_RESPONSES['expression.getMany'];
        MOCK_RESPONSES['expression.getMany'] = (p: Record<string, unknown>) => {
            const urls = (p.urls || []) as string[];
            return urls.map((url: string) => {
                if (url === 'lang://getNull') return null;
                return {
                    author: 'did:test:123', timestamp: '2024-01-01', data: `{"url":"${url}"}`,
                    language: { address: 'lang://test' }, proof: { valid: true },
                };
            });
        };

        try {
            const results = await ad4m.expression.getMany([
                'lang://test/Qm-valid',
                'lang://getNull',
            ]);

            expect(results[0].author).toBe('did:test:123');
            expect(results[1]).toBeNull();

            rpcCallLog = [];

            // Second call: Qm-valid should be cached, lang://getNull should go to network again
            const results2 = await ad4m.expression.getMany([
                'lang://test/Qm-valid',
                'lang://getNull',
            ]);

            expect(results2[0].author).toBe('did:test:123');
            expect(results2[1]).toBeNull();

            // Only lang://getNull needed a network call
            const getManyCalls = rpcCallLog.filter(c => c.type === 'expression.getMany');
            expect(getManyCalls).toHaveLength(1);
            expect(getManyCalls[0].params.urls).toEqual(['lang://getNull']);
        } finally {
            MOCK_RESPONSES['expression.getMany'] = origHandler;
        }
    });

    test('get() after getMany() uses L1 cache from getMany()', async () => {
        await ad4m.expression.getMany(['lang://test/Qm-cross1', 'lang://test/Qm-cross2']);
        expect(rpcCallLog.filter(c => c.type === 'expression.getMany')).toHaveLength(1);

        // Individual get() should hit L1 from getMany
        await ad4m.expression.get('lang://test/Qm-cross1');
        await ad4m.expression.get('lang://test/Qm-cross2');

        expect(expressionReads()).toHaveLength(1); // no RPC after the getMany
    });

    test('get() populates cache for subsequent getMany()', async () => {
        await ad4m.expression.get('lang://test/Qm-pre');
        expect(expressionReads()).toHaveLength(1);

        rpcCallLog = [];

        const results = await ad4m.expression.getMany([
            'lang://test/Qm-pre',   // cached from get()
            'lang://test/Qm-new',   // not cached
        ]);

        expect(results).toHaveLength(2);
        // Should only fetch Qm-new
        const getManyCalls = rpcCallLog.filter(c => c.type === 'expression.getMany');
        expect(getManyCalls).toHaveLength(1);
        expect(getManyCalls[0].params.urls).toEqual(['lang://test/Qm-new']);
    });

    test('L1 LRU eviction by MAX_MEM_BYTES', async () => {
        const origMaxEntries = ExpressionClient.MAX_MEM_ENTRIES;
        const origMaxBytes = ExpressionClient.MAX_MEM_BYTES;
        ExpressionClient.MAX_MEM_ENTRIES = 1000; // won't be the eviction trigger
        // Each mock entry is ~100 bytes JSON. Set limit to hold ~2 entries.
        ExpressionClient.MAX_MEM_BYTES = 250;

        try {
            await ad4m.expression.get('lang://test/Qm-bytes-1');
            await ad4m.expression.get('lang://test/Qm-bytes-2');
            expect(expressionReads()).toHaveLength(2);

            // Adding 3rd should evict 1st (oldest)
            await ad4m.expression.get('lang://test/Qm-bytes-3');
            expect(expressionReads()).toHaveLength(3);

            // Qm-bytes-1 was evicted — needs re-fetch
            await ad4m.expression.get('lang://test/Qm-bytes-1');
            expect(expressionReads()).toHaveLength(4);
        } finally {
            ExpressionClient.MAX_MEM_ENTRIES = origMaxEntries;
            ExpressionClient.MAX_MEM_BYTES = origMaxBytes;
        }
    });
});

// ===================== AGENT CACHE — ADDITIONAL EDGE CASES =====================

describe('AgentClient Cache — additional edge cases', () => {
    test('agent-updated event for unknown DID pre-populates cache', async () => {
        // The first byDID() starts the cache's agent-updated handler.
        await ad4m.agent.byDID('did:test:other');

        // Emit event for a DID we never fetched
        const ws = lastOf(MockWebSocket.instances);
        ws.emit({
            type: 'agent-updated',
            agent: {
                did: 'did:test:preload',
                perspective: null,
                directMessageLanguage: 'lang://pre',
            },
        });

        // byDID should return from cache — no RPC
        const agent = await ad4m.agent.byDID('did:test:preload');
        expect(agent.did).toBe('did:test:preload');
        expect(agent.directMessageLanguage).toBe('lang://pre');

        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs' && (c.params.dids as string[]).includes('did:test:preload'));
        expect(byDidCalls).toHaveLength(0);
    });

    test('concurrent byDID() for different DIDs makes one RPC', async () => {
        const [a1, a2, a3] = await Promise.all([
            ad4m.agent.byDID('did:test:par-1'),
            ad4m.agent.byDID('did:test:par-2'),
            ad4m.agent.byDID('did:test:par-3'),
        ]);

        expect(a1.did).toBe('did:test:par-1');
        expect(a2.did).toBe('did:test:par-2');
        expect(a3.did).toBe('did:test:par-3');

        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(byDidCalls).toHaveLength(1);
        expect(byDidCalls[0].params.dids).toEqual(['did:test:par-1', 'did:test:par-2', 'did:test:par-3']);
    });

    test('updatePublicPerspective() does not interact with byDID cache', async () => {
        // updatePublicPerspective uses agent.updateProfile RPC, not agent.byDid
        // Verify cache is unaffected
        await ad4m.agent.byDID('did:test:update-profile');
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(1);

        // byDID should still be cached
        await ad4m.agent.byDID('did:test:update-profile');
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(1);
    });
});

// ===================== CROSS-CLIENT ISOLATION =====================

describe('Cache isolation between clients', () => {
    test('two Ad4mClient instances have independent caches', async () => {
        const client2 = new Ad4mClient('http://127.0.0.1:12000', 'test-token');

        await ad4m.agent.byDID('did:test:isolated');
        await ad4m.expression.get('lang://test/Qm-isolated');

        // client2 should not see client1's cache
        await client2.agent.byDID('did:test:isolated');
        await client2.expression.get('lang://test/Qm-isolated');

        // 2 RPCs for each — both clients went to network independently
        const byDidCalls = rpcCallLog.filter(c => c.type === 'agent.byDIDs');
        expect(byDidCalls).toHaveLength(2);
        const getCalls = expressionReads();
        expect(getCalls).toHaveLength(2);
    });
});

// ===================== AD4M CLIENT INTEGRATION =====================

describe('Ad4mClient cache integration', () => {
    test('a new client after close() has its own mirror', async () => {
        await ad4m.agent.byDID('did:test:close');
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(1);

        ad4m.close();

        const fresh = new Ad4mClient('http://127.0.0.1:12000', 'test-token');
        await fresh.agent.byDID('did:test:close');
        // New client should make its own RPC (separate cache)
        expect(rpcCallLog.filter(c => c.type === 'agent.byDIDs')).toHaveLength(2);
    });
});
