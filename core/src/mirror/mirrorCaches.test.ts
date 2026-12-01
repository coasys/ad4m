/**
 * The mirror's keyed caches (profiles, expressions): one set per client, the expressions
 * kept through a reconnect, and a persistent tier keyed by origin + token fingerprint + key
 * whose profiles are shown stale and read once per session.
 */
import { Ad4mClient } from '../Ad4mClient';
import { AgentClient } from '../agent/AgentClient';
import { Agent } from '../agent/Agent';
import { LinkQuery } from '../perspectives/LinkQuery';
import { ExpressionClient } from '../expression/ExpressionClient';
import { KeyedCache } from '../cache/KeyedCache';
import { Mirror } from './Mirror';
import { ApiClient } from '../apiClient';
import { Persisted } from './persisted';

// An in-memory IndexedDB: one map per database and store name, shared by every client.
const databases = new Map<string, Map<string, unknown>>();
jest.mock('../cache/PersistentCache', () => ({
    ...jest.requireActual('../cache/PersistentCache'),
    createPersistentCache: (db: string, store: string) => {
        const name = `${db}/${store}`;
        if (!databases.has(name)) databases.set(name, new Map());
        return {
            get: async (key: string) => databases.get(name)!.get(key),
            put: async (key: string, value: unknown) => { databases.get(name)!.set(key, value); },
            delete: async (key: string) => { databases.get(name)!.delete(key); },
            clear: async (prefix?: string) => {
                const store = databases.get(name)!;
                for (const key of [...store.keys()]) if (prefix === undefined || key.startsWith(prefix)) store.delete(key);
            },
            entries: async () => [...databases.get(name)!],
        };
    },
}));

const ORIGIN = 'http://127.0.0.1:12000';
const agentStore = () => databases.get('ad4m-agent-cache/agents')!;
/** What the stored keys of a client start with. */
const scope = (token = 'alice', origin = ORIGIN) => new Persisted(() => origin, () => token).scope();

async function until(condition: () => boolean): Promise<void> {
    while (!condition()) await new Promise(r => setTimeout(r, 1));
}

// ===================== a socket that answers each token as its own agent, unless told otherwise =====================

let rpcLog: { type: string; token: string; params: any }[] = [];
/** The DID of a token that is not `did:test:<token>`. */
let dids: Record<string, string> = {};
/** The methods the executor refuses a token: it holds no capability for them. */
let refusals: Record<string, string[]> = {};

class FakeWebSocket {
    static instances: FakeWebSocket[] = [];
    static CONNECTING = 0; static OPEN = 1; static CLOSING = 2; static CLOSED = 3;
    readonly CONNECTING = 0; readonly OPEN = 1; readonly CLOSING = 2; readonly CLOSED = 3;
    onopen: ((e: any) => void) | null = null;
    onmessage: ((e: { data: string }) => void) | null = null;
    onerror: ((e: any) => void) | null = null;
    onclose: ((e: any) => void) | null = null;
    readyState = 0;
    token: string;

    constructor(url: string) {
        this.token = new URL(url).searchParams.get('token') ?? '';
        FakeWebSocket.instances.push(this);
        setTimeout(() => { this.readyState = 1; this.onopen?.({}); }, 0);
    }

    close() { this.readyState = 3; this.onclose?.({}); }

    send(data: string) {
        const { id, type, params } = JSON.parse(data);
        if (type === 'ping') { setTimeout(() => this.onmessage?.({ data: JSON.stringify({ type: 'pong' }) }), 0); return; }
        rpcLog.push({ type, token: this.token, params });
        const result =
            type === 'agent.status' ? { did: dids[this.token] ?? `did:test:${this.token}`, isInitialized: true, isUnlocked: true }
            : type === 'agent.byDIDs' ? params.dids.map((did: string) => ({ did, perspective: null, directMessageLanguage: 'lang://net' }))
            : type === 'expression.get' ? { author: 'did:x', timestamp: 't', data: params.url, language: { address: 'l' }, proof: { valid: true } }
            : true;
        const reply = refusals[this.token]?.includes(type) ? { id, error: { code: 403, message: 'capability missing' } } : { id, result };
        setTimeout(() => this.onmessage?.({ data: JSON.stringify(reply) }), 0);
    }
}

const originalWebSocket = (global as any).WebSocket;
beforeAll(() => { (global as any).WebSocket = FakeWebSocket; });
afterAll(() => { (global as any).WebSocket = originalWebSocket; });
beforeEach(() => {
    rpcLog = [];
    dids = {};
    refusals = {};
    FakeWebSocket.instances = [];
    databases.clear();
});

const calls = (type: string) => rpcLog.filter(c => c.type === type);

describe('two clients share nothing', () => {
    test('two tokens: each client reads its own profiles, in memory and in the persistent tier', async () => {
        const alice = new Ad4mClient(ORIGIN, 'alice');
        const bob = new Ad4mClient(ORIGIN, 'bob');
        // Alice's earlier session left a stored profile of the DID both will read.
        databases.set('ad4m-agent-cache/agents', new Map([
            [`${scope('alice')}did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://alice-stored' } }],
        ]));

        // Bob sees nothing of Alice's stored value: he reads from the executor.
        expect((await bob.agent.byDID('did:test:friend')).directMessageLanguage).toBe('lang://net');
        expect(calls('agent.byDIDs').map(c => c.token)).toEqual(['bob']);

        // Alice's first read is her stored value, shown stale; one read of the executor replaces it.
        const first = await alice.agent.byDID('did:test:friend');
        expect(first.directMessageLanguage).toBe('lang://alice-stored');
        await until(() => alice.agent.byDID('did:test:friend').getSnapshot().state === 'fresh');
        expect(alice.agent.byDID('did:test:friend').getSnapshot().value?.directMessageLanguage).toBe('lang://net');
        expect(calls('agent.byDIDs').map(c => c.token)).toEqual(['bob', 'alice']);

        // What each client wrote is under its own origin + token.
        await until(() => agentStore().has(`${scope('bob')}did:test:friend`));
        expect([...agentStore().keys()].sort()).toEqual([
            `${scope('alice')}did:test:friend`,
            `${scope('bob')}did:test:friend`,
        ].sort());

        // And in memory: a read by one client is no read for the other.
        const reads = () => calls('agent.byDIDs').filter(c => c.params.dids.includes('did:test:other')).map(c => c.token);
        await bob.agent.byDID('did:test:other');
        expect(reads()).toEqual(['bob']);
        await alice.agent.byDID('did:test:other');
        expect(reads()).toEqual(['bob', 'alice']);
        alice.close();
        bob.close();
    });

    test.each<[string, string, (client: Ad4mClient) => PromiseLike<unknown>]>([
        ['a profile', 'agent.byDIDs', (client) => client.agent.byDID('did:test:friend')],
        ['an expression', 'expression.get', (client) => client.expression.get('lang://x/Qm1')],
    ])('two tokens of one agent: a token refused %s read is never answered from the other\'s stored value', async (_, method, read) => {
        dids = { reader: 'did:test:agent', limited: 'did:test:agent' };
        refusals = { limited: [method] };
        // As an app does, each client reads its status first: both name the same DID.
        const session = async (token: string) => {
            const client = new Ad4mClient(ORIGIN, token);
            await client.agent.status();
            return client;
        };
        const first = await session('reader');
        await read(first);
        first.close();

        const limited = await session('limited');
        await expect(read(limited)).rejects.toMatchObject({ status: 403 });
        expect(calls(method).map(c => c.token)).toEqual(['reader', 'limited']);
        limited.close();

        // The value was stored, and the token that was given it reads it after a reload, refused by now or not.
        refusals.reader = [method];
        const again = await session('reader');
        await expect(read(again)).resolves.toBeTruthy();
        again.close();
    });

    test('a stored profile comes back as an Agent whose perspective has its query helpers', async () => {
        const alice = new Ad4mClient(ORIGIN, 'alice');
        // IndexedDB's structured clone leaves plain objects: no prototypes.
        const link = { author: 'did:x', timestamp: 't', data: { source: 's', predicate: 'p', target: 't' }, proof: { key: 'k', signature: 'sig' } };
        databases.set('ad4m-agent-cache/agents', new Map([
            [`${scope()}did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored', perspective: { links: [link] } } }],
        ]));
        const stored = await alice.agent.byDID('did:test:friend');
        expect(stored).toBeInstanceOf(Agent);
        expect(stored.perspective!.get(new LinkQuery({ predicate: 'p' }))).toHaveLength(1);
        expect(stored.perspective!.links[0].hash()).toEqual(expect.any(Number));
        alice.close();
    });

    test('another executor origin is another key', async () => {
        const here = new Ad4mClient(ORIGIN, 'alice');
        const there = new Ad4mClient('http://10.0.0.5:12000', 'alice');
        await here.agent.byDID('did:test:friend');
        await there.agent.byDID('did:test:friend');
        await until(() => agentStore().size === 2);
        expect([...agentStore().keys()].sort()).toEqual([
            `${scope('alice', 'http://10.0.0.5:12000')}did:test:friend`,
            `${scope()}did:test:friend`,
        ].sort());
        here.close();
        there.close();
    });
});

describe('the persistent tier never waits on a request', () => {
    test('a cold byDID() of a reloaded client resolves with the stored profile and sends no agent.status', async () => {
        const client = new Ad4mClient(ORIGIN, 'alice');
        databases.set('ad4m-agent-cache/agents', new Map([
            [`${scope()}did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored' } }],
        ]));

        const agent = await client.agent.byDID('did:test:friend');

        expect(agent.directMessageLanguage).toBe('lang://stored');
        await until(() => calls('agent.byDIDs').length === 1);
        expect(calls('agent.status')).toEqual([]);
        client.close();
    });
});

describe('closeAll() while a stored profile is read again', () => {
    test('the refresh of a profile that is only watched asks the executor nothing', async () => {
        const client = new Ad4mClient(ORIGIN, 'alice');
        databases.set('ad4m-agent-cache/agents', new Map([
            [`${scope()}did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored' } }],
        ]));
        let closed = false;
        client.agent.byDID('did:test:friend').subscribe(snapshot => {
            // The stored value is shown and its refresh has started, but not gone out.
            if (!closed && snapshot.state === 'loading' && snapshot.value) { closed = true; client.close(); }
        });
        await until(() => closed);
        // A later read of the app: its answer comes after anything the refresh would have sent.
        // The socket that read opens then reloads the watched profile.
        await client.agent.byDID('did:test:other');
        expect(calls('agent.byDIDs').map(c => c.params.dids)).toEqual([['did:test:other'], ['did:test:friend']]);
        client.close();
    });
});

describe('profile memory limits', () => {
    test('byDID() keeps at most MAX_MEM_ENTRIES profiles; the oldest are read again', async () => {
        const original = AgentClient.MAX_MEM_ENTRIES;
        AgentClient.MAX_MEM_ENTRIES = 3;
        const client = new Ad4mClient(ORIGIN, 'alice');
        try {
            for (const n of [1, 2, 3, 4]) await client.agent.byDID(`did:test:p${n}`);
            const reads = () => calls('agent.byDIDs').length;
            expect(reads()).toBe(4);
            await client.agent.byDID('did:test:p4');
            expect(reads()).toBe(4);
            // Gone from memory: the stored copy answers, and the executor is asked again.
            await client.agent.byDID('did:test:p1');
            await until(() => reads() === 5);
        } finally {
            AgentClient.MAX_MEM_ENTRIES = original;
            client.close();
        }
    });

    test('byDID() keeps at most MAX_MEM_BYTES of profiles', async () => {
        const original = AgentClient.MAX_MEM_BYTES;
        AgentClient.MAX_MEM_BYTES = 1;
        const client = new Ad4mClient(ORIGIN, 'alice');
        try {
            await client.agent.byDID('did:test:big');
            await client.agent.byDID('did:test:big2');
            expect(calls('agent.byDIDs')).toHaveLength(2);
            // The newest stays, the older one went out to make room.
            await client.agent.byDID('did:test:big2');
            expect(calls('agent.byDIDs')).toHaveLength(2);
            // Gone from memory: the stored copy answers, and the executor is asked again.
            await client.agent.byDID('did:test:big');
            await until(() => calls('agent.byDIDs').length === 3);
        } finally {
            AgentClient.MAX_MEM_BYTES = original;
            client.close();
        }
    });
});

describe('expressions are fresh for EXPRESSION_TTL_MS', () => {
    const url = 'lang://x/Qm1';

    test('in memory: after the TTL a read asks again; a lag marker alone does not', async () => {
        const original = ExpressionClient.EXPRESSION_TTL_MS;
        const client = new Ad4mClient(ORIGIN, 'alice');
        try {
            await client.expression.get(url);
            await client.expression.get(url);
            expect(calls('expression.get')).toHaveLength(1);

            FakeWebSocket.instances[0].onmessage?.({ data: JSON.stringify({ type: 'query-subscription-update', lagged: true }) });
            await client.expression.get(url);
            expect(calls('expression.get')).toHaveLength(1);

            ExpressionClient.EXPRESSION_TTL_MS = 0;
            await client.expression.get(url);
            expect(calls('expression.get')).toHaveLength(2);
        } finally {
            ExpressionClient.EXPRESSION_TTL_MS = original;
            client.close();
        }
    });

    test('in the persistent tier: a stored expression older than the TTL is not used', async () => {
        const client = new Ad4mClient(ORIGIN, 'alice');
        const stored = { author: 'did:x', timestamp: 't', data: 'stored', language: { address: 'l' }, proof: { valid: true } };
        const store = new Map<string, unknown>([
            [`${scope()}${url}`, { ts: Date.now() - ExpressionClient.EXPRESSION_TTL_MS - 1000, value: stored }],
        ]);
        databases.set('ad4m-expression-cache/expressions', store);
        try {
            expect((await client.expression.get(url)).data).toBe(url);
            expect(calls('expression.get')).toHaveLength(1);

            // Within the TTL a stored expression is used, with no request.
            const other = new Ad4mClient(ORIGIN, 'alice');
            store.set(`${scope()}${url}`, { ts: Date.now(), value: stored });
            expect((await other.expression.get(url)).data).toBe('stored');
            expect(calls('expression.get')).toHaveLength(1);
            other.close();
        } finally {
            client.close();
        }
    });
});

describe('the stores of the keyed caches', () => {
    const url = 'lang://x/Qm1';
    const PROFILES = 'ad4m-agent-cache/agents';
    const EXPRESSIONS = 'ad4m-expression-cache/expressions';
    /** `count` records of an earlier token, record `n` written at time `n`; listed newest first. */
    const earlier = (count: number, value: unknown = {}) => new Map<string, unknown>(
        Array.from({ length: count }, (_, i) => [`${scope('old')}${count - i}`, { ts: count - i, value }]));

    test.each<[string, string, number, string, (client: Ad4mClient) => PromiseLike<unknown>]>([
        ['profiles', PROFILES, 500, 'did:test:friend', (client) => client.agent.byDID('did:test:friend')],
        ['expressions', EXPRESSIONS, 200, url, (client) => client.expression.get(url)],
    ])('past the record bound the stored %s written longest ago go first', async (_, name, bound, key, read) => {
        const store = earlier(bound);
        // Records as an earlier release wrote them: under the DID, the bare value or `null`, with no `ts`.
        const old = `${ORIGIN}|did:test:alice|did:test:friend`;
        const unknown = `${ORIGIN}|did:test:alice|did:test:unknown`;
        store.set(old, { did: 'did:test:friend' });
        store.set(unknown, null);
        databases.set(name, store);
        const client = new Ad4mClient(ORIGIN, 'alice');

        await read(client);

        await until(() => store.size === bound);
        expect(store.has(old)).toBe(false);
        expect(store.has(unknown)).toBe(false);
        expect(store.has(`${scope('old')}1`)).toBe(false);
        expect(store.has(`${scope('old')}2`)).toBe(true);
        expect(store.has(`${scope()}${key}`)).toBe(true);
        client.close();
    });

    test('past the size bound the stored expressions written longest ago go first', async () => {
        // 70 records of 250 000 characters are over the 16 Mi of the store by less than three.
        const store = earlier(70, 'x'.repeat(250_000));
        databases.set(EXPRESSIONS, store);
        const client = new Ad4mClient(ORIGIN, 'alice');

        await client.expression.get(url);

        await until(() => store.size === 68);
        expect(store.has(`${scope('old')}3`)).toBe(false);
        expect(store.has(`${scope('old')}4`)).toBe(true);
        expect(store.has(`${scope()}${url}`)).toBe(true);
        client.close();
    });

    test('an expression over the size of one record is not stored, and its older copy goes', async () => {
        // The executor answers the URL as the data.
        const huge = `lang://x/${'Q'.repeat(300_000)}`;
        const store = new Map<string, unknown>([[`${scope()}${huge}`, { ts: 0, value: { data: 'old' } }]]);
        databases.set(EXPRESSIONS, store);
        const client = new Ad4mClient(ORIGIN, 'alice');

        expect((await client.expression.get(huge)).data).toBe(huge);

        await until(() => store.size === 0);
        client.close();
    });

    test('a refused token\'s records go, also those of a cache this client never made', async () => {
        for (const token of ['alice', 'bob']) {
            const earlierSession = new Ad4mClient(ORIGIN, token);
            await earlierSession.agent.byDID('did:test:friend');
            await earlierSession.expression.get(url);
            earlierSession.close();
        }
        const stored = () => [PROFILES, EXPRESSIONS].map((name) => [...databases.get(name)!.keys()].sort());
        expect(stored().map((keys) => keys.length)).toEqual([2, 2]);

        // This session reads a profile and no expression.
        const client = new Ad4mClient(ORIGIN, 'alice');
        await client.agent.byDID('did:test:new');
        FakeWebSocket.instances.at(-1)!.onclose?.({ code: 1008, reason: 'revoked' });

        const bobs = [[`${scope('bob')}did:test:friend`], [`${scope('bob')}${url}`]];
        await until(() => JSON.stringify(stored()) === JSON.stringify(bobs));
    });

    test('a refused client stores no keyed value', () => {
        const mirror = new Mirror(() => ORIGIN, () => {}, () => 'alice');
        const cache = mirror.cache<string>({ method: 'm', options: () => ({
            loadMany: async (keys) => keys, persistent: mirror.persistent('profiles') }) });
        mirror.refuse();

        cache.set('k', 'v');

        expect([...databases.values()].flatMap((db) => [...db.keys()])).toEqual([]);
    });
});

describe('Mirror', () => {
    test('markAllStale() leaves a staleOnReconnect:false cache alone and makes the others stale', async () => {
        const mirror = new Mirror(() => ORIGIN, () => {}, () => '');
        const loads = { kept: 0, stale: 0 };
        const kept = mirror.cache<string>({ method: 'a', staleOnReconnect: false, options: () => ({
            loadMany: async keys => keys.map(k => { loads.kept++; return k; }) }) });
        const stale = mirror.cache<string>({ method: 'b', options: () => ({
            loadMany: async keys => keys.map(k => { loads.stale++; return k; }) }) });
        await kept.get('x');
        await stale.get('x');

        mirror.markAllStale();
        await kept.get('x');
        await stale.get('x');

        expect(loads).toEqual({ kept: 1, stale: 2 });
    });

    test('a cache spec registers its on handlers once, with the cache', async () => {
        const handlers: Record<string, (event: any) => void> = {};
        const mirror = new Mirror(() => ORIGIN, ((name: string, handler: (event: any) => void) => { handlers[name] = handler; }) as any, () => '');
        const spec = {
            method: 'm',
            options: () => ({ loadMany: async (keys: string[]) => keys.map(() => 'loaded') }),
            on: { 'agent-updated': (event: any, cache: KeyedCache<string>) => cache.set(event.agent.did, 'pushed') },
        };
        const cache = mirror.cache<string>(spec as any);
        mirror.cache<string>(spec as any);
        handlers['agent-updated']({ agent: { did: 'k' } });

        expect(await cache.get('k')).toBe('pushed');
        expect(Object.keys(handlers)).toEqual(['agent-updated']);
    });

    test('persistent().clear() removes only the keys of its origin and token', async () => {
        const a = new Mirror(() => ORIGIN, () => {}, () => 'a');
        const b = new Mirror(() => ORIGIN, () => {}, () => 'b');
        const storeA = a.persistent<string>('profiles');
        const storeB = b.persistent<string>('profiles');
        await storeA.put('k', { value: 'a', ts: 1 });
        await storeB.put('k', { value: 'b', ts: 1 });

        await storeA.clear();

        expect([...agentStore().keys()]).toEqual([`${scope('b')}k`]);
    });

    test('a cache is one per RPC kind, and a mirror has its own', () => {
        const options = () => ({ loadMany: async (keys: string[]) => keys });
        const one = new Mirror(() => '', () => {}, () => '');
        const two = new Mirror(() => '', () => {}, () => '');
        expect(one.cache({ method: 'm', options })).toBe(one.cache({ method: 'm', options }));
        expect(one.cache({ method: 'm', options })).not.toBe(two.cache({ method: 'm', options }));
    });
});

describe('KeyedCache views', () => {
    test('a stored value is stale on load: read once, then refetched once per session', async () => {
        const stored = new Map<string, any>([['k', { value: 'old', ts: Date.now() }]]);
        const loadMany = jest.fn(async (keys: string[]) => keys.map(() => 'new'));
        const cache = new KeyedCache<string>({
            loadMany,
            persistentStale: true,
            persistent: {
                get: async key => stored.get(key),
                put: async (key, value) => { stored.set(key, value); },
                delete: async key => { stored.delete(key); },
                clear: async () => stored.clear(),
            },
        });
        const live = cache.live('k');

        expect(await cache.get('k')).toBe('old');
        expect(live.getSnapshot()).toMatchObject({ state: 'loading', value: 'old' });
        await until(() => live.getSnapshot().state === 'fresh');
        expect(live.getSnapshot().value).toBe('new');
        expect(await cache.get('k')).toBe('new');
        expect(loadMany).toHaveBeenCalledTimes(1);
        expect(stored.get('k').value).toBe('new');
    });

    test('a failed read is an error snapshot while a view watches it, and keeps nothing; the next read retries', async () => {
        let fail = true;
        const cache = new KeyedCache<string>({
            loadMany: async keys => keys.map(k => (fail ? new Error('boom') : k)),
        });
        const live = cache.live('k');
        const off = live.subscribe(() => {});
        await expect(live).rejects.toThrow('boom');
        expect(live.getSnapshot()).toMatchObject({ state: 'error', value: undefined });
        off();
        expect(live.getSnapshot()).toMatchObject({ state: 'unknown', error: undefined });

        fail = false;
        expect(await live).toBe('k');
        expect(live.getSnapshot()).toMatchObject({ state: 'fresh', value: 'k', error: undefined });
    });

    test('a value of a read in flight at markStale() reaches its readers once and is not kept', async () => {
        let release!: () => void;
        const gate = new Promise<void>(r => { release = r; });
        let n = 0;
        const cache = new KeyedCache<string>({ loadMany: async keys => { await gate; return keys.map(() => `v${++n}`); } });

        const first = cache.get('k');
        cache.markStale();
        release();

        expect(await first).toBe('v1');
        expect(await cache.get('k')).toBe('v2');
    });
});

describe('the persistent scope of a client', () => {
    async function keysWritten(baseUrl: string): Promise<string[]> {
        const api = new ApiClient(baseUrl);
        const store = api.mirror.persistent<string>('profiles');
        agentStore().clear();
        await store.put('k', { value: 'v', ts: 1 });
        return [...agentStore().keys()];
    }

    test('names the executor by origin and path, so two executors on one host share nothing, and a trailing slash does not matter', async () => {
        const [one] = await keysWritten('http://host:1/one');
        const [two] = await keysWritten('http://host:1/two');
        const [slash] = await keysWritten('http://host:1/one/');
        expect(one).not.toBe(two);
        expect(slash).toBe(one);
        expect(await keysWritten('http://host:1')).toEqual([expect.stringMatching(/^http:\/\/host:1\|#[0-9a-z]+\|k$/)]);
    });
});
