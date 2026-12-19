/**
 * The mirror's keyed caches (profiles, expressions): one set per client, the expressions
 * kept through a reconnect, a persistent tier keyed by origin + seed hash + acting DID +
 * key whose values are shown stale and read once per session.
 */
import { Ad4mClient } from '../Ad4mClient';
import { AgentClient } from '../agent/AgentClient';
import { Agent } from '../agent/Agent';
import { LinkQuery } from '../perspectives/LinkQuery';
import { ExpressionClient } from '../expression/ExpressionClient';
import { KeyedCache, StoredEntry } from '../cache/KeyedCache';
import { Mirror } from './Mirror';
import { ApiClient } from '../apiClient';
import { agentStatusEntry } from '../agent/statusEntry';
import { AgentStatus } from '../agent/AgentStatus';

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
        };
    },
}));

const ORIGIN = 'http://127.0.0.1:12000';
const SEED = 'sha256:test-net';
const agentStore = () => databases.get('ad4m-agent-cache/agents')!;

async function until(condition: () => boolean): Promise<void> {
    while (!condition()) await new Promise(r => setTimeout(r, 1));
}

// ===================== a socket that answers as two managed users =====================

let rpcLog: { type: string; token: string; params: any }[] = [];

class FakeWebSocket {
    static instances: FakeWebSocket[] = [];
    /** The universe every executor socket reports in `runtime.info.universe.seedHash`. */
    static seed = SEED;
    /** The `runtime.info` replies delivered — a reply's `.then` has run before the next task, so this counts the reveals applied. */
    static answered = 0;
    /** While set, `runtime.info` requests get no reply: the socket's seed stays unrevealed. */
    static holdInfo = false;
    /** While set, `runtime.info` answers with an error: the executor cannot say its universe. */
    static failInfo = false;
    static pendingInfo: { ws: FakeWebSocket; id: number; result: any }[] = [];
    /** Deliver the `runtime.info` replies held back: the seed now reveals, as it would on a slow executor. */
    static releaseInfo(): void {
        for (const { ws, id, result } of FakeWebSocket.pendingInfo.splice(0)) {
            setTimeout(() => {
                FakeWebSocket.answered++;
                ws.onmessage?.({ data: JSON.stringify({ id, result }) });
            }, 0);
        }
    }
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
            type === 'agent.status' ? { did: `did:test:${this.token}`, isInitialized: true, isUnlocked: true }
            : type === 'agent.byDIDs' ? params.dids.map((did: string) => ({ did, perspective: null, directMessageLanguage: 'lang://net' }))
            : type === 'expression.get' ? { author: 'did:x', timestamp: 't', data: params.url, language: { address: 'l' }, proof: { valid: true } }
            : type === 'runtime.info' ? { ad4mExecutorVersion: 'test', ad4mExecutorCommit: null, isInitialized: true, isUnlocked: true, universe: { seedHash: FakeWebSocket.seed } }
            : true;
        if (type === 'runtime.info' && FakeWebSocket.failInfo) {
            setTimeout(() => {
                FakeWebSocket.answered++;
                this.onmessage?.({ data: JSON.stringify({ id, error: { code: 500, message: 'no universe' } }) });
            }, 0);
            return;
        }
        if (type === 'runtime.info' && FakeWebSocket.holdInfo) {
            FakeWebSocket.pendingInfo.push({ ws: this, id, result });
            return;
        }
        setTimeout(() => {
            if (type === 'runtime.info') FakeWebSocket.answered++;
            this.onmessage?.({ data: JSON.stringify({ id, result }) });
        }, 0);
    }
}

const originalWebSocket = (global as any).WebSocket;
beforeAll(() => { (global as any).WebSocket = FakeWebSocket; });
afterAll(() => { (global as any).WebSocket = originalWebSocket; });
beforeEach(() => {
    rpcLog = [];
    FakeWebSocket.instances = [];
    FakeWebSocket.seed = SEED;
    FakeWebSocket.answered = 0;
    FakeWebSocket.holdInfo = false;
    FakeWebSocket.failInfo = false;
    FakeWebSocket.pendingInfo = [];
    databases.clear();
});

const calls = (type: string) => rpcLog.filter(c => c.type === type);

// A client's persistent tier keys on the seed hash its socket's `runtime.info` answered:
// `answered` counts the replies delivered, and a reply's `.then` (which applies the seed)
// has run by the time a later task sees the count.
async function seedKnown(n = 1): Promise<void> {
    await until(() => FakeWebSocket.answered >= n);
}

describe('two clients share nothing', () => {
    test('two tokens: each client reads its own profiles, in memory and in the persistent tier', async () => {
        const alice = new Ad4mClient(ORIGIN, 'alice');
        const bob = new Ad4mClient(ORIGIN, 'bob');
        // Alice's earlier session left a stored profile of the DID both will read —
        // and the meta record of the seed that session persisted under.
        databases.set('ad4m-agent-cache/agents', new Map<string, unknown>([
            [`${ORIGIN}|meta`, SEED],
            [`${ORIGIN}|${SEED}|did:test:alice|did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://alice-stored' } }],
        ]));
        // The persistent tier is keyed by the DID the client already knows.
        await alice.agent.status();
        await bob.agent.status();
        await seedKnown(2);

        // Bob sees nothing of Alice's stored value: he reads from the executor.
        expect((await bob.agent.byDID('did:test:friend')).directMessageLanguage).toBe('lang://net');
        expect(calls('agent.byDIDs').map(c => c.token)).toEqual(['bob']);

        // Alice's first read is her stored value, shown stale; one read of the executor replaces it.
        const first = await alice.agent.byDID('did:test:friend');
        expect(first.directMessageLanguage).toBe('lang://alice-stored');
        await until(() => alice.agent.byDID('did:test:friend').getSnapshot().state === 'fresh');
        expect(alice.agent.byDID('did:test:friend').getSnapshot().value?.directMessageLanguage).toBe('lang://net');
        expect(calls('agent.byDIDs').map(c => c.token)).toEqual(['bob', 'alice']);

        // What each client wrote is under its own origin + seed + DID.
        await until(() => agentStore().has(`${ORIGIN}|${SEED}|did:test:bob|did:test:friend`));
        expect([...agentStore().keys()].sort()).toEqual([
            `${ORIGIN}|meta`,
            `${ORIGIN}|${SEED}|did:test:alice|did:test:friend`,
            `${ORIGIN}|${SEED}|did:test:bob|did:test:friend`,
        ]);

        // And in memory: a read by one client is no read for the other.
        const reads = () => calls('agent.byDIDs').filter(c => c.params.dids.includes('did:test:other')).map(c => c.token);
        await bob.agent.byDID('did:test:other');
        expect(reads()).toEqual(['bob']);
        await alice.agent.byDID('did:test:other');
        expect(reads()).toEqual(['bob', 'alice']);
        alice.close();
        bob.close();
    });

    test('a stored profile comes back as an Agent whose perspective has its query helpers', async () => {
        const alice = new Ad4mClient(ORIGIN, 'alice');
        // IndexedDB's structured clone leaves plain objects: no prototypes.
        const link = { author: 'did:x', timestamp: 't', data: { source: 's', predicate: 'p', target: 't' }, proof: { key: 'k', signature: 'sig' } };
        databases.set('ad4m-agent-cache/agents', new Map<string, unknown>([
            [`${ORIGIN}|meta`, SEED],
            [`${ORIGIN}|${SEED}|did:test:alice|did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored', perspective: { links: [link] } } }],
        ]));
        await alice.agent.status();
        await seedKnown();
        const stored = await alice.agent.byDID('did:test:friend');
        expect(stored).toBeInstanceOf(Agent);
        expect(stored.perspective!.get(new LinkQuery({ predicate: 'p' }))).toHaveLength(1);
        expect(stored.perspective!.links[0].hash()).toEqual(expect.any(Number));
        alice.close();
    });

    test('another executor origin is another key', async () => {
        const here = new Ad4mClient(ORIGIN, 'alice');
        const there = new Ad4mClient('http://10.0.0.5:12000', 'alice');
        await here.agent.status();
        await there.agent.status();
        await seedKnown(2);
        await here.agent.byDID('did:test:friend');
        await there.agent.byDID('did:test:friend');
        await until(() => agentStore().size === 4);
        expect([...agentStore().keys()].sort()).toEqual([
            'http://10.0.0.5:12000|meta',
            `http://10.0.0.5:12000|${SEED}|did:test:alice|did:test:friend`,
            `${ORIGIN}|meta`,
            `${ORIGIN}|${SEED}|did:test:alice|did:test:friend`,
        ]);
        here.close();
        there.close();
    });
});

describe('the persistent tier never waits on a request', () => {
    test('a cold byDID() sends no agent.status before agent.byDIDs, and stores nothing while the DID is unknown', async () => {
        const client = new Ad4mClient(ORIGIN, 'alice');
        databases.set('ad4m-agent-cache/agents', new Map<string, unknown>([
            [`${ORIGIN}|meta`, SEED],
            [`${ORIGIN}|${SEED}|did:test:alice|did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored' } }],
        ]));

        const agent = await client.agent.byDID('did:test:friend');

        expect(rpcLog.map(c => c.type).filter(t => t === 'agent.status' || t === 'agent.byDIDs')).toEqual(['agent.byDIDs']);
        expect(agent.directMessageLanguage).toBe('lang://net');
        expect(agentStore().size).toBe(2);

        // Once the status entry holds the DID and the socket the seed, the tier is used.
        await client.agent.status();
        await seedKnown();
        await client.agent.byDID('did:test:other');
        await until(() => agentStore().has(`${ORIGIN}|${SEED}|did:test:alice|did:test:other`));
        client.close();
    });
});

describe('a universe that changes under the client', () => {
    const storedUnder = (seed: string) => {
        databases.set('ad4m-agent-cache/agents', new Map<string, unknown>([
            [`${ORIGIN}|meta`, seed],
            [`${ORIGIN}|${seed}|did:test:alice|did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored' } }],
        ]));
    };

    test('a restart reads the stored value while runtime.info has not answered', async () => {
        storedUnder(SEED);
        FakeWebSocket.holdInfo = true;
        const alice = new Ad4mClient(ORIGIN, 'alice');
        await alice.agent.status();

        // The seed is unrevealed — the request is still out — yet the read
        // answers from the remembered seed's entries, as a cold client must.
        const read = await alice.agent.byDID('did:test:friend');
        expect(read.directMessageLanguage).toBe('lang://stored');
        expect(FakeWebSocket.answered).toBe(0);
        alice.close();
    });

    test('a failed runtime.info ends the remembered reads for that socket', async () => {
        storedUnder(SEED);
        FakeWebSocket.failInfo = true;
        const alice = new Ad4mClient(ORIGIN, 'alice');
        alice.agent.status().subscribe(() => {});
        await alice.agent.status();
        await seedKnown();
        // The executor could not say its universe: the remembered entry is not served,
        // the profile is read from the executor instead.
        const read = await alice.agent.byDID('did:test:friend');
        expect(read.directMessageLanguage).toBe('lang://net');
        expect(rpcLog.some((r) => r.type === 'agent.byDIDs')).toBe(true);
        alice.close();
    });

    test('a changed seed between sessions drops the remembered value and refetches', async () => {
        storedUnder('sha256:net-a');
        FakeWebSocket.seed = 'sha256:net-b';
        FakeWebSocket.holdInfo = true;
        const alice = new Ad4mClient(ORIGIN, 'alice');
        // The status stays watched, so the DID is known again after the drop.
        alice.agent.status().subscribe(() => {});
        await alice.agent.status();

        // The remembered seed serves at once — before any runtime.info answer.
        const first = await alice.agent.byDID('did:test:friend');
        expect(first.directMessageLanguage).toBe('lang://stored');
        const live = alice.agent.byDID('did:test:friend');
        const snapshots: string[] = [];
        live.subscribe((s) => snapshots.push(`${s.state}:${s.value?.directMessageLanguage ?? 'x'}`));

        // The socket reports another universe: the remembered value is dropped,
        // every subscriber is told of the drop, and the profile is read under B.
        FakeWebSocket.releaseInfo();
        await seedKnown();
        await until(() => live.getSnapshot().state === 'fresh' && live.getSnapshot().value?.directMessageLanguage === 'lang://net');
        expect(snapshots).toContain('unknown:x');
        // No entry of the old universe is returned after the answer landed.
        expect((await alice.agent.byDID('did:test:friend')).directMessageLanguage).toBe('lang://net');
        await until(() => agentStore().get(`${ORIGIN}|meta`) === 'sha256:net-b');
        expect([...agentStore().keys()].every((k) => !k.includes('net-a'))).toBe(true);
        alice.close();
    });

    test('a reconnect compares the seed again: a restart as another universe drops the values', async () => {
        storedUnder(SEED);
        const alice = new Ad4mClient(ORIGIN, 'alice');
        // The status stays watched, so the DID is known again after the drop.
        alice.agent.status().subscribe(() => {});
        await alice.agent.status();
        await seedKnown();
        const live = alice.agent.byDID('did:test:friend');
        const snapshots: string[] = [];
        live.subscribe((s) => snapshots.push(`${s.state}:${s.value?.directMessageLanguage ?? 'x'}`));
        await until(() => live.getSnapshot().state === 'fresh');

        // The executor restarts on the same port as another universe.
        FakeWebSocket.seed = 'sha256:net-b';
        FakeWebSocket.instances[0].close();
        await seedKnown(2);

        await until(() => live.getSnapshot().state === 'fresh' && live.getSnapshot().value?.directMessageLanguage === 'lang://net');
        expect(snapshots).toContain('unknown:x');
        expect((await alice.agent.byDID('did:test:friend')).directMessageLanguage).toBe('lang://net');
        await until(() => agentStore().get(`${ORIGIN}|meta`) === 'sha256:net-b');
        expect([...agentStore().keys()].every((k) => !k.includes(SEED))).toBe(true);
        alice.close();
    });
});

describe('closeAll() while a stored profile is read again', () => {
    test('the refresh of a profile that is only watched asks the executor nothing', async () => {
        const client = new Ad4mClient(ORIGIN, 'alice');
        databases.set('ad4m-agent-cache/agents', new Map<string, unknown>([
            [`${ORIGIN}|meta`, SEED],
            [`${ORIGIN}|${SEED}|did:test:alice|did:test:friend`, { ts: Date.now(), value: { did: 'did:test:friend', directMessageLanguage: 'lang://stored' } }],
        ]));
        await client.agent.status();
        await seedKnown();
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
            await client.agent.byDID('did:test:p1');
            expect(reads()).toBe(5);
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
            await client.agent.byDID('did:test:big');
            expect(calls('agent.byDIDs')).toHaveLength(3);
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
        await client.agent.status();
        await seedKnown();
        const stored = { author: 'did:x', timestamp: 't', data: 'stored', language: { address: 'l' }, proof: { valid: true } };
        const store = new Map<string, unknown>([
            [`${ORIGIN}|meta`, SEED],
            [`${ORIGIN}|${SEED}|did:test:alice|${url}`, { ts: Date.now() - ExpressionClient.EXPRESSION_TTL_MS - 1000, value: stored }],
        ]);
        databases.set('ad4m-expression-cache/expressions', store);
        try {
            expect((await client.expression.get(url)).data).toBe(url);
            expect(calls('expression.get')).toHaveLength(1);

            // Within the TTL a stored expression is used, with no request.
            const other = new Ad4mClient(ORIGIN, 'alice');
            await other.agent.status();
            await seedKnown(2);
            store.set(`${ORIGIN}|${SEED}|did:test:alice|${url}`, { ts: Date.now(), value: stored });
            expect((await other.expression.get(url)).data).toBe('stored');
            expect(calls('expression.get')).toHaveLength(1);
            other.close();
        } finally {
            client.close();
        }
    });
});

describe('Mirror', () => {
    test('persistent() keeps nothing while the acting DID is unknown', async () => {
        const mirror = new Mirror(() => ORIGIN, () => {}, () => null);
        mirror.seedRevealed(SEED);
        const store = mirror.persistent<string>('db', 'store');
        await store.put('k', 'v');
        expect(await store.get('k')).toBeUndefined();
        expect(databases.get('db/store')!.size).toBe(0);
    });

    test('persistent() keeps nothing while the seed hash is unknown and nothing is remembered', async () => {
        const mirror = new Mirror(() => ORIGIN, () => {}, () => 'did:a');
        const store = mirror.persistent<string>('db', 'store');
        await store.put('k', 'v');
        expect(await store.get('k')).toBeUndefined();
        expect(databases.get('db/store')!.size).toBe(0);
    });

    test('persistent() serves the remembered seed before any socket reports one', async () => {
        databases.set('db/store', new Map<string, unknown>([
            [`${ORIGIN}|meta`, SEED],
            [`${ORIGIN}|${SEED}|did:a|k`, 'remembered'],
        ]));
        const mirror = new Mirror(() => ORIGIN, () => {}, () => 'did:a');
        const store = mirror.persistent<string>('db', 'store');

        // No `runtime.info` has answered (seedRevealed never ran): the read and
        // the write go under the seed the meta record remembers.
        expect(await store.get('k')).toBe('remembered');
        await store.put('k2', 'also-remembered');
        expect([...databases.get('db/store')!.keys()].sort()).toEqual([
            `${ORIGIN}|meta`,
            `${ORIGIN}|${SEED}|did:a|k`,
            `${ORIGIN}|${SEED}|did:a|k2`,
        ]);
    });

    test('persistent() does not serve a meta record that lags a reveal of another universe', async () => {
        databases.set('db/store', new Map<string, unknown>([
            [`${ORIGIN}|meta`, 'sha256:net-a'],
            [`${ORIGIN}|sha256:net-a|did:a|k`, 'foreign'],
        ]));
        const mirror = new Mirror(() => ORIGIN, () => {}, () => 'did:a');
        // The reveal names another universe while no store exists yet to reconcile the
        // meta record — it stays 'net-a' until a store's first access.
        mirror.seedRevealed('sha256:net-b');
        mirror.seedLost();
        const store = mirror.persistent<string>('db', 'store');
        // The meta lags the reveal: the dropped universe's entries are not this
        // client's to serve, so the lagging record serves nothing.
        expect(await store.get('k')).toBeUndefined();
        // The first reported-seed access reconciles the record and drops the
        // other universe's stored entries.
        mirror.seedRevealed('sha256:net-b');
        await until(() => databases.get('db/store')!.get(`${ORIGIN}|meta`) === 'sha256:net-b');
        expect(databases.get('db/store')!.has(`${ORIGIN}|sha256:net-a|did:a|k`)).toBe(false);
    });

    test('persistent() discards a write started under the old seed when the seed changes before it lands', async () => {
        const mirror = new Mirror(() => ORIGIN, () => {}, () => 'did:a');
        mirror.seedRevealed('sha256:net-a');
        const store = mirror.persistent<string>('db', 'store');
        const write = store.put('k', 'from-a');
        mirror.seedRevealed('sha256:net-b');
        await write;
        await store.put('probe', 'from-b');
        const keys = [...databases.get('db/store')!.keys()];
        expect(keys).toContain(`${ORIGIN}|sha256:net-b|did:a|probe`);
        expect(keys.filter(k => k.endsWith('|k'))).toEqual([]);
    });

    test('a different seed in runtime.info drops every value and notifies each subscriber', async () => {
        databases.set('db/store', new Map<string, unknown>([
            [`${ORIGIN}|meta`, 'sha256:net-a'],
            [`${ORIGIN}|sha256:net-a|did:a|k`, { ts: Date.now(), value: 'old-net' }],
        ]));
        const mirror = new Mirror(() => ORIGIN, () => {}, () => 'did:a');
        const loads: string[] = [];
        const cache = mirror.cache<string>({
            method: 'm',
            options: () => ({
                loadMany: async (keys: string[]) => { loads.push('load'); return keys.map(() => 'loaded'); },
                persistent: mirror.persistent<StoredEntry<string>>('db', 'store'),
                persistentStale: true,
            }),
        });
        // A remembered value under seed A is served while no socket reported.
        expect(await cache.get('k')).toBe('old-net');
        const live = cache.live('k');
        const snapshots: string[] = [];
        live.subscribe((s) => snapshots.push(`${s.state}:${s.value ?? 'x'}`));

        // The socket reports seed B: the remembered value is dropped at once —
        // the view sees the drop, then the value read under the new universe.
        mirror.seedRevealed('sha256:net-b');
        expect(cache.live('k').getSnapshot().value).toBeUndefined();
        await until(() => live.getSnapshot().state === 'fresh');
        expect(live.getSnapshot().value).toBe('loaded');
        expect(await cache.get('k')).toBe('loaded');
        expect(snapshots).toContain('unknown:x');
        // And seed A's stored entries went with the reveal's clear.
        await until(() => databases.get('db/store')!.get(`${ORIGIN}|meta`) === 'sha256:net-b');
        expect(databases.get('db/store')!.has(`${ORIGIN}|sha256:net-a|did:a|k`)).toBe(false);
    });

    test('markAllStale() leaves a staleOnReconnect:false cache alone and makes the others stale', async () => {
        const mirror = new Mirror(() => ORIGIN, () => {}, () => null);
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
        const mirror = new Mirror(() => ORIGIN, ((name: string, handler: (event: any) => void) => { handlers[name] = handler; }) as any, () => null);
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

    test('persistent().clear() removes only the keys of its origin, seed and acting DID', async () => {
        let did: string | null = 'did:a';
        const a = new Mirror(() => ORIGIN, () => {}, () => did);
        const b = new Mirror(() => ORIGIN, () => {}, () => 'did:b');
        a.seedRevealed(SEED);
        b.seedRevealed(SEED);
        const storeA = a.persistent<string>('db', 'store');
        const storeB = b.persistent<string>('db', 'store');
        await storeA.put('k', 'a');
        await storeB.put('k', 'b');

        await storeA.clear();

        expect([...databases.get('db/store')!.keys()].sort()).toEqual([`${ORIGIN}|meta`, `${ORIGIN}|${SEED}|did:b|k`]);
        did = null;
        await storeA.clear();
        expect(databases.get('db/store')!.size).toBe(2);
    });

    test('a cache is one per RPC kind, and a mirror has its own', () => {
        const options = () => ({ loadMany: async (keys: string[]) => keys });
        const one = new Mirror(() => '', () => {}, () => null);
        const two = new Mirror(() => '', () => {}, () => null);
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
    async function keysWritten(baseUrl: string, seed = 'sha256:test'): Promise<string[]> {
        const api = new ApiClient(baseUrl);
        api.mirror.seedRevealed(seed);
        agentStatusEntry(api).push(new AgentStatus({ did: 'did:test:scope' }));
        const store = api.mirror.persistent<string>('scope-db', 'scope-store');
        const db = databases.get('scope-db/scope-store');
        db?.clear();
        await store.put('k', 'v');
        return [...databases.get('scope-db/scope-store')!.keys()];
    }

    test('names the executor by origin and path, so two executors on one host share nothing, and a trailing slash does not matter', async () => {
        const [one, oneEntry] = await keysWritten('http://host:1/one');
        const [two] = await keysWritten('http://host:1/two');
        const [slash] = await keysWritten('http://host:1/one/');
        expect(one).toBe('http://host:1/one|meta');
        expect(oneEntry).not.toBe(two);
        expect(slash).toBe(one);
        expect(await keysWritten('http://host:1')).toEqual(['http://host:1|meta', 'http://host:1|sha256:test|did:test:scope|k']);
    });

    test('names the universe by its seed hash: a cache written under one seed is not read under another, and the first access under the new seed drops it', async () => {
        const store = (seed: string) => {
            const api = new ApiClient('http://host:2');
            api.mirror.seedRevealed(seed);
            agentStatusEntry(api).push(new AgentStatus({ did: 'did:test:scope' }));
            return api.mirror.persistent<string>('scope-db', 'scope-store');
        };
        await store('sha256:net-a').put('k', 'under-a');

        // The origin answers another universe now: 'k' is not read, and the access
        // drops seed A's entries (the meta record rewritten) before it runs.
        const underB = store('sha256:net-b');
        expect(await underB.get('k')).toBeUndefined();
        await underB.put('k', 'under-b');
        expect([...databases.get('scope-db/scope-store')!.keys()].sort()).toEqual([
            'http://host:2|meta',
            'http://host:2|sha256:net-b|did:test:scope|k',
        ]);
        expect(await underB.get('k')).toBe('under-b');
    });
});
