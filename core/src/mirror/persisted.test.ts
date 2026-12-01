/**
 * The mirror across a reload: a new client over the same IndexedDB shows what the last one
 * kept, as `stale`, to its subscribers, reads once, and resolves no read from storage.
 */
import { Ad4mClient } from '../Ad4mClient';
import { Agent } from '../agent/Agent';
import { AgentStatus } from '../agent/AgentStatus';
import { Perspective } from '../perspectives/Perspective';
import { PerspectiveProxy } from '../perspectives/PerspectiveProxy';
import { HostingUserInfo } from '../runtime/RuntimeTypes';
import { LinkQuery } from '../perspectives/LinkQuery';
import type { Snapshot } from './Entry';

// An in-memory IndexedDB: one map per database and store name, shared by every client.
// Like IndexedDB it keeps a copy of what is put and returns a copy.
const databases = new Map<string, Map<string, unknown>>();
/** A database whose reads answer only once its promise resolves, with what it held when asked. */
const slow = new Map<string, Promise<void>>();
const reads: string[] = [];
jest.mock('../cache/PersistentCache', () => ({
    ...jest.requireActual('../cache/PersistentCache'),
    createPersistentCache: (db: string, store: string) => {
        const name = `${db}/${store}`;
        const map = () => {
            if (!databases.has(name)) databases.set(name, new Map());
            return databases.get(name)!;
        };
        const copy = (v: unknown) => (v === undefined ? undefined : JSON.parse(JSON.stringify(v)));
        return {
            get: async (key: string) => {
                const value = copy(map().get(key));
                reads.push(key);
                await slow.get(name);
                return value;
            },
            put: async (key: string, value: unknown) => { map().set(key, copy(value)); },
            delete: async (key: string) => { map().delete(key); },
            clear: async (prefix?: string) => {
                for (const key of [...map().keys()]) if (prefix === undefined || key.startsWith(prefix)) map().delete(key);
            },
            entries: async () => [...map()].map(([k, v]) => [k, copy(v)]),
        };
    },
}));

const ORIGIN = 'http://127.0.0.1:12000';
const ENTRIES = 'ad4m-mirror-entries/entries';
const LIVE = 'ad4m-mirror-live/live';
const keys = (db: string) => [...(databases.get(db)?.keys() ?? [])].sort();
/** The stored keys of one kind that belong to one DID. */
const kept = (db: string, did: string, part = '') => keys(db).filter((k) => k.startsWith(`${ORIGIN}|${did}|`) && k.includes(part));

/** Runs what is queued behind promises: the fake storage answers within one macrotask. */
const turn = () => new Promise<void>((r) => setImmediate(r));

async function until(condition: () => boolean): Promise<void> {
    for (let i = 0; i < 2000; i++) {
        if (condition()) return;
        await new Promise((r) => setTimeout(r, 1));
    }
    throw new Error(`condition never held: ${condition}`);
}

// ===================== a socket that answers as an executor =====================

type Msg = Record<string, any>;
let rpcLog: { type: string; token: string; params: any }[] = [];
/** Replies held back by method: `release(method)` sends them. */
let held = new Map<string, (() => void)[]>();
let holding = new Set<string>();
/** Methods the executor answers with an error. */
let failing = new Set<string>();
/** What the executor has. */
let perspectives: string[] = [];
/** The name of each renamed perspective. */
let names: Record<string, string> = {};
/** The neighbourhood of each shared perspective. */
let neighbourhoods: Record<string, unknown> = {};
let rows: Record<string, any[]> = {};
let dids: Record<string, string> = {};

function hold(...methods: string[]) { for (const m of methods) holding.add(m); }
function release(method: string) {
    holding.delete(method);
    for (const send of held.get(method) ?? []) send();
    held.delete(method);
}

const handle = (uuid: string) => ({ uuid, name: names[uuid] ?? `name-${uuid}`, state: 'PRIVATE', sharedUrl: null, neighbourhood: neighbourhoods[uuid] ?? null, owners: [] });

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
        setTimeout(() => { if (this.readyState !== 0) return; this.readyState = 1; this.onopen?.({}); }, 0);
    }

    close() { this.readyState = 3; this.onclose?.({ code: 1000, reason: '' }); }
    refuse() { this.readyState = 3; this.onclose?.({ code: 1008, reason: 'revoked' }); }
    emit(msg: Msg) { this.onmessage?.({ data: JSON.stringify(msg) }); }

    send(data: string) {
        const { id, type, params } = JSON.parse(data);
        if (type === 'ping') { setTimeout(() => this.emit({ type: 'pong' }), 0); return; }
        rpcLog.push({ type, token: this.token, params });
        const answer = () => setTimeout(() => {
            if (this.readyState !== 1) return;
            if (failing.has(type)) this.emit({ id, error: { code: 500, message: 'boom' } });
            else this.emit({ id, result: this.result(type, params) });
        }, 0);
        if (holding.has(type)) held.set(type, [...(held.get(type) ?? []), answer]);
        else answer();
    }

    result(type: string, params: any): unknown {
        const did = dids[this.token] ?? `did:test:${this.token}`;
        switch (type) {
            case 'agent.status': return { did, isInitialized: true, isUnlocked: true };
            case 'agent.get':
            case 'agent.updateProfile': return { did, perspective: { links: [] }, directMessageLanguage: 'lang://net' };
            case 'hosting.info': return { userInfo: { email: 'me@test.com', credits: 5, hotWalletAddress: null, freeAccess: false } };
            case 'sfu.status': return { enabled: false };
            case 'perspective.all': return perspectives.map(handle);
            case 'perspective.get': return handle(params.uuid);
            case 'perspective.subscribe': return { subscriptionId: params.subscriptionId, revision: 0, result: rows[params.uuid] ?? [] };
            case 'perspective.querySparql': return JSON.stringify([{ s: 'one-shot' }]);
            case 'agent.byDIDs': return params.dids.map((d: string) => ({ did: d, perspective: null, directMessageLanguage: 'lang://net' }));
            default: return true;
        }
    }
}

const originalWebSocket = (global as any).WebSocket;
beforeAll(() => { (global as any).WebSocket = FakeWebSocket; });
afterAll(() => { (global as any).WebSocket = originalWebSocket; });

let clients: Ad4mClient[] = [];
/** A client as a page makes it: a new one is a reload. */
function client(token = 'alice', origin = ORIGIN): Ad4mClient {
    const made = new Ad4mClient(origin, token);
    clients.push(made);
    return made;
}
beforeEach(() => {
    rpcLog = [];
    held = new Map();
    holding = new Set();
    failing = new Set();
    perspectives = ['p1', 'p2'];
    neighbourhoods = {};
    names = {};
    rows = { p1: [{ s: 'first' }], p2: [{ s: 'second' }] };
    dids = {};
    FakeWebSocket.instances = [];
    databases.clear();
    slow.clear();
    reads.length = 0;
});
afterEach(() => { for (const c of clients.splice(0)) c.close(); });

const calls = (type: string, token?: string) => rpcLog.filter((c) => c.type === type && (!token || c.token === token));
const QUERY = { sparql: 'SELECT ?s WHERE { ?s ?p ?o }' };
const open = (c: Ad4mClient, uuid: string, query: { sparql: string } = QUERY) => c.perspective.liveQuery(uuid, query, (r) => r as any[]);
/** The status of a live snapshot as plain text: `stale` is one of them. */
const statusOf = (live: { getSnapshot(): { status: string } }): string => live.getSnapshot().status;

/** One session that watches the status, the list and a live query on each perspective. */
async function session(token = 'alice') {
    const c = client(token);
    const status = c.agent.status();
    const list = c.perspective.all();
    status.subscribe(() => {});
    list.subscribe(() => {});
    await until(() => status.getSnapshot().state === 'fresh' && list.getSnapshot().state === 'fresh');
    const lives = ['p1', 'p2'].map((uuid) => open(c, uuid));
    await Promise.all(lives.map((l) => l.first));
    const did = status.getSnapshot().value!.did!;
    await until(() => kept(LIVE, did).length === 2 && kept(ENTRIES, did, 'perspective.all').length === 1);
    return { c, status, list, lives, did };
}

/** Ends a session as a closed page does. */
function end(c: Ad4mClient) {
    c.close();
    rpcLog = [];
}

/** A session that watched the status and the own agent. */
async function sessionOfMe() {
    const c = client();
    c.agent.status().subscribe(() => {});
    c.agent.me().subscribe(() => {});
    await until(() => kept(ENTRIES, 'did:test:alice', 'agent.get').length === 1);
    end(c);
}

describe('after a reload', () => {
    test('the status, the perspective list and a live first page are shown stale at once; one read and one subscribe each', async () => {
        const before = await session();
        end(before.c);

        hold('agent.status', 'perspective.all', 'perspective.subscribe');
        const c = client();
        const status = c.agent.status();
        const list = c.perspective.all();
        status.subscribe(() => {});
        list.subscribe(() => {});
        const live = open(c, 'p1');
        const seen: string[] = [];
        live.subscribe((s) => seen.push(s.status));

        await until(() => status.getSnapshot().value !== undefined && list.getSnapshot().value !== undefined && statusOf(live) === 'stale');
        expect(status.getSnapshot()).toMatchObject({ state: 'loading', value: { did: 'did:test:alice' } });
        expect(list.getSnapshot().value!.map((h) => h.uuid)).toEqual(['p1', 'p2']);
        expect(live.getSnapshot()).toMatchObject({ status: 'stale', data: [{ s: 'first' }], initial: false });
        await until(() => calls('perspective.subscribe').length === 1);
        expect(calls('agent.status')).toHaveLength(1);
        expect(calls('perspective.all')).toHaveLength(1);

        let first: unknown = 'pending';
        live.first.then((r) => { first = r; });
        rows.p1 = [{ s: 'new' }];
        perspectives = ['p1', 'p2', 'p3'];
        release('agent.status');
        release('perspective.all');
        expect(first).toBe('pending');
        release('perspective.subscribe');

        // The subscription's first result replaces the stored page: it is the initial one.
        expect(await live.first).toEqual([{ s: 'new' }]);
        expect(live.getSnapshot()).toMatchObject({ status: 'ready', data: [{ s: 'new' }], initial: true });
        await until(() => status.getSnapshot().state === 'fresh' && list.getSnapshot().state === 'fresh');
        expect(list.getSnapshot().value!.map((h) => h.uuid)).toEqual(['p1', 'p2', 'p3']);
        expect(seen).toEqual(['stale', 'ready']);
        expect(calls('agent.status')).toHaveLength(1);
        expect(calls('perspective.all')).toHaveLength(1);
        expect(calls('perspective.subscribe')).toHaveLength(1);
    });

    test('a stored page equal to the first result still ends `ready` and initial, with the same data', async () => {
        end((await session()).c);
        hold('perspective.subscribe');
        const c = client();
        const live = open(c, 'p1');
        await until(() => statusOf(live) === 'stale');
        release('perspective.subscribe');
        expect(await live.first).toEqual([{ s: 'first' }]);
        expect(live.getSnapshot()).toMatchObject({ status: 'ready', initial: true });
    });

    test('awaiting agent.me() resolves the value of the executor, not the stored copy, which a subscriber sees as stale first', async () => {
        await sessionOfMe();
        dids.alice = 'did:test:renewed';
        hold('agent.get');
        const c = client();
        const seen: [string, string | undefined][] = [];
        c.agent.me().subscribe((s) => seen.push([s.state, s.value?.did]));
        let resolved: string | undefined;
        const read = c.agent.me().then((me) => { resolved = me.did; });

        await until(() => calls('agent.get').length === 1);
        await turn();
        expect(seen).toContainEqual(['stale', 'did:test:alice']);
        expect(resolved).toBeUndefined();
        release('agent.get');
        await read;
        expect(resolved).toBe('did:test:renewed');
        expect(seen).toEqual([
            ['loading', undefined],
            ['stale', 'did:test:alice'],
            ['loading', 'did:test:alice'],
            ['fresh', 'did:test:renewed'],
        ]);
        expect(calls('agent.get')).toHaveLength(1);
    });

    test('reads made while the stored value is shown share one request and resolve with its answer', async () => {
        end((await session()).c);
        hold('perspective.all');
        perspectives = ['p9'];
        const c = client();
        const list = c.perspective.all();
        const answered: string[][] = [];
        const read = () => list.then((handles) => { answered.push(handles.map((h) => h.uuid)); });
        // The first read of the entry: it starts the load of the stored copy.
        const first = read();
        const seen: [string, string[] | undefined][] = [];
        list.subscribe((s) => seen.push([s.state, s.value?.map((h) => h.uuid)]));

        await until(() => calls('perspective.all').length === 1);
        const second = read();
        await turn();
        expect(seen).toEqual([['stale', ['p1', 'p2']], ['loading', ['p1', 'p2']]]);
        expect(answered).toEqual([]);
        release('perspective.all');
        await Promise.all([first, second]);
        expect(answered).toEqual([['p9'], ['p9']]);
        expect(calls('perspective.all')).toHaveLength(1);
    });

    test('subscribers of perspective.all() see the stored perspectives as proxies, stale; awaited, it gives the list of the executor with the same proxies', async () => {
        end((await session()).c);
        hold('perspective.all');
        perspectives = ['p1', 'p3'];
        const c = client();
        const list = c.perspective.all();
        const seen: Snapshot<PerspectiveProxy[]>[] = [];
        list.subscribe((s) => seen.push(s));
        let resolved: PerspectiveProxy[] | undefined;
        const read = list.then((proxies) => { resolved = proxies; });

        await until(() => calls('perspective.all').length === 1);
        await turn();
        expect(seen.map((s) => [s.state, s.value?.map((p) => p.uuid)])).toEqual([
            ['loading', undefined],
            ['stale', ['p1', 'p2']],
            ['loading', ['p1', 'p2']],
        ]);
        const [p1, p2] = seen[1].value!;
        expect(p1).toBeInstanceOf(PerspectiveProxy);
        expect(p2).toBeInstanceOf(PerspectiveProxy);
        expect(resolved).toBeUndefined();

        release('perspective.all');
        await read;
        expect(resolved!.map((p) => p.uuid)).toEqual(['p1', 'p3']);
        expect(resolved![0]).toBe(p1);
        expect(list.getSnapshot()).toMatchObject({ state: 'fresh' });
        expect(list.getSnapshot().value).toBe(resolved);
    });

    test('a stored list that loads late does not take a proxy back from what the executor answered', async () => {
        end((await session()).c);
        names.p1 = 'renamed';
        hold('perspective.all');
        let answer!: () => void;
        slow.set(ENTRIES, new Promise<void>((r) => { answer = r; }));
        const c = client();
        const list = c.perspective.all();
        list.subscribe(() => {});
        const p1 = (await c.perspective.byUUID('p1'))!;
        expect(list.getSnapshot().value).toBeUndefined();

        answer();
        await until(() => list.getSnapshot().value !== undefined);
        expect(list.getSnapshot().value![0]).toBe(p1);
        expect(p1.name).toBe('renamed');
        release('perspective.all');
        expect((await list)[0]).toBe(p1);
        expect(p1.name).toBe('renamed');
    });

    // A browser store answers the first status lookup late, so these values come first.
    test('values that arrive before the status are stored once the status names the DID', async () => {
        hold('agent.status');
        const c = client();
        const status = c.agent.status();
        const me = c.agent.me();
        const list = c.perspective.all();
        for (const live of [status, me, list]) live.subscribe(() => {});
        await open(c, 'p1').first;
        await until(() => me.getSnapshot().state === 'fresh' && list.getSnapshot().state === 'fresh');
        expect(keys(ENTRIES).concat(keys(LIVE))).toEqual([]);
        release('agent.status');
        await until(() => kept(ENTRIES, 'did:test:alice').length === 2 && kept(LIVE, 'did:test:alice').length === 1);
    });

    test('a stored value is an instance of its class again, with its methods', async () => {
        neighbourhoods.p1 = { author: 'did:test:alice', timestamp: '2026-01-01T00:00:00Z', data: { linkLanguage: 'lang://links', meta: { links: [] } }, proof: {} };
        const before = client();
        before.agent.status().subscribe(() => {});
        before.agent.me().subscribe(() => {});
        before.agent.hostingUserInfo().subscribe(() => {});
        before.perspective.all().subscribe(() => {});
        await until(() => kept(ENTRIES, 'did:test:alice').length === 3);
        end(before);

        hold('agent.status', 'agent.get', 'hosting.info', 'perspective.all');
        const c = client();
        const status = c.agent.status();
        const me = c.agent.me();
        const hosting = c.agent.hostingUserInfo();
        const list = c.perspective.all();
        const lives = [status, me, hosting, list];
        for (const live of lives) live.subscribe(() => {});
        await until(() => lives.every((live) => live.getSnapshot().value !== undefined));
        expect(status.getSnapshot().value).toBeInstanceOf(AgentStatus);
        expect(hosting.getSnapshot().value).toBeInstanceOf(HostingUserInfo);
        expect((list.getSnapshot().value![0].neighbourhood!.data.meta as Perspective).get(new LinkQuery({}))).toEqual([]);
        expect(me.getSnapshot().value).toBeInstanceOf(Agent);
        expect(me.getSnapshot().value!.perspective!.get(new LinkQuery({}))).toEqual([]);
    });

    test('status() does not answer from storage while a stored status is shown', async () => {
        end((await session()).c);
        dids.alice = 'did:test:renewed';
        hold('agent.status');
        const c = client();
        c.agent.status().subscribe(() => {});
        await until(() => c.agent.status().getSnapshot().value !== undefined);

        let did: string | undefined;
        c.agent.status().then((s) => { did = s.did; });
        await turn();
        expect(did).toBeUndefined();
        release('agent.status');
        await until(() => did !== undefined);
        expect(did).toBe('did:test:renewed');
        expect(calls('agent.status')).toHaveLength(1);
    });

    test('status() as the very first read waits for the executor, though a status is stored', async () => {
        end((await session()).c);
        dids.alice = 'did:test:renewed';
        const c = client();
        expect((await c.agent.status()).did).toBe('did:test:renewed');
        expect(calls('agent.status')).toHaveLength(1);
    });

    test.each<[string, (c: Ad4mClient) => Promise<unknown>]>([
        ['setKind()', (c) => c.agent.setKind(null)],
        ['mutatePublicPerspective()', (c) => c.agent.mutatePublicPerspective({ additions: [], removals: [] })],
    ])('%s as the very first read waits for the own agent of the executor, not the stored one', async (_, act) => {
        await sessionOfMe();
        hold('agent.get');
        let done = false;
        const acted = act(client()).then(() => { done = true; });
        await until(() => calls('agent.get').length === 1);
        await turn();
        expect(done).toBe(false);
        expect(calls('agent.updateProfile')).toHaveLength(0);
        release('agent.get');
        await acted;
        expect(calls('agent.get')).toHaveLength(1);
    });

    test('createSession() as the very first read waits for the SFU status of the executor, not the stored one', async () => {
        const before = client();
        before.agent.status().subscribe(() => {});
        before.runtime.sfuStatus().subscribe(() => {});
        await until(() => kept(ENTRIES, 'did:test:alice', 'sfu.status').length === 1);
        end(before);

        hold('sfu.status');
        let done = false;
        const proxy = client().perspective.getNeighbourhoodProxy('p1');
        const made = proxy.createSession('room', { neighbourhoodUrl: 'neighbourhood://n' }).then(() => { done = true; });
        await until(() => calls('sfu.status').length === 1);
        await turn();
        expect(done).toBe(false);
        release('sfu.status');
        await made;
    });

    /** A new client whose read of the stored own agent was asked and answers once `answer` is called. */
    async function loadingMe() {
        await sessionOfMe();
        let answer!: () => void;
        slow.set(ENTRIES, new Promise<void>((r) => { answer = r; }));
        reads.length = 0;
        const c = client();
        const me = c.agent.me();
        me.subscribe(() => {});
        // The status copy first: it names the DID of the agent's key.
        await until(() => reads.length === 1);
        return { c, me, answer };
    }

    test('a client closed while only a subscriber waits for the stored copy sends no request and dials no socket', async () => {
        const { c, answer } = await loadingMe();
        FakeWebSocket.instances = [];
        c.close();
        answer();
        slow.clear();
        await turn();
        expect(FakeWebSocket.instances).toHaveLength(0);
        expect(calls('agent.get')).toHaveLength(0);
    });

    test.each<[string, (loading: Awaited<ReturnType<typeof loadingMe>>) => void]>([
        ['closed', ({ c }) => c.close()],
        ['closed and then watched again', ({ c, me }) => { c.close(); me.subscribe(() => {}); }],
    ])('an await that waits for the stored copy of a client %s still resolves with the answer of the executor', async (_, act) => {
        const loading = await loadingMe();
        dids.alice = 'did:test:renewed';
        const read = loading.me.then((me) => me.did);
        act(loading);
        loading.answer();
        slow.clear();
        expect(await read).toBe('did:test:renewed');
    });

    test('a one-shot query goes to the executor although a stored page exists', async () => {
        end((await session()).c);
        hold('perspective.subscribe');
        const c = client();
        const live = open(c, 'p1');
        await until(() => statusOf(live) === 'stale');

        expect(await c.perspective.querySparql('p1', QUERY.sparql)).toEqual([{ s: 'one-shot' }]);
        expect(calls('perspective.querySparql')).toHaveLength(1);
    });

    test('a first open that fails ends in error: the stored page is not kept on screen', async () => {
        end((await session()).c);
        hold('perspective.subscribe');
        const live = open(client(), 'p1');
        await until(() => statusOf(live) === 'stale');
        failing.add('perspective.subscribe');
        release('perspective.subscribe');
        await expect(live.first).rejects.toThrow('boom');
        expect(live.getSnapshot().status).toBe('error');
        expect(live.getSnapshot().data).toBeUndefined();
    });

    test('a client closed while a handle shows the stored page rejects its first', async () => {
        end((await session()).c);
        hold('perspective.subscribe');
        const c = client();
        const live = open(c, 'p1');
        await until(() => statusOf(live) === 'stale');
        c.close();
        await expect(live.first).rejects.toThrow('disposed before its first result');
    });

    test('a stored page the projection cannot read leaves the handle loading until the first result', async () => {
        end((await session()).c);
        hold('perspective.subscribe');
        rows.p1 = [{ s: 'new', shape: 2 }];
        const errors = jest.spyOn(console, 'error').mockImplementation(() => {});
        try {
            const live = client().perspective.liveQuery('p1', QUERY, (r: any) => {
                if (!r[0].shape) throw new Error('old shape');
                return r[0].shape as number;
            });
            await until(() => (live.getSnapshot(), errors.mock.calls.length > 0));
            expect(statusOf(live)).toBe('loading');
            release('perspective.subscribe');
            expect(await live.first).toBe(2);
        } finally {
            errors.mockRestore();
        }
    });
});

describe('what drops a stored value', () => {
    test('an own write leaves no stored live result for its perspective', async () => {
        const { c, did } = await session();
        await c.perspective.addLink('p1', { source: 'a', target: 'b' }).catch(() => {});
        await until(() => kept(LIVE, did, '"p1"').length === 0);
        expect(kept(LIVE, did, '"p2"')).toHaveLength(1);
        end(c);

        hold('perspective.subscribe');
        const next = client();
        const gone = open(next, 'p1');
        const there = open(next, 'p2');
        await until(() => statusOf(there) === 'stale');
        expect(statusOf(gone)).toBe('loading');
    });

    test('a stored page is not shown after a write that settled while it was read', async () => {
        const { c, did } = await session();
        end(c);
        hold('perspective.subscribe');
        let answerReads!: () => void;
        slow.set(LIVE, new Promise<void>((r) => { answerReads = r; }));
        const next = client();
        const written = open(next, 'p1');
        const other = open(next, 'p2');
        await until(() => reads.some((k) => k.includes('"p2"')));
        await next.perspective.addLink('p1', { source: 'a', target: 'b' }).catch(() => {});
        await until(() => kept(LIVE, did, '"p1"').length === 0);
        answerReads();
        // The reads answer in order: once the second page shows, the first one was answered.
        await until(() => statusOf(other) === 'stale');
        expect(statusOf(written)).toBe('loading');
    });

    test('a write before the status is read drops the stored result too', async () => {
        const { c, did } = await session();
        end(c);
        const next = client();
        await next.perspective.addLink('p1', { source: 'a', target: 'b' }).catch(() => {});
        await until(() => kept(LIVE, did, '"p1"').length === 0);
        expect(kept(LIVE, did, '"p2"')).toHaveLength(1);
    });

    test('a write and a list read before a new token learns its DID drop the stored results then', async () => {
        end((await session()).c);
        dids['next'] = 'did:test:alice';
        // p2 was removed while no client was open.
        perspectives = ['p1'];
        hold('agent.status', 'perspective.subscribe');
        const c = client('next');
        c.agent.status().subscribe(() => {});
        await c.perspective.all();
        await c.perspective.addLink('p1', { source: 'a://b', target: 'c://d' });
        expect(kept(LIVE, 'did:test:alice')).toHaveLength(2);
        release('agent.status');
        await until(() => kept(LIVE, 'did:test:alice').length === 0);
    });

    test('an update that follows the write is stored again', async () => {
        const { c, did, lives } = await session();
        await c.perspective.addLink('p1', { source: 'a', target: 'b' }).catch(() => {});
        await until(() => kept(LIVE, did, '"p1"').length === 0);
        const id = calls('perspective.subscribe').find((s) => s.params.uuid === 'p1')!.params.subscriptionId;
        FakeWebSocket.instances[0].emit({ type: 'query-subscription-update', perspectiveUuid: 'p1', subscriptionId: id, revision: 1, result: [{ s: 'after' }] });
        await until(() => kept(LIVE, did, '"p1"').length === 1);
        expect(lives[0].getSnapshot().data).toEqual([{ s: 'after' }]);
    });

    test('a perspective-removed event leaves no stored live result and no stored list entry of it', async () => {
        const { did, list } = await session();
        FakeWebSocket.instances[0].emit({ type: 'perspective-removed', perspectiveUuid: 'p1', uuid: 'p1' });
        await until(() => kept(LIVE, did, '"p1"').length === 0);
        expect(kept(LIVE, did, '"p2"')).toHaveLength(1);
        expect(list.getSnapshot().value!.map((h) => h.uuid)).toEqual(['p2']);
    });

    test('a perspective-removed event drops it with no perspective list read', async () => {
        const before = await session();
        end(before.c);
        const c = client();
        c.agent.status().subscribe(() => {});
        await open(c, 'p2').first;
        FakeWebSocket.instances.at(-1)!.emit({ type: 'perspective-removed', perspectiveUuid: 'p1', uuid: 'p1' });
        await until(() => kept(LIVE, before.did, '"p1"').length === 0);
        expect(kept(LIVE, before.did, '"p2"')).toHaveLength(1);
    });

    test('an own remove leaves no stored live result', async () => {
        const before = await session();
        end(before.c);
        const c = client();
        await c.perspective.remove('p1');
        await until(() => kept(LIVE, before.did, '"p1"').length === 0);
        expect(kept(LIVE, before.did, '"p2"')).toHaveLength(1);
    });

    test('a reloaded perspective list without a uuid drops its stored live results', async () => {
        const before = await session();
        end(before.c);
        perspectives = ['p2'];
        const c = client();
        c.perspective.all().subscribe(() => {});
        await until(() => kept(LIVE, before.did, '"p1"').length === 0);
        expect(kept(LIVE, before.did, '"p2"')).toHaveLength(1);
    });

    test('a perspective list reply that arrives after a newer one drops no stored live result', async () => {
        const before = await session();
        end(before.c);
        hold('perspective.all');
        const c = client();
        const older = c.perspective.all().then((proxies) => proxies.map((p) => p.uuid));
        await until(() => calls('perspective.all').length === 1);
        FakeWebSocket.instances.at(-1)!.emit({ type: 'query-subscription-update', lagged: true });
        const newer = c.perspective.all().then((proxies) => proxies.map((p) => p.uuid));
        await until(() => calls('perspective.all').length === 2);
        const [answerOlder, answerNewer] = held.get('perspective.all')!;

        answerNewer();
        expect(await newer).toEqual(['p1', 'p2']);
        // The older request was answered from before the perspectives existed.
        perspectives = [];
        answerOlder();
        expect(await older).toEqual([]);
        await turn();
        expect(kept(LIVE, before.did, '"p1"')).toHaveLength(1);
        expect(kept(LIVE, before.did, '"p2"')).toHaveLength(1);
    });

    test('the stored perspective list, which may be older than a stored result, drops none', async () => {
        const before = await session();
        end(before.c);
        // As another tab leaves it: a result of a perspective the stored list does not have yet.
        const added = `${ORIGIN}|${before.did}|"p3"|perspective.subscribe`;
        databases.get(LIVE)!.set(added, { value: '[]', ts: Date.now() });
        hold('perspective.all');
        const c = client();
        const list = c.perspective.all();
        list.subscribe(() => {});
        await until(() => calls('perspective.all').length === 1);
        expect(list.getSnapshot().value!.map((p) => p.uuid)).toEqual(['p1', 'p2']);
        await turn();
        expect(keys(LIVE)).toContain(added);
    });

    test('a pushed change of an unwatched list drops its stored copy, so a reload does not show the old one', async () => {
        const before = await session();
        end(before.c);
        const c = client();
        await c.perspective.all();
        await c.perspective.remove('p1');
        await until(() => kept(ENTRIES, before.did, 'perspective.all').length === 0);
    });

    test('lagged, a lost socket and closeAll() keep the stored copies', async () => {
        const { c, did } = await session();
        const stored = () => JSON.stringify([[...databases.get(ENTRIES)!].map(([k, v]: any) => [k, v.value]), [...databases.get(LIVE)!].map(([k, v]: any) => [k, v.value])]);
        const before = stored();
        hold('agent.status', 'perspective.all', 'perspective.subscribe', 'perspective.resyncSubscription');
        FakeWebSocket.instances[0].emit({ type: 'query-subscription-update', lagged: true });
        FakeWebSocket.instances[0].close();
        c.close();
        await turn();
        expect(stored()).toBe(before);
        expect(kept(LIVE, did)).toHaveLength(2);
    });
});

describe('whose value is it', () => {
    test('a second DID in the same browser profile reads nothing of the first', async () => {
        end((await session()).c);
        hold('agent.status', 'perspective.all', 'perspective.subscribe');
        const bob = client('bob');
        const status = bob.agent.status();
        const list = bob.perspective.all();
        status.subscribe(() => {});
        list.subscribe(() => {});
        const live = open(bob, 'p1');
        await until(() => calls('perspective.subscribe').length === 1);
        await turn();
        expect(status.getSnapshot().value).toBeUndefined();
        expect(list.getSnapshot().value).toBeUndefined();
        expect(statusOf(live)).toBe('loading');
    });

    test('the same token on another executor reads nothing', async () => {
        end((await session()).c);
        hold('agent.status', 'perspective.subscribe');
        const c = client('alice', 'http://10.0.0.5:12000');
        c.agent.status().subscribe(() => {});
        const live = open(c, 'p1');
        await until(() => calls('perspective.subscribe').length === 1);
        await turn();
        expect(c.agent.status().getSnapshot().value).toBeUndefined();
        expect(statusOf(live)).toBe('loading');
    });

    test('no stored key or value holds the token', async () => {
        dids['secret-token-value'] = 'did:test:s';
        const c = client('secret-token-value');
        c.agent.status().subscribe(() => {});
        await until(() => keys(ENTRIES).length === 1);
        expect(JSON.stringify([...databases.get(ENTRIES)!])).not.toContain('secret-token-value');
    });

    test('a status read once, with no subscriber, still names the DID after a reload', async () => {
        const one = client();
        await one.agent.status();
        await open(one, 'p1').first;
        await until(() => kept(LIVE, 'did:test:alice').length === 1);
        end(one);
        hold('perspective.subscribe');
        const live = open(client(), 'p1');
        await until(() => statusOf(live) === 'stale');
    });

    test('a status with no DID removes the stored one', async () => {
        const { c } = await session();
        FakeWebSocket.instances[0].emit({ type: 'agent-status-changed', agent: { isInitialized: false, isUnlocked: false } });
        await until(() => keys(ENTRIES).every((k) => !k.endsWith('agent.status')));
        end(c);
    });

    test('a stored status that cannot be read costs the copies, not the session', async () => {
        const logged = jest.spyOn(console, 'error').mockImplementation(() => {});
        end((await session()).c);
        const identity = keys(ENTRIES).find((k) => k.endsWith('agent.status') && k.includes('|#'))!;
        databases.get(ENTRIES)!.set(identity, { ts: Date.now(), value: 'not JSON' });

        // The list is read first: it drops the results of removed perspectives before the DID is known.
        hold('agent.status');
        const c = client();
        await c.perspective.all();
        await until(() => logged.mock.calls.some(([first]) => first === 'Error in the mirror store:'));
        release('agent.status');
        end(c);
        // `session` waits for the values of the executor and for their new copies.
        end((await session()).c);
        logged.mockRestore();
    });

    test('a refused token clears this client keys, blocks reads and leaves others', async () => {
        end((await session('bob')).c);
        const { c, did } = await session();
        const bobs = [...kept(ENTRIES, 'did:test:bob'), ...kept(LIVE, 'did:test:bob')];
        expect(bobs.length).toBeGreaterThan(0);

        hold('perspective.subscribe');
        FakeWebSocket.instances.at(-1)!.refuse();
        await until(() => kept(ENTRIES, did).length + kept(LIVE, did).length === 0 && keys(ENTRIES).filter((k) => k.endsWith('agent.status')).length === 1);
        expect([...kept(ENTRIES, 'did:test:bob'), ...kept(LIVE, 'did:test:bob')]).toEqual(bobs);

        // A value stored again under this client's keys by another tab is not read.
        databases.get(ENTRIES)!.set(`${ORIGIN}|${did}|sfu.status`, { ts: Date.now(), value: '{"enabled":true}' });
        const sfu = c.runtime.sfuStatus();
        const before = reads.length;
        await expect(sfu.then()).rejects.toThrow();
        expect(sfu.getSnapshot().value).toBeUndefined();
        expect(reads.slice(before)).toEqual([]);
    });

    test('a refused token before the status is read clears the keys of the stored DID', async () => {
        const before = await session();
        end(before.c);
        hold('agent.status');
        const c = client();
        c.agent.status().then(undefined, () => {});
        await until(() => FakeWebSocket.instances.at(-1)!.readyState === 1 && calls('agent.status').length === 1);
        FakeWebSocket.instances.at(-1)!.refuse();
        await until(() => keys(ENTRIES).length === 0 && keys(LIVE).length === 0);
    });
});

describe('bounds', () => {
    test('a live result over the size cap is not stored, and an older copy goes', async () => {
        const { c, did } = await session();
        const id = calls('perspective.subscribe').find((s) => s.params.uuid === 'p1')!.params.subscriptionId;
        FakeWebSocket.instances[0].emit({ type: 'query-subscription-update', perspectiveUuid: 'p1', subscriptionId: id, revision: 1, result: [{ s: 'x'.repeat(300_000) }] });
        await until(() => kept(LIVE, did, '"p1"').length === 0);
        expect(kept(LIVE, did, '"p2"')).toHaveLength(1);
        end(c);
    });

    test('past the count bound the oldest unwatched results go first, and no watched one', async () => {
        const c = client();
        c.agent.status().subscribe(() => {});
        await until(() => kept(ENTRIES, 'did:test:alice', '').length === 0 && keys(ENTRIES).length === 1);
        const watched = open(c, 'oldest', { sparql: 'watched' });
        await watched.first;
        await until(() => kept(LIVE, 'did:test:alice', '"oldest"').length === 1);
        for (let i = 0; i < 205; i++) {
            const live = open(c, `u${i}`, { sparql: `q${i}` });
            // keepAliveMs 0: the subscription ends with its handle, so its key is unwatched.
            await live.first;
            await until(() => kept(LIVE, 'did:test:alice', `"u${i}"`).length === 1);
            live.dispose();
        }
        await until(() => kept(LIVE, 'did:test:alice').length === 200);
        expect(kept(LIVE, 'did:test:alice', '"oldest"')).toHaveLength(1);
        expect(kept(LIVE, 'did:test:alice', '"u0"')).toHaveLength(0);
        expect(kept(LIVE, 'did:test:alice', '"u204"')).toHaveLength(1);
    }, 30_000);

    test('past the byte bound, stored results of an earlier session go before the new ones', async () => {
        databases.set(LIVE, new Map(Array.from({ length: 80 }, (_, i) => [
            `${ORIGIN}|did:test:other|"old${i}"|perspective.subscribe|{}`,
            { ts: i, value: JSON.stringify(['y'.repeat(209_000)]) },
        ])));
        const c = client();
        c.agent.status().subscribe(() => {});
        await until(() => c.agent.status().getSnapshot().state === 'fresh');
        rows.p1 = [{ s: 'z'.repeat(200_000) }];
        await open(c, 'p1').first;
        await until(() => kept(LIVE, 'did:test:alice', '"p1"').length === 1);
        await until(() => keys(LIVE).every((k) => !k.includes('"old0"')));
        const size = [...databases.get(LIVE)!.values()].reduce((sum: number, r: any) => sum + r.value.length, 0);
        expect(size).toBeLessThanOrEqual(16 * 1024 * 1024);
        expect(keys(LIVE).some((k) => k.includes('"old79"'))).toBe(true);
    });

    test('a value read with no subscriber is not stored', async () => {
        const c = client();
        await c.agent.status();
        await c.perspective.all();
        await c.runtime.sfuStatus();
        await open(c, 'p1').first;
        await until(() => kept(LIVE, 'did:test:alice').length === 1);
        expect(kept(ENTRIES, 'did:test:alice')).toEqual([]);
    });
});
