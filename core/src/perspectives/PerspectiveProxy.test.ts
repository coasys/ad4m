import { PerspectiveProxy } from './PerspectiveProxy';
import { PerspectiveClient } from './PerspectiveClient';
import { Mirror } from '../mirror/Mirror';
import { Link, LinkExpression } from '../links/Links';
import { LinkQuery } from './LinkQuery';
import { Literal } from '../Literal';
import { SHACLFlow } from '../shacl/SHACLFlow';
import { TextContent } from './TextContent';

function createProxy(client: any): PerspectiveProxy {
  return new PerspectiveProxy(
    { uuid: 'test-uuid', name: 'test', owners: [], sharedUrl: null, neighbourhood: null, state: 'Synced' } as any,
    client,
  );
}

describe('perspective.liveSparql', () => {
  function liveClient(subscribe: jest.Mock) {
    const reconnects = new Set<() => void>();
    // The real client over a bare mirror: it opens and shares live queries; its calls are the fakes below.
    const client = Object.assign(new PerspectiveClient('http://localhost:0', undefined, { mirror: new Mirror(() => '', () => {}, () => null) } as any), {
      subscribe,
      onQueryUpdate: (_cb: any) => () => {},
      onReconnect: (cb: () => void) => { reconnects.add(cb); return () => reconnects.delete(cb); },
      disposeQuerySubscription: jest.fn().mockResolvedValue(true),
    }) as any;
    return { client, reconnects };
  }

  it('opens through perspective.subscribe and resolves `first` with the rows, marked initial', async () => {
    const { client } = liveClient(jest.fn().mockResolvedValue({ subscriptionId: 'sub-1', result: [{ s: 'a' }], revision: 0 }));
    const live = createProxy(client).liveSparql('SELECT * WHERE { ?s ?p ?o }', { keepAliveMs: 0 });
    await expect(live.first).resolves.toEqual([{ s: 'a' }]);
    expect(live.getSnapshot()).toMatchObject({ status: 'ready', data: [{ s: 'a' }], initial: true });
    expect(client.subscribe).toHaveBeenCalledWith(
      'test-uuid', { sparql: 'SELECT * WHERE { ?s ?p ?o }' }, { signal: expect.any(AbortSignal), timeoutMs: undefined });
    live.dispose();
    await new Promise(r => setTimeout(r, 10));
    expect(client.disposeQuerySubscription).toHaveBeenCalledWith('test-uuid', 'sub-1');
  });

  const term = (value: string) => ({ type: 'literal' as const, value });

  it('publishes a copy of the rows, so changing `data` does not corrupt later diffs', async () => {
    const { client } = liveClient(jest.fn().mockResolvedValue({ subscriptionId: 'sub-1', result: [{ s: term('a') }], revision: 0 }));
    let push!: (u: any) => void;
    client.onQueryUpdate = (cb: any) => { push = cb; return () => {}; };
    const live = createProxy(client).liveSparql('SELECT * WHERE { ?s ?p ?o }');
    const rows = await live.first;
    rows.push({ s: term('x') });
    rows[0].s.value = 'changed';
    push({ subscriptionId: 'sub-1', revision: 1, added: [{ s: term('b') }], removed: [] });
    expect(live.getSnapshot().data).toEqual([{ s: term('a') }, { s: term('b') }]);
    live.dispose();
  });

  it('passes the timeout to the open call', async () => {
    const { client } = liveClient(jest.fn().mockResolvedValue({ subscriptionId: 'sub-1', result: [], revision: 0 }));
    const live = createProxy(client).liveSparql('SELECT ?x WHERE { ?x ?p ?o }', { timeoutMs: 5000 });
    await live.first;
    expect(client.subscribe.mock.calls[0][2]).toMatchObject({ timeoutMs: 5000 });
    live.dispose();
  });

  it('rejects `first` and sets the error snapshot when the subscribe call fails', async () => {
    const { client } = liveClient(jest.fn().mockRejectedValue(new Error('locked')));
    const live = createProxy(client).liveSparql('SELECT ?x WHERE { ?x ?p ?o }');
    await expect(live.first).rejects.toThrow('locked');
    expect(live.getSnapshot()).toMatchObject({ status: 'error' });
  });

  it('leaves no unhandled rejection when the caller never reads `first`', async () => {
    const unhandled: unknown[] = [];
    const record = (reason: unknown) => unhandled.push(reason);
    process.on('unhandledRejection', record);
    try {
      const { client } = liveClient(jest.fn().mockRejectedValue(new Error('refused')));
      createProxy(client).liveSparql('not sparql');
      await new Promise(resolve => setImmediate(resolve));
      await new Promise(resolve => setImmediate(resolve));
      expect(unhandled).toEqual([]);
    } finally {
      process.off('unhandledRejection', record);
    }
  });

  it('leaves nothing re-opening when the first subscribe fails', async () => {
    const subscribe = jest.fn().mockRejectedValue(new Error('Prolog live queries are not supported'));
    const { client, reconnects } = liveClient(subscribe);
    const errors = jest.spyOn(console, 'error').mockImplementation(() => {});
    try {
      const live = createProxy(client).liveSparql('a Prolog query');
      await expect(live.first).rejects.toThrow('not supported');
      // A reconnect must not open the failed query again.
      for (const reconnect of [...reconnects]) reconnect();
      await new Promise(resolve => setImmediate(resolve));
      expect(subscribe).toHaveBeenCalledTimes(1);
      expect(reconnects.size).toBe(0);
    } finally {
      errors.mockRestore();
    }
  });
});

describe('PerspectiveProxy resolves a template object to a registered class', () => {
  function shapeJson(targetClass: string, properties: any[]) {
    return { target_class: targetClass, properties };
  }

  function proxyWithShapes(shapes: any[]) {
    const client: any = {
      shapes: jest.fn().mockResolvedValue(shapes),
      getSubjectData: jest.fn().mockResolvedValue('{}'),
    };
    return { client, proxy: createProxy(client) };
  }

  it('matches property names and collection names as the shapes declare them', async () => {
    const { client, proxy } = proxyWithShapes([
      // Same property, but `tags` is no collection: not a match.
      { name: 'Card', hash: 'h1', shape: shapeJson('app://Card', [
        { path: 'app://title', name: 'title' },
        { path: 'app://tag', name: 'tags' },
      ]) },
      { name: 'Post', hash: 'h2', shape: shapeJson('app://Post', [
        // A name the path's local part does not give.
        { path: 'app://title', name: 'geo.title' },
        { path: 'app://tag', name: 'tags', collection: true },
      ]) },
    ]);

    await proxy.getSubjectData({ 'geo.title': '', tags: [] }, 'expr://1');

    expect(client.getSubjectData).toHaveBeenCalledWith(
      'test-uuid', JSON.stringify({ className: 'Post' }), 'expr://1');
  });

  it('refuses a template object no registered class fits', async () => {
    const { client, proxy } = proxyWithShapes([]);

    await expect(proxy.getSubjectData({ title: '' }, 'expr://1')).rejects.toThrow('Could not resolve subject class name');
    expect(client.getSubjectData).not.toHaveBeenCalled();
  });
});

describe('PerspectiveProxy asks the executor which expressions are instances', () => {
  const client = (rows: Array<{ id: string }>): any => ({
    shapes: jest.fn().mockResolvedValue([
      { name: 'Post', hash: 'h', shape: { target_class: 'app://Post', properties: [] } },
    ]),
    modelQuery: jest.fn().mockResolvedValue({ instances: rows }),
    get: jest.fn().mockResolvedValue([{ data: { source: 'app://not-a-post' } }]),
    getSubjectData: jest.fn().mockResolvedValue('{"title":"a"}'),
  });

  it('lists the ids a model query of the class returns', async () => {
    const instances = await createProxy(client([{ id: 'app://post/1' }])).getAllSubjectInstances('Post' as any);

    expect(instances).toEqual([{ id: 'app://post/1', title: 'a' }]);
  });

  it('asks about one expression by its id', async () => {
    const empty = client([]);

    await expect(createProxy(empty).isSubjectInstance('app://not-a-post', 'Post')).resolves.toBe(false);

    expect(empty.modelQuery).toHaveBeenCalledWith(
      'test-uuid', 'Post', { properties: [], where: { id: 'app://not-a-post' } }, undefined);
  });
});

describe('PerspectiveProxy.interpretationOverlays coalescing', () => {
  const overlayA = [{ base: 'a', kind: 'create', inferred: [] }];
  const overlayB = [{ base: 'b', kind: 'update', inferred: [] }];

  it('coalesces concurrent reads into one RPC', async () => {
    let resolveFetch: (v: any) => void;
    let fetchCount = 0;
    const mockClient: any = {
      interpretationOverlays: jest.fn(() => {
        fetchCount++;
        return new Promise(r => { resolveFetch = r; });
      }),
    };
    const proxy = createProxy(mockClient);

    const a = proxy.interpretationOverlays();
    const b = proxy.interpretationOverlays();
    resolveFetch!(overlayA);
    expect(await a).toEqual(overlayA);
    expect(await b).toEqual(overlayA);
    expect(fetchCount).toBe(1);
  });

  it('gives each caller its own copy of the array', async () => {
    let resolveFetch: (v: any) => void;
    const mockClient: any = {
      interpretationOverlays: jest.fn(() => new Promise(r => { resolveFetch = r; })),
    };
    const proxy = createProxy(mockClient);

    const a = proxy.interpretationOverlays();
    const b = proxy.interpretationOverlays();
    resolveFetch!(overlayA);
    const first = await a;
    const second = await b;
    expect(second).not.toBe(first);
    first.length = 0;
    expect(second).toEqual(overlayA);
    expect(overlayA).toHaveLength(1);
  });

  it('does not cache: a call after the previous one resolved sends a new RPC', async () => {
    let calls = 0;
    const mockClient: any = {
      interpretationOverlays: jest.fn(async () => { calls++; return calls === 1 ? overlayA : overlayB; }),
    };
    const proxy = createProxy(mockClient);

    expect(await proxy.interpretationOverlays()).toEqual(overlayA);
    expect(await proxy.interpretationOverlays()).toEqual(overlayB);
    expect(calls).toBe(2);
  });

  it('shares a failed RPC with concurrent callers and does not keep it', async () => {
    let calls = 0;
    const mockClient: any = {
      interpretationOverlays: jest.fn(async () => {
        calls++;
        if (calls === 1) throw new Error('boom');
        return overlayA;
      }),
    };
    const proxy = createProxy(mockClient);

    const a = proxy.interpretationOverlays();
    const b = proxy.interpretationOverlays();
    await expect(a).rejects.toThrow('boom');
    await expect(b).rejects.toThrow('boom');
    expect(await proxy.interpretationOverlays()).toEqual(overlayA);
    expect(calls).toBe(2);
  });

  it('a read after acceptInterpretation resolves does not join an older in-flight RPC', async () => {
    const resolvers: Array<(v: any) => void> = [];
    const mockClient: any = {
      interpretationOverlays: jest.fn(() => new Promise(r => { resolvers.push(r); })),
      acceptInterpretation: jest.fn(async () => true),
    };
    const proxy = createProxy(mockClient);
    const before = proxy.interpretationOverlays();
    await proxy.acceptInterpretation('a');
    const after = proxy.interpretationOverlays();
    expect(resolvers.length).toBe(2);
    resolvers[0](overlayA);
    resolvers[1]([]);
    expect(await before).toEqual(overlayA);
    expect(await after).toEqual([]);
  });

  it('a read after rejectInterpretation resolves does not join an older in-flight RPC', async () => {
    const resolvers: Array<(v: any) => void> = [];
    const mockClient: any = {
      interpretationOverlays: jest.fn(() => new Promise(r => { resolvers.push(r); })),
      rejectInterpretation: jest.fn(async () => { throw new Error('reject failed'); }),
    };
    const proxy = createProxy(mockClient);
    const before = proxy.interpretationOverlays();
    // Detaches even when the write throws: it may have landed before the error.
    await expect(proxy.rejectInterpretation('a')).rejects.toThrow('reject failed');
    const after = proxy.interpretationOverlays();
    expect(resolvers.length).toBe(2);
    // The detached RPC settling first must not clear the newer one.
    resolvers[0](overlayA);
    expect(await before).toEqual(overlayA);
    const joiner = proxy.interpretationOverlays();
    expect(resolvers.length).toBe(2);
    resolvers[1]([]);
    expect(await after).toEqual([]);
    expect(await joiner).toEqual([]);
  });

  describe('scope', () => {
    const parentA = { id: 'soa://parent-a', predicate: 'ad4m://has_child' };
    const parentB = { id: 'soa://parent-b', predicate: 'ad4m://has_child' };

    function deferredClient() {
      const resolvers: Array<(v: any) => void> = [];
      const client: any = {
        interpretationOverlays: jest.fn(() => new Promise(r => { resolvers.push(r); })),
      };
      return { client, resolvers };
    }

    it('passes the scope to the client, and none when omitted', async () => {
      const client: any = { interpretationOverlays: jest.fn(async () => overlayA) };
      const proxy = createProxy(client);
      await proxy.interpretationOverlays(parentA);
      await proxy.interpretationOverlays();
      expect(client.interpretationOverlays).toHaveBeenNthCalledWith(1, 'test-uuid', parentA);
      expect(client.interpretationOverlays).toHaveBeenNthCalledWith(2, 'test-uuid', undefined);
    });

    it('sends one request per scope: different scopes, and a scoped and an unscoped call, do not share', async () => {
      const { client, resolvers } = deferredClient();
      const proxy = createProxy(client);
      const a = proxy.interpretationOverlays(parentA);
      const b = proxy.interpretationOverlays(parentB);
      const all = proxy.interpretationOverlays();
      expect(resolvers.length).toBe(3);
      resolvers[0](overlayA);
      resolvers[1](overlayB);
      resolvers[2]([...overlayA, ...overlayB]);
      expect(await a).toEqual(overlayA);
      expect(await b).toEqual(overlayB);
      expect(await all).toHaveLength(2);
    });

    it('shares one request between concurrent calls with the same scope', async () => {
      const { client, resolvers } = deferredClient();
      const proxy = createProxy(client);
      const first = proxy.interpretationOverlays(parentA);
      const second = proxy.interpretationOverlays({ ...parentA });
      expect(resolvers.length).toBe(1);
      resolvers[0](overlayA);
      expect(await first).toEqual(overlayA);
      expect(await second).toEqual(overlayA);
      expect(client.interpretationOverlays).toHaveBeenCalledTimes(1);
    });

    it('a read after acceptInterpretation does not join an older scoped request', async () => {
      const { client, resolvers } = deferredClient();
      client.acceptInterpretation = jest.fn(async () => true);
      const proxy = createProxy(client);
      const before = proxy.interpretationOverlays(parentA);
      await proxy.acceptInterpretation('a');
      const after = proxy.interpretationOverlays(parentA);
      expect(resolvers.length).toBe(2);
      resolvers[0](overlayA);
      resolvers[1]([]);
      expect(await before).toEqual(overlayA);
      expect(await after).toEqual([]);
    });
  });
});

// ── fix #1008: PerspectiveProxy.remove accepts bare Link ────────────────────
//
// PerspectiveClient.removeLink does `delete link.data.__typename` which throws
// when a bare Link (no .data) is passed. The fix resolves the Link to its stored
// LinkExpression first, so remove(new Link({...})) must work without error.
describe('PerspectiveProxy.remove with bare Link', () => {
  function makeStoredExpression(source: string, predicate: string, target: string): LinkExpression {
    const expr = new LinkExpression();
    expr.author = 'did:test:agent';
    expr.timestamp = '2026-01-01T00:00:00Z';
    expr.data = new Link({ source, predicate, target });
    expr.proof = { valid: true, invalid: false, signature: 'sig', key: 'key' } as any;
    return expr;
  }

  it('resolves a bare Link to the stored expression and removes it', async () => {
    const storedExpr = makeStoredExpression('s://a', 'p://b', 't://c');
    const removeLink = jest.fn().mockResolvedValue(true);
    const mockClient: any = {
      // queryLinks is what PerspectiveProxy.get calls
      queryLinks: jest.fn().mockResolvedValue([storedExpr]),
      removeLink,
    };
    const proxy = createProxy(mockClient);

    const result = await proxy.remove(new Link({ source: 's://a', predicate: 'p://b', target: 't://c' }));

    expect(result).toBe(true);
    // removeLink must have been called with the resolved expression, not the bare Link
    expect(removeLink).toHaveBeenCalledWith('test-uuid', storedExpr, undefined);
  });

  it('throws a descriptive error when no stored expression matches the bare Link', async () => {
    const mockClient: any = {
      queryLinks: jest.fn().mockResolvedValue([]),
    };
    const proxy = createProxy(mockClient);

    await expect(
      proxy.remove(new Link({ source: 'missing://src', predicate: 'p://pred', target: 'missing://tgt' }))
    ).rejects.toThrow('PerspectiveProxy.remove: no stored LinkExpression matches');
  });

  // Lal's #1011 review: the bare-Link resolution used `bare.predicate ||
  // undefined`, and the Link constructor coerces a missing predicate to "" —
  // so the predicate filter was silently dropped and matches[0] removed an
  // arbitrary source→target link under a different predicate.
  it('matches only predicate-less stored links when the bare Link has no predicate', async () => {
    const withPredicate = makeStoredExpression('s://a', 'p://b', 't://c');
    const withoutPredicate = makeStoredExpression('s://a', '', 't://c');
    // the store reports a missing predicate as null, not ''
    (withoutPredicate.data as any).predicate = null;
    const removeLink = jest.fn().mockResolvedValue(true);
    // the wrong candidate first: matches[0] of the unfiltered result
    const queryLinks = jest.fn().mockResolvedValue([withPredicate, withoutPredicate]);
    const mockClient: any = { queryLinks, removeLink };
    const proxy = createProxy(mockClient);

    await proxy.remove(new Link({ source: 's://a', target: 't://c' }));

    expect(removeLink).toHaveBeenCalledWith('test-uuid', withoutPredicate, undefined);
  });

  it('throws instead of removing a predicated link when the bare Link has no predicate', async () => {
    const withPredicate = makeStoredExpression('s://a', 'p://b', 't://c');
    const queryLinks = jest.fn().mockResolvedValue([withPredicate]);
    const mockClient: any = { queryLinks };
    const proxy = createProxy(mockClient);

    await expect(
      proxy.remove(new Link({ source: 's://a', target: 't://c' }))
    ).rejects.toThrow('no stored LinkExpression matches');
  });

  it('passes a full LinkExpressionInput through unchanged', async () => {
    const storedExpr = makeStoredExpression('s://x', 'p://y', 't://z');
    const removeLink = jest.fn().mockResolvedValue(true);
    const mockClient: any = {
      removeLink,
    };
    const proxy = createProxy(mockClient);

    await proxy.remove(storedExpr as any);
    // Should NOT have called queryLinks — no bare Link resolution needed
    expect(removeLink).toHaveBeenCalledWith('test-uuid', storedExpr, undefined);
  });
});

// #1291 review: addFlow writes only the difference between the stored and the
// wanted definition. These drive the real addFlow against an in-memory store,
// so each assertion is about what lands in the perspective.
describe('PerspectiveProxy.addFlow replace', () => {
  type Stored = { author: string; timestamp: string; data: { source: string; predicate?: string; target: string } };

  function memoryStore() {
    let links: Stored[] = [];
    let clock = 0;
    const stamp = (data: any): Stored => ({ author: 'did:test:agent', timestamp: String(++clock), data: { ...data } });
    const same = (a: Stored, b: Stored) => JSON.stringify(a) === JSON.stringify(b);
    const client: any = {
      queryLinks: jest.fn(async (_uuid: string, q: any) =>
        links.filter(l =>
          (!q.source || l.data.source === q.source) &&
          (!q.predicate || l.data.predicate === q.predicate) &&
          (!q.target || l.data.target === q.target))),
      addLink: jest.fn(async (_uuid: string, link: any) => {
        const expr = stamp(link);
        links.push(expr);
        return expr;
      }),
      linkMutations: jest.fn(async (_uuid: string, m: any) => {
        links = links.filter(l => !m.removals.some((r: Stored) => same(r, l)));
        links.push(...m.additions.map(stamp));
        return {};
      }),
    };
    return { proxy: createProxy(client), client, links: () => links };
  }

  const todoFlow = (n: number, namespace = 'todo://') => {
    const flow = new SHACLFlow('Todo', namespace);
    flow.addState({ name: 'ready', value: 0 });
    flow.addState({ name: 'done', value: 1, consensusRule: { n } } as any);
    flow.addTransition({ actionName: 'Complete', fromState: 'ready', toState: 'done', actions: [] });
    return flow;
  };
  const stateUri = todoFlow(1).stateUri('done');
  const transitionUri = todoFlow(1).transitionUri('ready', 'done', 'Complete');

  async function rules(proxy: PerspectiveProxy): Promise<number[]> {
    const found = await proxy.get(new LinkQuery({ source: stateUri, predicate: 'ad4m://consensusRule' }));
    return found.map(l => JSON.parse(Literal.fromUrl(l.data.target).get() as string).n);
  }

  it('replaces a changed rule and keeps links the definition does not own', async () => {
    const { proxy } = memoryStore();
    await proxy.addFlow('Todo', todoFlow(2));
    const flowUri = todoFlow(1).flowUri;
    await proxy.add(new Link({ source: flowUri, predicate: 'todo://receipt', target: 'todo://r1' }));
    await proxy.add(new Link({ source: stateUri, predicate: 'app://label', target: 'literal://string:Done' }));
    await proxy.add(new Link({ source: transitionUri, predicate: 'app://icon', target: 'app://check' }));

    await proxy.addFlow('Todo', todoFlow(3));

    expect(await rules(proxy)).toEqual([3]);
    expect(await proxy.get(new LinkQuery({ source: flowUri, predicate: 'todo://receipt' }))).toHaveLength(1);
    expect(await proxy.get(new LinkQuery({ source: stateUri, predicate: 'app://label' }))).toHaveLength(1);
    expect(await proxy.get(new LinkQuery({ source: transitionUri, predicate: 'app://icon' }))).toHaveLength(1);
  });

  it('writes nothing when the definition is unchanged', async () => {
    const { proxy, client, links } = memoryStore();
    await proxy.addFlow('Todo', todoFlow(3));
    const before = JSON.stringify(links());
    const calls = client.linkMutations.mock.calls.length;

    await proxy.addFlow('Todo', todoFlow(3));

    // Removing every link and adding it back would keep the count; it would
    // not keep each link's author and timestamp.
    expect(client.linkMutations.mock.calls.length).toBe(calls);
    expect(JSON.stringify(links())).toBe(before);
  });

  it('removes a retired stateCheck from an older definition', async () => {
    const { proxy } = memoryStore();
    await proxy.addFlow('Todo', todoFlow(3));
    await proxy.add(new Link({ source: stateUri, predicate: 'ad4m://stateCheck', target: 'literal://string:old' }));

    await proxy.addFlow('Todo', todoFlow(3));

    expect(await proxy.get(new LinkQuery({ source: stateUri, predicate: 'ad4m://stateCheck' }))).toHaveLength(0);
  });

  it('leaves no definition links on a state the new definition drops', async () => {
    const { proxy, links } = memoryStore();
    await proxy.addFlow('Todo', todoFlow(2));
    const flow = new SHACLFlow('Todo', 'todo://');
    flow.addState({ name: 'ready', value: 0 });

    await proxy.addFlow('Todo', flow);

    expect(links().filter(l => l.data.source === stateUri || l.data.target === stateUri)).toEqual([]);
  });

  it('moves the name to the new flow URI when the namespace changes', async () => {
    const { proxy } = memoryStore();
    await proxy.addFlow('Todo', todoFlow(2, 'old://'));

    await proxy.addFlow('Todo', todoFlow(2, 'new://'));

    const registered = await proxy.get(new LinkQuery({ source: Literal.from('Todo').toUrl(), predicate: 'ad4m://flow_uri' }));
    expect(registered.map(l => l.data.target)).toEqual([todoFlow(2, 'new://').flowUri]);
    expect((await proxy.getFlow('Todo'))?.flowUri).toBe(todoFlow(2, 'new://').flowUri);
  });
});

describe('PerspectiveProxy.getSingleTarget', () => {
  it('queries without the target and leaves its argument unchanged', async () => {
    const found = LinkExpression.fromWire({
      author: 'did:test', timestamp: '2026-01-01T00:00:00Z',
      data: { source: 's://1', predicate: 'p://name', target: 'literal://found' },
      proof: { key: 'k', signature: 's' },
    } as any);
    const client = { queryLinks: jest.fn().mockResolvedValue([found]) } as any;
    const query = new LinkQuery({ source: 's://1', predicate: 'p://name', target: 'literal://old' });

    await expect(createProxy(client).getSingleTarget(query)).resolves.toBe('literal://found');
    expect(client.queryLinks.mock.calls[0][1].target).toBeUndefined();
    expect(query.target).toBe('literal://old');
  });

  it('passes an explicit limit of 0 on to the executor', async () => {
    // The executor answers limit 0 with no links, as Perspective.get does.
    const client = { queryLinks: jest.fn().mockResolvedValue([]) } as any;
    const query = new LinkQuery({ source: 's://1', predicate: 'p://name', limit: 0 });

    await expect(createProxy(client).getSingleTarget(query)).resolves.toBeNull();
    expect(client.queryLinks.mock.calls[0][1].limit).toBe(0);
  });
});

// A read right after an awaited write sees the write: `mutate` writes in the
// executor, and querySparql keeps no result once its call settles.
describe('PerspectiveProxy reads after write RPCs are fresh', () => {
  const query = 'SELECT ?v WHERE { <ad4m://m/1> <test://text> ?v }';

  function client() {
    const marker = new LinkExpression();
    marker.data = new Link({ source: 'test://ReadableShape', predicate: 'ad4m://abstract', target: 'literal:true' });
    return {
      querySparql: jest.fn()
        .mockResolvedValueOnce([{ v: 'old' }])
        .mockResolvedValueOnce([{ v: 'new' }]),
      mutate: jest.fn().mockResolvedValue({ ids: [] }),
      queryLinks: jest.fn().mockResolvedValue([marker]),
    } as any;
  }

  it('after an update op', async () => {
    const c = client();
    const proxy = createProxy(c);
    expect(await proxy.querySparql(query)).toEqual([{ v: 'old' }]);
    await proxy.mutate([{ op: 'update', class: 'Readable', id: 'ad4m://m/1', set: { text: 'new' } }]);
    expect(c.mutate).toHaveBeenCalledWith(
      'test-uuid', [{ op: 'update', class: 'Readable', id: 'ad4m://m/1', set: { text: 'new' } }], {});
    expect(await proxy.querySparql(query)).toEqual([{ v: 'new' }]);
  });

  it('after delete of a built-in TextContent row', async () => {
    const c = client();
    const proxy = createProxy(c);
    expect(await proxy.querySparql(query)).toEqual([{ v: 'old' }]);
    await new TextContent(proxy, 'ad4m://m/1').delete();
    expect(c.mutate).toHaveBeenCalledWith(
      'test-uuid', [{ op: 'delete', class: 'ad4m://TextContent', id: 'ad4m://m/1' }], {});
    expect(await proxy.querySparql(query)).toEqual([{ v: 'new' }]);
  });
});

// A failure part-way through a write can reject the call after some links are
// already gone. A read right after must reach the executor.
describe('PerspectiveProxy reads after a rejected instance write are fresh', () => {
  const query = 'SELECT ?v WHERE { <ad4m://m/1> <test://text> ?v }';
  const partial = Object.assign(new Error('partiallyRemoved'), { data: { kind: 'partiallyRemoved', removed: 2 } });

  function client() {
    return {
      querySparql: jest.fn()
        .mockResolvedValueOnce([{ v: 'old' }])
        .mockResolvedValueOnce([]),
      mutate: jest.fn().mockRejectedValue(partial),
    } as any;
  }

  it('after mutate rejects', async () => {
    const proxy = createProxy(client());
    expect(await proxy.querySparql(query)).toEqual([{ v: 'old' }]);
    await expect(proxy.mutate([{ op: 'delete', class: 'Note', id: 'ad4m://m/1' }])).rejects.toBe(partial);
    expect(await proxy.querySparql(query)).toEqual([]);
  });
});
