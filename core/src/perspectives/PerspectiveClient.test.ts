import { PerspectiveClient } from "./PerspectiveClient"
import { PerspectiveHandle, PerspectiveState } from "./PerspectiveHandle"
import { PerspectiveProxy } from "./PerspectiveProxy"
import { RpcError } from "../apiClient"
import { LinkQuery } from "./LinkQuery"

/**
 * Unit tests for PerspectiveClient RPC operations.
 * Uses a mock ApiClient to isolate from real WebSocket connections.
 */

// Mock ApiClient so we can control call/on behavior
const mockCall = jest.fn()
const mockOn = jest.fn().mockReturnValue(() => {})

jest.mock('../apiClient', () => {
    return {
        ApiClient: jest.fn().mockImplementation(() => ({
            call: mockCall,
            on: mockOn,
        })),
        RpcError: class RpcError extends Error {
            readonly status: number
            readonly body: string
            constructor(status: number, body: string) {
                super(`RPC error ${status}: ${body}`)
                this.name = "RpcError"
                this.status = status
                this.body = body
            }
        },
    }
})

function makeHandle(uuid: string, name: string, state = PerspectiveState.Private): PerspectiveHandle {
    const h = new PerspectiveHandle(uuid, name, state)
    return h
}

describe('PerspectiveClient RPC operations', () => {
    beforeEach(() => {
        mockCall.mockReset()
        mockOn.mockReset().mockReturnValue(() => {})
    })

    it('byUUID returns a PerspectiveProxy for a valid UUID', async () => {
        const handle = makeHandle('uuid-1', 'Test')
        mockCall.mockResolvedValue(handle)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const proxy = await client.byUUID('uuid-1')

        expect(proxy).not.toBeNull()
        expect(proxy!.uuid).toBe('uuid-1')
        expect(proxy!.name).toBe('Test')
        expect(mockCall).toHaveBeenCalledWith('perspective.get', { uuid: 'uuid-1' })
    })

    it('byUUID returns null when server returns null', async () => {
        mockCall.mockResolvedValue(null)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const proxy = await client.byUUID('non-existent')

        expect(proxy).toBeNull()
    })

    it('byUUID returns null on 404 RpcError', async () => {
        mockCall.mockRejectedValue(new RpcError(404, 'Not found'))

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const proxy = await client.byUUID('missing')

        expect(proxy).toBeNull()
    })

    it('byUUID rethrows non-404 errors', async () => {
        mockCall.mockRejectedValue(new RpcError(500, 'Internal error'))

        const client = new PerspectiveClient('http://localhost:12000', 'token')

        await expect(client.byUUID('error-uuid')).rejects.toThrow('RPC error 500')
    })

    it('all() returns array of PerspectiveProxy instances', async () => {
        const handles = [
            makeHandle('uuid-a', 'A'),
            makeHandle('uuid-b', 'B'),
        ]
        mockCall.mockResolvedValue(handles)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const all = await client.all()

        expect(all.length).toBe(2)
        expect(all[0].uuid).toBe('uuid-a')
        expect(all[0].name).toBe('A')
        expect(all[1].uuid).toBe('uuid-b')
        expect(all[1].name).toBe('B')
        expect(mockCall).toHaveBeenCalledWith('perspective.all', {})
    })

    it('add() creates a perspective and returns a proxy', async () => {
        const handle = makeHandle('uuid-new', 'New')
        mockCall.mockResolvedValue(handle)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const proxy = await client.add('New')

        expect(proxy.uuid).toBe('uuid-new')
        expect(proxy.name).toBe('New')
        expect(mockCall).toHaveBeenCalledWith('perspective.create', { name: 'New' })
    })

    it('update() updates a perspective and returns a new proxy', async () => {
        const updatedHandle = makeHandle('uuid-u', 'Updated')
        mockCall.mockResolvedValue(updatedHandle)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const proxy = await client.update('uuid-u', 'Updated')

        expect(proxy.uuid).toBe('uuid-u')
        expect(proxy.name).toBe('Updated')
        expect(mockCall).toHaveBeenCalledWith('perspective.update', { uuid: 'uuid-u', name: 'Updated' })
    })

    it('remove() calls perspective.remove and returns result', async () => {
        mockCall.mockResolvedValue(true)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const result = await client.remove('uuid-r')

        expect(result).toEqual({ perspectiveRemove: true })
        expect(mockCall).toHaveBeenCalledWith('perspective.remove', { uuid: 'uuid-r' })
    })

    it('constructor opens no event subscription', () => {
        new PerspectiveClient('http://localhost:12000', 'token')

        expect(mockOn).not.toHaveBeenCalled()
    })

    it('on() registers with ApiClient.on and returns its release function', () => {
        const release = jest.fn()
        mockOn.mockReturnValue(release)
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const handler = jest.fn()

        const off = client.on('link-added', handler, { perspective: 'uuid-l' })

        expect(mockOn).toHaveBeenCalledWith('link-added', handler, { perspective: 'uuid-l' })
        off()
        expect(release).toHaveBeenCalledTimes(1)
    })

    it('runInterpretation forwards maxToolCalls, 0 included (single-shot)', async () => {
        mockCall.mockResolvedValue([])

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        await client.runInterpretation('uuid-i', [], 'base://', undefined, undefined, undefined, undefined, undefined, 0)
        expect(mockCall.mock.calls[0][0]).toBe('perspective.runInterpretation')
        expect(mockCall.mock.calls[0][1]).toMatchObject({ uuid: 'uuid-i', maxToolCalls: 0 })

        mockCall.mockClear()
        const proxy = new PerspectiveProxy(makeHandle('uuid-i', 'P'), client)
        await proxy.runInterpretation([], 'base://', undefined, { maxToolCalls: 0 })
        expect(mockCall.mock.calls[0][1]).toMatchObject({ uuid: 'uuid-i', maxToolCalls: 0 })
    })

    it('addLink calls perspective.addLink with correct params', async () => {
        const linkExpr = { author: 'did:test', timestamp: '2026-01-01', data: { source: 'a', target: 'b', predicate: 'c' }, proof: {} }
        mockCall.mockResolvedValue(linkExpr)

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const result = await client.addLink('uuid-l', { source: 'a', target: 'b', predicate: 'c' })

        expect(result).toEqual(linkExpr)
        expect(mockCall).toHaveBeenCalledWith('perspective.addLink', {
            uuid: 'uuid-l',
            link: { source: 'a', target: 'b', predicate: 'c' },
            status: 'shared',
            batchId: undefined,
        })
    })

    it('queryLinks sends query parameters correctly', async () => {
        mockCall.mockResolvedValue([])

        const client = new PerspectiveClient('http://localhost:12000', 'token')
        await client.queryLinks('uuid-q', new LinkQuery({ source: 'src', predicate: 'pred', target: 'tgt' }))

        expect(mockCall).toHaveBeenCalledWith(
            'perspective.queryLinks',
            expect.objectContaining({
                uuid: 'uuid-q',
                source: 'src',
                predicate: 'pred',
                target: 'tgt',
            }),
            undefined,
        )
    })

    // ── CallOptions forwarding (AbortSignal plumbing) ──────────────────
    //
    // These tests prove the new `options?` parameter on the long-running
    // query methods reaches `ApiClient.call` as the third argument.  The
    // wire-protocol behaviour (request.cancel + AbortError rejection) is
    // covered separately in apiClient.test.ts; here we just verify the
    // signal propagates through the SDK layer instead of being silently
    // dropped.

    it('querySparql forwards options to apiClient.call', async () => {
        mockCall.mockResolvedValue(JSON.stringify([]))
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const controller = new AbortController()
        await client.querySparql('uuid-q', 'SELECT * WHERE { ?s ?p ?o }', { signal: controller.signal })
        expect(mockCall).toHaveBeenCalledWith(
            'perspective.querySparql',
            expect.objectContaining({ uuid: 'uuid-q', query: 'SELECT * WHERE { ?s ?p ?o }' }),
            { signal: controller.signal },
        )
    })

    it('modelQuery forwards options to apiClient.call', async () => {
        mockCall.mockResolvedValue(JSON.stringify({ instances: [], totalCount: 0 }))
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const controller = new AbortController()
        await client.modelQuery('uuid-q', 'Recipe', '{}', { signal: controller.signal })
        expect(mockCall).toHaveBeenCalledWith(
            'perspective.modelQuery',
            expect.objectContaining({ uuid: 'uuid-q', class_name: 'Recipe' }),
            { signal: controller.signal },
        )
    })

    it('queryLinks forwards options to apiClient.call', async () => {
        mockCall.mockResolvedValue([])
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const controller = new AbortController()
        await client.queryLinks('uuid-q', new LinkQuery({ source: 'src' }), { signal: controller.signal })
        expect(mockCall).toHaveBeenCalledWith(
            'perspective.queryLinks',
            expect.objectContaining({ uuid: 'uuid-q', source: 'src' }),
            { signal: controller.signal },
        )
    })

    it('queryProlog forwards options to apiClient.call', async () => {
        mockCall.mockResolvedValue(JSON.stringify([]))
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const controller = new AbortController()
        await client.queryProlog('uuid-q', 'foo(X).', { signal: controller.signal })
        expect(mockCall).toHaveBeenCalledWith(
            'perspective.queryProlog',
            expect.objectContaining({ uuid: 'uuid-q', query: 'foo(X).' }),
            { signal: controller.signal },
        )
    })
})

describe('PerspectiveProxy.querySparql shares in-flight calls', () => {
    const QUERY = 'SELECT ?s WHERE { ?s ?p ?o }'

    function sparqlCalls() {
        return mockCall.mock.calls.filter(([method]) => method === 'perspective.querySparql').length
    }

    function makeProxy(client = new PerspectiveClient('http://localhost:12000', 'token'), uuid = 'uuid-s') {
        return new PerspectiveProxy(makeHandle(uuid, 'S'), client)
    }

    beforeEach(() => {
        mockCall.mockReset().mockResolvedValue(JSON.stringify([{ s: 'a' }]))
        mockOn.mockReset().mockReturnValue(() => {})
    })

    it('two concurrent identical calls make one RPC and return equal results', async () => {
        const proxy = makeProxy()
        const [a, b] = await Promise.all([proxy.querySparql(QUERY), proxy.querySparql(QUERY)])
        expect(sparqlCalls()).toBe(1)
        expect(a).toEqual([{ s: 'a' }])
        expect(b).toEqual(a)
    })

    it('shares across proxies of the same perspective on one client', async () => {
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        await Promise.all([makeProxy(client).querySparql(QUERY), makeProxy(client).querySparql(QUERY)])
        expect(sparqlCalls()).toBe(1)
    })

    it('gives each caller its own result object', async () => {
        const proxy = makeProxy()
        const [a, b] = await Promise.all([proxy.querySparql(QUERY), proxy.querySparql(QUERY)])
        expect(a).not.toBe(b)
        a[0].s = 'changed'
        expect(b).toEqual([{ s: 'a' }])
    })

    it('a call after the first settled makes a new RPC and sees the new result', async () => {
        const proxy = makeProxy()
        await proxy.querySparql(QUERY)
        mockCall.mockResolvedValue(JSON.stringify([{ s: 'b' }]))
        expect(await proxy.querySparql(QUERY)).toEqual([{ s: 'b' }])
        expect(sparqlCalls()).toBe(2)
    })

    it('does not share between perspectives, queries or clients', async () => {
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        await Promise.all([
            makeProxy(client, 'p1').querySparql(QUERY),
            makeProxy(client, 'p2').querySparql(QUERY),
            makeProxy(client, 'p1').querySparql(QUERY + ' LIMIT 1'),
            makeProxy(undefined, 'p1').querySparql(QUERY),
        ])
        expect(sparqlCalls()).toBe(4)
    })

    it('a failed call rejects every sharer, and the next call retries', async () => {
        const proxy = makeProxy()
        mockCall.mockRejectedValueOnce(new Error('boom'))
        const results = await Promise.allSettled([proxy.querySparql(QUERY), proxy.querySparql(QUERY)])
        expect(results.map(r => r.status)).toEqual(['rejected', 'rejected'])
        expect(await proxy.querySparql(QUERY)).toEqual([{ s: 'a' }])
        expect(sparqlCalls()).toBe(2)
    })

    it('a call with an AbortSignal makes its own RPC, so aborting it cannot fail another caller', async () => {
        const proxy = makeProxy()
        const controller = new AbortController()
        await Promise.all([proxy.querySparql(QUERY), proxy.querySparql(QUERY, { signal: controller.signal })])
        expect(sparqlCalls()).toBe(2)
    })

    // A query sent before a write answers with the state before it, so the
    // same query started after `await proxy.add(...)` must not join it.
    function executorAnsweringAtSendTime() {
        let rows = [{ s: 'old' }]
        const pending: Array<() => void> = []
        mockCall.mockImplementation((method: string) => {
            if (method === 'perspective.querySparql') {
                const answer = JSON.stringify(rows)
                return new Promise(resolve => pending.push(() => resolve(answer)))
            }
            rows = [{ s: 'old' }, { s: 'new' }]
            const added = { author: 'did:test', timestamp: '2026-01-01T00:00:00Z', data: { source: 'a', target: 'new' }, proof: { key: 'k', signature: 's' } }
            const replies: Record<string, unknown> = {
                'perspective.addLinks': [added],
                'perspective.removeLinks': [added],
                'perspective.linkMutations': { additions: [added], removals: [] },
                'perspective.commitBatch': { additions: [added], removals: [] },
                'perspective.addSdna': true,
                'perspective.rejectFlowProposal': { retractedLinks: 1 },
            }
            return Promise.resolve(method in replies ? replies[method] : added)
        })
        return { settleQueries: () => pending.splice(0).forEach(resolve => resolve()) }
    }

    it('a call started after a write makes its own RPC and reads the write back', async () => {
        const executor = executorAnsweringAtSendTime()
        const proxy = makeProxy()
        const before = proxy.querySparql(QUERY)
        await proxy.add({ source: 'a', target: 'new' })
        const after = proxy.querySparql(QUERY)
        executor.settleQueries()
        expect(await before).toEqual([{ s: 'old' }])
        expect(await after).toEqual([{ s: 'old' }, { s: 'new' }])
        expect(sparqlCalls()).toBe(2)
    })

    it('calls waiting before a write keep sharing their RPC', async () => {
        const executor = executorAnsweringAtSendTime()
        const proxy = makeProxy()
        const first = proxy.querySparql(QUERY)
        const second = proxy.querySparql(QUERY)
        await proxy.add({ source: 'a', target: 'new' })
        executor.settleQueries()
        expect(await first).toEqual([{ s: 'old' }])
        expect(await second).toEqual([{ s: 'old' }])
        expect(sparqlCalls()).toBe(1)
    })

    it('a write to another perspective does not split the sharing', async () => {
        const executor = executorAnsweringAtSendTime()
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const first = makeProxy(client, 'p1').querySparql(QUERY)
        await makeProxy(client, 'p2').add({ source: 'a', target: 'new' })
        const second = makeProxy(client, 'p1').querySparql(QUERY)
        executor.settleQueries()
        await Promise.all([first, second])
        expect(sparqlCalls()).toBe(1)
    })

    it('every write path of the client starts a new generation', async () => {
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const link = { source: 'a', target: 'new' }
        const stored = { author: 'did:test', timestamp: '2026-01-01T00:00:00Z', data: link, proof: { key: 'k', signature: 's' } } as any
        const writes: Array<() => Promise<unknown>> = [
            () => client.addLink('u', link),
            () => client.addLinks('u', [link]),
            () => client.removeLinks('u', [stored]),
            () => client.linkMutations('u', { additions: [link], removals: [] }),
            () => client.addLinkExpression('u', stored),
            () => client.updateLink('u', stored, link),
            () => client.removeLink('u', stored),
            () => client.executeCommands('u', '[]', 'expr', '[]'),
            () => client.createSubject('u', 'C', 'expr'),
            () => client.updateSubject('u', 'C', 'expr', '{}'),
            () => client.removeSubject('u', 'C', 'expr'),
            () => client.commitBatch('u', 'b'),
            // Executor methods whose handlers write links themselves (SHACL
            // and SDNA links, overlays, flow proposals, votes, fired marks,
            // receipts, processor configs).
            () => client.addSdna('u', 'C', undefined, 'subject_class', '{}'),
            () => client.addSdnaBatch('u', [{ name: 'C', sdnaType: 'subject_class', shaclJson: '{}' }]),
            () => client.runInterpretation('u', [], 'base://'),
            () => client.runInterpretationWithHarness('u', [], 'base://', 5),
            () => client.runAgent('u', [], { writeTools: ['add_link'] }),
            () => client.addAutoProcessor('u', { processorId: 'p' } as any),
            () => client.removeAutoProcessor('u', 'p'),
            () => client.acceptInterpretation('u', 'base://1'),
            () => client.rejectInterpretation('u', 'base://1'),
            () => client.proposeFlowTransition('u', 'flow://1', 'done'),
            () => client.acceptFlowProposal('u', 'proposal://1'),
            () => client.rejectFlowProposal('u', 'proposal://1'),
            () => client.mintFlowReceipt('u', 'flow://1'),
            // The validated instance writes.
            () => client.instanceCreate('u', { className: 'C', properties: {} } as any),
            () => client.instanceUpdate('u', { className: 'C', baseUri: 'expr', properties: {} } as any),
            () => client.instanceRemove('u', { className: 'C', baseUri: 'expr' } as any),
            () => client.instanceAddToCollection('u', { className: 'C', baseUri: 'expr', collection: 'c', itemUri: 'i' } as any),
            () => client.instanceRemoveFromCollection('u', { className: 'C', baseUri: 'expr', collection: 'c', itemUri: 'i' } as any),
        ]
        for (const write of writes) {
            const executor = executorAnsweringAtSendTime()
            mockCall.mockClear()
            const before = client.querySparql('u', QUERY)
            await write()
            const after = client.querySparql('u', QUERY)
            executor.settleQueries()
            expect([write.toString(), await after]).toEqual([write.toString(), [{ s: 'old' }, { s: 'new' }]])
            await before
            expect([write.toString(), sparqlCalls()]).toEqual([write.toString(), 2])
        }
    })

    it('a write that fails still starts a new generation', async () => {
        const executor = executorAnsweringAtSendTime()
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const before = client.querySparql('u', QUERY)
        // The executor may have written part of it before failing.
        mockCall.mockImplementationOnce(() => Promise.reject(new Error('write failed')))
        await expect(client.addLinks('u', [{ source: 'a', target: 'new' }])).rejects.toThrow('write failed')
        const after = client.querySparql('u', QUERY)
        executor.settleQueries()
        await Promise.all([before, after])
        expect(sparqlCalls()).toBe(2)
    })

    it('the generation moves when the write settles, not when it starts', async () => {
        let rows = [{ s: 'old' }]
        const pendingQueries: Array<() => void> = []
        let settleWrite = () => {}
        const added = { author: 'did:test', timestamp: '2026-01-01T00:00:00Z', data: { source: 'a', target: 'new' }, proof: { key: 'k', signature: 's' } }
        mockCall.mockImplementation((method: string) => {
            if (method === 'perspective.querySparql') {
                const answer = JSON.stringify(rows)
                return new Promise(resolve => pendingQueries.push(() => resolve(answer)))
            }
            return new Promise(resolve => {
                settleWrite = () => { rows = [{ s: 'old' }, { s: 'new' }]; resolve([added]) }
            })
        })
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const write = client.addLinks('u', [{ source: 'a', target: 'new' }])
        // Sent while the write is still running: may answer before it lands.
        const during = client.querySparql('u', QUERY)
        settleWrite()
        await write
        const after = client.querySparql('u', QUERY)
        pendingQueries.splice(0).forEach(resolve => resolve())
        expect(await during).toEqual([{ s: 'old' }])
        expect(await after).toEqual([{ s: 'old' }, { s: 'new' }])
        expect(sparqlCalls()).toBe(2)
    })

    it('a read-only agent session keeps the sharing', async () => {
        const executor = executorAnsweringAtSendTime()
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const first = client.querySparql('u', QUERY)
        await client.runAgent('u', [])
        const second = client.querySparql('u', QUERY)
        executor.settleQueries()
        await Promise.all([first, second])
        expect(sparqlCalls()).toBe(1)
    })
})

describe('PerspectiveProxy.getAllShacl reads shapes in one RPC', () => {
    const shape = (name: string) => ({
        name,
        shapeUri: `app://${name}Shape`,
        links: [{ source: `app://${name}Shape`, predicate: 'sh://targetClass', target: `app://${name}` }],
    })

    beforeEach(() => {
        mockCall.mockReset()
        mockOn.mockReset().mockReturnValue(() => {})
    })

    function proxy() {
        return new PerspectiveProxy(makeHandle('uuid-shacl', 'S'), new PerspectiveClient('http://localhost:12000', 'token'))
    }

    it('getAllShacl() makes one perspective.getAllShacl RPC with no name filter', async () => {
        mockCall.mockResolvedValue([shape('A'), shape('B')])
        const shapes = await proxy().getAllShacl()
        expect(mockCall.mock.calls).toEqual([['perspective.getAllShacl', { uuid: 'uuid-shacl' }]])
        expect(shapes.map(s => [s.name, s.shape.targetClass])).toEqual([['A', 'app://A'], ['B', 'app://B']])
    })

    it('getAllShacl({ names }) sends the names in the same single RPC', async () => {
        mockCall.mockResolvedValue([shape('B')])
        const shapes = await proxy().getAllShacl({ names: ['B', 'Missing'] })
        expect(mockCall.mock.calls).toEqual([['perspective.getAllShacl', { uuid: 'uuid-shacl', names: ['B', 'Missing'] }]])
        expect(shapes.map(s => s.name)).toEqual(['B'])
    })
})

describe('PerspectiveProxy.flowFired reads many instances in one RPC (P9)', () => {
    beforeEach(() => {
        mockCall.mockReset()
        mockOn.mockReset().mockReturnValue(() => {})
    })

    it('the fired marks of 20 runs take one perspective.flowFired RPC', async () => {
        const runs = Array.from({ length: 20 }, (_, i) => `flow://run/${i}`)
        const entries = runs.map((instance, i) => ({ instance, fired: i % 2 ? [`${instance}/p`] : [] }))
        mockCall.mockResolvedValue(entries)
        const proxy = new PerspectiveProxy(makeHandle('uuid-flow', 'F'), new PerspectiveClient('http://localhost:12000', 'token'))

        expect(await proxy.flowFired(runs)).toEqual(entries)
        expect(mockCall.mock.calls).toEqual([['perspective.flowFired', { uuid: 'uuid-flow', instances: runs }]])
    })
})

/**
 * Unit tests for PerspectiveProxy utility functions.
 */

describe('PerspectiveProxy getClassShape sh:in URI-decoding', () => {
    // This tests the sh:in parsing logic in getClassShape() which was fixed
    // to URI-decode values from the Rust executor's SPARQL results

    function parseShInValue(raw: string): Array<{ value: string; label?: string }> | undefined {
        // Reproduce the exact parsing logic from PerspectiveProxy.getClassShape()
        try {
            if (raw.startsWith('literal:string:')) {
                raw = decodeURIComponent(raw.substring('literal:string:'.length));
            }
            return JSON.parse(raw);
        } catch { return undefined; }
    }

    it('parses plain JSON sh:in values', () => {
        const result = parseShInValue('[{"value":"a"},{"value":"b","label":"B"}]');
        expect(result).toEqual([
            { value: 'a' },
            { value: 'b', label: 'B' },
        ]);
    });

    it('strips literal:string: prefix and parses', () => {
        const result = parseShInValue('literal:string:[{"value":"x"},{"value":"y"}]');
        expect(result).toEqual([
            { value: 'x' },
            { value: 'y' },
        ]);
    });

    it('URI-decodes encoded sh:in values from Rust executor', () => {
        // Rust executor may URI-encode the JSON when returning SPARQL results
        const encoded = 'literal:string:' + encodeURIComponent('[{"value":"hello world"},{"value":"a&b"}]');
        const result = parseShInValue(encoded);
        expect(result).toEqual([
            { value: 'hello world' },
            { value: 'a&b' },
        ]);
    });

    it('handles double-encoded brackets and quotes', () => {
        const encoded = 'literal:string:%5B%7B%22value%22%3A%22active%22%7D%2C%7B%22value%22%3A%22inactive%22%7D%5D';
        const result = parseShInValue(encoded);
        expect(result).toEqual([
            { value: 'active' },
            { value: 'inactive' },
        ]);
    });

    it('returns undefined for malformed JSON', () => {
        const result = parseShInValue('literal:string:not-json');
        expect(result).toBeUndefined();
    });

    it('handles already-decoded values without prefix', () => {
        const result = parseShInValue('[{"value":"test"}]');
        expect(result).toEqual([{ value: 'test' }]);
    });
})

describe('PerspectiveClient builds SDK classes from wire data', () => {
    const wireLink = {
        author: 'did:test', timestamp: '2026-01-01T00:00:00Z',
        data: { source: 'a', target: 'b', predicate: null },
        proof: { key: 'k', signature: 's', valid: true, invalid: false },
        status: 'SHARED' as const,
    }

    beforeEach(() => {
        mockCall.mockReset()
    })

    it('queryLinks returns LinkExpressions with a working hash()', async () => {
        mockCall.mockResolvedValue([wireLink])
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const [link] = await client.queryLinks('uuid-q', new LinkQuery({ source: 'a' }))

        expect(typeof link.hash()).toBe('number')
        expect(link.status).toBe('SHARED')
        expect(link.proof.valid).toBe(true)
    })

    it('byUUID gives the neighbourhood meta a Perspective with get()', async () => {
        mockCall.mockResolvedValue({
            uuid: 'uuid-n', name: 'N', state: 'SYNCED', sharedUrl: 'neighbourhood://x', owners: ['did:o'],
            neighbourhood: {
                author: 'did:test', timestamp: 't', proof: wireLink.proof,
                data: { linkLanguage: 'lang', meta: { links: [wireLink] } },
            },
        })
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const proxy = await client.byUUID('uuid-n')

        expect(proxy!.sharedUrl).toBe('neighbourhood://x')
        const meta = proxy!.neighbourhood!.data.meta
        expect(meta.get(new LinkQuery({ source: 'a' }))).toHaveLength(1)
    })

    it('linkMutations sends wire removals and returns LinkExpressionMutations', async () => {
        mockCall.mockResolvedValue({ additions: [wireLink], removals: [], updates: [] })
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const removal = { ...wireLink, data: { source: 'a', target: 'b' }, hash: () => 0 }
        const result = await client.linkMutations('uuid-m', { additions: [], removals: [removal] }, 'local')

        expect(typeof result.additions[0].hash()).toBe('number')
        expect(mockCall).toHaveBeenCalledWith('perspective.linkMutations', {
            uuid: 'uuid-m',
            mutations: {
                additions: [],
                removals: [{
                    author: 'did:test', timestamp: '2026-01-01T00:00:00Z',
                    data: { source: 'a', target: 'b', predicate: undefined },
                    proof: { key: 'k', signature: 's', valid: true, invalid: false },
                    status: 'SHARED',
                }],
            },
            status: 'local',
        })
    })

    it('removeLink sends the link without status and leaves the argument intact', async () => {
        mockCall.mockResolvedValue(true)
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        const link = { ...wireLink, data: { source: 'a', target: 'b' }, hash: () => 0 }
        await client.removeLink('uuid-r', link)

        expect(mockCall.mock.calls[0][1].link).not.toHaveProperty('status')
        expect(link.status).toBe('SHARED')
    })

    it('addSdna narrows the single/batch result union', async () => {
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        mockCall.mockResolvedValueOnce(true)
        expect(await client.addSdna('u', 'n', 'code', 'subject_class')).toBe(true)
        mockCall.mockResolvedValueOnce([true, false])
        expect(await client.addSdna('u', 'n', 'code', 'subject_class')).toBe(false)
        mockCall.mockResolvedValueOnce(true)
        expect(await client.addSdnaBatch('u', [{ name: 'n', sdnaType: 'flow' }])).toEqual([true])
        mockCall.mockResolvedValueOnce([true, false])
        expect(await client.addSdnaBatch('u', [{ name: 'n', sdnaType: 'flow' }])).toEqual([true, false])
    })

    it('interpretationOverlays narrows kind to create | update', async () => {
        mockCall.mockResolvedValue([{ base: 'b', kind: 'create', run: null, inferred: [['p', 1]] }])
        const client = new PerspectiveClient('http://localhost:12000', 'token')
        expect(await client.interpretationOverlays('u')).toEqual([
            { base: 'b', kind: 'create', run: null, inferred: [['p', 1]] },
        ])
    })
})
