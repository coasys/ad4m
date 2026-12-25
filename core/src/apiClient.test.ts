import { ApiClient, LONG_TIMEOUT_MS, RpcError } from "./apiClient"
import { AIClient, LOCAL_INSTALL_TIMEOUT_MS } from "./ai/AIClient"
import { AgentClient } from "./agent/AgentClient"
import { LanguageClient } from "./language/LanguageClient"
import { NeighbourhoodClient } from "./neighbourhood/NeighbourhoodClient"
import { PerspectiveClient } from "./perspectives/PerspectiveClient"
import { PerspectiveHandle } from "./perspectives/PerspectiveHandle"
import { PerspectiveProxy } from "./perspectives/PerspectiveProxy"
import { RuntimeClient } from "./runtime/RuntimeClient"
import { ExpressionClient } from "./expression/ExpressionClient"

type AnyMsg = Record<string, any>

/** A socket the tests drive by hand: open(), drop(), reply(). */
class TestSocket {
    static instances: TestSocket[] = []
    /** Open on the next microtask, like a reachable server. */
    static autoOpen = false
    /** Fire onclose some time after close(), like browsers and `ws`. */
    static asyncClose = false
    /** close() never fires onclose: a dead TCP connection, whose close frame
     *  no peer answers, can stay CLOSING for minutes. */
    static closeHangs = false
    /** Answer `ping` with `pong`, as the executor does while calls run. */
    static answersPings = true

    readyState = 0
    sent: AnyMsg[] = []
    /** `runtime.info` requests the client sent on this socket. The reply is left
     *  to the test (the housekeeping call is kept off `sent`, which the tests
     *  read as the calls the app made); unanswered it sits pending like any
     *  request and the probe covers it, while its `watch` flag lets the socket
     *  close over it. */
    infoRequests = 0
    onopen: (() => void) | null = null
    onmessage: ((ev: { data: string }) => void) | null = null
    onerror: ((ev: unknown) => void) | null = null
    onclose: ((ev: { code: number; reason: string }) => void) | null = null

    constructor(public url: string) {
        TestSocket.instances.push(this)
        if (TestSocket.autoOpen) queueMicrotask(() => this.open())
    }
    send(data: string) {
        const msg = JSON.parse(data)
        if (msg.type === 'runtime.info') {
            this.infoRequests++
            return
        }
        this.sent.push(msg)
        if (msg.type === 'ping' && TestSocket.answersPings) {
            queueMicrotask(() => { if (this.readyState === 1) this.reply({ type: 'pong' }) })
        }
    }
    close() {
        if (TestSocket.closeHangs) {
            this.readyState = 2
        } else if (TestSocket.asyncClose) {
            this.readyState = 2
            setTimeout(() => this.drop(), 5)
        } else {
            this.drop()
        }
    }
    open() { this.readyState = 1; this.onopen?.() }
    /** Close from the server side; 1006 is an abnormal close with no close frame. */
    drop(code = 1006, reason = '') { this.readyState = 3; this.onclose?.({ code, reason }) }
    reply(msg: AnyMsg) { this.onmessage?.({ data: JSON.stringify(msg) }) }
}

const url = 'http://localhost:1234'
const socket = (i: number) => TestSocket.instances[i]
const flush = () => new Promise((r) => setTimeout(r, 0))
const sleep = (ms: number) => new Promise((r) => setTimeout(r, ms))
/** Starts a connection the way an event subscriber does. */
const open = () => { client.on('agent-updated', () => {}) }

let client: ApiClient
beforeEach(() => {
    TestSocket.instances = []
    TestSocket.autoOpen = true
    TestSocket.asyncClose = false
    TestSocket.closeHangs = false
    TestSocket.answersPings = true
    client = new ApiClient(url, undefined, TestSocket as unknown as new (url: string) => WebSocket)
})
afterEach(() => client.closeAll())

/** Transport tests send arbitrary method names, outside the typed table. */
type UntypedCall = (type: string, params?: unknown, options?: object) => Promise<unknown>

/** A call whose rejection counts as handled until the test awaits it. */
function call<T = unknown>(type: string, params?: Record<string, unknown>, options?: object): Promise<T> {
    const promise = (client.call as UntypedCall)(type, params ?? {}, options) as Promise<T>
    promise.catch(() => {})
    return promise
}

/** Reads how `promise` settled so far: 'pending', 'resolved' or the rejection. */
function outcomeOf(promise: Promise<unknown>): () => unknown {
    let outcome: unknown = 'pending'
    promise.then(() => { outcome = 'resolved' }, (e) => { outcome = e })
    return () => outcome
}

describe('ApiClient calls', () => {
    it('sends the call and resolves with the reply', async () => {
        const promise = call('agent.get', { foo: 'bar' })
        await flush()
        const req = socket(0).sent[0]
        expect(req).toMatchObject({ type: 'agent.get', params: { foo: 'bar' } })
        socket(0).reply({ id: req.id, result: { did: 'd' } })
        await expect(promise).resolves.toEqual({ did: 'd' })
    })

    it('rejects with AbortError before opening a socket if the signal is already aborted', async () => {
        const controller = new AbortController()
        controller.abort()
        await expect(call('agent.get', {}, { signal: controller.signal })).rejects.toMatchObject({ name: 'AbortError' })
        expect(TestSocket.instances).toHaveLength(0)
    })

    it('sends request.cancel and rejects with AbortError when the signal fires in flight', async () => {
        const controller = new AbortController()
        const promise = call('perspective.querySparql', { uuid: 'u' }, { signal: controller.signal })
        await flush()
        const req = socket(0).sent[0]

        controller.abort()
        expect(socket(0).sent[1]).toMatchObject({ type: 'request.cancel', params: { targetId: req.id } })
        await expect(promise).rejects.toMatchObject({ name: 'AbortError' })
    })

    it('drops a late reply to an aborted call and the cancel ack', async () => {
        const events: unknown[] = []
        client.on('agent-updated', (e) => { events.push(e) })
        const controller = new AbortController()
        const promise = call('perspective.querySparql', { uuid: 'u' }, { signal: controller.signal })
        await flush()
        controller.abort()
        await expect(promise).rejects.toMatchObject({ name: 'AbortError' })

        socket(0).reply({ id: socket(0).sent[0].id, result: '[]' })
        socket(0).reply({ id: socket(0).sent[1].id, result: { cancelled: true } })
        expect(events).toEqual([])
    })

    it('rejects with an RpcError carrying the code and message of an error reply', async () => {
        const promise = call('perspective.get', { uuid: 'u' })
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: 404, message: 'perspective not found' } })
        const error = await promise.catch((e) => e)
        expect(error).toBeInstanceOf(RpcError)
        expect(error).toMatchObject({ status: 404, body: 'perspective not found' })
    })

    it('rejects with status 500 when an error reply has no code', async () => {
        const promise = call('agent.get')
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { message: 'boom' } })
        await expect(promise).rejects.toMatchObject({ name: 'RpcError', status: 500, body: 'boom' })
    })

    it('sends no request.cancel when the signal fires after the call settled', async () => {
        const controller = new AbortController()
        const promise = call('agent.get', {}, { signal: controller.signal })
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await promise

        controller.abort()
        expect(socket(0).sent).toHaveLength(1)
    })
})

describe('ApiClient calls that open something on the executor (OPENS_METHODS)', () => {
    it('sends request.cancel when such a call times out', async () => {
        const promise = call('perspective.subscribe', { uuid: 'u' }, { timeoutMs: 50 })
        await flush()
        const req = socket(0).sent[0]
        await expect(promise).rejects.toMatchObject({ name: 'RpcError', status: 408 })
        expect(socket(0).sent[1]).toMatchObject({ type: 'request.cancel', params: { targetId: req.id } })
    })

    it('sends no request.cancel when a call without it times out', async () => {
        // A write that timed out still runs to its end on the executor.
        const promise = call('perspective.addLink', { uuid: 'u' }, { timeoutMs: 50 })
        await flush()
        await expect(promise).rejects.toMatchObject({ status: 408 })
        expect(socket(0).sent.map((m) => m.type)).toEqual(['perspective.addLink'])
    })

    it('drops a reply that crossed the cancel: the caller owns the id it sent', async () => {
        const events: unknown[] = []
        client.on('agent-updated', (e) => { events.push(e) })
        const promise = call('perspective.subscribe', { uuid: 'u', subscriptionId: 's1' }, { timeoutMs: 50 })
        await flush()
        const req = socket(0).sent.find((m) => m.type === 'perspective.subscribe')!
        await expect(promise).rejects.toMatchObject({ status: 408 })

        const cancel = socket(0).sent.find((m) => m.type === 'request.cancel')!
        socket(0).reply({ id: cancel.id, result: { cancelled: false, targetId: req.id } })
        socket(0).reply({ id: req.id, result: { subscriptionId: 's1' } })
        expect(events).toEqual([])
        // The client stays usable: the next call is answered as usual.
        const next = call('agent.get')
        await flush()
        const nextReq = socket(0).sent[socket(0).sent.length - 1]
        socket(0).reply({ id: nextReq.id, result: { did: 'd' } })
        await expect(next).resolves.toEqual({ did: 'd' })
    })
})

describe('ApiClient connect-phase failures', () => {
    beforeEach(() => { TestSocket.autoOpen = false })

    it('rejects with 503 before its timeout when every socket closes before the call goes out', async () => {
        jest.useFakeTimers()
        try {
            const timeoutMs = 10_000
            const outcome = outcomeOf(call('agent.get', {}, { timeoutMs }))
            let dropped = 0
            for (let elapsed = 0; elapsed < timeoutMs - 100 && outcome() === 'pending'; elapsed += 100) {
                while (dropped < TestSocket.instances.length) socket(dropped++).drop()
                await jest.advanceTimersByTimeAsync(100)
            }
            expect(outcome()).toMatchObject({ name: 'RpcError', status: 503 })
        } finally {
            jest.useRealTimers()
        }
    })

    it('sends a call made while the first connect is refused once a later socket opens', async () => {
        // An executor that logs "API server starting" before it binds refuses the first connect.
        jest.useFakeTimers()
        try {
            const promise = call<string>('agent.generate', { passphrase: 'p' }, { timeoutMs: 10_000 })
            socket(0).drop()
            await jest.advanceTimersByTimeAsync(500)
            socket(1).open()
            expect(socket(1).sent[0]).toMatchObject({ type: 'agent.generate' })
            socket(1).reply({ id: socket(1).sent[0].id, result: 'ok' })
            await expect(promise).resolves.toBe('ok')
        } finally {
            jest.useRealTimers()
        }
    })

    it("a replaced socket's late onclose does not fail the call on its successor", async () => {
        TestSocket.asyncClose = true
        open()
        socket(0).open()
        client.closeAll() // socket 0's onclose arrives 5 ms later
        const promise = call<string>('x')
        await sleep(10)
        socket(1).open()
        socket(1).reply({ id: socket(1).sent[0].id, result: 'ok' })
        await expect(promise).resolves.toBe('ok')
    })

    it('leaves no timers after closeAll', async () => {
        jest.useFakeTimers()
        try {
            const promise = call('agent.status')
            socket(0).open()
            socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
            await promise
            client.closeAll()
            expect(jest.getTimerCount()).toBe(0)
        } finally {
            jest.useRealTimers()
        }
    })

    it('rejects with 408 when the socket never opens within the timeout', async () => {
        const started = Date.now()
        await expect(call('agent.get', {}, { timeoutMs: 50 })).rejects.toMatchObject({ name: 'RpcError', status: 408 })
        expect(Date.now() - started).toBeLessThan(1_000)
    })

    it('closes a socket stuck connecting when a call times out, so the next call dials again', async () => {
        await expect(call('agent.get', {}, { timeoutMs: 20 })).rejects.toMatchObject({ status: 408 })
        expect(socket(0).readyState).toBe(3)

        const next = call<number>('agent.get')
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        socket(1).reply({ id: socket(1).sent[0].id, result: 1 })
        await expect(next).resolves.toBe(1)
    })

    it('keeps a socket stuck connecting while another call still waits on it', async () => {
        const first = call('agent.get', {}, { timeoutMs: 20 })
        const second = call<number>('agent.get', {}, { timeoutMs: 1_000 })
        await expect(first).rejects.toMatchObject({ status: 408 })
        expect(socket(0).readyState).toBe(0)
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await expect(second).resolves.toBe(1)
    })

    it('redials for subscribers when a stuck connect is dropped', async () => {
        open()
        await expect(call('agent.get', {}, { timeoutMs: 20 })).rejects.toMatchObject({ status: 408 })
        expect(socket(0).readyState).toBe(3)
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        const promise = call('agent.get')
        socket(1).reply({ id: socket(1).sent.at(-1)!.id, result: 1 })
        await expect(promise).resolves.toBe(1)
    })

    it('rejects callers waiting to connect when the client is closed', async () => {
        const promise = call('agent.get', {}, { timeoutMs: 1_000 })
        client.closeAll()
        await expect(promise).rejects.toMatchObject({ name: 'RpcError', status: 503 })
    })

    it('keeps the socket for a call still connecting when the last subscriber leaves', async () => {
        TestSocket.asyncClose = true
        const unsubscribe = client.on('agent-updated', () => {})
        const promise = call<number>('agent.get', {}, { timeoutMs: 1_000 })
        unsubscribe()
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await expect(promise).resolves.toBe(1)
    })
})

describe('ApiClient retries idempotent reads once after a reconnect', () => {
    beforeEach(() => {
        TestSocket.autoOpen = false
        jest.useFakeTimers()
    })
    afterEach(() => jest.useRealTimers())

    /** Drop socket `i` and let the reconnect timer open the next one. */
    function reconnect(i: number) {
        socket(i).drop()
        jest.advanceTimersByTime(500)
        socket(i + 1).open()
    }

    it('resends a read that was in flight and resolves it', async () => {
        const read = call('perspective.all')
        socket(0).open()
        reconnect(0)

        const resent = socket(1).sent[0]
        expect(resent).toEqual(socket(0).sent[0])
        socket(1).reply({ id: resent.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })

    it('rejects a write that was in flight with 503', async () => {
        const write = call('perspective.addLink', { uuid: 'u' })
        socket(0).open()
        socket(0).drop()
        await expect(write).rejects.toMatchObject({ name: 'RpcError', status: 503 })
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('rejects a read that drops again after its retry', async () => {
        const read = call('agent.get')
        socket(0).open()
        reconnect(0)
        socket(1).drop()
        await expect(read).rejects.toMatchObject({ name: 'RpcError', status: 503 })
    })
})

describe('ApiClient notices a socket that went silent', () => {
    // A network switch leaves the old socket OPEN: no FIN or RST ever arrives,
    // so no close event comes, and nothing the client sends gets an answer.
    beforeEach(() => {
        TestSocket.autoOpen = false
        TestSocket.closeHangs = true
        TestSocket.answersPings = false
        jest.useFakeTimers()
    })
    afterEach(() => jest.useRealTimers())

    it('drops a socket whose ping goes unanswered and redials; a pending write fails, a pending read is resent', async () => {
        open()
        socket(0).open()
        const write = outcomeOf(call('perspective.addLink', { uuid: 'u' }, { timeoutMs: 120_000 }))
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })
        expect(socket(0).sent.map(m => m.type)).toEqual(['events.watch', 'perspective.addLink', 'perspective.all'])

        // Silent from here on: no pong, no reply, no close event.
        await jest.advanceTimersByTimeAsync(20_000)
        expect(socket(0).sent.some(m => m.type === 'ping')).toBe(true)
        expect(socket(0).readyState).toBe(2)
        expect(write()).toMatchObject({ name: 'RpcError', status: 503 })

        await jest.advanceTimersByTimeAsync(500)
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        const sent = socket(1).sent.map(m => m.type)
        expect(sent).toContain('events.watch')
        expect(sent).toContain('perspective.all')
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])

        const next = call<number>('agent.status')
        socket(1).reply({ id: socket(1).sent.at(-1)!.id, result: 1 })
        await expect(next).resolves.toBe(1)

        // The dead socket's close event, if it ever comes, leaves its successor alone.
        socket(0).drop()
        await jest.advanceTimersByTimeAsync(1_000)
        expect(TestSocket.instances).toHaveLength(2)
        expect(socket(1).readyState).toBe(1)
    })

    it('keeps a socket while a large write it sent may still be crossing a slow link', async () => {
        // The executor reads a ping only after the frame sent before it, so a
        // 600 kB write on a slow link holds the pong back for as long as the
        // write takes. That silence is not a dead socket.
        open()
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: {} }) // the events.watch reply
        const write = call<string>('perspective.addLink', { uuid: 'u', blob: 'x'.repeat(600_000) }, { timeoutMs: 120_000 })
        await jest.advanceTimersByTimeAsync(30_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
        socket(0).reply({ id: socket(0).sent.find(m => m.type === 'perspective.addLink')!.id, result: 'done' })
        await expect(write).resolves.toBe('done')
        // Once heard from, the socket is held to the usual deadline again.
        await jest.advanceTimersByTimeAsync(20_000)
        expect(socket(0).readyState).toBe(2)
    })

    it('counts a write in the UTF-8 bytes it is sent as, not in characters', async () => {
        // 300 000 two-byte characters go out as 600 kB.
        open()
        socket(0).open()
        void call('perspective.addLink', { uuid: 'u', blob: 'é'.repeat(300_000) }, { timeoutMs: 120_000 }).catch(() => {})
        await jest.advanceTimersByTimeAsync(30_000)
        expect(socket(0).readyState).toBe(1)
    })

    it('keeps the time a large write needs when other messages come in while it is still going out', async () => {
        // Hearing from the executor says nothing about how far the upload got:
        // a 600 kB write takes 37.5 s at 16 kB/s, whatever arrives meanwhile.
        open()
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: {} }) // the events.watch reply
        const write = outcomeOf(call('perspective.addLink', { uuid: 'u', blob: 'x'.repeat(600_000) }, { timeoutMs: 120_000 }))
        await jest.advanceTimersByTimeAsync(1_000)
        socket(0).reply({ type: 'agent-updated' })
        await jest.advanceTimersByTimeAsync(14_000)
        socket(0).reply({ type: 'agent-updated' })
        await jest.advanceTimersByTimeAsync(15_000)
        expect(socket(0).readyState).toBe(1)
        expect(write()).toBe('pending')
        // The ping could reach the executor at 37.5 s; its pong gets 5 s more to come back.
        await jest.advanceTimersByTimeAsync(10_000)
        expect(socket(0).readyState).toBe(1)
        // Still unanswered at the next tick: dropped.
        await jest.advanceTimersByTimeAsync(10_000)
        expect(socket(0).readyState).toBe(2)
        expect(write()).toMatchObject({ name: 'RpcError', status: 503 })
    })

    it('gives a ping that waited behind a large write time for its pong to come back', async () => {
        // The write could have crossed at about 39.94 s, just before the 40 s tick.
        // The ping after it is read then, and its pong comes back 100 ms later.
        open()
        socket(0).open()
        const write = outcomeOf(call('perspective.addLink', { uuid: 'u', blob: 'x'.repeat(638_900) }, { timeoutMs: 120_000 }))
        await jest.advanceTimersByTimeAsync(40_040)
        expect(socket(0).readyState).toBe(1)
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(15_000)
        expect(socket(0).readyState).toBe(1)
        expect(write()).toBe('pending')
    })

    it('does not give a silent socket more time for what it sent after its unanswered ping', async () => {
        // Those frames queue behind the ping, so they cannot delay its pong.
        open()
        socket(0).open()
        for (let t = 0; t < 20_000; t += 2_000) {
            call('perspective.addLink', { uuid: 'u', blob: 'x'.repeat(20_000) }, { timeoutMs: 120_000 })
            await jest.advanceTimersByTimeAsync(2_000)
        }
        expect(socket(0).readyState).toBe(2)
    })

    it('judges a new socket by its own pings, not by its predecessor\'s', async () => {
        open()
        socket(0).open()
        await jest.advanceTimersByTimeAsync(20_000)
        expect(socket(0).readyState).toBe(2)
        await jest.advanceTimersByTimeAsync(500)
        socket(1).open()
        // Its first tick pings; nothing has gone unanswered on it yet.
        await jest.advanceTimersByTimeAsync(10_000)
        expect(socket(1).sent.some(m => m.type === 'ping')).toBe(true)
        expect(socket(1).readyState).toBe(1)
    })

    it('pings a quiet socket before it counts as silent, even when the timer fires late', async () => {
        // A socket with no traffic hears nothing until its first ping is answered.
        // Silence is counted from that ping, not from the last message.
        open()
        socket(0).open()
        await jest.advanceTimersByTimeAsync(9_990)
        // The interval fires 40 ms late.
        const now = performance.now.bind(performance)
        const late = jest.spyOn(performance, 'now').mockImplementation(() => now() + 50)
        try {
            await jest.advanceTimersByTimeAsync(10)
            expect(socket(0).sent.some(m => m.type === 'ping')).toBe(true)
            expect(socket(0).readyState).toBe(1)
            // Unanswered for a whole interval after that ping: dropped.
            await jest.advanceTimersByTimeAsync(10_000)
            expect(socket(0).readyState).toBe(2)
        } finally {
            late.mockRestore()
        }
    })

    it('ignores events that reach a socket after it was dropped', async () => {
        const seen = jest.fn()
        client.on('agent-updated', seen)
        open()
        socket(0).open()
        await jest.advanceTimersByTimeAsync(20_000)
        expect(socket(0).readyState).toBe(2)
        socket(0).reply({ type: 'agent-updated' })
        expect(seen).not.toHaveBeenCalled()
    })

    it('keeps a socket that answers its pings or sends anything else', async () => {
        open()
        socket(0).open()
        // Replies by hand: a pong after some pings, an event after the others.
        for (let i = 0; i < 6; i++) {
            await jest.advanceTimersByTimeAsync(10_000)
            if (i % 2 === 0) socket(0).reply({ type: 'pong' })
            else socket(0).reply({ type: 'agent-updated' })
        }
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
    })

    it('leaves no timers after closeAll on an open socket', async () => {
        const promise = call('agent.status')
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await promise
        client.closeAll()
        expect(jest.getTimerCount()).toBe(0)
    })
})

describe('ApiClient on a channel that cannot silently drop', () => {
    // The web executor's WorkerSocket (`noSilentDrop`): frames cross in
    // process and every end arrives as a close, so silence only ever means a
    // busy executor — as during its boot, when the Worker answers nothing
    // for tens of seconds. The probe's redial would only kill the calls it
    // was still answering.
    class WorkerChannel extends TestSocket { static readonly noSilentDrop = true }

    beforeEach(() => {
        TestSocket.autoOpen = false
        TestSocket.answersPings = false
        jest.useFakeTimers()
        client = new ApiClient(url, undefined, WorkerChannel as unknown as new (url: string) => WebSocket)
    })
    afterEach(() => jest.useRealTimers())

    it('sends no pings and never redials while the peer stays silent; a call outlasts the probe timings and is answered on the same socket', async () => {
        const status = outcomeOf(call('agent.status', {}, { timeoutMs: 120_000 }))
        socket(0).open()
        expect(socket(0).sent.map(m => m.type)).toEqual(['agent.status'])

        // Silent through every probe timing: the pending-call probe (4 s),
        // its check (8 s) and the ping interval (10 s) all pass.
        await jest.advanceTimersByTimeAsync(25_000)
        expect(socket(0).sent.every(m => m.type !== 'ping')).toBe(true)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
        expect(status()).toBe('pending')

        // The reply still arrives on the socket that took the call.
        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await jest.advanceTimersByTimeAsync(0)
        expect(status()).toBe('resolved')
    })

    it('runs no probe for checkConnection() or an urgent request on it', async () => {
        const status = call('agent.status', {}, { timeoutMs: 120_000 })
        socket(0).open()
        client.checkConnection()
        call('perspective.all', {}, { timeoutMs: 120_000, urgent: true })

        await jest.advanceTimersByTimeAsync(25_000)
        expect(socket(0).sent.every(m => m.type !== 'ping')).toBe(true)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)

        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await expect(status).resolves.toBe(1)
    })

    it('a network change tells onNetworkChange on the same socket instead of redialling it', () => {
        const target = new EventTarget()
        const g = globalThis as unknown as Record<string, unknown>
        g.addEventListener = target.addEventListener.bind(target)
        g.removeEventListener = target.removeEventListener.bind(target)
        try {
            const changed = jest.fn()
            client.onNetworkChange(changed)
            call('agent.status', {}, { timeoutMs: 120_000 })
            socket(0).open()

            target.dispatchEvent(new Event('online'))
            // The channel has no network path to lose: the callback fires on the socket that stays.
            expect(changed).toHaveBeenCalledTimes(1)
            expect(TestSocket.instances).toHaveLength(1)
            expect(socket(0).readyState).toBe(1)
        } finally {
            delete g.addEventListener
            delete g.removeEventListener
        }
    })

    it("still ends the socket's calls' wait and redials on the channel's own close — a dead Worker reports, not stays silent", async () => {
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })
        socket(0).open()
        // The Worker's `dead` closes every socket 1011: the end the probe never had to find.
        socket(0).drop(1011, 'web executor panicked: x')
        await jest.advanceTimersByTimeAsync(500)
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })
})

describe('ApiClient checkConnection', () => {
    // A network switch the platform says nothing about (no `online`): the
    // socket stays OPEN and silent. Something else noticed (ICE went
    // disconnected) and asks the client to check its socket now.
    beforeEach(() => {
        TestSocket.autoOpen = false
        TestSocket.closeHangs = true
        TestSocket.answersPings = false
        jest.useFakeTimers()
    })
    afterEach(() => jest.useRealTimers())

    const pings = (i: number) => socket(i).sent.filter(m => m.type === 'ping').length

    it('pings at once; a socket silent for the probe is dropped and the next dialled at once, but no onNetworkChange fires — socket evidence is no network change; onReconnect still does', async () => {
        const changed = jest.fn()
        const reconnected = jest.fn()
        client.onNetworkChange(changed)
        client.onReconnect(reconnected)
        open()
        socket(0).open()
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })

        client.checkConnection()
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(7_999)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)

        await jest.advanceTimersByTimeAsync(1)
        // Silent for the whole probe: dropped, and the next socket dialled
        // now, with no backoff. The redial is socket evidence only, so it
        // is not told as a network change.
        expect(pings(0)).toBe(1)
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
        expect(changed).not.toHaveBeenCalled()

        socket(1).open()
        expect(changed).not.toHaveBeenCalled()
        expect(reconnected).toHaveBeenCalledTimes(1)
        const sent = socket(1).sent.map(m => m.type)
        expect(sent[0]).toBe('events.watch')
        expect(sent).toContain('perspective.all')
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })

    it('gives the probe\'s pong time to come back after a large write sent before it could have crossed', async () => {
        // The write could have crossed at about 37.5 s; the pong comes back 100 ms later.
        open()
        socket(0).open()
        const write = outcomeOf(call('perspective.addLink', { uuid: 'u', blob: 'x'.repeat(600_000) }, { timeoutMs: 120_000 }))
        await jest.advanceTimersByTimeAsync(1_000)
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(36_600)
        expect(socket(0).readyState).toBe(1)
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(5_000)
        expect(socket(0).readyState).toBe(1)
        expect(write()).toBe('pending')
    })

    it('keeps a socket that answers the ping', async () => {
        TestSocket.answersPings = true
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(5_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
        expect(changed).not.toHaveBeenCalled()
    })

    it('keeps a socket that sends anything else within the deadline', async () => {
        open()
        socket(0).open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(2_500)
        socket(0).reply({ type: 'agent-updated' })
        await jest.advanceTimersByTimeAsync(5_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
    })

    it('sends one probe for several calls while one is pending', async () => {
        const changed = jest.fn()
        const reconnected = jest.fn()
        client.onNetworkChange(changed)
        client.onReconnect(reconnected)
        open()
        socket(0).open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(500)
        client.checkConnection()
        client.checkConnection()
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(15_500)
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        expect(changed).not.toHaveBeenCalled()
        expect(reconnected).toHaveBeenCalledTimes(1)
        await jest.advanceTimersByTimeAsync(10_000)
        expect(TestSocket.instances).toHaveLength(2)
    })

    it('a probe answered after the periodic ping fell due is not dropped by that ping', async () => {
        open()
        socket(0).open()
        // The periodic ping is due at 10 s; the probe starts just before it.
        await jest.advanceTimersByTimeAsync(9_500)
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(1_000)
        socket(0).reply({ type: 'pong' })
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
        // The periodic deadline still runs after the probe.
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(30_000)
        expect(socket(0).readyState).toBe(2)
    })

    it('does nothing without an open socket', async () => {
        client.checkConnection()
        expect(TestSocket.instances).toHaveLength(0)
        open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(5_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).sent).toEqual([])
    })

    it('leaves no timers after closeAll during a probe', async () => {
        const promise = call('agent.status')
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: 1 })
        await promise
        // A socket heard from in the last 5 s needs no probe.
        await jest.advanceTimersByTimeAsync(5_000)
        client.checkConnection()
        expect(pings(0)).toBe(1)
        client.closeAll()
        expect(jest.getTimerCount()).toBe(0)
    })

    // A busy socket (large live-query results ahead of the pong) answers late,
    // not never: one late pong must not drop a healthy call's socket.
    it('keeps a socket whose pong comes back after 3 s', async () => {
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(3_000)
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(5_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
        expect(changed).not.toHaveBeenCalled()
    })

    it('keeps a socket that answers any time before the deadline', async () => {
        open()
        socket(0).open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(7_999)
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(1_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
    })

    it('a later check after an answered one probes again, and drops a socket silent for it', async () => {
        open()
        socket(0).open()
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(5_000)
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(5_000)
        socket(0).reply({ type: 'pong' })
        await jest.advanceTimersByTimeAsync(6_000)
        client.checkConnection()
        await jest.advanceTimersByTimeAsync(8_000)
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
    })

    it('sends no probe when the socket delivered a message in the last 5 s', async () => {
        open()
        socket(0).open()
        await jest.advanceTimersByTimeAsync(1_000)
        socket(0).reply({ type: 'agent-updated' })
        await jest.advanceTimersByTimeAsync(4_999)
        client.checkConnection()
        expect(pings(0)).toBe(0)
        await jest.advanceTimersByTimeAsync(1)
        client.checkConnection()
        expect(pings(0)).toBe(1)
    })
})

describe('ApiClient pending-request probe', () => {
    // A request that gets no reply while nothing at all arrives on the
    // socket makes the socket itself suspect: after a few seconds the client
    // pings it. Anything back — the reply, a pong, an event — proves it.
    // A slow request on a socket that keeps delivering is just slow, and
    // times out as an RPC failure.
    beforeEach(() => {
        TestSocket.autoOpen = false
        TestSocket.closeHangs = true
        TestSocket.answersPings = false
        jest.useFakeTimers()
    })
    afterEach(() => jest.useRealTimers())

    const pings = (i: number) => socket(i).sent.filter(m => m.type === 'ping').length

    it('probes once a request has had no reply for 4 s and nothing arrived since it was sent; a give-up redials with no onNetworkChange, only onReconnect', async () => {
        const changed = jest.fn()
        const reconnected = jest.fn()
        client.onNetworkChange(changed)
        client.onReconnect(reconnected)
        open()
        socket(0).open()
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })

        await jest.advanceTimersByTimeAsync(3_999)
        expect(pings(0)).toBe(0)
        await jest.advanceTimersByTimeAsync(1)
        expect(pings(0)).toBe(1)

        // The probe meets silence: the socket is dropped and redialled at once.
        await jest.advanceTimersByTimeAsync(8_000)
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
        expect(changed).not.toHaveBeenCalled()

        socket(1).open()
        expect(changed).not.toHaveBeenCalled()
        expect(reconnected).toHaveBeenCalledTimes(1)
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })

    it('ends the probe on any frame: the reply itself proves the socket', async () => {
        open()
        socket(0).open()
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(0)).toBe(1)

        socket(0).reply({ id: socket(0).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await jest.advanceTimersByTimeAsync(8_000)
        expect(socket(0).readyState).toBe(1)
        await expect(read).resolves.toEqual(['p'])
    })

    it('ends the probe on a pong, and the pending request then fails as an RPC failure, not a dead socket', async () => {
        TestSocket.answersPings = true
        open()
        socket(0).open()
        const read = outcomeOf(call('perspective.all', {}, { timeoutMs: 30_000 }))
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(0)).toBe(1)

        // The ping's pong proves the socket; the unanswered request runs to
        // its own timeout and fails with 408, while the socket stays.
        await jest.advanceTimersByTimeAsync(26_000)
        expect(read()).toMatchObject({ name: 'RpcError', status: 408 })
        expect(socket(0).readyState).toBe(1)
    })

    it('probes no request that a frame postdates, however long it waits', async () => {
        open()
        socket(0).open()
        const read = outcomeOf(call('perspective.all', {}, { timeoutMs: 30_000 }))
        await jest.advanceTimersByTimeAsync(3_500)
        socket(0).reply({ type: 'agent-updated' })

        // The event after the request was sent proves the socket; pending for
        // 9.5 s now is the request's own wait, so no probe ping goes out.
        await jest.advanceTimersByTimeAsync(6_000)
        expect(pings(0)).toBe(0)
        expect(read()).toBe('pending')
    })

    it('sends one probe for several pending requests', async () => {
        open()
        socket(0).open()
        call('perspective.all', {}, { timeoutMs: 120_000 })
        await jest.advanceTimersByTimeAsync(3_000)
        call('agent.get', {}, { timeoutMs: 120_000 })
        await jest.advanceTimersByTimeAsync(1_000)
        expect(pings(0)).toBe(1)

        // The second request's 4 s pass inside the first's probe: still one ping.
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(4_000)
        expect(socket(0).readyState).toBe(2)
    })

    it('probes a request a reconnect sent again once the new socket goes quiet', async () => {
        open()
        socket(0).open()
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(8_000)
        expect(socket(0).readyState).toBe(2)

        // The read is resent on the new socket; its own silence re-arms the probe.
        socket(1).open()
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(1)).toBe(1)
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await jest.advanceTimersByTimeAsync(8_000)
        expect(socket(1).readyState).toBe(1)
        await expect(read).resolves.toEqual(['p'])
    })
})

describe('ApiClient urgent pending-request probe', () => {
    // A request that cannot wait the normal socket check is sent urgent:
    // on a socket nothing arrived on since it went out it probes after
    // 1 s, not 4, and the probe judges a still-silent socket after 3 s,
    // not 8 — the redial lands at about +4 s. A frame still proves the
    // socket, a large send ahead of the probe's ping still gets its drain
    // time, and one probe at a time stands.
    beforeEach(() => {
        TestSocket.autoOpen = false
        TestSocket.closeHangs = true
        TestSocket.answersPings = false
        jest.useFakeTimers()
    })
    afterEach(() => jest.useRealTimers())

    const pings = (i: number) => socket(i).sent.filter(m => m.type === 'ping').length

    it('probes an urgent request after 1 s of silence and drops a still-silent socket 3 s later — the redial lands at about +4 s', async () => {
        const changed = jest.fn()
        const reconnected = jest.fn()
        client.onNetworkChange(changed)
        client.onReconnect(reconnected)
        open()
        socket(0).open()
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000, urgent: true })

        // A normal request would probe at +4 s; the urgent one at +1 s.
        await jest.advanceTimersByTimeAsync(999)
        expect(pings(0)).toBe(0)
        await jest.advanceTimersByTimeAsync(1)
        expect(pings(0)).toBe(1)

        // The probe judges the socket after 3 s, not 8: drop at +4 s.
        await jest.advanceTimersByTimeAsync(2_999)
        expect(socket(0).readyState).toBe(1)
        await jest.advanceTimersByTimeAsync(1)
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
        expect(changed).not.toHaveBeenCalled()

        socket(1).open()
        expect(reconnected).toHaveBeenCalledTimes(1)
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })

    it('probes the successor for an urgent read handed to it when the superseded socket closes after the successor opened', async () => {
        client.setToken('a')
        open()
        socket(0).open()
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000, urgent: true })
        await jest.advanceTimersByTimeAsync(0)
        client.setToken('b')
        client.setToken('a')
        await jest.advanceTimersByTimeAsync(0)
        const successor = TestSocket.instances.length - 1
        expect(successor).toBeGreaterThan(0)
        socket(successor).open()
        // The read still belongs to the first socket: the successor's opening scan skipped it.
        await jest.advanceTimersByTimeAsync(0)
        socket(0).drop()
        await jest.advanceTimersByTimeAsync(0)
        expect(socket(successor).sent.map(m => m.type)).toContain('perspective.all')
        // The successor stays silent: the retry is probed after the urgent 1 s, not left to
        // the periodic ping or the request timeout.
        await jest.advanceTimersByTimeAsync(1_000)
        expect(pings(successor)).toBe(1)
    })

    it('never probes an urgent request on a socket that keeps delivering: each frame proves it', async () => {
        open()
        socket(0).open()
        const read = outcomeOf(call('perspective.all', {}, { timeoutMs: 30_000, urgent: true }))
        // Events keep arriving: each postdates the request's send and proves
        // the socket for it, so no probe ping goes out. The unanswered
        // request is just slow and waits for its reply.
        for (let t = 0; t < 12; t++) {
            await jest.advanceTimersByTimeAsync(800)
            socket(0).reply({ type: 'agent-updated' })
        }
        expect(pings(0)).toBe(0)
        expect(read()).toBe('pending')
        expect(socket(0).readyState).toBe(1)
    })

    it('lets the urgent probe\'s ping wait out a large send ahead of it before the socket is judged dead', async () => {
        open()
        socket(0).open()
        // About 37.5 s of drain on the slowest link ahead of the urgent request.
        call('perspective.addLink', { uuid: 'u', blob: 'x'.repeat(600_000) }, { timeoutMs: 120_000 })
        call('perspective.all', {}, { timeoutMs: 120_000, urgent: true })

        // The urgent wait still fires at +1 s; the ping queues behind the write.
        await jest.advanceTimersByTimeAsync(1_000)
        expect(pings(0)).toBe(1)

        // The verdict waits the drain plus the urgent share: still open at
        // +38 s, dropped after. The normal request's +4 s wake adds no
        // second ping while the urgent probe runs.
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(32_900)
        expect(socket(0).readyState).toBe(1)
        await jest.advanceTimersByTimeAsync(2_000)
        expect(socket(0).readyState).toBe(2)
    })

    it('moves a running probe\'s deadline earlier when an urgent request falls due — the drop lands at the ping\'s urgent wait, not the probe\'s own', async () => {
        open()
        socket(0).open()
        call('agent.get', {}, { timeoutMs: 120_000 })
        // The normal request's probe starts at +4 s and would run to +12 s.
        await jest.advanceTimersByTimeAsync(4_000)
        expect(pings(0)).toBe(1)

        await jest.advanceTimersByTimeAsync(500)
        call('perspective.all', {}, { timeoutMs: 120_000, urgent: true })
        // The urgent request falls due at +5.5 s inside the running probe:
        // its wait moves the verdict earlier, to the probe ping's urgent
        // deadline at +7 s — still one probe, so no second ping goes out.
        await jest.advanceTimersByTimeAsync(1_000)
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(1_499)
        expect(socket(0).readyState).toBe(1)
        await jest.advanceTimersByTimeAsync(1)
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
    })

    it('never moves a running probe\'s deadline later: a second urgent wait falling due keeps the urgent verdict', async () => {
        open()
        socket(0).open()
        call('perspective.all', {}, { timeoutMs: 120_000, urgent: true })
        // The urgent request's probe starts at +1 s and judges at +4 s.
        await jest.advanceTimersByTimeAsync(1_000)
        expect(pings(0)).toBe(1)

        await jest.advanceTimersByTimeAsync(500)
        call('agent.get', {}, { timeoutMs: 120_000, urgent: true })
        // The second urgent request falls due at +2.5 s inside the running
        // probe: the verdict is already the ping's urgent deadline, and the
        // new wait cannot lengthen it. The drop still lands at +4 s.
        await jest.advanceTimersByTimeAsync(1_000)
        expect(pings(0)).toBe(1)
        await jest.advanceTimersByTimeAsync(1_499)
        expect(socket(0).readyState).toBe(1)
        await jest.advanceTimersByTimeAsync(1)
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
    })
})

describe('ApiClient on a network change', () => {
    // A browser says the network changed with `online` on the window and
    // `change` on `navigator.connection` (Chromium). Node has neither, so the
    // tests install both, then take them away again.
    let window: EventTarget
    let connection: EventTarget
    const navigatorBefore = Object.getOwnPropertyDescriptor(globalThis, 'navigator')
    const g = globalThis as unknown as Record<string, unknown>

    beforeEach(() => {
        window = new EventTarget()
        connection = new EventTarget()
        g.addEventListener = window.addEventListener.bind(window)
        g.removeEventListener = window.removeEventListener.bind(window)
        Object.defineProperty(globalThis, 'navigator', { value: { connection }, configurable: true })
        // The old socket's close event never comes, as on a dead network.
        TestSocket.autoOpen = false
        TestSocket.closeHangs = true
        TestSocket.answersPings = false
        jest.useFakeTimers()
    })
    afterEach(() => {
        jest.useRealTimers()
        delete g.addEventListener
        delete g.removeEventListener
        if (navigatorBefore) Object.defineProperty(globalThis, 'navigator', navigatorBefore)
    })

    const online = () => window.dispatchEvent(new Event('online'))
    /** Set what the platform reports: `navigator.connection.type` and `navigator.onLine`. */
    const setNet = ({ type, onLine }: { type?: string; onLine?: boolean }) => {
        if (type !== undefined) (connection as unknown as { type: string }).type = type
        if (onLine !== undefined) (globalThis as unknown as { navigator: { onLine: boolean } }).navigator.onLine = onLine
    }

    // Chromium fires `change` whenever its downlink or rtt estimate moves,
    // as a busy call makes it do: that is no network change.
    it('starts no probe on a change of navigator.connection with the same type and onLine', () => {
        setNet({ type: 'wifi', onLine: true })
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        const sentBefore = socket(0).sent.length

        connection.dispatchEvent(new Event('change'))
        expect(socket(0).sent.length).toBe(sentBefore)
        jest.advanceTimersByTime(9_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(changed).not.toHaveBeenCalled()
    })

    it('probes on a change of navigator.connection when onLine changed', () => {
        setNet({ type: 'wifi', onLine: true })
        open()
        socket(0).open()

        setNet({ onLine: false })
        connection.dispatchEvent(new Event('change'))
        expect(socket(0).sent.at(-1)?.type).toBe('ping')
    })

    // Desktop Chromium exposes no `type`: a Wi-Fi-to-Ethernet switch fires
    // `change` with the reported key unmoved, as a moved estimate does. The
    // socket decides which it was — its drop redials, its answer keeps it;
    // the estimate itself never marks a change.
    it('judges the socket on a change with the same reported state when the platform hides connection.type', () => {
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()

        connection.dispatchEvent(new Event('change'))
        expect(socket(0).sent.at(-1)?.type).toBe('ping')
        expect(changed).not.toHaveBeenCalled()
        // The socket stays silent on the path that went: the probe drops
        // it and redials — socket evidence, so no onNetworkChange.
        jest.advanceTimersByTime(9_000)
        expect(TestSocket.instances).toHaveLength(2)
        expect(changed).not.toHaveBeenCalled()
    })

    it('keeps a socket that answers the probe a type-less change ran, and marks nothing', () => {
        TestSocket.answersPings = true
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()

        connection.dispatchEvent(new Event('change'))
        expect(socket(0).sent.at(-1)?.type).toBe('ping')
        socket(0).reply({ type: 'pong' })
        jest.advanceTimersByTime(9_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(changed).not.toHaveBeenCalled()
    })

    it('redials at once on "online": a sent write fails, a sent read is resent, and onNetworkChange fires once the new socket opens', async () => {
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        const write = outcomeOf(call('perspective.addLink', { uuid: 'u' }, { timeoutMs: 120_000 }))
        const read = call<string[]>('perspective.all', {}, { timeoutMs: 120_000 })

        online()
        // No ping deadline and no backoff: the next socket is dialled now.
        expect(socket(0).readyState).toBe(2)
        expect(TestSocket.instances).toHaveLength(2)
        await jest.advanceTimersByTimeAsync(0)
        expect(write()).toMatchObject({ name: 'RpcError', status: 503 })
        expect(changed).not.toHaveBeenCalled()

        socket(1).open()
        expect(changed).toHaveBeenCalledTimes(1)
        const sent = socket(1).sent.map(m => m.type)
        expect(sent[0]).toBe('events.watch')
        expect(sent).toContain('perspective.all')
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })

    it.each([false, true])('does not redial on "online" while a refused socket drains, so its in-flight reply still arrives (asyncClose %s)', async (asyncClose) => {
        TestSocket.asyncClose = asyncClose
        const authFailed = jest.fn()
        client.onAuthFailed(authFailed)
        open()
        socket(0).open()
        const info = call('agent.get', {}, { timeoutMs: 120_000 })
        const leave = call('host.leave', {}, { timeoutMs: 120_000 })
        const sentId = (type: string) => socket(0).sent.find((m) => m.type === type)!.id
        socket(0).reply({ id: sentId('agent.get'), error: { code: 401, message: 'token revoked' } })
        await expect(info).rejects.toMatchObject({ status: 401 })

        expect(() => online()).not.toThrow()
        expect(socket(0).readyState).toBe(1)
        expect(TestSocket.instances).toHaveLength(1)

        socket(0).reply({ id: sentId('host.leave'), result: 'left' })
        await expect(leave).resolves.toBe('left')
        socket(0).drop(1008, 'token revoked')
        expect(authFailed).toHaveBeenCalledTimes(1)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('checks the socket when navigator.connection changes type: one that answers stays, and the change is told once on it', () => {
        setNet({ type: 'wifi' })
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()

        setNet({ type: 'cellular' })
        connection.dispatchEvent(new Event('change'))
        expect(socket(0).sent.at(-1)?.type).toBe('ping')
        // The path changed whatever the socket says, so the callback is
        // coming; it waits for the socket to prove itself first.
        expect(changed).not.toHaveBeenCalled()
        socket(0).reply({ type: 'pong' })
        expect(changed).toHaveBeenCalledTimes(1)
        jest.advanceTimersByTime(5_000)
        expect(socket(0).readyState).toBe(1)
        expect(TestSocket.instances).toHaveLength(1)
        expect(changed).toHaveBeenCalledTimes(1)
    })

    it('tells a connection change at once on a socket just heard from', () => {
        setNet({ type: 'wifi', onLine: true })
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        socket(0).reply({ type: 'pong' })

        setNet({ type: 'cellular' })
        connection.dispatchEvent(new Event('change'))
        // The socket delivered moments ago and needs no probe: it is open
        // and proven, so the callback goes out on it now.
        expect(changed).toHaveBeenCalledTimes(1)
        expect(socket(0).sent.every(m => m.type !== 'ping')).toBe(true)
        jest.advanceTimersByTime(10_000)
        expect(changed).toHaveBeenCalledTimes(1)
    })

    it('redials on a change of navigator.connection when the socket stays silent, and still tells the change once', () => {
        setNet({ type: 'wifi' })
        const changed = jest.fn()
        const reconnected = jest.fn()
        client.onNetworkChange(changed)
        client.onReconnect(reconnected)
        open()
        socket(0).open()

        setNet({ type: 'cellular' })
        connection.dispatchEvent(new Event('change'))
        connection.dispatchEvent(new Event('change')) // same path: no second mark
        expect(TestSocket.instances).toHaveLength(1)
        jest.advanceTimersByTime(16_000)
        // The probe gave up: that is socket evidence and only redials —
        // the change's own mark still waits for a socket to tell it on.
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        expect(reconnected).toHaveBeenCalledTimes(1)
        expect(changed).toHaveBeenCalledTimes(1)
        jest.advanceTimersByTime(30_000)
        expect(changed).toHaveBeenCalledTimes(1)
    })

    it('cuts the reconnect backoff short on a connection change and tells the change once the socket opens', () => {
        setNet({ type: 'wifi' })
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        socket(0).drop()
        jest.advanceTimersByTime(500)
        socket(1).drop()
        // Backing off for 1 s now; the path change ends the wait.
        expect(TestSocket.instances).toHaveLength(2)
        setNet({ type: 'cellular' })
        connection.dispatchEvent(new Event('change'))
        expect(changed).not.toHaveBeenCalled()
        expect(TestSocket.instances).toHaveLength(3)
        socket(2).open()
        expect(changed).toHaveBeenCalledTimes(1)
    })

    it('dials once for a burst of change events while the new socket connects', () => {
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()

        online()
        connection.dispatchEvent(new Event('change'))
        online()
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        expect(changed).toHaveBeenCalledTimes(1)
    })

    it('skips the reconnect backoff when the change comes while waiting to redial', async () => {
        open()
        socket(0).open()
        socket(0).drop()
        jest.advanceTimersByTime(500)
        socket(1).drop()
        // Backing off for 1 s now; the network change cuts it short.
        expect(TestSocket.instances).toHaveLength(2)
        online()
        expect(TestSocket.instances).toHaveLength(3)
    })

    it('fires onNetworkChange at once when no socket is wanted', () => {
        const changed = jest.fn()
        client.onNetworkChange(changed)
        online()
        expect(TestSocket.instances).toHaveLength(0)
        expect(changed).toHaveBeenCalledTimes(1)
    })

    it('stops listening once unsubscribed, and after closeAll', () => {
        const changed = jest.fn()
        const unsubscribe = client.onNetworkChange(changed)
        open()
        socket(0).open()
        unsubscribe()
        online()
        socket(1).open()
        expect(changed).not.toHaveBeenCalled()

        client.closeAll()
        online()
        connection.dispatchEvent(new Event('change'))
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(2)
    })

    it('works without a global event target or navigator.connection, as in Node', () => {
        delete g.addEventListener
        delete g.removeEventListener
        Object.defineProperty(globalThis, 'navigator', { value: {}, configurable: true })
        open()
        socket(0).open()
        expect(socket(0).sent.map(m => m.type)).toEqual(['events.watch'])
        client.closeAll()
    })

    it('lets go a socket setToken replaced: the call it carried fails now, not when its close comes', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()
        const write = outcomeOf(call('perspective.addLink', { uuid: 'u' }, { timeoutMs: 120_000 }))
        await jest.advanceTimersByTimeAsync(0)
        client.setToken('new')
        // The write stays in flight on the replaced socket; the new one is dialled.
        expect(TestSocket.instances).toHaveLength(2)
        socket(1).open()
        expect(socket(0).readyState).toBe(1)
        expect(write()).toBe('pending')

        online()
        // The replaced socket ran over the gone path too: its close never comes,
        // so the client lets it go and fails its call with the dropped socket's 503.
        expect(socket(0).readyState).toBe(2)
        await jest.advanceTimersByTimeAsync(0)
        expect(write()).toMatchObject({ name: 'RpcError', status: 503 })
        expect(TestSocket.instances).toHaveLength(3)
        socket(2).open()
        expect(changed).toHaveBeenCalledTimes(1)
        expect(new URL(socket(2).url).searchParams.get('token')).toBe('new')
    })

    it('treats the socket setToken dials in place of a network change\'s socket as on the new network', () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const changed = jest.fn()
        client.onNetworkChange(changed)
        open()
        socket(0).open()

        online()
        expect(TestSocket.instances).toHaveLength(2)
        client.setToken('new')
        // The network change's socket, still connecting, is replaced by one on the new token.
        expect(TestSocket.instances).toHaveLength(3)
        online()
        // A repeat of the change does not drop the replacement while it connects.
        expect(TestSocket.instances).toHaveLength(3)
        socket(1).open()
        expect(changed).not.toHaveBeenCalled()
        socket(2).open()
        expect(changed).toHaveBeenCalledTimes(1)
        expect(socket(2).sent[0].type).toBe('events.watch')
    })
})

describe('ApiClient.onReconnect', () => {
    beforeEach(() => { TestSocket.autoOpen = false })

    /** Drop the open socket, if any, and open socket `i`. */
    function connect(i: number) {
        if (socket(i - 1)?.readyState === 1) socket(i - 1).drop()
        open()
        socket(i).open()
    }

    it('fires on a reconnect but not on the first connect', () => {
        const reconnected = jest.fn()
        client.onReconnect(reconnected)
        connect(0)
        expect(reconnected).not.toHaveBeenCalled()
        connect(1)
        expect(reconnected).toHaveBeenCalledTimes(1)
    })

    it('does not fire once unsubscribed', () => {
        const reconnected = jest.fn()
        const unsubscribe = client.onReconnect(reconnected)
        connect(0)
        unsubscribe()
        connect(1)
        expect(reconnected).not.toHaveBeenCalled()
    })

    it('does not fire on the first connect of a client reused after closeAll', () => {
        const reconnected = jest.fn()
        connect(0)
        client.closeAll()
        client.onReconnect(reconnected)
        connect(1)
        expect(reconnected).not.toHaveBeenCalled()
    })
})

/** An event target that counts the listeners on it, as `window` or `document`. */
class CountingTarget extends EventTarget {
    listeners = new Map<string, number>()
    visibilityState = 'hidden'
    addEventListener(type: string, listener: EventListenerOrEventListenerObject | null, options?: AddEventListenerOptions | boolean) {
        this.listeners.set(type, (this.listeners.get(type) ?? 0) + 1)
        super.addEventListener(type, listener, options)
    }
    removeEventListener(type: string, listener: EventListenerOrEventListenerObject | null, options?: EventListenerOptions | boolean) {
        this.listeners.set(type, (this.listeners.get(type) ?? 0) - 1)
        super.removeEventListener(type, listener, options)
    }
    /** Listeners added and not removed, of every type. */
    get live() { return [...this.listeners.values()].reduce((a, b) => a + b, 0) }
}

describe('ApiClient.reconnectNow', () => {
    beforeEach(() => {
        TestSocket.autoOpen = false
        jest.useFakeTimers()
    })
    afterEach(() => jest.useRealTimers())

    /** Open socket 0, then drop `drops` sockets in a row, so the client waits out a grown backoff. */
    function backOff(drops: number) {
        open()
        socket(0).open()
        socket(0).drop()
        for (let i = 1; i < drops; i++) {
            jest.advanceTimersByTime(30_000)
            socket(i).drop()
        }
    }

    it('dials at once instead of waiting out the backoff, and fires onReconnect', () => {
        const reconnected = jest.fn()
        client.onReconnect(reconnected)
        backOff(5) // now waiting 8 s
        const before = TestSocket.instances.length
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(before + 1)
        socket(before).open()
        expect(reconnected).toHaveBeenCalledTimes(1)
        // The wait it cut short does not dial again later: one loop, no second timer.
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(before + 1)
        // The backoff starts over: the next drop is retried after 500 ms.
        socket(before).drop()
        jest.advanceTimersByTime(499)
        expect(TestSocket.instances).toHaveLength(before + 1)
        jest.advanceTimersByTime(1)
        expect(TestSocket.instances).toHaveLength(before + 2)
    })

    it('keeps backing off from the start when the dial it made fails too', () => {
        backOff(5)
        const before = TestSocket.instances.length
        client.reconnectNow()
        socket(before).drop()
        jest.advanceTimersByTime(500)
        expect(TestSocket.instances).toHaveLength(before + 2)
    })

    it('cuts short the wait after a socket dropped for going silent', async () => {
        TestSocket.closeHangs = true
        TestSocket.answersPings = false
        open()
        socket(0).open()
        socket(0).reply({ id: socket(0).sent[0].id, result: {} }) // the events.watch reply
        await jest.advanceTimersByTimeAsync(20_000)
        expect(socket(0).readyState).toBe(2) // dropped as silent, waiting 500 ms
        expect(TestSocket.instances).toHaveLength(1)
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(2)
        await jest.advanceTimersByTimeAsync(1_000)
        expect(TestSocket.instances).toHaveLength(2)
    })

    it('does nothing while a socket is open', () => {
        open()
        socket(0).open()
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(1)
        expect(socket(0).readyState).toBe(1)
    })

    it('does nothing while a dial is in flight', () => {
        open()
        expect(socket(0).readyState).toBe(0)
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(1)

        // Nor once the backoff timer has fired and its dial is still connecting.
        socket(0).open()
        socket(0).drop()
        jest.advanceTimersByTime(500)
        expect(TestSocket.instances).toHaveLength(2)
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(2)
    })

    it('does nothing while a call dials during the backoff', () => {
        backOff(3) // waiting 2 s
        call('agent.status').catch(() => {})
        const dialling = TestSocket.instances.length
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(dialling)
    })

    it('ends the wait when a call dials during the backoff, so that socket retries from 500 ms', () => {
        backOff(5) // waiting 8 s
        call('agent.status').catch(() => {})
        const dialled = TestSocket.instances.length - 1
        socket(dialled).open()
        socket(dialled).drop()
        jest.advanceTimersByTime(500)
        expect(TestSocket.instances).toHaveLength(dialled + 2)
    })

    it('does nothing once the executor refused the token', () => {
        open()
        socket(0).open()
        socket(0).drop(1008, 'token expired')
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('does nothing after closeAll', () => {
        backOff(3)
        const before = TestSocket.instances.length
        client.closeAll()
        client.reconnectNow()
        expect(TestSocket.instances).toHaveLength(before)
    })

    it('dials through Ad4mClient.reconnectNow', () => {
        const { Ad4mClient } = require('./Ad4mClient')
        const facade = new Ad4mClient(url, undefined, {
            webSocketImpl: TestSocket as unknown as new (url: string) => WebSocket,
        })
        try {
            facade.on('agent-updated', () => {})
            const first = TestSocket.instances.length - 1
            socket(first).open()
            socket(first).drop()
            facade.reconnectNow()
            expect(TestSocket.instances).toHaveLength(first + 2)
        } finally {
            facade.close()
        }
    })

    describe('in a browser', () => {
        const g = globalThis as Record<string, unknown>
        let win: CountingTarget
        let doc: CountingTarget
        beforeEach(() => {
            win = new CountingTarget()
            doc = new CountingTarget()
            g.window = win
            g.document = doc
        })
        afterEach(() => {
            client.closeAll()
            delete g.window
            delete g.document
        })

        it('reconnects on `online` and on the page becoming visible, only while waiting to reconnect', () => {
            open()
            win.dispatchEvent(new Event('online')) // dialling
            doc.visibilityState = 'visible'
            doc.dispatchEvent(new Event('visibilitychange'))
            expect(TestSocket.instances).toHaveLength(1)
            socket(0).open()
            win.dispatchEvent(new Event('online')) // connected
            doc.dispatchEvent(new Event('visibilitychange'))
            expect(TestSocket.instances).toHaveLength(1)

            socket(0).drop()
            jest.advanceTimersByTime(500)
            socket(1).drop() // waiting 1 s now
            win.dispatchEvent(new Event('online'))
            expect(TestSocket.instances).toHaveLength(3)

            socket(2).drop()
            doc.visibilityState = 'hidden'
            doc.dispatchEvent(new Event('visibilitychange'))
            expect(TestSocket.instances).toHaveLength(3)
            doc.visibilityState = 'visible'
            doc.dispatchEvent(new Event('visibilitychange'))
            expect(TestSocket.instances).toHaveLength(4)
        })

        it('listens only while waiting to reconnect', () => {
            open()
            socket(0).open()
            expect(win.live + doc.live).toBe(0)
            socket(0).drop()
            expect(win.listeners.get('online')).toBe(1)
            expect(doc.listeners.get('visibilitychange')).toBe(1)
            jest.advanceTimersByTime(500) // the wait is over: dialling
            expect(win.live + doc.live).toBe(0)
            socket(1).drop()
            expect(win.live + doc.live).toBe(2)
            client.reconnectNow()
            expect(win.live + doc.live).toBe(0)
            // Many waits leave one listener each, never more.
            for (let i = 2; i < 8; i++) {
                socket(i).drop()
                expect(win.live + doc.live).toBe(2)
                jest.advanceTimersByTime(30_000)
            }
        })

        it('removes its listeners on closeAll', () => {
            backOff(3)
            expect(win.live + doc.live).toBe(2)
            client.closeAll()
            expect(win.live + doc.live).toBe(0)
            expect(jest.getTimerCount()).toBe(0)
        })

        it('removes its listeners when the executor refuses the token', () => {
            backOff(2)
            expect(win.live + doc.live).toBe(2)
            jest.advanceTimersByTime(30_000)
            socket(2).drop(1008, 'token expired')
            expect(win.live + doc.live).toBe(0)
        })

        it('dials once on `online` during the wait, though the network-change listener hears it too', () => {
            // In a browser `window` is the global object, so both listeners get the event.
            g.addEventListener = win.addEventListener.bind(win)
            g.removeEventListener = win.removeEventListener.bind(win)
            try {
                open()
                socket(0).open()
                socket(0).drop() // waiting to reconnect
                win.dispatchEvent(new Event('online'))
                expect(TestSocket.instances).toHaveLength(2)
                expect(socket(1).readyState).toBe(0)
            } finally {
                client.closeAll()
                delete g.addEventListener
                delete g.removeEventListener
            }
        })

        it('stops listening when the last subscriber leaves during the wait', () => {
            const unsubscribe = client.on('perspective-added', () => {})
            socket(0).open()
            socket(0).drop()
            expect(win.live + doc.live).toBe(2)
            unsubscribe()
            expect(win.live + doc.live).toBe(0)
            win.dispatchEvent(new Event('online'))
            jest.advanceTimersByTime(30_000)
            expect(TestSocket.instances).toHaveLength(1)
        })
    })

    it('registers nothing without window, and still reconnects on its backoff', () => {
        const g = globalThis as Record<string, unknown>
        expect(typeof g.window).toBe('undefined')
        // A document without a window (a non-browser host with a DOM shim) is left alone too.
        const doc = new CountingTarget()
        g.document = doc
        try {
            backOff(2) // waiting 1 s
            expect(doc.live).toBe(0)
            const before = TestSocket.instances.length
            jest.advanceTimersByTime(1_000)
            expect(TestSocket.instances).toHaveLength(before + 1)
            client.reconnectNow() // dialling: nothing to do
            expect(TestSocket.instances).toHaveLength(before + 1)
        } finally {
            delete g.document
        }
    })
})

describe('ApiClient.setToken', () => {
    const tokenOf = (ws: TestSocket) => new URL(ws.url).searchParams.get('token')

    it('replaces a socket opened with a different token: the open socket\'s session is the old principal\'s', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        open()
        await flush()
        expect(tokenOf(socket(0))).toBe('old')
        client.setToken('new')
        await flush()
        // Nothing went out on the old socket, so it is let go; the new one carries the token.
        expect(socket(0).readyState).toBe(3)
        expect(tokenOf(socket(1))).toBe('new')
        expect(client.getToken()).toBe('new')
    })

    it('lets a call in flight on the replaced socket finish there, then lets it go', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const promise = call('agent.get')
        await flush()
        expect(socket(0).sent[0].type).toBe('agent.get')
        client.setToken('new')
        // The call stays in flight on the socket it went out on; the new socket still dials.
        expect(TestSocket.instances).toHaveLength(2)
        expect(socket(0).readyState).toBe(1)
        socket(0).reply({ id: socket(0).sent[0].id, result: 'ok' })
        await expect(promise).resolves.toBe('ok')
        await flush()
        expect(socket(0).readyState).toBe(3) // drained: let go
    })

    it('sends request.cancel on the replaced socket a call went out on when its signal fires', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const controller = new AbortController()
        const promise = call('agent.get', {}, { signal: controller.signal })
        await flush()
        const req = socket(0).sent[0]
        client.setToken('new')
        await flush()
        expect(socket(1).readyState).toBe(1)
        controller.abort()
        await expect(promise).rejects.toMatchObject({ name: 'AbortError' })
        // The executor knows the call only on the socket it went out on.
        expect(socket(0).sent[1]).toMatchObject({ type: 'request.cancel', params: { targetId: req.id } })
        expect(socket(1).sent.some(m => m.type === 'request.cancel')).toBe(false)
        await flush()
        expect(socket(0).readyState).toBe(3) // its last call settled: let go
    })

    it('sends request.cancel on the replaced socket a call that opens something went out on when it times out', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const promise = call('perspective.subscribe', { uuid: 'u' }, { timeoutMs: 50 })
        await flush()
        const req = socket(0).sent[0]
        client.setToken('new')
        await expect(promise).rejects.toMatchObject({ name: 'RpcError', status: 408 })
        expect(socket(0).sent[1]).toMatchObject({ type: 'request.cancel', params: { targetId: req.id } })
        expect(socket(1).sent.some(m => m.type === 'request.cancel')).toBe(false)
    })

    it('does not count a replaced socket\'s 1008 against the token it is now on', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const failed = jest.fn()
        client.onAuthFailed(failed)
        open()
        await flush()
        client.setToken('new')
        // The socket dialed with the old token is refused: a verdict on 'old', not on 'new'.
        socket(0).drop(1008, 'token expired')
        await flush()
        expect(failed).not.toHaveBeenCalled()
        const promise = call('agent.status')
        await flush()
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'agent.status')!.id, result: 'ok' })
        await expect(promise).resolves.toBe('ok')
    })

    it('does not count a 401 reply on the replaced socket against the new token', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const failed = jest.fn()
        client.onAuthFailed(failed)
        const stale = call('agent.get')
        await flush()
        client.setToken('new')
        await flush()
        // The call went out on the old token's socket: its 401 is that token's verdict.
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: 401, message: 'token expired' } })
        await expect(stale).rejects.toMatchObject({ status: 401 })
        expect(failed).not.toHaveBeenCalled()
        // Calls made now go out on the new token's socket.
        const promise = call<string>('agent.status')
        await flush()
        expect(tokenOf(socket(1))).toBe('new')
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'agent.status')!.id, result: 'ok' })
        await expect(promise).resolves.toBe('ok')
    })

    it('rejects a read the replaced socket carried rather than serving it under the new token', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const read = call<string[]>('perspective.all')
        await flush()
        client.setToken('new')
        await flush()
        expect(socket(1).readyState).toBe(1)
        // The old socket closes before answering: the read ran as the old principal, so it
        // is not sent again under the new token — its answer would be the new principal's.
        socket(0).drop()
        await expect(read).rejects.toMatchObject({ name: 'RpcError', status: 503 })
        expect(socket(1).sent.map(m => m.type)).not.toContain('perspective.all')
    })

    it('rejects a read released on a socket dropped before setToken, not sent under the new token', async () => {
        jest.useFakeTimers()
        try {
            client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
            const read = call('perspective.all')
            await jest.advanceTimersByTimeAsync(0) // socket 0 opens, the read goes out under 'old'
            socket(0).drop() // armed for a retry under 'old'
            client.setToken('new')
            await jest.advanceTimersByTimeAsync(500) // the reconnect dials 'new'
            expect(socket(1).readyState).toBe(1)
            await expect(read).rejects.toMatchObject({ name: 'RpcError', status: 503 })
            expect(socket(1).sent.map(m => m.type)).not.toContain('perspective.all')
        } finally {
            jest.useRealTimers()
        }
    })

    it('rejects a read sent tokenless and dropped before setToken, not sent under the new token', async () => {
        jest.useFakeTimers()
        try {
            const read = call('perspective.all')
            await jest.advanceTimersByTimeAsync(0) // socket 0 opens, the read goes out tokenless
            socket(0).drop() // armed for a retry under the anonymous principal
            client.setToken('new')
            await jest.advanceTimersByTimeAsync(500) // the reconnect dials 'new'
            expect(socket(1).readyState).toBe(1)
            // The read went out once, tokenless: answered under 'new' it would serve
            // the new principal's data.
            expect(socket(1).sent.map(m => m.type)).not.toContain('perspective.all')
            await expect(read).rejects.toMatchObject({ name: 'RpcError', status: 503 })
        } finally {
            jest.useRealTimers()
        }
    })

    it('still retries a tokenless read once on the next socket while no token is set', async () => {
        jest.useFakeTimers()
        try {
            const read = call('perspective.all')
            await jest.advanceTimersByTimeAsync(0)
            socket(0).drop()
            await jest.advanceTimersByTimeAsync(500)
            expect(socket(1).readyState).toBe(1)
            const resent = socket(1).sent.find(m => m.type === 'perspective.all')
            expect(resent).toBeTruthy()
            socket(1).reply({ id: resent!.id, result: ['p'] })
            await expect(read).resolves.toEqual(['p'])
        } finally {
            jest.useRealTimers()
        }
    })

    it('retries a read on the successor when the socket swap keeps the principal', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const read = call<string[]>('perspective.all')
        await flush()
        client.setToken('new')
        await flush()
        client.setToken('old') // socket 1 superseded too; socket 2 dials 'old' again
        await flush()
        expect(socket(2).readyState).toBe(1)
        socket(0).drop()
        expect(socket(2).sent.map(m => m.type)).toContain('perspective.all')
        socket(2).reply({ id: socket(2).sent.find(m => m.type === 'perspective.all')!.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })

    it('rejects a subscribe reply that lands on the replaced socket', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const sub = call('perspective.subscribe', { uuid: 'u', query: 'q' })
        await flush()
        client.setToken('new')
        await flush()
        // The subscription the reply opens lives on the socket it went out on: answering
        // with it would hand the caller a subscription that dies when that socket does.
        socket(0).reply({ id: socket(0).sent[0].id, result: { subscriptionId: 's1', result: [], revision: 0 } })
        await expect(sub).rejects.toMatchObject({ name: 'RpcError', status: 503 })
    })

    it('delivers an event once when both sockets carry it after the successor\'s watch', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const seen = jest.fn()
        client.on('agent-updated', seen)
        await flush()
        client.setToken('new')
        await flush()
        // An event emitted after the successor's watch landed reaches both sockets.
        socket(0).reply(agentUpdated)
        socket(1).reply(agentUpdated)
        expect(seen).toHaveBeenCalledTimes(1)
    })

    it('connects again with a new token after the executor refused the old one', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const failed = jest.fn()
        client.onAuthFailed(failed)
        open()
        await flush()
        socket(0).drop(1008, 'token expired')
        expect(failed).toHaveBeenCalledTimes(1)
        await expect(call('agent.status')).rejects.toMatchObject({ status: 401 })
        client.setToken('renewed')
        await flush()
        const next = socket(TestSocket.instances.length - 1)
        expect(TestSocket.instances.length).toBeGreaterThan(1)
        expect(tokenOf(next)).toBe('renewed')
    })

    it('reaches the transport through Ad4mClient.setToken', async () => {
        const { Ad4mClient } = require('./Ad4mClient')
        const facade = new Ad4mClient(url, 'old', {
            webSocketImpl: TestSocket as unknown as new (url: string) => WebSocket,
        })
        try {
            facade.setToken('new')
            facade.on('agent-updated', () => {})
            await flush()
            expect(tokenOf(socket(TestSocket.instances.length - 1))).toBe('new')
        } finally {
            facade.close()
        }
    })

    it('lets a call in flight on the superseded socket settle there when the new token is refused', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        const failed = jest.fn()
        client.onAuthFailed(failed)
        const stale = call<string>('agent.get')
        const staleOutcome = outcomeOf(stale)
        await flush()
        client.setToken('new')
        const refused = call('agent.status')
        await flush()
        // The new token's 401 is its own verdict: the call still in flight on the
        // superseded socket keeps its own — it settles there, and that socket drains.
        socket(1).reply({ id: socket(1).sent.find(m => m.type === 'agent.status')!.id, error: { code: 401, message: 'token expired' } })
        await expect(refused).rejects.toMatchObject({ name: 'RpcError', status: 401 })
        // The executor then closes the refused socket: that fails auth.
        socket(1).drop(1008, 'token expired')
        await flush()
        expect(staleOutcome()).toBe('pending')
        expect(socket(0).readyState).toBe(1) // still open: it drains, it is not closed
        socket(0).reply({ id: socket(0).sent[0].id, result: 'ok' })
        await expect(stale).resolves.toBe('ok')
        await flush()
        expect(socket(0).readyState).toBe(3) // drained: let go
        expect(failed).toHaveBeenCalledTimes(1)
    })

    it('dials again for a read on a superseded socket when setToken lifts the refusal and that socket closes', async () => {
        client = new ApiClient(url, 'old', TestSocket as unknown as new (url: string) => WebSocket)
        client.onAuthFailed(jest.fn())
        const read = call<string[]>('perspective.all')
        await flush()
        client.setToken('new')
        await flush()
        // The new token is refused: no event handlers, so the refusal stops every dial.
        socket(1).drop(1008, 'token expired')
        // The app goes back to the token the read went out on: no handler, a read pending.
        const before = TestSocket.instances.length
        client.setToken('old')
        await flush()
        expect(TestSocket.instances.length).toBeGreaterThan(before)
        const next = socket(TestSocket.instances.length - 1)
        socket(0).drop()
        expect(tokenOf(next)).toBe('old')
        const resent = next.sent.find(m => m.type === 'perspective.all')!
        next.reply({ id: resent.id, result: ['p'] })
        await expect(read).resolves.toEqual(['p'])
    })
})

describe('ApiClient when the executor refuses the token', () => {
    const REASON = 'Unauthorized access: the token expired or was revoked'
    let authFailed: jest.Mock
    beforeEach(() => {
        TestSocket.autoOpen = false
        jest.useFakeTimers()
        authFailed = jest.fn()
        client.onAuthFailed(authFailed)
    })
    afterEach(() => jest.useRealTimers())

    it('rejects sent calls with 401 on close code 1008, and does not reconnect', async () => {
        open()
        socket(0).open()
        const write = call('perspective.addLink', { uuid: 'u' })
        const read = call('perspective.all')
        socket(0).drop(1008, REASON)
        await expect(write).rejects.toMatchObject({ name: 'RpcError', status: 401, body: REASON })
        // A read is retried after an ordinary close; a refused token gets no retry.
        await expect(read).rejects.toMatchObject({ name: 'RpcError', status: 401, body: REASON })
        expect(authFailed).toHaveBeenCalledTimes(1)
        expect(authFailed).toHaveBeenCalledWith(REASON)
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('rejects a call still waiting to go out with 401 when the socket closes 1008 before it opens', async () => {
        const queued = call('agent.get')
        socket(0).drop(1008, REASON)
        await expect(queued).rejects.toMatchObject({ name: 'RpcError', status: 401, body: REASON })
        expect(authFailed).toHaveBeenCalledTimes(1)
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('makes every mirror value stale: a later read fails with 401, not the stored value', async () => {
        open()
        socket(0).open()
        const status = client.mirror.entry({ method: 'agent.status', load: () => call('agent.status') })
        const first = status.then()
        await Promise.resolve()
        const req = socket(0).sent.find((m) => m.type === 'agent.status')!
        socket(0).reply({ id: req.id, result: { isUnlocked: true } })
        await first
        expect(status.getSnapshot().state).toBe('fresh')
        socket(0).drop(1008, REASON)
        await expect(status).rejects.toMatchObject({ status: 401, body: REASON })
    })

    it('does not serve a warm expression after the refusal: the read fails with 401', async () => {
        open()
        socket(0).open()
        const expressions = new ExpressionClient(url, undefined, client)
        const first = expressions.get('lang://e1')
        for (let i = 0; i < 10; i++) await Promise.resolve()
        const req = socket(0).sent.find((m) => m.type === 'expression.get')!
        socket(0).reply({ id: req.id, result: { author: 'did:test:a', timestamp: 't', data: 'x', proof: {} } })
        await first
        await expect(expressions.get('lang://e1')).resolves.toMatchObject({ author: 'did:test:a' })
        socket(0).drop(1008, REASON)
        await expect(expressions.get('lang://e1')).rejects.toMatchObject({ status: 401, body: REASON })
    })

    it('fails every later call with 401 without opening a socket', async () => {
        open()
        socket(0).drop(1008, REASON)
        open()
        await expect(call('agent.get')).rejects.toMatchObject({ status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('fails auth when the executor refuses events.watch with 401', async () => {
        open()
        jest.runAllTicks() // fake timers hold the queued watch flush
        socket(0).open()
        const watch = socket(0).sent.find((m) => m.type === 'events.watch')!
        socket(0).reply({ id: watch.id, error: { code: 401, message: REASON } })
        await Promise.resolve()
        expect(authFailed).not.toHaveBeenCalled() // the refused socket closes first
        socket(0).drop(1008, REASON)
        expect(authFailed).toHaveBeenCalledTimes(1)
    })

    it('sends the watch again when events.watch fails otherwise', async () => {
        open()
        jest.runAllTicks() // fake timers hold the queued watch flush
        socket(0).open()
        const watches = () => socket(0).sent.filter((m) => m.type === 'events.watch')
        const errors = jest.spyOn(console, 'error').mockImplementation(() => {})
        socket(0).reply({ id: watches()[0].id, error: { code: 500, message: 'store busy' } })
        await Promise.resolve()
        jest.advanceTimersByTime(60_000)
        jest.runAllTicks()
        expect(watches()).toHaveLength(2)
        expect(authFailed).not.toHaveBeenCalled()
        errors.mockRestore()
    })

    it('rejects only the call a 401 reply answers, and fails the rest when the executor closes the socket', async () => {
        open()
        socket(0).open()
        const first = call('agent.get')
        const second = call('perspective.addLink', { uuid: 'u' })
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ name: 'RpcError', status: 401, body: REASON })
        const secondOutcome = outcomeOf(second)
        await Promise.resolve()
        expect(secondOutcome()).toBe('pending')
        expect(socket(0).readyState).toBe(1)
        expect(authFailed).not.toHaveBeenCalled()
        socket(0).drop(1008, REASON)
        await expect(second).rejects.toMatchObject({ name: 'RpcError', status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
        expect(authFailed).toHaveBeenCalledTimes(1)
    })

    it('a call made by a subscriber told of the refusal fails with 401 at once and writes no frame', async () => {
        open()
        socket(0).open()
        const status = client.mirror.entry({ method: 'agent.status', load: () => call('agent.status') })
        const first = status.then()
        await Promise.resolve()
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.status')!.id, result: { isUnlocked: true } })
        await first
        const pending = call('agent.get')
        pending.catch(() => {})
        const reads: Promise<unknown>[] = []
        status.subscribe((s) => { if (s.state === 'stale') reads.push(call('agent.me')) })
        const written = () => socket(0).sent.length
        const before = written()
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        socket(0).drop(1008, REASON)
        expect(reads).toHaveLength(1)
        let outcome: unknown = 'pending'
        reads[0].then(() => { outcome = 'resolved' }, (e) => { outcome = e })
        for (let i = 0; i < 5; i++) await Promise.resolve()
        expect(outcome).toMatchObject({ name: 'RpcError', status: 401, body: REASON })
        expect(written()).toBe(before)
    })

    it('lets a call that ends its own session resolve when another call got the 401 first', async () => {
        open()
        socket(0).open()
        const info = call('agent.get')
        const leave = call('host.leave')
        const leaveOutcome = outcomeOf(leave)
        const sentId = (type: string) => socket(0).sent.find((m) => m.type === type)!.id
        socket(0).reply({ id: sentId('agent.get'), error: { code: 401, message: REASON } })
        socket(0).reply({ id: sentId('host.leave'), result: 'left' })
        socket(0).drop(1008, REASON)
        await expect(info).rejects.toMatchObject({ status: 401, body: REASON })
        await expect(leave).resolves.toBe('left')
        expect(leaveOutcome()).toBe('resolved')
        expect(authFailed).toHaveBeenCalledTimes(1)
        await expect(call('agent.get')).rejects.toMatchObject({ status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('fails auth when the refused socket stays open past the safety timer, and rejects the calls still in flight', async () => {
        open()
        socket(0).open()
        const first = call('agent.get')
        const second = call('agent.me')
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ status: 401 })
        jest.advanceTimersByTime(1900)
        expect(authFailed).not.toHaveBeenCalled()
        jest.advanceTimersByTime(200)
        expect(authFailed).toHaveBeenCalledTimes(1)
        expect(authFailed).toHaveBeenCalledWith(REASON)
        await expect(second).rejects.toMatchObject({ status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('fails auth with the reason of the 401 reply when the refused socket closes with another code', async () => {
        open()
        socket(0).open()
        const first = call('agent.get')
        const second = call('agent.me')
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ status: 401 })
        socket(0).drop(1006)
        expect(authFailed).toHaveBeenCalledTimes(1)
        expect(authFailed).toHaveBeenCalledWith(REASON)
        await expect(second).rejects.toMatchObject({ status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('lets a subscriber register while the refused socket drains: on() returns its remover and throws nothing', async () => {
        open()
        socket(0).open()
        const first = call('agent.get')
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ status: 401 })
        let remove: (() => void) | undefined
        expect(() => { remove = client.on('agent-updated', () => {}) }).not.toThrow()
        expect(typeof remove).toBe('function')
        expect(TestSocket.instances).toHaveLength(1)
        socket(0).drop(1008, REASON)
        expect(authFailed).toHaveBeenCalledTimes(1)
    })

    it('fails auth when the last subscriber leaves while the refused socket drains', async () => {
        const remove = client.on('agent-updated', () => {})
        socket(0).open()
        const first = call('agent.get')
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ status: 401 })
        remove()
        expect(authFailed).toHaveBeenCalledTimes(1)
        expect(authFailed).toHaveBeenCalledWith(REASON)
        await expect(call('agent.me')).rejects.toMatchObject({ status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('keeps the refusal through closeAll() during a drain: a later call fails with 401 and dials nothing', async () => {
        open()
        socket(0).open()
        const first = call('agent.get')
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ status: 401 })
        client.closeAll()
        await expect(call('agent.me')).rejects.toMatchObject({ status: 401, body: REASON })
        jest.advanceTimersByTime(60_000)
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('fails a call made while the refused socket drains with 401 and dials no socket', async () => {
        open()
        socket(0).open()
        const first = call('agent.get')
        socket(0).reply({ id: socket(0).sent.find((m) => m.type === 'agent.get')!.id, error: { code: 401, message: REASON } })
        await expect(first).rejects.toMatchObject({ status: 401 })
        await expect(call('agent.me')).rejects.toMatchObject({ status: 401, body: REASON })
        expect(TestSocket.instances).toHaveLength(1)
    })

    it('still reconnects after an ordinary close, with 503 for an unsent write', async () => {
        open()
        socket(0).open()
        const write = call('perspective.addLink', { uuid: 'u' })
        socket(0).drop()
        await expect(write).rejects.toMatchObject({ status: 503 })
        jest.advanceTimersByTime(500)
        expect(TestSocket.instances).toHaveLength(2)
        expect(authFailed).not.toHaveBeenCalled()
    })

    // A locked wallet is a state of the executor: the token may be good. 1013 is not an auth failure.
    it('treats close code 1013 (executor locked) as an ordinary close that carries its reason', async () => {
        const LOCKED = 'Executor is locked: ask the operator to unlock it, then reconnect'
        open()
        socket(0).open()
        const write = call('perspective.addLink', { uuid: 'u' })
        socket(0).drop(1013, LOCKED)
        await expect(write).rejects.toMatchObject({ name: 'RpcError', status: 503, body: LOCKED })
        expect(authFailed).not.toHaveBeenCalled()
        jest.advanceTimersByTime(500)
        expect(TestSocket.instances).toHaveLength(2)
        expect(socket(1).url).toBe(socket(0).url)
    })

    it('leaves a new client, with a new token, free to connect', async () => {
        open()
        socket(0).drop(1008, REASON)
        const fresh = new ApiClient(url, 'new-token', TestSocket as unknown as new (url: string) => WebSocket)
        const reply = (fresh.call as UntypedCall)('agent.get', {})
        socket(1).open()
        expect(socket(1).url).toContain('token=new-token')
        socket(1).reply({ id: socket(1).sent.find((m) => m.type === 'agent.get')!.id, result: { did: 'd' } })
        await expect(reply).resolves.toEqual({ did: 'd' })
        fresh.closeAll()
    })
})

describe('ApiClient onInsufficientCredits', () => {
    const BODY = 'Insufficient compute credits'
    let insufficient: jest.Mock
    beforeEach(() => {
        insufficient = jest.fn()
        client.onInsufficientCredits(insufficient)
    })

    it.each([400, 403])('fires with the RpcError on a %i reply carrying the text, and the call still rejects', async (status) => {
        const promise = call('perspective.addLink', { uuid: 'u' })
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: status, message: BODY } })
        const error = await promise.catch((e) => e)
        expect(error).toBeInstanceOf(RpcError)
        expect(error).toMatchObject({ status, body: BODY })
        expect(insufficient).toHaveBeenCalledTimes(1)
        expect(insufficient).toHaveBeenCalledWith(error)
    })

    it('fires at any status, including a message that wraps the text', async () => {
        const promise = call('ai.prompt', { model: 'm' })
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: 500, message: `billing failed: ${BODY}` } })
        await expect(promise).rejects.toMatchObject({ status: 500 })
        expect(insufficient).toHaveBeenCalledTimes(1)
    })

    it('does not fire for other errors', async () => {
        const promise = call('agent.get')
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: 500, message: 'boom' } })
        await expect(promise).rejects.toMatchObject({ status: 500, body: 'boom' })
        expect(insufficient).not.toHaveBeenCalled()
    })

    it('stops firing once unsubscribed', async () => {
        const off = client.onInsufficientCredits(insufficient)
        off()
        const promise = call('agent.get')
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: 403, message: BODY } })
        await expect(promise).rejects.toMatchObject({ status: 403 })
        expect(insufficient).not.toHaveBeenCalled()
    })

    it('a throwing callback does not break the reject', async () => {
        const errors = jest.spyOn(console, 'error').mockImplementation(() => {})
        client.onInsufficientCredits(() => { throw new Error('callback boom') })
        const promise = call('agent.get')
        await flush()
        socket(0).reply({ id: socket(0).sent[0].id, error: { code: 403, message: BODY } })
        await expect(promise).rejects.toMatchObject({ name: 'RpcError', status: 403, body: BODY })
        expect(insufficient).toHaveBeenCalledTimes(1)
        errors.mockRestore()
    })
})

describe('long calls', () => {
    beforeEach(() => jest.useFakeTimers())
    afterEach(() => jest.useRealTimers())

    const calls: [string, (o?: object) => Promise<unknown>][] = [
        ['ai.prompt', (o) => new AIClient(url, undefined, client).prompt('t', 'p', o)],
        ['ai.embed', (o) => new AIClient(url, undefined, client).embed('m', 'x', o)],
        ['ai.pullModel', (o) => new AIClient(url, undefined, client).pullModel('e', 'm', o)],
        ['ai.localStart', (o) => new AIClient(url, undefined, client).localStart(o)],
        ['agent.generate', (o) => new AgentClient(url, undefined, client).generate('pw', o)],
        ['agent.unlock', (o) => new AgentClient(url, undefined, client).unlock('pw', true, o)],
        ['language.publish', (o) => new LanguageClient(url, undefined, client).publish('/p', { name: 'l' } as any, o)],
        ['language.applyTemplate', (o) => new LanguageClient(url, undefined, client).applyTemplateAndPublish('h', '{}', o)],
        ['neighbourhood.publish', (o) => new NeighbourhoodClient(url, undefined, client).publishFromPerspective('u', 'l', { links: [] } as any, o)],
        ['neighbourhood.join', (o) => new NeighbourhoodClient(url, undefined, client).joinFromUrl('n://x', o)],
        ['runtime.restartHolochain', (o) => new RuntimeClient(url, undefined, client).restartHolochain(o)],
        ['perspective.runInterpretation', (o) => new PerspectiveClient(url, undefined, client).runInterpretation('u', [], 'b', undefined, undefined, undefined, undefined, o)],
        ['perspective.runInterpretationWithHarness', (o) => new PerspectiveClient(url, undefined, client).runInterpretationWithHarness('u', [], 'b', 1, undefined, undefined, undefined, undefined, undefined, o)],
    ]
    const proxy = () => new PerspectiveProxy(
        new PerspectiveHandle('u', 'p'),
        new PerspectiveClient(url, undefined, client),
    )
    const proxyCalls: typeof calls = [
        ['perspective.runInterpretation', (o) => proxy().runInterpretation([], 'b', undefined, o)],
        ['perspective.runInterpretationWithHarness', (o) => proxy().runInterpretationWithHarness([], 'b', 1, undefined, undefined, undefined, undefined, o)],
    ]
    const lastSent = () => TestSocket.instances[TestSocket.instances.length - 1].sent.at(-1)!

    describe.each([['client', calls], ['PerspectiveProxy', proxyCalls]])('%s', (_via, table) => {
        it.each(table)('%s waits LONG_TIMEOUT_MS by default', async (type, run) => {
            const outcome = outcomeOf(run())
            await jest.advanceTimersByTimeAsync(1)
            expect(lastSent().type).toBe(type)

            await jest.advanceTimersByTimeAsync(31_000)
            expect(outcome()).toBe('pending')
            await jest.advanceTimersByTimeAsync(LONG_TIMEOUT_MS)
            expect(outcome()).toMatchObject({ name: 'RpcError', status: 408 })
        })

        it.each(table)('%s takes timeoutMs', async (_type, run) => {
            const timedOut = outcomeOf(run({ timeoutMs: 100 }))
            await jest.advanceTimersByTimeAsync(100)
            expect(timedOut()).toMatchObject({ status: 408 })
        })
    })

    it('ai.localInstall waits LOCAL_INSTALL_TIMEOUT_MS, longer than a long call', async () => {
        const outcome = outcomeOf(new AIClient(url, undefined, client).localInstall())
        await jest.advanceTimersByTimeAsync(1)
        expect(lastSent().type).toBe('ai.localInstall')
        await jest.advanceTimersByTimeAsync(LONG_TIMEOUT_MS + 1000)
        expect(outcome()).toBe('pending')
        // The deadline itself: pending a millisecond before it, rejected just after.
        await jest.advanceTimersByTimeAsync(LOCAL_INSTALL_TIMEOUT_MS - LONG_TIMEOUT_MS - 1002)
        expect(outcome()).toBe('pending')
        await jest.advanceTimersByTimeAsync(2)
        expect(outcome()).toMatchObject({ name: 'RpcError', status: 408 })
    })
})

/** A `link-added` event exactly as the executor sends it. */
function linkAdded(perspectiveUuid: string, target = 'literal://x') {
    return {
        type: 'link-added',
        perspectiveUuid,
        link: {
            author: 'did:test:alice',
            timestamp: '2026-01-01T00:00:00Z',
            data: { source: 'ad4m://self', predicate: 'ad4m://has', target },
            proof: { key: 'key', signature: 'sig', valid: true, invalid: false },
            status: 'SHARED',
        },
    }
}

/** An `agent-updated` event exactly as the executor sends it. */
const agentUpdated = { type: 'agent-updated', agent: { did: 'did:test:alice', directMessageLanguage: null, perspective: null } }

describe('ApiClient socket errors', () => {
    // Node's WebSocket fires `error` (then a 1006 close) when the server ends the connection
    // without answering the client's close frame, as the executor does.
    it('says nothing of a socket it closed itself, and logs an error of the open one', async () => {
        const errorSpy = jest.spyOn(console, 'error').mockImplementation(() => {})
        try {
            const off = client.on('agent-updated', () => {})
            await flush()
            const first = socket(0)
            off() // the last handler: the client closes the socket
            first.onerror?.({ type: 'error' })
            expect(errorSpy).not.toHaveBeenCalled()

            open()
            await flush()
            socket(1).onerror?.({ type: 'error' })
            expect(errorSpy).toHaveBeenCalledWith('WebSocket error:', { type: 'error' })
        } finally {
            errorSpy.mockRestore()
        }
    })
})

describe('ApiClient.on', () => {
    it('delivers an event, as sent, to the handlers of its type only', async () => {
        const added: unknown[] = []
        const updated: unknown[] = []
        client.on('link-added', (e) => { added.push(e) })
        client.on('agent-updated', (e) => { updated.push(e) })
        await flush()

        socket(0).reply(linkAdded('p1'))

        expect(added).toEqual([linkAdded('p1')])
        expect(updated).toEqual([])
    })

    it('delivers a scoped event only to handlers of its perspective or of every perspective', async () => {
        const p1: string[] = []
        const p2: string[] = []
        const all: string[] = []
        client.on('link-added', (e) => { p1.push(e.link.data.target) }, { perspective: 'p1' })
        client.on('link-added', (e) => { p2.push(e.link.data.target) }, { perspective: 'p2' })
        client.on('link-added', (e) => { all.push(e.link.data.target) })
        await flush()

        socket(0).reply(linkAdded('p1', 'literal://a'))
        socket(0).reply(linkAdded('p2', 'literal://b'))

        expect(p1).toEqual(['literal://a'])
        expect(p2).toEqual(['literal://b'])
        expect(all).toEqual(['literal://a', 'literal://b'])
    })

    it('stops delivery once unsubscribed and keeps the other handlers', async () => {
        const first = jest.fn()
        const second = jest.fn()
        const off = client.on('link-added', first)
        client.on('link-added', second)
        await flush()

        off()
        socket(0).reply(linkAdded('p1'))

        expect(first).not.toHaveBeenCalled()
        expect(second).toHaveBeenCalledTimes(1)
    })

    it('skips a handler removed during dispatch and delivers to one added during dispatch from the next event', async () => {
        const received: string[] = []
        let offSecond = () => {}
        client.on('link-added', () => {
            received.push('first')
            offSecond()
            client.on('link-added', () => { received.push('added') })
        })
        offSecond = client.on('link-added', () => { received.push('second') })
        await flush()

        socket(0).reply(linkAdded('p1'))
        expect(received).toEqual(['first'])

        socket(0).reply(linkAdded('p1'))
        expect(received).toEqual(['first', 'first', 'added'])
    })

    it('removes a type from watchedEvents() with its last unsubscribe', () => {
        const offAll = client.on('link-added', () => {})
        const offP1 = client.on('link-added', () => {}, { perspective: 'p1' })
        const offP2 = client.on('link-added', () => {}, { perspective: 'p2' })
        client.on('agent-updated', () => {})
        expect(client.watchedEvents()).toEqual({ 'agent-updated': null, 'link-added': null })

        offAll()
        expect(client.watchedEvents()).toEqual({ 'agent-updated': null, 'link-added': ['p1', 'p2'] })
        offP1()
        expect(client.watchedEvents()).toEqual({ 'agent-updated': null, 'link-added': ['p2'] })
        offP2()
        expect(client.watchedEvents()).toEqual({ 'agent-updated': null })
    })

    it('sends the executor the watched events on open', async () => {
        TestSocket.autoOpen = false
        client.on('link-added', () => {}, { perspective: 'p1' })
        client.on('agent-updated', () => {})
        await flush()
        socket(0).open()

        expect(socket(0).sent).toEqual([
            expect.objectContaining({ type: 'events.watch', params: { 'agent-updated': null, 'link-added': ['p1'] } }),
        ])
    })

    it('clears the watch when the last handler goes while a call keeps the socket open', async () => {
        TestSocket.autoOpen = false
        const off = client.on('link-added', () => {})
        await flush()
        socket(0).open()
        const pending = call('agent.get', {})
        off()
        await flush()

        const watches = socket(0).sent.filter(m => m.type === 'events.watch').map(m => m.params)
        expect(watches).toEqual([{ 'link-added': null }, {}])
        expect(socket(0).readyState).toBe(1)
        socket(0).reply({ id: socket(0).sent.find(m => m.type === 'agent.get')!.id, result: null })
        await pending
    })

    it('ignores a second registration of the same handler for the same type and perspective', async () => {
        const handler = jest.fn()
        const off = client.on('link-added', handler, { perspective: 'p1' })
        const offAgain = client.on('link-added', handler, { perspective: 'p1' })
        await flush()

        socket(0).reply(linkAdded('p1'))
        expect(handler).toHaveBeenCalledTimes(1)

        // Both returned functions release the one registration.
        offAgain()
        expect(client.watchedEvents()).toEqual({})
        off()
        socket(0).reply(linkAdded('p1'))
        expect(handler).toHaveBeenCalledTimes(1)
    })

    it('treats one handler under two perspectives as two registrations', async () => {
        const handler = jest.fn()
        client.on('link-added', handler, { perspective: 'p1' })
        const offP2 = client.on('link-added', handler, { perspective: 'p2' })
        await flush()

        offP2()
        socket(0).reply(linkAdded('p1'))
        socket(0).reply(linkAdded('p2'))
        expect(handler).toHaveBeenCalledTimes(1)
        expect(client.watchedEvents()).toEqual({ 'link-added': ['p1'] })
    })

    it('keeps delivering an event to later handlers when one handler throws', async () => {
        const errorSpy = jest.spyOn(console, 'error').mockImplementation(() => {})
        const received: string[] = []
        client.on('agent-updated', () => { received.push('first') })
        client.on('agent-updated', () => { throw new Error('boom') })
        client.on('agent-updated', () => { received.push('third') })
        await flush()

        socket(0).reply(agentUpdated)

        expect(received).toEqual(['first', 'third'])
        expect(errorSpy).toHaveBeenCalledWith("Error in 'agent-updated' handler:", expect.objectContaining({ message: 'boom' }))
        errorSpy.mockRestore()
    })

    it('logs a rejection from an async handler instead of leaving it unhandled', async () => {
        const errorSpy = jest.spyOn(console, 'error').mockImplementation(() => {})
        const unhandled = jest.fn()
        process.on('unhandledRejection', unhandled)
        const received: string[] = []
        client.on('agent-updated', async () => { throw new Error('async boom') })
        client.on('agent-updated', () => { received.push('second') })
        await flush()

        socket(0).reply(agentUpdated)
        await flush()

        expect(received).toEqual(['second'])
        expect(errorSpy).toHaveBeenCalledWith("Error in 'agent-updated' handler:", expect.objectContaining({ message: 'async boom' }))
        expect(unhandled).not.toHaveBeenCalled()
        process.off('unhandledRejection', unhandled)
        errorSpy.mockRestore()
    })

    it('opens no socket until the first handler, and closes it after the last unsubscribe', () => {
        expect(TestSocket.instances).toHaveLength(0)
        const off = client.on('agent-updated', () => {})
        expect(TestSocket.instances).toHaveLength(1)

        off()
        expect(socket(0).readyState).toBe(3)
    })
})

describe('PerspectiveProxy.on', () => {
    const proxyFor = (uuid: string) => new PerspectiveProxy(
        new PerspectiveHandle(uuid, uuid),
        new PerspectiveClient(url, undefined, client),
    )

    it("delivers only the proxy's perspective's events", async () => {
        const received: string[] = []
        proxyFor('p1').on('link-added', ({ link }) => { received.push(link.data.target) })
        await flush()

        socket(0).reply(linkAdded('p2', 'literal://other'))
        socket(0).reply(linkAdded('p1', 'literal://mine'))

        expect(received).toEqual(['literal://mine'])
        expect(client.watchedEvents()).toEqual({ 'link-added': ['p1'] })
    })

    it('releases every handler it registered on dispose() and leaves other proxies\' handlers', async () => {
        const mine = jest.fn()
        const other = jest.fn()
        const proxy = proxyFor('p1')
        const sibling = proxyFor('p1')
        proxy.on('link-added', mine)
        proxy.on('link-removed', mine)
        proxy.on('sync-state-change', mine)
        sibling.on('link-added', other)
        await flush()

        proxy.dispose()
        expect(client.watchedEvents()).toEqual({ 'link-added': ['p1'] })

        socket(0).reply(linkAdded('p1'))
        expect(mine).not.toHaveBeenCalled()
        expect(other).toHaveBeenCalledTimes(1)
    })

    it("a proxy's dispose() leaves another proxy's registration of the same function", async () => {
        const shared = jest.fn()
        const proxy = proxyFor('p1')
        const sibling = proxyFor('p1')
        proxy.on('link-added', shared)
        sibling.on('link-added', shared)
        await flush()

        proxy.dispose()
        socket(0).reply(linkAdded('p1'))
        expect(shared).toHaveBeenCalledTimes(1)
    })

    it('does not release a handler twice when its function runs before dispose()', async () => {
        const proxy = proxyFor('p1')
        const handler = jest.fn()
        const off = proxy.on('link-added', handler)
        off()
        // The client now holds a new registration of the same handler; dispose() must not drop it.
        client.on('link-added', handler, { perspective: 'p1' })
        proxy.dispose()
        await flush()

        // off() left no handler, so the client closed its socket; the new registration opened another.
        TestSocket.instances.at(-1)!.reply(linkAdded('p1'))
        expect(handler).toHaveBeenCalledTimes(1)
    })
})
