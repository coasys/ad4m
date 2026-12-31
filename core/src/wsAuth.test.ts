import { ApiClient } from './apiClient'
import { planWsDial, tokenFitsSubprotocol, wsAuthMode, AUTH_PROTOCOL, TOKEN_PROTOCOL_PREFIX } from './wsAuth'

/** What `GET /health` answered before `wsAuth` existed. */
const OLD_HEALTH = { status: 'ok' }

const NEW_HEALTH = { status: 'ok', wsAuth: ['query', 'subprotocol'] }

const TOKEN = 'app-token.with_dot-and-plus+'

class Sock {
    static all: Sock[] = []
    url: string
    protocols?: string[]
    readyState = 0
    onopen: (() => void) | null = null
    onmessage: ((ev: { data: string }) => void) | null = null
    onerror: ((ev: unknown) => void) | null = null
    onclose: ((ev: { code: number; reason: string }) => void) | null = null
    constructor(url: string, protocols?: string[]) {
        this.url = url
        this.protocols = protocols
        Sock.all.push(this)
    }
    send(_data: string) {}
    close() { this.readyState = 3 }
}

function healthFetch(body: unknown | 'fail'): typeof fetch {
    return (async () => {
        if (body === 'fail') throw new Error('no health')
        return new Response(JSON.stringify(body), {
            status: 200,
            headers: { 'content-type': 'application/json' },
        })
    }) as typeof fetch
}

function dial(token: string, body: unknown | 'fail'): Sock {
    Sock.all = []
    const client = new ApiClient(
        'http://executor.test',
        token,
        Sock as unknown as new (url: string, protocols?: string[]) => WebSocket,
        healthFetch(body),
    )
    client.on('agent-updated', () => {})
    return Sock.all[0]
}

const flush = () => new Promise((r) => setTimeout(r, 0))

describe('wsAuthMode', () => {
    it('reads a recorded old /health as the query form', () => {
        expect(wsAuthMode(OLD_HEALTH)).toBe('query')
        expect(wsAuthMode({ status: 'ok', wsAuth: ['query'] })).toBe('query')
        expect(wsAuthMode(null)).toBe('query')
        expect(wsAuthMode('ok')).toBe('query')
    })

    it('reads a /health that lists subprotocol', () => {
        expect(wsAuthMode(NEW_HEALTH)).toBe('subprotocol')
    })
})

describe('planWsDial', () => {
    const url = 'ws://executor.test/api/v1/ws'

    it('keeps the query form for the old answer and for a token that does not fit', () => {
        expect(planWsDial(url, TOKEN, 'query')).toEqual({
            url: `ws://executor.test/api/v1/ws?token=${encodeURIComponent(TOKEN)}`,
        })
        for (const unfit of ['has=pad', 'a/b', 'has space', 'a,b', '']) {
            expect(tokenFitsSubprotocol(unfit)).toBe(false)
            const dial = planWsDial(url, unfit || undefined, 'subprotocol')
            expect(dial.protocols).toBeUndefined()
            if (unfit) expect(dial.url).toContain('token=')
        }
    })

    it('offers exactly the two protocols and puts no token in the address', () => {
        expect(tokenFitsSubprotocol(TOKEN)).toBe(true)
        expect(planWsDial(url, TOKEN, 'subprotocol')).toEqual({
            url,
            protocols: [AUTH_PROTOCOL, TOKEN_PROTOCOL_PREFIX + TOKEN],
        })
    })
})

describe('ApiClient dials from /health before the socket', () => {
    afterEach(() => {
        // The client opened above is left to the process; nothing keeps a timer.
    })

    it('a recorded old /health keeps the token in the query and offers no protocol', async () => {
        const socket = dial(TOKEN, OLD_HEALTH)
        expect(socket).toBeUndefined()
        await flush()
        const socketAfter = Sock.all[0]
        expect(socketAfter.url).toBe(`ws://executor.test/api/v1/ws?token=${encodeURIComponent(TOKEN)}`)
        expect(socketAfter.protocols).toBeUndefined()
        expect(socketAfter.url.includes('token=')).toBe(true)
    })

    it('a /health that lists subprotocol dials the two protocols and the address has no token', async () => {
        dial(TOKEN, NEW_HEALTH)
        await flush()
        const socket = Sock.all[0]
        expect(socket.url).toBe('ws://executor.test/api/v1/ws')
        expect(socket.url.includes(TOKEN)).toBe(false)
        expect(socket.url.includes('token=')).toBe(false)
        expect(socket.protocols).toEqual([AUTH_PROTOCOL, TOKEN_PROTOCOL_PREFIX + TOKEN])
    })

    it('a token that does not fit stays on the query form even when /health lists subprotocol', async () => {
        const token = 'not a token'
        const socket = dial(token, NEW_HEALTH)
        // No wait: the query form does not ask /health, so the socket exists at once.
        expect(socket).toBeDefined()
        expect(socket.url).toContain(`token=${encodeURIComponent(token)}`)
        expect(socket.protocols).toBeUndefined()
        await flush()
        expect(Sock.all).toHaveLength(1)
    })

    it('a /health that fails keeps the query form and does not offer a protocol', async () => {
        dial(TOKEN, 'fail')
        await flush()
        const socket = Sock.all[0]
        expect(socket.url).toContain(`token=${encodeURIComponent(TOKEN)}`)
        expect(socket.protocols).toBeUndefined()
    })
})
