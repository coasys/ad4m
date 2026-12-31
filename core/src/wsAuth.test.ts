import { ApiClient } from './apiClient'
import { planWsDial, tokenFitsSubprotocol, wsAuthMode, AUTH_PROTOCOL, TOKEN_PROTOCOL_PREFIX, type WsAuthMode } from './wsAuth'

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

function dial(token: string, wsAuth?: WsAuthMode): Sock {
    Sock.all = []
    const client = new ApiClient(
        'http://executor.test',
        token,
        Sock as unknown as new (url: string, protocols?: string[]) => WebSocket,
        undefined,
        wsAuth,
    )
    client.on('agent-updated', () => {})
    return Sock.all[0]
}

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

describe('ApiClient dials the form its caller chose (the default is the query form)', () => {
    it('keeps the token in the query and offers no protocol by default, whatever /health says', () => {
        for (const socket of [dial(TOKEN), dial(TOKEN, 'query'), dial(TOKEN, wsAuthMode(OLD_HEALTH))]) {
            expect(socket.url).toBe(`ws://executor.test/api/v1/ws?token=${encodeURIComponent(TOKEN)}`)
            expect(socket.protocols).toBeUndefined()
        }
    })

    it('dials the two protocols with no token in the address when the caller read subprotocol from /health', () => {
        const socket = dial(TOKEN, wsAuthMode(NEW_HEALTH))
        expect(socket.url).toBe('ws://executor.test/api/v1/ws')
        expect(socket.url.includes(TOKEN)).toBe(false)
        expect(socket.protocols).toEqual([AUTH_PROTOCOL, TOKEN_PROTOCOL_PREFIX + TOKEN])
    })

    it('keeps a token that does not fit on the query form even in subprotocol mode', () => {
        const socket = dial('not a token', 'subprotocol')
        expect(socket.url).toContain(`token=${encodeURIComponent('not a token')}`)
        expect(socket.protocols).toBeUndefined()
    })

    it('dials without a token as before, in either mode', () => {
        for (const mode of ['query', 'subprotocol'] as const) {
            const socket = dial(undefined as unknown as string, mode)
            expect(socket.url).toBe('ws://executor.test/api/v1/ws')
            expect(socket.protocols).toBeUndefined()
        }
    })
})
