import { Ad4mClient } from '../Ad4mClient'
import { Perspective } from '../perspectives/Perspective'

type Msg = Record<string, any>

/** A socket that answers each request from `Sock.handle`; a returned promise holds the reply. */
class Sock {
    static instances: Sock[] = []
    static handle: (msg: Msg, sock: Sock) => unknown = () => ({})
    readyState = 0
    sent: Msg[] = []
    onopen: (() => void) | null = null
    onmessage: ((ev: { data: string }) => void) | null = null
    onerror: ((ev: unknown) => void) | null = null
    onclose: ((ev: { code: number; reason: string }) => void) | null = null

    constructor(public url: string) {
        Sock.instances.push(this)
        Promise.resolve().then(() => this.open())
    }
    open() { this.readyState = 1; this.onopen?.() }
    close() { this.drop() }
    drop() { this.readyState = 3; this.onclose?.({ code: 1006, reason: '' }) }
    send(data: string) {
        const msg = JSON.parse(data)
        this.sent.push(msg)
        if (msg.type === 'ping') return this.reply({ type: 'pong' })
        if (msg.type === 'events.watch') return this.reply({ id: msg.id, result: {} })
        Promise.resolve()
            .then(() => Sock.handle(msg, this))
            .then(
                (result) => { if (this.readyState === 1) this.reply({ id: msg.id, result }) },
                (e: Error) => { if (this.readyState === 1) this.reply({ id: msg.id, error: { code: 500, message: e.message } }) },
            )
    }
    reply(msg: Msg) { this.onmessage?.({ data: JSON.stringify(msg) }) }
}

const asks = (method: string) => Sock.instances.flatMap((s) => s.sent).filter((m) => m.type === method).length
const settle = () => jest.advanceTimersByTimeAsync(0)
const emit = (event: Msg) => Sock.instances[0].reply(event)
const handle = (uuid: string, name = uuid) => ({ uuid, name, state: 'PRIVATE', sharedUrl: null, neighbourhood: null, owners: ['did:test:me'] })
const names = async (client: Ad4mClient) => (await client.perspective.all()).map((p) => `${p.uuid}:${p.name}`)

let ad4m: Ad4mClient
let stored: Msg[]
beforeEach(() => {
    jest.useFakeTimers()
    Sock.instances = []
    stored = [handle('a'), handle('b')]
    Sock.handle = (msg) => {
        if (msg.type === 'perspective.all') return stored
        if (msg.type === 'perspective.create') return handle('c', msg.params.name)
        if (msg.type === 'perspective.update') return handle(msg.params.uuid, msg.params.name)
        if (msg.type === 'perspective.remove') return true
        if (msg.type === 'neighbourhood.join') return { ...handle('n'), sharedUrl: 'neighbourhood://n', state: 'SYNCED' }
        if (msg.type === 'hosting.info') return { userInfo: { email: 'me@test.com', credits: 5, hotWalletAddress: null, freeAccess: false } }
        if (msg.type === 'hosting.setHotWallet') return true
        return {}
    }
    ad4m = new Ad4mClient('http://localhost:1234', 'token', { webSocketImpl: Sock as unknown as new (url: string) => WebSocket })
})
afterEach(() => { jest.useRealTimers() })

describe('perspective.all, a pushed entry', () => {
    it('reads once; later reads and live.all() are local', async () => {
        expect(await names(ad4m)).toEqual(['a:a', 'b:b'])
        expect(await names(ad4m)).toEqual(['a:a', 'b:b'])
        expect((await ad4m.perspective.live.all().read()).map((h) => h.uuid)).toEqual(['a', 'b'])
        expect(asks('perspective.all')).toBe(1)
    })

    it('perspective-added, -updated and -removed change the list with no request', async () => {
        await names(ad4m)
        const seen: string[][] = []
        ad4m.perspective.live.all().subscribe((s) => seen.push((s.value ?? []).map((h) => `${h.uuid}:${h.name}`)))

        emit({ type: 'perspective-added', perspectiveUuid: 'c', perspective: handle('c') })
        emit({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: handle('a', 'renamed') })
        emit({ type: 'perspective-removed', perspectiveUuid: 'b', uuid: 'b' })

        expect(await names(ad4m)).toEqual(['a:renamed', 'c:c'])
        expect(seen.at(-1)).toEqual(['a:renamed', 'c:c'])
        expect(asks('perspective.all')).toBe(1)
    })

    it('the handle an own write returns is in the list with no request: add, update, remove, join', async () => {
        await names(ad4m)
        await ad4m.perspective.add('mine')
        expect(await names(ad4m)).toEqual(['a:a', 'b:b', 'c:mine'])
        await ad4m.perspective.update('c', 'renamed')
        expect(await names(ad4m)).toEqual(['a:a', 'b:b', 'c:renamed'])
        await ad4m.perspective.remove('a')
        expect(await names(ad4m)).toEqual(['b:b', 'c:renamed'])
        await ad4m.neighbourhood.joinFromUrl('neighbourhood://n')
        expect(await names(ad4m)).toEqual(['b:b', 'c:renamed', 'n:n'])
        // The event that follows the write says the same: nothing changes.
        emit({ type: 'perspective-added', perspectiveUuid: 'n', perspective: { ...handle('n'), sharedUrl: 'neighbourhood://n', state: 'SYNCED' } })
        expect(await names(ad4m)).toEqual(['b:b', 'c:renamed', 'n:n'])
        expect(asks('perspective.all')).toBe(1)
    })

    it('a publish makes the list stale: its reply carries no handle, so the next read asks and sees the shared URL', async () => {
        await names(ad4m)
        const before = Sock.handle
        Sock.handle = (msg, sock) => msg.type === 'neighbourhood.publish' ? 'neighbourhood://a' : before(msg, sock)
        const url = await ad4m.neighbourhood.publishFromPerspective('a', 'lang', new Perspective([]))
        stored = [{ ...handle('a'), sharedUrl: url, state: 'NEIGHBOURHOOD_CREATION_INITIATED' }, handle('b')]
        expect((await ad4m.perspective.all()).find((p) => p.uuid === 'a')?.sharedUrl).toBe('neighbourhood://a')
        expect(asks('perspective.all')).toBe(2)
    })

    it('the reply of an own update does not overwrite a newer perspective-updated event that arrived before it', async () => {
        await names(ad4m)
        const before = Sock.handle
        let release!: () => void
        Sock.handle = (msg, sock) => msg.type === 'perspective.update'
            ? new Promise((resolve) => { release = () => resolve(handle(msg.params.uuid, msg.params.name)) })
            : before(msg, sock)
        const write = ad4m.perspective.update('a', 'mine')
        await settle()
        emit({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: handle('a', 'theirs') })
        release()
        await write
        expect(await names(ad4m)).toEqual(['a:theirs', 'b:b'])
        expect(asks('perspective.all')).toBe(1)
    })

    it('the reply of an own update, sent while the list was not fresh, does not bring back a perspective removed meanwhile', async () => {
        const before = Sock.handle
        let release!: () => void
        Sock.handle = (msg, sock) => msg.type === 'perspective.update'
            ? new Promise((resolve) => { release = () => resolve(handle(msg.params.uuid, msg.params.name)) })
            : before(msg, sock)
        // no list was read yet: the update has no baseline
        const write = ad4m.perspective.update('a', 'mine')
        await settle()
        emit({ type: 'perspective-removed', perspectiveUuid: 'a', uuid: 'a' })
        stored = [handle('b')]
        expect(await names(ad4m)).toEqual(['b:b'])
        release()
        await write
        expect(await names(ad4m)).toEqual(['b:b'])
    })

    it('a write before the first read does not make the list wrong', async () => {
        await ad4m.perspective.add('mine')
        stored = [handle('a'), handle('b'), handle('c', 'mine')]
        expect(await names(ad4m)).toEqual(['a:a', 'b:b', 'c:mine'])
        expect(asks('perspective.all')).toBe(1)
    })

    it('a reconnect makes the list stale; an event on a stale list does not make it fresh', async () => {
        await names(ad4m)
        Sock.instances[0].drop()
        await jest.advanceTimersByTimeAsync(500)
        Sock.instances[1].reply({ type: 'perspective-removed', perspectiveUuid: 'b', uuid: 'b' })
        stored = [handle('a'), handle('z')]
        expect(await names(ad4m)).toEqual(['a:a', 'z:z'])
        expect(asks('perspective.all')).toBe(2)
    })

    it('two clients share nothing', async () => {
        const other = new Ad4mClient('http://localhost:1234', 'other', { webSocketImpl: Sock as unknown as new (url: string) => WebSocket })
        await names(ad4m)
        await names(other)
        expect(asks('perspective.all')).toBe(2)
    })
})

describe('hosting.info, a pushed entry', () => {
    it('reads once and follows hosting-user-info-changed with no request', async () => {
        expect((await ad4m.agent.hostingUserInfo()).remainingCredits).toBe('5')
        const seen: string[] = []
        ad4m.agent.live.hostingUserInfo().subscribe((s) => seen.push(s.value?.remainingCredits ?? ''))
        emit({ type: 'hosting-user-info-changed', email: 'me@test.com', remainingCredits: '3', hotWalletAddress: '0x1', freeAccess: false })
        const info = await ad4m.agent.hostingUserInfo()
        expect(info).toMatchObject({ email: 'me@test.com', remainingCredits: '3', hotWalletAddress: '0x1' })
        expect(seen.at(-1)).toBe('3')
        expect(asks('hosting.info')).toBe(1)
    })

    it('an event for another user (an operator hears every user) makes it stale, not replaced', async () => {
        await ad4m.agent.hostingUserInfo()
        emit({ type: 'hosting-user-info-changed', email: 'other@test.com', remainingCredits: '99', hotWalletAddress: null, freeAccess: false })
        expect((await ad4m.agent.hostingUserInfo()).email).toBe('me@test.com')
        expect(asks('hosting.info')).toBe(2)
    })

    it('setHotWalletAddress makes it stale', async () => {
        await ad4m.agent.hostingUserInfo()
        await ad4m.agent.setHotWalletAddress('0x2')
        await ad4m.agent.hostingUserInfo()
        expect(asks('hosting.info')).toBe(2)
    })

    it('sends no request after the first in 10 idle minutes with a subscriber', async () => {
        ad4m.agent.live.hostingUserInfo().subscribe(() => {})
        await settle()
        await jest.advanceTimersByTimeAsync(10 * 60_000)
        expect(asks('hosting.info')).toBe(1)
    })
})

describe('agent.get, a pushed entry', () => {
    const wire = (identity?: string) => ({ did: 'did:test:me', perspective: null, directMessageLanguage: null, ...(identity ? { identity } : {}) })

    it('keeps the identity agent.get gave when agent-updated or updatePublicPerspective replace the agent', async () => {
        const before = Sock.handle
        Sock.handle = (msg, sock) => {
            if (msg.type === 'agent.get') return wire('did:scid:coasys:1:abc')
            if (msg.type === 'agent.updateProfile') return wire()
            return before(msg, sock)
        }
        expect((await ad4m.agent.me()).identity).toBe('did:scid:coasys:1:abc')
        emit({ type: 'agent-updated', agent: wire() })
        expect((await ad4m.agent.me()).identity).toBe('did:scid:coasys:1:abc')
        await ad4m.agent.updatePublicPerspective({ links: [] })
        expect((await ad4m.agent.me()).identity).toBe('did:scid:coasys:1:abc')
        expect(asks('agent.get')).toBe(1)
    })

    const statusWire = (identity: string | null) => ({ did: 'did:test:me', didDocument: null, error: null, isInitialized: true, isUnlocked: true, identity })

    it('agent-status-changed with another identity makes the held agent stale, and a later agent-updated does not bring the old identity back', async () => {
        let identity: string | undefined = 'did:scid:coasys:1:abc'
        const before = Sock.handle
        Sock.handle = (msg, sock) => msg.type === 'agent.get' ? wire(identity) : before(msg, sock)
        expect((await ad4m.agent.me()).identity).toBe('did:scid:coasys:1:abc')
        // The same identity changes nothing.
        emit({ type: 'agent-status-changed', agent: statusWire('did:scid:coasys:1:abc') })
        expect((await ad4m.agent.me()).identity).toBe('did:scid:coasys:1:abc')
        expect(asks('agent.get')).toBe(1)
        // A revocation: the identity is gone, and an agent-updated that carries none comes before the next read.
        identity = undefined
        emit({ type: 'agent-status-changed', agent: statusWire(null) })
        emit({ type: 'agent-updated', agent: wire() })
        expect((await ad4m.agent.me()).identity).toBeUndefined()
        expect(asks('agent.get')).toBe(2)
    })

    it('the reply of an own profile write does not overwrite a newer agent-updated event that arrived before it', async () => {
        const before = Sock.handle
        let release!: () => void
        Sock.handle = (msg, sock) => {
            if (msg.type === 'agent.get') return { ...wire(), directMessageLanguage: 'p0' }
            // byDID is a keyed read: the dropped reply left nothing in its cache, so it asks the executor, whose latest is p2.
            if (msg.type === 'agent.byDIDs') return [{ ...wire(), directMessageLanguage: 'p2' }]
            if (msg.type === 'agent.updateProfile') return new Promise((resolve) => { release = () => resolve({ ...wire(), directMessageLanguage: 'p1' }) })
            return before(msg, sock)
        }
        await ad4m.agent.me()
        const write = ad4m.agent.updateDirectMessageLanguage('p1')
        await settle()
        emit({ type: 'agent-updated', agent: { ...wire(), directMessageLanguage: 'p2' } })
        release()
        await write
        expect((await ad4m.agent.me()).directMessageLanguage).toBe('p2')
        expect((await ad4m.agent.byDID('did:test:me'))?.directMessageLanguage).toBe('p2')
    })

    it('an uncontested profile write reply still updates me()', async () => {
        const before = Sock.handle
        Sock.handle = (msg, sock) => {
            if (msg.type === 'agent.get') return { ...wire(), directMessageLanguage: 'p0' }
            if (msg.type === 'agent.updateProfile') return { ...wire(), directMessageLanguage: 'p1' }
            return before(msg, sock)
        }
        await ad4m.agent.me()
        await ad4m.agent.updateDirectMessageLanguage('p1')
        expect((await ad4m.agent.me()).directMessageLanguage).toBe('p1')
        expect(asks('agent.get')).toBe(1)
    })

    it('the reply of a profile write gains no identity key when the held agent has none', async () => {
        const before = Sock.handle
        Sock.handle = (msg, sock) => {
            if (msg.type === 'agent.get') return { ...wire(), directMessageLanguage: 'p0' }
            if (msg.type === 'agent.updateProfile') return { ...wire(), directMessageLanguage: 'p1' }
            return before(msg, sock)
        }
        await ad4m.agent.me()
        const reply = await ad4m.agent.updateDirectMessageLanguage('p1')
        // The reply equals the agent an `agent-updated` event carries, which has no identity.
        expect('identity' in reply).toBe(false)
    })
})
