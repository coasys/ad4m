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
        if (msg.type === 'hosting.info') return { userInfo: { did: 'did:test:me', email: 'me@test.com', credits: 5, hotWalletAddress: null, freeAccess: false } }
        if (msg.type === 'hosting.setHotWallet') return true
        return {}
    }
    ad4m = new Ad4mClient('http://localhost:1234', 'token', { webSocketImpl: Sock as unknown as new (url: string) => WebSocket })
})
afterEach(() => { jest.useRealTimers() })

describe('perspective.all, a pushed entry', () => {
    it('reads once; later reads are local', async () => {
        expect(await names(ad4m)).toEqual(['a:a', 'b:b'])
        expect(await names(ad4m)).toEqual(['a:a', 'b:b'])
        expect(asks('perspective.all')).toBe(1)
    })

    it('perspective-added, -updated and -removed change the list with no request', async () => {
        await names(ad4m)
        const seen: string[][] = []
        ad4m.perspective.all().subscribe((s) => seen.push((s.value ?? []).map((h) => `${h.uuid}:${h.name}`)))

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

    it('the reply of a join does not overwrite a newer perspective-updated event that arrived before it', async () => {
        await names(ad4m)
        const joined = (state: string) => ({ ...handle('n'), sharedUrl: 'neighbourhood://n', state })
        const before = Sock.handle
        let release!: () => void
        Sock.handle = (msg, sock) => msg.type === 'neighbourhood.join'
            ? new Promise((resolve) => { release = () => resolve(joined('NEIGHBOURHOOD_CREATION_INITIATED')) })
            : before(msg, sock)
        const join = ad4m.neighbourhood.joinFromUrl('neighbourhood://n')
        await settle()
        emit({ type: 'perspective-added', perspectiveUuid: 'n', perspective: joined('NEIGHBOURHOOD_CREATION_INITIATED') })
        emit({ type: 'perspective-updated', perspectiveUuid: 'n', perspective: joined('LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED') })
        release()
        await join
        const state = (await ad4m.perspective.all()).find((p) => p.uuid === 'n')?.state
        expect(state).toBe('LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED')
        expect(asks('perspective.all')).toBe(1)
    })

    it('the reply of an add does not overwrite a newer perspective-updated event that arrived before it', async () => {
        await names(ad4m)
        const before = Sock.handle
        let release!: () => void
        Sock.handle = (msg, sock) => msg.type === 'perspective.create'
            ? new Promise((resolve) => { release = () => resolve(handle('c', msg.params.name)) })
            : before(msg, sock)
        const add = ad4m.perspective.add('mine')
        await settle()
        emit({ type: 'perspective-added', perspectiveUuid: 'c', perspective: handle('c', 'mine') })
        emit({ type: 'perspective-updated', perspectiveUuid: 'c', perspective: handle('c', 'theirs') })
        release()
        await add
        expect(await names(ad4m)).toEqual(['a:a', 'b:b', 'c:theirs'])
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

describe('perspective.all, one proxy per uuid', () => {
    const proxies = async () => (await ad4m.perspective.all()).slice()

    it('awaiting asks once and gives the list a subscriber sees', async () => {
        const live = ad4m.perspective.all()
        await settle()
        expect(asks('perspective.all')).toBe(0)
        const list = await live
        expect(list.map((p) => p.uuid)).toEqual(['a', 'b'])
        expect(live.getSnapshot()).toMatchObject({ state: 'fresh' })
        expect(live.getSnapshot().value).toBe(list)
        expect(await ad4m.perspective.all()).toBe(list)
        expect(asks('perspective.all')).toBe(1)
    })

    it('the snapshot and its array stay the same object while nothing changes', async () => {
        const live = ad4m.perspective.all()
        live.subscribe(() => {})
        await settle()
        const snapshot = live.getSnapshot()
        expect(live.getSnapshot()).toBe(snapshot)
        expect(ad4m.perspective.all().getSnapshot()).toBe(snapshot)
        // An event that says what the list already holds.
        emit({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: handle('a') })
        expect(live.getSnapshot()).toBe(snapshot)
        // A reconnect reads an equal list again: the state moves, the array does not.
        Sock.instances[0].drop()
        expect(live.getSnapshot()).toMatchObject({ state: 'stale' })
        expect(live.getSnapshot().value).toBe(snapshot.value)
        await jest.advanceTimersByTimeAsync(500)
        expect(asks('perspective.all')).toBe(2)
        expect(live.getSnapshot()).toMatchObject({ state: 'fresh' })
        expect(live.getSnapshot().value).toBe(snapshot.value)
    })

    it('perspective-updated updates the proxy in place; the subscriber gets a new array with the same proxies', async () => {
        const live = ad4m.perspective.all()
        const seen: (readonly unknown[] | undefined)[] = []
        live.subscribe((s) => seen.push(s.value))
        await settle()
        const before = live.getSnapshot().value!
        const [a, b] = before

        emit({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: { ...handle('a', 'renamed'), sharedUrl: 'neighbourhood://a', state: 'SYNCED', owners: ['did:test:other'] } })

        const after = live.getSnapshot().value!
        expect(after).not.toBe(before)
        expect(seen.at(-1)).toBe(after)
        expect(after[0]).toBe(a)
        expect(after[1]).toBe(b)
        expect(a).toMatchObject({ name: 'renamed', sharedUrl: 'neighbourhood://a', state: 'SYNCED', owners: ['did:test:other'] })
        expect((await ad4m.perspective.all())[0]).toBe(a)
        expect(asks('perspective.all')).toBe(1)
    })

    it('a proxy somebody holds follows the list with no subscriber and no further read', async () => {
        const [a] = await proxies()
        emit({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: handle('a', 'renamed') })
        expect(a.name).toBe('renamed')
    })

    it('a new uuid gets a new proxy and a removed one drops out', async () => {
        const live = ad4m.perspective.all()
        live.subscribe(() => {})
        await settle()
        const [a, b] = live.getSnapshot().value!

        emit({ type: 'perspective-added', perspectiveUuid: 'c', perspective: handle('c') })
        emit({ type: 'perspective-removed', perspectiveUuid: 'a', uuid: 'a' })
        const after = live.getSnapshot().value!
        expect(after.map((p) => p.uuid)).toEqual(['b', 'c'])
        expect(after[0]).toBe(b)

        // The same uuid added again is another perspective to the client: not the dropped proxy.
        emit({ type: 'perspective-added', perspectiveUuid: 'a', perspective: handle('a') })
        expect(live.getSnapshot().value![2]).not.toBe(a)
    })

    it('byUUID, add and update give the proxy the list holds', async () => {
        const before = Sock.handle
        // What perspective.get answers can be older than the list.
        Sock.handle = (msg, sock) => msg.type === 'perspective.get' ? handle(msg.params.uuid, 'older') : before(msg, sock)
        const [a] = await proxies()
        expect(await ad4m.perspective.byUUID('a')).toBe(a)
        expect(a.name).toBe('a')
        expect(await ad4m.perspective.update('a', 'renamed')).toBe(a)
        expect(a.name).toBe('renamed')
        const added = await ad4m.perspective.add('mine')
        expect((await proxies())[2]).toBe(added)
    })

    it('a proxy handed out before the list was read is the one the list holds', async () => {
        const before = Sock.handle
        Sock.handle = (msg, sock) => msg.type === 'perspective.get' ? handle(msg.params.uuid, 'got') : before(msg, sock)
        const a = (await ad4m.perspective.byUUID('a'))!
        expect(await ad4m.perspective.byUUID('a')).toBe(a)
        const c = await ad4m.perspective.add('mine')
        stored = [handle('a'), handle('b'), handle('c', 'mine')]
        const list = await proxies()
        expect(list[0]).toBe(a)
        expect(list[2]).toBe(c)
        expect(a.name).toBe('a')
    })

    it('a list read again with the same handles brings back a proxy that byUUID had changed meanwhile', async () => {
        const live = ad4m.perspective.all()
        live.subscribe(() => {})
        await settle()
        const list = live.getSnapshot().value!
        const before = Sock.handle
        let release!: () => void
        Sock.handle = (msg, sock) => {
            if (msg.type === 'perspective.get') return handle('a', 'between')
            if (msg.type === 'perspective.all') return new Promise((resolve) => { release = () => resolve(stored) })
            return before(msg, sock)
        }
        emit({ type: 'query-subscription-update', lagged: true })
        await settle()
        await ad4m.perspective.byUUID('a')
        expect(list[0].name).toBe('between')
        release()
        await settle()
        expect(live.getSnapshot().value).toBe(list)
        expect(list[0].name).toBe('a')
    })

    it('an answer an event overtook is not kept: the await reads again and gives that answer', async () => {
        const [a] = await proxies()
        Sock.instances[0].drop()
        await jest.advanceTimersByTimeAsync(500)
        const before = Sock.handle
        const answers: ((list: Msg[]) => void)[] = []
        Sock.handle = (msg, sock) => msg.type === 'perspective.all'
            ? new Promise((resolve) => { answers.push(resolve) })
            : before(msg, sock)
        const overtaken = proxies()
        await settle()
        // The list is not fresh, so this event drops the answer on its way: it may be older than the event.
        Sock.instances[1].reply({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: handle('a', 'new') })
        answers[0]([handle('a', 'old')])
        await settle()
        expect(answers).toHaveLength(2)
        answers[1]([handle('a', 'newest')])
        expect((await overtaken)[0]).toBe(a)
        expect(a.name).toBe('newest')
        expect(ad4m.perspective.all().getSnapshot().state).toBe('fresh')
    })

    it('a list read after a publish shows the shared URL, also when an event arrives during the read', async () => {
        const [a] = await proxies()
        const before = Sock.handle
        const shared = { ...handle('a'), sharedUrl: 'neighbourhood://a', state: 'NEIGHBOURHOOD_CREATION_INITIATED' }
        let answer!: () => void
        Sock.handle = (msg, sock) => {
            if (msg.type === 'neighbourhood.publish') return 'neighbourhood://a'
            if (msg.type === 'perspective.all') return new Promise((resolve) => { answer = () => resolve([shared, handle('b')]) })
            return before(msg, sock)
        }
        await ad4m.neighbourhood.publishFromPerspective('a', 'lang://link', new Perspective([]))
        const read = proxies()
        await settle()
        // The publish moves the link language on: the executor sends a state change while the list is read.
        emit({ type: 'perspective-updated', perspectiveUuid: 'a', perspective: { ...shared, state: 'LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED' } })
        answer()
        await settle()
        answer()
        expect((await read).find((p) => p.sharedUrl === 'neighbourhood://a')).toBe(a)
    })
})

describe('hosting.info, a pushed entry', () => {
    it('reads once and follows hosting-user-info-changed with no request', async () => {
        expect((await ad4m.agent.hostingUserInfo()).remainingCredits).toBe('5')
        const seen: string[] = []
        ad4m.agent.hostingUserInfo().subscribe((s) => seen.push(s.value?.remainingCredits ?? ''))
        emit({ type: 'hosting-user-info-changed', did: 'did:test:me', email: 'me@test.com', remainingCredits: '3', hotWalletAddress: '0x1', freeAccess: false })
        const info = await ad4m.agent.hostingUserInfo()
        expect(info).toMatchObject({ email: 'me@test.com', remainingCredits: '3', hotWalletAddress: '0x1' })
        expect(seen.at(-1)).toBe('3')
        expect(asks('hosting.info')).toBe(1)
    })

    it('an event for another user (an operator hears every user) makes it stale, not replaced', async () => {
        await ad4m.agent.hostingUserInfo()
        emit({ type: 'hosting-user-info-changed', did: 'did:test:other', email: 'other@test.com', remainingCredits: '99', hotWalletAddress: null, freeAccess: false })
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
        ad4m.agent.hostingUserInfo().subscribe(() => {})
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

    /** An executor whose own agent is `latest`, and a profile write held until `release`. */
    function heldProfileWrite(first: string) {
        const before = Sock.handle
        const state = { latest: first, release: (_reply: string) => {} }
        Sock.handle = (msg, sock) => {
            if (msg.type === 'agent.get') return { ...wire(), directMessageLanguage: state.latest }
            // byDID is a keyed read: the dropped reply left nothing in its cache, so it asks the executor.
            if (msg.type === 'agent.byDIDs') return [{ ...wire(), directMessageLanguage: state.latest }]
            if (msg.type === 'agent.updateProfile') return new Promise((resolve) => { state.release = (reply) => resolve({ ...wire(), directMessageLanguage: reply }) })
            return before(msg, sock)
        }
        return state
    }

    it('the reply of an own profile write does not overwrite a newer agent-updated event that arrived before it', async () => {
        const executor = heldProfileWrite('p0')
        await ad4m.agent.me()
        const write = ad4m.agent.updateDirectMessageLanguage('p1')
        await settle()
        executor.latest = 'p2'
        emit({ type: 'agent-updated', agent: { ...wire(), directMessageLanguage: 'p2' } })
        executor.release('p1')
        await write
        expect((await ad4m.agent.me()).directMessageLanguage).toBe('p2')
        expect((await ad4m.agent.byDID('did:test:me'))?.directMessageLanguage).toBe('p2')
    })

    it('the reply of an own profile write is not lost to an older agent-updated event that arrived during it', async () => {
        const executor = heldProfileWrite('p0')
        await ad4m.agent.me()
        const write = ad4m.agent.updateDirectMessageLanguage('p2')
        await settle()
        // The event of an earlier write, late: the executor is already at p2.
        executor.latest = 'p2'
        emit({ type: 'agent-updated', agent: { ...wire(), directMessageLanguage: 'p1' } })
        executor.release('p2')
        await write
        expect((await ad4m.agent.me()).directMessageLanguage).toBe('p2')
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
