/**
 * Mesh signalling over a transport that refuses sends.
 *
 * The executor takes a broadcast for other nodes into a queue of 8 per
 * perspective and fails the send when that queue is full. These tests run real
 * `MeshManager`s and the real telepresence channel against a model of that
 * queue, with connections that gather ICE candidates as a browser does.
 * Time is Jest's fake clock, so every bound is exact and nothing sleeps.
 */

class FakeMediaStream {
    getTracks() { return [] }
    getAudioTracks() { return [] }
    getVideoTracks() { return [] }
    addTrack() {}
    removeTrack() {}
}
;(globalThis as { MediaStream?: unknown }).MediaStream = FakeMediaStream

import {
    MeshManager,
    createTelepresenceChannel,
    GATHERING_BOUND_MS,
    HANDSHAKE_GRACE_MS,
    type TelepresenceProxy,
} from "./MeshManager"
import { NeighbourhoodClient } from "./NeighbourhoodClient"
import { NeighbourhoodProxy } from "./NeighbourhoodProxy"
import { ApiClient } from "../apiClient"
import type { PerspectiveExpression, PerspectiveUnsignedInput } from "../perspectives/Perspective"

// ── A connection that gathers candidates ────────────────────────────

/**
 * Host candidates arrive first and reach nobody on another machine; the last
 * one (as a server-reflexive candidate does) is the only path that works. A
 * pair connects once each side holds the other's description and that
 * candidate, whether it came inside the description or on its own. An ICE
 * restart gathers again, on both sides; its offer says so with `ice=N`.
 *
 * Each gathering has its own ICE username fragment, in the description and on
 * every candidate. As in a browser, a candidate is refused unless its fragment
 * is the applied remote description's.
 */
interface Gathering {
    /** How many candidates each connection gathers, the working one included. */
    candidates: number
    /** When the working candidate arrives, after the local description is set. */
    lastAfterMs: number
    /** False: a server that never answers, so gathering never reports complete. */
    completes: boolean
}

let nextConnection = 0

interface LocalDescription {
    type: RTCSdpType
    sdp: string
    candidates: string[]
}

class GatheringConnection {
    readonly id = `pc${(nextConnection += 1)}`
    signalingState: RTCSignalingState = "stable"
    connectionState: RTCPeerConnectionState = "new"
    iceGatheringState: RTCIceGatheringState = "new"
    remoteDescription: RTCSessionDescriptionInit | null = null
    onnegotiationneeded: (() => void) | null = null
    onicecandidate: ((e: { candidate: { toJSON(): RTCIceCandidateInit } | null }) => void) | null = null
    ontrack: unknown = null
    onconnectionstatechange: (() => void) | null = null

    private current: LocalDescription | null = null
    private pending: LocalDescription | null = null
    /** The candidates of the ICE generation being gathered, or last gathered. */
    private gathered: string[] = []
    private remoteCandidates: string[] = []
    /** The candidates `addIceCandidate` accepted. */
    readonly added: RTCIceCandidateInit[] = []
    private gatherings = 0
    private asked = false
    private restartWanted = false
    private restarts = 0
    /** The peer's last ICE restart this side answered. */
    private answeredRestart = 0

    constructor(
        private readonly gathering: Gathering,
        private readonly all: Map<string, GatheringConnection>,
    ) {
        all.set(this.id, this)
    }

    /** The ICE username fragment of the gathering under way, or the last one. */
    get ufrag() {
        return `${this.id}.${this.gatherings}`
    }

    /** As a browser's: a pending offer, else what was last agreed. */
    get localDescription(): RTCSessionDescriptionInit | null {
        return this.describe(this.pending ?? this.current)
    }

    get currentLocalDescription(): RTCSessionDescriptionInit | null {
        return this.describe(this.current)
    }

    /** As a browser's: a description includes the candidates gathered for it so far. */
    private describe(local: LocalDescription | null): RTCSessionDescriptionInit | null {
        return local && { type: local.type, sdp: [local.sdp, ...local.candidates].join("\n") }
    }

    restartIce() {
        this.restartWanted = true
        queueMicrotask(() => { if (this.signalingState === "stable") this.onnegotiationneeded?.() })
    }

    addTransceiver() {
        if (!this.asked) {
            this.asked = true
            queueMicrotask(() => this.onnegotiationneeded?.())
        }
        return { sender: { track: null, replaceTrack: async () => {} } }
    }

    async createOffer(): Promise<RTCSessionDescriptionInit> {
        return { type: "offer" }
    }

    async createAnswer(): Promise<RTCSessionDescriptionInit> {
        return { type: "answer" }
    }

    async setLocalDescription(description?: RTCSessionDescriptionInit) {
        const type = description!.type!
        const offered = Number(this.remoteDescription?.sdp?.split("\n")[0].split("ice=")[1] ?? 0)
        let again = this.iceGatheringState === "new"
        if (type === "offer" && this.restartWanted) {
            this.restartWanted = false
            this.restarts += 1
            again = true
        }
        if (type === "answer" && offered > this.answeredRestart) {
            this.answeredRestart = offered
            again = true
        }
        if (again) {
            this.gathered = []
            this.gatherings += 1
        }
        const sdp = `v=0 ${type} ${this.id} ice=${this.restarts}\na=ice-ufrag:${this.ufrag}`
        const local = { type, sdp, candidates: this.gathered }
        if (type === "offer") {
            this.pending = local
        } else {
            this.current = local
            this.pending = null
        }
        this.signalingState = type === "offer" ? "have-local-offer" : "stable"
        if (again) this.gather()
        this.check()
    }

    private gather() {
        this.iceGatheringState = "gathering"
        const generation = this.gathered
        const usernameFragment = this.ufrag
        const emit = (candidate: string) => {
            // A restart ends the gathering before it.
            if (generation !== this.gathered) return
            generation.push(`a=candidate:${candidate}`)
            this.onicecandidate?.({
                candidate: { toJSON: () => ({ candidate: `a=candidate:${candidate}`, usernameFragment }) },
            })
        }
        for (let i = 1; i < this.gathering.candidates; i += 1) setTimeout(() => emit(`host-${this.id}-${i}`), i)
        setTimeout(() => {
            emit(`works-${this.id}`)
            if (generation !== this.gathered || !this.gathering.completes) return
            this.iceGatheringState = "complete"
            this.onicecandidate?.({ candidate: null })
        }, this.gathering.lastAfterMs)
    }

    async setRemoteDescription(description: RTCSessionDescriptionInit) {
        this.remoteDescription = description
        // An answer settles the pending offer; the peer's offer rolls it back.
        if (description.type === "answer") this.current = this.pending
        this.pending = null
        this.signalingState = description.type === "offer" ? "have-remote-offer" : "stable"
        this.remoteCandidates.push(...description.sdp!.split("\n").slice(1))
        this.check()
    }

    async addIceCandidate(candidate: RTCIceCandidateInit) {
        if (!this.remoteDescription?.sdp?.split("\n").includes(`a=ice-ufrag:${candidate.usernameFragment}`)) {
            throw new Error(`Unknown ufrag ${candidate.usernameFragment}`)
        }
        this.added.push(candidate)
        this.remoteCandidates.push(candidate.candidate!)
        this.check()
    }

    close() {
        this.connectionState = "closed"
    }

    private heardFrom(): GatheringConnection | undefined {
        const id = this.remoteDescription?.sdp?.split("\n")[0].split(" ")[2]
        return id ? this.all.get(id) : undefined
    }

    private ready(peer: GatheringConnection) {
        return this.heardFrom() === peer && this.remoteCandidates.includes(`a=candidate:works-${peer.id}`)
    }

    private check() {
        const peer = this.heardFrom()
        if (!peer || !this.ready(peer) || !peer.ready(this)) return
        for (const side of [this, peer]) {
            if (side.connectionState === "connected") continue
            side.connectionState = "connected"
            side.onconnectionstatechange?.()
        }
    }
}

// ── Executors with a bounded broadcast queue ────────────────────────

/** `MAX_PENDING_BROADCASTS` in the executor's `language_broadcasts.rs`. */
const QUEUE_BOUND = 8

interface Sent {
    from: string
    to: string
    message: { kind?: string; description?: RTCSessionDescriptionInit; candidate?: RTCIceCandidateInit }
}

/**
 * Peers on named executors. A broadcast reaches the agents on the sender's
 * executor at once; for the others it waits in that executor's queue, which
 * sends one at a time, `drainMs` each, and refuses a send while 8 wait behind
 * the one being sent.
 */
class Network {
    readonly sent: Sent[] = []
    refused = 0
    /** Refuse every send, whatever the queue holds. */
    refusing = false
    private handlers = new Map<string, { node: string; handler: (signal: PerspectiveExpression) => void }>()
    /** What waits on each executor, without the broadcast being sent. */
    private queues = new Map<string, PerspectiveExpression[]>()
    private sending = new Set<string>()

    constructor(private readonly drainMs = 60) {}

    proxy(did: string, node: string): TelepresenceProxy {
        return {
            sendBroadcastU: async (status: PerspectiveUnsignedInput) => {
                const link = status.links[0]
                const signal = {
                    author: did,
                    proof: { valid: true },
                    data: { links: [{ author: did, proof: { valid: true }, data: link }] },
                } as unknown as PerspectiveExpression
                this.sent.push({ from: did, to: link.target!, message: JSON.parse(link.source!).message })
                this.deliver(signal, (other) => other === node)
                const queue = this.queues.get(node) ?? []
                this.queues.set(node, queue)
                if (this.refusing || queue.length >= QUEUE_BOUND) {
                    this.refused += 1
                    throw new Error("The link-language broadcast queue is full; the broadcast was dropped")
                }
                queue.push(signal)
                if (!this.sending.has(node)) this.drain(node)
                return true
            },
            addSignalHandler: (handler) => this.handlers.set(did, { node, handler }),
            removeSignalHandler: () => this.handlers.delete(did),
        }
    }

    private deliver(signal: PerspectiveExpression, to: (node: string) => boolean) {
        for (const { node, handler } of this.handlers.values()) {
            if (to(node)) queueMicrotask(() => handler(signal))
        }
    }

    private drain(node: string) {
        const next = this.queues.get(node)!.shift()
        if (!next) {
            this.sending.delete(node)
            return
        }
        this.sending.add(node)
        setTimeout(() => {
            this.deliver(next, (other) => other !== node)
            this.drain(node)
        }, this.drainMs)
    }

    ofKind(kind: string) {
        return this.sent.filter((sent) => sent.message.kind === kind)
    }
}

const did = (name: string) => `did:test:${name}`

async function call(network: Network, placement: Record<string, string>, gathering: Partial<Gathering> = {}) {
    const connections = new Map<string, GatheringConnection>()
    const settings: Gathering = { candidates: 12, lastAfterMs: 30, completes: true, ...gathering }
    const meshes = new Map<string, MeshManager>()
    const latest = new Map<string, GatheringConnection>()
    const networkChanged = new Map<string, () => void>()
    // One per participant for as long as the call lasts, as a session holds its channel.
    const channels = new Map(
        Object.entries(placement).map(([name, node]) =>
            [name, createTelepresenceChannel(network.proxy(did(name), node), did(name), "d")] as const),
    )
    const others = (name: string) =>
        Object.keys(placement).filter((other) => other !== name).map((other) => `${did(other)}#d`)
    const enter = async (name: string) => {
        const mesh = new MeshManager({
            channel: channels.get(name)!,
            callId: "room",
            selfId: `${did(name)}#d`,
            createPeerConnection: () => {
                const connection = new GatheringConnection(settings, connections)
                latest.set(name, connection)
                return connection as unknown as RTCPeerConnection
            },
            onNetworkChange: (changed) => {
                networkChanged.set(name, changed)
                return () => networkChanged.delete(name)
            },
        })
        await mesh.join(new MediaStream())
        meshes.set(name, mesh)
    }
    for (const name of Object.keys(placement)) await enter(name)
    for (const [name, mesh] of meshes) mesh.setRoster(others(name))
    /** Leave, and join again over the same channel. */
    const rejoin = async (name: string) => {
        await meshes.get(name)!.leave()
        await enter(name)
        meshes.get(name)!.setRoster(others(name))
    }
    /** Pairs, counted from both ends, that are connected. */
    const connected = () =>
        [...meshes.values()].reduce(
            (n, mesh) => n + [...mesh.peerStates().values()].filter((state) => state === "connected").length,
            0,
        )
    const leave = async () => { for (const mesh of meshes.values()) await mesh.leave() }
    const connection = (name: string) => latest.get(name)!
    const changeNetwork = (name: string) => networkChanged.get(name)!()
    const channel = (name: string) => channels.get(name)!
    return { meshes, channel, connected, connection, changeNetwork, rejoin, leave }
}

const pass = (ms: number) => jest.advanceTimersByTimeAsync(ms)

beforeEach(() => {
    // Microtasks stay real: they are ordering, not time.
    jest.useFakeTimers({ doNotFake: ["queueMicrotask"] })
    jest.spyOn(console, "error").mockImplementation(() => {})
})

afterEach(() => {
    jest.useRealTimers()
    jest.restoreAllMocks()
})

describe("a call over a broadcast queue that refuses sends", () => {
    it("connects every pair of a three-way call over two executors within 2 s", async () => {
        const network = new Network()
        const { connected, leave } = await call(network, { alice: "one", bob: "one", carol: "two" })

        await pass(2_000)

        expect(connected()).toBe(6)
        await leave()
    })

    it("connects every pair of a larger call, where descriptions alone overflow the queue", async () => {
        const network = new Network()
        const { connected, leave } = await call(network, {
            alice: "one", bob: "one", carol: "one", dave: "one", erin: "two",
        })

        await pass(6_000)

        expect(network.refused).toBeGreaterThan(0)
        expect(connected()).toBe(20)
        await leave()
    })
})

describe("what a connection puts on the signalling channel", () => {
    const pair = { alice: "one", bob: "two" }

    it("is descriptions with the candidates inside, and no candidate on its own", async () => {
        const network = new Network()
        const { connected, leave } = await call(network, pair)

        await pass(2_000)

        expect(connected()).toBe(2)
        expect(network.ofKind("ice")).toEqual([])
        const descriptions = network.ofKind("description").map((sent) => sent.message.description!)
        // Both sides offer on first sight, and the polite one then answers.
        expect(descriptions.map((description) => description.type).sort()).toEqual(["answer", "offer", "offer"])
        for (const description of descriptions) {
            expect(description.sdp!.match(/a=candidate:/g)).toHaveLength(12)
        }
        await leave()
    })

    it("does not wait for a server that never answers: the description goes, later candidates follow", async () => {
        const network = new Network()
        const { connected, leave } = await call(network, pair, {
            completes: false,
            lastAfterMs: GATHERING_BOUND_MS + 200,
        })

        await pass(GATHERING_BOUND_MS + 50)
        const [offer] = network.ofKind("description")
        expect(offer.message.description!.sdp!.match(/a=candidate:/g)).toHaveLength(11)
        expect(network.ofKind("ice")).toEqual([])

        await pass(2_000)
        expect(connected()).toBe(2)
        // Only the candidate gathered after a description left goes on its own.
        const alone = network.ofKind("ice").map((sent) => sent.message.candidate!.candidate!)
        expect(alone.length).toBeGreaterThan(0)
        expect(alone.filter((candidate) => !candidate.startsWith("a=candidate:works-"))).toEqual([])
        await leave()
    })

    it("sends nothing once the mesh has left while still gathering", async () => {
        const network = new Network()
        const { leave } = await call(network, pair, { lastAfterMs: 100 })

        await pass(20)
        await leave()
        await pass(GATHERING_BOUND_MS * 2)

        expect(network.ofKind("description")).toEqual([])
    })

    it("sends an answer still gathering before a new offer takes its place", async () => {
        const network = new Network()
        const { connected, connection, changeNetwork, leave } = await call(network, pair)
        await pass(2_000)
        expect(connected()).toBe(2)
        const before = network.sent.length
        const since = (name: string) =>
            network.sent.slice(before).filter((sent) => sent.from === did(name)).map((sent) => sent.message.description!)

        // Alice (impolite) restarts ICE; Bob answers, and his answer waits for gathering.
        changeNetwork("alice")
        await pass(100)
        expect(connection("bob").localDescription!.type).toBe("answer")
        expect(since("bob")).toEqual([])

        // Bob's network changes too. Alice would ignore his offer while hers is unanswered.
        changeNetwork("bob")
        // Well inside the sweep's repair interval.
        await pass(2_000)

        expect(since("bob").map((description) => description.type)).toEqual(["answer", "offer"])
        const [answer] = since("bob")
        expect(answer.sdp!.split("\n")[0]).toMatch(/^v=0 answer /)
        expect(answer.sdp).toMatch(/a=candidate:/)
        expect(since("alice").map((description) => description.type)).toEqual(["offer", "answer"])
        expect([connection("alice").signalingState, connection("bob").signalingState]).toEqual(["stable", "stable"])
        await leave()
    })
})

describe("a candidate that arrives before the description it belongs to", () => {
    it("is applied when it overtakes the resent offer of an ICE restart", async () => {
        const network = new Network()
        const { meshes, connected, connection, changeNetwork, leave } = await call(
            network,
            { alice: "one", bob: "two" },
            { completes: false, lastAfterMs: GATHERING_BOUND_MS + 400 },
        )
        await pass(3_000)
        expect(connected()).toBe(2)
        const errors: unknown[] = []
        meshes.get("bob")!.on("error", (error: unknown) => errors.push(error))

        // The restart offer is refused; the candidate gathered after it is not.
        network.refusing = true
        changeNetwork("alice")
        await pass(GATHERING_BOUND_MS + 300)
        network.refusing = false
        await pass(2_000)

        expect(connection("bob").added.map((candidate) => candidate.usernameFragment)).toContain(
            connection("alice").ufrag,
        )
        expect(errors).toEqual([])
        await leave()
    })

    it("stays held while the old transport connects and another description lands first", async () => {
        const bob = `${did("bob")}#d`
        const alice = `${did("alice")}#d`
        let hear!: (from: string, payload: unknown) => void
        let connection!: GatheringConnection
        const mesh = new MeshManager({
            channel: { publish: () => {}, onMessage: (cb) => { hear = cb; return () => {} } },
            callId: "room",
            selfId: bob,
            createPeerConnection: () => {
                connection = new GatheringConnection({ candidates: 1, lastAfterMs: 1, completes: true }, new Map())
                return connection as unknown as RTCPeerConnection
            },
        })
        const errors: unknown[] = []
        mesh.on("error", (error: unknown) => errors.push(error))
        await mesh.join(new MediaStream())
        mesh.setRoster([alice])
        const say = async (body: object) => {
            hear(alice, { v: 1, call: "room", to: bob, gen: "alice-1", ...body })
            await pass(10)
        }
        const offer = (number: number, ufrag: string) =>
            say({
                kind: "description",
                offer: number,
                description: { type: "offer", sdp: `v=0 offer peer ice=0\na=ice-ufrag:${ufrag}` },
            })
        const late = { candidate: "a=candidate:late", usernameFragment: "restarted" }

        await offer(1, "first")
        await say({ kind: "ice", candidate: late })
        // The transport of the applied description connects before the restart offer arrives.
        for (const state of ["connecting", "connected"] as const) {
            connection.connectionState = state
            connection.onconnectionstatechange!()
        }
        // A renegotiation on the transport this side already has.
        await offer(2, "first")
        expect(connection.added).toEqual([])
        await offer(3, "restarted")

        expect(connection.added).toEqual([late])
        expect(errors).toEqual([])
        await mesh.leave()
    })
})

describe("a refused send on the telepresence channel", () => {
    const channel = (network: Network) => {
        const results: boolean[] = []
        const publisher = createTelepresenceChannel(network.proxy(did("alice"), "one"), did("alice"), "d")
        publisher.onPublishResult!((result) => results.push(result.ok))
        return { publisher, results }
    }

    it("is sent again when it is for one peer, and reports once, when it got out", async () => {
        const network = new Network()
        const { publisher, results } = channel(network)
        network.refusing = true

        publisher.publish({ kind: "description" }, { agentId: `${did("bob")}#d` })
        await pass(300)
        expect(network.sent.length).toBeGreaterThan(1)
        expect(results).toEqual([])

        network.refusing = false
        await pass(2_000)
        expect(results).toEqual([true])
        const attempts = network.sent.length
        await pass(10_000)
        expect(network.sent).toHaveLength(attempts)
    })

    it("gives up before the mesh's handshake deadline and reports the failure once", async () => {
        const network = new Network()
        const { publisher, results } = channel(network)
        network.refusing = true

        publisher.publish({ kind: "ice" }, { agentId: `${did("bob")}#d` })
        await pass(HANDSHAKE_GRACE_MS)

        expect(results).toEqual([false])
        expect(network.sent).toHaveLength(6)
    })

    it("is not sent again when it is for everyone: the agents on this executor already have it", async () => {
        const network = new Network()
        const { publisher, results } = channel(network)
        network.refusing = true

        publisher.publish({ kind: "data" })
        await pass(HANDSHAKE_GRACE_MS)

        expect(results).toEqual([false])
        expect(network.sent).toHaveLength(1)
    })

    it("reports to the registrations made before the publish, not to the same function registered again", async () => {
        const publisher = createTelepresenceChannel(new Network().proxy(did("alice"), "one"), did("alice"), "d")
        let results = 0
        const listener = () => { results += 1 }
        const unsubscribe = publisher.onPublishResult!(listener)

        publisher.publish({ kind: "data" })
        unsubscribe()
        publisher.onPublishResult!(listener)
        await pass(0)
        expect(results).toBe(0)

        publisher.publish({ kind: "data" })
        await pass(0)
        expect(results).toBe(1)
    })
})

/** A socket to the executor that the test opens, answers and drops by hand. */
class ManualSocket {
    static all: ManualSocket[] = []
    readyState = 0
    sent: { id: string; type: string }[] = []
    onopen: (() => void) | null = null
    onmessage: ((e: { data: string }) => void) | null = null
    onerror: unknown = null
    onclose: ((e: { code: number; reason: string }) => void) | null = null

    constructor() { ManualSocket.all.push(this) }
    send(data: string) { this.sent.push(JSON.parse(data)) }
    close() { this.readyState = 3 }
    open() { this.readyState = 1; this.onopen?.() }
    drop() { this.readyState = 3; this.onclose?.({ code: 1006, reason: "" }) }
    reply(message: object) { this.onmessage?.({ data: JSON.stringify(message) }) }
}

describe("a send waiting for the SDK's socket when its connection is discarded", () => {
    function sdk() {
        ManualSocket.all = []
        const api = new ApiClient("http://localhost:1", undefined, ManualSocket as unknown as new (url: string) => WebSocket)
        const proxy = new NeighbourhoodProxy(new NeighbourhoodClient("", undefined, api), "uuid", api)
        const channel = createTelepresenceChannel(proxy, did("alice"), "d")
        const socket = () => ManualSocket.all[ManualSocket.all.length - 1]
        const frames = (type: string) => ManualSocket.all.flatMap((each) => each.sent).filter((sent) => sent.type === type)
        return { api, channel, socket, frames }
    }
    const to = { agentId: `${did("bob")}#d` }

    it("is dropped when it is a resend", async () => {
        const { api, channel, socket, frames } = sdk()
        const connection = new AbortController()
        channel.publish({ kind: "description" }, to, { signal: connection.signal })
        socket().open()
        const [first] = frames("neighbourhood.sendBroadcast")
        socket().reply({ id: first.id, error: { code: 500, message: "queue full" } })
        await pass(0)
        socket().drop()
        // The resend comes due while there is no open socket, and waits for one.
        await pass(300)

        connection.abort()
        await pass(1_000)
        socket().open()
        await pass(0)

        expect(ManualSocket.all.length).toBeGreaterThan(1)
        expect(frames("neighbourhood.sendBroadcast")).toHaveLength(1)
        api.closeAll()
    })

    it("still goes out when it is the first send, as a reset's is", async () => {
        const { api, channel, socket, frames } = sdk()
        const connection = new AbortController()
        channel.publish({ kind: "reset" }, to, { signal: connection.signal })
        // As `rebuild` does: the connection goes at once.
        connection.abort()
        socket().open()
        await pass(0)

        expect(frames("neighbourhood.sendBroadcast")).toHaveLength(1)
        expect(frames("request.cancel")).toEqual([])
        api.closeAll()
    })
})

describe("a resend left over from a discarded connection", () => {
    const pair = { alice: "one", bob: "two" }

    /**
     * Both first offers are refused, and `replace` discards Alice's connection
     * between two resends of hers. Bob never saw it, so a later copy of its offer
     * would read to him as a connection newer than the one that works.
     */
    async function discarded(replace: (setup: Awaited<ReturnType<typeof call>>) => Promise<void>) {
        const network = new Network()
        network.refusing = true
        const setup = await call(network, pair)
        await pass(1_000)
        const first = setup.connection("alice").id
        expect(network.ofKind("description").length).toBeGreaterThan(2)

        const recoveries: unknown[] = []
        setup.meshes.get("bob")!.on("peer-recovery", (...args: unknown[]) => recoveries.push(args))
        await replace(setup)
        network.refusing = false
        await pass(500)
        expect(setup.connected()).toBe(2)

        const working = setup.connection("bob")
        const before = network.sent.length
        await pass(HANDSHAKE_GRACE_MS)

        expect(recoveries).toEqual([])
        expect(setup.connection("bob")).toBe(working)
        expect(setup.connected()).toBe(2)
        const stale = network.sent.slice(before).filter((sent) => sent.message.description?.sdp?.includes(` ${first} `))
        expect(stale).toEqual([])
        await setup.leave()
    }

    it("is not sent after a leave, and reports nothing to the mesh that joins on the same channel", async () => {
        let published = 0
        let reported = 0
        await discarded(async ({ channel, rejoin }) => {
            const alice = channel("alice")
            const publish = alice.publish
            alice.publish = (...args) => {
                published += 1
                publish(...args)
            }
            alice.onPublishResult!(() => { reported += 1 })
            await rejoin("alice")
        })
        expect(published).toBeGreaterThan(0)
        expect(reported).toBe(published)
    })

    it("is not sent after the pair was rebuilt in the same mesh, the reset included", async () => {
        await discarded(async ({ meshes }) => meshes.get("alice")!.reconnect(`${did("bob")}#d`))
    })
})
