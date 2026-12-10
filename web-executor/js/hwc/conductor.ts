// The conductor: the AD4M worker side of the HWC bridge. It owns the
// nested ribosome worker (hwc/ribosome-worker.ts), the SharedArrayBuffers
// the worker's sync proxies block on, the linker WebSocket (auth,
// per-cell agent registration, remote signals in/out) and the publish
// path that pushes a zome call's pending records onto the DHT.
//
// The web executor's makeHost reaches it through the `ad4m:host` holochain
// functions; language signals come back via languageHost.call
// (`handleHolochainSignal`).

import type { WebExecutorCore } from '../worker.ts'
import type { LanguageHost } from '../language-host.ts'
import { currentWorkerAssets } from '../worker-assets.ts'
import { languageAgentKey, coreOf, type LanguageAgentKey } from './keys.ts'
import {
    unpackHappBundle,
    unpackDnaBundle,
    createRuntimeManifest,
} from '@hwc/core/ad4m'
import {
    computeDnaHash,
    computeWasmHash,
    produceOpsFromRecord,
    serializeOpForLinker,
    WebSocketNetworkService,
} from '@hwc/core/ad4m'
import { decode, encode } from '@msgpack/msgpack'
import {
    decodeHashFromBase64,
    encodeHashToBase64,
    type AgentPubKey,
    type DnaHash,
} from '@holochain/client'

const isNode = typeof (globalThis as { process?: { versions?: { node?: string } } })
    .process?.versions?.node === 'string'

// ---------------------------------------------------------------------------
// Nested-worker port (worker_threads on Node, module Worker in the browser)
// ---------------------------------------------------------------------------

/**
 * What `configure` takes: the boot config's `holochain` object plus the
 * ribosome worker's resolved URL the caller hands over.
 */
export interface HwcConfigureOptions {
    /** The h2hc-linker's HTTP API. Absent: the chain stays local-only (no DHT). */
    linkerUrl?: string
    /** The linker's signal WebSocket; derived from `linkerUrl` when absent. */
    linkerWsUrl?: string
    /** The deployment's k2 bootstrap — informational for the zero-arc client (the linker consumes it). */
    bootstrapUrl?: string
    /** The bundled ribosome worker's URL, resolved by the caller's worker-assets. */
    ribosomeWorkerUrl?: string
}

interface WorkerPort {
    postMessage(message: unknown): void
    terminate(): void
    onMessage(handler: (message: any) => void): void
}

// `node:worker_threads` is imported dynamically so the browser bundle never
// resolves it (esbuild would fail on the builtin).
const nodeImport = (spec: string): Promise<any> =>
    new Function('spec', 'return import(spec)')(spec)

async function spawnRibosomeWorker(workerUrl?: string): Promise<WorkerPort> {
    if (isNode) {
        const { Worker } = await nodeImport('node:worker_threads')
        const worker = new Worker(new URL('./ribosome-worker.ts', import.meta.url))
        return {
            postMessage: (m) => worker.postMessage(m),
            terminate: () => void worker.terminate(),
            onMessage: (h) => worker.on('message', h),
        }
    }
    const url = workerUrl
        ? new URL(workerUrl)
        : currentWorkerAssets().url(
              'ribosome-worker.js',
              () => new URL('./ribosome-worker.js', import.meta.url),
          )
    const worker = new Worker(url, { type: 'module' })
    return {
        postMessage: (m) => worker.postMessage(m),
        terminate: () => worker.terminate(),
        onMessage: (h) => worker.addEventListener('message', (e) => h(e.data)),
    }
}

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

interface InstalledCell {
    appId: string
    dnaHash: DnaHash
    agentPubKey: AgentPubKey
    agent: LanguageAgentKey
    dnaManifest: ReturnType<typeof createRuntimeManifest>
    dnaWasm: Uint8Array
    languageAddress: string
}

interface PendingCall {
    resolve: (value: any) => void
    reject: (error: Error) => void
}

const NETWORK_RESULT_SIZE = 4 * 1024 * 1024
const SIGN_RESULT_SIZE = 1024

const b64 = (bytes: Uint8Array): string => btoa(String.fromCharCode(...bytes))
const fromB64 = (text: string): Uint8Array =>
    Uint8Array.from(atob(text), (c) => c.charCodeAt(0))

/**
 * One nested ribosome worker + linker connection per web executor.
 *
 * Usage: `configure({ linkerUrl })` once, then host calls flow:
 * registerDnas -> callZome -> signals/publish.
 */
export class HwcConductor {
    private worker: WorkerPort | null = null
    private nextId = 1
    private pending = new Map<number, PendingCall>()

    private networkSignalBuffer = new SharedArrayBuffer(8)
    private networkResultBuffer = new SharedArrayBuffer(NETWORK_RESULT_SIZE)
    private signSignalBuffer = new SharedArrayBuffer(8)
    private signResultBuffer = new SharedArrayBuffer(SIGN_RESULT_SIZE)

    private ws: WebSocketNetworkService | null = null
    private linkerUrl = ''
    private bootstrapUrl = ''
    private ribosomeWorkerUrl: string | undefined
    private sessionToken: string | null = null

    private cells = new Map<string, InstalledCell>() // appId `${lang}-${nick}` -> cell
    private cellsByWireKey = new Map<string, InstalledCell>() // `${dnaB64}:${agentB64}` -> cell
    // b64 of the pubkey's 32-byte core -> key: both sign paths (the ribosome's
    // signSync and the linker's sign_agent_info callback) arrive in this form.
    private keys = new Map<string, LanguageAgentKey>()
    private wasmSent = new Set<string>() // dnaHash b64 already pushed to the worker
    private startPromise: Promise<void> | null = null

    private core: WebExecutorCore
    private languageHost: LanguageHost

    constructor(core: WebExecutorCore, languageHost: LanguageHost) {
        this.core = core
        this.languageHost = languageHost
    }

    // -----------------------------------------------------------------------
    // lifecycle
    // -----------------------------------------------------------------------

    private ensureStarted(): Promise<void> {
        this.startPromise ??= this.start()
        return this.startPromise
    }

    private async start(): Promise<void> {
        const worker = await spawnRibosomeWorker(this.ribosomeWorkerUrl)
        this.worker = worker
        worker.onMessage((message) => this.handleWorkerMessage(message))
        await this.request('INIT', {
            networkSignalBuffer: this.networkSignalBuffer,
            networkResultBuffer: this.networkResultBuffer,
            signSignalBuffer: this.signSignalBuffer,
            signResultBuffer: this.signResultBuffer,
        })
    }

    /**
     * Enable the bridge, and point it at an h2hc-linker when `linkerUrl` is
     * given — without one the chain stays local-only (publishes are dropped).
     * Idempotent: a later call re-points a live conductor.
     */
    async configure(opts: HwcConfigureOptions = {}) {
        this.ribosomeWorkerUrl = opts.ribosomeWorkerUrl ?? this.ribosomeWorkerUrl
        this.bootstrapUrl = opts.bootstrapUrl ?? this.bootstrapUrl
        await this.ensureStarted()
        this.linkerUrl = opts.linkerUrl ?? ''
        if (!this.linkerUrl) return
        const wsUrl = opts.linkerWsUrl ?? this.linkerUrl.replace(/^http/, 'ws') + '/ws'
        const ws = new WebSocketNetworkService({ linkerWsUrl: wsUrl })
        ws.onSignal((signal) => void this.deliverRemoteSignal(signal))
        ws.onSign(async ({ agent_pubkey, message }) => {
            const key = this.keys.get(b64(coreOf(agent_pubkey)))
            if (!key) throw new Error('sign request for unknown agent')
            return key.sign(message)
        })
        ws.onSessionToken((token) => {
            this.sessionToken = token
            void this.request('CONFIGURE_NETWORK', {
                linkerUrl: this.linkerUrl,
                bootstrapUrl: this.bootstrapUrl,
                sessionToken: token,
            })
        })
        // auth_ok carries an empty token when the linker runs without auth:
        // the worker still needs the linkerUrl, so configure on connect too.
        ws.onStateChange((state) => {
            if (state === 'connected' && !this.sessionToken) {
                void this.request('CONFIGURE_NETWORK', {
                    linkerUrl: this.linkerUrl,
                    bootstrapUrl: this.bootstrapUrl,
                    sessionToken: '',
                })
            }
        })
        this.ws?.disconnect()
        this.ws = ws
        ws.connect()
    }

    // -----------------------------------------------------------------------
    // worker message pump
    // -----------------------------------------------------------------------

    private request(type: string, payload: unknown): Promise<any> {
        const id = this.nextId++
        return new Promise((resolve, reject) => {
            this.pending.set(id, { resolve, reject })
            this.worker!.postMessage({ id, type, payload })
        })
    }

    private handleWorkerMessage(message: any) {
        if (message?.type === 'RESULT') {
            const call = this.pending.get(message.id)
            if (call) {
                this.pending.delete(message.id)
                if ('error' in message && message.error !== undefined) {
                    call.reject(new Error(message.error))
                } else {
                    call.resolve(message.result)
                }
            }
            return
        }
        switch (message?.type) {
            case 'NETWORK_REQUEST':
                void this.serveNetworkRequest(message)
                break
            case 'SIGN_REQUEST':
                this.serveSignRequest(message)
                break
            case 'SEND_REMOTE_SIGNALS':
                this.ws?.sendRemoteSignals(
                    encodeHashToBase64(new Uint8Array(message.dnaHash) as DnaHash),
                    message.signals,
                )
                break
        }
    }

    // The ribosome worker's sync proxy asks for an HTTP fetch; we do it
    // async here and post the answer into the result SAB, then notify.
    private async serveNetworkRequest(request: {
        method: string
        url: string
        headers?: Record<string, string>
        body?: number[]
    }) {
        const view = new DataView(this.networkResultBuffer)
        const bodyView = new Uint8Array(this.networkResultBuffer, 8)
        let status = 0
        let body = new Uint8Array(0)
        try {
            const response = await fetch(request.url, {
                method: request.method,
                headers: {
                    ...(request.headers ?? {}),
                    ...(this.sessionToken
                        ? { Authorization: `Bearer ${this.sessionToken}` }
                        : {}),
                },
                body: request.body ? new Uint8Array(request.body) : undefined,
            })
            status = response.status
            body = new Uint8Array(await response.arrayBuffer())
        } catch (error) {
            status = 0
            body = new TextEncoder().encode(String((error as Error)?.message ?? error))
        }
        if (body.length > bodyView.length) {
            body = body.slice(0, bodyView.length)
        }
        view.setInt32(0, status, true)
        view.setInt32(4, body.length, true)
        bodyView.set(body)
        const signal = new Int32Array(this.networkSignalBuffer)
        Atomics.store(signal, 0, 1)
        Atomics.notify(signal, 0)
    }

    private serveSignRequest(request: { pub_key: number[]; data: number[] }) {
        const resultView = new Uint8Array(this.signResultBuffer)
        const dv = new DataView(this.signResultBuffer)
        try {
            // The ribosome passes the 32-byte core of the pubkey.
            const key = this.keys.get(b64(new Uint8Array(request.pub_key)))
            if (!key) throw new Error('no key for requested pubkey')
            const signature = key.sign(new Uint8Array(request.data))
            resultView[0] = 1
            dv.setInt32(1, 64, true)
            resultView.set(signature, 5)
        } catch (error) {
            const msg = new TextEncoder().encode(String((error as Error)?.message ?? error))
            resultView[0] = 0
            dv.setInt32(1, msg.length, true)
            resultView.set(msg, 5)
        }
        const signal = new Int32Array(this.signSignalBuffer)
        Atomics.store(signal, 0, 1)
        Atomics.notify(signal, 0)
    }

    // -----------------------------------------------------------------------
    // app management
    // -----------------------------------------------------------------------

    private async agentFor(languageAddress: string, nick: string): Promise<LanguageAgentKey> {
        const key = await languageAgentKey(
            (msg) => this.core.host_agent_sign_string_hex(msg),
            languageAddress,
            nick,
        )
        this.keys.set(b64(coreOf(key.agentPubKey)), key)
        return key
    }

    /**
     * `holochainRegisterDnas` — the bundle is the base64 .happ the language
     * baked in. One DNA per nick; the app id follows native's
     * `${languageAddress}-${nick}` convention.
     */
    async registerDnas(languageAddress: string, dnas: { nick: string; bundle: string }[]) {
        await this.ensureStarted()
        for (const { nick, bundle } of dnas) {
            const appId = `${languageAddress}-${nick}`
            if (this.cells.has(appId)) continue
            const agent = await this.agentFor(languageAddress, nick)

            const happ = unpackHappBundle(fromB64(bundle))
            const role = happ.manifest.roles[0]
            const dnaBytes = happ.resources.get(role.dna.path)
            if (!dnaBytes) throw new Error(`bundle missing DNA resource ${role.dna.path}`)
            const dnaBundle = unpackDnaBundle(dnaBytes)
            const manifest = createRuntimeManifest(dnaBundle.manifest, dnaBundle.resources)

            const dnaHash = computeDnaHash(
                {
                    network_seed: manifest.network_seed ?? '',
                    properties: encode(manifest.properties ?? {}),
                },
                manifest.integrity_zomes.map((z) => ({
                    name: z.name,
                    wasmHash: computeWasmHash(z.wasm!),
                    dependencies: z.dependencies,
                })),
            )

            const cell: InstalledCell = {
                appId,
                dnaHash,
                agentPubKey: agent.agentPubKey,
                agent,
                dnaManifest: manifest,
                // callZome's fallback wasm when the manifest misses the zome
                dnaWasm: manifest.coordinator_zomes.find((z) => z.wasm)?.wasm
                    ?? manifest.integrity_zomes.find((z) => z.wasm)?.wasm
                    ?? new Uint8Array(0),
                languageAddress,
            }
            this.cells.set(appId, cell)
            this.cellsByWireKey.set(
                `${encodeHashToBase64(dnaHash)}:${encodeHashToBase64(agent.agentPubKey)}`,
                cell,
            )

            this.ws?.registerAgent(
                encodeHashToBase64(dnaHash),
                encodeHashToBase64(agent.agentPubKey),
            )
        }
    }

    /**
     * `holochainCall` — one zome call. Payloads go through msgpack ExternIO
     * like the native bridge; results come back decoded.
     */
    async callZome(
        languageAddress: string,
        nick: string,
        zome: string,
        fn: string,
        args: unknown,
    ): Promise<unknown> {
        await this.ensureStarted()
        const cell = this.cells.get(`${languageAddress}-${nick}`)
        if (!cell) throw new Error(`no DNA registered under nick "${nick}"`)

        return this.callZomeBytes(
            cell,
            zome,
            fn,
            new Uint8Array(encode(args ?? null)),
            cell.agentPubKey,
        )
    }

    /** CALL_ZOME with an already-serialized ExternIO payload. */
    private async callZomeBytes(
        cell: InstalledCell,
        zome: string,
        fn: string,
        payloadBytes: Uint8Array,
        provenance: Uint8Array,
    ): Promise<unknown> {
        const dnaKey = encodeHashToBase64(cell.dnaHash)
        const sendWasm = !this.wasmSent.has(dnaKey)
        const response = await this.request('CALL_ZOME', {
            // ~1.3 MB — only the first call for a DNA carries the WASM
            dnaWasm: sendWasm ? Array.from(cell.dnaWasm) : [],
            cellId: [Array.from(cell.dnaHash), Array.from(cell.agentPubKey)],
            zome,
            fn,
            payloadBytes: Array.from(payloadBytes),
            provenance: Array.from(provenance),
            dnaManifest: cell.dnaManifest,
        })

        this.wasmSent.add(dnaKey)
        if (response.pendingRecords?.length) {
            void this.publishRecords(cell, response.pendingRecords).catch((error) =>
                console.warn(`[hwc] publish failed:`, error),
            )
        }
        if (response.signals?.length) {
            void this.deliverSignals(cell, response.signals)
        }
        return response.result
    }

    /** `holochainAppInfo` — what the native delegate returns. */
    async appInfo(languageAddress: string, nick: string) {
        const cell = this.cells.get(`${languageAddress}-${nick}`)
        if (!cell) return null
        return {
            installed_app_id: cell.appId,
            cell_info: {
                provisioned: {
                    cell_id: [cell.dnaHash, cell.agentPubKey],
                    name: nick,
                },
            },
            agent_pub_key: cell.agentPubKey,
        }
    }

    // -----------------------------------------------------------------------
    // signals + publish
    // -----------------------------------------------------------------------

    /** App signals emitted by the zome during a call -> the language. */
    private async deliverSignals(cell: InstalledCell, signals: any[]) {
        for (const signal of signals) {
            const payload =
                signal.signal instanceof Uint8Array ? decode(signal.signal) : signal.signal
            const [dnaHashRaw, agentPubKeyRaw] = signal.cell_id ?? [
                cell.dnaHash,
                cell.agentPubKey,
            ]
            await this.languageHost.call(
                cell.languageAddress,
                'handleHolochainSignal',
                JSON.stringify([
                    {
                        cell_id: [Array.from(dnaHashRaw), Array.from(agentPubKeyRaw)],
                        zome_name: signal.zome_name ?? '',
                        payload,
                    },
                ]),
            ).catch((error) =>
                console.warn(
                    `[hwc] signal delivery to ${cell.languageAddress} failed:`,
                    error,
                ),
            )
        }
    }

    /** A remote signal from the linker -> the owning language. */
    private async deliverRemoteSignal(signal: {
        dna_hash: string
        to_agent: string
        zome_name: string
        signal: Uint8Array
    }) {
        const cell = this.cellsByWireKey.get(`${signal.dna_hash}:${signal.to_agent}`)
        if (!cell) {
            console.warn(`[hwc] remote signal for unknown cell ${signal.to_agent}`)
            return
        }

        // The linker's `signal` is the serialized ZomeCallParams a conductor
        // would hand to handle_call_remote: unwrap it and run the zome's
        // recv_remote_signal extern so its routing/decoding runs and the app
        // signal arrives through the normal emit path.
        let zomeName = signal.zome_name
        let provenance: Uint8Array = cell.agentPubKey
        let innerPayload: Uint8Array = signal.signal
        try {
            const params = decode(signal.signal) as {
                zome_name?: string
                provenance?: Uint8Array
                payload?: Uint8Array
            }
            zomeName = params.zome_name || zomeName
            if (params.provenance) provenance = new Uint8Array(params.provenance)
            if (params.payload) innerPayload = new Uint8Array(params.payload)
        } catch {
            // not ZomeCallParams — deliver the raw payload
        }

        await this.callZomeBytes(cell, zomeName, 'recv_remote_signal', innerPayload, provenance)
            .catch((error) =>
                console.warn(`[hwc] recv_remote_signal failed:`, error),
            )
    }

    /** Publish a call's pending records as signed DhtOps. */
    private async publishRecords(cell: InstalledCell, transported: any[]) {
        if (!this.linkerUrl) {
            // Offline (no configure()): the chain stays local-only.
            console.warn(`[hwc] dropping ${transported.length} pending records (no linker)`)
            return
        }
        const dnaB64 = encodeHashToBase64(cell.dnaHash)
        const ops: { op_data: string; signature: string }[] = []
        for (const record of transported) {
            const restored = {
                signed_action: {
                    hashed: {
                        content: record.signed_action.hashed.content,
                        hash: new Uint8Array(record.signed_action.hashed.hash),
                    },
                    signature: new Uint8Array(record.signed_action.signature),
                },
                entry: this.restoreEntry(record.entry),
            }
            // Private entries stay off the DHT: the published ops derive from
            // a Hidden view of the record — CreateEntry is skipped and the
            // entry-bearing ops carry OpEntry::Hidden, as real Holochain does
            // (produce_ops_from_record on RecordEntry::Hidden).
            const et = (restored.signed_action.hashed.content as any)?.data?.entry_type
            const isPrivate =
                et === 'CapClaim' ||
                et === 'CapGrant' ||
                (et && typeof et === 'object' && et.App?.visibility === 'Private')
            if (isPrivate) {
                restored.entry = 'Hidden'
            }
            for (const op of produceOpsFromRecord(restored as any)) {
                ops.push({
                    op_data: b64(serializeOpForLinker(op)),
                    signature: b64(op.signedAction.signature),
                })
            }
        }
        if (ops.length === 0) return
        // The linker stores ops locally but only pushes them to covering k2
        // peers; when none exist yet ("No peers available - retry needed") the
        // client must re-POST. Retry while ops remain queued-but-unpublished.
        for (let attempt = 0; ; attempt++) {
            const response = await fetch(`${this.linkerUrl}/dht/${dnaB64}/publish`, {
                method: 'POST',
                headers: {
                    'Content-Type': 'application/json',
                    ...(this.sessionToken
                        ? { Authorization: `Bearer ${this.sessionToken}` }
                        : {}),
                },
                body: JSON.stringify({ ops }),
            })
            if (!response.ok) {
                console.warn(`[hwc] publish failed: ${response.status} ${await response.text()}`)
                return
            }
            const result = await response.json().catch(() => null)
            if (!result || result.success || result.published >= result.queued || attempt >= 45) {
                if (result && !result.success) {
                    console.warn(
                        `[hwc] publish incomplete after ${attempt + 1} tries: ` +
                            `queued=${result.queued} published=${result.published} failed=${result.failed}`,
                    )
                }
                return
            }
            await new Promise((r) => setTimeout(r, 2000))
        }
    }

    private restoreEntry(entry: any): any {
        if (!entry) return 'NA'
        if (typeof entry === 'string') return entry
        if ('Present' in entry) {
            const present = entry.Present
            return {
                Present: {
                    entry_type: present.entry_type,
                    entry:
                        present.entry instanceof Uint8Array
                            ? present.entry
                            : Array.isArray(present.entry)
                              ? new Uint8Array(present.entry)
                              : present.entry, // CapGrant/CapClaim: decoded map
                },
            }
        }
        const variant = Object.keys(entry)[0]
        return variant // 'NA' | 'Hidden' | 'NotStored'
    }
}

let current: HwcConductor | null = null

/** The worker's one conductor, bound at first use. */
export function getConductor(core: WebExecutorCore, languageHost: LanguageHost): HwcConductor {
    current ??= new HwcConductor(core, languageHost)
    return current
}
