// The nested worker that runs the HWC ribosome: WASM + the
// in-memory source-chain storage in one thread, so zome host functions
// get synchronous answers. Network I/O and signing cannot be sync here,
// so the proxies block on `Atomics.wait` over SharedArrayBuffers while
// the parent worker (hwc/conductor.ts) services them: `fetch` for
// `NETWORK_REQUEST`, the AD4M wallet-derived keypair for `SIGN_REQUEST`.
// `SEND_REMOTE_SIGNALS` is fire-and-forget to the linker's WebSocket.
//
// Runs under Node's worker_threads in tests and as a module Worker in
// the browser bundle — the port shim below covers the two APIs. There
// is no Firefox/no-SAB mode: without SharedArrayBuffer the conductor
// refuses to start (it needs crossOriginIsolated in a browser).

import { callZome, type ZomeCallRequest } from '@hwc/core/ad4m'
import { setStorageProvider } from '@hwc/core/ad4m'
import {
    setNetworkService,
    NetworkError,
    isNetworkError,
    type AgentActivityResponse,
    type MustGetAgentActivityResponse,
    type NetworkEntry,
    type NetworkLink,
    type NetworkRecord,
    type NetworkService,
} from '@hwc/core/ad4m'
import { setLairClient } from '@hwc/core/ad4m'
import type {
    Ed25519PubKey,
    Ed25519Signature,
    ILairClient,
} from '@holo-host/lair'
import { isEntryAction } from '@hwc/core/ad4m'
import type {
    ActionHash,
    AgentPubKey,
    AnyDhtHash,
    DnaHash,
} from '@holochain/client'
import { encodeHashToBase64 } from '@holochain/client'
import { encode as msgpackEncode } from '@msgpack/msgpack'
import { toUint8Array } from '@hwc/core/ad4m'
import { MemoryStorage } from './memory-storage.ts'

// ---------------------------------------------------------------------------
// worker_threads <-> DOM Worker port shim
// ---------------------------------------------------------------------------

interface Port {
    postMessage(message: unknown): void
    onmessage: ((event: { data: unknown }) => void) | null
}

let port: Port
if (typeof (globalThis as { postMessage?: unknown }).postMessage === 'function') {
    port = globalThis as unknown as Port
} else {
    // Node worker_threads: parentPort carries the channel. The specifier is
    // hidden from the bundler — `new Function` like in conductor.ts — so the
    // browser bundle never tries to resolve a Node builtin.
    const { parentPort } = (await new Function('spec', 'return import(spec)')(
        'node:worker_threads',
    )) as { parentPort: { postMessage(m: unknown): void; on(e: string, h: (d: unknown) => void): void } | null }
    if (!parentPort) throw new Error('ribosome-worker started with no message port')
    port = {
        postMessage: (message) => parentPort.postMessage(message),
        set onmessage(handler) {
            parentPort.on('message', (data) => handler?.({ data }))
        },
        get onmessage() {
            return null
        },
    }
}

// ---------------------------------------------------------------------------
// SharedArrayBuffer plumbing (Chrome/Node mode only)
// ---------------------------------------------------------------------------

let networkSignalView: Int32Array | null = null
let networkResultBuffer: SharedArrayBuffer | null = null
let signSignalView: Int32Array | null = null
let signResultBuffer: SharedArrayBuffer | null = null

let linkerUrl = ''
// The deployment's k2 bootstrap URL, carried from the boot config: the
// zero-arc client does not consume it today (the linker does the k2 work)
// but it is part of the configured deployment addresses.
let bootstrapUrl = ''
let sessionToken: string | null = null

// Zome WASM is ~1.3 MB: the parent sends it once per DNA, keyed by the DNA
// hash's base64, then omits it on later calls for the same cell.
const wasmCache = new Map<string, Uint8Array>()

function getWasmCacheKey(dnaHash: DnaHash | number[]): string {
    const bytes = Array.isArray(dnaHash) ? dnaHash : Array.from(dnaHash)
    return btoa(String.fromCharCode(...bytes))
}

const storage = new MemoryStorage()

/**
 * Signing goes to the parent worker: the AD4M wallet-derived keypair lives
 * there (hwc/keys.ts) — this worker holds no private keys.
 */
class ProxyLairClient implements ILairClient {
    private preloadedKeys = new Set<string>()

    private keyToString(key: Uint8Array): string {
        return btoa(String.fromCharCode(...key))
    }

    async newSeed(): Promise<never> {
        throw new Error('ProxyLairClient does not hold seeds')
    }

    async getEntry(): Promise<never> {
        throw new Error('ProxyLairClient does not hold seeds')
    }

    async listEntries(): Promise<never> {
        throw new Error('ProxyLairClient does not hold seeds')
    }

    async signByPubKey(pub_key: Ed25519PubKey, data: Uint8Array): Promise<Ed25519Signature> {
        return this.signSync(pub_key, data)
    }

    async preloadKeyForSync(pub_key: Ed25519PubKey): Promise<void> {
        this.preloadedKeys.add(this.keyToString(pub_key))
    }

    signSync(pub_key: Ed25519PubKey, data: Uint8Array): Ed25519Signature {
        if (!signSignalView || !signResultBuffer) {
            throw new Error('sign buffers not initialized')
        }
        Atomics.store(signSignalView, 0, 0)
        port.postMessage({
            type: 'SIGN_REQUEST',
            pub_key: Array.from(pub_key),
            data: Array.from(data),
        })
        const waitResult = Atomics.wait(signSignalView, 0, 0, 30000)
        if (waitResult === 'timed-out') {
            throw new Error('signing request timed out')
        }
        const resultView = new Uint8Array(signResultBuffer)
        const dv = new DataView(signResultBuffer)
        const dataLength = dv.getInt32(1, true)
        if (resultView[0] !== 1) {
            // Copy out of the SAB before decoding (TextDecoder rejects SAB views in Chrome)
            const errorBytes = new Uint8Array(new Uint8Array(signResultBuffer, 5, dataLength))
            const errorMsg = new TextDecoder().decode(errorBytes)
            throw new Error(`signing failed: ${errorMsg}`)
        }
        return new Uint8Array(new Uint8Array(signResultBuffer, 5, 64)) as Ed25519Signature
    }

    hasPreloadedKey(pub_key: Ed25519PubKey): boolean {
        return this.preloadedKeys.has(this.keyToString(pub_key))
    }

    clearPreloadedKey(pub_key: Ed25519PubKey): void {
        this.preloadedKeys.delete(this.keyToString(pub_key))
    }

    clearAllPreloadedKeys(): void {
        this.preloadedKeys.clear()
    }

    async deriveSeed(): Promise<never> {
        throw new Error('ProxyLairClient does not support deriveSeed')
    }
    async cryptoBoxByPubKey(): Promise<never> {
        throw new Error('ProxyLairClient does not support cryptoBoxByPubKey')
    }
    async cryptoBoxOpenByPubKey(): Promise<never> {
        throw new Error('ProxyLairClient does not support cryptoBoxOpenByPubKey')
    }
    async secretBoxByTag(): Promise<never> {
        throw new Error('ProxyLairClient does not support secretBoxByTag')
    }
    async secretBoxOpenByTag(): Promise<never> {
        throw new Error('ProxyLairClient does not support secretBoxOpenByTag')
    }
    async exportSeedByTag(): Promise<never> {
        throw new Error('ProxyLairClient does not support exportSeedByTag')
    }
    async importSeed(): Promise<never> {
        throw new Error('ProxyLairClient does not support importSeed')
    }
    async exportSeedAsMnemonic(): Promise<never> {
        throw new Error('ProxyLairClient does not support exportSeedAsMnemonic')
    }
    async importSeedFromMnemonic(): Promise<never> {
        throw new Error('ProxyLairClient does not support importSeedFromMnemonic')
    }
    async deleteEntry(): Promise<never> {
        throw new Error('ProxyLairClient does not support deleteEntry')
    }
}

const proxyLairClient = new ProxyLairClient()

/**
 * Network goes to the parent worker's `fetch`: this worker posts
 * `NETWORK_REQUEST`, blocks on the signal SAB, and reads status+body out
 * of the result SAB ([i32 status][i32 length][body]).
 */
class ProxyNetworkService implements NetworkService {
    private nextRequestId = 1

    fetchSync(
        method: string,
        url: string,
        headers?: Record<string, string>,
        body?: Uint8Array,
    ): { status: number; body: Uint8Array } {
        if (!networkSignalView || !networkResultBuffer) {
            throw new Error('network buffers not initialized')
        }
        const requestId = this.nextRequestId++
        Atomics.store(networkSignalView, 0, 0)
        port.postMessage({
            type: 'NETWORK_REQUEST',
            id: requestId,
            method,
            url,
            headers,
            body: body ? Array.from(body) : undefined,
        })
        const waitResult = Atomics.wait(networkSignalView, 0, 0, 30000)
        if (waitResult === 'timed-out') {
            throw new Error('network request timed out')
        }
        const dv = new DataView(networkResultBuffer)
        const status = dv.getInt32(0, true)
        const bodyLength = dv.getInt32(4, true)
        return {
            status,
            body: new Uint8Array(new Uint8Array(networkResultBuffer, 8, bodyLength)),
        }
    }

    private getDnaHashB64(dnaHash: DnaHash): string {
        return encodeHashToBase64(dnaHash)
    }

    private toHolochainBase64(bytes: Uint8Array): string {
        return encodeHashToBase64(bytes)
    }

    private buildRecordUrl(dnaHash: DnaHash, hash: AnyDhtHash): string {
        return `${linkerUrl}/dht/${this.getDnaHashB64(dnaHash)}/record/${this.toHolochainBase64(hash)}`
    }

    private buildDetailsUrl(dnaHash: DnaHash, hash: AnyDhtHash): string {
        return `${linkerUrl}/dht/${this.getDnaHashB64(dnaHash)}/details/${this.toHolochainBase64(hash)}`
    }

    private buildLinksUrl(
        dnaHash: DnaHash,
        baseAddress: AnyDhtHash,
        linkType?: number,
        zomeIndex?: number,
    ): string {
        const params = new URLSearchParams()
        params.set('base', this.toHolochainBase64(baseAddress))
        if (linkType !== undefined) params.set('type', linkType.toString())
        if (zomeIndex !== undefined) params.set('zome_index', zomeIndex.toString())
        return `${linkerUrl}/dht/${this.getDnaHashB64(dnaHash)}/links?${params.toString()}`
    }

    private buildCountLinksUrl(
        dnaHash: DnaHash,
        baseAddress: AnyDhtHash,
        linkType?: number,
        zomeIndex?: number,
    ): string {
        const params = new URLSearchParams()
        params.set('base', this.toHolochainBase64(baseAddress))
        if (linkType !== undefined) params.set('type', linkType.toString())
        if (zomeIndex !== undefined) params.set('zome_index', zomeIndex.toString())
        return `${linkerUrl}/dht/${this.getDnaHashB64(dnaHash)}/count_links?${params.toString()}`
    }

    private normalizeByteArrays(data: any): any {
        if (data === null || data === undefined) return data
        if (data instanceof Uint8Array) return data
        if (Array.isArray(data)) {
            if (data.length > 0 && data.every((v) => typeof v === 'number' && v >= 0 && v <= 255)) {
                return new Uint8Array(data)
            }
            return data.map((item) => this.normalizeByteArrays(item))
        }
        if (typeof data === 'object') {
            const result: any = {}
            for (const [key, value] of Object.entries(data)) {
                result[key] = this.normalizeByteArrays(value)
            }
            return result
        }
        return data
    }

    private parseRecordResponse(responseText: string): NetworkRecord | null {
        try {
            const data = JSON.parse(responseText)
            if (!data || !data.signed_action) return null
            return {
                signed_action: this.normalizeByteArrays(data.signed_action),
                entry: this.parseEntry(data.entry),
            }
        } catch (error) {
            console.error('[RibosomeWorker] record response parse failed:', error)
            return null
        }
    }

    private parseEntry(data: unknown): NetworkEntry {
        if (!data || data === 'NA' || data === 'NotApplicable') return 'NA'
        if (data === 'Hidden') return 'Hidden'
        if (data === 'NotStored') return 'NotStored'
        const record = data as Record<string, unknown>
        if (record.Present !== undefined) {
            return { Present: this.normalizeByteArrays(record.Present) }
        }
        return { Present: this.normalizeByteArrays(data) }
    }

    private parseLinksResponse(responseText: string, baseAddress?: AnyDhtHash): NetworkLink[] {
        try {
            const data = JSON.parse(responseText)
            // WireLinkOps (direct kitsune2 mode): {creates: [...], deletes: [...]}
            if (data && typeof data === 'object' && 'creates' in data && Array.isArray(data.creates)) {
                return this.parseWireLinkOps(data, baseAddress)
            }
            if (!Array.isArray(data)) return []
            return data.map((link: any) => ({
                create_link_hash: this.normalizeByteArrays(link.create_link_hash),
                base: this.normalizeByteArrays(link.base),
                target: this.normalizeByteArrays(link.target),
                zome_index: link.zome_index,
                link_type: link.link_type,
                tag: link.tag ? this.normalizeByteArrays(link.tag) : new Uint8Array(0),
                timestamp: link.timestamp,
                author: this.normalizeByteArrays(link.author),
            }))
        } catch (error) {
            console.error('[RibosomeWorker] links response parse failed:', error)
            return []
        }
    }

    private parseWireLinkOps(
        wireOps: { creates: any[]; deletes?: any[] },
        baseAddress?: AnyDhtHash,
    ): NetworkLink[] {
        if (!wireOps.creates || wireOps.creates.length === 0) return []
        return wireOps.creates.map((create: any) => {
            const author = this.normalizeByteArrays(create.author)
            const target = this.normalizeByteArrays(create.target_address)
            const tag = create.tag ? this.normalizeByteArrays(create.tag) : new Uint8Array(0)
            const prevAction = this.normalizeByteArrays(create.prev_action)
            const createLinkHash = this.computeCreateLinkHash(prevAction, create.action_seq)
            const base = baseAddress || new Uint8Array(39)
            return {
                create_link_hash: createLinkHash,
                base,
                target,
                zome_index:
                    typeof create.zome_index === 'number'
                        ? create.zome_index
                        : create.zome_index?.value || 0,
                link_type:
                    typeof create.link_type === 'number'
                        ? create.link_type
                        : create.link_type?.value || 0,
                tag,
                timestamp: create.timestamp,
                author,
            }
        })
    }

    private computeCreateLinkHash(prevAction: ActionHash, actionSeq: number): ActionHash {
        const hash = new Uint8Array(39)
        hash[0] = 132
        hash[1] = 41
        hash[2] = 36
        const coreStart = prevAction.length === 39 ? 3 : 0
        const coreBytes = prevAction.slice(coreStart, coreStart + 32)
        hash.set(coreBytes, 3)
        hash[3] ^= (actionSeq >> 24) & 0xff
        hash[4] ^= (actionSeq >> 16) & 0xff
        hash[5] ^= (actionSeq >> 8) & 0xff
        hash[6] ^= actionSeq & 0xff
        if (prevAction.length >= 39) {
            hash.set(prevAction.slice(35, 39), 35)
        }
        return hash
    }

    getRecordSync(dnaHash: DnaHash, hash: AnyDhtHash): NetworkRecord | null {
        if (!linkerUrl) return null
        const url = this.buildRecordUrl(dnaHash, hash)
        try {
            const response = this.fetchSync('GET', url, { Accept: 'application/json' })
            if (response.status === 200) {
                return this.parseRecordResponse(new TextDecoder().decode(response.body))
            }
            if (response.status === 404) return null
            if (response.status >= 500) {
                throw new NetworkError(response.status, `linker server error: HTTP ${response.status}`)
            }
            console.warn(`[RibosomeWorker] unexpected HTTP ${response.status}, treating as not found`)
            return null
        } catch (error) {
            if (isNetworkError(error)) throw error
            console.error('[RibosomeWorker] record request failed:', error)
            return null
        }
    }

    getLinksSync(
        dnaHash: DnaHash,
        baseAddress: AnyDhtHash,
        linkType?: number,
        zomeIndex?: number,
    ): NetworkLink[] {
        if (!linkerUrl) return []
        const url = this.buildLinksUrl(dnaHash, baseAddress, linkType, zomeIndex)
        try {
            const response = this.fetchSync('GET', url, { Accept: 'application/json' })
            if (response.status === 200) {
                return this.parseLinksResponse(new TextDecoder().decode(response.body), baseAddress)
            }
            if (response.status === 404) return []
            if (response.status >= 500) {
                throw new NetworkError(response.status, `linker server error: HTTP ${response.status}`)
            }
            console.warn(`[RibosomeWorker] unexpected HTTP ${response.status}, treating as not found`)
            return []
        } catch (error) {
            if (isNetworkError(error)) throw error
            console.error('[RibosomeWorker] links request failed:', error)
            return []
        }
    }

    getDetailsSync(dnaHash: DnaHash, hash: AnyDhtHash): any | null {
        if (!linkerUrl) return null
        const url = this.buildDetailsUrl(dnaHash, hash)
        try {
            const response = this.fetchSync('GET', url, { Accept: 'application/json' })
            if (response.status === 200) {
                return this.normalizeByteArrays(JSON.parse(new TextDecoder().decode(response.body)))
            }
            if (response.status === 404) return null
            if (response.status >= 500) {
                throw new NetworkError(response.status, `linker server error: HTTP ${response.status}`)
            }
            console.warn(`[RibosomeWorker] unexpected HTTP ${response.status}, treating as not found`)
            return null
        } catch (error) {
            if (isNetworkError(error)) throw error
            console.error('[RibosomeWorker] details request failed:', error)
            return null
        }
    }

    countLinksSync(
        dnaHash: DnaHash,
        baseAddress: AnyDhtHash,
        linkType?: number,
        zomeIndex?: number,
    ): number {
        if (!linkerUrl) return 0
        const url = this.buildCountLinksUrl(dnaHash, baseAddress, linkType, zomeIndex)
        try {
            const response = this.fetchSync('GET', url, { Accept: 'application/json' })
            if (response.status === 200) {
                const count = JSON.parse(new TextDecoder().decode(response.body))
                // CountLinksResponse: Vec<ActionHash> in kitsune mode, number in conductor mode
                return Array.isArray(count) ? count.length : typeof count === 'number' ? count : 0
            }
            if (response.status === 404) return 0
            if (response.status >= 500) {
                throw new NetworkError(response.status, `linker server error: HTTP ${response.status}`)
            }
            console.warn(`[RibosomeWorker] unexpected HTTP ${response.status}, treating as not found`)
            return 0
        } catch (error) {
            if (isNetworkError(error)) throw error
            console.error('[RibosomeWorker] count_links request failed:', error)
            return 0
        }
    }

    getAgentActivitySync(
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
        activityRequest: 'status' | 'full',
    ): AgentActivityResponse | null {
        if (!linkerUrl) return null
        const url = `${linkerUrl}/dht/${this.getDnaHashB64(dnaHash)}/agent_activity/${this.toHolochainBase64(agentPubKey)}?request=${activityRequest}`
        try {
            const response = this.fetchSync('GET', url, { Accept: 'application/json' })
            if (response.status === 200) {
                const data = JSON.parse(new TextDecoder().decode(response.body))
                return data ? (this.normalizeByteArrays(data) as AgentActivityResponse) : null
            }
            if (response.status === 404) return null
            if (response.status >= 500) {
                throw new NetworkError(response.status, `linker server error: HTTP ${response.status}`)
            }
            console.warn(`[RibosomeWorker] unexpected HTTP ${response.status}, treating as not found`)
            return null
        } catch (error) {
            if (isNetworkError(error)) throw error
            console.error('[RibosomeWorker] agent_activity request failed:', error)
            return null
        }
    }

    mustGetAgentActivitySync(
        dnaHash: DnaHash,
        agent: AgentPubKey,
        chainTop: ActionHash,
        includeCachedEntries: boolean,
    ): MustGetAgentActivityResponse | null {
        if (!linkerUrl) return null
        const url = `${linkerUrl}/dht/${this.getDnaHashB64(dnaHash)}/must_get_agent_activity`
        const body = JSON.stringify({
            agent: Array.from(agent),
            chain_top: Array.from(chainTop),
            include_cached_entries: includeCachedEntries,
        })
        try {
            const response = this.fetchSync(
                'POST',
                url,
                { Accept: 'application/json', 'Content-Type': 'application/json' },
                new TextEncoder().encode(body),
            )
            if (response.status === 200) {
                return this.normalizeByteArrays(
                    JSON.parse(new TextDecoder().decode(response.body)),
                ) as MustGetAgentActivityResponse
            }
            if (response.status >= 500) {
                throw new NetworkError(response.status, `linker server error: HTTP ${response.status}`)
            }
            console.warn(`[RibosomeWorker] must_get_agent_activity unexpected HTTP ${response.status}`)
            return null
        } catch (error) {
            if (isNetworkError(error)) throw error
            console.error('[RibosomeWorker] must_get_agent_activity request failed:', error)
            return null
        }
    }

    isAvailable(): boolean {
        return linkerUrl !== ''
    }

    getLinkerUrl(): string {
        return linkerUrl
    }

    getSessionToken(): string | null {
        return sessionToken
    }

    setSessionToken(token: string | null): void {
        sessionToken = token
    }
}

const networkService = new ProxyNetworkService()

// ---------------------------------------------------------------------------
// CALL_ZOME — serialized so concurrent calls never interleave transactions
// ---------------------------------------------------------------------------

let zomeCallChain: Promise<void> = Promise.resolve()

// Cells whose `init` callback already ran. Native conductors invoke `init`
// on every coordinator zome once, right after genesis; the HWC ribosome
// never does. p-diff-sync relies on `init` → `add_active_agent_link` for
// peer discovery, so the first CALL_ZOME per cell runs `init` on each
// coordinator zome first and folds its records into the publish set.
const initDone = new Set<string>()

async function handleCallZome(payload: any): Promise<any> {
    const { dnaWasm, cellId, zome, fn, payloadBytes, provenance, dnaManifest } = payload
    const cellIdBytes: [DnaHash, AgentPubKey] = [
        new Uint8Array(cellId[0]) as DnaHash,
        new Uint8Array(cellId[1]) as AgentPubKey,
    ]

    const dnaHashKey = getWasmCacheKey(cellId[0])
    let cachedWasm = wasmCache.get(dnaHashKey)
    if (!cachedWasm && dnaWasm && dnaWasm.length > 0) {
        cachedWasm = new Uint8Array(dnaWasm)
        wasmCache.set(dnaHashKey, cachedWasm)
    }
    if (!cachedWasm) {
        throw new Error('no WASM available for DNA')
    }

    const normalizedManifest = dnaManifest
        ? {
              ...dnaManifest,
              integrity_zomes: (dnaManifest.integrity_zomes || []).map((z: any) => ({
                  ...z,
                  wasm: z.wasm ? toUint8Array(z.wasm) : undefined,
              })),
              coordinator_zomes: (dnaManifest.coordinator_zomes || []).map((z: any) => ({
                  ...z,
                  wasm: z.wasm ? toUint8Array(z.wasm) : undefined,
              })),
          }
        : dnaManifest

    const request: ZomeCallRequest = {
        dnaWasm: cachedWasm,
        cellId: cellIdBytes,
        zome,
        fn,
        payload: new Uint8Array(payloadBytes),
        provenance: new Uint8Array(provenance),
        dnaManifest: normalizedManifest,
    }

    // `init` callback — runs before the caller's fn on the first call per
    // cell (genesis happens inside whichever callZome runs first). A zome
    // that doesn't export `init` fails that call only, matching native
    // semantics where an absent export is skipped.
    const initCellKey = `${encodeHashToBase64(cellIdBytes[0])}:${encodeHashToBase64(cellIdBytes[1])}`
    const extraResults: any[] = []
    if (!initDone.has(initCellKey) && !payload.isInitCallback) {
        initDone.add(initCellKey)
        const coordZomes: string[] = (normalizedManifest?.coordinator_zomes || [])
            .map((z: any) => z.name)
        for (const initZome of coordZomes.length ? coordZomes : [zome]) {
            const initResult = await callZome({
                ...request,
                zome: initZome,
                fn: 'init',
                // ExternInput for `()` — the msgpack nil byte.
                payload: msgpackEncode(null),
                isInitCallback: true,
            }).catch((error) => {
                console.warn(`[hwc] init callback on ${initZome} failed:`, error)
                return null
            })
            if (initResult) extraResults.push(initResult)
        }
    }

    const zomeResult = await callZome(request)

    let pendingRecordsForTransport: any[] | undefined
    zomeResult.pendingRecords = [
        ...(extraResults.flatMap((r) => r.pendingRecords || [])),
        ...(zomeResult.pendingRecords || []),
    ]
    zomeResult.signals = [
        ...(extraResults.flatMap((r) => r.signals || [])),
        ...(zomeResult.signals || []),
    ]
    if (zomeResult.pendingRecords && zomeResult.pendingRecords.length > 0) {
        pendingRecordsForTransport = zomeResult.pendingRecords.map((record) => {
            let entryForTransport: any = undefined
            const recordEntry = record.entry
            if (recordEntry && typeof recordEntry === 'object' && 'Present' in recordEntry) {
                const presentEntry = recordEntry.Present
                const entryBytes =
                    presentEntry.entry instanceof Uint8Array
                        ? Array.from(presentEntry.entry)
                        : presentEntry.entry
                entryForTransport = {
                    Present: {
                        entry_type: presentEntry.entry_type,
                        entry: entryBytes,
                    },
                }
            } else if (typeof recordEntry === 'string') {
                entryForTransport = { [recordEntry]: null }
            } else if (recordEntry && typeof recordEntry === 'object' && 'NA' in recordEntry) {
                entryForTransport = { NA: null }
            }
            return {
                signed_action: {
                    hashed: {
                        content: record.signed_action.hashed.content,
                        hash: Array.from(record.signed_action.hashed.hash),
                    },
                    signature: Array.from(record.signed_action.signature),
                },
                entry: entryForTransport,
            }
        })
    }

    if (zomeResult.remoteSignals && zomeResult.remoteSignals.length > 0) {
        port.postMessage({
            type: 'SEND_REMOTE_SIGNALS',
            dnaHash: Array.from(cellIdBytes[0]),
            signals: zomeResult.remoteSignals,
        })
    }

    return {
        result: zomeResult.result,
        signals: zomeResult.signals || [],
        pendingRecords: pendingRecordsForTransport,
    }
}

port.onmessage = async (event) => {
    const { id, type, payload } = event.data as {
        id: number
        type: string
        payload: any
    }
    try {
        let result: any
        switch (type) {
            case 'INIT': {
                const ssb: SharedArrayBuffer = payload.signSignalBuffer
                const srb: SharedArrayBuffer = payload.signResultBuffer
                const nsb: SharedArrayBuffer = payload.networkSignalBuffer
                const nrb: SharedArrayBuffer = payload.networkResultBuffer
                signSignalView = new Int32Array(ssb)
                signResultBuffer = srb
                networkSignalView = new Int32Array(nsb)
                networkResultBuffer = nrb
                setStorageProvider(storage)
                setNetworkService(networkService)
                setLairClient(proxyLairClient)
                result = { success: true }
                break
            }
            case 'CONFIGURE_NETWORK': {
                linkerUrl = payload.linkerUrl || ''
                bootstrapUrl = payload.bootstrapUrl || ''
                sessionToken = payload.sessionToken || null
                result = { success: true }
                break
            }
            case 'CALL_ZOME': {
                const callPromise = zomeCallChain.then(() => handleCallZome(payload))
                zomeCallChain = callPromise.then(
                    () => {},
                    () => {},
                )
                result = await callPromise
                break
            }
            case 'GET_ALL_RECORDS': {
                const dnaHash = new Uint8Array(payload.dnaHash) as DnaHash
                const agentPubKey = new Uint8Array(payload.agentPubKey) as AgentPubKey
                result = storage.getAllRecords(dnaHash, agentPubKey).map((record) => ({
                    action: record.action,
                    entry: record.entry ?? null,
                }))
                break
            }
            default:
                throw new Error(`unknown ribosome-worker op: ${type}`)
        }
        port.postMessage({ id, type: 'RESULT', result })
    } catch (error) {
        port.postMessage({
            id,
            type: 'RESULT',
            error: String((error as Error)?.message ?? error),
        })
    }
}
