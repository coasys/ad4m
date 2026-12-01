/**
 * What the mirror keeps across a reload: a copy of each watched value in IndexedDB, to show
 * while the value is read again. The key is the executor's origin, the acting DID and the
 * mirror's own key. A copy never makes a value fresh.
 */
import { createPersistentCache, NullCache, type ListableCache } from '../cache/PersistentCache'
import type { StoredEntry } from '../cache/KeyedCache'

/** The stored copy of one mirror value. */
export interface StoredCopy<T> {
    /** The stored value; `undefined` when there is none or it may not be read. */
    load(): Promise<T | undefined>
    /** Stores a value the executor gave, if the mirror's value is watched. */
    keep(value: T): void
    drop(): void
}

/** What one store holds at most: records, characters of JSON in all, characters in one record. */
interface Bounds {
    records: number
    chars: number
    record: number
}

const ENTRY_BOUNDS: Bounds = { records: 64, chars: 4 * 1024 * 1024, record: 1024 * 1024 }
const LIVE_BOUNDS: Bounds = { records: 200, chars: 16 * 1024 * 1024, record: 256 * 1024 }

/** The entry that names the acting DID, so it cannot be keyed by it. */
const IDENTITY = 'agent.status'

/**
 * One database of JSON records, bounded: past a bound the oldest records go first, except
 * those this client watches. The records are listed once, at the first change, and followed
 * from there: what another tab adds later counts from the next session.
 */
class Store {
    #cache: ListableCache<StoredEntry<string>>
    #bounds: Bounds
    #index?: Promise<Map<string, { ts: number; chars: number }>>
    #watched = new Map<string, () => boolean>()

    constructor(cache: ListableCache<StoredEntry<string>>, bounds: Bounds) {
        this.#cache = cache
        this.#bounds = bounds
    }

    get(key: string, watched: () => boolean): Promise<StoredEntry<string> | undefined> {
        this.#watched.set(key, watched)
        return this.#cache.get(key)
    }

    /** A value over the record bound is not stored, and its older copy goes. */
    put(key: string, json: string, watched: () => boolean): void {
        if (json.length > this.#bounds.record) return this.delete(key)
        this.#watched.set(key, watched)
        const ts = Date.now()
        void this.#cache.put(key, { value: json, ts })
        this.#follow((index) => {
            index.set(key, { ts, chars: json.length })
            this.#evict(index)
        })
    }

    delete(key: string): void {
        void this.#cache.delete(key)
        this.#follow((index) => index.delete(key))
    }

    clear(prefix: string): void {
        void this.#cache.clear(prefix)
        this.#follow((index) => {
            for (const key of [...index.keys()]) if (key.startsWith(prefix)) index.delete(key)
        })
    }

    /** Deletes the records under `scope` that start with none of the `prefixes` under it. */
    retain(scope: string, prefixes: string[]): void {
        this.#follow((index) => {
            for (const key of [...index.keys()]) {
                if (key.startsWith(scope) && !prefixes.some((p) => key.startsWith(scope + p))) this.delete(key)
            }
        })
    }

    #follow(change: (index: Map<string, { ts: number; chars: number }>) => void): void {
        this.#index ??= this.#cache.entries().then((records) =>
            new Map(records.map(([key, { ts, value }]) => [key, { ts, chars: value.length }])))
        this.#index.then(change).catch((e) => console.error('Error in the mirror store:', e))
    }

    #evict(index: Map<string, { ts: number; chars: number }>): void {
        let chars = 0
        for (const held of index.values()) chars += held.chars
        for (const [key, held] of [...index].sort((a, b) => a[1].ts - b[1].ts)) {
            if (index.size <= this.#bounds.records && chars <= this.#bounds.chars) return
            if (this.#watched.get(key)?.()) continue
            this.#watched.delete(key)
            index.delete(key)
            chars -= held.chars
            void this.#cache.delete(key)
        }
    }
}

/**
 * The stored copies of one mirror. Without an IndexedDB (Node) there are none.
 *
 * A key needs the acting DID. Until the client has read its status, the DID is the one of
 * the status stored for this token, which is kept under a fingerprint of the token. While
 * neither names a DID, nothing is read or written: `named` then tells the owner when the
 * status gives one, to ask again.
 */
export class Persisted {
    #stores?: { entries: Store; live: Store }
    #origin: () => string
    #actingDid: () => string | null | undefined
    #credential: () => string
    #named: () => void
    #refused = false
    /** Settles when every operation asked for so far was sent to its store. */
    #sent: Promise<unknown> = Promise.resolve()

    /** `actingDid` is `undefined` while the status was not read, `null` when it has no DID. */
    constructor(origin: () => string, actingDid: () => string | null | undefined, credential: () => string, named: () => void) {
        this.#origin = origin
        this.#actingDid = actingDid
        this.#credential = credential
        this.#named = named
        const entries = createPersistentCache<StoredEntry<string>>('ad4m-mirror-entries', 'entries')
        if (entries instanceof NullCache) return
        const live = createPersistentCache<StoredEntry<string>>('ad4m-mirror-live', 'live')
        this.#stores = {
            entries: new Store(entries, ENTRY_BOUNDS),
            live: new Store(live, LIVE_BOUNDS),
        }
    }

    /** The copy of the entry of one RPC method; `fromJSON` makes the value from its parsed JSON. */
    entry<T>(method: string, watched: () => boolean, fromJSON: (stored: any) => T): StoredCopy<T> | undefined {
        const stores = this.#stores
        if (!stores) return undefined
        if (method !== IDENTITY) return this.#copy(stores.entries, () => this.#under(method), watched, fromJSON)
        // The status is kept whether or not it is watched, and never evicted: it names the DID
        // of every other key. One with no DID names nobody.
        const copy = this.#copy(stores.entries, async () => this.#identityKey(), () => true, fromJSON)
        const keep = (value: T) => {
            if (!(value as { did?: string }).did) return copy.drop()
            // Asked before the entry shows this status.
            const unnamed = !this.#actingDid()
            copy.keep(value)
            // Told once the entry holds it: the DID of every key comes from there.
            if (unnamed) queueMicrotask(this.#named)
        }
        return { ...copy, keep }
    }

    /** The copy of one live query's raw result. */
    live(key: string, watched: () => boolean): StoredCopy<unknown> | undefined {
        const stores = this.#stores
        return stores && this.#copy(stores.live, () => this.#under(key), watched, (stored) => stored)
    }

    /** Drops the live results whose key starts with `prefix`. */
    dropLive(prefix: string): void {
        const stores = this.#stores
        if (stores) void this.#send(this.#under(prefix), (key) => stores.live.clear(key))
    }

    /** Drops the live results whose key starts with none of the `prefixes`. */
    retainLive(prefixes: string[]): void {
        const stores = this.#stores
        if (stores) void this.#send(this.#scope(), (scope) => stores.live.retain(scope, prefixes))
    }

    /** The executor refused the token: this client's records go, and nothing is read or written. */
    refuse(): void {
        const stores = this.#stores
        if (!stores || this.#refused) return
        this.#refused = true
        // The scope is taken before the status record that may name it goes.
        void this.#send(this.#scope(), (scope) => {
            stores.entries.clear(scope)
            stores.live.clear(scope)
        })
        void this.#send(Promise.resolve(this.#identityKey()), (key) => stores.entries.delete(key))
    }

    #copy<T>(store: Store, key: () => Promise<string | null>, watched: () => boolean, fromJSON: (stored: any) => T): StoredCopy<T> {
        return {
            load: async () => {
                if (this.#refused) return undefined
                try {
                    const record = await this.#send(key(), (k) => store.get(k, watched))
                    return record && !this.#refused ? fromJSON(JSON.parse(record.value)) : undefined
                } catch {
                    // A record this version cannot read is none.
                    return undefined
                }
            },
            keep: (value) => {
                if (this.#refused || !watched()) return
                // Taken now: the value may be another by the time the key is known.
                const json = JSON.stringify(value)
                void this.#send(key(), (k) => store.put(k, json, watched))
            },
            drop: () => void this.#send(key(), (k) => store.delete(k)),
        }
    }

    /**
     * Sends operations to the stores in the order they were asked for, though a key is known
     * only once the DID is: each waits until the one before it was sent, not until it is done.
     * With no key, or one that cannot be made, nothing is sent: the copies are only a cache.
     */
    #send<R>(key: Promise<string | null>, operation: (key: string) => R | Promise<R>): Promise<R | undefined> {
        const sent = this.#sent
            .then(async () => {
                const known = await key
                // Wrapped, so the queue does not wait for the operation's own promise.
                return { reply: known === null ? undefined : operation(known) }
            })
            .catch((e) => {
                console.error('Error in the mirror store:', e)
                return { reply: undefined }
            })
        this.#sent = sent
        return sent.then(({ reply }) => reply)
    }

    /** `origin|DID|`, the prefix of this client's keys; `null` while no DID is known. */
    async #scope(): Promise<string | null> {
        let did = this.#actingDid()
        if (did === undefined) {
            const record = await this.#stores!.entries.get(this.#identityKey(), () => true)
            did = record ? (JSON.parse(record.value) as { did?: string }).did : null
        }
        return did ? `${this.#origin()}|${did}|` : null
    }

    async #under(key: string): Promise<string | null> {
        const scope = await this.#scope()
        return scope && scope + key
    }

    /** A DID starts with `did:`, so this key lies in no DID's scope. */
    #identityKey(): string {
        return `${this.#origin()}|#${fingerprint(this.#credential())}|${IDENTITY}`
    }
}

/**
 * A 53-bit hash of the token (cyrb53), so the key does not hold it. It tells tokens apart
 * and is no secret keeper; `crypto.subtle` is missing on pages served over plain HTTP.
 */
function fingerprint(text: string): string {
    let a = 0xdeadbeef
    let b = 0x41c6ce57
    for (let i = 0; i < text.length; i++) {
        const unit = text.charCodeAt(i)
        a = Math.imul(a ^ unit, 2654435761)
        b = Math.imul(b ^ unit, 1597334677)
    }
    a = Math.imul(a ^ (a >>> 16), 2246822507) ^ Math.imul(b ^ (b >>> 13), 3266489909)
    b = Math.imul(b ^ (b >>> 16), 2246822507) ^ Math.imul(a ^ (a >>> 13), 3266489909)
    return (4294967296 * (2097151 & b) + (a >>> 0)).toString(36)
}
