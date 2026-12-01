/**
 * What the mirror keeps across a reload in IndexedDB: a copy of each watched value, to show
 * while the value is read again, and the records of its keyed caches. The key is the
 * executor's origin, a fingerprint of the client's token and the mirror's own key: the
 * executor decides per token what a read may see, so a record is read only by the token that
 * was given the value. A copy never makes a value fresh.
 */
import { createPersistentCache, NullCache, type ListableCache, type PersistentCache } from '../cache/PersistentCache'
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
/** More profiles than memory holds, each as large as the own agent in the entries may be. */
const PROFILE_BOUNDS: Bounds = { records: 500, chars: 8 * 1024 * 1024, record: 1024 * 1024 }

/** The keyed caches that store records. */
export type KeyedStore = 'profiles' | 'expressions'

/** The characters of JSON a stored value counts for; a copy is held as that text. */
function size(value: unknown): number {
    return typeof value === 'string' ? value.length : JSON.stringify(value).length
}

/**
 * One database of JSON records, bounded: past a bound the oldest records go first, except
 * those this client watches. The records are listed once, at the first change, and followed
 * from there: what another tab adds later counts from the next session.
 */
class Store {
    #cache: ListableCache<StoredEntry<unknown>>
    #bounds: Bounds
    #index?: Promise<Map<string, { ts: number; chars: number }>>
    #watched = new Map<string, () => boolean>()

    constructor(cache: ListableCache<StoredEntry<unknown>>, bounds: Bounds) {
        this.#cache = cache
        this.#bounds = bounds
    }

    get(key: string, watched?: () => boolean): Promise<StoredEntry<unknown> | undefined> {
        if (watched) this.#watched.set(key, watched)
        return this.#cache.get(key)
    }

    /** A value over the record bound is not stored, and its older copy goes. */
    put(key: string, record: StoredEntry<unknown>, watched?: () => boolean): void {
        const chars = size(record.value)
        if (chars > this.#bounds.record) return this.delete(key)
        if (watched) this.#watched.set(key, watched)
        void this.#cache.put(key, record)
        this.#follow((index) => {
            index.set(key, { ts: record.ts, chars })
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
            // An earlier release stored the bare value, or `null`: such a record counts whole and goes first.
            new Map(records.map(([key, record]) => [key, { ts: record?.ts ?? 0, chars: size(record?.value ?? record) }])))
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

/** What one mirror stores. Without an IndexedDB (Node) it stores nothing. */
export class Persisted {
    #stores?: Record<'entries' | 'live' | KeyedStore, Store>
    #origin: () => string
    #credential: () => string
    #refused = false

    /** `credential` is the client's token. */
    constructor(origin: () => string, credential: () => string) {
        this.#origin = origin
        this.#credential = credential
        const entries = createPersistentCache<StoredEntry<unknown>>('ad4m-mirror-entries', 'entries')
        if (entries instanceof NullCache) return
        const store = (database: string, name: string, bounds: Bounds) =>
            new Store(createPersistentCache<StoredEntry<unknown>>(database, name), bounds)
        // All of them from the start: a refusal clears also what this client never read.
        this.#stores = {
            entries: new Store(entries, ENTRY_BOUNDS),
            live: store('ad4m-mirror-live', 'live', LIVE_BOUNDS),
            profiles: store('ad4m-agent-cache', 'agents', PROFILE_BOUNDS),
            // As many as memory holds (a stored one is used for minutes only), sized like live results.
            expressions: store('ad4m-expression-cache', 'expressions', LIVE_BOUNDS),
        }
    }

    /** The copy of the entry of one RPC method; `fromJSON` makes the value from its parsed JSON. */
    entry<T>(method: string, watched: () => boolean, fromJSON: (stored: any) => T): StoredCopy<T> | undefined {
        const stores = this.#stores
        return stores && this.#copy(stores.entries, method, watched, fromJSON)
    }

    /** The copy of one live query's raw result. */
    live(key: string, watched: () => boolean): StoredCopy<unknown> | undefined {
        const stores = this.#stores
        return stores && this.#copy(stores.live, key, watched, (stored) => stored)
    }

    /** Drops the live results whose key starts with `prefix`. */
    dropLive(prefix: string): void {
        this.#stores?.live.clear(this.scope() + prefix)
    }

    /** Drops the live results whose key starts with none of the `prefixes`. */
    retainLive(prefixes: string[]): void {
        this.#stores?.live.retain(this.scope(), prefixes)
    }

    /**
     * The persistent tier of one keyed cache: its records under this client's {@link scope},
     * and `clear()` removes only those. No record is spared as watched: a watched key's value
     * stays in memory, so its record serves only a later session. Without an IndexedDB it
     * keeps nothing and reads nothing.
     */
    keyed<V>(name: KeyedStore): PersistentCache<StoredEntry<V>> {
        const store = this.#stores?.[name]
        return {
            get: async (key) => (await store?.get(this.scope() + key)) as StoredEntry<V> | undefined,
            put: async (key, record) => { if (!this.#refused) store?.put(this.scope() + key, record) },
            delete: async (key) => store?.delete(this.scope() + key),
            clear: async () => store?.clear(this.scope()),
        }
    }

    /** The executor refused the token, or the client logged out: its records go, and nothing is read or written. */
    refuse(): void {
        this.#refused = true
        for (const store of Object.values(this.#stores ?? {})) store.clear(this.scope())
    }

    #copy<T>(store: Store, key: string, watched: () => boolean, fromJSON: (stored: any) => T): StoredCopy<T> {
        const scoped = this.scope() + key
        return {
            load: async () => {
                if (this.#refused) return undefined
                try {
                    const record = await store.get(scoped, watched)
                    return record && !this.#refused ? fromJSON(JSON.parse(record.value as string)) : undefined
                } catch {
                    // A record this version cannot read is none.
                    return undefined
                }
            },
            keep: (value) => {
                if (!this.#refused && watched()) store.put(scoped, { value: JSON.stringify(value), ts: Date.now() }, watched)
            },
            drop: () => store.delete(scoped),
        }
    }

    /**
     * `origin|#fingerprint|`, what every key this client stores starts with. The executor
     * decides per token what a read may see, so only that token reads a record back.
     */
    scope(): string {
        return `${this.#origin()}|#${fingerprint(this.#credential())}|`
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
