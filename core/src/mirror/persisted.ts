/**
 * What the mirror keeps across a reload: a copy of each watched value in IndexedDB, to show
 * while the value is read again. The key is the executor's origin, a fingerprint of the
 * client's token and the mirror's own key: the executor decides per token what a read may
 * see, so a copy is shown only to the token that was given the value. A copy never makes a
 * value fresh.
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

/** The stored copies of one mirror. Without an IndexedDB (Node) there are none. */
export class Persisted {
    #stores?: { entries: Store; live: Store }
    #origin: () => string
    #credential: () => string
    #refused = false

    /** `credential` is the client's token. */
    constructor(origin: () => string, credential: () => string) {
        this.#origin = origin
        this.#credential = credential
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

    /** The executor refused the token: its records go, and nothing is read or written. */
    refuse(): void {
        this.#refused = true
        this.#stores?.entries.clear(this.scope())
        this.#stores?.live.clear(this.scope())
    }

    #copy<T>(store: Store, key: string, watched: () => boolean, fromJSON: (stored: any) => T): StoredCopy<T> {
        const scoped = this.scope() + key
        return {
            load: async () => {
                if (this.#refused) return undefined
                try {
                    const record = await store.get(scoped, watched)
                    return record && !this.#refused ? fromJSON(JSON.parse(record.value)) : undefined
                } catch {
                    // A record this version cannot read is none.
                    return undefined
                }
            },
            keep: (value) => {
                if (!this.#refused && watched()) store.put(scoped, JSON.stringify(value), watched)
            },
            drop: () => store.delete(scoped),
        }
    }

    /**
     * `origin|#fingerprint|`, what every key this client stores starts with: the copies here
     * and the records of its keyed caches (`Mirror.persistent`). The executor decides per
     * token what a read may see, so only that token reads a record back.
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
