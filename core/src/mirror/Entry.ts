export type State = 'unknown' | 'loading' | 'fresh' | 'stale' | 'error'

export type Unsubscribe = () => void

/**
 * What an entry holds at one moment. A new object for every change, so a UI store can
 * compare snapshots by identity.
 */
export interface Snapshot<T> {
    state: State
    /** The last value the entry had; kept while `stale`, `loading` again or `error`. */
    value: T | undefined
    /** Why the last read failed; set while `state` is `error`. */
    error: unknown
}

/**
 * A typed view on one value of the mirror: awaited, it gives the value; subscribed, every
 * change of it. Nothing is requested until one of the two. A `PromiseLike`, not a `Promise`:
 * `.catch` and `.finally` are on what `then` returns. Do not return one from an `async`
 * function to hand on the view: that awaits it.
 */
export interface Live<T> extends PromiseLike<T> {
    getSnapshot(): Snapshot<T>
    /** Calls `fn` on every change. A subscriber to a value that is not fresh makes it load. */
    subscribe(fn: (snapshot: Snapshot<T>) => void): Unsubscribe
}

/** JSON with object keys in sorted order: equal values give equal text. */
export function canonical(value: unknown): string {
    return JSON.stringify(value, (_key, v) =>
        v && typeof v === 'object' && !Array.isArray(v)
            ? Object.fromEntries(Object.keys(v).sort().map((k) => [k, (v as Record<string, unknown>)[k]]))
            : v) ?? 'undefined'
}

/** How many times an `await` reads again after a change overtook its answer (see `Entry.then`). */
export const OVERTAKEN_READS = 3

/**
 * One data point the executor owns. The transitions follow the mirror's state diagram:
 * a read of an `unknown`, `stale` or `error` entry sends one request (`loading`); the answer
 * makes it `fresh`; a pushed value replaces it; an invalidation, a reconnect or a lag marker
 * makes it `stale`. An answer is kept only when nothing changed the entry since its request
 * went out; an `await` then waits for the entry's next value, up to {@link OVERTAKEN_READS}
 * more reads (see `#settle`).
 * A failure is never kept. The rules of a keyed store (age, size limits, a persistent tier)
 * are not here: see `KeyedCache`.
 */
export class Entry<T> implements Live<T> {
    #load: () => Promise<T>
    #state: State = 'unknown'
    #value: T | undefined
    #error: unknown
    #hasValue = false
    /** Counts what changed the entry from outside a read: a push, an invalidation. */
    #version = 0
    #inflight: Promise<T> | null = null
    #listeners = new Set<(snapshot: Snapshot<T>) => void>()
    #watchers: { fn: (value: T) => void; dropped?: () => void }[] = []
    #snapshot: Snapshot<T>

    constructor(load: () => Promise<T>) {
        this.#load = load
        this.#snapshot = this.#makeSnapshot()
    }

    getSnapshot(): Snapshot<T> {
        return this.#snapshot
    }

    /** Changes whenever a push or an invalidation makes an answer on its way old: a write's reply applies only if it is still what it was when the write went out. */
    get version(): number {
        return this.#version
    }

    /**
     * Calls `fn` with the value held, if any, then with the value held after each answer or
     * push the entry takes, before subscribers hear of it: how a value derived from this one
     * stays in step. Not a subscriber: it makes nothing load. `dropped` runs when the value
     * is dropped (see {@link drop}), so the derivation forgets it too.
     */
    watch(fn: (value: T) => void, dropped?: () => void): void {
        this.#watchers.push({ fn, dropped })
        if (this.#hasValue) fn(this.#value as T)
    }

    subscribe(fn: (snapshot: Snapshot<T>) => void): Unsubscribe {
        this.#listeners.add(fn)
        if (this.#state !== 'fresh' && this.#state !== 'loading') this.#refetch()
        return () => { this.#listeners.delete(fn) }
    }

    /** The value; a fresh entry answers locally, anything else sends one request that concurrent reads share. */
    then<R1 = T, R2 = never>(
        onfulfilled?: ((value: T) => R1 | PromiseLike<R1>) | null,
        onrejected?: ((reason: any) => R2 | PromiseLike<R2>) | null,
    ): Promise<R1 | R2> {
        return this.#settle(0).then(onfulfilled, onrejected)
    }

    /**
     * The value for an `await`: a value the entry holds. An answer a change overtook is not kept,
     * so the reader waits for the next value (pushed, or read again), at most
     * {@link OVERTAKEN_READS} more times; after that it gets the newest answer, still not kept,
     * so an entry that changes faster than a round trip cannot hold its reader for ever.
     */
    #settle(round: number): Promise<T> {
        return this.#read().then((value) => {
            if (this.#state === 'fresh') return this.#value as T
            return round < OVERTAKEN_READS ? this.#settle(round + 1) : value
        })
    }

    #read(): Promise<T> {
        if (this.#state === 'fresh') return Promise.resolve(this.#value as T)
        if (this.#inflight) return this.#inflight
        const version = this.#version
        // A loader that throws before it returns a promise fails the read like a rejected one.
        let loading: Promise<T>
        try { loading = this.#load() } catch (e) { loading = Promise.reject(e) }
        const request = loading.then(
            (value) => {
                // Overtaken by an event, a loss or a reset: the answer may be older than the change.
                if (version !== this.#version) return value
                this.#accept(value)
                // The one held, which may be an equal object the entry had before.
                return this.#value as T
            },
            (error) => {
                if (version === this.#version) {
                    this.#error = error
                    this.#set('error')
                }
                throw error
            },
        )
        // The flight is in place before `loading` is published: a subscriber that reads then joins it.
        this.#inflight = request
        const done = () => { if (this.#inflight === request) this.#inflight = null }
        request.then(done, done)
        this.#error = undefined
        this.#set('loading')
        return request
    }

    /** A pushed value replaces the entry's; subscribers hear of it unless it equals the one held. */
    push(value: T): void {
        this.#version++
        this.#inflight = null
        this.#accept(value)
    }

    /**
     * The executor changed the value without giving it, or the connection lost events: stale.
     * With subscribers it reads again at once, unless `refetch` is false (no socket: see
     * {@link reloadWatched}). With `deferred`, the entry is stale at once but its subscribers are
     * told, and the read starts, only when the caller runs what was pushed there: a caller that
     * invalidates many entries marks them all before any subscriber can read one. The caller
     * of `deferred` passes a check, asked right before the read: a reset or a refusal made
     * while the callbacks ran, this entry's own subscribers included, takes the read back.
     */
    invalidate(refetch = true, deferred?: ((current: () => boolean) => void)[]): void {
        this.#version++
        this.#inflight = null
        if (this.#state === 'unknown' || this.#state === 'stale') return
        this.#state = 'stale'
        const snapshot = this.#snapshot = this.#makeSnapshot()
        const tell = (current: () => boolean) => {
            // A subscriber told before us may have read or pushed: its snapshot is the newer one.
            if (this.#snapshot !== snapshot) return
            this.#tell()
            if (refetch && current() && this.#listeners.size > 0 && this.#state === 'stale') this.#refetch()
        }
        if (deferred) deferred.push(tell)
        else tell(() => true)
    }

    /**
     * The value held may be another universe's (the seed `runtime.info` reported changed):
     * it is dropped — the snapshot goes back to `unknown` with no value, so no view keeps
     * the old one — a read in flight is not kept (the version moves), and a watched entry
     * reads again on the new universe. Like {@link invalidate}, dropping is at once while
     * the telling and the read wait for the caller to run `deferred`, so every value is
     * dropped before any subscriber can read one.
     */
    drop(deferred?: ((current: () => boolean) => void)[]): void {
        this.#version++
        this.#inflight = null
        this.#value = undefined
        this.#hasValue = false
        this.#error = undefined
        for (const watcher of this.#watchers) watcher.dropped?.()
        if (this.#state === 'unknown') return
        this.#state = 'unknown'
        const snapshot = this.#snapshot = this.#makeSnapshot()
        const tell = (current: () => boolean) => {
            // A subscriber told before us may have read or pushed: its snapshot is the newer one.
            if (this.#snapshot !== snapshot) return
            this.#tell()
            if (current() && this.#listeners.size > 0 && this.#state === 'unknown') this.#refetch()
        }
        if (deferred) deferred.push(tell)
        else tell(() => true)
    }

    /** A socket opened: an entry with subscribers that is not fresh (stale, or failed while there was no socket) reads once; a fresh or loading one does not. */
    reloadWatched(): void {
        if (this.#listeners.size > 0 && this.#state !== 'fresh' && this.#state !== 'loading') this.#refetch()
    }

    #accept(value: T): void {
        // An equal value stays the same object: subscribers compare snapshots by identity.
        const same = this.#listeners.size > 0 && this.#hasValue && canonical(value) === canonical(this.#value)
        if (!same) {
            this.#value = value
            this.#hasValue = true
        }
        for (const watcher of this.#watchers) watcher.fn(this.#value as T)
        this.#error = undefined
        if (!same || this.#state !== 'fresh') this.#set('fresh')
    }

    #refetch(): void {
        this.#read().catch(() => {})
    }

    #makeSnapshot(): Snapshot<T> {
        return { state: this.#state, value: this.#value, error: this.#state === 'error' ? this.#error : undefined }
    }

    #set(state: State): void {
        this.#state = state
        this.#snapshot = this.#makeSnapshot()
        this.#tell()
    }

    #tell(): void {
        for (const fn of [...this.#listeners]) {
            try { fn(this.#snapshot) } catch (e) { console.error('Error in mirror subscriber:', e) }
        }
    }
}
