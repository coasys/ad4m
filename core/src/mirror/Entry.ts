import type { StoredCopy } from './persisted'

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
 * A failure is never kept. With a stored copy, the first read shows the copy to subscribers
 * as `stale` and then loads once; no read resolves with the copy. The other rules of a keyed
 * store (age, size limits) are not here: see `KeyedCache`.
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
    #watchers: ((value: T, stored?: boolean) => void)[] = []
    #snapshot: Snapshot<T>
    #copy?: StoredCopy<T>
    /** The flights a read (an `await`, see {@link then}) waits for, and not only a subscriber. */
    #awaited = new WeakSet<Promise<T>>()

    constructor(load: () => Promise<T>, copy?: StoredCopy<T>) {
        this.#load = load
        this.#copy = copy
        this.#snapshot = this.#makeSnapshot()
    }

    getSnapshot(): Snapshot<T> {
        return this.#snapshot
    }

    /** Changes whenever a push or an invalidation makes an answer on its way old: a write's reply applies only if it is still what it was when the write went out. */
    get version(): number {
        return this.#version
    }

    /** Whether the entry has a subscriber. */
    get watched(): boolean {
        return this.#listeners.size > 0
    }

    /**
     * Calls `fn` with the value held, if any, then with each value the entry takes (the stored
     * copy it starts to show, an answer, a push), before subscribers hear of it: how a value
     * derived from this one stays in step. `stored` marks the copy as it is taken: it is older
     * than anything the executor answered since the reload. Not a subscriber: it makes
     * nothing load.
     */
    watch(fn: (value: T, stored?: boolean) => void): void {
        this.#watchers.push(fn)
        if (this.#hasValue) fn(this.#value as T)
    }

    subscribe(fn: (snapshot: Snapshot<T>) => void): Unsubscribe {
        this.#listeners.add(fn)
        // A value read before anybody watched it is stored now.
        if (this.#state === 'fresh') this.#copy?.keep(this.#value as T)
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
        const flight = this.#flight()
        this.#awaited.add(flight)
        return flight
    }

    /** The read on its way, or a new one. */
    #flight(): Promise<T> {
        if (this.#inflight) return this.#inflight
        return this.#copy && !this.#hasValue ? this.#restore(this.#copy) : this.#request()
    }

    /**
     * The first read of an entry with a stored copy: the copy is loaded and shown `stale`,
     * then the value is read. That read's answer, never the copy, settles this one.
     */
    #restore(copy: StoredCopy<T>): Promise<T> {
        const version = this.#version
        const request: Promise<T> = copy.load().then((stored) => {
            if (version === this.#version) {
                this.#inflight = null
                if (stored === undefined) return this.#request()
                this.#hold(stored, true)
                this.#set('stale')
            }
            // A push, an invalidation or a loss came while the copy loaded, or from a subscriber told of
            // it: only a read that waits goes on, so a subscriber alone sends nothing from here.
            if (version !== this.#version && !this.#awaited.has(request)) throw new Error('Mirror entry changed while its stored copy was restored')
            return this.#read()
        })
        this.#inflight = request
        this.#error = undefined
        this.#set('loading')
        return request
    }

    #request(): Promise<T> {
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
        if (this.#state !== 'loading') this.#set('loading')
        return request
    }

    /** A pushed value replaces the entry's; subscribers hear of it unless it equals the one held. */
    push(value: T): void {
        this.#version++
        this.#inflight = null
        // The copy is of the value before; the new one is stored only if somebody watches.
        this.#copy?.drop()
        this.#accept(value)
    }

    /** The executor changed the value without giving it: the stored copy goes, and the entry is stale (see {@link markStale}). */
    invalidate(): void {
        this.#copy?.drop()
        this.markStale()
    }

    /**
     * The value may be old, for one when the connection lost events: stale. The stored copy stays.
     * With subscribers it reads again at once, unless `refetch` is false (no socket: see
     * {@link reloadWatched}). With `deferred`, the entry is stale at once but its subscribers are
     * told, and the read starts, only when the caller runs what was pushed there: a caller that
     * invalidates many entries marks them all before any subscriber can read one. The caller
     * of `deferred` passes a check, asked right before the read: a reset or a refusal made
     * while the callbacks ran, this entry's own subscribers included, takes the read back.
     */
    markStale(refetch = true, deferred?: ((current: () => boolean) => void)[]): void {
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

    /** A socket opened: an entry with subscribers that is not fresh (stale, or failed while there was no socket) reads once; a fresh or loading one does not. */
    reloadWatched(): void {
        if (this.#listeners.size > 0 && this.#state !== 'fresh' && this.#state !== 'loading') this.#refetch()
    }

    #accept(value: T): void {
        // An equal value stays the same object: subscribers compare snapshots by identity.
        const same = this.#listeners.size > 0 && this.#hasValue && canonical(value) === canonical(this.#value)
        this.#hold(same ? this.#value as T : value)
        this.#error = undefined
        // Before the subscribers are told: one of them may invalidate, which drops it again.
        this.#copy?.keep(this.#value as T)
        if (!same || this.#state !== 'fresh') this.#set('fresh')
    }

    /** Holds a value and gives it to the watchers; the caller then tells the subscribers. */
    #hold(value: T, stored?: boolean): void {
        this.#value = value
        this.#hasValue = true
        for (const fn of this.#watchers) fn(value, stored)
    }

    #refetch(): void {
        this.#flight().catch(() => {})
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
