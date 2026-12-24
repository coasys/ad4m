import type { ApiClient } from '../apiClient'
import type { Entry, Live, Snapshot, Unsubscribe } from '../mirror/Entry'
import { PerspectiveHandle } from './PerspectiveHandle'

/**
 * The one `perspective.all` entry of a client's mirror, pushed: the executor's
 * `perspective-added`, `perspective-updated` and `perspective-removed` events change
 * the list, and so do the handles an own write returns ({@link keepNewPerspective},
 * {@link keepUpdatedPerspective}, {@link forgetPerspective}), so a reader never asks again.
 * A publish returns no handle: it invalidates the entry
 * (`NeighbourhoodClient.publishFromPerspective`). The handles are shared:
 * do not change them.
 */
export function perspectiveList(apiClient: ApiClient): Entry<PerspectiveHandle[]> {
    return apiClient.mirror.entry<PerspectiveHandle[]>({
        method: 'perspective.all',
        load: async () => (await apiClient.call('perspective.all', {})).map(PerspectiveHandle.fromWire),
        on: {
            'perspective-added': ({ perspective }, entry) => keep(entry, PerspectiveHandle.fromWire(perspective)),
            'perspective-updated': ({ perspective }, entry) => keep(entry, PerspectiveHandle.fromWire(perspective)),
            'perspective-removed': ({ perspectiveUuid }, entry) => forget(entry, perspectiveUuid),
        },
    })
}

/**
 * The list as proxies, one per uuid: kept while the list holds the perspective and brought up
 * to its handle in place, so whoever holds one sees the change. The array is a new one when
 * the list changes and the same one otherwise. Array and proxies are shared.
 */
export class PerspectiveProxies<P extends { updateHandle(handle: PerspectiveHandle): void }> implements Live<P[]> {
    #entry: Entry<PerspectiveHandle[]>
    #make: (handle: PerspectiveHandle) => P
    #byUUID = new Map<string, P>()
    /** The handles the entry holds, and their proxies. */
    #handles?: PerspectiveHandle[]
    #list?: P[]
    /** The snapshot of the entry that `#snapshot` shows. */
    #source?: Snapshot<PerspectiveHandle[]>
    #snapshot!: Snapshot<P[]>

    constructor(entry: Entry<PerspectiveHandle[]>, make: (handle: PerspectiveHandle) => P) {
        this.#entry = entry
        this.#make = make
        entry.watch((handles) => this.#follow(handles), () => this.#drop())
    }

    getSnapshot(): Snapshot<P[]> {
        const source = this.#entry.getSnapshot()
        if (source !== this.#source) {
            this.#source = source
            this.#snapshot = { ...source, value: this.#list }
        }
        return this.#snapshot
    }

    subscribe(fn: (snapshot: Snapshot<P[]>) => void): Unsubscribe {
        return this.#entry.subscribe(() => fn(this.getSnapshot()))
    }

    then<R1 = P[], R2 = never>(
        onfulfilled?: ((value: P[]) => R1 | PromiseLike<R1>) | null,
        onrejected?: ((reason: any) => R2 | PromiseLike<R2>) | null,
    ): Promise<R1 | R2> {
        return this.#entry
            // An answer the entry did not keep (overtaken on every read, see `Entry.then`) changes no
            // proxy: it may be older than what they show.
            .then((handles) => handles === this.#handles ? this.#list! : handles.map((h) => this.#byUUID.get(h.uuid) ?? this.proxy(h)))
            .then(onfulfilled, onrejected)
    }

    /** The proxy of the handle's perspective: the one held, brought up to this handle, else a new one. */
    proxy(handle: PerspectiveHandle): P {
        let proxy = this.#byUUID.get(handle.uuid)
        if (proxy) proxy.updateHandle(handle)
        else this.#byUUID.set(handle.uuid, proxy = this.#make(handle))
        return proxy
    }

    #follow(handles: PerspectiveHandle[]): void {
        const proxies = handles.map((h) => this.proxy(h))
        if (handles === this.#handles) return
        const uuids = new Set(handles.map((h) => h.uuid))
        for (const { uuid } of this.#handles ?? []) if (!uuids.has(uuid)) this.#byUUID.delete(uuid)
        this.#handles = handles
        this.#list = proxies
    }

    /** The entry's list may have been another universe's: the proxies derived from it go too. */
    #drop(): void {
        this.#handles = undefined
        this.#list = undefined
        this.#byUUID.clear()
    }
}

/**
 * The handle the list holds for a uuid, what an own write compares against: `null` when the
 * list is fresh and has none, `undefined` when the list is not fresh (no baseline).
 */
export function heldPerspective(apiClient: ApiClient, uuid: string): PerspectiveHandle | null | undefined {
    const { state, value } = perspectiveList(apiClient).getSnapshot()
    return state === 'fresh' && value ? (value.find((h) => h.uuid === uuid) ?? null) : undefined
}

/**
 * Keeps the handle an own update returned, unless an event changed the list's entry for it
 * since the call went out (`was` is what {@link heldPerspective} gave then): the event is
 * newer than the reply, which the executor may have computed before another update. With no
 * baseline (`was` undefined) the list cannot tell an unchanged handle from a removed one: it
 * is invalidated and the next read asks.
 */
export function keepUpdatedPerspective(apiClient: ApiClient, handle: PerspectiveHandle, was: PerspectiveHandle | null | undefined): void {
    if (was === undefined) perspectiveList(apiClient).invalidate()
    else if (heldPerspective(apiClient, handle.uuid) === was) keep(perspectiveList(apiClient), handle)
}

/**
 * Keeps the handle an add or a join returned, unless the list already holds the perspective:
 * its `perspective-added` or `perspective-updated` event came before the reply and is newer,
 * as the executor may change the perspective (a rename, a link language installed) while the
 * call is still answering.
 */
export function keepNewPerspective(apiClient: ApiClient, handle: PerspectiveHandle): void {
    const held = heldPerspective(apiClient, handle.uuid)
    if (held === null) keep(perspectiveList(apiClient), handle)
    else if (held === undefined) perspectiveList(apiClient).invalidate()
}

function keep(entry: Entry<PerspectiveHandle[]>, handle: PerspectiveHandle): void {
    change(entry, (list) => {
        const at = list.findIndex((h) => h.uuid === handle.uuid)
        return at < 0 ? [...list, handle] : list.map((h, i) => (i === at ? handle : h))
    })
}

/** Drops a perspective an own write removed. */
export function forgetPerspective(apiClient: ApiClient, uuid: string): void {
    forget(perspectiveList(apiClient), uuid)
}

function forget(entry: Entry<PerspectiveHandle[]>, uuid: string): void {
    change(entry, (list) => list.filter((h) => h.uuid !== uuid))
}

/**
 * Applies a change to the list held while it is fresh. Otherwise (no list yet, or one a
 * reconnect made stale) the change has no sound base: the entry is invalidated, so a
 * read in flight is not kept and the next read asks.
 */
function change(entry: Entry<PerspectiveHandle[]>, apply: (list: PerspectiveHandle[]) => PerspectiveHandle[]): void {
    const { state, value } = entry.getSnapshot()
    if (state === 'fresh' && value) entry.push(apply(value))
    else entry.invalidate()
}
