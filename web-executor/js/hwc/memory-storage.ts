// In-memory StorageProvider for the vendored HWC ribosome.
//
// The chain state of every loaded cell lives in Maps; a transaction
// journals its writes so rollback restores the pre-call state. Matches
// the semantics of the extension's DirectSQLiteStorage (the schema the
// ribosome's get_details/get_links paths query against) without SQLite:
// the web executor keeps its own state in memory or OPFS anyway, so the
// zome's source chain is gone on Worker reload either way — for the
// experiment that is acceptable, and an OPFS provider can replace this
// class without touching the ribosome.

import type {
    Action,
    ActionHash,
    AgentPubKey,
    AnyDhtHash,
    ChainHead,
    CreateAction,
    DeleteAction,
    DnaHash,
    EntryDetails,
    EntryHash,
    Link,
    RecordDetails,
    StoredEntry,
    StoredRecord,
    UpdateAction,
} from '../vendor/hwc/core/src/storage/types.ts'
import { isEntryAction } from '../vendor/hwc/core/src/storage/types.ts'
import type { StorageProvider } from '../vendor/hwc/core/src/storage/storage-provider.ts'

const b64 = (bytes: Uint8Array | number[]): string =>
    btoa(String.fromCharCode(...(Array.isArray(bytes) ? bytes : Array.from(bytes))))

const hashKey = (hash: Uint8Array | number[]): string => b64(hash)

type MapAny = Map<string, any>
type JournalEntry = { map: MapAny; key: string; previous: unknown }

export class MemoryStorage implements StorageProvider {
    private chainHeads: MapAny = new Map()
    private actions: MapAny = new Map() // actionHashKey -> { action, cellId }
    private actionSeqs: MapAny = new Map() // cellId -> actionHashKey[] in seq order
    private actionsByEntry: MapAny = new Map() // `${cellId}|${entryHashKey}` -> actionHashKey[]
    private entries: MapAny = new Map() // entryHashKey -> StoredEntry
    private links: MapAny = new Map() // `${cellId}|${createLinkHashKey}` -> Link
    private linksByBase: MapAny = new Map() // `${cellId}|${baseKey}` -> createLinkHashKey[]
    private txJournal: JournalEntry[] | null = null

    private cellId(dnaHash: DnaHash, agentPubKey: AgentPubKey): string {
        return `${b64(dnaHash)}:${b64(agentPubKey)}`
    }

    // A journal entry remembers the value a key held before this write, so
    // rollback can restore it (or delete it when it was absent).
    private journal(map: MapAny, key: string): void {
        if (this.txJournal === null) return
        this.txJournal.push({ map, key, previous: map.has(key) ? map.get(key) : undefined })
    }

    private write(map: MapAny, key: string, value: unknown): void {
        this.journal(map, key)
        map.set(key, value)
    }

    private append(map: MapAny, key: string, value: unknown): void {
        this.journal(map, key)
        map.set(key, [...(map.get(key) ?? []), value])
    }

    async init(): Promise<void> {}

    beginTransaction(): void {
        if (this.txJournal !== null) {
            throw new Error('[MemoryStorage] nested transaction')
        }
        this.txJournal = []
    }

    commitTransaction(): void {
        this.txJournal = null
    }

    rollbackTransaction(): void {
        const journal = this.txJournal
        this.txJournal = null
        if (journal === null) return
        for (let i = journal.length - 1; i >= 0; i--) {
            const { map, key, previous } = journal[i]
            if (previous === undefined) map.delete(key)
            else map.set(key, previous)
        }
    }

    isTransactionActive(): boolean {
        return this.txJournal !== null
    }

    getChainHead(dnaHash: DnaHash, agentPubKey: AgentPubKey): ChainHead | null {
        return this.chainHeads.get(this.cellId(dnaHash, agentPubKey)) ?? null
    }

    updateChainHead(
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
        actionSeq: number,
        actionHash: ActionHash,
        timestamp: bigint,
    ): void {
        const cellId = this.cellId(dnaHash, agentPubKey)
        this.write(this.chainHeads, cellId, { cellId, actionSeq, actionHash, timestamp })
    }

    putAction(action: Action, dnaHash: DnaHash, agentPubKey: AgentPubKey): void {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const key = hashKey(action.actionHash)
        this.write(this.actions, key, { action, cellId })
        this.append(this.actionSeqs, cellId, key)
        if (isEntryAction(action)) {
            this.append(this.actionsByEntry, `${cellId}|${hashKey(action.entryHash)}`, key)
        }
    }

    getAction(actionHash: ActionHash): Action | null {
        return this.actions.get(hashKey(actionHash))?.action ?? null
    }

    queryActions(
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
        filter?: { actionType?: string },
    ): Action[] {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const keys = this.actionSeqs.get(cellId) ?? []
        const out: Action[] = []
        for (const key of keys) {
            const row = this.actions.get(key)
            if (row && (!filter?.actionType || row.action.actionType === filter.actionType)) {
                out.push(row.action)
            }
        }
        return out
    }

    getAllRecords(
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
    ): Array<{ action: Action; entry: StoredEntry | null }> {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const keys = this.actionSeqs.get(cellId) ?? []
        return keys.map((key: string) => {
            const action = this.actions.get(key).action as Action
            const entry = isEntryAction(action) ? this.getEntry(action.entryHash) : null
            return { action, entry }
        })
    }

    getActionByEntryHash(entryHash: EntryHash): Action | null {
        const want = `|${hashKey(entryHash)}`
        for (const [key, actionKeys] of this.actionsByEntry as Map<string, string[]>) {
            if (key.endsWith(want) && actionKeys.length > 0) {
                return this.actions.get(actionKeys[0]).action
            }
        }
        return null
    }

    putEntry(entry: StoredEntry, _dnaHash: DnaHash, _agentPubKey: AgentPubKey): void {
        this.write(this.entries, hashKey(entry.entryHash), entry)
    }

    getEntry(entryHash: EntryHash): StoredEntry | null {
        return this.entries.get(hashKey(entryHash)) ?? null
    }

    getRecord(actionHash: ActionHash): StoredRecord | null {
        const action = this.getAction(actionHash)
        if (!action) return null
        const entry = isEntryAction(action) ? this.getEntry(action.entryHash) : null
        return { actionHash, action, entry: entry ?? undefined } as StoredRecord
    }

    getDetails(
        entryHash: EntryHash,
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
    ): RecordDetails | null {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const keys = this.actionsByEntry.get(`${cellId}|${hashKey(entryHash)}`) ?? []
        let originating: Action | null = null
        for (const key of keys) {
            const action = this.actions.get(key)?.action as Action
            if (action.actionType === 'Create' || action.actionType === 'Update') {
                originating = action
                break
            }
        }
        if (!originating) return null
        const entry = this.getEntry(entryHash)
        if (!entry) return null

        const updates: Array<{ updateHash: Uint8Array; updateAction: UpdateAction }> = []
        const deletes: Array<{ deleteHash: Uint8Array; deleteAction: DeleteAction }> = []
        for (const key of this.actionSeqs.get(cellId) ?? []) {
            const action = this.actions.get(key)?.action as Action
            if (
                action.actionType === 'Update' &&
                hashKey((action as UpdateAction).originalEntryHash) === hashKey(entryHash)
            ) {
                updates.push({ updateHash: action.actionHash, updateAction: action as UpdateAction })
            }
            if (
                action.actionType === 'Delete' &&
                hashKey((action as DeleteAction).deletesEntryHash) === hashKey(entryHash)
            ) {
                deletes.push({ deleteHash: action.actionHash, deleteAction: action as DeleteAction })
            }
        }

        return {
            record: { actionHash: originating.actionHash, action: originating, entry },
            validationStatus: 'Valid',
            updates,
            deletes,
        }
    }

    getEntryDetails(
        entryHash: EntryHash,
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
    ): EntryDetails | null {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const entry = this.getEntry(entryHash)
        if (!entry) return null

        const actions: Array<{ actionHash: ActionHash; action: CreateAction | UpdateAction }> = []
        for (const key of this.actionsByEntry.get(`${cellId}|${hashKey(entryHash)}`) ?? []) {
            const action = this.actions.get(key)?.action as Action
            if (action.actionType === 'Create' || action.actionType === 'Update') {
                actions.push({
                    actionHash: action.actionHash as ActionHash,
                    action: action as CreateAction | UpdateAction,
                })
            }
        }

        const updates: Array<{ updateHash: ActionHash; updateAction: UpdateAction }> = []
        const deletes: Array<{ deleteHash: ActionHash; deleteAction: DeleteAction }> = []
        for (const key of this.actionSeqs.get(cellId) ?? []) {
            const action = this.actions.get(key)?.action as Action
            if (
                action.actionType === 'Update' &&
                hashKey((action as UpdateAction).originalEntryHash) === hashKey(entryHash)
            ) {
                updates.push({ updateHash: action.actionHash, updateAction: action as UpdateAction })
            }
            if (
                action.actionType === 'Delete' &&
                hashKey((action as DeleteAction).deletesEntryHash) === hashKey(entryHash)
            ) {
                deletes.push({ deleteHash: action.actionHash, deleteAction: action as DeleteAction })
            }
        }

        return {
            entry,
            actions,
            rejectedActions: [],
            deletes,
            updates,
            entryDhtStatus: deletes.length > 0 ? 'Dead' : 'Live',
        }
    }

    putLink(link: Link, dnaHash: DnaHash, agentPubKey: AgentPubKey): void {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const key = hashKey(link.createLinkHash)
        this.write(this.links, `${cellId}|${key}`, link)
        this.append(this.linksByBase, `${cellId}|${hashKey(link.baseAddress)}`, key)
    }

    getLinks(
        baseAddress: AnyDhtHash,
        dnaHash: DnaHash,
        agentPubKey: AgentPubKey,
        linkType?: number,
    ): Link[] {
        const cellId = this.cellId(dnaHash, agentPubKey)
        const keys = this.linksByBase.get(`${cellId}|${hashKey(baseAddress)}`) ?? []
        const out: Link[] = []
        for (const key of keys) {
            const link = this.links.get(`${cellId}|${key}`) as Link | undefined
            if (link && !link.deleted && (linkType === undefined || link.linkType === linkType)) {
                out.push(link)
            }
        }
        return out
    }

    deleteLink(createLinkHash: ActionHash, deleteHash: ActionHash): void {
        for (const [key, link] of this.links as Map<string, Link>) {
            if (hashKey(link.createLinkHash) === hashKey(createLinkHash)) {
                this.write(this.links, key, { ...link, deleted: true, deleteHash })
            }
        }
    }

    clear(): void {
        for (const map of [
            this.chainHeads,
            this.actions,
            this.actionSeqs,
            this.actionsByEntry,
            this.entries,
            this.links,
            this.linksByBase,
        ]) {
            map.clear()
        }
        this.txJournal = null
    }
}
