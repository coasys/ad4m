/**
 * The language's local state: where it is in the room's log, and the entries
 * it could not open yet. It holds no link: every inbound link goes to the
 * executor (`emitPerspectiveDiff`), which keeps the perspective.
 *
 * Key scheme:
 *   cursor              → {sequence, revision}: the last log entry applied,
 *                         and the room's revision just after it
 *   held/{sequence}     → key_version: an entry applied without its links,
 *                         as no room key this agent holds opened it yet
 *                         (see sync.ts, retryHeld)
 *
 * No cursor means the language has not read the room yet: its first pull
 * renders the room (see sync.ts).
 */

import { getStorage } from "./adapters.js";

export interface Cursor {
    sequence: number;
    /** The room's revision just after `sequence`, hex. */
    revision: string;
}

/** An entry held for a key: its sequence and the key version that opens it. */
export interface HeldEntry {
    sequence: number;
    keyVersion: number;
}

const CURSOR_KEY = "cursor";
const HELD_PREFIX = "held/";

/** The cursor, or null before the first render. */
export function getCursor(): Cursor | null {
    const raw = getStorage().get(CURSOR_KEY);
    return raw ? (JSON.parse(raw) as Cursor) : null;
}

/** The sequence of the last entry applied, 0 before the first. */
export function cursorSequence(): number {
    return getCursor()?.sequence ?? 0;
}

export function setCursor(cursor: Cursor): void {
    getStorage().put(CURSOR_KEY, JSON.stringify({ sequence: cursor.sequence, revision: cursor.revision }));
}

/** Drops the cursor and every held entry: the next pull renders the room. */
export function resetCursor(): void {
    const storage = getStorage();
    for (const key of storage.listKeys(HELD_PREFIX)) storage.delete(key);
    storage.delete(CURSOR_KEY);
}

/** Keeps entry `sequence` until key `keyVersion` opens it. */
export function hold(sequence: number, keyVersion: number): void {
    getStorage().put(HELD_PREFIX + sequence, String(keyVersion));
}

export function isHeld(sequence: number): boolean {
    return getStorage().get(HELD_PREFIX + sequence) !== null;
}

export function release(sequence: number): void {
    getStorage().delete(HELD_PREFIX + sequence);
}

/** Every held entry, by sequence. */
export function heldEntries(): HeldEntry[] {
    const storage = getStorage();
    const held: HeldEntry[] = [];
    for (const key of storage.listKeys(HELD_PREFIX)) {
        const raw = storage.get(key);
        if (raw === null) continue;
        held.push({ sequence: Number(key.slice(HELD_PREFIX.length)), keyVersion: Number(raw) });
    }
    return held.sort((a, b) => a.sequence - b.sequence);
}
