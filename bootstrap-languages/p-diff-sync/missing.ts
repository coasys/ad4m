/**
 * `perspectiveSyncMissing`: which of the links the executor asks about this cell's source chain
 * does not hold. The executor asks only about links its own agents wrote, so the question is
 * whether this cell committed them, not what the room holds: a `render()` of the room costs the
 * whole neighbourhood in this language's single isolate.
 *
 * The language answers from the links it committed itself. The zome `missing` reads the chain
 * back from its head on every call, and that read grows with the chain. The zome answers only for
 * links the language cannot judge: links older than its coverage.
 */

/** How far back the language remembers the links it committed. */
export const COMMITTED_HORIZON_MS = 60 * 60 * 1000;

/** A link as the zome takes it: an empty source, predicate or target is none. */
export function prepareLink(link: any): object {
    const data = { ...link.data };
    for (const key of ['source', 'target', 'predicate'] as const) {
        if (data[key] === "") data[key] = null;
    }
    return { ...link, data };
}

function linkKey(link: any): string {
    const data = link.data ?? {};
    return JSON.stringify([
        link.author,
        link.timestamp,
        data.source ?? null,
        data.predicate ?? null,
        data.target ?? null,
    ]);
}

/** The links this language committed since `startedAt`, kept for `COMMITTED_HORIZON_MS`. */
export class CommittedLinks {
    /** Key of a committed link, to the time of its commit (ms). Insertion order is commit order. */
    private readonly committed = new Map<string, number>();

    constructor(private readonly startedAt: number) {}

    /** Call after the zome commit succeeded. */
    record(additions: any[], now: number = Date.now()): void {
        for (const link of additions) this.committed.set(linkKey(prepareLink(link)), now);
    }

    /**
     * The links of `links` the cell lacks, as the executor sent them, or null when that is unknown
     * (the zome call failed or answered something else). `ask` is the zome call `missing`.
     *
     * A link stamped at or after the coverage start was committed at or after it, so the record
     * decides. Older links, and links whose timestamp does not parse, go to `ask` in one call.
     */
    async missing(
        links: any[],
        ask: (prepared: object[]) => Promise<unknown>,
        now: number = Date.now(),
    ): Promise<any[] | null> {
        if (links.length === 0) return [];
        const coverage = Math.max(this.startedAt, now - COMMITTED_HORIZON_MS);
        for (const [key, committedAt] of this.committed) {
            if (committedAt >= coverage) break;
            this.committed.delete(key);
        }

        const lacking = new Set<any>();
        const old: any[] = [];
        for (const link of links) {
            const stamp = Date.parse(link.timestamp);
            if (Number.isNaN(stamp) || stamp < coverage) old.push(link);
            else if (!this.committed.has(linkKey(prepareLink(link)))) lacking.add(link);
        }

        if (old.length > 0) {
            let answer: unknown;
            try {
                answer = await ask(old.map(prepareLink));
            } catch (e) {
                console.error("[p-diff-sync] missing error:", e);
                return null;
            }
            if (!Array.isArray(answer)) return null;
            const keys = new Set(answer.map(linkKey));
            for (const link of old) if (keys.has(linkKey(prepareLink(link)))) lacking.add(link);
        }
        return links.filter((link) => lacking.has(link));
    }
}
