/**
 * `perspectiveSyncMissing`: which of the links the executor asks about this cell's source chain
 * does not hold. The executor asks only about links its own agents wrote, so the question is
 * whether this cell committed them (zome `missing`), not what the room holds: a `render()` of the
 * room costs the whole neighbourhood in this language's single isolate.
 */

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

/**
 * The links of `links` the cell lacks, as the executor sent them, or null when that is unknown
 * (the zome call failed or answered something else). `ask` is the zome call `missing`.
 */
export async function missingLinks(
    links: any[],
    ask: (prepared: object[]) => Promise<unknown>,
): Promise<any[] | null> {
    if (links.length === 0) return [];
    let answer: unknown;
    try {
        answer = await ask(links.map(prepareLink));
    } catch (e) {
        console.error("[p-diff-sync] missing error:", e);
        return null;
    }
    if (!Array.isArray(answer)) return null;
    const lacking = new Set(answer.map(linkKey));
    return links.filter((link) => lacking.has(linkKey(prepareLink(link))));
}
