/**
 * Storing a pull's links and confirming its revision, on the language's own
 * state: `storeAndConfirm` gets the executor, the zome and the revision
 * bookkeeping handed in, so it can run under a test without the language
 * context.
 */

export function hashToHex(hash: any): string | null {
    if (!hash) return null;
    if (typeof hash === 'string') return hash;
    const bytes = hash instanceof Uint8Array ? hash : (hash.length != null ? Array.from(hash) : Object.values(hash));
    return Array.from(bytes as number[]).map((b: number) => b.toString(16).padStart(2, '0')).join('');
}

/** The language state `storeAndConfirm` reaches. */
export interface StoreAndConfirmContext {
    /** One zome call (`confirm_revision`), `holochainCall` bound to this DNA. */
    call: (fnName: string, payload: any) => Promise<any>;
    /** The executor's diff sink, when it registered one. */
    linkCallback: ((diff: any) => void | Promise<void>) | null;
    /** Record the revision `confirm_revision` moved to (`myRevision`). */
    setRevision: (hex: string | null) => void;
}

/**
 * Hands a pull's links to the executor, and only once it has stored them moves
 * the DNA's revision (`confirm_revision`). The DNA does not move the revision
 * in `pull`: if the executor drops or fails the diff, this throws before the
 * confirm, and the next gossip pulls the same links again.
 */
export async function storeAndConfirm(result: any, ctx: StoreAndConfirmContext): Promise<void> {
    if (!result?.current_revision) return;
    const revision = hashToHex(result.current_revision);
    const diff = result.diff;
    const hasLinks = diff && ((diff.additions?.length ?? 0) > 0 || (diff.removals?.length ?? 0) > 0);
    if (hasLinks) {
        if (!ctx.linkCallback) return;
        await ctx.linkCallback(diff);
    }
    if (revision === hashToHex(result.base_revision)) return;
    const moved: any = await ctx.call("confirm_revision", {
        base: result.base_revision ?? null,
        revision: result.current_revision,
    });
    if (moved) ctx.setRevision(revision);
}
