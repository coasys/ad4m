/**
 * Who is the scribe: the one agent that may merge diverged revisions (the Rust zome's `pull`).
 *
 * Every agent elects from a set of keys, and the agents agree only when every agent appears in
 * every other agent's set under the same key. A peer learns an agent's key in two ways: from
 * `broadcast_author` of its revision signals, and from `get_online_agents`, which asks that
 * agent's cell for `get_online_status().did`. So an agent's key is the DID its own cell names in
 * `get_online_status` (the cell answers a local call and a remote call with the same code), and
 * it puts the same key in `broadcast_author`. The DID of the executor's main agent is the key
 * only while the cell names no DID yet: on a multi-user executor the cell names the DID of a
 * member, and the main agent's DID is a name no peer ever sees.
 *
 * Kept free of host imports so it can be unit-tested (tests/election.test.ts).
 */

/** The key this agent elects with and signs its revision signals with. */
export function electionKey(statusDid: string | null | undefined, myDid: string): string {
    return statusDid ? statusDid : myDid;
}

/** True when `myKey` is the lowest of `myKey` and `peerKeys` (byte order, as `Array.sort`). */
export function isScribe(myKey: string, peerKeys: Iterable<string>): boolean {
    const all = [...new Set([...peerKeys, myKey])].sort();
    return all[0] === myKey;
}

/**
 * The key after reading the cell's `get_online_status`: the DID it names, or `previous` (else
 * `myDid`) when the read fails, as before the cell names a DID.
 */
export async function refreshedKey(
    readStatus: () => Promise<{ did?: string | null } | null | undefined>,
    previous: string,
    myDid: string,
): Promise<string> {
    try {
        const status = await readStatus();
        return electionKey(status?.did, myDid);
    } catch (_) {
        return electionKey(previous, myDid);
    }
}
