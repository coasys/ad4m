// Mirrors connect/src/iceProbe.ts's safeIceEndpoint (connect does not depend on core's internals).

/**
 * An ICE URL reduced to what is safe to show or log: its scheme, host and
 * port. Userinfo (`turn:user:pass@host`), the query (`?transport=…`, or a
 * token someone pasted there) and anything else are dropped; a URL that does
 * not parse is reported as such, never echoed.
 */
export function safeIceEndpoint(url: unknown): string {
    if (typeof url !== "string") return "(not a URL)";
    const match = /^(stuns?|turns?):(?:\/\/)?(?:[^@/?#]*@)?([^?#/]*)/i.exec(url.trim());
    if (!match) return "(unrecognised ICE URL)";
    const hostPort = match[2];
    // Hostnames, IPv4, bracketed IPv6, and a port — nothing else gets through.
    if (!/^(\[[0-9a-f:.]+\]|[a-z0-9.-]+)(:\d{1,5})?$/i.test(hostPort)) return `${match[1].toLowerCase()}:(unparsable host)`;
    return `${match[1].toLowerCase()}:${hostPort}`;
}
