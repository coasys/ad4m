/** Validation of the "Calls" ICE-server setting (the executor's `IceServerSetting`: `urls` is required). */

const HOST_RE = /^(?:\[[0-9A-Fa-f:.]+\]|[A-Za-z0-9._~%-]+)$/;

/** The URL scheme (case-insensitive, RFC 3986) as stun/turn/turns, or null. Host and credentials are untouched. */
export function iceScheme(u: string): 'stun' | 'turn' | 'turns' | null {
  const m = /^(stun|turn|turns):/i.exec(u);
  return m ? (m[1].toLowerCase() as 'stun' | 'turn' | 'turns') : null;
}

/**
 * RFC 7064/7065 grammar: `stun:|turn:|turns:` host [`:` port 1-65535] and, for turn/turns only,
 * an optional `?transport=udp|tcp`. IPv6 hosts are bracketed.
 */
export function isValidIceUrl(u: string): boolean {
  const scheme = iceScheme(u);
  if (scheme === null) return false;
  const m = /^[A-Za-z]+:([^?]*)(?:\?(.*))?$/.exec(u);
  if (!m) return false;
  const hostPort = m[1];
  const query = m[2];
  if (query !== undefined) {
    if (scheme === 'stun' || !/^transport=(udp|tcp)$/i.test(query)) return false;
  }
  const pm = /^(.*?)(?::(\d+))?$/.exec(hostPort);
  if (!pm) return false;
  let host = pm[1];
  let port = pm[2];
  // A bare IPv6 literal would be split above; only the bracketed form is valid.
  if (hostPort.startsWith('[')) {
    const close = hostPort.indexOf(']');
    if (close < 0) return false;
    host = hostPort.slice(0, close + 1);
    const rest = hostPort.slice(close + 1);
    if (rest === '') port = undefined;
    else if (/^:\d+$/.test(rest)) port = rest.slice(1);
    else return false;
  }
  if (!HOST_RE.test(host)) return false;
  if (port !== undefined) {
    const n = Number(port);
    if (port.length > 5 || n < 1 || n > 65535) return false;
  }
  return true;
}

export type IceValidation = { servers: Record<string, unknown>[]; error: null } | { servers: null; error: string };

/** Check one entry; returns the normalized entry (`urls` always an array) or an error. */
export function validateIceEntry(entry: unknown): { entry: Record<string, unknown>; error: null } | { entry: null; error: string } {
  if (entry === null || typeof entry !== 'object' || Array.isArray(entry)) {
    return { entry: null, error: 'must be an object with "urls"' };
  }
  const e = entry as Record<string, unknown>;
  const raw = e.urls;
  const urls = typeof raw === 'string' ? [raw] : raw;
  if (!Array.isArray(urls) || urls.length === 0) {
    return { entry: null, error: '"urls" must be a non-empty string or array' };
  }
  for (let i = 0; i < urls.length; i++) {
    const u = urls[i];
    if (typeof u !== 'string') return { entry: null, error: `"urls"[${i}] must be a string` };
    if (!isValidIceUrl(u)) {
      return { entry: null, error: `"urls"[${i}] is not a valid stun:/turn:/turns: URL (host, port 1-65535, turn ?transport=udp|tcp)` };
    }
  }
  for (const k of ['username', 'credential', 'secret'] as const) {
    if (e[k] !== undefined && e[k] !== null && typeof e[k] !== 'string') {
      return { entry: null, error: `"${k}" must be a string` };
    }
  }
  // An empty secret is refused here and by the executor's config parsing, so the probe's
  // truthiness check and Rust's `Some` agree on what an absent secret is.
  if (e.secret === '') return { entry: null, error: '"secret" must not be empty' };
  return { entry: { ...e, urls: [...urls] }, error: null };
}

/** Validate a whole list; the first bad entry names its index. */
export function validateIceServers(servers: unknown): IceValidation {
  if (!Array.isArray(servers)) return { servers: null, error: 'ICE servers must be a JSON array' };
  const out: Record<string, unknown>[] = [];
  for (let i = 0; i < servers.length; i++) {
    const r = validateIceEntry(servers[i]);
    if (r.error !== null) return { servers: null, error: `Entry ${i}: ${r.error}` };
    out.push(r.entry);
  }
  return { servers: out, error: null };
}
