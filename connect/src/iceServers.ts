/** Validation of the "Calls" ICE-server setting (the executor's `IceServerSetting`: `urls` is required). */

const URL_RE = /^(stun|turn|turns):\S+$/i;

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
  for (const u of urls) {
    if (typeof u !== 'string' || !URL_RE.test(u)) {
      return { entry: null, error: `"urls" entries must be stun:, turn: or turns: URLs (got ${JSON.stringify(u)})` };
    }
  }
  for (const k of ['username', 'credential'] as const) {
    if (e[k] !== undefined && typeof e[k] !== 'string') {
      return { entry: null, error: `"${k}" must be a string` };
    }
  }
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
