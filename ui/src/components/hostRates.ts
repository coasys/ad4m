// The host's rates in wHOT, as `runtime.hostRates` stores them, kept in step with the model list.

export type HostRate = { description: string; priceInHOT: number };

/** Defaults in wHOT (at ~$0.0004/wHOT): ~$0.0001 per link. */
export const DEFAULT_LINK_PRICE = 0.25;
/** ~$0.005 per token, average API pricing. */
export const DEFAULT_TOKEN_PRICE = 12.5;

const LEGACY_PER_TOKEN = /^(.+)\s*\(per token\)$/;

/** `rates` synced with `modelNames`: legacy "Model (per token)" entries become the model's
 *  rate, rates of deleted models go, the link rate and each new model get a default.
 *  `modelNames` is `null` until the model list and the saved rates have both loaded: the rates
 *  stay as they are, so rates that load first keep their model rates. */
export function syncRates(
  rates: HostRate[],
  modelNames: string[] | null,
): { rates: HostRate[]; changed: boolean } {
  if (modelNames === null) return { rates, changed: false };
  let parsed = [...rates];
  const validKeys = new Set(["link write", ...modelNames]);
  const has = (desc: string) => parsed.some((r) => r.description === desc);

  for (let i = parsed.length - 1; i >= 0; i--) {
    const m = LEGACY_PER_TOKEN.exec(parsed[i].description);
    if (m) {
      const plainName = m[1].trim();
      if (validKeys.has(plainName) && !has(plainName)) {
        parsed[i] = { description: plainName, priceInHOT: parsed[i].priceInHOT };
      } else {
        parsed.splice(i, 1);
      }
    }
  }

  const before = parsed.length;
  parsed = parsed.filter((r) => validKeys.has(r.description));
  let changed = parsed.length !== before;
  if (!has("link write")) {
    parsed.push({ description: "link write", priceInHOT: DEFAULT_LINK_PRICE });
    changed = true;
  }
  for (const name of modelNames) {
    if (!has(name)) {
      parsed.push({ description: name, priceInHOT: DEFAULT_TOKEN_PRICE });
      changed = true;
    }
  }
  return { rates: parsed, changed };
}
