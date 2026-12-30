import { readFileSync } from "node:fs";

/**
 * The membrane check of a write (section 18 of `docs-src/identity/did-scid-coasys-1.md`): the
 * header `X-Coasys-Membrane` carries a pass that the identity store signed for an identity it
 * admitted, and a request signature by the device key the pass names. The rule is the Rust code
 * of `ad4m-identity-core/src/membrane.rs`, run as `@coasys/identity-wasm`. The server loads the
 * package at start (`loadMembrane`), and only when it checks a membrane: `tsc` and a server
 * without store keys do not need the package.
 */

/** The two functions this file uses from the package `pnpm --filter @coasys/identity-wasm build` makes. */
interface IdentityWasm {
  initSync(input: { module: Uint8Array }): unknown;
  verifyMembrane(
    header: string,
    aud: string,
    method: string,
    path: string,
    body: Uint8Array,
    now: number,
    storeKeys: string[]
  ): unknown;
}

const PACKAGE_DIR = new URL("../../identity-wasm/pkg/", import.meta.url);

let wasm: IdentityWasm | undefined;

/**
 * Loads `@coasys/identity-wasm` from `packageDir` (default: the package of this checkout). Call it
 * once before the first `verifyMembrane`. Fails with a message that names the build command when
 * the package is missing.
 */
export async function loadMembrane(packageDir: URL = PACKAGE_DIR): Promise<void> {
  if (wasm) return;
  try {
    const loaded = (await import(new URL("identity.js", packageDir).href)) as IdentityWasm;
    loaded.initSync({ module: new Uint8Array(readFileSync(new URL("identity_bg.wasm", packageDir))) });
    wasm = loaded;
  } catch (e) {
    throw new Error(
      `The membrane check needs the package @coasys/identity-wasm, and it did not load from ${packageDir.pathname}: build it with \`pnpm --filter @coasys/identity-wasm build\`, or start the server without membrane store keys (${(e as Error).message}).`
    );
  }
}

export const MEMBRANE_HEADER = "x-coasys-membrane";

export interface MembranePass {
  did: string;
  key: string;
  exp: number;
}

/** The name of a failed check: `malformed`, `pass-expired`, `audience`, ... (the vectors pin them). */
export class MembraneError extends Error {
  constructor(readonly reason: string, detail: string) {
    super(detail);
  }
}

/** What the server knows about the write it checks. */
export interface Expected {
  /** The service's own host name, with the port when the URL has one. */
  aud: string;
  method: string;
  /** The path as received, without the query. */
  path: string;
  body: Uint8Array;
  /** Unix seconds. */
  now: number;
  /** The identity store's multikeys. */
  storeKeys: readonly string[];
}

/** The keys of `--membrane-store-keys` and `MEMBRANE_STORE_KEYS`: comma-separated multikeys. */
export function parseStoreKeys(list: string | undefined): string[] {
  return (list ?? "")
    .split(",")
    .map((key) => key.trim())
    .filter(Boolean);
}

/**
 * Checks the header of a write and answers the pass, the identity the write is for. Throws a
 * `MembraneError` that names the failed check. `loadMembrane` must have run. Two Ed25519 verifies, no call to the store.
 */
export function verifyMembrane(header: string, expected: Expected): MembranePass {
  if (!wasm) throw new Error("verifyMembrane ran before loadMembrane");
  try {
    return wasm.verifyMembrane(
      header,
      expected.aud,
      expected.method,
      expected.path,
      expected.body,
      expected.now,
      [...expected.storeKeys]
    ) as MembranePass;
  } catch (e) {
    const thrown = e as { code?: unknown; reason?: unknown; detail?: unknown } | null;
    if (thrown?.code === "membrane-required" && typeof thrown.reason === "string") {
      throw new MembraneError(thrown.reason, typeof thrown.detail === "string" ? thrown.detail : thrown.reason);
    }
    throw e;
  }
}
