// Resolves `@coasys/ad4m-executor/browser` (the web executor's page side, the future npm package's
// `browser` entry) to its source in this repo: web-executor/js/browser.ts. Connect imports it
// dynamically, only when the user picks "Run ADAM in this browser".
//
// `executorDefines` bakes the ad4m commit the built dist was made of into browserExecutor.ts
// (`AD4M_EXECUTOR_SNAPSHOT`), so the built connect resolves the `@coasys/ad4m-executor` snapshot
// of the same commit. The snapshot publish sets the env; a release or dev build leaves it empty
// and connect reads the npm tarball of its version.
//
// It also bakes the sha512 of each executor file (`AD4M_EXECUTOR_DIGESTS`: the JSON of
// web-executor/npm/dist/digests.json, which the publish jobs build before Connect). Connect
// checks every file of a package or cross-origin source against it before running any; a
// build without it refuses those sources (same-origin `assetBaseUrl` still works).
const path = require("path");

const BROWSER_ENTRY = path.resolve(__dirname, "../../web-executor/js/browser.ts");

const DIGESTED = ["worker.js", "web_executor_bg.wasm", "brotli_wasm_bg.wasm", "ad4m-host-shim.mjs", "mainnet_seed.json", "hwc-conductor.js", "ribosome-worker.js"];

/** The define's value: the checked digests JSON, or `undefined` when the env does not set it. */
function executorDigests() {
  const raw = process.env.AD4M_EXECUTOR_DIGESTS;
  if (raw === undefined || raw.trim() === "") return "undefined";
  const digests = JSON.parse(raw);
  for (const name of DIGESTED) {
    if (!/^sha512-[A-Za-z0-9+/]{86}==$/.test(digests[name] ?? "")) {
      throw new Error(`AD4M_EXECUTOR_DIGESTS has no sha512 digest for ${name}`);
    }
  }
  return JSON.stringify(Object.fromEntries(DIGESTED.map((name) => [name, digests[name]])));
}

module.exports = {
  executorDigests,
  BROWSER_ENTRY,
  webExecutorPlugin: () => ({
    name: "ad4m-executor-browser",
    setup(build) {
      build.onResolve({ filter: /^@coasys\/ad4m-executor\/browser$/ }, () => ({ path: BROWSER_ENTRY }));
    },
  }),
  executorDefines: () => ({
    AD4M_EXECUTOR_SNAPSHOT: JSON.stringify(process.env.AD4M_EXECUTOR_SNAPSHOT ?? ""),
    AD4M_EXECUTOR_DIGESTS: executorDigests(),
  }),
};
