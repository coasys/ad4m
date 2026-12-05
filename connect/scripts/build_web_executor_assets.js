// The files "Run ADAM in this browser" fetches at runtime, into dist/ad4m-web-executor/:
//   worker.js, web_executor_bg.wasm, brotli_wasm_bg.wasm, ad4m-host-shim.mjs,
//   mainnet_seed.json
// By default Connect resolves them itself from the @coasys/ad4m-executor package of its own
// commit or version (web-executor/npm's build runs this script); an app that serves a copy of
// the directory itself points `webExecutor.assetBaseUrl` at it. Needs, from the repo root:
//   bash scripts/web-executor/build.sh web        (web-executor/pkg/web)
//   (cd web-executor/js && npm ci)                (brotli-wasm)
// Usage: node scripts/build_web_executor_assets.js [outDir]
const esbuild = require("esbuild");
const fs = require("fs");
const path = require("path");

const root = path.resolve(__dirname, "../..");
const out = path.resolve(process.argv[2] || path.join(__dirname, "../dist/ad4m-web-executor"));
const glue = path.join(root, "web-executor/pkg/web");
const brotli = path.join(root, "web-executor/js/node_modules/brotli-wasm/pkg.web/brotli_wasm_bg.wasm");
const mainnetSeed = path.join(root, "rust-executor/src/mainnet_seed.json");

for (const [file, hint] of [
  [path.join(glue, "web_executor_bg.wasm"), "bash scripts/web-executor/build.sh web"],
  [brotli, "(cd web-executor/js && npm ci)"],
]) {
  if (!fs.existsSync(file)) {
    console.error(`missing ${path.relative(root, file)}: run ${hint} from the repo root`);
    process.exit(1);
  }
}

fs.mkdirSync(out, { recursive: true });
esbuild
  .build({
    entryPoints: [path.join(root, "web-executor/js/browser-worker.ts")],
    bundle: true,
    format: "esm",
    platform: "browser",
    target: "es2022",
    minify: process.env.NODE_ENV === "production",
    outfile: path.join(out, "worker.js"),
  })
  .then(() => {
    // The glue fetches its Wasm at new URL('web_executor_bg.wasm', import.meta.url), brotli-wasm's
    // web glue its own, and local languages import the host shim: all next to worker.js.
    fs.copyFileSync(path.join(glue, "web_executor_bg.wasm"), path.join(out, "web_executor_bg.wasm"));
    fs.copyFileSync(brotli, path.join(out, "brotli_wasm_bg.wasm"));
    fs.copyFileSync(path.join(root, "web-executor/js/ad4m-host-shim.mjs"), path.join(out, "ad4m-host-shim.mjs"));
    // The mainnet bootstrap seed: Connect fetches it at boot from mainnet_seed.json
    // next to worker.js and passes it to the core as `config.seed`.
    fs.copyFileSync(mainnetSeed, path.join(out, "mainnet_seed.json"));
    console.log(`web executor assets in ${path.relative(process.cwd(), out)}`);
  })
  .catch((e) => { console.error(e); process.exit(1); });
