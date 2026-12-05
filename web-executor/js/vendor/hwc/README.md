# Vendored holo-web-conductor sources

Snapshot of https://github.com/Holo-Host/holo-web-conductor (CAL-1.0) at
commit `0c391226e78769d44ccb4661881ed8998b15f903` (v0.2.0 workspace line).

What is vendored: `packages/shared/src` → `shared/src`, `packages/lair/src`
→ `lair/src`, `packages/core/src` → `core/src` (test files excluded).

Re-vendor: `node /path/to/vendor-hwc.mjs` (script lives in the experiment
scratch dir; it copies the sources, rewrites `@hwc/*`/`@holo-host/lair`
specifiers to relative `.ts` paths, splits type-vs-value imports, and
applies small erasable-TypeScript patches — enums become const objects and
constructor parameter properties become explicit fields — so Node's
strip-only TS mode can run the tree as-is). `mnemonic.ts` also gets its
`@scure/bip39/wordlists/english.js` specifier patched to the 1.6 `exports`
form.
