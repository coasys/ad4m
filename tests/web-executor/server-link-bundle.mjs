// Bundles bootstrap-languages/server-link-language into one ESM file the web
// executor's `localLanguage.load` imports in the Worker.
//
// What a native executor reaches through `ad4m:host` the bundle reaches
// through `web-executor/js/ad4m-host-shim.mjs`: the build resolves the import
// specifier to the shim and bakes `__AD4M_HOST_KEY__` into it as this
// language's host key (`spec.hostKey`, default the address). @noble/* are
// inlined (they are pure crypto); `SERVER_URL` and `UID` — the language's
// `//!@ad4m-template-variable`s — are filled like `apply_template_data` does
// on publish, here with the test room's values.
//
//   const { bundleUrl } = await buildServerLinkBundle({
//       serverUrl: 'http://127.0.0.1:3456', roomId: 'room-1', hostKey: 'lang-room-1',
//   });

import { createRequire } from 'node:module';
import { mkdtemp, readFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const root = join(here, '..', '..');
const ENTRY = join(root, 'bootstrap-languages/server-link-language/index.ts');
const SIGN_EMIT_ENTRY = join(root, 'tests/web-executor/sign-emit-entry.mjs');
const SHIM = join(root, 'web-executor/js/ad4m-host-shim.mjs');

// esbuild is a workspace dependency of `connect`; the workspace root does not
// depend on it itself, and pnpm hoists no transitive copy into link-server.
const require = createRequire(join(root, 'connect/package.json'));
const esbuild = require('esbuild');

// `ad4m:host` is a synthetic module on native (the executor's
// StringModuleLoader); here the shim file plays it.
const hostPlugin = {
  name: 'ad4m-host',
  setup(build) {
    build.onResolve({ filter: /^ad4m:host$/ }, () => ({ path: SHIM }));
  },
};

// @noble/hashes 1.8's exports map has no "./esm/crypto.js", which its own
// code imports as "@noble/hashes/crypto". Resolve it by hand: the package
// directory comes from node resolution, not esbuild's exports map.
const nobleHashesPlugin = {
  name: 'noble-hashes-crypto',
  setup(build) {
    build.onResolve({ filter: /^@noble\/hashes\/crypto$/ }, (args) => {
      try {
        const req = createRequire(join(args.resolveDir, 'index.js'));
        // "./package.json" is not exported either: the package dir is the
        // last node_modules segment of the resolved entry (pnpm nests
        // node_modules inside .pnpm/<pkg>/).
        const entry = req.resolve('@noble/hashes');
        const dir = join(
          entry.slice(0, entry.lastIndexOf('node_modules')),
          'node_modules/@noble/hashes',
        );
        return { path: join(dir, 'esm/crypto.js') };
      } catch (e) {
        return { errors: [{ text: `@noble/hashes/crypto: ${e.message}` }] };
      }
    });
  },
};

// `//!@ad4m-template-variable` lines, the way `apply_template_data` fills them
// on publish (rust-executor/src/languages/mod.rs): the line after a marker is
// `<kw> <name> = <json literal>` and its initializer is replaced. esbuild's
// `define` cannot do this — it does not substitute an identifier that has a
// local declaration — so the source text is rewritten before parsing.
const MARKER = '//!@ad4m-template-variable';
const DECL = /(var|const|let)\s+([a-zA-Z0-9_-]+)/;
const templatePlugin = (values) => ({
  name: 'ad4m-template-data',
  setup(build) {
    build.onLoad({ filter: /\.ts$/ }, async (args) => {
      const source = await readFile(args.path, 'utf8');
      const lines = source.split('\n');
      for (let i = 0; i + 1 < lines.length; i++) {
        if (!lines[i].includes(MARKER)) continue;
        const match = DECL.exec(lines[i + 1]);
        if (match && values[match[2]] !== undefined) {
          lines[i + 1] = `${match[1]} ${match[2]} = ${JSON.stringify(values[match[2]])}`;
        }
      }
      return { contents: lines.join('\n'), loader: 'ts' };
    });
  },
});

/**
 * Builds the bundle; resolves to `{ bundleUrl, path, source }` of a file
 * under the OS temp dir. `hostKey` is the key `ad4m-host-shim.mjs` looks
 * its host up under — default the language's address, as
 * `localLanguage.load` does.
 *
 * `keepHostExternal: true` instead builds the *fetched* source shape: no
 * shim inlined and no host key baked — the bundle keeps its bare
 * `import … from "ad4m:host"` specifier, which the Worker's install loader
 * rewrites to its own shim keyed under the language's address. That is
 * the source an install-by-address serves: the same bytes go into the
 * language store and the address hashes over them.
 */
export async function buildServerLinkBundle({
  serverUrl, roomId, hostKey, outDir, keepHostExternal = false,
}) {
  const dir = outDir ?? (await mkdtemp(join(tmpdir(), 'ad4m-sll-bundle-')));
  const path = join(dir, `server-link-language-${hostKey ?? roomId}.mjs`);
  await esbuild.build({
    entryPoints: [ENTRY],
    bundle: true,
    format: 'esm',
    platform: 'neutral',
    target: 'es2022',
    outfile: path,
    logLevel: 'warning',
    plugins: [
      nobleHashesPlugin,
      ...(keepHostExternal ? [] : [hostPlugin]),
      templatePlugin({ SERVER_URL: serverUrl, UID: roomId }),
    ],
    external: keepHostExternal ? ['ad4m:host'] : [],
    define: keepHostExternal ? {} : {
      __AD4M_HOST_KEY__: JSON.stringify(hostKey ?? roomId),
    },
  });
  const source = await readFile(path, 'utf8');
  return { bundleUrl: pathToFileURL(path).href, path, source };
}

/**
 * Builds the instrumented sign/emit language the signing case loads:
 * `tests/web-executor/sign-emit-entry.mjs` against the same `ad4m:host` shim,
 * with the room's auth URL baked in. `hostKey` is the language's address, as
 * `localLanguage.load` keys it.
 */
export async function buildSignEmitBundle({ serverUrl, roomId, hostKey, outDir }) {
  const dir = outDir ?? (await mkdtemp(join(tmpdir(), 'ad4m-sign-emit-bundle-')));
  const path = join(dir, `sign-emit-language-${hostKey ?? roomId}.mjs`);
  await esbuild.build({
    entryPoints: [SIGN_EMIT_ENTRY],
    bundle: true,
    format: 'esm',
    platform: 'neutral',
    target: 'es2022',
    outfile: path,
    logLevel: 'warning',
    plugins: [hostPlugin],
    define: {
      __AD4M_HOST_KEY__: JSON.stringify(hostKey ?? roomId),
      __SIGN_EMIT_SERVER__: JSON.stringify(serverUrl),
      __SIGN_EMIT_ROOM__: JSON.stringify(roomId),
    },
  });
  return { bundleUrl: pathToFileURL(path).href, path };
}
