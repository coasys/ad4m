import * as esbuild from "https://deno.land/x/esbuild@v0.17.18/mod.js";
// Import the WASM build on platforms where running subprocesses is not
// permitted, such as Deno Deploy, or when running without `--allow-run`.
// import * as esbuild from "https://deno.land/x/esbuild@v0.17.18/wasm.js";

import { denoPlugins } from "https://deno.land/x/esbuild_deno_loader@0.7.0/mod.ts";

// Resolve `@coasys/ad4m-ldk` to its compiled lib in the workspace. The
// Deno esbuild plugin does not consult the workspace's node_modules and
// claims the resolve pass first, so we install a tiny upstream plugin
// that short-circuits the workspace alias before denoPlugins sees it.
const ad4mLdkEntry = new URL(
  "../../ad4m-ldk/js/lib/index.js",
  import.meta.url,
).pathname;

const ad4mLdkAliasPlugin = {
  name: "ad4m-ldk-alias",
  setup(build: any) {
    build.onResolve({ filter: /^ad4m:host$/ }, () => ({
      path: "ad4m:host",
      external: true,
    }));
    build.onResolve({ filter: /^@coasys\/ad4m-ldk$/ }, () => ({
      path: ad4mLdkEntry,
      namespace: "file",
    }));
  },
};

// The @noble libraries seal messages (src/seal.ts) and must be bundled in:
// the Deno sandbox has no package manager. Resolve them from this package's
// node_modules, as bootstrap-languages/server-link-language/esbuild.ts does.
const nobleResolverPlugin = {
  name: "noble-crypto-resolver",
  setup(build: any) {
    // The browser entry of @noble/hashes/crypto uses globalThis.crypto; the
    // Node entry imports bare "crypto", which the Deno sandbox rejects.
    build.onResolve({ filter: /^@noble\/hashes\/crypto$/ }, () => {
      const resolvedUrl = import.meta.resolve("@noble/hashes");
      const basePath = new URL(resolvedUrl).pathname.replace(/\/esm\/index\.js$/, "");
      return { path: `${basePath}/esm/crypto.js`, namespace: "file" };
    });
    build.onResolve({ filter: /^@noble\// }, (args: any) => {
      const resolvedUrl = import.meta.resolve(args.path);
      return { path: new URL(resolvedUrl).pathname, namespace: "file" };
    });
  },
};

const result = await esbuild.build({
  plugins: [ad4mLdkAliasPlugin, nobleResolverPlugin, ...denoPlugins()],
  entryPoints: ['index.ts'],
  outfile: 'build/bundle.js',
  bundle: true,
  platform: 'node',
  target: 'deno1.32.4',
  format: 'esm',
  globalName: 'direct.message.language',
  charset: 'ascii',
  legalComments: 'inline'
});
console.log(result.outputFiles);

esbuild.stop();
