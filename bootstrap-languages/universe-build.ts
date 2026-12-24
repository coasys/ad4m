// The universe a bootstrap language is built for, shared by every `esbuild.ts` here.
//
// Every universe has its own bootstrap languages (its own addresses, its own language-language
// bundle), so no universe's seed can resolve another universe's languages. A build is for the
// universe named by `AD4M_UNIVERSE` (development, staging, production or local); without it, for
// the build's default universe, `seeds/default-universe.txt`. The universe enters a bundle in two
// ways:
//
//   - its public service URLs from `universes.json`. A source file writes a URL it needs as a
//     token inside a string, `"@ad4m-universe:linkServer@"` or `"@ad4m-universe:bootstrapStoreGateway@/"`,
//     and the build replaces the token with the universe's value (every field of `universes.json`
//     is available, by name);
//   - a first line `// ad4m-universe: <name>`, so that a language that holds no URL (the agent
//     language, the embedding vector language) still has another address on every universe.
//
// The Holochain DNAs take the universe as their `network_seed` value `ad4m-universe-<name>` (`hc-dna-build.sh`), and the Rust
// agent language its banner (`centralized-agent-language/rust-impl/inline.mjs`), the same way.
//
// Usage in an esbuild.ts:
//
//   import { universeBuild } from "../universe-build.ts";
//   const universe = universeBuild();
//   esbuild.build({ plugins: [universe.plugin, ad4mLdkAliasPlugin, ...denoPlugins()],
//                   banner: universe.banner, ... })

const TOKEN = /@ad4m-universe:([A-Za-z]+)@/g;

/** The repository root, from the `bootstrap-languages` directory this file is in. */
const ROOT = new URL("../", import.meta.url);

/** The universe this build is for: `AD4M_UNIVERSE`, else `seeds/default-universe.txt`. */
export function buildUniverse(): string {
  const named = Deno.env.get("AD4M_UNIVERSE")?.trim();
  if (named) return named;
  return Deno.readTextFileSync(new URL("seeds/default-universe.txt", ROOT)).trim();
}

/** The `universes.json` entry of `universe`: its public URLs and keys. */
export function universeProfile(universe: string): Record<string, unknown> {
  const manifest = JSON.parse(Deno.readTextFileSync(new URL("universes.json", ROOT)));
  const profile = manifest.universes?.[universe];
  if (!profile) {
    throw new Error(
      `AD4M_UNIVERSE=${universe}: universes.json has no such universe (it has ${Object.keys(manifest.universes ?? {}).join(", ")})`,
    );
  }
  return profile;
}

/** Replaces every `@ad4m-universe:<field>@` of `source` with the profile's string field. */
export function replaceTokens(source: string, universe: string, profile: Record<string, unknown>): string {
  return source.replace(TOKEN, (_, field: string) => {
    const value = profile[field];
    if (typeof value !== "string") {
      throw new Error(`@ad4m-universe:${field}@: universes.json ${universe} has no URL field ${field}`);
    }
    requireHttps(universe, field, value);
    return value.replace(/\/+$/, "");
  });
}

/** A public service URL is https; only the `local` universe (loopback services) may use http. */
export function requireHttps(universe: string, field: string, value: string): void {
  let url: URL;
  try {
    url = new URL(value);
  } catch {
    throw new Error(`universes.json: ${universe} has no valid URL for ${field}: ${JSON.stringify(value)}`);
  }
  if (url.protocol !== "https:" && universe !== "local") {
    throw new Error(`universes.json: ${universe} ${field} is not https: ${value}`);
  }
}

/** The esbuild `plugin` and `banner` of one build. */
export function universeBuild() {
  const universe = buildUniverse();
  const profile = universeProfile(universe);
  const here = new URL(".", import.meta.url).pathname;
  return {
    universe,
    banner: { js: `// ad4m-universe: ${universe}` },
    plugin: {
      name: "ad4m-universe",
      setup(build: any) {
        // Only this repository's own sources carry tokens; remote modules and node_modules do not.
        build.onLoad({ filter: /\.ts$/, namespace: "file" }, async (args: { path: string }) => {
          if (!args.path.startsWith(here) || args.path.includes("/node_modules/")) return undefined;
          const text = await Deno.readTextFile(args.path);
          if (!text.includes("@ad4m-universe:")) return undefined;
          return {
            contents: replaceTokens(text, universe, profile),
            loader: "ts",
            resolveDir: args.path.slice(0, args.path.lastIndexOf("/")),
          };
        });
      },
    },
  };
}
