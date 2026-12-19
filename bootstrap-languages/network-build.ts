// The network a bootstrap language is built for, shared by every `esbuild.ts` here.
//
// Every network has its own bootstrap languages (its own addresses, its own language-language
// bundle), so no network's seed can resolve another network's languages. A build is for the
// network named by `AD4M_NETWORK` (development, staging, production or local); without it, for
// the build's default network, `seeds/default-network.txt`. The network enters a bundle in two
// ways:
//
//   - its public service URLs from `networks.json`. A source file writes a URL it needs as a
//     token inside a string, `"@ad4m-network:linkServer@"` or `"@ad4m-network:bootstrapStoreGateway@/"`,
//     and the build replaces the token with the network's value (every field of `networks.json`
//     is available, by name);
//   - a first line `// ad4m-network: <name>`, so that a language that holds no URL (the agent
//     language, the embedding vector language) still has another address on every network.
//
// The Holochain DNAs take the network as their `network_seed` (`hc-dna-build.sh`), and the Rust
// agent language its banner (`centralized-agent-language/rust-impl/inline.mjs`), the same way.
//
// Usage in an esbuild.ts:
//
//   import { networkBuild } from "../network-build.ts";
//   const network = networkBuild();
//   esbuild.build({ plugins: [network.plugin, ad4mLdkAliasPlugin, ...denoPlugins()],
//                   banner: network.banner, ... })

const TOKEN = /@ad4m-network:([A-Za-z]+)@/g;

/** The repository root, from the `bootstrap-languages` directory this file is in. */
const ROOT = new URL("../", import.meta.url);

/** The network this build is for: `AD4M_NETWORK`, else `seeds/default-network.txt`. */
export function buildNetwork(): string {
  const named = Deno.env.get("AD4M_NETWORK")?.trim();
  if (named) return named;
  return Deno.readTextFileSync(new URL("seeds/default-network.txt", ROOT)).trim();
}

/** The `networks.json` entry of `network`: its public URLs and keys. */
export function networkProfile(network: string): Record<string, unknown> {
  const manifest = JSON.parse(Deno.readTextFileSync(new URL("networks.json", ROOT)));
  const profile = manifest.networks?.[network];
  if (!profile) {
    throw new Error(
      `AD4M_NETWORK=${network}: networks.json has no such network (it has ${Object.keys(manifest.networks ?? {}).join(", ")})`,
    );
  }
  return profile;
}

/** Replaces every `@ad4m-network:<field>@` of `source` with the profile's string field. */
export function replaceTokens(source: string, network: string, profile: Record<string, unknown>): string {
  return source.replace(TOKEN, (_, field: string) => {
    const value = profile[field];
    if (typeof value !== "string") {
      throw new Error(`@ad4m-network:${field}@: networks.json ${network} has no URL field ${field}`);
    }
    requireHttps(network, field, value);
    return value.replace(/\/+$/, "");
  });
}

/** A public service URL is https; only the `local` network (loopback services) may use http. */
export function requireHttps(network: string, field: string, value: string): void {
  let url: URL;
  try {
    url = new URL(value);
  } catch {
    throw new Error(`networks.json: ${network} has no valid URL for ${field}: ${JSON.stringify(value)}`);
  }
  if (url.protocol !== "https:" && network !== "local") {
    throw new Error(`networks.json: ${network} ${field} is not https: ${value}`);
  }
}

/** The esbuild `plugin` and `banner` of one build. */
export function networkBuild() {
  const network = buildNetwork();
  const profile = networkProfile(network);
  const here = new URL(".", import.meta.url).pathname;
  return {
    network,
    banner: { js: `// ad4m-network: ${network}` },
    plugin: {
      name: "ad4m-network",
      setup(build: any) {
        // Only this repository's own sources carry tokens; remote modules and node_modules do not.
        build.onLoad({ filter: /\.ts$/, namespace: "file" }, async (args: { path: string }) => {
          if (!args.path.startsWith(here) || args.path.includes("/node_modules/")) return undefined;
          const text = await Deno.readTextFile(args.path);
          if (!text.includes("@ad4m-network:")) return undefined;
          return {
            contents: replaceTokens(text, network, profile),
            loader: "ts",
            resolveDir: args.path.slice(0, args.path.lastIndexOf("/")),
          };
        });
      },
    },
  };
}
