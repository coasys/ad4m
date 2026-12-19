// deno test --allow-read --allow-env bootstrap-languages/network-build.test.ts
import { networkProfile, replaceTokens } from "./network-build.ts";

function throws(fn: () => unknown, pattern: RegExp) {
  try {
    fn();
  } catch (e) {
    if (!pattern.test(String(e))) throw new Error(`${e} does not match ${pattern}`);
    return;
  }
  throw new Error(`did not throw (${pattern})`);
}

function equal(actual: unknown, expected: unknown) {
  if (actual !== expected) throw new Error(`${JSON.stringify(actual)} !== ${JSON.stringify(expected)}`);
}

Deno.test("each network's tokens become its own URLs from networks.json", () => {
  for (const network of ["development", "staging", "production", "local"]) {
    const profile = networkProfile(network);
    equal(
      replaceTokens('"@ad4m-network:linkServer@"', network, profile),
      `"${(profile.linkServer as string).replace(/\/+$/, "")}"`,
    );
  }
});

Deno.test("an unknown network is refused", () => {
  throws(() => networkProfile("testnet"), /no such network/);
});

Deno.test("a missing, malformed or plain-http URL is refused, a trailing slash dropped", () => {
  const dev = networkProfile("development");
  throws(() => replaceTokens("@ad4m-network:nothing@", "development", dev), /no URL field/);
  throws(() => replaceTokens("@ad4m-network:linkServer@", "development", { ...dev, linkServer: "nope" }), /no valid URL/);
  throws(
    () => replaceTokens("@ad4m-network:linkServer@", "development", { ...dev, linkServer: "http://link.example" }),
    /not https/,
  );
  equal(
    replaceTokens("@ad4m-network:linkServer@/x", "development", { ...dev, linkServer: "https://g.example/" }),
    "https://g.example/x",
  );
});

Deno.test("the local network may use loopback http", () => {
  equal(
    replaceTokens("@ad4m-network:linkServer@", "local", { linkServer: "http://127.0.0.1:3456" }),
    "http://127.0.0.1:3456",
  );
});
