// deno test --allow-read --allow-env bootstrap-languages/universe-build.test.ts
import { universeProfile, replaceTokens } from "./universe-build.ts";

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

Deno.test("each universe's tokens become its own URLs from universes.json", () => {
  for (const universe of ["development", "staging", "production", "local"]) {
    const profile = universeProfile(universe);
    equal(
      replaceTokens('"@ad4m-universe:linkServer@"', universe, profile),
      `"${(profile.linkServer as string).replace(/\/+$/, "")}"`,
    );
  }
});

Deno.test("an unknown universe is refused", () => {
  throws(() => universeProfile("testnet"), /no such universe/);
});

Deno.test("a missing, malformed or plain-http URL is refused, a trailing slash dropped", () => {
  const dev = universeProfile("development");
  throws(() => replaceTokens("@ad4m-universe:nothing@", "development", dev), /no URL field/);
  throws(() => replaceTokens("@ad4m-universe:linkServer@", "development", { ...dev, linkServer: "nope" }), /no valid URL/);
  throws(
    () => replaceTokens("@ad4m-universe:linkServer@", "development", { ...dev, linkServer: "http://link.example" }),
    /not https/,
  );
  equal(
    replaceTokens("@ad4m-universe:linkServer@/x", "development", { ...dev, linkServer: "https://g.example/" }),
    "https://g.example/x",
  );
});

Deno.test("the local universe may use loopback http", () => {
  equal(
    replaceTokens("@ad4m-universe:linkServer@", "local", { linkServer: "http://127.0.0.1:3456" }),
    "http://127.0.0.1:3456",
  );
});
