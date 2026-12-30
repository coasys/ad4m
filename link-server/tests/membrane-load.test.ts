import assert from "node:assert/strict";
import { test } from "node:test";
import { loadMembrane, verifyMembrane } from "../src/membrane.js";
import { buildServer } from "../src/server.js";

// Each test file runs in its own process, so the module state starts empty here.

test("a server without store keys does not load the package", async () => {
  const { app } = await buildServer({ dataDir: ":memory:", autoAdmit: false, membraneStoreKeys: [] });
  try {
    assert.throws(
      () =>
        verifyMembrane("", { aud: "x", method: "POST", path: "/", body: new Uint8Array(), now: 0, storeKeys: [] }),
      /before loadMembrane/
    );
  } finally {
    await app.close();
  }
});

test("a missing package stops the load with the build command", async () => {
  await assert.rejects(
    loadMembrane(new URL("file:///nonexistent-identity-wasm/pkg/")),
    /pnpm --filter @coasys\/identity-wasm build/
  );
});

test("a server with store keys loads the package at start", async () => {
  const { app } = await buildServer({
    dataDir: ":memory:",
    autoAdmit: false,
    membraneStoreKeys: ["z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK"],
  });
  try {
    assert.throws(
      () =>
        verifyMembrane("garbage", { aud: "x", method: "POST", path: "/", body: new Uint8Array(), now: 0, storeKeys: [] }),
      (e: unknown) => !/before loadMembrane/.test((e as Error).message)
    );
  } finally {
    await app.close();
  }
});
