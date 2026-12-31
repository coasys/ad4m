// Run with `node --test src/components/unytInstallHelpers.test.mjs` (Node 23.6+ strips
// unytInstallHelpers.ts's types). Covers when the hosting page polls the Unyt DNA install.
import assert from "node:assert/strict";
import { test } from "node:test";
import { pollsUnytInstall, unytViewFromStatus } from "./unytInstallHelpers.ts";

const polling = { hasClient: true, joinStatus: "done", installed: false, installError: null, reinstalling: false };

test("an install that runs after a join is polled", () => {
  assert.equal(pollsUnytInstall(polling), true);
});

test("a reinstall that runs is not polled: the old install error would come back", () => {
  assert.equal(pollsUnytInstall({ ...polling, reinstalling: true }), false);
});

test("the poll stops at an install, an install error, or no join", () => {
  assert.equal(pollsUnytInstall({ ...polling, installed: true }), false);
  assert.equal(pollsUnytInstall({ ...polling, installError: "boom" }), false);
  assert.equal(pollsUnytInstall({ ...polling, joinStatus: "none" }), false);
  assert.equal(pollsUnytInstall({ ...polling, hasClient: false }), false);
});

test("a page opened while the install of a stored provision runs keeps polling it", () => {
  assert.deepEqual(unytViewFromStatus({ installed: null, installError: null, joined: true }), {
    joinStatus: "done",
    installed: false,
    installError: null,
  });
});

test("a page opened after a failed install shows the failure", () => {
  assert.deepEqual(unytViewFromStatus({ installed: null, installError: "boom", joined: true }), {
    joinStatus: "done",
    installed: false,
    installError: "Unyt DNA installation failed: boom",
  });
});

test("an installed DNA shows the wallet; no provision leaves the join form", () => {
  assert.deepEqual(unytViewFromStatus({ installed: "0.61.0", installError: null, joined: true }), {
    joinStatus: "done",
    installed: true,
    installError: null,
  });
  assert.deepEqual(unytViewFromStatus({ installed: null, installError: null, joined: false }), {
    joinStatus: "none",
    installed: false,
    installError: null,
  });
});
