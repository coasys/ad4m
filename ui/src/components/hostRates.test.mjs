// Run with `node --test src/components/hostRates.test.mjs` (Node 23.6+ strips hostRates.ts's
// types). Covers the sync of the saved host rates with the model list.
import assert from "node:assert/strict";
import { test } from "node:test";
import { DEFAULT_LINK_PRICE, DEFAULT_TOKEN_PRICE, syncRates } from "./hostRates.ts";

const saved = [
  { description: "link write", priceInHOT: 1 },
  { description: "llama", priceInHOT: 7 },
];

test("rates loaded before the model list keep every saved model rate", () => {
  assert.deepEqual(syncRates(saved, null), { rates: saved, changed: false });
});

test("a loaded model list keeps the rates of its models and adds defaults for new ones", () => {
  assert.deepEqual(syncRates(saved, ["llama", "qwen"]), {
    rates: [...saved, { description: "qwen", priceInHOT: DEFAULT_TOKEN_PRICE }],
    changed: true,
  });
});

test("a loaded model list drops the rates of deleted models", () => {
  assert.deepEqual(syncRates(saved, []), { rates: [saved[0]], changed: true });
});

test("a legacy per-token entry becomes its model's rate", () => {
  assert.deepEqual(syncRates([{ description: "llama (per token)", priceInHOT: 3 }], ["llama"]), {
    rates: [
      { description: "llama", priceInHOT: 3 },
      { description: "link write", priceInHOT: DEFAULT_LINK_PRICE },
    ],
    changed: true,
  });
});
