import { sameValue, snapshotOf } from "./hydration";

describe("snapshotOf (property-only arrays)", () => {
  it("keeps an array snapshot distinct from a scalar string with the same text", () => {
    const array = snapshotOf(["x"], true);
    const scalar = snapshotOf('["x"]', true);
    expect(sameValue(array, scalar)).toBe(false);
  });

  it("treats an unchanged array as equal and a reordered one as different", () => {
    expect(sameValue(snapshotOf([{ a: 1 }, "b"], true), snapshotOf([{ a: 1 }, "b"], true))).toBe(true);
    expect(sameValue(snapshotOf(["a", "b"], true), snapshotOf(["b", "a"], true))).toBe(false);
  });
});
