import { Ad4mModel } from "./Ad4mModel";
import { Model, Property } from "./decorators";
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

  it("keeps an array snapshot distinct from an ordinary object with the array tag", () => {
    const array = snapshotOf(["x"], true);
    const object = snapshotOf({ jsonArray: '["x"]' }, true);
    expect(sameValue(array, object)).toBe(false);
    // An unchanged ordinary object still matches itself.
    expect(sameValue(object, snapshotOf({ jsonArray: '["x"]' }, true))).toBe(true);
  });
});

describe("changedFields when a property-only array is replaced by its snapshot tag", () => {
  @Model({ name: "ArrayTag" })
  class ArrayTag extends Ad4mModel {
    @Property({ through: "snap://items" })
    items: any = undefined;
  }

  it("reports the field and save writes the replacement", async () => {
    const perspective = { uuid: "p", mutate: jest.fn(async () => ({ ids: [] })) } as any;
    const row = new ArrayTag(perspective, "snap://1");
    row.items = ["x"];
    (row as any).takeSnapshot();
    row.items = { jsonArray: '["x"]' };

    const changedFields = row.changedFields();
    await row.save("batch-1");
    expect({
      changedFields,
      mutateCalls: perspective.mutate.mock.calls.length,
      set: perspective.mutate.mock.calls[0]?.[0]?.[0]?.set,
    }).toEqual({
      changedFields: ["items"],
      mutateCalls: 1,
      set: { items: { jsonArray: '["x"]' } },
    });
  });
});
