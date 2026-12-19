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

describe("property-only array of cyclic objects", () => {
  @Model({ name: "CyclicItems" })
  class CyclicItems extends Ad4mModel {
    @Property({ through: "cyc://items" })
    items: any = undefined;
  }

  function cycle(): any {
    const item: any = { id: "a", name: "ann" };
    item.self = item;
    return item;
  }

  it("surfaces a serialization error instead of skipping an edit to another field", async () => {
    const perspective = { uuid: "p", mutate: jest.fn(async () => ({ ids: [] })) } as any;
    const row = new CyclicItems(perspective, "cyc://1");
    const item = cycle();
    row.items = [item];

    let thrown: unknown;
    let changedFields: string[] | undefined;
    try {
      (row as any).takeSnapshot();
      item.name = "anne";
      changedFields = row.changedFields();
      await row.save("batch-1");
    } catch (error) {
      thrown = error;
    }

    // A cycle is not JSON. The error has to reach the caller. Falling back to
    // the element's id makes this name edit compare equal, so changedFields
    // omits items and save writes nothing.
    expect({
      message: thrown instanceof Error ? thrown.message : null,
      changedFields: changedFields ?? null,
      mutateCalls: perspective.mutate.mock.calls.length,
    }).toEqual({
      message: expect.stringContaining("Converting circular structure to JSON"),
      changedFields: null,
      mutateCalls: 0,
    });
  });

  it("create save lets the serialization error reach the caller", async () => {
    const perspective = { uuid: "p", mutate: jest.fn(async () => ({ ids: [] })) } as any;
    const row = new CyclicItems(perspective, "cyc://2");
    row.items = [cycle()];
    await expect(row.save("batch-1")).rejects.toThrow(/Converting circular structure to JSON/);
    expect(perspective.mutate).not.toHaveBeenCalled();
  });
});
