import { Ad4mModel } from "./Ad4mModel";
import { HasMany, Model, Property } from "./decorators";
import { PerspectiveProxy } from "../perspectives/PerspectiveProxy";

@Model({ name: "MountThing" })
class MountThing extends Ad4mModel {
  @Property({ through: "mounttest://title", setter: { interaction: "update" } })
  title: string = "";

  @HasMany({ through: "mounttest://child", adder: { interaction: "update" }, remover: { interaction: "update" } })
  children: string[] = [];
}

const MINTED = "mounttest://t1";

function callingProxy(minted = MINTED) {
  const mutate = jest.fn(async (_uuid, ops) => ({ ids: ops.map(op => op.op === "create" ? minted : op.id) }));
  const client = {
    mutate,
    queryLinks: async () => [],
    modelQuery: async () => ({ instances: [], totalCount: 0 }),
  } as any;
  const proxy = new PerspectiveProxy(
    { uuid: "p-uuid", name: "p", owners: [], sharedUrl: null, neighbourhood: null, state: "Synced" } as any,
    client,
  );
  return { proxy, mutate };
}

describe("an interaction constructor's minted URL through mutate", () => {
  it("returns the URL in ids", async () => {
    const { proxy } = callingProxy();
    expect((await proxy.mutate([{ op: "create", class: "MountThing", id: "ignored://id", values: { title: "a" } }])).ids).toEqual([MINTED]);
  });

  it("save adopts the minted id and sends all initial values in the create", async () => {
    const { proxy, mutate } = callingProxy();
    const thing = new MountThing(proxy);
    thing.title = "a";
    thing.children = ["mounttest://kid"];
    await thing.save();
    expect(thing.id).toBe(MINTED);
    expect(mutate).toHaveBeenCalledTimes(1);
    expect(mutate.mock.calls[0][1][0]).toMatchObject({ op: "create", values: { title: "a", children: ["mounttest://kid"] } });
  });

  it("follow-up setters and collection helpers target the minted id", async () => {
    const { proxy, mutate } = callingProxy();
    const thing = new MountThing(proxy) as any;
    thing.title = "a";
    await thing.save();
    thing.title = "b";
    await thing.save();
    await thing.addChildren("mounttest://kid");
    await thing.removeChildren("mounttest://kid");
    const ops = mutate.mock.calls.slice(1).map(call => call[1][0]);
    expect(ops).toEqual([
      expect.objectContaining({ op: "update", id: MINTED, set: { title: "b" } }),
      expect.objectContaining({ op: "update", id: MINTED, add: { children: ["mounttest://kid"] } }),
      expect.objectContaining({ op: "update", id: MINTED, remove: { children: ["mounttest://kid"] } }),
    ]);
  });
});
