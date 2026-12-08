import "reflect-metadata";
import { Ad4mModel } from "./Ad4mModel";
import { Flag, HasMany, Model, Property } from "./decorators";
import { toWireQuery } from "./query-common";

@Model({ name: "WireSignal" })
class WireSignal extends Ad4mModel {
  @Flag({ through: "wire://type", value: "wire://signal" })
  type: string = "";
}

@Model({ name: "WirePost" })
class WirePost extends Ad4mModel {
  @Property({ through: "wire://title" })
  title: string = "";

  @HasMany(() => WireSignal, { through: "wire://signal" })
  signals: string[] = [];
}

@Model({ name: "WireChannel" })
class WireChannel extends Ad4mModel {
  @HasMany(() => WirePost, { through: "wire://post" })
  posts: string[] = [];
}

describe("toWireQuery", () => {
  it("writes `order` as a list of pairs at every depth", () => {
    const wire = toWireQuery(
      { order: { title: "ASC" }, include: { signals: { order: { createdAt: "DESC" } } } },
      WirePost,
    );

    expect(wire.order).toEqual([["title", "ASC"]]);
    expect(wire.include).toEqual({ signals: { order: [["createdAt", "DESC"]] } });
  });

  it("moves `$` keys to `projections`, tagged with the relation's target class", () => {
    const wire = toWireQuery(
      { include: { posts: { include: { $signalCount: { from: "signals", count: true } } } } },
      WireChannel,
    );

    expect(wire.include).toEqual({
      posts: {
        projections: {
          $signalCount: { from: "signals", count: true, targetClassName: "wire://WireSignal" },
        },
      },
    });
  });

  it("names the predicate of a model-form traversal and lists its anchors", () => {
    const wire = toWireQuery({ parent: { ids: "wire://channel/1", model: WireChannel } }, WirePost);

    expect(wire.parent).toEqual({ ids: ["wire://channel/1"], predicate: "wire://post" });
  });

  it("sends a key it does not know as written, so the executor refuses it", () => {
    const wire = toWireQuery({ wher: { title: "a" } } as any, WirePost);

    expect(wire).toEqual({ wher: { title: "a" } });
  });

  it("leaves the caller's query as it was", () => {
    const query = { order: { title: "ASC" as const }, include: { $n: { from: "signals", count: true as const } } };
    const before = JSON.parse(JSON.stringify(query));

    toWireQuery(query, WirePost);

    expect(query).toEqual(before);
  });
});
