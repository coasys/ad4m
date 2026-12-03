/**
 * The SDK's TextContent mirrors the executor's built-in
 * (`hardwired_sdna/text_content.json`), is read by its URI, and is never
 * registered in a perspective (#1446).
 */
import * as fs from "fs";
import * as path from "path";
import { TextContent } from "./TextContent";
import { Ad4mModel } from "../model/Ad4mModel";
import { Model, Property } from "../model/decorators";
import { space } from "../query/testSpace";

const SDNA = JSON.parse(
  fs.readFileSync(
    path.resolve(__dirname, "../../../rust-executor/src/perspectives/hardwired_sdna/text_content.json"),
    "utf-8",
  ),
);

@Model({ name: "UnionPeer" })
class UnionPeer extends Ad4mModel {
  @Property({ through: "app://peer" })
  peer: string = "";
}

describe("TextContent", () => {
  it("matches the executor's built-in shape", () => {
    const { shape } = (TextContent as any).generateSHACL();
    expect(shape.targetClass).toBe(SDNA.target_class);
    expect(shape.isAbstract).toBe(SDNA.abstract);
    expect(shape.properties.map((p: any) => [p.path, p.name])).toEqual(
      SDNA.properties.map((p: any) => [p.path, p.name]),
    );
  });

  it("is queried by its URI; a class extending it is not", () => {
    expect(TextContent.queriedAs()).toBe("ad4m://TextContent");

    @Model({ name: "OwnText" })
    class OwnText extends TextContent {
      @Property({ through: "app://extra" })
      extra: string = "";
    }
    expect(OwnText.queriedAs()).toBe("ad4m://OwnText");
  });

  /** A space with one instance of a class that implements TextContent. */
  const stored = () => {
    @Model({ name: "StoredMessage", implements: [TextContent] })
    class StoredMessage extends Ad4mModel {
      @Property({ through: "flux://body", alias: { TextContent: "text" } })
      body: string = "";
    }
    const s = space();
    s.create(StoredMessage, "ad4m://m/1", { body: "hi" });
    return s;
  };

  it("reads the instances of the classes that implement it, in a union too", async () => {
    const s = stored();
    s.create(UnionPeer, "app://peer/1", { peer: "p" });
    const [alone] = await TextContent.findAll(s.perspective);
    expect([alone.id, alone.text]).toEqual(["ad4m://m/1", "hi"]);
    const found = await Ad4mModel.findAllOf(s.perspective, [TextContent, UnionPeer] as any);
    expect(found.map((row) => row.id)).toEqual(["ad4m://m/1", "app://peer/1"]);
  });

  it("is implemented through an alias", () => {
    expect(() => {
      @Model({ name: "FluxishMessage", implements: [TextContent] })
      class FluxishMessage extends Ad4mModel {
        @Property({ through: "flux://body", alias: { TextContent: "text" } })
        body: string = "";
      }
    }).not.toThrow();
  });

  it("register() sends no shape: the executor holds it", async () => {
    const { PerspectiveProxy } = await import("./PerspectiveProxy");
    const sent: unknown[][] = [];
    const proxy = Object.create(PerspectiveProxy.prototype);
    Object.defineProperty(proxy, "registerShapes", {
      value: async (shapes: unknown[]) => { sent.push(shapes); return { unchanged: [], written: [], generation: 0 }; },
    });
    await TextContent.register(proxy);
    expect(sent).toEqual([[]]);
  });

  it("save() and delete() of a row read through it go to the executor by its URI", async () => {
    const s = stored();
    const calls: any[][] = [];
    const client: any = new Proxy({}, {
      get: (_t, key) => async (...args: any[]) => {
        // The reads go to the store.
        if (key === "querySparql") return s.perspective.querySparql(args[1]);
        calls.push([key, ...args]);
        return true;
      },
    });
    const { PerspectiveProxy } = await import("./PerspectiveProxy");
    const proxy = new PerspectiveProxy({ uuid: "p" } as any, client);
    const [row] = await TextContent.findAll(proxy);
    row.text = "edited";
    calls.length = 0;
    await row.save("batch");
    expect(calls).toEqual([[
      "mutate", "p",
      [{ op: "update", class: "ad4m://TextContent", id: "ad4m://m/1", set: { text: "edited" } }],
      { batch: "batch" },
    ]]);

    calls.length = 0;
    await row.delete("batch");
    expect(calls[0]).toEqual([
      "mutate", "p",
      [{ op: "delete", class: "ad4m://TextContent", id: "ad4m://m/1" }],
      { batch: "batch" },
    ]);
  });
});
