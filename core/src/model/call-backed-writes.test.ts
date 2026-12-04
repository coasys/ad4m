import { Ad4mModel } from "./Ad4mModel";
import { Model, Property } from "./decorators";
import { PerspectiveProxy } from "../perspectives/PerspectiveProxy";
import { SHACLShape } from "../shacl/SHACLShape";

// Every model write goes out as one validated `perspective.mutate` call; the
// executor runs the shape's actions (a `call` reaches the mounted language).
// These tests pin the SDK half: which op goes out, under which class key,
// with which values and batch. The executor half — that the call reaches the language — is in
// `rust-executor/src/perspectives/perspective_instance/call_actions_tests.rs`.

const update = [{ action: "call", source: "this", predicate: "update", target: "{}" }];

/** A mount-test-like shape: a `call` constructor, setters and destructor. */
function callShape(target: string, opts: { flag?: boolean } = {}) {
  return SHACLShape.fromJSON({
    target_class: target,
    constructor_actions: [{ action: "call", source: "mounttest://class/Thing", predicate: "create", target: "{}" }],
    destructor_actions: [{ action: "call", source: "this", predicate: "delete", target: "{}" }],
    properties: [
      ...(opts.flag ? [{ path: "rdf://type", name: "type", has_value: target, min_count: 1, max_count: 1 }] : []),
      { path: "mounttest://title", name: "title", max_count: 1, writable: true, setter: update },
      { path: "mounttest://tag", name: "tags", collection: true, datatype: "xsd://string", writable: true, setter: update },
    ],
  } as any);
}

const MINTED = "mounttest://t1";

function proxyWith(record: Record<string, any> = { id: MINTED, title: "a", tags: ["x", "y"] }) {
  const sent: any[][] = [];
  const answers: Record<string, (...args: any[]) => any> = {
    queryLinks: () => [],
    createBatch: () => "batch-1",
    commitBatch: () => ({ additions: [], removals: [] }),
    modelQuery: () => ({ instances: [record], totalCount: 1 }),
    mutate: (_uuid: string, ops: any[]) => ({ ids: ops.map((op) => op.id ?? MINTED) }),
  };
  const client = new Proxy({} as any, {
    get: (_target, method: string) => {
      if (method === "then") return undefined;
      return async (...args: any[]) => {
        sent.push([method, ...args]);
        const answer = answers[method];
        if (!answer) throw new Error(`unexpected RPC ${method}`);
        return answer(...args);
      };
    },
  });
  const proxy = new PerspectiveProxy(
    { uuid: "p-uuid", name: "p", owners: [], sharedUrl: null, neighbourhood: null, state: "Synced" } as any,
    client,
  );
  return { proxy, sent };
}

/**
 * Every op sent through `perspective.mutate`, in order (call[1] is the
 * perspective uuid, call[2] the ops, call[3] the options). An op sent into a
 * batch carries it as `batch`.
 */
const ops = (sent: any[][], kind?: string) =>
  sent
    .filter((c) => c[0] === "mutate")
    .flatMap((c) => (c[2] as any[]).map((op) => (c[3]?.batch ? { ...op, batch: c[3].batch } : op)))
    .filter((op) => !kind || op.op === kind);
const methods = (sent: any[][]) => sent.map((c) => c[0]);

/** A fetched row: hydrated and snapshotted, as a query or get() leaves it. */
async function fetched(Cls: typeof Ad4mModel, proxy: PerspectiveProxy) {
  const row = new (Cls as any)(proxy, MINTED);
  await row.get();
  return row;
}

describe("the class key is the class the model addresses", () => {
  // Two imported shapes with the same local name in different namespaces.
  const A = Ad4mModel.fromSHACL(callShape("a://Task"), "Task");
  const B = Ad4mModel.fromSHACL(callShape("b://Task"), "Task");

  it("on create", async () => {
    for (const [Cls, iri] of [[A, "a://Task"], [B, "b://Task"]] as const) {
      const { proxy, sent } = proxyWith();
      const row = new (Cls as any)(proxy);
      row.title = "a";
      await row.save();
      expect(ops(sent, "create").map((op) => op.class)).toEqual([iri]);
    }
  });

  it("on update, property and relation writes, and delete", async () => {
    for (const [Cls, iri] of [[A, "a://Task"], [B, "b://Task"]] as const) {
      const { proxy, sent } = proxyWith();
      const row = await fetched(Cls, proxy);
      row.title = "b";
      await row.save();
      await (row as any).setRelationValues("tags", ["z"]);
      await row.delete();
      expect(ops(sent).map((op) => op.op)).toEqual(["update", "update", "delete"]);
      expect(new Set(ops(sent).map((op) => op.class))).toEqual(new Set([iri]));
    }
  });
});

describe("collection writes", () => {
  const Thing = Ad4mModel.fromSHACL(callShape("mounttest://Thing"), "MountThing");
  const key = Thing.queriedAs();
  const upd = (change: object) => ({ op: "update", class: key, id: MINTED, ...change });

  it("save() of a collection cleared to [] sets the empty list", async () => {
    const { proxy, sent } = proxyWith();
    const row = await fetched(Thing, proxy);
    row.tags = [];
    await row.save();
    expect(ops(sent)).toEqual([upd({ set: { tags: [] } })]);
  });

  it("an add sends only the added member", async () => {
    const { proxy, sent } = proxyWith();
    const row = await fetched(Thing, proxy);
    await (row as any).addRelationValue("tags", "z");
    expect(ops(sent)).toEqual([upd({ add: { tags: ["z"] } })]);
  });

  it("a remove sends only the removed member", async () => {
    const { proxy, sent } = proxyWith();
    const row = await fetched(Thing, proxy);
    await (row as any).removeRelationValue("tags", "x");
    expect(ops(sent)).toEqual([upd({ remove: { tags: ["x"] } })]);
  });

  it("an adder envelope in save() is an add, next to the property set", async () => {
    const { proxy, sent } = proxyWith();
    const row = await fetched(Thing, proxy);
    row.title = "b";
    row.tags = { action: "adder", value: ["z", "w"] } as any;
    await row.save();
    expect(ops(sent)).toEqual([upd({ set: { title: "b" }, add: { tags: ["z", "w"] } })]);
  });
});

describe("static update() writes the fields it is given (round 6: Acorn Untag)", () => {
  // A mounted record lives in its language; the perspective mirrors it from
  // the call's delta. Just after a write (Tag) the mirror can still show the
  // old value, so a read-assign-diff update whose value equals that stale
  // read (Untag: tags = []) sent nothing, and the language kept the tag.
  //
  // KNOWN REGRESSION, pinned with it.failing: 888cebb21 fixed this (the
  // fields given were dirty on a call-backed class). The move to
  // perspective.mutate on dev removed hasCallActions/ownShape, and the fix
  // with them; static update() diffs against the read again. Restoring it
  // needs a design call (which classes skip the diff), not a test change.
  // When it is fixed, these turn red: change them back to `it`.
  const Thing = Ad4mModel.fromSHACL(callShape("mounttest://Thing"), "MountThing");
  const key = Thing.queriedAs();

  it.failing("sends tags = [] even when the read already shows []", async () => {
    const { proxy, sent } = proxyWith({ id: MINTED, title: "a", tags: [] });
    await (Thing as any).update(proxy, MINTED, { tags: [] });
    expect(ops(sent)).toEqual([{ op: "update", class: key, id: MINTED, set: { tags: [] } }]);
  });

  it.failing("sends only the given fields", async () => {
    const { proxy, sent } = proxyWith({ id: MINTED, title: "a", tags: ["x"] });
    await (Thing as any).update(proxy, MINTED, { title: "a" });
    expect(ops(sent)).toEqual([{ op: "update", class: key, id: MINTED, set: { title: "a" } }]);
  });
});

describe("a caller's batch goes with the op, for the executor to apply or refuse", () => {
  const Thing = Ad4mModel.fromSHACL(callShape("mounttest://Thing"), "MountThing");
  const key = Thing.queriedAs();

  it("on save()", async () => {
    const { proxy, sent } = proxyWith();
    const row = await fetched(Thing, proxy);
    row.title = "b";
    await row.save("batch-1");
    expect(ops(sent)).toEqual([{ op: "update", class: key, id: MINTED, set: { title: "b" }, batch: "batch-1" }]);
  });

  it("on an add", async () => {
    const { proxy, sent } = proxyWith();
    const row = await fetched(Thing, proxy);
    await (row as any).addRelationValue("tags", "z", "batch-1");
    expect(ops(sent)).toEqual([{ op: "update", class: key, id: MINTED, add: { tags: ["z"] }, batch: "batch-1" }]);
  });
});

describe("a subclass addresses its own class", () => {
  const Imported = Ad4mModel.fromSHACL(callShape("mounttest://Thing"), "MountThing");

  @Model({ name: "LocalThing", namespace: "local://" })
  class LocalThing extends (Imported as typeof Ad4mModel) {
    @Property({ through: "local://title", required: true })
    title: string = "";
  }

  class SameThing extends (Imported as typeof Ad4mModel) {}

  it("a decorated subclass writes under its own class key", async () => {
    expect(LocalThing.getTargetClass()).toBe("local://LocalThing");
    const { proxy, sent } = proxyWith({ id: "ad4m://l1", title: "a" });
    const created = new LocalThing(proxy);
    created.title = "a";
    await created.save();
    const row = new LocalThing(proxy, "ad4m://l1");
    await row.get();
    row.title = "b";
    await row.save();
    await row.delete();
    expect(ops(sent).map((op) => [op.op, op.class])).toEqual([
      ["create", "local://LocalThing"], ["update", "local://LocalThing"], ["delete", "local://LocalThing"],
    ]);
  });

  it("an undecorated subclass is the imported class", () => {
    expect(SameThing.getTargetClass()).toBe(Imported.getTargetClass());
  });
});

describe("an ordinary link-backed class writes through the same op", () => {
  @Model({ name: "Note", namespace: "plain://" })
  class Note extends Ad4mModel {
    @Property({ through: "plain://title", required: true })
    title: string = "";
  }

  it("create, update and delete are mutate ops, with no legacy subject RPC", async () => {
    const { proxy, sent } = proxyWith({ id: "ad4m://n1", title: "a" });
    const created = new Note(proxy);
    created.title = "a";
    await created.save();
    const row = new Note(proxy, "ad4m://n1");
    await row.get();
    row.title = "b";
    await row.save();
    await row.delete();
    expect(ops(sent).map((op) => [op.op, op.class])).toEqual([
      ["create", "plain://Note"], ["update", "plain://Note"], ["delete", "plain://Note"],
    ]);
    for (const legacy of ["createSubject", "updateSubject", "removeSubject", "executeCommands", "removeLinks"]) {
      expect(methods(sent)).not.toContain(legacy);
    }
  });

  it("a static update() of an unchanged value writes nothing", async () => {
    const { proxy, sent } = proxyWith({ id: "ad4m://n1", title: "a" });
    await (Note as any).update(proxy, "ad4m://n1", { title: "a" });
    expect(ops(sent)).toEqual([]);
  });
});

describe("purpose-resolved properties send raw content", () => {
  @Model({ name: "FileDocument", namespace: "files://" })
  class FileDocument extends Ad4mModel {
    @Property({ through: "files://file", resolveLanguage: "purpose:file-storage" })
    file: any;
  }
  const file = { name: "hello.txt", data_base64: "aGVsbG8=" };

  it("creates with raw content so the executor resolves the current purpose", async () => {
    const { proxy, sent } = proxyWith({ id: MINTED, file });
    const row = new FileDocument(proxy);
    row.file = file;
    await row.save();
    expect(ops(sent)).toEqual([
      { op: "create", class: "files://FileDocument", id: expect.any(String), values: { file } },
    ]);
    expect(methods(sent)).not.toContain("createExpression");
  });

  it("updates through the executor after hydration", async () => {
    const { proxy, sent } = proxyWith({ id: MINTED, file: { ...file, name: "old.txt" } });
    const row = await fetched(FileDocument, proxy);
    row.file = file;
    await row.save();
    expect(ops(sent)).toEqual([{ op: "update", class: "files://FileDocument", id: MINTED, set: { file } }]);
    expect(methods(sent)).not.toContain("createExpression");
  });

  it("save() preserves the caller's batch", async () => {
    const { proxy, sent } = proxyWith({ id: MINTED, file: { ...file, name: "old.txt" } });
    const row = await fetched(FileDocument, proxy);
    row.file = file;
    await row.save("caller-batch");
    expect(ops(sent)).toEqual([
      { op: "update", class: "files://FileDocument", id: MINTED, set: { file }, batch: "caller-batch" },
    ]);
  });
});
