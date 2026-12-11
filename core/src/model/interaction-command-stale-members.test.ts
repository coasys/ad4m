import { Ad4mModel } from "./Ad4mModel";
import { PerspectiveProxy } from "../perspectives/PerspectiveProxy";
import { SHACLShape } from "../shacl/SHACLShape";

// Every model write goes out as one validated `perspective.mutate` call; the
// executor runs the shape's actions (a `call` reaches the mounted language).

const update = [{ action: "interact", source: "this", predicate: "update", target: "{}" }];

/** A mount-test-like shape: a `call` constructor, setters and destructor. */
function callShape(target: string, opts: { flag?: boolean } = {}) {
  return SHACLShape.fromJSON({
    target_class: target,
    constructor_actions: [{ action: "interact", source: "mounttest://class/Thing", predicate: "create", target: "{}" }],
    destructor_actions: [{ action: "interact", source: "this", predicate: "delete", target: "{}" }],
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

// The mirror of a mounted record can lag its language. Adds and removes go
// out as deltas, so a stale read can neither drop a member another write
// added nor bring back one that was removed.
const Thing = Ad4mModel.fromSHACL(callShape("mounttest://Thing"), "MountThing");
const deltas = (sent: any[][]) => ops(sent).map(({ add, remove }) => ({ ...(add && { add }), ...(remove && { remove }) }));

test.each([false, true])("awaited adds send only their member (second instance: %s)", async (anotherInstance) => {
  const { proxy, sent } = proxyWith({ id: MINTED, title: "a", tags: ["x"] });
  const row = await fetched(Thing, proxy);
  const next = anotherInstance ? await fetched(Thing, proxy) : row;
  await row.addRelationValue("tags", "z");
  await next.addRelationValue("tags", "w");
  expect(deltas(sent)).toEqual([{ add: { tags: ["z"] } }, { add: { tags: ["w"] } }]);
});

test("stale reads do not change what a removal or an add sends", async () => {
  const record = { id: MINTED, title: "a", tags: ["x", "y"] };
  const { proxy, sent } = proxyWith(record);
  const row = await fetched(Thing, proxy);
  await row.removeRelationValue("tags", "x");
  await row.addRelationValue("tags", "z");
  record.tags = ["x", "y", "external"];
  await row.addRelationValue("tags", "w");
  expect(deltas(sent)).toEqual([{ remove: { tags: ["x"] } }, { add: { tags: ["z"] } }, { add: { tags: ["w"] } }]);
});

test("a failed write does not carry into the next one", async () => {
  const { proxy, sent } = proxyWith({ id: MINTED, title: "a", tags: ["x"] });
  const row = await fetched(Thing, proxy);
  jest.spyOn(proxy, "mutate").mockRejectedValueOnce(new Error("refused"));
  await expect(row.addRelationValue("tags", "z")).rejects.toThrow("refused");
  await row.addRelationValue("tags", "w");
  expect(deltas(sent)).toEqual([{ add: { tags: ["w"] } }]);
});

test("a full replace is a set, and a later add is a delta again", async () => {
  const { proxy, sent } = proxyWith({ id: MINTED, title: "a", tags: ["x"] });
  const row = await fetched(Thing, proxy);
  await row.addRelationValue("tags", "z");
  await row.setRelationValues("tags", ["q"]);
  await row.addRelationValue("tags", "w");
  expect(ops(sent).map(({ set, add }) => ({ ...(set && { set }), ...(add && { add }) }))).toEqual([
    { add: { tags: ["z"] } }, { set: { tags: ["q"] } }, { add: { tags: ["w"] } },
  ]);
});
