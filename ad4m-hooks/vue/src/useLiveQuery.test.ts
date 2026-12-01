import { describe, it, expect } from "vitest";
import { effectScope } from "vue";
import { storedModel, type Row } from "../../test-support/storedQuery";
import { until } from "../../test-support/fakeExecutor";
import { useLiveQuery } from "./useLiveQuery";

const shown = (rows: any[]) => (rows as Row[]).map((r) => `${r.id}:${r.from}`);

describe("useLiveQuery", () => {
  it("shows a stored result while loading and keeps none of its instances", async () => {
    const model = storedModel();
    const scope = effectScope();
    const view = scope.run(() => useLiveQuery(model as any, { uuid: "p" } as any, { preserveReferences: true, pageSize: 5 })) as any;

    expect(shown(view.data.value)).toEqual(["a:stored", "b:stored"]);
    expect(view.totalCount.value).toBe(2);
    expect(view.loading.value).toBe(true);

    model.answer("a");
    await until(() => !view.loading.value);
    expect(shown(view.data.value)).toEqual(["a:executor"]);

    // The next page opens on a stored result too: the instances of the last result stay.
    const [kept] = view.data.value;
    view.loadMore();
    await until(() => view.loading.value);
    expect(shown(view.data.value)).toEqual(["a:executor", "b:stored"]);
    model.answer("a", "b");
    await until(() => !view.loading.value);
    expect(shown(view.data.value)).toEqual(["a:executor", "b:executor"]);
    expect(view.data.value[0]).toBe(kept);
    scope.stop();
  });
});
