import { LiveSubscription } from "@coasys/ad4m";

export interface Row {
  id: string;
  from: "stored" | "executor";
}

/**
 * A model class whose live queries show a stored result at once, as after a page reload.
 * `answer` gives the first result of the newest query, as the executor does.
 */
export function storedModel() {
  const answers: ((rows: Row[]) => void)[] = [];
  const executor = {
    onQueryUpdate: () => () => {},
    onReconnect: () => () => {},
    disposeQuerySubscription: async () => {},
  };
  const page = (from: Row["from"], ids: string[]) => ({
    results: ids.map((id): Row => ({ id, from })),
    totalCount: ids.length,
  });
  return {
    name: "Stored",
    query() {
      const live = new LiveSubscription(executor as any, "p", () => new Promise((resolve) => {
        answers.push((rows) => resolve({ subscriptionId: String(answers.length), result: { results: rows, totalCount: rows.length }, revision: 0 }));
      }));
      live.showStored(page("stored", ["a", "b"]));
      return live;
    },
    answer: (...ids: string[]) => answers[answers.length - 1](page("executor", ids).results),
  };
}
