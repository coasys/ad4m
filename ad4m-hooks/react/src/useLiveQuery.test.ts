import { describe, it, expect } from "vitest";
import { createElement, type ReactElement } from "react";
import { Window } from "happy-dom";
import { storedModel, type Row } from "../../test-support/storedQuery";
import { useLiveQuery } from "./useLiveQuery";

// The DOM is set up before react-dom loads: it reads `window` when it is first imported.
const dom = new Window();
Object.assign(globalThis, { window: dom, document: dom.document, HTMLElement: dom.HTMLElement });
const { createRoot } = await import("react-dom/client");
const { act } = await import("react-dom/test-utils");

(globalThis as any).IS_REACT_ACT_ENVIRONMENT = true;

const shown = (rows: any[]) => (rows as Row[]).map((r) => `${r.id}:${r.from}`);

describe("useLiveQuery", () => {
  it("shows a stored result while loading and keeps none of its instances", async () => {
    const model = storedModel();
    const perspective = { uuid: "p" } as any;
    let last: any;
    const Component = (): ReactElement | null => {
      last = useLiveQuery(model as any, perspective, { preserveReferences: true, pageSize: 5 });
      return null;
    };
    const root = createRoot(document.createElement("div"));
    await act(async () => root.render(createElement(Component)));

    expect(shown(last.data)).toEqual(["a:stored", "b:stored"]);
    expect(last.totalCount).toBe(2);
    expect(last.loading).toBe(true);

    await act(async () => model.answer("a"));
    expect(shown(last.data)).toEqual(["a:executor"]);
    expect(last.loading).toBe(false);

    // The next page opens on a stored result too: the instances of the last result stay.
    const [kept] = last.data;
    await act(async () => last.loadMore());
    expect(shown(last.data)).toEqual(["a:executor", "b:stored"]);
    expect(last.loading).toBe(true);
    await act(async () => model.answer("a", "b"));
    expect(shown(last.data)).toEqual(["a:executor", "b:executor"]);
    expect(last.data[0]).toBe(kept);
    await act(async () => root.unmount());
  });
});
