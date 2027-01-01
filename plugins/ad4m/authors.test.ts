import { afterEach, describe, expect, it, vi } from "vitest";
import { authorLine, resolveAuthors } from "./authors";
import { buildWakeMessage, postWake } from "./index";

const PERSON = "did:key:zPerson";
const BOT = "did:key:zBot";
const OTHER = "did:key:zOther";
const FACTS = {
  [PERSON]: { identity: "did:scid:coasys:1:me", bot: false, same_identity_as_you: true },
  [BOT]: { identity: "did:scid:coasys:1:me", bot: true, same_identity_as_you: true },
  [OTHER]: { identity: "did:scid:coasys:1:other", bot: false, same_identity_as_you: false },
};
const answer = (value: unknown) => ({ content: [{ type: "text", text: JSON.stringify(value) }] });
const logger = { debug: vi.fn() };

describe("resolveAuthors", () => {
  it("asks once for all the authors of a wake, each once", async () => {
    const call = vi.fn(async () => answer({ authors: FACTS }));
    expect(await resolveAuthors(call, [PERSON, undefined, BOT, PERSON], logger)).toEqual(FACTS);
    expect(call.mock.calls).toEqual([["resolve_authors", { dids: [PERSON, BOT] }]]);
  });

  it("asks for at most 64 authors in one call, as the executor takes, and keeps every answer", async () => {
    const many = Array.from({ length: 130 }, (_, i) => `did:key:z${i}`);
    const call = vi.fn(async (_name: string, args: Record<string, any>) => {
      if (args.dids.length > 64) return answer({ error: "at most 64", status: 400 });
      return answer({ authors: Object.fromEntries(args.dids.map((did: string) => [did, { bot: true }])) });
    });
    const facts = await resolveAuthors(call, many, logger);
    expect(call.mock.calls.map(([, args]) => args.dids.length)).toEqual([64, 64, 2]);
    expect(Object.keys(facts)).toEqual(many);
  });

  it("asks nothing for a wake without an author", async () => {
    const call = vi.fn();
    expect(await resolveAuthors(call, [undefined], logger)).toEqual({});
    expect(call).not.toHaveBeenCalled();
  });

  it("has no facts when the executor lacks the tool, refuses it or does not answer in time", async () => {
    const failing = vi.fn(async () => {
      throw new Error("Unknown tool: resolve_authors");
    });
    expect(await resolveAuthors(failing, [PERSON], logger)).toEqual({});
    const refusing = vi.fn(async () => answer({ error: "no", status: 403 }));
    expect(await resolveAuthors(refusing, [PERSON], logger)).toEqual({});
    vi.useFakeTimers();
    try {
      const stalled = resolveAuthors(() => new Promise(() => {}), [PERSON], logger, 5000);
      await vi.advanceTimersByTimeAsync(5000);
      expect(await stalled).toEqual({});
    } finally {
      vi.useRealTimers();
    }
  });
});

describe("the author's identity in a wake", () => {
  const wake = (author: string, authors: Record<string, any>) =>
    buildWakeMessage(
      { wakeUrl: "http://localhost/wake" },
      { id: "mention-1", type: "mention", perspective: "uuid-1", channel: "", query: "{}" },
      "did:key:zMe",
      [{ address: "msg-1", parents: ["thread"], ancestors: [], author, verified: true }],
      authors,
    );

  it("stands under the signer of the mention, with the executor's three facts", () => {
    expect(wake(PERSON, FACTS)).toContain(
      "  Mentioned by: did:key:zPerson (signature verified)\n" +
        "  Author identity: did:scid:coasys:1:me (bot: no; same identity as you: yes)\n",
    );
    expect(wake(BOT, FACTS)).toContain("(bot: yes; same identity as you: yes)");
    expect(wake(OTHER, FACTS)).toContain(
      "Author identity: did:scid:coasys:1:other (bot: no; same identity as you: no)",
    );
  });

  it("says unknown, never no, when the key log could not be checked", () => {
    expect(authorLine({ same_identity_as_you: "unknown" })).toBe(
      "  Author identity: unknown (same identity as you: unknown)",
    );
    expect(authorLine({})).toContain("same identity as you: unknown");
  });

  it("says that a key was removed", () => {
    expect(authorLine({ ...FACTS[PERSON], key_removed: true, same_identity_as_you: false })).toBe(
      "  Author identity: did:scid:coasys:1:me (bot: no; same identity as you: no; this key was removed from the identity)",
    );
  });

  it("is left out for an author the executor says nothing about, and never claims a person", () => {
    expect(wake("did:key:zGuest", FACTS)).not.toContain("Author identity");
    expect(wake("constructor", FACTS)).not.toContain("Author identity");
    expect(wake(PERSON, FACTS)).not.toMatch(/your person/i);
  });
});

describe("postWake", () => {
  afterEach(() => vi.restoreAllMocks());

  /** The text posted to the gateway for a mention by PERSON, with `callTool` as the executor. */
  async function posted(callTool: (name: string, args: Record<string, any>) => Promise<any>) {
    const fetched = vi.spyOn(globalThis, "fetch").mockResolvedValue(new Response(null, { status: 200 }));
    const quiet = { info: vi.fn(), error: vi.fn(), debug: vi.fn() };
    const delivered = await postWake(
      { wakeUrl: "http://localhost/wake", wakeToken: "t" },
      { id: "mention-1", type: "mention", perspective: "uuid-1", channel: "", query: "{}" },
      "did:key:zMe",
      quiet,
      [{ address: "msg-1", parents: ["thread"], ancestors: [], author: PERSON, verified: true }],
      callTool,
    );
    expect(delivered).toBe(true);
    return JSON.parse(fetched.mock.calls[0][1]!.body as string).text as string;
  }

  it("posts the executor's facts about who made the mention", async () => {
    expect(await posted(async () => answer({ authors: FACTS }))).toContain(
      "Author identity: did:scid:coasys:1:me (bot: no; same identity as you: yes)",
    );
  });

  it("posts the wake without them when the executor cannot say", async () => {
    const text = await posted(async () => {
      throw new Error("Unknown tool: resolve_authors");
    });
    expect(text).toContain("Mentioned by: did:key:zPerson (signature verified)");
    expect(text).not.toContain("Author identity");
  });
});
