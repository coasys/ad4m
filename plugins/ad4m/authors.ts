/**
 * Whose key an author's is, as the executor read it from the verified key logs
 * (the MCP tool `resolve_authors`). The plugin derives nothing itself: a DID the
 * executor says nothing about stays without facts.
 */

import { withTimeout } from "./config";
import { extractMcpResultData } from "./mcpClient";

/** What `resolve_authors` answers for one author DID. */
export interface AuthorFacts {
  /** The root identity (`did:scid`) whose key log lists the author's key. */
  identity?: string;
  /** Whether that log marks the key as a bot's. */
  bot?: boolean;
  /** The key was revoked or unlinked: it speaks for the identity no more. */
  key_removed?: boolean;
  /** `"unknown"`: the executor could not read a fresh key log now. */
  same_identity_as_you?: boolean | "unknown";
}

/** Calls one of the executor's MCP tools. */
export type CallTool = (name: string, args: Record<string, any>) => Promise<any>;

/** How long a wake waits for the facts. The executor itself bounds its own answer below this. */
export const AUTHOR_FACTS_TIMEOUT_MS = 5000;

/** How many DIDs `resolve_authors` takes in one call; it refuses more. */
export const MAX_AUTHORS_PER_CALL = 64;

/**
 * The facts about `dids`, by DID, in calls of at most `MAX_AUTHORS_PER_CALL` DIDs, sent together.
 * Never throws and never holds a wake back: with an executor that has no such tool, or none that
 * answers in time, the DIDs of that call have no facts.
 */
export async function resolveAuthors(
  callTool: CallTool,
  dids: Array<string | undefined>,
  logger: { debug(msg: string): void },
  timeoutMs: number = AUTHOR_FACTS_TIMEOUT_MS,
): Promise<Record<string, AuthorFacts>> {
  const asked = [...new Set(dids.filter((did): did is string => !!did))];
  const calls = [];
  for (let i = 0; i < asked.length; i += MAX_AUTHORS_PER_CALL) {
    calls.push(resolveBatch(callTool, asked.slice(i, i + MAX_AUTHORS_PER_CALL), logger, timeoutMs));
  }
  return Object.assign({}, ...(await Promise.all(calls)));
}

async function resolveBatch(
  callTool: CallTool,
  dids: string[],
  logger: { debug(msg: string): void },
  timeoutMs: number,
): Promise<Record<string, AuthorFacts>> {
  try {
    const result = await withTimeout(callTool("resolve_authors", { dids }), timeoutMs, "resolve_authors");
    const authors = extractMcpResultData(result)?.authors;
    return authors && typeof authors === "object" ? authors : {};
  } catch (e: any) {
    logger.debug(`[ad4m-waker] no author facts for this wake: ${e?.message ?? e}`);
    return {};
  }
}

/** The wake text's line for `facts`; `undefined` when the executor gave none. */
export function authorLine(facts: AuthorFacts | undefined): string | undefined {
  if (!facts) return undefined;
  const same = { true: "yes", false: "no" }[String(facts.same_identity_as_you)] ?? "unknown";
  const said = [`same identity as you: ${same}`];
  if (typeof facts.bot === "boolean") said.unshift(`bot: ${facts.bot ? "yes" : "no"}`);
  if (facts.key_removed) said.push("this key was removed from the identity");
  return `  Author identity: ${facts.identity ?? "unknown"} (${said.join("; ")})`;
}
