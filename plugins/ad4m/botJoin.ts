/**
 * Adding this agent as a bot to a person's Coasys ID: the `/ad4m_bot` command.
 *
 * The person opens "Add a bot" in the app that keeps their master key and sends the link to the
 * agent as `/ad4m_bot <link>`. The command says whom the link names; on `/ad4m_bot yes` it claims
 * the offer (`identity.claimOffer`) and answers the match code, and a watch in the background
 * follows the claim until the person confirms it or the offer ends.
 *
 * A command, not a tool: OpenClaw runs it without the model, so the link reaches no prompt, and
 * the host refuses everybody but an owner (`requiredScopes`; it gives `senderIsOwner` only to
 * bundled plugins). Which person may add the bot is the executor's own rule: its operator record.
 *
 * A link belongs to the conversation it came in ({@link askerOf}) and to the AD4M agent that the
 * plugin's tools act as (`BotJoin.agent`): nothing goes on for another one.
 *
 * The link holds a secret: it is in no log line and no answer ({@link scrub}).
 */

import * as fs from "fs";
import * as path from "path";
import { declareBot } from "./agent";
import { isLoopbackEndpoint, withTimeout } from "./config";

export const BOT_COMMAND = "ad4m_bot";
/** The host's owner rule: an owner in a chat, or a gateway client with this scope. */
const OWNER_SCOPE = "operator.admin";

/** `OFFER_STRING_PREFIX` of ad4m-identity-core's `link.rs`. */
const OFFER_PREFIX = "coasys:offer:1:";
/** Longer than any offer string; a longer text is not decoded. */
const OFFER_TEXT_MAX = 2000;
/** `CONFIRM_GRACE_S`: the store takes the person's confirmation this long after the offer expires. */
const CONFIRM_GRACE_S = 300;
/** An offer lives this long (`OFFER_TTL_S`), so a link kept longer for a "yes" is of no use. */
const OFFER_TTL_MS = 300_000;
const POLL_MS = 2000;
const CALL_TIMEOUT_MS = 20_000;
/** The gateway did not take a wake: the first wait before the next try, doubled up to the second. */
const WAKE_RETRY_MS = 30_000;
const WAKE_RETRY_MAX_MS = 3_600_000;
const NAME_MAX = 60;

const BASE58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

function decodeBase58(text: string): string {
  let n = 0n;
  for (const c of text) {
    const digit = BASE58.indexOf(c);
    if (digit < 0) throw new Error("not base58");
    n = n * 58n + BigInt(digit);
  }
  const hex = n.toString(16);
  return Buffer.from(hex.length % 2 ? `0${hex}` : hex, "hex").toString("utf8");
}

export interface Offer {
  /** The offer string alone, without the page it came on. */
  text: string;
  offerId: string;
  /** The `did:scid` of the person the link is of. */
  did: string;
  /** The identity store that holds the offer. */
  store: string;
}

/**
 * Reads what a person pastes: an offer link or its offer string. `null` when it is neither. Only
 * for telling the owner whom the link names; the executor checks the offer itself.
 */
export function readOffer(pasted: string): Offer | null {
  const text = pasted.trim().replace(/^<|>$/g, "");
  const at = text.indexOf(OFFER_PREFIX);
  if (at < 0 || (at > 0 && text[at - 1] !== "#") || text.length > OFFER_TEXT_MAX) return null;
  try {
    const { scid, store, offerId, s } = JSON.parse(decodeBase58(text.slice(at + OFFER_PREFIX.length)));
    if (![scid, store, offerId, s].every((v) => typeof v === "string" && v)) return null;
    if (!/^[A-Za-z0-9]+$/.test(scid)) return null;
    return { text: text.slice(at), offerId, did: `did:scid:coasys:1:${scid}`, store };
  } catch {
    return null;
  }
}

/** `message` without an offer string and without `secret`. */
export function scrub(message: string, secret = ""): string {
  const clean = message.replace(/coasys:offer:1:\S+/g, "<link>");
  return secret ? clean.split(secret).join("<credential>") : clean;
}

/** The admin credential in `file`, which only its owner may be able to read. */
export function readCredentialFile(file: string): string {
  const mode = fs.statSync(file).mode;
  if (process.platform !== "win32" && (mode & 0o077) !== 0) {
    throw new Error(`adminCredentialFile must be readable by you alone: chmod 600 ${file}`);
  }
  const credential = fs.readFileSync(file, "utf8").trim();
  if (!credential) throw new Error("adminCredentialFile is empty");
  return credential;
}

/** What a refusal of the executor means for the people, in their words. */
export function explainRefusal(message: string, did: string): string {
  const said = scrub(message);
  if (said.includes("no-operator")) {
    return (
      `My node has no operator yet, so it takes no link. Whoever runs it does this once: ` +
      `ad4m-executor init --data-path <the node's folder> --operator ${did}\n` +
      `This can not be changed later for that folder. Then send me a new link.`
    );
  }
  if (said.includes("first-link")) {
    return "I refuse this link: it is of another person than the one my node belongs to.";
  }
  if (said.includes("already-linked")) return "I am a bot of a Coasys ID already.";
  if (said.includes("offer-store")) {
    return "This link is of another network than my node's (for example staging and development).";
  }
  if (/\b(gone|expired|superseded|cancelled)\b|error 410/.test(said)) {
    return "This link is used up or too old. Open “Add a bot” again and send me the new link.";
  }
  if (/error 403|Capability is not matched|Admin credential/.test(said)) {
    return "My node did not let me do this: it needs the node's admin credential (adminCredentialFile in the plugin config).";
  }
  return `It did not work: ${said}`;
}

export interface BotJoinDeps {
  executorUrl: string;
  /** The admin credential, read when it is needed. Throws words for the owner. */
  credential: () => string;
  connect: (executorUrl: string, token: string) => any;
  /** The DID of the agent the plugin's tools act as. */
  toolAgent: () => Promise<string>;
  /** Wakes the agent `agentId` of the gateway with a text. */
  wake: (text: string, agentId: string) => Promise<boolean>;
  /** The `declareBot` config: whether the profile may say that the agent is a bot. */
  markAsBot: boolean;
  /** The plugin's state folder, once a service has started. */
  stateDir: () => string;
  logger: any;
}

/** Who runs the command, and where. */
export interface Asker {
  /** The conversation and the sender in one text: two messages are of the same asker or not. */
  key: string;
  /** The gateway's agent that was asked. */
  agentId: string;
}

/**
 * The asker of a command, from the host's context. `null` when the host leaves out a part that
 * every conversation has. The account, the chat's address and the thread count when they are there.
 * A gateway client such as the Control UI can have no sender: with the admin scope it is the
 * operator, and its session is the conversation.
 */
export function askerOf(ctx: any): Asker | null {
  const { agentId, sessionKey, channel, senderId, accountId, from, to, messageThreadId } = ctx ?? {};
  const operator = ctx?.gatewayClientScopes?.includes?.(OWNER_SCOPE) ? OWNER_SCOPE : undefined;
  const needed = [agentId, sessionKey, channel, senderId ?? operator];
  if (!needed.every((part) => typeof part === "string" && part.trim())) return null;
  const parts = [...needed, accountId, from, to, messageThreadId];
  return { key: JSON.stringify(parts.map((part) => String(part ?? ""))), agentId };
}

/** The tools and the admin credential, or a claim and the node, are of two agents. */
class OtherAgent extends Error {}

/** A connection with the admin credential. */
interface Node {
  client: any;
  credential: string;
}

interface Waiting {
  offer: Offer;
  /** Only the same asker says yes to it. */
  from: Asker;
  /** The DID of the agent that the link was shown for. */
  agent: string;
  since: number;
}
interface Claim {
  offerId: string;
  did: string;
  /** Only the same asker says no to it and sees its code; the result wakes that agent. */
  from: Asker;
  /** The DID of the agent that claimed. */
  agent: string;
  /** "" while `asked`. */
  code: string;
  /** When the offer expires (unix seconds). */
  expires: number;
  /** `asked`: the node was asked to claim and has not answered, so the claim may exist. */
  state: "asked" | "waiting" | "joined" | "ended";
  /** `no` came: nobody follows the claim any more, whether or not the node has cancelled it. */
  unwanted?: boolean;
  /** The node refused the claim, so it is not still taking it. It may have saved it before. */
  refused?: boolean;
  /** The result, until the gateway has taken the wake with it. */
  wake?: string;
}

const now = (): number => Date.now() / 1000;
const over = (claim: Claim): boolean => now() > claim.expires + CONFIRM_GRACE_S;

// Module state: it survives a plugin reload, as index.ts's does.
let _waiting: Waiting | null = null;
let _claim: Claim | null = null;
let _claiming = false;
/** How often each asker said no: a link that is still looked up then is not taken. */
const _noes = new Map<string, number>();
/** Grows with every stop: work that began before the last one commits nothing. */
let _stops = 0;
let _watch: Promise<void> = Promise.resolve();

/** @internal The watch of the last claim, for tests. */
export const _watchForTests = (): Promise<void> => _watch;

/** @internal */
export function _resetBotJoin(): void {
  _waiting = null;
  _claim = null;
  _claiming = false;
  _noes.clear();
  _watch = Promise.resolve();
}

/**
 * Ends the watch and all work that waits for the node (the plugin's `stop()`). The saved claim is
 * followed again at the next start.
 */
export function stopBotJoin(): void {
  _stops += 1;
  _claiming = false;
  _claim = null;
  // The next start can have another config, so another node.
  _waiting = null;
}

/** The claim that waits, so that a restart of the gateway does not lose it. It holds no secret. */
const STATE_FILE = "ad4m-bot-claim.json";

const STOPPED =
  "Stopped. I join nothing with that link, also if somebody confirms it now. Press Cancel in your app too.";
const UNKNOWN =
  "My node did not answer, so I do not know whether it took the link. Do not press Add in your app. " +
  "/ad4m_bot yes asks it again, /ad4m_bot no stops it.";
// Not a promise to stay out: a question the node already has for the claim's state can still bind.
const NOT_CANCELLED =
  "I could not cancel the link. I stopped asking for it, but I may still join if it is confirmed. " +
  "Press Cancel in your app too, and send /ad4m_bot no again.";
const ADDED = "I am added already. Remove me in the list of your devices, in the app that added me.";
const NO_LINK = "There is no link to go on with. Send /ad4m_bot <link> first.";
const NO_ASKER =
  "OpenClaw does not tell me who writes this and in which chat, so I do nothing. Use another chat, for example a direct one.";
const INTERRUPTED = "I was stopped before this was done. Send /ad4m_bot status when I run again.";

const USAGE =
  "/ad4m_bot <link>: take the link that “Add a bot” gives\n" +
  "/ad4m_bot yes: go on with it\n" +
  "/ad4m_bot no: stop\n" +
  "/ad4m_bot status: whose bot I am";

export class BotJoin {
  constructor(private deps: BotJoinDeps) {}

  /** `false`: the state folder still holds what it held before. */
  private save(claim: Claim | null): boolean {
    const dir = this.deps.stateDir();
    if (!dir) return true;
    const file = path.join(dir, STATE_FILE);
    try {
      if (!claim) fs.rmSync(file, { force: true });
      else {
        fs.mkdirSync(dir, { recursive: true });
        fs.writeFileSync(file, JSON.stringify(claim), { mode: 0o600 });
      }
      return true;
    } catch (e: any) {
      this.deps.logger.warn(`[ad4m-bot] Could not save the claim: ${e?.message ?? e}`);
      return false;
    }
  }

  /** {@link resume} for a start that still waits for something: a stop before then cancels it. */
  resumer(): () => void {
    const stops = _stops;
    return () => {
      if (_stops === stops) this.resume();
    };
  }

  /**
   * Follows a claim a stopped gateway left. The executor binds the agent only when it is asked
   * for the claim's state (`identity.joinStatus`), so without this a confirmation would be lost.
   */
  resume(): void {
    if (_claim) return;
    const { deps } = this;
    let claim: Claim;
    try {
      claim = JSON.parse(fs.readFileSync(path.join(deps.stateDir(), STATE_FILE), "utf8"));
    } catch {
      return;
    }
    if (claim.wake) {
      _watch = this.deliver((_claim = claim));
      return;
    }
    if (claim.unwanted) {
      // Somebody said no, and the node may not know it.
      _watch = this.settle((_claim = claim));
      return;
    }
    if (claim.state === "asked") {
      // Nobody saw its code: nothing to follow, but `no` can still cancel it.
      if (over(claim)) this.save(null);
      else _claim = claim;
      return;
    }
    _watch = this.follow((_claim = claim));
  }

  /**
   * The one place that reads the admin credential and connects with it. It goes to this machine
   * only, and the executor cancels a claim for a caller on its own machine only.
   */
  private open(): Node {
    if (!isLoopbackEndpoint(this.deps.executorUrl)) {
      throw new Error("I can do this only with a node on my own machine (executorUrl is not on loopback).");
    }
    const credential = this.deps.credential();
    return { client: this.deps.connect(this.deps.executorUrl, credential), credential };
  }

  /**
   * The DID of the agent that a claim adds. The claim is of the node's main agent, and the tools
   * can be of another node or of a user account on it: then the wrong agent would join.
   */
  private async agent(client: any): Promise<string> {
    const [node, tools] = await Promise.all([
      this.call<any>(client.agent.status(), "agent.status"),
      this.call(this.deps.toolAgent(), "get_my_did"),
    ]);
    if (!node?.did || !tools.startsWith("did:")) {
      throw new Error("I can not find out which agent the link would add. Is my node unlocked, and am I logged in to it?");
    }
    if (node.did !== tools) {
      throw new OtherAgent(`I act as ${tools}, but the admin credential is of the node's main agent ${node.did}, and the link would add that one.`);
    }
    return tools;
  }

  private warn(e: any, credential = ""): string {
    const message = scrub(String(e?.message ?? e), credential);
    this.deps.logger.warn(`[ad4m-bot] ${message}`);
    return message;
  }

  /** The answer to `/ad4m_bot <args>` of `from`. Never rejects. */
  async run(args: string, from: Asker | null): Promise<string> {
    if (!from) return NO_ASKER;
    const word = args.trim();
    let node: Node | undefined;
    /** Added to the answer when a `no` is not on disk. */
    let unsaved = "";
    try {
      if (!word || word === "help") return USAGE;
      const offer = readOffer(word);
      if (!offer && !["yes", "no", "status"].includes(word)) {
        return `This is not a link of “Add a bot”.\n${USAGE}`;
      }
      const claim = this.current();
      if (word === "no") {
        _noes.set(from.key, (_noes.get(from.key) ?? 0) + 1);
        if (claim?.state === "joined") return ADDED;
        const holder = claim ? claim.from : _waiting?.from;
        if (holder && holder.key !== from.key) {
          return "Only the one who sent the link can say no to it, in the same chat.";
        }
        _waiting = null;
        if (!claim) return "Stopped. Nothing was changed.";
        // Before anything that can fail: from here on nobody follows the claim.
        claim.unwanted = true;
        // A record without the mark would be followed after a restart, so then it goes.
        if (!this.save(claim) && !this.save(null)) {
          unsaved = "\nI could not write that down, so after a restart I may ask for the link again. Press Cancel in your app.";
        }
      }
      node = this.open();
      if (offer) return await this.look(node, offer, from);
      if (word === "yes") return await this.claim(node, from);
      if (word === "no") {
        const said = await this.cancel(node, claim!);
        // A claim that the node cancelled has nothing left to follow.
        return said === STOPPED ? said : said + unsaved;
      }
      return await this.status(node, from);
    } catch (e: any) {
      return explainRefusal(this.warn(e, node?.credential), _waiting?.offer.did ?? "<did:scid of the person>") + unsaved;
    } finally {
      node?.client?.close?.();
    }
  }

  private call<T>(promise: Promise<T>, what: string): Promise<T> {
    return withTimeout(promise, CALL_TIMEOUT_MS, what);
  }

  /** The claim that is or may be at the node, or that joined; `null` when there is none. */
  private current(): Claim | null {
    if (!_claim || _claim.state === "ended") return null;
    const open = _claim.state === "asked" || _claim.unwanted;
    return open && !_claiming && over(_claim) ? null : _claim;
  }

  /** Why no other link than `offerId` can be taken now; "" when it can. */
  private busy(offerId = ""): string {
    const claim = this.current();
    if (claim?.state === "asked" && (claim.offerId !== offerId || claim.unwanted)) {
      return "My node did not answer yet whether it took another link. /ad4m_bot no stops that.";
    }
    return claim?.state === "waiting" ? "I wait for the confirmation of another link. /ad4m_bot no stops that." : "";
  }

  /** Says whom the link names. Claims nothing. */
  private async look({ client }: Node, offer: Offer, from: Asker): Promise<string> {
    const stops = _stops;
    const noes = _noes.get(from.key);
    const busy = this.busy();
    if (busy) return busy;
    // A new claim replaces the last one, so a result that the gateway did not take is told here.
    const untold = _claim?.wake ? _claim : null;
    if (untold && untold.from.key !== from.key) {
      return "The result of an earlier link still waits for the one who sent it. They get it with a new link in their chat.";
    }
    const status: any = await this.call(client.identity.status(), "identity.status");
    if (status.did && status.revoked == null && status.unlinked == null) {
      return `I am a bot of a Coasys ID already: ${status.did}`;
    }
    const base = (url: string) => url.replace(/\/+$/, "");
    if (status.store?.url && base(status.store.url) !== base(offer.store)) {
      return explainRefusal("offer-store", offer.did);
    }
    const since = Date.now();
    const agent = await this.agent(client);
    const name = await this.nameOf(client, offer.did);
    if (_stops !== stops) return INTERRUPTED;
    if (_noes.get(from.key) !== noes) return "Stopped. Nothing was changed.";
    const taken = this.busy();
    if (taken) return taken;
    // Only now: a "yes" that came meanwhile was not for this link.
    _waiting = { offer, from, agent, since };
    return (
      (untold ? `About the earlier link: ${untold.wake}\n\n` : "") +
      `This link is of ${name ? `“${name}” (the name in their profile), ` : ""}${offer.did}\n` +
      `If I go on, I become this person's bot: what I write, and what I wrote before with this key, ` +
      `counts as written by their bot. Is this you? Then send: /ad4m_bot yes\n` +
      `If not: /ad4m_bot no`
    );
  }

  /** The first and last name in the public profile of `did`; "" when there is none. */
  private async nameOf(client: any, did: string): Promise<string> {
    try {
      const agent: any = await this.call(client.agent.byDID(did), "agent.byDID");
      const links: any[] = agent?.perspective?.links ?? [];
      const of = (predicate: string): string => {
        const target = links.filter((l) => l.data.predicate === predicate).pop()?.data.target ?? "";
        return target.replace(/^literal:(\/\/)?(string:|json:)?/, "");
      };
      return [of("we://first_name"), of("we://last_name")]
        .map((part) => decodeURIComponent(part).replace(/[\p{C}\s]+/gu, " ").trim())
        .filter(Boolean)
        .join(" ")
        .slice(0, NAME_MAX);
    } catch {
      return "";
    }
  }

  private async claim(node: Node, from: Asker): Promise<string> {
    const { client, credential } = node;
    const waiting = _waiting;
    if (_claiming) return "I am doing it.";
    if (!waiting) return NO_LINK;
    if (waiting.from.key !== from.key) return "Only the one who sent the link can say yes to it, in the same chat.";
    if (Date.now() - waiting.since > OFFER_TTL_MS) {
      _waiting = null;
      return explainRefusal("expired", waiting.offer.did);
    }
    const stops = _stops;
    const { offerId, did, text } = waiting.offer;
    const busy = this.busy(offerId);
    if (busy) return busy;
    _claiming = true;
    try {
      const agent = await this.agent(client);
      if (_stops !== stops) return INTERRUPTED;
      if (_waiting !== waiting) return NO_LINK;
      if (agent !== waiting.agent) {
        _waiting = null;
        return "I am another agent now than when you sent the link. Send it again.";
      }
      // Kept before the call: the node can take the link and its answer be late or lost.
      const claim: Claim = { offerId, did, from, agent, code: "", expires: now() + OFFER_TTL_MS / 1000, state: "asked" };
      const askedBefore = _claim?.offerId === offerId && _claim.state === "asked";
      _claim = claim;
      this.save(claim);
      let claimed: any;
      try {
        claimed = await this.call(client.identity.claimOffer(text, "OpenClaw bot"), "identity.claimOffer");
      } catch (e: any) {
        if (_stops !== stops) return INTERRUPTED;
        if (_claim !== claim) return STOPPED;
        // A refusal does not say that there is no claim: the node saves one before it asks the store.
        // Only a first try is cancelled at once; an earlier one may have made a claim to keep.
        if (/RPC error 4\d\d/.test(String(e?.message ?? e))) {
          const refusal = explainRefusal(this.warn(e, credential), did);
          if (askedBefore) {
            return `${refusal}\nMy node may have taken the link before. Send /ad4m_bot no first: that cancels it.`;
          }
          // The node saves a claim before it asks the store, so the refused one can be there.
          _waiting = null;
          claim.refused = true;
          claim.unwanted = true;
          this.save(claim);
          const cancelled = await this.cancel(node, claim);
          return cancelled === STOPPED ? refusal : `${refusal}\n${cancelled}`;
        }
        this.warn(e, credential);
        return claim.unwanted ? NOT_CANCELLED : UNKNOWN;
      }
      if (_stops !== stops) return INTERRUPTED;
      if (_claim !== claim) return STOPPED;
      _waiting = null;
      if (claim.unwanted) return await this.cancel(node, claim);
      // The kind is not in the link; the claim's answer says it. A device key would speak as the
      // person themselves.
      if (claimed.kind !== "bot") {
        claim.unwanted = true;
        this.save(claim);
        const cancelled = await this.cancel(node, claim);
        this.deps.logger.warn(`[ad4m-bot] Refused an offer of kind ${claimed.kind}`);
        const refusal =
          "I refuse this link: it would add me as one of your own devices, and I would speak as you. " +
          "Press Cancel there, and take “Add a bot”.";
        return cancelled === STOPPED ? refusal : `${refusal}\n${cancelled}`;
      }
      if (claimed.needsAccept) {
        await this.call(client.identity.acceptJoin(offerId), "identity.acceptJoin");
        if (_stops !== stops) return INTERRUPTED;
        if (_claim !== claim) return STOPPED;
        if (claim.unwanted) return await this.cancel(node, claim);
      }
      claim.code = claimed.matchCode;
      claim.expires = Number(claimed.expires);
      claim.state = "waiting";
      this.save(claim);
      _watch = this.follow(claim, true);
      this.deps.logger.info(`[ad4m-bot] Claimed a bot offer of ${did}; waiting for the confirmation`);
      return (
        `My code is ${claim.code}\n` +
        `Your app shows a code too. Only if it is the same, press Add there. If it is another one, press Cancel: ` +
        `then somebody else took the link.\nI wait and tell you when it is done.`
      );
    } finally {
      if (_stops === stops) _claiming = false;
    }
  }

  /**
   * Follows `claim` until the person confirms or the offer ends, then wakes the agent. `checked`:
   * the agent was compared with the claim's just now.
   */
  private async follow(claim: Claim, checked = false): Promise<void> {
    const text = await this.outcome(claim, checked);
    if (!text || _claim !== claim || claim.unwanted) return;
    claim.wake = text;
    this.save(claim);
    await this.deliver(claim);
  }

  /** Wakes the agent with the result of `claim`, again until the gateway takes it. */
  private async deliver(claim: Claim): Promise<void> {
    for (let wait = WAKE_RETRY_MS; _claim === claim; wait = Math.min(wait * 2, WAKE_RETRY_MAX_MS)) {
      const taken = await this.deps.wake(claim.wake!, claim.from.agentId);
      if (_claim !== claim) return;
      if (taken) {
        claim.wake = undefined;
        this.save(null);
        return;
      }
      await new Promise((resolve) => setTimeout(resolve, wait));
    }
  }

  /**
   * Waits for the end of `claim` and says it in the words of the wake; "" when nobody follows it.
   * A claim that this node or agent may not follow stays saved for a later start.
   */
  private async outcome(claim: Claim, checked: boolean): Promise<string> {
    const { deps } = this;
    let node: Node;
    try {
      node = this.open();
    } catch (e: any) {
      this.warn(`Not following the saved claim: ${e?.message ?? e}`);
      return "";
    }
    const { client, credential } = node;
    const followed = () => _claim === claim && !claim.unwanted;
    // An answer ends the wait, not a node that is still starting.
    const patience = now() + CONFIRM_GRACE_S;
    let end = "The time for it is over. Ask for a new link of “Add a bot”.";
    try {
      let until = claim.expires + CONFIRM_GRACE_S;
      let confirmed = false;
      // Asks once more after the deadline: the person may have confirmed while the gateway was down.
      for (let late = false; followed() && !late; ) {
        late = now() > until;
        try {
          if (!checked) {
            const agent = await this.agent(client);
            if (agent !== claim.agent) throw new OtherAgent(`The saved claim is of ${claim.agent}, and I am ${agent}`);
            if (!followed()) return "";
            checked = true;
          }
          const join: any = await this.call(client.identity.joinStatus(claim.offerId), "identity.joinStatus");
          if (!followed()) return "";
          if (join.state === "spent") {
            if (!confirmed) {
              // The offer's deadline no longer counts; the check of the mark gets its own time.
              confirmed = true;
              late = false;
              until = Math.max(until, now() + CONFIRM_GRACE_S);
              end = "The person confirmed, but my node did not say whether the log lists its key as a bot. /ad4m_bot status asks it again.";
            }
            const marked = Boolean(join.keyId) && (await this.hasBotMark(client));
            if (!followed()) return "";
            if (marked) {
              claim.state = "joined";
              if (deps.markAsBot) await declareBot(client, deps.logger);
              if (_claim !== claim) return "";
              deps.logger.info(`[ad4m-bot] Joined ${claim.did} as a bot (${join.keyId})`);
              return (
                `You are now a bot of the Coasys ID ${claim.did} (key ${join.keyId}). ` +
                "Tell your person that it is confirmed and works."
              );
            }
            end = "The person confirmed, but the log does not list this node's key as a bot. Check it before you write anything.";
            break;
          }
          if (!["open", "claimed"].includes(join.state)) {
            end = `The link ended (${join.state}) without a confirmation.`;
            break;
          }
        } catch (e: any) {
          // The store or the node can be away for a moment; the deadline ends the wait.
          this.warn(e, credential);
          if (e instanceof OtherAgent) return "";
          if (now() < patience) late = false;
        }
        if (!late) await new Promise((resolve) => setTimeout(resolve, POLL_MS));
      }
      if (!followed()) return "";
      claim.state = "ended";
      deps.logger.warn(`[ad4m-bot] Not joined: ${end}`);
      return `Becoming a bot of ${claim.did} did not work. ${end} Tell your person.`;
    } finally {
      client?.close?.();
    }
  }

  /**
   * After a cancel that failed: the node can still bind the agent, by a question for the claim's
   * state that it already had. Tells when it did, until the offer ends. It asks
   * `identity.status` only, which binds nothing.
   */
  private async settle(claim: Claim): Promise<void> {
    const { deps } = this;
    let node: Node;
    try {
      node = this.open();
    } catch (e: any) {
      this.warn(`Not looking for a late join: ${e?.message ?? e}`);
      return;
    }
    const { client, credential } = node;
    // A later `no` that cancels the claim drops it.
    const open = () => _claim === claim && claim.unwanted;
    let text = "";
    try {
      for (let late = false; open() && !late; ) {
        late = over(claim);
        try {
          const status: any = await this.call(client.identity.status(), "identity.status");
          if (!open()) return;
          if (status.did === claim.did && status.revoked == null && status.unlinked == null) {
            const marked = await this.hasBotMark(client);
            // The agent is compared too: the credential can be of another node by now.
            if ((await this.agent(client)) !== claim.agent || !open()) return;
            if (marked && deps.markAsBot) await declareBot(client, deps.logger);
            if (!open()) return;
            text =
              `I could not cancel the link of ${claim.did}, and it was confirmed. ` +
              (marked ? "You are now a bot of that Coasys ID. " : "Your key is in it but NOT marked as a bot: write nothing. ") +
              "Tell your person: remove it in the list of their devices if they did not want this.";
            break;
          }
          // Not joined, and the offer is over: there is nothing left to look for.
          if (late) this.save(null);
        } catch (e: any) {
          this.warn(e, credential);
          if (e instanceof OtherAgent) return;
        }
        if (!late) await new Promise((resolve) => setTimeout(resolve, POLL_MS));
      }
    } finally {
      client?.close?.();
    }
    if (!text) return;
    claim.state = "joined";
    claim.unwanted = false;
    claim.wake = text;
    this.save(claim);
    await this.deliver(claim);
  }

  private async hasBotMark(client: any): Promise<boolean> {
    const devices: any[] = await this.call(client.identity.devices(), "identity.devices");
    return devices.some((d) => d.thisDevice && d.bot);
  }

  /** Cancels `claim`, which is `unwanted` already, at the node. */
  private async cancel({ client, credential }: Node, claim: Claim): Promise<string> {
    const stops = _stops;
    try {
      await this.call(client.identity.cancelJoin(claim.offerId), "identity.cancelJoin");
    } catch (e: any) {
      if (_stops !== stops) return INTERRUPTED;
      const message = this.warn(e, credential);
      if (message.includes("already-joined")) {
        // The "no" came too late, so the result is still to be told. A new object: the watch of
        // the old one ends.
        if (_claim === claim) {
          _claim = { ...claim, state: "waiting", unwanted: false };
          this.save(_claim);
          _watch = this.follow(_claim);
        }
        return ADDED;
      }
      if (!message.includes("not-found")) {
        if (_claim === claim) _watch = this.settle(claim);
        return NOT_CANCELLED;
      }
      if (claim.state === "asked" && !claim.refused) {
        // The node may still get to the claim it was asked for.
        return (
          "My node has no claim of that link yet, but I do not know whether it is still taking it. " +
          "Press Cancel in your app, and send /ad4m_bot no again in a minute."
        );
      }
    }
    if (_stops !== stops) return INTERRUPTED;
    if (_claim === claim) {
      this.save(null);
      _claim = null;
    }
    return STOPPED;
  }

  private async status({ client }: Node, from: Asker): Promise<string> {
    const status: any = await this.call(client.identity.status(), "identity.status");
    const member = status.did && status.revoked == null && status.unlinked == null;
    const claim = this.current();
    if (!member && claim?.unwanted) return NOT_CANCELLED;
    if (!member && claim?.state === "asked") return UNKNOWN;
    if (!member && claim?.state === "waiting") {
      const agent = await this.agent(client);
      if (agent !== claim.agent) {
        return `The claim that waits is of ${claim.agent}, and I am ${agent} now. It stays saved for that agent.`;
      }
      const code = claim.from.key === from.key ? `My code is ${claim.code}` : "The one who sent the link has the code.";
      return `I wait for the confirmation. ${code}`;
    }
    await this.agent(client);
    if (!member) return "I am nobody's bot.";
    const mark = (await this.hasBotMark(client)) ? "as a bot" : "but NOT marked as a bot";
    return `I am in the Coasys ID ${status.did} (key ${status.keyId}), ${mark}.`;
  }
}

/** Registers `/ad4m_bot` (older hosts have no commands) and answers what runs it. */
export function registerBotCommand(api: any, deps: BotJoinDeps): BotJoin {
  const join = new BotJoin(deps);
  if (typeof api.registerCommand !== "function") return join;
  api.registerCommand({
    name: BOT_COMMAND,
    description: "Add me as a bot to your Coasys ID",
    acceptsArgs: true,
    requireAuth: true,
    requiredScopes: [OWNER_SCOPE],
    handler: async (ctx: any) => ({
      text: await join.run(ctx?.args ?? "", askerOf(ctx)),
    }),
  });
  return join;
}
