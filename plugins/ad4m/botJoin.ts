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
 * The link holds a secret: it is in no log line and no answer ({@link scrub}).
 */

import * as fs from "fs";
import * as path from "path";
import { declareBot } from "./agent";
import { isLoopbackEndpoint, withTimeout } from "./config";

export const BOT_COMMAND = "ad4m_bot";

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
  /** Wakes the agent with a text. */
  wake: (text: string) => Promise<boolean>;
  /** The `declareBot` config: whether the profile may say that the agent is a bot. */
  markAsBot: boolean;
  /** The plugin's state folder, once a service has started. */
  stateDir: () => string;
  logger: any;
}

interface Waiting {
  offer: Offer;
  /** Who sent the link, and where: only the same one says yes to it. */
  from: string;
  since: number;
}
interface Claim {
  offerId: string;
  did: string;
  /** Who sent the link, and where: only the same one says no to it. */
  from: string;
  /** "" while `asked`. */
  code: string;
  /** When the offer expires (unix seconds). */
  expires: number;
  /** `asked`: the node was asked to claim and has not answered, so the claim may exist. */
  state: "asked" | "waiting" | "joined" | "ended";
  /** `no` came while the node knew no claim yet: its late answer is cancelled. */
  unwanted?: boolean;
  /** The result, until the gateway has taken the wake with it. */
  wake?: string;
}

const now = (): number => Date.now() / 1000;
const over = (claim: Claim): boolean => now() > claim.expires + CONFIRM_GRACE_S;

// Module state: it survives a plugin reload, as index.ts's does.
let _waiting: Waiting | null = null;
let _claim: Claim | null = null;
let _claiming = false;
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
}

/** The claim that waits, so that a restart of the gateway does not lose it. It holds no secret. */
const STATE_FILE = "ad4m-bot-claim.json";

const STOPPED =
  "Stopped. I join nothing with that link, also if somebody confirms it now. Press Cancel in your app too.";
const UNKNOWN =
  "My node did not answer, so I do not know whether it took the link. Do not press Add in your app. " +
  "/ad4m_bot yes asks it again, /ad4m_bot no stops it.";
const INTERRUPTED = "I was stopped before this was done. Send /ad4m_bot status when I run again.";

const USAGE =
  "/ad4m_bot <link>: take the link that “Add a bot” gives\n" +
  "/ad4m_bot yes: go on with it\n" +
  "/ad4m_bot no: stop\n" +
  "/ad4m_bot status: whose bot I am";

export class BotJoin {
  constructor(private deps: BotJoinDeps) {}

  private save(claim: Claim | null): void {
    const dir = this.deps.stateDir();
    if (!dir) return;
    const file = path.join(dir, STATE_FILE);
    try {
      if (!claim) return fs.rmSync(file, { force: true });
      fs.mkdirSync(dir, { recursive: true });
      fs.writeFileSync(file, JSON.stringify(claim), { mode: 0o600 });
    } catch (e: any) {
      this.deps.logger.warn(`[ad4m-bot] Could not save the claim: ${e?.message ?? e}`);
    }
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
    if (claim.state === "asked") {
      // Nobody saw its code, so nothing is to be followed; `no` can still cancel it.
      if (over(claim)) this.save(null);
      else _claim = claim;
      return;
    }
    // The admin credential goes to this machine only. The claim stays saved for a later start.
    if (!isLoopbackEndpoint(deps.executorUrl)) {
      deps.logger.warn("[ad4m-bot] Not following the saved claim: executorUrl is not on loopback");
      return;
    }
    try {
      _watch = this.follow((_claim = claim), deps.credential());
    } catch (e: any) {
      _claim = null;
      deps.logger.warn(`[ad4m-bot] Could not follow the saved claim: ${e?.message ?? e}`);
    }
  }

  /** The answer to `/ad4m_bot <args>` of `from`. Never rejects. */
  async run(args: string, from: string): Promise<string> {
    const word = args.trim();
    let credential = "";
    let client: any;
    try {
      if (!word || word === "help") return USAGE;
      if (word === "no") {
        const claim = this.current();
        const holder = claim ? claim.from : _waiting?.from;
        if (claim?.state !== "joined" && holder !== undefined && holder !== from) {
          return "Only the one who sent the link can say no to it, in the same chat.";
        }
        if (!claim) {
          _waiting = null;
          return "Stopped. Nothing was changed.";
        }
      }
      const offer = readOffer(word);
      if (!offer && !["yes", "no", "status"].includes(word)) {
        return `This is not a link of “Add a bot”.\n${USAGE}`;
      }
      // The admin credential goes to this machine only, and the executor cancels a claim for a
      // caller on its own machine only.
      if (!isLoopbackEndpoint(this.deps.executorUrl)) {
        return "I can do this only with a node on my own machine (executorUrl is not on loopback).";
      }
      credential = this.deps.credential();
      client = this.deps.connect(this.deps.executorUrl, credential);
      if (offer) return await this.look(client, offer, from);
      if (word === "yes") return await this.claim(client, from, credential);
      if (word === "no") return await this.cancel(client);
      return await this.status(client);
    } catch (e: any) {
      const message = scrub(String(e?.message ?? e), credential);
      this.deps.logger.warn(`[ad4m-bot] ${message}`);
      return explainRefusal(message, _waiting?.offer.did ?? "<did:scid of the person>");
    } finally {
      client?.close?.();
    }
  }

  private call<T>(promise: Promise<T>, what: string): Promise<T> {
    return withTimeout(promise, CALL_TIMEOUT_MS, what);
  }

  /** The claim that is or may be at the node, or that joined; `null` when there is none. */
  private current(): Claim | null {
    if (!_claim || _claim.state === "ended") return null;
    return _claim.state === "asked" && !_claiming && over(_claim) ? null : _claim;
  }

  /** Says whom the link names. Claims nothing. */
  private async look(client: any, offer: Offer, from: string): Promise<string> {
    const stops = _stops;
    const claim = this.current();
    if (claim?.state === "asked") {
      return "My node did not answer yet whether it took another link. /ad4m_bot no stops that.";
    }
    if (claim?.state === "waiting") {
      return "I wait for the confirmation of another link. /ad4m_bot no stops that.";
    }
    const status: any = await this.call(client.identity.status(), "identity.status");
    if (status.did && status.revoked == null && status.unlinked == null) {
      return `I am a bot of a Coasys ID already: ${status.did}`;
    }
    const base = (url: string) => url.replace(/\/+$/, "");
    if (status.store?.url && base(status.store.url) !== base(offer.store)) {
      return explainRefusal("offer-store", offer.did);
    }
    if (_stops !== stops) return INTERRUPTED;
    _waiting = { offer, from, since: Date.now() };
    const name = await this.nameOf(client, offer.did);
    return (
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

  private async claim(client: any, from: string, credential: string): Promise<string> {
    const waiting = _waiting;
    if (_claiming) return "I am doing it.";
    if (!waiting) return "There is no link to go on with. Send /ad4m_bot <link> first.";
    if (waiting.from !== from) return "Only the one who sent the link can say yes to it, in the same chat.";
    if (Date.now() - waiting.since > OFFER_TTL_MS) {
      _waiting = null;
      return explainRefusal("expired", waiting.offer.did);
    }
    const stops = _stops;
    const { offerId, did, text } = waiting.offer;
    // Kept before the call: the node can take the link and its answer be late or lost.
    const claim: Claim = { offerId, did, from, code: "", expires: now() + OFFER_TTL_MS / 1000, state: "asked" };
    _claiming = true;
    _claim = claim;
    this.save(claim);
    try {
      let claimed: any;
      try {
        claimed = await this.call(client.identity.claimOffer(text, "OpenClaw bot"), "identity.claimOffer");
      } catch (e: any) {
        if (_stops !== stops) return INTERRUPTED;
        if (_claim !== claim) return STOPPED;
        const message = String(e?.message ?? e);
        // Only a refusal by the node says that there is no claim.
        if (/RPC error 4\d\d/.test(message)) {
          _claim = null;
          this.save(null);
          throw e;
        }
        this.deps.logger.warn(`[ad4m-bot] ${scrub(message, credential)}`);
        return UNKNOWN;
      }
      if (_stops !== stops) return INTERRUPTED;
      if (_claim !== claim) return STOPPED;
      _waiting = null;
      if (claim.unwanted) return await this.cancel(client);
      // The kind is not in the link; the claim's answer says it. A device key would speak as the
      // person themselves.
      if (claimed.kind !== "bot") {
        await this.cancel(client);
        this.deps.logger.warn(`[ad4m-bot] Refused an offer of kind ${claimed.kind}`);
        return (
          "I refuse this link: it would add me as one of your own devices, and I would speak as you. " +
          "Press Cancel there, and take “Add a bot”."
        );
      }
      if (claimed.needsAccept) {
        await this.call(client.identity.acceptJoin(offerId), "identity.acceptJoin");
        if (_stops !== stops) return INTERRUPTED;
        if (_claim !== claim) return STOPPED;
      }
      claim.code = claimed.matchCode;
      claim.expires = Number(claimed.expires);
      claim.state = "waiting";
      this.save(claim);
      _watch = this.follow(claim, credential);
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

  /** Follows `claim` until the person confirms or the offer ends, then wakes the agent. */
  private async follow(claim: Claim, credential: string): Promise<void> {
    const text = await this.outcome(claim, credential);
    if (!text || _claim !== claim) return;
    claim.wake = text;
    this.save(claim);
    await this.deliver(claim);
  }

  /** Wakes the agent with the result of `claim`, again until the gateway takes it. */
  private async deliver(claim: Claim): Promise<void> {
    for (let wait = WAKE_RETRY_MS; _claim === claim; wait = Math.min(wait * 2, WAKE_RETRY_MAX_MS)) {
      const taken = await this.deps.wake(claim.wake!);
      if (_claim !== claim) return;
      if (taken) return this.save(null);
      await new Promise((resolve) => setTimeout(resolve, wait));
    }
  }

  /** Waits for the end of `claim` and says it in the words of the wake; "" when nobody follows it. */
  private async outcome(claim: Claim, credential: string): Promise<string> {
    const { deps } = this;
    let client: any;
    let end = "The time for it is over. Ask for a new link of “Add a bot”.";
    try {
      client = deps.connect(deps.executorUrl, credential);
      let until = claim.expires + CONFIRM_GRACE_S;
      let confirmed = false;
      // Asks once more after the deadline: the person may have confirmed while the gateway was down.
      for (let late = false; _claim === claim && !late; ) {
        late = now() > until;
        try {
          const join: any = await this.call(client.identity.joinStatus(claim.offerId), "identity.joinStatus");
          if (_claim !== claim) return "";
          if (join.state === "spent") {
            if (!confirmed) {
              // The offer's deadline no longer counts; the check of the mark gets its own time.
              confirmed = true;
              late = false;
              until = Math.max(until, now() + CONFIRM_GRACE_S);
              end = "The person confirmed, but my node did not say whether the log lists its key as a bot. /ad4m_bot status asks it again.";
            }
            const marked = Boolean(join.keyId) && (await this.hasBotMark(client));
            if (_claim !== claim) return "";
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
          deps.logger.warn(`[ad4m-bot] ${scrub(String(e?.message ?? e), credential)}`);
        }
        if (!late) await new Promise((resolve) => setTimeout(resolve, POLL_MS));
      }
      if (_claim !== claim) return "";
      claim.state = "ended";
      deps.logger.warn(`[ad4m-bot] Not joined: ${end}`);
      return `Becoming a bot of ${claim.did} did not work. ${end} Tell your person.`;
    } catch (e: any) {
      claim.state = "ended";
      deps.logger.error(`[ad4m-bot] ${scrub(String(e?.message ?? e), credential)}`);
      return "";
    } finally {
      client?.close?.();
    }
  }

  private async hasBotMark(client: any): Promise<boolean> {
    const devices: any[] = await this.call(client.identity.devices(), "identity.devices");
    return devices.some((d) => d.thisDevice && d.bot);
  }

  private async cancel(client: any): Promise<string> {
    const claim = _claim!;
    if (claim.state === "joined") {
      return "I am added already. Remove me in the list of your devices, in the app that added me.";
    }
    const stops = _stops;
    try {
      await this.call(client.identity.cancelJoin(claim.offerId), "identity.cancelJoin");
    } catch (e: any) {
      // The node may still get to the claim it was asked for.
      if (claim.state !== "asked" || !/not-found/.test(String(e?.message ?? e))) throw e;
      claim.unwanted = true;
      return (
        "My node has no claim of that link yet, but I do not know whether it is still taking it. " +
        "Press Cancel in your app, and send /ad4m_bot no again in a minute."
      );
    }
    if (_stops !== stops) return INTERRUPTED;
    if (_claim === claim) {
      this.save(null);
      _claim = null;
      _waiting = null;
    }
    return STOPPED;
  }

  private async status(client: any): Promise<string> {
    const status: any = await this.call(client.identity.status(), "identity.status");
    if (status.did && status.revoked == null && status.unlinked == null) {
      const mark = (await this.hasBotMark(client)) ? "as a bot" : "but NOT marked as a bot";
      return `I am in the Coasys ID ${status.did} (key ${status.keyId}), ${mark}.`;
    }
    const claim = this.current();
    if (claim?.state === "asked") return UNKNOWN;
    if (claim?.state === "waiting") return `I wait for the confirmation. My code is ${claim.code}`;
    return "I am nobody's bot.";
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
    // The host's owner rule: an owner in a chat, or a gateway client with this scope.
    requiredScopes: ["operator.admin"],
    handler: async (ctx: any) => ({
      text: await join.run(ctx?.args ?? "", `${ctx?.channel ?? ""}|${ctx?.senderId ?? ""}`),
    }),
  });
  return join;
}
