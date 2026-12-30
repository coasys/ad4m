/**
 * A bare TURN client (RFC 8656) over TCP, for tests that must send a request at a moment of their
 * own choosing: a Refresh after the login ended, an Allocate with a login that has. A browser's
 * connection refreshes on its own schedule (libwebrtc refreshes a 10 minute allocation after 9),
 * which a test cannot move.
 *
 * It speaks the long-term credential mechanism, as coturn's `use-auth-secret` does: the key is
 * `MD5(username:realm:password)` and each request after the first carries the realm, the nonce
 * and a MESSAGE-INTEGRITY over the message.
 */

import { createHash, createHmac, randomBytes } from "node:crypto";
import { connect, type Socket } from "node:net";

const COOKIE = 0x2112a442;

const METHOD = { allocate: 0x003, refresh: 0x004, send: 0x006, data: 0x007, createPermission: 0x008 } as const;
const CLASS = { request: 0x0000, indication: 0x0010, success: 0x0100, error: 0x0110 } as const;
const ATTR = {
  username: 0x0006,
  integrity: 0x0008,
  errorCode: 0x0009,
  lifetime: 0x000d,
  xorPeerAddress: 0x0012,
  data: 0x0013,
  realm: 0x0014,
  nonce: 0x0015,
  xorRelayedAddress: 0x0016,
  requestedTransport: 0x0019,
} as const;

export interface TurnReply {
  /** `true` for a success response. */
  ok: boolean;
  /** The error code of an error response (401, 441, ...). */
  code?: number;
  attrs: Map<number, Buffer>;
}

export interface Address {
  ip: string;
  port: number;
}

const type = (method: number, cls: number) => ((method & 0xf80) << 2) | ((method & 0x70) << 1) | (method & 0xf) | cls;

function attribute(code: number, value: Buffer): Buffer {
  const header = Buffer.alloc(4);
  header.writeUInt16BE(code, 0);
  header.writeUInt16BE(value.length, 2);
  return Buffer.concat([header, value, Buffer.alloc((4 - (value.length % 4)) % 4)]);
}

function xorAddress({ ip, port }: Address): Buffer {
  const value = Buffer.alloc(8);
  value.writeUInt8(1, 1);
  value.writeUInt16BE(port ^ (COOKIE >>> 16), 2);
  const cookie = Buffer.alloc(4);
  cookie.writeUInt32BE(COOKIE, 0);
  ip.split(".").forEach((octet, index) => value.writeUInt8(Number(octet) ^ cookie[index], 4 + index));
  return value;
}

function readXorAddress(value: Buffer): Address {
  const cookie = Buffer.alloc(4);
  cookie.writeUInt32BE(COOKIE, 0);
  const port = value.readUInt16BE(2) ^ (COOKIE >>> 16);
  const ip = [0, 1, 2, 3].map((index) => value[4 + index] ^ cookie[index]).join(".");
  return { ip, port };
}

function message(typeCode: number, txid: Buffer, attrs: Buffer[]): Buffer {
  const body = Buffer.concat(attrs);
  const header = Buffer.alloc(20);
  header.writeUInt16BE(typeCode, 0);
  header.writeUInt16BE(body.length, 2);
  header.writeUInt32BE(COOKIE, 4);
  txid.copy(header, 8);
  return Buffer.concat([header, body]);
}

/** `raw` with a MESSAGE-INTEGRITY appended, computed as RFC 8489 section 14.5 says. */
function withIntegrity(raw: Buffer, key: Buffer): Buffer {
  const sized = Buffer.from(raw);
  sized.writeUInt16BE(raw.length - 20 + 24, 2);
  const mac = createHmac("sha1", key).update(sized).digest();
  return Buffer.concat([sized, attribute(ATTR.integrity, mac)]);
}

export class TurnClient {
  private buffer = Buffer.alloc(0);
  private pending = new Map<string, (reply: TurnReply) => void>();
  private realm = "";
  private nonce = Buffer.alloc(0);
  private key: Buffer | null = null;
  private username = "";
  /** Data the relay forwarded to this client, from the peers it holds a permission for. */
  readonly received: { from: Address; data: Buffer }[] = [];
  /** The address peers send to, once an Allocate succeeded. */
  relayed: Address | null = null;

  private constructor(private socket: Socket) {
    socket.on("data", (chunk) => this.onData(chunk));
    socket.on("error", () => {});
  }

  static async connect(host: string, port: number): Promise<TurnClient> {
    const socket = connect(port, host);
    await new Promise<void>((resolve, reject) => {
      socket.once("connect", resolve);
      socket.once("error", reject);
    });
    return new TurnClient(socket);
  }

  close(): void {
    this.socket.destroy();
  }

  private onData(chunk: Buffer): void {
    this.buffer = Buffer.concat([this.buffer, chunk]);
    while (this.buffer.length >= 20) {
      const length = this.buffer.readUInt16BE(2);
      if (this.buffer.length < 20 + length) return;
      const frame = this.buffer.subarray(0, 20 + length);
      this.buffer = this.buffer.subarray(20 + length);
      this.onMessage(Buffer.from(frame));
    }
  }

  private onMessage(frame: Buffer): void {
    const typeCode = frame.readUInt16BE(0);
    const txid = frame.subarray(8, 20);
    const attrs = new Map<number, Buffer>();
    for (let at = 20; at + 4 <= frame.length; ) {
      const code = frame.readUInt16BE(at);
      const size = frame.readUInt16BE(at + 2);
      attrs.set(code, frame.subarray(at + 4, at + 4 + size));
      at += 4 + size + ((4 - (size % 4)) % 4);
    }
    const cls = typeCode & 0x0110;
    const method = (typeCode & 0xf) | ((typeCode >> 1) & 0x70) | ((typeCode >> 2) & 0xf80);
    if (cls === CLASS.indication && method === METHOD.data) {
      this.received.push({ from: readXorAddress(attrs.get(ATTR.xorPeerAddress)!), data: Buffer.from(attrs.get(ATTR.data)!) });
      return;
    }
    const waiting = this.pending.get(txid.toString("hex"));
    if (!waiting) return;
    this.pending.delete(txid.toString("hex"));
    const code = attrs.get(ATTR.errorCode);
    waiting({
      ok: cls === CLASS.success,
      code: code ? code.readUInt8(2) * 100 + code.readUInt8(3) : undefined,
      attrs,
    });
  }

  private request(method: number, attrs: Buffer[], authenticated: boolean): Promise<TurnReply> {
    const txid = randomBytes(12);
    let raw = message(type(method, CLASS.request), txid, attrs);
    if (authenticated) {
      raw = withIntegrity(
        message(type(method, CLASS.request), txid, [
          ...attrs,
          attribute(ATTR.username, Buffer.from(this.username)),
          attribute(ATTR.realm, Buffer.from(this.realm)),
          attribute(ATTR.nonce, this.nonce),
        ]),
        this.key!,
      );
    }
    return new Promise<TurnReply>((resolve, reject) => {
      const timer = setTimeout(() => reject(new Error("the relay did not answer")), 10_000);
      this.pending.set(txid.toString("hex"), (reply) => {
        clearTimeout(timer);
        resolve(reply);
      });
      this.socket.write(raw);
    });
  }

  /**
   * Allocate a UDP relay with `login`. The relay's first answer is the 401 that carries its realm and
   * nonce; the reply returned is the answer to the request that holds the login: a success with the
   * relayed address, or the error (a 401 again when the relay refuses the login).
   */
  async allocate(login: { username: string; credential: string }): Promise<TurnReply> {
    const transport = attribute(ATTR.requestedTransport, Buffer.from([17, 0, 0, 0]));
    const challenge = await this.request(METHOD.allocate, [transport], false);
    if (challenge.code !== 401) throw new Error(`the relay did not challenge the first Allocate: ${JSON.stringify(challenge.code)}`);
    this.username = login.username;
    this.realm = challenge.attrs.get(ATTR.realm)!.toString();
    this.nonce = challenge.attrs.get(ATTR.nonce)!;
    this.key = createHash("md5").update(`${login.username}:${this.realm}:${login.credential}`).digest();
    const reply = await this.request(METHOD.allocate, [transport], true);
    if (reply.ok) this.relayed = readXorAddress(reply.attrs.get(ATTR.xorRelayedAddress)!);
    return reply;
  }

  /** A Refresh on this allocation, signed with the key the Allocate made, as a browser's refresh is. */
  refresh(lifetimeSeconds: number): Promise<TurnReply> {
    const lifetime = Buffer.alloc(4);
    lifetime.writeUInt32BE(lifetimeSeconds, 0);
    return this.request(METHOD.refresh, [attribute(ATTR.lifetime, lifetime)], true);
  }

  /** Let `peer` send to the relayed address. */
  createPermission(peer: Address): Promise<TurnReply> {
    return this.request(METHOD.createPermission, [attribute(ATTR.xorPeerAddress, xorAddress(peer))], true);
  }

  /** Send `data` to `peer` through the relay: a Send indication, which has no answer. */
  send(peer: Address, data: Buffer): void {
    const txid = randomBytes(12);
    this.socket.write(
      message(type(METHOD.send, CLASS.indication), txid, [
        attribute(ATTR.xorPeerAddress, xorAddress(peer)),
        attribute(ATTR.data, data),
      ]),
    );
  }
}
