import Database from "better-sqlite3";
import { mkdirSync } from "node:fs";
import { dirname } from "node:path";
import {
  EMPTY_REVISION,
  xorInto,
  type BatchCommit,
  type LogEntry,
} from "./types.js";

const SCHEMA = `
CREATE TABLE IF NOT EXISTS rooms (
  id TEXT PRIMARY KEY,
  admin_did TEXT NOT NULL,
  created_at TEXT NOT NULL,
  -- The vouched identity (did:scid) whose pass created the room; NULL when the server runs without a membrane.
  owner_scid TEXT
);
CREATE TABLE IF NOT EXISTS acl (
  room_id TEXT,
  did TEXT,
  added_at TEXT,
  PRIMARY KEY (room_id, did)
);
-- The live links of each room: a link's hash (32 bytes) and the sequence of the commit that
-- added it. The link itself is in that commit's batch.
CREATE TABLE IF NOT EXISTS links (
  room_id TEXT NOT NULL,
  hash BLOB NOT NULL,
  sequence INTEGER NOT NULL,
  PRIMARY KEY (room_id, hash)
) WITHOUT ROWID;
-- The commit log. added and removed hold the hashes the commit changed, packed 32 bytes each;
-- revision is the room's revision just after it. The nonce and ciphertext stay the base64 the
-- client sent: a read of a TEXT value costs a fraction of a BLOB's, and the log is read far
-- more often than written. The ciphertext is the last column, so a read of the columns before
-- it does not load it.
CREATE TABLE IF NOT EXISTS diffs (
  room_id TEXT NOT NULL,
  sequence INTEGER NOT NULL,
  revision BLOB NOT NULL,
  author_did TEXT NOT NULL,
  timestamp TEXT NOT NULL,
  key_version INTEGER NOT NULL,
  nonce TEXT NOT NULL,
  added BLOB NOT NULL,
  removed BLOB NOT NULL,
  ciphertext TEXT NOT NULL
);
CREATE TABLE IF NOT EXISTS sessions (
  token TEXT PRIMARY KEY,
  room_id TEXT,
  did TEXT,
  expires_at TEXT
);
CREATE TABLE IF NOT EXISTS room_keys (
  room_id TEXT,
  did TEXT,
  encrypted_key TEXT,
  version INTEGER,
  PRIMARY KEY (room_id, did, version)
);
-- The admin's commitment to each room key version: a member keeps an opened key only if it
-- matches, so a member cannot grant a wrong key that decrypts.
CREATE TABLE IF NOT EXISTS room_key_commitments (
  room_id TEXT,
  version INTEGER,
  commitment TEXT,
  PRIMARY KEY (room_id, version)
);
CREATE TABLE IF NOT EXISTS server_identity (
  key_type TEXT PRIMARY KEY,
  public_key TEXT,
  private_key TEXT
);
CREATE UNIQUE INDEX IF NOT EXISTS idx_diffs_room_seq ON diffs(room_id, sequence);
-- The live links by the entry that added them: /render reads only the entries a live link names.
CREATE INDEX IF NOT EXISTS idx_links_room_seq ON links(room_id, sequence);
CREATE INDEX IF NOT EXISTS idx_acl_room ON acl(room_id);
CREATE INDEX IF NOT EXISTS idx_sessions_room_did ON sessions(room_id, did);
-- Append-only record of ACL changes: who admitted or removed whom, and through which path.
CREATE TABLE IF NOT EXISTS acl_changes (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  room_id TEXT NOT NULL,
  did TEXT NOT NULL,
  action TEXT NOT NULL,
  actor TEXT NOT NULL,
  source TEXT NOT NULL,
  at TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_acl_changes_room ON acl_changes(room_id, id);
`;

export interface RoomRow {
  id: string;
  admin_did: string;
  created_at: string;
  owner_scid: string | null;
}

export interface AclRow {
  room_id: string;
  did: string;
  added_at: string;
}

/** One row of the ACL audit trail. `source` is "operator" (actor = signed-in login) or "room-admin" (actor = admin DID). */
export interface AclChangeRow {
  id: number;
  room_id: string;
  did: string;
  action: "add" | "remove";
  actor: string;
  source: "operator" | "room-admin";
  at: string;
}

/** A diffs row as the log reads it: the BLOB columns come back as lowercase hex. */
interface DiffRow {
  sequence: number;
  revision: string;
  key_version: number;
  nonce: string;
  added: string;
  removed: string;
  ciphertext: string;
}

/** The diffs columns of a `DiffRow`. */
const DIFF_COLUMNS = `sequence, lower(hex(revision)) AS revision, key_version, nonce,
  lower(hex(added)) AS added, lower(hex(removed)) AS removed, ciphertext`;

/** The room's last sequence (0 for none) and its revision then. */
export interface RoomHead {
  sequence: number;
  revision: string;
}

const HASH_BYTES = 32;

/** Packs 64-hex hashes into one buffer, 32 bytes each. */
function packHashes(hashes: string[]): Buffer {
  const packed = Buffer.alloc(hashes.length * HASH_BYTES);
  hashes.forEach((hash, i) => packed.write(hash, i * HASH_BYTES, "hex"));
  return packed;
}

const HASH_HEX = 2 * HASH_BYTES;

/** The 64-hex hashes the hex of a packed column holds. */
function unpackHashes(packed: string): string[] {
  const out: string[] = [];
  for (let i = 0; i < packed.length; i += HASH_HEX) out.push(packed.slice(i, i + HASH_HEX));
  return out;
}

function toEntry(row: DiffRow, added: string[], removed: string[]): LogEntry {
  return {
    sequence: row.sequence,
    revision: row.revision,
    batch: { ciphertext: row.ciphertext, nonce: row.nonce, key_version: row.key_version },
    added,
    removed,
  };
}

export interface SessionRow {
  token: string;
  room_id: string;
  did: string;
  expires_at: string;
}

export interface RoomKeyRow {
  room_id: string;
  did: string;
  encrypted_key: string;
  version: number;
  /** The version's commitment; null for a version rotated before commitments. */
  commitment: string | null;
}

export interface ServerIdentityRow {
  key_type: string;
  public_key: string;
  private_key: string;
}

/**
 * Thin synchronous wrapper around better-sqlite3 exposing all the query
 * shapes the rest of the server needs. Kept dependency-free of any other
 * module in this package so it can be imported everywhere without cycles.
 */
export class LinkServerDB {
  readonly raw: Database.Database;

  // Cached prepared statements — prepared once, reused for the lifetime of
  // the DB connection, so a commit of many hashes does not re-parse the
  // same INSERT for each one.
  private readonly stmts: ReturnType<LinkServerDB["prepareStatements"]>;

  constructor(filePath: string) {
    if (filePath !== ":memory:") {
      mkdirSync(dirname(filePath), { recursive: true });
    }
    this.raw = new Database(filePath);
    this.raw.pragma("journal_mode = WAL");
    this.raw.pragma("foreign_keys = ON");
    this.raw.exec(SCHEMA);
    // A database made before the membrane has no owner column.
    if (!(this.raw.pragma("table_info(rooms)") as Array<{ name: string }>).some((c) => c.name === "owner_scid")) {
      this.raw.exec("ALTER TABLE rooms ADD COLUMN owner_scid TEXT");
    }
    this.stmts = this.prepareStatements();
  }

  private prepareStatements() {
    return {
      getRoom: this.raw.prepare("SELECT * FROM rooms WHERE id = ?"),
      listRooms: this.raw.prepare(
        `SELECT r.*, (SELECT COUNT(*) FROM acl a WHERE a.room_id = r.id) AS member_count
         FROM rooms r ORDER BY r.created_at DESC`
      ),
      createRoom: this.raw.prepare(
        "INSERT INTO rooms (id, admin_did, created_at, owner_scid) VALUES (?, ?, ?, ?)"
      ),

      getAcl: this.raw.prepare("SELECT * FROM acl WHERE room_id = ? ORDER BY added_at ASC"),
      isMember: this.raw.prepare("SELECT 1 FROM acl WHERE room_id = ? AND did = ?"),
      addAcl: this.raw.prepare("INSERT OR IGNORE INTO acl (room_id, did, added_at) VALUES (?, ?, ?)"),
      removeAcl: this.raw.prepare("DELETE FROM acl WHERE room_id = ? AND did = ?"),
      transferAdmin: this.raw.prepare("UPDATE rooms SET admin_did = ? WHERE id = ?"),
      recordAclChange: this.raw.prepare(
        "INSERT INTO acl_changes (room_id, did, action, actor, source, at) VALUES (?, ?, ?, ?, ?, ?)"
      ),
      getAclChanges: this.raw.prepare(
        "SELECT * FROM acl_changes WHERE room_id = ? ORDER BY id DESC LIMIT ?"
      ),
      getLatestAdds: this.raw.prepare(
        `SELECT * FROM acl_changes WHERE id IN
           (SELECT MAX(id) FROM acl_changes WHERE room_id = ? AND action = 'add' GROUP BY did)`
      ),

      insertLink: this.raw.prepare(
        "INSERT OR IGNORE INTO links (room_id, hash, sequence) VALUES (?, ?, ?)"
      ),
      removeLink: this.raw.prepare("DELETE FROM links WHERE room_id = ? AND hash = ?"),
      linkSequence: this.raw.prepare("SELECT sequence FROM links WHERE room_id = ? AND hash = unhex(?)").pluck(),
      liveSequences: this.raw.prepare(
        `SELECT DISTINCT sequence FROM links WHERE room_id = ? AND sequence > ? AND sequence <= ?
         ORDER BY sequence ASC`
      ).pluck(),

      head: this.raw.prepare(
        "SELECT sequence, revision FROM diffs WHERE room_id = ? ORDER BY sequence DESC LIMIT 1"
      ),
      revisionAt: this.raw.prepare("SELECT revision FROM diffs WHERE room_id = ? AND sequence = ?").pluck(),
      appendDiff: this.raw.prepare(
        `INSERT INTO diffs (room_id, sequence, revision, author_did, timestamp, key_version, nonce, added, removed, ciphertext)
         VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`
      ),
      diffsAfter: this.raw.prepare(
        `SELECT ${DIFF_COLUMNS} FROM diffs WHERE room_id = ? AND sequence > ? ORDER BY sequence ASC`
      ),
      diffAt: this.raw.prepare(`SELECT ${DIFF_COLUMNS} FROM diffs WHERE room_id = ? AND sequence = ?`),

      createSession: this.raw.prepare(
        "INSERT OR REPLACE INTO sessions (token, room_id, did, expires_at) VALUES (?, ?, ?, ?)"
      ),
      getSession: this.raw.prepare("SELECT * FROM sessions WHERE token = ?"),
      deleteSessionsForDid: this.raw.prepare("DELETE FROM sessions WHERE room_id = ? AND did = ?"),

      addRoomKey: this.raw.prepare(
        `INSERT OR REPLACE INTO room_keys (room_id, did, encrypted_key, version)
         VALUES (?, ?, ?, ?)`
      ),
      getAllRoomKeys: this.raw.prepare(
        `SELECT k.*, c.commitment FROM room_keys k
         LEFT JOIN room_key_commitments c ON c.room_id = k.room_id AND c.version = k.version
         WHERE k.room_id = ? AND k.did = ? ORDER BY k.version ASC`
      ),
      getLatestKeyVersion: this.raw.prepare(
        `SELECT COALESCE(MAX(version), 0) AS max FROM (
           SELECT version FROM room_keys WHERE room_id = ?
           UNION ALL SELECT version FROM room_key_commitments WHERE room_id = ?)`
      ),
      addKeyCommitment: this.raw.prepare(
        `INSERT INTO room_key_commitments (room_id, version, commitment) VALUES (?, ?, ?)`
      ),
      deleteRoomKey: this.raw.prepare(
        `DELETE FROM room_keys WHERE room_id = ? AND did = ? AND version = ?`
      ),
      getAllMemberKeyVersions: this.raw.prepare(
        `SELECT did, version FROM room_keys WHERE room_id = ? ORDER BY did, version ASC`
      ),
      addRoomKeyIfMissing: this.raw.prepare(
        `INSERT OR IGNORE INTO room_keys (room_id, did, encrypted_key, version)
         VALUES (?, ?, ?, ?)`
      ),

      getIdentity: this.raw.prepare("SELECT * FROM server_identity WHERE key_type = ?"),
      setIdentity: this.raw.prepare(
        `INSERT OR REPLACE INTO server_identity (key_type, public_key, private_key)
         VALUES (?, ?, ?)`
      ),

      // session sweep
      deleteExpiredSessions: this.raw.prepare(
        "DELETE FROM sessions WHERE expires_at < ?"
      ),

    };
  }

  close(): void {
    this.raw.close();
  }

  // ---- rooms ----

  getRoom(roomId: string): RoomRow | undefined {
    return this.stmts.getRoom.get(roomId) as RoomRow | undefined;
  }

  /** Every room with its ACL size, newest first. Operator listing only. */
  listRooms(): Array<RoomRow & { member_count: number }> {
    return this.stmts.listRooms.all() as Array<RoomRow & { member_count: number }>;
  }

  /** Every room is end-to-end encrypted: the commit route refuses plaintext links from creation. */
  createRoom(roomId: string, adminDid: string, ownerScid: string | null = null): RoomRow {
    const createdAt = new Date().toISOString();
    this.stmts.createRoom.run(roomId, adminDid, createdAt, ownerScid);
    return { id: roomId, admin_did: adminDid, created_at: createdAt, owner_scid: ownerScid };
  }

  // ---- acl ----

  getAcl(roomId: string): AclRow[] {
    return this.stmts.getAcl.all(roomId) as AclRow[];
  }

  isMember(roomId: string, did: string): boolean {
    return this.stmts.isMember.get(roomId, did) !== undefined;
  }

  /** Returns false when the DID was already a member. */
  addAcl(roomId: string, did: string): boolean {
    return this.stmts.addAcl.run(roomId, did, new Date().toISOString()).changes > 0;
  }

  /** Returns false when the DID was not a member. */
  removeAcl(roomId: string, did: string): boolean {
    return this.stmts.removeAcl.run(roomId, did).changes > 0;
  }

  recordAclChange(
    roomId: string,
    did: string,
    action: AclChangeRow["action"],
    actor: string,
    source: AclChangeRow["source"]
  ): void {
    this.stmts.recordAclChange.run(roomId, did, action, actor, source, new Date().toISOString());
  }

  /** Newest first. */
  getAclChanges(roomId: string, limit = 100): AclChangeRow[] {
    return this.stmts.getAclChanges.all(roomId, limit) as AclChangeRow[];
  }

  /** The latest "add" per DID over the whole history: who admitted each current member. */
  getLatestAdds(roomId: string): AclChangeRow[] {
    return this.stmts.getLatestAdds.all(roomId) as AclChangeRow[];
  }

  // ---- links (live OR-Set) and the commit log ----

  /** The room's last sequence and its revision then; `{0, EMPTY_REVISION}` for a room without commits. */
  head(roomId: string): RoomHead {
    const row = this.stmts.head.get(roomId) as { sequence: number; revision: Buffer } | undefined;
    return row ? { sequence: row.sequence, revision: row.revision.toString("hex") } : { sequence: 0, revision: EMPTY_REVISION };
  }

  /** The room's revision just after the commit at `sequence` (the empty revision at 0). */
  revisionAt(roomId: string, sequence: number): string {
    const revision = this.stmts.revisionAt.get(roomId, sequence) as Buffer | undefined;
    return revision ? revision.toString("hex") : EMPTY_REVISION;
  }

  /**
   * Applies a commit to the live set (OR-Set: insert by hash, remove by hash)
   * and appends to the log the part that changed it, in one transaction. A
   * hash already live is not added again, a hash not live is not removed, and
   * a hash the commit also removes is not added. A commit that changes
   * nothing (a resend, or additions and removals that cancel out) appends
   * nothing: it returns null.
   *
   * The revision is kept incrementally by XOR, O(1) per link whatever the
   * room's size, and stored with each entry.
   */
  commit(roomId: string, commit: BatchCommit, authorDid: string): LogEntry | null {
    const run = this.raw.transaction(() => {
      const head = this.stmts.head.get(roomId) as { sequence: number; revision: Buffer } | undefined;
      const sequence = (head?.sequence ?? 0) + 1;
      const revision = Buffer.alloc(HASH_BYTES);
      if (head) xorInto(revision, head.revision);
      const removing = new Set(commit.removed);
      // The removal wins: a hash this commit also removes is not inserted.
      const added = commit.added.filter((hash) => {
        if (removing.has(hash)) return false;
        const bytes = Buffer.from(hash, "hex");
        if (this.stmts.insertLink.run(roomId, bytes, sequence).changes === 0) return false;
        xorInto(revision, bytes);
        return true;
      });
      const removed = commit.removed.filter((hash) => {
        const bytes = Buffer.from(hash, "hex");
        if (this.stmts.removeLink.run(roomId, bytes).changes === 0) return false;
        xorInto(revision, bytes);
        return true;
      });
      if (added.length === 0 && removed.length === 0) return null;
      const { batch } = commit;
      this.stmts.appendDiff.run(
        roomId, sequence, revision, authorDid, new Date().toISOString(), batch.key_version,
        batch.nonce, packHashes(added), packHashes(removed), batch.ciphertext
      );
      return { sequence, revision: revision.toString("hex"), batch, added, removed };
    });
    return run();
  }

  /** The log after `since`, in sequence order, read lazily: the caller stops when its page is full. */
  *entriesSince(roomId: string, since: number): IterableIterator<LogEntry> {
    for (const row of this.stmts.diffsAfter.iterate(roomId, since) as IterableIterator<DiffRow>) {
      yield toEntry(row, unpackHashes(row.added), unpackHashes(row.removed));
    }
  }

  /**
   * The entries in `(after, upto]` that still add a live link, in sequence
   * order, read lazily, each naming in `added` only its hashes still live and
   * nothing in `removed`. A link is live from the entry that added it until
   * one removes it, and the live set names that entry, so only the entries
   * the live set names are read: an entry whose links were all removed costs
   * nothing, however long the removed history.
   */
  *liveEntries(roomId: string, after: number, upto: number): IterableIterator<LogEntry> {
    for (const sequence of this.stmts.liveSequences.iterate(roomId, after, upto) as IterableIterator<number>) {
      const row = this.stmts.diffAt.get(roomId, sequence) as DiffRow;
      const live = unpackHashes(row.added).filter((hash) => this.stmts.linkSequence.get(roomId, hash) === sequence);
      yield toEntry(row, live, []);
    }
  }

  /** The hashes of `hashes` that are not live in the room. */
  missing(roomId: string, hashes: string[]): string[] {
    return hashes.filter((hash) => this.stmts.linkSequence.get(roomId, hash) === undefined);
  }

  // ---- sessions ----

  createSession(
    token: string,
    roomId: string,
    did: string,
    expiresAt: string
  ): void {
    this.stmts.createSession.run(token, roomId, did, expiresAt);
  }

  getSession(token: string): SessionRow | undefined {
    return this.stmts.getSession.get(token) as SessionRow | undefined;
  }

  deleteSessionsForDid(roomId: string, did: string): void {
    this.stmts.deleteSessionsForDid.run(roomId, did);
  }

  // ---- room keys (E2E) ----

  addRoomKey(
    roomId: string,
    did: string,
    version: number,
    encryptedKey: string
  ): void {
    this.stmts.addRoomKey.run(roomId, did, encryptedKey, version);
  }

  getAllRoomKeys(roomId: string, did: string): RoomKeyRow[] {
    return this.stmts.getAllRoomKeys.all(roomId, did) as RoomKeyRow[];
  }

  getLatestKeyVersion(roomId: string): number {
    const row = this.stmts.getLatestKeyVersion.get(roomId, roomId) as { max: number };
    return row.max;
  }

  /** Returns a map of DID → version numbers for all members who have any keys in this room. */
  getAllMemberKeyVersions(roomId: string): Map<string, number[]> {
    const rows = this.stmts.getAllMemberKeyVersions.all(roomId) as { did: string; version: number }[];
    const result = new Map<string, number[]>();
    for (const row of rows) {
      const versions = result.get(row.did);
      if (versions) {
        versions.push(row.version);
      } else {
        result.set(row.did, [row.version]);
      }
    }
    return result;
  }

  addKeyCommitment(roomId: string, version: number, commitment: string): void {
    this.stmts.addKeyCommitment.run(roomId, version, commitment);
  }

  /** Deletes one member's box for one version; true when there was one. */
  deleteRoomKey(roomId: string, did: string, version: number): boolean {
    return this.stmts.deleteRoomKey.run(roomId, did, version).changes > 0;
  }

  /** INSERT OR IGNORE — stores a sealed key only if that (room, did, version) doesn't exist yet. */
  addRoomKeyIfMissing(roomId: string, did: string, version: number, encryptedKey: string): boolean {
    const info = this.stmts.addRoomKeyIfMissing.run(roomId, did, encryptedKey, version);
    return info.changes > 0;
  }

  // ---- admin transfer ----

  transferAdmin(roomId: string, newAdminDid: string): void {
    this.stmts.transferAdmin.run(newAdminDid, roomId);
  }

  // ---- server identity ----

  getIdentity(keyType: string): ServerIdentityRow | undefined {
    return this.stmts.getIdentity.get(keyType) as ServerIdentityRow | undefined;
  }

  setIdentity(keyType: string, publicKey: string, privateKey: string): void {
    this.stmts.setIdentity.run(keyType, publicKey, privateKey);
  }

  // ---- session sweep ----

  /** Delete all sessions whose expiry has passed. Returns the count removed. */
  sweepExpiredSessions(): number {
    const info = this.stmts.deleteExpiredSessions.run(new Date().toISOString());
    return info.changes;
  }

}
