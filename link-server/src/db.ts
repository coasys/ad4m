import Database from "better-sqlite3";
import { mkdirSync } from "node:fs";
import { dirname } from "node:path";
import {
  EMPTY_REVISION,
  isBatchCommit,
  linkHash,
  xorHex,
  type CommitEntry,
} from "./types.js";

const SCHEMA = `
CREATE TABLE IF NOT EXISTS rooms (
  id TEXT PRIMARY KEY,
  admin_did TEXT NOT NULL,
  created_at TEXT NOT NULL,
  revision TEXT
);
CREATE TABLE IF NOT EXISTS acl (
  room_id TEXT,
  did TEXT,
  added_at TEXT,
  PRIMARY KEY (room_id, did)
);
CREATE TABLE IF NOT EXISTS links (
  room_id TEXT,
  link_hash TEXT,
  link_data TEXT,
  sequence INTEGER,
  PRIMARY KEY (room_id, link_hash)
);
CREATE TABLE IF NOT EXISTS diffs (
  room_id TEXT,
  sequence INTEGER,
  diff_data TEXT,
  timestamp TEXT,
  author_did TEXT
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
CREATE INDEX IF NOT EXISTS idx_links_room ON links(room_id);
-- The keyset of a paged /render: (sequence, link_hash) within a room.
CREATE INDEX IF NOT EXISTS idx_links_room_seq_hash ON links(room_id, sequence, link_hash);
CREATE INDEX IF NOT EXISTS idx_diffs_room_seq ON diffs(room_id, sequence);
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
  revision: string | null;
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

export interface LinkRow {
  room_id: string;
  link_hash: string;
  /** The link's JSON; null for a link of a batch commit, whose data is in the batch at `sequence`. */
  link_data: string | null;
  sequence: number;
}

export interface DiffRow {
  room_id: string;
  sequence: number;
  diff_data: string;
  timestamp: string;
  author_did: string;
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
  // the DB connection. Avoids re-parsing SQL on every call (particularly
  // inside applyDiffAndAppend where 1500 links per transaction would
  // otherwise prepare the same INSERT 1500 times).
  private readonly stmts: ReturnType<LinkServerDB["prepareStatements"]>;

  constructor(filePath: string) {
    if (filePath !== ":memory:") {
      mkdirSync(dirname(filePath), { recursive: true });
    }
    this.raw = new Database(filePath);
    this.raw.pragma("journal_mode = WAL");
    this.raw.pragma("foreign_keys = ON");
    this.raw.exec(SCHEMA);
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
        "INSERT INTO rooms (id, admin_did, created_at, revision) VALUES (?, ?, ?, ?)"
      ),
      updateRevision: this.raw.prepare("UPDATE rooms SET revision = ? WHERE id = ?"),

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
        `INSERT OR IGNORE INTO links (room_id, link_hash, link_data, sequence)
         VALUES (?, ?, ?, ?)`
      ),
      removeLink: this.raw.prepare("DELETE FROM links WHERE room_id = ? AND link_hash = ?"),
      getActiveLinksAfter: this.raw.prepare(
        `SELECT * FROM links
         WHERE room_id = ? AND sequence <= ? AND (sequence > ? OR (sequence = ? AND link_hash > ?))
         ORDER BY sequence ASC, link_hash ASC`
      ),
      countLinksAt: this.raw.prepare(
        "SELECT COUNT(*) AS count FROM links WHERE room_id = ? AND sequence = ?"
      ),

      getNextSequence: this.raw.prepare(
        "SELECT COALESCE(MAX(sequence), 0) + 1 AS next FROM diffs WHERE room_id = ?"
      ),
      getMaxSequence: this.raw.prepare(
        "SELECT COALESCE(MAX(sequence), 0) AS max FROM diffs WHERE room_id = ?"
      ),
      appendDiff: this.raw.prepare(
        `INSERT INTO diffs (room_id, sequence, diff_data, timestamp, author_did)
         VALUES (?, ?, ?, ?, ?)`
      ),
      getDiffsSince: this.raw.prepare(
        "SELECT * FROM diffs WHERE room_id = ? AND sequence > ? ORDER BY sequence ASC"
      ),
      getDiff: this.raw.prepare("SELECT * FROM diffs WHERE room_id = ? AND sequence = ?"),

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
  createRoom(roomId: string, adminDid: string): RoomRow {
    const createdAt = new Date().toISOString();
    this.stmts.createRoom.run(roomId, adminDid, createdAt, EMPTY_REVISION);
    return { id: roomId, admin_did: adminDid, created_at: createdAt, revision: EMPTY_REVISION };
  }

  /** Returns the revision for a room. Always present — set at creation and updated on every commit. */
  getRoomRevision(roomId: string): string {
    const room = this.getRoom(roomId);
    return room?.revision ?? EMPTY_REVISION;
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

  // ---- links (active OR-Set) ----

  /** Returns true if the link was actually inserted (false if it already existed). */
  insertLink(
    roomId: string,
    linkHash: string,
    linkData: string | null,
    sequence: number
  ): boolean {
    const info = this.stmts.insertLink.run(roomId, linkHash, linkData, sequence);
    return info.changes > 0;
  }

  /** Returns true if a link was actually removed (false if it did not exist). */
  removeLink(roomId: string, linkHash: string): boolean {
    const info = this.stmts.removeLink.run(roomId, linkHash);
    return info.changes > 0;
  }

  /**
   * The active links that were added at or before `upto`, in
   * `(sequence, link_hash)` order, strictly after the cursor `after`
   * (`{sequence: 0, hash: ""}` for the first page), read lazily: the caller
   * stops when its page is full. A link added after `upto` gets a sequence
   * above it, so the pages of one `upto` never shift: links removed meanwhile
   * drop out, and the diff log after `upto` carries every change the pages
   * miss.
   */
  activeLinksAfter(
    roomId: string,
    upto: number,
    after: { sequence: number; hash: string }
  ): IterableIterator<LinkRow> {
    return this.stmts.getActiveLinksAfter.iterate(
      roomId, upto, after.sequence, after.sequence, after.hash
    ) as IterableIterator<LinkRow>;
  }

  /** How many active links the commit at `sequence` added: for a batch commit, the hashes of its links still active. */
  countLinksAt(roomId: string, sequence: number): number {
    return (this.stmts.countLinksAt.get(roomId, sequence) as { count: number }).count;
  }

  // ---- diffs (append-only log) ----

  getNextSequence(roomId: string): number {
    const row = this.stmts.getNextSequence.get(roomId) as { next: number };
    return row.next;
  }

  getMaxSequence(roomId: string): number {
    const row = this.stmts.getMaxSequence.get(roomId) as { max: number };
    return row.max;
  }

  appendDiff(
    roomId: string,
    sequence: number,
    diffData: string,
    authorDid: string
  ): void {
    this.stmts.appendDiff.run(roomId, sequence, diffData, new Date().toISOString(), authorDid);
  }

  /** The diffs after `since`, in sequence order, read lazily: the caller stops when its page is full. */
  diffsSince(roomId: string, since: number): IterableIterator<DiffRow> {
    return this.stmts.getDiffsSince.iterate(roomId, since) as IterableIterator<DiffRow>;
  }

  getDiff(roomId: string, sequence: number): DiffRow | undefined {
    return this.stmts.getDiff.get(roomId, sequence) as DiffRow | undefined;
  }

  /**
   * Applies a commit's additions/removals to the active link set (OR-Set:
   * add-wins insert, remove-by-hash) and appends to the append-only diff log
   * the part that changed it, all in one transaction. A link already active
   * is not added again, a link not active is not removed, and a link the
   * commit also removes is not added, so a resent commit, or one whose
   * additions and removals cancel out, appends nothing: the answer then carries `entry: null` and the
   * room's current sequence and revision. A batch commit's links are stored
   * without data; their data is the batch, kept in the diff log.
   *
   * Revision is maintained incrementally via XOR — O(1) per link, regardless
   * of room size. XOR is commutative and self-inverse: adding a hash XORs
   * it in, removing it XORs it back out.
   */
  applyDiffAndAppend(
    roomId: string,
    commit: CommitEntry,
    authorDid: string
  ): { sequence: number; revision: string; entry: CommitEntry | null } {
    const additions = isBatchCommit(commit)
      ? commit.added.map((hash) => ({ hash, data: null }))
      : commit.additions.map((link) => ({ hash: linkHash(link), data: JSON.stringify(link) }));
    const removals = isBatchCommit(commit) ? commit.removed : commit.removals.map(linkHash);
    const removing = new Set(removals);
    const run = this.raw.transaction(() => {
      const sequence = this.getNextSequence(roomId);
      let revision = this.getRoomRevision(roomId);
      const added = additions.map(({ hash, data }) => {
        // The removal wins: a hash this commit also removes is not inserted,
        // so an absent hash in both lists changes nothing.
        const inserted = !removing.has(hash) && this.insertLink(roomId, hash, data, sequence);
        if (inserted) revision = xorHex(revision, hash);
        return inserted;
      });
      const removed = removals.map((hash) => {
        const deleted = this.removeLink(roomId, hash);
        if (deleted) revision = xorHex(revision, hash);
        return deleted;
      });
      if (!added.includes(true) && !removed.includes(true)) {
        return { sequence: this.getMaxSequence(roomId), revision, entry: null };
      }
      const entry: CommitEntry = isBatchCommit(commit)
        ? {
          batch: commit.batch,
          added: commit.added.filter((_, i) => added[i]),
          removed: commit.removed.filter((_, i) => removed[i]),
        }
        : {
          additions: commit.additions.filter((_, i) => added[i]),
          removals: commit.removals.filter((_, i) => removed[i]),
        };
      this.appendDiff(roomId, sequence, JSON.stringify(entry), authorDid);
      this.stmts.updateRevision.run(revision, roomId);
      return { sequence, revision, entry };
    });
    return run();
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
