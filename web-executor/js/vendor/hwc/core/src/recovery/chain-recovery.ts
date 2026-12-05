/**
 * DHT Chain Recovery
 *
 * Recovers source chain data from the DHT for a given agent.
 * Uses the existing NetworkService interface (getAgentActivitySync, getRecordSync).
 */

import type { NetworkService, NetworkRecord, NetworkEntry } from '../network/types.ts';
import type { StorageProvider } from '../storage/storage-provider.ts';
import type { StoredAction, StoredEntry, AppEntryType } from '../storage/types.ts';
import type { SerializableAction, EntryType as SerializableEntryType } from '../types/holochain-serialization.ts';
import type { SignedActionHashed, Entry, Action } from '../types/holochain-types.ts';
import { serializeAction } from '../types/holochain-serialization.ts';
import { actionSigner } from '../signing/index.ts';
import { createLogger } from './../../../shared/src/index.ts';
import sodium from 'libsodium-wrappers';

const log = createLogger('ChainRecovery');

// ============================================================================
// Public types
// ============================================================================

export interface RecoveryProgress {
  status: 'discovering' | 'fetching' | 'complete' | 'error';
  totalActions: number;
  recoveredActions: number;
  failedActions: number;
  errors: string[];
}

export type ProgressCallback = (progress: RecoveryProgress) => void;

/**
 * A chain record recovered from the DHT.
 *
 * signedAction and entry mirror the shape of NetworkRecord so callers can
 * directly write them into storage without additional conversion.
 */
export interface RecoveredRecord {
  actionHash: Uint8Array;
  /** The signed_action from the NetworkRecord */
  signedAction: SignedActionHashed;
  /** Entry data when NetworkEntry is { Present: ... }, otherwise null */
  entry: Entry | null;
  actionSeq: number;
  timestamp: bigint;
}

// ============================================================================
// Internal types
// ============================================================================

/**
 * Flat view of Action content for generic cross-variant processing.
 *
 * Holochain 0.7 splits `Action` into `{ header, data }`: `header` carries the
 * fields common to every variant (author, timestamp, action_seq, prev_action)
 * and `data` carries the internally-tagged, variant-specific payload
 * (`{ type: "Create", ... }`). This type flattens both halves into a single
 * object so the recovery functions below (buildStorageAction, etc.) can keep
 * reading every field uniformly without per-variant narrowing or threading
 * `.header`/`.data` through every call site. There is no `weight` field on
 * any variant - Holochain 0.7 removed rate-limiting weight from the action
 * wire format entirely.
 *
 * Wire-format note: after JSON round-trip through the linker, byte fields may be
 * plain Arrays instead of Uint8Array. The toBytes() helper normalizes both.
 */
type FlatActionFields = {
  type: string;
  author: Uint8Array | number[];
  timestamp: number | bigint;
  action_seq?: number;
  prev_action?: Uint8Array | number[] | null;
  dna_hash?: Uint8Array | number[];       // Dna
  entry_type?: unknown;                   // Create/Update - wire format diverges from client
  entry_hash?: Uint8Array | number[];     // Create/Update
  original_action_address?: Uint8Array | number[];  // Update
  original_entry_address?: Uint8Array | number[];   // Update
  deletes_address?: Uint8Array | number[];           // Delete
  deletes_entry_address?: Uint8Array | number[];     // Delete
  base_address?: Uint8Array | number[];   // CreateLink/DeleteLink
  target_address?: Uint8Array | number[]; // CreateLink
  zome_index?: number;                    // CreateLink
  zome_id?: number;                       // storage-format alias for zome_index
  link_type?: number;                     // CreateLink
  tag?: Uint8Array | number[];            // CreateLink
  link_add_address?: Uint8Array | number[]; // DeleteLink
  membrane_proof?: Uint8Array | number[]; // AgentValidationPkg
};

/**
 * Flatten a `{ header, data }` Action into FlatActionFields for cross-variant
 * field access.
 *
 * Passes `null`/`undefined` straight through (rather than producing a
 * flattened-but-empty object) so callers that guard on `!content` after
 * flattening (e.g. verifyActionSignature) keep working when the source
 * SignedActionHashed genuinely has no action content.
 */
function flatAction(content: Action | null | undefined): FlatActionFields {
  if (!content) return content as unknown as FlatActionFields;
  const raw = content as unknown as {
    header?: Record<string, unknown>;
    data?: Record<string, unknown>;
  };
  const header = raw.header ?? {};
  const data = raw.data ?? {};
  return {
    type: data.type as string,
    author: header.author as Uint8Array | number[],
    timestamp: header.timestamp as number | bigint,
    action_seq: header.action_seq as number | undefined,
    prev_action: header.prev_action as Uint8Array | number[] | null | undefined,
    dna_hash: data.dna_hash as Uint8Array | number[] | undefined,
    entry_type: data.entry_type,
    entry_hash: data.entry_hash as Uint8Array | number[] | undefined,
    original_action_address: data.original_action_address as Uint8Array | number[] | undefined,
    original_entry_address: data.original_entry_address as Uint8Array | number[] | undefined,
    deletes_address: data.deletes_address as Uint8Array | number[] | undefined,
    deletes_entry_address: data.deletes_entry_address as Uint8Array | number[] | undefined,
    base_address: data.base_address as Uint8Array | number[] | undefined,
    target_address: data.target_address as Uint8Array | number[] | undefined,
    zome_index: (data.zome_index ?? data.zome_id) as number | undefined,
    zome_id: data.zome_id as number | undefined,
    link_type: data.link_type as number | undefined,
    tag: data.tag as Uint8Array | number[] | undefined,
    link_add_address: data.link_add_address as Uint8Array | number[] | undefined,
    membrane_proof: data.membrane_proof as Uint8Array | number[] | undefined,
  };
}

// ============================================================================
// Internal helpers
// ============================================================================

/**
 * Extract the seq number from a signedAction.
 * Holochain's SignedActionHashed places the action content in
 * signed_action.hashed.content, which 0.7 splits into
 * { header: { action_seq: N, ... }, data: { type: "Create", ... } }.
 * action_seq is a header field present on every variant (Dna's is always 0).
 */
function seqFromSignedAction(signedAction: SignedActionHashed): number {
  const content = flatAction(signedAction.hashed.content);
  return typeof content?.action_seq === 'number' ? content.action_seq : 0;
}

/**
 * Extract the timestamp from a signedAction.
 * Timestamp is a header field (microseconds since epoch), stored as a
 * number or bigint depending on how it arrived over the wire.
 */
function timestampFromSignedAction(signedAction: SignedActionHashed): bigint {
  const ts = flatAction(signedAction.hashed.content)?.timestamp;
  if (typeof ts === 'bigint') return ts;
  if (typeof ts === 'number') return BigInt(ts);
  return BigInt(0);
}

/**
 * Extract the action hash from a signedAction.
 * It lives in signed_action.hashed.hash.
 */
function hashFromSignedAction(signedAction: SignedActionHashed): Uint8Array {
  const hash = signedAction.hashed.hash;
  if (hash instanceof Uint8Array) return hash;
  // If converted from JSON it may be an Array
  if (Array.isArray(hash)) return new Uint8Array(hash);
  return new Uint8Array(39);
}

/**
 * Unwrap a NetworkEntry to its payload, or return null.
 */
function entryPayload(entry: NetworkEntry): Entry | null {
  if (typeof entry === 'object' && entry !== null && 'Present' in entry) {
    return entry.Present;
  }
  return null;
}

/**
 * Build a RecoveredRecord from a NetworkRecord plus the seq/timestamp we
 * already know (from the Hashes variant). Seq/timestamp for the Full variant
 * are derived from the signed_action itself.
 */
function networkRecordToRecovered(networkRecord: NetworkRecord): RecoveredRecord {
  const signedAction = networkRecord.signed_action;
  return {
    actionHash: hashFromSignedAction(signedAction),
    signedAction,
    entry: entryPayload(networkRecord.entry),
    actionSeq: seqFromSignedAction(signedAction),
    timestamp: timestampFromSignedAction(signedAction),
  };
}

// ============================================================================
// Main export
// ============================================================================

/**
 * Recover chain data from the DHT for the given agent.
 *
 * Steps:
 * 1. Query agent activity to get action hashes (or full records).
 * 2. For each hash (Hashes variant), fetch the full record via getRecordSync.
 * 3. Return records in chain order (sorted by action_seq ascending).
 *
 * This function does NOT write to storage; the caller (worker) handles that.
 *
 * This function is synchronous because it runs in the worker context where
 * all network calls are sync via the Atomics bridge.
 */
export function recoverChainFromDHT(
  dnaHash: Uint8Array,
  agentPubKey: Uint8Array,
  networkService: NetworkService,
  onProgress: ProgressCallback
): { records: RecoveredRecord[]; errors: string[] } {
  const errors: string[] = [];

  // ── 1. Discover activity ──────────────────────────────────────────────────

  onProgress({
    status: 'discovering',
    totalActions: 0,
    recoveredActions: 0,
    failedActions: 0,
    errors: [],
  });

  log.info('Querying agent activity from DHT');
  const activity = networkService.getAgentActivitySync(dnaHash, agentPubKey, 'full');

  if (activity === null) {
    throw new Error('Agent not found on DHT');
  }

  const validActivity = activity.valid_activity;

  // ── 2. Handle NotRequested ────────────────────────────────────────────────

  if (validActivity === 'NotRequested') {
    log.warn('valid_activity is NotRequested - no chain data available');
    onProgress({
      status: 'complete',
      totalActions: 0,
      recoveredActions: 0,
      failedActions: 0,
      errors: [],
    });
    return { records: [], errors: [] };
  }

  // ── 3. Hashes variant: fetch each record individually ────────────────────

  if ('Hashes' in validActivity) {
    const hashPairs: Array<[number, Uint8Array]> = validActivity.Hashes.map(
      ([seq, hash]: [number, any]) => [seq, hash instanceof Uint8Array ? hash : new Uint8Array(hash)]
    );

    // Sort by sequence number ascending
    hashPairs.sort(([a], [b]) => a - b);

    const total = hashPairs.length;
    let recovered = 0;
    let failed = 0;

    onProgress({
      status: 'fetching',
      totalActions: total,
      recoveredActions: 0,
      failedActions: 0,
      errors: [],
    });

    const records: RecoveredRecord[] = [];

    for (const [seq, hash] of hashPairs) {
      log.debug(`Fetching record seq=${seq}`);
      try {
        const networkRecord = networkService.getRecordSync(dnaHash, hash);
        if (networkRecord === null) {
          const msg = `Record not found for action seq=${seq}`;
          log.warn(msg);
          errors.push(msg);
          failed++;
        } else {
          records.push(networkRecordToRecovered(networkRecord));
          recovered++;
        }
      } catch (err) {
        const msg = `Error fetching record seq=${seq}: ${err instanceof Error ? err.message : String(err)}`;
        log.error(msg);
        errors.push(msg);
        failed++;
      }

      onProgress({
        status: 'fetching',
        totalActions: total,
        recoveredActions: recovered,
        failedActions: failed,
        errors: [...errors],
      });
    }

    // Final sort by actionSeq to guarantee order even if network returned
    // records out of order (shouldn't happen, but be defensive).
    records.sort((a, b) => a.actionSeq - b.actionSeq);

    onProgress({
      status: errors.length > 0 && records.length === 0 ? 'error' : 'complete',
      totalActions: total,
      recoveredActions: recovered,
      failedActions: failed,
      errors: [...errors],
    });

    log.info(`Recovery complete: ${recovered} records, ${failed} failures`);
    return { records, errors };
  }

  // ── 4. Full variant: records embedded in the response ────────────────────

  if ('Full' in validActivity) {
    const fullItems: any[] = validActivity.Full;

    // Sort by action_seq derived from each item's signedAction
    const sorted = [...fullItems].sort((a, b) => {
      // Items in the Full variant are NetworkRecord-like objects
      const seqA = seqFromSignedAction(a?.signed_action ?? a);
      const seqB = seqFromSignedAction(b?.signed_action ?? b);
      return seqA - seqB;
    });

    const records: RecoveredRecord[] = sorted.map((item: any) => {
      // The Full variant items should already be NetworkRecord shaped, but
      // the API types them as `any[]`, so be defensive.
      const networkRecord: NetworkRecord = item;
      return networkRecordToRecovered(networkRecord);
    });

    onProgress({
      status: 'complete',
      totalActions: records.length,
      recoveredActions: records.length,
      failedActions: 0,
      errors: [],
    });

    log.info(`Recovery complete (Full variant): ${records.length} records`);
    return { records, errors: [] };
  }

  // Should not be reached given the ChainItems union, but satisfy TypeScript.
  throw new Error(`Unexpected valid_activity variant: ${JSON.stringify(validActivity)}`);
}

// ============================================================================
// Storage write helpers
// ============================================================================

/**
 * Ensure a value is a Uint8Array. If it's already one, return it; if it's an
 * Array (from JSON round-trip), wrap it.
 */
function toBytes(value: unknown): Uint8Array {
  if (value instanceof Uint8Array) return value;
  if (Array.isArray(value)) return new Uint8Array(value);
  return new Uint8Array(0);
}

// ============================================================================
// Signature verification
// ============================================================================

/**
 * Normalize action content from wire format to SerializableAction.
 *
 * After JSON round-trip through the linker, byte fields (hashes, tags) may be
 * plain Arrays instead of Uint8Array. Msgpack encodes these differently
 * (array type vs bin type), so we must normalize before serialization.
 *
 * SerializableAction is `{ header, data }`-shaped (Holochain 0.7's split of
 * Action into common header fields and an internally-tagged data payload -
 * see types/holochain-serialization.ts). There is no `weight` field on any
 * variant: 0.7 removed rate-limiting weight from the action wire format.
 */
function normalizeActionContent(content: FlatActionFields): SerializableAction {
  const header = {
    author: toBytes(content.author),
    timestamp: Number(content.timestamp ?? 0),
    action_seq: content.action_seq ?? 0,
    prev_action: content.prev_action ? toBytes(content.prev_action) : null,
  };

  switch (content.type) {
    case 'Dna':
      return { header, data: { type: 'Dna', dna_hash: toBytes(content.dna_hash) } };
    case 'AgentValidationPkg':
      return {
        header,
        data: {
          type: 'AgentValidationPkg',
          membrane_proof: content.membrane_proof ? toBytes(content.membrane_proof) : undefined,
        },
      };
    case 'InitZomesComplete':
      return { header, data: { type: 'InitZomesComplete' } };
    case 'Create':
      return {
        header,
        data: {
          type: 'Create',
          entry_type: content.entry_type as SerializableEntryType,
          entry_hash: toBytes(content.entry_hash),
        },
      };
    case 'Update':
      return {
        header,
        data: {
          type: 'Update',
          original_action_address: toBytes(content.original_action_address),
          original_entry_address: toBytes(content.original_entry_address),
          entry_type: content.entry_type as SerializableEntryType,
          entry_hash: toBytes(content.entry_hash),
        },
      };
    case 'Delete':
      return {
        header,
        data: {
          type: 'Delete',
          deletes_address: toBytes(content.deletes_address),
          deletes_entry_address: toBytes(content.deletes_entry_address),
        },
      };
    case 'CreateLink':
      return {
        header,
        data: {
          type: 'CreateLink',
          base_address: toBytes(content.base_address),
          target_address: toBytes(content.target_address),
          zome_index: content.zome_index ?? 0,
          link_type: content.link_type ?? 0,
          tag: content.tag ? toBytes(content.tag) : new Uint8Array(0),
        },
      };
    case 'DeleteLink':
      return {
        header,
        data: {
          type: 'DeleteLink',
          base_address: toBytes(content.base_address),
          link_add_address: toBytes(content.link_add_address),
        },
      };
    default:
      throw new Error(`Unknown action type for normalization: ${content.type}`);
  }
}

/**
 * Verify the Ed25519 signature on a recovered action.
 *
 * Returns true if valid, false if invalid or unverifiable.
 * Callers must treat false as a hard failure -- unverified records must not
 * be stored.
 *
 * Requires libsodium to be initialized (sodium.ready).
 */
export function verifyActionSignature(record: RecoveredRecord): boolean {
  const signedAction = record.signedAction;
  const rawContent = signedAction.hashed.content;
  const content = flatAction(rawContent);
  const signature = signedAction.signature;

  if (!content || !signature) {
    log.warn(`Cannot verify sig for seq=${record.actionSeq}: missing content or signature`);
    return false;
  }

  // Determine which agent's key the action is signed (and must be verified)
  // by. Almost always header.author, except a CloseChain that names an
  // Agent migration target, which is signed by that destination agent
  // instead - see actionSigner()'s doc comment for the Rust source this
  // mirrors. Wrapped in try/catch: rawContent is wire data that may not
  // fully match the { header, data } shape actionSigner expects.
  let author: unknown;
  try {
    author = actionSigner(rawContent as Action);
  } catch (err) {
    log.warn(`Cannot verify sig for seq=${record.actionSeq}: failed to determine signer: ${err instanceof Error ? err.message : String(err)}`);
    return false;
  }
  if (!author) {
    log.warn(`Cannot verify sig for seq=${record.actionSeq}: missing author`);
    return false;
  }

  const authorBytes = toBytes(author);
  if (authorBytes.length < 35) {
    log.warn(`Cannot verify sig for seq=${record.actionSeq}: author too short (${authorBytes.length})`);
    return false;
  }
  const rawPubKey = authorBytes.slice(3, 35);

  const sigBytes = toBytes(signature);
  if (sigBytes.length !== 64) {
    log.warn(`Cannot verify sig for seq=${record.actionSeq}: signature length ${sigBytes.length} != 64`);
    return false;
  }

  try {
    const action = normalizeActionContent(content);
    const serializedBytes = serializeAction(action);
    const valid = sodium.crypto_sign_verify_detached(sigBytes, serializedBytes, rawPubKey);
    if (!valid) {
      log.warn(`Invalid signature for seq=${record.actionSeq}`);
    }
    return valid;
  } catch (err) {
    log.warn(`Signature verification error for seq=${record.actionSeq}: ${err instanceof Error ? err.message : String(err)}`);
    return false;
  }
}

/**
 * Convert wire-format entry_type to storage-format entryType.
 *
 * Wire format (from linker/DHT):
 *   { App: { entry_index: N, zome_index: M, visibility: "Public" } }
 *   or "AgentPubKey" / "CapClaim" / "CapGrant"
 *
 * Storage format (AppEntryType):
 *   { zome_id: M, entry_index: N }
 *   or null (for agent entries)
 */
function wireEntryTypeToStorage(wireEntryType: unknown): AppEntryType | null {
  if (!wireEntryType) return null;

  // String variants: "AgentPubKey", "CapClaim", "CapGrant"
  if (typeof wireEntryType === 'string') return null;

  // Wire format: { App: { entry_index, zome_index, visibility } }
  if (typeof wireEntryType === 'object' && wireEntryType !== null) {
    const obj = wireEntryType as Record<string, unknown>;
    if ('App' in obj && typeof obj.App === 'object' && obj.App !== null) {
      const app = obj.App as Record<string, unknown>;
      return {
        zome_id: app.zome_index as number,
        entry_index: app.entry_index as number,
      };
    }
    // Already in storage format (has zome_id directly)
    if ('zome_id' in obj && 'entry_index' in obj) {
      return wireEntryType as AppEntryType;
    }
  }

  return null;
}

/**
 * Convert wire-format entry_type to StoredEntry entryType.
 *
 * StoredEntry expects: AppEntryType | 'Agent' | 'CapClaim' | 'CapGrant'
 *
 * The entry-level entry_type from the linker is a simple string ("App", "Agent")
 * while the action-level entry_type is the nested object.
 * We try the entry-level first, then fall back to the action-level.
 */
function wireEntryTypeToStoredEntryType(
  entryLevelType: unknown,
  actionLevelType: unknown
): AppEntryType | 'Agent' | 'CapClaim' | 'CapGrant' {
  // Entry-level: string like "Agent", "CapClaim", "CapGrant"
  if (typeof entryLevelType === 'string') {
    if (entryLevelType === 'Agent' || entryLevelType === 'CapClaim' || entryLevelType === 'CapGrant') {
      return entryLevelType;
    }
    // "App" string means we need the AppEntryType from the action
  }

  // Action-level: wire format { App: { entry_index, zome_index, visibility } }
  const appType = wireEntryTypeToStorage(actionLevelType);
  if (appType) return appType;

  // Entry-level might also be the wire-format object (fallback)
  const appTypeFromEntry = wireEntryTypeToStorage(entryLevelType);
  if (appTypeFromEntry) return appTypeFromEntry;

  // Default to Agent if we can't determine
  return 'Agent';
}

/**
 * Build a StoredAction from a RecoveredRecord's signed_action content.
 *
 * This maps the Holochain wire format (snake_case, content-embedded fields)
 * to the StoredAction format used by the storage layer.
 */
export function buildStorageAction(
  record: RecoveredRecord,
  fallbackAgent: Uint8Array
): StoredAction {
  const signedAction = record.signedAction;
  if (!signedAction.hashed.content) {
    throw new Error(`Missing action content for seq=${record.actionSeq}`);
  }
  const content = flatAction(signedAction.hashed.content);

  const sigBytes = toBytes(signedAction.signature);
  const signature = sigBytes.length === 64 ? sigBytes : new Uint8Array(64);

  const author = content.author ? toBytes(content.author) : fallbackAgent;

  const prevActionHash = content.prev_action
    ? toBytes(content.prev_action)
    : null;

  const entryHash = content.entry_hash
    ? toBytes(content.entry_hash)
    : undefined;

  return {
    actionHash: record.actionHash,
    actionSeq: record.actionSeq,
    author,
    timestamp: record.timestamp,
    prevActionHash,
    actionType: content.type,
    signature,
    entryHash,
    entryType: wireEntryTypeToStorage(content.entry_type),
    originalActionHash: content.original_action_address
      ? toBytes(content.original_action_address) : undefined,
    originalEntryHash: content.original_entry_address
      ? toBytes(content.original_entry_address) : undefined,
    deletesActionHash: content.deletes_address
      ? toBytes(content.deletes_address) : undefined,
    deletesEntryHash: content.deletes_entry_address
      ? toBytes(content.deletes_entry_address) : undefined,
    baseAddress: content.base_address
      ? toBytes(content.base_address) : undefined,
    targetAddress: content.target_address
      ? toBytes(content.target_address) : undefined,
    zomeIndex: content.zome_index ?? content.zome_id,
    linkType: content.link_type,
    tag: content.tag ? toBytes(content.tag) : undefined,
    linkAddAddress: undefined,
    dnaHash: content.type === 'Dna' && content.dna_hash
      ? toBytes(content.dna_hash) : undefined,
    membraneProof: undefined,
  } as StoredAction;
}

/**
 * Build a StoredEntry from a RecoveredRecord's entry data.
 * Returns null if the record has no entry or no entryHash.
 */
export function buildStorageEntry(
  record: RecoveredRecord,
  entryHash: Uint8Array | undefined
): StoredEntry | null {
  if (!record.entry || !entryHash) return null;

  const entryContent = record.entry.entry
    ? toBytes(record.entry.entry)
    : toBytes(record.entry);

  const content = flatAction(record.signedAction.hashed.content);

  return {
    entryHash,
    entryContent,
    entryType: wireEntryTypeToStoredEntryType(record.entry.entry_type, content.entry_type),
  };
}

/**
 * Store recovered records into the storage layer.
 *
 * This is the logic previously inlined in ribosome-worker.ts RECOVER_CHAIN
 * handler, extracted so it can be tested without a web worker.
 *
 * All signatures are verified before any records are stored. If any signature
 * fails verification, the entire operation aborts with zero records stored.
 *
 * @returns counts of recovered/failed/verified records and any error messages
 */
export function storeRecoveredRecords(
  records: RecoveredRecord[],
  storage: StorageProvider,
  dnaHash: Uint8Array,
  agentPubKey: Uint8Array,
  verify: (record: RecoveredRecord) => boolean = verifyActionSignature
): { recoveredCount: number; failedCount: number; verifiedCount: number; unverifiedCount: number; errors: string[] } {
  let recoveredCount = 0;
  let failedCount = 0;
  const errors: string[] = [];

  // Phase 1: Verify all signatures before storing anything.
  // If any signature is invalid, abort entirely -- no records stored.
  for (const record of records) {
    const verified = verify(record);
    if (!verified) {
      return {
        recoveredCount: 0,
        failedCount: records.length,
        verifiedCount: 0,
        unverifiedCount: 1,
        errors: [`Signature verification failed for action seq=${record.actionSeq}. Recovery aborted -- no records stored.`],
      };
    }
  }

  // Phase 2: All signatures verified -- store records
  for (const record of records) {
    try {
      const storageAction = buildStorageAction(record, agentPubKey);

      storage.putAction(storageAction, dnaHash, agentPubKey);

      // entryHash lives on EntryAction variants (Create/Update), not the base union
      const actionFields = flatAction(record.signedAction.hashed.content);
      const entryHash = actionFields.entry_hash
        ? toBytes(actionFields.entry_hash)
        : undefined;
      const entry = buildStorageEntry(record, entryHash);
      if (entry) {
        storage.putEntry(entry, dnaHash, agentPubKey);
      }

      storage.updateChainHead(
        dnaHash,
        agentPubKey,
        record.actionSeq,
        record.actionHash,
        record.timestamp
      );

      recoveredCount++;
    } catch (err) {
      const msg = `Failed to store record seq=${record.actionSeq}: ${err instanceof Error ? err.message : String(err)}`;
      errors.push(msg);
      failedCount++;
    }
  }

  return { recoveredCount, failedCount, verifiedCount: records.length, unverifiedCount: 0, errors };
}
