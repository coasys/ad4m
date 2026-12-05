/**
 * Validation Op Types
 *
 * The Op type for app validation callbacks, distinct from ChainOp used for
 * DHT publishing/gossip. These types match Holochain's
 * holochain_integrity_types/src/op.rs (tag `holochain-0.7.0-rc.5`).
 *
 * Key difference from ChainOp:
 * - ChainOp: tuple-variant format for DHT gossip (e.g., CreateRecord(sig, action, OpEntry))
 * - Op: struct-variant format for WASM validation (e.g., CreateRecord { record: Record })
 *
 * Serialization: Op is externally tagged (serde default):
 *   { "CreateRecord": { "record": { ... } } }
 *
 * 0.7 divergence from the pre-0.7 shape this file used to have (documented
 * here since it's a structural rename, not just a field-shape tweak - see
 * Task 16's report for the full before/after):
 * - The `Op` enum's own variant names were renamed to match `ChainOpType`:
 *   `StoreRecord`/`StoreEntry`/`RegisterUpdate`/`RegisterDelete`/
 *   `RegisterAgentActivity`/`RegisterCreateLink`/`RegisterDeleteLink` (pre-0.7)
 *   became `CreateRecord`/`CreateEntry`/`Update`/`Delete`/`AgentActivity`/
 *   `CreateLink`/`DeleteLink`.
 * - Every variant now carries the full `SignedHashed<Action>` (the `{header,
 *   data}` action) directly, rather than a variant-specific stripped/wrapped
 *   struct. This drops the pre-0.7 `EntryCreationAction` externally-tagged
 *   wrapper entirely - `CreateEntry`'s `action` field is just `SignedHashed<
 *   Action>` whose `.data.type` happens to be `Create` or `Update`.
 *
 * Reference: `holochain/crates/holochain_integrity_types/src/op.rs` (the
 * `Op` enum + per-variant structs) and
 * `holochain/crates/holochain/src/core/workflow/app_validation_workflow.rs`
 * (`record_to_op`, the inline-validation builder this file's
 * `buildOpFromRecord`/`recordToOps`/`pendingRecordToOps` port).
 */

import {
  ActionType,
  type Action,
  type ActionHash,
  type Entry,
  type Record,
  type Signature,
  type SignedActionHashed,
} from "@holochain/client";

import type { PendingRecord } from "../ribosome/call-context.ts";
import { buildRecord } from "./record-converter.ts";
import {
  ChainOpType,
  actionToOpTypes,
} from "./dht-op-types.ts";
import {
  isCreateLinkAction,
  isDeleteAction,
  isDeleteLinkAction,
  isNewEntryAction,
  isUpdateAction,
} from "../types/holochain-types.ts";
import type { EntryType } from "../types/holochain-serialization.ts";

// ============================================================================
// Generic SignedHashed<T>
// ============================================================================

/**
 * SignedHashed<T> - generic wrapper matching Holochain's SignedHashed.
 *
 * Structure: { hashed: { content: T, hash: ActionHash }, signature: Signature }
 *
 * Every Op variant below uses `T = Action` (the full `{header, data}` wire
 * action) - see the file-level doc comment for why this replaced the pre-0.7
 * per-variant stripped structs. Kept as a named generic (rather than inlining
 * `SignedActionHashed`) because `SignedActionHashed`'s `hashed.content`
 * default-narrows to plain `Action`, and spelling it out here keeps this
 * file's intent (a signed, hashed action) self-documenting independent of
 * client-js's naming.
 */
export interface SignedHashed<T> {
  hashed: { content: T; hash: ActionHash };
  signature: Signature;
}

// ============================================================================
// Op Variant Data Types
// ============================================================================

export interface CreateRecordData {
  record: Record;
}

export interface CreateEntryData {
  action: SignedHashed<Action>;
  entry: Entry;
}

export interface UpdateData {
  update: SignedHashed<Action>;
  new_entry: Entry | null;
}

export interface DeleteData {
  delete: SignedHashed<Action>;
}

export interface AgentActivityData {
  action: SignedActionHashed;
  cached_entry: Entry | null;
}

export interface CreateLinkData {
  create_link: SignedHashed<Action>;
}

export interface DeleteLinkData {
  delete_link: SignedHashed<Action>;
  create_link: Action;
}

// ============================================================================
// Op - Externally Tagged Union
// ============================================================================

/**
 * Op - the app validation operation type.
 *
 * Externally tagged to match Rust's serde default:
 *   { "CreateRecord": { "record": Record } }
 *   { "CreateEntry": { "action": SignedHashed<Action>, "entry": Entry } }
 *   etc.
 *
 * Every Action produces CreateRecord + AgentActivity.
 * Create also produces CreateEntry.
 * Update also produces CreateEntry + Update.
 * Delete also produces Delete.
 * CreateLink also produces CreateLink.
 * DeleteLink also produces DeleteLink.
 */
export type Op =
  | { CreateRecord: CreateRecordData }
  | { CreateEntry: CreateEntryData }
  | { Update: UpdateData }
  | { Delete: DeleteData }
  | { AgentActivity: AgentActivityData }
  | { CreateLink: CreateLinkData }
  | { DeleteLink: DeleteLinkData };

// ============================================================================
// Op Construction Helpers
// ============================================================================

/**
 * Resolver function for fetching the original CreateLink action.
 * Used by DeleteLink ops that need the original link data.
 *
 * Returns the full `Action` (0.7: `DeleteLinkData.create_link` carries the
 * whole action, not a stripped `CreateLink` struct - see the file-level doc
 * comment).
 */
export type CreateLinkResolver = (linkAddAddress: ActionHash) => Action | null;

/**
 * The `EntryType` of an action's data, or `null` for actions with no entry
 * slot (everything except `Create`/`Update`). See the equivalent, more fully
 * documented helper in `../ribosome/sys-validate.ts` (`actionEntryType`) -
 * duplicated here in miniature rather than imported, to avoid a dht/ ->
 * ribosome/ dependency for one helper.
 */
function actionEntryType(action: Action): EntryType | null {
  if (isNewEntryAction(action)) {
    return (action.data as unknown as { entry_type: EntryType }).entry_type;
  }
  return null;
}

/** Whether an `EntryType` is `Private`. Mirrors `EntryType::visibility()`. */
function isPrivateEntryType(entryType: EntryType): boolean {
  if (entryType === "AgentPubKey") return false;
  if (entryType === "CapClaim" || entryType === "CapGrant") return true;
  return entryType.App.visibility === "Private";
}

/**
 * Extract the entry an Op variant should carry for `action`, given the
 * record's disclosed entry (if any) and whether this op type hides private
 * data.
 *
 * Ported from the privatization step of `record_to_op`
 * (`holochain/crates/holochain/src/core/workflow/app_validation_workflow.rs`,
 * tag `holochain-0.7.0-rc.5`): every op type EXCEPT `CreateEntry` hides a
 * private entry (Rust's `record.privatized()`), because `CreateEntry` is the
 * entry-authority op used here for the author's OWN inline validation of
 * their own entry - Rust's comment: "we don't want to hide private data for
 * a CreateEntry, because when doing inline validation as an author, we want
 * to validate and integrate our own entry".
 */
function visibleEntryFor(
  action: Action,
  disclosedEntry: Entry | undefined,
  opType: ChainOpType
): Entry | undefined {
  if (disclosedEntry === undefined) return undefined;
  if (opType === ChainOpType.CreateEntry) return disclosedEntry;
  const entryType = actionEntryType(action);
  if (entryType && isPrivateEntryType(entryType)) return undefined;
  return disclosedEntry;
}

/**
 * Privatize a `Record`'s `entry` slot for the `CreateRecord` op - the
 * action-authority op, produced for EVERY action (unlike `CreateEntry`,
 * exempted above).
 *
 * Ported from `record.privatized()` in `record_to_op`
 * (`holochain/crates/holochain/src/core/workflow/app_validation_workflow.rs`,
 * tag `holochain-0.7.0-rc.5`), whose doc comment is explicit that this
 * applies "including from ourselves if we are authoring private data" - i.e.
 * unlike `CreateEntry`, `CreateRecord` hides a private entry even for the
 * author's own inline validation. Only a `Present` entry can leak; `NA`/
 * `Hidden`/`NotStored` already carry nothing and pass through unchanged.
 */
function privatizedRecordEntry(
  action: Action,
  recordEntry: Record["entry"]
): Record["entry"] {
  if (!recordEntry || typeof recordEntry !== "object" || !("Present" in recordEntry)) {
    return recordEntry;
  }
  const entryType = actionEntryType(action);
  if (entryType && isPrivateEntryType(entryType)) {
    // Wire format uses bare strings for unit RecordEntry variants ("NA",
    // "Hidden", "NotStored") - see extractEntry's comment above and the
    // matching convention in dht/produce-ops.ts and the test mocks
    // (`"NA" as any`). @holochain/client's own `RecordEntry` type declares
    // these as `{ Hidden: void }` etc instead, another client-js gap, hence
    // the `unknown` bounce.
    return "Hidden" as unknown as Record["entry"];
  }
  return recordEntry;
}

/**
 * Extract entry from a Record's RecordEntry field.
 */
function extractEntry(record: Record): Entry | undefined {
  const re = record.entry;
  // Wire format: unit variants are strings ("NA", "Hidden", "NotStored"),
  // Present is a map { Present: Entry }
  if (re && typeof re === "object" && "Present" in re) {
    return re.Present;
  }
  return undefined;
}

// ============================================================================
// Op Building
// ============================================================================

/**
 * Build an Op from a Record and a ChainOpType.
 *
 * Maps ChainOpType to the corresponding Op variant, matching Holochain's
 * `record_to_op` from `app_validation_workflow.rs` (the fn used for inline
 * validation - see this file's own header comment for the 0.7 Op rename).
 *
 * ChainOpType → Op mapping:
 * - CreateRecord → Op::CreateRecord
 * - CreateEntry → Op::CreateEntry
 * - AgentActivity → Op::AgentActivity
 * - UpdateEntry/UpdateRecord → Op::Update
 * - DeleteRecord/DeleteEntry → Op::Delete
 * - CreateLink → Op::CreateLink
 * - DeleteLink → Op::DeleteLink (needs resolveCreateLink)
 *
 * @param record - The @holochain/client Record
 * @param opType - Which ChainOpType to build
 * @param resolveCreateLink - Optional resolver for DeleteLink ops
 * @returns The Op, or null if it cannot be built
 */
export function buildOpFromRecord(
  record: Record,
  opType: ChainOpType,
  resolveCreateLink?: CreateLinkResolver
): Op | null {
  const action = record.signed_action.hashed.content;
  const actionHash = record.signed_action.hashed.hash;
  const signature = record.signed_action.signature;
  const disclosedEntry = extractEntry(record);

  switch (opType) {
    case ChainOpType.CreateRecord: {
      const privatizedEntry = privatizedRecordEntry(action, record.entry);
      const outputRecord: Record =
        privatizedEntry === record.entry ? record : { ...record, entry: privatizedEntry };
      return {
        CreateRecord: { record: outputRecord },
      };
    }

    case ChainOpType.CreateEntry: {
      if (!isNewEntryAction(action) || disclosedEntry === undefined) return null;
      return {
        CreateEntry: {
          action: {
            hashed: { content: action, hash: actionHash },
            signature,
          },
          entry: disclosedEntry,
        },
      };
    }

    case ChainOpType.AgentActivity:
      return {
        AgentActivity: {
          action: record.signed_action,
          cached_entry: null,
        },
      };

    case ChainOpType.UpdateEntry:
    case ChainOpType.UpdateRecord: {
      if (!isUpdateAction(action)) return null;
      const newEntry = visibleEntryFor(action, disclosedEntry, opType);
      return {
        Update: {
          update: {
            hashed: { content: action, hash: actionHash },
            signature,
          },
          new_entry: newEntry ?? null,
        },
      };
    }

    case ChainOpType.DeleteRecord:
    case ChainOpType.DeleteEntry: {
      if (!isDeleteAction(action)) return null;
      return {
        Delete: {
          delete: {
            hashed: { content: action, hash: actionHash },
            signature,
          },
        },
      };
    }

    case ChainOpType.CreateLink: {
      if (!isCreateLinkAction(action)) return null;
      return {
        CreateLink: {
          create_link: {
            hashed: { content: action, hash: actionHash },
            signature,
          },
        },
      };
    }

    case ChainOpType.DeleteLink: {
      if (!isDeleteLinkAction(action)) return null;
      if (!resolveCreateLink) return null;
      const originalCreateLink = resolveCreateLink(action.data.link_add_address);
      if (!originalCreateLink) return null;
      return {
        DeleteLink: {
          delete_link: {
            hashed: { content: action, hash: actionHash },
            signature,
          },
          create_link: originalCreateLink,
        },
      };
    }

    default:
      return null;
  }
}

/**
 * Convert a Record to all its validation Ops.
 *
 * Follows the same flow as Holochain's inline_validation:
 * 1. Get op types from actionToOpTypes()
 * 2. For each op type, build the corresponding Op
 *
 * @param record - The @holochain/client Record
 * @param resolveCreateLink - Optional resolver for DeleteLink ops
 * @returns Array of Ops for validation
 */
export function recordToOps(
  record: Record,
  resolveCreateLink?: CreateLinkResolver
): Op[] {
  const action = record.signed_action.hashed.content;
  const opTypes = actionToOpTypes(action);
  const ops: Op[] = [];

  for (const opType of opTypes) {
    const op = buildOpFromRecord(record, opType, resolveCreateLink);
    if (op) {
      ops.push(op);
    }
  }

  return ops;
}

/**
 * Convert a PendingRecord to all its validation Ops.
 *
 * Convenience wrapper that first converts PendingRecord to @holochain/client
 * Record format, then builds Ops.
 *
 * @param pendingRecord - The pending record from callContext
 * @param resolveCreateLink - Optional resolver for DeleteLink ops
 * @returns Array of Ops for validation
 */
export function pendingRecordToOps(
  pendingRecord: PendingRecord,
  resolveCreateLink?: CreateLinkResolver
): Op[] {
  const record = buildRecord(pendingRecord.action, pendingRecord.entry);
  return recordToOps(record, resolveCreateLink);
}

// ============================================================================
// Op Accessors
// ============================================================================

/**
 * Get the Op variant name (for logging/debugging).
 */
export function getOpVariant(op: Op): string {
  if ("CreateRecord" in op) return "CreateRecord";
  if ("CreateEntry" in op) return "CreateEntry";
  if ("Update" in op) return "Update";
  if ("Delete" in op) return "Delete";
  if ("AgentActivity" in op) return "AgentActivity";
  if ("CreateLink" in op) return "CreateLink";
  if ("DeleteLink" in op) return "DeleteLink";
  return "Unknown";
}
