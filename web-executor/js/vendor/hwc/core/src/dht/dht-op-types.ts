/**
 * DhtOp Types for DHT Publishing (Holochain 0.7)
 *
 * These types represent the DHT operations generated from source chain records.
 * Based on Holochain 0.7's `ChainOp` / `op_basis` / `action_to_op_types`:
 * `holochain/crates/holochain_types/src/op.rs` (commit tag
 * `holochain-0.7.0-rc.5`), enum ordering pinned in
 * `holochain/crates/holochain_zome_types/src/op.rs`.
 *
 * DhtOps are the unit of DHT gossip - they notify authorities of new data.
 */

import type {
  Action,
  ActionHash,
  AnyLinkableHash,
  Create,
  Entry,
  SignedAction,
  Update,
} from "@holochain/client";
import { ActionType, ChainOpType } from "@holochain/client";

import {
  isCreateAction,
  isCreateLinkAction,
  isDeleteAction,
  isDeleteLinkAction,
  isUpdateAction,
} from "../types/holochain-types.ts";

// ============================================================================
// ChainOpType - Unit enum for op type identification
// ============================================================================
//
// `@holochain/client` 0.21.0 already exports a `ChainOpType` enum with the
// 0.7 variant names (`CreateRecord`, `CreateEntry`, `AgentActivity`,
// `UpdateEntry`, `UpdateRecord`, `DeleteEntry`, `DeleteRecord`, `CreateLink`,
// `DeleteLink`) that matches the Rust source exactly, so it's re-exported
// here rather than redefined. Unlike client-js's `ChainOp` type (see below),
// this enum has no known gap.

export { ChainOpType };

/**
 * OpBasis - The basis hash for DHT authority determination
 *
 * OpBasis determines which agents will receive a DhtOp.
 * It's the hash that maps to DHT space locations.
 *
 * In Holochain, this is `AnyLinkableHash` which can be:
 * - EntryHash
 * - ActionHash
 * - AgentPubKey (structurally a HoloHash `Uint8Array`, so also assignable)
 * - ExternalHash
 */
export type OpBasis = AnyLinkableHash;

/**
 * Maps {@link ChainOpType} onto the schema `op_type` INTEGER column
 * (`1..=9`). Pinned to `holochain/crates/holochain_zome_types/src/op.rs`
 * (`impl From<ChainOpType> for i64`) - this ordering is part of the wire/DB
 * contract and must never be renumbered.
 *
 * | `op_type` | `ChainOpType` variant | Authority       |
 * |-----------|------------------------|-----------------|
 * | 1         | `CreateRecord`         | action          |
 * | 2         | `CreateEntry`          | entry           |
 * | 3         | `AgentActivity`        | agent           |
 * | 4         | `UpdateEntry`          | entry           |
 * | 5         | `UpdateRecord`         | action          |
 * | 6         | `DeleteEntry`          | entry           |
 * | 7         | `DeleteRecord`         | action          |
 * | 8         | `CreateLink`           | link base       |
 * | 9         | `DeleteLink`           | link base       |
 */
export const CHAIN_OP_TYPE_ORDER: Record<ChainOpType, number> = {
  [ChainOpType.CreateRecord]: 1,
  [ChainOpType.CreateEntry]: 2,
  [ChainOpType.AgentActivity]: 3,
  [ChainOpType.UpdateEntry]: 4,
  [ChainOpType.UpdateRecord]: 5,
  [ChainOpType.DeleteEntry]: 6,
  [ChainOpType.DeleteRecord]: 7,
  [ChainOpType.CreateLink]: 8,
  [ChainOpType.DeleteLink]: 9,
};

// ============================================================================
// OpEntry - Entry state within a ChainOp
// ============================================================================

/**
 * OpEntry represents the different ways an entry can be present in a
 * ChainOp.
 *
 * Source: `holochain/crates/holochain_types/src/op.rs` (`pub enum OpEntry`)
 *
 * Wire format: externally-tagged enum via rmp_serde - `Present` is a
 * newtype variant serializing as `{ Present: entry }`; `Hidden` and
 * `ActionOnly` are unit variants. `@holochain/client`'s `OpEntry`/
 * `OpEntryType` (from `dht-ops.d.ts`) already represent unit variants as
 * `{ Hidden: null }` / `{ ActionOnly: null }` maps (not bare strings) - this
 * type mirrors that shape rather than the old `RecordEntry`'s bare-string
 * convention.
 */
export type OpEntry =
  | { Present: Entry }
  | { Hidden: null }
  | { ActionOnly: null };

/** Build the `Present` variant of {@link OpEntry}. */
export function opEntryPresent(entry: Entry): OpEntry {
  return { Present: entry };
}

/** Build the `Hidden` variant of {@link OpEntry} (private entry). */
export function opEntryHidden(): OpEntry {
  return { Hidden: null };
}

/** Build the `ActionOnly` variant of {@link OpEntry} (no associated entry). */
export function opEntryActionOnly(): OpEntry {
  return { ActionOnly: null };
}

// ============================================================================
// ChainOp - Full chain operation with data
// ============================================================================
//
// Per-variant interfaces of shape `{ type, signedAction, opEntry? }`.
// `opEntry` is only present on the four variants that carry an entry
// payload (`CreateRecord`, `CreateEntry`, `UpdateEntry`, `UpdateRecord`) -
// see `opCarriesEntry` below and Rust's `ChainOp::op_entry`.
//
// Note: `@holochain/client`'s own `ChainOp` type (`dht-ops.d.ts`) has a
// latent bug - its `CreateEntry` variant is typed
// `[Signature, OpEntry]` instead of `[SignedAction, OpEntry]` (inconsistent
// with every other entry-bearing variant, and with the Rust source, which
// gives `CreateEntry(SignedAction, OpEntry)`). These interfaces are defined
// independently to avoid inheriting that bug, while still reusing client-js's
// `SignedAction` interface (`{ data: Action; signature: Signature }`), which
// matches Rust's `SignedAction` faithfully.

/** Stores the full record (action + optional entry) at the action hash location. */
export interface CreateRecordOp {
  type: ChainOpType.CreateRecord;
  signedAction: SignedAction;
  opEntry: OpEntry;
}

/** Stores the entry (+ its create action) at the entry hash location. */
export interface CreateEntryOp {
  type: ChainOpType.CreateEntry;
  signedAction: SignedAction;
  opEntry: OpEntry;
}

/** Registers this action in the agent's activity chain. */
export interface AgentActivityOp {
  type: ChainOpType.AgentActivity;
  signedAction: SignedAction;
}

/** Registers that an entry was updated (sent to the original entry's address). */
export interface UpdateEntryOp {
  type: ChainOpType.UpdateEntry;
  signedAction: SignedAction;
  opEntry: OpEntry;
}

/** Registers that a record was updated (sent to the original action's address). */
export interface UpdateRecordOp {
  type: ChainOpType.UpdateRecord;
  signedAction: SignedAction;
  opEntry: OpEntry;
}

/** Registers an entry deletion (sent to the deleted entry's address). */
export interface DeleteEntryOp {
  type: ChainOpType.DeleteEntry;
  signedAction: SignedAction;
}

/** Registers a record deletion (sent to the deleted action's address). */
export interface DeleteRecordOp {
  type: ChainOpType.DeleteRecord;
  signedAction: SignedAction;
}

/** Registers a new link (sent to the base address). */
export interface CreateLinkOp {
  type: ChainOpType.CreateLink;
  signedAction: SignedAction;
}

/** Registers link removal (sent to the base address). */
export interface DeleteLinkOp {
  type: ChainOpType.DeleteLink;
  signedAction: SignedAction;
}

/**
 * ChainOp - A unit of DHT gossip concerning source chain data.
 *
 * This is the discriminated union of all nine chain operation types.
 */
export type ChainOp =
  | CreateRecordOp
  | CreateEntryOp
  | AgentActivityOp
  | UpdateEntryOp
  | UpdateRecordOp
  | DeleteEntryOp
  | DeleteRecordOp
  | CreateLinkOp
  | DeleteLinkOp;

// ============================================================================
// Action to OpTypes Mapping
// ============================================================================

/**
 * Get the op types that should be produced for a given action type.
 *
 * Ported faithfully from `action_to_op_types` in
 * `holochain/crates/holochain_types/src/op.rs` (tag
 * `holochain-0.7.0-rc.5`).
 *
 * `Action.data`'s `ActionData` union (from `@holochain/client` 0.21.0) omits
 * `Create`/`Update` (a documented client-js gap - see
 * `../types/holochain-types.ts`), so the switch discriminant is widened back
 * to the full `ActionType` enum with a cast, following the same pattern used
 * there.
 */
export function actionToOpTypes(action: Action): ChainOpType[] {
  switch (action.data.type as ActionType) {
    // Genesis and chain management actions - only CreateRecord + AgentActivity
    case ActionType.Dna:
    case ActionType.OpenChain:
    case ActionType.CloseChain:
    case ActionType.AgentValidationPkg:
    case ActionType.InitZomesComplete:
      return [ChainOpType.CreateRecord, ChainOpType.AgentActivity];

    // Create link - adds CreateLink
    case ActionType.CreateLink:
      return [
        ChainOpType.CreateRecord,
        ChainOpType.AgentActivity,
        ChainOpType.CreateLink,
      ];

    // Delete link - adds DeleteLink
    case ActionType.DeleteLink:
      return [
        ChainOpType.CreateRecord,
        ChainOpType.AgentActivity,
        ChainOpType.DeleteLink,
      ];

    // Create entry - adds CreateEntry
    case ActionType.Create:
      return [
        ChainOpType.CreateRecord,
        ChainOpType.AgentActivity,
        ChainOpType.CreateEntry,
      ];

    // Update entry - adds CreateEntry + UpdateEntry + UpdateRecord
    case ActionType.Update:
      return [
        ChainOpType.CreateRecord,
        ChainOpType.AgentActivity,
        ChainOpType.CreateEntry,
        ChainOpType.UpdateEntry,
        ChainOpType.UpdateRecord,
      ];

    // Delete entry - adds DeleteRecord + DeleteEntry
    case ActionType.Delete:
      return [
        ChainOpType.CreateRecord,
        ChainOpType.AgentActivity,
        ChainOpType.DeleteRecord,
        ChainOpType.DeleteEntry,
      ];

    default:
      // Unknown action type - just the basics
      return [ChainOpType.CreateRecord, ChainOpType.AgentActivity];
  }
}

// ============================================================================
// opCarriesEntry - Which op types carry an OpEntry payload
// ============================================================================

/**
 * Whether ops of this type carry an {@link OpEntry} payload.
 *
 * Ported from the private `op_carries_entry` in
 * `holochain/crates/holochain_types/src/op.rs` (tag
 * `holochain-0.7.0-rc.5`): only the four entry-bearing variants
 * (`CreateRecord`, `CreateEntry`, `UpdateEntry`, `UpdateRecord`) do.
 */
export function opCarriesEntry(opType: ChainOpType): boolean {
  switch (opType) {
    case ChainOpType.CreateRecord:
    case ChainOpType.CreateEntry:
    case ChainOpType.UpdateEntry:
    case ChainOpType.UpdateRecord:
      return true;
    default:
      return false;
  }
}

// ============================================================================
// opBasis - DHT basis address per op type
// ============================================================================

/**
 * The DHT basis where an op of `opType` for `action` (hashed as
 * `actionHash`) is stored.
 *
 * Ported faithfully from `op_basis` in
 * `holochain/crates/holochain_types/src/op.rs` (tag
 * `holochain-0.7.0-rc.5`):
 *
 * | `ChainOpType`   | requires action variant | basis                            |
 * |-----------------|--------------------------|-----------------------------------|
 * | `CreateRecord`  | any                      | `actionHash`                      |
 * | `AgentActivity` | any                      | `action.header.author`            |
 * | `CreateEntry`   | `Create` or `Update`     | `data.entry_hash`                 |
 * | `UpdateEntry`   | `Update`                 | `data.original_entry_address`     |
 * | `UpdateRecord`  | `Update`                 | `data.original_action_address`    |
 * | `DeleteRecord`  | `Delete`                 | `data.deletes_address`            |
 * | `DeleteEntry`   | `Delete`                 | `data.deletes_entry_address`      |
 * | `CreateLink`    | `CreateLink`             | `data.base_address`               |
 * | `DeleteLink`    | `DeleteLink`             | `data.base_address`               |
 *
 * Rust's `op_basis` returns `Option<AnyLinkableHash>`, `None` only for an
 * `opType` that doesn't match the action's data (which `actionToOpTypes`
 * never produces). Since this function's contract returns a non-nullable
 * `OpBasis`, that mismatch case throws instead.
 *
 * `isCreateAction`/`isUpdateAction` (from `../types/holochain-types`) return
 * plain `boolean` rather than type predicates (the same client-js
 * `ActionData` gap noted on `actionToOpTypes`), so the `CreateEntry` case
 * reads `action.data` through the documented `unknown` bounce.
 */
export function opBasis(
  opType: ChainOpType,
  actionHash: ActionHash,
  action: Action
): OpBasis {
  switch (opType) {
    case ChainOpType.CreateRecord:
      return actionHash;

    case ChainOpType.AgentActivity:
      return action.header.author;

    case ChainOpType.CreateEntry:
      if (isCreateAction(action) || isUpdateAction(action)) {
        return (action.data as unknown as Create | Update).entry_hash;
      }
      break;

    case ChainOpType.UpdateEntry:
      if (isUpdateAction(action)) {
        return (action.data as unknown as Update).original_entry_address;
      }
      break;

    case ChainOpType.UpdateRecord:
      if (isUpdateAction(action)) {
        return (action.data as unknown as Update).original_action_address;
      }
      break;

    case ChainOpType.DeleteRecord:
      if (isDeleteAction(action)) {
        return action.data.deletes_address;
      }
      break;

    case ChainOpType.DeleteEntry:
      if (isDeleteAction(action)) {
        return action.data.deletes_entry_address;
      }
      break;

    case ChainOpType.CreateLink:
      if (isCreateLinkAction(action)) {
        return action.data.base_address;
      }
      break;

    case ChainOpType.DeleteLink:
      if (isDeleteLinkAction(action)) {
        return action.data.base_address;
      }
      break;
  }

  throw new Error(
    `opBasis: op type ${opType} does not match action type ${action.data.type}`
  );
}

// ============================================================================
// Publish Status Tracking
// ============================================================================

/**
 * Status of a DhtOp publication attempt
 */
export const PublishStatus = {
/** Op created but not yet sent to linker */
    Pending: "Pending",
/** Op sent to linker, awaiting confirmation */
    InFlight: "InFlight",
/** Linker confirmed receipt and forwarding to DHT */
    Published: "Published",
/** Publication failed (will retry) */
    Failed: "Failed",
} as const;
export type PublishStatus = (typeof PublishStatus)[keyof typeof PublishStatus];

/**
 * A pending publish record for tracking op publication
 */
export interface PendingPublish {
  /** Unique ID for this publish attempt */
  id: string;
  /** The operation to publish */
  op: ChainOp;
  /** The op's basis hash for DHT routing */
  basis: OpBasis;
  /** Current status */
  status: PublishStatus;
  /** Number of retry attempts */
  retryCount: number;
  /** Timestamp of last attempt */
  lastAttempt: number;
  /** Error message if failed */
  error?: string;
}
