/**
 * Holochain Serialization Types
 *
 * TypeScript types that serialize to EXACTLY the same bytes as Holochain's Rust types.
 * These must be used for all actions that will be signed, as signature verification
 * compares against the serialized bytes.
 *
 * CRITICAL: The msgpack serialization must match Holochain's serde serialization:
 * - Field order matters (msgpack maps preserve insertion order)
 * - Newtype wrappers serialize transparently (ZomeIndex(5) -> 5)
 * - Holochain 0.7 splits `Action` into `{ header, data }` (both structs,
 *   internally tagged in declaration order): `header` is `ActionHeader`
 *   (`author`, `timestamp`, `action_seq`, `prev_action` - `prev_action` is
 *   `Option<ActionHash>` and always serializes, as `null` for the genesis
 *   Dna action), `data` is the internally-tagged `ActionData` enum:
 *   {"type": "Create", ...fields}
 * - EntryType enum uses external tagging: {"App": {...}} or "AgentPubKey"
 * - LinkTag uses serde_bytes (binary format)
 * - Holochain 0.7 removed the rate-limiting `weight` field from every
 *   action variant - there is no `RateWeight`/`EntryRateWeight` on the wire
 *   anymore.
 *
 * Reference: holochain/crates/holochain_integrity_types/src/action.rs
 * (see `ActionHeader`, `ActionData`, and the per-variant `*Data` structs -
 * checked against the local `../holochain` checkout at commit 648e1d3)
 */

import { encode } from "@msgpack/msgpack";
import type {
  AgentPubKey,
  ActionHash,
  EntryHash,
  DnaHash,
  AnyLinkableHash,
} from "@holochain/client";

// =============================================================================
// Primitive Types (Newtype wrappers - serialize as inner value)
// =============================================================================

/** ZomeIndex - serializes as u8 */
export type ZomeIndex = number;

/** EntryDefIndex - serializes as u8 */
export type EntryDefIndex = number;

/** LinkType - serializes as u8 */
export type LinkType = number;

/** LinkTag - serializes as binary (Uint8Array) using msgpack bin type */
export type LinkTag = Uint8Array;

/** Timestamp - microseconds from UNIX epoch, serializes as i64 */
export type Timestamp = number;

// =============================================================================
// Entry Types
// =============================================================================

/**
 * EntryVisibility - enum without serde rename
 * Serializes as string: "Public" or "Private"
 */
export type EntryVisibility = "Public" | "Private";

/**
 * AppEntryDef - struct for app entry definitions
 * Serialization order: entry_index, zome_index, visibility
 */
export interface AppEntryDef {
  entry_index: EntryDefIndex;
  zome_index: ZomeIndex;
  visibility: EntryVisibility;
}

/**
 * EntryType - externally tagged enum (serde default)
 *
 * Unit variants serialize as strings: "AgentPubKey", "CapClaim", "CapGrant"
 * Tuple variants serialize as objects: {"App": {...}}
 */
export type EntryType =
  | "AgentPubKey"
  | "CapClaim"
  | "CapGrant"
  | { App: AppEntryDef };

// =============================================================================
// Action Header (common fields shared by every action variant)
// =============================================================================

/**
 * ActionHeader - fields common to every action variant.
 * Field order: author, timestamp, action_seq, prev_action
 *
 * `prev_action` is `Option<ActionHash>` in Rust: the field always
 * serializes (it is never skipped), as `null` for the genesis Dna action -
 * the only variant where it is absent.
 */
export interface ActionHeaderContent {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash | null;
}

// =============================================================================
// Action Data (per-variant payload; field order is critical for serialization)
// =============================================================================

/**
 * Dna action data
 * Field order: dna_hash
 */
export interface DnaDataContent {
  dna_hash: DnaHash;
}

/**
 * AgentValidationPkg action data
 * Field order: membrane_proof
 */
export interface AgentValidationPkgDataContent {
  membrane_proof?: Uint8Array;
}

/**
 * InitZomesComplete action data - no fields
 */
// eslint-disable-next-line @typescript-eslint/no-empty-object-type
export interface InitZomesCompleteDataContent {}

/**
 * Create action data
 * Field order: entry_type, entry_hash
 */
export interface CreateDataContent {
  entry_type: EntryType;
  entry_hash: EntryHash;
}

/**
 * Update action data
 * Field order: original_action_address, original_entry_address, entry_type, entry_hash
 */
export interface UpdateDataContent {
  original_action_address: ActionHash;
  original_entry_address: EntryHash;
  entry_type: EntryType;
  entry_hash: EntryHash;
}

/**
 * Delete action data
 * Field order: deletes_address, deletes_entry_address
 */
export interface DeleteDataContent {
  deletes_address: ActionHash;
  deletes_entry_address: EntryHash;
}

/**
 * CreateLink action data
 * Field order: base_address, target_address, zome_index, link_type, tag
 */
export interface CreateLinkDataContent {
  base_address: AnyLinkableHash;
  target_address: AnyLinkableHash;
  zome_index: ZomeIndex;
  link_type: LinkType;
  tag: LinkTag;
}

/**
 * DeleteLink action data
 * Field order: base_address, link_add_address
 */
export interface DeleteLinkDataContent {
  base_address: AnyLinkableHash;
  link_add_address: ActionHash;
}

/**
 * MigrationTarget - the wire-format target of a chain migration
 * (`CloseChainDataContent.new_target` / `OpenChainDataContent.prev_target`).
 *
 * Externally tagged (serde default, no `#[serde(...)]` override on the Rust
 * enum): `{"Dna": <DnaHash>}` or `{"Agent": <AgentPubKey>}`. Redefined here
 * (rather than imported from `../types/holochain-types`) to keep this file's
 * existing self-contained-from-`@holochain/client`-primitives convention.
 */
export type MigrationTarget = { Dna: DnaHash } | { Agent: AgentPubKey };

/**
 * CloseChain action data
 * Field order: new_target
 *
 * `new_target` is `Option<MigrationTarget>` in Rust - `None` serializes as
 * `null`, not skipped.
 */
export interface CloseChainDataContent {
  new_target: MigrationTarget | null;
}

/**
 * OpenChain action data
 * Field order: prev_target, close_hash
 */
export interface OpenChainDataContent {
  prev_target: MigrationTarget;
  close_hash: ActionHash;
}

// =============================================================================
// Action Enum (header/data split; data internally tagged with "type" field)
// =============================================================================

/**
 * Action type names - match Rust `ActionType` enum variant names exactly
 */
export type ActionTypeName =
  | "Dna"
  | "AgentValidationPkg"
  | "InitZomesComplete"
  | "Create"
  | "Update"
  | "Delete"
  | "CreateLink"
  | "DeleteLink"
  | "OpenChain"
  | "CloseChain";

/**
 * Serializable Action - `{ header, data }` split, `data` internally tagged
 *
 * The "type" field is added to the data struct's fields for serde internal
 * tagging. This produces:
 * `{"header": {"author": ..., ...}, "data": {"type": "Create", ...fields}}`
 */
export type SerializableAction =
  | { header: ActionHeaderContent; data: { type: "Dna" } & DnaDataContent }
  | {
      header: ActionHeaderContent;
      data: { type: "AgentValidationPkg" } & AgentValidationPkgDataContent;
    }
  | {
      header: ActionHeaderContent;
      data: { type: "InitZomesComplete" } & InitZomesCompleteDataContent;
    }
  | { header: ActionHeaderContent; data: { type: "Create" } & CreateDataContent }
  | { header: ActionHeaderContent; data: { type: "Update" } & UpdateDataContent }
  | { header: ActionHeaderContent; data: { type: "Delete" } & DeleteDataContent }
  | { header: ActionHeaderContent; data: { type: "CreateLink" } & CreateLinkDataContent }
  | { header: ActionHeaderContent; data: { type: "DeleteLink" } & DeleteLinkDataContent }
  | { header: ActionHeaderContent; data: { type: "CloseChain" } & CloseChainDataContent }
  | { header: ActionHeaderContent; data: { type: "OpenChain" } & OpenChainDataContent };

/**
 * Narrow `SerializableAction` to the variant whose `data.type` is `T`.
 */
export type SerializableActionOfType<T extends SerializableAction["data"]["type"]> = Extract<
  SerializableAction,
  { data: { type: T } }
>;

// =============================================================================
// Serialization Functions
// =============================================================================

/**
 * Serialize an action to msgpack bytes in Holochain's format.
 *
 * This produces the exact bytes that Holochain signs and verifies against.
 * Field order is preserved in the serialization.
 */
export function serializeAction(action: SerializableAction): Uint8Array {
  // Create object with fields in exact order for serialization
  const ordered = {
    header: orderedHeader(action.header),
    data: orderedData(action.data),
  };
  return new Uint8Array(encode(ordered));
}

/**
 * Order an ActionHeader's fields for serialization.
 * JavaScript preserves insertion order for string keys.
 *
 * Exported so other modules that need to embed a canonically-ordered action
 * inside a larger structure (e.g. `dht/op-serialization.ts`'s `SignedAction`
 * wire form) can reuse it instead of reimplementing the field order.
 */
export function orderedHeader(header: ActionHeaderContent): Record<string, unknown> {
  return {
    author: header.author,
    timestamp: header.timestamp,
    action_seq: header.action_seq,
    // prev_action is Option<ActionHash> in Rust - None serializes as null, not skipped
    prev_action: header.prev_action ?? null,
  };
}

/**
 * Order an ActionData variant's fields for serialization.
 * JavaScript preserves insertion order for string keys.
 *
 * Exported for reuse by `dht/op-serialization.ts` - see {@link orderedHeader}.
 */
export function orderedData(data: SerializableAction["data"]): Record<string, unknown> {
  switch (data.type) {
    case "Dna":
      return {
        type: "Dna",
        dna_hash: data.dna_hash,
      };

    case "AgentValidationPkg":
      // membrane_proof is Option<T> in Rust - None serializes as null, not skipped
      return {
        type: "AgentValidationPkg",
        membrane_proof: data.membrane_proof ?? null,
      };

    case "InitZomesComplete":
      return {
        type: "InitZomesComplete",
      };

    case "Create":
      return {
        type: "Create",
        entry_type: data.entry_type,
        entry_hash: data.entry_hash,
      };

    case "Update":
      return {
        type: "Update",
        original_action_address: data.original_action_address,
        original_entry_address: data.original_entry_address,
        entry_type: data.entry_type,
        entry_hash: data.entry_hash,
      };

    case "Delete":
      return {
        type: "Delete",
        deletes_address: data.deletes_address,
        deletes_entry_address: data.deletes_entry_address,
      };

    case "CreateLink":
      return {
        type: "CreateLink",
        base_address: data.base_address,
        target_address: data.target_address,
        zome_index: data.zome_index,
        link_type: data.link_type,
        tag: data.tag,
      };

    case "DeleteLink":
      return {
        type: "DeleteLink",
        base_address: data.base_address,
        link_add_address: data.link_add_address,
      };

    case "CloseChain":
      return {
        type: "CloseChain",
        new_target: data.new_target ?? null,
      };

    case "OpenChain":
      return {
        type: "OpenChain",
        prev_target: data.prev_target,
        close_hash: data.close_hash,
      };

    default:
      throw new Error(`Unknown action type: ${(data as { type: string }).type}`);
  }
}

// =============================================================================
// Builder Functions (ensure correct field order)
// =============================================================================

/**
 * Create a Create action with correct field ordering
 */
export function buildCreateAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  entry_type: EntryType;
  entry_hash: EntryHash;
}): SerializableActionOfType<"Create"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "Create",
      entry_type: params.entry_type,
      entry_hash: params.entry_hash,
    },
  };
}

/**
 * Create a CreateLink action with correct field ordering
 */
export function buildCreateLinkAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  base_address: AnyLinkableHash;
  target_address: AnyLinkableHash;
  zome_index: ZomeIndex;
  link_type: LinkType;
  tag: LinkTag;
}): SerializableActionOfType<"CreateLink"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "CreateLink",
      base_address: params.base_address,
      target_address: params.target_address,
      zome_index: params.zome_index,
      link_type: params.link_type,
      tag: params.tag,
    },
  };
}

/**
 * Create an Update action with correct field ordering
 */
export function buildUpdateAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  original_action_address: ActionHash;
  original_entry_address: EntryHash;
  entry_type: EntryType;
  entry_hash: EntryHash;
}): SerializableActionOfType<"Update"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "Update",
      original_action_address: params.original_action_address,
      original_entry_address: params.original_entry_address,
      entry_type: params.entry_type,
      entry_hash: params.entry_hash,
    },
  };
}

/**
 * Create a Delete action with correct field ordering
 */
export function buildDeleteAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  deletes_address: ActionHash;
  deletes_entry_address: EntryHash;
}): SerializableActionOfType<"Delete"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "Delete",
      deletes_address: params.deletes_address,
      deletes_entry_address: params.deletes_entry_address,
    },
  };
}

/**
 * Create a DeleteLink action with correct field ordering
 */
export function buildDeleteLinkAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  base_address: AnyLinkableHash;
  link_add_address: ActionHash;
}): SerializableActionOfType<"DeleteLink"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "DeleteLink",
      base_address: params.base_address,
      link_add_address: params.link_add_address,
    },
  };
}

/**
 * Create a CloseChain action with correct field ordering.
 */
export function buildCloseChainAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  new_target?: MigrationTarget | null;
}): SerializableActionOfType<"CloseChain"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "CloseChain",
      new_target: params.new_target ?? null,
    },
  };
}

/**
 * Create an OpenChain action with correct field ordering.
 */
export function buildOpenChainAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  prev_target: MigrationTarget;
  close_hash: ActionHash;
}): SerializableActionOfType<"OpenChain"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "OpenChain",
      prev_target: params.prev_target,
      close_hash: params.close_hash,
    },
  };
}

/**
 * Create the genesis Dna action with correct field ordering.
 *
 * The Dna action is always the first action on a chain: `action_seq` is
 * always 0 and `prev_action` is always `null` (there is no preceding
 * action).
 */
export function buildDnaAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  dna_hash: DnaHash;
}): SerializableActionOfType<"Dna"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: 0,
      prev_action: null,
    },
    data: {
      type: "Dna",
      dna_hash: params.dna_hash,
    },
  };
}

/**
 * Create an AgentValidationPkg action with correct field ordering
 */
export function buildAgentValidationPkgAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
  membrane_proof?: Uint8Array;
}): SerializableActionOfType<"AgentValidationPkg"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "AgentValidationPkg",
      membrane_proof: params.membrane_proof,
    },
  };
}

/**
 * Create an InitZomesComplete action with correct field ordering
 */
export function buildInitZomesCompleteAction(params: {
  author: AgentPubKey;
  timestamp: Timestamp;
  action_seq: number;
  prev_action: ActionHash;
}): SerializableActionOfType<"InitZomesComplete"> {
  return {
    header: {
      author: params.author,
      timestamp: params.timestamp,
      action_seq: params.action_seq,
      prev_action: params.prev_action,
    },
    data: {
      type: "InitZomesComplete",
    },
  };
}

/**
 * Create an AppEntryDef for use in entry_type
 */
export function buildAppEntryType(params: {
  entry_index: EntryDefIndex;
  zome_index: ZomeIndex;
  visibility?: EntryVisibility;
}): EntryType {
  return {
    App: {
      entry_index: params.entry_index,
      zome_index: params.zome_index,
      visibility: params.visibility ?? "Public",
    },
  };
}
